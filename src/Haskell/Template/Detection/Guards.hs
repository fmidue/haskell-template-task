{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ViewPatterns #-}

module Haskell.Template.Detection.Guards (
  detectRedundantGuardCondition,
  Reason (..),
) where

import Control.Applicative ((<|>))
import Control.Monad (guard, join, liftM2, liftM3, void, (<=<))
import Control.Monad.Free (Free (..), iter)
import Control.Monad.State.Lazy (get, put, runStateT)
import Data.Bifunctor (second)
import Data.Generics (Data, cast, gmapQ)
import Data.List.Extra (notNull)
import Data.List.NonEmpty (NonEmpty, fromList)
import Data.Maybe (fromJust, fromMaybe, isNothing, mapMaybe)
import Data.Traversable (mapAccumM)
import Haskell.Template.Detection.Helper (
  ScopedExp,
  qActName,
  qActScopedName,
  qOpActName',
  unwrapParens,
 )
import Language.Haskell.Exts (
  Alt (Alt),
  Binds (BDecls),
  Decl (FunBind, PatBind),
  Exp (..),
  GuardedRhs (..),
  Literal (..),
  Match (InfixMatch, Match),
  Module (Module),
  Name (..),
  Pat (PVar),
  Rhs (GuardedRhss, UnGuardedRhs),
  SrcSpanInfo,
  Stmt (Qualifier),
  ann,
 )
import Language.Haskell.Names (
  NameInfo,
  Scoped (..),
 )
import System.Timeout (timeout)
import Witherable (witherM)
import Z3.Monad (
  AST,
  Result (..),
  Z3,
  assert,
  check,
  evalZ3,
  mkAdd,
  mkAnd,
  mkBoolVar,
  mkDiv,
  mkEq,
  mkFalse,
  mkGe,
  mkGt,
  mkImplies,
  mkIntVar,
  mkInteger,
  mkIte,
  mkLe,
  mkLt,
  mkMul,
  mkNot,
  mkOr,
  mkParams,
  mkRational,
  mkReal2Int,
  mkRealVar,
  mkStringSymbol,
  mkSub,
  mkTrue,
  mkUnaryMinus,
  mkXor,
  paramsSetUInt,
  solverPop,
  solverPush,
  solverSetParams,
 )

-- | Classification of a reported guard condition
data Reason = RedundantAtom | RedundantGuard | Vacuous
  deriving (Eq, Ord, Show)

{- | The source syntax node associated with a finding.

The wrapped node may be a guard expression or a complete guard.
-}
type Source = Either (ScopedExp SrcSpanInfo) (NonEmpty (Stmt (Scoped SrcSpanInfo)))

data ASTLayer child
  = ConjLayer Source (NonSingleton child)
  | DisjLayer (ScopedExp SrcSpanInfo) (NonSingleton child)
  deriving (Foldable, Functor, Traversable)

type NonSingleton a = Maybe (a, a, [a])

type IntermediateAST = Free ASTLayer (ScopedExp SrcSpanInfo)

-- | Convert an intermediate tree to a Z3 AST.
intermediateToAST :: IntermediateAST -> Z3 AST
intermediateToAST = iter combine . fmap translateLeaf
  where
    translateLeaf :: ScopedExp SrcSpanInfo -> Z3 AST
    translateLeaf expr =
      fromMaybe (unknownExpressionToAST expr) (astToZ3 expr)

    combine :: ASTLayer (Z3 AST) -> Z3 AST
    combine (ConjLayer _ Nothing) = mkAnd []
    combine (ConjLayer _ (Just (first, secondChild, rest))) =
      sequence (first : secondChild : rest) >>= mkAnd
    combine (DisjLayer _ Nothing) = mkOr []
    combine (DisjLayer _ (Just (first, secondChild, rest))) =
      sequence (first : secondChild : rest) >>= mkOr

-- | Generate variants by replacing each child atom with its connective's neutral element.
childAtomNeutralElementReplacements
  :: IntermediateAST
  -> [(IntermediateAST, ScopedExp SrcSpanInfo)]
childAtomNeutralElementReplacements (Pure _) = []
childAtomNeutralElementReplacements (Free topLayer) =
  -- The first branch is unchanged.
  map (second fromJust) $
    drop 1 (runStateT (descend (iter descend . fmap replace <$> topLayer) undefined) Nothing)
  where
    descend layer = const (Free <$> traverse ($ neutralElement layer) layer)

    neutralElement (ConjLayer _ _) = Free $ ConjLayer undefined Nothing
    neutralElement _ = Free $ DisjLayer undefined Nothing

    replace expr theNeutralElement =
      pure (Pure expr) <|> do
        guard . isNothing =<< get
        put (Just expr)
        pure theNeutralElement

-- | Recursively expand supported conjunctions and disjunctions.
expandIntermediateAST :: IntermediateAST -> IntermediateAST
expandIntermediateAST = (>>= expandExpr)
  where
    expandExpr :: ScopedExp SrcSpanInfo -> IntermediateAST
    expandExpr source =
      case unwrapParens source of
        InfixApp _ left (qOpActName' -> Just (Just "GHC.Classes", "&&")) right ->
          conjunction [left, right]
        InfixApp _ left (qOpActName' -> Just (Just "GHC.Classes", "||")) right ->
          disjunction [left, right]
        App
          _
          (Var _ (qActName -> Just (Just "GHC.List", "and")))
          (unwrapParens -> List _ conditions) ->
            conjunction conditions
        App
          _
          (Var _ (qActName -> Just (Just "GHC.List", "or")))
          (unwrapParens -> List _ conditions) ->
            disjunction conditions
        _ ->
          Pure source
      where
        conjunction children =
          case map expandExpr children of
            [] -> Free (ConjLayer (Left source) Nothing)
            [_] -> Pure source
            first : secondChild : rest ->
              Free (ConjLayer (Left source) (Just (first, secondChild, rest)))
        disjunction children =
          case map expandExpr children of
            [] -> Free (DisjLayer source Nothing)
            [_] -> Pure source
            first : secondChild : rest ->
              Free (DisjLayer source (Just (first, secondChild, rest)))

-- | Return the source syntax represented by the root.
intermediateSource :: IntermediateAST -> Source
intermediateSource = atRoot Left sourceOfLayer
  where
    sourceOfLayer (ConjLayer source _) = source
    sourceOfLayer (DisjLayer source _) = Left source

-- | Recognize `otherwise` and `True` at a leaf, including through parentheses.
isWrappedTruthfulExpression :: IntermediateAST -> Bool
isWrappedTruthfulExpression = atRoot isTruthfulLeaf (const False)
  where
    isTruthfulLeaf expr =
      case unwrapParens expr of
        Var _ (qActName -> Just (Just "GHC.Base", "otherwise")) -> True
        Con _ (qActName -> Just (Just "GHC.Types", "True")) -> True
        _ -> False

atRoot
  :: Functor f
  => (a -> r)
  -> (forall child. f child -> r)
  -> Free f a
  -> r
atRoot onLeaf onNode = iter onNode . fmap onLeaf

-- | Returns a list of redundant or vacuous guards or guard conditions
checkForRedundancy :: Bool -> [IntermediateAST] -> IO [(Reason, Source)]
checkForRedundancy onlyFirstFinding guards = do
  (_, findings) <- evalZ3 $ do
    setSolverTimeout
    mapAccumM checking [] guards
  pure $ concat findings
  where
    checking :: [AST] -> IntermediateAST -> Z3 ([AST], [(Reason, Source)])
    checking skippedNegatively r = do
      known <- mkAnd skippedNegatively
      currentGuard <- intermediateToAST r
      currentGuardNegated <- mkNot currentGuard
      let currentGuardSource = intermediateSource r

      guardIsSuperfluous <- prove =<< mkImplies known currentGuardNegated
      findings <-
        if guardIsSuperfluous
          then pure [(Vacuous, currentGuardSource)]
          else
            if isWrappedTruthfulExpression r
              then pure []
              else do
                wholeGuardIsRedundant <- prove =<< mkImplies known currentGuard
                if wholeGuardIsRedundant
                  then pure [(RedundantGuard, currentGuardSource)]
                  else findRedundantAtoms known currentGuard (childAtomNeutralElementReplacements r)

      pure (currentGuardNegated : skippedNegatively, findings)

    findRedundantAtoms _ _ [] = pure []
    findRedundantAtoms known currentGuard ((ast, replaced) : remaining) = do
      res <- prove =<< mkImplies known =<< mkEq currentGuard =<< intermediateToAST ast
      if res
        then
          let finding = (RedundantAtom, Left replaced)
          in if onlyFirstFinding
               then pure [finding]
               else (finding :) <$> findRedundantAtoms known currentGuard remaining
        else findRedundantAtoms known currentGuard remaining

    setSolverTimeout = do
      params <- mkParams
      to <- mkStringSymbol "timeout"
      paramsSetUInt params to 5000
      solverSetParams params

{- | Finds redundant or vacuous guards or guard conditions in a scoped Haskell module.

The boolean argument controls whether to return only the first redundant atom
per guard.

The result contains only definitions for which at least one finding is proven.
Each definition is paired with its name and the reported conditions, together
with their 'Reason' and source syntax node. The result is 'Nothing' if analysis
times out, or 'Just' otherwise.
-}
detectRedundantGuardCondition
  :: Bool
  -> Module (Scoped SrcSpanInfo)
  -> IO (Maybe [(Name (Scoped SrcSpanInfo), NonEmpty (Reason, Source))])
detectRedundantGuardCondition onlyFirstFinding mod' = do
  -- 10 second timeout
  timeout (10 * 1000000) $
    flip witherM (extractFromModule mod') $ \(name, constraints) -> do
      redundant <- checkForRedundancy onlyFirstFinding constraints
      case redundant of
        [] -> pure Nothing
        xs -> pure $ Just (name, fromList xs)

-- | Extracts all guard qualifiers from a definition using guards
extractFromModule
  :: Module (Scoped SrcSpanInfo)
  -> [(Name (Scoped SrcSpanInfo), [IntermediateAST])]
extractFromModule (Module _ _ _ _ decls) = concatMap fromDecl decls
  where
    fromDecl (FunBind _ matches) = concatMap fromMatch matches
    fromDecl (PatBind _ (PVar _ name) rhs localBinds) =
      asDefinition name rhs
        ++ caseAlternatives name rhs
        ++ fromBinds localBinds
    fromDecl _ = []

    fromRhs (UnGuardedRhs _ _) = []
    fromRhs (GuardedRhss _ gRhss) = mapMaybe extractGuardQualifiers gRhss

    asDefinition name rhs = [(name, guards) | let guards = fromRhs rhs, notNull guards]

    fromMatch (Match _ name _ rhs localBinds) =
      asDefinition name rhs
        ++ caseAlternatives name rhs
        ++ fromBinds localBinds
    fromMatch (InfixMatch _ _ name _ rhs localBinds) =
      asDefinition name rhs
        ++ caseAlternatives name rhs
        ++ fromBinds localBinds

    caseAlternatives name rhs =
      let (alternatives, nestedBinds) = nestedNodes rhs
      in concatMap (fromAlternative name) alternatives
           ++ concatMap (fromBinds . Just) nestedBinds

    fromAlternative name (Alt _ _ rhs _) = asDefinition name rhs

    fromBinds (Just (BDecls _ nestedDecls)) = concatMap fromDecl nestedDecls
    fromBinds _ = []

    nestedNodes
      :: Rhs (Scoped SrcSpanInfo)
      -> ([Alt (Scoped SrcSpanInfo)], [Binds (Scoped SrcSpanInfo)])
    nestedNodes rhs =
      let (alternatives, bindings) = collect rhs
      in (alternatives [], bindings [])
      where
        collect
          :: Data a
          => a
          -> ( [Alt (Scoped SrcSpanInfo)] -> [Alt (Scoped SrcSpanInfo)]
             , [Binds (Scoped SrcSpanInfo)] -> [Binds (Scoped SrcSpanInfo)]
             )
        collect node =
          case cast node :: Maybe (Binds (Scoped SrcSpanInfo)) of
            Just binds -> (id, (binds :))
            Nothing ->
              let nested = foldr combine (id, id) $ gmapQ collect node
              in case cast node :: Maybe (Exp (Scoped SrcSpanInfo)) of
                   Just (Case _ _ alternatives) -> combine ((alternatives ++), id) nested
                   _ -> nested

        combine (alts1, binds1) (alts2, binds2) = (alts1 . alts2, binds1 . binds2)
extractFromModule _ = error "Unexpected module type at extractFromModule"

-- | Extracts all guard qualifiers from a guarded rhs.
extractGuardQualifiers
  :: GuardedRhs (Scoped SrcSpanInfo)
  -> Maybe IntermediateAST
extractGuardQualifiers (GuardedRhs _ statements _) =
  case mapM extractQualifier statements of
    Just [] -> Nothing
    Just [x] -> Just x
    Just (x : y : xs) ->
      Just $ Free (ConjLayer (Right $ fromList statements) (Just (x, y, xs)))
    Nothing -> Nothing
  where
    extractQualifier (Qualifier _ e) = Just $ expandIntermediateAST $ Pure e
    extractQualifier _ = Nothing

-- | Returns the z3 variable name representing a scoped variable
scopedVarName :: Show a => (NameInfo a, String) -> String
scopedVarName (scope, name) = show scope ++ "::" ++ name

-- | Returns the z3 variable name representing the length of the list encapsulated in the expression
listVarName :: ScopedExp () -> String
listVarName expr = "::length_" ++ show expr

-- | Computes the z3 ast for a given expression inside an arithmetical expression
arithAstToZ3 :: Show a => ScopedExp a -> Maybe (Z3 AST)
arithAstToZ3 (unwrapParens -> expr) =
  case expr of
    ( Var
        _
        ( qActScopedName ->
            Just scopedName
          )
      ) -> Just $ mkRealVar =<< mkStringSymbol (scopedVarName scopedName)
    (Lit _ (Int _ value _)) ->
      Just $ mkRational (fromInteger value)
    (Lit _ (Frac _ value _)) ->
      Just $ mkRational value
    (App _ (Var _ (qActName -> Just (mModName, name))) arg) ->
      arithAppToZ3 mModName name [arg]
    (App _ (unwrapParens -> App _ (unwrapParens -> Var _ (qActName -> Just (mModName, name))) arg1) arg2) ->
      arithAppToZ3 mModName name [arg1, arg2]
    (InfixApp _ l (qOpActName' -> Just (mModName, name)) r) ->
      arithAppToZ3 mModName name [l, r]
    (NegApp _ e) ->
      (>>= mkUnaryMinus) <$> arithAstToZ3 e
    _ ->
      Nothing

-- | Defines division according to Haskell's div interpretation
haskellDiv :: AST -> AST -> Z3 AST
haskellDiv x y = do
  zero <- mkInteger 0
  negX <- mkUnaryMinus x
  negY <- mkUnaryMinus y

  yGreaterZero <- mkGt y zero
  lhs <- mkDiv x y
  rhs <- mkDiv negX negY

  mkIte yGreaterZero lhs rhs

haskellMod :: AST -> AST -> Z3 AST
haskellMod x y = do
  q <- haskellDiv x y
  yTimesDiv <- mkMul [y, q]
  mkSub [x, yTimesDiv]

haskellRem :: AST -> AST -> Z3 AST
haskellRem x y = do
  res <- do
    zero <- mkInteger 0
    let mkAbs v = join $ mkIte <$> mkGe v zero <*> pure v <*> mkUnaryMinus v

    absX <- mkAbs x
    absY <- mkAbs y
    q <- mkDiv absX absY
    negQ <- mkUnaryMinus q

    xIsNeg <- mkLt x zero
    yIsNeg <- mkLt y zero
    signsDiffer <- mkXor xIsNeg yIsNeg

    mkIte signsDiffer negQ q
  prod <- mkMul [y, res]
  mkSub [x, prod]

-- | Computes the z3 ast for a given function or operator application inside an arithmetical expression
arithAppToZ3 :: Show a => Maybe String -> String -> [ScopedExp a] -> Maybe (Z3 AST)
arithAppToZ3 (Just "GHC.Num") "+" [l, r] =
  combineMaybeArithExprs False (\a b -> mkAdd [a, b]) l r
arithAppToZ3 (Just "GHC.Num") "-" [l, r] =
  combineMaybeArithExprs False (\a b -> mkSub [a, b]) l r
arithAppToZ3 (Just "GHC.Num") "*" [l, r] =
  combineMaybeArithExprs False (\a b -> mkMul [a, b]) l r
arithAppToZ3 (Just "GHC.Real") "/" [l, r] =
  combineMaybeArithExprs False mkDiv l r
arithAppToZ3 (Just "GHC.Real") "div" [l, r] =
  combineMaybeArithExprs True haskellDiv l r
arithAppToZ3 (Just "GHC.Real") "mod" [l, r] =
  combineMaybeArithExprs True haskellMod l r
arithAppToZ3 (Just "GHC.Real") "rem" [l, r] =
  combineMaybeArithExprs True haskellRem l r
arithAppToZ3 (Just "GHC.List") "length" [ls] = Just $ do
  v <- mkIntVar =<< mkStringSymbol (listVarName $ fmap void ls)
  assert =<< mkGe v =<< mkInteger 0
  return v
arithAppToZ3 (Just "Data.List") "sum" [unwrapParens -> List _ es] =
  (mkAdd <=< sequence) <$> mapM arithAstToZ3 es
arithAppToZ3 (Just "Data.List") "product" [unwrapParens -> List _ es] =
  (mkMul <=< sequence) <$> mapM arithAstToZ3 es
arithAppToZ3 _ _ _ = Nothing

-- | Computes the z3 ast for a given expression
astToZ3 :: Show a => ScopedExp a -> Maybe (Z3 AST)
astToZ3 (unwrapParens -> expr) = case expr of
  (Var _ (qActName -> Just (Just "GHC.Base", "otherwise"))) ->
    Just mkTrue
  (Var _ (qActScopedName -> Just scopedName)) ->
    -- variable outside arithmetic comparison
    Just $ mkBoolVar =<< mkStringSymbol (scopedVarName scopedName)
  (App _ (Var _ (qActName -> Just (mModName, name))) arg) ->
    -- application outside arithmetic comparison
    appToZ3 expr mModName name [arg]
  (InfixApp _ l (qOpActName' -> Just (mModName, name)) r) ->
    -- infix application outside arithmetic comparison
    appToZ3 expr mModName name [l, r]
  (Con _ (qActName -> Just (Just "GHC.Types", "True"))) ->
    -- literal True
    Just mkTrue
  (Con _ (qActName -> Just (Just "GHC.Types", "False"))) ->
    -- literal False
    Just mkFalse
  (If _ cond t e) ->
    liftM3 (\a b c -> join $ liftM3 mkIte a b c) (astToZ3 cond) (astToZ3 t) (astToZ3 e)
  _ -> Nothing

-- | Computes the z3 ast for a given function or operator application
appToZ3 :: Show a => ScopedExp a -> Maybe String -> String -> [ScopedExp a] -> Maybe (Z3 AST)
appToZ3 _ (Just "GHC.Classes") opName [l, r]
  | Just op <- lookup opName opMap =
      combineMaybeArithExprs False op l r
  where
    opMap = [("<", mkLt), ("<=", mkLe), (">", mkGt), (">=", mkGe), ("==", mkEq)]
appToZ3 expr (Just "GHC.Classes") "&&" [l, r] =
  appToZ3 expr (Just "GHC.List") "and" [List (ann l) [l, r]]
appToZ3 expr (Just "GHC.Classes") "||" [l, r] =
  appToZ3 expr (Just "GHC.List") "or" [List (ann l) [l, r]]
appToZ3 _ (Just "GHC.Classes") "/=" [l, r] =
  (mkNot =<<) <$> combineMaybeArithExprs False mkEq l r
appToZ3 _ (Just "GHC.Classes") "not" [e] =
  Just $ mkNot =<< fromMaybe (unknownExpressionToAST $ unwrapParens e) (astToZ3 e)
appToZ3 _ (Just "GHC.List") "null" [ls] =
  Just $ do
    v <- mkIntVar =<< mkStringSymbol (listVarName $ fmap void ls)
    mkEq v =<< mkInteger 0
appToZ3 _ (Just "GHC.List") "and" [unwrapParens -> List _ es] =
  case es of
    [_] -> Nothing
    _ -> (mkAnd <=< sequence) <$> mapM astToZ3 es
appToZ3 _ (Just "GHC.List") "or" [unwrapParens -> List _ es] =
  case es of
    [_] -> Nothing
    _ -> (mkOr <=< sequence) <$> mapM astToZ3 es
appToZ3 _ _ _ _ =
  Nothing

-- | Represents an unsupported expression as a symbolic Boolean.
unknownExpressionToAST :: Show a => ScopedExp a -> Z3 AST
unknownExpressionToAST expr = mkBoolVar =<< mkStringSymbol (show $ void (unwrapParens expr))

{- | Computes the z3 ast for a composition of two (arithmetic) expressions.
|
| Only returns `Just` when both expressions are arithmetic expressions.
-}
combineMaybeArithExprs :: Show a => Bool -> (AST -> AST -> Z3 AST) -> ScopedExp a -> ScopedExp a -> Maybe (Z3 AST)
combineMaybeArithExprs onInt f l r = liftM2 (\a b -> join $ liftM2 f a b) (toZ3 l) (toZ3 r)
  where
    toZ3 v = (if onInt then (mkReal2Int =<<) else id) <$> arithAstToZ3 v

-- | Tries to prove if a given proposition in form of a z3 ast is valid. Returns `True` when it's certain.
prove :: AST -> Z3 Bool
prove prop = do
  solverPush
  assert =<< mkNot prop
  res <- check
  solverPop 1
  case res of
    Unsat -> pure True
    _ -> pure False
