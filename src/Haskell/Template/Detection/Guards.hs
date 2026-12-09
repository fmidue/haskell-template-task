{-# LANGUAGE ViewPatterns #-}

module Haskell.Template.Detection.Guards (detectRedundantGuardCondition, Reason (..)) where

import Control.Applicative (asum)
import Control.Monad (join, liftM2, liftM3, void, (<=<))
import Data.Generics (Data, cast, gmapQ)
import Data.List.Extra (notNull)
import Data.List.HT (splitEverywhere)
import Data.Maybe (fromMaybe, mapMaybe)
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
  mkRational,
  mkReal2Int,
  mkRealVar,
  mkStringSymbol,
  mkSub,
  mkTrue,
  mkUnaryMinus,
  mkXor,
 )

-- | Classification of a reported guard condition
data Reason = Redundant | Vacuous | ReplaceableWith Bool
  deriving (Eq, Ord, Show)

{- | The source syntax node associated with a finding.

The wrapped node may be a guard expression or a complete guard.
-}
type Source = Either (ScopedExp SrcSpanInfo) [Stmt (Scoped SrcSpanInfo)]

data IntermediateAST
  = Pure (ScopedExp SrcSpanInfo)
  | Conj Source [IntermediateAST]
  | Disj (ScopedExp SrcSpanInfo) [IntermediateAST]

-- | Returns the Z3 AST for a given intermediate ast
intermediateToAST :: IntermediateAST -> Z3 AST
intermediateToAST intermediate =
  case intermediateToASTMaybe intermediate of
    Just ast -> ast
    Nothing -> case intermediateSource intermediate of
      Left expr -> unknownExpressionToAST expr
      Right source -> mkBoolVar =<< mkStringSymbol (show source)
  where
    intermediateToASTMaybe :: IntermediateAST -> Maybe (Z3 AST)
    intermediateToASTMaybe (Pure expr) = astToZ3 expr
    intermediateToASTMaybe (Conj _ ws) = combineConjunctions ws
    intermediateToASTMaybe (Disj _ ws) = Just $ mkOr =<< mapM intermediateToAST ws

    combineConjunctions :: [IntermediateAST] -> Maybe (Z3 AST)
    combineConjunctions [] = Just mkTrue
    combineConjunctions ws = Just $ mkAnd =<< mapM intermediateToAST ws

-- | Returns each atom paired with an AST where only that atom is replaced with True and False.
allReplacements :: IntermediateAST -> [(Bool, ScopedExp SrcSpanInfo, IntermediateAST)]
allReplacements intermediate = case intermediate of
  Pure expr -> [(True, expr, Conj (Left undefined) []), (False, expr, Disj undefined [])]
  Conj source conditions -> replacements (Conj source) conditions
  Disj source conditions -> replacements (Disj source) conditions
  where
    replacements con conditions =
      [ (value, replacedExpr, con (prefix ++ replaced : postfix))
      | (prefix, current, postfix) <- splitEverywhere conditions
      , (value, replacedExpr, replaced) <- allReplacements current
      ]

-- | Recursively expands supported conjunctions and disjunctions.
expandIntermediateAST :: IntermediateAST -> IntermediateAST
expandIntermediateAST original@(Pure expr) =
  fromMaybe original (unwrap expr)
  where
    wrap = expandIntermediateAST . Pure

    unwrap source =
      case unwrapParens source of
        InfixApp _ left (qOpActName' -> Just (Just "GHC.Classes", "&&")) right ->
          Just $ Conj (Left source) [wrap left, wrap right]
        InfixApp _ left (qOpActName' -> Just (Just "GHC.Classes", "||")) right ->
          Just $ Disj source [wrap left, wrap right]
        App _ (Var _ (qActName -> Just (Just "GHC.List", "and"))) (unwrapParens -> List _ conditions) ->
          Just $ Conj (Left source) (map wrap conditions)
        App _ (Var _ (qActName -> Just (Just "GHC.List", "or"))) (unwrapParens -> List _ conditions) ->
          Just $ Disj source (map wrap conditions)
        _ -> Nothing
expandIntermediateAST (Conj s es) = Conj s $ map expandIntermediateAST es
expandIntermediateAST (Disj s es) = Disj s $ map expandIntermediateAST es

-- | Returns the source syntax node represented by an intermediate expression.
intermediateSource :: IntermediateAST -> Source
intermediateSource (Pure stmt) = Left stmt
intermediateSource (Conj e _) = e
intermediateSource (Disj e _) = Left e

-- | Returns 'True' for literal truth conditions recognized by the detector.
isWrappedTruthfulExpression :: IntermediateAST -> Bool
isWrappedTruthfulExpression
  (Pure (unwrapParens -> Var _ (qActName -> Just (Just "GHC.Base", "otherwise")))) = True
isWrappedTruthfulExpression
  (Pure (unwrapParens -> Con _ (qActName -> Just (Just "GHC.Types", "True")))) = True
isWrappedTruthfulExpression _ = False

-- | Returns a list of redundant or vacuous guards or guard conditions
checkForRedundancy :: [IntermediateAST] -> IO [(Reason, Source)]
checkForRedundancy = fmap (concat . snd) . mapAccumM checking (pure []) . map expandIntermediateAST
  where
    checking :: Z3 [AST] -> IntermediateAST -> IO (Z3 [AST], [(Reason, Source)])
    checking skippedNegatively r = do
      let
        known = mkAnd =<< skippedNegatively
        currentGuard = intermediateToAST r
        currentGuardNegated = mkNot =<< currentGuard
        currentGuardSource = intermediateSource r

      maybeResults <-
        asum
          <$> sequence
            [ -- check if whole guard is vacuous
              do
                guardIsSuperfluous <- prove $ join $ mkImplies <$> known <*> currentGuardNegated
                if guardIsSuperfluous
                  then pure $ Just [(Vacuous, currentGuardSource)]
                  else pure Nothing
            , -- check if whole guard is just 'True' or 'otherwise'
              do
                if isWrappedTruthfulExpression r
                  then pure $ Just []
                  else pure Nothing
            , -- check if whole guard is redundant
              do
                wholeGuardIsRedundant <- prove $ join $ mkImplies <$> known <*> currentGuard

                if wholeGuardIsRedundant
                  then pure $ Just [(Redundant, currentGuardSource)]
                  else pure Nothing
            , -- check if a single atom is redundant
              do
                result <- flip witherM (allReplacements r) $ \(value, repl, ast) -> do
                  res <- prove $ join $ mkImplies <$> known <*> join (mkEq <$> currentGuard <*> intermediateToAST ast)

                  if res
                    then pure $ Just (ReplaceableWith value, Left repl)
                    else pure Nothing

                pure $ Just result
            ]

      pure ((:) <$> currentGuardNegated <*> skippedNegatively, fromMaybe [] maybeResults)

{- | Finds redundant or vacuous guards or guard conditions in a scoped Haskell module.

The result contains only definitions for which at least one finding is proven.
Each definition is paired with its name and the reported conditions, together
with their 'Reason' and source syntax node.
-}
detectRedundantGuardCondition
  :: Module (Scoped SrcSpanInfo)
  -> IO [(Name (Scoped SrcSpanInfo), [(Reason, Source)])]
detectRedundantGuardCondition mod' =
  flip witherM (extractFromModule mod') $ \(name, constraints) -> do
    redundant <- checkForRedundancy constraints
    case redundant of
      [] -> pure Nothing
      xs -> pure $ Just (name, xs)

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
    Just xs -> Just $ Conj (Right statements) xs
    Nothing -> Nothing
  where
    extractQualifier (Qualifier _ e) = Just $ Pure e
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
  (mkAnd <=< sequence) <$> mapM astToZ3 es
appToZ3 _ (Just "GHC.List") "or" [unwrapParens -> List _ es] =
  (mkOr <=< sequence) <$> mapM astToZ3 es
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
prove :: Z3 AST -> IO Bool
prove prop = do
  res <- evalZ3 $ do
    assert =<< mkNot =<< prop
    check
  case res of
    Unsat -> pure True
    _ -> pure False
