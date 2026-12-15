{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

module Haskell.Template.Detection.Guards (
  detectRedundantGuardCondition,
  Reason (..),
) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, guard, join, liftM2, liftM3, void, (<=<))
import Control.Monad.Extra (findM, ifM)
import Control.Monad.State.Lazy (StateT, get, put, runStateT)
import Data.Bifunctor (first, second)
import Data.Generics (Data, cast, gmapQ)
import Data.List.Extra (notNull)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.List.NonEmpty as NE (fromList, singleton)
import Data.Maybe (fromJust, fromMaybe, isNothing, mapMaybe, maybeToList)
import Data.Traversable (mapAccumM)
import Haskell.Template.Detection.Helper (
  ScopedExp,
  isWrappedTruthfulExpression,
  qActName,
  qActScopedName,
  qOpActName',
  unwrapParens,
 )
import Language.Haskell.Exts (
  Alt (Alt),
  Binds (BDecls),
  ClassDecl (ClsDecl),
  Decl (ClassDecl, FunBind, InstDecl, PatBind),
  Exp (..),
  GuardedRhs (..),
  InstDecl (InsDecl),
  Literal (..),
  Match (InfixMatch, Match),
  Module (Module),
  Name (..),
  Pat (PVar),
  Rhs (GuardedRhss, UnGuardedRhs),
  SrcSpanInfo,
  Stmt (Qualifier),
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
  mkMod,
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
  solverPop,
  solverPush,
 )

-- | Classification of a reported guard condition
data Reason = RedundantAtom | RedundantGuard | Vacuous
  deriving (Eq, Ord, Show)

{- | The guard expression or expressions represented by a finding.

Contains one expression for a single guard, or one expression per comma-separated guard.
-}
type Source = NonEmpty (ScopedExp SrcSpanInfo)

newtype NonSingleton a = NonSingleton (Maybe (a, a, [a]))
  deriving (Foldable, Functor, Traversable)

toList :: NonSingleton a -> [a]
toList (NonSingleton Nothing) = []
toList (NonSingleton (Just (x, y, zs))) = x : y : zs

data IntermediateAST a
  = Atom (ScopedExp a)
  | Layer Bool (NonSingleton (IntermediateAST a))

-- | Convert an intermediate tree to a Z3 AST.
intermediateToAST :: IntermediateAST a -> Z3 AST
intermediateToAST (Atom (unwrapParens -> expr)) =
  fromMaybe (unknownExpressionToAST $ fmap void expr) (astToZ3 expr)
intermediateToAST (Layer b children) =
  mapM intermediateToAST (toList children)
    >>= (if b then mkAnd else mkOr)

{- | Generate variants by replacing each child atom with its connective's neutral element.
|
| Returns the altered ast alongside the source expression of the replaced atom.
-}
childAtomNeutralElementReplacements
  :: IntermediateAST a
  -> [(IntermediateAST a, ScopedExp a)]
childAtomNeutralElementReplacements (Atom _) = []
childAtomNeutralElementReplacements (Layer b children) =
  -- The first branch is unchanged.
  -- Every subsequent branch records exactly one replacement.
  map (second fromJust) $
    drop 1 (runStateT (visitLayer b children) Nothing)

visitLayer
  :: Bool
  -> NonSingleton (IntermediateAST a)
  -> StateT (Maybe (ScopedExp a)) [] (IntermediateAST a)
visitLayer b =
  fmap (Layer b) . traverse visitChild
  where
    neutral = Layer b (NonSingleton Nothing)

    visitChild atom@(Atom expr) =
      pure atom <|> do
        guard . isNothing =<< get
        put (Just expr)
        pure neutral
    visitChild (Layer newB children) = visitLayer newB children

-- | Returns a list of redundant or vacuous guards or guard conditions
checkForRedundancy
  :: Bool
  -> [(Source, IntermediateAST SrcSpanInfo)]
  -> IO [[(Reason, Source)]]
checkForRedundancy onlyFirstFinding guards = do
  (_, findings) <- evalZ3 $ mapAccumM checking [] guards
  pure findings
  where
    checking
      :: [AST]
      -> (Source, IntermediateAST SrcSpanInfo)
      -> Z3 ([AST], [(Reason, Source)])
    checking skippedNegatively (currentGuardSource, r) = do
      known <- mkAnd skippedNegatively
      currentGuard <- intermediateToAST r
      currentGuardNegated <- mkNot currentGuard

      (currentGuardNegated : skippedNegatively,)
        <$> ifM
          (prove =<< mkImplies known currentGuardNegated)
          (pure [(Vacuous, currentGuardSource)])
          ( case currentGuardSource of
              (isWrappedTruthfulExpression -> True) :| [] -> pure []
              _ ->
                ifM
                  (prove =<< mkImplies known currentGuard)
                  (pure [(RedundantGuard, currentGuardSource)])
                  $ let
                      xs = childAtomNeutralElementReplacements r
                      isRedundant ast =
                        prove =<< mkImplies known =<< mkEq currentGuard =<< intermediateToAST ast
                    in
                      map ((RedundantAtom,) . NE.singleton . snd)
                        <$> if onlyFirstFinding
                          then maybeToList <$> findM (isRedundant . fst) xs
                          else filterM (isRedundant . fst) xs
          )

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
      case concat redundant of
        [] -> pure Nothing
        xs -> pure $ Just (name, NE.fromList xs)

-- | Extracts all guard qualifiers from definitions, in guard lines using only qualifiers.
extractFromModule
  :: Module (Scoped SrcSpanInfo)
  -> [(Name (Scoped SrcSpanInfo), [(Source, IntermediateAST SrcSpanInfo)])]
extractFromModule (Module _ _ _ _ decls) = concatMap fromDecl decls
  where
    fromDecl (FunBind _ matches) = concatMap fromMatch matches
    fromDecl (PatBind _ (PVar _ name) rhs localBinds) =
      asDefinition name rhs
        ++ caseAlternatives name rhs
        ++ fromBinds localBinds
    fromDecl (ClassDecl _ _ _ _ classDecls) =
      maybe [] (concatMap fromClassDecl) classDecls
    fromDecl (InstDecl _ _ _ instanceDecls) =
      maybe [] (concatMap fromInstanceDecl) instanceDecls
    fromDecl _ = []

    fromClassDecl (ClsDecl _ decl) = fromDecl decl
    fromClassDecl _ = []

    fromInstanceDecl (InsDecl _ decl) = fromDecl decl
    fromInstanceDecl _ = []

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
              in case cast node :: Maybe (ScopedExp SrcSpanInfo) of
                   Just (Case _ _ alternatives) -> combine ((alternatives ++), id) nested
                   _ -> nested

        combine (alts1, binds1) (alts2, binds2) = (alts1 . alts2, binds1 . binds2)
extractFromModule _ = error "Unexpected module type at extractFromModule"

-- | Extracts all guard qualifiers from a guarded rhs using only qualifiers.
extractGuardQualifiers
  :: GuardedRhs (Scoped SrcSpanInfo)
  -> Maybe (Source, IntermediateAST SrcSpanInfo)
extractGuardQualifiers (GuardedRhs _ statements _) =
  case mapM extractQualifier statements of
    Just [source] -> Just (NE.singleton source, toIntermediateAST source)
    Just (sx : sy : zs) ->
      Just
        ( sx :| sy : zs
        , Layer True (NonSingleton (Just (toIntermediateAST sx, toIntermediateAST sy, map toIntermediateAST zs)))
        )
    _ -> Nothing
  where
    extractQualifier (Qualifier _ e) = Just e
    extractQualifier _ = Nothing

{- | Translate a guard expression into a tree of
conjunctions, disjunctions and atoms.
-}
toIntermediateAST :: ScopedExp a -> IntermediateAST a
toIntermediateAST source =
  case unwrapParens source of
    InfixApp _ left (qOpActName' -> Just (Just "GHC.Classes", "&&")) right ->
      combine True [left, right]
    InfixApp _ left (qOpActName' -> Just (Just "GHC.Classes", "||")) right ->
      combine False [left, right]
    App
      _
      (unwrapParens -> Var _ (qActName -> Just (Just "GHC.List", "and")))
      (unwrapParens -> List _ conditions) ->
        combine True conditions
    App
      _
      (unwrapParens -> Var _ (qActName -> Just (Just "GHC.List", "or")))
      (unwrapParens -> List _ conditions) ->
        combine False conditions
    _ ->
      Atom source
  where
    combine neutral children =
      case map toIntermediateAST children of
        [] -> Layer neutral (NonSingleton Nothing)
        [_] -> Atom source
        x : y : zs ->
          Layer neutral (NonSingleton (Just (x, y, zs)))

-- | Returns the z3 variable name representing a scoped variable
scopedVarName :: (NameInfo (), String) -> String
scopedVarName (scope, name) = show scope ++ "::" ++ name

-- | Returns the z3 variable name representing the length of the list encapsulated in the expression
listLengthVarName :: ScopedExp () -> String
listLengthVarName expr = "::length_" ++ show expr

-- | Returns the symbolic variable name representing whether the expression is 'Just'.
maybePresenceVarName :: ScopedExp () -> String
maybePresenceVarName expr = "::maybe_" ++ show expr

-- | Computes the z3 ast for a given expression inside an arithmetical expression
arithAstToZ3 :: ScopedExp a -> Z3 AST
arithAstToZ3 (unwrapParens -> expr) =
  case expr of
    ( Var
        _
        ( qActScopedName ->
            Just scopedName
          )
      ) -> mkRealVar =<< mkStringSymbol (scopedVarName $ first void scopedName)
    (Lit _ (Int _ value _)) ->
      mkRational (fromInteger value)
    (Lit _ (Frac _ value _)) ->
      mkRational value
    (NegApp _ e) ->
      mkUnaryMinus =<< arithAstToZ3 e
    (App _ (unwrapParens -> Var _ (qActName -> Just (mModName, name))) arg) ->
      fromMaybe unknownExprAsAST (appToZ3 mModName name [arg])
    (App _ (unwrapParens -> App _ (unwrapParens -> Var _ (qActName -> Just (mModName, name))) arg1) arg2) ->
      fromMaybe unknownExprAsAST (appToZ3 mModName name [arg1, arg2])
    (InfixApp _ l (qOpActName' -> Just (mModName, name)) r) ->
      fromMaybe unknownExprAsAST (appToZ3 mModName name [l, r])
    _ ->
      unknownExprAsAST
  where
    unknownExprAsAST = unknownArithmeticExpressionToAST $ fmap void expr

unknownArithmeticExpressionToAST :: ScopedExp () -> Z3 AST
unknownArithmeticExpressionToAST expr =
  mkRealVar =<< mkStringSymbol ("::arith_" ++ show expr)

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

mkAbs :: AST -> Z3 AST
mkAbs v = do
  zero <- mkInteger 0
  join $ mkIte <$> mkGe v zero <*> pure v <*> mkUnaryMinus v

-- | Defines division according to Haskell's quot interpretation
haskellQuot :: AST -> AST -> Z3 AST
haskellQuot x y = do
  zero <- mkInteger 0
  absX <- mkAbs x
  absY <- mkAbs y
  absQuot <- mkDiv absX absY
  xNonNegative <- mkGe x zero
  yNonNegative <- mkGe y zero
  sameSign <- mkEq xNonNegative yNonNegative
  negQuot <- mkUnaryMinus absQuot

  mkIte sameSign absQuot negQuot

haskellMod :: AST -> AST -> Z3 AST
haskellMod x y = do
  q <- haskellDiv x y
  yTimesDiv <- mkMul [y, q]
  mkSub [x, yTimesDiv]

haskellRem :: AST -> AST -> Z3 AST
haskellRem x y = do
  zero <- mkInteger 0

  absX <- mkAbs x
  absY <- mkAbs y

  r <- mkMod absX absY
  negR <- mkUnaryMinus r
  xIsNeg <- mkLt x zero

  mkIte xIsNeg negR r

-- | Computes the z3 ast for a given expression
astToZ3 :: ScopedExp a -> Maybe (Z3 AST)
astToZ3 (unwrapParens -> expr) = case expr of
  (Var _ (qActName -> Just (Just "GHC.Base", "otherwise"))) ->
    Just mkTrue
  (Var _ (qActScopedName -> Just scopedName)) ->
    -- variable outside arithmetic comparison
    Just $ mkBoolVar =<< mkStringSymbol (scopedVarName $ first void scopedName)
  (App _ (Var _ (qActName -> Just (mModName, name))) arg) ->
    -- application outside arithmetic comparison
    appToZ3 mModName name [arg]
  (InfixApp _ l (qOpActName' -> Just (mModName, name)) r) ->
    -- infix application outside arithmetic comparison
    appToZ3 mModName name [l, r]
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
appToZ3 :: Maybe String -> String -> [ScopedExp a] -> Maybe (Z3 AST)
appToZ3 (Just "GHC.Classes") opName [l, r]
  | Just op <- lookup opName opMap =
      Just $ combineMaybeArithExprs False op l r
  where
    opMap = [("<", mkLt), ("<=", mkLe), (">", mkGt), (">=", mkGe), ("==", mkEq)]
appToZ3 (Just "GHC.Classes") "&&" [l, r] =
  appToZ3 (Just "GHC.List") "and" [List undefined [l, r]]
appToZ3 (Just "GHC.Classes") "||" [l, r] =
  appToZ3 (Just "GHC.List") "or" [List undefined [l, r]]
appToZ3 (Just "GHC.Classes") "/=" [l, r] =
  Just $ mkNot =<< combineMaybeArithExprs False mkEq l r
appToZ3 (Just "GHC.Classes") "not" [unwrapParens -> e] =
  Just $ mkNot =<< fromMaybe (unknownExpressionToAST $ fmap void e) (astToZ3 e)
appToZ3 (Just "GHC.List") "null" [unwrapParens -> ls] =
  Just $ do
    v <- mkIntVar =<< mkStringSymbol (listLengthVarName $ fmap void ls)
    mkEq v =<< mkInteger 0
appToZ3 (Just "Data.Maybe") "isJust" [unwrapParens -> maybeExpr] =
  Just $ isJustAST (fmap void maybeExpr)
appToZ3 (Just "Data.Maybe") "isNothing" [unwrapParens -> maybeExpr] =
  Just $ mkNot =<< isJustAST (fmap void maybeExpr)
appToZ3 (Just "GHC.List") "and" [unwrapParens -> List _ es] =
  (mkAnd <=< sequence) <$> mapM astToZ3 es
appToZ3 (Just "GHC.List") "or" [unwrapParens -> List _ es] =
  (mkOr <=< sequence) <$> mapM astToZ3 es
appToZ3 (Just "GHC.Num") "+" [l, r] =
  Just $ combineMaybeArithExprs False (\a b -> mkAdd [a, b]) l r
appToZ3 (Just "GHC.Num") "-" [l, r] =
  Just $ combineMaybeArithExprs False (\a b -> mkSub [a, b]) l r
appToZ3 (Just "GHC.Num") "*" [l, r] =
  Just $ combineMaybeArithExprs False (\a b -> mkMul [a, b]) l r
appToZ3 (Just "GHC.Real") "/" [l, r] =
  Just $ combineMaybeArithExprs False mkDiv l r
appToZ3 (Just "GHC.Real") "div" [l, r] =
  Just $ combineMaybeArithExprs True haskellDiv l r
appToZ3 (Just "GHC.Real") "quot" [l, r] =
  Just $ combineMaybeArithExprs True haskellQuot l r
appToZ3 (Just "GHC.Real") "mod" [l, r] =
  Just $ combineMaybeArithExprs True haskellMod l r
appToZ3 (Just "GHC.Real") "rem" [l, r] =
  Just $ combineMaybeArithExprs True haskellRem l r
appToZ3 (Just "GHC.List") "length" [unwrapParens -> ls] = Just $ do
  v <- mkIntVar =<< mkStringSymbol (listLengthVarName $ fmap void ls)
  assert =<< mkGe v =<< mkInteger 0
  return v
appToZ3 (Just "Data.List") "sum" [unwrapParens -> List _ es] =
  Just $ mkAdd =<< mapM arithAstToZ3 es
appToZ3 (Just "Data.List") "product" [unwrapParens -> List _ es] =
  Just $ mkMul =<< mapM arithAstToZ3 es
appToZ3 _ _ _ =
  Nothing

-- | Computes the symbolic Boolean AST indicating whether the expression is 'Just'.
isJustAST :: ScopedExp () -> Z3 AST
isJustAST expr =
  mkBoolVar =<< mkStringSymbol (maybePresenceVarName expr)

-- | Represents an unsupported expression as a symbolic Boolean.
unknownExpressionToAST :: ScopedExp () -> Z3 AST
unknownExpressionToAST expr = mkBoolVar =<< mkStringSymbol (show expr)

-- | Computes the z3 ast for a composition of two expressions, abstracting unsupported terms as reals.
combineMaybeArithExprs :: Bool -> (AST -> AST -> Z3 AST) -> ScopedExp a -> ScopedExp a -> Z3 AST
combineMaybeArithExprs onInt f l r = join $ liftM2 f (toZ3 l) (toZ3 r)
  where
    toZ3 v = (if onInt then (mkReal2Int =<<) else id) $ arithAstToZ3 v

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
