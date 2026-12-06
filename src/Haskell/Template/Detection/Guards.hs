{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

module Haskell.Template.Detection.Guards (detectRedundantGuardCondition, Reason (..), Source (..)) where

import Control.Monad (join, liftM2, liftM3, void, (<=<))
import Data.Bifunctor (second)
import Data.List (singleton)
import Data.Maybe (fromJust, fromMaybe, isJust, mapMaybe, maybeToList)
import Haskell.Template.Detection.Helper (
  ScopedExp,
  qActName,
  qActScopedName,
  qOpActName',
  unwrapParens,
 )
import Language.Haskell.Exts (
  Decl (FunBind, PatBind),
  Exp (..),
  GuardedRhs (..),
  Literal (..),
  Match (InfixMatch, Match),
  Module (Module),
  Name (..),
  Pat (PVar),
  Pretty,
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
  mkMod,
  mkMul,
  mkNot,
  mkOr,
  mkRational,
  mkReal2Int,
  mkRealVar,
  mkRem,
  mkStringSymbol,
  mkSub,
  mkTrue,
  mkUnaryMinus,
 )

-- | Reason for a condition being reported
data Reason = Redundant | Unreachable
  deriving (Eq, Ord, Show)

-- | Wrapper for a source location
data Source = forall a. (Pretty a, Show a) => Source a

instance Show Source where
  show (Source e) = show e

data Wrapper a
  = WIdent (Stmt (Scoped SrcSpanInfo)) a
  | WGuards (GuardedRhs (Scoped SrcSpanInfo)) [Wrapper a]
  | WAnd (ScopedExp SrcSpanInfo) [Wrapper a]
  | WOr (ScopedExp SrcSpanInfo) [Wrapper a]
  deriving Functor

-- | Returns the Z3 AST for a given wrapper
wrapperToAST :: Wrapper a -> Z3 AST
wrapperToAST wrapper =
  case wrapperToASTMaybe wrapper of
    Just ast -> ast
    Nothing -> mkBoolVar =<< mkStringSymbol (show (wrapperSource wrapper))
  where
    wrapperToASTMaybe :: Wrapper a -> Maybe (Z3 AST)
    wrapperToASTMaybe (WIdent (Qualifier _ expr) _) =
      case astToZ3 expr of
        [] -> Nothing
        expressions -> Just $ mkAnd =<< mapM snd expressions
    wrapperToASTMaybe (WIdent _ _) = Nothing
    wrapperToASTMaybe (WGuards _ ws) = combineConjunctions ws
    wrapperToASTMaybe (WAnd _ ws) = combineConjunctions ws
    wrapperToASTMaybe (WOr _ ws)
      | all isTransformable ws = Just $ mkOr =<< mapM wrapperToAST ws
      | otherwise = Nothing

    combineConjunctions :: [Wrapper a] -> Maybe (Z3 AST)
    combineConjunctions [] = Just mkTrue
    combineConjunctions ws
      | all isTransformable ws = Just $ mkAnd =<< mapM wrapperToAST ws
      | otherwise = Nothing

    isTransformable :: Wrapper a -> Bool
    isTransformable = isJust . wrapperToASTMaybe

-- | Returns the arguments of the wrapped application
wrapperArguments :: Wrapper a -> [Wrapper a]
wrapperArguments wrapper@(WIdent _ _) = [wrapper]
wrapperArguments (WGuards _ ws) = concatMap wrapperArguments ws
wrapperArguments (WAnd _ ws) = concatMap wrapperArguments ws
wrapperArguments (WOr _ ws) = ws

-- | Fully expands WIdent expressions such that WIdent only holds simple Bool values
expandWrapper :: Wrapper a -> Wrapper a
expandWrapper original@(WIdent (Qualifier _ expr) value) =
  fromMaybe original (unwrap expr)
  where
    wrap condition =
      expandWrapper $ WIdent (Qualifier (ann condition) condition) value

    unwrap source =
      case unwrapParens source of
        InfixApp _ left (qOpActName' -> Just (Just "GHC.Classes", "&&")) right ->
          Just $ WAnd source [wrap left, wrap right]
        InfixApp _ left (qOpActName' -> Just (Just "GHC.Classes", "||")) right ->
          Just $ WOr source [wrap left, wrap right]
        App _ (Var _ (qActName -> Just (Just "GHC.List", "and"))) (unwrapParens -> List _ conditions) ->
          Just $ WAnd source (map wrap conditions)
        App _ (Var _ (qActName -> Just (Just "GHC.List", "or"))) (unwrapParens -> List _ conditions) ->
          Just $ WOr source (map wrap conditions)
        _ -> Nothing
expandWrapper original@(WIdent _ _) = original
expandWrapper (WGuards s es) = WGuards s $ map expandWrapper es
expandWrapper (WAnd s es) = WAnd s $ map expandWrapper es
expandWrapper (WOr s es) = WOr s $ map expandWrapper es

-- | Returns the source ast for a wrapped expression
wrapperSource :: Wrapper a -> Source
wrapperSource (WIdent stmt _) = Source stmt
wrapperSource (WGuards source _) = Source source
wrapperSource (WAnd e _) = Source e
wrapperSource (WOr e _) = Source e

-- | Returns True when given expression represents a truthful value
isWrappedTruthfulExpression :: Wrapper a -> Bool
isWrappedTruthfulExpression
  (WIdent (Qualifier _ (unwrapParens -> Var _ (qActName -> Just (Just "GHC.Base", "otherwise")))) _) = True
isWrappedTruthfulExpression
  (WIdent (Qualifier _ (unwrapParens -> Con _ (qActName -> Just (Just "GHC.Types", "True")))) _) = True
isWrappedTruthfulExpression _ = False

-- | Returns a list of redundant or unreachable guard conditions
checkForRedundancy :: [Wrapper (Stmt (Scoped SrcSpanInfo))] -> IO [(Reason, Source)]
checkForRedundancy [] = pure []
checkForRedundancy guards@(_ : _) = do
  case guards of
    [x] -> do
      isTrue <- prove $ wrapperToAST $ expandWrapper x

      if isTrue
        then return [(Redundant, wrapperSource x)]
        else return []
    xs -> checking (pure []) (map expandWrapper xs)
  where
    checking :: Z3 [AST] -> [Wrapper (Stmt (Scoped SrcSpanInfo))] -> IO [(Reason, Source)]
    checking _ [] = pure []
    checking skippedNegatively (r : remaining) = do
      let
        known' = mkAnd =<< skippedNegatively
        currentGuardNegated = mkNot =<< wrapperToAST r

      results <- do
        guardIsSuperfluous <- prove $ do
          known <- known'
          mkImplies known =<< currentGuardNegated

        if guardIsSuperfluous
          then pure [(Unreachable, wrapperSource r)]
          else do
            wholeDisjunctionIsRedundant <- case r of
              WOr _ _ ->
                prove $ do
                  known <- known'
                  mkImplies known =<< wrapperToAST r
              _ -> pure False

            if wholeDisjunctionIsRedundant
              then pure [(Redundant, wrapperSource r)]
              else flip witherM (wrapperArguments r) $ \c -> do
                isRedundant <- prove $ do
                  known <- known'
                  condition <- wrapperToAST c
                  case r of
                    WOr _ _ -> mkImplies known =<< mkNot condition
                    _ -> mkImplies known condition

                if isRedundant && not (isWrappedTruthfulExpression c)
                  then pure $ Just (Redundant, wrapperSource c)
                  else pure Nothing

      restResults <-
        checking
          ((:) <$> currentGuardNegated <*> skippedNegatively)
          remaining

      return $ results ++ restResults

-- | Returns a list of redundant or unreachable guard conditions per definition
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
  -> [(Name (Scoped SrcSpanInfo), [Wrapper (Stmt (Scoped SrcSpanInfo))])]
extractFromModule (Module _ _ _ _ decls) = concatMap fromDecl decls
  where
    fromDecl (FunBind _ matches) = map fromMatch matches
    fromDecl (PatBind _ (PVar _ name) rhs _) = [(name, fromRhs rhs)]
    fromDecl _ = []

    fromRhs (UnGuardedRhs _ _) = []
    fromRhs (GuardedRhss _ gRhss) = mapMaybe extractGuardQualifiers gRhss

    fromMatch (Match _ name _ rhs _) = (name, fromRhs rhs)
    fromMatch (InfixMatch _ _ name _ rhs _) = (name, fromRhs rhs)
extractFromModule _ = error "Unexpected module type at extractFromModule"

-- | Extracts all guard qualifiers from a guarded rhs.
extractGuardQualifiers
  :: GuardedRhs (Scoped SrcSpanInfo)
  -> Maybe (Wrapper (Stmt (Scoped SrcSpanInfo)))
extractGuardQualifiers g@(GuardedRhs _ statements _) =
  case mapM extractQualifier statements of
    Just [] -> Nothing
    Just [x] -> Just x
    Just xs -> Just $ WGuards g xs
    Nothing -> Nothing
  where
    extractQualifier stmt@(Qualifier _ _) = Just $ WIdent stmt stmt
    extractQualifier _ = Nothing

-- | Returns the z3 variable name representing a scoped variable
scopedVarName :: Show a => (NameInfo a, String) -> String
scopedVarName (scope, name) = show scope ++ "::" ++ name

-- | Returns the z3 variable name representing the length of the list encapsulated in the expression
listVarName :: ScopedExp () -> String
listVarName expr = "::length_" ++ show expr

-- | Computes the z3 ast for a given expression inside an arithmetical expression
arithAstToZ3 :: Show a => ScopedExp a -> Maybe (ScopedExp a, Z3 AST)
arithAstToZ3 (unwrapParens -> expr) =
  (expr,) <$> case unwrapParens expr of
    ( Var
        _
        ( qActScopedName ->
            Just scopedName
          )
      ) -> Just $ mkRealVar =<< mkStringSymbol (scopedVarName scopedName)
    (Lit _ (Int _ value _)) ->
      Just $ mkInteger value
    (Lit _ (Frac _ value _)) ->
      Just $ mkRational value
    (App _ (Var _ (qActName -> Just (mModName, name))) arg) ->
      arithAppToZ3 mModName name [arg]
    (App _ (unwrapParens -> App _ (unwrapParens -> Var _ (qActName -> Just (mModName, name))) arg1) arg2) ->
      arithAppToZ3 mModName name [arg1, arg2]
    (InfixApp _ l (qOpActName' -> Just (mModName, name)) r) ->
      arithAppToZ3 mModName name [l, r]
    (Let _ _ e) ->
      snd <$> arithAstToZ3 e
    (NegApp _ e) ->
      (mkUnaryMinus <=< snd) <$> arithAstToZ3 e
    _ ->
      Nothing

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
  combineMaybeArithExprs True mkDiv l r
arithAppToZ3 (Just "GHC.Real") "mod" [l, r] =
  combineMaybeArithExprs True mkMod l r
arithAppToZ3 (Just "GHC.Real") "rem" [l, r] =
  combineMaybeArithExprs True mkRem l r
arithAppToZ3 (Just "GHC.List") "length" [ls] = Just $ do
  v <- mkIntVar =<< mkStringSymbol (listVarName $ fmap void ls)
  assert =<< mkGe v =<< mkInteger 0
  return v
arithAppToZ3 (Just "Data.List") "sum" [unwrapParens -> List _ es] =
  (mkAdd <=< sequence) <$> mapM (fmap snd . arithAstToZ3) es
arithAppToZ3 (Just "Data.List") "product" [unwrapParens -> List _ es] =
  (mkMul <=< sequence) <$> mapM (fmap snd . arithAstToZ3) es
arithAppToZ3 _ _ _ = Nothing

-- | Computes the z3 ast for a given expression
astToZ3 :: Show a => ScopedExp a -> [(ScopedExp a, Z3 AST)]
astToZ3 (unwrapParens -> expr) = case expr of
  (Var _ (qActName -> Just (Just "GHC.Base", "otherwise"))) ->
    singleton (expr, mkTrue)
  (Var _ (qActScopedName -> Just scopedName)) ->
    -- variable outside arithmetic comparison
    singleton $ (expr,) $ mkBoolVar =<< mkStringSymbol (scopedVarName scopedName)
  (App _ (Var _ (qActName -> Just (mModName, name))) arg) ->
    -- application outside arithmetic comparison
    appToZ3 expr mModName name [arg]
  (InfixApp _ l (qOpActName' -> Just (mModName, name)) r) ->
    -- infix application outside arithmetic comparison
    appToZ3 expr mModName name [l, r]
  (Con _ (qActName -> Just (Just "GHC.Types", "True"))) ->
    -- literal True
    singleton (expr, mkTrue)
  (Con _ (qActName -> Just (Just "GHC.Types", "False"))) ->
    -- literal False
    singleton (expr, mkFalse)
  (If _ cond t e) ->
    map (expr,) $
      liftM3 (\(_, a) (_, b) (_, c) -> join $ liftM3 mkIte a b c) (astToZ3 cond) (astToZ3 t) (astToZ3 e)
  _ -> []

-- | Computes the z3 ast for a given function or operator application
appToZ3 :: Show a => ScopedExp a -> Maybe String -> String -> [ScopedExp a] -> [(ScopedExp a, Z3 AST)]
appToZ3 expr (Just "GHC.Classes") opName [l, r]
  | opName `elem` map fst opMap =
      map (expr,) $ maybeToList $ combineMaybeArithExprs False op l r
  where
    opMap = [("<", mkLt), ("<=", mkLe), (">", mkGt), (">=", mkGe), ("==", mkEq)]
    op = fromJust $ lookup opName opMap
appToZ3 expr (Just "GHC.Classes") "&&" [l, r] =
  appToZ3 expr (Just "GHC.List") "and" [List (ann l) [l, r]]
appToZ3 expr (Just "GHC.Classes") "||" [l, r] =
  appToZ3 expr (Just "GHC.List") "or" [List (ann l) [l, r]]
appToZ3 expr (Just "GHC.Classes") "/=" [l, r] =
  map (expr,) $ maybeToList ((mkNot =<<) <$> combineMaybeArithExprs False mkEq l r)
appToZ3 expr (Just "GHC.Classes") "not" [e] =
  (expr,) . (mkNot <=< snd) <$> astToZ3 e
appToZ3 expr (Just "GHC.List") "null" [ls] =
  singleton $ (expr,) $ do
    v <- mkIntVar =<< mkStringSymbol (listVarName $ fmap void ls)
    mkEq v =<< mkInteger 0
appToZ3 _ (Just "GHC.List") "and" [unwrapParens -> List _ es] =
  concat $ mapM astToZ3 es
appToZ3 expr (Just "GHC.List") "or" [unwrapParens -> List _ es] =
  singleton $ (expr,) $ mkOr =<< mapM (mkAnd <=< (mapM snd . astToZ3)) es
appToZ3 _ _ _ _ =
  []

{- | Computes the z3 ast for a composition of two (arithmetic) expressions.
|
| Only returns `Just` when both expressions are arithmetic expressions.
-}
combineMaybeArithExprs :: Show a => Bool -> (AST -> AST -> Z3 AST) -> ScopedExp a -> ScopedExp a -> Maybe (Z3 AST)
combineMaybeArithExprs onInt f l r = liftM2 (\(_, a) (_, b) -> join $ liftM2 f a b) (toZ3 l) (toZ3 r)
  where
    toZ3 v = second (if onInt then (mkReal2Int =<<) else id) <$> arithAstToZ3 v

-- | Tries to prove if a given proposition in form of a z3 ast is valid. Returns `True` when it's certain.
prove :: Z3 AST -> IO Bool
prove prop = do
  res <- evalZ3 $ do
    p <- prop

    assert =<< mkNot p

    check
  case res of
    Unsat -> pure True
    _ -> pure False
