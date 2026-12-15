{-# LANGUAGE ViewPatterns #-}

module Haskell.Template.Detection.Helper (
  unwrapParens,
  qName,
  qActName,
  ScopedExp,
  qActScopedName,
  qOpActName',
  hasName,
  getOriginalAnnotation,
  isWrappedTruthyExpression,
) where

import Language.Haskell.Exts (Exp (..), ModuleName (..), Name (..), QName (..), QOp (..))
import Language.Haskell.Names (NameInfo (..), Scoped (..), Symbol (..))

-- | Unwraps an expression from parentheses.
unwrapParens :: Exp a -> Exp a
unwrapParens (Paren _ e) = unwrapParens e
unwrapParens e = e

{- | Returns the name of a (potentially) qualified name.
|
| Returns `Nothing` when `Special` is passed as the argument.
-}
qName :: QName l -> Maybe (Name l)
qName (Qual _ _ n) = Just n
qName (UnQual _ n) = Just n
qName _ = Nothing

{- | Returns the actual name of a (potentially) qualified name together with the module name if under global scope.
|
| Returns `Nothing` when `Special` is passed as the argument.
-}
qActName :: QName (Scoped a) -> Maybe (Maybe String, String)
qActName q = case qName q of
  Just (Ident (globalModName -> mn) n) -> Just (mn, n)
  Just (Symbol (globalModName -> mn) n) -> Just (mn, n)
  Nothing -> Nothing
  where
    globalModName (Scoped (GlobalSymbol (symbolModule -> ModuleName () name) _) _) = Just name
    globalModName _ = Nothing

-- | Shorthand for a scoped expression.
type ScopedExp a = Exp (Scoped a)

{- | Returns the actual name of a (potentially) qualified name together with its scope information.
|
| Returns `Nothing` when `Special` is passed as the argument.
-}
qActScopedName :: QName (Scoped a) -> Maybe (NameInfo a, String)
qActScopedName q = case qName q of
  Just (Ident (Scoped scope _) n) -> Just (scope, n)
  Just (Symbol (Scoped scope _) n) -> Just (scope, n)
  Nothing -> Nothing

{- | Returns the actual name of a (potentially) qualified operator together with the module name if under global scope.
|
| Returns `Nothing` when the operator's name uses `Special` as the constructor.
-}
qOpActName' :: QOp (Scoped a) -> Maybe (Maybe String, String)
qOpActName' (QVarOp _ (qActName -> res)) = res
qOpActName' (QConOp _ (qActName -> res)) = res

-- | Check if a (potentially qualified) name matches a specified name and optionally from a given module.
hasName :: Maybe String -> String -> QName (Scoped l) -> Bool
hasName mModuleName gName (qActName -> Just (modName, name)) = modName == mModuleName && name == gName
hasName _ _ _ = False

-- | Returns the original annotation stored in the Scoped constructor.
getOriginalAnnotation :: Scoped a -> a
getOriginalAnnotation (Scoped _ l) = l

-- | Recognizes `otherwise` and `True` as expressions, including when enclosed in parentheses.
isWrappedTruthyExpression :: ScopedExp a -> Bool
isWrappedTruthyExpression (unwrapParens -> expr) =
  case expr of
    Var _ (qActName -> Just (Just "GHC.Base", "otherwise")) -> True
    Con _ (qActName -> Just (Just "GHC.Types", "True")) -> True
    _ -> False
