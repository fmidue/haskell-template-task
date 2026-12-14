module Haskell.Template.Detection.Maybe (collectIfsWithMaybeChecks) where

import Control.Monad (void)
import Data.Data (Data)
import Data.Generics (everything, everywhere', listify, mkQ, mkT)
import Data.List.Extra (notNull)
import Data.Maybe (listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set (empty, fromList, member, singleton, union)
import Language.Haskell.Exts (
  Alt (..),
  Decl (..),
  Exp (..),
  FieldDecl (..),
  Match (..),
  Module (..),
  ModuleName (..),
  Name (..),
  Pat (..),
  QName (..),
  QOp (..),
  Rhs (..),
  SrcSpanInfo,
 )
import Language.Haskell.Names (NameInfo (..), Scoped (..), symbolModule)

collectIfsWithMaybeChecks :: Module (Scoped SrcSpanInfo) -> [(Exp (Scoped SrcSpanInfo), Exp ())]
collectIfsWithMaybeChecks (Module _ _ _ _ decls) = concat $ mapMaybe process decls
  where
    -- Imports are disregarded as no module (available to the students) exports a 'value'-named symbol.
    -- This also assumes that the modules provided by the lecturer don't expose such a symbol.
    moduleNames =
      Set.fromList (mapMaybe declName decls)
        `Set.union` recordFieldNames decls

    process d = do
      let
        allSymbols = moduleNames `Set.union` allNames d
        freeName n
          | Set.member n allSymbols = freeName (n ++ "'")
          | otherwise = n

      pure $ everything (++) (mkQ [] (maybeToList . exprToIfInfo (freeName "value"))) d
collectIfsWithMaybeChecks _ = []

declName :: Decl a -> Maybe String
declName (FunBind _ ms) = listToMaybe $ map fromMatch ms
  where
    fromMatch (Match _ (Ident _ n) _ _ _) = n
    fromMatch (Match _ (Symbol _ n) _ _ _) = n
    fromMatch (InfixMatch _ _ (Ident _ n) _ _ _) = n
    fromMatch (InfixMatch _ _ (Symbol _ n) _ _ _) = n
declName (PatBind _ (PVar _ pn) _ _) = Just $ fromName pn
  where
    fromName (Ident _ n) = n
    fromName (Symbol _ n) = n
declName _ = Nothing

exprToIfInfo :: String -> Exp (Scoped SrcSpanInfo) -> Maybe (Exp (Scoped SrcSpanInfo), Exp ())
exprToIfInfo valueName expr@(If _ cond t e) = case removeParens cond of
  (App _ fn maybeVal)
    | hasFunctionName maybeMod "isJust" fn -> transform maybeVal t e
    | hasFunctionName maybeMod "isNothing" fn -> transform maybeVal e t
  (InfixApp _ l (QVarOp _ opName) r) -> case getMaybeVal l r of
    Just maybeVal
      | hasName eqMod "==" opName -> transform maybeVal e t
      | hasName eqMod "/=" opName -> transform maybeVal t e
    _ -> Nothing
  _ -> Nothing
  where
    eqMod = Just "GHC.Classes"
    maybeMod = Just "Data.Maybe"
    isNothingExpression e = case removeParens e of
      Con _ vName -> hasName maybeMod "Nothing" vName
      _ -> False

    getMaybeVal l r
      | isNothingExpression l && isNothingExpression r = Nothing
      | isNothingExpression l = Just r
      | isNothingExpression r = Just l
      | otherwise = Nothing

    transform mValExpr j n = case removeParens mValExpr of
      mVal@(Var _ _)
        | hasFromJust mVal j -> Just (expr, asCaseExpression valueName mVal j n)
        | otherwise -> Nothing
      _ -> Nothing
exprToIfInfo _ _ = Nothing

allNames :: Data a => a -> Set String
allNames = everything Set.union $ mkQ Set.empty extract
  where
    extract :: Name (Scoped SrcSpanInfo) -> Set String
    extract (Ident _ n) = Set.singleton n
    extract (Symbol _ n) = Set.singleton n

recordFieldNames :: Data a => a -> Set String
recordFieldNames = everything Set.union $ mkQ Set.empty extract
  where
    extract :: FieldDecl (Scoped SrcSpanInfo) -> Set String
    extract (FieldDecl _ names _) = Set.fromList $ map nameToString names

    nameToString (Ident _ n) = n
    nameToString (Symbol _ n) = n

hasFromJust :: Exp (Scoped SrcSpanInfo) -> Exp (Scoped SrcSpanInfo) -> Bool
hasFromJust mExpr expr = notNull $ listify isFromJustApp expr
  where
    isFromJustApp :: Exp (Scoped SrcSpanInfo) -> Bool
    isFromJustApp (App _ fn maybeVal) =
      hasFunctionName (Just "Data.Maybe") "fromJust" fn && fmap void (removeParens maybeVal) == fmap void mExpr
    isFromJustApp _ = False

asCaseExpression
  :: String
  -> Exp (Scoped SrcSpanInfo)
  -> Exp (Scoped SrcSpanInfo)
  -> Exp (Scoped SrcSpanInfo)
  -> Exp ()
asCaseExpression valueName maybeValue justCase nothingCase =
  Case
    ()
    (void maybeValue)
    [ Alt () (PApp () (UnQual () (Ident () "Nothing")) []) (UnGuardedRhs () $ void nothingCase) Nothing
    , Alt
        ()
        (PApp () (UnQual () (Ident () "Just")) [PVar () (Ident () valueName)])
        (UnGuardedRhs () $ replaceFromJustWithValue valueName maybeValue justCase)
        Nothing
    ]

replaceFromJustWithValue :: String -> Exp (Scoped SrcSpanInfo) -> Exp (Scoped SrcSpanInfo) -> Exp ()
replaceFromJustWithValue valueName maybeValue = void . everywhere' (mkT replace)
  where
    replace :: Exp (Scoped SrcSpanInfo) -> Exp (Scoped SrcSpanInfo)
    replace expr = case removeParens expr of
      App l fn fnBody
        | hasFunctionName (Just "Data.Maybe") "fromJust" fn && fmap void (removeParens fnBody) == fmap void maybeValue ->
            Var l (UnQual l (Ident l valueName))
      _ -> expr

removeParens :: Exp a -> Exp a
removeParens (Paren _ e) = removeParens e
removeParens e = e

-- Recognize a variable used as a function, even when its name is parenthesized.
hasFunctionName :: Maybe String -> String -> Exp (Scoped l) -> Bool
hasFunctionName moduleName functionName function = case removeParens function of
  Var _ qn -> hasName moduleName functionName qn
  _ -> False

hasName :: Maybe String -> String -> QName (Scoped l) -> Bool
hasName mModuleName qName (UnQual scope (Ident _ n)) = n == qName && isGloballyScopedInModule mModuleName scope
hasName mModuleName qName (Qual scope _ (Ident _ n)) = n == qName && isGloballyScopedInModule mModuleName scope
hasName mModuleName qName (UnQual scope (Symbol _ n)) = n == qName && isGloballyScopedInModule mModuleName scope
hasName mModuleName qName (Qual scope _ (Symbol _ n)) = n == qName && isGloballyScopedInModule mModuleName scope
hasName _ _ _ = False

isGloballyScopedInModule :: Maybe String -> Scoped l -> Bool
isGloballyScopedInModule Nothing _ = True
isGloballyScopedInModule (Just modName) (Scoped (GlobalSymbol sym _) _) = symbolModule sym == ModuleName () modName
isGloballyScopedInModule (Just _) _ = False
