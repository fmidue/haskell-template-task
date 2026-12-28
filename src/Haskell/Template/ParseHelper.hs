{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Haskell.Template.ParseHelper (parse, rejectParse, bloc) where

import Data.List.Extra (takeEnd)
import Data.Text.Lazy (pack)
import Language.Haskell.Exts (
  Extension,
  Module,
  ParseMode (..),
  ParseResult (..),
  SrcLoc (..),
  SrcSpanInfo,
  defaultParseMode,
  parseModuleWithMode,
  readExtensions,
 )
import Text.PrettyPrint.Leijen.Text (Doc, text, vcat)

parse
  :: Monad m
  => (forall a. Doc -> m a)
  -> [Extension]
  -> String
  -> m (Module SrcSpanInfo)
parse reject' exts' m = case readExtensions m of
  Nothing -> reject' "cannot parse LANGUAGE pragmas at top of file"
  Just (_, exts) ->
    let parseMode =
          defaultParseMode {
            extensions = exts ++ exts'
            }
    in case parseModuleWithMode parseMode m of
         ParseOk a -> return a
         ParseFailed loc _ ->
           rejectParse reject' m loc

rejectParse :: (Doc -> t) -> String -> SrcLoc -> t
rejectParse reject' m loc =
  let
    (lPre, _) = splitAt (srcLine loc) $ lines m
    lPre' = takeEnd 3 lPre
    tag = replicate (srcColumn loc - 1) '.' ++ "^"
  in
    reject' $
      vcat
        [ "Syntax error (your submission is no Haskell program):"
        , bloc $ lPre' ++ [tag]
        ]

bloc :: [String] -> Doc
bloc codeLines =
  let dash = text $ pack $ '+' : replicate 30 '-'
  in vcat [dash, vcat $ map (text . pack . ("| " ++)) codeLines, dash]
