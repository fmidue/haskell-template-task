{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}

module Haskell.Template.TaskSpec where

import qualified Data.ByteString.Char8 as BS (unpack)
import qualified Data.String.Interpolate as SI (i, __i)
import qualified Text.PrettyPrint.Leijen.Text as PP

import Haskell.Template.Task (getHlintFeedback, grade, rejectHint)

import Control.Arrow ((+++))
import Control.Monad.Catch (
  Exception,
  MonadCatch (..),
  MonadThrow (..),
 )
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Writer (runWriterT, tell)
import Data.Functor.Identity (Identity (..))
import Data.List (intercalate, isPrefixOf)
import Data.List.Extra (split)
import Data.Maybe (fromJust)
import Data.Text.Lazy (unpack)
import Data.Yaml (encode)
import Haskell.Template.Config (
  FCaseOfWithMaybeConfig (..),
  FSolutionConfig (..),
  SolutionConfig,
  Status (..),
  defaultCode,
  defaultSolutionConfig,
  toMaybeSolutionConfig,
  toSolutionConfigOpt,
 )
import System.Directory (
  getTemporaryDirectory,
  setCurrentDirectory,
 )
import System.FilePath ((</>))
import System.IO.Temp (withTempDirectory)
import Test.Hspec

newtype CustomException = CustomException PP.Doc
  deriving Show

instance Exception CustomException

baseConfig :: SolutionConfig
baseConfig =
  fromJust $
    toMaybeSolutionConfig
      ( defaultSolutionConfig {
          addRunButton = Just False
          , configGhcErrors = Just []
          , configGhcWarnings = Just []
          , configHlintErrors = Just []
          , configHlintSuggestions = Just []
          , detectOpportunitiesToUseCaseOfWithMaybe =
              Just $
                CaseOfWithMaybeConfig {
                  status = Just Hint
                  , offerReplacement = Just True
                  , additionalMessage = Just Nothing
                  }
          , detectOpportunitiesToSimplifyGuards = Just Hint
          , provideSampleSolution = Just True
          , rigorousValidation = Just True
          }
      )

withHlintSuggestions :: Monad m => FSolutionConfig m -> [String] -> FSolutionConfig m
withHlintSuggestions config xs = config {configHlintSuggestions = return xs}

withHlintErrors :: Monad m => FSolutionConfig m -> [String] -> FSolutionConfig m
withHlintErrors config xs = config {configHlintErrors = return xs}

withHlintRules :: Monad m => FSolutionConfig m -> [String] -> FSolutionConfig m
withHlintRules config xs = config {configHlintRules = return xs}

baseConfigString :: String
baseConfigString =
  toCode baseConfig . drop 1
    $ map unlines
    $ split ("---" `isPrefixOf`)
    $ lines defaultCode

spec :: Spec
spec = do
  describe "hlintFeedback" $ do
    it "accepts code without warnings/errors" $
      hlintIO baseConfig noError errorP configHlintErrors `shouldReturn` []
    it "returns specified warnings" $
      hlintIO idSuggestion useId infoP configHlintSuggestions
        `shouldReturn` [Right "Warning: Redundant id"]
    it "returns specified errors" $
      hlintIO idError useId errorP configHlintErrors `shouldReturn` [Left "Warning: Redundant id"]
    it "returns no errors if specified warnings only" $
      hlintIO idSuggestion useId errorP configHlintErrors `shouldReturn` []
    it "returns no warnings if specified errors only" $
      hlintIO idError useId infoP configHlintSuggestions `shouldReturn` []
    it "returns specified custom warnings" $
      hlintIO dilatedError useDilated errorP configHlintErrors
        `shouldReturn` [Left "Warning: Use dilated"]
    it "returns specified custom warnings with name" $
      hlintIO dilatedNamed useDilated errorP configHlintErrors
        `shouldReturn` [Left "Warning: Do not use scaled"]
    it "allows specifying fixity" $
      hlintIO dilatedWithFixity useDilated errorP configHlintErrors
        `shouldReturn` [Left "Warning: Use dilated"]
  describe "grade" $ do
    it "is running" $
      gradeIO baseConfigString useImport `shouldReturn` ""
    it "allows syntaxCheck" $
      gradeIO (withSyntaxCheck True) useImport `shouldReturn` ""
    it "errors out on failing syntaxCheck" $
      exceptionToString (gradeIO (withSyntaxCheck False) useImport)
        `shouldReturn` [SI.__i|
          \#\#\# Failure in: 'r' does not use 'reverse'?
          expected: False
           but got: True
          |]
          ++ "\n"
    it "returns specified warnings" $
      exceptionToString (gradeIO withHlintError useId)
        `shouldReturn` [SI.__i|
         Main.hs:3:9-12: Warning: Redundant id
         Found:
           id x
         Perhaps:
           x
         |]
          ++ '\n'
          : rejectLine
    it "fails with forbidden warnings" $
      exceptionToString (gradeIO (toCode incompletePattern [useImport, tests]) useImport)
        `shouldReturn` [SI.__i|
         Solution.hs:5:1: error: [GHC-62161] [-Wincomplete-patterns (in -Wextra), Werror=incomplete-patterns]
             Pattern match(es) are non-exhaustive
             In an equation for ‘incomplete’:
                 Patterns of type ‘[a]’ not matched: (_:_)

         Solution.hs:6:1: error: [GHC-62161] [-Wincomplete-patterns (in -Wextra), Werror=incomplete-patterns]
             Pattern match(es) are non-exhaustive
             In an equation for ‘incomplete2’:
                 Patterns of type ‘[a]’ not matched: []
         |]
          ++ rejectLine
    it "adds additional message when trying to pattern-match with variable occurring multiple times" $
      exceptionToString (gradeIO baseConfigString patternWithDuplicateVariable)
        `shouldReturn` [SI.__i|
         Solution.hs:4:4: error: [GHC-10498]
             • Conflicting definitions for ‘x’
               Bound at: Solution.hs:4:4
                         Solution.hs:4:6
             • In an equation for ‘r’
             • Are you using pattern-matching with a pattern containing a variable with multiple occurrences?
         |]
          ++ "\n"
    it "adds additional message when trying to use Prolog cons operator" $
      exceptionToString (gradeIO baseConfigString prologListCons)
        `shouldReturn` [SI.__i|
         Solution.hs:4:15: error: [GHC-83865]
             • Couldn't match expected type ‘Bool’ with actual type ‘[a]’
             • In the expression: xs
               In a stmt of a list comprehension: xs
               In the expression: [x | xs]
             • Relevant bindings include
                 xs :: [a] (bound at Solution.hs:4:6)
                 x :: a (bound at Solution.hs:4:4)
                 r :: [a] -> [a] (bound at Solution.hs:4:1)
             • Are you trying to use '|' as a list constructor instead of ':'?
         |]
          ++ "\n"
    context "when submission is successful" $ do
      it "returns True and the configured custom message if a sample solution clone is submitted" $
        gradeIOWithRes withCloneMessage useImport `shouldReturn` (True, cloneMessage)
      it "returns False and no additional message if a clone is submitted, but the option is not set" $
        gradeIOWithRes baseConfigString useImport `shouldReturn` (False, "")
      it "returns False and no additional message if option is set, but submission is no clone" $
        gradeIOWithRes withCloneMessage noClone `shouldReturn` (False, "")
  where
    rejectLine = '\n' : '\n' : render rejectHint
    exceptionToString f = catch f (\(CustomException x) -> pure $ render x)
    withHlintError = toCode idError [useId]
    useImport =
      [SI.__i|
      module Solution where
      import Prelude
      r :: [a] -> [a]
      r = reverse
      incomplete [] = undefined
      incomplete2 (_:_) = undefined
      |]
    noClone =
      [SI.__i|
      module Solution where
      import Prelude
      r :: [a] -> [a]
      r [] = []
      r (x:xs) = reverse xs ++ [x]
      |]
    patternWithDuplicateVariable =
      [SI.__i|
      module Solution where
      import Prelude
      r :: [a] -> [a]
      r (x:x:xs) = xs
      |]
    prologListCons =
      [SI.__i|
      module Solution where
      import Prelude
      r :: [a] -> [a]
      r (x:xs) = [x|xs]
      |]
    baseConfigSections = split ("---" `isPrefixOf`) $ lines baseConfigString
    withCloneMessage = toCode cloneMessageSetting $ map unlines $ drop 1 baseConfigSections
    withSyntaxCheck withReverse =
      unlines
        $ intercalate ["-------"]
        $ take 2 baseConfigSections
          ++ [syntaxCheck withReverse]
          : drop 3 baseConfigSections
    tests = case drop 2 baseConfigSections of
      t : _ -> unlines t
      _ -> error "should not occur"
    syntaxCheck :: Bool -> String
    syntaxCheck withReverse =
      [SI.__i|
      module Test (test) where
      import Prelude
      import Test.HUnit ((~:),(@?=), Test)
      import TestHarness
      test :: [Test]
      test = [
        "'r' does #{negateString}use 'reverse'?" ~:
          syntaxCheck $ \\code ->
            contains (ident "reverse") (findTopLevelDeclsOf "r" code) @?= #{withReverse}
        ]
      |]
      where
        negateString
          | withReverse = "" :: String
          | otherwise = "not "
    incompletePattern =
      baseConfig {
        configGhcErrors = pure ["incomplete-patterns"]
        }
    idSuggestion =
      baseConfig
        `withHlintSuggestions` ["Redundant id"]
        `withHlintErrors` []
    idError =
      baseConfig
        `withHlintErrors` ["Redundant id"]
        `withHlintSuggestions` []
    dilatedError =
      baseConfig
        `withHlintErrors` ["Use dilated"]
        `withHlintRules` ["warn: {lhs: scaled x x, rhs: dilated x}"]
    dilatedNamed =
      baseConfig
        `withHlintErrors` ["Do not use scaled"]
        `withHlintRules` ["warn: {lhs: scaled x x, rhs: dilated x, name: Do not use scaled}"]
    dilatedWithFixity =
      baseConfig
        `withHlintErrors` ["Use dilated"]
        `withHlintRules` ["fixity: infixr 0 &", "warn: {lhs: scaled x x, rhs: dilated x}"]
    cloneMessageSetting =
      baseConfig {
        messageOnCloningSampleSolution = pure $ Just cloneMessage
        }
    cloneMessage = "Clone found"

toCode :: SolutionConfig -> [String] -> String
toCode config programs = intercalate "\n----\n" $ configText : programs
  where
    configText = BS.unpack . encode $ toSolutionConfigOpt config

gradeIO :: String -> String -> IO String
gradeIO task submission = snd <$> gradeIOWithRes task submission

gradeIOWithRes :: String -> String -> IO (Bool, String)
gradeIOWithRes task submission = do
  tmp <- getTemporaryDirectory
  withTempDirectory tmp "Grade-test" $ \dir -> do
    setCurrentDirectory dir
    runWriterT $
      grade
        id
        id
        (throwM . CustomException)
        (tell . show)
        dir
        task
        submission

hlintIO
  :: SolutionConfig
  -> String
  -> (PP.Doc -> IO (Either String String))
  -> (SolutionConfig -> Identity [String])
  -> IO [Either String String]
hlintIO config@SolutionConfig {..} content display selectHints = do
  tmp <- liftIO getTemporaryDirectory
  withTempDirectory tmp "Template-test" $ \dir -> do
    setCurrentDirectory dir
    let file = dir </> "Main.hs"
    writeFile file content
    feedback <-
      getHlintFeedback
        display
        tmp
        file
        (runIdentity configLanguageExtensions)
        (runIdentity configHlintGroups)
        (runIdentity configHlintRules)
        (runIdentity configHlintSuggestionsLimit)
        (runIdentity $ selectHints config)
    return $ (repackStrings +++ repackStrings) <$> feedback
  where
    repackStrings x =
      let xs = filterWarnings $ lines x
      in case xs of
           [] -> x
           y : _ -> y
    filterWarnings = filter (not . null) . fmap compactWarnings
    compactWarnings s@('W' : 'a' : 'r' : 'n' : 'i' : 'n' : 'g' : ':' : _) = firstLineOf s
    compactWarnings (_ : ys) = compactWarnings ys
    compactWarnings [] = []
    firstLineOf ('\\' : 'n' : _) = []
    firstLineOf (y : ys) = y : firstLineOf ys
    firstLineOf [] = []

render :: PP.Doc -> String
render = unpack . PP.displayT . PP.renderPretty 1.0 100

errorP :: PP.Doc -> IO (Either String b)
errorP = return . Left . render

infoP :: PP.Doc -> IO (Either a String)
infoP = return . Right . render

noError :: String
noError =
  [SI.i|
foo :: Int -> Int
foo = id|]

useId :: String
useId =
  [SI.i|
foo :: Int -> Int
foo x = id x|]

useDilated :: String
useDilated =
  [SI.i|
foo :: Double -> Picture
foo x = scaled x x|]
