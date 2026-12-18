{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Haskell.Template.Config (
  FSolutionConfig (..),
  FeedbackPhase (..),
  Status (..),
  FCaseOfWithMaybeConfig (..),
  CaseOfWithMaybeConfig,
  SolutionConfig,
  SolutionConfigOpt,
  defaultCode,
  defaultSolutionConfig,
  addDefaults,
  toSolutionConfigOpt,
  toMaybeSolutionConfig,
  processConfig,
  maybeSampleSolution,
  getCodeWorldEditButtonOption,
  getRunButtonOption,
  getCodeWorldPartialRenderButtonOption,
  unsafeTemplateSegment,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Aeson (
  FromJSON (..),
  ToJSON,
  Value (..),
  defaultOptions,
  genericParseJSON,
  rejectUnknownFields,
 )
import qualified Data.ByteString.Char8 as BS
import Data.Functor.Identity (Identity (..))
import Data.List (groupBy, isPrefixOf)
import Data.List.Extra (replace)
import Data.Maybe (fromMaybe)
import qualified Data.String.Interpolate as SI (i)
import qualified Data.Text as T (pack, unpack)
import Data.Text.Lazy (pack)
import Data.Yaml (ToJSON (..), decodeEither')
import Data.Yaml.Pretty (defConfig, encodePretty, setConfCompare)
import GHC.Generics (Generic)
import Language.Haskell.Exts (
  Extension (..),
  KnownExtension (..),
  Module (..),
  ModuleHead (..),
  ModuleName (..),
  ParseResult (..),
  parseExtension,
  parseFileContentsWithExts,
  prettyExtension,
 )
import Numeric.Natural (Natural)
import Text.PrettyPrint.Leijen.Text (Doc, text)

encode :: ToJSON a => a -> BS.ByteString
encode = encodePretty $ setConfCompare compare defConfig

defaultCode :: String
defaultCode =
  BS.unpack
    ( encode
        ( emptySolutionConfig {
            addRunButton = Just False
            , configGhcErrors = Just []
            , configGhcWarnings = Just []
            , configHlintErrors = Just []
            , configHlintSuggestions = Just []
            , detectOpportunitiesToUseCaseOfWithMaybe =
                Just $
                  CaseOfWithMaybeConfig {
                    status = Just Ignore
                    , offerReplacement = Nothing
                    , additionalMessage = Nothing
                    }
            , detectOpportunitiesToSimplifyGuards = Just Ignore
            , rigorousValidation = Just True
            }
        )
    )
    ++ [SI.i|\#\#\#\#\# parameter description:
\# allowAdding                 - allow adding program parts; defaults to true
\# allowModifying              - allow modifying program parts; defaults to false
\# allowRemoving               - allow removing program parts; defaults to false
\# addCodeWorldEditButton      - adds a button to transfer student visible code
\#                               into the editor on the CodeWorld server; defaults to false
\# addRunButton                - adds a button to transfer student visible code
\#                               into the runner on the CodeWorld server
\# addCodeWorldPartialRenderButton - adds a button to transfer student visible
\#                                   code into the CodeWorld runner with
\#                                   preview for code containing 'undefined'; defaults to false
\# configGhcLimit              - caps amount of GHC warnings/errors to display; defaults to no cap
\# configGhcErrors             - GHC warnings to enforce
\# configGhcWarnings           - GHC warnings to provide as hints
\# configHlintSuggestionsLimit - caps amount of hlint suggestions to display; defaults to no cap
\# configHlintErrors           - hlint hints to enforce; only the first one encountered is displayed
\# configHlintGroups           - hlint extra hint groups to use; defaults to none
\# configHlintRules            - hlint extra hint rules to use; defaults to none
\# configHlintSuggestions      - hlint hints to provide as suggestions
\# configLanguageExtensions    - this sets LanguageExtensions for the hlint linter as well;
\#                               defaults to NPlusKPatterns + ScopedTypeVariables
\#
\# detectOpportunitiesToUseCaseOfWithMaybe - configuration for detection of opportunities to use
\#                                           case-of expressions with Maybe values (instead of if-expressions);
\#                                           this is part of the phase(s) including linter checks
\#    status            - status of the checker; can be one of:
\#                          Ignore: disable the detection
\#                          Hint: display the opportunities (directly after hlint suggestions) but don't reject
\#                          Reject: reject the submission and show the first detection, but only if
\#                                  no errors were reported by hlint, and then at that point
\#    offerReplacement  - whether to offer the replacement expression;
\#                        defaults to true if status is not set to Ignore,
\#                        otherwise is optional but can only be set to false
\#    additionalMessage - potential message to show; defaults to no message,
\#                        and cannot be set to anything if status is set to Ignore
\#
\# detectOpportunitiesToSimplifyGuards - status to use for findings by the guards checker; supports the same options
\#                                       as the status field of detectOpportunitiesToUseCaseOfWithMaybe
\#
\# maxLineLength               - submissions with lines longer than this value are rejected; defaults to no limit
\# syntaxCutoff                - determines the last step in the syntax phase (later steps are considered semantics);
\#                               possible values (and also the order of steps):
\#                                 CodeWidth, Parsing, TemplateMatch, Compilation, GhcErrors, LinterErrors, TestSuite
\#                               default on omission is LinterErrors; steps after TestSuite are (in this order):
\#                                 GhcWarnings, LinterSuggestions
\#                               the Parsing phase uses haskell-src-exts and shows a generic syntax error, not what
\#                               GHC would produce as syntax error message in the Compilation phase
\# disableSemantics            - will prevent the semantics phase (as determined by syntaxCutoff) from running;
\#                               this means a submission will be accepted after passing the syntax phase;
\#                               defaults to false
\# provideSampleSolution       - display provided sample solution to students after semantics feedback;
\#                               defaults to false
\# rigorousValidation          - will run (at least) all tests configured for submissions on the sample solution;
\#                               this should be set while configuring the task and disabled after,
\#                               in order to reduce wait times for students
\# messageOnCloningSampleSolution - compare sample solution with submission and output
\#                                  this message as feedback if the submission contains the sample solution
\#                                  (provideSampleSolution will be ignored if the submission is a clone);
\#                                  default is to skip this
----------
module Solution where
import Prelude

r :: [a] -> [a]
r = undefined

----------
{- You can add additional modules separated by lines of three or more dashes: -}
{-\# LANGUAGE ScopedTypeVariables \#-}
module Test (test) where
import Prelude
{-
If this module is present, Test.test is used to check the submission.
Otherwise, Solution.test is used.

'test' has to be Test.HUnit.Testable, so assertions build with (@?=) will work,
as do plain 'Bool's.
If your test suite comprises more than a single assertion, you should use a list
of named test cases (see (~:)) to provide better feedback.

Example:
-}
import TestHelper (qc)
import TestHarness
import Test.HUnit (Test, (@?=), (~:))

import qualified Solution

test :: [Test]
test =
  ["Test with QuickCheck (random input)" ~:
     qc 5000 $ \\(xs :: [Int]) ->
       Solution.r xs == Prelude.reverse xs
  ]
----------
module SampleSolution where
import Prelude

{-
This module has to provide a sample solution.
The sample solution will be validated the same way a student's submission would,
thus preventing a broken configuration or impossible task.
-}

r :: [a] -> [a]
r = reverse

----------
module SomeHiddenModule where
import Prelude
{- This module is also not shown to the student but is available to the code -}
{-
Also available are the following modules:

  TestHelper   (Import this in Solution or Test)
    (Use either of the following instead of 'quickCheck' to turn a property into a HUnit assertion.)
    qcWithArgs :: Testable prop => Int -> Args -> prop -> Assertion
      (Provide a timeout (in ms) and Arbitrary QuickCheck Args)
    qc'        :: Testable prop => Int -> Int -> prop -> Assertion
      (Provide a timeout (in ms) and a number for 'maxSuccess')
    qc         :: Testable prop => Int -> prop -> Assertion
      (Provide a timeout (in ms))

  TestHarness  (Import this in Test)
    syntaxCheck :: (Module SrcSpanInfo -> Assertion) -> Assertion
    findTopLevelDeclsOf :: String -> Module SrcSpanInfo -> [Decl SrcSpanInfo]
    contains
    ident :: String -> Name SrcSpanInfo -> Bool
      (Used to implement syntax checks. Example usage: see above)

    allowFailures :: Int -> [Test] -> Assertion
      (Detailed output of correct/incorrect Tests in case of failure,
      with the option to allow a fixed number of tests to fail.)
 -}|]

data FeedbackPhase
  = CodeWidth
  | Parsing
  | TemplateMatch
  | Compilation
  | GhcErrors
  | LinterErrors
  | TestSuite
  deriving (Enum, Eq, FromJSON, Generic, Ord, Show, ToJSON)

data Status = Ignore | Hint | Reject
  deriving (Eq, FromJSON, Generic, Show, ToJSON)

data FCaseOfWithMaybeConfig m = CaseOfWithMaybeConfig {
  status :: m Status
  , offerReplacement :: m Bool
  , additionalMessage :: m (Maybe String)
  }
  deriving Generic

type CaseOfWithMaybeConfigOpt = FCaseOfWithMaybeConfig Maybe

deriving instance Show CaseOfWithMaybeConfigOpt
deriving instance ToJSON CaseOfWithMaybeConfigOpt

instance FromJSON CaseOfWithMaybeConfigOpt where
  parseJSON = genericParseJSON defaultOptions {rejectUnknownFields = True}

type CaseOfWithMaybeConfig = FCaseOfWithMaybeConfig Identity

deriving instance Show CaseOfWithMaybeConfig

toCaseOfWithMaybeConfigOpt
  :: CaseOfWithMaybeConfig
  -> CaseOfWithMaybeConfigOpt
toCaseOfWithMaybeConfigOpt CaseOfWithMaybeConfig {..} =
  runIdentity $
    CaseOfWithMaybeConfig
      <$> fmap Just status
      <*> fmap Just offerReplacement
      <*> fmap Just additionalMessage

toMaybeCaseOfWithMaybeConfig
  :: CaseOfWithMaybeConfigOpt
  -> Maybe CaseOfWithMaybeConfig
toMaybeCaseOfWithMaybeConfig CaseOfWithMaybeConfig {..} =
  CaseOfWithMaybeConfig
    <$> fmap Identity status
    <*> fmap Identity offerReplacement
    <*> fmap Identity additionalMessage

combineCaseOfWithMaybeConfigs
  :: CaseOfWithMaybeConfigOpt
  -> CaseOfWithMaybeConfigOpt
  -> CaseOfWithMaybeConfigOpt
combineCaseOfWithMaybeConfigs x y =
  CaseOfWithMaybeConfig {
    status = status x <|> status y
    , -- automatically ignore default values when status was explicitly set to ignore
      offerReplacement = offerReplacement x <|> (if status x == Just Ignore then Just False else offerReplacement y)
    , additionalMessage =
        additionalMessage x <|> (if status x == Just Ignore then Just Nothing else additionalMessage y)
    }

data FSolutionConfig m = SolutionConfig {
  allowAdding :: m Bool
  , allowModifying :: m Bool
  , allowRemoving :: m Bool
  , addCodeWorldEditButton :: m Bool
  , addRunButton :: m Bool
  , addCodeWorldPartialRenderButton :: m Bool
  , configGhcLimit :: m (Maybe Natural)
  , configGhcErrors :: m [String]
  , configGhcWarnings :: m [String]
  , configHlintSuggestionsLimit :: m (Maybe Natural)
  , configHlintErrors :: m [String]
  , configHlintGroups :: m [String]
  , configHlintRules :: m [String]
  , configHlintSuggestions :: m [String]
  , configLanguageExtensions :: m [Extension]
  , detectOpportunitiesToUseCaseOfWithMaybe :: m (FCaseOfWithMaybeConfig m)
  , detectOpportunitiesToSimplifyGuards :: m Status
  , maxLineLength :: m (Maybe Natural)
  , provideSampleSolution :: m Bool
  , messageOnCloningSampleSolution :: m (Maybe String)
  , disableSemantics :: m Bool
  , rigorousValidation :: m Bool
  , syntaxCutoff :: m FeedbackPhase
  }
  deriving Generic

type SolutionConfigOpt = FSolutionConfig Maybe

instance FromJSON Extension where
  parseJSON (String ext) = pure $ parseExtension $ T.unpack ext
  parseJSON _ = fail "Expected extension to be a string"

instance ToJSON Extension where
  toJSON ext = String $ T.pack $ prettyExtension ext

deriving instance Show SolutionConfigOpt
deriving instance ToJSON SolutionConfigOpt

instance FromJSON SolutionConfigOpt where
  parseJSON = genericParseJSON defaultOptions {rejectUnknownFields = True}

type SolutionConfig = FSolutionConfig Identity

deriving instance Show SolutionConfig

emptySolutionConfig :: SolutionConfigOpt
emptySolutionConfig =
  SolutionConfig {
    allowAdding = Nothing
    , allowModifying = Nothing
    , allowRemoving = Nothing
    , addCodeWorldEditButton = Nothing
    , addRunButton = Nothing
    , addCodeWorldPartialRenderButton = Nothing
    , configGhcLimit = Nothing
    , configGhcErrors = Nothing
    , configGhcWarnings = Nothing
    , configHlintSuggestionsLimit = Nothing
    , configHlintErrors = Nothing
    , configHlintGroups = Nothing
    , configHlintRules = Nothing
    , configHlintSuggestions = Nothing
    , configLanguageExtensions = Nothing
    , detectOpportunitiesToUseCaseOfWithMaybe = Nothing
    , detectOpportunitiesToSimplifyGuards = Nothing
    , maxLineLength = Nothing
    , provideSampleSolution = Nothing
    , messageOnCloningSampleSolution = Nothing
    , disableSemantics = Nothing
    , rigorousValidation = Nothing
    , syntaxCutoff = Nothing
    }

defaultSolutionConfig :: SolutionConfigOpt
defaultSolutionConfig =
  SolutionConfig {
    allowAdding = Just True
    , allowModifying = Just False
    , allowRemoving = Just False
    , addCodeWorldEditButton = Just False
    , addRunButton = Nothing
    , addCodeWorldPartialRenderButton = Just False
    , configGhcLimit = Just Nothing
    , configGhcErrors = Nothing
    , configGhcWarnings = Nothing
    , configHlintSuggestionsLimit = Just Nothing
    , configHlintErrors = Nothing
    , configHlintGroups = Just []
    , configHlintRules = Just []
    , configHlintSuggestions = Nothing
    , configLanguageExtensions = Just [EnableExtension NPlusKPatterns, EnableExtension ScopedTypeVariables]
    , detectOpportunitiesToUseCaseOfWithMaybe =
        Just $
          CaseOfWithMaybeConfig {
            status = Nothing
            , offerReplacement = Just True
            , additionalMessage = Just Nothing
            }
    , detectOpportunitiesToSimplifyGuards = Nothing
    , maxLineLength = Just Nothing
    , provideSampleSolution = Just False
    , messageOnCloningSampleSolution = Just Nothing
    , disableSemantics = Just False
    , rigorousValidation = Nothing
    , syntaxCutoff = Just LinterErrors
    }

toSolutionConfigOpt :: SolutionConfig -> SolutionConfigOpt
toSolutionConfigOpt SolutionConfig {..} =
  runIdentity $
    SolutionConfig
      <$> fmap Just allowAdding
      <*> fmap Just allowModifying
      <*> fmap Just allowRemoving
      <*> fmap Just addCodeWorldEditButton
      <*> fmap Just addRunButton
      <*> fmap Just addCodeWorldPartialRenderButton
      <*> fmap Just configGhcLimit
      <*> fmap Just configGhcErrors
      <*> fmap Just configGhcWarnings
      <*> fmap Just configHlintSuggestionsLimit
      <*> fmap Just configHlintErrors
      <*> fmap Just configHlintGroups
      <*> fmap Just configHlintRules
      <*> fmap Just configHlintSuggestions
      <*> fmap Just configLanguageExtensions
      <*> fmap (Just . toCaseOfWithMaybeConfigOpt) detectOpportunitiesToUseCaseOfWithMaybe
      <*> fmap Just detectOpportunitiesToSimplifyGuards
      <*> fmap Just maxLineLength
      <*> fmap Just provideSampleSolution
      <*> fmap Just messageOnCloningSampleSolution
      <*> fmap Just disableSemantics
      <*> fmap Just rigorousValidation
      <*> fmap Just syntaxCutoff

toMaybeSolutionConfig :: SolutionConfigOpt -> Maybe SolutionConfig
toMaybeSolutionConfig SolutionConfig {..} =
  SolutionConfig
    <$> fmap Identity allowAdding
    <*> fmap Identity allowModifying
    <*> fmap Identity allowRemoving
    <*> fmap Identity addCodeWorldEditButton
    <*> fmap Identity addRunButton
    <*> fmap Identity addCodeWorldPartialRenderButton
    <*> fmap Identity configGhcLimit
    <*> fmap Identity configGhcErrors
    <*> fmap Identity configGhcWarnings
    <*> fmap Identity configHlintSuggestionsLimit
    <*> fmap Identity configHlintErrors
    <*> fmap Identity configHlintGroups
    <*> fmap Identity configHlintRules
    <*> fmap Identity configHlintSuggestions
    <*> fmap Identity configLanguageExtensions
    <*> fmap Identity (detectOpportunitiesToUseCaseOfWithMaybe >>= toMaybeCaseOfWithMaybeConfig)
    <*> fmap Identity detectOpportunitiesToSimplifyGuards
    <*> fmap Identity maxLineLength
    <*> fmap Identity provideSampleSolution
    <*> fmap Identity messageOnCloningSampleSolution
    <*> fmap Identity disableSemantics
    <*> fmap Identity rigorousValidation
    <*> fmap Identity syntaxCutoff

combineConfigs :: SolutionConfigOpt -> SolutionConfigOpt -> SolutionConfigOpt
combineConfigs x y =
  SolutionConfig {
    allowAdding = allowAdding x <|> allowAdding y
    , allowModifying = allowModifying x <|> allowModifying y
    , allowRemoving = allowRemoving x <|> allowRemoving y
    , addCodeWorldEditButton = addCodeWorldEditButton x <|> addCodeWorldEditButton y
    , addRunButton = addRunButton x <|> addRunButton y
    , addCodeWorldPartialRenderButton = addCodeWorldPartialRenderButton x <|> addCodeWorldPartialRenderButton y
    , configGhcLimit = configGhcLimit x <|> configGhcLimit y
    , configGhcErrors = configGhcErrors x <|> configGhcErrors y
    , configGhcWarnings = configGhcWarnings x <|> configGhcWarnings y
    , configHlintSuggestionsLimit = configHlintSuggestionsLimit x <|> configHlintSuggestionsLimit y
    , configHlintErrors = configHlintErrors x <|> configHlintErrors y
    , configHlintGroups = configHlintGroups x <|> configHlintGroups y
    , configHlintRules = configHlintRules x <|> configHlintRules y
    , configHlintSuggestions = configHlintSuggestions x <|> configHlintSuggestions y
    , configLanguageExtensions = configLanguageExtensions x <|> configLanguageExtensions y
    , detectOpportunitiesToUseCaseOfWithMaybe =
        combineDetectOpportunitiesToUseCaseOfWithMaybe
          (detectOpportunitiesToUseCaseOfWithMaybe x)
          (detectOpportunitiesToUseCaseOfWithMaybe y)
    , detectOpportunitiesToSimplifyGuards =
        detectOpportunitiesToSimplifyGuards x <|> detectOpportunitiesToSimplifyGuards y
    , maxLineLength = maxLineLength x <|> maxLineLength y
    , provideSampleSolution = provideSampleSolution x <|> provideSampleSolution y
    , messageOnCloningSampleSolution = messageOnCloningSampleSolution x <|> messageOnCloningSampleSolution y
    , disableSemantics = disableSemantics x <|> disableSemantics y
    , rigorousValidation = rigorousValidation x <|> rigorousValidation y
    , syntaxCutoff = syntaxCutoff x <|> syntaxCutoff y
    }
  where
    combineDetectOpportunitiesToUseCaseOfWithMaybe (Just a) (Just b) =
      Just $ combineCaseOfWithMaybeConfigs a b
    combineDetectOpportunitiesToUseCaseOfWithMaybe Nothing b = b
    combineDetectOpportunitiesToUseCaseOfWithMaybe a Nothing = a

addDefaults :: Monad m => (forall a. Doc -> m a) -> SolutionConfigOpt -> m SolutionConfig
addDefaults reject f =
  maybe
    (reject "There is a required configuration parameter missing.")
    return
    $ toMaybeSolutionConfig
    $ combineConfigs f defaultSolutionConfig

string :: String -> Doc
string = text . pack

splitConfigAndModules
  :: Monad m
  => (forall a. Doc -> m a)
  -> String
  -> m (SolutionConfigOpt, [String])
splitConfigAndModules reject configAndModules = case splitModules False configAndModules of
  configJson : rawModules ->
    either
      (reject . string . ("Error while parsing config:\n" <>) . show)
      (return . (,rawModules))
      (decodeEither' $ BS.pack configJson)
  _ -> error "Failed to split task config (invalid config)"

splitModules :: Bool -> String -> [String]
splitModules dropFirst =
  map unlines
    . (if dropFirst then drop 1 else id)
    . splitBy (isPrefixOf "---")
    . lines

splitBy :: (t -> Bool) -> [t] -> [[t]]
splitBy p = dropOdd . groupBy (\l r -> not (p l) && not (p r))
  where
    dropOdd [] = []
    dropOdd [x] = [x]
    dropOdd (x : _ : xs) = x : dropOdd xs

unsafeTemplateSegment :: String -> String
unsafeTemplateSegment task = either id id $ do
  let
    (config, modules) =
      fromMaybe (defaultSolutionConfig, []) $
        splitConfigAndModules (const Nothing) task
    exts = maybe [] (runIdentity . configLanguageExtensions) $ addDefaults (const Nothing) config
  snd . fst <$> nameModules Left exts modules

nameModules
  :: Monad m
  => (forall a. String -> m a)
  -> [Extension]
  -> [String]
  -> m ((String, String), [(String, String)])
nameModules reject exts modules =
  case withNames exts modules of
    ParseFailed _ msg ->
      reject $ "Please contact a tutor sending the following error report:\n" <> msg
    ParseOk [] -> reject "No modules"
    ParseOk (m : ms) -> return (m, ms)

withNames :: [Extension] -> [String] -> ParseResult [(String, String)]
withNames exts mods =
  (`zip` mods) <$> mapM (fmap moduleName . parseFileContentsWithExts exts) mods

moduleName :: Module l -> String
moduleName (Module _ (Just (ModuleHead _ (ModuleName _ n) _ _)) _ _ _) = n
moduleName (Module _ Nothing _ _ _) = "Main"
moduleName _ = error "unsupported module type"

processConfig
  :: Monad m
  => (forall a. Doc -> m a)
  -- ^ display a message and fail
  -> (Doc -> m ())
  -- ^ display a message and continue
  -> String
  -- ^ raw configuration
  -> m (SolutionConfig, (String, String), [(String, String)])
processConfig reject inform rawConfig = do
  (config, modules) <- splitConfigAndModules reject rawConfig
  inform $ string $ "Parsed the following setting options:\n" ++ show config
  completedConfig <- addDefaults reject config
  inform $ string $ "Completed configuration to:\n" ++ show completedConfig
  let exts = runIdentity $ configLanguageExtensions completedConfig
  ((m, s), ms) <- nameModules (reject . string) exts modules
  return (completedConfig, (m, s), ms)

{- |
Extract the sample solution if 'provideSampleSolution' is enabled
and 'disableSemantics' is not enabled.
-}
maybeSampleSolution :: String -> Maybe Doc
maybeSampleSolution task = do
  (config, modules) <- splitConfigAndModules abort task
  SolutionConfig {..} <- addDefaults abort config
  guard $ runIdentity $ (&&) <$> provideSampleSolution <*> fmap not disableSemantics
  let exts = runIdentity configLanguageExtensions
  ((taskName, _), otherModules) <- nameModules abort exts modules
  sampleSolution <- lookup "SampleSolution" otherModules
  pure $ string $ replace "SampleSolution" taskName sampleSolution
  where
    abort = const Nothing

{- |
Extract the value of the `addCodeWorldEditButton` option.
Defaults to `False` if not specified.
Also returns `False` in case the config cannot be read.
-}
getCodeWorldEditButtonOption :: String -> Bool
getCodeWorldEditButtonOption s = fromMaybe False mOption
  where
    mOption = splitConfigAndModules (const Nothing) s >>= addCodeWorldEditButton . fst

{- |
Extract the value of the `addRunButton` option.
Defaults to `False` if not specified.
Also returns `False` in case the config cannot be read.
-}
getRunButtonOption :: String -> Bool
getRunButtonOption s = fromMaybe False mOption
  where
    mOption = splitConfigAndModules (const Nothing) s >>= addRunButton . fst

{- |
Extract the value of the `addCodeWorldPartialRenderButton` option.
Defaults to `False` if not specified.
Also returns `False` in case the config cannot be read.
-}
getCodeWorldPartialRenderButtonOption :: String -> Bool
getCodeWorldPartialRenderButtonOption s = fromMaybe False mOption
  where
    mOption = splitConfigAndModules (const Nothing) s >>= addCodeWorldPartialRenderButton . fst
