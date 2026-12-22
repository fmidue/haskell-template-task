{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Haskell.Template.Config (
  FeedbackPhase (..),
  Status (..),
  CaseOfWithMaybeConfig (..),
  TaskConfig (..),
  CodeWorldConfig (..),
  defaultCode,
  defaultTaskConfig,
  processConfig,
  maybeSampleSolution,
  getCodeWorldEditButtonOption,
  getRunButtonOption,
  getCodeWorldPartialRenderButtonOption,
  unsafeTemplateSegment,
  CodeAnalysisConfig (..),
  GhcAnalysisConfig (..),
  HlintAnalysisConfig (..),
  FeedbackConfig (..),
  TemplateConfig (..),
) where

import Control.Monad (guard, unless)
import Data.Aeson (
  FromJSON (..),
  ToJSON (..),
  Value (..),
  withObject,
  (.!=),
  (.:),
  (.:?),
 )
import Data.Aeson.Key (toString)
import qualified Data.Aeson.KeyMap as KM (keys)
import Data.Aeson.Types (Object)
import qualified Data.ByteString.Char8 as BS
import Data.List (groupBy, intercalate, isPrefixOf)
import Data.List.Extra (replace)
import Data.Maybe (fromMaybe)
import qualified Data.String.Interpolate as SI (i)
import qualified Data.Text as T (pack, unpack)
import Data.Text.Lazy (pack)
import Data.Yaml (Parser, decodeEither')
import GHC.Generics (Generic)
import Haskell.Template.Helper (recordFieldNames)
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

defaultCode :: String
defaultCode =
  [SI.i|
rigorousValidation: yes

codeWorldConfig:
  addRunButton: no

codeAnalysisConfig:
  ghcAnalysisConfig:
    ghcErrors: []
    ghcWarnings: []
  hlintAnalysisConfig:
    hlintErrors: []
    hlintSuggestions: []
  detectOpportunitiesToUseCaseOfWithMaybe:
    status: Ignore
  detectOpportunitiesToSimplifyGuards: Ignore

\#\#\#\#\# parameter description:
\# Configuration options are grouped below using the same structure as the
\# YAML configuration above. Fields marked "required" must be specified.
\#
\# rigorousValidation            - also run (at least) all submission tests on the sample solution; required.
\#                                 Enable while configuring a task and disable afterwards to reduce
\#                                 student wait times.
\#
\# templateConfig:
\#   allowAdding                 - allow adding program parts; defaults to true
\#   allowModifying              - allow modifying program parts; defaults to false
\#   allowRemoving               - allow removing program parts; defaults to false
\#
\# codeWorldConfig:
\#   addRunButton                - adds a button to transfer student visible code
\#                                 into the runner on the CodeWorld server; required
\#   addCodeWorldEditButton      - adds a button to transfer student visible code
\#                                 into the editor on the CodeWorld server; defaults to false
\#   addCodeWorldPartialRenderButton - adds a button to transfer student visible code
\#                                     into the CodeWorld runner with preview for
\#                                     code containing 'undefined'; defaults to false
\#
\# configLanguageExtensions      - language extensions available in code and during grading;
\#                                defaults to [NPlusKPatterns, ScopedTypeVariables]
\#
\# codeAnalysisConfig:
\#   maxLineLength               - reject submissions with longer lines; defaults to no limit
\#   ghcAnalysisConfig:
\#     ghcErrors                 - GHC warnings to enforce; required
\#     ghcWarnings               - GHC warnings to provide as hints; required
\#     ghcLimit                  - caps amount of GHC warnings/errors to display; defaults to no cap;
\#                                 applies to warnings/errors individually
\#   hlintAnalysisConfig:
\#     hlintGroups               - extra HLint hint groups to use; defaults to none
\#     hlintRules                - extra HLint hint rules to use; defaults to none
\#     hlintErrors               - HLint hints to enforce; only the first one encountered is displayed;
\#                                 required
\#     hlintSuggestions          - HLint hints to provide as suggestions; required
\#     hlintSuggestionsLimit     - caps amount of HLint suggestions to display; defaults to no cap
\#   detectOpportunitiesToUseCaseOfWithMaybe:
\#     Detect opportunities to use case-of expressions with Maybe values (instead
\#     of using if-expressions); this is part of the phases including linter checks.
\#     status                    - status of the checker; required and one of:
\#                                   Ignore: disable the detection
\#                                   Hint: display opportunities after HLint suggestions but don't reject
\#                                   Reject: reject the submission and show the first detection, but only
\#                                           if HLint reported no errors, and then at that point
\#     offerReplacement          - whether to offer the replacement expression; defaults to false
\#                                 for Ignore and true otherwise; when status is Ignore, it can
\#                                 only be set to false
\#     additionalMessage         - potential message to show; defaults to no message and cannot be
\#                                 set to anything when status is Ignore
\#   detectOpportunitiesToSimplifyGuards - status for guard-checker findings; required and supports
\#                                   Ignore: disable the detection
\#                                   Hint: display opportunities after HLint and
\#                                         detectOpportunitiesToUseCaseOfWithMaybe suggestions but don't reject
\#                                   Reject: reject the submission and show findings (one per guard), but only
\#                                           if HLint and detectOpportunitiesToUseCaseOfWithMaybe reported no
\#                                           errors, and then at that point
\#
\# feedbackConfig:
\#   syntaxCutoff                - last step in the syntax phase (later steps are considered semantics).
\#                                 Possible steps, in order: CodeWidth, Parsing, TemplateMatch,
\#                                 Compilation, GhcErrors, LinterErrors, TestSuite. Defaults to
\#                                 LinterErrors; after TestSuite come GhcWarnings and LinterSuggestions.
\#                                 Parsing uses haskell-src-exts and shows a generic syntax error,
\#                                 not what GHC would produce as syntax error message during Compilation.
\#   disableSemantics            - skip the semantics phase, accepting submissions after passing the syntax phase;
\#                                 defaults to false
\#   provideSampleSolution       - display the sample solution after semantics phase (which must not be disabled);
\#                                 defaults to false;
\#   messageOnCloningSampleSolution
\#                               - potential message for when the submission contains the sample solution
\#                                 (the sample solution is then not provided to clone-detected submissions);
\#                                 defaults to not doing this check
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

data TemplateConfig = TemplateConfig {
  allowAdding :: Bool
  , allowModifying :: Bool
  , allowRemoving :: Bool
  }
  deriving (Generic, Show, ToJSON)

defaultTemplateConfig :: TemplateConfig
defaultTemplateConfig =
  TemplateConfig {
    allowAdding = True
    , allowModifying = False
    , allowRemoving = False
    }

instance FromJSON TemplateConfig where
  parseJSON = withObject "TemplateConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @TemplateConfig) v
    TemplateConfig
      <$> v .:? "allowAdding" .!= allowAdding defaultTemplateConfig
      <*> v .:? "allowModifying" .!= allowModifying defaultTemplateConfig
      <*> v .:? "allowRemoving" .!= allowRemoving defaultTemplateConfig

data CodeWorldConfig = CodeWorldConfig {
  addCodeWorldEditButton :: Bool
  , addRunButton :: Bool
  , addCodeWorldPartialRenderButton :: Bool
  }
  deriving (Generic, Show, ToJSON)

defaultCodeWorldConfig :: CodeWorldConfig
defaultCodeWorldConfig =
  CodeWorldConfig {
    addCodeWorldEditButton = False
    , addRunButton = error "unspecified value for addRunButton"
    , addCodeWorldPartialRenderButton = False
    }

instance FromJSON CodeWorldConfig where
  parseJSON = withObject "CodeWorldConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @CodeWorldConfig) v
    CodeWorldConfig
      <$> v .:? "addCodeWorldEditButton" .!= addCodeWorldEditButton defaultCodeWorldConfig
      <*> v .: "addRunButton"
      <*> v .:? "addCodeWorldPartialRenderButton" .!= addCodeWorldPartialRenderButton defaultCodeWorldConfig

data GhcAnalysisConfig = GhcAnalysisConfig {
  ghcLimit :: Maybe Natural
  , ghcErrors :: [String]
  , ghcWarnings :: [String]
  }
  deriving (Generic, Show, ToJSON)

defaultGhcAnalysisConfig :: GhcAnalysisConfig
defaultGhcAnalysisConfig =
  GhcAnalysisConfig {
    ghcLimit = Nothing
    , ghcErrors = error "unspecified value for ghcErrors"
    , ghcWarnings = error "unspecified value for ghcWarnings"
    }

instance FromJSON GhcAnalysisConfig where
  parseJSON = withObject "GhcAnalysisConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @GhcAnalysisConfig) v
    GhcAnalysisConfig
      <$> v .:? "ghcLimit" .!= ghcLimit defaultGhcAnalysisConfig
      <*> v .: "ghcErrors"
      <*> v .: "ghcWarnings"

data HlintAnalysisConfig = HlintAnalysisConfig {
  hlintSuggestionsLimit :: Maybe Natural
  , hlintErrors :: [String]
  , hlintGroups :: [String]
  , hlintRules :: [String]
  , hlintSuggestions :: [String]
  }
  deriving (Generic, Show, ToJSON)

defaultHlintAnalysisConfig :: HlintAnalysisConfig
defaultHlintAnalysisConfig =
  HlintAnalysisConfig {
    hlintSuggestionsLimit = Nothing
    , hlintErrors = error "unspecified value for hlintErrors"
    , hlintGroups = []
    , hlintRules = []
    , hlintSuggestions = error "unspecified value for hlintSuggestions"
    }

instance FromJSON HlintAnalysisConfig where
  parseJSON = withObject "HlintAnalysisConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @HlintAnalysisConfig) v
    HlintAnalysisConfig
      <$> v .:? "hlintSuggestionsLimit" .!= hlintSuggestionsLimit defaultHlintAnalysisConfig
      <*> v .: "hlintErrors"
      <*> v .:? "hlintGroups" .!= hlintGroups defaultHlintAnalysisConfig
      <*> v .:? "hlintRules" .!= hlintRules defaultHlintAnalysisConfig
      <*> v .: "hlintSuggestions"

data CaseOfWithMaybeConfig = CaseOfWithMaybeConfig {
  status :: Status
  , offerReplacement :: Bool
  , additionalMessage :: Maybe String
  }
  deriving (Generic, Show, ToJSON)

instance FromJSON CaseOfWithMaybeConfig where
  parseJSON = withObject "CaseOfWithMaybeConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @CaseOfWithMaybeConfig) v
    status <- v .:? "status" >>= maybe (fail "There is a required configuration parameter missing.") pure

    let defaultOfferReplacement =
          case status of
            Ignore -> offerReplacement defaultCaseOfWithMaybeConfig
            _ -> True
    CaseOfWithMaybeConfig status
      <$> v .:? "offerReplacement" .!= defaultOfferReplacement
      <*> v .:? "additionalMessage" .!= additionalMessage defaultCaseOfWithMaybeConfig

defaultCaseOfWithMaybeConfig :: CaseOfWithMaybeConfig
defaultCaseOfWithMaybeConfig =
  CaseOfWithMaybeConfig {
    status = error "unspecified value for status"
    , offerReplacement = False
    , additionalMessage = Nothing
    }

data CodeAnalysisConfig = CodeAnalysisConfig {
  ghcAnalysisConfig :: GhcAnalysisConfig
  , hlintAnalysisConfig :: HlintAnalysisConfig
  , detectOpportunitiesToUseCaseOfWithMaybe :: CaseOfWithMaybeConfig
  , detectOpportunitiesToSimplifyGuards :: Status
  , maxLineLength :: Maybe Natural
  }
  deriving (Generic, Show, ToJSON)

defaultCodeAnalysisConfig :: CodeAnalysisConfig
defaultCodeAnalysisConfig =
  CodeAnalysisConfig {
    ghcAnalysisConfig = defaultGhcAnalysisConfig
    , hlintAnalysisConfig = defaultHlintAnalysisConfig
    , detectOpportunitiesToUseCaseOfWithMaybe = defaultCaseOfWithMaybeConfig
    , detectOpportunitiesToSimplifyGuards = error "unspecified value for detectOpportunitiesToSimplifyGuards"
    , maxLineLength = Nothing
    }

instance FromJSON CodeAnalysisConfig where
  parseJSON = withObject "CodeAnalysisConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @CodeAnalysisConfig) v
    CodeAnalysisConfig
      <$> v .: "ghcAnalysisConfig"
      <*> v .: "hlintAnalysisConfig"
      <*> v .: "detectOpportunitiesToUseCaseOfWithMaybe"
      <*> v .: "detectOpportunitiesToSimplifyGuards"
      <*> v .:? "maxLineLength" .!= maxLineLength defaultCodeAnalysisConfig

data FeedbackConfig = FeedbackConfig {
  provideSampleSolution :: Bool
  , messageOnCloningSampleSolution :: Maybe String
  , disableSemantics :: Bool
  , syntaxCutoff :: FeedbackPhase
  }
  deriving (Generic, Show, ToJSON)

defaultFeedbackConfig :: FeedbackConfig
defaultFeedbackConfig =
  FeedbackConfig {
    provideSampleSolution = False
    , messageOnCloningSampleSolution = Nothing
    , disableSemantics = False
    , syntaxCutoff = LinterErrors
    }

instance FromJSON FeedbackConfig where
  parseJSON = withObject "FeedbackConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @FeedbackConfig) v
    FeedbackConfig
      <$> v .:? "provideSampleSolution" .!= provideSampleSolution defaultFeedbackConfig
      <*> v .:? "messageOnCloningSampleSolution" .!= messageOnCloningSampleSolution defaultFeedbackConfig
      <*> v .:? "disableSemantics" .!= disableSemantics defaultFeedbackConfig
      <*> v .:? "syntaxCutoff" .!= syntaxCutoff defaultFeedbackConfig

data TaskConfig = TaskConfig {
  templateConfig :: TemplateConfig
  , codeWorldConfig :: CodeWorldConfig
  , codeAnalysisConfig :: CodeAnalysisConfig
  , configLanguageExtensions :: [Extension]
  , feedbackConfig :: FeedbackConfig
  , rigorousValidation :: Bool
  }
  deriving (Generic, Show, ToJSON)

defaultTaskConfig :: TaskConfig
defaultTaskConfig =
  TaskConfig {
    templateConfig = defaultTemplateConfig
    , codeWorldConfig = defaultCodeWorldConfig
    , codeAnalysisConfig = defaultCodeAnalysisConfig
    , configLanguageExtensions = [EnableExtension NPlusKPatterns, EnableExtension ScopedTypeVariables]
    , feedbackConfig = defaultFeedbackConfig
    , rigorousValidation = error "unspecified value for rigorousValidation"
    }

instance FromJSON TaskConfig where
  parseJSON = withObject "TaskConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @TaskConfig) v
    TaskConfig
      <$> v .:? "templateConfig" .!= defaultTemplateConfig
      <*> v .: "codeWorldConfig"
      <*> v .: "codeAnalysisConfig"
      <*> v .:? "configLanguageExtensions" .!= configLanguageExtensions defaultTaskConfig
      <*> v .:? "feedbackConfig" .!= defaultFeedbackConfig
      <*> v .: "rigorousValidation"

instance FromJSON Extension where
  parseJSON (String ext) = pure $ parseExtension $ T.unpack ext
  parseJSON _ = fail "Expected extension to be a string"

instance ToJSON Extension where
  toJSON ext = String $ T.pack $ prettyExtension ext

rejectUnknownFields :: [String] -> Object -> Parser ()
rejectUnknownFields known obj =
  unless (null unknown)
    $ fail
    $ "Unknown or forbidden fields: " ++ intercalate ", " unknown
  where
    unknown = filter (`notElem` known) $ map toString $ KM.keys obj

string :: String -> Doc
string = text . pack

splitConfigAndModules
  :: Monad m
  => (forall a. Doc -> m a)
  -> String
  -> m (TaskConfig, [String])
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
  let (config, modules) =
        fromMaybe (defaultTaskConfig, []) $
          splitConfigAndModules (const Nothing) task
  snd . fst <$> nameModules Left (configLanguageExtensions config) modules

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
  -> m (TaskConfig, (String, String), [(String, String)])
processConfig reject inform rawConfig = do
  (config, modules) <- splitConfigAndModules reject rawConfig
  inform $ string $ "Parsed the following setting options:\n" ++ show config
  let exts = configLanguageExtensions config
  ((m, s), ms) <- nameModules (reject . string) exts modules
  return (config, (m, s), ms)

{- |
Extract the sample solution if 'provideSampleSolution' is enabled
and 'disableSemantics' is not enabled.
-}
maybeSampleSolution :: String -> Maybe Doc
maybeSampleSolution task = do
  (TaskConfig {feedbackConfig = FeedbackConfig {..}, ..}, modules) <- splitConfigAndModules abort task
  guard $ provideSampleSolution && not disableSemantics
  ((taskName, _), otherModules) <- nameModules abort configLanguageExtensions modules
  sampleSolution <- lookup "SampleSolution" otherModules
  pure $ string $ replace "SampleSolution" taskName sampleSolution
  where
    abort = const Nothing

getCodeWorldOption :: (CodeWorldConfig -> Bool) -> String -> Bool
getCodeWorldOption option s = fromMaybe False mOption
  where
    mOption = option . codeWorldConfig . fst <$> splitConfigAndModules (const Nothing) s

{- |
Extract the value of the `addCodeWorldEditButton` option.
Defaults to `False` if not specified.
Also returns `False` in case the config cannot be read.
-}
getCodeWorldEditButtonOption :: String -> Bool
getCodeWorldEditButtonOption = getCodeWorldOption addCodeWorldEditButton

{- |
Extract the value of the `addRunButton` option.
Defaults to `False` if not specified.
Also returns `False` in case the config cannot be read.
-}
getRunButtonOption :: String -> Bool
getRunButtonOption = getCodeWorldOption addRunButton

{- |
Extract the value of the `addCodeWorldPartialRenderButton` option.
Defaults to `False` if not specified.
Also returns `False` in case the config cannot be read.
-}
getCodeWorldPartialRenderButtonOption :: String -> Bool
getCodeWorldPartialRenderButtonOption = getCodeWorldOption addCodeWorldPartialRenderButton
