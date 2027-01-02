{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Haskell.Template.Config (
  FeedbackPhase (..),
  Status (..),
  ConfigSetting (..),
  CaseOfWithMaybeConfig (..),
  TaskConfig (..),
  RunnerConfig (..),
  defaultCode,
  processConfig,
  maybeSampleSolution,
  getCodeWorldEditButtonOption,
  getRunButtonOption,
  getCodeWorldPartialRenderButtonOption,
  CodeAnalysisConfig (..),
  GhcAnalysisConfig (..),
  HlintAnalysisConfig (..),
  FeedbackConfig (..),
  TemplateConfig (..),
  TaskInstance (..),
  toInstance,
  HaskellConfig (..),
  encodeToYaml,
  defaultHaskellConfig,
) where

import Autolib.Reader (Reader (..), getInput, reading, setInput)
import Autolib.ToDoc (ToDoc (..))
import qualified Autolib.ToDoc as ToDoc (text, vcat)
import Control.Monad (unless)
import Data.Aeson (
  FromJSON (..),
  Options (omitNothingFields),
  ToJSON (..),
  Value (..),
  defaultOptions,
  genericToJSON,
  withObject,
  (.!=),
  (.:),
  (.:!),
 )
import Data.Aeson.Key (Key, toString)
import qualified Data.Aeson.KeyMap as KM (keys)
import Data.Aeson.Types (GToJSON, Object, Zero, emptyObject, parseMaybe)
import qualified Data.ByteString.Char8 as BS
import Data.Functor.Barbie (FunctorB, Rec (..), bmap)
import Data.Functor.Identity (Identity (..), runIdentity)
import Data.List (groupBy, intercalate, intersperse, isPrefixOf)
import Data.List.Extra (replace)
import Data.List.HT (removeEach)
import Data.Maybe (fromJust, isJust)
import qualified Data.String.Interpolate as SI (i)
import qualified Data.Text as T (pack, unpack)
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Text.Lazy (pack)
import Data.Yaml (Parser, decodeEither')
import Data.Yaml.Pretty (defConfig, encodePretty, setConfCompare)
import GHC.Generics (Generic, Rep)
import Haskell.Template.Instances (deriveConfigInstances)
import Haskell.Template.ParseHelper (parse)
import Haskell.Template.TypeHelper (recordFieldNames)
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
import qualified Language.Haskell.Exts as E (Module, SrcSpanInfo)
import Numeric.Natural (Natural)
import Text.PrettyPrint.Leijen.Text (Doc, text)

configExplanation :: String
configExplanation =
  [SI.i|
\#\#\#\#\# parameter description:
\# Configuration options are grouped below using the same structure as the
\# YAML configuration above. Fields marked "required" must be specified.
\#
\# rigorousValidation            - Also run (at least) all submission tests on the sample solution; required.
\#                                 Enable while configuring a task and disable afterwards to reduce
\#                                 student wait times.
\#
\# templateConfig:
\#   allowAdding                 - Allow adding program parts; defaults to yes.
\#   allowModifying              - Allow modifying program parts; defaults to no.
\#   allowRemoving               - Allow removing program parts; defaults to no.
\#
\# runnerConfig:
\#   addRunButton                - Add a button to transfer student visible code
\#                                 into the runner on the CodeWorld server; required.
\#   addCodeWorldEditButton      - Add a button to transfer student visible code
\#                                 into the editor on the CodeWorld server; defaults to no.
\#   addCodeWorldPartialRenderButton - Adds a button to transfer student visible code
\#                                     into the CodeWorld runner with preview for
\#                                     code containing 'undefined'; defaults to no.
\#
\# languageExtensions            - Language extensions available in code and during grading;
\#                                 defaults to [NPlusKPatterns, ScopedTypeVariables].
\# maxLineLength                 - Reject submissions with longer lines; defaults to no limit.
\#
\# codeAnalysisConfig:
\#   ghcAnalysisConfig:
\#     ghcErrors                 - GHC warnings to enforce; required.
\#     ghcWarnings               - GHC warnings to provide as hints; required.
\#     ghcLimit                  - Cap amount of GHC warnings/errors to display; defaults to no cap;
\#                                 applies to warnings/errors individually.
\#   hlintAnalysisConfig:
\#     hlintGroups               - Extra HLint hint groups to use; defaults to none.
\#     hlintRules                - Extra HLint hint rules to use; defaults to none.
\#     hlintErrors               - HLint hints to enforce; only the first one encountered is displayed;
\#                                 required.
\#     hlintSuggestions          - HLint hints to provide as suggestions; required.
\#     hlintSuggestionsLimit     - Cap amount of HLint suggestions to display; defaults to no cap.
\#   detectOpportunitiesToUseCaseOfWithMaybe:
\#     Detect opportunities to use case-of expressions with Maybe values (instead
\#     of using if-expressions); this is part of the phases including linter checks.
\#     status                    - Status of the checker; required and one of:
\#                                   Ignore: disable the detection
\#                                   Hint: display opportunities after HLint suggestions but don't reject
\#                                   Reject: reject the submission and show the first detection, but only
\#                                           if HLint reported no errors, and then at that point
\#     offerReplacement          - Whether to offer the replacement expression; defaults to no
\#                                 for Ignore and yes otherwise; when status is Ignore, it can
\#                                 only be set to no.
\#     additionalMessage         - Potential message to show; defaults to no message and cannot be
\#                                 set to anything when status is Ignore.
\#   detectOpportunitiesToSimplifyGuards
\#                               - Status for guard-checker findings; required and one of:
\#                                   Ignore: disable the detection
\#                                   Hint: display opportunities after HLint and
\#                                         detectOpportunitiesToUseCaseOfWithMaybe suggestions but don't reject
\#                                   Reject: reject the submission and show findings (one per guard), but only
\#                                           if HLint and detectOpportunitiesToUseCaseOfWithMaybe reported no
\#                                           errors, and then at that point
\#
\# feedbackConfig:
\#   syntaxCutoff                - Last step in the syntax phase (later steps are considered semantics).
\#                                 Possible steps, in order: CodeWidth, Parsing, TemplateMatch,
\#                                 Compilation, GhcErrors, LinterErrors, TestSuite. Defaults to
\#                                 LinterErrors; after TestSuite come GhcWarnings and LinterSuggestions.
\#                                 Parsing uses haskell-src-exts and shows a generic syntax error,
\#                                 not what GHC would produce as syntax error message during Compilation.
\#   disableSemantics            - Skip the semantics phase, accepting submissions after passing the syntax phase;
\#                                 defaults to no.
\#   provideSampleSolution       - Display the sample solution after semantics phase (which must not be disabled);
\#                                 defaults to no.
\#   messageOnCloningSampleSolution
\#                               - Potential message for when the submission contains the sample solution
\#                                 (the sample solution is then not provided to clone-detected submissions);
\#                                 defaults to not doing this check.
|]

defaultCode :: String
defaultCode =
  [SI.i|
rigorousValidation: yes

runnerConfig:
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
----------
module Solution where -- must be the first module; can be named arbitrarily or not at all (in which case it is interpreted as Main)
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
Otherwise, Solution.test (subject to module naming above) is used.

'test' has to be Test.HUnit.Testable, so assertions built with (@?=) will work,
as do plain 'Bool's.
If your test suite comprises more than a single assertion, you should use a list
of named test cases (see (~:)) to provide better feedback.

Example (see further below for descriptions of TestHelper and TestHarness):
-}
import TestHelper (qc)
import TestHarness -- not actually used in this example
import Test.HUnit (Test, (@?=), (~:))

import qualified Solution

test :: [Test]
test =
  ["Test with QuickCheck (random input)" ~:
     qc 5000 $ \\(xs :: [Int]) ->
       Solution.r xs == Prelude.reverse xs
  ]
----------
module SampleSolution where -- must be named thus; can appear anywhere after the first module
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
{- This module is also not shown (like Test and SampleSolution) to the student but is available to
all modules specified in the task config and also to student submissions. -}
{-
Also available are the following modules (only some of their API given here):

  TestHelper   (Import this in Test and possibly in Solution.)
    (Use either of the following instead of 'quickCheck' to turn a property into an HUnit assertion.)
    qcWithArgs :: Testable prop => Int -> Args -> prop -> Assertion
      (Provide a timeout (in ms) and arbitrary QuickCheck Args.)
    qc'        :: Testable prop => Int -> Int -> prop -> Assertion
      (Provide a timeout (in ms) and a number for 'maxSuccess'.)
    qc         :: Testable prop => Int -> prop -> Assertion
      (Provide a timeout (in ms).)

  TestHarness  (Import this in Test.)
    syntaxCheck :: (Module SrcSpanInfo -> Assertion) -> Assertion
    findTopLevelDeclsOf :: String -> Module SrcSpanInfo -> [Decl SrcSpanInfo]
    contains :: (Data a, Typeable b) => (b -> Bool) -> a -> Bool
    ident :: String -> Name SrcSpanInfo -> Bool
      (Used to implement syntax checks.)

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
  deriving (Enum, Eq, FromJSON, Generic, Ord, Reader, Show, ToDoc, ToJSON)

data Status = Ignore | Hint | Reject
  deriving (Eq, FromJSON, Generic, Reader, Show, ToDoc, ToJSON)

data ConfigSetting a = ConfigSetting {
  isInjected :: Bool
  , value :: a
  }
  deriving (Generic, Reader, Show, ToDoc)

instance ToJSON a => ToJSON (ConfigSetting a) where
  toJSON = toJSON . value
  omitField = isInjected

data TemplateConfig m = TemplateConfig {
  allowAdding :: m Bool
  , allowModifying :: m Bool
  , allowRemoving :: m Bool
  }
  deriving (FunctorB, Generic)

instance ToJSON (TemplateConfig ConfigSetting) where
  toJSON = configToJSON

instance FromJSON (TemplateConfig ConfigSetting) where
  parseJSON = withObject "TemplateConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @(TemplateConfig ConfigSetting)) v
    TemplateConfig
      <$> withDefault v "allowAdding" True
      <*> withDefault v "allowModifying" False
      <*> withDefault v "allowRemoving" False

data RunnerConfig m = RunnerConfig {
  addRunButton :: m Bool
  , addCodeWorldEditButton :: m Bool
  , addCodeWorldPartialRenderButton :: m Bool
  }
  deriving (FunctorB, Generic)

instance ToJSON (RunnerConfig ConfigSetting) where
  toJSON = configToJSON

instance FromJSON (RunnerConfig ConfigSetting) where
  parseJSON = withObject "RunnerConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @(RunnerConfig ConfigSetting)) v
    RunnerConfig
      <$> withoutDefault v "addRunButton"
      <*> withDefault v "addCodeWorldEditButton" False
      <*> withDefault v "addCodeWorldPartialRenderButton" False

data GhcAnalysisConfig m = GhcAnalysisConfig {
  ghcErrors :: m [String]
  , ghcWarnings :: m [String]
  , ghcLimit :: m (Maybe Natural)
  }
  deriving (FunctorB, Generic)

instance ToJSON (GhcAnalysisConfig ConfigSetting) where
  toJSON = configToJSON

instance FromJSON (GhcAnalysisConfig ConfigSetting) where
  parseJSON = withObject "GhcAnalysisConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @(GhcAnalysisConfig ConfigSetting)) v
    GhcAnalysisConfig
      <$> withoutDefault v "ghcErrors"
      <*> withoutDefault v "ghcWarnings"
      <*> ( withDefault v "ghcLimit" Nothing
              >>= enforceMinValue 1 "ghcLimit must be greater than zero."
          )

data HlintAnalysisConfig m = HlintAnalysisConfig {
  hlintGroups :: m [String]
  , hlintRules :: m [String]
  , hlintErrors :: m [String]
  , hlintSuggestions :: m [String]
  , hlintSuggestionsLimit :: m (Maybe Natural)
  }
  deriving (FunctorB, Generic)

instance ToJSON (HlintAnalysisConfig ConfigSetting) where
  toJSON = configToJSON

instance FromJSON (HlintAnalysisConfig ConfigSetting) where
  parseJSON = withObject "HlintAnalysisConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @(HlintAnalysisConfig ConfigSetting)) v
    HlintAnalysisConfig
      <$> withDefault v "hlintGroups" []
      <*> withDefault v "hlintRules" []
      <*> withoutDefault v "hlintErrors"
      <*> withoutDefault v "hlintSuggestions"
      <*> ( withDefault v "hlintSuggestionsLimit" Nothing
              >>= enforceMinValue 1 "hlintSuggestionsLimit must be greater than zero."
          )

data CaseOfWithMaybeConfig m = CaseOfWithMaybeConfig {
  status :: m Status
  , offerReplacement :: m Bool
  , additionalMessage :: m (Maybe String)
  }
  deriving (FunctorB, Generic)

instance ToJSON (CaseOfWithMaybeConfig ConfigSetting) where
  toJSON = configToJSON

instance FromJSON (CaseOfWithMaybeConfig ConfigSetting) where
  parseJSON = withObject "CaseOfWithMaybeConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @(CaseOfWithMaybeConfig ConfigSetting)) v
    status <- withoutDefault v "status"

    let defaultOfferReplacement =
          case value status of
            Ignore -> False
            _ -> True
    CaseOfWithMaybeConfig status
      <$> withDefault v "offerReplacement" defaultOfferReplacement
      <*> withDefault v "additionalMessage" Nothing

data CodeAnalysisConfig m = CodeAnalysisConfig {
  ghcAnalysisConfig :: GhcAnalysisConfig m
  , hlintAnalysisConfig :: HlintAnalysisConfig m
  , detectOpportunitiesToUseCaseOfWithMaybe :: CaseOfWithMaybeConfig m
  , detectOpportunitiesToSimplifyGuards :: m Status
  }
  deriving (FunctorB, Generic)

instance ToJSON (CodeAnalysisConfig ConfigSetting) where
  toJSON = configToJSON

instance FromJSON (CodeAnalysisConfig ConfigSetting) where
  parseJSON = withObject "CodeAnalysisConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @(CodeAnalysisConfig ConfigSetting)) v
    CodeAnalysisConfig
      <$> v .: "ghcAnalysisConfig"
      <*> v .: "hlintAnalysisConfig"
      <*> v .: "detectOpportunitiesToUseCaseOfWithMaybe"
      <*> withoutDefault v "detectOpportunitiesToSimplifyGuards"

data FeedbackConfig = FeedbackConfig {
  syntaxCutoff :: ConfigSetting FeedbackPhase
  , disableSemantics :: ConfigSetting Bool
  , provideSampleSolution :: ConfigSetting Bool
  , messageOnCloningSampleSolution :: ConfigSetting (Maybe String)
  }
  deriving (Generic, Reader, Show, ToDoc)

instance ToJSON FeedbackConfig where
  toJSON = configToJSON

instance FromJSON FeedbackConfig where
  parseJSON = withObject "FeedbackConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @FeedbackConfig) v
    FeedbackConfig
      <$> withDefault v "syntaxCutoff" LinterErrors
      <*> withDefault v "disableSemantics" False
      <*> withDefault v "provideSampleSolution" False
      <*> withDefault v "messageOnCloningSampleSolution" Nothing

data TaskConfig = TaskConfig {
  rigorousValidation :: ConfigSetting Bool
  , templateConfig :: TemplateConfig ConfigSetting
  , runnerConfig :: RunnerConfig ConfigSetting
  , languageExtensions :: ConfigSetting [Extension]
  , maxLineLength :: ConfigSetting (Maybe Natural)
  , codeAnalysisConfig :: CodeAnalysisConfig ConfigSetting
  , feedbackConfig :: FeedbackConfig
  }
  deriving Generic

instance ToJSON TaskConfig where
  toJSON = configToJSON

instance FromJSON TaskConfig where
  parseJSON = withObject "TaskConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @TaskConfig) v
    TaskConfig
      <$> withoutDefault v "rigorousValidation"
      <*> v .:! "templateConfig" .!= fromEmptyObject
      <*> v .: "runnerConfig"
      <*> withDefault v "languageExtensions" [EnableExtension NPlusKPatterns, EnableExtension ScopedTypeVariables]
      <*> ( withDefault v "maxLineLength" Nothing
              >>= enforceMinValue 40 "maxLineLength must be set to at least 40."
          )
      <*> v .: "codeAnalysisConfig"
      <*> v .:! "feedbackConfig" .!= fromEmptyObject

fromEmptyObject :: FromJSON a => a
fromEmptyObject = fromJust (parseMaybe parseJSON emptyObject)

withDefault :: FromJSON a => Object -> Key -> a -> Parser (ConfigSetting a)
withDefault obj key defaultValue =
  maybe (ConfigSetting True defaultValue) (ConfigSetting False) <$> (obj .:! key)

withoutDefault :: FromJSON a => Object -> Key -> Parser (ConfigSetting a)
withoutDefault obj key = ConfigSetting False <$> (obj .: key)

configToJSON :: (GToJSON Zero (Rep a), Generic a) => a -> Value
configToJSON = genericToJSON defaultOptions {omitNothingFields = True}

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

enforceMinValue
  :: Ord a
  => a
  -> String
  -> ConfigSetting (Maybe a)
  -> Parser (ConfigSetting (Maybe a))
enforceMinValue minimumValue errorMsg setting = do
  unless (maybe True (>= minimumValue) (value setting)) $
    fail errorMsg
  pure setting

data TaskInstance = TaskInstance {
  templateConfiguration :: TemplateConfig Identity
  , codeAnalysisConfiguration :: CodeAnalysisConfig Identity
  , runnerConfiguration :: RunnerConfig Identity
  , extensions :: [Extension]
  , maxAllowedLineLength :: Maybe Natural
  , semanticsAfter :: FeedbackPhase
  , semanticsDisabled :: Bool
  , otherModules :: [(String, String)]
  , taskName :: String
  , initialTask :: String
  , templateMatchAst :: Maybe (E.Module E.SrcSpanInfo)
  , sampleSolutionToProvide :: Maybe String
  , sampleSolutionCloneDetails :: Maybe (E.Module E.SrcSpanInfo, String)
  }
  deriving Generic

$( deriveConfigInstances
     [ ''TemplateConfig
     , ''RunnerConfig
     , ''GhcAnalysisConfig
     , ''HlintAnalysisConfig
     , ''CaseOfWithMaybeConfig
     , ''CodeAnalysisConfig
     ]
     [''ConfigSetting, ''Identity]
 )

deriving instance Show TaskConfig
deriving instance Show TaskInstance

deriving instance Reader TaskConfig
deriving instance Reader TaskInstance

deriving instance ToDoc TaskConfig
deriving instance ToDoc TaskInstance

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
  _ -> reject "Failed to split task config (invalid config)"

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
  (completedConfig, modules) <- splitConfigAndModules reject rawConfig
  inform $ string $ "Effective configuration (including injected defaults):\n" ++ show completedConfig
  let exts = value $ languageExtensions completedConfig
  ((m, s), ms) <- nameModules (reject . string) exts modules
  return (completedConfig, (m, s), ms)

{- | Returns the sample solution to be shown to students.
Uses 'Nothing' when the config didn't configure it to be shown.
-}
maybeSampleSolution :: TaskInstance -> Maybe Doc
maybeSampleSolution TaskInstance {sampleSolutionToProvide} = string <$> sampleSolutionToProvide

-- | Checks whether the edit in CodeWorld button should be shown.
getCodeWorldEditButtonOption :: TaskInstance -> Bool
getCodeWorldEditButtonOption = runIdentity . addCodeWorldEditButton . runnerConfiguration

-- | Checks whether the run in CodeWorld button should be shown.
getRunButtonOption :: TaskInstance -> Bool
getRunButtonOption = runIdentity . addRunButton . runnerConfiguration

-- | Checks whether the partial render in CodeWorld button should be shown.
getCodeWorldPartialRenderButtonOption :: TaskInstance -> Bool
getCodeWorldPartialRenderButtonOption = runIdentity . addCodeWorldPartialRenderButton . runnerConfiguration

-- | Turns a valid config into an instance
toInstance :: HaskellConfig -> TaskInstance
toInstance (HaskellConfig (taskConfig, (taskName, initialTask), otherModules)) =
  TaskInstance {
    templateConfiguration = bmap (Identity . value) $ templateConfig taskConfig
    , codeAnalysisConfiguration = bmap (Identity . value) $ codeAnalysisConfig taskConfig
    , runnerConfiguration = bmap (Identity . value) $ runnerConfig taskConfig
    , extensions = value $ languageExtensions taskConfig
    , maxAllowedLineLength = value $ maxLineLength taskConfig
    , semanticsAfter = value $ syntaxCutoff feedback
    , semanticsDisabled = value $ disableSemantics feedback
    , otherModules = remainingModules
    , taskName
    , initialTask
    , templateMatchAst =
        if shouldKeepTemplateAst
          then Just parsedTemplateMatchAst
          else Nothing
    , sampleSolutionToProvide =
        if shouldProvideSampleSolution
          then Just renamedSampleSolution
          else Nothing
    , sampleSolutionCloneDetails =
        if shouldDetectSampleSolutionClone
          then Just (parsedSampleSolutionAst, fromJust $ value $ messageOnCloningSampleSolution feedback)
          else Nothing
    }
  where
    (sampleSolution, remainingModules) =
      fromJust $
        lookup
          "SampleSolution"
          [(name, (m, ms)) | ((name, m), ms) <- removeEach otherModules]
    renamedSampleSolution = replace "SampleSolution" taskName sampleSolution
    parsedSampleSolutionAst =
      fromJust $
        parse
          (fail . show)
          (value $ languageExtensions taskConfig)
          renamedSampleSolution
    parsedTemplateMatchAst =
      fromJust $
        parse
          (fail . show)
          (value $ languageExtensions taskConfig)
          initialTask
    shouldProvideSampleSolution =
      value (provideSampleSolution feedback)
        && not (value $ disableSemantics feedback)
    shouldDetectSampleSolutionClone =
      isJust (value $ messageOnCloningSampleSolution feedback)
        && not (value $ disableSemantics feedback)
    shouldKeepTemplateAst =
      value (syntaxCutoff feedback) >= TemplateMatch
        || not (value $ disableSemantics feedback)
    feedback = feedbackConfig taskConfig

newtype HaskellConfig = HaskellConfig (TaskConfig, (String, String), [(String, String)])
  deriving (Generic, Show)

instance Reader HaskellConfig where
  atomic_readerPrec _ = do
    cs <- getInput
    setInput ""
    configWithModules <- processConfig (fail . show) (const $ pure ()) cs
    return $ HaskellConfig configWithModules

instance ToDoc HaskellConfig where
  toDocPrec _ (HaskellConfig (config, (_, template), modules)) =
    ToDoc.vcat
      $ intersperse (ToDoc.text $ replicate 3 '-')
      $ [ ToDoc.text (encodeToYaml config) <> ToDoc.text configExplanation
        , ToDoc.text template
        ]
        ++ map (ToDoc.text . snd) modules

encodeToYaml :: ToJSON a => a -> String
encodeToYaml = T.unpack . decodeUtf8Lenient . encodePretty (setConfCompare compare defConfig)

defaultHaskellConfig :: HaskellConfig
defaultHaskellConfig = reading defaultCode
