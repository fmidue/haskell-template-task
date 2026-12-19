{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Haskell.Template.Config (
  FeedbackPhase (..),
  Status (..),
  CaseOfWithMaybeConfig (..),
  SolutionConfig (..),
  CodeWorldConfig (..),
  defaultCode,
  defaultSolutionConfig,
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
  object,
  withObject,
  (.!=),
  (.:),
  (.:?),
  (.=),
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
\# Configuration for allowed changes to template parts.
templateConfig:
  \# Allow adding program parts; defaults to true.
  allowAdding: true
  \# Allow modifying program parts; defaults to false.
  allowModifying: false
  \# Allow removing program parts; defaults to false.
  allowRemoving: false

\# Configuration for buttons on the CodeWorld server.
codeWorldConfig:
  \# Adds a button to transfer student visible code into the editor on the
  \# CodeWorld server; defaults to false.
  addCodeWorldEditButton: false
  \# Adds a button to transfer student visible code into the runner on the
  \# CodeWorld server; must be specified.
  addRunButton: false
  \# Adds a button to transfer student visible code into the CodeWorld runner
  \# with preview for code containing 'undefined'; defaults to false.
  addCodeWorldPartialRenderButton: false

\# Configuration for compiler, linter, and code analysis.
codeAnalysisConfig:
  \# Configuration for GHC warnings and errors.
  ghcConfig:
    \# Caps amount of GHC warnings/errors to display; defaults to no cap.
    limit: null
    \# GHC warnings to enforce; must be specified.
    errors: []
    \# GHC warnings to provide as hints; must be specified.
    warnings: []
  \# Configuration for HLint errors, suggestions, and hints.
  hlintConfig:
    \# Caps amount of hlint suggestions to display; defaults to no cap.
    limit: null
    \# Hlint hints to enforce; only the first one encountered is displayed;
    \# must be specified.
    errors: []
    \# Hlint extra hint groups to use; defaults to none.
    groups: []
    \# Hlint extra hint rules to use; defaults to none.
    rules: []
    \# Hlint hints to provide as suggestions; must be specified.
    suggestions: []
  \# Configuration for detection of opportunities to use case-of expressions
  \# with Maybe values (instead of if-expressions); this is part of the phase(s)
  \# including linter checks.
  detectOpportunitiesToUseCaseOfWithMaybe:
    \# Status of the checker; must be specified and can be one of:
    \#   Ignore: disable the detection.
    \#   Hint: display the opportunities (directly after hlint suggestions) but don't reject.
    \#   Reject: reject the submission and show the first detection, but only if
    \#           no errors were reported by hlint, and then at that point.
    status: Ignore
    \# Whether to offer the replacement expression;
    \# defaults to true if status is not set to Ignore, otherwise is optional
    \# but can only be set to false.
    offerReplacement: False
    \# Potential message to show; defaults to no message, and cannot be set to
    \# anything if status is set to Ignore.
    additionalMessage: null
  \# Status to use for findings by the guards checker; supports the same
  \# options as the status field above.
  detectOpportunitiesToSimplifyGuards: Ignore
  \# Submissions with lines longer than this value are rejected; defaults to no limit.
  maxLineLength: null

\# This sets LanguageExtensions for the hlint linter as well; defaults to
\# NPlusKPatterns + ScopedTypeVariables.
configLanguageExtensions:
  - NPlusKPatterns
  - ScopedTypeVariables

\# Configuration for feedback and validation.
feedbackConfig:
  \# Display provided sample solution to students after semantics feedback;
  \# defaults to false.
  provideSampleSolution: false
  \# Compare sample solution with submission and output this message as
  \# feedback if the submission contains the sample solution (the sample
  \# solution will not be provided if the submission is a clone); default is
  \# to skip this.
  messageOnCloningSampleSolution: null
  \# Will prevent the semantics phase (as determined by the syntax cutoff) from
  \# running; this means a submission will be accepted after passing the syntax
  \# phase; defaults to false.
  disableSemantics: false
  \# Will run (at least) all tests configured for submissions on the sample
  \# solution; this should be set while configuring the task and disabled after,
  \# in order to reduce wait times for students.
  rigorousValidation: True
  \# Determines the last step in the syntax phase (later steps are considered
  \# semantics); possible values (and also the order of steps):
  \# CodeWidth, Parsing, TemplateMatch, Compilation, GhcErrors, LinterErrors,
  \# TestSuite. Default on omission is LinterErrors; steps after TestSuite are
  \# (in this order): GhcWarnings, LinterSuggestions. The Parsing phase uses
  \# haskell-src-exts and shows a generic syntax error, not what GHC would
  \# produce as syntax error message in the Compilation phase
  syntaxCutoff: LinterErrors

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
    rejectUnknownFields ["allowAdding", "allowModifying", "allowRemoving"] v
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

-- | This config also contains default values for fields that are required during parsing
defaultCodeWorldConfig :: CodeWorldConfig
defaultCodeWorldConfig =
  CodeWorldConfig {
    addCodeWorldEditButton = False
    , addRunButton = False
    , addCodeWorldPartialRenderButton = False
    }

instance FromJSON CodeWorldConfig where
  parseJSON = withObject "CodeWorldConfig" $ \v -> do
    rejectUnknownFields ["addCodeWorldEditButton", "addRunButton", "addCodeWorldPartialRenderButton"] v
    CodeWorldConfig
      <$> v .:? "addCodeWorldEditButton" .!= addCodeWorldEditButton defaultCodeWorldConfig
      <*> v .: "addRunButton"
      <*> v .:? "addCodeWorldPartialRenderButton" .!= addCodeWorldPartialRenderButton defaultCodeWorldConfig

data GhcAnalysisConfig = GhcAnalysisConfig {
  configGhcLimit :: Maybe Natural
  , configGhcErrors :: [String]
  , configGhcWarnings :: [String]
  }
  deriving (Generic, Show)

instance ToJSON GhcAnalysisConfig where
  toJSON GhcAnalysisConfig {..} =
    object
      [ "limit" .= configGhcLimit
      , "errors" .= configGhcErrors
      , "warnings" .= configGhcWarnings
      ]

-- | This config also contains default values for fields that are required during parsing
defaultGhcAnalysisConfig :: GhcAnalysisConfig
defaultGhcAnalysisConfig =
  GhcAnalysisConfig {
    configGhcLimit = Nothing
    , configGhcErrors = []
    , configGhcWarnings = []
    }

instance FromJSON GhcAnalysisConfig where
  parseJSON = withObject "GhcAnalysisConfig" $ \v -> do
    rejectUnknownFields ["limit", "errors", "warnings"] v
    GhcAnalysisConfig
      <$> v .:? "limit" .!= configGhcLimit defaultGhcAnalysisConfig
      <*> v .: "errors"
      <*> v .: "warnings"

data HlintAnalysisConfig = HlintAnalysisConfig {
  configHlintSuggestionsLimit :: Maybe Natural
  , configHlintErrors :: [String]
  , configHlintGroups :: [String]
  , configHlintRules :: [String]
  , configHlintSuggestions :: [String]
  }
  deriving (Generic, Show)

instance ToJSON HlintAnalysisConfig where
  toJSON HlintAnalysisConfig {..} =
    object
      [ "limit" .= configHlintSuggestionsLimit
      , "errors" .= configHlintErrors
      , "groups" .= configHlintGroups
      , "rules" .= configHlintRules
      , "suggestions" .= configHlintSuggestions
      ]

-- | This config also contains default values for fields that are required during parsing
defaultHlintAnalysisConfig :: HlintAnalysisConfig
defaultHlintAnalysisConfig =
  HlintAnalysisConfig {
    configHlintSuggestionsLimit = Nothing
    , configHlintErrors = []
    , configHlintGroups = []
    , configHlintRules = []
    , configHlintSuggestions = []
    }

instance FromJSON HlintAnalysisConfig where
  parseJSON = withObject "HlintAnalysisConfig" $ \v -> do
    rejectUnknownFields ["limit", "errors", "groups", "rules", "suggestions"] v
    HlintAnalysisConfig
      <$> v .:? "limit" .!= configHlintSuggestionsLimit defaultHlintAnalysisConfig
      <*> v .: "errors"
      <*> v .:? "groups" .!= configHlintGroups defaultHlintAnalysisConfig
      <*> v .:? "rules" .!= configHlintRules defaultHlintAnalysisConfig
      <*> v .: "suggestions"

data CaseOfWithMaybeConfig = CaseOfWithMaybeConfig {
  status :: Status
  , offerReplacement :: Bool
  , additionalMessage :: Maybe String
  }
  deriving (Generic, Show, ToJSON)

instance FromJSON CaseOfWithMaybeConfig where
  parseJSON = withObject "CaseOfWithMaybeConfig" $ \v -> do
    rejectUnknownFields ["status", "offerReplacement", "additionalMessage"] v
    status <- v .:? "status" >>= maybe (fail "There is a required configuration parameter missing.") pure

    let defaultOfferReplacement =
          case status of
            Ignore -> offerReplacement defaultCaseOfWithMaybeConfig
            _ -> True
    CaseOfWithMaybeConfig status
      <$> v .:? "offerReplacement" .!= defaultOfferReplacement
      <*> v .:? "additionalMessage" .!= additionalMessage defaultCaseOfWithMaybeConfig

-- | This config also contains default values for fields that are required during parsing
defaultCaseOfWithMaybeConfig :: CaseOfWithMaybeConfig
defaultCaseOfWithMaybeConfig =
  CaseOfWithMaybeConfig {
    status = Ignore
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
  deriving (Generic, Show)

instance ToJSON CodeAnalysisConfig where
  toJSON CodeAnalysisConfig {..} =
    object
      [ "ghcConfig" .= ghcAnalysisConfig
      , "hlintConfig" .= hlintAnalysisConfig
      , "detectOpportunitiesToUseCaseOfWithMaybe" .= detectOpportunitiesToUseCaseOfWithMaybe
      , "detectOpportunitiesToSimplifyGuards" .= detectOpportunitiesToSimplifyGuards
      , "maxLineLength" .= maxLineLength
      ]

-- | This config also contains default values for fields that are required during parsing
defaultCodeAnalysisConfig :: CodeAnalysisConfig
defaultCodeAnalysisConfig =
  CodeAnalysisConfig {
    ghcAnalysisConfig = defaultGhcAnalysisConfig
    , hlintAnalysisConfig = defaultHlintAnalysisConfig
    , detectOpportunitiesToUseCaseOfWithMaybe = defaultCaseOfWithMaybeConfig
    , detectOpportunitiesToSimplifyGuards = Ignore
    , maxLineLength = Nothing
    }

instance FromJSON CodeAnalysisConfig where
  parseJSON = withObject "CodeAnalysisConfig" $ \v -> do
    rejectUnknownFields
      [ "ghcConfig"
      , "hlintConfig"
      , "detectOpportunitiesToUseCaseOfWithMaybe"
      , "detectOpportunitiesToSimplifyGuards"
      , "maxLineLength"
      ]
      v
    CodeAnalysisConfig
      <$> v .: "ghcConfig"
      <*> v .: "hlintConfig"
      <*> v .: "detectOpportunitiesToUseCaseOfWithMaybe"
      <*> v .: "detectOpportunitiesToSimplifyGuards"
      <*> v .:? "maxLineLength" .!= maxLineLength defaultCodeAnalysisConfig

data FeedbackConfig = FeedbackConfig {
  provideSampleSolution :: Bool
  , messageOnCloningSampleSolution :: Maybe String
  , disableSemantics :: Bool
  , rigorousValidation :: Bool
  , syntaxCutoff :: FeedbackPhase
  }
  deriving (Generic, Show, ToJSON)

-- | This config also contains default values for fields that are required during parsing
defaultFeedbackConfig :: FeedbackConfig
defaultFeedbackConfig =
  FeedbackConfig {
    provideSampleSolution = False
    , messageOnCloningSampleSolution = Nothing
    , disableSemantics = False
    , rigorousValidation = False
    , syntaxCutoff = LinterErrors
    }

instance FromJSON FeedbackConfig where
  parseJSON = withObject "FeedbackConfig" $ \v -> do
    rejectUnknownFields
      [ "provideSampleSolution"
      , "messageOnCloningSampleSolution"
      , "disableSemantics"
      , "rigorousValidation"
      , "syntaxCutoff"
      ]
      v
    FeedbackConfig
      <$> v .:? "provideSampleSolution" .!= provideSampleSolution defaultFeedbackConfig
      <*> v .:? "messageOnCloningSampleSolution" .!= messageOnCloningSampleSolution defaultFeedbackConfig
      <*> v .:? "disableSemantics" .!= disableSemantics defaultFeedbackConfig
      <*> v .: "rigorousValidation"
      <*> v .:? "syntaxCutoff" .!= syntaxCutoff defaultFeedbackConfig

data SolutionConfig = SolutionConfig {
  templateConfig :: TemplateConfig
  , codeWorldConfig :: CodeWorldConfig
  , codeAnalysisConfig :: CodeAnalysisConfig
  , configLanguageExtensions :: [Extension]
  , feedbackConfig :: FeedbackConfig
  }
  deriving (Generic, Show, ToJSON)

-- | This config also contains default values for fields that are required during parsing
defaultSolutionConfig :: SolutionConfig
defaultSolutionConfig =
  SolutionConfig {
    templateConfig = defaultTemplateConfig
    , codeWorldConfig = defaultCodeWorldConfig
    , codeAnalysisConfig = defaultCodeAnalysisConfig
    , configLanguageExtensions = [EnableExtension NPlusKPatterns, EnableExtension ScopedTypeVariables]
    , feedbackConfig = defaultFeedbackConfig
    }

instance FromJSON SolutionConfig where
  parseJSON = withObject "SolutionConfig" $ \v -> do
    rejectUnknownFields
      [ "templateConfig"
      , "codeWorldConfig"
      , "codeAnalysisConfig"
      , "configLanguageExtensions"
      , "feedbackConfig"
      ]
      v
    SolutionConfig
      <$> v .:? "templateConfig" .!= defaultTemplateConfig
      <*> v .: "codeWorldConfig"
      <*> v .: "codeAnalysisConfig"
      <*> v .:? "configLanguageExtensions" .!= configLanguageExtensions defaultSolutionConfig
      <*> v .: "feedbackConfig"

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
  -> m (SolutionConfig, [String])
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
        fromMaybe (defaultSolutionConfig, []) $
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
  -> m (SolutionConfig, (String, String), [(String, String)])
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
  (SolutionConfig {feedbackConfig = FeedbackConfig {..}, ..}, modules) <- splitConfigAndModules abort task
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
