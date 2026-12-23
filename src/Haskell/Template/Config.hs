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
  (.:),
  (.:?),
  (.=),
 )
import Data.Aeson.Key (Key, toString)
import qualified Data.Aeson.KeyMap as KM (keys)
import Data.Aeson.Types (Object, Pair, emptyObject)
import Data.Bifunctor (first)
import qualified Data.ByteString.Char8 as BS
import Data.List (groupBy, intercalate, isPrefixOf)
import Data.List.Extra (replace)
import Data.Maybe (fromMaybe)
import qualified Data.String.Interpolate as SI (i)
import qualified Data.Text as T (pack, unpack)
import Data.Text.Lazy (pack)
import Data.Yaml (Parser, decodeEither')
import GHC.Generics (Generic)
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
import Numeric.Natural (Natural)
import Text.PrettyPrint.Leijen.Text (Doc, text)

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
\#
\# codeAnalysisConfig:
\#   maxLineLength               - Reject submissions with longer lines; defaults to no limit.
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

data ConfigSetting a = ConfigSetting {
  isDefault :: Bool
  , value :: a
  }
  deriving (Generic, Show)

instance ToJSON a => ToJSON (ConfigSetting a) where
  toJSON = toJSON . value

data TemplateConfig = TemplateConfig {
  allowAdding :: ConfigSetting Bool
  , allowModifying :: ConfigSetting Bool
  , allowRemoving :: ConfigSetting Bool
  }
  deriving (Generic, Show)

instance ToJSON TemplateConfig where
  toJSON TemplateConfig {..} =
    object $
      settingField "allowAdding" allowAdding
        ++ settingField "allowModifying" allowModifying
        ++ settingField "allowRemoving" allowRemoving

instance FromJSON TemplateConfig where
  parseJSON = withObject "TemplateConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @TemplateConfig) v
    TemplateConfig
      <$> withDefault (v .:? "allowAdding") True
      <*> withDefault (v .:? "allowModifying") False
      <*> withDefault (v .:? "allowRemoving") False

data RunnerConfig = RunnerConfig {
  addRunButton :: Bool
  , addCodeWorldEditButton :: ConfigSetting Bool
  , addCodeWorldPartialRenderButton :: ConfigSetting Bool
  }
  deriving (Generic, Show)

instance ToJSON RunnerConfig where
  toJSON RunnerConfig {..} =
    object $
      ["addRunButton" .= addRunButton]
        ++ settingField "addCodeWorldEditButton" addCodeWorldEditButton
        ++ settingField "addCodeWorldPartialRenderButton" addCodeWorldPartialRenderButton

instance FromJSON RunnerConfig where
  parseJSON = withObject "RunnerConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @RunnerConfig) v
    RunnerConfig
      <$> v .: "addRunButton"
      <*> withDefault (v .:? "addCodeWorldEditButton") False
      <*> withDefault (v .:? "addCodeWorldPartialRenderButton") False

data GhcAnalysisConfig = GhcAnalysisConfig {
  ghcErrors :: [String]
  , ghcWarnings :: [String]
  , ghcLimit :: ConfigSetting (Maybe Natural)
  }
  deriving (Generic, Show)

instance ToJSON GhcAnalysisConfig where
  toJSON GhcAnalysisConfig {..} =
    object $
      [ "ghcErrors" .= ghcErrors
      , "ghcWarnings" .= ghcWarnings
      ]
        ++ settingField "ghcLimit" ghcLimit

instance FromJSON GhcAnalysisConfig where
  parseJSON = withObject "GhcAnalysisConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @GhcAnalysisConfig) v
    GhcAnalysisConfig
      <$> v .: "ghcErrors"
      <*> v .: "ghcWarnings"
      <*> ( withDefault (v .:? "ghcLimit") Nothing
              >>= enforceMinValue 1 "ghcLimit must be greater than zero."
          )

data HlintAnalysisConfig = HlintAnalysisConfig {
  hlintGroups :: ConfigSetting [String]
  , hlintRules :: ConfigSetting [String]
  , hlintErrors :: [String]
  , hlintSuggestions :: [String]
  , hlintSuggestionsLimit :: ConfigSetting (Maybe Natural)
  }
  deriving (Generic, Show)

instance ToJSON HlintAnalysisConfig where
  toJSON HlintAnalysisConfig {..} =
    object $
      settingField "hlintGroups" hlintGroups
        ++ settingField "hlintRules" hlintRules
        ++ [ "hlintErrors" .= hlintErrors
           , "hlintSuggestions" .= hlintSuggestions
           ]
        ++ settingField "hlintSuggestionsLimit" hlintSuggestionsLimit

instance FromJSON HlintAnalysisConfig where
  parseJSON = withObject "HlintAnalysisConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @HlintAnalysisConfig) v
    HlintAnalysisConfig
      <$> withDefault (v .:? "hlintGroups") []
      <*> withDefault (v .:? "hlintRules") []
      <*> v .: "hlintErrors"
      <*> v .: "hlintSuggestions"
      <*> ( withDefault (v .:? "hlintSuggestionsLimit") Nothing
              >>= enforceMinValue 1 "hlintSuggestionsLimit must be greater than zero."
          )

data CaseOfWithMaybeConfig = CaseOfWithMaybeConfig {
  status :: Status
  , offerReplacement :: ConfigSetting Bool
  , additionalMessage :: ConfigSetting (Maybe String)
  }
  deriving (Generic, Show)

instance ToJSON CaseOfWithMaybeConfig where
  toJSON CaseOfWithMaybeConfig {..} =
    object $
      ["status" .= status]
        ++ settingField "offerReplacement" offerReplacement
        ++ settingField "additionalMessage" additionalMessage

instance FromJSON CaseOfWithMaybeConfig where
  parseJSON = withObject "CaseOfWithMaybeConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @CaseOfWithMaybeConfig) v
    status <- v .: "status"

    let defaultOfferReplacement =
          case status of
            Ignore -> False
            _ -> True
    CaseOfWithMaybeConfig status
      <$> withDefault (v .:? "offerReplacement") defaultOfferReplacement
      <*> withDefault (v .:? "additionalMessage") Nothing

data CodeAnalysisConfig = CodeAnalysisConfig {
  maxLineLength :: ConfigSetting (Maybe Natural)
  , ghcAnalysisConfig :: GhcAnalysisConfig
  , hlintAnalysisConfig :: HlintAnalysisConfig
  , detectOpportunitiesToUseCaseOfWithMaybe :: CaseOfWithMaybeConfig
  , detectOpportunitiesToSimplifyGuards :: Status
  }
  deriving (Generic, Show)

instance ToJSON CodeAnalysisConfig where
  toJSON CodeAnalysisConfig {..} =
    object $
      settingField "maxLineLength" maxLineLength
        ++ [ "ghcAnalysisConfig" .= ghcAnalysisConfig
           , "hlintAnalysisConfig" .= hlintAnalysisConfig
           , "detectOpportunitiesToUseCaseOfWithMaybe" .= detectOpportunitiesToUseCaseOfWithMaybe
           , "detectOpportunitiesToSimplifyGuards" .= detectOpportunitiesToSimplifyGuards
           ]

instance FromJSON CodeAnalysisConfig where
  parseJSON = withObject "CodeAnalysisConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @CodeAnalysisConfig) v
    CodeAnalysisConfig
      <$> ( withDefault (v .:? "maxLineLength") Nothing
              >>= enforceMinValue 40 "maxLineLength must be set to at least 40."
          )
      <*> v .: "ghcAnalysisConfig"
      <*> v .: "hlintAnalysisConfig"
      <*> v .: "detectOpportunitiesToUseCaseOfWithMaybe"
      <*> v .: "detectOpportunitiesToSimplifyGuards"

data FeedbackConfig = FeedbackConfig {
  syntaxCutoff :: ConfigSetting FeedbackPhase
  , disableSemantics :: ConfigSetting Bool
  , provideSampleSolution :: ConfigSetting Bool
  , messageOnCloningSampleSolution :: ConfigSetting (Maybe String)
  }
  deriving (Generic, Show)

instance ToJSON FeedbackConfig where
  toJSON FeedbackConfig {..} =
    object $
      settingField "syntaxCutoff" syntaxCutoff
        ++ settingField "disableSemantics" disableSemantics
        ++ settingField "provideSampleSolution" provideSampleSolution
        ++ settingField "messageOnCloningSampleSolution" messageOnCloningSampleSolution

instance FromJSON FeedbackConfig where
  parseJSON = withObject "FeedbackConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @FeedbackConfig) v
    FeedbackConfig
      <$> withDefault (v .:? "syntaxCutoff") LinterErrors
      <*> withDefault (v .:? "disableSemantics") False
      <*> withDefault (v .:? "provideSampleSolution") False
      <*> withDefault (v .:? "messageOnCloningSampleSolution") Nothing

data TaskConfig = TaskConfig {
  rigorousValidation :: Bool
  , templateConfig :: ConfigSetting TemplateConfig
  , runnerConfig :: RunnerConfig
  , languageExtensions :: ConfigSetting [Extension]
  , codeAnalysisConfig :: CodeAnalysisConfig
  , feedbackConfig :: ConfigSetting FeedbackConfig
  }
  deriving (Generic, Show)

instance ToJSON TaskConfig where
  toJSON TaskConfig {..} =
    object $
      [ "rigorousValidation" .= rigorousValidation
      ]
        ++ settingField "templateConfig" templateConfig
        ++ ["runnerConfig" .= runnerConfig]
        ++ settingField "languageExtensions" languageExtensions
        ++ [ "codeAnalysisConfig" .= codeAnalysisConfig
           ]
        ++ settingField "feedbackConfig" feedbackConfig

instance FromJSON TaskConfig where
  parseJSON = withObject "TaskConfig" $ \v -> do
    rejectUnknownFields (recordFieldNames @TaskConfig) v
    TaskConfig
      <$> v .: "rigorousValidation"
      <*> withDefaultFrom (v .:? "templateConfig" >>= traverse parseJSON) (parseJSON emptyObject)
      <*> v .: "runnerConfig"
      <*> withDefault (v .:? "languageExtensions") [EnableExtension NPlusKPatterns, EnableExtension ScopedTypeVariables]
      <*> v .: "codeAnalysisConfig"
      <*> withDefaultFrom (v .:? "feedbackConfig" >>= traverse parseJSON) (parseJSON emptyObject)

withDefault :: Parser (Maybe a) -> a -> Parser (ConfigSetting a)
withDefault parser defaultValue =
  maybe (ConfigSetting True defaultValue) (ConfigSetting False) <$> parser

withDefaultFrom :: Parser (Maybe a) -> Parser a -> Parser (ConfigSetting a)
withDefaultFrom parser defaultParser = do
  parsed <- parser
  case parsed of
    Nothing -> ConfigSetting True <$> defaultParser
    Just parsedValue -> pure $ ConfigSetting False parsedValue

settingField :: ToJSON a => Key -> ConfigSetting a -> [Pair]
settingField key setting
  | isDefault setting = []
  | otherwise = [key .= value setting]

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
enforceMinValue minValue errorMsg (ConfigSetting wasDefault maybeValue) =
  ConfigSetting wasDefault
    <$> maybe (pure Nothing) (\value -> if value >= minValue then pure (Just value) else fail errorMsg) maybeValue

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
  let (extensions, modules) =
        maybe
          ([EnableExtension NPlusKPatterns, EnableExtension ScopedTypeVariables], [])
          (first $ value . languageExtensions)
          (splitConfigAndModules (const Nothing) task)
  snd . fst <$> nameModules Left extensions modules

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
  inform $ string $ "Effective configuration (including defaults):\n" ++ show config
  let exts = value $ languageExtensions config
  ((m, s), ms) <- nameModules (reject . string) exts modules
  return (config, (m, s), ms)

{- |
Extract the sample solution if 'provideSampleSolution' is enabled
and 'disableSemantics' is not enabled.
-}
maybeSampleSolution :: String -> Maybe Doc
maybeSampleSolution task = do
  ( TaskConfig {
      feedbackConfig = configFeedback
      , languageExtensions = configExtensions
      }
    , modules
    ) <-
    splitConfigAndModules abort task
  let FeedbackConfig {..} = value configFeedback
  guard $ value provideSampleSolution && not (value disableSemantics)
  ((taskName, _), otherModules) <- nameModules abort (value configExtensions) modules
  sampleSolution <- lookup "SampleSolution" otherModules
  pure $ string $ replace "SampleSolution" taskName sampleSolution
  where
    abort = const Nothing

getCodeWorldOption :: (RunnerConfig -> Bool) -> String -> Bool
getCodeWorldOption option s = fromMaybe False mOption
  where
    mOption = option . runnerConfig . fst <$> splitConfigAndModules (const Nothing) s

{- |
Extract the value of the `addCodeWorldEditButton` option.
Defaults to `False` if not specified.
Also returns `False` in case the config cannot be read.
-}
getCodeWorldEditButtonOption :: String -> Bool
getCodeWorldEditButtonOption = getCodeWorldOption (value . addCodeWorldEditButton)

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
getCodeWorldPartialRenderButtonOption = getCodeWorldOption (value . addCodeWorldPartialRenderButton)
