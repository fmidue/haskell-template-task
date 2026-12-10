{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE NamedFieldPuns #-}
module Haskell.Template.Task (
  FSolutionConfig (..),
  SolutionConfig,
  SolutionConfigOpt,
  check,
  defaultCode,
  defaultSolutionConfig,
  getCodeWorldEditButtonOption,
  getRunButtonOption,
  getCodeWorldPartialRenderButtonOption,
  getHlintFeedback,
  grade,
  matchTemplate,
  maybeSampleSolution,
  parse,
  rejectHint,
  rejectMatch,
  toSolutionConfigOpt,
  toMaybeSolutionConfig,
  unsafeTemplateSegment,
  getMaybeFeedback,
  FCaseOfWithMaybeConfig (..),
  CaseOfWithMaybeConfigOpt,
  FGuardConfig (..),
  GuardConfigOpt,
  Status (..),
  ) where

import qualified Data.ByteString.Char8            as BS
import qualified Language.Haskell.Exts            as E
import qualified Language.Haskell.Exts.Parser     as P
import qualified System.IO                        as IO {- required to avoid encoding problems -}
import qualified Data.String.Interpolate          as SI (i, iii)

import Haskell.Template.FileContents    (testHelperContents, testHarnessContents)
import Haskell.Template.Match
  (Location (..), Result (..), What (..), Where (..), highlight_ssi)
import qualified Haskell.Template.Match as Match (test)

import Control.Applicative              ((<|>))
import Control.Monad                    (forM, guard, unless, void, when)
import Control.Monad.Extra              ((&&^), whenJust)
import Control.Monad.IO.Class           (MonadIO)
import Control.Monad.State.Strict       (StateT (..), evalStateT, put, execStateT, gets)
import Control.Monad.Trans.Class        (MonadTrans (..))
import Data.Aeson
  (Options (fieldLabelModifier), rejectUnknownFields, defaultOptions, genericParseJSON, genericToJSON, Value (..))
import Data.Functor.Identity            (Identity (..))
import Data.List
  (delete, elemIndex, groupBy, intercalate, isInfixOf, isPrefixOf,
   union, intersect,
   )
import Data.List.Extra
  (genericTake, nubOrd, replace, takeEnd, takeWhileEnd)
import Data.Maybe                       (fromJust, fromMaybe, isJust, mapMaybe)
import qualified Data.Text as T         (pack, unpack)
import Data.Text.Lazy                   (pack)
import Data.Typeable                    (Typeable)
import Data.Yaml
  (FromJSON (..), ParseException, ToJSON (..), decodeEither')
import Data.Yaml.Pretty
  (defConfig, encodePretty, setConfCompare)
import GHC.Generics                     (Generic (..))
import Language.Haskell.HLint           (hlint)
import Language.Haskell.Interpreter
  (GhcError (..), InterpreterError (..), MonadInterpreter, OptionVal (..),
   Extension(UnknownExtension), as, installedModulesInScope, interpret, languageExtensions, liftIO,
   loadModules, reset, runInterpreter, set, setImports, setTopLevelModules, searchPath)
import Language.Haskell.Interpreter.Unsafe
  (unsafeRunInterpreterWithArgs)
import Numeric.Natural                  (Natural)
import System.FilePath (
  (<.>),
  (</>),
  pathSeparator,
  takeBaseName,
  takeExtension,
  )
import Test.HUnit                       (Counts (..))
import Text.PrettyPrint.Leijen.Text
  (Doc, (<+>), empty, int, linebreak, nest, punctuate, text, vcat, indent, (<$$>), enclose, hsep)
import Text.Read                        (readMaybe)
import Text.Regex.PCRE.Heavy            (re, sub, (=~))
import Language.Haskell.Names           (loadBase, annotate)
import Haskell.Template.Detection.Maybe       (collectIfsWithMaybeChecks)
import Data.Generics (everything, mkQ)
import Haskell.Template.Detection.Guards (detectRedundantGuardCondition, Reason (..))
import qualified Data.List.NonEmpty as NE (toList, head)
import Haskell.Template.Detection.Helper (unscope)
import Language.Haskell.Names.Annotated (Scoped)

encode :: ToJSON a => a -> BS.ByteString
encode = encodePretty $ setConfCompare compare defConfig

defaultCode :: String
defaultCode = BS.unpack (encode ( emptySolutionConfig {
       addRunButton = Just False,
       configGhcErrors = Just [],
       configGhcWarnings = Just [],
       configHlintErrors = Just [],
       configHlintSuggestions = Just [],
       detectOpportunitiesToUseCaseOfWithMaybe = Just $ CaseOfWithMaybeConfig {
         status = Just Ignore,
         offerReplacement = Nothing,
         additionalMessage = Nothing
       },
       rigorousValidation = Just True } )) ++
  [SI.i|\#\#\#\#\# parameter description:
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
\# detectGuard                 - configuration for the guards checker
\#    status                   - status of the checker; can be one of:
\#                                 Ignore: disable the detection
\#                                 Hint: display findings but don't reject
\#                                 Reject: reject the submission when a finding is detected
\#    onlyFirstFinding         - whether to report only the first finding per guard; defaults to true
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
  deriving (Enum, Eq, Generic, Ord, Show, FromJSON, ToJSON)

data Status = Ignore | Hint | Reject
  deriving (Eq, Generic, Show, FromJSON, ToJSON)

data FCaseOfWithMaybeConfig m = CaseOfWithMaybeConfig {
    status :: m Status,
    offerReplacement :: m Bool,
    additionalMessage :: m (Maybe String)
  } deriving (Generic)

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
toCaseOfWithMaybeConfigOpt CaseOfWithMaybeConfig{..} = runIdentity $
  CaseOfWithMaybeConfig
    <$> fmap Just status
    <*> fmap Just offerReplacement
    <*> fmap Just additionalMessage

toMaybeCaseOfWithMaybeConfig
  :: CaseOfWithMaybeConfigOpt
  -> Maybe CaseOfWithMaybeConfig
toMaybeCaseOfWithMaybeConfig CaseOfWithMaybeConfig{..} =
    CaseOfWithMaybeConfig
      <$> fmap Identity status
      <*> fmap Identity offerReplacement
      <*> fmap Identity additionalMessage

combineCaseOfWithMaybeConfigs
  :: CaseOfWithMaybeConfigOpt
  -> CaseOfWithMaybeConfigOpt
  -> CaseOfWithMaybeConfigOpt
combineCaseOfWithMaybeConfigs x y = CaseOfWithMaybeConfig {
  status = status x <|> status y,
  -- automatically ignore default values when status was explicitly set to ignore
  offerReplacement = offerReplacement x <|> (if status x == Just Ignore then Just False else offerReplacement y),
  additionalMessage = additionalMessage x <|> (if status x == Just Ignore then Just Nothing else additionalMessage y)
  }

data FGuardConfig m = GuardConfig {
    guardStatus :: m Status,
    onlyFirstFinding :: m Bool
  } deriving Generic

type GuardConfigOpt = FGuardConfig Maybe

deriving instance Show GuardConfigOpt

guardConfigJSONOptions :: Options
guardConfigJSONOptions = defaultOptions {
  rejectUnknownFields = True,
  fieldLabelModifier = \field -> if field == "guardStatus" then "status" else field
  }

instance ToJSON GuardConfigOpt where
  toJSON = genericToJSON guardConfigJSONOptions

instance FromJSON GuardConfigOpt where
  parseJSON = genericParseJSON guardConfigJSONOptions

type GuardConfig = FGuardConfig Identity

deriving instance Show GuardConfig

toGuardConfigOpt :: GuardConfig -> GuardConfigOpt
toGuardConfigOpt GuardConfig{..} = runIdentity $
  GuardConfig
    <$> fmap Just guardStatus
    <*> fmap Just onlyFirstFinding

toMaybeGuardConfig :: GuardConfigOpt -> Maybe GuardConfig
toMaybeGuardConfig GuardConfig{..} =
  GuardConfig
    <$> fmap Identity guardStatus
    <*> fmap Identity onlyFirstFinding

combineGuardConfigs :: GuardConfigOpt -> GuardConfigOpt -> GuardConfigOpt
combineGuardConfigs x y = GuardConfig {
  guardStatus = guardStatus x <|> guardStatus y,
  onlyFirstFinding = onlyFirstFinding x <|> onlyFirstFinding y
  }

data FSolutionConfig m = SolutionConfig {
    allowAdding                 :: m Bool,
    allowModifying              :: m Bool,
    allowRemoving               :: m Bool,
    addCodeWorldEditButton      :: m Bool,
    addRunButton                :: m Bool,
    addCodeWorldPartialRenderButton :: m Bool,
    configGhcLimit              :: m (Maybe Natural),
    configGhcErrors             :: m [String],
    configGhcWarnings           :: m [String],
    configHlintSuggestionsLimit :: m (Maybe Natural),
    configHlintErrors           :: m [String],
    configHlintGroups           :: m [String],
    configHlintRules            :: m [String],
    configHlintSuggestions      :: m [String],
    configLanguageExtensions    :: m [E.Extension],
    detectOpportunitiesToUseCaseOfWithMaybe :: m (FCaseOfWithMaybeConfig m),
    detectGuard                 :: m (FGuardConfig m),
    maxLineLength               :: m (Maybe Natural),
    provideSampleSolution       :: m Bool,
    messageOnCloningSampleSolution :: m (Maybe String),
    disableSemantics            :: m Bool,
    rigorousValidation          :: m Bool,
    syntaxCutoff                :: m FeedbackPhase
  } deriving Generic

type SolutionConfigOpt = FSolutionConfig Maybe

instance FromJSON E.Extension where
  parseJSON (String ext) = pure $ E.parseExtension $ T.unpack ext
  parseJSON _ = fail "Expected extension to be a string"

instance ToJSON E.Extension where
  toJSON ext = String $ T.pack $ E.prettyExtension ext

deriving instance Show SolutionConfigOpt
deriving instance ToJSON SolutionConfigOpt

instance FromJSON SolutionConfigOpt where
  parseJSON = genericParseJSON defaultOptions {rejectUnknownFields = True}

type SolutionConfig  = FSolutionConfig Identity

deriving instance Show SolutionConfig

emptySolutionConfig :: SolutionConfigOpt
emptySolutionConfig = SolutionConfig {
    allowAdding                             = Nothing,
    allowModifying                          = Nothing,
    allowRemoving                           = Nothing,
    addCodeWorldEditButton                  = Nothing,
    addRunButton                            = Nothing,
    addCodeWorldPartialRenderButton         = Nothing,
    configGhcLimit                          = Nothing,
    configGhcErrors                         = Nothing,
    configGhcWarnings                       = Nothing,
    configHlintSuggestionsLimit             = Nothing,
    configHlintErrors                       = Nothing,
    configHlintGroups                       = Nothing,
    configHlintRules                        = Nothing,
    configHlintSuggestions                  = Nothing,
    configLanguageExtensions                = Nothing,
    detectOpportunitiesToUseCaseOfWithMaybe = Nothing,
    detectGuard                             = Nothing,
    maxLineLength                           = Nothing,
    provideSampleSolution                   = Nothing,
    messageOnCloningSampleSolution          = Nothing,
    disableSemantics                        = Nothing,
    rigorousValidation                      = Nothing,
    syntaxCutoff                            = Nothing
  }

defaultSolutionConfig :: SolutionConfigOpt
defaultSolutionConfig = SolutionConfig {
    allowAdding                 = Just True,
    allowModifying              = Just False,
    allowRemoving               = Just False,
    addCodeWorldEditButton      = Just False,
    addRunButton                = Nothing,
    addCodeWorldPartialRenderButton = Just False,
    configGhcLimit              = Just Nothing,
    configGhcErrors             = Nothing,
    configGhcWarnings           = Nothing,
    configHlintSuggestionsLimit = Just Nothing,
    configHlintErrors           = Nothing,
    configHlintGroups           = Just [],
    configHlintRules            = Just [],
    configHlintSuggestions      = Nothing,
    configLanguageExtensions    = Just [E.EnableExtension E.NPlusKPatterns, E.EnableExtension E.ScopedTypeVariables],
    detectOpportunitiesToUseCaseOfWithMaybe = Just $ CaseOfWithMaybeConfig {
      status = Nothing,
      offerReplacement = Just True,
      additionalMessage = Just Nothing
    },
    detectGuard                 = Just $ GuardConfig {
      guardStatus = Nothing,
      onlyFirstFinding = Just True
    },
    maxLineLength               = Just Nothing,
    provideSampleSolution       = Just False,
    messageOnCloningSampleSolution = Just Nothing,
    disableSemantics            = Just False,
    rigorousValidation          = Nothing,
    syntaxCutoff                = Just LinterErrors
  }

toSolutionConfigOpt :: SolutionConfig -> SolutionConfigOpt
toSolutionConfigOpt SolutionConfig {..} = runIdentity $ SolutionConfig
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
  <*> fmap (Just . toGuardConfigOpt) detectGuard
  <*> fmap Just maxLineLength
  <*> fmap Just provideSampleSolution
  <*> fmap Just messageOnCloningSampleSolution
  <*> fmap Just disableSemantics
  <*> fmap Just rigorousValidation
  <*> fmap Just syntaxCutoff

toMaybeSolutionConfig :: SolutionConfigOpt -> Maybe SolutionConfig
toMaybeSolutionConfig SolutionConfig{..} = SolutionConfig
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
      <*> fmap Identity (detectGuard >>= toMaybeGuardConfig)
      <*> fmap Identity maxLineLength
      <*> fmap Identity provideSampleSolution
      <*> fmap Identity messageOnCloningSampleSolution
      <*> fmap Identity disableSemantics
      <*> fmap Identity rigorousValidation
      <*> fmap Identity syntaxCutoff

combineConfigs :: SolutionConfigOpt -> SolutionConfigOpt -> SolutionConfigOpt
combineConfigs x y = SolutionConfig {
        allowAdding                 = allowAdding                 x <|> allowAdding                 y,
        allowModifying              = allowModifying              x <|> allowModifying              y,
        allowRemoving               = allowRemoving               x <|> allowRemoving               y,
        addCodeWorldEditButton      = addCodeWorldEditButton      x <|> addCodeWorldEditButton      y,
        addRunButton                = addRunButton                x <|> addRunButton                y,
        addCodeWorldPartialRenderButton = addCodeWorldPartialRenderButton x <|> addCodeWorldPartialRenderButton y,
        configGhcLimit              = configGhcLimit              x <|> configGhcLimit              y,
        configGhcErrors             = configGhcErrors             x <|> configGhcErrors             y,
        configGhcWarnings           = configGhcWarnings           x <|> configGhcWarnings           y,
        configHlintSuggestionsLimit = configHlintSuggestionsLimit x <|> configHlintSuggestionsLimit y,
        configHlintErrors           = configHlintErrors           x <|> configHlintErrors           y,
        configHlintGroups           = configHlintGroups           x <|> configHlintGroups           y,
        configHlintRules            = configHlintRules            x <|> configHlintRules            y,
        configHlintSuggestions      = configHlintSuggestions      x <|> configHlintSuggestions      y,
        configLanguageExtensions    = configLanguageExtensions    x <|> configLanguageExtensions    y,
        detectOpportunitiesToUseCaseOfWithMaybe
          = combineDetectOpportunitiesToUseCaseOfWithMaybe
              (detectOpportunitiesToUseCaseOfWithMaybe x)
              (detectOpportunitiesToUseCaseOfWithMaybe y),
        detectGuard                 = combineDetectGuard
          (detectGuard x)
          (detectGuard y),
        maxLineLength               = maxLineLength               x <|> maxLineLength               y,
        provideSampleSolution       = provideSampleSolution       x <|> provideSampleSolution       y,
        messageOnCloningSampleSolution = messageOnCloningSampleSolution x <|> messageOnCloningSampleSolution y,
        disableSemantics            = disableSemantics            x <|> disableSemantics            y,
        rigorousValidation          = rigorousValidation          x <|> rigorousValidation          y,
        syntaxCutoff                = syntaxCutoff                x <|> syntaxCutoff                y
      }
      where
        combineDetectOpportunitiesToUseCaseOfWithMaybe (Just a) (Just b)
          = Just $ combineCaseOfWithMaybeConfigs a b
        combineDetectOpportunitiesToUseCaseOfWithMaybe Nothing b = b
        combineDetectOpportunitiesToUseCaseOfWithMaybe a Nothing = a
        combineDetectGuard (Just a) (Just b) = Just $ combineGuardConfigs a b
        combineDetectGuard Nothing b = b
        combineDetectGuard a Nothing = a

string :: String -> Doc
string = text . pack

forbiddenLanguageExtensions :: [E.Extension]
forbiddenLanguageExtensions =
  [ E.EnableExtension E.TransformListComp
  , E.EnableExtension E.RebindableSyntax
  , E.EnableExtension E.TemplateHaskell
  , E.EnableExtension E.CPP
  , E.EnableExtension E.PatternSynonyms
  , E.EnableExtension E.ForeignFunctionInterface
  , E.EnableExtension E.MultiWayIf
  , E.EnableExtension E.RecursiveDo
  , E.UnknownExtension "Haskell98"
  , E.UnknownExtension "Haskell2010"  -- these two are probably on-by-default in the GHC used, though,
  , E.UnknownExtension "GHC2021"      -- in which case forbidding them does not have the desired effect
  , E.UnknownExtension "GHC2024"
  ]

rejectForbiddenPragmas
  :: Monad m
  => (forall a. Doc -> m a)
  -> E.Module E.SrcSpanInfo
  -> m ()
rejectForbiddenPragmas reject (E.Module _ _ pragmas _ _) = do
  unless (null usedForbidden) $
    reject $ text $ pack $ "Task template uses forbidden language extensions: "
      ++ intercalate ", " (map E.prettyExtension usedForbidden)
  when hasOptions $
    reject "Task template uses forbidden OPTIONS_GHC pragma"
  where
    evalPragma :: E.ModulePragma E.SrcSpanInfo -> ([E.Name E.SrcSpanInfo], Bool)
    evalPragma (E.LanguagePragma _ extNames) = (extNames, False)
    evalPragma (E.OptionsPragma {}) = ([], True)
    evalPragma _ = ([], False)

    (progLanguagePragmaNames,hasOptions) = everything
      (\(xs,x) (ys,y) -> (xs ++ ys, x || y))
      (mkQ ([], False) evalPragma)
      pragmas

    exts = flip mapMaybe progLanguagePragmaNames $ \case
      E.Ident _ name -> Just $ E.parseExtension name
      _ -> Nothing

    usedForbidden = exts `intersect` forbiddenLanguageExtensions
rejectForbiddenPragmas reject _ = reject "Unexpected module type at rejectForbiddenPragmas"

check
  :: MonadIO m
  => (forall a. Doc -> m a)
  -> (Doc -> m ())
  -> FilePath
  -> String
  -> m ()
check reject inform path i = do
  checkUnsafe reject i
  (config@SolutionConfig{..}, (m,s), ms) <- processConfig reject inform i

  let maybeDetectionConfig = runIdentity detectOpportunitiesToUseCaseOfWithMaybe
  case runIdentity $ status maybeDetectionConfig of
    Ignore
      | runIdentity $ offerReplacement maybeDetectionConfig ->
          reject
            $ "Cannot set 'offerReplacement' to true when 'status' is 'Ignore'"
            <> " at 'detectOpportunitiesToUseCaseOfWithMaybe'."
      | isJust (runIdentity $ additionalMessage maybeDetectionConfig) ->
          reject
            $ "Cannot set an 'additionalMessage' when 'status' is 'Ignore'"
            <> " at 'detectOpportunitiesToUseCaseOfWithMaybe'."
    _ -> pure ()

  unless (null (runIdentity configGhcErrors `intersect` runIdentity configGhcWarnings)) $
    reject "You may not specify a GHC warning as an error at the same time"

  unless (null (runIdentity configHlintErrors `intersect` runIdentity configHlintSuggestions)) $
    reject "You may not specify an HLint suggestion as an error at the same time"

  let exts = runIdentity configLanguageExtensions
      usedForbiddenExtensions = forbiddenLanguageExtensions `intersect` exts
  unless (null usedForbiddenExtensions) $
    reject $ text $ pack $ "You may not enable these forbidden language extensions: "
      ++ intercalate ", " (map E.prettyExtension usedForbiddenExtensions)

  checkUniqueness (m : map fst ms)
  inform $ string $ "Parsing template module " <> m
  templateAst <- parse reject exts s
  rejectForbiddenPragmas reject templateAst
  mapM_ (checkLineLength reject s . subtract 1) $ runIdentity maxLineLength
  void $ parseModule exts `mapM` ms
  case lookup "SampleSolution" ms of
    Nothing -> reject "It is mandatory to provide a sample solution."
    Just sampleSolution -> when (runIdentity rigorousValidation) $ do
      let stricterConfig = SolutionConfig
            { allowAdding
            , allowModifying
            , allowRemoving
            , addCodeWorldEditButton
            , addRunButton
            , addCodeWorldPartialRenderButton
            , configGhcLimit = Identity Nothing
            , configGhcErrors = configGhcWarnings <> configGhcErrors
            , configGhcWarnings = Identity []
            , configHlintSuggestionsLimit = Identity Nothing
            , configHlintErrors = configHlintSuggestions <> configHlintErrors
            , configHlintGroups
            , configHlintRules
            , configHlintSuggestions = Identity []
            , configLanguageExtensions
            , detectOpportunitiesToUseCaseOfWithMaybe = Identity $ CaseOfWithMaybeConfig
              { status = Identity Reject
              , offerReplacement = Identity True
              , additionalMessage = Identity Nothing
              }
            , detectGuard = Identity $ GuardConfig
              { guardStatus = Identity Reject
              , onlyFirstFinding = Identity True
              }
            , maxLineLength
            , provideSampleSolution
            , messageOnCloningSampleSolution
            , disableSemantics
            , rigorousValidation
            , syntaxCutoff
            }
      let others = filter ((/="SampleSolution") . fst) ms
      let content = replace "SampleSolution" m sampleSolution
      mapM_ (checkLineLength reject content . subtract 3) $ runIdentity maxLineLength
      (modules, solutionFile) <- writeModules (m, content) others path
      evalStateT
        (sequence_ $ testPhases reject inform s solutionFile modules stricterConfig content path)
        undefined
  where
    parseModule exts (m, s) = do
      inform $ string $ "Parsing module " <> m
      parse reject exts s
    checkUniqueness xs = when (nubOrd xs /= xs) $ reject "duplicate module name"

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
  ((taskName,_), otherModules) <- nameModules abort exts modules
  sampleSolution <- lookup "SampleSolution" otherModules
  pure $ string $ replace "SampleSolution" taskName sampleSolution
  where
    abort = const Nothing

{-|
Extract the value of the `addCodeWorldEditButton` option.
Defaults to `False` if not specified.
Also returns `False` in case the config cannot be read.
-}
getCodeWorldEditButtonOption :: String -> Bool
getCodeWorldEditButtonOption s = fromMaybe False mOption
  where
    mOption = splitConfigAndModules (const Nothing) s >>= addCodeWorldEditButton . fst

{-|
Extract the value of the `addRunButton` option.
Defaults to `False` if not specified.
Also returns `False` in case the config cannot be read.
-}
getRunButtonOption :: String -> Bool
getRunButtonOption s = fromMaybe False mOption
  where
    mOption = splitConfigAndModules (const Nothing) s >>= addRunButton . fst

{-|
Extract the value of the `addCodeWorldPartialRenderButton` option.
Defaults to `False` if not specified.
Also returns `False` in case the config cannot be read.
-}
getCodeWorldPartialRenderButtonOption :: String -> Bool
getCodeWorldPartialRenderButtonOption s = fromMaybe False mOption
  where
    mOption = splitConfigAndModules (const Nothing) s >>= addCodeWorldPartialRenderButton . fst

{-|
Enforces completely writing the file by flushing the output,
closing the handle and waiting for it to being closed.
-}
strictWriteFile :: FilePath -> String -> IO ()
strictWriteFile f x = IO.withFile f IO.WriteMode $ \h -> do
  IO.hPutStr h x
  IO.hFlush h
  IO.hClose h
  whileOpen h

{-|
Actively wait until the Handle is closed.
-}
whileOpen :: IO.Handle -> IO ()
whileOpen h =
  IO.hIsClosed h >>= flip unless (whileOpen h)

{-|
Generate consecutive syntax and possible semantics feedback in the context of an evaluation Monad.

This Monad is expected to provide a mechanism to prematurely end the evaluation
in case of failure.

This function returns an encapsulated Bool value if all tests pass.
It will only be `True` if the submission contains a clone of the sample solution,
the semantics phase is not disabled by 'disableSemantics' and
the task was also configured to add a custom message on clones via 'messageOnCloningSampleSolution'.
Otherwise, the value will always be `False`.
This can be used by the caller to conditionally add the sample solution
after the grading is already completed, with `maybeSampleSolution`.
-}
grade
  :: MonadIO m
  => (forall a. m a -> m a)
  -- ^ Evaluation function for the syntax phase
  -> (forall a. m a -> m a)
  -- ^ Evaluation function for the semantics phase
  -> (forall c. Doc -> m c)
  -- ^ display a message and fail
  -> (Doc -> m ())
  -- ^ display a message and continue
  -> FilePath
  -- ^ parent directory to use for file operations
  -> String
  -- ^ the task
  -> String
  -- ^ the submission
  -> m Bool
  -- ^ whether the conditions outlined in the description apply or not
grade withSyntax withSemantics reject inform dirname task submission = do
    withSyntax $ checkUnsafe reject submission
    (config@SolutionConfig{..}, (moduleName', template), others) <- processConfig
      (rejectWithMessage reject $ string informTutorMessage)
      (const $ pure ())
      task
    withSyntax $ mapM_ (checkLineLength reject submission) $ runIdentity maxLineLength
    (modules, submissionFile) <- if runIdentity $ fmap (< Compilation) syntaxCutoff &&^ disableSemantics
      -- Completely skip file writing if compilation is in semantics phase
      -- and semantics phase is disabled.
      then pure (undefined, undefined)
      else writeModules (moduleName', submission) others dirname
    let
     (syntax, semantics) = splitAt (fromEnum syntaxCutoff)
      $ testPhases reject inform template submissionFile modules config submission dirname
    submissionAST <- withSyntax $ execStateT (sequence_ syntax) undefined
    -- submissionAST could still be undefined here
    if runIdentity disableSemantics
    then pure False
    else do
     (submissionAST',_) <- withSemantics $ execStateT (sequence_ semantics) submissionAST
     -- submissionAST' will be submissionAST if that was already defined
     case
      (,) <$> lookup "SampleSolution" others
          <*> runIdentity messageOnCloningSampleSolution
      of
        Nothing                       -> pure False
        Just (sampleSolution,message) -> catchSampleSolutionClone
          reject
          (inform $ string message)
          (runIdentity configLanguageExtensions)
          (replace "SampleSolution" moduleName' sampleSolution)
          submissionAST'

rejectHint :: Doc
rejectHint = [SI.iii|
  Unless you fix the above,
  your submission will not be considered further
  (e.g., no tests being run on it).
  |]

getHlintFeedback
  :: MonadIO m
  => (Doc -> m a)
  -> FilePath
  -- ^ directory where to write @additional.yaml@ for hints to check to
  -> String
  -> [E.Extension]
  -> [String]
  -> [String]
  -> Maybe Natural
  -> [String]
  -> m [a]
getHlintFeedback documentInfo dir file exts groups rules limit hints = case hints of
  [] -> return []
  _  -> do
    liftIO $ strictWriteFile additional $ hlintConfig rules
    feedbackIdeas <- liftIO $ hlint $ addRules $
      file
      :  fmap ("--only=" ++) hints
      ++ ["--with-group=" ++ group | group <- groups]
      ++ ["--language=" ++ E.prettyExtension ext | ext <- exts]
      ++ ["--quiet"]
    sequence $ hlintFeedback feedbackIdeas
  where
    addRules
      | null rules = id
      | otherwise  = (:) ("--hint=" ++ additional)
    additional = dir </> "additional.yaml"
    hintLimit =
      maybe id genericTake limit
    hlintFeedback feedbackIdeas =
      hintLimit [documentInfo $ string $ editFeedback $ show comment | comment <- feedbackIdeas]

getMaybeFeedback
  :: MonadIO m
  => (Doc -> m a)
  -> CaseOfWithMaybeConfig
  -> [E.Extension]
  -> E.Module (Scoped E.SrcSpanInfo)
  -> m [a]
getMaybeFeedback documentInfo CaseOfWithMaybeConfig{..} exts ast = do
  sequence $ flip map (collectIfsWithMaybeChecks ast) $ \(foundIf,caseReplacement) ->
    documentInfo $ vcat
    [ string "Found:" <$$> indent 2 (text $ pack $ E.prettyPrint foundIf)
    , if runIdentity offerReplacement
        then string "Perhaps:" <$$> indent 2 (text $ pack $ E.prettyPrint caseReplacement)
        else empty
    , maybe empty (enclose linebreak linebreak . string) $ runIdentity additionalMessage
    ]

getGuardsFeedback
  :: MonadIO m
  => (forall b. Doc -> m b)
  -> (Doc -> m a)
  -> GuardConfig
  -> E.Module (Scoped E.SrcSpanInfo)
  -> m [a]
getGuardsFeedback reject documentInfo GuardConfig{..} ast = do
  result <- liftIO $ detectRedundantGuardCondition (runIdentity onlyFirstFinding) ast
  results <- maybe (reject "Guard condition analysis timed out after 10 seconds.") pure result
  infos <- sequence $ flip map results $ \(definitionName,findings) -> do
    sequence $ flip map (NE.toList findings) $ \(reason,source) -> do
      let
        line = E.srcSpanStartLine $ E.srcInfoSpan $ unscope $ either E.ann (E.ann . NE.head) source
        elementDisplay = case source of
          Left e -> E.prettyPrint e
          Right g -> intercalate ", " (map E.prettyPrint $ NE.toList g)
        element =
          (case (source, reason) of
            (Left _, RedundantAtom) -> "An atom "
            _ -> "The guard "
          )
            ++ elementDisplay
        reasonNote = case reason of
          Vacuous -> "seems vacuous i.e. the right-hand side of this definition will never be used."
          RedundantAtom -> "seems redundant and can be removed."
          RedundantGuard -> "seems redundant and can be replaced with 'otherwise'."

      documentInfo $ hsep
        [ string element
        , string $ "in your definition for '" ++ E.prettyPrint definitionName  ++ "' on line " ++ show line
        , string reasonNote
        ]

  pure $ concat infos

editFeedback :: String -> String
editFeedback xs = case elemIndex ':' xs of
      Just index ->
        let (path, position) = splitAt index xs
        in takeWhileEnd (/= pathSeparator) path ++ position ++ "\n"
      Nothing    -> xs ++ "\n"

hlintConfig :: [String] -> String
hlintConfig rules = unlines ["- " ++ r | r <- rules]

compileWithArgsAndCheck
  :: MonadIO m
  => FilePath
  -> (forall b. Doc -> m b)
  -> (Doc -> m ())
  -> [String]
  -> Maybe Natural
  -> [E.Extension]
  -> [String]
  -> m ()
compileWithArgsAndCheck dirname reject how modules howMany extensions warnings = unless (null warnings) $ do
  ghcErrors <-
    liftIO $ unsafeRunInterpreterWithArgs ghcOpts (compiler dirname extensions modules)
  checkResult reject ghcErrors how howMany $ const $ return ()
  where
    ghcOpts = ("-w":) $ map ("-Werror=" ++) warnings

matchTemplate
  :: Monad m
  => (forall a. Doc -> m a)
  -> SolutionConfig
  -> Int
  -> [E.Extension]
  -> String
  -> String
  -> E.Module E.SrcSpanInfo
  -> m ()
matchTemplate reject config context exts template submission submissionAST =
  runMatchTestOn reject exts template submissionAST $ \case
    Fail loc -> mapM_ (rejectMatch rejectWithHint config context template submission) loc
      where
        rejectWithHint = rejectWithMessage reject rejectHint
    Ok ()    -> return ()

catchSampleSolutionClone
  :: Monad m
  => (forall a. Doc -> m a)
  -> m ()
  -> [E.Extension]
  -> String
  -> E.Module E.SrcSpanInfo
  -> m Bool
catchSampleSolutionClone reject displayMessage exts sample submission =
  runMatchTestOn reject exts sample submission $ \case
    Fail loc | any missingOrDifferent loc
      -> pure False
    _ -> displayMessage >> pure True
  where
    missingOrDifferent (SrcSpanInfo _ OnlySubmission _) = False
    missingOrDifferent _                                = True

runMatchTestOn
  :: Monad m
  => (forall a. Doc -> m a)
  -> [E.Extension]
  -> String
  -> E.Module E.SrcSpanInfo
  -> (Result () -> m b)
  -> m b
runMatchTestOn reject exts rawTemplate submission whatToDo = do
  template  <- parse reject exts rawTemplate
  case Match.test template submission of
    Continue -> reject [SI.i|Haskell.Template.Central.matchTemplate:
#{informTutorMessage}|]
    otherResult -> whatToDo otherResult

deriving instance Typeable Counts

handleCounts
  :: MonadIO m
  => (forall a. Doc -> m a)
  -> IO (Counts, String -> String)
  -> m ()
handleCounts reject runResult = do
  result <- liftIO runResult
  case result of
    (Counts {errors = 0, failures = 0}, _) -> pure ()
    (Counts {failures = 0}, f) -> do
      reject $ vcat [ "Some error(s) occurred before fully testing the submission:", empty, string (f "") ]
      -- e.g. quickcheck timeout errors
    (_, f) -> reject (string (f ""))

checkResult
  :: Monad m
  => (forall b. Doc -> m b)
  -> Either InterpreterError a
  -> (Doc -> m ())
  -> Maybe Natural
  -> (a -> m ())
  -> m ()
checkResult reject result handleError mErrorLimit handleResult = case result of
  Right result' -> handleResult result'
  Left (WontCompile msgs) -> handleError $ string
    $ intercalate "\n" $ amount
      $ map (enhanceErrorMsgWithAdditionalInfos . editFeedback . formatHyperlinks) $ filterWerrors msgs
  Left err -> reject $
    vcat ["An unexpected error occurred.",
          "This is usually not caused by a fault within your submission.",
          "Please contact your lecturers, providing the following error message:",
          nest 4 $ string $ show err]
  where
    amount = maybe id genericTake mErrorLimit
    filterWerrors xs = nubOrd
      -- 'nubOrd' is used only because hint provides duplicates for each error:
      -- issue filed at: https://github.com/haskell-hint/hint/issues/83
      [x | GhcError x <- xs
         , x /= "<no location info>: error: \nFailing due to -Werror."]
    -- This fixes the broken formatting of terminal hyperlinks in an error message
    formatHyperlinks = sub
      [re|(?x)
        \[
        \x1b]8;;
        (https?://[\w\.-]+(?:/[\w-]*)*/?)
        \x1b\\
        [\w-]*
        \x1b]8;;
        \x1b\\
        \]
      |]
      (\case
          -- only keep the capture group (valid link) and discard rest of the match
          (link:_) -> "[" ++ link ++ "]";
          []       -> []
      )

enhanceErrorMsgWithAdditionalInfos :: String -> String
enhanceErrorMsgWithAdditionalInfos errorMsg
  | errorMsg =~ [re|(?s)Conflicting definition.*In an equation|]
    = errorMsg
      ++ "    • Are you using pattern-matching with a pattern containing a variable with multiple occurrences?\n"
  | errorMsg =~
    [re|(?s)Couldn't match expected type .Bool. with actual type .\[[^\]]+\].*In a stmt of a list comprehension|]
    = errorMsg ++ "    • Are you trying to use '|' as a list constructor instead of ':'?\n"
  | otherwise = errorMsg


interpreter
  :: MonadInterpreter m
  => FilePath
  -> [E.Extension]
  -> [String]
  -> m (IO (Counts, ShowS))
interpreter dirname exts modules = do
  prepareInterpreter dirname exts modules
  interpret "TestHarness.run Test.test" (as :: IO (Counts, ShowS))

compiler :: MonadInterpreter m => FilePath -> [E.Extension] -> [String] -> m Bool
compiler dirname exts modules = do
  prepareInterpreter dirname exts modules
  interpret "Prelude.True" (as :: Bool)

prepareInterpreter :: MonadInterpreter m => FilePath -> [E.Extension] -> [String] -> m ()
prepareInterpreter dirname exts modules = do
  set [languageExtensions := map (readExt . E.prettyExtension) exts]
  reset -- Make sure nothing is available
  set [installedModulesInScope := False]
  set [searchPath := [dirname]]
  -- All modules can be imported in source files
  loadModules ("TestHarness" : modules)
  -- All export items from these modules are in scope for the interpreter evaluation
  setImports $ ["Prelude", "Test.HUnit", "TestHarness"] ++ ["Test" | "Test" `elem` modules]
  where
    readExt input = fromMaybe (UnknownExtension input) $ readMaybe input

parse
  :: Monad m
  => (forall a. Doc -> m a)
  -> [E.Extension]
  -> String
  -> m (E.Module E.SrcSpanInfo)
parse reject' exts' m = case E.readExtensions m of
  Nothing -> reject' "cannot parse LANGUAGE pragmas at top of file"
  Just (_, exts) ->
    let parseMode = P.defaultParseMode
                    { P.extensions = exts ++ exts' }
    in case P.parseModuleWithMode parseMode m of
         P.ParseOk a -> return a
         P.ParseFailed loc _ ->
           rejectParse reject' m loc

rejectParse :: (Doc -> t) -> String -> E.SrcLoc -> t
rejectParse reject' m loc =
  let (lPre, _) = splitAt (E.srcLine loc) $ lines m
      lPre'     = takeEnd 3 lPre
      tag       = replicate (E.srcColumn loc - 1) '.' ++ "^"
  in reject' $ vcat
       ["Syntax error (your submission is no Haskell program):",
        bloc $ lPre' ++ [tag]]

rejectMatch
  :: Applicative m
  => (forall a. Doc -> m a)
  -> SolutionConfig
  -> Int
  -> String
  -> String
  -> Location
  -> m ()
rejectMatch reject config context i b l = case l of
  SrcSpanInfoPair w sp1 sp2 ->
    unless (allowedOperation w allowModifying) $ reject $ vcat
      ["Your submission does not fit the template:" , empty,
       "Template:"   , bloc $ highlight_ssi sp1 context i,
       "Submission:" , bloc $ highlight_ssi sp2 context b]
  SrcSpanInfo w OnlyTemplate sp ->
    unless (allowedOperation w allowRemoving) $ reject $ vcat
      ["Missing within your submission:",
       "Template:",
       bloc $ highlight_ssi sp context i]
  SrcSpanInfo w OnlySubmission sp ->
    unless (allowedOperation w allowAdding) $ reject $ vcat
      ["Only within your submission (but not within the template):",
       bloc $ highlight_ssi sp context b]
  where
    allowedOperation what conf = what `notElem` preventChangeTo
      && runIdentity (conf config)
    preventChangeTo = [CompleteModule, HeadOfModule, ModuleImport, Pragma]

bloc :: [String] -> Doc
bloc codeLines =
  let dash = string $ '+' : replicate 30 '-'
  in  vcat [ dash, vcat $ map (string . ("| " ++)) codeLines, dash ]

splitConfigAndModules
  :: Monad m
  => (forall a. Doc -> m a)
  -> String -> m (SolutionConfigOpt, [String])
splitConfigAndModules reject configAndModules =
  either (reject . string . ("Error while parsing config:\n" <>) . show)
         (return . (,rawModules))
         eConfig
  where
    configJson:rawModules = splitModules False configAndModules
    eConfig :: Either ParseException SolutionConfigOpt
    eConfig = decodeEither' $ BS.pack configJson

addDefaults :: Monad m => (forall a. Doc -> m a) -> SolutionConfigOpt -> m SolutionConfig
addDefaults reject f = maybe
  (reject "There is a required configuration parameter missing.")
  return
  $ toMaybeSolutionConfig $ combineConfigs f defaultSolutionConfig

splitModules :: Bool -> String -> [String]
splitModules dropFirst = map unlines
  . (if dropFirst then drop 1 else id)
  . splitBy (isPrefixOf "---")
  . lines

splitBy :: (t -> Bool) -> [t] -> [[t]]
splitBy p = dropOdd . groupBy (\l r -> not (p l) && not (p r))
  where
   dropOdd [] = []
   dropOdd [x] = [x]
   dropOdd (x:_:xs) = x:dropOdd xs

unsafeTemplateSegment :: String -> String
unsafeTemplateSegment task = either id id $ do
  let (config, modules) = fromMaybe (defaultSolutionConfig, []) $
        splitConfigAndModules (const Nothing) task
      exts = maybe [] (runIdentity . configLanguageExtensions) $ addDefaults (const Nothing) config
  snd . fst <$> nameModules Left exts modules

nameModules
  :: Monad m
  => (forall a. String -> m a)
  -> [E.Extension]
  -> [String]
  -> m ((String, String), [(String, String)])
nameModules reject exts modules =
  case withNames exts modules of
    P.ParseFailed _   msg  ->
      reject $ "Please contact a tutor sending the following error report:\n" <> msg
    P.ParseOk [] -> reject "No modules"
    P.ParseOk (m:ms) -> return (m,ms)

withNames :: [E.Extension] -> [String] -> P.ParseResult [(String, String)]
withNames exts mods =
  (`zip` mods) <$> mapM (fmap moduleName . E.parseFileContentsWithExts exts) mods

moduleName :: E.Module l -> String
moduleName (E.Module _ (Just (E.ModuleHead _ (E.ModuleName _ n) _ _)) _ _ _) = n
moduleName (E.Module _ Nothing _ _ _) = "Main"
moduleName _                          = error "unsupported module type"

processConfig
  :: Monad m
  => (forall a. Doc -> m a)
  -- ^ display a message and fail
  -> (Doc -> m ())
  -- ^ display a message and continue
  -> String
  -- ^ raw configuration
  -> m (FSolutionConfig Identity, (String,String), [(String,String)])
processConfig reject inform rawConfig = do
  (config, modules) <- splitConfigAndModules reject rawConfig
  inform $ string $ "Parsed the following setting options:\n" ++ show config
  completedConfig <- addDefaults reject config
  inform $ string $ "Completed configuration to:\n" ++ show completedConfig
  let exts = runIdentity $ configLanguageExtensions completedConfig
  ((m,s), ms) <- nameModules (reject . string) exts modules
  return (completedConfig, (m,s), ms)

checkUnsafe :: Monad m => (forall a. Doc -> m a) -> String -> m ()
checkUnsafe reject rawFile =  do
  when ("System.IO.Unsafe" `isInfixOf` rawFile)
    $ reject "wants to use System.IO.Unsafe"
  when ("unsafePerformIO"  `isInfixOf` rawFile)
    $ reject "wants to use unsafePerformIO"

informTutorMessage :: String
informTutorMessage =
  [SI.i|Please inform a tutor about this issue providing your submission and this message.|]

rejectWithMessage :: (forall a. Doc -> m a) -> Doc -> Doc -> m b
rejectWithMessage reject m = reject . vcat . (: [empty, m])

writeModules
  :: MonadIO m
  => (FilePath, String)
  -> [(FilePath, String)]
  -> [Char]
  -> m ([String], String)
writeModules (moduleName', submission) others dirname = do
  files <- liftIO $ ((moduleName', submission) : others)
    `forM` \(mName, contents) -> do
    let fname = dirname </> mName <.> "hs"
    strictWriteFile fname contents
    return fname
  let existingModules = map takeBaseName
        $ filter ((".hs" ==) . takeExtension)
        $ filter (`notElem` [".",".."]) files
      modules = ["Test"] `union` existingModules
      submissionFile = dirname </> (moduleName' <.> "hs")
  liftIO $ do
    unless ("Test" `elem` existingModules) $
      strictWriteFile (dirname </> "Test" <.> "hs") $ testModule moduleName'
    strictWriteFile (dirname </> "TestHelper" <.> "hs") testHelperContents
    strictWriteFile (dirname </> "TestHarness" <.> "hs")
      $ testHarnessFor submissionFile
  pure (modules, submissionFile)
  where
    testHarnessFor file =
      let quoted xs = '"' : xs ++ "\""
      in replace (quoted "Submission.hs") (quoted file) testHarnessContents
    testModule :: String -> String
    testModule s = [SI.i|module Test (test) where
import qualified #{s} (test)
test = #{s}.test|]

testPhases
  :: MonadIO m
  => (forall a. Doc -> m a)
  -> (Doc -> m ())
  -> String
  -> String
  -> [String]
  -> SolutionConfig
  -> String
  -> FilePath
  -> [StateT (E.Module E.SrcSpanInfo, E.Module (Scoped E.SrcSpanInfo)) m ()]
testPhases reject inform template submissionFile modules config@SolutionConfig {..} submission dirname =
  [ do
    -- Reject if the submission does not parse; otherwise commit both the abstract syntax tree and
    -- annotated abstract syntax tree with default language extensions baked in.
    ast <- lift (parse reject exts submission)

    case ast of
      E.Module l mHead pragmas imports decls -> do
        let newPragmas = E.LanguagePragma l (map (E.Ident l . E.prettyExtension) exts) :  pragmas
            ast' = E.Module l mHead newPragmas imports decls

        baseEnv <- liftIO loadBase
        put (ast, annotate baseEnv ast')
        pure ()
      _ -> error "unexpected module type at testPhases"

  ,
    -- Reject on task template violations according to settings (modifying, adding, deleting).
    gets fst >>= (lift . matchTemplate reject config 2 exts template submission)
  ,
    lift $
    do
    -- Reject if submission does not compile with provided hidden modules,
    -- but without Test module.
    compilation <- liftIO $ unsafeRunInterpreterWithArgs
      -- disable default warnings (bleed into error report if code doesn't compile)
      ["-w"]
      (compiler dirname exts noTest)
    checkResult reject compilation reject Nothing $ const $ return ()

    -- Reject if submission does not compile with provided hidden modules.
    -- This only runs when allowModifying is set to True in the config
    -- and displays a custom message telling students not to change type signatures.
    when (runIdentity allowModifying) $ do
      compilationWithTests <- liftIO $ runInterpreter $
        compiler dirname exts modules
      checkResult reject compilationWithTests signatureError Nothing $ const $ return ()
  ,
    -- Reject if GHC warnings configured as errors are triggered by submission.
    lift $ compileAndCheck rejectWithHint (runIdentity configGhcErrors)
  ,
    do
    -- Reject if HLint warnings configured as errors are triggered by submission.
    lift $ void $ hlintFeedback rejectWithHint (runIdentity configHlintErrors)

    -- Reject if checks on maybe values encounter a hit and were configured to reject.
    when (Reject == runIdentity (status maybeDetectionConfig)) $
      gets snd >>= (lift . void . getMaybeFeedback rejectWithHint maybeDetectionConfig exts)

    -- Reject if checks on guards return findings
    when (Reject == runIdentity (guardStatus $ runIdentity detectGuard)) $
      gets snd >>= (lift . void . getGuardsFeedback reject rejectWithHint (runIdentity detectGuard))
  ,
    lift $ do
    -- Reject if test suite fails for submission.
    result <- liftIO $ runInterpreter (interpreter dirname exts modules)
    checkResult reject result reject Nothing $ handleCounts reject
  ,
    do
    -- Displays GHC warnings configured as non-errors triggered by submission.
    lift $ compileAndCheck inform (runIdentity configGhcWarnings)

    -- Displays HLint suggestions configured as non-errors triggered by submission.
    lift $ void $ hlintFeedback inform (runIdentity configHlintSuggestions)

    -- Display suggestions involving checks on maybe values if configured as hints.
    when (Hint == runIdentity (status maybeDetectionConfig)) $
      gets snd >>= (lift . void . getMaybeFeedback inform maybeDetectionConfig exts)

    -- Display findings from guard checks
    when (Hint == runIdentity (guardStatus $ runIdentity detectGuard)) $
      gets snd >>= (lift . void . getGuardsFeedback reject inform (runIdentity detectGuard))
  ]
  where
    maybeDetectionConfig = runIdentity detectOpportunitiesToUseCaseOfWithMaybe
    noTest = delete "Test" modules
    exts = runIdentity configLanguageExtensions

    ghcLimit = runIdentity configGhcLimit
    compileAndCheck info = compileWithArgsAndCheck dirname reject info noTest ghcLimit exts

    hlintLimit = runIdentity configHlintSuggestionsLimit
    hlintGroups = runIdentity configHlintGroups
    hlintRules = runIdentity configHlintRules
    hlintFeedback info = getHlintFeedback info dirname submissionFile exts hlintGroups hlintRules hlintLimit

    rejectWithHint = rejectWithMessage reject rejectHint

    signatureError = const $ rejectWithHint $ string [SI.iii|
      Your code is not compatible with the test suite.
      Please do adhere to type requirements expressed in the given code template.
      |]

checkLineLength :: Applicative m => (forall a. Doc -> m a) -> String -> Natural -> m ()
checkLineLength reject code maxLength = case hasLonger of
  [] -> pure ()
  xs -> rejectWithHint $ separated
    [ "Your submission contains overlong lines:"
    , separated xs
    , "The maximum line length allowed is" <+> string (show maxLength) <> "."
    ]
  where
    codeLines = lines code
    hasLonger =
      [ format i l lineLength
      | (i, l) <- zip [1..] codeLines
      , let lineLength = length l
      , fromIntegral lineLength > maxLength
      ]
    format i l lineLength = nest 2 $ vcat
      [ "Line" <+> int i <+> "(length" <+> int lineLength <> "):"
      , string l
      ]
    separated = vcat . punctuate linebreak
    rejectWithHint = rejectWithMessage reject rejectHint
