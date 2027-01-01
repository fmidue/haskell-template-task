{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Haskell.Template.ConfigSpec where

import Autolib.Reader (reading)
import Autolib.ToDoc (render, toDoc)
import Control.Exception (IOException, try)
import Data.Either (isRight)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (dropWhileEnd, isInfixOf)
import Haskell.Template.Config (
  CaseOfWithMaybeConfig (..),
  CodeAnalysisConfig (..),
  ConfigSetting (..),
  FeedbackConfig (..),
  GhcAnalysisConfig (..),
  HaskellConfig (..),
  HlintAnalysisConfig (..),
  RunnerConfig (..),
  Status (..),
  TaskConfig (..),
  TemplateConfig (..),
  defaultCode,
  encodeToYaml,
  defaultHaskellConfig,
  processConfig,
 )
import Haskell.Template.Helper (adjustedDefaultConfig, encode)
import Haskell.Template.Task (checkConfig)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

import Data.Aeson (Value (..), toJSON)
import Data.Aeson.Key (fromString)
import Data.Aeson.KeyMap (delete)
import qualified Data.Aeson.KeyMap as KM (lookup, member)
import Data.Aeson.Types (emptyObject, parseEither, parseJSON)
import Data.Either.Extra (mapLeft)
import qualified Data.String.Interpolate as SI (i)

evaluateCheck :: String -> IO (Either String (), [String])
evaluateCheck configString = withSystemTempDirectory "haskell-template-task" $ \dir -> do
  ref <- newIORef id

  let updateInform doc = modifyIORef ref (\is -> is . (show doc :))

  result <-
    ( try $ do
        configWithModules <- processConfig (fail . show) updateInform configString
        checkConfig (fail . show) updateInform dir configWithModules
    )
      :: IO (Either IOException ())

  infos <- readIORef ref

  pure (mapLeft show result, infos [])

normalizeHaskellConfig :: HaskellConfig -> HaskellConfig
normalizeHaskellConfig (HaskellConfig (config, (taskName, template), modules)) =
  HaskellConfig
    ( config
    , (taskName, normalizeTrailingNewlines template)
    , [(name, normalizeTrailingNewlines source) | (name, source) <- modules]
    )
  where
    normalizeTrailingNewlines = dropWhileEnd (== '\n')

spec :: Spec
spec = describe "Task config" $ do
  describe "HaskellConfig" $ do
    it "round-trips through ToDoc and Reader" $ do
      let
        config = defaultHaskellConfig
        rendered = render $ toDoc config
        roundTripped = reading rendered :: HaskellConfig

      show (normalizeHaskellConfig roundTripped)
        `shouldBe` show (normalizeHaskellConfig config)

  describe "fromEmptyObject" $ do
    it "accepts an empty object as TemplateConfig" $
      (parseEither parseJSON emptyObject :: Either String (TemplateConfig ConfigSetting))
        `shouldSatisfy` isRight
    it "accepts an empty object as FeedbackConfig" $
      (parseEither parseJSON emptyObject :: Either String FeedbackConfig)
        `shouldSatisfy` isRight

  describe "processConfig" $ do
    it "separates the initial module from the other modules in order" $ do
      let code =
            unlines
              [ encodeToYaml adjustedDefaultConfig
              , "---"
              , "module Task where"
              , "---"
              , "module A where"
              , "---"
              , "module B where"
              ]
      config <- processConfig (fail . show) (const $ pure ()) code
      moduleName config `shouldBe` "Task"
      initialCode config `shouldBe` "module Task where\n"
      otherModules config `shouldBe` [("A", "module A where\n"), ("B", "module B where\n")]

  describe "defaultCode" $ do
    it "should have rigorousValidation enabled" $ do
      HaskellConfig {taskConfig = config} <- processConfig (fail . show) (const $ pure ()) defaultCode

      value (rigorousValidation config) `shouldBe` True
    it "tracks every configured default" $ do
      HaskellConfig {taskConfig = config} <- processConfig (fail . show) (const $ pure ()) defaultCode

      let
        template = templateConfig config
        runner = runnerConfig config
        codeAnalysis = codeAnalysisConfig config
        ghcAnalysis = ghcAnalysisConfig codeAnalysis
        hlintAnalysis = hlintAnalysisConfig codeAnalysis
        maybeConfig = detectOpportunitiesToUseCaseOfWithMaybe codeAnalysis
        feedback = feedbackConfig config
      [ isInjected $ allowAdding template
        , isInjected $ allowModifying template
        , isInjected $ allowRemoving template
        , isInjected $ addCodeWorldEditButton runner
        , isInjected $ addCodeWorldPartialRenderButton runner
        , isInjected $ languageExtensions config
        , isInjected $ maxLineLength config
        , isInjected $ ghcLimit ghcAnalysis
        , isInjected $ hlintGroups hlintAnalysis
        , isInjected $ hlintRules hlintAnalysis
        , isInjected $ hlintSuggestionsLimit hlintAnalysis
        , isInjected $ offerReplacement maybeConfig
        , isInjected $ additionalMessage maybeConfig
        , isInjected $ syntaxCutoff feedback
        , isInjected $ disableSemantics feedback
        , isInjected $ provideSampleSolution feedback
        , isInjected $ messageOnCloningSampleSolution feedback
        ]
        `shouldBe` replicate 17 True
    it "omits defaulted values when encoding config" $ do
      HaskellConfig {taskConfig = config} <- processConfig (fail . show) (const $ pure ()) defaultCode

      toJSON config `shouldSatisfy` \case
        Object fields ->
          KM.member (fromString "rigorousValidation") fields
            && KM.member (fromString "templateConfig") fields
            && KM.member (fromString "runnerConfig") fields
            && not (KM.member (fromString "languageExtensions") fields)
            && KM.member (fromString "codeAnalysisConfig") fields
            && KM.member (fromString "feedbackConfig") fields
            && case KM.lookup (fromString "runnerConfig") fields of
              Just (Object runner) ->
                KM.member (fromString "addRunButton") runner
                  && not (KM.member (fromString "addCodeWorldEditButton") runner)
                  && not (KM.member (fromString "addCodeWorldPartialRenderButton") runner)
              _ -> False
        _ -> False
    it "omits injected Nothing but preserves explicitly supplied Nothing" $ do
      let
        injected =
          toJSON $
            CaseOfWithMaybeConfig
              (ConfigSetting False Ignore)
              (ConfigSetting False True)
              (ConfigSetting True Nothing)
        explicit =
          toJSON $
            CaseOfWithMaybeConfig
              (ConfigSetting False Ignore)
              (ConfigSetting False True)
              (ConfigSetting False Nothing)
        additionalMessageKey = fromString "additionalMessage"

      injected `shouldSatisfy` \case
        Object fields -> not $ KM.member additionalMessageKey fields
        _ -> False
      explicit `shouldSatisfy` \case
        Object fields -> KM.lookup additionalMessageKey fields == Just Null
        _ -> False
    it "preserves explicit null and omits missing optional settings" $ do
      let explicitNullConfig =
            encodeMaybeConfig
              [SI.i|    status: Hint
    additionalMessage: null
|]

      HaskellConfig {taskConfig = configWithNull} <- processConfig (fail . show) (const $ pure ()) explicitNullConfig
      let encodedWithNull = toJSON configWithNull
      additionalMessageFromJSON encodedWithNull `shouldBe` Just Null
      (toJSON <$> (parseEither parseJSON encodedWithNull :: Either String TaskConfig))
        `shouldBe` Right encodedWithNull

      HaskellConfig {taskConfig = configWithoutSetting} <-
        processConfig
          (fail . show)
          (const $ pure ())
          (encodeMaybeConfig "    status: Hint\n")
      let encodedWithoutSetting = toJSON configWithoutSetting
      additionalMessageFromJSON encodedWithoutSetting `shouldBe` Nothing
      (toJSON <$> (parseEither parseJSON encodedWithoutSetting :: Either String TaskConfig))
        `shouldBe` Right encodedWithoutSetting
    it "should provide a complete config whose sample solution passes grading without any findings" $ do
      result <- evaluateCheck defaultCode

      result `shouldSatisfy` \(mRejection, _) -> isRight mRejection
    it "marks explicit values as not defaulted" $ do
      HaskellConfig {taskConfig = config} <-
        processConfig
          (fail . show)
          (const $ pure ())
          (encodeMaybeConfig "    status: Reject\n    offerReplacement: false\n")

      let maybeConfig = detectOpportunitiesToUseCaseOfWithMaybe $ codeAnalysisConfig config
      isInjected (offerReplacement maybeConfig) `shouldBe` False
      value (offerReplacement maybeConfig) `shouldBe` False
  describe "detectOpportunitiesToUseCaseOfWithMaybe" $ do
    it "should reject config where status is not specified" $ do
      result <-
        evaluateCheck $
          encodeMaybeConfig "    {}\n"

      result `shouldSatisfy` \(mRejection, _) -> case mRejection of
        Right () -> False
        Left errorMsg ->
          "Error in $.codeAnalysisConfig.detectOpportunitiesToUseCaseOfWithMaybe: key \\\"status\\\" not found"
            `isInfixOf` errorMsg
    it "provides default values for 'offerReplacement' and 'additionalMessage'" $ do
      result <-
        evaluateCheck $
          encodeMaybeConfig "    status: Reject\n"

      let expectedConfig =
            CaseOfWithMaybeConfig (ConfigSetting False Reject) (ConfigSetting True True) (ConfigSetting True Nothing)

      result `shouldSatisfy` \(mRejection, infos) ->
        isRight mRejection && any (isInfixOf (show expectedConfig)) infos
    it "should not allow to provide offerReplacement without setting status" $ do
      result <-
        evaluateCheck $
          encodeMaybeConfig "    offerReplacement: false\n"
      result `shouldSatisfy` \(mRejection, _) -> case mRejection of
        Right () -> False
        Left errorMsg ->
          "Error in $.codeAnalysisConfig.detectOpportunitiesToUseCaseOfWithMaybe: key \\\"status\\\" not found"
            `isInfixOf` errorMsg
    it "should not allow to provide additionalMessage without setting status" $ do
      result <-
        evaluateCheck $
          encodeMaybeConfig "    additionalMessage: \"hello world\"\n"
      result `shouldSatisfy` \(mRejection, _) -> case mRejection of
        Right () -> False
        Left errorMsg ->
          "Error in $.codeAnalysisConfig.detectOpportunitiesToUseCaseOfWithMaybe: key \\\"status\\\" not found"
            `isInfixOf` errorMsg
    it "should prefer explicit value over default" $ do
      result <-
        evaluateCheck $
          encodeMaybeConfig
            [SI.i|    status: Reject
    offerReplacement: false
|]

      let expectedConfig =
            CaseOfWithMaybeConfig (ConfigSetting False Reject) (ConfigSetting False False) (ConfigSetting True Nothing)

      result `shouldSatisfy` \(mRejection, infos) ->
        isRight mRejection && any (isInfixOf (show expectedConfig)) infos
    it "should correctly handle explicit Ignore status without other overrides" $ do
      result <-
        evaluateCheck $
          encodeMaybeConfig "    status: Ignore\n"

      let expectedConfig =
            CaseOfWithMaybeConfig (ConfigSetting False Ignore) (ConfigSetting True False) (ConfigSetting True Nothing)

      result `shouldSatisfy` \(mRejection, infos) ->
        isRight mRejection && any (isInfixOf (show expectedConfig)) infos
    it "should not allow to set offerReplacement to true when status is set to Ignore" $ do
      result <-
        evaluateCheck $
          encodeMaybeConfig
            [SI.i|    status: Ignore
    offerReplacement: true
|]
      result `shouldSatisfy` \(mRejection, _) -> case mRejection of
        Right () -> False
        Left errorMsg -> "Cannot set 'offerReplacement' to true when 'status' is 'Ignore'" `isInfixOf` errorMsg
    it "should not allow to provide an additionalMessage when status is set to Ignore" $ do
      result <-
        evaluateCheck $
          encodeMaybeConfig
            [SI.i|    status: Ignore
    additionalMessage: "hello world"
|]
      result `shouldSatisfy` \(mRejection, _) -> case mRejection of
        Right () -> False
        Left errorMsg -> "Cannot set an 'additionalMessage' when 'status' is 'Ignore'" `isInfixOf` errorMsg
    it "should reject config with misspelled field" $ do
      result <-
        evaluateCheck $
          encodeMaybeConfig
            [SI.i|    status: Hint
    aditionalMessage: "hello world" \# no-spell-check
|]
      result `shouldSatisfy` \(mRejection, _) -> case mRejection of
        Right () -> False
        Left errorMsg -> "Unknown or forbidden fields: aditionalMessage" `isInfixOf` errorMsg -- no-spell-check

encodeMaybeConfig :: String -> String
encodeMaybeConfig maybeFields =
  encode (withoutCodeAnalysis adjustedDefaultConfig)
    $ Just
    $ unlines
      [ "codeAnalysisConfig:"
      , "  ghcAnalysisConfig:"
      , "    ghcErrors: []"
      , "    ghcWarnings: []"
      , "  hlintAnalysisConfig:"
      , "    hlintErrors: []"
      , "    hlintSuggestions: []"
      , "  detectOpportunitiesToUseCaseOfWithMaybe:"
      ]
      ++ maybeFields
      ++ "  detectOpportunitiesToSimplifyGuards: Hint\n"
  where
    withoutCodeAnalysis config = case toJSON config of
      Object fields ->
        Object $ delete (fromString "codeAnalysisConfig") fields
      _ -> error "TaskConfig must encode as an object"

additionalMessageFromJSON :: Value -> Maybe Value
additionalMessageFromJSON = \case
  Object fields -> do
    Object codeAnalysis <- KM.lookup (fromString "codeAnalysisConfig") fields
    Object maybeConfig <-
      KM.lookup (fromString "detectOpportunitiesToUseCaseOfWithMaybe") codeAnalysis
    KM.lookup (fromString "additionalMessage") maybeConfig
  _ -> Nothing
