{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Haskell.Template.ConfigSpec where

import Control.Exception (IOException, try)
import Data.Either (isRight)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (isInfixOf)
import Haskell.Template.Config (
  CaseOfWithMaybeConfig (..),
  CodeAnalysisConfig (..),
  ConfigSetting (..),
  FeedbackConfig (..),
  GhcAnalysisConfig (..),
  HlintAnalysisConfig (..),
  RunnerConfig (..),
  Status (..),
  TaskConfig (..),
  TemplateConfig (..),
  defaultCode,
  processConfig,
 )
import Haskell.Template.Helper (defaultConfig, encode)
import Haskell.Template.Task (check)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

import Data.Aeson (Value (..), toJSON)
import Data.Aeson.Key (fromString)
import Data.Aeson.KeyMap (delete)
import qualified Data.Aeson.KeyMap as KM (lookup, member)
import Data.Either.Extra (mapLeft)
import qualified Data.String.Interpolate as SI (i)

evaluateCheck :: String -> IO (Either String (), [String])
evaluateCheck configString = withSystemTempDirectory "haskell-template-task" $ \dir -> do
  ref <- newIORef id

  let updateInform doc = modifyIORef ref (\is -> is . (show doc :))

  result <- try (check (fail . show) updateInform dir configString) :: IO (Either IOException ())

  infos <- readIORef ref

  pure (mapLeft show result, infos [])

spec :: Spec
spec = describe "Task config" $ do
  describe "defaultCode" $ do
    it "should have rigorousValidation enabled" $ do
      (config, _, _) <- processConfig (fail . show) (const $ pure ()) defaultCode

      rigorousValidation config `shouldBe` True
    it "tracks every configured default" $ do
      (config, _, _) <- processConfig (fail . show) (const $ pure ()) defaultCode

      let
        template = value $ templateConfig config
        runner = runnerConfig config
        codeAnalysis = codeAnalysisConfig config
        ghcAnalysis = ghcAnalysisConfig codeAnalysis
        hlintAnalysis = hlintAnalysisConfig codeAnalysis
        maybeConfig = detectOpportunitiesToUseCaseOfWithMaybe codeAnalysis
        feedback = value $ feedbackConfig config
      [ isDefault $ templateConfig config
        , isDefault $ allowAdding template
        , isDefault $ allowModifying template
        , isDefault $ allowRemoving template
        , isDefault $ addCodeWorldEditButton runner
        , isDefault $ addCodeWorldPartialRenderButton runner
        , isDefault $ languageExtensions config
        , isDefault $ maxLineLength codeAnalysis
        , isDefault $ ghcLimit ghcAnalysis
        , isDefault $ hlintGroups hlintAnalysis
        , isDefault $ hlintRules hlintAnalysis
        , isDefault $ hlintSuggestionsLimit hlintAnalysis
        , isDefault $ offerReplacement maybeConfig
        , isDefault $ additionalMessage maybeConfig
        , isDefault $ feedbackConfig config
        , isDefault $ syntaxCutoff feedback
        , isDefault $ disableSemantics feedback
        , isDefault $ provideSampleSolution feedback
        , isDefault $ messageOnCloningSampleSolution feedback
        ]
        `shouldBe` replicate 19 True
    it "omits defaulted values when encoding config" $ do
      (config, _, _) <- processConfig (fail . show) (const $ pure ()) defaultCode

      toJSON config `shouldSatisfy` \case
        Object fields ->
          KM.member (fromString "rigorousValidation") fields
            && not (KM.member (fromString "templateConfig") fields)
            && KM.member (fromString "runnerConfig") fields
            && not (KM.member (fromString "languageExtensions") fields)
            && KM.member (fromString "codeAnalysisConfig") fields
            && not (KM.member (fromString "feedbackConfig") fields)
            && case KM.lookup (fromString "runnerConfig") fields of
              Just (Object runner) ->
                KM.member (fromString "addRunButton") runner
                  && not (KM.member (fromString "addCodeWorldEditButton") runner)
                  && not (KM.member (fromString "addCodeWorldPartialRenderButton") runner)
              _ -> False
        _ -> False
    it "should provide a complete config whose sample solution passes grading without any findings" $ do
      result <- evaluateCheck defaultCode

      result `shouldSatisfy` \(mRejection, _) -> isRight mRejection
    it "marks explicit values as not defaulted" $ do
      (config, _, _) <-
        processConfig
          (fail . show)
          (const $ pure ())
          (encodeMaybeConfig "    status: Reject\n    offerReplacement: false\n")

      let maybeConfig = detectOpportunitiesToUseCaseOfWithMaybe $ codeAnalysisConfig config
      isDefault (offerReplacement maybeConfig) `shouldBe` False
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
            CaseOfWithMaybeConfig Reject (ConfigSetting True True) (ConfigSetting True Nothing)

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
            CaseOfWithMaybeConfig Reject (ConfigSetting False False) (ConfigSetting True Nothing)

      result `shouldSatisfy` \(mRejection, infos) ->
        isRight mRejection && any (isInfixOf (show expectedConfig)) infos
    it "should correctly handle explicit Ignore status without other overrides" $ do
      result <-
        evaluateCheck $
          encodeMaybeConfig "    status: Ignore\n"

      let expectedConfig =
            CaseOfWithMaybeConfig Ignore (ConfigSetting True False) (ConfigSetting True Nothing)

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
  encode (withoutCodeAnalysis defaultConfig)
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
