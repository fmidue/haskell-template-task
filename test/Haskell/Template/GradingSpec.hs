{-# LANGUAGE QuasiQuotes #-}

module Haskell.Template.GradingSpec where

import Data.Aeson (ToJSON)
import Data.Either (isRight)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (fromMaybe)
import qualified Data.String.Interpolate as SI (i)
import Data.Text (unpack)
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Yaml.Pretty (defConfig, encodePretty, setConfCompare)
import Haskell.Template.Helper (evaluateGrade)
import Haskell.Template.Task (
  FCaseOfWithMaybeConfig (..),
  FSolutionConfig (..),
  SolutionConfigOpt,
  Status (..),
  defaultCode,
  defaultSolutionConfig,
 )
import Test.Hspec (Spec, describe, it, shouldSatisfy)

adjustedDefaultConfig :: SolutionConfigOpt
adjustedDefaultConfig =
  defaultSolutionConfig {
    addRunButton = Just False
    , configGhcErrors = Just []
    , configGhcWarnings = Just []
    , configHlintErrors = Just []
    , configHlintSuggestions = Just []
    , rigorousValidation = Just False
    , detectOpportunitiesToUseCaseOfWithMaybe =
        Just $
          CaseOfWithMaybeConfig {
            status = Just Ignore
            , offerReplacement = Just False
            , additionalMessage = Just Nothing
            }
    }

encode :: ToJSON a => a -> Maybe String -> String
encode doc override =
  encodeConfig doc ++ "\n" ++ fromMaybe "" override ++ "\n" ++ defaultCodeModules
  where
    defaultCodeModules = unlines $ dropWhile (not . isPrefixOf "---") (lines defaultCode)

encodeConfig :: ToJSON a => a -> String
encodeConfig = unpack . decodeUtf8Lenient . encodePretty (setConfCompare compare defConfig)

maybeTaskConfig :: Status -> String
maybeTaskConfig maybeStatus =
  encodeConfig (maybeConfig maybeStatus)
    ++ [SI.i|
---
module Solution where

import Prelude
import Data.Maybe
import Test.HUnit (Test (..), assertFailure)

value :: Maybe Int -> Int
value mVal = undefined

test :: [Test]
test = undefined
---
module SampleSolution where

import Prelude
import Data.Maybe
import Test.HUnit (Test (..), assertFailure)

value :: Maybe Int -> Int
value mVal = if isJust mVal then fromJust mVal else 0

test :: [Test]
test = []
|]

maybeConfig :: Status -> SolutionConfigOpt
maybeConfig maybeStatus =
  adjustedDefaultConfig {
    detectOpportunitiesToUseCaseOfWithMaybe =
      Just $
        CaseOfWithMaybeConfig {
          status = Just maybeStatus
          , offerReplacement = Just $ case maybeStatus of
              Ignore -> False
              _ -> True
          , additionalMessage = Just Nothing
          }
    }

maybeModule :: String -> String
maybeModule testBody =
  [SI.i|module Solution where
import Prelude
import Data.Maybe
import Test.HUnit (Test (..), assertFailure)

value :: Maybe Int -> Int
value mVal = if isJust mVal then fromJust mVal else 0

test :: [Test]
test = #{testBody}|]

spec :: Spec
spec = describe "Grading" $ do
  it "doesn't parse the submission when syntaxCutoff is set to 'CodeWidth' and disableSemantics is true" $ do
    result <-
      evaluateGrade
        (encode adjustedDefaultConfig $ Just $ unlines ["syntaxCutoff: CodeWidth", "disableSemantics: true"])
        [SI.i|module Main where

main ::
|]

    result `shouldSatisfy` \(mResult, _) -> isRight mResult
  it "parses the submission" $ do
    result <-
      evaluateGrade
        (encode adjustedDefaultConfig Nothing)
        [SI.i|module Main where

main ::
|]

    result `shouldSatisfy` \(mResult, _) -> case mResult of
      Left err -> "your submission is no Haskell program" `isInfixOf` err
      Right _ -> False
