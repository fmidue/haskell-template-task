{-# LANGUAGE QuasiQuotes #-}

module Haskell.Template.GradingSpec where

import Control.Exception (IOException, try)
import Data.Aeson (ToJSON)
import Data.Either.Extra (isRight, mapLeft)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (fromMaybe)
import qualified Data.String.Interpolate as SI (i)
import Data.Text (unpack)
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Yaml.Pretty (defConfig, encodePretty, setConfCompare)
import Haskell.Template.Task (
  FCaseOfWithMaybeConfig (..),
  FSolutionConfig (..),
  SolutionConfigOpt,
  Status (..),
  defaultCode,
  defaultSolutionConfig,
  grade,
 )
import Language.Haskell.Exts (Extension (..), KnownExtension (..))
import System.IO.Temp (withSystemTempDirectory)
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

evaluateGrade :: String -> String -> IO (Either String Bool, [String])
evaluateGrade configString submission = withSystemTempDirectory "haskell-template-task" $ \dir -> do
  ref <- newIORef id

  let updateInform doc = modifyIORef ref (\is -> is . (show doc :))

  result <- try (grade id id (fail . show) updateInform dir configString submission) :: IO (Either IOException Bool)

  infos <- readIORef ref

  pure (mapLeft show result, infos [])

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
  it "provides maybe suggestions when configured" $ do
    let source = maybeModule "[]"
    result <- evaluateGrade (maybeTaskConfig Hint) source

    result `shouldSatisfy` \(mResult, infos) ->
      isRight mResult
        && any
          ( \info ->
              "Perhaps:" `isInfixOf` info
                && "case mVal of" `isInfixOf` info
          )
          infos
  it "doesn't provide maybe suggestions when configured to Ignore" $ do
    let source = maybeModule "[]"
    result <- evaluateGrade (maybeTaskConfig Ignore) source

    result `shouldSatisfy` \(mResult, infos) ->
      isRight mResult
        && not
          ( any
              ( \info ->
                  "Found:" `isInfixOf` info || "Perhaps:" `isInfixOf` info
              )
              infos
          )
  it "rejects maybe checks before running further checks when configured to Reject" $ do
    let source = maybeModule "[TestCase (assertFailure \"later test ran\")]"
    result <- evaluateGrade (maybeTaskConfig Reject) source

    result `shouldSatisfy` \(mResult, _) -> case mResult of
      Left err ->
        "Found:" `isInfixOf` err
          && not ("later test ran" `isInfixOf` err)
      Right _ -> False
  it "respects default language extensions" $ do
    let settings =
          encodeConfig ((maybeConfig Hint) {configLanguageExtensions = Just [DisableExtension ImplicitPrelude]})
    let taskConfig =
          [SI.i|#{settings}
---
module Solution where
import Data.Maybe
import Test.HUnit (Test (..), assertFailure)
import Helper

value mVal = undefined

test :: [Test]
test = undefined
---
module SampleSolution where
import Data.Maybe
import Test.HUnit (Test (..), assertFailure)
import Helper

value mVal = if isJust mVal then fromJust mVal else 0

test :: [Test]
test = []
---
module Helper where
import Prelude (Bool (..))

(/=) :: a -> a -> Bool
_ /= _ = False
|]

    let source =
          [SI.i|module Solution where
import Data.Maybe
import Test.HUnit (Test (..), assertFailure)
import Helper

value mVal = if mVal /= Nothing then fromJust mVal else 0

test :: [Test]
test = []|]

    result <- evaluateGrade taskConfig source

    result `shouldSatisfy` \(mResult, infos) -> isRight mResult && null infos
