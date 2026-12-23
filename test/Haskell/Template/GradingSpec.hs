{-# LANGUAGE QuasiQuotes #-}

module Haskell.Template.GradingSpec where

import Data.Either (isRight)
import Data.List (isInfixOf)
import qualified Data.String.Interpolate as SI (i)
import Haskell.Template.Config (ConfigSetting (..), FeedbackConfig (..), FeedbackPhase (..), TaskConfig (..))
import Haskell.Template.Helper (defaultConfig, encode, evaluateGrade)
import Test.Hspec (Spec, describe, it, shouldSatisfy)

spec :: Spec
spec = describe "Grading" $ do
  it "doesn't parse the submission when syntaxCutoff is set to 'CodeWidth' and disableSemantics is true" $ do
    let feedback = value $ feedbackConfig defaultConfig
    result <-
      evaluateGrade
        ( encode
            ( defaultConfig {
                feedbackConfig =
                  ConfigSetting False $
                    feedback {
                      syntaxCutoff = ConfigSetting False CodeWidth
                      , disableSemantics = ConfigSetting False True
                      }
                }
            )
            Nothing
        )
        [SI.i|module Main where

main ::
|]

    result `shouldSatisfy` \(mResult, _) -> isRight mResult
  it "parses the submission" $ do
    result <-
      evaluateGrade
        (encode defaultConfig Nothing)
        [SI.i|module Main where

main ::
|]

    result `shouldSatisfy` \(mResult, _) -> case mResult of
      Left err -> "your submission is no Haskell program" `isInfixOf` err
      Right _ -> False
