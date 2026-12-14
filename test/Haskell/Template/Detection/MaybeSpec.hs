{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE QuasiQuotes #-}

module Haskell.Template.Detection.MaybeSpec where

-- jscpd:ignore-start
import Control.Monad.Identity (Identity (..))
import Data.Either (isRight)
import Data.List (isInfixOf)
import qualified Data.String.Interpolate as SI (i)
import Haskell.Template.Helper (adjustedDefaultConfig, encodeConfig, evaluateGrade)
import Haskell.Template.Task
import Language.Haskell.Exts (Extension (..), KnownExtension (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- jscpd:ignore-end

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

maybeCheckIO :: Bool -> Bool -> Maybe String -> String -> IO [String]
maybeCheckIO asError offerReplacement additionalMessage code = do
  codeAST <- parse (fail . show) [] code
  let config = CaseOfWithMaybeConfig {
      status = Identity $ if asError then Reject else Hint,
      offerReplacement = Identity offerReplacement,
      additionalMessage = Identity additionalMessage
    }
  getMaybeFeedback (pure . show) config [] codeAST

spec :: Spec
spec = do
  describe "grading" $ do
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
_ /= _ = False|]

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

  describe "getMaybeFeedback" $ do
    it "should suggest replacing if with case-of when applicable (isNothing)" $ do
        result <- maybeCheckIO False False (Just "Is there maybe a better way to express this?") [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Int
  def mVal = if isNothing mVal then -3 else fromJust mVal|]

        result `shouldBe` [
          [SI.i|Found:
  if isNothing mVal then -3 else fromJust mVal

Is there maybe a better way to express this?
|]
          ]
    it "should suggest replacing if with case-of when applicable (== Nothing)" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Int
  def mVal = if mVal == Nothing then -3 else fromJust mVal|]

        length result `shouldBe` 1
    it "should suggest replacing if with case-of when applicable (/= Nothing)" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Int
  def mVal = if mVal /= Nothing then fromJust mVal else -3|]

        length result `shouldBe` 1
    it "should suggest replacing if with case-of when applicable (isJust)" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Int
  def mVal = if isJust mVal then fromJust mVal else -3|]

        length result `shouldBe` 1
    it "should not suggest replacing if with case-of when condition is mixed" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Int
  def mVal = if isJust mVal && True then fromJust mVal else -3|]

        length result `shouldBe` 0
    it "should not suggest replacing if with case-of when condition is comparison with Just value" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Int
  def mVal = if mVal == Just 5 then fromJust mVal else -3|]

        length result `shouldBe` 0
    it "should not suggest replacing if with case-of when value is not used" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Int
  def mVal = if isJust mVal then 5 else -3|]

        length result `shouldBe` 0
    it "replacement should not introduce variable names that are already used or will be used later" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def mVal = let value = -3 in if isJust mVal then fromJust mVal else value

  def2 mVal = if isJust mVal then let value = 5 in fromJust mVal else -3

  def3 mVal = if isJust mVal then fromJust mVal * value else 0
    where value = 17

  def4 val = case val of
    [value] -> if isJust value then 2 * fromJust value else -1
    _ -> 0

  def5 mVal f = if isJust mVal then f (\\value -> fromJust mVal value) else undefined

  def6 mVal x = if isJust mVal then 2 - fromJust mVal else process x
    where
      process value = 3 * abs value

  def7 mVal xs = if isJust mVal then [fromJust mVal value | value <- xs] else xs

  def8 mVal xs = if isJust mVal
    then do
      value <- xs
      pure $ fromJust mVal value
    else xs
  |]

        result `shouldBe` [
          [SI.i|Found:
  if isJust mVal then fromJust mVal else value
Perhaps:
  case mVal of
    Nothing -> value
    Just value' -> value'|],
          [SI.i|Found:
  if isJust mVal then let value = 5 in fromJust mVal else -3
Perhaps:
  case mVal of
    Nothing -> -3
    Just value' -> let value = 5 in value'|],
          [SI.i|Found:
  if isJust mVal then fromJust mVal * value else 0
Perhaps:
  case mVal of
    Nothing -> 0
    Just value' -> value' * value|],
          [SI.i|Found:
  if isJust value then 2 * fromJust value else -1
Perhaps:
  case value of
    Nothing -> -1
    Just value' -> 2 * value'|],
          [SI.i|Found:
  if isJust mVal then f (\\ value -> fromJust mVal value) else
  undefined
Perhaps:
  case mVal of
    Nothing -> undefined
    Just value' -> f (\\ value -> value' value)|],
          [SI.i|Found:
  if isJust mVal then 2 - fromJust mVal else process x
Perhaps:
  case mVal of
    Nothing -> process x
    Just value' -> 2 - value'|],
          [SI.i|Found:
  if isJust mVal then [fromJust mVal value | value <- xs] else xs
Perhaps:
  case mVal of
    Nothing -> xs
    Just value' -> [value' value | value <- xs]|],
          [SI.i|Found:
  if isJust mVal then
  do value <- xs
     pure $ fromJust mVal value
  else xs
Perhaps:
  case mVal of
    Nothing -> xs
    Just value' -> do value <- xs
                      pure $ value' value|]
          ]
    it "replacement should avoid record field names" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  data Record = Record { value :: Int }

  def mVal = if isJust mVal then fromJust mVal else 0
  |]

        result `shouldBe` [[SI.i|Found:
  if isJust mVal then fromJust mVal else 0
Perhaps:
  case mVal of
    Nothing -> 0
    Just value' -> value'|]]
    it "should suggest replacement even when nested" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Maybe Int -> Int
  def mVal1 mVal2 = if isJust mVal1 then fromJust mVal1 + if isJust mVal2 then 2 * fromJust mVal2 else 0 else -1|]

        result `shouldBe` [
          [SI.i|Found:
  if isJust mVal1 then
  fromJust mVal1 + if isJust mVal2 then 2 * fromJust mVal2 else 0
  else -1
Perhaps:
  case mVal1 of
    Nothing -> -1
    Just value -> value +
                    if isJust mVal2 then 2 * fromJust mVal2 else 0|],
          [SI.i|Found:
  if isJust mVal2 then 2 * fromJust mVal2 else 0
Perhaps:
  case mVal2 of
    Nothing -> 0
    Just value -> 2 * value|]
          ]
    it "should not suggest replacing if with case-of when isJust, fromJust, etc. are not from Data.Maybe" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Int
  def mVal = if isJust mVal then fromJust mVal else -3
    where isJust _ = False

  def2 :: Maybe Int -> Int
  def2 mVal = if isJust mVal then fromJust mVal else -3
    where fromJust _ = 99

  def3 :: Maybe Int -> Int
  def3 mVal = if mVal /= Nothing then fromJust mVal else -3
    where (/=) _ _ = True|]

        length result `shouldBe` 0
    it "should not suggest replacing if with case-of when scrutinee is not a variable" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: a -> (a -> Maybe Int) -> Int
  def val f = if isJust (f val) then fromJust (f val) else -3|]

        length result `shouldBe` 0
    it "should not suggest replacing if with case-of when fromJust is used on shadowed maybe value" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Int
  def mVal = if isJust mVal then let mVal = Just 99 in fromJust mVal else -3|]

        length result `shouldBe` 0
    it "replacement should not use redundant brackets" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Int
  def mVal = if (isJust (mVal)) then 1 + (fromJust ((mVal))) else -3|]

        result `shouldBe` [
          [SI.i|Found:
  if (isJust (mVal)) then 1 + (fromJust ((mVal))) else -3
Perhaps:
  case mVal of
    Nothing -> -3
    Just value -> 1 + value|]
          ]
    it "recognizes parenthesized Nothing on either side of comparisons" $ do
        let examples =
              [ [SI.i|module Solution where
import Data.Maybe
def mVal = if mVal == ((Nothing)) then 0 else fromJust mVal|]
              , [SI.i|module Solution where
import Data.Maybe
def mVal = if (((Nothing))) == mVal then 0 else fromJust mVal|]
              , [SI.i|module Solution where
import Data.Maybe
def mVal = if mVal /= (Nothing) then fromJust mVal else 0|]
              , [SI.i|module Solution where
import Data.Maybe
def mVal = if (Nothing) /= mVal then fromJust mVal else 0|]
              ]
        mapM_ (\code -> do
          result <- maybeCheckIO False True Nothing code
          length result `shouldBe` 1
          ) examples
    it "recognizes parenthesized isJust, isNothing and fromJust functions" $ do
        let examples =
              [ [SI.i|module Solution where
import Data.Maybe
def mVal = if ((isJust)) mVal then ((fromJust)) mVal else 0|]
              , [SI.i|module Solution where
import Data.Maybe
def mVal = if (isNothing) mVal then 0 else (fromJust) mVal|]
              , [SI.i|module Solution where
import Data.Maybe
def mVal = if ((isJust) (mVal)) then (fromJust) ((mVal)) else 0|]
              ]
        mapM_ (\code -> do
          result <- maybeCheckIO False True Nothing code
          length result `shouldBe` 1
          ) examples
    it "does not confuse parenthesized shadowed functions with Data.Maybe" $ do
        let code = [SI.i|module Solution where
import Data.Maybe
def mVal = if (isJust) mVal then (fromJust) mVal else 0
  where isJust _ = True|]
        result <- maybeCheckIO False True Nothing code
        length result `shouldBe` 0
    it "replacement should not replace unrelated fromJust expressions" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Int
  def m = if isJust m then fromJust m + (let m = Just 99 in fromJust m) else 0|]

        result `shouldBe` [
          [SI.i|Found:
  if isJust m then fromJust m + (let m = Just 99 in fromJust m) else
  0
Perhaps:
  case m of
    Nothing -> 0
    Just value -> value + (let m = Just 99 in fromJust m)|]
          ]
    it "replacement should not replace shadowed fromJust call" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe

  def :: Maybe Int -> Int
  def m = if isJust m then fromJust m + (let fromJust x = 99 in fromJust m) else 0|]

        result `shouldBe` [
          [SI.i|Found:
  if isJust m then fromJust m + (let fromJust x = 99 in fromJust m)
  else 0
Perhaps:
  case m of
    Nothing -> 0
    Just value -> value + (let fromJust x = 99 in fromJust m)|]
          ]
    it "doesn't get misled by qualified imports" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import qualified SomeModule as Data.Maybe

  def :: Maybe Int -> Int
  def m = if Data.Maybe.isJust m then Data.Maybe.fromJust m else 0|]

        result `shouldBe` []
    describe "documented edge cases where the current detection goes off track" $ do
      it "it suggests replacement even though Maybe constructors are not in scope" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  {-\# LANGUAGE NoImplicitPrelude \#-}
  module Solution where
  import Data.Maybe (isJust, fromJust)

  def m = if isJust m then fromJust m else 0|]

        result `shouldBe` [
          [SI.i|Found:
  if isJust m then fromJust m else 0
Perhaps:
  case m of
    Nothing -> 0
    Just value -> value|]
          ]
      it "replacement doesn't use qualified constructor names" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Prelude (Int)
  import qualified Data.Maybe as M (Maybe (..), isJust, fromJust)

  def :: M.Maybe Int -> Int
  def m = if M.isJust m then M.fromJust m else 0|]

        result `shouldBe` [
          [SI.i|Found:
  if M.isJust m then M.fromJust m else 0
Perhaps:
  case m of
    Nothing -> 0
    Just value -> value|]
          ]
      it "replacement doesn't take imports into account" $ do
        result <- maybeCheckIO False True Nothing [SI.i|
  module Solution where
  import Data.Maybe
  import Helper (value)

  def :: Maybe Int -> Int
  def m = if isJust m then fromJust m else 0|]

        result `shouldBe` [
          [SI.i|Found:
  if isJust m then fromJust m else 0
Perhaps:
  case m of
    Nothing -> 0
    Just value -> value|]
          ]
