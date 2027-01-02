{-# LANGUAGE QuasiQuotes #-}

module Haskell.Template.Detection.GuardsSpec where

import Data.Bifunctor (Bifunctor (second), bimap)
import Data.Either (isRight)
import Data.List (intercalate, isInfixOf)
import Data.List.NonEmpty (toList)
import qualified Data.String.Interpolate as SI (i)
import Haskell.Template.Config (
  CodeAnalysisConfig (..),
  ConfigSetting (..),
  Status (..),
  TaskConfig (..),
  encodeToYaml,
 )
import Haskell.Template.Detection.Guards (
  Reason (..),
  detectRedundantGuardCondition,
 )
import Haskell.Template.Helper (adjustedDefaultConfig, evaluateGrade)
import Language.Haskell.Exts (ParseResult (..), parse, prettyPrint)
import Language.Haskell.Names (annotate, loadBase)
import Test.Hspec (Spec, describe, it, shouldReturn, shouldSatisfy)

detect :: String -> IO [(String, [(Reason, String)])]
detect code = case parse code of
  ParseOk mod' -> do
    baseEnv <- loadBase
    result <- detectRedundantGuardCondition False $ annotate baseEnv mod'
    redundant <- maybe (fail "guard condition detection timed out") pure result
    pure $ map (bimap prettyPrint (map (second (intercalate ", " . map prettyPrint . toList)) . toList)) redundant
  _ -> fail "failed to parse program"

guardConfig :: Status -> TaskConfig
guardConfig statusValue =
  let analysis = codeAnalysisConfig adjustedDefaultConfig
  in adjustedDefaultConfig {
       codeAnalysisConfig =
         analysis {detectOpportunitiesToSimplifyGuards = ConfigSetting False statusValue}
       }

guardTaskConfig :: Status -> String
guardTaskConfig statusValue =
  encodeToYaml (guardConfig statusValue)
    ++ [SI.i|
---
module Solution where
import Test.HUnit (Test (..), assertFailure)

classify :: Int -> Int
classify n = undefined

test :: [Test]
test = undefined
---
module SampleSolution where
import Test.HUnit (Test (..), assertFailure)

classify :: Int -> Int
classify n = n

test :: [Test]
test = []
|]

guardModule :: String -> String -> String
guardModule additionalDefinitions testBody =
  [SI.i|module Solution where
import Test.HUnit (Test (..), assertFailure)

classify :: Int -> Int
classify n
  | n < 0 = 0
  | n >= 0 = 1
#{additionalDefinitions}

test :: [Test]
test = #{testBody}|]

spec :: Spec
spec = do
  describe "grading" $ do
    it "provides redundant guard suggestions when configured" $ do
      result <- evaluateGrade (guardTaskConfig Hint) (guardModule "" "[]")

      result `shouldSatisfy` \(mResult, infos) ->
        isRight mResult
          && any
            ( \info ->
                "seems redundant, i.e., that it can be replaced with 'otherwise'." `isInfixOf` info
                  && "n >= 0" `isInfixOf` info
            )
            infos
    it "doesn't provide redundant guard suggestions when configured to Ignore" $ do
      result <- evaluateGrade (guardTaskConfig Ignore) (guardModule "" "[]")

      result `shouldSatisfy` \(mResult, infos) ->
        isRight mResult
          && not (any ("seems redundant." `isInfixOf`) infos)
    it "rejects redundant guards before running further checks when configured to Reject" $ do
      result <-
        evaluateGrade
          (guardTaskConfig Reject)
          (guardModule "" "[TestCase (assertFailure \"later test ran\")]")

      result `shouldSatisfy` \(mResult, _) -> case mResult of
        Left err ->
          "seems redundant, i.e., that it can be replaced with 'otherwise'." `isInfixOf` err
            && not ("later test ran" `isInfixOf` err)
        Right _ -> False
    it "provides all guard feedback forms" $ do
      let additionalDefinitions =
            [SI.i|
vacuous n
  | n < 0 = 0
  | n < 0 = 1

conjunction n
  | n < 0 = 0
  | n >= 0 && n < 10 = 1

disjunction n
  | n < 0 = 0
  | n < 0 || n >= 0 = 1

vacuousCommaGuard n
  | n < 0, n >= 0 = 0|]
      result <- evaluateGrade (guardTaskConfig Hint) (guardModule additionalDefinitions "[]")

      result `shouldSatisfy` \(mResult, infos) ->
        let hasFeedback source message =
              any
                (\info -> source `isInfixOf` info && message `isInfixOf` info)
                infos
        in isRight mResult
             && hasFeedback "The guard n >= 0" "seems redundant, i.e., that it can be replaced with 'otherwise'."
             && hasFeedback
               "The guard n < 0"
               "seems vacuous, i.e., that the right-hand side of this definition case will never be used."
             && hasFeedback
               "An atom n >= 0"
               "seems redundant, i.e., that it can be removed."
             && hasFeedback
               "The guard n < 0 || n >= 0"
               "seems redundant, i.e., that it can be replaced with 'otherwise'."
             && hasFeedback
               "The guard n < 0, n >= 0"
               "seems vacuous, i.e., that the right-hand side of this definition case will never be used."
  describe "redundant guard condition detection" $ do
    it "should find one redundant guard condition" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 0 = 0
  | t >= 0 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t >= 0")])]
    it "should find multiple redundant guard conditions" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 0 = 0
  | t >= 0 && t < 3 = 1
  | t >= 0 && t >= 3 && t < 9 = 2
|]
      detect code
        `shouldReturn` [
                         ( "test"
                         ,
                           [ (RedundantAtom, "t >= 0")
                           , (RedundantAtom, "t >= 3")
                           , (RedundantAtom, "t >= 0")
                           ]
                         )
                       ]
    it "should not find redundant guard conditions" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 0 = 0
  | t >= 1 && t < 3 = 1
  | t < 9 = 2
|]
      detect code `shouldReturn` []
    it "should not find redundant guard conditions" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 3.9 = 0
  | t >= 4 && t < 6 = 1
  | t < 9 = 2
|]
      detect code `shouldReturn` []
    it "should not find redundant guard conditions (wrong scope)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 0 = 0
  | (let t = 99 in t >= 0) && t < 6 = 1
  | t < 9 = 2
|]
      detect code `shouldReturn` []
    it "should find redundant guard condition (negated or)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 0 || t > 0 = 0
  | t == 0 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t == 0")])]
    it "should not find redundant guard conditions (otherwise)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 0 || t > 0 = 0
  | otherwise = 1
|]
      detect code `shouldReturn` []
    it "should find redundant guard conditions (nested)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t >= 4 && t < 9 = 1
  | t >= 4 && (t >= 9 && t < 20) = 1
|]
      detect code
        `shouldReturn` [
                         ( "test"
                         ,
                           [ (RedundantAtom, "t >= 4")
                           , (RedundantAtom, "t >= 9")
                           , (RedundantAtom, "t >= 4")
                           ]
                         )
                       ]
    it "should find redundant guard conditions (and application)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t >= 4 && t < 9 = 1
  | and [t >= 4, t >= 9, t < 20] = 1
|]
      detect code
        `shouldReturn` [
                         ( "test"
                         ,
                           [ (RedundantAtom, "t >= 4")
                           , (RedundantAtom, "t >= 9")
                           , (RedundantAtom, "t >= 4")
                           ]
                         )
                       ]
    it "should find redundant guard conditions (comma separated)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t >= 4 && t < 9 = 1
  | t >= 4, t >= 9, t < 20 = 1
|]
      detect code
        `shouldReturn` [
                         ( "test"
                         ,
                           [ (RedundantAtom, "t >= 4")
                           , (RedundantAtom, "t >= 9")
                           , (RedundantAtom, "t >= 4")
                           ]
                         )
                       ]
    it "should find redundant guard condition (sum application)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < sum [1,1,2] = 0
  | t >= 4 && t < 9 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "t >= 4")])]
    it "should find redundant guard condition (manual sum)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 1 + 1 + 2 = 0
  | t >= 4 && t < 9 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "t >= 4")])]
    it "should find redundant guard condition (product application)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t >= product [2, 2] && t < 9 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "t >= product [2, 2]")])]
    it "should find redundant guard condition (infix div application)" $ do
      let code =
            [SI.i|module Main where
test t
  | t `div` 2 == 4 = 0
  | t /= 8 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t /= 8")])]
    it "should find redundant guard condition (prefix div application" $ do
      let code =
            [SI.i|module Main where
test t
  | div t 2 == 4 = 0
  | t /= 8 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t /= 8")])]
    it "should find redundant guard condition (prefix div application" $ do
      let code =
            [SI.i|module Main where
test t
  | div t 2 == 4 = 0
  | t /= 9 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t /= 9")])]
    it "should find redundant guard condition ( / application)" $ do
      let code =
            [SI.i|module Main where
test t
  | t / 2 == 4 = 0
  | t /= 8 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t /= 8")])]
    it "shouldn't find redundant guard condition ( / application)" $ do
      let code =
            [SI.i|module Main where
test t
  | t / 2 == 4 = 0
  | t /= 9 = 1
|]
      detect code `shouldReturn` []
    it "should find redundant guard condition on list" $ do
      let code =
            [SI.i|module Main where
test xs
  | null xs = 0
  | length xs >= 1 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "length xs >= 1")])]
    it "should find redundant guard condition (not application)" $ do
      let code =
            [SI.i|module Main where
test xs
  | null xs = 0
  | not (null xs) = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "not (null xs)")])]
    it "should ignore generators" $ do
      let code =
            [SI.i|module Main where
test t
  | 1 <- t = 0
  | t /= 1 = 1
|]
      detect code `shouldReturn` []
    it "reports redundant conditions in a single guard (comma separated)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 0, t < -5 = 0
  | t >= 0 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "t < 0")])]
    it "reports redundant conditions in a single guard (conjunction)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 0 && t < -5 = 0
  | t >= 0 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "t < 0")])]
    it "reports redundant conditions within a single guard" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 0 = 0
  | t <= 10 && t <= 20 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "t <= 20")])]
    it "should find redundant guard condition (equation)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t - 2 >= 2 && t < 9 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "t - 2 >= 2")])]
    it "should find redundant guard condition (switched argument order)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | 4 <= t && t < 9 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "4 <= t")])]
    it "should find redundant guard condition (two variables)" $ do
      let code =
            [SI.i|module Main where
test t s
  | t < 4 || t == s = 0
  | 4 <= t && s /= t && t < 9 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "s /= t"), (RedundantAtom, "4 <= t")])]
    it "should find redundant guard condition (with gap)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 3.9 = 0
  | t >= 4 = 1
  | t < 9 = 2
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t < 9")])]
    it "detects that second guard is redundant based on skipped first guard" $ do
      let code =
            [SI.i|module Main where
test t
  | t > 3 = 0
  | t <= 3 && t < 5 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t <= 3 && t < 5")])]
    it "should find redundant guard conditions" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t >= 4 = 1
  | t >= 9 = 2
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t >= 4"), (Vacuous, "t >= 9")])]
    it "should mark every condition vacuous after otherwise" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | otherwise = 1
  | t >= 9 = 2
|]
      detect code `shouldReturn` [("test", [(Vacuous, "t >= 9")])]
    it "should mark a repeated otherwise vacuous" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | otherwise = 1
  | otherwise = 2
|]
      detect code `shouldReturn` [("test", [(Vacuous, "otherwise")])]
    it "should also mark otherwise as vacuous when previous conditions are exhaustive" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t >= 4 = 1
  | otherwise = 2
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t >= 4"), (Vacuous, "otherwise")])]
    it "should treat True like otherwise" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | True = 1
|]
      detect code `shouldReturn` []
    it "should mark True as vacuous when previous conditions are exhaustive" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t >= 4 = 1
  | True = 2
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t >= 4"), (Vacuous, "True")])]
    it "should find redundant disjunction in guard" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t >= 4 || t >= 5 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t >= 4 || t >= 5")])]
    it "should find redundant disjunction in guard" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t >= 3 || t >= 5 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t >= 3 || t >= 5")])]
    it "should mark every condition vacuous after True" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | True = 1
  | t >= 9 = 2
|]
      detect code `shouldReturn` [("test", [(Vacuous, "t >= 9")])]
    it "should mark a repeated True vacuous" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | True = 1
  | True = 2
|]
      detect code `shouldReturn` [("test", [(Vacuous, "True")])]
    it "correctly handles skipped False guard" $ do
      let code =
            [SI.i|module Main where
test t
  | False = 0
  | t < 1 = 1
  | t < 10 = 2
|]
      detect code `shouldReturn` [("test", [(Vacuous, "False")])]
    it "should report redundant conditions when single guard is exhaustive" $ do
      let code =
            [SI.i|module Main where
test t | t < 0 || t >= 0 = 0
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t < 0 || t >= 0")])]
    it "doesn't report True as redundant when it's the sole condition in a single guard" $ do
      let code =
            [SI.i|module Main where
test t | True = 0
|]
      detect code `shouldReturn` []
    it "should report a never-satisfied guard between other guards" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 0 = 0
  | False = 1
  | t < 10 = 2
|]
      detect code `shouldReturn` [("test", [(Vacuous, "False")])]
    it "should report a vacuous guard (non-trivial)" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 0 && t >= 0 = 0
  | t < 10 = 2
|]
      detect code `shouldReturn` [("test", [(Vacuous, "t < 0 && t >= 0")])]
    it "should mark all following conditions as vacuous if already exhaustive" $ do
      let code =
            [SI.i|module Main where
test t
  | True = 0
  | t < 10 = 2
  | t < 20 = 3
|]
      detect code `shouldReturn` [("test", [(Vacuous, "t < 10"), (Vacuous, "t < 20")])]
    it "should mark identical guard as vacuous" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 10 = 0
  | t < 10 = 2
  | t < 20 = 3
|]
      detect code `shouldReturn` [("test", [(Vacuous, "t < 10")])]
    it "should mark superfluous rows" $ do
      let code =
            [SI.i|module Main where
scene t
  | t < 3 = 0
  | t > 4 = 1
  | t < 1 = 2
  | otherwise = 3
|]
      detect code `shouldReturn` [("scene", [(Vacuous, "t < 1")])]
    it "correctly works with lists" $ do
      let code =
            [SI.i|module Main where
f list
  | length list == 0 = True
  | length list >= 2 = f (drop 2 list)
  | length list == 1 = False
  | otherwise = False
|]
      detect code `shouldReturn` [("f", [(RedundantGuard, "length list == 1"), (Vacuous, "otherwise")])]
    it "correctly works with lists" $ do
      let code =
            [SI.i|module Main where
f list
  | length list == 0 = True
  | length list >= 2 = f (drop 2 list)
  | length list == 1 = False
|]
      detect code `shouldReturn` [("f", [(RedundantGuard, "length list == 1")])]
    it "should ignore the whole guard when a generator exists" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4, True <- False = 0
  | t >= 4 = 1
|]
      detect code `shouldReturn` []
    it "should ignore the whole guard when False is matched against True" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4, False <- True = 0
  | t >= 4 = 1
|]
      detect code `shouldReturn` []
    it "should completely ignore let-expressions" $ do
      let code =
            [SI.i|module Main where
test t
  | let (<) _ _ = False in t < 4 = 0
  | t >= 4 = 1
|]
      detect code `shouldReturn` []
    it "should not infer redundancy from a preceding guard with an unknown condition" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 && isPrime t = 0
  | t >= 4 = 1
|]
      detect code `shouldReturn` []
    it "should not infer redundancy from a preceding guard with a let-expression" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 && (let p = True in p) = 0
  | t >= 4 = 1
|]
      detect code `shouldReturn` []
    it "should detect redundancy after an if-expression" $ do
      let code =
            [SI.i|module Main where
test t
  | if t < 0 then t < 1 else t < 2 = 0
  | t >= 2 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t >= 2")])]
    it "should not infer redundancy from comma-separated guards with an unknown condition" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4, isPrime t = 0
  | t >= 4 = 1
|]
      detect code `shouldReturn` []
    it "should not infer redundancy from comma-separated guards with a let-expression" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4, (let p = True in p) = 0
  | t >= 4 = 1
|]
      detect code `shouldReturn` []
    it "should detect redundancy in a guard with an unknown condition" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t >= 4, isPrime t = 1
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "t >= 4")])]
    it "should detect redundancy in a guard with a let-expression" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t >= 4, (let p = True in p) = 1
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "t >= 4")])]
    it "should correctly identity redundant sub-expression of disjunction" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 = 0
  | t <= 3 || t >= 5 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "t <= 3")])]
    it "should correctly identity redundant disjunct in single guard" $ do
      let code =
            [SI.i|module Main where
test t | t /= t || t > 5 = 0
|]
      detect code `shouldReturn` [("test", [(RedundantAtom, "t /= t")])]
    it "should report redundancy after a disjunction with an unknown branch" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 4 || isPrime t = 0
  | t >= 4 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t >= 4")])]
    it "should still find redundant conditions when unknown values are used" $ do
      let code =
            [SI.i|module Main where
test t
  | isPrime t = 0
  | not (isPrime t) = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "not (isPrime t)")])]
    it "should not find redundant conditions when unknown values with different bindings are used" $ do
      let code =
            [SI.i|module Main where
test t
  | isPrime t = 0
  | let t = 5, not (isPrime t) = 1
|]
      detect code `shouldReturn` []
    it "also works for top-level value bindings" $ do
      let code =
            [SI.i|module Main where
t = 5
test
  | t < 4 = 0
  | t >= 4 = 1
  | True = 2
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t >= 4"), (Vacuous, "True")])]
    it "ignores let-expressions (comma-separated)" $ do
      let code =
            [SI.i|module Main where
test t
  | let x = 3, t < x = 0
  | t >= 3 = 1
|]
      detect code `shouldReturn` []
    it "should preserve fractional division in rational guards" $ do
      let code =
            [SI.i|module Main where
f :: Rational -> Int
f x
  | x > 1 / 2 = 0
  | x <= 0    = 1
  | otherwise = 2
|]
      detect code `shouldReturn` []
    it "reports a disjunct as redundant inside a conjunction" $ do
      let code =
            [SI.i|module Main where
f :: Integer -> Integer
f x
  | x < 0 = 0
  | (x >= 0 || x > 10) && (x < 20 || x < 40) = 1
|]
      detect code `shouldReturn` [("f", [(RedundantAtom, "x < 20"), (RedundantAtom, "x > 10")])]
    it "shows that modeling vars as reals can lead to some missed opportunities" $ do
      let code =
            [SI.i|module Main where
test :: Integer -> Integer
test t
  | t <= 0 = 0
  | t `div` 1 >= 1 = 1
  | otherwise = 2
|]
      detect code `shouldReturn` []
    it "shows that modeling vars as reals can lead to some missed opportunities" $ do
      let code =
            [SI.i|module Main where
test :: Integer -> Integer
test t
  | t <= 0 = 0
  | t >= 1 = 1
|]
      detect code `shouldReturn` []
    it "uses Haskell's div interpretation" $ do
      let code =
            [SI.i|module Main where
test :: Integer -> Integer
test t | div 5 (-2) == -3 = 0
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "div 5 (-2) == (-3)")])]
    it "uses Haskell's div interpretation" $ do
      let code =
            [SI.i|module Main where
test :: Integer -> Integer
test t | div (-5) (-2) == 2 = 0
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "div (-5) (-2) == 2")])]
    it "uses Haskell's quot interpretation" $ do
      let code =
            [SI.i|module Main where
test :: Integer -> Integer
test t | quot (-7) 2 == -3 = 0
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "quot (-7) 2 == (-3)")])]
    it "uses Haskell's quot interpretation" $ do
      let code =
            [SI.i|module Main where
test :: Integer -> Integer
test t | quot (-7) (-2) == 3 = 0
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "quot (-7) (-2) == 3")])]
    it "uses Haskell's mod interpretation" $ do
      let code =
            [SI.i|module Main where
test :: Integer -> Integer
test t | mod 7 (-2) == -1 = 0
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "mod 7 (-2) == (-1)")])]
    it "uses Haskell's mod interpretation" $ do
      let code =
            [SI.i|module Main where
test :: Integer -> Integer
test t | mod (-7) (-2) == -1 = 0
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "mod (-7) (-2) == (-1)")])]
    it "uses Haskell's rem interpretation" $ do
      let code =
            [SI.i|module Main where
test :: Integer -> Integer
test t | rem 55 (-7) == 6 = 0
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "rem 55 (-7) == 6")])]
    it "uses Haskell's rem interpretation" $ do
      let code =
            [SI.i|module Main where
test :: Integer -> Integer
test t | rem (-55) 7 == -6 = 0
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "rem (-55) 7 == (-6)")])]
    it "only prints the whole guard instead of the full row" $ do
      let code =
            [SI.i|module Main where
test t
  | t < 0 = 1
  | t >= 0 = 1
  | True, True, True = 0
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "t >= 0"), (Vacuous, "True, True, True")])]
    it "only prints the whole guard instead of the full row" $ do
      let code =
            [SI.i|module Main where
test t
  | True, True, True = 0
  | t < 0 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "True, True, True"), (Vacuous, "t < 0")])]
    it "should ignore redundant parentheses" $ do
      let code =
            [SI.i|module Main where
f x
  | isPrime x   = 1
  | (isPrime x) = 2
|]
      detect code `shouldReturn` [("f", [(Vacuous, "(isPrime x)")])]
    it "should also consider guards in nested definitions (local definition)" $ do
      let code =
            [SI.i|module Main where
f x = local x
  where
    local n
      | n < 0  = 0
      | n >= 0 = 1
|]
      detect code `shouldReturn` [("local", [(RedundantGuard, "n >= 0")])]
    it "should also consider guards in nested definitions (case-of)" $ do
      let code =
            [SI.i|module Main where
f x = case x of
  t | t < 0 -> 0
    | t >= 0 -> 1
|]
      detect code `shouldReturn` [("f", [(RedundantGuard, "t >= 0")])]
    it "should find guards in let-bound definitions under their own names" $ do
      let code =
            [SI.i|module Main where
f x =
  let
    local n = case n of
      t | t < 0  -> 0
        | t >= 0 -> 1
  in local x
|]
      detect code `shouldReturn` [("local", [(RedundantGuard, "t >= 0")])]
    it "provides guard as redundant even though the condition doesn't hold for the specific data type" $ do
      let code =
            [SI.i|module Main where
f :: Int -> Int
f n | n + 1 > n = 0 | otherwise = 1
|]
      detect code `shouldReturn` [("f", [(RedundantGuard, "n + 1 > n"), (Vacuous, "otherwise")])]
    it "provides correct results when using singleton layers" $ do
      let code =
            [SI.i|module Main where
f x
  | or [and [x > 5], x > 0] = 1
  | otherwise = 0
g x
  | and [or [x > 5], x > 0] = 1
  | otherwise = 0
|]
      detect code `shouldReturn` [("f", [(RedundantAtom, "and [x > 5]")]), ("g", [(RedundantAtom, "x > 0")])]
    it "doesn't know that two NaN values are not equal" $ do
      let code =
            [SI.i|module Main where
f x
  | acos 2 == acos 2 = 1
  | otherwise = 0
|]
      detect code `shouldReturn` [("f", [(RedundantGuard, "acos 2 == acos 2"), (Vacuous, "otherwise")])]
    it "would produce irritating results when not only the first finding per guard was reported" $ do
      let code =
            [SI.i|module Main where
f x
  | x > 0, 0 < x = 1
  | otherwise = 0
|]
      detect code `shouldReturn` [("f", [(RedundantAtom, "0 < x"), (RedundantAtom, "x > 0")])]
    it "preserves scopes inside unknown expressions" $ do
      let code =
            [SI.i|module Main where
  f x
    | (\\y -> isPrime y) x && not ((\\y -> isPrime y) x) = 1
  |]
      detect code `shouldReturn` []
    it "should also consider guarded class method declarations" $ do
      let code =
            [SI.i|module Main where
class Example a where
  method :: a -> Int
  method x
    | True = 0
    | True = 1
|]
      detect code `shouldReturn` [("method", [(Vacuous, "True")])]
    it "should also consider guarded class method instances" $ do
      let code =
            [SI.i|module Main where
class Example a where
  method :: a -> Int
instance Example Int where
  method x
    | True = 0
    | True = 1
|]
      detect code `shouldReturn` [("method", [(Vacuous, "True")])]
    it "should preserve known comparisons around unknown arithmetic expressions" $ do
      let code =
            [SI.i|module Main where
test x
  | sin x > 0.5 = 0
  | sin x <= 0.5 = 1
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "sin x <= 0.5")])]
    it "should find redundant guards for complementary Maybe predicates" $ do
      let code =
            [SI.i|module Main where
import Data.Maybe (isJust, isNothing)
test m
  | isJust m = 0
  | isNothing m = 1
test2 m
  | isNothing m = 0
  | isJust m = 1
|]
      detect code
        `shouldReturn` [ ("test", [(RedundantGuard, "isNothing m")])
                       , ("test2", [(RedundantGuard, "isJust m")])
                       ]
    it "only supports arithmetic comparisons but can still derive some information" $ do
      let code =
            [SI.i|module Main where
test m
  | False < True = 0
  | False == True = 1
  | False > True = m
|]
      detect code `shouldReturn` [("test", [(RedundantGuard, "False > True")])]
