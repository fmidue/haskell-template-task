module Haskell.Template.Helper (
  adjustedDefaultConfig,
  evaluateGrade,
  encode,
  encodeConfig,
) where

import Control.Exception (IOException, try)
import Data.Aeson (ToJSON)
import Data.Either.Extra (mapLeft)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Text (unpack)
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Yaml.Pretty (defConfig, encodePretty, setConfCompare)
import Haskell.Template.Task (
  FCaseOfWithMaybeConfig (..),
  FGuardConfig (..),
  FSolutionConfig (..),
  SolutionConfigOpt,
  Status (..),
  defaultCode,
  defaultSolutionConfig,
  grade,
 )
import System.IO.Temp (withSystemTempDirectory)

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
    , detectGuard = Just $ GuardConfig {
        guardStatus = Just Ignore
        , onlyFirstFinding = Just True
        }
    }

evaluateGrade :: String -> String -> IO (Either String Bool, [String])
evaluateGrade configString submission = withSystemTempDirectory "haskell-template-task" $ \dir -> do
  ref <- newIORef id

  let updateInform doc = modifyIORef ref (\is -> is . (show doc :))

  result <- try (grade id id (fail . show) updateInform dir configString submission) :: IO (Either IOException Bool)

  infos <- readIORef ref

  pure (mapLeft show result, infos [])

encode :: ToJSON a => a -> Maybe String -> String
encode doc override =
  encodeConfig doc ++ "\n" ++ fromMaybe "" override ++ "\n" ++ defaultCodeModules
  where
    defaultCodeModules = unlines $ dropWhile (not . isPrefixOf "---") (lines defaultCode)

encodeConfig :: ToJSON a => a -> String
encodeConfig = unpack . decodeUtf8Lenient . encodePretty (setConfCompare compare defConfig)
