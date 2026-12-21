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
import Haskell.Template.Config (
  CaseOfWithMaybeConfig (..),
  CodeAnalysisConfig (..),
  CodeWorldConfig (..),
  GhcAnalysisConfig (configGhcErrors, configGhcWarnings),
  HlintAnalysisConfig (configHlintErrors, configHlintSuggestions),
  Status (..),
  TaskConfig (..),
  defaultCode,
  defaultTaskConfig,
 )
import Haskell.Template.Task (
  grade,
 )
import System.IO.Temp (withSystemTempDirectory)

adjustedDefaultConfig :: TaskConfig
adjustedDefaultConfig =
  let codeAnalysisConfig' = codeAnalysisConfig defaultTaskConfig
  in defaultTaskConfig {
       codeWorldConfig = (codeWorldConfig defaultTaskConfig) {addRunButton = False}
       , codeAnalysisConfig =
           codeAnalysisConfig' {
             ghcAnalysisConfig =
               (ghcAnalysisConfig codeAnalysisConfig') {
                 configGhcErrors = []
                 , configGhcWarnings = []
                 }
             , hlintAnalysisConfig =
                 (hlintAnalysisConfig codeAnalysisConfig') {
                   configHlintErrors = []
                   , configHlintSuggestions = []
                   }
             , detectOpportunitiesToUseCaseOfWithMaybe =
                 (detectOpportunitiesToUseCaseOfWithMaybe codeAnalysisConfig') {
                   status = Ignore
                   }
             , detectOpportunitiesToSimplifyGuards = Ignore
             }
       , rigorousValidation = False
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
