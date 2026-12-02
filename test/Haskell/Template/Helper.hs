module Haskell.Template.Helper where

import Control.Exception (IOException, try)
import Data.Either.Extra (mapLeft)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Haskell.Template.Task (grade)
import System.IO.Temp (withSystemTempDirectory)

evaluateGrade :: String -> String -> IO (Either String Bool, [String])
evaluateGrade configString submission = withSystemTempDirectory "haskell-template-task" $ \dir -> do
  ref <- newIORef id

  let updateInform doc = modifyIORef ref (\is -> is . (show doc :))

  result <- try (grade id id (fail . show) updateInform dir configString submission) :: IO (Either IOException Bool)

  infos <- readIORef ref

  pure (mapLeft show result, infos [])
