{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE RecordWildCards #-}

module Haskell.Template.Task (
  check,
  getHlintFeedback,
  grade,
  matchTemplate,
  parse,
  rejectHint,
  rejectMatch,
  getMaybeFeedback,
) where

import qualified Data.String.Interpolate as SI (i, iii)
import qualified Language.Haskell.Exts as E
import qualified Language.Haskell.Exts.Parser as P
import qualified System.IO as IO {- required to avoid encoding problems -}

import Haskell.Template.FileContents (testHarnessContents, testHelperContents)
import Haskell.Template.Match (
  Location (..),
  Result (..),
  What (..),
  Where (..),
  highlight_ssi,
 )
import qualified Haskell.Template.Match as Match (test)

import Control.Monad (forM, unless, void, when)
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.State.Strict (StateT (..), evalStateT, execStateT, get, gets, put)
import Control.Monad.Trans.Class (MonadTrans (..))
import Data.Generics (everything, mkQ)
import Data.List (
  delete,
  elemIndex,
  intercalate,
  intersect,
  isInfixOf,
  union,
 )
import Data.List.Extra (
  genericTake,
  nubOrd,
  replace,
  takeEnd,
  takeWhileEnd,
 )
import qualified Data.List.NonEmpty as NE (head, toList)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text.Lazy (pack)
import Data.Traversable (for)
import Haskell.Template.Config (
  CaseOfWithMaybeConfig (..),
  CodeAnalysisConfig (..),
  ConfigSetting (..),
  FeedbackConfig (..),
  FeedbackPhase (..),
  GhcAnalysisConfig (..),
  HlintAnalysisConfig (..),
  Status (..),
  TaskConfig (..),
  TemplateConfig (..),
  processConfig,
 )
import Haskell.Template.Detection.Guards (Reason (..), detectRedundantGuardCondition)
import Haskell.Template.Detection.Helper (getOriginalAnnotation)
import Haskell.Template.Detection.Maybe (collectIfsWithMaybeChecks)
import Language.Haskell.HLint (hlint)
import Language.Haskell.Interpreter (
  Extension (UnknownExtension),
  GhcError (..),
  InterpreterError (..),
  MonadInterpreter,
  OptionVal (..),
  as,
  installedModulesInScope,
  interpret,
  liftIO,
  loadModules,
  reset,
  runInterpreter,
  searchPath,
  set,
  setImports,
 )
import qualified Language.Haskell.Interpreter as HI (languageExtensions)
import Language.Haskell.Interpreter.Unsafe (
  unsafeRunInterpreterWithArgs,
 )
import Language.Haskell.Names (annotate, loadBase)
import Language.Haskell.Names.Annotated (Scoped)
import Numeric.Natural (Natural)
import System.FilePath (
  pathSeparator,
  takeBaseName,
  takeExtension,
  (<.>),
  (</>),
 )
import Test.HUnit (Counts (..))
import Text.PrettyPrint.Leijen.Text (
  Doc,
  empty,
  enclose,
  hsep,
  indent,
  int,
  linebreak,
  nest,
  punctuate,
  text,
  vcat,
  (<$$>),
  (<+>),
 )
import Text.Read (readMaybe)
import Text.Regex.PCRE.Heavy (re, sub, (=~))

string :: String -> Doc
string = text . pack

forbiddenLanguageExtensions :: [E.Extension]
forbiddenLanguageExtensions =
  [ E.EnableExtension E.TransformListComp
  , E.EnableExtension E.RebindableSyntax
  , E.EnableExtension E.TemplateHaskell
  , E.EnableExtension E.CPP
  , E.EnableExtension E.PatternSynonyms
  , E.EnableExtension E.ForeignFunctionInterface
  , E.EnableExtension E.MultiWayIf
  , E.EnableExtension E.RecursiveDo
  , E.UnknownExtension "Haskell98"
  , E.UnknownExtension "Haskell2010" -- these two are probably on-by-default in the GHC used, though,
  , E.UnknownExtension "GHC2021" -- in which case forbidding them does not have the desired effect
  , E.UnknownExtension "GHC2024"
  ]

rejectForbiddenPragmas
  :: Monad m
  => (forall a. Doc -> m a)
  -> E.Module E.SrcSpanInfo
  -> m ()
rejectForbiddenPragmas reject (E.Module _ _ pragmas _ _) = do
  unless (null usedForbidden)
    $ reject
    $ text
    $ pack
    $ "Task template uses forbidden language extensions: "
      ++ intercalate ", " (map E.prettyExtension usedForbidden)
  when hasOptions $
    reject "Task template uses forbidden OPTIONS_GHC pragma"
  where
    evalPragma :: E.ModulePragma E.SrcSpanInfo -> ([E.Name E.SrcSpanInfo], Bool)
    evalPragma (E.LanguagePragma _ extNames) = (extNames, False)
    evalPragma (E.OptionsPragma {}) = ([], True)
    evalPragma _ = ([], False)

    (progLanguagePragmaNames, hasOptions) =
      everything
        (\(xs, x) (ys, y) -> (xs ++ ys, x || y))
        (mkQ ([], False) evalPragma)
        pragmas

    exts = flip mapMaybe progLanguagePragmaNames $ \case
      E.Ident _ name -> Just $ E.parseExtension name
      _ -> Nothing

    usedForbidden = exts `intersect` forbiddenLanguageExtensions
rejectForbiddenPragmas reject _ = reject "Unexpected module type at rejectForbiddenPragmas"

check
  :: MonadIO m
  => (forall a. Doc -> m a)
  -> (Doc -> m ())
  -> FilePath
  -> String
  -> m ()
check reject inform path i = do
  checkUnsafe reject i
  ( TaskConfig {
      codeAnalysisConfig =
        CodeAnalysisConfig {
          ghcAnalysisConfig = GhcAnalysisConfig {..}
          , hlintAnalysisConfig = HlintAnalysisConfig {..}
          , ..
          }
      , ..
      }
    , (m, s)
    , ms
    ) <-
    processConfig reject inform i

  case value $ status detectOpportunitiesToUseCaseOfWithMaybe of
    Ignore
      | value (offerReplacement detectOpportunitiesToUseCaseOfWithMaybe) ->
          reject $
            "Cannot set 'offerReplacement' to true when 'status' is 'Ignore'"
              <> " at 'detectOpportunitiesToUseCaseOfWithMaybe'."
      | isJust $ value $ additionalMessage detectOpportunitiesToUseCaseOfWithMaybe ->
          reject $
            "Cannot set an 'additionalMessage' when 'status' is 'Ignore'"
              <> " at 'detectOpportunitiesToUseCaseOfWithMaybe'."
    _ -> pure ()

  unless (null (value ghcErrors `intersect` value ghcWarnings)) $
    reject "You may not specify a GHC warning as an error at the same time"

  unless (null (value hlintErrors `intersect` value hlintSuggestions)) $
    reject "You may not specify an HLint suggestion as an error at the same time"

  let
    exts = value languageExtensions
    usedForbiddenExtensions = forbiddenLanguageExtensions `intersect` exts
  unless (null usedForbiddenExtensions)
    $ reject
    $ text
    $ pack
    $ "You may not enable these forbidden language extensions: "
      ++ intercalate ", " (map E.prettyExtension usedForbiddenExtensions)

  checkUniqueness (m : map fst ms)
  inform $ string $ "Parsing template module " <> m
  templateAst <- parse reject exts s
  rejectForbiddenPragmas reject templateAst
  mapM_ (checkLineLength reject s . subtract 1) $ value maxLineLength
  void $ parseModule exts `mapM` ms
  case lookup "SampleSolution" ms of
    Nothing -> reject "It is mandatory to provide a sample solution."
    Just sampleSolution -> when (value rigorousValidation) $ do
      let stricterCodeAnalysisConfig =
            CodeAnalysisConfig {
              ghcAnalysisConfig =
                GhcAnalysisConfig {
                  ghcLimit = ConfigSetting undefined Nothing
                  , ghcErrors = ConfigSetting undefined $ value ghcWarnings <> value ghcErrors
                  , ghcWarnings = ConfigSetting undefined []
                  }
              , hlintAnalysisConfig =
                  HlintAnalysisConfig {
                    hlintSuggestionsLimit = ConfigSetting undefined Nothing
                    , hlintErrors = ConfigSetting undefined $ value hlintSuggestions <> value hlintErrors
                    , hlintGroups
                    , hlintRules
                    , hlintSuggestions = ConfigSetting undefined []
                    }
              , detectOpportunitiesToUseCaseOfWithMaybe =
                  CaseOfWithMaybeConfig {
                    status = ConfigSetting undefined Reject
                    , offerReplacement = ConfigSetting undefined True
                    , additionalMessage = ConfigSetting undefined Nothing
                    }
              , detectOpportunitiesToSimplifyGuards = ConfigSetting undefined Reject
              , maxLineLength
              }
      let others = filter ((/= "SampleSolution") . fst) ms
      let content = replace "SampleSolution" m sampleSolution
      mapM_ (checkLineLength reject content . subtract 3) $ value maxLineLength
      (modules, solutionFile) <- writeModules (m, content) others path
      evalStateT
        ( sequence_ $
            verificationPhases
              reject
              inform
              s
              solutionFile
              modules
              templateConfig
              stricterCodeAnalysisConfig
              exts
              content
              path
        )
        undefined
  where
    parseModule exts (m, s) = do
      inform $ string $ "Parsing module " <> m
      parse reject exts s
    checkUniqueness xs = when (nubOrd xs /= xs) $ reject "duplicate module name"

{- |
Enforces completely writing the file by flushing the output,
closing the handle and waiting for it to being closed.
-}
strictWriteFile :: FilePath -> String -> IO ()
strictWriteFile f x = IO.withFile f IO.WriteMode $ \h -> do
  IO.hPutStr h x
  IO.hFlush h
  IO.hClose h
  whileOpen h

{- |
Actively wait until the Handle is closed.
-}
whileOpen :: IO.Handle -> IO ()
whileOpen h =
  IO.hIsClosed h >>= flip unless (whileOpen h)

{- |
Generate consecutive syntax and possible semantics feedback in the context of an evaluation Monad.

This Monad is expected to provide a mechanism to prematurely end the evaluation
in case of failure.

This function returns an encapsulated Bool value if all tests pass.
It will only be `True` if the submission contains a clone of the sample solution,
the semantics phase is not disabled by 'disableSemantics' and
the task was also configured to add a custom message on clones via 'messageOnCloningSampleSolution'.
Otherwise, the value will always be `False`.
This can be used by the caller to conditionally add the sample solution
after the grading is already completed, with `maybeSampleSolution`.
-}
grade
  :: MonadIO m
  => (forall a. m a -> m a)
  -- ^ Evaluation function for the syntax phase
  -> (forall a. m a -> m a)
  -- ^ Evaluation function for the semantics phase
  -> (forall c. Doc -> m c)
  -- ^ display a message and fail
  -> (Doc -> m ())
  -- ^ display a message and continue
  -> FilePath
  -- ^ parent directory to use for file operations
  -> String
  -- ^ the task
  -> String
  -- ^ the submission
  -> m Bool
  -- ^ whether the conditions outlined in the description apply or not
grade withSyntax withSemantics reject inform dirname task submission = do
  withSyntax $ checkUnsafe reject submission
  (TaskConfig {..}, (moduleName', template), others) <-
    processConfig
      (rejectWithMessage reject $ string informTutorMessage)
      (const $ pure ())
      task
  withSyntax $ mapM_ (checkLineLength reject submission) $ value $ maxLineLength codeAnalysisConfig
  let extensions = value languageExtensions
  (modules, submissionFile) <-
    if value (syntaxCutoff feedbackConfig) < Compilation
      && value (disableSemantics feedbackConfig)
      -- Completely skip file writing if compilation is in semantics phase
      -- and semantics phase is disabled.
      then pure (undefined, undefined)
      else writeModules (moduleName', submission) others dirname
  let (syntax, semantics) =
        splitAt (fromEnum $ value $ syntaxCutoff feedbackConfig) $
          verificationPhases
            reject
            inform
            template
            submissionFile
            modules
            templateConfig
            codeAnalysisConfig
            extensions
            submission
            dirname
  astState <- withSyntax $ execStateT (sequence_ syntax) undefined
  -- astState could still be undefined here
  if value (disableSemantics feedbackConfig)
    then pure False
    else do
      submissionAST <- fst <$> withSemantics (execStateT (sequence_ semantics) astState)
      -- submissionAST will be fst astState if that was already defined;
      -- we don't care about the other state component here
      case (,)
        <$> lookup "SampleSolution" others
        <*> value (messageOnCloningSampleSolution feedbackConfig) of
        Nothing -> pure False
        Just (sampleSolution, message) ->
          catchSampleSolutionClone
            reject
            (inform $ string message)
            extensions
            (replace "SampleSolution" moduleName' sampleSolution)
            submissionAST

rejectHint :: Doc
rejectHint =
  [SI.iii|
  Unless you fix the above,
  your submission will not be considered further
  (e.g., no tests being run on it).
  |]

getHlintFeedback
  :: MonadIO m
  => (Doc -> m a)
  -> FilePath
  -- ^ directory where to write @additional.yaml@ for hints to check to
  -> String
  -> [E.Extension]
  -> [String]
  -> [String]
  -> Maybe Natural
  -> [String]
  -> m [a]
getHlintFeedback documentInfo dir file exts groups rules limit hints = case hints of
  [] -> return []
  _ -> do
    liftIO $ strictWriteFile additional $ makeHlintConfig rules
    feedbackIdeas <-
      liftIO
        $ hlint
        $ addRules
        $ file
          : fmap ("--only=" ++) hints
          ++ ["--with-group=" ++ group | group <- groups]
          ++ ["--language=" ++ E.prettyExtension ext | ext <- exts]
          ++ ["--quiet"]
    sequence $ hlintFeedback feedbackIdeas
  where
    addRules
      | null rules = id
      | otherwise = (:) ("--hint=" ++ additional)
    additional = dir </> "additional.yaml"
    hintLimit =
      maybe id genericTake limit
    hlintFeedback feedbackIdeas =
      hintLimit [documentInfo $ string $ editFeedback $ show comment | comment <- feedbackIdeas]

getMaybeFeedback
  :: Monad m
  => (Doc -> m a)
  -> CaseOfWithMaybeConfig
  -> E.Module (Scoped E.SrcSpanInfo)
  -> m [a]
getMaybeFeedback documentInfo CaseOfWithMaybeConfig {..} ast =
  for (collectIfsWithMaybeChecks ast) $ \(foundIf, caseReplacement) ->
    documentInfo $
      vcat
        [ string "Found:" <$$> indent 2 (text $ pack $ E.prettyPrint foundIf)
        , if value offerReplacement
            then string "Perhaps:" <$$> indent 2 (text $ pack $ E.prettyPrint caseReplacement)
            else empty
        , maybe empty (enclose linebreak linebreak . string) $ value additionalMessage
        ]

getGuardsFeedback
  :: MonadIO m
  => (forall b. Doc -> m b)
  -> (Doc -> m a)
  -> E.Module (Scoped E.SrcSpanInfo)
  -> m [a]
getGuardsFeedback reject documentInfo ast = do
  result <- liftIO $ detectRedundantGuardCondition True ast
  results <- maybe (reject $ vcat [notifyLecturerHint, "Guard condition analysis timed out."]) pure result
  concat
    <$> for
      results
      ( \(definitionName, findings) ->
          for (NE.toList findings) $ \(reason, source) -> do
            let
              line = E.srcSpanStartLine $ E.srcInfoSpan $ getOriginalAnnotation $ E.ann $ NE.head source
              elementDisplay = intercalate ", " (map E.prettyPrint $ NE.toList source)
              element =
                ( case reason of
                    RedundantAtom -> "An atom "
                    _ -> "The guard "
                )
                  ++ elementDisplay
              reasonNote = case reason of
                Vacuous -> "seems vacuous, i.e., that the right-hand side of this definition case will never be used."
                RedundantAtom -> "seems redundant, i.e., that it can be removed."
                RedundantGuard -> "seems redundant, i.e., that it can be replaced with 'otherwise'."

            documentInfo $
              hsep
                [ string element
                , string $ "in your definition for '" ++ E.prettyPrint definitionName ++ "' on line " ++ show line
                , string reasonNote
                ]
      )

editFeedback :: String -> String
editFeedback xs = case elemIndex ':' xs of
  Just index ->
    let (path, position) = splitAt index xs
    in takeWhileEnd (/= pathSeparator) path ++ position ++ "\n"
  Nothing -> xs ++ "\n"

makeHlintConfig :: [String] -> String
makeHlintConfig rules = unlines ["- " ++ r | r <- rules]

compileWithArgsAndCheck
  :: MonadIO m
  => FilePath
  -> (forall b. Doc -> m b)
  -> (Doc -> m ())
  -> [String]
  -> Maybe Natural
  -> [E.Extension]
  -> [String]
  -> m ()
compileWithArgsAndCheck dirname reject how modules howMany extensions warnings = unless (null warnings) $ do
  ghcErrors <-
    liftIO $ unsafeRunInterpreterWithArgs ghcOpts (compiler dirname extensions modules)
  checkResult reject ghcErrors how howMany $ const $ return ()
  where
    ghcOpts = ("-w" :) $ map ("-Werror=" ++) warnings

matchTemplate
  :: Monad m
  => (forall a. Doc -> m a)
  -> TemplateConfig
  -> Int
  -> [E.Extension]
  -> String
  -> String
  -> E.Module E.SrcSpanInfo
  -> m ()
matchTemplate reject config context exts template submission submissionAST =
  runMatchTestOn reject exts template submissionAST $ \case
    Fail loc -> mapM_ (rejectMatch rejectWithHint config context template submission) loc
      where
        rejectWithHint = rejectWithMessage reject rejectHint
    Ok () -> return ()
    Continue -> error "shouldn't occur here"

catchSampleSolutionClone
  :: Monad m
  => (forall a. Doc -> m a)
  -> m ()
  -> [E.Extension]
  -> String
  -> E.Module E.SrcSpanInfo
  -> m Bool
catchSampleSolutionClone reject displayMessage exts sample submission =
  runMatchTestOn reject exts sample submission $ \case
    Fail loc
      | any missingOrDifferent loc ->
          pure False
    _ -> displayMessage >> pure True
  where
    missingOrDifferent (SrcSpanInfo _ OnlySubmission _) = False
    missingOrDifferent _ = True

runMatchTestOn
  :: Monad m
  => (forall a. Doc -> m a)
  -> [E.Extension]
  -> String
  -> E.Module E.SrcSpanInfo
  -> (Result () -> m b)
  -> m b
runMatchTestOn reject exts rawTemplate submission whatToDo = do
  template <- parse reject exts rawTemplate
  case Match.test template submission of
    Continue ->
      reject
        [SI.i|Haskell.Template.Central.matchTemplate:
#{informTutorMessage}|]
    otherResult -> whatToDo otherResult

handleCounts
  :: MonadIO m
  => (forall a. Doc -> m a)
  -> IO (Counts, String -> String)
  -> m ()
handleCounts reject runResult = do
  result <- liftIO runResult
  case result of
    (Counts {errors = 0, failures = 0}, _) -> pure ()
    (Counts {failures = 0}, f) -> do
      reject $ vcat ["Some error(s) occurred before fully testing the submission:", empty, string (f "")]
    -- e.g. quickcheck timeout errors
    (_, f) -> reject (string (f ""))

checkResult
  :: Monad m
  => (forall b. Doc -> m b)
  -> Either InterpreterError a
  -> (Doc -> m ())
  -> Maybe Natural
  -> (a -> m ())
  -> m ()
checkResult reject result handleError mErrorLimit handleResult = case result of
  Right result' -> handleResult result'
  Left (WontCompile msgs) ->
    handleError
      $ string
      $ intercalate "\n"
      $ amount
      $ map (enhanceErrorMsgWithAdditionalInfos . editFeedback . formatHyperlinks)
      $ filterWerrors msgs
  Left err ->
    reject $
      vcat
        [ notifyLecturerHint
        , nest 4 $ string $ show err
        ]
  where
    amount = maybe id genericTake mErrorLimit
    filterWerrors xs =
      nubOrd
        -- 'nubOrd' is used only because hint provides duplicates for each error:
        -- issue filed at: https://github.com/haskell-hint/hint/issues/83
        [ x
        | GhcError x <- xs
        , x /= "<no location info>: error: \nFailing due to -Werror."
        ]
    -- This fixes the broken formatting of terminal hyperlinks in an error message
    formatHyperlinks =
      sub
        [re|(?x)
        \[
        \x1b]8;;
        (https?://[\w\.-]+(?:/[\w-]*)*/?)
        \x1b\\
        [\w-]*
        \x1b]8;;
        \x1b\\
        \]
      |]
        ( \case
            -- only keep the capture group (valid link) and discard rest of the match
            (link : _) -> "[" ++ link ++ "]"
            [] -> []
        )

notifyLecturerHint :: Doc
notifyLecturerHint =
  vcat
    [ "An unexpected error occurred."
    , "This is usually not caused by a fault within your submission."
    , "Please contact your lecturers, providing the following error message:"
    ]

enhanceErrorMsgWithAdditionalInfos :: String -> String
enhanceErrorMsgWithAdditionalInfos errorMsg
  | errorMsg =~ [re|(?s)Conflicting definition.*In an equation|] =
      errorMsg
        ++ "    • Are you using pattern-matching with a pattern containing a variable with multiple occurrences?\n"
  | errorMsg
      =~ [re|(?s)Couldn't match expected type .Bool. with actual type .\[[^\]]+\].*In a stmt of a list comprehension|] =
      errorMsg ++ "    • Are you trying to use '|' as a list constructor instead of ':'?\n"
  | otherwise = errorMsg

interpreter
  :: MonadInterpreter m
  => FilePath
  -> [E.Extension]
  -> [String]
  -> m (IO (Counts, ShowS))
interpreter dirname exts modules = do
  prepareInterpreter dirname exts modules
  interpret "TestHarness.run Test.test" (as :: IO (Counts, ShowS))

compiler :: MonadInterpreter m => FilePath -> [E.Extension] -> [String] -> m Bool
compiler dirname exts modules = do
  prepareInterpreter dirname exts modules
  interpret "Prelude.True" (as :: Bool)

prepareInterpreter :: MonadInterpreter m => FilePath -> [E.Extension] -> [String] -> m ()
prepareInterpreter dirname exts modules = do
  set [HI.languageExtensions := map (readExt . E.prettyExtension) exts]
  reset -- Make sure nothing is available
  set [installedModulesInScope := False]
  set [searchPath := [dirname]]
  -- All modules can be imported in source files
  loadModules ("TestHarness" : modules)
  -- All export items from these modules are in scope for the interpreter evaluation
  setImports $ ["Prelude", "Test.HUnit", "TestHarness"] ++ ["Test" | "Test" `elem` modules]
  where
    readExt input = fromMaybe (UnknownExtension input) $ readMaybe input

parse
  :: Monad m
  => (forall a. Doc -> m a)
  -> [E.Extension]
  -> String
  -> m (E.Module E.SrcSpanInfo)
parse reject' exts' m = case E.readExtensions m of
  Nothing -> reject' "cannot parse LANGUAGE pragmas at top of file"
  Just (_, exts) ->
    let parseMode =
          P.defaultParseMode {
            P.extensions = exts ++ exts'
            }
    in case P.parseModuleWithMode parseMode m of
         P.ParseOk a -> return a
         P.ParseFailed loc _ ->
           rejectParse reject' m loc

rejectParse :: (Doc -> t) -> String -> E.SrcLoc -> t
rejectParse reject' m loc =
  let
    (lPre, _) = splitAt (E.srcLine loc) $ lines m
    lPre' = takeEnd 3 lPre
    tag = replicate (E.srcColumn loc - 1) '.' ++ "^"
  in
    reject' $
      vcat
        [ "Syntax error (your submission is no Haskell program):"
        , bloc $ lPre' ++ [tag]
        ]

rejectMatch
  :: Applicative m
  => (forall a. Doc -> m a)
  -> TemplateConfig
  -> Int
  -> String
  -> String
  -> Location
  -> m ()
rejectMatch reject config context i b l = case l of
  SrcSpanInfoPair w sp1 sp2 ->
    unless (allowedOperation w (value . allowModifying))
      $ reject
      $ vcat
        [ "Your submission does not fit the template:"
        , empty
        , "Template:"
        , bloc $ highlight_ssi sp1 context i
        , "Submission:"
        , bloc $ highlight_ssi sp2 context b
        ]
  SrcSpanInfo w OnlyTemplate sp ->
    unless (allowedOperation w (value . allowRemoving))
      $ reject
      $ vcat
        [ "Missing within your submission:"
        , "Template:"
        , bloc $ highlight_ssi sp context i
        ]
  SrcSpanInfo w OnlySubmission sp ->
    unless (allowedOperation w (value . allowAdding))
      $ reject
      $ vcat
        [ "Only within your submission (but not within the template):"
        , bloc $ highlight_ssi sp context b
        ]
  where
    allowedOperation what conf =
      what `notElem` preventChangeTo
        && conf config
    preventChangeTo = [CompleteModule, HeadOfModule, ModuleImport, Pragma]

bloc :: [String] -> Doc
bloc codeLines =
  let dash = string $ '+' : replicate 30 '-'
  in vcat [dash, vcat $ map (string . ("| " ++)) codeLines, dash]

checkUnsafe :: Monad m => (forall a. Doc -> m a) -> String -> m ()
checkUnsafe reject rawFile = do
  when ("System.IO.Unsafe" `isInfixOf` rawFile) $
    reject "wants to use System.IO.Unsafe"
  when ("unsafePerformIO" `isInfixOf` rawFile) $
    reject "wants to use unsafePerformIO"

informTutorMessage :: String
informTutorMessage =
  [SI.i|Please inform a tutor about this issue providing your submission and this message.|]

rejectWithMessage :: (forall a. Doc -> m a) -> Doc -> Doc -> m b
rejectWithMessage reject m = reject . vcat . (: [empty, m])

writeModules
  :: MonadIO m
  => (FilePath, String)
  -> [(FilePath, String)]
  -> [Char]
  -> m ([String], String)
writeModules (moduleName', submission) others dirname = do
  files <-
    liftIO $
      ((moduleName', submission) : others)
        `forM` \(mName, contents) -> do
          let fname = dirname </> mName <.> "hs"
          strictWriteFile fname contents
          return fname
  let
    existingModules =
      map takeBaseName
        $ filter ((".hs" ==) . takeExtension)
        $ filter (`notElem` [".", ".."]) files
    modules = ["Test"] `union` existingModules
    submissionFile = dirname </> (moduleName' <.> "hs")
  liftIO $ do
    unless ("Test" `elem` existingModules)
      $ strictWriteFile (dirname </> "Test" <.> "hs")
      $ testModule moduleName'
    strictWriteFile (dirname </> "TestHelper" <.> "hs") testHelperContents
    strictWriteFile (dirname </> "TestHarness" <.> "hs") $
      testHarnessFor submissionFile
  pure (modules, submissionFile)
  where
    testHarnessFor file =
      let quoted xs = '"' : xs ++ "\""
      in replace (quoted "Submission.hs") (quoted file) testHarnessContents
    testModule :: String -> String
    testModule s =
      [SI.i|module Test (test) where
import qualified #{s} (test)
test = #{s}.test|]

verificationPhases
  :: MonadIO m
  => (forall a. Doc -> m a)
  -> (Doc -> m ())
  -> String
  -> String
  -> [String]
  -> TemplateConfig
  -> CodeAnalysisConfig
  -> [E.Extension]
  -> String
  -> FilePath
  -> [StateT (E.Module E.SrcSpanInfo, Maybe (E.Module (Scoped E.SrcSpanInfo))) m ()]
verificationPhases
  reject
  inform
  template
  submissionFile
  modules
  templateConfig
  codeAnalysisConfig
  exts
  submission
  dirname =
    [ do
        -- Reject if the submission does not parse; otherwise commit the abstract syntax tree
        ast <- lift (parse reject exts submission)

        put (ast, Nothing)
    , -- Reject on task template violations according to settings (modifying, adding, deleting).
      gets fst >>= (lift . matchTemplate reject templateConfig 2 exts template submission)
    , lift $
        do
          -- Reject if submission does not compile with provided hidden modules,
          -- but without Test module.
          compilation <-
            liftIO $
              unsafeRunInterpreterWithArgs
                -- disable default warnings (bleed into error report if code doesn't compile)
                ["-w"]
                (compiler dirname exts noTest)
          checkResult reject compilation reject Nothing $ const $ return ()

          -- Reject if submission does not compile with provided hidden modules.
          -- This only runs when allowModifying is set to True in the config
          -- and displays a custom message telling students not to change type signatures.
          when (value (allowModifying templateConfig)) $ do
            compilationWithTests <-
              liftIO
                $ runInterpreter
                $ compiler dirname exts modules
            checkResult reject compilationWithTests signatureError Nothing $ const $ return ()
    , -- Reject if GHC warnings configured as errors are triggered by submission.
      lift $ compileAndCheck rejectWithHint (value $ ghcErrors $ ghcConfig)
    , do
        -- Reject if HLint warnings configured as errors are triggered by submission.
        lift $ void $ hlintFeedback rejectWithHint Nothing (value $ hlintErrors $ hlintConfig)

        -- Reject if checks on maybe values encounter a hit and were configured to reject.
        when (maybeDetectionStatus == Reject) $
          getAnnotatedAST >>= (lift . void . getMaybeFeedback rejectWithHint maybeDetectionConfig)

        -- Reject if checks on guards return findings.
        when (guardDetectionStatus == Reject) $
          getAnnotatedAST >>= (lift . void . getGuardsFeedback reject rejectWithHint)
    , lift $ do
        -- Reject if test suite fails for submission.
        result <- liftIO $ runInterpreter (interpreter dirname exts modules)
        checkResult reject result reject Nothing $ handleCounts reject
    , do
        -- Displays GHC warnings configured as non-errors triggered by submission.
        lift $ compileAndCheck inform (value $ ghcWarnings $ ghcConfig)

        -- Displays HLint suggestions configured as non-errors triggered by submission.
        lift $ void $ hlintFeedback inform hlintLimit (value $ hlintSuggestions $ hlintConfig)

        -- Display suggestions involving checks on maybe values if configured as hints.
        when (maybeDetectionStatus == Hint) $
          getAnnotatedAST >>= (lift . void . getMaybeFeedback inform maybeDetectionConfig)

        -- Display findings from guard checks.
        when (guardDetectionStatus == Hint) $
          getAnnotatedAST >>= (lift . void . getGuardsFeedback reject inform)
    ]
    where
      maybeDetectionConfig = detectOpportunitiesToUseCaseOfWithMaybe codeAnalysisConfig
      maybeDetectionStatus = value $ status maybeDetectionConfig
      guardDetectionStatus = value $ detectOpportunitiesToSimplifyGuards codeAnalysisConfig

      noTest = delete "Test" modules

      ghcConfig = ghcAnalysisConfig codeAnalysisConfig
      compileAndCheck info =
        compileWithArgsAndCheck dirname reject info noTest (value $ ghcLimit ghcConfig) exts

      hlintConfig = hlintAnalysisConfig codeAnalysisConfig
      hlintLimit = value $ hlintSuggestionsLimit $ hlintConfig
      hlintFeedback info =
        getHlintFeedback
          info
          dirname
          submissionFile
          exts
          (value $ hlintGroups hlintConfig)
          (value $ hlintRules hlintConfig)

      rejectWithHint = rejectWithMessage reject rejectHint

      signatureError =
        const
          $ rejectWithHint
          $ string
            [SI.iii|
      Your code is not compatible with the test suite.
      Please do adhere to type requirements expressed in the given code template.
      |]

      getAnnotatedAST = do
        (ast, mAnnotatedAST) <- get
        case mAnnotatedAST of
          Just annotatedAST -> return annotatedAST
          Nothing ->
            case ast of
              E.Module l mHead pragmas imports decls -> do
                let
                  newPragmas = E.LanguagePragma l (map (E.Ident l . E.prettyExtension) exts) : pragmas
                  ast' = E.Module l mHead newPragmas imports decls

                baseEnv <- liftIO loadBase
                let annotatedAST = annotate baseEnv ast'
                put (ast, Just annotatedAST)
                return annotatedAST
              _ -> error "unexpected module type at verificationPhases"

checkLineLength :: Applicative m => (forall a. Doc -> m a) -> String -> Natural -> m ()
checkLineLength reject code maxLength = case hasLonger of
  [] -> pure ()
  xs ->
    rejectWithHint $
      separated
        [ "Your submission contains overlong lines:"
        , separated xs
        , "The maximum line length allowed is" <+> string (show maxLength) <> "."
        ]
  where
    codeLines = lines code
    hasLonger =
      [ format i l lineLength
      | (i, l) <- zip [1 ..] codeLines
      , let lineLength = length l
      , fromIntegral lineLength > maxLength
      ]
    format i l lineLength =
      nest 2 $
        vcat
          [ "Line" <+> int i <+> "(length" <+> int lineLength <> "):"
          , string l
          ]
    separated = vcat . punctuate linebreak
    rejectWithHint = rejectWithMessage reject rejectHint
