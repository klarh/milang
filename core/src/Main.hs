{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE CPP #-}
module Main where

import System.Exit (exitFailure, exitWith, ExitCode(..))
import System.IO (hSetEncoding, utf8, stdin, hPutStrLn, stderr, withFile, IOMode(..), stdout, hFlush, hSetBuffering, BufferMode(..), hFileSize, readFile', openFile)
import System.Process (readProcessWithExitCode, createProcess, proc, waitForProcess, CreateProcess(delegate_ctlc, env, std_in, std_out, std_err), StdStream(..))
import System.Directory (removeFile, doesFileExist, getCurrentDirectory, findExecutable, canonicalizePath, makeAbsolute,
                         getXdgDirectory, XdgDirectory(..), createDirectoryIfMissing, renameFile, listDirectory,
                         getModificationTime, setModificationTime, doesPathExist)
import Data.Time.Clock (getCurrentTime, diffUTCTime)
import System.Environment (lookupEnv, getEnvironment, getExecutablePath)
import System.Info (os, arch)
import System.FilePath (dropExtension, takeDirectory, takeExtension, takeBaseName, takeFileName, (</>), normalise, dropTrailingPathSeparator)
import Control.Monad (unless, when, forM, forM_)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy.Char8 as BSL
import qualified Data.Text as T
import Data.Char (isDigit, isSpace, isAlphaNum)
import Text.Read (readMaybe)
import qualified Data.Text.IO as TIO
import qualified Data.Text.Encoding as TE
import Data.FileEmbed (embedDir)
import qualified Data.Set as Set
import qualified Data.Map.Strict as Map
import qualified Data.Map.Lazy as MapL
import Data.IORef
import Data.Maybe (isJust, fromMaybe)
import System.IO.Unsafe (unsafePerformIO, unsafeInterleaveIO)
import Data.List (nub, isPrefixOf, isInfixOf, sort, sortOn, intercalate, stripPrefix)
import Control.Exception (catch, IOException, throwIO, evaluate, AsyncException(..), SomeException, try, finally)
import System.CPUTime (getCPUTime)
import Numeric (showFFloat)
import Data.Aeson.Encode.Pretty (encodePretty)
import Options.Applicative

import Core.Syntax
import Core.Parser (parseProgram, parseProgramWith, parseExpr)
import Core.Lexer (Assoc(..), OpTable)
import Text.Megaparsec (errorBundlePretty)
import Core.Reduce (stripRuntime, orderProgram, ExplainEvent(..), setExplain, valueToExpr, takeExplain, takeEvalFailures, takeEvalOverBudget, exprSize, primOperatorsToBinOps, reduce, reduceProgram, reduceWithEnv, emptyEnv, builtinEnv, Env, Warning(..), envMap, nativeBuiltinNames, builtinNames, exprFreeVars, patVars, substExpr, isPrivateName, chainOpen, worldCapabilities, Target(..), Threads(..), targetWorld, builtinEnvFor, markReduced, captureReduceLog, replayReduceLog, ReduceLog(..), setImportHook)
import Core.Eval (runInterpreted, runMainValue, showValue, deepForce, reportError)
import Core.Value (Value(..))
import qualified System.Console.Haskeline as HL
#if defined(wasm32_HOST_ARCH)
import GHC.Wasm.Prim (JSString(..), fromJSString)
#endif
import Control.Monad.IO.Class (liftIO)
import Core.Required (reflectLeftErrors)
import Core.Stats (programStats, statsHeader)
import Core.FFIBridge (ffiHooks)
import Core.Optimize (optimize)
import Core.Sys (sysCpuCount)
import Core.NativeCodegen (nativeCodegen, nativeCodegenParts, CParts(..), renderSingle, renderSplit)
import Core.Builtins (runtimeBuiltinNames)
import Core.Prim (binopNames)
import Core.Prelude (preludeBindings, preludeSrc, ffiNamespace)
import Core.CHeader (parseCHeaderWith, parseCHeaderInclude, CFunSig(..), CEnumConst(..))
import Core.Remote (fetchRemote, hashFile, hashBytes, isURL, urlDirName, resolveURL)
import Core.Package (isGitSpec, parseGitSpec, fetchPackage, packageEntry, packageRootOf)
import Core.Deps (AddOpts(..), UpdateOpts(..), cmdAdd, cmdUpdate, pinImport)
import Core.Version (version, release, commit, featuresStamp)
import Core.IR (exprToJSON)
import Core.Doc (renderDoc)
import Core.Api (ApiOpts(..), ApiEnv(..), cmdApi)
import Core.Format (formatSource, sameProgram)
import Core.LSP (Checker(..), runLsp)
import Core.Explain (BindingCost(..), explainSummary, costHint)
import Core.ModuleCache (moduleCacheLookup, moduleCacheStore, moduleCacheKey, registerModule, moduleTable)
import Data.FileEmbed (embedFile)
import System.IO.Temp (withSystemTempDirectory)
import Core.WebFiles (webNodePre, webModulePost, webPage, webLibrary)
import Core.TestRunner (TestOpts(..), cmdTest)

-- | Link info accumulated during import resolution
data LinkInfo = LinkInfo
  { linkFlags    :: [String]    -- extra gcc flags (-lm, -lpthread, etc.)
  , linkSources  :: [FilePath]  -- extra .c files to compile
  , linkIncludes :: [FilePath]  -- extra -I include directories
  , linkCCFlags  :: [String]    -- extra flags for gcc only (not preprocessor)
  , linkPage     :: [[FilePath]] -- --target web: scripts for the page's side
                                -- (the files of one import's page list share a scope)
  , linkJs       :: [FilePath]  -- --target web: JS libraries (emcc --js-library)
  }

emptyLinkInfo :: LinkInfo
emptyLinkInfo = LinkInfo [] [] [] [] [] []

mergeLinkInfo :: LinkInfo -> LinkInfo -> LinkInfo
mergeLinkInfo a b = LinkInfo
  (linkFlags a ++ linkFlags b)
  (nub $ map normalise (linkSources a ++ linkSources b))
  (nub $ map normalise (linkIncludes a ++ linkIncludes b))
  (linkCCFlags a ++ linkCCFlags b)
  (nub $ map (map normalise) (linkPage a ++ linkPage b))
  (nub $ map normalise (linkJs a ++ linkJs b))

-- | Resolution context for import resolution
data ResCtx = ResCtx
  { rcCache      :: IORef (Map.Map String Expr)     -- resolved imports by path/URL
  , rcInProgress :: IORef (Set.Set String)           -- circular import detection
  , rcCircRefs   :: IORef (Set.Set String)           -- detected circular refs
  , rcLinkRef    :: IORef LinkInfo                   -- accumulated link info
  , rcMerkle     :: IORef (Map.Map String String)    -- URL -> Merkle hash
  , rcHashErrs   :: IORef [(String, String, String)] -- (path, expected, actual)
  , rcErrors     :: IORef [String]                   -- other fatal import errors (unpinned URLs, ...)
  , rcChildren   :: IORef [[String]]                 -- URLs fetched by each remote module being resolved
  , rcNoCache    :: Bool                             -- disable disk cache for remote imports
  , rcAllowUnpinned :: Bool                          -- accept URL imports without sha256 (milang pin)
  , rcCC         :: String                           -- C compiler for header parsing and compilation
  , rcFile       :: String                           -- the file (or URL) whose imports these are
  }

-- ── CLI types ─────────────────────────────────────────────────────

data Command
  = CmdRun RunOpts
  | CmdCompile CompileOpts
  | CmdReduce ReduceOpts
  | CmdPin PinOpts
  | CmdAdd AddOpts
  | CmdUpdate UpdateOpts
  | CmdApi ApiOpts
  | CmdDoc DocOpts
  | CmdFmt FmtOpts
  | CmdLsp
  | CmdTest TestOpts
  | CmdRepl

data GlobalOpts = GlobalOpts
  { optNoCache :: Bool
  , optNoFfi   :: Bool
  , optNoRemoteFfi :: Bool
  , optCC      :: Maybe String
  , optExplain :: Bool
  , optCommand :: Command
  }

data RunOpts = RunOpts
  { runFile    :: FilePath
  , runKeepC   :: Bool
  , runInterpret :: Bool
  , runTarget  :: TargetOpts
  , runArgs    :: [String]
  }

data CompileOpts = CompileOpts
  { compFile    :: FilePath
  , compOut     :: Maybe FilePath
  , compTarget  :: TargetOpts
  }

-- | What to compile for (--target), and with which threads (--threads,
-- for the web: native programs always have them)
data TargetOpts = TargetOpts
  { toTarget  :: Target
  , toThreads :: Threads
  }

-- (a web program's threads: none (par runs one half, then the other; a
-- task runs when it is spawned), workers (pthreads on Web Workers: the page
-- must be cross-origin isolated), or async (tasks take turns on one thread,
-- through Asyncify))
isWeb :: Target -> Bool
isWeb t = t /= Native

nativeTarget :: TargetOpts
nativeTarget = TargetOpts Native ThreadsNone

targetOptsParser :: Parser TargetOpts
targetOptsParser = (\web th -> TargetOpts (if web then Web th else Native) th)
  <$> option (eitherReader readTarget) (long "target" <> metavar "TARGET" <> value False
        <> help "What to compile for: native (the default) or web (WebAssembly, with emcc; -o names a .js, .mjs, .html or .c file)")
  <*> option (eitherReader readThreads) (long "threads" <> metavar "THREADS" <> value ThreadsNone
        <> help "For --target web: none (the default), workers (Web Workers; needs a cross-origin isolated page) or async (tasks take turns)")
  where
    readTarget t = case t of
      "native" -> Right False
      "web" -> Right True
      _ -> Left "the target is native or web"
    readThreads t = case t of
      "none" -> Right ThreadsNone
      "workers" -> Right ThreadsWorkers
      "async" -> Right ThreadsAsync
      _ -> Left "threads are none, workers or async"

data ReduceOpts = ReduceOpts
  { reduceFile      :: FilePath
  , reduceJSON      :: Bool
  , reduceNoPrelude :: Bool
  , reduceNoReduce  :: Bool
  , reduceOwn       :: Bool
  , reduceOut       :: Maybe FilePath
  , reduceTarget    :: TargetOpts
  }

data PinOpts = PinOpts
  { pinFile :: FilePath }

data FmtOpts = FmtOpts
  { fmtFiles :: [FilePath]
  , fmtWrite :: Bool
  , fmtCheck :: Bool
  }

data DocOpts = DocOpts
  { docFile    :: FilePath
  , docOutput  :: Maybe FilePath
  , docPrivate :: Bool
  }

-- ── CLI parsers ──────────────────────────────────────────────────

cliParser :: ParserInfo GlobalOpts
cliParser = info (globalParser <**> helper <**> versionOpt)
  (  fullDesc
  <> header "milang — the milang compiler"
  <> progDesc "A minimalist functional programming language with zero keywords"
  )

versionOpt :: Parser (a -> a)
versionOpt = infoOption ("milang " ++ version)
  (  long "version"
  <> short 'v'
  <> help "Show version"
  )

globalParser :: Parser GlobalOpts
globalParser = GlobalOpts
  <$> switch (long "no-cache" <> help "Disable the disk caches (remote URL imports, compiled programs)")
  <*> switch (long "no-ffi" <> help "Refuse all C FFI imports (.h headers)")
  <*> switch (long "no-remote-ffi"
        <> help "Refuse C FFI imports in modules imported by URL (and what they import)")
  <*> optional (strOption (long "cc" <> metavar "COMPILER"
        <> help "C compiler for header parsing and compilation"))
  <*> switch (long "explain"
        <> help "Report what compile time went to, binding by binding: calls run at compile time, recursion unrolled, and why some was left for the program")
  <*> commandParser

commandParser :: Parser Command
commandParser = hsubparser
  (  command "run" (info runParser
       (progDesc "Compile and run a .mi file (use --interpret to evaluate it without compiling)"))
  <> command "compile" (info compileParser
       (progDesc "Compile a .mi file to C or a binary"))
  <> command "reduce" (info reduceParser
       (progDesc "Show AST (parsed, reduced, or as JSON IR)"))
  <> command "dump" (info dumpParser
       (progDesc "Show parsed AST (alias for reduce --no-reduce)"))
  <> command "raw-reduce" (info rawReduceParser
       (progDesc "Reduce without prelude (alias for reduce --no-prelude)"))
  <> command "pin" (info pinParser
       (progDesc "Add sha256 hashes to URL and package imports"))
  <> command "add" (info addParser
       (progDesc "Add a package import (git+URL//path@tag or github:owner/repo/path@tag) to deps.mi, pinned"))
  <> command "update" (info updateParser
       (progDesc "Move deps.mi's package imports to their newest tags, with new pins"))
  <> command "api" (info apiParser
       (progDesc "List a module's public names, or compare two versions and suggest the release (major, minor, patch)"))
  <> command "doc" (info docParser
       (progDesc "Write Markdown reference docs for a module (:? docs, or the -- comments above each binding)"))
  <> command "fmt" (info fmtParser
       (progDesc "Format .mi files: indentation and spacing (comments and line breaks are kept)"))
  <> command "lsp" (info (pure CmdLsp <**> helper)
       (progDesc "Language server (LSP over stdin/stdout), for editors"))
  <> command "test" (info testParser
       (progDesc "Run a project's tests: test_*.mi files, and NAME.mi with NAME.expected or NAME.mi.errors"))
  <> command "repl" (info (pure CmdRepl <**> helper)
       (progDesc "Interactive REPL"))
  )

testParser :: Parser Command
testParser = fmap CmdTest $ TestOpts
  <$> many (argument str (metavar "PATH..." <> help "Test files or directories to search (default: .)"))
  <*> switch (long "interpret" <> help "Run the tests with the interpreter")
  <*> option auto (short 'j' <> long "jobs" <> metavar "N" <> value 4 <> showDefault
        <> help "Tests to run at once")
  <*> option auto (short 't' <> long "timeout" <> metavar "SECS" <> value 120 <> showDefault
        <> help "Time allowed for each test")
  <*> many (strOption (long "exclude" <> metavar "NAME" <> help "Skip directories with this name"))
  <*> switch (long "verbose" <> help "List every test, not only failures")
  <*> pure []

runParser :: Parser Command
runParser = fmap CmdRun $ RunOpts
  <$> argument str (metavar "FILE" <> help "Milang source file")
  <*> switch (long "keep-c" <> help "Keep generated C file after execution")
  <*> switch (long "interpret" <> help "Evaluate the program in the compiler instead of compiling it")
  <*> targetOptsParser
  <*> many (argument str (metavar "ARGS..." <> help "Arguments passed to the compiled program"))

compileParser :: Parser Command
compileParser = fmap CmdCompile $ CompileOpts
  <$> argument str (metavar "FILE" <> help "Milang source file")
  <*> optional (strOption (short 'o' <> long "output" <> metavar "FILE"
        <> help "Output file (.c for C source, other for binary; default: <input>.c)"))
  <*> targetOptsParser

reduceParser :: Parser Command
reduceParser = fmap CmdReduce $ ReduceOpts
  <$> argument str (metavar "FILE" <> help "Milang source file")
  <*> switch (long "json" <> help "Output structured JSON IR")
  <*> switch (long "no-prelude" <> help "Skip prelude injection")
  <*> switch (long "no-reduce" <> help "Show parsed AST without reduction")
  <*> switch (long "own" <> help "Show only the file's own bindings (not the prelude's)")
  <*> optional (strOption (short 'o' <> long "output" <> metavar "FILE"
        <> help "Write output to file (default: stdout)"))
  <*> targetOptsParser

-- Hidden aliases for backward compatibility
dumpParser :: Parser Command
dumpParser = fmap CmdReduce $ ReduceOpts
  <$> argument str (metavar "FILE" <> help "Milang source file")
  <*> switch (long "json" <> help "Output structured JSON IR")
  <*> pure False
  <*> pure True  -- --no-reduce is always on for dump
  <*> pure False
  <*> optional (strOption (short 'o' <> long "output" <> metavar "FILE"
        <> help "Write output to file (default: stdout)"))
  <*> pure nativeTarget

rawReduceParser :: Parser Command
rawReduceParser = fmap CmdReduce $ ReduceOpts
  <$> argument str (metavar "FILE" <> help "Milang source file")
  <*> switch (long "json" <> help "Output structured JSON IR")
  <*> pure True  -- --no-prelude is always on for raw-reduce
  <*> pure False
  <*> pure False
  <*> optional (strOption (short 'o' <> long "output" <> metavar "FILE"
        <> help "Write output to file (default: stdout)"))
  <*> pure nativeTarget

docParser :: Parser Command
docParser = fmap CmdDoc $ DocOpts
  <$> argument str (metavar "FILE" <> help "Milang source file")
  <*> optional (strOption (long "output" <> short 'o' <> metavar "FILE"
        <> help "Write the Markdown here (default: stdout)"))
  <*> switch (long "private" <> help "Also document names starting with _")

fmtParser :: Parser Command
fmtParser = fmap CmdFmt $ FmtOpts
  <$> some (argument str (metavar "FILE..." <> help "Milang source files"))
  <*> switch (long "write" <> short 'w' <> help "Rewrite the files in place (default: print to stdout)")
  <*> switch (long "check" <> help "Print the names of files that are not formatted; exit 1 if there are any")

pinParser :: Parser Command
pinParser = fmap CmdPin $ PinOpts
  <$> argument str (metavar "FILE" <> help "Milang source file")

addParser :: Parser Command
addParser = fmap CmdAdd $ AddOpts
  <$> argument str (metavar "PACKAGE" <> help "git+URL//path[@tag] or github:owner/repo/path[@tag] (no tag: the newest release)")
  <*> optional (strOption (long "as" <> metavar "NAME" <> help "Name to bind it to (default: the package's)"))
  <*> strOption (long "file" <> metavar "FILE" <> value "deps.mi" <> showDefault <> help "Dependency file")

updateParser :: Parser Command
updateParser = fmap CmdUpdate $ UpdateOpts
  <$> many (argument str (metavar "NAME..." <> help "Imports to update (default: all)"))
  <*> strOption (long "file" <> metavar "FILE" <> value "deps.mi" <> showDefault <> help "Dependency file")
  <*> switch (long "dry-run" <> help "Show what would change, changing nothing")
  <*> switch (long "major" <> help "Also move to a new major version (v1.x -> v2.0; 0.3 -> 0.4)")
  <*> many (strOption (long "check" <> metavar "FILE" <> help "A program to compile against the new versions (default: main.mi, if there is one)"))
  <*> switch (long "no-check" <> help "Don't compile anything against the new versions")

apiParser :: Parser Command
apiParser = fmap CmdApi $ ApiOpts
  <$> many (argument str (metavar "TARGET [NEW]" <> help "A file or a package (github:owner/repo/path@tag); with NEW (a file, a package, or @tag), compare the two"))
  <*> optional (strOption (long "since" <> metavar "TAG" <> help "Compare the file with the same file at this tag of its git repository (last: the newest release tag)"))
  <*> switch (long "uses" <> help "List what of the compiler it uses (builtins, world capabilities, std names), and the oldest milang release it works with")
  <*> switch (long "features" <> help "List this milang's features (what milang.features has); with --since last (or a release), what changed since that release, and the release it calls for")

-- | Resolve the C compiler. If explicitly specified via --cc, error if not
-- found. Otherwise auto-detect from a prioritized list.
resolveCC :: Maybe String -> IO String
resolveCC (Just specified) = do
  found <- findExecutable specified
  case found of
    Just _  -> return specified
    Nothing -> do
      hPutStrLn stderr $ "error: C compiler '" ++ specified ++ "' not found on PATH"
      exitFailure
resolveCC Nothing = tryFallbacks ["gcc", "clang", "cc"]
  where
    tryFallbacks [] = do
      hPutStrLn stderr "error: no C compiler found on PATH (tried gcc, clang, cc)"
      exitFailure
    tryFallbacks (c:cs) = do
      f <- findExecutable c
      case f of
        Just _  -> return c
        Nothing -> tryFallbacks cs

main :: IO ()
main = do
  gopts <- execParser cliParser
  setImportHook importHook
  writeIORef ffiPolicyRef $
    if optNoFfi gopts then FfiNone
    else if optNoRemoteFfi gopts then FfiLocalOnly
    else FfiAllowed
  -- (--explain reports the reduction: a cached build has none)
  setExplain (optExplain gopts)
  writeIORef explainRef (optExplain gopts)
  let nc = optNoCache gopts || optExplain gopts
      tgt = case optCommand gopts of
        CmdRun o -> runTarget o
        CmdCompile o -> compTarget o
        CmdReduce o -> reduceTarget o
        _ -> nativeTarget
  -- (set before anything is loaded: see currentTarget)
  writeIORef targetRef (toTarget tgt)
  -- (looked for when first used: interpreting a program that calls no C,
  -- formatting or docs need none)
  cc <- unsafeInterleaveIO (resolveCC (case optCC gopts of
    Nothing | isWeb (toTarget tgt) -> Just "emcc"
    other -> other))
  case optCommand gopts of
    CmdRun opts
      | runInterpret opts, isWeb (toTarget tgt) -> do
          hPutStrLn stderr "error: --interpret runs the program natively: --target web compiles it"
          exitFailure
      | runInterpret opts -> cmdRun cc nc opts
      | isWeb (toTarget tgt) -> cmdRunWeb cc nc opts
      | otherwise         -> cmdRunNative cc nc opts
    CmdCompile opts
      | isWeb (toTarget tgt) -> cmdCompileWeb cc nc opts
      | otherwise -> cmdCompileNative cc nc opts
    CmdReduce opts  -> cmdReduce cc nc opts
    CmdPin opts     -> cmdPin cc nc opts
    CmdAdd opts     -> cmdAdd nc opts
    CmdUpdate opts  -> cmdUpdate nc (checkProgramFile cc nc) opts
    CmdApi opts     -> cmdApi nc apiEnv opts
    CmdDoc opts     -> cmdDoc opts
    CmdFmt opts     -> cmdFmt opts
    CmdLsp          -> setExplain True >> runLsp Checker
      { ckResolve = \file src ast ->
          fmap (\(e, _, _) -> e) <$> resolveAndPin cc nc False (Just src) file ast
      , ckCheck = \file resolved -> let (es, ws, _) = checkResolved file resolved in (es, ws)
      , ckPrelude = (preludeSrc, preludeBindings)
      , ckStdlibDoc = stdlibDoc
      , ckExplain = (\cs -> [ (bcName c, h) | c <- cs, Just h <- [costHint c] ]) . explainSummary <$> takeExplain
      }
    CmdTest opts    -> cmdTest opts { testGlobal = concat
                         [ ["--no-cache" | nc], ["--no-ffi" | optNoFfi gopts]
                         , ["--no-remote-ffi" | optNoRemoteFfi gopts]
                         , maybe [] (\c -> ["--cc", c]) (optCC gopts) ] }
    CmdRepl         -> cmdRepl cc nc

-- | milang doc: Markdown for one module, from its source alone (no
-- imports are resolved, so it works on any module, including C FFI ones).
cmdDoc :: DocOpts -> IO ()
cmdDoc opts = do
  let file = docFile opts
  src <- TIO.readFile file
  case parseProgram file src of
    Left err -> do
      hPutStrLn stderr (errorBundlePretty err)
      exitFailure
    Right prog -> do
      let title = T.pack (takeBaseName file)
          md = renderDoc title (docPrivate opts) src prog
      maybe (TIO.putStr md) (\out -> TIO.writeFile out md) (docOutput opts)

-- | The standard library reference (for the language server's hovers)
stdlibDoc :: T.Text
stdlibDoc = TE.decodeUtf8 $(embedFile "../docs/src/language/stdlib.md")

-- | milang fmt: reformat each file, after checking that the result parses
-- to the same program (otherwise the file is left alone, with an error).
cmdFmt :: FmtOpts -> IO ()
cmdFmt opts = do
  results <- mapM one (fmtFiles opts)
  if or results then exitFailure else pure ()
  where
    -- True when the file counts against the exit status
    one file = do
      src <- TIO.readFile file
      case parseProgram file src of
        Left err -> do
          hPutStrLn stderr (errorBundlePretty err)
          pure True
        Right prog -> do
          let out = formatSource src
          case parseProgram file out of
            Right prog' | sameProgram prog prog' ->
              if fmtCheck opts then
                if out /= src then putStrLn file >> pure True else pure False
              else if fmtWrite opts then do
                if out /= src then TIO.writeFile file out else pure ()
                pure False
              else TIO.putStr out >> pure False
            _ -> do
              hPutStrLn stderr (file ++ ": not formatted: the result would parse differently (please report this)")
              pure True

-- | Which C FFI imports are allowed (--no-ffi / --no-remote-ffi). Set once
-- in main, before any import is resolved.
data FfiPolicy = FfiAllowed | FfiLocalOnly | FfiNone deriving Eq

{-# NOINLINE ffiPolicyRef #-}
ffiPolicyRef :: IORef FfiPolicy
ffiPolicyRef = unsafePerformIO (newIORef FfiAllowed)

-- | What loading a program read, for milang run's source cache: the files
-- (absolute paths), and whether loading it printed warnings.
{-# NOINLINE buildLogRef #-}
buildLogRef :: IORef ([FilePath], Bool)
buildLogRef = unsafePerformIO (newIORef ([], False))

noteRead :: FilePath -> IO ()
noteRead p = do
  a <- makeAbsolute p `catch` (\(_ :: IOException) -> pure p)
  modifyIORef' buildLogRef (\(fs, w) -> (a : fs, w))

noteWarned :: IO ()
noteWarned = modifyIORef' buildLogRef (\(fs, _) -> (fs, True))

-- | Why a header import is refused under the current policy, if it is.
-- A header is in the remote zone when the importing module came from a URL
-- (relative imports of a URL module are URLs too) or the header itself is.
ffiRefusal :: String -> String -> IO (Maybe String)
ffiRefusal dir pathStr = do
  policy <- readIORef ffiPolicyRef
  absDir <- catch (makeAbsolute dir) (\(_ :: IOException) -> pure dir)
  inPackage <- if isURL dir then pure Nothing else packageRootOf absDir
  let remote = isURL dir || isURL pathStr || inPackage /= Nothing
  pure $ case policy of
    FfiNone -> Just ("C FFI import " ++ show pathStr ++ " refused: --no-ffi is set")
    FfiLocalOnly | remote ->
      Just ("C FFI import " ++ show pathStr ++ " refused: it is in a remotely imported module"
            ++ (if isURL dir then " (" ++ dir ++ ")" else if inPackage /= Nothing then " (a package)" else "")
            ++ " and --no-remote-ffi is set")
    _ -> Nothing

isHeaderImport :: String -> Bool
isHeaderImport p = takeExtension p == ".h" || isJust (systemHeaderName p)

-- | Load and parse a file
loadAndParse :: String -> IO Expr
loadAndParse file = do
  exists <- doesFileExist file
  unless exists $ do
    hPutStrLn stderr $ "error: file not found: " ++ file
    exitFailure
  noteRead file
  src <- TIO.readFile file
  case parseProgram file src of
    Right expr -> pure expr
    Left err -> do
      hPutStrLn stderr $ errorBundlePretty err
      exitFailure

-- | Inject prelude bindings before user bindings
injectPrelude :: Bool -> Expr -> Expr
injectPrelude True (Namespace bs) =
  -- Use Doc domain for _prelude so expandSpreads can read its body
  -- but evalSCC won't try to reduce the nested Namespace (which would
  -- cause infinite PE loops for mutually-recursive prelude functions).
  let preludeBind = Binding Doc "_prelude" [] specialPrelude Nothing
      spreadBind = Binding Value "..." [] (Name "_prelude") Nothing
  in Namespace ([preludeBind, spreadBind] ++ [buildBinding, milangBinding] ++ bs)
injectPrelude True e =
  let preludeBind = Binding Doc "_prelude" [] specialPrelude Nothing
      spreadBind = Binding Value "..." [] (Name "_prelude") Nothing
  in Namespace ([preludeBind, spreadBind] ++ [buildBinding, milangBinding] ++ [mkBind "_main" e])
injectPrelude False e = e

-- | Compile-time build info record (target, os, arch)
buildBinding :: Binding
buildBinding = mkBind "build" $ Record "" $ case currentTarget of
  Native ->
    [ mkBind "target" (StringLit "c")
    , mkBind "os"     (StringLit (T.pack os))
    , mkBind "arch"   (StringLit (T.pack arch))
    ]
  Web _ ->
    [ mkBind "target" (StringLit "web")
    , mkBind "os"     (StringLit "web")
    , mkBind "arch"   (StringLit "wasm32")
    ]

-- | The target compiled for (--target). main sets it once, before any
-- program is loaded; read as a constant from then on (the prelude's
-- build record, the world compiles checks against, milang.features), as
-- every module of a program is compiled for the same target.
{-# NOINLINE targetRef #-}
targetRef :: IORef Target
targetRef = unsafePerformIO (newIORef Native)

{-# NOINLINE currentTarget #-}
currentTarget :: Target
currentTarget = unsafePerformIO (readIORef targetRef)

-- | The reducer's initial env, for the target compiled for
targetEnv :: Env
targetEnv = builtinEnvFor currentTarget

-- | The compiler, as code sees it at compile time: its version (0.1.0, or
-- 0.1.0-3-g48bde76 between releases), the release that is from as numbers
-- ([0, 1]), its commit, and its features: the names it provides (builtins,
-- the prelude's, ffi.*, and the world's capabilities, world.fs.read.link),
-- derived from what it has rather than kept as a list.
milangBinding :: Binding
milangBinding = mkBind "milang" $ Record ""
  [ mkBind "version"  (StringLit (T.pack version))
  , mkBind "release"  (ListLit (map IntLit release))
  , mkBind "commit"   (StringLit (T.pack commit))
  , mkBind "features" (ListLit (map StringLit (targetFeatures currentTarget)))
  ]

-- | What milang api knows of compilers: this one, and each release's
-- features (core/features/<version>.txt, written by milang api --features
-- when the release is made)
apiEnv :: ApiEnv
apiEnv = featuresStamp `seq` ApiEnv milangFeatures version
  [ (dropExtension f, Set.fromList (filter (not . T.null) (map T.strip (T.lines (TE.decodeUtf8 bs)))))
  | (f, bs) <- $(embedDir "features"), takeExtension f == ".txt" ]

-- | The features on a target: the world's capabilities are the target's
targetFeatures :: Target -> [T.Text]
targetFeatures t =
  let native = Set.fromList [ "world." <> T.intercalate "." path | (path, _) <- worldCapabilities ]
      here = Set.fromList [ "world." <> T.intercalate "." path | (path, _) <- targetWorld t ]
  in Set.toList (Set.union here (Set.fromList milangFeatures `Set.difference` native))

milangFeatures :: [T.Text]
milangFeatures = Set.toList $ Set.fromList $ filter (not . T.null) $
  [ n | n <- Set.toList builtinNames ++ [ bindName b | b <- preludeBindings, bindDomain b `elem` [Value, Lazy] ]
      , not ("_" `T.isPrefixOf` n) ]
  ++ [ "ffi." <> bindName b | Namespace bs <- [ffiNamespace], b <- bs
     , bindDomain b `elem` [Value, Lazy], not ("_" `T.isPrefixOf` bindName b) ]
  ++ [ "world." <> T.intercalate "." path | (path, _) <- worldCapabilities ]
  ++ [ T.pack m <> "." <> bindName b | (m, src) <- stdModules, Right (Namespace bs) <- [parseProgram m src], b <- bs
     , bindDomain b `elem` [Value, Lazy], not ("_" `T.isPrefixOf` bindName b) ]

-- | Special import "prelude": all prelude bindings + C builtin wrappers
specialPrelude :: Expr
specialPrelude =
  let -- only value definitions shadow a builtin (not e.g. `len :: a : Num`)
      preludeDefNames = Set.fromList [bindName b | b <- preludeBindings, bindDomain b `elem` [Value, Lazy]]
      builtinBs = [mkBind n (Builtin n)
                    | n <- Set.toList nativeBuiltinNames
                    , n /= "if", n /= "truthy"
                    , not ("_" `T.isPrefixOf` n)
                    , not (n `Set.member` preludeDefNames) ]
  in Namespace (preludeBindings ++ builtinBs)

-- | Special import "ast": metaprogramming AST constructors
specialAst :: Expr
specialAst = Namespace
  [ mkBind "App" $ Lam "fn" (Lam "arg" (Record "App"
      [ mkBind "fn" (Name "fn"), mkBind "arg" (Name "arg") ]))
  , mkBind "Var" $ Lam "name" (Record "Var"
      [ mkBind "name" (Name "name") ])
  , mkBind "Lam" $ Lam "param" (Lam "body" (Record "Lam"
      [ mkBind "param" (Name "param"), mkBind "body" (Name "body") ]))
  ]

-- | Load, parse, inject prelude, and reduce
loadAndReduce :: String -> Bool -> String -> IO (Expr, LinkInfo)
loadAndReduce cc noCache file = do
  ast <- loadAndParse file
  (resolved, li) <- resolveImports cc noCache file ast
  statsOut <- lookupEnv "MILANG_STATS"
  case statsOut of
    Just out | not (null out) -> do
      -- (MILANG_STATS=FILE: the program's functions measured, appended
      -- to FILE as TSV; see Core.Stats)
      new <- not <$> doesFileExist out
      when new $ writeFile out (T.unpack statsHeader ++ "\n")
      mapM_ (\l -> appendFile out (file ++ "\t" ++ T.unpack l ++ "\n")) (programStats (injectPrelude True resolved))
    _ -> pure ()
  let (msgs, warns, reduced) = checkResolved file resolved
  explaining <- readIORef explainRef
  when explaining $ explainReport reduced
  mapM_ (\(pos, msg) -> hPutStrLn stderr $ "error: " ++ fmtLoc file pos ++ ": " ++ msg) msgs
  unless (null warns) noteWarned
  mapM_ (\(pos, msg) -> hPutStrLn stderr $ "warning: " ++ fmtLoc file pos ++ ": " ++ msg) warns
  -- (calls run at compile time that failed with the program's error, as a
  -- shader compiler refusing its function: they fail so when it runs)
  _ <- evaluate (exprSize reduced)
  failed <- takeEvalFailures
  overBudget <- takeEvalOverBudget
  unless (null failed && null overBudget) noteWarned
  -- (a large function's call left to the program for its cost: a shader
  -- compiled when the program starts)
  mapM_ (\(fn, why) -> hPutStrLn stderr $ "warning: " ++ file ++ ": " ++ T.unpack (sourceName fn)
          ++ ", given arguments known at compile time, was not run at compile time: " ++ T.unpack why
          ++ "; the program runs it when it runs (MILANG_COMPILE_EFFORT=2 doubles what compile time may spend)") overBudget
  -- (one for each error: the calls a failing one makes fail with it too)
  -- (named by a public function, scene.kernel, rather than a helper of
  -- it, when one failed with the error too)
  -- (the same error, with or without where in a library it was raised,
  -- is one)
  let public (fn, _) = not ("_" `T.isPrefixOf` sourceName fn)
      errorOf = fst . T.breakOn " (in " . snd
      firstOf = [ head ([ f | f <- failed, errorOf f == m, public f ] ++ [ f | f <- failed, errorOf f == m ])
                | m <- nub (map errorOf failed) ]
  mapM_ (\(fn, msg) -> hPutStrLn stderr $ "warning: " ++ file ++ ": " ++ T.unpack (sourceName fn)
          ++ ", given arguments known at compile time, fails: " ++ T.unpack msg) firstOf
  -- (imports computed as the program was reduced: their errors, and what
  -- they add to linking)
  late <- nub . reverse <$> readIORef lateErrorsRef
  mapM_ (\m -> hPutStrLn stderr $ "error: " ++ m) late
  lateLi <- readIORef lateLinkRef
  if not (null msgs && null late)
    then do
      hPutStrLn stderr $ show (length msgs + length late) ++ " error(s)"
      exitFailure
    else pure (reduced, mergeLinkInfo li lateLi)

-- | Compile a program as far as its errors (for milang update): Left with
-- them, if it has any.
checkProgramFile :: String -> Bool -> FilePath -> IO (Either String ())
checkProgramFile cc noCache file = do
  exists <- doesFileExist file
  if not exists then pure (Left ("no file " ++ file)) else do
    src <- TIO.readFile file
    case parseProgram file src of
      Left err -> pure (Left (errorBundlePretty err))
      Right ast -> do
        r <- resolveAndPin cc noCache False (Just src) file ast
        pure $ case r of
          Left err -> Left err
          Right (resolved, _, _) ->
            let (msgs, _, _) = checkResolved file resolved
            in if null msgs then Right ()
               else Left (unlines [ "error: " ++ fmtLoc file pos ++ ": " ++ m | (pos, m) <- msgs ])

-- | A program whose imports are resolved: its errors, its warnings, and
-- the program reduced.
checkResolved :: FilePath -> Expr -> ([(Maybe SrcPos, String)], [(Maybe SrcPos, String)], Expr)
checkResolved file resolved =
  let withPrelude = injectPrelude True resolved
      (reduced0, ws) = reduceProgram targetEnv withPrelude
      -- (the primitive operators extended operators fall back to, as BinOp;
      -- runtime x as x)
      reduced = orderProgram (stripRuntime (primOperatorsToBinOps reduced0))
      -- Filter out prelude-origin errors
      userWarns = filter (not . isPreludeWarning) ws
      -- Dedup and format errors
      fmtWarn (TypeWarning pos name msg) =
        (pos, T.unpack (sourceName name) <> ": " <> T.unpack msg)
      fmtWarn (TraitWarning pos name msg) =
        (pos, T.unpack (sourceName name) <> ": " <> T.unpack msg)
      fmtWarn (GeneralWarning pos msg) = (pos, T.unpack (sourceNamePrefix msg))
      -- (a module's undefined names are reported at the module; they would
      -- show up again in the code using it)
      modErrs = moduleUnboundErrors file resolved
      msgs = dedupByLine (map fmtWarn userWarns ++ privateAccessErrors resolved
                          ++ (if null modErrs then unboundNameErrors resolved reduced else modErrs)
                          ++ targetWorldErrors resolved reduced ++ reflectErrors reduced
                          ++ comptimeErrors reduced ++ importErrors reduced
                          ++ reflectLeftErrors reduced
                          ++ topValueTwiceErrors resolved)
  in (msgs, dedupByLine (sourceWarnings resolved), reduced)

-- | Uses of reflect left unresolved in the program's own bindings after
-- reduction: on a value that is not a function known at compile time.
-- (reflect of a parameter stays in a function that was not inlined, as a
-- library's own definition does: that is resolved where it is used.)
reflectErrors :: Expr -> [(Maybe SrcPos, String)]
reflectErrors (Namespace bs) =
  [ (bindPos b, T.unpack (sourceName (bindName b)) ++ ": reflect needs a function known at compile time (a function defined by name, as at the top level, not a value computed at run time)")
  | b <- bs, bindDomain b `elem` [Value, Lazy]
  , maybe False (not . ("<" `isPrefixOf`) . srcFile) (bindPos b)
  , unresolved Set.empty (foldr Lam (bindBody b) (bindParams b)) ] ++
  -- (reflectWith's own: its options, what its policy gave)
  [ (bindPos b, T.unpack (sourceName (bindName b)) ++ ": " ++ T.unpack m)
  | b <- bs, bindDomain b `elem` [Value, Lazy]
  , maybe False (not . ("<" `isPrefixOf`) . srcFile) (bindPos b)
  , m <- nub (withErrs (foldr Lam (bindBody b) (bindParams b))) ]
  where
    tops = Set.fromList (map bindName bs)
    local x = any (\n -> not (Set.member n tops)) (Set.toList (exprFreeVars x))
    withErrs e = case e of
      Error m | "reflectWith:" `T.isPrefixOf` m -> [m]
      _ -> concatMap withErrs (exprChildren e)
    unresolved ps e = case e of
      Error m -> "reflect needs" `T.isPrefixOf` m
      App (Builtin "reflect") (Name n) -> not (Set.member n ps)
      -- (of what is computed from a parameter or a local name, st.arr.at:
      -- resolved where the function is inlined, as a parameter is)
      App (Builtin "reflect") x -> not (local x)
      App (App (Builtin "reflectWith") _) (Name n) -> not (Set.member n ps)
      App (App (Builtin "reflectWith") _) x -> not (local x)
      Lam p body -> unresolved (Set.insert p ps) body
      -- (a name a pattern binds comes from what is matched, as a
      -- parameter's does)
      Case scrut alts -> unresolved ps scrut || any (\(Alt pat g body) ->
        let ps' = Set.union ps (patVars pat)
        in maybe False (unresolved ps') g || unresolved ps' body) alts
      _ -> any (unresolved ps) (exprChildren e)
reflectErrors _ = []

-- | Imports left in the program's own bindings whose path or options are
-- not known at compile time (Core.Reduce's __import): an error at the
-- binding, naming what they need. Only in what main reaches, or a value: a
-- function importing what its parameter names (load name = import name)
-- keeps the import in its own definition, resolved in each call inlined;
-- reached by main, it is called when the program runs, too late.
importErrors :: Expr -> [(Maybe SrcPos, String)]
importErrors prog = leftIn prog left (\(p, o) -> "import needs its path and options known at compile time"
    ++ needing (exprFreeVars p <> exprFreeVars o) "; they depend on ")
  where
    left e = case e of
      App (App (App (Builtin "__import") _) p) o -> [(p, o)]
      _ -> concatMap left (exprChildren e)

needing :: Set.Set T.Text -> String -> String
needing fv pre = if Set.null fv then "" else pre ++ intercalate ", " (map (T.unpack . sourceName) (Set.toList fv))

-- | An error for the first of what find finds in each of the program's own
-- bindings that main reaches (or a script's values reach), or that is a
-- value: a function keeping it in its own definition (load name = import
-- name) has it resolved in each call inlined; reached by main, it is
-- called when the program runs, too late.
leftIn :: Expr -> (Expr -> [a]) -> (a -> String) -> [(Maybe SrcPos, String)]
leftIn (Namespace bs) find msg =
  [ (bindPos b, T.unpack (sourceName (bindName b)) ++ ": " ++ msg x)
  | b <- bs, bindDomain b `elem` [Value, Lazy]
  , maybe False (not . ("<" `isPrefixOf`) . srcFile) (bindPos b)
  , Set.member (bindName b) reached || (null (bindParams b) && not (isLam (bindBody b)))
  , x <- take 1 (find (bindBody b)) ]
  where
    isLam e = case e of { Lam _ _ -> True; _ -> False }
    tops = Map.fromList [ (bindName b, b) | b <- bs, bindDomain b `elem` [Value, Lazy] ]
    -- (a script, with no main, shows its values)
    reached
      | Map.member "main" tops = grow Set.empty ["main"]
      | otherwise = grow Set.empty [ bindName b | b <- Map.elems tops, null (bindParams b), not (isLam (bindBody b)) ]
    grow seen [] = seen
    grow seen (n : rest)
      | Set.member n seen = grow seen rest
      | Just b <- Map.lookup n tops =
          let fv = exprFreeVars (foldr Lam (bindBody b) (bindParams b))
          in grow (Set.insert n seen) (filter (`Map.member` tops) (Set.toList fv) ++ rest)
      | otherwise = grow seen rest
leftIn _ _ _ = []

-- | comptime that could not be done (see Core.Reduce's comptimeFn): an
-- error at the binding, each once
comptimeErrors :: Expr -> [(Maybe SrcPos, String)]
comptimeErrors (Namespace bs) =
  [ (bindPos b, T.unpack (sourceName (bindName b)) ++ ": " ++ T.unpack m)
  | b <- bs, bindDomain b `elem` [Value, Lazy]
  , maybe False (not . ("<" `isPrefixOf`) . srcFile) (bindPos b)
  , m <- nub (errs (foldr Lam (bindBody b) (bindParams b))) ]
  where
    errs e = case e of
      Error m | any (`T.isPrefixOf` m) ["comptime", "comptimeWith"] -> [m]
      _ -> concatMap errs (exprChildren e)
comptimeErrors _ = []

-- | Uses of a part of the world the target has not (world.fs on the
-- web), in the program's own bindings after reduction (so not in a branch
-- compiles left out). A part no target has is left to the runtime, which
-- names the missing field; so is a part the program gives a world itself
-- (w <- (page = ..): a library drawing natively through a page of its own).
targetWorldErrors :: Expr -> Expr -> [(Maybe SrcPos, String)]
targetWorldErrors prog (Namespace bs) =
  [ (bindPos b, T.unpack (sourceName (bindName b)) ++ ": " ++ intercalate ", " missing
      ++ (if length missing == 1 then " is" else " are") ++ " not available on the " ++ targetName ++ " target"
      ++ (if all (`elem` withThreads) missing then threadsHint else ""))
  | b <- bs, bindDomain b `elem` [Value, Lazy]
  , maybe False (not . ("<" `isPrefixOf`) . srcFile) (bindPos b)
  , let missing = [ "world." ++ T.unpack (T.intercalate "." p)
                  | p <- nub (chains (foldr Lam (bindBody b) (bindParams b)))
                  , not (any (p `isPrefixOf`) here), any (p `isPrefixOf`) native
                  , not (any (`Set.member` given) (take 1 p)) ]
  , not (null missing) ]
  where
    here = map fst (targetWorld currentTarget)
    -- (the fields the program, as written, sets with <-: in an imported
    -- module, setField with the field's name)
    given = Set.fromList (setFields prog)
    setFields ex = case ex of
      BinOp "<-" l (Record _ bs') -> map bindName bs' ++ concatMap setFields (l : map bindBody bs')
      App (App (App (Builtin "setField") r) (StringLit k)) v -> k : concatMap setFields [r, v]
      _ -> concatMap setFields (exprChildren ex)
    native = map fst worldCapabilities
    withThreads = [ "world." ++ T.unpack (T.intercalate "." p) | (p, _) <- targetWorld (Web ThreadsAsync) ]
    targetName = case currentTarget of Web _ -> "web"; Native -> "native"
    -- (what the web has with threads, but not without them)
    threadsHint = case currentTarget of
      Web ThreadsNone -> " (it waits: build with --threads async or workers)"
      _ -> ""
    -- (through local names for parts of it: pr = world.process; pr.spawn)
    chains = chainsIn Map.empty
    chainsIn al ex = case chain al ex of
      Just p -> [p]
      Nothing -> case ex of
        Quote _ -> []
        With body bs' ->
          let al' = foldl (\m b' -> case chain m (bindBody b') of
                              Just p | null (bindParams b') -> Map.insert (bindName b') p m
                              _ -> Map.delete (bindName b') m) al bs'
          in concatMap (chainsIn al') (body : map bindBody bs')
        Lam p body -> chainsIn (Map.delete p al) body
        _ -> concatMap (chainsIn al) (exprChildren ex)
    chain _ (FieldAccess (Name "world") f) = Just [f]
    chain al (FieldAccess (Name n) f) | Just p <- Map.lookup n al = Just (p ++ [f])
    chain al (FieldAccess i f) = (++ [f]) <$> chain al i
    chain al (Name n) = Map.lookup n al
    chain _ _ = Nothing
targetWorldErrors _ _ = []

-- | A binding's name as written: without the prefix the compiler gives
-- copies of the prelude's and modules' bindings (_S<n>_, _S<n>_M_)
sourceName :: T.Text -> T.Text
sourceName n = case T.stripPrefix "_S" n of
  Just rest | (ds, r) <- T.span isDigit rest, not (T.null ds), Just r' <- T.stripPrefix "_" r ->
    sourceName (maybe r' id (T.stripPrefix "M_" r'))
  _ -> n

-- | A message starting "name: ..." with the name as written
sourceNamePrefix :: T.Text -> T.Text
sourceNamePrefix msg = case T.breakOn ": " msg of
  (n, rest) | not (T.null rest), "_S" `T.isPrefixOf` n -> sourceName n <> rest
  _ -> msg

-- | Names a user binding refers to that are bound nowhere (not a local, a
-- top-level binding, or a builtin).  Without this check they only surface
-- at runtime -- and only if the code path executes.
unboundNameErrors :: Expr -> Expr -> [(Maybe SrcPos, String)]
unboundNameErrors written (Namespace bs) = go Set.empty perBinding
  where
    perBinding =
      [ (b, names)
      | b <- sortOn (fmap (\p -> (srcLine p, srcCol p)) . bindPos) bs
      , bindDomain b `elem` [Value, Lazy]
      , maybe False (not . ("<prelude>" `isPrefixOf`) . srcFile) (bindPos b)
      , not (hasMeta (bindBody b))
      , let names = filter isCheckable . Set.toList $
              unboundIn (Set.union topNames knownNames) Set.empty (wrapLams (bindParams b) (bindBody b))
      ]
    -- Report each name once, at its first binding: inlining copies a
    -- function's body (and its bad reference) into its callers.
    go _ [] = []
    go seen ((b, names) : rest) =
      let new = filter (`Set.notMember` seen) names
          seen' = Set.union seen (Set.fromList names)
      in [ (bindPos b, T.unpack (bindName b) ++ ": undefined name" ++ plural new ++ ": " ++
                       T.unpack (T.intercalate ", " new) ++ hint b new)
         | not (null new) ] ++ go seen' rest
    hint b new
      | "!=" `elem` new = " (milang writes \"not equal\" as /=)"
      | (n : _) <- [n | n <- new, n `Set.member` localNames (asWritten b)] =
          " (" ++ T.unpack n ++ " is defined in terms of itself: on the right of its =, " ++
          T.unpack n ++ " means one from outside, and there is none)"
      | otherwise = ""
    -- (the binding before reduction, which may have removed its blocks)
    asWritten b = case written of
      Namespace ws | (w : _) <- [w | w <- ws, bindName w == bindName b] -> bindBody w
      _ -> bindBody b
    -- (the parser renames x = ... x ... to __outerN_x)
    unOuter n = case T.stripPrefix "__outer" n of
      Just rest | (ds, r) <- T.span (`elem` ['0' .. '9']) rest, not (T.null ds)
                , Just x <- T.stripPrefix "_" r -> x
      _ -> n
    -- names of the value bindings in blocks inside an expression
    localNames e = Set.unions $
      [ Set.fromList [unOuter (bindName x) | x <- xs, bindDomain x `elem` [Value, Lazy], null (bindParams x)]
      | xs <- case e of
          With _ xs -> [xs]
          Record _ xs -> [xs]
          Namespace xs -> [xs]
          _ -> [] ]
      ++ map localNames (exprChildren e)
    topNames = Set.fromList (map bindName bs)
    knownNames = Set.unions [ Map.keysSet (envMap builtinEnv), builtinNames, nativeBuiltinNames
                            , runtimeBuiltinNames, Set.fromList ["world"] ]
    wrapLams ps body = foldr Lam body ps
    -- Capitalized names are auto-constructors; "__" names are compiler-internal.
    isCheckable n = case T.uncons n of
      Just (c, _) -> not (c >= 'A' && c <= 'Z') && not ("__" `T.isPrefixOf` n) && n /= "_"
      Nothing -> False
    plural [_] = ""
    plural _ = "s"
    -- Quoted code legitimately mentions names that aren't in scope.
    hasMeta e = case e of
      Quote _ -> True
      Splice _ -> True
      _ -> any hasMeta (exprChildren e)
unboundNameErrors _ _ = []

-- | Reads of an imported module's private (_-prefixed) bindings: m._x, or
-- {_x} = import "m.mi". Checked before reduction, in the program and in
-- each module, so the error points at the binding that reads it.
privateAccessErrors :: Expr -> [(Maybe SrcPos, String)]
privateAccessErrors (Namespace bs) =
  [ (bindPos b, T.unpack (bindName b) ++ ": "
                ++ (if "_destruct_" `T.isPrefixOf` m then "" else T.unpack m ++ ".") ++ T.unpack f
                ++ " is private to its module (names starting with _ are not exported)")
  | b <- bs, bindDomain b `elem` [Value, Lazy]
  , (m, f) <- reads (bindBody b) ]
  ++ concat [ privateAccessErrors ns | b <- bs, ns@(Namespace _) <- [bindBody b] ]
  where
    modules = Map.fromList [ (bindName b, Set.fromList (map bindName ns))
                           | b <- bs, Namespace ns <- [bindBody b] ]
    reads e = case e of
      FieldAccess (Name m) f
        | isPrivateName f, Just names <- Map.lookup m modules, f `Set.member` names -> [(m, f)]
      Namespace _ -> []
      Quote _ -> []
      _ -> concatMap reads (exprChildren e)
privateAccessErrors _ = []

-- | A definition that replaces a prelude function (rather than extending it,
-- see open functions) is what that name means everywhere in its file or
-- module, also in the helpers it is built from. A helper that meant the
-- prelude's version calls the replacement instead, typically with the
-- arguments it was given: a parallel `map f xs` whose pieces end in
-- `map f xs` never finishes. Warned about when such a helper passes only
-- its own parameters, unchanged, back to the name (recursion through it on
-- smaller data, like an iterator's `map f rest`, is fine). Each namespace
-- is checked on its own.
-- | Warnings about a program's (or a module's) own code
sourceWarnings :: Expr -> [(Maybe SrcPos, String)]
sourceWarnings e = preludeShadowWarnings e ++ unusedStatementWarnings e ++ redefinitionWarnings e

-- | A value (not a function) defined twice at a file's top level: the top
-- level is not in order (each definition sees the others, wherever they
-- are written), so it has no meaning. (In a block, a value defined again
-- is in scope from there on: the parser gives it a fresh name.) Every
-- file's: a module is a namespace in the program.
topValueTwiceErrors :: Expr -> [(Maybe SrcPos, String)]
topValueTwiceErrors e = case e of
  Namespace bs ->
    let defs = [ b | b <- bs, isValueDef b, fromFile b, bindName b /= "_"
                   , not ("_stmt_" `T.isPrefixOf` bindName b), not ("_destruct_" `T.isPrefixOf` bindName b) ]
    in [ (bindPos later, T.unpack (bindName later) ++ ": defined again (first on line "
                         ++ maybe "?" (show . srcLine) (bindPos earlier)
                         ++ "): a value is defined once at the top level, where the order lines are written in"
                         ++ " does not count (in a block, a value defined again is in scope from there on)")
       | (i, earlier) <- zip [0 :: Int ..] defs, not (importedDef earlier)
       , later <- take 1 [ b | (j, b) <- zip [0 ..] defs, j > i, bindName b == bindName earlier ] ]
       ++ concatMap (topValueTwiceErrors . bindBody) bs
  _ -> concatMap topValueTwiceErrors (exprChildren e)
  where
    fromFile b = maybe False (not . ("<" `isPrefixOf`) . srcFile) (bindPos b)

-- | A binding that is a value, not a function
isValueDef :: Binding -> Bool
isValueDef b = bindDomain b `elem` [Value, Lazy] && null (bindParams b) && case bindBody b of
  Lam _ _ -> False
  _ -> True

-- | A name imported with {x} = import ...
importedDef :: Binding -> Bool
importedDef b = null (bindParams b) && case bindBody b of
  FieldAccess (Name m) _ -> "_destruct_" `T.isPrefixOf` m || "__mod_" `T.isPrefixOf` m
  _ -> False

-- | A name defined twice in one block (the file's top level, or a block in
-- it) where the second definition replaces the first rather than extending
-- it (an extension is a -> match without a catch-all: see Open Function
-- Chaining): the first is then never used. Only a file's own definitions
-- count: a module extending or replacing what it imports, or a block
-- shadowing an outer name or the prelude's, is not reported. (Not the
-- modules a program imports: they are checked as they load.)
redefinitionWarnings :: Expr -> [(Maybe SrcPos, String)]
redefinitionWarnings e = case e of
  Namespace bs -> block (const True) bs ++ concatMap (go . bindBody) bs
  _ -> []
  where
    go ex = case ex of
      Namespace _ -> []
      -- (in a block, only a name read there: one naming a line run for
      -- what it does, read nowhere, means nothing either way)
      With body bs ->
        let read n = Set.member n (Set.unions (exprFreeVars body : map (exprFreeVars . fn) bs))
        in block read bs ++ go body ++ concatMap (go . bindBody) bs
      _ -> concatMap go (exprChildren ex)
    fromFile b = maybe False (not . ("<" `isPrefixOf`) . srcFile) (bindPos b)
    fn b = foldr Lam (bindBody b) (bindParams b)
    imported b = null (bindParams b) && case bindBody b of
      FieldAccess (Name m) _ -> "_destruct_" `T.isPrefixOf` m || "__mod_" `T.isPrefixOf` m
      _ -> False
    block read bs =
      let defs = [ b | b <- bs, bindDomain b `elem` [Value, Lazy], fromFile b
                     , bindName b /= "_"   -- (_ = ...: a line run for what it does)
                     , not ("_stmt_" `T.isPrefixOf` bindName b), not ("_destruct_" `T.isPrefixOf` bindName b) ]
      in [ (bindPos later, T.unpack n ++ ": this replaces the " ++ T.unpack n
                           ++ " defined" ++ maybe "" (\p -> " on line " ++ show (srcLine p)) (bindPos earlier)
                           ++ " in the same block (a second definition extends the first only when it is a -> match"
                           ++ " without a catch-all): the two are easy to mix up, so give one of them another name")
         | (i, earlier) <- zip [0 :: Int ..] defs, not (imported earlier), let n = bindName earlier, read n
         , later <- take 1 [ b | (j, b) <- zip [0 ..] defs, j > i, bindName b == bindName earlier ]
         -- (a value defined again: in a block it is in scope from there on,
         -- at the top level an error)
         , not (isValueDef earlier && isValueDef later)
         , Nothing <- [chainOpen (fn later) (fn earlier)] ]

-- | Statements of a block whose value is not used and that only compute
-- data (a list, a record, a literal, a lambda, an operator): most often a
-- line meant to continue the expression above it, as in
--   f x = join ","
--     [a, b]
-- where the indented line is a statement of f's block, and f is join ",".
-- (Not the modules a program imports: they are checked as they load.)
unusedStatementWarnings :: Expr -> [(Maybe SrcPos, String)]
unusedStatementWarnings e = case e of
  Namespace bs -> concatMap (go . bindBody) bs
  _ -> []
  where
    go ex = case ex of
      Namespace _ -> []
      With body bs ->
        [ (bindPos b, "the value of this line is not used: indented under the line above, it is a statement of "
            ++ "that block, not part of its expression (end the line above with \\ to continue it, or "
            ++ "put the expression in parentheses)")
        | b <- bs, "_stmt_" `T.isPrefixOf` bindName b
        , maybe False (not . ("<" `isPrefixOf`) . srcFile) (bindPos b)
        , onlyData (bindBody b)
        , not (Set.member (bindName b) (Set.unions (exprFreeVars body : [ exprFreeVars (bindBody o) | o <- bs ]))) ]
        ++ go body ++ concatMap (go . bindBody) bs
      _ -> concatMap go (exprChildren ex)
    onlyData ex = case ex of
      IntLit _ -> True
      FloatLit _ -> True
      SizedInt {} -> True
      SizedFloat {} -> True
      StringLit _ -> True
      ListLit _ -> True
      Record _ _ -> True
      Lam _ _ -> True
      BinOp op _ _ -> op `elem` binopNames
      _ -> False

preludeShadowWarnings :: Expr -> [(Maybe SrcPos, String)]
-- (Imported modules are checked as they are loaded, in loadModuleSource.)
preludeShadowWarnings e = case e of
  Namespace bs -> inNamespace bs
  _ -> []
  where
    preludeNames = Set.fromList [bindName b | b <- preludeBindings]
    fromFile b = maybe False (not . ("<prelude>" `isPrefixOf`) . srcFile) (bindPos b)
    fn b = foldr Lam (bindBody b) (bindParams b)
    inNamespace bs =
      let defs = [b | b <- bs, bindDomain b `elem` [Value, Lazy]]
          counts = Map.fromListWith (+) [(bindName b, 1 :: Int) | b <- defs]
          byName = Map.fromList [(bindName b, b) | b <- defs]
          uses b = Set.intersection (exprFreeVars (fn b)) (Map.keysSet byName)
          -- the namespace's bindings reachable from these names, not
          -- going through `n` itself
          reach n = go Set.empty
            where go seen [] = seen
                  go seen (x : xs)
                    | x == n || Set.member x seen = go seen xs
                    | Just b <- Map.lookup x byName = go (Set.insert x seen) (Set.toList (uses b) ++ xs)
                    | otherwise = go seen xs
      in [ (bindPos h, T.unpack (bindName h) ++ ": calls " ++ T.unpack n ++ " with its own arguments, "
                       ++ "and " ++ T.unpack n ++ " here is this file's (it replaces the prelude's), which leads back to "
                       ++ T.unpack (bindName h) ++ ": this never finishes. Did you mean the prelude's "
                       ++ T.unpack n ++ "? (then give this file's another name)")
         | d <- defs, let n = bindName d
         , Set.member n preludeNames, fromFile d
         , Map.lookup n counts == Just 1
         , not (null (bindParams d)) || isLam (bindBody d)
         , Nothing <- [chainOpen (fn d) (Name n)]
         , hn <- Set.toList (reach n (Set.toList (Set.delete n (uses d))))
         , Just h <- [Map.lookup hn byName]
         , Set.member n (uses h)
         , let ps = paramsOf h
         , any (all (\a -> case a of Name x -> Set.member x ps; _ -> False)) (callsTo n (fn h)) ]
         ++
         -- a name imported ({x} = import ...) and then defined again in the
         -- same scope: the definition replaces the import (unless it extends
         -- it, as an open function), which is then never used
         [ (bindPos later, T.unpack (bindName later) ++ ": this replaces the " ++ T.unpack (bindName later)
                           ++ " imported" ++ maybe "" (\p -> " on line " ++ show (srcLine p)) (bindPos imp)
                           ++ ", which is then unused")
         | (i, imp) <- zip [0 :: Int ..] defs, isImported imp, fromFile imp
         , later <- take 1 [b | (j, b) <- zip [0 ..] defs, j > i, bindName b == bindName imp]
         , Nothing <- [chainOpen (fn later) (Name (bindName imp))] ]
    isImported b = null (bindParams b) && case bindBody b of
      FieldAccess (Name m) _ -> "_destruct_" `T.isPrefixOf` m || "__mod_" `T.isPrefixOf` m
      _ -> False
    paramsOf h = Set.fromList (go (fn h)) where
      go (Lam p b) = lamParamName p : go b
      go _ = []
    -- the argument lists of the calls of n in an expression
    callsTo n ex = case spine ex [] of
      (Name m, args@(_ : _)) | m == n -> args : concatMap (callsTo n) args
      _ -> concatMap (callsTo n) (exprChildren ex)
    spine (App f x) args = spine f (x : args)
    spine f args = (f, args)
    isLam (Lam _ _) = True
    isLam _ = False

-- | Names an imported module uses that it doesn't bind (or the prelude).
-- A module is a namespace inside the importing code, so such a name would
-- otherwise mean whatever the importer binds under it; checked before
-- reduction, module by module (a namespace whose bindings come from a
-- different file than the code around it).
moduleUnboundErrors :: FilePath -> Expr -> [(Maybe SrcPos, String)]
moduleUnboundErrors topFile = go topFile
  where
    known = Set.unions [ Map.keysSet (envMap builtinEnv), builtinNames, nativeBuiltinNames
                       , runtimeBuiltinNames, Set.fromList ["world"]
                       , Set.fromList [bindName b | b <- preludeBindings] ]
    fileOf bs = case [srcFile p | b <- bs, Just p <- [bindPos b], not ("<prelude>" `isPrefixOf` srcFile p)] of
      (f : _) -> Just f
      [] -> Nothing
    go cur e = case e of
      Namespace bs | Just f <- fileOf bs, f /= cur ->
        let own = Set.fromList (map bindName bs)
            errs = [ (bindPos b, T.unpack (bindName b) ++ ": undefined name" ++ plural names
                                 ++ ": " ++ T.unpack (T.intercalate ", " names))
                   | b <- bs, bindDomain b `elem` [Value, Lazy]
                   , maybe False ((== f) . srcFile) (bindPos b)
                   , not (hasMeta (bindBody b))
                   , let names = filter isCheckable . Set.toList $
                           unboundIn (Set.union own known) Set.empty (foldr Lam (bindBody b) (bindParams b))
                   , not (null names) ]
        in errs ++ concatMap (go f) (exprChildren e)
      _ -> concatMap (go cur) (exprChildren e)
    isCheckable n = case T.uncons n of
      Just (c, _) -> not (c >= 'A' && c <= 'Z') && not ("__" `T.isPrefixOf` n) && n /= "_"
      Nothing -> False
    plural [_] = ""
    plural _ = "s"
    hasMeta e = case e of
      Quote _ -> True
      Splice _ -> True
      _ -> any hasMeta (exprChildren e)

-- | The names an expression uses that no enclosing binding provides.  A
-- binding without parameters that uses its own name outside a lambda means
-- the outer binding of that name (x = x + 1), so there it is only bound if
-- an enclosing scope binds it; `pending` holds such names until a lambda,
-- inside which they mean the binding itself.
unboundIn :: Set.Set T.Text -> Set.Set T.Text -> Expr -> Set.Set T.Text
unboundIn bound pending expr = case expr of
  Name n | Set.member n bound -> Set.empty
         | otherwise -> Set.singleton n
  Lam p b -> unboundIn (Set.insert p (Set.insert (lamParamName p) (Set.union bound pending))) Set.empty b
  Thunk e -> unboundIn (Set.union bound pending) Set.empty e
  With e bs -> scope e bs
  Namespace bs -> scope (IntLit 0) bs
  Record _ bs -> Set.unions [unboundIn (Set.union bound (Set.fromList (bindParams b))) pending (bindBody b) | b <- runtime bs]
  Case sc alts -> Set.union (unboundIn bound pending sc) $ Set.unions
    [ Set.unions (unboundIn bound' pending body : maybe [] (pure . unboundIn bound' pending) g)
    | Alt pat g body <- alts, let bound' = Set.union bound (patVars pat) ]
  Quote _ -> Set.empty
  Splice _ -> Set.empty
  -- (an operator is a name too, unless the runtime implements it)
  BinOp op l r -> Set.unions
    [ if op `elem` binopNames || Set.member op bound then Set.empty else Set.singleton op
    , unboundIn bound pending l, unboundIn bound pending r ]
  _ -> Set.unions (map (unboundIn bound pending) (exprChildren expr))
  where
    runtime bs = [b | b <- bs, bindDomain b `elem` [Value, Lazy]]
    scope e bs =
      let defined = Set.fromList (map bindName (runtime bs))
          inner = Set.union bound defined
          one b
            | null (bindParams b) =
                let n = bindName b
                    outerHas = Set.member n bound
                    bound' = if outerHas then inner else Set.delete n inner
                    pending' = if outerHas then pending else Set.insert n pending
                in unboundIn bound' pending' (bindBody b)
            | otherwise = unboundIn (Set.union inner (Set.fromList (bindParams b))) pending (bindBody b)
      in Set.unions (unboundIn inner pending e : map one (runtime bs))

-- | Check if a warning originates from the prelude
isPreludeWarning :: Warning -> Bool
isPreludeWarning (TypeWarning pos _ _) = isPosPrelude pos
isPreludeWarning (TraitWarning pos _ _) = isPosPrelude pos
isPreludeWarning (GeneralWarning pos _) = isPosPrelude pos

isPosPrelude :: Maybe SrcPos -> Bool
isPosPrelude (Just pos) = "<prelude>" `isPrefixOf` srcFile pos
isPosPrelude Nothing    = False

-- | Format a source location for error messages
fmtLoc :: FilePath -> Maybe SrcPos -> String
fmtLoc file Nothing    = file
fmtLoc _    (Just pos) = prettySrcPos pos

-- | Deduplicate errors: merge same-line errors into one message
dedupByLine :: [(Maybe SrcPos, String)] -> [(Maybe SrcPos, String)]
dedupByLine msgs =
  let lineKey (Just p)  = Just (srcFile p, srcLine p)
      lineKey Nothing   = Nothing
      -- Group by source line, dedup messages within each group
      grouped = Map.map (intercalate "; " . reverse)
                  (Map.fromListWith (\new old -> if head new `elem` old then old else new ++ old)
                     [(lineKey pos, [msg]) | (pos, msg) <- msgs])
      -- Reconstruct with original positions
      posMap = Map.fromList [(lineKey pos, pos) | (pos, _) <- msgs]
  in [(Map.findWithDefault Nothing k posMap, msg) | (k, msg) <- Map.toList grouped]

-- | A module the program reads only as m.field (never m itself: passed,
-- or kept in a value) keeps only the bindings those fields need, so a
-- call into a library left as written (m.f x, f too large to inline) does
-- not bring all of the library into the C. (Only in a program whose main
-- is a function of the world: another prints its bindings, modules and all.)
pruneModules :: Expr -> Expr
pruneModules (Namespace top)
  | any (\b -> bindName b == "main" && mainFn b) top = Namespace (map prune top)
  where
    prune b
      | Namespace mbs <- bindBody b, null (bindParams b), bindDomain b `elem` [Value, Lazy]
      , Just fields <- fieldsOnly (bindName b)
      = let vbs = [x | x <- mbs, bindDomain x `elem` [Value, Lazy]]
            names = Set.fromList (map bindName vbs)
            keep = reach vbs names (Set.intersection fields names)
        in b { bindBody = Namespace [x | x <- mbs, bindName x `Set.member` keep] }
      | otherwise = b
    -- (the fields of m the program reads; Nothing if it uses m otherwise)
    -- (one walk for all of them: a walk per module made this the
    -- program's size times its modules)
    fieldsOnly m = case Map.lookup m uses of
      Nothing -> Just Set.empty
      Just fs -> fs
    modNames = Set.fromList [ bindName b | b <- top, Namespace _ <- [bindBody b] ]
    uses = foldl (flip usesIn) Map.empty (map bindBody top)
    usesIn e acc = case e of
      FieldAccess (Name n) f | n `Set.member` modNames ->
        Map.insertWith both n (Just (Set.singleton f)) acc
      Name n | n `Set.member` modNames -> Map.insert n Nothing acc
      _ -> foldl (flip usesIn) acc (exprChildren e)
    both (Just a) (Just b) = Just (Set.union a b)
    both _ _ = Nothing
    mainFn b = not (null (bindParams b)) || isLam (bindBody b)
    isLam (Lam _ _) = True
    isLam _ = False
    -- (the names among a module's bindings that these need, by name)
    reach vbs names = go
      where
        go seen =
          let more = Set.unions [ Set.intersection names (exprFreeVars (foldr Lam (bindBody x) (bindParams x)))
                                | x <- vbs, bindName x `Set.member` seen ]
              seen' = Set.union seen more
          in if seen' == seen then seen else go seen'
pruneModules e = e

-- | Strip deeply nested Namespace content from circular imports for codegen.
-- Only strips Namespace nesting that contains circular module references
-- (detected by __mod_ Name prefixes). Non-circular module hierarchies are
-- left intact.
stripDeepModules :: Int -> Expr -> Expr
stripDeepModules maxD = go False 0
  where
    go _ d (Namespace bs)
      | d >= maxD && circular = StringLit "<closure>"
      | otherwise = Namespace (map (goB circular' (d + 1)) bs)
      where circular = hasCircularRef (Namespace bs)
            circular' = circular
    go c d (Record t bs)  = Record t (map (goB c d) bs)
    go c d (App f x)      = App (go c d f) (go c d x)
    go c d (BinOp op l r) = BinOp op (go c d l) (go c d r)
    go c d (Lam p b)      = Lam p (go c d b)
    go c d (FieldAccess e f) = FieldAccess (go c d e) f
    go c d (Case s alts)  = Case (go c d s)
      (map (\(Alt p g body) -> Alt p (fmap (go c d) g) (go c d body)) alts)
    go c d (With e bs)    = With (go c d e) (map (goB c d) bs)
    go _ _ e              = e
    -- If in a circular context at boundary depth, strip non-simple bodies
    goB circ d b =
      let body' = go circ d (bindBody b)
          origBody = bindBody b
      in if circ && d >= 2 && isCircularBackRef origBody
         then b { bindBody = StringLit "<closure>" }
         else if d >= maxD && circ && not (isSimpleVal body')
         then b { bindBody = StringLit "<closure>" }
         else b { bindBody = body' }
    -- A circular back-ref has __mod_ Names within 2 levels of nesting
    isCircularBackRef e = case e of
      Namespace _ -> minModDepth 0 e <= 2
      _           -> False
    minModDepth d (Name n)
      | "__mod_" `T.isPrefixOf` n && "__" `T.isSuffixOf` n = d
    minModDepth d (Namespace bs) = minimum ((maxBound :: Int) : map (minModDepth (d+1) . bindBody) bs)
    minModDepth d (App f x)      = min (minModDepth d f) (minModDepth d x)
    minModDepth d (BinOp _ l r)  = min (minModDepth d l) (minModDepth d r)
    minModDepth _ _              = maxBound
    isSimpleVal (IntLit _)    = True
    isSimpleVal (FloatLit _)  = True
    isSimpleVal (StringLit _) = True
    isSimpleVal (Record _ bs) = all (isSimpleVal . bindBody) bs
    isSimpleVal _             = False

-- | Check if an expression tree contains circular module references (__mod_ names)
hasCircularRef :: Expr -> Bool
hasCircularRef (Name n)       = "__mod_" `T.isPrefixOf` n && "__" `T.isSuffixOf` n
hasCircularRef (Namespace bs) = any (hasCircularRef . bindBody) bs
hasCircularRef (Record _ bs)  = any (hasCircularRef . bindBody) bs
hasCircularRef (App f x)      = hasCircularRef f || hasCircularRef x
hasCircularRef (BinOp _ l r)  = hasCircularRef l || hasCircularRef r
hasCircularRef (Lam _ b)      = hasCircularRef b
hasCircularRef (FieldAccess e _) = hasCircularRef e
hasCircularRef (Case s alts)  = hasCircularRef s || any (\(Alt _ g b) -> hasCircularRef b || maybe False hasCircularRef g) alts
hasCircularRef (With e bs)    = hasCircularRef e || any (hasCircularRef . bindBody) bs
hasCircularRef _              = False

-- | Resolve all imports in an AST, replacing Import nodes with parsed content.
-- Circular imports are replaced with Name references to top-level module bindings.
resolveImports :: String -> Bool -> String -> Expr -> IO (Expr, LinkInfo)
resolveImports cc noCache file expr = do
  src <- TIO.readFile file
  result <- resolveAndPin cc noCache False (Just src) file expr
  case result of
    Left err -> do
      hPutStrLn stderr err
      exitFailure
    Right (ast, li, _) -> pure (ast, li)

-- | Like resolveImports but also returns the Merkle hash map (URL → hash).
-- When allowUnpinned is True (used by `milang pin`), URL imports without a
-- sha256 are accepted so that their hashes can be computed.
-- When refix is True, expr is the file's parsed program, and it is parsed
-- again if it imports operators with their own fixities (refixImports).
resolveAndPin :: String -> Bool -> Bool -> Maybe T.Text -> String -> Expr -> IO (Either String (Expr, LinkInfo, Map.Map String String))
resolveAndPin cc noCache allowUnpinned refix file expr = do
  cache      <- newIORef Map.empty
  inProgress <- newIORef Set.empty
  circRefs   <- newIORef Set.empty
  linkRef    <- newIORef emptyLinkInfo
  merkle     <- newIORef Map.empty
  hashErrs   <- newIORef []
  otherErrs  <- newIORef []
  children   <- newIORef []
  let ctx = ResCtx cache inProgress circRefs linkRef merkle hashErrs otherErrs children
                   noCache allowUnpinned cc file
  -- (imports the program computes are resolved as it is reduced, with
  -- this resolution's cache: see importHook)
  writeIORef hookCtxRef (Just ctx)
  resolved0 <- resolveExpr ctx (takeDirectory file) expr
  refixed <- case refix of
    Just src | not (Map.null (importedFixities resolved0)) ->
      refixImports ctx (takeDirectory file) file src resolved0
    _ -> pure (Right resolved0)
  resolved <- either (\e -> recordImportError ctx e >> pure resolved0) pure refixed
  -- Check for hash verification and other import errors
  errs <- readIORef hashErrs
  others <- nub . reverse <$> readIORef otherErrs
  case (errs, others) of
    ([], []) -> do
      -- Lift circular-referenced modules as top-level bindings
      circSet  <- readIORef circRefs
      cacheMap <- readIORef cache
      li       <- readIORef linkRef
      mh       <- readIORef merkle
      let result = if Set.null circSet
            then resolved
            else
              let modBinds = [ Binding { bindDomain = Value
                                       , bindName   = moduleRefName p
                                       , bindParams = []
                                       , bindBody   = content
                                       , bindPos    = Nothing
                                       }
                             | p <- Set.toList circSet
                             , Just content <- [Map.lookup p cacheMap]
                             ]
              in case resolved of
                   Namespace bs -> Namespace (modBinds ++ bs)
                   _ -> resolved
      pure $ Right (result, li, mh)
    _ -> pure $ Left $ intercalate "\n" $
      concat [ [ "Hash mismatch for " ++ path, "  expected: " ++ expected, "  actual:   " ++ actual ]
             | (path, expected, actual) <- reverse errs ]
      ++ map ("error: " ++) others
      ++ [ if null others
             then "sha256 verification failed for " ++ show (length errs) ++ " import(s)"
             else "import failed: " ++ show (length errs + length others) ++ " error(s)" ]

-- | Generate a stable reference name for a module file path
moduleRefName :: FilePath -> T.Text
moduleRefName path = "__mod_" <> T.pack (map sanitize path) <> "__"
  where sanitize '/' = '_'; sanitize '.' = '_'; sanitize '-' = '_'; sanitize c = c

-- | Parse a program and resolve its imports. Operators destructured from
-- an import, as in {(<+>)} = import "ops", take their precedence and
-- associativity from that module's :! declarations; since those are only
-- known once the import is resolved, a file importing such operators is
-- parsed a second time with them (the file's own :! declarations win).
-- The second resolution hits the import cache; it gets its own link-info
-- and Merkle-children refs so nothing is counted twice.
parseAndResolve :: ResCtx -> FilePath -> String -> T.Text -> IO (Either String Expr)
parseAndResolve ctx dir name src = case parseProgram name src of
  Left err -> pure (Left (errorBundlePretty err))
  Right ast -> fmap exportFixities <$> (resolveExpr ctx dir ast >>= refixImports ctx dir name src)

-- | A module passes on the fixities of the operators it imports: each
-- top-level name it picks out of an import with a :! declaration gets one of
-- its own (unless it declares one itself), so the fixity survives any
-- number of re-imports and renames.
exportFixities :: Expr -> Expr
exportFixities (Namespace bs) = Namespace (bs ++ extra)
  where
    own = Set.fromList [ bindName b | b <- bs, bindDomain b == Parse ]
    pos = Map.fromList [ (bindName b, bindPos b) | b <- bs ]
    extra = [ Binding Parse n [] (fixityRecord fx) (Map.findWithDefault Nothing n pos)
            | (n, fx) <- scopeFixities bs, not (Set.member n own) ]
    fixityRecord (prec, assoc) = Record ""
      [ Binding Value "prec" [] (IntLit (fromIntegral prec)) Nothing
      , Binding Value "assoc" [] (Name (if assoc == RightAssoc then "Right" else "Left")) Nothing ]
exportFixities e = e

-- | The second step of parseAndResolve, for an already resolved program.
refixImports :: ResCtx -> FilePath -> String -> T.Text -> Expr -> IO (Either String Expr)
refixImports ctx dir name src resolved
  | Map.null fixities = pure (Right resolved)
  | otherwise = case parseProgramWith fixities name src of
      Left err -> pure (Left (errorBundlePretty err))
      Right ast' -> do
        li <- newIORef emptyLinkInfo
        ch <- newIORef []
        Right <$> resolveExpr ctx { rcLinkRef = li, rcChildren = ch } dir ast'
  where fixities = importedFixities resolved

-- | Fixities of the names a resolved program destructures from imported
-- modules that declare them with :!, keyed by the local name.
importedFixities :: Expr -> OpTable
importedFixities = Map.fromList . go
  where
    go (Namespace bs) = scope bs
    go (Record _ bs) = scope bs
    go (App f x) = go f ++ go x
    go (BinOp _ l r) = go l ++ go r
    go (Lam _ b) = go b
    go (Case e alts) = go e ++ concat [ go b ++ maybe [] go g | Alt _ g b <- alts ]
    go (With e bs) = go e ++ concatMap (go . bindBody) bs
    go (Thunk e) = go e
    go (ListLit es) = concatMap go es
    go _ = []
    scope bs = scopeFixities bs ++ concat [ go (bindBody b) | b <- bs, not (isModule (bindBody b)) ]
    isModule (Namespace _) = True
    isModule _ = False

-- | The fixities of the names one scope picks out of imported modules: a
-- binding x = tmp.field, where tmp is bound in the same scope to a module
-- (directly, or through other names for it) that declares field with :!.
scopeFixities :: [Binding] -> [(T.Text, (Int, Assoc))]
scopeFixities bs =
  [ (bindName b, fx)
  | b <- bs, bindDomain b == Value
  , FieldAccess (Name tmp) field <- [bindBody b]
  , Just ms <- [Map.lookup tmp modules]
  , Just fx <- [lookup field [ (bindName m, fixityOf (bindBody m)) | m <- ms, bindDomain m == Parse ]] ]
  where
    direct = Map.fromList [ (bindName b, ms) | b <- bs, Namespace ms <- [bindBody b] ]
    aliases = [ (bindName b, n) | b <- bs, bindDomain b == Value, Name n <- [bindBody b] ]
    modules = grow direct
    grow m = let m' = Map.union m (Map.fromList [ (a, ms) | (a, n) <- aliases, Just ms <- [Map.lookup n m] ])
             in if Map.size m' == Map.size m then m else grow m'
    fixityOf body =
      let fields = case body of { Record _ fs -> fs; Namespace fs -> fs; _ -> [] }
          field k = lookup k [ (bindName f, bindBody f) | f <- fields ]
          prec = case field "prec" of { Just (IntLit n) -> fromIntegral n; _ -> 50 }
          assoc = case field "assoc" of
            Just (Name t) | "Right" `T.isPrefixOf` T.toTitle t -> RightAssoc
            Just (Record t _) | "Right" `T.isPrefixOf` T.toTitle t -> RightAssoc
            _ -> LeftAssoc
      in (prec, assoc)

resolveExpr :: ResCtx -> String -> Expr -> IO Expr
-- Handle import' "path" (opts) — 2-arg import with options, all written
-- as literals (annotate, a function, aside)
resolveExpr ctx dir (App (App (Name "import'") (StringLit path)) (Record _ opts))
  | all literalOption opts = do
      annot <- case extractAnnotate opts of
        Just f -> Just <$> resolveExpr ctx dir f
        Nothing -> pure Nothing
      result <- resolveRequest ctx dir (T.unpack path) [ b | b <- opts, bindName b /= "annotate" ]
      -- If annotate option is present, wrap with __ffi_apply
      pure $ case annot of
        Just f' -> App (App (Name "__ffi_apply") f') result
        Nothing -> result
-- An import whose path or options are computed: resolved as the program is
-- reduced, once they are known (Core.Reduce's __import, importHook)
resolveExpr ctx dir (App (App (Name "import'") p) o) = computedImport ctx dir p o
resolveExpr ctx dir (App (Name "import") (StringLit path)) = resolveExpr ctx dir (Import path)
resolveExpr ctx dir (App (Name "import") p) = computedImport ctx dir p (Record "" [])
-- (import and import' as values, as in map import paths)
resolveExpr ctx dir (Name "import") =
  Lam "__import_p" <$> computedImport ctx dir (Name "__import_p") (Record "" [])
resolveExpr ctx dir (Name "import'") =
  Lam "__import_p" . Lam "__import_o" <$> computedImport ctx dir (Name "__import_p") (Name "__import_o")
-- Handle regular imports
resolveExpr ctx dir (Import path) =
  resolveImport ctx dir (T.unpack path) Nothing False Nothing
resolveExpr ctx dir (Namespace bs) = do
  bs' <- mapM (resolveBinding ctx dir) bs
  computedOperators ctx bs'
  pure (Namespace bs')
resolveExpr ctx dir (App f x) =
  App <$> resolveExpr ctx dir f <*> resolveExpr ctx dir x
resolveExpr ctx dir (BinOp op l r) =
  BinOp op <$> resolveExpr ctx dir l <*> resolveExpr ctx dir r
resolveExpr ctx dir (Lam p b) =
  Lam p <$> resolveExpr ctx dir b
resolveExpr ctx dir (Record t bs) = do
  bs' <- mapM (resolveBinding ctx dir) bs
  computedOperators ctx bs'
  pure (Record t bs')
resolveExpr ctx dir (FieldAccess e f) =
  (\e' -> FieldAccess e' f) <$> resolveExpr ctx dir e
resolveExpr ctx dir (Case s alts) =
  Case <$> resolveExpr ctx dir s <*> mapM (resolveAlt ctx dir) alts
resolveExpr ctx dir (Thunk e) = Thunk <$> resolveExpr ctx dir e
resolveExpr ctx dir (ListLit es) = ListLit <$> mapM (resolveExpr ctx dir) es
resolveExpr ctx dir (With e bs) = do
  bs' <- mapM (resolveBinding ctx dir) bs
  computedOperators ctx bs'
  (\e' -> With e' bs') <$> resolveExpr ctx dir e
resolveExpr ctx dir (Quote e) = Quote <$> resolveExpr ctx dir e
resolveExpr ctx dir (Splice e) = Splice <$> resolveExpr ctx dir e
resolveExpr _ _ e = pure e  -- literals, names, errors

-- | Unified import resolution: handles local files and URLs
-- | An import option written as a literal: what the import resolver reads
-- before the program is reduced (else the import is resolved as it is)
literalOption :: Binding -> Bool
literalOption b = bindName b == "annotate" || lit (bindBody b)
  where
    lit e = case e of
      StringLit _ -> True
      IntLit _ -> True
      FloatLit _ -> True
      ListLit es -> all lit es
      _ -> False

-- | An import computed by the program: left for the reducer, with the file
-- it is written in (what a relative path is relative to). A module imported
-- by URL, or a package, may only import what it names literally: what it
-- fetches stays what its source (and its pin) says, and nothing computed
-- at compile time leaves the machine in a URL.
computedImport :: ResCtx -> String -> Expr -> Expr -> IO Expr
computedImport ctx dir p o = do
  p' <- resolveExpr ctx dir p
  o' <- resolveExpr ctx dir o
  absDir <- if isURL dir then pure dir else catch (makeAbsolute dir) (\(_ :: IOException) -> pure dir)
  inPackage <- if isURL dir then pure Nothing else packageRootOf absDir
  if isURL dir || inPackage /= Nothing
    then do
      let msg = "an import in " ++ rcFile ctx ++ " computes its path or options; "
                ++ (if isURL dir then "a module imported by URL" else "a package")
                ++ " may only import paths and options it writes as literals"
      recordImportError ctx msg
      pure (Error (T.pack msg))
    else do
      canonDir <- catch (canonicalizePath absDir) (\(_ :: IOException) -> pure absDir)
      -- (the file it is written in: where its path is relative to, and
      -- which files are computing their imports, see importHook)
      let at = canonDir </> takeFileName (rcFile ctx)
      pure (App (App (App (Builtin "__import") (StringLit (T.pack at))) p') o')

-- | Operators picked out of a computed import, {(<+>)} = import path:
-- their fixities are not known when the file is parsed, so they are refused
-- rather than parsed at the default.
computedOperators :: ResCtx -> [Binding] -> IO ()
computedOperators ctx bs =
  mapM_ (\(n, pos) -> recordImportError ctx $ fmtLoc (rcFile ctx) pos ++ ": operator " ++ T.unpack n
          ++ " comes from an import whose path or options are computed; an operator needs"
          ++ " an import written with a literal path, for its precedence")
    [ (bindName b, bindPos b) | b <- bs, bindDomain b == Value, isOperatorName (bindName b)
    , FieldAccess (Name tmp) _ <- [bindBody b], tmp `Set.member` computed ]
  where
    computed = Set.fromList [ bindName b | b <- bs, isComputed (bindBody b) ]
    isComputed e = case e of
      App (App (App (Builtin "__import") _) _) _ -> True
      _ -> False
    isOperatorName n = case T.uncons n of
      Just (c, _) -> not (isAlphaNum c || c == '_')
      Nothing -> False

-- | Resolve one import, its path and options known: a file, module, URL,
-- package or header, or (code = "...") C given as a string. Shared by
-- imports written literally and those the program computes (importHook).
resolveRequest :: ResCtx -> String -> String -> [Binding] -> IO Expr
resolveRequest ctx dir pathStr opts = do
  let sha256  = extractSha256 opts
      standardImport = extractStandardImport opts
      funFilter = extractFilter opts
      buildOpts = nub [ bindName b | b <- opts, bindName b `elem` buildOptionNames ]
  -- Build options (flags, src, ...) reach the C compiler command line, so only
  -- local files may set them. A remote module asking for them is refused.
  when (isURL dir && not (null buildOpts)) $
    recordImportError ctx $ "a remote module under " ++ dir ++ " sets "
      ++ intercalate ", " (map T.unpack buildOpts) ++ " on import " ++ show pathStr
      ++ "; only local files may pass options to the C compiler"
  -- For local imports from local files, extract link info
  unless (isURL pathStr || isURL dir) $ do
    importOpts <- extractImportOpts dir opts
    modifyIORef (rcLinkRef ctx) (mergeLinkInfo importOpts)
  srcErr <- case [ b | b <- opts, bindName b == "source" ] of
    [] -> pure Nothing
    (b : _) -> case (bindBody b, [ l | Binding { bindName = "source_lang", bindBody = StringLit l } <- opts ]) of
      (StringLit text, langs) -> addSource ctx dir pathStr text (case langs of { (l : _) -> l; [] -> "c" })
      _ -> pure (Just ("import' " ++ show pathStr ++ ": source is C or C++ source, a string"))
  case srcErr of
   Just err -> pure (Error (T.pack err))
   Nothing -> case [ b | b <- opts, bindName b == "code" ] of
    [] -> resolveImport ctx dir pathStr sha256 standardImport funFilter
    (b : _) -> case bindBody b of
      StringLit src -> resolveCode ctx dir pathStr src funFilter
      _ -> pure (Error (T.pack ("import' " ++ show pathStr ++ ": code is C source, a string")))

-- | C given to import' as a string (code = src): imported as a header
-- holding it would be, under the same rules (--no-ffi, --no-remote-ffi), its
-- own functions exported (not those of what it includes). It is kept in the
-- cache under its hash, which the program's C includes; headers next to the
-- importing file are found as a header's would be.
resolveCode :: ResCtx -> String -> String -> T.Text -> Maybe [T.Text] -> IO Expr
#if defined(wasm32_HOST_ARCH)
resolveCode _ _ pathStr _ _ = pure (Error (T.pack ("cannot import " ++ pathStr
  ++ " here: the compiler running in WebAssembly has no C compiler")))
#else
resolveCode ctx dir pathStr src funFilter = do
  refusal <- ffiRefusal dir pathStr
  case refusal of
    Just msg -> pure (Error (T.pack msg))
    Nothing -> do
      cdir <- (</> "code") <$> getXdgDirectory XdgCache "milang"
      createDirectoryIfMissing True cdir
      let bytes = TE.encodeUtf8 src
          file = cdir </> ("c" ++ take 32 (hashBytes bytes) ++ ".h")
          key = "<code:" ++ file ++ ">"
          guardName = "MILANG_CODE_" ++ take 32 (hashBytes bytes)
      cached <- Map.lookup key <$> readIORef (rcCache ctx)
      absDir <- catch (makeAbsolute dir) (\(_ :: IOException) -> pure dir)
      modifyIORef (rcLinkRef ctx) (mergeLinkInfo (LinkInfo [] [] [absDir] [] [] []))
      case cached of
        Just ns -> pure ns
        Nothing -> do
          exists <- doesFileExist file
          unless exists $ do
            -- (written whole under another name, then renamed: another
            -- compile reading it never sees half of it)
            let tmp = file ++ ".tmp" ++ take 8 (hashBytes (BS8.pack pathStr))
            BS.writeFile tmp (BS.concat [ BS8.pack ("#ifndef " ++ guardName ++ "\n#define " ++ guardName ++ "\n")
                                        , bytes, BS8.pack "\n#endif\n" ])
            renameFile tmp file
          result <- loadCHeaderWith True ["-I" ++ absDir] (rcCC ctx) file file False funFilter
          case result of
            Left err -> pure (Error (T.pack ("import' " ++ show pathStr ++ ": " ++ err)))
            Right ns -> do
              modifyIORef (rcCache ctx) (Map.insert key ns)
              pure ns
#endif

-- | Source given to import' as a string (source = text; source_lang = "c"
-- or "c++"): compiled with the program as a file of its own, kept in the
-- cache under its hash (as code is). Gated as a header is. Nothing, or why
-- it is refused.
addSource :: ResCtx -> String -> String -> T.Text -> T.Text -> IO (Maybe String)
#if defined(wasm32_HOST_ARCH)
addSource _ _ pathStr _ _ = pure (Just ("cannot import " ++ pathStr
  ++ " here: the compiler running in WebAssembly has no C compiler"))
#else
addSource ctx dir pathStr text lang
  | lang `notElem` ["c", "c++"] = pure (Just ("import' " ++ show pathStr ++ ": source_lang is \"c\" or \"c++\", not " ++ show lang))
  | otherwise = do
      refusal <- ffiRefusal dir pathStr
      case refusal of
        Just msg -> pure (Just msg)
        Nothing -> do
          cdir <- (</> "code") <$> getXdgDirectory XdgCache "milang"
          createDirectoryIfMissing True cdir
          let bytes = TE.encodeUtf8 text
              file = cdir </> ("s" ++ take 32 (hashBytes bytes) ++ (if lang == "c++" then ".cpp" else ".c"))
          exists <- doesFileExist file
          unless exists $ do
            let tmp = file ++ ".tmp" ++ take 8 (hashBytes (BS8.pack pathStr))
            BS.writeFile tmp bytes
            renameFile tmp file
          absDir <- catch (makeAbsolute dir) (\(_ :: IOException) -> pure dir)
          modifyIORef (rcLinkRef ctx) (mergeLinkInfo (LinkInfo ["-lstdc++" | lang == "c++"] [file] [absDir] [] [] []))
          pure Nothing
#endif

-- | The resolution whose cache imports computed as the program is reduced
-- use (the last begun: each command resolves one program)
{-# NOINLINE hookCtxRef #-}
hookCtxRef :: IORef (Maybe ResCtx)
hookCtxRef = unsafePerformIO (newIORef Nothing)

-- | What imports computed as the program is reduced add to its link
-- information, and their errors: read once it is reduced (loadAndReduce)
{-# NOINLINE lateLinkRef #-}
lateLinkRef :: IORef LinkInfo
lateLinkRef = unsafePerformIO (newIORef emptyLinkInfo)

{-# NOINLINE lateErrorsRef #-}
lateErrorsRef :: IORef [String]
lateErrorsRef = unsafePerformIO (newIORef [])

-- | The files whose computed imports are being resolved: a module one of
-- them imports may not import it back (its value is what is being computed)
{-# NOINLINE computingRef #-}
computingRef :: IORef (Set.Set String)
computingRef = unsafePerformIO (newIORef Set.empty)

-- | Resolve an import the program computed (Core.Reduce's __import): at is
-- the file it is written in, path and options are known. As a literal import
-- is resolved, with the same cache; what it adds to the link information and
-- its errors are kept for when the program is reduced.
importHook :: T.Text -> T.Text -> [Binding] -> IO Expr
importHook at path opts = do
  mctx <- readIORef hookCtxRef
  case mctx of
    Nothing -> pure (Error "import: no import resolution is running")
    Just ctx0 -> do
      let file = T.unpack at
          dir = takeDirectory file
      busy <- Set.member file <$> readIORef computingRef
      if busy then failWith ("import " ++ show path ++ " in " ++ file
                             ++ " is computed within its own import cycle") else do
        errs <- newIORef []
        hashErrs <- newIORef []
        let ctx = ctx0 { rcLinkRef = lateLinkRef, rcErrors = errs, rcHashErrs = hashErrs, rcFile = file }
        modifyIORef computingRef (Set.insert file)
        r <- resolveRequest ctx dir (T.unpack path) opts
               `finally` modifyIORef computingRef (Set.delete file)
        es <- nub . reverse <$> readIORef errs
        hs <- reverse <$> readIORef hashErrs
        let msgs = es ++ [ "hash mismatch for " ++ p' ++ ": expected " ++ e ++ ", got " ++ a | (p', e, a) <- hs ]
        if not (null msgs) then failWith (intercalate "\n" msgs)
        else if any ("__mod_" `T.isPrefixOf`) (Set.toList (exprFreeVars r))
          then failWith ("import " ++ show path ++ " in " ++ file ++ " closes an import cycle;"
                         ++ " an import in a cycle needs a literal path")
          else pure r
  where
    failWith msg = do
      modifyIORef lateErrorsRef (msg :)
      pure (Error (T.pack msg))

resolveImport :: ResCtx -> String -> String -> Maybe String -> Bool -> Maybe [T.Text] -> IO Expr
resolveImport ctx dir pathStr expectedHash standardImport funFilter
#if defined(wasm32_HOST_ARCH)
  -- (the compiler in a page has no C headers, curl or git)
  | isHeaderImport pathStr = pure (Error (T.pack ("cannot import " ++ pathStr
      ++ " here: the compiler running in WebAssembly has no C headers")))
  | isURL pathStr || isGitSpec pathStr = pure (Error (T.pack ("cannot import " ++ pathStr
      ++ " here: the compiler running in WebAssembly does not fetch modules")))
#endif
  | isHeaderImport pathStr = do
      refusal <- ffiRefusal dir pathStr
      case refusal of
        Just msg -> pure (Error (T.pack msg))
        Nothing -> resolveImportChecked ctx dir pathStr expectedHash standardImport funFilter
  | otherwise = resolveImportChecked ctx dir pathStr expectedHash standardImport funFilter

resolveImportChecked :: ResCtx -> String -> String -> Maybe String -> Bool -> Maybe [T.Text] -> IO Expr
resolveImportChecked ctx dir pathStr expectedHash standardImport funFilter
  -- "<name.h>" names a system header explicitly: found on the C compiler's
  -- include path, even from a module imported by URL
  | Just sysHdr <- systemHeaderName pathStr =
      resolveLocalImport ctx "." sysHdr expectedHash True funFilter
  | isGitSpec pathStr = resolveGitImport ctx pathStr expectedHash
  | isURL pathStr = resolveURLImport ctx (isURL dir) pathStr expectedHash standardImport
  -- prelude, build, ast and std/ modules ship with the compiler, so a remote
  -- module gets them the same way a local file does
  | isBuiltinModule pathStr = resolveLocalImport ctx dir pathStr expectedHash standardImport funFilter
  | isURL dir     = resolveURLImport ctx True (resolveURL dir pathStr) expectedHash standardImport
  | otherwise     = resolveLocalImport ctx dir pathStr expectedHash standardImport funFilter

-- | "<name.h>" -> Just "name.h": an explicit system header.
systemHeaderName :: String -> Maybe String
systemHeaderName p = case p of
  ('<':rest) | not (null rest), last rest == '>', takeExtension (init rest) == ".h"
    -> Just (init rest)
  _ -> Nothing

-- | Import names served by the compiler itself rather than from a file.
isBuiltinModule :: String -> Bool
isBuiltinModule p = p `elem` ["prelude", "build", "ast"] || "std/" `isPrefixOf` p

-- | The project a file is in: the nearest directory above it holding a
-- deps.mi or a .git (Nothing if none does)
projectRootOf :: FilePath -> IO (Maybe FilePath)
projectRootOf dir = do
  marked <- or <$> mapM (\m -> doesPathExist (dir </> m)) ["deps.mi", ".git"]
  let parent = takeDirectory dir
  if marked then pure (Just dir)
  else if parent == dir then pure Nothing
  else projectRootOf parent

inside :: FilePath -> FilePath -> Bool
inside root path = path == root || (dropTrailingPathSeparator root ++ "/") `isPrefixOf` path

-- | Resolve a local file import
resolveLocalImport :: ResCtx -> String -> String -> Maybe String -> Bool -> Maybe [T.Text] -> IO Expr
resolveLocalImport _ctx _dir pathStr _expectedHash _standardImport _funFilter
  | pathStr == "prelude" = pure specialPrelude
  | pathStr == "build"   = pure (bindBody buildBinding)
  | pathStr == "ast"     = pure specialAst
resolveLocalImport ctx _dir pathStr _expectedHash _standardImport _funFilter
  | Just src <- lookup pathStr stdModules = do
      let key = "<" ++ pathStr ++ ">"
      cached <- readIORef (rcCache ctx)
      case Map.lookup key cached of
        Just e  -> pure e
        Nothing -> loadModuleSource ctx key src
  | "std/" `isPrefixOf` pathStr =
      pure $ Error (T.pack ("unknown standard module: " ++ pathStr ++ " (available: "
                            ++ intercalate ", " (map fst stdModules) ++ ")"))
resolveLocalImport ctx dir pathStr _expectedHash standardImport funFilter = do
  let rawPath = dir </> pathStr
  -- Canonicalize to resolve symlinks, ../, etc. for consistent cache keys
  canonPath <- if takeExtension pathStr == ".h"
    then pure rawPath  -- .h files handled separately below
    else catch (canonicalizePath rawPath)
              (\(_ :: IOException) -> pure (normalise rawPath))
  -- Warn if import escapes the project directory; in a fetched package, an
  -- import must stay inside the package's repository
  cwd <- getCurrentDirectory
  absPath <- catch (makeAbsolute canonPath) (\(_ :: IOException) -> pure canonPath)
  absCwd <- catch (makeAbsolute cwd) (\(_ :: IOException) -> pure cwd)
  absDir <- catch (makeAbsolute dir >>= canonicalizePath) (\(_ :: IOException) -> pure dir)
  pkgRoot <- packageRootOf absDir
  let escapesPkg = case pkgRoot of
        Just root -> not ((root ++ "/") `isPrefixOf` absPath)
        Nothing -> False
  projRoot <- maybe absCwd id <$> projectRootOf absDir
  when (pkgRoot == Nothing && not (inside projRoot absPath) && ".." `isInfixOf` pathStr) $ do
    noteWarned
    hPutStrLn stderr ("warning: import " ++ show pathStr ++ " escapes project directory")
  let relPath = canonPath
  cached <- readIORef (rcCache ctx)
  computing <- readIORef computingRef
  if Set.member relPath computing
    then pure $ Error (T.pack ("import " ++ show pathStr ++ " imports " ++ relPath
      ++ " back while its computed imports are resolved; an import in a cycle needs a literal path"))
  else if escapesPkg
    then pure $ Error (T.pack ("import " ++ show pathStr ++ " leaves its package's repository"))
    else case Map.lookup relPath cached of
    Just e  -> pure e
    Nothing -> case Map.lookup pathStr cached of
      Just e -> pure e
      Nothing -> do
        if takeExtension pathStr == ".h"
          then do
            let fullPath = if not (null pathStr) && head pathStr == '/' then pathStr else relPath
            -- A header with no local file is a system header (math.h,
            -- stdio.h, ...): found on the C compiler's include path.
            localExists <- doesFileExist fullPath
            let isSystem = standardImport || not localExists
            unless isSystem $ do
              -- (the header, and the C next to it it may include or link)
              noteRead fullPath
              let hdir = takeDirectory fullPath
              sibs <- listDirectory hdir `catch` (\(_ :: IOException) -> pure [])
              mapM_ (noteRead . (hdir </>)) [ n | n <- sibs, takeExtension n `elem` [".h", ".c"] ]
              autoInfo <- autoLinkInfo fullPath
              modifyIORef (rcLinkRef ctx) (mergeLinkInfo autoInfo)
            result <- loadCHeader (rcCC ctx) fullPath pathStr isSystem funFilter
            case result of
              Left _ | not localExists && not standardImport ->
                pure $ Error (T.pack ("import not found: " ++ pathStr
                  ++ " (no such file next to this module, and the C compiler"
                  ++ " has no system header of that name)"))
              Left err -> pure $ Error (T.pack err)
              Right ns -> do
                modifyIORef (rcCache ctx) (Map.insert relPath ns)
                pure ns
          else do
            progress <- readIORef (rcInProgress ctx)
            if Set.member relPath progress
              then do
                modifyIORef (rcCircRefs ctx) (Set.insert relPath)
                pure $ Name (moduleRefName relPath)
              else do
                exists <- doesFileExist relPath
                if not exists
                  then pure $ Error ("import not found: " <> T.pack pathStr)
                  else do
                    noteRead relPath
                    src <- TIO.readFile relPath
                    loadModuleSource ctx relPath src

-- | Bundled standard modules (core/std/NAME.mi), imported as "std/NAME".
-- Line endings are made LF, as reading a file in text mode does, so a
-- checkout with CRLF endings (Windows) still parses a trailing `\`.
stdModules :: [(String, T.Text)]
stdModules = [ ("std/" ++ dropExtension f, T.replace "\r\n" "\n" (TE.decodeUtf8 bs))
             | (f, bs) <- $(embedDir "std"), takeExtension f == ".mi" ]

-- | Parse, resolve, pre-reduce (with the module's own prelude) and cache a
-- module's source.  Used for files and for the bundled std/ modules.
loadModuleSource :: ResCtx -> FilePath -> T.Text -> IO Expr
loadModuleSource ctx relPath src = do
  modifyIORef (rcInProgress ctx) (Set.insert relPath)
  parsed <- parseAndResolve ctx { rcFile = relPath } (takeDirectory relPath) relPath src
  case parsed of
    Left err -> do
      modifyIORef (rcInProgress ctx) (Set.delete relPath)
      pure $ Error (T.pack err)
    Right resolved -> do
      unless (null (sourceWarnings resolved)) noteWarned
      mapM_ (\(pos, msg) -> hPutStrLn stderr $ "warning: " ++ fmtLoc relPath pos ++ ": " ++ msg)
            (sourceWarnings resolved)
      stripped <- cachedPreReduce ctx (T.pack relPath) resolved
      modifyIORef (rcCache ctx) (MapL.insert relPath stripped)  -- (lazily: a module computing an import reads the cache while it is reduced)
      modifyIORef (rcInProgress ctx) (Set.delete relPath)
      pure stripped

-- | preReduceModule, through the module cache (Core.ModuleCache): a module
-- reduced in an earlier compilation is not reduced again, and what its
-- reduction noted (--explain's events, calls that failed or ran out of
-- budget) and spent is replayed, as though it had been. (Not with
-- --no-cache, MILANG_NO_MODULE_CACHE=1, or MILANG_DEBUG_CONST_EVAL, which
-- prints what reducing it does.)
cachedPreReduce :: ResCtx -> T.Text -> Expr -> IO Expr
cachedPreReduce ctx from resolved = do
  off <- maybe False (`notElem` ["", "0"]) <$> lookupEnv "MILANG_NO_MODULE_CACHE"
  debugging <- maybe False (`notElem` ["", "0"]) <$> lookupEnv "MILANG_DEBUG_CONST_EVAL"
  if rcNoCache ctx || off || debugging then pure (preReduceModule from resolved) else do
    dbg <- maybe False (`notElem` ["", "0"]) <$> lookupEnv "MILANG_DEBUG_MODULE_CACHE"
    let timed what act = if not dbg then act else do
          t0 <- getCPUTime
          r <- act
          t1 <- getCPUTime
          hPutStrLn stderr ("module cache: " ++ what ++ " " ++ T.unpack from ++ ": "
                            ++ showFFloat (Just 2) (fromIntegral (t1 - t0) / 1e12 :: Double) " s")
          pure r
    -- (no key where there is no executable or cache to go by, as in a
    -- page: not looked up, nor kept)
    mkey <- timed "key" (try (moduleKey from resolved))
    hit <- case mkey of
      Right key -> timed "lookup" (moduleCacheLookup key)
      Left (_ :: SomeException) -> pure Nothing
    e <- case hit of
      Just (rl, e) -> do
        when dbg $ hPutStrLn stderr ("module cache: hit " ++ T.unpack from ++ ": replays "
          ++ show (length (rlExplain rl)) ++ " explain events, " ++ show (length (rlFailures rl))
          ++ " failed calls, " ++ show (rlSpentTotal rl) ++ " bytes of compile-time work")
        replayReduceLog rl >> pure e
      Nothing -> do
        -- (all of it reduced while its log is taken: its table, to write,
        -- is all of it)
        ((e, table), rl) <- timed "reduce" $ captureReduceLog $ do
          let e = preReduceModule from resolved
          table <- moduleTable e
          pure (e, table)
        -- (one too large, walked, is not kept: see moduleTable)
        case mkey of
          Right key -> mapM_ (timed "store" . moduleCacheStore key rl) table
          Left _ -> pure ()
        pure e
    -- (a module importing it is hashed with its key: see Core.ModuleCache)
    either (const (pure ())) (`registerModule` e) mkey
    pure e

-- | A module's key in the module cache: the compiler, the target, the
-- settings the reducer reads, and the module as it is given to it (its
-- imports in it, reduced)
moduleKey :: T.Text -> Expr -> IO String
moduleKey from resolved = do
  self <- getExecutablePath
  selfId <- (do t <- getModificationTime self
                sz <- withFile self ReadMode hFileSize
                pure (show t ++ " " ++ show sz)) `catch` (\(_ :: IOException) -> pure "?")
  knobs <- mapM lookupEnv ["MILANG_INLINE", "MILANG_COMPILE_EFFORT", "MILANG_NO_CONST_EVAL"]
  policy <- readIORef ffiPolicyRef
  let policyName = case policy of FfiAllowed -> "ffi"; FfiLocalOnly -> "local-ffi"; FfiNone -> "no-ffi"
      header = intercalate "\0" ([version, self, selfId, show currentTarget, policyName, T.unpack from] ++ map show knobs)
  moduleCacheKey header resolved

-- | A module's code reduced with its own prelude, the prelude's bindings
-- then left out (as loadModuleSource and URL imports load a module).
preReduceModule :: T.Text -> Expr -> Expr
preReduceModule from resolved =
    -- Pre-reduce module with its own prelude, then strip
    -- prelude bindings. This gives modules automatic access
    -- to prelude functions without leaking them into exports.
    -- Keep prelude bindings that are still referenced by module
    -- bodies (residual references), otherwise they'd resolve
    -- to the importer's scope and could be shadowed.
    let moduleNames = case resolved of
          Namespace bs -> Set.fromList [bindName b | b <- bs]
          _ -> Set.empty
        withPrelude = injectPrelude True resolved
        (reduced, _) = reduce targetEnv withPrelude
        stripped = case reduced of
          Namespace bs ->
            let modBs = [b | b <- bs, bindName b `Set.member` moduleNames]
                modFVs = Set.unions [exprFreeVars (bindBody b) | b <- modBs]
                allNames = Set.fromList [bindName b | b <- bs]
                neededPrelude = Set.intersection modFVs
                  (Set.difference allNames moduleNames)
                -- References to prelude aliases of runtime
                -- builtins are replaced by the builtin itself
                -- rather than exported as module fields.
                builtinAliases = [ (bindName b, bindBody b) | b <- bs
                                 , bindName b `Set.member` neededPrelude
                                 , isBuiltinNode (bindBody b) ]
                aliasNames = Set.fromList (map fst builtinAliases)
                inlineAliases e = foldr (\(n, v) acc -> substExpr n v acc) e builtinAliases
                modBs' = [b { bindBody = inlineAliases (bindBody b) } | b <- modBs]
                preBs = [b | b <- bs
                        , bindName b `Set.member` neededPrelude
                        , not (bindName b `Set.member` aliasNames)]
                isBuiltinNode (Builtin _) = True
                isBuiltinNode _ = False
                -- (not a module of a circular import, which names the
                -- other by a __mod_ name its importer binds)
                closed = not (any ("__mod_" `T.isPrefixOf`) (Set.toList modFVs))
            in (if closed then markReduced from else id) (Namespace (preBs ++ modBs'))
          _ -> reduced
    in stripped

-- | Import options that are passed to the C compiler.
buildOptionNames :: [T.Text]
buildOptionNames = ["flags", "cc_flags", "src", "include", "page", "js"]

-- | Record a fatal import error, reported once resolution finishes.
recordImportError :: ResCtx -> String -> IO ()
recordImportError ctx msg = modifyIORef (rcErrors ctx) (msg :)

-- | Resolve a URL import with Merkle hash computation.
-- coveredByParent is True when the import appears inside a remote module, so
-- the parent's pin already covers it and it needs no sha256 of its own.
resolveURLImport :: ResCtx -> Bool -> String -> Maybe String -> Bool -> IO Expr
resolveURLImport ctx coveredByParent url expectedHash _standardImport = do
  -- Count this URL towards the Merkle hash of the remote module currently
  -- being resolved (if any). Recording what is actually fetched, rather than
  -- re-scanning the source, keeps the hash in step with the import resolver.
  modifyIORef (rcChildren ctx) (\frames -> case frames of
    (f:fs) -> (url : f) : fs
    []     -> [])
  -- Check Merkle cache first (skip when --no-cache)
  merkleMap <- readIORef (rcMerkle ctx)
  found <- case if rcNoCache ctx then Nothing else Map.lookup url merkleMap of
    Just merkleHash -> do
      cached <- Map.lookup url <$> readIORef (rcCache ctx)
      case cached of
        Just expr -> pure $ Right (expr, merkleHash)
        Nothing   -> pure $ Left $ Error (T.pack $ "internal error: Merkle cached but not import cached: " ++ url)
    Nothing -> fetchAndResolve
  case found of
    Left e -> pure e
    Right (expr, merkleHash) -> do
      verifyPin merkleHash
      pure expr
  where
    fetchAndResolve = do
      result <- fetchRemote (rcNoCache ctx) url
      case result of
        Left err -> pure $ Left $ Error (T.pack err)
        Right localPath -> do
          noteRead localPath
          src <- TIO.readFile localPath
          -- Resolve recursively, collecting the URLs this module fetches
          modifyIORef (rcChildren ctx) ([] :)
          parsed <- parseAndResolve ctx { rcFile = url } (urlDirName url) localPath src
          case parsed of
            Left err -> do
              modifyIORef (rcChildren ctx) (drop 1)
              pure $ Left $ Error (T.pack err)
            Right resolved0 -> do
              -- (prepared as a local module is: reduced with its prelude)
              resolved <- cachedPreReduce ctx (T.pack url) resolved0
              frames <- readIORef (rcChildren ctx)
              let (subURLs, rest) = case frames of
                    (f:fs) -> (f, fs)
                    []     -> ([], [])
              writeIORef (rcChildren ctx) rest
              -- Compute Merkle hash
              contentHash <- hashFile localPath
              merkleMap' <- readIORef (rcMerkle ctx)
              let subHashes = sort [ h | u <- subURLs
                                       , Just h <- [Map.lookup u merkleMap'] ]
                  merkleInput = contentHash ++ concat subHashes
                  merkleHash = hashBytes (BS8.pack merkleInput)
              modifyIORef (rcMerkle ctx) (Map.insert url merkleHash)
              modifyIORef (rcCache ctx) (MapL.insert url resolved)
              pure $ Right (resolved, merkleHash)
    -- Verify against the expected hash; a URL imported from a local file
    -- must carry one.
    verifyPin merkleHash = case expectedHash of
      Just expected
        | expected == merkleHash -> pure ()
        | otherwise -> modifyIORef (rcHashErrs ctx) ((url, expected, merkleHash) :)
      Nothing
        | coveredByParent || rcAllowUnpinned ctx -> pure ()
        | otherwise -> recordImportError ctx $
            "URL import \"" ++ url ++ "\" has no sha256 pin\n"
            ++ "  run `milang pin` on the importing file, or add:\n"
            ++ "  sha256 = \"" ++ merkleHash ++ "\""

-- | Resolve a package import (git+URL//path@tag, github:owner/repo/path@tag):
-- the repository is fetched whole and checked against the pin, which every
-- package import needs (its repository's hash covers only that repository's
-- own files, so a package's own package imports carry pins of their own).
-- The package's module is then loaded as a local file of the repository.
resolveGitImport :: ResCtx -> String -> Maybe String -> IO Expr
resolveGitImport ctx spec expectedHash = case parseGitSpec spec of
  Left err -> failed err
  Right gs -> do
    known <- Map.lookup spec <$> readIORef (rcMerkle ctx)
    fetched <- fetchPackage (rcNoCache ctx && known == Nothing) (maybe expectedHash Just known) gs
    case fetched of
      Left err -> failed err
      Right (root, h) -> do
        modifyIORef (rcMerkle ctx) (Map.insert spec h)
        case expectedHash of
          Just expected | expected /= h -> modifyIORef (rcHashErrs ctx) ((spec, expected, h) :)
          Nothing | not (rcAllowUnpinned ctx) -> recordImportError ctx $
            "package import \"" ++ spec ++ "\" has no sha256 pin\n"
            ++ "  run `milang pin` on the importing file, or add:\n"
            ++ "  sha256 = \"" ++ h ++ "\""
          _ -> pure ()
        entry <- packageEntry gs root
        case entry of
          Left err -> failed err
          Right f -> resolveLocalImport ctx (takeDirectory f) (takeFileName f) Nothing False Nothing
  where
    -- (left in the program, the error is reported where the import is; milang
    -- pin, which stops before that, reports it now)
    failed err = do
      when (rcAllowUnpinned ctx) $ recordImportError ctx (spec ++ ": " ++ err)
      pure (Error (T.pack err))

-- | Extract sha256 from import options
extractSha256 :: [Binding] -> Maybe String
extractSha256 bs = case [T.unpack v | Binding { bindName = "sha256", bindBody = StringLit v } <- bs] of
  (h:_) -> Just h
  []    -> Nothing

-- | Extract standard_import option from import options (nonzero Int = True)
extractStandardImport :: [Binding] -> Bool
extractStandardImport bs = case [x | Binding { bindName = "standard_import", bindBody = IntLit x } <- bs] of
  (n:_) -> n /= 0
  []    -> False

-- | Extract filter list from import options
extractFilter :: [Binding] -> Maybe [T.Text]
extractFilter bs = case [es | Binding { bindName = "filter", bindBody = ListLit es } <- bs] of
  (es:_) -> Just [v | StringLit v <- es]
  []     -> Nothing

-- | Extract cc_flags option from import options (flags passed only to gcc, not preprocessor)
extractCCFlags :: [Binding] -> [String]
extractCCFlags bs = concatMap (words . T.unpack . textVal) [ v | Binding { bindName = "cc_flags", bindBody = v } <- bs, isTextVal v ]
  where
    isTextVal (StringLit _) = True
    isTextVal _ = False
    textVal (StringLit t) = t
    textVal _ = ""
-- | Extract annotate function from import options
extractAnnotate :: [Binding] -> Maybe Expr
extractAnnotate bs = case [bindBody b | b <- bs, bindName b == "annotate"] of
  (f:_) -> Just f
  []    -> Nothing

resolveBinding :: ResCtx -> String -> Binding -> IO Binding
resolveBinding ctx dir b = do
  body' <- resolveExpr ctx dir (bindBody b)
  pure b { bindBody = body' }

resolveAlt :: ResCtx -> String -> Alt -> IO Alt
resolveAlt ctx dir (Alt p g body) = do
  body' <- resolveExpr ctx dir body
  g' <- case g of
    Just ge -> Just <$> resolveExpr ctx dir ge
    Nothing -> pure Nothing
  pure $ Alt p g' body'

-- | Parse a C header file, returning a Namespace of CFunction bindings
loadCHeader :: String -> FilePath -> String -> Bool -> Maybe [T.Text] -> IO (Either String Expr)
loadCHeader = loadCHeaderWith False []

-- | loadCHeader; with ownOnly, only what the header itself declares (see
-- parseCHeaderWith), the preprocessor given extra arguments
loadCHeaderWith :: Bool -> [String] -> String -> FilePath -> String -> Bool -> Maybe [T.Text] -> IO (Either String Expr)
loadCHeaderWith ownOnly extra cc path hdrName standardImport funFilter = do
  result <- if standardImport
              then parseCHeaderInclude cc hdrName
              else parseCHeaderWith ownOnly extra cc path
  case result of
    Left err -> pure $ Left err
    Right (sigs, enums) -> do
      let hdr = T.pack hdrName
          filteredSigs = case funFilter of
            Nothing    -> sigs
            Just names -> let nameSet = Set.fromList names
                          in filter (\(CFunSig n _ _) -> Set.member n nameSet) sigs
          filteredEnums = case funFilter of
            Nothing    -> enums
            Just names -> let nameSet = Set.fromList names
                          in filter (\(CEnumConst n _) -> Set.member n nameSet) enums
          funBindings = concatMap (sigToBinding hdr) filteredSigs
          enumBindings = map enumToBinding filteredEnums
      pure $ Right (Namespace (funBindings ++ enumBindings))
  where
    sigToBinding hdr (CFunSig n r p) =
      let valBind = Binding { bindDomain = Value
                            , bindName   = n
                            , bindParams = []
                            , bindBody   = CFunction hdr n r p standardImport
                            , bindPos    = Nothing
                            }
          typeBind = Binding { bindDomain = Type
                             , bindName   = n
                             , bindParams = []
                             , bindBody   = ctypeToTypeExpr r p
                             , bindPos    = Nothing
                             }
      in [valBind, typeBind]
    enumToBinding (CEnumConst n v) =
      Binding { bindDomain = Value
              , bindName   = n
              , bindParams = []
              , bindBody   = IntLit (fromIntegral v)
              , bindPos    = Nothing
              }

-- | Convert a CFunction's return type and parameter types to a type annotation expression.
-- E.g., CInt 32 → App (Name "Int'") (IntLit 32), and builds a chain: param1 : param2 : ... : ret
ctypeToTypeExpr :: CType -> [CType] -> Expr
ctypeToTypeExpr ret params =
  let paramExprs = map ctypeToExpr (filter (not . isOut) params)
      retExpr = ctypeToExpr ret
  in foldr (\p r -> BinOp ":" p r) retExpr paramExprs
  where
    isOut (COut _) = True
    isOut (CLenOut _) = True
    isOut _        = False
    ctypeToExpr :: CType -> Expr
    ctypeToExpr (CInt 64)   = Name "Int"
    ctypeToExpr (CInt w)    = App (Name "Int'") (IntLit (fromIntegral w))
    ctypeToExpr (CUInt 64)  = Name "UInt"
    ctypeToExpr (CUInt 8)   = Name "Byte"
    ctypeToExpr (CUInt w)   = App (Name "UInt'") (IntLit (fromIntegral w))
    ctypeToExpr CLong       = Name "Int"
    ctypeToExpr CULong      = Name "UInt"
    ctypeToExpr CFloat      = Name "Float"
    ctypeToExpr CFloat32    = App (Name "Float'") (IntLit 32)
    ctypeToExpr CString     = Name "Str"
    ctypeToExpr CVoid       = Name "Int"  -- void returns 0
    ctypeToExpr (CPtr _)    = Name "ptr"  -- opaque pointer (type variable)
    ctypeToExpr (COut ct)   = ctypeToExpr ct
    ctypeToExpr (CStruct name _) = Name name
    ctypeToExpr (CStructPtr name _) = Name name
    ctypeToExpr (CCallback _ _)  = Name "fn"  -- callback (type variable)
    ctypeToExpr (CBytes _ _) = Name "Str"
    ctypeToExpr (CLenOut _)  = Name "Int"
    ctypeToExpr CStrNonNull  = Name "Str"

-- | Auto-detect link flags for a C header
autoLinkInfo :: FilePath -> IO LinkInfo
autoLinkInfo hdrPath = do
  let sysFlags = systemHeaderFlags hdrPath
      hdrDir = takeDirectory hdrPath
      includeDir = if null hdrDir || hdrDir == "." then [] else [normalise hdrDir]
      baseName = takeBaseName hdrPath
      cFile = normalise (takeDirectory hdrPath </> baseName ++ ".c")
      -- (for the web, as the .c: name.page.js for the page's side, name.js
      -- a JS library)
      pageFile = normalise (takeDirectory hdrPath </> baseName ++ ".page.js")
      jsFile = normalise (takeDirectory hdrPath </> baseName ++ ".js")
  hasCFile <- doesFileExist cFile
  hasPage <- doesFileExist pageFile
  hasJs <- doesFileExist jsFile
  pure $ LinkInfo sysFlags (if hasCFile then [cFile] else []) includeDir []
    (if hasPage then [[pageFile]] else []) (if hasJs then [jsFile] else [])

-- | Built-in map of system headers to link flags
systemHeaderFlags :: FilePath -> [String]
systemHeaderFlags path = case takeBaseName path of
  "math"    -> ["-lm"]
  "pthread" -> ["-lpthread"]
  "dl"      -> ["-ldl"]
  "rt"      -> ["-lrt"]
  _         -> []

-- | Extract import options from import' opts record
extractImportOpts :: FilePath -> [Binding] -> IO LinkInfo
extractImportOpts dir bs = do
  let srcs = [ normalise (dir </> T.unpack (textVal v)) | Binding { bindName = "src", bindBody = v } <- bs, isTextVal v ]
      flags = concatMap (words . T.unpack . textVal) [ v | Binding { bindName = "flags", bindBody = v } <- bs, isTextVal v ]
      incls = [ normalise (dir </> T.unpack (textVal v)) | Binding { bindName = "include", bindBody = v } <- bs, isTextVal v ]
      ccFlags = extractCCFlags bs
      -- (page = "x.js" or ["a.js", "b.js"]; js likewise)
      files n = [ normalise (dir </> T.unpack t)
                | Binding { bindName = n', bindBody = v } <- bs, n' == n
                , t <- case v of { StringLit t' -> [t']; ListLit es -> [t' | StringLit t' <- es]; _ -> [] } ]
  pure $ LinkInfo flags srcs incls ccFlags (filter (not . null) [files "page"]) (files "js")
  where
    isTextVal (StringLit _) = True
    isTextVal _ = False
    textVal (StringLit t) = t
    textVal _ = ""

-- | Set of prelude names to hide in script mode output
preludeNames :: Set.Set T.Text
preludeNames = Set.fromList names
  where
    names = concatMap expandName preludeBindings
    expandName b = bindName b : case bindBody b of
      Namespace ctors -> map bindName ctors
      _ -> []

-- | Top-level bindings the optimizer adds (merged mutual-recursion loops,
-- named _S0_...): not part of a script's results
optimizerNames :: Expr -> Set.Set T.Text
optimizerNames (Namespace bs) = Set.fromList [bindName b | b <- bs, "_S0_" `T.isPrefixOf` bindName b]
optimizerNames _ = Set.empty

-- | Names to leave out of script-mode output: the prelude's bindings, the
-- shadow-protected copies the reducer makes of them (_S<hash>_name), and the
-- injected `build` record.
-- Names the program itself defines at top level are always shown.
scriptHidden :: FilePath -> Expr -> IO (Set.Set T.Text)
scriptHidden file expr = do
  parsed <- loadAndParse file
  pure (scriptHiddenFrom parsed expr)

-- | scriptHidden, given the file as parsed
scriptHiddenFrom :: Expr -> Expr -> Set.Set T.Text
scriptHiddenFrom parsed expr =
  let userBs = case parsed of { Namespace bs -> bs; _ -> [] }
      -- `{a; b} = import "..."` binds a hidden _destruct_N record plus the
      -- names it picks out; those are library functions, not results.
      importTmps = Set.fromList [ bindName b | b <- userBs
                                , "_destruct_" `T.isPrefixOf` bindName b, isImport (bindBody b) ]
      imported = Set.fromList [ bindName b | b <- userBs
                              , FieldAccess (Name t) _ <- [bindBody b], Set.member t importTmps ]
      userNames = Set.fromList (map bindName userBs) `Set.difference` (imported <> importTmps)
  in Set.unions [preludeNames, runtimeBuiltinNames, internal, importTmps, imported]
          `Set.difference` userNames
  where
    isImport (Import _) = True
    isImport (App (Name "import'") _) = True
    isImport (App (App (Name "import'") _) _) = True
    isImport _ = False
    internal = case expr of
      Namespace bs -> Set.fromList [ bindName b | b <- bs, isInternal b ]
      _ -> Set.empty
    isInternal b = isShadowCopy (bindName b)
                || (bindName b == "build" && bindBody b == bindBody buildBinding)
                || (bindName b == "milang" && bindPos b == Nothing)  -- (the compiler's: a program's own has a position)
    isShadowCopy n = case T.stripPrefix "_S" n of
      Just rest -> let (ds, after) = T.span isDigit rest
                   in not (T.null ds) && "_" `T.isPrefixOf` after
      Nothing -> False

-- | raw-reduce: reduce without prelude (kept for internal use)
cmdRawReduce :: String -> IO ()
cmdRawReduce file = do
  ast <- loadAndParse file
  let (reduced, _) = reduce emptyEnv ast
  putStrLn (prettyExpr 0 reduced)

-- | pin: find unpinned URL imports, fetch them, compute Merkle hashes, rewrite source
cmdPin :: String -> Bool -> PinOpts -> IO ()
cmdPin cc noCache opts = do
  let file = pinFile opts
  ast <- loadAndParse file
  -- Find URL imports that are unpinned
  let urlImports = findURLImports ast
  if null urlImports
    then putStrLn "No URL imports found."
    else do
      -- Resolve all imports to compute Merkle hashes
      result <- resolveAndPin cc noCache True Nothing file (injectPrelude True ast)
      case result of
        Left err -> do
          hPutStrLn stderr err
          exitFailure
        Right (_, _, merkleMap) -> do
          -- Rewrite the source file, adding sha256 hashes
          src <- TIO.readFile file
          let unpinned = nub [ url | (url, Nothing) <- urlImports ]
              updates  = [ (url, hash) | url <- unpinned, Just hash <- [Map.lookup url merkleMap] ]
              failed   = [ url | url <- unpinned, not (Map.member url merkleMap) ]
              step (s, ok, bad) (url, hash) =
                let s' = pinImport s url hash
                in if s' == s then (s, ok, url : bad) else (s', (url, hash) : ok, bad)
              (src', done, stuck) = foldl step (src, [], []) updates
          when (src' /= src) $ TIO.writeFile file src'
          mapM_ (\(url, hash) -> putStrLn $ "Pinned: " ++ url ++ " sha256=\"" ++ hash ++ "\"") (reverse done)
          mapM_ (\url -> hPutStrLn stderr $ "Could not pin " ++ url ++ ": it failed to fetch or parse") failed
          mapM_ (\url -> hPutStrLn stderr $ "Could not rewrite the import of " ++ url
                    ++ "; add sha256 to its options by hand") (reverse stuck)
          when (null unpinned) $ putStrLn "All URL imports are already pinned."
          unless (null failed && null stuck) exitFailure

-- | Find URL imports in a parsed AST, returning (url, Maybe existing_hash)
findURLImports :: Expr -> [(String, Maybe String)]
findURLImports = go
  where
    go (App (App (Name "import'") (StringLit path)) (Record _ opts)) =
      let p = T.unpack path
      in if isURL p || isGitSpec p then [(p, extractSha256 opts)] else concatMap (go . bindBody) opts
    go (Import path) =
      let p = T.unpack path
      in if isURL p || isGitSpec p then [(p, Nothing)] else []
    go (Namespace bs)     = concatMap (go . bindBody) bs
    go (App f x)          = go f ++ go x
    go (BinOp _ l r)      = go l ++ go r
    go (Lam _ b)          = go b
    go (Record _ bs)      = concatMap (go . bindBody) bs
    go (FieldAccess e _)  = go e
    go (Case s as)        = go s ++ concatMap (\a -> maybe [] go (altGuard a) ++ go (altBody a)) as
    go (With e bs)        = go e ++ concatMap (go . bindBody) bs
    go (Thunk b)          = go b
    go (ListLit es)       = concatMap go es
    go (Quote b)          = go b
    go (Splice b)         = go b
    go _                  = []

-- | Unified reduce command: handles dump, reduce, raw-reduce, and JSON IR
cmdReduce :: String -> Bool -> ReduceOpts -> IO ()
cmdReduce cc noCache opts = do
  let file = reduceFile opts
  ast <- loadAndParse file
  result <- if reduceNoReduce opts
    then do
      -- Parse only (dump mode) — still resolve imports unless --no-prelude
      if reduceNoPrelude opts
        then pure ast
        else do
          (resolved, _) <- resolveImports cc noCache file ast
          pure resolved
    else if reduceNoPrelude opts
      then do
        -- Reduce without prelude (raw-reduce mode)
        let (reduced, _) = reduce emptyEnv ast
        pure reduced
      else do
        -- Full reduce with prelude and imports
        (reduced, _) <- loadAndReduce cc noCache file
        pure reduced
  -- (--own: the bindings the file itself makes, in its order)
  let ownNames = case ast of
        Namespace bs -> [ bindName b | b <- bs ]
        _ -> []
      result' = case result of
        Namespace bs | reduceOwn opts ->
          Namespace [ b | n <- ownNames, b <- take 1 [ b' | b' <- bs, bindName b' == n ] ]
        _ -> result
      output = if reduceJSON opts
        then BSL.unpack (encodePretty (exprToJSON result'))
        else prettyExpr 0 result'
  case reduceOut opts of
    Nothing -> putStrLn output
    Just f  -> writeFile f (output ++ "\n")

-- | compile: emit C
-- | Compiler arguments for a program's C dependencies.
linkArgs :: LinkInfo -> [String]
linkArgs li = nub (map ("-I" ++) (linkIncludes li)) ++ nub (linkSources li)
              ++ nub (linkCCFlags li) ++ nub ("-lm" : "-pthread" : linkFlags li)

-- | run --interpret: evaluate the reduced program directly
cmdRun :: String -> Bool -> RunOpts -> IO ()
cmdRun cc noCache opts = do
  let file = runFile opts
  (reduced, li) <- loadAndReduce cc noCache file
  hidden0 <- scriptHidden file reduced
  let stripped = optimize (stripDeepModules 3 (pruneModules reduced))
      hidden = hidden0 <> optimizerNames stripped
  -- (headers are found relative to the program, as when compiling it)
  ffi <- ffiHooks cc (("-I" ++ takeDirectory file) : linkArgs li) stripped
  hFlush stdout
  ec <- runInterpreted ffi hidden (file : runArgs opts) stripped
  exitWith ec

-- | Run a compiled program with the terminal's stdin/stdout/stderr, so it can
-- read input and its output streams in order.  A death by signal is reported
-- (the shell would normally do this) and mapped to the usual 128+N status.
-- The program sees name (the source file) as its argv[0], as when it is
-- interpreted, not the path of the (cached) binary.
runProgram :: FilePath -> FilePath -> [String] -> IO ExitCode
runProgram name exe args = do
  hFlush stdout
  env0 <- getEnvironment
  let env' = ("MILANG_ARGV0", name) : filter ((/= "MILANG_ARGV0") . fst) env0
  (_, _, _, ph) <- createProcess (proc exe args) { delegate_ctlc = True, env = Just env' }
  ec <- waitForProcess ph
  case ec of
    ExitFailure n | n < 0 -> do
      let sig = negate n
      hPutStrLn stderr $ "error: program terminated by signal " ++ show sig ++ signalHint sig
      pure (ExitFailure (128 + sig))
    _ -> pure ec
  where
    signalHint 11 = " (segmentation fault)"
    signalHint 8  = " (arithmetic exception)"
    signalHint 6  = " (aborted)"
    signalHint 9  = " (killed)"
    signalHint 2  = " (interrupted)"
    signalHint _  = ""


-- ── The C compiled in parts ─────────────────────────────────────
-- A large program's C is compiled as several files at once (each its share
-- of the program's functions: see renderSplit), as many at a time as there
-- are processors, then linked. Not with GCC, which compiles one file in
-- parallel itself (-flto=auto, see ccOptFlags). MILANG_C_SPLIT=0 keeps one
-- file; =1 splits every program, for GCC too, in as many parts as it can.

-- | The program's C in parts to compile at once, if it is to be split
cSplit :: [String] -> CParts -> IO (Maybe ([(FilePath, T.Text)], [T.Text], T.Text))
cSplit optFlags parts = do
  force <- lookupEnv "MILANG_C_SPLIT"
  n <- sysCpuCount
  let wanted = case force of
        Just "0" -> False
        Just "1" -> True
        _ -> "-flto=auto" `notElem` optFlags
      -- (forced: in as many parts as can be, to test it)
      minSize = if force == Just "1" then 1 else splitMinSize
      r@(_, files, _) = renderSplit n minSize parts
  -- (not a program including C headers: one may define functions, a
  -- single-header library's under its -D, which every file would define)
  pure (if wanted && length files >= 2 && null (cpIncludes parts) then Just r else Nothing)

-- | The flags to compile parts with: not GCC's -flto=auto (the parts are
-- compiled at once already: see cSplit)
splitFlags :: [String] -> [String]
splitFlags = filter (/= "-flto=auto")

-- | Characters of C a part has at least (each part also compiles the
-- runtime's functions it uses: a part much smaller is mostly that)
splitMinSize :: Int
splitMinSize = 60000

-- | Compile a program's C in parts in dir (each with cflags), then link
-- the objects (link: its arguments, given the objects). The C compiler's
-- exit and errors. (The compilers run as processes, as many at a time as
-- there are processors, each writing its errors to a file of its own:
-- waiting on one blocks this program, not them.)
compileSplit :: String -> [String] -> ([FilePath] -> [String]) -> FilePath
             -> ([(FilePath, T.Text)], [T.Text], T.Text) -> IO (ExitCode, String)
compileSplit cc cflags link dir (hdrs, files, mainF) = do
  mapM_ (\(h, t) -> TIO.writeFile (dir </> h) t) hdrs
  let srcs = [ dir </> ("part" ++ show i ++ ".c") | i <- [0 .. length files - 1] ] ++ [dir </> "main.c"]
  mapM_ (uncurry TIO.writeFile) (zip srcs (files ++ [mainF]))
  n <- sysCpuCount
  let start f = do
        let errF = f ++ ".err"
        errH <- openFile errF WriteMode
        (_, _, _, ph) <- createProcess (proc cc (cflags ++ ["-c", f, "-o", f ++ ".o"]))
                           { std_in = NoStream, std_out = UseHandle errH, std_err = UseHandle errH }
        pure (ph, errF)
      -- (started: the processes running, oldest first)
      run [] started = mapM finish started
      run (f : rest) started
        | length started >= n = case started of
            p : ps -> do r <- finish p; (r :) <$> run (f : rest) ps
            [] -> pure []
        | otherwise = do p <- start f; run rest (started ++ [p])
      finish (ph, errF) = do
        c <- waitForProcess ph
        e <- readFile' errF
        pure (c, e)
  rs <- run srcs []
  case [ r | r@(ExitFailure _, _) <- rs ] of
    r : _ -> pure r
    [] -> do
      (c, _, e) <- readProcessWithExitCode cc (link [ f ++ ".o" | f <- srcs ]) ""
      pure (c, e)

-- | Emit C using native function codegen
cmdCompileNative :: String -> Bool -> CompileOpts -> IO ()
cmdCompileNative cc noCache opts = do
  optFlags <- ccOptFlags cc
  let file = compFile opts
  cwd <- getCurrentDirectory
  (reduced, li) <- loadAndReduce cc noCache file
  hidden0 <- scriptHidden file reduced
  let stripped = optimize (stripDeepModules 3 (pruneModules reduced))
      hidden = hidden0 <> optimizerNames stripped
      extraFlags = nub ("-lm" : "-pthread" : linkFlags li)
      extraSrcs  = nub (linkSources li)
      extraIncls = nub (map ("-I" ++) (linkIncludes li))
      extraCCFlags = nub (linkCCFlags li)
  case compOut opts of
    Just "-" -> nativeCodegen stdout hidden stripped
    Just f | not (isCOutput f) -> do
      let cFile = dropExtension file ++ "_native.c"
          gccArgs = optFlags ++ ["-o", f, cFile, "-I" ++ cwd] ++ extraIncls ++ extraSrcs ++ extraCCFlags ++ extraFlags
      parts <- nativeCodegenParts hidden stripped
      split <- cSplit optFlags parts
      (gccExit, gccErr) <- case split of
        Just sp -> withSystemTempDirectory "milang-c" $ \dir ->
          compileSplit cc (splitFlags optFlags ++ ["-I" ++ cwd, "-I" ++ takeDirectory file] ++ extraIncls ++ extraCCFlags)
            (\objs -> splitFlags optFlags ++ ["-o", f] ++ objs ++ extraSrcs ++ extraCCFlags ++ extraFlags) dir sp
        Nothing -> do
          withFile cFile WriteMode $ \h -> do
            hPutStrLn h $ "// Compile: " ++ unwords ([cc] ++ optFlags ++ ["-o", f, cFile, "-I" ++ cwd] ++ extraIncls ++ extraSrcs ++ extraCCFlags ++ extraFlags)
            hPutStrLn h ""
            TIO.hPutStr h (renderSingle parts)
          (c, _, e) <- readProcessWithExitCode cc gccArgs ""
          when (c == ExitSuccess) $ removeFile cFile
          pure (c, e)
      case gccExit of
        ExitSuccess -> pure ()
        ExitFailure code -> do
          hPutStrLn stderr $ "error: C compilation failed (" ++ cc ++ " exit " ++ show code ++ ")"
          unless (null gccErr) $ hPutStrLn stderr gccErr
          exitFailure
    outSpec -> do
      let f = case outSpec of
                Just name -> name
                Nothing   -> dropExtension file ++ ".c"
          compileCmd = unwords ([cc] ++ optFlags ++ ["-o", dropExtension f, f, "-I" ++ cwd] ++ extraIncls ++ extraSrcs ++ extraCCFlags ++ extraFlags)
      withFile f WriteMode $ \h -> do
        hPutStrLn h $ "// Compile: " ++ compileCmd
        hPutStrLn h ""
        nativeCodegen h hidden stripped
  where
    isCOutput f = takeExtension f == ".c"

-- | Compile to C using native codegen, invoke gcc, execute
cmdRunNative :: String -> Bool -> RunOpts -> IO ()
cmdRunNative cc noCache opts = do
  optFlags <- ccOptFlags cc
  let file = runFile opts
  cwd <- getCurrentDirectory
  noBinCache0 <- maybe False (`notElem` ["", "0"]) <$> lookupEnv "MILANG_NO_BIN_CACHE"
  let useSourceCache = not (noCache || noBinCache0 || runKeepC opts)
  srcKey <- sourceCacheKey cc optFlags file
  when useSourceCache $ do
    hit <- sourceCacheLookup srcKey
    case hit of
      Just exe -> runProgram file exe (runArgs opts) >>= exitWith
      Nothing -> pure ()
  (reduced, li) <- loadAndReduce cc noCache file
  hidden0 <- scriptHidden file reduced
  let stripped = optimize (stripDeepModules 3 (pruneModules reduced))
      hidden = hidden0 <> optimizerNames stripped
      cFile = dropExtension file ++ "_native.c"
      binBase = takeDirectory file </> (takeBaseName file ++ "_native")
      extraFlags = nub ("-lm" : "-pthread" : linkFlags li)
      extraSrcs  = nub (linkSources li)
      extraIncls = nub (map ("-I" ++) (linkIncludes li))
      extraCCFlags = nub (linkCCFlags li)
      gccArgs = optFlags ++ ["-o", binBase, cFile, "-I" ++ cwd] ++ extraIncls ++ extraSrcs ++ extraCCFlags ++ extraFlags
      isWin = any (`isPrefixOf` os) ["mingw", "cygwin", "windows"]
      exeExt = if isWin then ".exe" else ""
      candidates = if exeExt /= "" then [binBase ++ exeExt, binBase] else [binBase]
      findExisting [] = return (head candidates)
      findExisting (p:ps) = do
        e <- doesFileExist p
        if e then return p else findExisting ps
  parts <- nativeCodegenParts hidden stripped
  TIO.writeFile cFile (renderSingle parts)
  split <- cSplit optFlags parts
  -- (the binary out, from the C: one file, or in parts)
  let buildTo out = case split of
        Just sp -> withSystemTempDirectory "milang-c" $ \dir ->
          compileSplit cc (splitFlags optFlags ++ ["-I" ++ cwd, "-I" ++ takeDirectory file] ++ extraIncls ++ extraCCFlags)
            (\objs -> splitFlags optFlags ++ ["-o", out] ++ objs ++ extraSrcs ++ extraCCFlags ++ extraFlags) dir sp
        Nothing -> do
          (c, _, e) <- readProcessWithExitCode cc (optFlags ++ ["-o", out, cFile, "-I" ++ cwd] ++ extraIncls ++ extraSrcs ++ extraCCFlags ++ extraFlags) ""
          pure (c, e)
  let compileFailed code gccErr = do
        hPutStrLn stderr $ "error: C compilation failed (" ++ cc ++ " exit " ++ show code ++ ")"
        unless (null gccErr) $ hPutStrLn stderr gccErr
        existsC <- doesFileExist cFile
        when existsC $ removeFile cFile
        exitFailure
      dropC = unless (runKeepC opts) $ do
        existsC2 <- doesFileExist cFile
        when existsC2 $ removeFile cFile
  noBinCache <- maybe False (`notElem` ["", "0"]) <$> lookupEnv "MILANG_NO_BIN_CACHE"
  if noCache || noBinCache
    then do
      (gccExit, gccErr) <- buildTo binBase
      case gccExit of
        ExitSuccess -> pure ()
        ExitFailure code -> compileFailed code gccErr
      exeToRun <- findExisting candidates
      runExit <- runProgram file exeToRun (runArgs opts)
      dropC
      mapM_ (\p -> do ex <- doesFileExist p; when ex $ removeFile p) candidates
      exitWith runExit
    else do
      -- A program compiled before (the same C, flags and C sources) runs
      -- from the cache without compiling again.
      (key, cFiles) <- binaryCacheKey cc (cwd : map (drop 2) extraIncls ++ [takeDirectory file]) cFile
               (extraIncls ++ extraCCFlags ++ extraFlags) extraSrcs
      dir <- (</> "bin") <$> getXdgDirectory XdgCache "milang"
      createDirectoryIfMissing True dir
      let cached = dir </> (key ++ exeExt)
      hit <- doesFileExist cached
      -- (a hit counts as a use: the cache keeps what was used last)
      when hit $ do
        now <- getCurrentTime
        setModificationTime cached now `catch` (\(_ :: IOException) -> pure ())
      unless hit $ do
        -- (compiled under a name of its own, then renamed: two runs at once
        -- of programs with the same C never see half a binary)
        absC <- makeAbsolute cFile
        let tmp = dir </> (key ++ "." ++ take 12 (hashBytes (BS8.pack absC)) ++ ".tmp" ++ exeExt)
        (gccExit, gccErr) <- buildTo tmp
        case gccExit of
          -- (on Windows the rename fails while another run of the same
          -- program has its binary open: that binary is this one, built
          -- from the same C, and is used as it is)
          ExitSuccess -> renameFile tmp cached `catch` \(e :: IOException) -> do
            there <- doesFileExist cached
            if there then removeFile tmp `catch` (\(_ :: IOException) -> pure ()) else throwIO e
          ExitFailure code -> compileFailed code gccErr
        pruneBinaryCache dir
      dropC
      when useSourceCache $ sourceCacheStore srcKey key cFiles
      runExit <- runProgram file cached (runArgs opts)
      exitWith runExit

-- ── The web target ───────────────────────────────────────────────
-- --target web: the same C, built with emscripten into WebAssembly, and
-- the JS that runs it. -o names what: app.js (a program for node), app.mjs
-- (a module whose run() runs the program, on a page in a Web Worker), or
-- app.html (a page running it: app.mjs and app.wasm beside it).

-- | emcc's flags for a web program with these threads
webFlags :: Threads -> [String]
webFlags th =
  [ "-DMI_TARGET_WEB", "-sALLOW_MEMORY_GROWTH=1", "-sMAXIMUM_MEMORY=4GB", "-sSTACK_SIZE=16MB"
  , "-sINITIAL_MEMORY=32MB", "-sEXIT_RUNTIME=1" ]
  ++ case th of
       ThreadsNone -> ["-DMI_NO_THREADS"]
       ThreadsWorkers -> ["-pthread", "-sPTHREAD_POOL_SIZE=4", "-sPROXY_TO_PTHREAD=1"]
       -- (tasks' C stacks are small, in the heap: an overflow is caught)
       ThreadsAsync -> ["-DMI_NO_THREADS", "-DMI_ASYNC", "-sASYNCIFY=1", "-sSTACK_OVERFLOW_CHECK=2"]

-- | Build a program for the web into out (.js, .mjs or .html)
buildWeb :: String -> Bool -> FilePath -> Threads -> FilePath -> IO ()
buildWeb cc noCache file threads out = do
  optFlags <- ccOptFlags cc
  cwd <- getCurrentDirectory
  (reduced, li) <- loadAndReduce cc noCache file
  hidden0 <- scriptHidden file reduced
  let stripped = optimize (stripDeepModules 3 (pruneModules reduced))
      hidden = hidden0 <> optimizerNames stripped
      ext = takeExtension out
      -- (the native-only libraries are not there)
      libFlags = nub ("-lm" : filter (`notElem` ["-pthread", "-lpthread", "-ldl", "-lrt"]) (linkFlags li))
      common = optFlags ++ ["-I" ++ cwd, "-I" ++ takeDirectory file] ++ nub (map ("-I" ++) (linkIncludes li)) ++ nub (linkSources li)
               ++ nub (linkCCFlags li) ++ libFlags ++ webFlags threads
      programName = takeFileName file
      moduleOut = if ext == ".html" then dropExtension out ++ ".mjs" else out
  withSystemTempDirectory "milang-web" $ \tmp -> do
    let cFile = tmp </> (takeBaseName file ++ ".c")
        preJs = tmp </> "node-pre.js"
        postJs = tmp </> "module-post.js"
        libJs = tmp </> "library.js"
    parts <- nativeCodegenParts hidden stripped
    split <- cSplit optFlags parts
    when (split == Nothing) $ TIO.writeFile cFile (renderSingle parts)
    writeFile preJs webNodePre
    writeFile libJs webLibrary
    -- (the page scripts the imports bring, each a function of milang)
    pageScripts <- mapM (fmap (intercalate "\n") . mapM readFile) (linkPage li)
    let scripts = "[" ++ intercalate ",\n" [ "function (milang) {\n" ++ src ++ "\n}" | src <- pageScripts ] ++ "]"
    writeFile postJs (replace "__MILANG_PAGE_SCRIPTS__" scripts (replace "__MILANG_PROGRAM__" (show programName) webModulePost))
    let kind = case ext of
          ".js" -> ["-sENVIRONMENT=node", "--pre-js", preJs]
          _ -> [ "-sMODULARIZE=1", "-sEXPORT_ES6=1", "-sEXPORT_NAME=milangProgram"
               , "-sENVIRONMENT=web,worker,node", "-sINVOKE_RUN=0"
               , "-sEXPORTED_RUNTIME_METHODS=callMain", "--extern-post-js", postJs ]
        linkArgs srcs = srcs ++ common ++ ["--js-library", libJs] ++ concat [ ["--js-library", j] | j <- nub (linkJs li) ]
               ++ kind ++ ["-o", moduleOut]
    (ec, err) <- case split of
      Just sp -> withSystemTempDirectory "milang-c" $ \dir ->
        compileSplit cc (splitFlags optFlags ++ ["-I" ++ cwd, "-I" ++ takeDirectory file] ++ nub (map ("-I" ++) (linkIncludes li))
                           ++ nub (linkCCFlags li) ++ webFlags threads)
          linkArgs dir sp
      Nothing -> do
        (c, _, e) <- readProcessWithExitCode cc (linkArgs [cFile]) ""
        pure (c, e)
    case ec of
      ExitSuccess -> pure ()
      ExitFailure code -> do
        hPutStrLn stderr $ "error: C compilation failed (" ++ cc ++ " exit " ++ show code ++ ")"
        unless (null err) $ hPutStrLn stderr err
        exitFailure
  when (ext == ".html") $
    writeFile out (replace "__MILANG_MODULE__" (takeFileName moduleOut)
                     (replace "__MILANG_TITLE__" (takeBaseName file) webPage))
  where
    replace old new str = T.unpack (T.replace (T.pack old) (T.pack new) (T.pack str))

-- | compile --target web: -o app.js, app.mjs, app.html, or app.c (the C)
cmdCompileWeb :: String -> Bool -> CompileOpts -> IO ()
cmdCompileWeb cc noCache opts = case compOut opts of
  Just f | takeExtension f `elem` [".js", ".mjs", ".html"] ->
    buildWeb cc noCache (compFile opts) (toThreads (compTarget opts)) f
  Just f | takeExtension f /= ".c" && f /= "-" -> do
    hPutStrLn stderr $ "error: with --target web, -o names a .js (node), .mjs (a module), .html (a page) or .c file, not " ++ f
    exitFailure
  _ -> cmdCompileNative cc noCache opts

-- | run --target web: built for node, and run there
cmdRunWeb :: String -> Bool -> RunOpts -> IO ()
cmdRunWeb cc noCache opts = do
  node <- findExecutable "node"
  when (node == Nothing) $ do
    hPutStrLn stderr "error: run --target web runs the program with node, which is not on PATH"
    exitFailure
  ec <- withSystemTempDirectory "milang-web-run" $ \tmp -> do
    let js = tmp </> (takeBaseName (runFile opts) ++ ".js")
    buildWeb cc noCache (runFile opts) (toThreads (runTarget opts)) js
    runProgram (runFile opts) "node" (js : runArgs opts)
  exitWith ec

-- ── Source cache ─────────────────────────────────────────────────
-- milang run with a binary compiled before skips loading the program
-- altogether when nothing it was built from has changed: a manifest
-- (bin-sources/<key>, the key from the program's path and how it is compiled)
-- names the binary and every file the build read, with their hashes.
-- Builds that printed warnings get none, so the warnings show every run.

-- | The key: the milang that compiles (its version, and its executable's
-- size and time, for builds between versions), the C compiler and its
-- flags, the FFI policy, the program's path and the directory it is run in
sourceCacheKey :: String -> [String] -> FilePath -> IO String
sourceCacheKey cc optFlags file = do
  self <- getExecutablePath
  selfId <- (do t <- getModificationTime self
                sz <- withFile self ReadMode hFileSize
                pure (show t ++ " " ++ show sz)) `catch` (\(_ :: IOException) -> pure "?")
  absFile <- makeAbsolute file
  cwd <- getCurrentDirectory
  policy <- readIORef ffiPolicyRef
  constEval <- lookupEnv "MILANG_NO_CONST_EVAL"
  let policyName = case policy of FfiAllowed -> "ffi"; FfiLocalOnly -> "local-ffi"; FfiNone -> "no-ffi"
  pure $ hashBytes $ BS8.pack $ intercalate "\0"
    (version : self : selfId : cc : policyName : show constEval : absFile : cwd : optFlags)

sourceCacheDir :: IO FilePath
sourceCacheDir = (</> "bin-sources") <$> getXdgDirectory XdgCache "milang"

-- | The cached binary, if the manifest's files are all unchanged
sourceCacheLookup :: String -> IO (Maybe FilePath)
sourceCacheLookup key = do
  dir <- sourceCacheDir
  m <- (Just <$> readFile' (dir </> key)) `catch` (\(_ :: IOException) -> pure Nothing)
  case lines <$> m of
    Just (exe : entries) -> do
      ok <- allM unchanged entries
      there <- doesFileExist exe
      if ok && there
        then do
          now <- getCurrentTime
          setModificationTime exe now `catch` (\(_ :: IOException) -> pure ())
          pure (Just exe)
        else pure Nothing
    _ -> pure Nothing
  where
    unchanged entry = case break (== '\t') entry of
      (h, '\t' : path) -> ((== h) <$> hashFile path) `catch` (\(_ :: IOException) -> pure False)
      _ -> pure False
    allM _ [] = pure True
    allM f (x : xs) = do
      b <- f x
      if b then allM f xs else pure False

-- | Write the manifest for a build (none if loading it printed warnings)
sourceCacheStore :: String -> String -> [FilePath] -> IO ()
sourceCacheStore key binKey cFiles = do
  (readFiles, warned) <- readIORef buildLogRef
  unless warned $ do
    dir <- sourceCacheDir
    createDirectoryIfMissing True dir
    binDir <- (</> "bin") <$> getXdgDirectory XdgCache "milang"
    let isWin = any (`isPrefixOf` os) ["mingw", "cygwin", "windows"]
        exe = binDir </> (binKey ++ if isWin then ".exe" else "")
    absC <- mapM (\p -> makeAbsolute p `catch` (\(_ :: IOException) -> pure p)) cFiles
    entries <- fmap concat $ forM (nub (reverse readFiles ++ absC)) $ \p ->
      ((\h -> [h ++ "\t" ++ p]) <$> hashFile p) `catch` (\(_ :: IOException) -> pure [])
    let tmp = dir </> (key ++ ".tmp" ++ take 8 (hashBytes (BS8.pack (show entries))))
    (do writeFile tmp (unlines (exe : entries))
        renameFile tmp (dir </> key)) `catch` (\(_ :: IOException) -> pure ())

-- | Optimisation flags for the C compiler. With gcc, -O2 without four
-- passes that cost much of its time on generated code and gain little
-- there: about a quarter less compile time, no measurable change in speed.
-- (clang rejects some of them, and gets plain -O2.)
ccOptFlags :: String -> IO [String]
ccOptFlags cc = do
  r <- (Just <$> readProcessWithExitCode cc ["--version"] "") `catch` (\(_ :: IOException) -> pure Nothing)
  let isGcc = case r of
        Just (ExitSuccess, out, _) -> "Free Software Foundation" `isInfixOf` out
        _ -> False
      -- (GCC 10 on: -flto=auto splits the program, one C file, into
      -- partitions compiled in parallel, as many as there are cores)
      gccMajor = case r of
        Just (_, out, _) -> case [ w | w <- words (takeWhile (/= '\n') out), (d : _) <- [w], isDigit d, '.' `elem` w ] of
          w : _ -> readMaybe (takeWhile isDigit w) :: Maybe Int
          [] -> Nothing
        _ -> Nothing
  pure $ "-O2" : if isGcc
    then ["-fno-schedule-insns2", "-fno-gcse", "-fno-expensive-optimizations", "-fno-tree-pta"]
         ++ [ "-flto=auto" | maybe False (>= 10) gccMajor ]
    else []

-- | The binary cache's key: what the C compiler is given (the compiler,
-- the C, flags and extra C sources) and the headers the C includes with
-- quotes, found in the include directories.
binaryCacheKey :: String -> [FilePath] -> FilePath -> [String] -> [FilePath] -> IO (String, [FilePath])
binaryCacheKey cc incDirs cFile flags srcs = do
  c <- BS8.readFile cFile
  let quoted = [ takeWhile (/= '"') (drop 1 (dropWhile (/= '"') l))
               | l <- BS8.unpack <$> BS8.lines c, "#include \"" `isPrefixOf` dropWhile isSpace l ]
      findHeader h = firstExisting [ d </> h | d <- incDirs ]
      firstExisting [] = pure Nothing
      firstExisting (p:ps) = do
        e <- doesFileExist p
        if e then pure (Just p) else firstExisting ps
  headers <- mapM findHeader (nub quoted)
  extra <- mapM (\p -> do
                  e <- doesFileExist p
                  b <- if e then BS8.readFile p else pure BS8.empty
                  pure (BS8.pack (p ++ "\0") <> b <> BS8.pack "\0"))
             (srcs ++ [h | Just h <- headers])
  pure ( hashBytes (BS8.concat (BS8.pack (intercalate "\0" (cc : version : flags) ++ "\0") : c : extra))
       , srcs ++ [h | Just h <- headers] )

-- | Keeps the binary cache to its 256 programs used last, removing only
-- ones not used for ten minutes (another run may be about to start one).
-- Other runs prune at the same time: any file may be gone already.
pruneBinaryCache :: FilePath -> IO ()
pruneBinaryCache dir = do
  names <- listDirectory dir `catch` (\(_ :: IOException) -> pure [])
  let bins = [dir </> n | n <- names, not (".tmp" `isInfixOf` n)]
      age p = do
        now <- getCurrentTime
        (Just . diffUTCTime now <$> getModificationTime p) `catch` (\(_ :: IOException) -> pure Nothing)
  -- (a compile stopped part way leaves its temporary binary)
  mapM_ (\p -> do a <- age p
                  when (maybe False (> 600) a) $ removeFile p `catch` (\(_ :: IOException) -> pure ()))
        [dir </> n | n <- names, ".tmp" `isInfixOf` n]
  when (length bins > 256) $ do
    now <- getCurrentTime
    dated <- concat <$> mapM (\p -> ((\t -> [(t, p)]) <$> getModificationTime p)
                                  `catch` (\(_ :: IOException) -> pure [])) bins
    let old = [ x | x@(t, _) <- dated, diffUTCTime now t > 600 ]
    mapM_ (\(_, p) -> removeFile p `catch` (\(_ :: IOException) -> pure ()))
          (take (length dated - 256) (sortOn fst old))

-- ── REPL ─────────────────────────────────────────────────────────
--
-- The session is the body of a main: each input is added to it, and the
-- whole of it is compiled and run as a program is, so a value defined
-- again is the new one from there on, a function's definitions are one
-- function, and world is main's parameter. What an input computed is kept
-- as its result: a value's definition is replaced by a constant (the value
-- as a literal, a hidden top-level binding), so its effects are not run
-- again; a statement is run once and dropped.

-- | A part of the session: one definition or statement, as written
data Chunk = Chunk
  { chLines :: [T.Text]          -- ^ its lines, from column 0
  , chKind  :: ChunkKind
  , chFree  :: Set.Set T.Text    -- ^ the names it uses
  }

data ChunkKind
  = KValue T.Text       -- ^ a value (no parameters, not a function)
  | KStmt Bool          -- ^ a statement (True: a direct call of world.…)
  | KOther [T.Text]     -- ^ a function, a type, a doc, ... (the names)

data Repl = Repl
  { rpChunks :: [Chunk]
  , rpConsts :: [(T.Text, Expr)]   -- ^ __repl_N = a value, as a literal
  , rpNext   :: Int
  }

cmdRepl :: String -> Bool -> IO ()
cmdRepl cc nc = do
  -- (the prompt is a λ, and what is typed may be any text: not the
  -- locale's encoding, which on Windows has no λ)
  mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]
  hSetBuffering stdout LineBuffering
  putStrLn "milang REPL: :help for commands, :q to quit"
  home <- lookupEnv "HOME"
  let settings = (HL.defaultSettings :: HL.Settings IO)
        { HL.historyFile = (</> ".milang_history") <$> home }
  HL.runInputT settings (replLoop cc nc (Repl [] [] 0))
    `catch` (\(ec :: ExitCode) -> exitWith ec)

replLoop :: String -> Bool -> Repl -> HL.InputT IO ()
replLoop cc nc st = do
  mInput <- readInput
  case mInput of
    Nothing -> pure ()
    Just input
      | cmd `elem` [":q", ":quit"] -> pure ()
      | cmd `elem` [":h", ":help"] -> HL.outputStr replHelp >> replLoop cc nc st
      | cmd == ":reset" -> replLoop cc nc (Repl [] [] 0)
      | cmd == ":env" -> do
          HL.outputStr (unlines (sessionNames st))
          replLoop cc nc st
      | cmd == ":load" -> do
          let file = T.unpack (T.strip rest)
          ok <- liftIO (doesFileExist file)
          if not ok then HL.outputStrLn ("no file " ++ file) >> replLoop cc nc st else do
            src <- liftIO (TIO.readFile file)
            -- (its definitions, without its main)
            let cs = [ c | c <- splitChunks (T.lines src), not ("main " `T.isPrefixOf` T.unwords (take 1 c)) ]
            st' <- liftIO (replInput cc nc st (concat cs))
            replLoop cc nc st'
      | ":" `T.isPrefixOf` cmd -> HL.outputStrLn ("unknown command " ++ T.unpack cmd ++ " (:help lists them)") >> replLoop cc nc st
      | all (T.null . T.strip) input -> replLoop cc nc st
      | otherwise -> do
          st' <- liftIO (replInput cc nc st input `catch` \(e :: AsyncException) -> case e of
                   UserInterrupt -> hFlush stdout >> hPutStrLn stderr "interrupted" >> pure st
                   _ -> throwIO e)
          replLoop cc nc st'
      where
        (cmd, rest) = T.breakOn " " (T.strip (T.unlines input))
  where
    -- (a line ending in =, ->, \, an operator or an open bracket goes on:
    -- the input is then all lines up to an empty one)
    readInput = do
      m <- HL.getInputLine "λ> "
      case m of
        Nothing -> pure Nothing
        Just l | continues (T.pack l) -> Just . (T.pack l :) <$> more
               | otherwise -> pure (Just [T.pack l])
    more = do
      m <- HL.getInputLine ".. "
      case m of
        Just l | not (T.null (T.strip (T.pack l))) -> (T.pack l :) <$> more
        _ -> pure []
    continues l =
      let t = T.stripEnd l
          opens = T.count "(" t + T.count "[" t + T.count "{" t
          closes = T.count ")" t + T.count "]" t + T.count "}" t
      in not (":" `T.isPrefixOf` T.strip t)
         && (any (`T.isSuffixOf` t) ["=", "->", "\\", "(", "[", "{", ",", "+", "-", "*", "/", "|>", "&&", "||"] || opens > closes)

replHelp :: String
replHelp = unlines
  [ "Type an expression to see its value, or definitions to add them. world is"
  , "main's parameter: world.io.println \"hi\" prints. A line ending in =, ->"
  , "or an open bracket starts a definition of several lines, ended by an"
  , "empty line. A value defined again is the new one from then on."
  , "  :env          the names defined"
  , "  :load FILE    add a file's definitions (not its main)"
  , "  :reset        forget them all"
  , "  :q            quit" ]

#if defined(wasm32_HOST_ARCH)
-- ── The REPL in a page ──────────────────────────────────────────
-- Built for WebAssembly, the compiler is a module a page calls: replEval
-- runs one input (its lines; a command) in the session the calls before
-- built, writing what it shows to stdout and its errors to stderr, which
-- the page displays. (main is not run: see the cabal file.)

foreign export javascript "replEval" webReplEval :: JSString -> IO ()
foreign export javascript "runProgram" webRunProgram :: JSString -> IO ()

-- | A whole program (a book's example), compiled for the web target and run
-- by the interpreter, as milang run --interpret runs a file: its output on
-- stdout, errors and warnings on stderr, as example.mi
webRunProgram :: JSString -> IO ()
webRunProgram js = do
  writeIORef targetRef (Web ThreadsNone)
  let src = T.pack (fromJSString js)
      file = "example.mi"
      tell kind (pos, msg) = hPutStrLn stderr (kind ++ ": " ++ fmtLoc file pos ++ ": " ++ msg)
  case parseProgram file src of
    Left err -> hPutStrLn stderr (errorBundlePretty err)
    Right ast -> do
      r <- resolveAndPin "cc" True False (Just src) file ast
      case r of
        Left err -> hPutStrLn stderr err
        Right (resolved, li, _) -> do
          let (msgs, warns, reduced) = checkResolved file resolved
          mapM_ (tell "warning") warns
          _ <- evaluate (exprSize reduced)
          _ <- takeEvalFailures
          _ <- takeEvalOverBudget
          if not (null msgs)
            then mapM_ (tell "error") msgs >> hPutStrLn stderr (show (length msgs) ++ " error(s)")
            else do
              let stripped = optimize (stripDeepModules 3 (pruneModules reduced))
                  hidden = scriptHiddenFrom ast reduced <> optimizerNames stripped
              ffi <- ffiHooks "cc" (linkArgs li) stripped
              ec <- runInterpreted ffi hidden [file] stripped
                      `catch` \(e :: ExitCode) -> pure e
              case ec of
                ExitFailure n -> hPutStrLn stderr ("(exit status " ++ show n ++ ")")
                ExitSuccess -> pure ()
  hFlush stdout
  hFlush stderr

{-# NOINLINE webSession #-}
webSession :: IORef Repl
webSession = unsafePerformIO (newIORef (Repl [] [] 0))

webReplEval :: JSString -> IO ()
webReplEval js = do
  -- (a page's world: what milang programs compiled for the web have, so
  -- world.fs is an error here as there; set before the first compile,
  -- which reads it once)
  writeIORef targetRef (Web ThreadsNone)
  let input = T.lines (T.pack (fromJSString js))
      cmd = T.strip (T.unlines input)
  st <- readIORef webSession
  st' <- case cmd of
    ":reset" -> pure (Repl [] [] 0)
    ":env" -> putStr (unlines (sessionNames st)) >> pure st
    _ | cmd `elem` [":help", ":h"] -> putStr replHelp >> pure st
      | ":" `T.isPrefixOf` cmd -> hPutStrLn stderr ("unknown command " ++ T.unpack cmd) >> pure st
      | T.null cmd -> pure st
      | otherwise -> replInput "cc" True st input
                       `catch` \(e :: ExitCode) -> hPutStrLn stderr ("the program exited (" ++ show e ++ ")") >> pure st
  writeIORef webSession st'
  hFlush stdout
  hFlush stderr
#endif

-- | The names the session defines, as written
sessionNames :: Repl -> [String]
sessionNames st = nub [ T.unpack n | c <- rpChunks st, n <- case chKind c of
                                       KValue v -> [v]
                                       KOther ns -> ns
                                       KStmt _ -> [] ]

-- | Lines split where a line starts at column 0 (after the indentation
-- they all share is taken off)
splitChunks :: [T.Text] -> [[T.Text]]
splitChunks ls0 =
  let ind l = T.length (T.takeWhile (== ' ') l)
      common = case [ ind l | l <- ls0, not (T.null (T.strip l)) ] of
        [] -> 0
        is -> minimum is
      ls = map (T.drop common) ls0
      go acc [] = reverse (map reverse acc)
      go acc (l : r)
        | T.null (T.strip l) || "--" `T.isPrefixOf` T.strip l = case acc of
            (c : cs) -> go ((l : c) : cs) r
            [] -> go acc r
        | ind l == 0 = go ([l] : acc) r
        | otherwise = case acc of
            (c : cs) -> go ((l : c) : cs) r
            [] -> go [[l]] r
  in filter (any (\l -> not (T.null (T.strip l)) && not ("--" `T.isPrefixOf` T.strip l))) (go [] ls)

-- | Lines as main's block
asBlock :: [[T.Text]] -> T.Text
asBlock cs = T.unlines ("main world =" : [ "  " <> l | c <- cs, l <- c ])

-- | What a chunk is, from the block it parses to; or its syntax error
classify :: [T.Text] -> Either String Chunk
classify ls = case parseProgram "<repl>" (asBlock [ls]) of
  Left err -> Left (errorBundlePretty err)
  Right (Namespace [b]) | With _ kids <- bindBody b ->
    let named = [ k | k <- kids, not ("_stmt_" `T.isPrefixOf` bindName k) ]
        free = Set.unions [ exprFreeVars (bindBody k) `Set.difference` Set.fromList (bindParams k) | k <- kids ]
    in Right $ Chunk ls (case kids of
      [k] | "_stmt_" `T.isPrefixOf` bindName k -> KStmt (worldCall (bindBody k))
      [k] | bindDomain k == Value, null (bindParams k), not (isLam (bindBody k)), bindName k /= "_" -> KValue (written (bindName k))
      _ -> KOther (nub (map (written . bindName) named))) free
  Right _ -> Right (Chunk ls (KOther []) Set.empty)
  where
    -- (x = x + 1 alone refers to an x outside: the parser names it
    -- __outerN_x, and the x it uses x)
    written n = case T.stripPrefix "__outer" n of
      Just r | (ds, r') <- T.span isDigit r, not (T.null ds), Just x <- T.stripPrefix "_" r' -> x
      _ -> n
    isLam (Lam _ _) = True
    isLam _ = False
    worldCall e = case e of
      App f _ -> worldCall f
      FieldAccess x _ -> rooted x
      _ -> False
    rooted e = case e of
      Name "world" -> True
      FieldAccess x _ -> rooted x
      _ -> False

-- | One input: compiled and run with the session before it; the session
-- after it (as it was, when it fails)
replInput :: String -> Bool -> Repl -> [T.Text] -> IO Repl
replInput cc nc st input =
  case mapM classify (splitChunks input) of
    Left err -> hPutStrLn stderr err >> pure st
    Right new -> do
      cwd <- getCurrentDirectory
      let file = cwd </> "<repl>"
          -- (the input's values, and its last statement's value, given
          -- back by main as a record)
          values = [ n | Chunk _ (KValue n) _ <- new ]
          (body, shown) = case reverse new of
            (Chunk ls (KStmt direct) _ : before) ->
              (map chLines (reverse before) ++ [("__repl_it =" : map ("  " <>) ls)], not direct)
            _ -> (map chLines new, False)
          result = [ "(" <> T.intercalate "; " (["__repl_r_it = __repl_it" | shown]
                       ++ [ "__repl_r" <> T.pack (show i) <> " = " <> n | (i, n) <- zip [0 :: Int ..] values ]) <> ")"
                   | shown || not (null values) ]
          old = map chLines (rpChunks st)
          src = asBlock (old ++ body ++ [ result | not (null result) ])
          firstLine = 2 + length (concat old)
          lastLine = firstLine + length (concat body) - 1
          inInput (Just p, _) = srcLine p >= firstLine && srcLine p <= lastLine
          inInput _ = False
          -- (the session is main's body: "main: " says nothing here)
          -- (nor are its line numbers, of the program the session is
          -- compiled as)
          tell kind (_, msg) = hPutStrLn stderr (kind ++ ": " ++ T.unpack (unLine (T.pack (fromMaybe msg (stripPrefix "main: " msg)))))
          unLine t = case T.breakOn " on line " t of
            (a, b) | not (T.null b), (ds, r) <- T.span isDigit (T.drop 9 b), not (T.null ds) -> a <> " earlier" <> unLine r
                   | otherwise -> t
      case parseProgram file src of
        Left err -> hPutStrLn stderr (errorBundlePretty err) >> pure st
        Right (Namespace bs) -> do
          let consts = [ Binding Value n [] e Nothing | (n, e) <- rpConsts st ]
          resolved <- resolveAndPin cc nc False (Just src) file (Namespace (consts ++ bs))
          case resolved of
            Left err -> hPutStrLn stderr err >> pure st
            Right (ast, li, _) -> do
              let (msgs, warns, reduced) = checkResolved file ast
              mapM_ (tell "warning") (filter inInput warns)
              _ <- evaluate (exprSize reduced)
              _ <- takeEvalFailures
              _ <- takeEvalOverBudget
              if not (null msgs) then mapM_ (tell "error") msgs >> pure st else do
                let stripped = optimize (stripDeepModules 3 (pruneModules reduced))
                ffi <- ffiHooks cc (("-I" ++ cwd) : linkArgs li) stripped
                r <- runMainValue ffi ["<repl>"] stripped
                case r of
                  Left ex -> reportError ex >> pure st
                  Right v -> do
                    let field n = case v of
                          VRec _ fs -> lookup n fs
                          _ -> Nothing
                    when shown $ forM_ (field "__repl_r_it") $ \it -> showValue it >>= TIO.putStrLn
                    keep st new [ (n, field ("__repl_r" <> T.pack (show i))) | (i, n) <- zip [0 :: Int ..] values ]
        Right _ -> pure st

-- | The session with an input that ran: its statements dropped, its values
-- kept as constants (or as written, when they are not plain data and use
-- no effect)
keep :: Repl -> [Chunk] -> [(T.Text, Maybe Value)] -> IO Repl
keep st new vals = go st (filter (not . isStmt) new) (Map.fromList vals)
  where
    isStmt c = case chKind c of { KStmt _ -> True; _ -> False }
    -- (a part using world, or a part that uses it)
    worldly prior c = "world" `Set.member` chFree c
      || not (Set.null (chFree c `Set.intersection` Set.fromList (concatMap defined (filter (worldly []) prior))))
    defined c = case chKind c of
      KValue n -> [n]
      KOther ns -> ns
      KStmt _ -> []
    go s [] _ = pure s
    go s (c : cs) m = case chKind c of
      KValue n | Just (Just v) <- Map.lookup n m -> do
        fv <- deepForce v
        case valueToExpr fv of
          Just e | exprSize e < 20000 -> do
            let k = "__repl_" <> T.pack (show (rpNext s))
                c' = c { chLines = [n <> " = " <> k], chFree = Set.singleton k }
            go s { rpChunks = rpChunks s ++ [c'], rpConsts = rpConsts s ++ [(k, e)], rpNext = rpNext s + 1 } cs m
          _ | worldly (rpChunks s) c -> do
                hPutStrLn stderr (T.unpack n ++ ": not kept: its value is not plain data (or too large to keep), and it was made with world, whose effects are not run again")
                go s cs m
            | otherwise -> go s { rpChunks = rpChunks s ++ [c] } cs m
      _ -> go s { rpChunks = rpChunks s ++ [c] } cs m

-- | Whether --explain was given (see explainReport)
{-# NOINLINE explainRef #-}
explainRef :: IORef Bool
explainRef = unsafePerformIO (newIORef False)

-- | --explain: the time each of the program's bindings took to reduce
-- (its own: not that of the bindings it uses), slowest first, with what
-- compile time did in it
explainReport :: Expr -> IO ()
explainReport reduced = do
  -- (the reduction, finished: each binding timed as it is)
  _ <- evaluate (exprSize reduced)
  evs <- takeExplain
  let costs = explainSummary evs
      total = sum (map bcSecs costs)
      cachedTotal = sum [ t | (_, ExplainCachedTime t) <- evs ]
      shown = take 15 [ c | c <- costs, bcSecs c >= 0.01 || not (null (bcLines c)) ]
  hPutStrLn stderr ("explain: reducing took " ++ showFFloat (Just 2) total " s"
                    ++ (if cachedTotal > 0 then ", and modules loaded from the module cache took "
                          ++ showFFloat (Just 2) cachedTotal " s when they were cached" else "")
                    ++ " (reading files, C generation and the C compiler are not counted); by binding, slowest first:")
  forM_ shown $ \c -> do
    hPutStrLn stderr ("  " ++ T.unpack (bcName c) ++ "  " ++ showFFloat (Just 2) (bcSecs c) " s")
    forM_ (bcLines c) $ \l -> hPutStrLn stderr ("      " ++ l)
