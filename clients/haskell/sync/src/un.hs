-- PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
--
-- This is free public domain software for the public good of a permacomputer hosted
-- at permacomputer.com - an always-on computer by the people, for the people. One
-- which is durable, easy to repair, and distributed like tap water for machine
-- learning intelligence.
--
-- The permacomputer is community-owned infrastructure optimized around four values:
--
--   TRUTH    - First principles, math & science, open source code freely distributed
--   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
--   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
--   LOVE     - Be yourself without hurting others, cooperation through natural law
--
-- This software contributes to that vision by enabling code execution across 42+
-- programming languages through a unified interface, accessible to all. Code is
-- seeds to sprout on any abandoned technology.
--
-- Learn more: https://www.permacomputer.com
--
-- Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
-- software, either in source code form or as a compiled binary, for any purpose,
-- commercial or non-commercial, and by any means.
--
-- NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
--
-- That said, our permacomputer's digital membrane stratum continuously runs unit,
-- integration, and functional tests on all of it's own software - with our
-- permacomputer monitoring itself, repairing itself, with minimal human in the
-- loop guidance. Our agents do their best.
--
-- Copyright 2025 TimeHexOn & foxhop & russell@unturf
-- https://www.timehexon.com
-- https://www.foxhop.net
-- https://www.unturf.com/software

{-
Haskell UN CLI - Unsandbox CLI Client

Full-featured CLI matching un.py capabilities:
- Execute code with env vars, input files, artifacts
- Interactive sessions with shell/REPL support
- Persistent services with domains and ports

Usage:
  chmod +x un.hs
  export UNSANDBOX_API_KEY="your_key_here"
  ./un.hs [options] <source_file>
  ./un.hs session [options]
  ./un.hs service [options]

Uses curl for HTTP (no external dependencies)
-}

import System.Environment (getArgs, getEnv, lookupEnv)
import System.Exit (exitWith, ExitCode(..), exitFailure)
import System.FilePath (takeExtension, takeFileName)
import System.Process (readProcessWithExitCode, createProcess, proc, CreateProcess(std_out), StdStream(CreatePipe), waitForProcess)
import System.IO (hPutStrLn, hPutStr, hFlush, stderr, stdout, stdin, hIsTerminalDevice, openTempFile, hClose, Handle, hGetLine, hIsEOF, hSetEncoding, mkTextEncoding)
import System.Directory (createDirectoryIfMissing, removeFile, getTemporaryDirectory)
import Data.List (isPrefixOf, isSuffixOf, intercalate, stripPrefix)
import Data.Maybe (isJust, catMaybes)
import Data.Char (isDigit, ord, toLower, chr, isHexDigit)
import Text.Printf (printf)
import Control.Monad (when, unless, forM_)
import Control.Exception (try, catch, Exception, throw, throwIO, finally, onException, SomeException, AsyncException(UserInterrupt))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Base64 as B64
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Crypto.Hash (SHA256(..), hashWith)
import Numeric (showHex, readHex)
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime)
import Data.Time.Clock (diffUTCTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import qualified Data.Time.Clock
import qualified System.Posix.Files
import System.Posix.Types (FileMode)
import qualified System.Posix.Process
import System.FilePath (takeDirectory, (</>))

-- API constants
-- | API base URL: UNSANDBOX_API_URL (default https://api.unsandbox.com), no trailing slash
defaultApiBase :: String
defaultApiBase = "https://api.unsandbox.com"

{-# NOINLINE apiBase #-}
apiBase :: String
apiBase = unsafePerformIO $ do
  v <- lookupEnv "UNSANDBOX_API_URL"
  let base = maybe "" id v
  return $ if null base then defaultApiBase else reverse (dropWhile (== '/') (reverse base))

-- | Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com), no trailing slash.
-- Serves /logs/{source} and the /buy-credit?key= buy credit page.
{-# NOINLINE portalBase #-}
portalBase :: String
portalBase = unsafePerformIO $ do
  v <- lookupEnv "UNSANDBOX_PORTAL_URL"
  let base = maybe "" id v
  return $ if null base then "https://unsandbox.com" else reverse (dropWhile (== '/') (reverse base))

languagesCacheTtl :: Int
languagesCacheTtl = 3600  -- 1 hour in seconds

-- | $HOME, or Nothing when it is unset or empty. Never falls back to "."
-- (our CWD) or "" (which would resolve to "/.unsandbox").
getHomeDir :: IO (Maybe FilePath)
getHomeDir = do
  v <- lookupEnv "HOME"
  return $ case v of
    Just h | not (null h) -> Just h
    _ -> Nothing

-- | ~/.unsandbox/accounts.csv row idx; Nothing when HOME is unset/empty.
loadHomeCredentials :: Maybe FilePath -> Int -> IO (Maybe (String, String))
loadHomeCredentials Nothing _ = return Nothing
loadHomeCredentials (Just home) idx = loadCredentialsFromCsv (home ++ "/.unsandbox/accounts.csv") idx

-- Global account index set by --account N flag (Nothing = not set)
{-# NOINLINE cliAccountIndex #-}
cliAccountIndex :: IORef (Maybe Int)
cliAccountIndex = unsafePerformIO (newIORef Nothing)

-- Global target OS set by --os OS flag (Nothing = not set, API default linux)
{-# NOINLINE cliOs #-}
cliOs :: IORef (Maybe String)
cliOs = unsafePerformIO (newIORef Nothing)

-- | Validate a target OS: linux or freebsd, case-insensitive, normalized to lowercase
normalizeOs :: String -> Either String String
normalizeOs v =
  let lower = map toLower v
  in if lower `elem` ["linux", "freebsd"]
       then Right lower
       else Left ("invalid os '" ++ v ++ "' (expected linux or freebsd)")

-- | JSON fragment for "os" in a request body, empty when no OS given.
-- Fails (IO error) on an invalid OS, before any request is made.
osJsonFor :: Maybe String -> IO String
osJsonFor Nothing = return ""
osJsonFor (Just v) = case normalizeOs v of
  Right o -> return $ ",\"os\":\"" ++ o ++ "\""
  Left err -> ioError (userError err)

-- | OS JSON fragment from the global --os flag
cliOsJson :: IO String
cliOsJson = readIORef cliOs >>= osJsonFor

-- ANSI colors
blue, red, green, yellow, reset :: String
blue = "\x1b[34m"
red = "\x1b[31m"
green = "\x1b[32m"
yellow = "\x1b[33m"
reset = "\x1b[0m"

-- Extension to language mapping
extToLang :: String -> Maybe String
extToLang ext = lookup ext extMap
  where
    extMap = [ (".py", "python"), (".js", "javascript"), (".mjs", "javascript")
             , (".cjs", "javascript"), (".ts", "typescript"), (".rb", "ruby")
             , (".php", "php"), (".pl", "perl"), (".pm", "perl")
             , (".raku", "raku"), (".rakumod", "raku"), (".p6", "raku")
             , (".pl6", "raku"), (".sh", "bash"), (".bash", "bash")
             , (".r", "r"), (".R", "r"), (".lua", "lua")
             , (".go", "go"), (".rs", "rust"), (".c", "c")
             , (".cpp", "cpp"), (".cc", "cpp"), (".cxx", "cpp")
             , (".java", "java"), (".kt", "kotlin"), (".kts", "kotlin")
             , (".m", "objc"), (".cs", "csharp"), (".fs", "fsharp")
             , (".fsx", "fsharp"), (".hs", "haskell"), (".ml", "ocaml")
             , (".clj", "clojure"), (".scm", "scheme"), (".ss", "scheme")
             , (".erl", "erlang"), (".ex", "elixir"), (".exs", "elixir")
             , (".jl", "julia"), (".d", "d"), (".nim", "nim")
             , (".zig", "zig"), (".v", "v"), (".cr", "crystal")
             , (".dart", "dart"), (".groovy", "groovy"), (".f", "fortran")
             , (".f90", "fortran"), (".f95", "fortran"), (".f03", "fortran")
             , (".f08", "fortran"), (".lisp", "commonlisp"), (".cl", "commonlisp")
             , (".lsp", "lumbda"), (".cob", "cobol"), (".cbl", "cobol")
             , (".tcl", "tcl"), (".awk", "awk"), (".pro", "prolog")
             , (".p", "prolog"), (".4th", "forth"), (".forth", "forth")
             , (".fth", "forth"), (".ps1", "powershell")
             ]

-- Language for a filename: compound extensions (.deno.ts, .dotnet.cs) first,
-- then our single-extension lookup
langForFile :: String -> Maybe String
langForFile filename
  | ".deno.ts" `isSuffixOf` filename = Just "deno"
  | ".dotnet.cs" `isSuffixOf` filename = Just "dotnet"
  | otherwise = extToLang (takeExtension filename)

-- Ports go into JSON unquoted, so every CSV token must be an integer 1..65535.
-- Anything else aborts (stderr, exit 1) before a request body is built.
portsCsv :: String -> String
portsCsv raw
  | not (null toks) && all validPort toks = intercalate "," (map (show . (read :: String -> Int)) toks)
  | otherwise = errorWithoutStackTrace "Error: invalid --ports value (expected comma-separated integers 1-65535)"
  where
    toks = map trimSp (splitComma raw)
    trimSp = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')
    splitComma str = case break (== ',') str of
      (a, ',' : rest) -> a : splitComma rest
      (a, _) -> [a]
    validPort t = not (null t) && length t <= 5 && all isDigit t
                  && let n = read t :: Int in n >= 1 && n <= 65535

-- | Validate a resource ID (job/session/service/snapshot/image) before it is
-- interpolated into a URL path. Rejects empty IDs, IDs over 256 chars, any
-- ".." sequence, and any char outside [A-Za-z0-9._-] (so no '/', '\\', '?',
-- '#', '%', whitespace or control chars). Throws an IOError (userError) on
-- invalid input, forced before any request is signed or sent.
checkResourceId :: String -> Either String String
checkResourceId rid
  | null rid = Left $ "Error: invalid resource ID " ++ show rid ++ ": must not be empty"
  | length rid > 256 = Left $ "Error: invalid resource ID " ++ show rid ++ ": must be at most 256 characters"
  | hasDotDot rid = Left $ "Error: invalid resource ID " ++ show rid ++ ": must not contain '..'"
  | not (all isIdChar rid) = Left $ "Error: invalid resource ID " ++ show rid ++ ": may only contain [A-Za-z0-9._-]"
  | otherwise = Right rid
  where
    isIdChar c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
                 || (c >= '0' && c <= '9') || c == '.' || c == '_' || c == '-'
    hasDotDot ('.' : '.' : _) = True
    hasDotDot (_ : xs) = hasDotDot xs
    hasDotDot [] = False

validateResourceId :: String -> String
validateResourceId rid = case checkResourceId rid of
  Right valid -> valid
  Left err -> throw (userError err)

-- Escape JSON string
escapeJSON :: String -> String
escapeJSON = concatMap escape
  where
    escape '\\' = "\\\\"
    escape '"' = "\\\""
    escape '\n' = "\\n"
    escape '\r' = "\\r"
    escape '\t' = "\\t"
    escape '\b' = "\\b"
    escape '\f' = "\\f"
    escape c
      | ord c < 0x20 || ord c == 0x7f = printf "\\u%04x" (ord c)
      | otherwise = [c]

-- Parse command line arguments
data Command = Execute ExecuteOpts | Session SessionOpts | Service ServiceOpts | Key KeyOpts | Snapshot SnapshotOpts | Image ImageOpts | Languages LanguagesOpts | Paas [String] | Help

data LanguagesOpts = LanguagesOpts
  { langJson :: Bool
  }

data ExecuteOpts = ExecuteOpts
  { exFile :: String
  , exEnv :: [(String, String)]
  , exFiles :: [(String, Bool)]
  , exArtifacts :: Bool
  , exOutDir :: Maybe String
  , exNetwork :: Maybe String
  , exVcpu :: Maybe Int
  }

data SessionOpts = SessionOpts
  { sessAction :: SessionAction
  , sessShell :: Maybe String
  , sessNetwork :: Maybe String
  , sessVcpu :: Maybe Int
  , sessFiles :: [(String, Bool)]
  , sessSnapshotName :: Maybe String
  , sessSnapshotFrom :: Maybe String
  , sessHot :: Bool
  , sessMultiplexer :: Maybe String
  }

data SessionAction = SessionList | SessionKill String | SessionCreate
                   | SessionFreeze String | SessionUnfreeze String
                   | SessionSnapshot String | SessionRestore String
                   | SessionBoost String | SessionUnboost String

data ServiceOpts = ServiceOpts
  { svcAction :: ServiceAction
  , svcName :: Maybe String
  , svcPorts :: Maybe String
  , svcType :: Maybe String
  , svcBootstrap :: Maybe String
  , svcBootstrapFile :: Maybe String
  , svcNetwork :: Maybe String
  , svcVcpu :: Maybe Int
  , svcFiles :: [(String, Bool)]
  , svcSnapshotName :: Maybe String
  , svcSnapshotFrom :: Maybe String
  , svcHot :: Bool
  , svcEnvs :: [(String, String)]
  , svcEnvFile :: Maybe String
  , svcDomains :: Maybe String
  , svcDumpFile :: Maybe String
  , svcUnfreezeOnDemand :: Bool
  , svcNoStart :: Bool
  , svcJson :: Bool
  , svcMaxUnattended :: Maybe Int
  }

data ServiceAction = ServiceList | ServiceInfo String | ServiceLogs String | ServiceTail String
                   | ServiceSleep String | ServiceWake String | ServiceDestroy String
                   | ServiceLock String | ServiceUnlock String
                   | ServiceResize String | ServiceRedeploy String | ServiceExecute String String | ServiceDumpBootstrap String (Maybe String)
                   | ServiceCreate | ServiceSnapshot String | ServiceRestore String
                   | ServiceEnv String (Maybe String)  -- action, target
                   | ServiceSetUnfreezeOnDemand String Bool  -- service_id, enabled
                   | ServiceSetShowFreezePage String Bool    -- service_id, enabled
                   | ServiceAddDomain String
                   | ServiceRemoveDomain String
                   | ServiceSetDomains String
                   | ServiceFork String
                   | ServiceCronGet String
                   | ServiceCronSet String String String
                   | ServiceCronSync String
                   | ServiceCronClear String

data SnapshotOpts = SnapshotOpts
  { snapAction :: SnapshotAction
  , snapCloneType :: Maybe String
  , snapCloneName :: Maybe String
  , snapClonePorts :: Maybe String
  , snapCloneShell :: Maybe String
  }

data SnapshotAction = SnapshotList | SnapshotInfo String | SnapshotDelete String
                    | SnapshotRestore String
                    | SnapshotLock String | SnapshotUnlock String
                    | SnapshotClone String

data ImageOpts = ImageOpts
  { imgAction :: ImageAction
  , imgName :: Maybe String
  , imgPorts :: Maybe String
  , imgSourceType :: Maybe String
  , imgVisibilityMode :: Maybe String
  , imgDescription :: Maybe String
  }

data ImageAction = ImageList | ImageListFiltered String | ImageInfo String | ImageDelete String
                 | ImageLock String | ImageUnlock String | ImagePublish String
                 | ImageVisibility String | ImageSpawn String | ImageClone String
                 | ImageGrant String String | ImageRevoke String String
                 | ImageTrusted String | ImageTransfer String String
                 | ImageUsageError String

data KeyOpts = KeyOpts
  { keyBuyCredit :: Bool
  , keyRotate :: Bool
  , keyOtp :: Maybe String
  }

-- Parse arguments
parseArgs :: [String] -> IO Command
parseArgs ("session":rest) = Session <$> parseSession rest
parseArgs ("service":rest) = Service <$> parseService rest
parseArgs ("key":rest) = Key <$> parseKey rest
parseArgs ("snapshot":rest) = Snapshot <$> parseSnapshot rest
parseArgs ("image":rest) = Image <$> parseImage rest
parseArgs ("languages":rest) = Languages <$> parseLanguages rest
parseArgs ("paas":rest) = return (Paas rest)
parseArgs args = parseExecute args

parseLanguages :: [String] -> IO LanguagesOpts
parseLanguages args = return $ parseLanguagesArgs args defaultLanguagesOpts
  where
    defaultLanguagesOpts = LanguagesOpts False
    parseLanguagesArgs [] opts = opts
    parseLanguagesArgs ("--json":rest) opts = parseLanguagesArgs rest opts { langJson = True }
    parseLanguagesArgs (_:rest) opts = parseLanguagesArgs rest opts

parseKey :: [String] -> IO KeyOpts
parseKey args = return $ parseKeyArgs args defaultKeyOpts
  where
    defaultKeyOpts = KeyOpts False False Nothing
    parseKeyArgs [] opts = opts
    parseKeyArgs ("--buy-credit":rest) opts = parseKeyArgs rest opts { keyBuyCredit = True }
    parseKeyArgs ("--rotate":rest) opts = parseKeyArgs rest opts { keyRotate = True }
    parseKeyArgs ("--otp":code:rest) opts = parseKeyArgs rest opts { keyOtp = Just code }
    parseKeyArgs (_:rest) opts = parseKeyArgs rest opts

parseSnapshot :: [String] -> IO SnapshotOpts
parseSnapshot args = case parseSnapshotArgs args defaultSnapshotOpts of
  Right opts -> return opts
  Left msg -> do
    hPutStrLn stderr $ red ++ msg ++ reset
    exitFailure
  where
    defaultSnapshotOpts = SnapshotOpts SnapshotList Nothing Nothing Nothing Nothing
    parseSnapshotArgs :: [String] -> SnapshotOpts -> Either String SnapshotOpts
    parseSnapshotArgs [] opts = Right opts
    parseSnapshotArgs ("--list":rest) opts = parseSnapshotArgs rest opts { snapAction = SnapshotList }
    parseSnapshotArgs ("-l":rest) opts = parseSnapshotArgs rest opts { snapAction = SnapshotList }
    parseSnapshotArgs ("--info":id:rest) opts = parseSnapshotArgs rest opts { snapAction = SnapshotInfo id }
    parseSnapshotArgs ("--delete":id:rest) opts = parseSnapshotArgs rest opts { snapAction = SnapshotDelete id }
    parseSnapshotArgs ("--restore":id:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) = parseSnapshotArgs rest opts { snapAction = SnapshotRestore id }
    parseSnapshotArgs ("--restore":_) _ = Left "Error: --restore requires a snapshot ID"
    parseSnapshotArgs ("--lock":id:rest) opts = parseSnapshotArgs rest opts { snapAction = SnapshotLock id }
    parseSnapshotArgs ("--unlock":id:rest) opts = parseSnapshotArgs rest opts { snapAction = SnapshotUnlock id }
    parseSnapshotArgs ("--clone":id:rest) opts = parseSnapshotArgs rest opts { snapAction = SnapshotClone id }
    parseSnapshotArgs ("--type":t:rest) opts = parseSnapshotArgs rest opts { snapCloneType = Just t }
    parseSnapshotArgs ("--name":n:rest) opts = parseSnapshotArgs rest opts { snapCloneName = Just n }
    parseSnapshotArgs ("--ports":p:rest) opts = parseSnapshotArgs rest opts { snapClonePorts = Just p }
    parseSnapshotArgs ("--shell":s:rest) opts = parseSnapshotArgs rest opts { snapCloneShell = Just s }
    parseSnapshotArgs ("-s":s:rest) opts = parseSnapshotArgs rest opts { snapCloneShell = Just s }
    parseSnapshotArgs (_:rest) opts = parseSnapshotArgs rest opts

parseImage :: [String] -> IO ImageOpts
parseImage args = return $ parseImageArgs args defaultImageOpts
  where
    defaultImageOpts = ImageOpts ImageList Nothing Nothing Nothing Nothing Nothing
    parseImageArgs [] opts = opts
    parseImageArgs ("--list":rest) opts = parseImageArgs rest opts { imgAction = ImageList }
    parseImageArgs ("-l":rest) opts = parseImageArgs rest opts { imgAction = ImageList }
    parseImageArgs ("--owned":rest) opts = parseImageArgs rest opts { imgAction = ImageListFiltered "owned" }
    parseImageArgs ("--shared":rest) opts = parseImageArgs rest opts { imgAction = ImageListFiltered "shared" }
    parseImageArgs ("--public":rest) opts = parseImageArgs rest opts { imgAction = ImageListFiltered "public" }
    parseImageArgs ("--grant":id:key:rest) opts = parseImageArgs rest opts { imgAction = ImageGrant id key }
    parseImageArgs ("--grant":_) opts = opts { imgAction = ImageUsageError "--grant requires ID KEY" }
    parseImageArgs ("--revoke":id:key:rest) opts = parseImageArgs rest opts { imgAction = ImageRevoke id key }
    parseImageArgs ("--revoke":_) opts = opts { imgAction = ImageUsageError "--revoke requires ID KEY" }
    parseImageArgs ("--trusted":id:rest) opts = parseImageArgs rest opts { imgAction = ImageTrusted id }
    parseImageArgs ("--trusted":_) opts = opts { imgAction = ImageUsageError "--trusted requires ID" }
    parseImageArgs ("--transfer":id:key:rest) opts = parseImageArgs rest opts { imgAction = ImageTransfer id key }
    parseImageArgs ("--transfer":_) opts = opts { imgAction = ImageUsageError "--transfer requires ID KEY" }
    parseImageArgs ("--description":d:rest) opts = parseImageArgs rest opts { imgDescription = Just d }
    parseImageArgs ("--description":_) opts = opts { imgAction = ImageUsageError "--description requires TEXT" }
    parseImageArgs ("--info":id:rest) opts = parseImageArgs rest opts { imgAction = ImageInfo id }
    parseImageArgs ("--delete":id:rest) opts = parseImageArgs rest opts { imgAction = ImageDelete id }
    parseImageArgs ("--lock":id:rest) opts = parseImageArgs rest opts { imgAction = ImageLock id }
    parseImageArgs ("--unlock":id:rest) opts = parseImageArgs rest opts { imgAction = ImageUnlock id }
    parseImageArgs ("--publish":id:rest) opts = parseImageArgs rest opts { imgAction = ImagePublish id }
    parseImageArgs ("--source-type":t:rest) opts = parseImageArgs rest opts { imgSourceType = Just t }
    parseImageArgs ("--visibility":id:mode:rest) opts = parseImageArgs rest opts { imgAction = ImageVisibility id, imgVisibilityMode = Just mode }
    parseImageArgs ("--spawn":id:rest) opts = parseImageArgs rest opts { imgAction = ImageSpawn id }
    parseImageArgs ("--clone":id:rest) opts = parseImageArgs rest opts { imgAction = ImageClone id }
    parseImageArgs ("--name":n:rest) opts = parseImageArgs rest opts { imgName = Just n }
    parseImageArgs ("--ports":p:rest) opts = parseImageArgs rest opts { imgPorts = Just p }
    parseImageArgs (_:rest) opts = parseImageArgs rest opts

parseSession :: [String] -> IO SessionOpts
parseSession args = case parseSessionArgs args defaultSessionOpts of
  Right opts -> return opts
  Left msg -> do
    hPutStrLn stderr $ red ++ msg ++ reset
    exitFailure
  where
    defaultSessionOpts = SessionOpts SessionCreate Nothing Nothing Nothing [] Nothing Nothing False Nothing
    parseSessionArgs :: [String] -> SessionOpts -> Either String SessionOpts
    parseSessionArgs [] opts = Right opts
    parseSessionArgs ("--list":rest) opts = parseSessionArgs rest opts { sessAction = SessionList }
    parseSessionArgs ("--kill":id:rest) opts = parseSessionArgs rest opts { sessAction = SessionKill id }
    parseSessionArgs ("--freeze":sid:rest) opts = parseSessionArgs rest opts { sessAction = SessionFreeze sid }
    parseSessionArgs ("--freeze":[]) _ = Left "Error: --freeze requires a session ID"
    parseSessionArgs ("--unfreeze":sid:rest) opts = parseSessionArgs rest opts { sessAction = SessionUnfreeze sid }
    parseSessionArgs ("--unfreeze":[]) _ = Left "Error: --unfreeze requires a session ID"
    parseSessionArgs ("--boost":id:rest) opts = parseSessionArgs rest opts { sessAction = SessionBoost id }
    parseSessionArgs ("--unboost":id:rest) opts = parseSessionArgs rest opts { sessAction = SessionUnboost id }
    parseSessionArgs ("--snapshot":id:rest) opts = parseSessionArgs rest opts { sessAction = SessionSnapshot id }
    parseSessionArgs ("--restore":id:rest) opts = parseSessionArgs rest opts { sessAction = SessionRestore id }
    parseSessionArgs ("--shell":sh:rest) opts = parseSessionArgs rest opts { sessShell = Just sh }
    parseSessionArgs ("-s":sh:rest) opts = parseSessionArgs rest opts { sessShell = Just sh }
    parseSessionArgs ("--tmux":rest) opts = parseSessionArgs rest opts { sessMultiplexer = Just "tmux" }
    parseSessionArgs ("--screen":rest) opts = parseSessionArgs rest opts { sessMultiplexer = Just "screen" }
    parseSessionArgs ("--snapshot-name":n:rest) opts = parseSessionArgs rest opts { sessSnapshotName = Just n }
    parseSessionArgs ("--from":f:rest) opts = parseSessionArgs rest opts { sessSnapshotFrom = Just f }
    parseSessionArgs ("--hot":rest) opts = parseSessionArgs rest opts { sessHot = True }
    parseSessionArgs ("-n":net:rest) opts = parseSessionArgs rest opts { sessNetwork = Just net }
    parseSessionArgs ("--network":net:rest) opts = parseSessionArgs rest opts { sessNetwork = Just net }
    parseSessionArgs ("-v":v:rest) opts = case reads v :: [(Int, String)] of
      [(n, "")] | n >= 1 && n <= 8 -> parseSessionArgs rest opts { sessVcpu = Just n }
      _ -> Left $ "Error: -v requires an integer 1-8, got: " ++ v
    parseSessionArgs ("-v":[]) _ = Left "Error: -v requires an integer 1-8"
    parseSessionArgs ("--vcpu":v:rest) opts = case reads v :: [(Int, String)] of
      [(n, "")] | n >= 1 && n <= 8 -> parseSessionArgs rest opts { sessVcpu = Just n }
      _ -> Left $ "Error: --vcpu requires an integer 1-8, got: " ++ v
    parseSessionArgs ("--vcpu":[]) _ = Left "Error: --vcpu requires an integer 1-8"
    parseSessionArgs ("-f":f:rest) opts = parseSessionArgs rest opts { sessFiles = sessFiles opts ++ [(f, False)] }
    parseSessionArgs ("-f":[]) _ = Left "Error: -f requires a file path"
    parseSessionArgs ("--file":f:rest) opts = parseSessionArgs rest opts { sessFiles = sessFiles opts ++ [(f, False)] }
    parseSessionArgs ("--file":[]) _ = Left "Error: --file requires a file path"
    parseSessionArgs ("-F":f:rest) opts = parseSessionArgs rest opts { sessFiles = sessFiles opts ++ [(f, True)] }
    parseSessionArgs ("-F":[]) _ = Left "Error: -F requires a file path"
    parseSessionArgs ("--file-path":f:rest) opts = parseSessionArgs rest opts { sessFiles = sessFiles opts ++ [(f, True)] }
    parseSessionArgs ("--file-path":[]) _ = Left "Error: --file-path requires a file path"
    parseSessionArgs (_:rest) opts = parseSessionArgs rest opts

parseService :: [String] -> IO ServiceOpts
parseService args = case parseServiceArgs args defaultServiceOpts of
  Right opts -> return opts
  Left msg -> do
    hPutStrLn stderr $ red ++ msg ++ reset
    exitFailure
  where
    defaultServiceOpts = ServiceOpts ServiceCreate Nothing Nothing Nothing Nothing Nothing Nothing Nothing [] Nothing Nothing False [] Nothing Nothing Nothing False False False Nothing
    isForkOrCronAction act = case act of
      ServiceFork _ -> True
      ServiceCronGet _ -> True
      ServiceCronSet _ _ _ -> True
      ServiceCronSync _ -> True
      ServiceCronClear _ -> True
      _ -> False
    isCronWriteAction act = case act of
      ServiceCronSet _ _ _ -> True
      ServiceCronSync _ -> True
      _ -> False
    trimWs = reverse . dropWhile (`elem` " \t\r\n") . reverse . dropWhile (`elem` " \t\r\n")
    parseServiceArgs :: [String] -> ServiceOpts -> Either String ServiceOpts
    parseServiceArgs [] opts
      | isJust (svcMaxUnattended opts) && not (isCronWriteAction (svcAction opts)) =
          Left "Error: --max-unattended applies only to --cron-set or --cron-sync"
      | svcNoStart opts && case svcAction opts of ServiceFork _ -> False; _ -> True =
          Left "Error: --no-start applies to --fork"
      | otherwise = case svcAction opts of
      ServiceFork _ ->
        case svcNetwork opts of
          Just n | not (null n) && n /= "zerotrust" && n /= "semitrusted" ->
            Left $ "Error: invalid --network '" ++ n ++ "' (expected zerotrust or semitrusted)"
          _ -> case svcPorts opts of
            Just p -> case validateForkPorts p of
              Left err -> Left err
              Right _ -> Right opts
            Nothing -> Right opts
      ServiceAddDomain _ | svcDomains opts == Nothing -> Left "Error: --domains required with --add-domain"
      ServiceRemoveDomain _ | svcDomains opts == Nothing -> Left "Error: --domains required with --remove-domain"
      ServiceSetDomains _ | svcDomains opts == Nothing -> Left "Error: --domains required with --set-domains"
      _ -> Right opts
    parseServiceArgs ("--list":rest) opts = parseServiceArgs rest opts { svcAction = ServiceList }
    parseServiceArgs ("--info":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceInfo id }
    parseServiceArgs ("--logs":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceLogs id }
    parseServiceArgs ("--logs":[]) _ = Left "Error: --logs requires a service ID"
    parseServiceArgs ("--tail":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceTail id }
    parseServiceArgs ("--tail":[]) _ = Left "Error: --tail requires a service ID"
    parseServiceArgs ("--freeze":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceSleep id }
    parseServiceArgs ("--unfreeze":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceWake id }
    parseServiceArgs ("--destroy":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceDestroy id }
    parseServiceArgs ("--lock":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceLock id }
    parseServiceArgs ("--lock":[]) _ = Left "Error: --lock requires a service ID"
    parseServiceArgs ("--unlock":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceUnlock id }
    parseServiceArgs ("--unlock":[]) _ = Left "Error: --unlock requires a service ID"
    parseServiceArgs ("--resize":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceResize id }
    parseServiceArgs ("--redeploy":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceRedeploy id }
    parseServiceArgs ("--snapshot":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceSnapshot id }
    parseServiceArgs ("--restore":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceRestore id }
    parseServiceArgs ("--unfreeze-on-demand":rest) opts = parseServiceArgs rest opts { svcUnfreezeOnDemand = True }
    parseServiceArgs ("--set-unfreeze-on-demand":id:val:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) =
      case map toLower val of
        "true" -> parseServiceArgs rest opts { svcAction = ServiceSetUnfreezeOnDemand id True }
        "1" -> parseServiceArgs rest opts { svcAction = ServiceSetUnfreezeOnDemand id True }
        "false" -> parseServiceArgs rest opts { svcAction = ServiceSetUnfreezeOnDemand id False }
        "0" -> parseServiceArgs rest opts { svcAction = ServiceSetUnfreezeOnDemand id False }
        _ -> Left $ "Error: --set-unfreeze-on-demand requires true or false, got: " ++ val
    parseServiceArgs ("--set-unfreeze-on-demand":_) _ = Left "Error: --set-unfreeze-on-demand requires <service_id> <true|false>"
    parseServiceArgs ("--show-freeze-page":id:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) = parseServiceArgs rest opts { svcAction = ServiceSetShowFreezePage id True }
    parseServiceArgs ("--show-freeze-page":_) _ = Left "Error: --show-freeze-page requires a service ID"
    parseServiceArgs ("--no-show-freeze-page":id:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) = parseServiceArgs rest opts { svcAction = ServiceSetShowFreezePage id False }
    parseServiceArgs ("--no-show-freeze-page":_) _ = Left "Error: --no-show-freeze-page requires a service ID"
    parseServiceArgs ("--auto-unfreeze":id:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) = parseServiceArgs rest opts { svcAction = ServiceSetUnfreezeOnDemand id True }
    parseServiceArgs ("--auto-unfreeze":_) _ = Left "Error: --auto-unfreeze requires a service ID"
    parseServiceArgs ("--no-auto-unfreeze":id:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) = parseServiceArgs rest opts { svcAction = ServiceSetUnfreezeOnDemand id False }
    parseServiceArgs ("--no-auto-unfreeze":_) _ = Left "Error: --no-auto-unfreeze requires a service ID"
    parseServiceArgs ("--add-domain":id:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) = parseServiceArgs rest opts { svcAction = ServiceAddDomain id }
    parseServiceArgs ("--add-domain":_) _ = Left "Error: --add-domain requires a service ID"
    parseServiceArgs ("--remove-domain":id:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) = parseServiceArgs rest opts { svcAction = ServiceRemoveDomain id }
    parseServiceArgs ("--remove-domain":_) _ = Left "Error: --remove-domain requires a service ID"
    parseServiceArgs ("--set-domains":id:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) = parseServiceArgs rest opts { svcAction = ServiceSetDomains id }
    parseServiceArgs ("--set-domains":_) _ = Left "Error: --set-domains requires a service ID"
    parseServiceArgs ("--fork":id:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) =
          if isForkOrCronAction (svcAction opts)
            then Left "Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified"
            else case checkResourceId id of
              Left err -> Left err
              Right validId -> parseServiceArgs rest opts { svcAction = ServiceFork validId }
    parseServiceArgs ("--fork":_) _ = Left "Error: --fork requires a service ID"
    parseServiceArgs ("--cron":id:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) =
          if isForkOrCronAction (svcAction opts)
            then Left "Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified"
            else case checkResourceId id of
              Left err -> Left err
              Right validId -> parseServiceArgs rest opts { svcAction = ServiceCronGet validId }
    parseServiceArgs ("--cron":_) _ = Left "Error: --cron requires a service ID"
    parseServiceArgs ("--cron-set":id:sched:cmd:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) =
          if isForkOrCronAction (svcAction opts)
            then Left "Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified"
            else if null (trimWs sched)
              then Left "Error: --cron-set schedule must not be empty"
              else if null (trimWs cmd)
                then Left "Error: --cron-set command must not be empty"
                else case checkResourceId id of
                  Left err -> Left err
                  Right validId -> parseServiceArgs rest opts { svcAction = ServiceCronSet validId sched cmd }
    parseServiceArgs ("--cron-set":_) _ = Left "Error: --cron-set requires <service_id> <schedule> <command>"
    parseServiceArgs ("--cron-sync":id:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) =
          if isForkOrCronAction (svcAction opts)
            then Left "Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified"
            else case checkResourceId id of
              Left err -> Left err
              Right validId -> parseServiceArgs rest opts { svcAction = ServiceCronSync validId }
    parseServiceArgs ("--cron-sync":_) _ = Left "Error: --cron-sync requires a service ID"
    parseServiceArgs ("--cron-clear":id:rest) opts
      | not (null id) && not ("-" `isPrefixOf` id) =
          if isForkOrCronAction (svcAction opts)
            then Left "Error: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified"
            else case checkResourceId id of
              Left err -> Left err
              Right validId -> parseServiceArgs rest opts { svcAction = ServiceCronClear validId }
    parseServiceArgs ("--cron-clear":_) _ = Left "Error: --cron-clear requires a service ID"
    parseServiceArgs ("--max-unattended":v:rest) opts
      | not (null v) && all isDigit v = case reads v :: [(Int, String)] of
          [(n, "")] | n >= 1 && n <= 100 -> parseServiceArgs rest opts { svcMaxUnattended = Just n }
          _ -> Left $ "Error: --max-unattended requires an integer 1-100, got: " ++ v
      | otherwise = Left $ "Error: --max-unattended requires an integer 1-100, got: " ++ v
    parseServiceArgs ("--max-unattended":[]) _ = Left "Error: --max-unattended requires an integer 1-100"
    parseServiceArgs ("--no-start":rest) opts = parseServiceArgs rest opts { svcNoStart = True }
    parseServiceArgs ("--json":rest) opts = parseServiceArgs rest opts { svcJson = True }
    parseServiceArgs ("--execute":id:"--command":cmd:rest) opts = parseServiceArgs rest opts { svcAction = ServiceExecute id cmd }
    parseServiceArgs ("--dump-bootstrap":id:file:rest) opts
      | not (null file) && not ("-" `isPrefixOf` file) = parseServiceArgs rest opts { svcAction = ServiceDumpBootstrap id (Just file) }
    parseServiceArgs ("--dump-bootstrap":id:rest) opts = parseServiceArgs rest opts { svcAction = ServiceDumpBootstrap id Nothing }
    parseServiceArgs ("--dump-file":file:rest) opts
      | not (null file) && not ("-" `isPrefixOf` file) = parseServiceArgs rest opts { svcDumpFile = Just file }
    parseServiceArgs ("--dump-file":_) _ = Left "Error: --dump-file requires a file path"
    parseServiceArgs ("env":action:target:rest) opts = parseServiceArgs rest opts { svcAction = ServiceEnv action (Just target) }
    parseServiceArgs ("env":action:rest) opts = parseServiceArgs rest opts { svcAction = ServiceEnv action Nothing }
    parseServiceArgs ("--name":n:rest) opts = parseServiceArgs rest opts { svcName = Just n }
    parseServiceArgs ("--ports":p:rest) opts = parseServiceArgs rest opts { svcPorts = Just p }
    parseServiceArgs ("--type":t:rest) opts = parseServiceArgs rest opts { svcType = Just t }
    parseServiceArgs ("--domains":d:rest) opts = parseServiceArgs rest opts { svcDomains = Just d }
    parseServiceArgs ("--domains":[]) _ = Left "Error: --domains requires a value"
    parseServiceArgs ("--bootstrap":b:rest) opts = parseServiceArgs rest opts { svcBootstrap = Just b }
    parseServiceArgs ("--bootstrap-file":f:rest) opts = parseServiceArgs rest opts { svcBootstrapFile = Just f }
    parseServiceArgs ("--snapshot-name":n:rest) opts = parseServiceArgs rest opts { svcSnapshotName = Just n }
    parseServiceArgs ("--from":f:rest) opts = parseServiceArgs rest opts { svcSnapshotFrom = Just f }
    parseServiceArgs ("--hot":rest) opts = parseServiceArgs rest opts { svcHot = True }
    parseServiceArgs ("-n":net:rest) opts = parseServiceArgs rest opts { svcNetwork = Just net }
    parseServiceArgs ("--network":net:rest) opts = parseServiceArgs rest opts { svcNetwork = Just net }
    parseServiceArgs ("-v":v:rest) opts = case reads v :: [(Int, String)] of
      [(n, "")] | n >= 1 && n <= 8 -> parseServiceArgs rest opts { svcVcpu = Just n }
      _ -> Left $ "Error: -v requires an integer 1-8, got: " ++ v
    parseServiceArgs ("-v":[]) _ = Left "Error: -v requires an integer 1-8"
    parseServiceArgs ("--vcpu":v:rest) opts = case reads v :: [(Int, String)] of
      [(n, "")] | n >= 1 && n <= 8 -> parseServiceArgs rest opts { svcVcpu = Just n }
      _ -> Left $ "Error: --vcpu requires an integer 1-8, got: " ++ v
    parseServiceArgs ("--vcpu":[]) _ = Left "Error: --vcpu requires an integer 1-8"
    parseServiceArgs ("-f":f:rest) opts = parseServiceArgs rest opts { svcFiles = svcFiles opts ++ [(f, False)] }
    parseServiceArgs ("-f":[]) _ = Left "Error: -f requires a file path"
    parseServiceArgs ("--file":f:rest) opts = parseServiceArgs rest opts { svcFiles = svcFiles opts ++ [(f, False)] }
    parseServiceArgs ("--file":[]) _ = Left "Error: --file requires a file path"
    parseServiceArgs ("-F":f:rest) opts = parseServiceArgs rest opts { svcFiles = svcFiles opts ++ [(f, True)] }
    parseServiceArgs ("-F":[]) _ = Left "Error: -F requires a file path"
    parseServiceArgs ("--file-path":f:rest) opts = parseServiceArgs rest opts { svcFiles = svcFiles opts ++ [(f, True)] }
    parseServiceArgs ("--file-path":[]) _ = Left "Error: --file-path requires a file path"
    parseServiceArgs ("-e":kv:rest) opts =
      let (k, v) = span (/= '=') kv
      in parseServiceArgs rest opts { svcEnvs = svcEnvs opts ++ [(k, drop 1 v)] }
    parseServiceArgs ("--env":kv:rest) opts =
      let (k, v) = span (/= '=') kv
      in parseServiceArgs rest opts { svcEnvs = svcEnvs opts ++ [(k, drop 1 v)] }
    parseServiceArgs ("--env-file":f:rest) opts = parseServiceArgs rest opts { svcEnvFile = Just f }
    parseServiceArgs (_:rest) opts = parseServiceArgs rest opts

parseExecute :: [String] -> IO Command
parseExecute args =
  case parseExecArgs args defaultExecOpts of
    Right (Just opts) -> return $ Execute opts
    Right Nothing -> return Help
    Left (code, msg) -> do
      hPutStrLn stderr $ red ++ msg ++ reset
      exitWith (ExitFailure code)
  where
    defaultExecOpts = ExecuteOpts "" [] [] False Nothing Nothing Nothing
    valueFlags = ["-e", "--env", "-f", "--file", "-F", "--file-path", "-o", "--output", "-n", "--network", "-v", "--vcpu"]
    parseExecArgs :: [String] -> ExecuteOpts -> Either (Int, String) (Maybe ExecuteOpts)
    parseExecArgs [] opts = Right (if null (exFile opts) then Nothing else Just opts)
    parseExecArgs [flag] _
      | flag `elem` valueFlags = Left (2, "Error: " ++ flag ++ " requires a value")
    parseExecArgs (flag:val:rest) opts
      | flag == "-e" || flag == "--env" = parseExecArgs rest opts { exEnv = parseEnv val : exEnv opts }
      | flag == "-f" || flag == "--file" = parseExecArgs rest opts { exFiles = exFiles opts ++ [(val, False)] }
      | flag == "-F" || flag == "--file-path" = parseExecArgs rest opts { exFiles = exFiles opts ++ [(val, True)] }
      | flag == "-o" || flag == "--output" = parseExecArgs rest opts { exOutDir = Just val }
      | flag == "-n" || flag == "--network" = parseExecArgs rest opts { exNetwork = Just val }
      | flag == "-v" || flag == "--vcpu" = case reads val :: [(Int, String)] of
          [(n, "")] | n >= 1 && n <= 8 -> parseExecArgs rest opts { exVcpu = Just n }
          _ -> Left (2, "Error: " ++ flag ++ " requires an integer 1-8, got: " ++ val)
    parseExecArgs (arg:rest) opts
      | "-a" == arg || arg == "--artifacts" = parseExecArgs rest opts { exArtifacts = True }
      | "-" `isPrefixOf` arg = Left (1, "Unknown option: " ++ arg)
      | null (exFile opts) = parseExecArgs rest opts { exFile = arg }
      | otherwise = parseExecArgs rest opts
    parseEnv kv =
      let (k, v) = span (/= '=') kv
      in (k, drop 1 v)

-- ============================================================================
-- Library API
-- ============================================================================

-- SDK Version
sdkVersion :: String
sdkVersion = "4.4.0"

-- | Return the SDK version
version :: String
version = sdkVersion

-- | Check API health
healthCheck :: IO Bool
healthCheck = do
  (exitCode, stdout, _) <- readProcessWithExitCode "curl"
    ["-s", "--connect-timeout", "10", "--max-time", "10",
     "-o", "/dev/null", "-w", "%{http_code}", apiBase ++ "/health"] ""
  return $ filter isDigit stdout == "200"

-- | Generate HMAC-SHA256 signature for a message
hmacSign :: String -> String -> String
hmacSign = hmacSha256

-- | Detect language from filename extension
detectLanguage :: String -> Maybe String
detectLanguage = langForFile

-- | Get list of supported languages (list of strings)
getLanguages :: IO [String]
getLanguages = do
  cached <- loadLanguagesCache
  case cached of
    Just languages -> return languages
    Nothing -> do
      apiKey <- getApiKey
      (_, stdout, _) <- curlGet apiKey (apiBase ++ "/languages")
      let languages = maybe [] id (extractJsonArray stdout "languages")
      when (not (null languages)) $ saveLanguagesCache languages
      return languages

-- | Execute code synchronously
execute :: String -> String -> IO (Either String (Bool, String, String, Int))
execute = executeWithOs Nothing

-- | Execute code synchronously on a target OS (Just "linux" | Just "freebsd", Nothing = API default)
executeWithOs :: Maybe String -> String -> String -> IO (Either String (Bool, String, String, Int))
executeWithOs targetOs language code = do
  osJson <- osJsonFor targetOs
  apiKey <- getApiKey
  let json = "{\"language\":\"" ++ escapeJSON language ++ "\",\"code\":\"" ++ escapeJSON code ++ "\"" ++ osJson ++ "}"
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/execute") json
  case exitCode of
    ExitSuccess ->
      let success = case extractJsonString stdout "exit_code" of
            Just "0" -> True
            _ -> False
          stdoutVal = maybe "" id (extractJsonString stdout "stdout")
          stderrVal = maybe "" id (extractJsonString stdout "stderr")
          exitCodeVal = case extractJsonString stdout "exit_code" of
            Just s -> read (filter isDigit s) :: Int
            _ -> 0
      in return $ Right (success, stdoutVal, stderrVal, exitCodeVal)
    _ -> return $ Left "Execution failed"

-- | Execute code asynchronously, returning a job ID
executeAsync :: String -> String -> IO (Maybe String)
executeAsync = executeAsyncWithOs Nothing

-- | Execute code asynchronously on a target OS, returning a job ID
executeAsyncWithOs :: Maybe String -> String -> String -> IO (Maybe String)
executeAsyncWithOs targetOs language code = do
  osJson <- osJsonFor targetOs
  apiKey <- getApiKey
  let json = "{\"language\":\"" ++ escapeJSON language ++ "\",\"code\":\"" ++ escapeJSON code ++ "\"" ++ osJson ++ "}"
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/execute/async") json
  case exitCode of
    ExitSuccess -> return $ extractJsonString stdout "job_id"
    _ -> return Nothing

-- | Get job status
getJob :: String -> IO (Maybe (String, String))
getJob jobId = do
  apiKey <- getApiKey
  (exitCode, stdout, _) <- curlGet apiKey (apiBase ++ "/jobs/" ++ validateResourceId jobId)
  case exitCode of
    ExitSuccess ->
      let status = maybe "unknown" id (extractJsonString stdout "status")
          language = maybe "" id (extractJsonString stdout "language")
      in return $ Just (status, language)
    _ -> return Nothing

-- | Wait for job completion
waitJob :: String -> IO (Either String (Bool, String, String, Int))
waitJob jobId = waitJobLoop jobId 0 100
  where
    pollDelays = [300, 450, 700, 900, 650, 1600, 2000]
    terminalStates = ["completed", "failed", "timeout", "cancelled"]

    waitJobLoop jid pollCount maxPolls
      | pollCount >= maxPolls = return $ Left "Max polls exceeded"
      | otherwise = do
          let delayIdx = min pollCount (length pollDelays - 1)
          let delayMs = pollDelays !! delayIdx
          threadDelay (delayMs * 1000)  -- threadDelay takes microseconds

          result <- getJob jid
          case result of
            Just (status, _) | status `elem` terminalStates -> do
              apiKey <- getApiKey
              (_, body, _) <- curlGet apiKey (apiBase ++ "/jobs/" ++ validateResourceId jid)
              let parsed = fmap unwrapJobResult (parseLogJson body)
                  stdoutVal = case parsed >>= jsonObjStr "stdout" of
                    Just s -> s
                    Nothing -> maybe "" id (extractJsonString body "stdout")
                  stderrVal = case parsed >>= jsonObjStr "stderr" of
                    Just s -> s
                    Nothing -> maybe "" id (extractJsonString body "stderr")
                  rawExit = case parsed >>= jsonObjField "exit_code" >>= ljInt of
                    Just c -> Just c
                    Nothing -> case extractJsonString body "exit_code" of
                      Just s -> case reads s :: [(Int, String)] of
                        [(c, "")] -> Just c
                        _ -> Nothing
                      Nothing -> Nothing
                  jobStatus = maybe status id (parsed >>= jsonObjStr "status")
                  exitCodeVal
                    | jobStatus /= "completed" = case rawExit of
                        Just c | c /= 0 -> c
                        _ -> 1
                    | otherwise = maybe 0 id rawExit
                  success = jobStatus == "completed" && exitCodeVal == 0
              return $ Right (success, stdoutVal, stderrVal, exitCodeVal)
            _ -> waitJobLoop jid (pollCount + 1) maxPolls

-- | Cancel a running job
cancelJob :: String -> IO Bool
cancelJob jobId = do
  apiKey <- getApiKey
  (exitCode, stdout, _) <- curlDelete apiKey (apiBase ++ "/jobs/" ++ validateResourceId jobId)
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | List all active jobs
listJobs :: IO String
listJobs = do
  apiKey <- getApiKey
  (_, stdout, _) <- curlGet apiKey (apiBase ++ "/jobs")
  return stdout

-- | List all sessions
sessionList :: IO String
sessionList = do
  apiKey <- getApiKey
  (_, stdout, _) <- curlGet apiKey (apiBase ++ "/sessions")
  return stdout

-- | Get session details
sessionGet :: String -> IO String
sessionGet sessionId = do
  apiKey <- getApiKey
  (_, stdout, _) <- curlGet apiKey (apiBase ++ "/sessions/" ++ validateResourceId sessionId)
  return stdout

-- | Create a new session
sessionCreate :: Maybe String -> Maybe String -> IO (Maybe String)
sessionCreate = sessionCreateWithOs Nothing

-- | Create a new session on a target OS
sessionCreateWithOs :: Maybe String -> Maybe String -> Maybe String -> IO (Maybe String)
sessionCreateWithOs targetOs shell network = sessionCreateWithOptions targetOs shell network Nothing

-- | Create a new session with optional OS, shell, network, and multiplexer ("tmux" or "screen")
sessionCreateWithOptions :: Maybe String -> Maybe String -> Maybe String -> Maybe String -> IO (Maybe String)
sessionCreateWithOptions targetOs shell network multiplexer = do
  osJson <- osJsonFor targetOs
  apiKey <- getApiKey
  let shellVal = maybe "bash" id shell
  let networkJson = maybe "" (\n -> ",\"network_mode\":\"" ++ escapeJSON n ++ "\"") network
  let multiplexerJson = case multiplexer of
        Just m | not (null m) -> ",\"multiplexer\":\"" ++ escapeJSON m ++ "\""
        _ -> ""
  let json = "{\"shell\":\"" ++ escapeJSON shellVal ++ "\"" ++ networkJson ++ multiplexerJson ++ osJson ++ "}"
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/sessions") json
  return $ maybe (extractJsonString stdout "id") Just (extractJsonString stdout "session_id")

-- | Destroy a session
sessionDestroy :: String -> IO Bool
sessionDestroy sessionId = do
  apiKey <- getApiKey
  (exitCode, stdout, _) <- curlDelete apiKey (apiBase ++ "/sessions/" ++ validateResourceId sessionId)
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Freeze a session
sessionFreeze :: String -> IO Bool
sessionFreeze sessionId = do
  apiKey <- getApiKey
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/sessions/" ++ validateResourceId sessionId ++ "/freeze") "{}"
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Unfreeze a session
sessionUnfreeze :: String -> IO Bool
sessionUnfreeze sessionId = do
  apiKey <- getApiKey
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/sessions/" ++ validateResourceId sessionId ++ "/unfreeze") "{}"
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Boost session resources
sessionBoost :: String -> Int -> IO Bool
sessionBoost sessionId vcpu = do
  apiKey <- getApiKey
  let json = "{\"vcpu\":" ++ show vcpu ++ "}"
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/sessions/" ++ validateResourceId sessionId ++ "/boost") json
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Unboost session (reset to default resources)
sessionUnboost :: String -> IO Bool
sessionUnboost sessionId = do
  apiKey <- getApiKey
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/sessions/" ++ validateResourceId sessionId ++ "/unboost") "{}"
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Execute a command in a session
sessionExecute :: String -> String -> IO String
sessionExecute sessionId command = do
  apiKey <- getApiKey
  let json = "{\"language\":\"bash\",\"code\":\"" ++ escapeJSON command ++ "\"}"
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/sessions/" ++ validateResourceId sessionId ++ "/execute") json
  let parsed = parseLogJson stdout
  case (parsed >>= jsonObjStr "job_id", parsed >>= jsonObjField "stdout") of
    -- HTTP 202: handed off to a background job; poll GET /jobs/:id to terminal
    (Just jid, Nothing) -> do
      polled <- pollServiceJobRaw apiKey jid
      case polled of
        Left err -> ioError (userError ("sessionExecute: " ++ err))
        Right (_, raw) -> return raw
    _ -> return stdout

-- | List all services
serviceList :: IO String
serviceList = do
  apiKey <- getApiKey
  (_, stdout, _) <- curlGet apiKey (apiBase ++ "/services")
  return stdout

-- | Get service details
serviceGet :: String -> IO String
serviceGet serviceId = do
  apiKey <- getApiKey
  (_, stdout, _) <- curlGet apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId)
  return stdout

-- | Create a new service
serviceCreate :: String -> Maybe String -> Maybe String -> Maybe String -> IO (Maybe String)
serviceCreate = serviceCreateWithOs Nothing

-- | Create a new service on a target OS
serviceCreateWithOs :: Maybe String -> String -> Maybe String -> Maybe String -> Maybe String -> IO (Maybe String)
serviceCreateWithOs targetOs name ports bootstrap network = do
  osJson <- osJsonFor targetOs
  apiKey <- getApiKey
  let portsJson = maybe "" (\p -> ",\"ports\":[" ++ portsCsv p ++ "]") ports
  let bootstrapJson = maybe "" (\b -> ",\"bootstrap\":\"" ++ escapeJSON b ++ "\"") bootstrap
  let networkJson = maybe "" (\n -> ",\"network_mode\":\"" ++ escapeJSON n ++ "\"") network
  let json = "{\"name\":\"" ++ escapeJSON name ++ "\"" ++ portsJson ++ bootstrapJson ++ networkJson ++ osJson ++ "}"
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/services") json
  return $ maybe (extractJsonString stdout "id") Just (extractJsonString stdout "service_id")

-- | Destroy a service
serviceDestroy :: String -> IO Bool
serviceDestroy serviceId = do
  result <- curlDeleteWithSudo "" (apiBase ++ "/services/" ++ validateResourceId serviceId)
  case result of
    SudoSuccess _ -> return True
    _ -> return False

-- | Freeze a service
serviceFreeze :: String -> IO Bool
serviceFreeze serviceId = do
  apiKey <- getApiKey
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId ++ "/freeze") "{}"
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Unfreeze a service
serviceUnfreeze :: String -> IO Bool
serviceUnfreeze serviceId = do
  apiKey <- getApiKey
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId ++ "/unfreeze") "{}"
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Lock a service
serviceLock :: String -> IO Bool
serviceLock serviceId = do
  apiKey <- getApiKey
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId ++ "/lock") "{}"
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Unlock a service
serviceUnlock :: String -> IO Bool
serviceUnlock serviceId = do
  result <- curlPostWithSudo "" (apiBase ++ "/services/" ++ validateResourceId serviceId ++ "/unlock") "{}"
  case result of
    SudoSuccess _ -> return True
    _ -> return False

-- | Set unfreeze-on-demand for a service
serviceSetUnfreezeOnDemand :: String -> Bool -> IO Bool
serviceSetUnfreezeOnDemand serviceId enabled = do
  apiKey <- getApiKey
  let enabledStr = if enabled then "true" else "false"
  let json = "{\"unfreeze_on_demand\":" ++ enabledStr ++ "}"
  (exitCode, stdout, _) <- curlPatch apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId) json
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Set show-freeze-page for a service
serviceSetShowFreezePage :: String -> Bool -> IO Bool
serviceSetShowFreezePage serviceId enabled = do
  apiKey <- getApiKey
  let enabledStr = if enabled then "true" else "false"
  let json = "{\"show_freeze_page\":" ++ enabledStr ++ "}"
  (exitCode, stdout, _) <- curlPatch apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId) json
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Validate comma-separated ports for fork (rejects empty tokens, non-digits, out-of-range 1..65535)
validateForkPorts :: String -> Either String String
validateForkPorts raw
  | not (null toks) && all validPort toks = Right $ intercalate "," (map (show . (read :: String -> Int)) toks)
  | otherwise = Left $ "Error: invalid --ports value '" ++ raw ++ "' (expected comma-separated integers 1-65535)"
  where
    toks = map trimWs (splitComma raw)
    trimWs = reverse . dropWhile (`elem` " \t\r\n") . reverse . dropWhile (`elem` " \t\r\n")
    splitComma str = case break (== ',') str of
      (a, ',' : rest) -> a : splitComma rest
      (a, _) -> [a]
    validPort t = not (null t) && length t <= 5 && all isDigit t
                  && let n = read t :: Int in n >= 1 && n <= 65535

-- | Fork an existing service (POST /services/:id/fork)
serviceFork :: String -> Maybe String -> Maybe String -> Maybe Int -> Maybe String -> Maybe Bool -> IO String
serviceFork serviceId mName mPorts mVcpu mNetwork mStart = do
  let sid = validateResourceId serviceId
  length sid `seq` return ()
  portsPart <- case mPorts of
    Nothing -> return Nothing
    Just p -> case validateForkPorts p of
      Left err -> ioError (userError err)
      Right csv -> return $ Just ("\"ports\":[" ++ csv ++ "]")
  vcpuPart <- case mVcpu of
    Nothing -> return Nothing
    Just v
      | v >= 1 && v <= 8 -> return $ Just ("\"vcpu\":" ++ show v)
      | otherwise -> ioError (userError $ "invalid vcpu " ++ show v ++ " (expected integer 1-8)")
  networkPart <- case mNetwork of
    Nothing -> return Nothing
    Just "" -> return Nothing
    Just n
      | n == "zerotrust" || n == "semitrusted" -> return $ Just ("\"network_mode\":\"" ++ n ++ "\"")
      | otherwise -> ioError (userError $ "invalid network_mode " ++ show n ++ " (expected zerotrust or semitrusted)")
  let namePart = case mName of
        Just n | not (null n) -> Just ("\"name\":\"" ++ escapeJSON n ++ "\"")
        _ -> Nothing
  let startPart = fmap (\b -> "\"start\":" ++ (if b then "true" else "false")) mStart
  let json = "{" ++ intercalate "," (catMaybes [namePart, portsPart, vcpuPart, networkPart, startPart]) ++ "}"
  apiKey <- getApiKey
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/services/" ++ sid ++ "/fork") json
  return stdout

-- | Validate max_unattended parameter (1..100)
validateMaxUnattended :: Maybe Int -> IO (Maybe String)
validateMaxUnattended Nothing = return Nothing
validateMaxUnattended (Just n)
  | n >= 1 && n <= 100 = return $ Just ("\"max_unattended\":" ++ show n)
  | otherwise = ioError (userError $ "invalid max_unattended " ++ show n ++ " (expected integer 1-100)")

-- | Get service cron configuration (GET /services/:id/cron)
serviceCronGet :: String -> IO String
serviceCronGet serviceId = do
  let sid = validateResourceId serviceId
  length sid `seq` return ()
  apiKey <- getApiKey
  (_, stdout, _) <- curlGet apiKey (apiBase ++ "/services/" ++ sid ++ "/cron")
  return stdout

-- | Set service cron entry (PUT /services/:id/cron)
serviceCronSet :: String -> String -> String -> Maybe Int -> IO String
serviceCronSet serviceId schedule command mMaxUnattended = do
  let sid = validateResourceId serviceId
  length sid `seq` return ()
  let trimWs = reverse . dropWhile (`elem` " \t\r\n") . reverse . dropWhile (`elem` " \t\r\n")
  when (null (trimWs schedule)) $ ioError (userError "cron schedule must not be empty")
  when (null (trimWs command)) $ ioError (userError "cron command must not be empty")
  maxPart <- validateMaxUnattended mMaxUnattended
  let entryJson = "{\"schedule\":\"" ++ escapeJSON schedule ++ "\",\"command\":\"" ++ escapeJSON command ++ "\"}"
  let entriesPart = "\"entries\":[" ++ entryJson ++ "]"
  let json = "{" ++ intercalate "," (entriesPart : catMaybes [maxPart]) ++ "}"
  apiKey <- getApiKey
  (_, stdout, _) <- curlPutJson apiKey (apiBase ++ "/services/" ++ sid ++ "/cron") json
  return stdout

-- | Sync service crontab (PUT /services/:id/cron)
serviceCronSync :: String -> Maybe Int -> IO String
serviceCronSync serviceId mMaxUnattended = do
  let sid = validateResourceId serviceId
  length sid `seq` return ()
  maxPart <- validateMaxUnattended mMaxUnattended
  let syncPart = "\"sync_crontab\":true"
  let json = "{" ++ intercalate "," (syncPart : catMaybes [maxPart]) ++ "}"
  apiKey <- getApiKey
  (_, stdout, _) <- curlPutJson apiKey (apiBase ++ "/services/" ++ sid ++ "/cron") json
  return stdout

-- | Clear service cron configuration (DELETE /services/:id/cron)
serviceCronClear :: String -> IO String
serviceCronClear serviceId = do
  let sid = validateResourceId serviceId
  length sid `seq` return ()
  apiKey <- getApiKey
  (_, stdout, _) <- curlDelete apiKey (apiBase ++ "/services/" ++ sid ++ "/cron")
  return stdout

-- | Print concise human-readable summary of cron response JSON
printCronSummary :: String -> String -> IO ()
printCronSummary header resp = do
  unless (null header) $ putStrLn $ green ++ header ++ reset
  case parseLogJson resp of
    Just obj -> do
      case jsonObjField "max_unattended" obj of
        Just (LJNum n) -> putStrLn $ "Max unattended: " ++ n
        _ -> return ()
      case jsonObjField "entries" obj of
        Just (LJArr []) -> putStrLn "No cron entries configured"
        Just (LJArr xs) -> forM_ xs $ \e -> do
          let sched = maybe "" id (jsonObjStr "schedule" e)
              cmd = maybe "" id (jsonObjStr "command" e)
          putStrLn $ "  " ++ sched ++ "  " ++ cmd
        _ -> when (null header) $ putStrLn resp
    Nothing -> when (null header && not (null resp)) $ putStrLn resp

-- | Redeploy a service
serviceRedeploy :: String -> Maybe String -> IO Bool
serviceRedeploy serviceId bootstrap = do
  apiKey <- getApiKey
  let bootstrapJson = maybe "" (\b -> "\"bootstrap\":\"" ++ escapeJSON b ++ "\"") bootstrap
  let json = "{" ++ bootstrapJson ++ "}"
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId ++ "/redeploy") json
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Get service logs
serviceLogs :: String -> Bool -> IO String
serviceLogs serviceId allLogs = do
  apiKey <- getApiKey
  let endpoint = if allLogs
        then "/services/" ++ validateResourceId serviceId ++ "/logs?all=true"
        else "/services/" ++ validateResourceId serviceId ++ "/logs"
  (_, stdout, _) <- curlGet apiKey (apiBase ++ endpoint)
  return stdout

-- | Execute a command in a service
serviceExecute :: String -> String -> IO String
serviceExecute serviceId command = do
  apiKey <- getApiKey
  let json = "{\"command\":\"" ++ escapeJSON command ++ "\"}"
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId ++ "/execute") json
  let parsed = parseLogJson stdout
  case (parsed >>= jsonObjStr "job_id", parsed >>= jsonObjField "stdout") of
    -- HTTP 202: handed off to a background job; poll GET /jobs/:id to terminal
    (Just jid, Nothing) -> do
      polled <- pollServiceJobRaw apiKey jid
      case polled of
        Left err -> ioError (userError ("serviceExecute: " ++ err))
        Right (_, raw) -> return raw
    _ -> return stdout

-- | Resize a service
serviceResize :: String -> Int -> IO Bool
serviceResize serviceId vcpu = do
  apiKey <- getApiKey
  let json = "{\"vcpu\":" ++ show vcpu ++ "}"
  (exitCode, stdout, _) <- curlPatch apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId) json
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | List all snapshots
snapshotList :: IO String
snapshotList = do
  apiKey <- getApiKey
  (_, stdout, _) <- curlGet apiKey (apiBase ++ "/snapshots")
  return stdout

-- | Get snapshot details
snapshotGet :: String -> IO String
snapshotGet snapshotId = do
  apiKey <- getApiKey
  (_, stdout, _) <- curlGet apiKey (apiBase ++ "/snapshots/" ++ validateResourceId snapshotId)
  return stdout

-- | Create a snapshot of a session
snapshotSession :: String -> Maybe String -> Bool -> IO (Maybe String)
snapshotSession sessionId name hot = do
  apiKey <- getApiKey
  let nameJson = maybe "" (\n -> "\"name\":\"" ++ escapeJSON n ++ "\",") name
  let hotJson = if hot then "\"hot\":true" else "\"hot\":false"
  let json = "{" ++ nameJson ++ hotJson ++ "}"
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/sessions/" ++ validateResourceId sessionId ++ "/snapshot") json
  return $ extractJsonString stdout "id"

-- | Create a snapshot of a service
snapshotService :: String -> Maybe String -> Bool -> IO (Maybe String)
snapshotService serviceId name hot = do
  apiKey <- getApiKey
  let nameJson = maybe "" (\n -> "\"name\":\"" ++ escapeJSON n ++ "\",") name
  let hotJson = if hot then "\"hot\":true" else "\"hot\":false"
  let json = "{" ++ nameJson ++ hotJson ++ "}"
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId ++ "/snapshot") json
  return $ extractJsonString stdout "id"

-- | Restore from a snapshot
snapshotRestore :: String -> IO (Maybe String)
snapshotRestore snapshotId = do
  apiKey <- getApiKey
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/snapshots/" ++ validateResourceId snapshotId ++ "/restore") "{}"
  return $ extractJsonString stdout "id"

-- | Delete a snapshot
snapshotDelete :: String -> IO Bool
snapshotDelete snapshotId = do
  result <- curlDeleteWithSudo "" (apiBase ++ "/snapshots/" ++ validateResourceId snapshotId)
  case result of
    SudoSuccess _ -> return True
    _ -> return False

-- | Lock a snapshot
snapshotLock :: String -> IO Bool
snapshotLock snapshotId = do
  apiKey <- getApiKey
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/snapshots/" ++ validateResourceId snapshotId ++ "/lock") "{}"
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Unlock a snapshot
snapshotUnlock :: String -> IO Bool
snapshotUnlock snapshotId = do
  result <- curlPostWithSudo "" (apiBase ++ "/snapshots/" ++ validateResourceId snapshotId ++ "/unlock") "{}"
  case result of
    SudoSuccess _ -> return True
    _ -> return False

-- | Clone a snapshot to create a new session or service
snapshotClone :: String -> String -> Maybe String -> Maybe String -> Maybe String -> IO (Maybe String)
snapshotClone snapshotId cloneType name ports shell = do
  apiKey <- getApiKey
  let typeJson = "\"type\":\"" ++ escapeJSON cloneType ++ "\""
  let nameJson = maybe "" (\n -> ",\"name\":\"" ++ escapeJSON n ++ "\"") name
  let portsJson = maybe "" (\p -> ",\"ports\":[" ++ portsCsv p ++ "]") ports
  let shellJson = maybe "" (\s -> ",\"shell\":\"" ++ escapeJSON s ++ "\"") shell
  let json = "{" ++ typeJson ++ nameJson ++ portsJson ++ shellJson ++ "}"
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/snapshots/" ++ validateResourceId snapshotId ++ "/clone") json
  return $ maybe (maybe (extractJsonString stdout "id") Just (extractJsonString stdout "session_id")) Just (extractJsonString stdout "service_id")

-- | List images
imageList :: Maybe String -> IO String
imageList filter' = do
  apiKey <- getApiKey
  endpoint <- case filter' of
    Just f | not (null f) ->
      if f `elem` ["owned", "shared", "public"]
        then return ("/images/" ++ f)
        else throwIO (userError ("invalid image filter " ++ show f ++ ": must be one of owned, shared, public"))
    _ -> return "/images"
  (_, stdout, _) <- curlGet apiKey (apiBase ++ endpoint)
  return stdout

-- | Get image details
imageGet :: String -> IO String
imageGet imageId = do
  apiKey <- getApiKey
  (_, stdout, _) <- curlGet apiKey (apiBase ++ "/images/" ++ validateResourceId imageId)
  return stdout

-- | Publish an image
imagePublish :: String -> String -> Maybe String -> Maybe String -> IO (Maybe String)
imagePublish sourceType sourceId name description = do
  apiKey <- getApiKey
  let nameJson = maybe "" (\n -> ",\"name\":\"" ++ escapeJSON n ++ "\"") name
  let descJson = maybe "" (\d -> ",\"description\":\"" ++ escapeJSON d ++ "\"") description
  let json = "{\"source_type\":\"" ++ escapeJSON sourceType ++ "\",\"source_id\":\"" ++ escapeJSON sourceId ++ "\"" ++ nameJson ++ descJson ++ "}"
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/images") json
  return $ maybe (extractJsonString stdout "id") Just (extractJsonString stdout "job_id")

-- | Delete an image
imageDelete :: String -> IO Bool
imageDelete imageId = do
  result <- curlDeleteWithSudo "" (apiBase ++ "/images/" ++ validateResourceId imageId)
  case result of
    SudoSuccess _ -> return True
    _ -> return False

-- | Lock an image
imageLock :: String -> IO Bool
imageLock imageId = do
  apiKey <- getApiKey
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/images/" ++ validateResourceId imageId ++ "/lock") "{}"
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Unlock an image
imageUnlock :: String -> IO Bool
imageUnlock imageId = do
  result <- curlPostWithSudo "" (apiBase ++ "/images/" ++ validateResourceId imageId ++ "/unlock") "{}"
  case result of
    SudoSuccess _ -> return True
    _ -> return False

-- | Set image visibility
imageSetVisibility :: String -> String -> IO Bool
imageSetVisibility imageId visibility = do
  apiKey <- getApiKey
  let json = "{\"visibility\":\"" ++ escapeJSON visibility ++ "\"}"
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/images/" ++ validateResourceId imageId ++ "/visibility") json
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Grant access to an image
imageGrantAccess :: String -> String -> IO Bool
imageGrantAccess imageId trustedApiKey = do
  apiKey <- getApiKey
  let json = "{\"api_key\":\"" ++ escapeJSON trustedApiKey ++ "\"}"
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/images/" ++ validateResourceId imageId ++ "/grant") json
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Revoke access to an image
imageRevokeAccess :: String -> String -> IO Bool
imageRevokeAccess imageId trustedApiKey = do
  apiKey <- getApiKey
  let json = "{\"api_key\":\"" ++ escapeJSON trustedApiKey ++ "\"}"
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/images/" ++ validateResourceId imageId ++ "/revoke") json
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | List trusted API keys for an image
imageListTrusted :: String -> IO String
imageListTrusted imageId = do
  apiKey <- getApiKey
  (_, stdout, _) <- curlGet apiKey (apiBase ++ "/images/" ++ validateResourceId imageId ++ "/trusted")
  return stdout

-- | Transfer image ownership
imageTransfer :: String -> String -> IO Bool
imageTransfer imageId toApiKey = do
  apiKey <- getApiKey
  let json = "{\"to_api_key\":\"" ++ escapeJSON toApiKey ++ "\"}"
  (exitCode, stdout, _) <- curlPost apiKey (apiBase ++ "/images/" ++ validateResourceId imageId ++ "/transfer") json
  return $ exitCode == ExitSuccess && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') stdout)

-- | Spawn a service from an image
imageSpawn :: String -> Maybe String -> Maybe String -> Maybe String -> Maybe String -> IO (Maybe String)
imageSpawn imageId name ports bootstrap network = do
  apiKey <- getApiKey
  let fields = catMaybes
        [ fmap (\n -> "\"name\":\"" ++ escapeJSON n ++ "\"") name
        , fmap (\p -> "\"ports\":[" ++ portsCsv p ++ "]") ports
        , fmap (\b -> "\"bootstrap\":\"" ++ escapeJSON b ++ "\"") bootstrap
        , fmap (\n -> "\"network_mode\":\"" ++ escapeJSON n ++ "\"") network
        ]
  let json = "{" ++ intercalate "," fields ++ "}"
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/images/" ++ validateResourceId imageId ++ "/spawn") json
  return $ maybe (extractJsonString stdout "id") Just (extractJsonString stdout "service_id")

-- | Clone an image
imageClone :: String -> Maybe String -> Maybe String -> IO (Maybe String)
imageClone imageId name description = do
  apiKey <- getApiKey
  let nameJson = maybe "" (\n -> "\"name\":\"" ++ escapeJSON n ++ "\"") name
  let descJson = maybe "" (\d -> (if null nameJson then "" else ",") ++ "\"description\":\"" ++ escapeJSON d ++ "\"") description
  let json = "{" ++ nameJson ++ descJson ++ "}"
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/images/" ++ validateResourceId imageId ++ "/clone") json
  return $ extractJsonString stdout "id"

-- | Validate API keys
validateKeys :: IO String
validateKeys = do
  apiKey <- getApiKey
  -- Raw POST: an invalid/expired key answers non-2xx with a JSON body our
  -- callers inspect, so this must not fail on status.
  (_, _, stdout, _) <- curlPostRaw (apiBase ++ "/keys/validate") ""
  return stdout

-- ============================================================================
-- Platform logs (paas logs, partner keys). Logs live on our portal, not our
-- API host: GET {portalBase}/logs/{all|api|portal|pool/NODE}[/stream]?query.
-- HMAC signs our path only ("ts:GET:path:"), never our query string.
-- ============================================================================

-- | Minimal JSON value, enough to read our logs responses
data LogJson = LJNull | LJBool Bool | LJNum String | LJStr String
             | LJArr [LogJson] | LJObj [(String, LogJson)]

-- | Field of a parsed JSON object, if present
jsonObjField :: String -> LogJson -> Maybe LogJson
jsonObjField k (LJObj kvs) = lookup k kvs
jsonObjField _ _ = Nothing

-- | String field of a parsed JSON object, if present and a string
jsonObjStr :: String -> LogJson -> Maybe String
jsonObjStr k v = case jsonObjField k v of
  Just (LJStr s) -> Just s
  _ -> Nothing

-- | Parse a complete JSON document
parseLogJson :: String -> Maybe LogJson
parseLogJson input = case jValue (jWs input) of
  Just (v, rest) | all (`elem` " \t\r\n") rest -> Just v
  _ -> Nothing
  where
    jWs = dropWhile (`elem` " \t\r\n")
    jValue ('"':r) = do
      (str, r') <- jString r
      return (LJStr str, r')
    jValue ('{':r) = jObject (jWs r) []
    jValue ('[':r) = jArray (jWs r) []
    jValue r
      | "true" `isPrefixOf` r = Just (LJBool True, drop 4 r)
      | "false" `isPrefixOf` r = Just (LJBool False, drop 5 r)
      | "null" `isPrefixOf` r = Just (LJNull, drop 4 r)
      | otherwise = case span (`elem` "0123456789+-.eE") r of
          ([], _) -> Nothing
          (num, r') -> Just (LJNum num, r')
    jObject ('}':r) [] = Just (LJObj [], r)
    jObject ('"':r) acc = do
      (k, r1) <- jString r
      r2 <- case jWs r1 of
        (':':r') -> Just (jWs r')
        _ -> Nothing
      (v, r3) <- jValue r2
      case jWs r3 of
        (',':r') -> jObject (jWs r') ((k, v) : acc)
        ('}':r') -> Just (LJObj (reverse ((k, v) : acc)), r')
        _ -> Nothing
    jObject _ _ = Nothing
    jArray (']':r) [] = Just (LJArr [], r)
    jArray r acc = do
      (v, r1) <- jValue r
      case jWs r1 of
        (',':r') -> jArray (jWs r') (v : acc)
        (']':r') -> Just (LJArr (reverse (v : acc)), r')
        _ -> Nothing
    jString = go []
    go acc ('"':r) = Just (reverse acc, r)
    go acc ('\\':c:r) = case c of
      '"' -> go ('"' : acc) r
      '\\' -> go ('\\' : acc) r
      '/' -> go ('/' : acc) r
      'b' -> go ('\b' : acc) r
      'f' -> go ('\f' : acc) r
      'n' -> go ('\n' : acc) r
      'r' -> go ('\r' : acc) r
      't' -> go ('\t' : acc) r
      'u' -> do
        (cp, r1) <- hex4 r
        if cp >= 0xD800 && cp <= 0xDBFF
          then case r1 of
            ('\\':'u':r2) -> do
              (lo, r3) <- hex4 r2
              if lo >= 0xDC00 && lo <= 0xDFFF
                then go (chr (0x10000 + (cp - 0xD800) * 0x400 + (lo - 0xDC00)) : acc) r3
                else go ('\xFFFD' : acc) r3
            _ -> go ('\xFFFD' : acc) r1
          else if cp >= 0xDC00 && cp <= 0xDFFF
            then go ('\xFFFD' : acc) r1
            else go (chr cp : acc) r1
      _ -> Nothing
    go acc (c:r) = go (c : acc) r
    go _ [] = Nothing
    hex4 :: String -> Maybe (Int, String)
    hex4 r =
      let (h, r') = splitAt 4 r
      in if length h == 4 && all isHexDigit h
           then case readHex h of
             [(n, "")] -> Just (n, r')
             _ -> Nothing
           else Nothing

-- | Pool node names: [A-Za-z0-9._-]+, never "." or ".."
validPoolNode :: String -> Bool
validPoolNode node = not (null node) && node /= "." && node /= ".." && all ok node
  where
    ok c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
           || c `elem` "._-"

-- | Logs path for a source (all, api, portal, pool/NODE; "" means all),
-- with "/stream" for SSE. Left "Invalid log source: X" for anything else.
logsPath :: Bool -> String -> Either String String
logsPath stream source =
  let src = if null source then "all" else source
      ok = src `elem` ["all", "api", "portal"]
           || ("pool/" `isPrefixOf` src && validPoolNode (drop 5 src))
  in if ok
       then Right ("/logs/" ++ src ++ (if stream then "/stream" else ""))
       else Left ("Invalid log source: " ++ source)

-- | Percent-encode a query value as UTF-8 (RFC 3986 unreserved kept)
logsUrlEncode :: String -> String
logsUrlEncode = concatMap enc . BS.unpack . utf8Bytes
  where
    enc w =
      let n = fromIntegral w :: Int
          c = chr n
      in if unreserved c then [c] else ['%', hexDigit (n `div` 16), hexDigit (n `mod` 16)]
    unreserved c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
                   || c `elem` "-_.~"
    hexDigit d = "0123456789ABCDEF" !! d

-- | "?k=v&..." from (key, value) pairs; Nothing / "" values are dropped
logsQuery :: [(String, Maybe String)] -> String
logsQuery params =
  case [ k ++ "=" ++ logsUrlEncode v | (k, Just v) <- params, not (null v) ] of
    [] -> ""
    parts -> "?" ++ intercalate "&" parts

-- | Signed GET to our portal (batch logs) through curlRun: 30s connect
-- timeout, 120s total, no redirects; throws ApiError on 402 / credit-403 /
-- 429. Returns (HTTP status, body); status 0 on a network failure.
portalLogsGet :: String -> Maybe String -> String -> String -> IO (Int, String)
portalLogsGet publicKey mSecret path query = do
  authHeaders <- buildAuthHeaders publicKey mSecret "GET" path ""
  (_, status, body, _) <- curlRun (["--url", portalBase ++ path ++ query] ++ authHeaders)
  return (status, body)

-- | Fetch batch platform logs with our resolved credentials.
-- logsFetch source lines since grep level: source is "all", "api", "portal"
-- or "pool/NODE"; lines is clamped to 1..10000; since is "5m"-style or an
-- ISO timestamp. Right raw JSON body ({"source","lines":[...]} or, for
-- "all", lines of {"source","line"}); Left on a bad source or non-200.
-- Throws ApiError on 402 / credit-403 / 429.
logsFetch :: String -> Int -> String -> Maybe String -> Maybe String -> IO (Either String String)
logsFetch source n since grep level = do
  (publicKey, mSecret) <- getApiKeys
  logsFetchWith publicKey mSecret source n since grep level

-- | logsFetch with explicit credentials (public key, secret key)
logsFetchWith :: String -> Maybe String -> String -> Int -> String -> Maybe String -> Maybe String
              -> IO (Either String String)
logsFetchWith publicKey mSecret source n since grep level =
  case logsPath False source of
    Left err -> return (Left err)
    Right path -> do
      (status, body) <- portalLogsGet publicKey mSecret path query
      return $ if status == 200
        then Right body
        else Left ("HTTP " ++ show status ++ ": " ++ body)
  where
    query = logsQuery [ ("lines", Just (show (max 1 (min 10000 n))))
                      , ("since", Just since)
                      , ("grep", grep)
                      , ("level", level) ]

-- Helper for threadDelay (microseconds)
threadDelay :: Int -> IO ()
threadDelay us = do
  let ms = us `div` 1000
  _ <- readProcessWithExitCode "sleep" [show (fromIntegral ms / 1000.0 :: Double)] ""
  return ()

parseNonNegInt :: String -> Maybe Int
parseNonNegInt s
  | not (null s) && all (\c -> c >= '0' && c <= '9') s =
      case reads s :: [(Integer, String)] of
        [(n, "")] | n >= 0 && n <= toInteger (maxBound :: Int) -> Just (fromInteger n)
        _ -> Nothing
  | otherwise = Nothing

parseEnvAccountIndex :: Maybe String -> Int
parseEnvAccountIndex Nothing = 0
parseEnvAccountIndex (Just s) =
  let trimmed = reverse . dropWhile (`elem` " \t\r\n") . reverse . dropWhile (`elem` " \t\r\n") $ s
  in maybe 0 id (parseNonNegInt trimmed)

setAccountIndex :: String -> IO ()
setAccountIndex n_str =
  case parseNonNegInt n_str of
    Just n -> writeIORef cliAccountIndex (Just n)
    Nothing -> do
      hPutStrLn stderr "Error: --account requires a non-negative integer argument"
      exitFailure

-- Strip --account N / --account=N from argument list, set cliAccountIndex IORef
stripAccountArg :: [String] -> IO [String]
stripAccountArg [] = return []
stripAccountArg ["--account"] = do
  hPutStrLn stderr "Error: --account requires a non-negative integer argument"
  exitFailure
stripAccountArg ("--account":n_str:rest) = do
  setAccountIndex n_str
  stripAccountArg rest
stripAccountArg (arg:rest)
  | "--account=" `isPrefixOf` arg = do
      setAccountIndex (drop 10 arg)
      stripAccountArg rest
  | otherwise = do
      rest' <- stripAccountArg rest
      return (arg : rest')

-- Strip global --os OS / --os=OS (before our subcommand or source file),
-- validate it and set cliOs IORef. Exits before any request.
stripOsArg :: [String] -> IO [String]
stripOsArg [] = return []
stripOsArg ["--os"] = osMissing
stripOsArg ("--os":v:rest) = setOs v >> stripOsArg rest
stripOsArg (arg:rest)
  | "--os=" `isPrefixOf` arg = setOs (drop 5 arg) >> stripOsArg rest
  | arg `elem` ["session", "service", "key", "snapshot", "image", "languages", "paas"] = return (arg : rest)
  | otherwise = do
      rest' <- stripOsArg rest
      return (arg : rest')

setOs :: String -> IO ()
setOs v = case normalizeOs v of
  Right o -> writeIORef cliOs (Just o)
  Left _ -> do
    hPutStrLn stderr $ "Error: invalid --os '" ++ v ++ "' (expected linux or freebsd)"
    exitFailure

osMissing :: IO a
osMissing = do
  hPutStrLn stderr "Error: --os requires a value: linux or freebsd"
  exitFailure

-- Main
main :: IO ()
main = runMain `catch` \e -> do
  -- 402 / 429: clean message, top-up link and retry hint, then exit non-zero
  mapM_ (\l -> hPutStrLn stderr (red ++ l ++ reset)) (apiErrorLines e)
  exitWith (ExitFailure 1)

runMain :: IO ()
runMain = do
  rawArgs <- getArgs
  osArgs <- stripOsArg rawArgs
  args <- stripAccountArg osArgs
  cmd <- parseArgs args
  case cmd of
    Execute opts -> executeCommand opts
    Session opts -> sessionCommand opts
    Service opts -> serviceCommand opts
    Key opts -> keyCommand opts
    Snapshot opts -> snapshotCommand opts
    Image opts -> imageCommand opts
    Languages opts -> languagesCommand opts
    Paas pargs -> paasCommand pargs
    Help -> printHelp

printHelp :: IO ()
printHelp = do
  putStrLn "Usage:"
  putStrLn "  un.hs [options] <source_file>         Execute code"
  putStrLn "  un.hs session [options]                Manage sessions"
  putStrLn "  un.hs service [options]                Manage services"
  putStrLn "  un.hs service env <action> <id>        Manage service vault"
  putStrLn "  un.hs snapshot [options]               Manage snapshots"
  putStrLn "  un.hs image [options]                  Manage images"
  putStrLn "  un.hs languages [--json]               List available languages"
  putStrLn "  un.hs key [options]                    Validate API key, buy credit"
  putStrLn "  un.hs paas logs [options]              Fetch or stream platform logs (partner keys; see paas logs -h)"
  putStrLn ""
  putStrLn "Global options:"
  putStrLn "  --account N     Use accounts.csv row N (bypasses env vars)"
  putStrLn "  --os OS         Target OS: linux (default) or freebsd (execute, session, service)"
  putStrLn ""
  putStrLn "Execute options:"
  putStrLn "  -e KEY=VALUE    Environment variable"
  putStrLn "  -f FILE         Input file"
  putStrLn "  -a              Return artifacts"
  putStrLn "  -o DIR          Output directory"
  putStrLn "  -n MODE         Network mode (zerotrust|semitrusted)"
  putStrLn "  -v, --vcpu N    vCPU count (1-8)"
  putStrLn ""
  putStrLn "Service options:"
  putStrLn "  --list               List active services"
  putStrLn "  --info ID            Get service details"
  putStrLn "  --logs ID            Get all service logs"
  putStrLn "  --tail ID            Get last 9000 lines of service logs"
  putStrLn "  -e KEY=VALUE         Set vault env var (with --name or env set)"
  putStrLn "  --env-file FILE      Load vault vars from file"
  putStrLn "  --freeze ID          Freeze service"
  putStrLn "  --unfreeze ID        Unfreeze service"
  putStrLn "  --destroy ID         Destroy service"
  putStrLn "  --resize ID          Resize service (requires -v/--vcpu N)"
  putStrLn "  --add-domain ID      Add custom domains (requires --domains)"
  putStrLn "  --remove-domain ID   Remove custom domains (requires --domains)"
  putStrLn "  --set-domains ID     Replace all custom domains (requires --domains)"
  putStrLn "  --unfreeze-on-demand Enable auto-unfreeze on HTTP request (with --name)"
  putStrLn "  --set-unfreeze-on-demand ID true|false  Enable/disable auto-unfreeze on HTTP request"
  putStrLn "  --show-freeze-page ID      Show freeze page when service is frozen"
  putStrLn "  --no-show-freeze-page ID   Hide freeze page when service is frozen"
  putStrLn "  --auto-unfreeze ID         Enable auto-unfreeze on HTTP request"
  putStrLn "  --no-auto-unfreeze ID      Disable auto-unfreeze on HTTP request"
  putStrLn "  --fork ID                  Fork service (optional: --name, --ports, -v/--vcpu, -n/--network, --no-start, --json)"
  putStrLn "  --no-start                 Create forked service without starting it (with --fork)"
  putStrLn "  --cron ID                  Show service cron schedule (optional: --json)"
  putStrLn "  --cron-set ID SCHED CMD    Set service cron entry (optional: --max-unattended N, --json)"
  putStrLn "  --cron-sync ID             Sync crontab from service (optional: --max-unattended N, --json)"
  putStrLn "  --cron-clear ID            Clear service cron schedule (optional: --json)"
  putStrLn "  --max-unattended N         Max consecutive unattended cron wakes 1-100 (with --cron-set or --cron-sync)"
  putStrLn "  --json                     Output raw JSON response"
  putStrLn "  --dump-bootstrap ID [FILE]  Dump bootstrap script"
  putStrLn "  --dump-file FILE     Save dumped bootstrap script to FILE (with --dump-bootstrap)"
  putStrLn ""
  putStrLn "Service env commands:"
  putStrLn "  env status ID        Check vault status"
  putStrLn "  env set ID           Set vault (use -e or --env-file)"
  putStrLn "  env export ID        Export vault contents"
  putStrLn "  env delete ID        Delete vault"
  putStrLn ""
  putStrLn "Session options:"
  putStrLn "  --list               List active sessions"
  putStrLn "  --tmux               Start session with tmux multiplexer"
  putStrLn "  --screen             Start session with screen multiplexer"
  putStrLn "  --kill ID            Terminate a session"
  putStrLn "  --boost ID           Boost session vCPU (optional -v/--vcpu N, default 2, 1-8)"
  putStrLn "  --unboost ID         Reset session to default resources"
  putStrLn ""
  putStrLn "Session snapshot options:"
  putStrLn "  --snapshot ID        Create snapshot of session"
  putStrLn "  --restore ID         Restore session from snapshot"
  putStrLn "  --from SNAPSHOT_ID   Snapshot ID to restore from"
  putStrLn "  --snapshot-name NAME Optional snapshot name"
  putStrLn "  --hot                Take live snapshot without freezing"
  putStrLn ""
  putStrLn "Service snapshot options:"
  putStrLn "  --snapshot ID        Create snapshot of service"
  putStrLn "  --restore ID         Restore service from snapshot"
  putStrLn "  --from SNAPSHOT_ID   Snapshot ID to restore from"
  putStrLn "  --snapshot-name NAME Optional snapshot name"
  putStrLn "  --hot                Take live snapshot without freezing"
  putStrLn ""
  putStrLn "Snapshot management options:"
  putStrLn "  -l, --list           List all snapshots"
  putStrLn "  --info ID            Get snapshot details"
  putStrLn "  --delete ID          Delete a snapshot"
  putStrLn "  --restore ID         Restore snapshot"
  putStrLn "  --clone ID           Clone snapshot to new session/service"
  putStrLn "  --type TYPE          Type for clone (session|service)"
  putStrLn "  --name NAME          Name for cloned instance"
  putStrLn "  --ports PORTS        Ports for cloned service"
  putStrLn ""
  putStrLn "Key options:"
  putStrLn "  --buy-credit    Open browser to buy credit"
  putStrLn "  --rotate        Rotate this key's secret (sudo OTP), update accounts.csv"
  putStrLn "  --otp CODE      Finish a rotation started without a terminal"
  putStrLn ""
  putStrLn "Image options:"
  putStrLn "  -l, --list           List all images"
  putStrLn "  --owned              List images we own"
  putStrLn "  --shared             List images shared with us"
  putStrLn "  --public             List public images"
  putStrLn "  --info ID            Get image details"
  putStrLn "  --delete ID          Delete an image"
  putStrLn "  --lock ID            Lock image to prevent deletion"
  putStrLn "  --unlock ID          Unlock image"
  putStrLn "  --publish ID         Publish image from service/snapshot (requires --source-type)"
  putStrLn "  --source-type TYPE   Source type: service or snapshot"
  putStrLn "  --description TEXT   Description for --publish or --clone"
  putStrLn "  --visibility ID MODE Set visibility: private, unlisted, or public"
  putStrLn "  --spawn ID           Spawn new service from image"
  putStrLn "  --clone ID           Clone an image"
  putStrLn "  --grant ID KEY       Grant API key access to an image"
  putStrLn "  --revoke ID KEY      Revoke API key access to an image"
  putStrLn "  --trusted ID         List API keys trusted for an image"
  putStrLn "  --transfer ID KEY    Transfer image ownership to API key"
  putStrLn "  --name NAME          Name for spawned service or cloned image"
  putStrLn "  --ports PORTS        Ports for spawned service"
  putStrLn ""
  putStrLn "Languages options:"
  putStrLn "  --json          Output as JSON array"
  exitFailure

-- Execute command
executeCommand :: ExecuteOpts -> IO ()
executeCommand opts = do
  apiKey <- getApiKey
  let file = exFile opts

  -- Detect language
  let ext = takeExtension file
  lang <- case langForFile file of
    Just l -> return l
    Nothing -> do
      hPutStrLn stderr $ "Error: Unknown extension: " ++ ext
      exitFailure

  -- Read file
  code <- readFile file

  -- Build JSON payload
  let envJSON = if null (exEnv opts) then ""
                else ",\"env\":{" ++ intercalate "," (map (\(k,v) -> printf "\"%s\":\"%s\"" (escapeJSON k) (escapeJSON v)) (exEnv opts)) ++ "}"

  filesJSON <- if null (exFiles opts)
    then return ""
    else do
      fileEntries <- mapM encodeInputFileEntry (exFiles opts)
      return $ ",\"input_files\":[" ++ intercalate "," fileEntries ++ "]"

  -- -a requests artifacts; -o DIR implies -a
  let wantArtifacts = exArtifacts opts || isJust (exOutDir opts)
  let artifactsJSON = if wantArtifacts then ",\"return_artifact\":true" else ""
  let networkJSON = maybe "" (\n -> ",\"network_mode\":\"" ++ escapeJSON n ++ "\"") (exNetwork opts)
  let vcpuJSON = maybe "" (\v -> ",\"vcpu\":" ++ show v) (exVcpu opts)

  osJSON <- cliOsJson
  let json = "{\"language\":\"" ++ escapeJSON lang ++ "\",\"code\":\"" ++ escapeJSON code ++ "\""
             ++ envJSON ++ filesJSON ++ artifactsJSON ++ networkJSON ++ vcpuJSON ++ osJSON ++ "}"

  -- Call API (curlPost fails loudly on non-2xx; also check curl's own exit)
  (curlExit, resp, curlErr) <- curlPost apiKey (apiBase ++ "/execute") json
  when (curlExit /= ExitSuccess) $ do
    hPutStrLn stderr $ red ++ "Error: POST /execute failed"
      ++ (if null curlErr then "" else ": " ++ curlErr) ++ reset
    exitFailure

  -- HTTP 202: accepted as a background job (job_id, no stdout) -> poll it
  let parsed = parseLogJson resp
  (result, jobFailed) <- case parsed of
    Just top | Just jid <- jsonObjStr "job_id" top
             , Nothing <- jsonObjField "stdout" (unwrapJobResult top) -> do
        polled <- pollServiceJobRaw apiKey jid
        case polled of
          Left err -> do
            hPutStrLn stderr $ red ++ "Error: " ++ err ++ reset
            exitFailure
          Right (job, _) -> do
            let jobStatus = maybe "" id (jsonObjStr "status" job)
            when (jobStatus /= "completed") $
              hPutStrLn stderr $ red ++ "Error: job " ++ jid ++ " ended with status " ++ jobStatus ++ reset
            return (unwrapJobResult job, jobStatus /= "completed")
    Just top -> return (unwrapJobResult top, False)
    Nothing -> do
      hPutStrLn stderr $ red ++ "Error: unparseable response from /execute" ++ reset
      unless (null resp) $ hPutStrLn stderr (take 2000 resp)
      exitFailure

  -- Print output: stdout to stdout, stderr to stderr
  let outText = maybe "" id (jsonObjStr "stdout" result)
      errText = maybe "" id (jsonObjStr "stderr" result)
  unless (null outText) $ putStr $ blue ++ outText ++ reset
  unless (null errText) $ hPutStr stderr $ red ++ errText ++ reset

  -- Save returned artifacts (count failures; any failure means non-zero exit)
  artifactFailures <- if wantArtifacts
    then saveArtifacts (jsonArtifacts result) (exOutDir opts)
    else return 0

  -- Remote exit code (clamped to 1..255 when non-zero)
  let remoteCode = maybe 0 id (jsonObjField "exit_code" result >>= ljInt)
      finalCode
        | remoteCode /= 0 = clampExitCode remoteCode
        | jobFailed || artifactFailures > 0 = 1
        | otherwise = 0
  exitWith $ if finalCode == 0 then ExitSuccess else ExitFailure finalCode

-- | Artifact objects from an execute response ("artifacts":[{...}, ...]),
-- falling back to a nested "result" object.
responseArtifacts :: String -> [LogJson]
responseArtifacts resp = maybe [] (jsonArtifacts . unwrapJobResult) (parseLogJson resp)

-- | Artifact objects of an (already unwrapped) result object
jsonArtifacts :: LogJson -> [LogJson]
jsonArtifacts v = case jsonObjField "artifacts" v of
  Just (LJArr items) -> items
  _ -> []

-- | Job bodies may nest output under "result": when top-level "stdout" is
-- absent and "result" is an object, lift stdout/stderr/exit_code/artifacts
-- from it (top-level keys win).
unwrapJobResult :: LogJson -> LogJson
unwrapJobResult top@(LJObj kvs) = case lookup "result" kvs of
  Just (LJObj inner) | Nothing <- lookup "stdout" kvs ->
    LJObj (kvs ++ [ (k, v) | k <- ["stdout", "stderr", "exit_code", "artifacts"]
                          , Nothing <- [lookup k kvs]
                          , Just v <- [lookup k inner] ])
  _ -> top
unwrapJobResult v = v

-- | Integer value of a JSON number (accepts "3", "-1", "3.0")
ljInt :: LogJson -> Maybe Int
ljInt (LJNum n) = case reads n :: [(Int, String)] of
  [(c, "")] -> Just c
  _ -> case reads n :: [(Double, String)] of
    [(d, "")] -> Just (truncate d)
    _ -> Nothing
ljInt _ = Nothing

-- | Clamp a non-zero process exit code into 1..255 (0 stays 0)
clampExitCode :: Int -> Int
clampExitCode c
  | c == 0 = 0
  | c < 1 = 1
  | c > 255 = 255
  | otherwise = c

-- | Strict basename check for a server-supplied artifact filename: non-empty,
-- at most 255 UTF-8 bytes, not "." or "..", no leading "-", no "/" or "\\",
-- and no control chars (< 0x20) or DEL (0x7F).
isSafeArtifactFilename :: String -> Bool
isSafeArtifactFilename name =
  not (null name) && name /= "." && name /= ".." && take 1 name /= "-"
    && BS.length (utf8Bytes name) <= 255
    && not (any unsafeChar name)
  where
    unsafeChar c = c == '/' || c == '\\' || ord c < 0x20 || ord c == 0x7f

-- | Write execute-response artifacts into outDir (default ".", created 0700
-- if missing). Unsafe filenames are skipped, a symlink at our target is
-- refused, and each file goes to a temp file renamed into place.
-- Returns our count of artifacts not saved.
saveArtifacts :: [LogJson] -> Maybe FilePath -> IO Int
saveArtifacts [] _ = return 0
saveArtifacts artifacts outDir = do
  let dir = maybe "." id outDir
  st <- try (System.Posix.Files.getFileStatus dir) :: IO (Either IOError System.Posix.Files.FileStatus)
  ready <- case st of
    Right fs | System.Posix.Files.isDirectory fs -> return True
    Right _ -> do
      hPutStrLn stderr $ red ++ "Error: artifact output path is not a directory: " ++ dir ++ reset
      return False
    Left _ -> do
      made <- try (createDirectoryIfMissing True dir >> System.Posix.Files.setFileMode dir 0o700) :: IO (Either IOError ())
      case made of
        Right () -> return True
        Left e -> do
          hPutStrLn stderr $ red ++ "Error: cannot create artifact directory " ++ dir ++ ": " ++ show e ++ reset
          return False
  if not ready
    then return (length artifacts)
    else do
      results <- mapM (saveOne dir) artifacts
      return (length (filter not results))
  where
    saveOne dir artifact =
      case jsonObjStr "filename" artifact of
        Just name | isSafeArtifactFilename name ->
          case maybe (jsonObjStr "content" artifact) Just (jsonObjStr "content_base64" artifact) of
            Nothing -> warn ("skipping artifact " ++ show name ++ " with no content")
            Just enc -> case B64.decode (BSC.pack (filter (`notElem` " \t\r\n") enc)) of
              Left _ -> warn ("skipping artifact " ++ show name ++ ": invalid base64")
              Right bytes -> do
                let target = dir </> name
                written <- try (writePrivateBytesMode target bytes 0o700) :: IO (Either IOError ())
                case written of
                  Right () -> do
                    hPutStrLn stderr $ "Saved: " ++ target
                    return True
                  Left e -> do
                    hPutStrLn stderr $ red ++ "Error: could not write artifact " ++ target ++ ": " ++ show e ++ reset
                    return False
        other -> warn ("skipping artifact with unsafe filename " ++ show (maybe "" id other))
    warn msg = do
      hPutStrLn stderr $ yellow ++ "Warning: " ++ msg ++ reset
      return False

-- Session command
sessionCommand :: SessionOpts -> IO ()
sessionCommand opts = do
  apiKey <- getApiKey
  case sessAction opts of
    SessionList -> do
      (_, stdout, _) <- curlGet apiKey (apiBase ++ "/sessions")
      putStrLn stdout
    SessionKill sid -> do
      (_, stdout, _) <- curlDelete apiKey ((apiBase ++ "/sessions/") ++ validateResourceId sid)
      putStrLn $ green ++ "Session terminated: " ++ sid ++ reset
    SessionFreeze sid -> do
      (_, _, _) <- curlPost apiKey ((apiBase ++ "/sessions/") ++ validateResourceId sid ++ "/freeze") "{}"
      putStrLn $ green ++ "Session frozen: " ++ sid ++ reset
    SessionUnfreeze sid -> do
      (_, _, _) <- curlPost apiKey ((apiBase ++ "/sessions/") ++ validateResourceId sid ++ "/unfreeze") "{}"
      putStrLn $ green ++ "Session unfreezing: " ++ sid ++ reset
    SessionBoost sid -> do
      let vcpu = maybe 2 id (sessVcpu opts)
      when (vcpu < 1 || vcpu > 8) $ do
        hPutStrLn stderr $ red ++ "Error: --vcpu must be between 1 and 8" ++ reset
        exitFailure
      let json = "{\"vcpu\":" ++ show vcpu ++ "}"
      (_, _, _) <- curlPost apiKey ((apiBase ++ "/sessions/") ++ validateResourceId sid ++ "/boost") json
      putStrLn $ green ++ "Session boosted to " ++ show vcpu ++ " vCPU: " ++ sid ++ reset
    SessionUnboost sid -> do
      (_, _, _) <- curlPost apiKey ((apiBase ++ "/sessions/") ++ validateResourceId sid ++ "/unboost") "{}"
      putStrLn $ green ++ "Session unboosted: " ++ sid ++ reset
    SessionSnapshot sid -> do
      let nameJSON = maybe "" (\n -> "\"name\":\"" ++ escapeJSON n ++ "\",") (sessSnapshotName opts)
      let hotJSON = if sessHot opts then "\"hot\":true" else "\"hot\":false"
      let json = "{" ++ nameJSON ++ hotJSON ++ "}"
      hPutStrLn stderr $ "Creating snapshot of session " ++ sid ++ "..."
      (_, stdout, _) <- curlPost apiKey ((apiBase ++ "/sessions/") ++ validateResourceId sid ++ "/snapshot") json
      putStrLn $ green ++ "Snapshot created" ++ reset
      putStrLn stdout
    SessionRestore snapshotId -> do
      -- --restore takes snapshot ID directly, calls /snapshots/:id/restore
      hPutStrLn stderr $ "Restoring from snapshot " ++ snapshotId ++ "..."
      (_, stdout, _) <- curlPost apiKey ((apiBase ++ "/snapshots/") ++ validateResourceId snapshotId ++ "/restore") "{}"
      putStrLn $ green ++ "Session restored from snapshot" ++ reset
      putStrLn stdout
    SessionCreate -> do
      let shell = maybe "bash" id (sessShell opts)
      let networkJSON = maybe "" (\n -> ",\"network_mode\":\"" ++ escapeJSON n ++ "\"") (sessNetwork opts)
      let vcpuJSON = maybe "" (\v -> ",\"vcpu\":" ++ show v) (sessVcpu opts)
      let multiplexerJSON = case sessMultiplexer opts of
            Just m | not (null m) -> ",\"multiplexer\":\"" ++ escapeJSON m ++ "\""
            _ -> ""
      -- Input files
      filesJSON <- if null (sessFiles opts)
        then return ""
        else do
          fileEntries <- mapM encodeInputFileEntry (sessFiles opts)
          return $ ",\"input_files\":[" ++ intercalate "," fileEntries ++ "]"
      osJSON <- cliOsJson
      let json = "{\"shell\":\"" ++ escapeJSON shell ++ "\"" ++ networkJSON ++ vcpuJSON ++ multiplexerJSON ++ filesJSON ++ osJSON ++ "}"
      (_, stdout, _) <- curlPost apiKey (apiBase ++ "/sessions") json
      putStrLn $ yellow ++ "Session created (WebSocket required for interactivity)" ++ reset
      putStrLn stdout

-- Service command
serviceCommand :: ServiceOpts -> IO ()
serviceCommand opts = do
  apiKey <- getApiKey
  case svcAction opts of
    ServiceList -> do
      (_, stdout, _) <- curlGet apiKey (apiBase ++ "/services")
      putStrLn stdout
    ServiceInfo sid -> do
      (_, stdout, _) <- curlGet apiKey ((apiBase ++ "/services/") ++ validateResourceId sid)
      putStrLn stdout
    ServiceLogs sid -> do
      (_, stdout, _) <- curlGet apiKey ((apiBase ++ "/services/") ++ validateResourceId sid ++ "/logs?all=true")
      putStrLn stdout
    ServiceTail sid -> do
      (_, stdout, _) <- curlGet apiKey ((apiBase ++ "/services/") ++ validateResourceId sid ++ "/logs")
      putStrLn stdout
    ServiceSleep sid -> do
      (_, stdout, _) <- curlPost apiKey ((apiBase ++ "/services/") ++ validateResourceId sid ++ "/freeze") "{}"
      putStrLn $ green ++ "Service frozen: " ++ sid ++ reset
    ServiceWake sid -> do
      (_, stdout, _) <- curlPost apiKey ((apiBase ++ "/services/") ++ validateResourceId sid ++ "/unfreeze") "{}"
      putStrLn $ green ++ "Service unfreezing: " ++ sid ++ reset
    ServiceDestroy sid -> do
      result <- curlDeleteWithSudo apiKey ((apiBase ++ "/services/") ++ validateResourceId sid)
      case result of
        SudoSuccess _ -> putStrLn $ green ++ "Service destroyed: " ++ sid ++ reset
        SudoCancelled -> exitFailure
        SudoError msg -> do
          hPutStrLn stderr $ red ++ "Error: " ++ msg ++ reset
          exitFailure
    ServiceLock sid -> do
      (_, _, _) <- curlPost apiKey ((apiBase ++ "/services/") ++ validateResourceId sid ++ "/lock") "{}"
      putStrLn $ green ++ "Service locked: " ++ sid ++ reset
    ServiceUnlock sid -> do
      result <- curlPostWithSudo apiKey ((apiBase ++ "/services/") ++ validateResourceId sid ++ "/unlock") "{}"
      case result of
        SudoSuccess _ -> putStrLn $ green ++ "Service unlocked: " ++ sid ++ reset
        SudoCancelled -> exitFailure
        SudoError msg -> do
          hPutStrLn stderr $ red ++ "Error: " ++ msg ++ reset
          exitFailure
    ServiceResize sid -> do
      case svcVcpu opts of
        Nothing -> do
          hPutStrLn stderr $ red ++ "Error: --resize requires -v N (1-8)" ++ reset
          exitFailure
        Just vcpu -> do
          let json = "{\"vcpu\":" ++ show vcpu ++ "}"
          let ram = vcpu * 2
          (_, stdout, _) <- curlPatch apiKey ((apiBase ++ "/services/") ++ validateResourceId sid) json
          putStrLn $ green ++ "Service resized to " ++ show vcpu ++ " vCPU, " ++ show ram ++ " GB RAM" ++ reset
    ServiceExecute sid cmd -> do
      let json = "{\"command\":\"" ++ escapeJSON cmd ++ "\"}"
      (_, resp, _) <- curlPost apiKey ((apiBase ++ "/services/") ++ validateResourceId sid ++ "/execute") json
      let parsed = parseLogJson resp
      case (parsed >>= jsonObjStr "job_id", fmap unwrapJobResult parsed >>= jsonObjField "stdout") of
        -- Accepted as a background job: poll it until it finishes
        (Just jid, Nothing) -> do
          polled <- pollServiceJob apiKey jid
          case polled of
            Left err -> do
              hPutStrLn stderr $ red ++ "Error: " ++ err ++ reset
              exitFailure
            Right rawJob -> do
              let job = unwrapJobResult rawJob
                  jobOut = maybe "" id (jsonObjStr "stdout" job)
                  jobErr = maybe "" id (jsonObjStr "stderr" job)
                  jobStatus = maybe "" id (jsonObjStr "status" job)
                  jobCode = case jsonObjField "exit_code" job of
                    Just v -> maybe 1 id (ljInt v)
                    _ -> if jobStatus == "completed" then 0 else 1
                  finalCode = if jobCode /= 0 then clampExitCode jobCode
                              else if jobStatus == "completed" then 0
                              else 1
              unless (null jobOut) $ putStr $ blue ++ jobOut ++ reset
              unless (null jobErr) $ hPutStr stderr $ red ++ jobErr ++ reset
              when (jobStatus /= "completed") $
                hPutStrLn stderr $ red ++ "Error: job " ++ jid ++ " ended with status " ++ jobStatus ++ reset
              exitWith $ if finalCode == 0 then ExitSuccess else ExitFailure finalCode
        _ -> case fmap unwrapJobResult parsed of
          -- Synchronous result (possibly nested under "result")
          Just job | Just _ <- jsonObjField "stdout" job -> do
            let jobOut = maybe "" id (jsonObjStr "stdout" job)
                jobErr = maybe "" id (jsonObjStr "stderr" job)
                jobCode = maybe 0 id (jsonObjField "exit_code" job >>= ljInt)
            unless (null jobOut) $ putStr $ blue ++ jobOut ++ reset
            unless (null jobErr) $ hPutStr stderr $ red ++ jobErr ++ reset
            when (jobCode /= 0) $ exitWith (ExitFailure (clampExitCode jobCode))
          _ -> unless (null resp) $ putStr $ blue ++ resp ++ reset
    ServiceDumpBootstrap sid maybeFile -> do
      hPutStrLn stderr $ "Fetching bootstrap script from " ++ sid ++ "..."
      let json = "{\"command\":\"cat /tmp/bootstrap.sh\"}"
      (_, resp, _) <- curlPost apiKey ((apiBase ++ "/services/") ++ validateResourceId sid ++ "/execute") json
      let parsed = parseLogJson resp
      bootstrapScript <- case (parsed >>= jsonObjStr "job_id", fmap unwrapJobResult parsed >>= jsonObjField "stdout") of
        -- HTTP 202: accepted as a background job, so poll it until terminal
        (Just jid, Nothing) -> do
          polled <- pollServiceJob apiKey jid
          case polled of
            Left err -> do
              hPutStrLn stderr $ red ++ "Error: " ++ err ++ reset
              exitFailure
            Right job -> do
              let jobStatus = maybe "" id (jsonObjStr "status" job)
              when (jobStatus /= "completed") $ do
                hPutStrLn stderr $ red ++ "Error: bootstrap fetch job " ++ jid
                  ++ " ended with status " ++ jobStatus ++ reset
                exitFailure
              return (jsonObjStr "stdout" (unwrapJobResult job))
        _ -> return $ case fmap unwrapJobResult parsed >>= jsonObjStr "stdout" of
          Just out -> Just out
          Nothing -> extractJsonString resp "stdout"
      case bootstrapScript of
        Just script | not (null script) -> do
          let targetFile = case maybeFile of
                Just f -> Just f
                Nothing -> svcDumpFile opts
          case targetFile of
            Just file -> do
              -- Owner-only 0700, atomic and symlink-safe (no world-readable window)
              writePrivateFileMode file script 0o700
              putStrLn $ "Bootstrap saved to " ++ file
            Nothing -> putStr script
        _ -> do
          hPutStrLn stderr $ red ++ "Error: Failed to fetch bootstrap (service not running or no bootstrap file)" ++ reset
          exitFailure
    ServiceSnapshot sid -> do
      let nameJSON = maybe "" (\n -> "\"name\":\"" ++ escapeJSON n ++ "\",") (svcSnapshotName opts)
      let hotJSON = if svcHot opts then "\"hot\":true" else "\"hot\":false"
      let json = "{" ++ nameJSON ++ hotJSON ++ "}"
      hPutStrLn stderr $ "Creating snapshot of service " ++ sid ++ "..."
      (_, stdout, _) <- curlPost apiKey ((apiBase ++ "/services/") ++ validateResourceId sid ++ "/snapshot") json
      putStrLn $ green ++ "Snapshot created" ++ reset
      putStrLn stdout
    ServiceRestore snapshotId -> do
      -- --restore takes snapshot ID directly, calls /snapshots/:id/restore
      hPutStrLn stderr $ "Restoring from snapshot " ++ snapshotId ++ "..."
      (_, stdout, _) <- curlPost apiKey ((apiBase ++ "/snapshots/") ++ validateResourceId snapshotId ++ "/restore") "{}"
      putStrLn $ green ++ "Service restored from snapshot" ++ reset
      putStrLn stdout
    ServiceRedeploy sid -> do
      let bootstrapPart = fmap (\b -> "\"bootstrap\":\"" ++ escapeJSON b ++ "\"") (svcBootstrap opts)
      bootstrapContentPart <- case svcBootstrapFile opts of
        Just f -> do
          content <- readFile f
          return $ Just ("\"bootstrap_content\":\"" ++ escapeJSON content ++ "\"")
        Nothing -> return Nothing
      filesPart <- if null (svcFiles opts)
        then return Nothing
        else do
          fileEntries <- mapM encodeInputFileEntry (svcFiles opts)
          return $ Just ("\"input_files\":[" ++ intercalate "," fileEntries ++ "]")
      let parts = catMaybes [bootstrapPart, bootstrapContentPart, filesPart]
      let json = "{" ++ intercalate "," parts ++ "}"
      (_, _, _) <- curlPost apiKey ((apiBase ++ "/services/") ++ validateResourceId sid ++ "/redeploy") json
      putStrLn $ green ++ "Service redeploying: " ++ sid ++ reset
    ServiceSetUnfreezeOnDemand sid enabled -> do
      let json = "{\"unfreeze_on_demand\":" ++ (if enabled then "true" else "false") ++ "}"
      (_, stdout, _) <- curlPatch apiKey ((apiBase ++ "/services/") ++ validateResourceId sid) json
      putStrLn $ green ++ "Service unfreeze_on_demand set to " ++ (if enabled then "true" else "false") ++ ": " ++ sid ++ reset
    ServiceSetShowFreezePage sid enabled -> do
      let json = "{\"show_freeze_page\":" ++ (if enabled then "true" else "false") ++ "}"
      (_, _, _) <- curlPatch apiKey ((apiBase ++ "/services/") ++ validateResourceId sid) json
      putStrLn $ green ++ "Service show_freeze_page set to " ++ (if enabled then "true" else "false") ++ ": " ++ sid ++ reset
    ServiceAddDomain sid -> handleServiceDomains apiKey sid "--add-domain" "add" (svcDomains opts)
    ServiceRemoveDomain sid -> handleServiceDomains apiKey sid "--remove-domain" "remove" (svcDomains opts)
    ServiceSetDomains sid -> handleServiceDomains apiKey sid "--set-domains" "custom_domains" (svcDomains opts)
    ServiceFork sid -> do
      let safeSid = validateResourceId sid
      length safeSid `seq` return ()
      let namePart = case svcName opts of
            Just n | not (null n) -> Just ("\"name\":\"" ++ escapeJSON n ++ "\"")
            _ -> Nothing
      portsPart <- case svcPorts opts of
        Nothing -> return Nothing
        Just p -> case validateForkPorts p of
          Left err -> do
            hPutStrLn stderr $ red ++ err ++ reset
            exitFailure
          Right csv -> return $ Just ("\"ports\":[" ++ csv ++ "]")
      let vcpuPart = fmap (\v -> "\"vcpu\":" ++ show v) (svcVcpu opts)
      let networkPart = case svcNetwork opts of
            Just n | not (null n) -> Just ("\"network_mode\":\"" ++ escapeJSON n ++ "\"")
            _ -> Nothing
      let startPart = if svcNoStart opts then Just "\"start\":false" else Nothing
      let json = "{" ++ intercalate "," (catMaybes [namePart, portsPart, vcpuPart, networkPart, startPart]) ++ "}"
      (_, resp, _) <- curlPost apiKey ((apiBase ++ "/services/") ++ safeSid ++ "/fork") json
      if svcJson opts
        then putStrLn resp
        else do
          let newId = maybe "" id (maybe (extractJsonString resp "service_id") Just (extractJsonString resp "id"))
          putStrLn $ green ++ "Service forked: " ++ newId ++ reset
          case extractJsonString resp "name" of
            Just n -> putStrLn $ "Name: " ++ n
            Nothing -> return ()
          case extractJsonString resp "forked_from" of
            Just f -> putStrLn $ "Forked from: " ++ f
            Nothing -> return ()
          case extractJsonString resp "url" of
            Just u -> putStrLn $ "URL: " ++ u
            Nothing -> return ()
          case extractJsonString resp "status" of
            Just s -> putStrLn $ "Status: " ++ s
            Nothing -> return ()
    ServiceCronGet sid -> do
      let safeSid = validateResourceId sid
      length safeSid `seq` return ()
      (_, resp, _) <- curlGet apiKey ((apiBase ++ "/services/") ++ safeSid ++ "/cron")
      if svcJson opts
        then putStrLn resp
        else printCronSummary "" resp
    ServiceCronSet sid sched cmd -> do
      let safeSid = validateResourceId sid
      length safeSid `seq` return ()
      let entryJson = "{\"schedule\":\"" ++ escapeJSON sched ++ "\",\"command\":\"" ++ escapeJSON cmd ++ "\"}"
      let maxPart = fmap (\n -> "\"max_unattended\":" ++ show n) (svcMaxUnattended opts)
      let json = "{" ++ intercalate "," (("\"entries\":[" ++ entryJson ++ "]") : catMaybes [maxPart]) ++ "}"
      (_, resp, _) <- curlPutJson apiKey ((apiBase ++ "/services/") ++ safeSid ++ "/cron") json
      if svcJson opts
        then putStrLn resp
        else printCronSummary ("Cron schedule updated: " ++ sid) resp
    ServiceCronSync sid -> do
      let safeSid = validateResourceId sid
      length safeSid `seq` return ()
      let maxPart = fmap (\n -> "\"max_unattended\":" ++ show n) (svcMaxUnattended opts)
      let json = "{" ++ intercalate "," ("\"sync_crontab\":true" : catMaybes [maxPart]) ++ "}"
      (_, resp, _) <- curlPutJson apiKey ((apiBase ++ "/services/") ++ safeSid ++ "/cron") json
      if svcJson opts
        then putStrLn resp
        else printCronSummary ("Crontab synced: " ++ sid) resp
    ServiceCronClear sid -> do
      let safeSid = validateResourceId sid
      length safeSid `seq` return ()
      (_, resp, _) <- curlDelete apiKey ((apiBase ++ "/services/") ++ safeSid ++ "/cron")
      if svcJson opts
        then putStrLn resp
        else putStrLn $ green ++ "Cron schedule cleared: " ++ sid ++ reset
    ServiceEnv action maybeTarget -> do
      case action of
        "status" -> case maybeTarget of
          Just target -> do
            result <- serviceEnvStatus target
            let hasVault = "\"has_vault\":true" `isPrefixOf` dropWhile (/= 'h') result
            if hasVault
              then do
                putStrLn $ green ++ "Vault: configured" ++ reset
                case extractJsonString result "env_count" of
                  Just count -> putStrLn $ "Variables: " ++ count
                  Nothing -> return ()
                case extractJsonString result "updated_at" of
                  Just updated -> putStrLn $ "Updated: " ++ updated
                  Nothing -> return ()
              else putStrLn $ yellow ++ "Vault: not configured" ++ reset
          Nothing -> do
            hPutStrLn stderr $ red ++ "Error: service env status requires service ID" ++ reset
            exitFailure
        "set" -> case maybeTarget of
          Just target -> do
            if null (svcEnvs opts) && svcEnvFile opts == Nothing
              then do
                hPutStrLn stderr $ red ++ "Error: service env set requires -e or --env-file" ++ reset
                exitFailure
              else do
                envContent <- buildEnvContent (svcEnvs opts) (svcEnvFile opts)
                success <- serviceEnvSet target envContent
                if success
                  then putStrLn $ green ++ "Vault updated for service " ++ target ++ reset
                  else do
                    hPutStrLn stderr $ red ++ "Error: Failed to update vault" ++ reset
                    exitFailure
          Nothing -> do
            hPutStrLn stderr $ red ++ "Error: service env set requires service ID" ++ reset
            exitFailure
        "export" -> case maybeTarget of
          Just target -> do
            result <- serviceEnvExport target
            case maybe (extractJsonString result "content") Just (extractJsonString result "env") of
              Just content -> putStr content
              Nothing -> return ()
          Nothing -> do
            hPutStrLn stderr $ red ++ "Error: service env export requires service ID" ++ reset
            exitFailure
        "delete" -> case maybeTarget of
          Just target -> do
            success <- serviceEnvDelete target
            if success
              then putStrLn $ green ++ "Vault deleted for service " ++ target ++ reset
              else do
                hPutStrLn stderr $ red ++ "Error: Failed to delete vault" ++ reset
                exitFailure
          Nothing -> do
            hPutStrLn stderr $ red ++ "Error: service env delete requires service ID" ++ reset
            exitFailure
        _ -> do
          hPutStrLn stderr $ red ++ "Error: Unknown env action: " ++ action ++ reset
          hPutStrLn stderr "Usage: un.hs service env <status|set|export|delete> <service_id>"
          exitFailure
    ServiceCreate -> do
      case svcName opts of
        Nothing -> do
          hPutStrLn stderr "Error: --name required to create service"
          exitFailure
        Just name -> do
          let portsJSON = maybe "" (\p -> ",\"ports\":[" ++ portsCsv p ++ "]") (svcPorts opts)
          let typeJSON = maybe "" (\t -> ",\"service_type\":\"" ++ escapeJSON t ++ "\"") (svcType opts)
          let bootstrapJSON = maybe "" (\b -> ",\"bootstrap\":\"" ++ escapeJSON b ++ "\"") (svcBootstrap opts)
          bootstrapContentJSON <- case svcBootstrapFile opts of
            Just f -> do
              content <- readFile f
              return $ ",\"bootstrap_content\":\"" ++ escapeJSON content ++ "\""
            Nothing -> return ""
          let networkJSON = maybe "" (\n -> ",\"network_mode\":\"" ++ escapeJSON n ++ "\"") (svcNetwork opts)
          let vcpuJSON = maybe "" (\v -> ",\"vcpu\":" ++ show v) (svcVcpu opts)
          let domainsJSON = maybe "" customDomainsJson (svcDomains opts)
          let unfreezeOnDemandJSON = if svcUnfreezeOnDemand opts then ",\"unfreeze_on_demand\":true" else ""
          -- Input files
          filesJSON <- if null (svcFiles opts)
            then return ""
            else do
              fileEntries <- mapM encodeInputFileEntry (svcFiles opts)
              return $ ",\"input_files\":[" ++ intercalate "," fileEntries ++ "]"
          osJSON <- cliOsJson
          let json = "{\"name\":\"" ++ escapeJSON name ++ "\"" ++ portsJSON ++ typeJSON ++ bootstrapJSON ++ bootstrapContentJSON ++ networkJSON ++ vcpuJSON ++ domainsJSON ++ unfreezeOnDemandJSON ++ filesJSON ++ osJSON ++ "}"
          (_, stdout, _) <- curlPost apiKey (apiBase ++ "/services") json
          putStrLn $ green ++ "Service created" ++ reset
          putStrLn stdout

          -- Auto-set vault if env vars were provided
          when (not (null (svcEnvs opts)) || svcEnvFile opts /= Nothing) $ do
            case maybe (extractJsonString stdout "id") Just (extractJsonString stdout "service_id") of
              Just serviceId -> do
                envContent <- buildEnvContent (svcEnvs opts) (svcEnvFile opts)
                when (not (null envContent)) $ do
                  success <- serviceEnvSet serviceId envContent
                  if success
                    then putStrLn $ green ++ "Vault configured with environment variables" ++ reset
                    else hPutStrLn stderr $ yellow ++ "Warning: Failed to set vault" ++ reset
              Nothing -> return ()

encodeInputFileEntry :: (String, Bool) -> IO String
encodeInputFileEntry (f, preservePath) = do
  content <- BS.readFile f
  let b64 = BSC.unpack $ B64.encode content
  let fname = if preservePath then f else takeFileName f
  return $ "{\"filename\":\"" ++ escapeJSON fname ++ "\",\"content\":\"" ++ b64 ++ "\"}"

-- | Poll GET /jobs/:id (1s delay growing to 5s) until our job reaches a
-- terminal status. Gives up loudly (Left) after ~10 minutes; never reports
-- success for a job we could not observe finishing.
pollServiceJob :: String -> String -> IO (Either String LogJson)
pollServiceJob apiKey jid = fmap (fmap fst) (pollServiceJobRaw apiKey jid)

-- | pollServiceJob, also returning our raw terminal job body (library
-- serviceExecute hands it back verbatim). Transient failures (no response,
-- 5xx) are retried until our deadline; any other non-2xx fails (Left).
pollServiceJobRaw :: String -> String -> IO (Either String (LogJson, String))
pollServiceJobRaw _apiKey jid
  | null jid || length jid > 128 || not (all isJobIdChar jid) =
      return $ Left ("invalid job_id in response: " ++ show jid)
  | otherwise = go 0 1
  where
    isJobIdChar c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
                    || (c >= '0' && c <= '9') || c == '_' || c == '-'
    terminalStates = ["completed", "failed", "timeout", "cancelled"]
    maxWaitSecs = 600 :: Int
    go :: Int -> Int -> IO (Either String (LogJson, String))
    go waited delay
      | waited >= maxWaitSecs =
          return $ Left ("job " ++ jid ++ " did not finish within " ++ show maxWaitSecs ++ "s")
      | otherwise = do
          threadDelay (delay * 1000000)
          (ec, status, resp, _) <- curlGetRaw (apiBase ++ "/jobs/" ++ validateResourceId jid)
          let parsed = parseLogJson resp
              next = go (waited + delay) (min 5 (delay + 1))
          if status == 0 || status >= 500
            then next  -- transient: retry until our deadline
            else if status < 200 || status >= 300
              then return $ Left ("HTTP " ++ show status ++ " polling job " ++ jid
                                  ++ (if null resp then "" else ": " ++ take 2000 resp))
              else case (ec, parsed, parsed >>= jsonObjStr "status") of
                (ExitSuccess, Just job, Just st) | st `elem` terminalStates -> return (Right (job, resp))
                _ -> next

-- Check for clock drift error
checkClockDriftError :: String -> IO ()
checkClockDriftError response = do
  let hasTimestamp = "timestamp" `isPrefixOf` dropWhile (/= 't') response ||
                     "\"timestamp\"" `isInfixOf` response
  let has401 = "401" `isInfixOf` response
  let hasExpired = "expired" `isInfixOf` response
  let hasInvalid = "invalid" `isInfixOf` response

  when (hasTimestamp && (has401 || hasExpired || hasInvalid)) $ do
    hPutStrLn stderr $ red ++ "Error: Request timestamp expired (must be within 5 minutes of server time)" ++ reset
    hPutStrLn stderr $ yellow ++ "Your computer's clock may have drifted." ++ reset
    hPutStrLn stderr "Check your system time and sync with NTP if needed:"
    hPutStrLn stderr "  Linux:   sudo ntpdate -s time.nist.gov"
    hPutStrLn stderr "  macOS:   sudo sntp -sS time.apple.com"
    hPutStrLn stderr "  Windows: w32tm /resync"
    exitFailure
  where
    isInfixOf needle haystack = any (isPrefixOf needle) (tails haystack)
    tails [] = [[]]
    tails s@(_:xs) = s : tails xs

-- ============================================================================
-- HTTP status handling: 402 (credit required) and 429 (rate limited)
-- ============================================================================

-- | Raised by every API call on HTTP 402 (payment / credit required) and
-- 429 (rate limited). Library callers can catch it; our CLI prints it cleanly.
data ApiError = ApiError
  { apiErrorStatus     :: Int          -- ^ HTTP status code
  , apiErrorMessage    :: String       -- ^ API message (else error, else "HTTP <status>")
  , apiErrorUrl        :: Maybe String -- ^ buy_credit_url / fund.card_url / topup_url
  , apiErrorRetryAfter :: Maybe Int    -- ^ 429: Retry-After header, else ceil(retry_after_s)
  } deriving Show

instance Exception ApiError

-- | Human stderr lines for an ApiError (CLI paths)
apiErrorLines :: ApiError -> [String]
apiErrorLines e =
  ["Error: " ++ apiErrorMessage e]
  ++ maybe [] (\u -> ["Top up credit: " ++ u]) (apiErrorUrl e)
  ++ (case apiErrorRetryAfter e of
        Just n | apiErrorStatus e == 429 -> ["Retry after " ++ show n ++ "s"]
        _ -> [])

-- | Error codes that mark an HTTP 403 as a credit (payment) error.
creditRequiredErrors :: [String]
creditRequiredErrors = ["credit_required", "out_of_credit", "payment_required", "insufficient_credit"]

-- | HTTP 402, 429, or a 403 whose body says credit is required (an "error"
-- in creditRequiredErrors, or a buy_credit_url / fund.card_url / topup_url).
isPaymentRate :: Int -> String -> Bool
isPaymentRate status body
  | status == 402 || status == 429 = True
  | status /= 403 = False
  | otherwise =
      maybe False (`elem` creditRequiredErrors) (extractJsonString body "error")
      || or [ any (`notElem` " \t\r\n") v
            | k <- ["buy_credit_url", "card_url", "topup_url"]
            , Just v <- [extractJsonString body k] ]

-- | Throw ApiError on HTTP 402 / credit-403 / 429; any other status passes through.
-- Takes the status, response body and raw response headers (curl -D dump).
checkHttpLimits :: Int -> String -> String -> IO ()
checkHttpLimits status body headers =
  when (isPaymentRate status body) $ throwIO ApiError
    { apiErrorStatus = status
    , apiErrorMessage = maybe ("HTTP " ++ show status) id (firstField ["message", "error"])
      -- card_url lives under "fund"; our flat extractor finds it there
    , apiErrorUrl = firstField ["buy_credit_url", "card_url", "topup_url"]
    , apiErrorRetryAfter =
        if status /= 429 then Nothing
        else case retryHeader of
          Just n -> Just n
          Nothing -> fmap ceiling ((extractJsonString body "retry_after_s" >>= readDouble)
                                   `orElse` (extractJsonString body "retry_after" >>= readDouble))
    }
  where
    firstField keys =
      case [ v | k <- keys, Just v <- [extractJsonString body k], any (`notElem` " \t\r\n") v ] of
        (v:_) -> Just v
        [] -> Nothing
    orElse (Just a) _ = Just a
    orElse Nothing b = b
    readDouble str = case reads str :: [(Double, String)] of
      [(d, _)] -> Just d
      _ -> Nothing
    retryValues = [ v' | l <- lines headers
                       , let (k, v) = break (== ':') l
                       , map toLower k == "retry-after"
                       , let v' = filter (`notElem` " \t\r") (drop 1 v)
                       , not (null v'), all isDigit v' ]
    retryHeader = if null retryValues then Nothing else Just (read (last retryValues))

-- | Split curl args into the values of every "-H" pair and everything else.
splitHeaderArgs :: [String] -> ([String], [String])
splitHeaderArgs ("-H" : h : rest) = let (hs, others) = splitHeaderArgs rest in (h : hs, others)
splitHeaderArgs (a : rest) = let (hs, others) = splitHeaderArgs rest in (hs, a : others)
splitHeaderArgs [] = ([], [])

-- | Render headers as curl config lines (header = "...").
headerConfig :: [String] -> String
headerConfig headers = unlines [ "header = " ++ curlConfigQuote h | h <- headers ]

-- | Write headers to a private (0600, openTempFile) curl config file and run
-- our action with ["-K", path]; our file is always removed afterwards. Auth
-- headers (Authorization, X-Timestamp, X-Signature) and sudo OTP headers thus
-- never reach curl's argv, where any local user could read them via ps.
withHeaderConfig :: [String] -> ([String] -> IO a) -> IO a
withHeaderConfig [] action = action []
withHeaderConfig headers action = do
  tmpDir <- getTemporaryDirectory
  (cfgPath, cfgH) <- openTempFile tmpDir "un_hs_hdr.cfg"  -- created 0600
  (do
      hPutStr cfgH (headerConfig headers)
      hClose cfgH
      action ["-K", cfgPath])
    `finally` (do
      hClose cfgH `catch` (\(_ :: IOError) -> return ())
      removeFile cfgPath `catch` (\(_ :: IOError) -> return ()))

-- | Run curl with args, capturing the HTTP status (-w) and response headers
-- (-D into a private temp file, removed afterwards). Throws ApiError on
-- 402 / credit-403 / 429. Never follows redirects (no -L).
-- Returns (curl exit code, HTTP status, body, curl stderr).
curlRun :: [String] -> IO (ExitCode, Int, String, String)
curlRun = curlRunWithInput ""

-- | Like curlRun, but feeds [input] to curl's stdin. Request bodies travel
-- this way ("--data-binary @-") so large input_files payloads never hit the
-- argv size limit (E2BIG).
-- Every "-H" header (auth, sudo, content type) is moved off curl's argv
-- into a private -K config file; see withHeaderConfig.
curlRunWithInput :: String -> [String] -> IO (ExitCode, Int, String, String)
curlRunWithInput input args = do
  let (headers, rest) = splitHeaderArgs args
  tmpDir <- getTemporaryDirectory
  (hdrPath, h) <- openTempFile tmpDir "un_hs_resp.hdr"
  hClose h
  (exitCode, out, err, hdrs) <- withHeaderConfig headers (\cfgArgs -> do
      (ec', out', err') <- readProcessWithExitCode "curl"
        (["-s", "--connect-timeout", "30", "--max-time", "120",
          "-D", hdrPath, "-w", "\n%{http_code}"] ++ cfgArgs ++ rest) input
      hdrs' <- BSC.readFile hdrPath
      return (ec', out', err', hdrs'))
    `finally` (removeFile hdrPath `catch` (\(_ :: IOError) -> return ()))
  let (revCode, revRest) = break (== '\n') (reverse out)
      body = reverse (drop 1 revRest)
      status = case filter isDigit (reverse revCode) of
        ds@(_:_) -> read ds
        [] -> 0
  checkHttpLimits status body (BSC.unpack hdrs)
  return (exitCode, status, body, err)

-- | Fail loudly on any non-2xx HTTP status, including 0 (no HTTP response:
-- curl could not connect, timed out, etc.). Throws ApiError carrying our
-- status and a message naming our method, path and API error/body, so our
-- CLI prints it and exits non-zero and library callers can catch it.
-- (402 / credit-403 / 429 were already thrown by checkHttpLimits.)
checkHttpStatus :: String -> String -> ExitCode -> Int -> String -> String -> IO ()
checkHttpStatus method path ec status body err =
  unless (status >= 200 && status < 300) $ throwIO ApiError
    { apiErrorStatus = status
    , apiErrorMessage = msg
    , apiErrorUrl = Nothing
    , apiErrorRetryAfter = Nothing
    }
  where
    trimmed :: String -> String
    trimmed = reverse . dropWhile (`elem` " \t\r\n") . reverse . dropWhile (`elem` " \t\r\n")
    curlInfo = case ec of
      ExitFailure n -> " (curl exit " ++ show n ++ ")"
                       ++ (if null (trimmed err) then "" else ": " ++ trimmed err)
      ExitSuccess -> ""
    apiMsg = case [ v | k <- ["error", "message"], Just v <- [extractJsonString body k]
                      , any (`notElem` " \t\r\n") v ] of
      (v:_) -> v
      [] -> take 2000 (trimmed body)
    msg
      | status == 0 = "no HTTP response for " ++ method ++ " " ++ path ++ curlInfo
      | null apiMsg = "HTTP " ++ show status ++ " from " ++ method ++ " " ++ path
      | otherwise = "HTTP " ++ show status ++ " from " ++ method ++ " " ++ path ++ ": " ++ apiMsg

-- | Signed POST that returns our raw (curl exit, HTTP status, body, stderr)
-- without failing on non-2xx. Used by status-inspecting callers such as
-- /keys/validate; everything else goes through curlPost.
curlPostRaw :: String -> String -> IO (ExitCode, Int, String, String)
curlPostRaw url body = do
  (publicKey, secretKey) <- getApiKeys
  -- Extract path from URL
  let path = drop (length apiBase) url
  authHeaders <- buildAuthHeaders publicKey secretKey "POST" path body
  r@(_, _, out, _) <- curlRunWithInput body
    ([ "-X", "POST"
     , url
     , "-H", "Content-Type: application/json"
     ] ++ authHeaders ++ ["--data-binary", "@-"])
  -- Check for clock drift error
  checkClockDriftError out
  return r

-- | Signed GET returning our raw status without failing on non-2xx (job
-- polling retries transient 0 / 5xx itself).
curlGetRaw :: String -> IO (ExitCode, Int, String, String)
curlGetRaw url = do
  (publicKey, secretKey) <- getApiKeys
  let path = drop (length apiBase) url
  authHeaders <- buildAuthHeaders publicKey secretKey "GET" path ""
  r@(_, _, out, _) <- curlRun ([ url ] ++ authHeaders)
  -- Check for clock drift error
  checkClockDriftError out
  return r

-- HTTP helpers using curl: each fails loudly (ApiError) on non-2xx / no response
curlPost :: String -> String -> String -> IO (ExitCode, String, String)
curlPost _apiKey url body = do
  (exitCode, status, out, err) <- curlPostRaw url body
  checkHttpStatus "POST" (drop (length apiBase) url) exitCode status out err
  return (exitCode, out, err)

curlGet :: String -> String -> IO (ExitCode, String, String)
curlGet _apiKey url = do
  (exitCode, status, out, err) <- curlGetRaw url
  checkHttpStatus "GET" (drop (length apiBase) url) exitCode status out err
  return (exitCode, out, err)

curlDelete :: String -> String -> IO (ExitCode, String, String)
curlDelete _apiKey url = do
  (publicKey, secretKey) <- getApiKeys
  let path = drop (length apiBase) url
  authHeaders <- buildAuthHeaders publicKey secretKey "DELETE" path ""
  (exitCode, status, out, err) <- curlRun ([ "-X", "DELETE", url ] ++ authHeaders)
  -- Check for clock drift error
  checkClockDriftError out
  checkHttpStatus "DELETE" path exitCode status out err
  return (exitCode, out, err)

curlPatch :: String -> String -> String -> IO (ExitCode, String, String)
curlPatch _apiKey url body = do
  (publicKey, secretKey) <- getApiKeys
  let path = drop (length apiBase) url
  authHeaders <- buildAuthHeaders publicKey secretKey "PATCH" path body
  (exitCode, status, out, err) <- curlRunWithInput body
    ([ "-X", "PATCH"
     , url
     , "-H", "Content-Type: application/json"
     ] ++ authHeaders ++ ["--data-binary", "@-"])
  checkClockDriftError out
  checkHttpStatus "PATCH" path exitCode status out err
  return (exitCode, out, err)

curlPut :: String -> String -> String -> IO (ExitCode, String, String)
curlPut _apiKey url body = do
  (publicKey, secretKey) <- getApiKeys
  let path = drop (length apiBase) url
  authHeaders <- buildAuthHeaders publicKey secretKey "PUT" path body
  (exitCode, status, out, err) <- curlRunWithInput body
    ([ "-X", "PUT"
     , url
     , "-H", "Content-Type: text/plain"
     ] ++ authHeaders ++ ["--data-binary", "@-"])
  checkClockDriftError out
  checkHttpStatus "PUT" path exitCode status out err
  return (exitCode, out, err)

curlPutJson :: String -> String -> String -> IO (ExitCode, String, String)
curlPutJson _apiKey url body = do
  (publicKey, secretKey) <- getApiKeys
  let path = drop (length apiBase) url
  authHeaders <- buildAuthHeaders publicKey secretKey "PUT" path body
  (exitCode, status, out, err) <- curlRunWithInput body
    ([ "-X", "PUT"
     , url
     , "-H", "Content-Type: application/json"
     ] ++ authHeaders ++ ["--data-binary", "@-"])
  checkClockDriftError out
  checkHttpStatus "PUT" path exitCode status out err
  return (exitCode, out, err)

handleServiceDomains :: String -> String -> String -> String -> Maybe String -> IO ()
handleServiceDomains apiKey sid flag wireKey maybeDomains = do
  raw <- case maybeDomains of
    Just d -> return d
    Nothing -> do
      hPutStrLn stderr $ red ++ "Error: --domains required with " ++ flag ++ reset
      exitFailure
  let isWs c = c == ' ' || c == '\t' || c == '\r' || c == '\n'
  let trimWs = reverse . dropWhile isWs . reverse . dropWhile isWs
  let domains = filter (not . null) (map trimWs (splitOnChar ',' raw))
  when ((wireKey == "add" || wireKey == "remove") && null domains) $ do
    hPutStrLn stderr $ red ++ "Error: --domains must contain at least one domain" ++ reset
    exitFailure
  let items = intercalate "," (map (\d -> "\"" ++ escapeJSON d ++ "\"") domains)
  let json = "{\"" ++ wireKey ++ "\":[" ++ items ++ "]}"
  (_, out, _) <- curlPutJson apiKey ((apiBase ++ "/services/") ++ validateResourceId sid ++ "/domains") json
  putStrLn out

-- Result type for sudo challenge operations
data SudoResult = SudoSuccess String | SudoError String | SudoCancelled

-- Handle 428 sudo OTP challenge - prompts user for OTP and retries the request
handleSudoChallenge :: String -> String -> String -> String -> IO SudoResult
handleSudoChallenge response method endpoint body = do
  let challengeId = extractJsonString response "challenge_id"

  isTty <- hIsTerminalDevice stdin
  if not isTty
    then do
      hPutStrLn stderr $ red ++ "Error: confirmation required but stdin is not a terminal; re-run interactively" ++ reset
      exitFailure
    else return ()

  hPutStrLn stderr $ yellow ++ "Confirmation required. Check your email for a one-time code." ++ reset
  hPutStr stderr "Enter OTP: "
  hFlush stderr

  otpRaw <- getLine
  let otp = filter (/= '\n') $ filter (/= '\r') otpRaw

  if null otp
    then do
      hPutStrLn stderr $ red ++ "Error: Operation cancelled" ++ reset
      return SudoCancelled
    else do
      -- Retry the request with sudo headers
      (publicKey, secretKey) <- getApiKeys
      authHeaders <- buildAuthHeaders publicKey secretKey method endpoint body

      -- Sudo headers, merged with our auth headers, reach curl through
      -- curlRunWithInput's private (0600) -K config file, never its argv
      -- where any local user could read them via ps.
      let sudoHeaders = ["X-Sudo-OTP: " ++ otp] ++
                        case challengeId of
                          Just cid -> ["X-Sudo-Challenge: " ++ cid]
                          Nothing -> []
          sudoArgs = concat [ ["-H", h] | h <- sudoHeaders ]

      let baseArgs = case method of
            "DELETE" -> ["-X", "DELETE", apiBase ++ endpoint]
            "POST" -> ["-X", "POST", apiBase ++ endpoint, "-H", "Content-Type: application/json", "--data-binary", "@-"]
            _ -> [apiBase ++ endpoint]

      let stdinBody = if method == "POST" then body else ""
      (exitCode, retryStatus, retryStdout, _) <-
        curlRunWithInput stdinBody (baseArgs ++ authHeaders ++ sudoArgs)

      if exitCode == ExitSuccess && retryStatus >= 200 && retryStatus < 300
           && not ("\"error\"" `isPrefixOf` dropWhile (/= '"') retryStdout)
        then return $ SudoSuccess retryStdout
        else return $ SudoError (sudoHttpError method endpoint retryStatus retryStdout)

-- | Message for a non-2xx (or no-response) sudo-route result
sudoHttpError :: String -> String -> Int -> String -> String
sudoHttpError method path status body
  | status == 0 = "no HTTP response for " ++ method ++ " " ++ path
  | null body = "HTTP " ++ show status ++ " from " ++ method ++ " " ++ path
  | otherwise = "HTTP " ++ show status ++ " from " ++ method ++ " " ++ path ++ ": " ++ take 2000 body

-- Curl DELETE with 428 handling
curlDeleteWithSudo :: String -> String -> IO SudoResult
curlDeleteWithSudo apiKey url = do
  (publicKey, secretKey) <- getApiKeys
  let path = drop (length apiBase) url
  authHeaders <- buildAuthHeaders publicKey secretKey "DELETE" path ""

  (_, httpCode, body, _) <- curlRun ([ "-X", "DELETE", url ] ++ authHeaders)

  checkClockDriftError body

  if httpCode == 428
    then handleSudoChallenge body "DELETE" path ""
    else if httpCode >= 200 && httpCode < 300
      then return $ SudoSuccess body
      else return $ SudoError (sudoHttpError "DELETE" path httpCode body)

-- Curl POST with 428 handling
curlPostWithSudo :: String -> String -> String -> IO SudoResult
curlPostWithSudo apiKey url body = do
  (publicKey, secretKey) <- getApiKeys
  let path = drop (length apiBase) url
  authHeaders <- buildAuthHeaders publicKey secretKey "POST" path body

  (_, httpCode, bodyStr, _) <- curlRunWithInput body
    ([ "-X", "POST"
     , url
     , "-H", "Content-Type: application/json"
     ] ++ authHeaders ++ ["--data-binary", "@-"])

  checkClockDriftError bodyStr

  if httpCode == 428
    then handleSudoChallenge bodyStr "POST" path body
    else if httpCode >= 200 && httpCode < 300
      then return $ SudoSuccess bodyStr
      else return $ SudoError (sudoHttpError "POST" path httpCode bodyStr)

-- Vault helper functions
maxEnvContentSize :: Int
maxEnvContentSize = 65536

readEnvFile :: String -> IO String
readEnvFile path = do
  content <- readFile path
  return content

buildEnvContent :: [(String, String)] -> Maybe String -> IO String
buildEnvContent envs maybeEnvFile = do
  -- Add from -e flags
  let envLines = map (\(k, v) -> k ++ "=" ++ v) envs

  -- Add from --env-file
  fileLines <- case maybeEnvFile of
    Just path -> do
      content <- readEnvFile path
      return $ filter (not . null) $ filter (not . isPrefixOf "#") $ map (filter (/= '\r')) $ lines content
    Nothing -> return []

  return $ intercalate "\n" (envLines ++ fileLines)

serviceEnvStatus :: String -> IO String
serviceEnvStatus serviceId = do
  apiKey <- getApiKey
  (_, stdout, _) <- curlGet apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId ++ "/env")
  return stdout

serviceEnvSet :: String -> String -> IO Bool
serviceEnvSet serviceId envContent = do
  if length envContent > maxEnvContentSize
    then do
      hPutStrLn stderr $ red ++ "Error: Env content exceeds maximum size of 64KB" ++ reset
      return False
    else do
      apiKey <- getApiKey
      (exitCode, _, _) <- curlPut apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId ++ "/env") envContent
      return (exitCode == ExitSuccess)

serviceEnvExport :: String -> IO String
serviceEnvExport serviceId = do
  apiKey <- getApiKey
  (_, stdout, _) <- curlPost apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId ++ "/env/export") "{}"
  return stdout

serviceEnvDelete :: String -> IO Bool
serviceEnvDelete serviceId = do
  apiKey <- getApiKey
  (exitCode, _, _) <- curlDelete apiKey (apiBase ++ "/services/" ++ validateResourceId serviceId ++ "/env")
  return (exitCode == ExitSuccess)

-- Load credentials from a CSV file at a given account index
loadCredentialsFromCsv :: FilePath -> Int -> IO (Maybe (String, String))
loadCredentialsFromCsv csvPath accountIndex = do
  result <- (try (readFile csvPath) :: IO (Either IOError String))
  case result of
    Left _ -> return Nothing
    Right content -> do
      let ls = filter (\l -> not (null l) && head l /= '#') $
                 map trim $
                 lines content
          accounts = [ (pk', sk')
                     | l <- ls
                     , let (pk, rest) = break (== ',') l
                     , not (null rest)
                     , let pk' = trim pk
                           sk' = trim (takeWhile (/= ',') (drop 1 rest))
                     , length pk' > 8 && length sk' > 8
                     ]
      if accountIndex >= 0 && accountIndex < length accounts then
        return $ Just (accounts !! accountIndex)
      else
        return Nothing
  where
    trim = reverse . dropWhile (`elem` " \t\r") . reverse . dropWhile (`elem` " \t\r")

-- Get API keys with correct priority:
--   1. --account N (cliAccountIndex IORef) -> accounts.csv row N
--   2. UNSANDBOX_PUBLIC_KEY / UNSANDBOX_SECRET_KEY env vars
--   3. ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env)
--   4. ./accounts.csv row 0
getApiKeys :: IO (String, Maybe String)
getApiKeys = do
  mHome <- getHomeDir
  -- Priority 1: --account N
  mIdx <- readIORef cliAccountIndex
  case mIdx of
    Just idx -> do
      creds <- loadHomeCredentials mHome idx
      case creds of
        Just (pk, sk) -> return (pk, Just sk)
        Nothing -> do
          creds2 <- loadCredentialsFromCsv "accounts.csv" idx
          case creds2 of
            Just (pk, sk) -> return (pk, Just sk)
            Nothing -> do
              hPutStrLn stderr $ "Error: No credentials found for account index " ++ show idx ++ " in accounts.csv"
              exitFailure
    Nothing -> do
      -- Priority 2: environment variables
      publicKey <- lookupEnv "UNSANDBOX_PUBLIC_KEY"
      secretKey <- lookupEnv "UNSANDBOX_SECRET_KEY"
      apiKey <- lookupEnv "UNSANDBOX_API_KEY"
      case (publicKey, secretKey, apiKey) of
        (Just pk, Just sk, _) -> return (pk, Just sk)
        (_, _, Just ak) -> return (ak, Nothing)
        _ -> do
          -- Priority 3: ~/.unsandbox/accounts.csv (or UNSANDBOX_ACCOUNT index)
          defaultIndexStr <- lookupEnv "UNSANDBOX_ACCOUNT"
          let defaultIndex = parseEnvAccountIndex defaultIndexStr
          creds <- loadHomeCredentials mHome defaultIndex
          case creds of
            Just (pk, sk) -> return (pk, Just sk)
            Nothing -> do
              -- Priority 4: ./accounts.csv
              creds2 <- loadCredentialsFromCsv "accounts.csv" defaultIndex
              case creds2 of
                Just (pk, sk) -> return (pk, Just sk)
                Nothing -> do
                  hPutStrLn stderr "Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set (or UNSANDBOX_API_KEY for backwards compat)"
                  exitFailure

getApiKey :: IO String
getApiKey = do
  (publicKey, _) <- getApiKeys
  return publicKey

-- HMAC-SHA256
-- | UTF-8 bytes of a String: what curl's argv, a file or a pipe carries.
-- BSC.pack keeps only the low 8 bits of each Char, so any non-ASCII code
-- point in code or env was signed as different bytes than it was sent as.
utf8Bytes :: String -> BS.ByteString
utf8Bytes = BS.pack . concatMap (map fromIntegral . encodeChar . ord)
  where
    encodeChar :: Int -> [Int]
    encodeChar c
      | c < 0x80 = [c]
      | c < 0x800 = [0xC0 + c `div` 0x40, 0x80 + c `mod` 0x40]
      | c < 0x10000 = [0xE0 + c `div` 0x1000, 0x80 + (c `div` 0x40) `mod` 0x40, 0x80 + c `mod` 0x40]
      | otherwise = [ 0xF0 + c `div` 0x40000, 0x80 + (c `div` 0x1000) `mod` 0x40
                    , 0x80 + (c `div` 0x40) `mod` 0x40, 0x80 + c `mod` 0x40 ]

hmacSha256 :: String -> String -> String
hmacSha256 secret message =
  let secretBS = utf8Bytes secret
      messageBS = utf8Bytes message
      mac = hmac secretBS messageBS :: HMAC SHA256
  in show (hmacGetDigest mac)

makeSignature :: String -> String -> String -> String -> String -> String
makeSignature secretKey timestamp method path body =
  -- Server verifies against the request path without its query string (conn.request_path)
  let signPath = takeWhile (/= '?') path
      message = timestamp ++ ":" ++ method ++ ":" ++ signPath ++ ":" ++ body
  in hmacSha256 secretKey message

-- | Auth headers as "-H" pairs. Callers never hand these to curl's argv:
-- curlRunWithInput / withHeaderConfig move them into a private -K config.
buildAuthHeaders :: String -> Maybe String -> String -> String -> String -> IO [String]
buildAuthHeaders publicKey maybeSecretKey method path body =
  case maybeSecretKey of
    Just secretKey -> do
      now <- getPOSIXTime
      let timestamp = show (floor now :: Integer)
      let signature = makeSignature secretKey timestamp method path body
      return [ "-H", "Authorization: Bearer " ++ publicKey
             , "-H", "X-Timestamp: " ++ timestamp
             , "-H", "X-Signature: " ++ signature
             ]
    Nothing ->
      return ["-H", "Authorization: Bearer " ++ publicKey]

-- Parse exit code from JSON response
parseExitCode :: String -> Int
parseExitCode resp =
  case jsonFieldRaw resp "exit_code" of
    Just ('-':v) | not (null (takeWhile isDigit v)) -> negate (read (takeWhile isDigit v))
    Just v | not (null (takeWhile isDigit v)) -> read (takeWhile isDigit v)
    _ -> 0

-- Text following "field": (whitespace skipped) in a JSON string, if present
jsonFieldRaw :: String -> String -> Maybe String
jsonFieldRaw json field = go json
  where
    needle = "\"" ++ field ++ "\""
    go [] = Nothing
    go s@(_:xs)
      | needle `isPrefixOf` s =
          case dropWhile (`elem` " \t\r\n") (drop (length needle) s) of
            (':':v) -> Just (dropWhile (`elem` " \t\r\n") v)
            _ -> go xs
      | otherwise = go xs

-- Decode a JSON string literal starting just after its opening '"'
decodeJsonString :: String -> Maybe String
decodeJsonString = go []
  where
    go acc ('"':_) = Just (reverse acc)
    go acc ('\\':c:r) = case c of
      '"'  -> go ('"'  : acc) r
      '\\' -> go ('\\' : acc) r
      '/'  -> go ('/'  : acc) r
      'b'  -> go ('\b' : acc) r
      'f'  -> go ('\f' : acc) r
      'n'  -> go ('\n' : acc) r
      'r'  -> go ('\r' : acc) r
      't'  -> go ('\t' : acc) r
      'u'  -> case hex4 r of
        Just (cp, r1) ->
          if cp >= 0xD800 && cp <= 0xDBFF
            then case r1 of
              ('\\':'u':r2) -> case hex4 r2 of
                Just (lo, r3) | lo >= 0xDC00 && lo <= 0xDFFF ->
                  go (chr (0x10000 + (cp - 0xD800) * 0x400 + (lo - 0xDC00)) : acc) r3
                Just (_, r3) -> go ('\xFFFD' : acc) r3
                Nothing -> go ('\xFFFD' : acc) r1
              _ -> go ('\xFFFD' : acc) r1
            else if cp >= 0xDC00 && cp <= 0xDFFF
              then go ('\xFFFD' : acc) r1
              else go (chr cp : acc) r1
        Nothing -> go (c : acc) r
      _ -> go (c : acc) r
    go acc (c:r) = go (c : acc) r
    go _ [] = Nothing
    hex4 s =
      let (h, rest) = splitAt 4 s
      in if length h == 4 && all isHexDigit h
           then case readHex h of
             [(n, "")] -> Just (n, rest)
             _ -> Nothing
           else Nothing

-- Extract JSON string (or numeric) field with escape decoding
extractJsonString :: String -> String -> Maybe String
extractJsonString json field =
  case parseLogJson json of
    Just (LJObj kvs) -> case lookup field kvs of
      Just (LJStr s) -> Just s
      Just (LJNum n) -> Just n
      _ -> Nothing
    _ -> case jsonFieldRaw json field of
      Just ('"':value) -> decodeJsonString value
      Just v | not (null v) && (isDigit (head v) || head v == '-') -> Just (takeWhile (`notElem` ",} \t\r\n") v)
      _ -> Nothing

-- Snapshot command
snapshotCommand :: SnapshotOpts -> IO ()
snapshotCommand opts = do
  apiKey <- getApiKey
  case snapAction opts of
    SnapshotList -> do
      (_, stdout, _) <- curlGet apiKey (apiBase ++ "/snapshots")
      putStrLn stdout
    SnapshotInfo sid -> do
      (_, stdout, _) <- curlGet apiKey ((apiBase ++ "/snapshots/") ++ validateResourceId sid)
      putStrLn stdout
    SnapshotDelete sid -> do
      result <- curlDeleteWithSudo apiKey ((apiBase ++ "/snapshots/") ++ validateResourceId sid)
      case result of
        SudoSuccess _ -> putStrLn $ green ++ "Snapshot deleted: " ++ sid ++ reset
        SudoCancelled -> exitFailure
        SudoError msg -> do
          hPutStrLn stderr $ red ++ "Error: " ++ msg ++ reset
          exitFailure
    SnapshotRestore sid -> do
      hPutStrLn stderr $ "Restoring from snapshot " ++ sid ++ "..."
      (_, stdout, _) <- curlPost apiKey ((apiBase ++ "/snapshots/") ++ validateResourceId sid ++ "/restore") "{}"
      putStrLn $ green ++ "Snapshot restored: " ++ sid ++ reset
      putStrLn stdout
    SnapshotLock sid -> do
      (_, _, _) <- curlPost apiKey ((apiBase ++ "/snapshots/") ++ validateResourceId sid ++ "/lock") "{}"
      putStrLn $ green ++ "Snapshot locked: " ++ sid ++ reset
    SnapshotUnlock sid -> do
      result <- curlPostWithSudo apiKey ((apiBase ++ "/snapshots/") ++ validateResourceId sid ++ "/unlock") "{}"
      case result of
        SudoSuccess _ -> putStrLn $ green ++ "Snapshot unlocked: " ++ sid ++ reset
        SudoCancelled -> exitFailure
        SudoError msg -> do
          hPutStrLn stderr $ red ++ "Error: " ++ msg ++ reset
          exitFailure
    SnapshotClone sid -> do
      case snapCloneType opts of
        Nothing -> do
          hPutStrLn stderr "Error: --type (session|service) required for clone"
          exitFailure
        Just cloneType -> do
          let nameJSON = maybe "" (\n -> ",\"name\":\"" ++ escapeJSON n ++ "\"") (snapCloneName opts)
          let portsJSON = maybe "" (\p -> ",\"ports\":[" ++ portsCsv p ++ "]") (snapClonePorts opts)
          let shellJSON = maybe "" (\s -> ",\"shell\":\"" ++ escapeJSON s ++ "\"") (snapCloneShell opts)
          let json = "{\"type\":\"" ++ escapeJSON cloneType ++ "\"" ++ nameJSON ++ portsJSON ++ shellJSON ++ "}"
          hPutStrLn stderr $ "Cloning snapshot " ++ sid ++ " to create new " ++ cloneType ++ "..."
          (_, stdout, _) <- curlPost apiKey ((apiBase ++ "/snapshots/") ++ validateResourceId sid ++ "/clone") json
          putStrLn $ green ++ "Snapshot cloned" ++ reset
          putStrLn stdout

-- Image command
imageCommand :: ImageOpts -> IO ()
imageCommand opts = do
  apiKey <- getApiKey
  case imgAction opts of
    ImageList -> do
      (_, stdout, _) <- curlGet apiKey (apiBase ++ "/images")
      putStrLn stdout
    ImageListFiltered f -> do
      if f `elem` ["owned", "shared", "public"]
        then do
          stdout <- imageList (Just f)
          putStrLn stdout
        else do
          hPutStrLn stderr $ red ++ "Error: invalid image filter: " ++ f ++ " (must be owned, shared, or public)" ++ reset
          exitFailure
    ImageUsageError msg -> do
      hPutStrLn stderr $ red ++ "Error: " ++ msg ++ reset
      hPutStrLn stderr "Usage: un.hs image [--list|--owned|--shared|--public|--grant ID KEY|--revoke ID KEY|--trusted ID|--transfer ID KEY|--publish ID --source-type TYPE [--description TEXT]]"
      exitFailure
    ImageGrant iid key -> do
      success <- imageGrantAccess iid key
      if success
        then putStrLn $ green ++ "Image " ++ iid ++ " access granted to " ++ key ++ reset
        else do
          hPutStrLn stderr $ red ++ "Error: Failed to grant access" ++ reset
          exitFailure
    ImageRevoke iid key -> do
      success <- imageRevokeAccess iid key
      if success
        then putStrLn $ green ++ "Image " ++ iid ++ " access revoked from " ++ key ++ reset
        else do
          hPutStrLn stderr $ red ++ "Error: Failed to revoke access" ++ reset
          exitFailure
    ImageTrusted iid -> do
      body <- imageListTrusted iid
      let keyList fields = case lookup "trusted_keys" fields of
            Just (LJArr xs) -> Just xs
            _ -> case lookup "trusted" fields of
              Just (LJArr xs) -> Just xs
              _ -> Nothing
      let keys = case parseLogJson body of
            Just (LJObj fields) -> keyList fields
            _ -> Nothing
      case keys of
        Nothing -> do
          hPutStrLn stderr $ red ++ "Error: Invalid response format" ++ reset
          hPutStrLn stderr body
          exitFailure
        Just [] -> putStrLn "No trusted API keys."
        Just xs -> forM_ xs $ \k -> case k of
          LJStr s -> putStrLn s
          LJObj fs | Just (LJStr s) <- lookup "api_key" fs -> putStrLn s
          _ -> return ()
    ImageTransfer iid key -> do
      success <- imageTransfer iid key
      if success
        then putStrLn $ green ++ "Image " ++ iid ++ " transferred to " ++ key ++ reset
        else do
          hPutStrLn stderr $ red ++ "Error: Failed to transfer image" ++ reset
          exitFailure
    ImageInfo iid -> do
      (_, stdout, _) <- curlGet apiKey ((apiBase ++ "/images/") ++ validateResourceId iid)
      putStrLn stdout
    ImageDelete iid -> do
      result <- curlDeleteWithSudo apiKey ((apiBase ++ "/images/") ++ validateResourceId iid)
      case result of
        SudoSuccess _ -> putStrLn $ green ++ "Image deleted: " ++ iid ++ reset
        SudoCancelled -> exitFailure
        SudoError msg -> do
          hPutStrLn stderr $ red ++ "Error: " ++ msg ++ reset
          exitFailure
    ImageLock iid -> do
      (_, stdout, _) <- curlPost apiKey ((apiBase ++ "/images/") ++ validateResourceId iid ++ "/lock") "{}"
      putStrLn $ green ++ "Image locked: " ++ iid ++ reset
    ImageUnlock iid -> do
      result <- curlPostWithSudo apiKey ((apiBase ++ "/images/") ++ validateResourceId iid ++ "/unlock") "{}"
      case result of
        SudoSuccess _ -> putStrLn $ green ++ "Image unlocked: " ++ iid ++ reset
        SudoCancelled -> exitFailure
        SudoError msg -> do
          hPutStrLn stderr $ red ++ "Error: " ++ msg ++ reset
          exitFailure
    ImagePublish sourceId -> do
      case imgSourceType opts of
        Nothing -> do
          hPutStrLn stderr $ red ++ "Error: --source-type required (service or snapshot)" ++ reset
          exitFailure
        Just sourceType -> do
          let nameJSON = maybe "" (\n -> ",\"name\":\"" ++ escapeJSON n ++ "\"") (imgName opts)
          let descJSON = maybe "" (\d -> ",\"description\":\"" ++ escapeJSON d ++ "\"") (imgDescription opts)
          let json = "{\"source_type\":\"" ++ escapeJSON sourceType ++ "\",\"source_id\":\"" ++ escapeJSON sourceId ++ "\"" ++ nameJSON ++ descJSON ++ "}"
          (_, stdout, _) <- curlPost apiKey (apiBase ++ "/images") json
          putStrLn $ green ++ "Image published" ++ reset
          putStrLn stdout
    ImageVisibility iid -> do
      case imgVisibilityMode opts of
        Nothing -> do
          hPutStrLn stderr $ red ++ "Error: --visibility requires MODE (private, unlisted, or public)" ++ reset
          exitFailure
        Just mode -> do
          let json = "{\"visibility\":\"" ++ escapeJSON mode ++ "\"}"
          (_, stdout, _) <- curlPost apiKey ((apiBase ++ "/images/") ++ validateResourceId iid ++ "/visibility") json
          putStrLn $ green ++ "Image visibility set to " ++ mode ++ ": " ++ iid ++ reset
    ImageSpawn iid -> do
      let nameJSON = maybe "" (\n -> "\"name\":\"" ++ escapeJSON n ++ "\"") (imgName opts)
      let portsJSON = maybe "" (\p -> ",\"ports\":[" ++ portsCsv p ++ "]") (imgPorts opts)
      let json = if null nameJSON then "{" ++ (if null portsJSON then "" else drop 1 portsJSON) ++ "}"
                 else "{" ++ nameJSON ++ portsJSON ++ "}"
      (_, stdout, _) <- curlPost apiKey ((apiBase ++ "/images/") ++ validateResourceId iid ++ "/spawn") json
      putStrLn $ green ++ "Service spawned from image" ++ reset
      putStrLn stdout
    ImageClone iid -> do
      let nameJSON = maybe "" (\n -> "\"name\":\"" ++ escapeJSON n ++ "\"") (imgName opts)
      let descJSON = maybe "" (\d -> (if null nameJSON then "" else ",") ++ "\"description\":\"" ++ escapeJSON d ++ "\"") (imgDescription opts)
      let json = "{" ++ nameJSON ++ descJSON ++ "}"
      (_, stdout, _) <- curlPost apiKey ((apiBase ++ "/images/") ++ validateResourceId iid ++ "/clone") json
      putStrLn $ green ++ "Image cloned" ++ reset
      putStrLn stdout

-- Languages cache functions
-- | Nothing when HOME is unset/empty: we skip caching rather than write to CWD.
getLanguagesCachePath :: IO (Maybe FilePath)
getLanguagesCachePath = fmap (++ "/.unsandbox/languages.json") <$> getHomeDir

loadLanguagesCache :: IO (Maybe [String])
loadLanguagesCache = do
  mCachePath <- getLanguagesCachePath
  case mCachePath of
    Nothing -> return Nothing
    Just cachePath -> loadLanguagesCacheFrom cachePath

loadLanguagesCacheFrom :: FilePath -> IO (Maybe [String])
loadLanguagesCacheFrom cachePath = do
  -- Refuse a symlinked cache (lstat): never follow it to another file
  st <- try (System.Posix.Files.getSymbolicLinkStatus cachePath) :: IO (Either IOError System.Posix.Files.FileStatus)
  exists <- case st of
    Right fs | System.Posix.Files.isRegularFile fs -> doesFileExist cachePath
    _ -> return False
  if not exists
    then return Nothing
    else do
      -- Check if cache is fresh (< 1 hour old)
      modTime <- getModificationTime cachePath
      now <- getCurrentTime
      let ageSeconds = floor $ diffUTCTime now modTime
      if ageSeconds >= languagesCacheTtl
        then return Nothing
        else do
          content <- readFile cachePath
          return $ extractJsonArray content "languages"
  where
    doesFileExist path = do
      result <- try (readFile path) :: IO (Either IOError String)
      case result of
        Left _ -> return False
        Right _ -> return True
    getModificationTime path = do
      status <- System.Posix.Files.getFileStatus path
      return $ posixSecondsToUTCTime $ realToFrac $ System.Posix.Files.modificationTime status
    getCurrentTime = Data.Time.Clock.getCurrentTime

saveLanguagesCache :: [String] -> IO ()
saveLanguagesCache languages = do
  mCachePath <- getLanguagesCachePath
  maybe (return ()) (saveLanguagesCacheTo languages) mCachePath

saveLanguagesCacheTo :: [String] -> FilePath -> IO ()
saveLanguagesCacheTo languages cachePath = do
  let cacheDir = takeDirectory cachePath
  -- Create directory if needed
  createDirectoryIfMissing True cacheDir
  now <- getPOSIXTime
  let timestamp = show (floor now :: Integer)
  let langsJson = "[" ++ intercalate "," (map (\l -> "\"" ++ l ++ "\"") languages) ++ "]"
  let content = "{\"languages\":" ++ langsJson ++ ",\"timestamp\":" ++ timestamp ++ "}"
  -- 0600, atomic, refuses a symlinked target
  writePrivateFile cachePath content
  `catch` (\(_ :: IOError) -> return ())  -- Cache failures are non-fatal
  where
    takeDirectory path = reverse $ dropWhile (/= '/') $ reverse path

-- Languages command
languagesCommand :: LanguagesOpts -> IO ()
languagesCommand opts = do
  apiKey <- getApiKey

  -- Try cache first
  cached <- loadLanguagesCache
  langs <- case cached of
    Just languages -> return languages
    Nothing -> do
      (_, stdout, _) <- curlGet apiKey (apiBase ++ "/languages")
      let languages = maybe [] id (extractJsonArray stdout "languages")
      -- Save to cache
      when (not (null languages)) $ saveLanguagesCache languages
      return languages

  let jsonOutput = langJson opts
  if jsonOutput
    then do
      -- Extract languages array and print as JSON
      putStrLn $ "[" ++ intercalate "," (map (\l -> "\"" ++ l ++ "\"") langs) ++ "]"
    else do
      -- Print each language on its own line
      mapM_ putStrLn langs

-- Extract JSON array of strings from response
extractJsonArray :: String -> String -> Maybe [String]
extractJsonArray json field =
  let needle = "\"" ++ field ++ "\":["
      rest = dropWhile (not . isPrefixOf needle) (tails json)
  in case rest of
       (x:_) -> Just $ parseArrayItems $ drop (length needle) x
       _ -> Nothing
  where
    tails [] = [[]]
    tails s@(_:xs) = s : tails xs

    parseArrayItems :: String -> [String]
    parseArrayItems s = go (dropWhile (`elem` " \t\n") s) []
      where
        go (']':_) acc = reverse acc
        go ('"':rest) acc =
          let (item, remaining) = span (/= '"') rest
          in go (dropWhile (`elem` ",] \t\n") (drop 1 remaining)) (item : acc)
        go (_:rest) acc = go rest acc
        go [] acc = reverse acc

-- Key command
keyCommand :: KeyOpts -> IO ()
keyCommand opts | keyRotate opts = rotateKeyCommand (keyOtp opts)
keyCommand opts = do
  apiKey <- getApiKey

  if keyBuyCredit opts
    then buyCreditKey apiKey
    else validateKey apiKey

-- | POST a curl config (on stdin, -K -) with extra args; response headers go
-- to a private temp file (-D, always removed). Throws ApiError on 402 /
-- credit-403 / 429. Returns (curl exit code, HTTP status, body).
curlConfigPost :: [String] -> String -> IO (ExitCode, Int, String)
curlConfigPost args config = do
  (ec, code, body, hdrs) <- curlConfigPostRaw args config
  checkHttpLimits code body hdrs
  return (ec, code, body)

-- | curlConfigPost without the ApiError check; also returns the raw response
-- headers. Returns (curl exit code, HTTP status, body, headers).
curlConfigPostRaw :: [String] -> String -> IO (ExitCode, Int, String, String)
curlConfigPostRaw args config = do
  tmpDir <- getTemporaryDirectory
  (hdrPath, h) <- openTempFile tmpDir "un_hs_resp.hdr"
  hClose h
  (ec, out, hdrs) <- (do
      (ec', out', _) <- readProcessWithExitCode "curl"
        (["-s", "--connect-timeout", "30", "--max-time", "120",
          "-D", hdrPath, "-X", "POST", "-w", "\n%{http_code}", "-K", "-"] ++ args) config
      hdrs' <- BSC.readFile hdrPath
      return (ec', out', BSC.unpack hdrs'))
    `finally` (removeFile hdrPath `catch` (\(_ :: IOError) -> return ()))
  let allLines = lines out
      (bodyLines, statusLines) = splitAt (length allLines - 1) allLines
      code = case statusLines of
        [st] | not (null (filter isDigit st)) -> read (filter isDigit st)
        _ -> 0
      body = intercalate "\n" bodyLines
  return (ec, code, body, hdrs)

-- POST /keys/validate, empty body, signed; headers reach curl on stdin (-K -)
keyValidatePost :: String -> Maybe String -> IO (Int, String)
keyValidatePost publicKey mSecret = do
  let path = "/keys/validate"
  authHeaders <- buildAuthHeaders publicKey mSecret "POST" path ""
  let headers = ["Content-Type: application/json"] ++ fst (splitHeaderArgs authHeaders)
      config = headerConfig headers
  (ec, code, body) <- curlConfigPost [apiBase ++ path] config
  return (if ec /= ExitSuccess && code == 0 then 0 else code, body)

-- Validate API key and show status (CLI_SPEC.md "un key output")
validateKey :: String -> IO ()
validateKey _ = do
  (publicKey, mSecret) <- getApiKeys
  (code, resp) <- keyValidatePost publicKey mSecret
  let strField f = case jsonFieldRaw resp f of
        Just ('"':v) -> Just (takeWhile (/= '"') v)
        _ -> Nothing
      intField f = case jsonFieldRaw resp f of
        Just v@(c:_) | isDigit c || c == '-' ->
          let n = takeWhile (\x -> isDigit x || x == '-') v in Just (read n :: Integer)
        _ -> Nothing
  (state, reason) <- case code of
    200 -> do
      let st = case strField "status" of
            Just x -> x
            Nothing -> case jsonFieldRaw resp "valid" of
              Just v | "true" `isPrefixOf` v -> "active"
              _ -> "invalid"
      return (st, "status " ++ st)
    401 -> do
      let err = maybe "unauthorized" id (strField "error")
          st | err `elem` [":expired", "expired"] = "expired"
             | err `elem` [":suspended", "suspended"] = "suspended"
             | otherwise = "invalid"
      return (st, err)
    0 -> do
      hPutStrLn stderr $ red ++ "Error: request to " ++ apiBase ++ "/keys/validate failed" ++ reset
      exitWith (ExitFailure 1)
    _ -> do
      let msg = maybe (maybe "" id (strField "message")) id (strField "error")
      hPutStrLn stderr $ red ++ "Error: HTTP " ++ show code ++ " " ++ msg ++ reset
      exitWith (ExitFailure 4)
  case state of
    "active" -> do
      now <- getPOSIXTime
      let nowS = floor now :: Integer
          (expires, remaining) = case intField "valid_through" of
            Nothing -> ("N/A", "N/A")
            Just vt ->
              let secs = vt `div` 1000
                  exp' = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"
                           (posixSecondsToUTCTime (fromIntegral secs))
                  left = secs - nowS
                  rem' = if left <= 0 then "expired"
                         else show (left `div` 86400) ++ "d " ++ show ((left `mod` 86400) `div` 3600)
                              ++ "h " ++ show ((left `mod` 3600) `div` 60) ++ "m"
              in (exp', rem')
      putStrLn $ green ++ "Valid" ++ reset
      putStrLn $ "Public Key: " ++ publicKey
      -- Billing (ticket #155): "billing" wins; else derive from deprecated "tier"
      -- (-1 free, 0 demo, other credit). Tier itself is never printed.
      let billing = case strField "billing" of
            Just b | not (null b) -> b
            _ -> case intField "tier" of
              Just (-1) -> "free"
              Just 0 -> "demo"
              Just _ -> "credit"
              Nothing -> "N/A"
      putStrLn $ "Billing: " ++ billing
      putStrLn $ "Concurrency: " ++ maybe "N/A" show (intField "concurrency")
      case strField "credit_balance_usd" of
        Just c | billing == "credit" -> putStrLn $ "Credit: $" ++ c
        _ -> return ()
      putStrLn $ "Status: " ++ maybe "N/A" id (strField "status")
      putStrLn $ "Expires: " ++ expires
      putStrLn $ "Time Remaining: " ++ remaining
    "expired" -> do
      putStrLn $ red ++ "Expired" ++ reset
      putStrLn $ "Public Key: " ++ publicKey
      putStrLn $ yellow ++ "To buy credit: Visit " ++ portalBase ++ "/buy-credit?key=" ++ publicKey ++ reset
      exitWith (ExitFailure 3)
    "suspended" -> do
      putStrLn $ red ++ "Suspended" ++ reset
      putStrLn $ "Public Key: " ++ publicKey
      exitWith (ExitFailure 3)
    _ -> do
      putStrLn $ red ++ "Invalid" ++ reset
      putStrLn $ "Public Key: " ++ publicKey
      putStrLn $ "Reason: " ++ reason
      exitWith (ExitFailure 3)

-- un key --buy-credit: open our portal's buy credit page
buyCreditKey :: String -> IO ()
buyCreditKey _ = do
  (publicKey, _) <- getApiKeys
  let buyCreditUrl = portalBase ++ "/buy-credit?key=" ++ percentEncode publicKey
  unless (isSafeBrowserUrl buyCreditUrl) $ do
    hPutStrLn stderr $ "Error: refusing to open unsafe portal URL: " ++ show buyCreditUrl
    exitWith (ExitFailure 2)
  putStrLn "Opening buy credit page in browser..."
  putStrLn $ "If browser doesn't open, visit: " ++ buyCreditUrl
  -- No shell: our url (it carries a public key) travels as one argv entry.
  -- A missing opener (IOError) or a non-zero exit falls through to our next.
  let tryOpen browser = do
        r <- try (readProcessWithExitCode browser [buyCreditUrl] "") :: IO (Either IOError (ExitCode, String, String))
        return $ case r of
          Right (ExitSuccess, _, _) -> True
          _ -> False
  opened <- tryOpen "xdg-open"
  unless opened $ do
    _ <- tryOpen "sensible-browser"
    return ()

-- | RFC 3986 percent-encoding of UTF-8 bytes; keeps only unreserved chars.
percentEncode :: String -> String
percentEncode = concatMap enc . BS.unpack . utf8Bytes
  where
    enc b
      | isUnreserved c = [c]
      | otherwise = '%' : hex2 (fromIntegral b)
      where c = chr (fromIntegral b)
    isUnreserved c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
                     || (c >= '0' && c <= '9') || c `elem` "-._~"
    hex2 :: Int -> String
    hex2 n = [hexDigit (n `div` 16), hexDigit (n `mod` 16)]
    hexDigit d = "0123456789ABCDEF" !! d

-- | Strict browser URL check: http(s) scheme, a non-empty host that does not
-- start with '-' (never an opener option), and no control chars, whitespace
-- or non-ASCII anywhere.
isSafeBrowserUrl :: String -> Bool
isSafeBrowserUrl url = all okChar url && case schemeRest of
    Just rest ->
      let host = takeWhile (`notElem` "/?#") rest
      in not (null host) && head host /= '-'
    Nothing -> False
  where
    okChar c = ord c > 0x20 && ord c < 0x7f
    lower = map toLower url
    schemeRest
      | "https://" `isPrefixOf` lower = Just (drop 8 url)
      | "http://" `isPrefixOf` lower = Just (drop 7 url)
      | otherwise = Nothing

-- ============================================================================
-- un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)
-- ============================================================================

-- | The accounts.csv our credentials came from, or Nothing (env vars).
-- Mirrors getApiKeys' priority order.
credentialsCsvPath :: IO (Maybe FilePath)
credentialsCsvPath = do
  mHome <- getHomeDir
  mIdx <- readIORef cliAccountIndex
  publicKey <- lookupEnv "UNSANDBOX_PUBLIC_KEY"
  secretKey <- lookupEnv "UNSANDBOX_SECRET_KEY"
  apiKey <- lookupEnv "UNSANDBOX_API_KEY"
  defaultIndexStr <- lookupEnv "UNSANDBOX_ACCOUNT"
  let defaultIndex = parseEnvAccountIndex defaultIndexStr
      fromCsv idx = do
        c1 <- loadHomeCredentials mHome idx
        case (c1, mHome) of
          (Just _, Just home) -> return (Just (home ++ "/.unsandbox/accounts.csv"))
          _ -> do
            c2 <- loadCredentialsFromCsv "accounts.csv" idx
            return $ maybe Nothing (const (Just "accounts.csv")) c2
  case (mIdx, publicKey, secretKey, apiKey) of
    (Just idx, _, _, _) -> fromCsv idx
    (Nothing, Just _, Just _, _) -> return Nothing
    (Nothing, _, _, Just _) -> return Nothing
    _ -> fromCsv defaultIndex

-- | --domains a.com,b.com -> ,"custom_domains":["a.com","b.com"] (blank pieces dropped)
customDomainsJson :: String -> String
customDomainsJson raw =
  case filter (not . null) (map trimDomain (splitOnChar ',' raw)) of
    [] -> ""
    ds -> ",\"custom_domains\":[" ++ intercalate "," (map (\d -> "\"" ++ escapeJSON d ++ "\"") ds) ++ "]"
  where
    trimDomain = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')

-- | Split on a separator, keeping empty pieces (so join restores the input exactly)
splitOnChar :: Char -> String -> [String]
splitOnChar c str = case break (== c) str of
  (a, []) -> [a]
  (a, _:rest) -> a : splitOnChar c rest

-- | Write a file 0600, atomically: refuse a symlinked target, write a fresh
-- O_EXCL temp (openTempFile creates it 0600) in our same directory, then
-- rename it over path. Our temp is removed on any failure.
writePrivateFile :: FilePath -> String -> IO ()
writePrivateFile path content = writePrivateFileMode path content 0o600

-- | writePrivateFile with an explicit owner-only mode (e.g. 0o700 for an
-- executable bootstrap dump). Same atomic, symlink-refusing temp + rename.
writePrivateFileMode :: FilePath -> String -> FileMode -> IO ()
writePrivateFileMode path content mode = writePrivateBytesMode path (utf8Bytes content) mode

-- | Raw-bytes form of writePrivateFileMode (binary-safe, e.g. artifacts).
writePrivateBytesMode :: FilePath -> BS.ByteString -> FileMode -> IO ()
writePrivateBytesMode path bytes mode = do
  st <- try (System.Posix.Files.getSymbolicLinkStatus path) :: IO (Either IOError System.Posix.Files.FileStatus)
  case st of
    Right fs | System.Posix.Files.isSymbolicLink fs ->
      ioError (userError (path ++ ": refusing to write through a symlink"))
    _ -> return ()
  (tmp, h) <- openTempFile (takeDirectory path) ("." ++ takeFileName path ++ ".tmp")
  (do System.Posix.Files.setFileMode tmp mode
      BS.hPut h bytes
      hClose h
      System.Posix.Files.rename tmp path)
    `onException` (do
      hClose h
      _ <- try (removeFile tmp) :: IO (Either IOError ())
      return ())

-- | Replace the secret on the line whose first field equals publicKey. Every
-- other line, field, comment and the order stay as they are. Temp file + rename.
rewriteAccountsCsv :: FilePath -> String -> String -> IO Bool
rewriteAccountsCsv path publicKey newSecret = do
  content <- BSC.unpack <$> BS.readFile path
  let trim = reverse . dropWhile (`elem` " \t\r") . reverse . dropWhile (`elem` " \t\r")
      step (done, acc) line
        | done = (True, line : acc)
        | null (trim line) || "#" `isPrefixOf` trim line = (False, line : acc)
        | otherwise = case splitOnChar ',' line of
            (pk : _ : rest) | trim pk == publicKey ->
              (True, intercalate "," (pk : newSecret : rest) : acc)
            _ -> (False, line : acc)
      (changed, revLines) = foldl step (False, []) (splitOnChar '\n' content)
  if not changed
    then return False
    else do
      -- writePrivateFile: 0600 temp in our same directory + rename
      writePrivateFile path (intercalate "\n" (reverse revLines))
      return True

-- | Escape a value for a curl config file string
curlConfigQuote :: String -> String
curlConfigQuote v = "\"" ++ concatMap esc v ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    -- Drop every control char (\0, \r, \n, DEL, ...): a raw newline would
    -- end our quoted value and let a header inject its own curl directives.
    esc c
      | ord c < 0x20 || ord c == 0x7f = ""
      | otherwise = [c]

-- | POST /keys/self/rotate-secret with a fresh signature. Headers reach curl
-- via a config on stdin, never on its command line. Returns (status, body,
-- response headers); 402 / credit-403 / 429 are reported by rotateKeyCommand
-- so our OTP challenge file is handled first.
rotatePost :: String -> String -> Maybe (String, String) -> IO (Int, String, String)
rotatePost publicKey secretKey sudo = do
  let path = "/keys/self/rotate-secret"
      body = "{}"
  authHeaders <- buildAuthHeaders publicKey (Just secretKey) "POST" path body
  let sudoHeaders = case sudo of
        Just (otp, challenge) -> ["X-Sudo-OTP: " ++ otp, "X-Sudo-Challenge: " ++ challenge]
        Nothing -> []
      headers = ["Content-Type: application/json"] ++ fst (splitHeaderArgs authHeaders) ++ sudoHeaders
      config = headerConfig headers
  (_, code, respBody, respHdrs) <- curlConfigPostRaw ["--data-binary", body, apiBase ++ path] config
  return (code, respBody, respHdrs)

rotateKeyCommand :: Maybe String -> IO ()
rotateKeyCommand mOtp = do
  (publicKey, mSecret) <- getApiKeys
  secretKey <- case mSecret of
    Just sk -> return sk
    Nothing -> do
      hPutStrLn stderr "Error: rotation needs UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY"
      exitWith (ExitFailure 3)
  mHome <- getHomeDir
  home <- case mHome of
    Just h -> return h
    Nothing -> do
      hPutStrLn stderr "Error: HOME is not set; cannot store our rotation challenge in ~/.unsandbox"
      exitWith (ExitFailure 2)
  let unsandboxDir = home ++ "/.unsandbox"
      digest = show (hashWith SHA256 (BSC.pack publicKey))
      challengeFile = unsandboxDir ++ "/rotate-" ++ take 16 digest ++ ".challenge"
      strip = reverse . dropWhile (`elem` " \t\r\n") . reverse . dropWhile (`elem` " \t\r\n")
      removeChallenge = do
        _ <- try (System.Posix.Files.removeLink challengeFile) :: IO (Either IOError ())
        return ()
      failWith (code, body, hdrs) = do
        limits <- try (checkHttpLimits code body hdrs) :: IO (Either ApiError ())
        case limits of
          Left e -> do
            mapM_ (hPutStrLn stderr) (apiErrorLines e)
            exitWith (ExitFailure 4)
          Right () -> failOther (code, body)
      failOther (code, body)
        | code == 403 && extractJsonString body "error" == Just "email_required" = do
            hPutStrLn stderr "Error: this key has no email; add one or use POST /keys/recover"
            exitWith (ExitFailure 3)
        | code == 401 = do
            hPutStrLn stderr "Error: authentication failed"
            exitWith (ExitFailure 3)
        | otherwise = do
            let msg = case (extractJsonString body "message", extractJsonString body "error") of
                  (Just m, _) -> m
                  (_, Just e) -> e
                  _ -> "HTTP " ++ show code
            hPutStrLn stderr $ "Error: " ++ msg
            exitWith (ExitFailure 4)

  result <- case mOtp of
    Just otp -> do
      saved <- try (BSC.unpack <$> BS.readFile challengeFile) :: IO (Either IOError String)
      case saved of
        Left _ -> do
          hPutStrLn stderr "Error: no rotation in progress; run: un key --rotate"
          exitWith (ExitFailure 2)
        Right challenge -> do
          r@(status, _, _) <- rotatePost publicKey secretKey (Just (strip otp, strip challenge))
          -- Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx
          -- so a mistyped code or a rate limit can be retried.
          when ((status >= 200 && status < 300) || status == 404 || status == 410)
            removeChallenge
          return (Just r)
    Nothing -> do
      r@(code, body, _) <- rotatePost publicKey secretKey Nothing
      if code /= 428
        then return (Just r)
        else do
          let challenge = maybe "" id (extractJsonString body "challenge_id")
          tty <- hIsTerminalDevice stdin
          if tty
            then do
              hPutStrLn stderr "One-time code emailed to the key owner."
              hPutStr stderr "Code: "
              hFlush stderr
              otp <- strip <$> getLine
              when (null otp) $ do
                hPutStrLn stderr "Error: cancelled"
                exitFailure
              Just <$> rotatePost publicKey secretKey (Just (otp, challenge))
            else do
              existed <- System.Posix.Files.fileExist unsandboxDir
              unless existed $ do
                createDirectoryIfMissing True unsandboxDir
                System.Posix.Files.setFileMode unsandboxDir 0o700
              writePrivateFile challengeFile challenge
              putStrLn "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE"
              return Nothing

  case result of
    Nothing -> return ()
    Just r@(code, body, _) -> do
      when (code /= 200) $ failWith r
      newSecret <- case extractJsonString body "secret" of
        Just sk | not (null sk) -> return sk
        _ -> do
          hPutStrLn stderr "Error: API returned no secret"
          exitWith (ExitFailure 4)
      csvPath <- credentialsCsvPath
      updated <- case csvPath of
        Just p -> rewriteAccountsCsv p publicKey newSecret
        Nothing -> return False
      case csvPath of
        Just p | updated ->
          putStrLn $ "Secret rotated. Updated " ++ p ++ " (public key " ++ publicKey ++ ")."
        _ -> do
          putStrLn $ "New secret (shown once, store it now): " ++ newSecret
          putStrLn "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret."

-- ============================================================================
-- un paas logs: fetch or stream platform logs (partner keys)
-- ============================================================================

paasLogsHelp :: String
paasLogsHelp = unlines
  [ "Usage: un.hs paas logs [options]"
  , ""
  , "Fetch or stream PaaS production logs."
  , ""
  , "Sources:"
  , "  --all              All sources (default)"
  , "  --api              API server logs"
  , "  --portal           Portal server logs"
  , "  --pool NODE        Pool node logs (e.g., cammy, ai)"
  , "  --source SOURCE    Source string (api, portal, pool/cammy, all)"
  , ""
  , "Options:"
  , "  --lines N, -n N    Number of lines (default: 100, max: 10000)"
  , "  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)"
  , "  --grep PATTERN     Filter log lines by pattern"
  , "  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit"
  , "  --follow, -f       Follow logs in real-time (Ctrl+C to stop)"
  , "  --json             Output raw JSON response"
  , "  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)"
  , "  -p KEY             Public key"
  , "  -k KEY             Secret key"
  , "  -h                 Show this help"
  , ""
  , "Requires a partner API key with log access enabled."
  ]

data PaasLogsOpts = PaasLogsOpts
  { plSource :: String
  , plLines :: Int
  , plSince :: Maybe String
  , plGrep :: Maybe String
  , plLevel :: Maybe String
  , plJson :: Bool
  , plFollow :: Bool
  , plCursor :: Maybe FilePath
  , plPublicKey :: Maybe String
  , plSecretKey :: Maybe String
  , plHelp :: Bool
  }

defaultPaasLogsOpts :: PaasLogsOpts
defaultPaasLogsOpts = PaasLogsOpts "all" 100 Nothing Nothing Nothing False False Nothing Nothing Nothing False

parsePaasLogs :: [String] -> PaasLogsOpts -> PaasLogsOpts
parsePaasLogs [] o = o
parsePaasLogs (a:_) o
  | a `elem` ["-h", "--help"] = o { plHelp = True }
parsePaasLogs ("-p":v:rest) o = parsePaasLogs rest o { plPublicKey = Just v }
parsePaasLogs ("-k":v:rest) o = parsePaasLogs rest o { plSecretKey = Just v }
parsePaasLogs ("--source":v:rest) o = parsePaasLogs rest o { plSource = v }
parsePaasLogs ("--all":rest) o = parsePaasLogs rest o { plSource = "all" }
parsePaasLogs ("--api":rest) o = parsePaasLogs rest o { plSource = "api" }
parsePaasLogs ("--portal":rest) o = parsePaasLogs rest o { plSource = "portal" }
parsePaasLogs ("--pool":v:rest) o = parsePaasLogs rest o { plSource = "pool/" ++ v }
parsePaasLogs (a:v:rest) o
  | a `elem` ["--lines", "-n"] = parsePaasLogs rest o { plLines = clampLines v }
  | a `elem` ["--level", "-l"] = parsePaasLogs rest o { plLevel = Just v }
  where
    clampLines s = case reads s :: [(Integer, String)] of
      [(n, rest')] | all (`elem` " \t") rest' -> fromIntegral (max 1 (min 10000 n))
      _ -> 1
parsePaasLogs ("--since":v:rest) o = parsePaasLogs rest o { plSince = Just v }
parsePaasLogs ("--grep":v:rest) o = parsePaasLogs rest o { plGrep = Just v }
parsePaasLogs ("--cursor-file":v:rest) o = parsePaasLogs rest o { plCursor = Just v }
parsePaasLogs ("--json":rest) o = parsePaasLogs rest o { plJson = True }
parsePaasLogs (a:rest) o
  | Just v <- stripPrefix "--cursor-file=" a =  -- empty value -> our default cursor
      parsePaasLogs rest o { plCursor = if null v then Nothing else Just v }
  | a `elem` ["-f", "--follow"] = parsePaasLogs rest o { plFollow = True }
  | not (null a) && head a /= '-' = parsePaasLogs rest o { plSource = a }
  | otherwise = parsePaasLogs rest o

-- | Shared with every other SDK: ~/.unsandbox/paas_log_cursor
-- Nothing when HOME is unset/empty: we skip our cursor rather than write to CWD.
defaultLogCursorPath :: IO (Maybe FilePath)
defaultLogCursorPath = fmap (++ "/.unsandbox/paas_log_cursor") <$> getHomeDir

-- | "<seconds>s" since our last successful fetch (at least 5s), or Nothing
readLogCursor :: Maybe FilePath -> IO (Maybe String)
readLogCursor Nothing = return Nothing
readLogCursor (Just path) = do
  -- never follow a symlink planted at our cursor path (missing file -> Nothing)
  r <- try (do
      st <- System.Posix.Files.getSymbolicLinkStatus path
      if System.Posix.Files.isSymbolicLink st
        then ioError (userError ("refusing to read through symlink: " ++ path))
        else BSC.unpack <$> BS.readFile path) :: IO (Either IOError String)
  now <- getPOSIXTime
  let nowS = floor now :: Integer
  return $ case r of
    Right content -> case reads content :: [(Integer, String)] of
      [(ts, rest)] | ts > 0 && all (`elem` " \t\r\n") rest -> Just (show (max 5 (nowS - ts)) ++ "s")
      _ -> Nothing
    Left _ -> Nothing

-- | Best effort: unix seconds + "\n", 0600, atomic, never through a symlink
writeLogCursor :: Maybe FilePath -> IO ()
writeLogCursor Nothing = return ()
writeLogCursor (Just path) = do
  _ <- try (do
      let dir = takeDirectory path
      defPath <- defaultLogCursorPath
      -- only our own ~/.unsandbox is created / tightened; a custom
      -- --cursor-file parent is never created or chmod'ed
      when (fmap takeDirectory defPath == Just dir) $ do
        createDirectoryIfMissing True dir
        System.Posix.Files.setFileMode dir 0o700
      now <- getPOSIXTime
      writePrivateFile path (show (floor now :: Integer) ++ "\n")) :: IO (Either SomeException ())
  return ()

logScalar :: LogJson -> String
logScalar (LJStr s) = s
logScalar (LJNum n) = n
logScalar (LJBool b) = if b then "true" else "false"
logScalar _ = ""

-- | One log entry: strings as-is, {source,line} as "%-12s %s", {line} as line
printLogEntry :: LogJson -> IO ()
printLogEntry (LJObj fields) =
  case lookup "source" fields of
    Just (LJStr src) -> putStrLn (src ++ replicate (12 - length src) ' ' ++ " " ++ line)
    _ -> putStrLn line
  where
    line = maybe "" logScalar (lookup "line" fields)
printLogEntry LJNull = putStrLn "null"
printLogEntry v = putStrLn (logScalar v)

-- | stderr lines for a 402 / credit-403 / 429 ApiError
paasLimitLines :: ApiError -> [String]
paasLimitLines e
  | apiErrorStatus e == 429 =
      "Error: rate limited, retry later"
      : maybe [] (\n -> ["Retry after " ++ show n ++ "s"]) (apiErrorRetryAfter e)
  | otherwise =
      [ "Error: HTTP " ++ show (apiErrorStatus e) ++ " payment required: " ++ apiErrorMessage e
      , maybe ("Visit " ++ portalBase ++ "/buy-credit to add credit") ("Top up credit: " ++) (apiErrorUrl e)
      ]

-- | stderr lines for a non-200 logs response
paasErrorLines :: Int -> String -> String -> IO [String]
paasErrorLines status body headers = do
  r <- try (checkHttpLimits status body headers) :: IO (Either ApiError ())
  return $ case r of
    Left e -> paasLimitLines e
    Right () -> case status of
      0 -> ["Error: Network error fetching logs"]
      401 -> ["Error: HTTP 401 (auth failed)"]
      403 -> ["Error: HTTP 403 forbidden (log access not enabled for this key)"]
      _ -> case detail of
        Just d -> ["Error: HTTP " ++ show status ++ " \x2014 " ++ d]
        Nothing -> ["Error: HTTP " ++ show status]
  where
    detail = case [ v | k <- ["message", "error"], Just v <- [extractJsonString body k]
                      , any (`notElem` " \t\r\n") v ] of
      (v:_) -> Just v
      [] -> Nothing

paasCommand :: [String] -> IO ()
paasCommand ("logs":rest) = paasLogsCommand rest
paasCommand [] = do
  hPutStrLn stderr "Usage: un.hs paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs"
  exitWith (ExitFailure 1)
paasCommand (cmd:_) = do
  hPutStrLn stderr $ "Error: Unknown paas command '" ++ cmd ++ "'"
  exitWith (ExitFailure 1)

paasLogsCommand :: [String] -> IO ()
paasLogsCommand args = do
  let o = parsePaasLogs args defaultPaasLogsOpts
  when (plHelp o) $ do
    hPutStr stderr paasLogsHelp
    exitWith ExitSuccess
  -- Validate our source before touching credentials or our network
  path <- case logsPath (plFollow o) (plSource o) of
    Right p -> return p
    Left err -> do
      hPutStrLn stderr ("Error: " ++ err)
      exitWith (ExitFailure 1)
  (publicKey, mSecret) <- case (plPublicKey o, plSecretKey o) of
    (Just pk, Just sk) -> return (pk, Just sk)
    _ -> getApiKeys
  cursor <- maybe defaultLogCursorPath (return . Just) (plCursor o)
  if plFollow o
    then paasLogsFollow publicKey mSecret cursor (plSource o) path (plGrep o) (plLevel o)
    else do
      since <- case plSince o of
        Just s -> return s
        Nothing -> maybe "5m" id <$> readLogCursor cursor
      let query = logsQuery [ ("lines", Just (show (plLines o)))
                            , ("since", Just since)
                            , ("grep", plGrep o)
                            , ("level", plLevel o) ]
      r <- try (portalLogsGet publicKey mSecret path query) :: IO (Either ApiError (Int, String))
      (status, body) <- case r of
        Left e -> do
          mapM_ (hPutStrLn stderr) (paasLimitLines e)
          exitWith (ExitFailure 1)
        Right sb -> return sb
      when (status /= 200) $ do
        errLines <- paasErrorLines status body ""
        mapM_ (hPutStrLn stderr) errLines
        exitWith (ExitFailure 1)
      writeLogCursor cursor
      if plJson o
        then putStrLn body
        else case parseLogJson body of
          Just (LJObj fields) | Just (LJArr entries) <- lookup "lines" fields ->
            mapM_ printLogEntry entries
          _ -> do
            hPutStrLn stderr "Error: Invalid response format"
            exitWith (ExitFailure 1)

-- | Marker line our curl -w writes after an SSE response body
sseMarker :: String
sseMarker = "UNSB_HTTP_STATUS:"

-- | Read one SSE connection to EOF, printing data events as they arrive.
-- Returns (HTTP status, non-event body text, last receive time, last SSE id).
sseReadLoop :: Handle -> Int -> String -> Integer -> Maybe String -> IO (Int, String, Integer, Maybe String)
sseReadLoop h status body recv lid = do
  eof <- hIsEOF h
  if eof
    then return (status, body, recv, lid)
    else do
      raw <- hGetLine h
      handleLine (if not (null raw) && last raw == '\r' then init raw else raw)
  where
    next = sseReadLoop h
    handleLine line
      | sseMarker `isPrefixOf` line =
          next (parseStatus (drop (length sseMarker) line)) body recv lid
      | "id:" `isPrefixOf` line =
          next status body recv (Just (trimWs (drop 3 line)))
      | "data: " `isPrefixOf` line = do
          let payload = drop 6 line
          if payload == ":keepalive"
            then next status body recv lid
            else do
              case parseLogJson payload of
                Just obj@(LJObj fields) -> case lookup "line" fields of
                  Just _ -> printLogEntry obj
                  Nothing -> return ()
                _ -> putStrLn payload
              hFlush stdout
              t <- getPOSIXTime
              next status body (floor t) lid
      | length body < 65536 = next status (body ++ line ++ "\n") recv lid
      | otherwise = next status body recv lid
    parseStatus s = case filter isDigit s of
      ds@(_:_) -> read ds :: Int
      [] -> 0
    trimWs = reverse . dropWhile (`elem` " \t") . reverse . dropWhile (`elem` " \t")

-- | paas logs --follow: SSE through curl -N (argv, no shell), reconnecting
-- with backoff (2s doubling to 30s, reset after a connection that lived >
-- 30s). Fresh HMAC per connection. Never an overall max-time: curl
-- -y 120 -Y 1 aborts a stream idle for 120s instead.
paasLogsFollow :: String -> Maybe String -> Maybe FilePath -> String -> String -> Maybe String -> Maybe String -> IO ()
paasLogsFollow publicKey mSecret cursor source path grep level = do
  hPutStrLn stderr $ "Streaming " ++ source ++ " logs... (Ctrl+C to stop)"
  enc <- mkTextEncoding "UTF-8//TRANSLIT"
  let loop delay lastRecv lastId reconnect = do
        now <- getPOSIXTime
        let nowS = floor now :: Integer
            since = if reconnect && lastRecv > 0
                      then Just (show (max 10 (nowS - lastRecv + 5)) ++ "s")
                      else Nothing
            query = logsQuery [("grep", grep), ("level", level), ("since", since), ("since_id", lastId)]
        authHeaders <- buildAuthHeaders publicKey mSecret "GET" path ""
        -- Headers go through a private -K config file, never curl's argv
        let idHeader = maybe [] (\i -> ["Last-Event-ID: " ++ i]) lastId
            headers = fst (splitHeaderArgs authHeaders) ++ ["Accept: text/event-stream"] ++ idHeader
            curlArgs = [ "-sN", "--connect-timeout", "30", "-y", "120", "-Y", "1"
                       , "-w", "\n" ++ sseMarker ++ "%{http_code}\n"
                       , "--url", portalBase ++ path ++ query ]
        (status, body, recv, lid) <- withHeaderConfig headers (\cfgArgs -> do
          (_, Just hOut, _, ph) <- createProcess (proc "curl" (curlArgs ++ cfgArgs)) { std_out = CreatePipe }
          hSetEncoding hOut enc
          r <- sseReadLoop hOut 0 "" lastRecv lastId
          hClose hOut
          _ <- waitForProcess ph
          return r)
        when (status `elem` [401, 402, 403] || (status >= 400 && status < 500 && status /= 429)) $ do
          errLines <- paasErrorLines status body ""
          mapM_ (hPutStrLn stderr) errLines
          exitWith (ExitFailure 1)
        when (status == 200) $ writeLogCursor cursor
        -- 200 end / network drop / idle timeout / 5xx / 429: back off, reconnect
        ended <- getPOSIXTime
        let delay' = if ended - now > 30 then 2 else delay
        threadDelay (delay' * 1000000)
        loop (min 30 (delay' * 2)) recv lid True
  loop (2 :: Int) 0 Nothing False `catch` \e -> case e of
    UserInterrupt -> do
      writeLogCursor cursor
      exitWith ExitSuccess
    _ -> throwIO e
