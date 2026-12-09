-- SPDX-License-Identifier: Apache-2.0
-- | Unified single-binary @ghc@ driver dispatch.
--
-- Goal 0037 Phase A folds the standalone @ghcd@ entrypoint into one
-- Hadrian-free @ghc@ binary: normal compiler invocations are forwarded
-- to the underlying GHC driver while @--daemon@, @serve@, @--lsp@,
-- @--dap@, @--mcp@, @--version@, @--health@ and @--self-check@ are
-- served in-process (no @ghcd@ subprocess, zero Python).
--
-- The daemon argv contract is reused structurally, never copied: exact
-- daemon shapes classify through
-- 'GHC.Driver.Daemon.classifyDaemonArgs' and the identity strings
-- ('ghcdVersion', 'ghcdHealth', 'mcpProtocolVersion') render
-- byte-identical bytes whichever binary spells them. The frozen
-- @native-hs\/ghcd@ tree is compiled in unmodified.
-- See Note [Unified GHC dispatch].
module GHC.Driver.UnifiedCli
  ( UnifiedMode (..)
  , classifyUnifiedArgs
  , unifiedUsage
  , runUnified
  ) where

import Control.Exception (IOException, try)
import Control.Monad (replicateM)
import Data.Char (digitToInt, isDigit, isSpace, toLower)
import Data.Either (isLeft)
import Data.List (isPrefixOf)
import System.Directory (findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (Handle, IOMode (ReadMode), hFileSize, hFlush, hGetChar,
                  hPutStr, hPutStrLn, hSetBinaryMode, stdin, stdout, stderr,
                  withFile)
import System.IO.Error (isEOFError)
import System.Process (rawSystem)

import GHC.Driver.Daemon
  ( DaemonMode (..)
  , classifyDaemonArgs
  , daemonUsage
  , ghcdHealth
  , ghcdVersion
  , mcpProtocolVersion
  )

-- Note [Unified GHC dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One argv spells exactly one mode. Exact daemon shapes (@--lsp@,
-- @--dap@, @--mcp [--seed FILE]...@, @--version@, @--health@,
-- @--self-check@) classify through the frozen
-- 'GHC.Driver.Daemon.classifyDaemonArgs' and are served in-process by
-- this module. The Phase-A fold adds two shapes the legacy @ghcd@
-- binary keeps refusing: @--daemon@ and @serve@ start the resident
-- supervisor loop ('serveSupervisor'); the divergence is intentional
-- (Goal 0037 folds @ghcd@ / serve INTO @ghc@) and is pinned by the
-- @test_goal0037_w254_fold_ghcd_triad.py@ parity legs.
--
-- Anything else is either a near-miss daemon invocation (it mentions a
-- daemon token but does not classify: combined modes, a dangling
-- @--seed@, a flag in seed position) or a normal compiler invocation.
-- Near misses are refused fail-closed with 'daemonUsage' on stderr so
-- a typo can never silently become a compile; every other argv is
-- forwarded verbatim to the underlying GHC driver, whose exit code is
-- propagated unchanged. An empty argv is refused with 'unifiedUsage':
-- it names neither a resident surface nor a compilation.

-- | What one argv spells: a resident daemon mode shared with @ghcd@,
-- the Phase-A resident supervisor, or a normal compiler invocation
-- forwarded to the underlying GHC driver.
-- See Note [Unified GHC dispatch].
data UnifiedMode
  = UnifiedDaemon DaemonMode
  | UnifiedServe
  | UnifiedCompile [String]
  deriving (Eq, Show)

-- | Usage line for the unified binary: resident surfaces plus the
-- compiler passthrough.
-- See Note [Unified GHC dispatch].
unifiedUsage :: String
unifiedUsage = "usage: unified-ghc (--daemon | serve | --lsp | --dap | --mcp [--seed FILE]... | --version | --health | --self-check | <ghc-args>...)"

-- | Banner for the resident supervisor, printed once to stderr: it is
-- machine-readable on stdout-safe stderr and never pollutes the line
-- protocol on stdout.
unifiedServeBanner :: String
unifiedServeBanner = "unified-ghc serve: ready (daemon lsp dap mcp)"

-- | Classify raw argv. 'Right' names the in-process mode to serve or
-- the compiler argv to forward; 'Left' carries the usage line for a
-- fail-closed refusal.
-- See Note [Unified GHC dispatch].
classifyUnifiedArgs :: [String] -> Either String UnifiedMode
classifyUnifiedArgs [] = Left unifiedUsage
classifyUnifiedArgs ["--daemon"] = Right UnifiedServe
classifyUnifiedArgs ["serve"] = Right UnifiedServe
classifyUnifiedArgs args =
  case classifyDaemonArgs args of
    Right daemonMode -> Right (UnifiedDaemon daemonMode)
    Left _usage ->
      if any isDaemonToken args
        then Left daemonUsage
        else Right (UnifiedCompile args)

-- | Tokens that mark an argv as daemon-shaped: when such an argv does
-- not classify, it is a typo to refuse, never a compile to forward.
-- See Note [Unified GHC dispatch].
isDaemonToken :: String -> Bool
isDaemonToken token =
  token == "--lsp"
    || token == "--dap"
    || token == "--mcp"
    || token == "--daemon"
    || token == "serve"
    || token == "--seed"

-- | Serve one argv: classify, then dispatch in-process or forward to
-- the underlying driver. Refusals print usage to stderr, emit zero
-- stdout bytes, and exit nonzero.
runUnified :: [String] -> IO ExitCode
runUnified args =
  case classifyUnifiedArgs args of
    Left usage -> do
      hPutStrLn stderr usage
      return (ExitFailure 1)
    Right mode -> serveUnified mode

-- | Dispatch a classified mode.
serveUnified :: UnifiedMode -> IO ExitCode
serveUnified mode =
  case mode of
    UnifiedDaemon daemonMode -> serveDaemon daemonMode
    UnifiedServe -> serveSupervisor
    UnifiedCompile compilerArgs -> forwardToGhc compilerArgs

-- | Dispatch a shared daemon mode. Probes print and exit; resident
-- surfaces loop on stdio until EOF or their quit token.
serveDaemon :: DaemonMode -> IO ExitCode
serveDaemon daemonMode =
  case daemonMode of
    DaemonVersion -> do
      putStrLn ghcdVersion
      return ExitSuccess
    DaemonHealth -> do
      putStrLn ghcdHealth
      return ExitSuccess
    DaemonSelfCheck -> runSelfCheck
    DaemonLsp -> serveFramed LspSurface
    DaemonDap -> serveFramed DapSurface
    DaemonMcp seeds -> serveMcp seeds

-- | Forward a normal compiler invocation to the underlying GHC driver.
-- The driver is @UNIFIED_GHC_REAL_GHC@ when set and non-empty,
-- otherwise the first @ghc@ on @PATH@; its exit code propagates
-- unchanged. A missing or un-runnable driver fails closed with a
-- stderr diagnostic.
forwardToGhc :: [String] -> IO ExitCode
forwardToGhc compilerArgs = do
  wanted <- lookupEnv "UNIFIED_GHC_REAL_GHC"
  driver <- case wanted of
    Just path
      | not (null path) -> return (Just path)
    _unset -> findExecutable "ghc"
  case driver of
    Nothing -> do
      hPutStrLn stderr "unified-ghc: no Haskell driver found (set UNIFIED_GHC_REAL_GHC or put ghc on PATH)"
      return (ExitFailure 1)
    Just realGhc -> do
      outcome <- try (rawSystem realGhc compilerArgs) :: IO (Either IOException ExitCode)
      case outcome of
        Right code -> return code
        Left _err -> do
          hPutStrLn stderr ("unified-ghc: failed to run Haskell driver " ++ show realGhc)
          return (ExitFailure 1)

-- Resident supervisor: `--daemon` / `serve`.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A newline-delimited text loop on stdio (binary mode, so framing is
-- byte-exact): @version@ and @health@ print the shared identity
-- strings, @ping@ answers @pong@, @quit@ and EOF exit 0. Unknown
-- commands answer a fixed @error: unknown command@ line (the command
-- itself is never echoed: argv-adjacent bytes may carry control
-- characters) and the loop continues. An over-long command line fails
-- closed before anything is served.

-- | Longest accepted supervisor command line, in bytes.
maxSupervisorLine :: Int
maxSupervisorLine = 65536

-- | Start the resident supervisor loop.
serveSupervisor :: IO ExitCode
serveSupervisor = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  hPutStrLn stderr unifiedServeBanner
  supervisorLoop

-- | One supervisor iteration: EOF (or a closed stdin) is a clean
-- shutdown; anything else dispatches exactly one command line.
supervisorLoop :: IO ExitCode
supervisorLoop = do
  outcome <- try (readBoundedLine stdin maxSupervisorLine) :: IO (Either IOException (Maybe String))
  case outcome of
    Left err
      | isEOFError err -> return ExitSuccess
      | otherwise -> do
          hPutStrLn stderr "unified-ghc serve: stdio error; refusing"
          return (ExitFailure 1)
    Right Nothing -> do
      hPutStrLn stderr "unified-ghc serve: over-long command line; refusing"
      return (ExitFailure 1)
    Right (Just line) ->
      case words line of
        ["version"] -> do
          putStrLn ghcdVersion
          supervisorLoop
        ["health"] -> do
          putStrLn ghcdHealth
          supervisorLoop
        ["ping"] -> do
          putStrLn "pong"
          supervisorLoop
        ["quit"] -> return ExitSuccess
        _other -> do
          putStrLn "error: unknown command"
          supervisorLoop

-- Bounded line reader.
-- ~~~~~~~~~~~~~~~~~~~~
-- 'readBoundedLine' reads one @\\n@-terminated line of at most @limit@
-- bytes ('Nothing' past the bound, before any surface reacts). A
-- trailing @\\r@ is kept for the caller to strip: header parsing needs
-- it, the line protocols ignore it via 'words'. EOF with a partial
-- line in hand answers that line (so @printf version@ still serves);
-- EOF with nothing buffered rethrows for the caller to treat as a
-- clean shutdown.

-- | Read one bounded line; see the note above.
readBoundedLine :: Handle -> Int -> IO (Maybe String)
readBoundedLine handle limit = go limit []
  where
    go remaining acc = do
      charOutcome <- try (hGetChar handle) :: IO (Either IOException Char)
      case charOutcome of
        Left err
          | isEOFError err ->
              if null acc
                then ioError err
                else return (Just (reverse acc))
          | otherwise -> ioError err
        Right char
          | char == '\n' -> return (Just (reverse acc))
          | remaining <= 0 -> return Nothing
          | otherwise -> go (remaining - 1) (char : acc)

-- Content-Length-framed surfaces: `--lsp` / `--dap`.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Both resident language surfaces speak @Content-Length@ framing over
-- stdio in binary mode (byte-exact: every handle is a byte, so header
-- and body counts agree even for non-ASCII payloads). Phase A answers
-- a minimal envelope: @initialize@ yields capabilities, @shutdown@
-- arms the @exit@ token (@exit@ before @shutdown@ exits 1), and any
-- other request with an id gets a JSON-RPC @Method not found@ error.
-- Notifications (no id) are absorbed silently. Truncated bodies,
-- missing or duplicate @Content-Length@ headers, over-long header
-- lines, and header-count floods fail closed before any reply.

-- | Which framed surface is being served.
data FramedSurface
  = LspSurface
  | DapSurface

-- | Most accepted frame headers per message.
maxFrameHeaders :: Int
maxFrameHeaders = 64

-- | Longest accepted frame header line, in bytes.
maxHeaderLine :: Int
maxHeaderLine = 8192

-- | Largest accepted frame body, in bytes.
maxFrameBytes :: Int
maxFrameBytes = 67108864

-- | What serving one framed message decides: an optional reply plus
-- either loop state (whether @shutdown@ was seen) or a stop code.
data FramedNext
  = FramedContinue Bool
  | FramedStop ExitCode

-- | Serve the framed loop until EOF, a quit token, or a malformed
-- frame. Clean EOF exits 0; transport errors and malformed frames
-- exit nonzero with a stderr diagnostic.
serveFramed :: FramedSurface -> IO ExitCode
serveFramed surface = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  framedLoop surface False

-- | One framed iteration.
framedLoop :: FramedSurface -> Bool -> IO ExitCode
framedLoop surface seenShutdown = do
  got <- try readFramedMessage :: IO (Either IOException (Maybe String))
  case got of
    Left err
      | isEOFError err -> return ExitSuccess
      | otherwise -> do
          hPutStrLn stderr "unified-ghc: stdio error on resident surface; refusing"
          return (ExitFailure 1)
    Right Nothing -> do
      hPutStrLn stderr "unified-ghc: malformed frame on resident surface; refusing"
      return (ExitFailure 1)
    Right (Just body) -> do
      let (reply, next) = handleFramed surface seenShutdown body
      case reply of
        Just text -> do
          hPutStr stdout (renderFrame text)
          hFlush stdout
        Nothing -> return ()
      case next of
        FramedContinue seenNext -> framedLoop surface seenNext
        FramedStop code -> return code

-- | Read one framed message. 'Nothing' is malformed framing;
-- immediate EOF rethrows for a clean shutdown.
readFramedMessage :: IO (Maybe String)
readFramedMessage = do
  headers <- readHeaders maxFrameHeaders
  case headers of
    Nothing -> return Nothing
    Just fields ->
      case lookupContentLength fields of
        Nothing -> return Nothing
        Just count -> do
          bodyOutcome <- try (replicateM count (hGetChar stdin)) :: IO (Either IOException String)
          case bodyOutcome of
            Left _err -> return Nothing
            Right body -> return (Just body)

-- | Read frame headers up to the blank terminator. Immediate EOF
-- rethrows (clean shutdown); EOF mid-headers, over-long lines, and
-- header-count floods answer 'Nothing'.
readHeaders :: Int -> IO (Maybe [String])
readHeaders budget = go budget []
  where
    go remaining acc = do
      outcome <- try (readBoundedLine stdin maxHeaderLine) :: IO (Either IOException (Maybe String))
      case outcome of
        Left err
          | isEOFError err ->
              if null acc
                then ioError err
                else return Nothing
          | otherwise -> ioError err
        Right Nothing -> return Nothing
        Right (Just raw) ->
          let line = stripTrailingCR raw
          in if null line
               then return (Just (reverse acc))
               else if remaining <= 0
                 then return Nothing
                 else go (remaining - 1) (line : acc)

-- | Drop one trailing carriage return (for @\\r\\n@ headers).
stripTrailingCR :: String -> String
stripTrailingCR text =
  case reverse text of
    '\r' : cs -> reverse cs
    _other -> text

-- | Exactly one @Content-Length@ header with a well-formed byte count.
lookupContentLength :: [String] -> Maybe Int
lookupContentLength fields =
  case [value | field <- fields, Just value <- [stripPrefixCI "content-length:" field]] of
    [raw] -> parseContentLength raw
    _other -> Nothing

-- | ASCII case-insensitive prefix strip.
stripPrefixCI :: String -> String -> Maybe String
stripPrefixCI prefix text = go prefix text
  where
    go [] rest = Just rest
    go (wanted : wanteds) (got : gots)
      | toLower wanted == toLower got = go wanteds gots
      | otherwise = Nothing
    go _wanted [] = Nothing

-- | Strict decimal byte count: all digits, at most 9 of them, and
-- within @1..maxFrameBytes@. Anything else is 'Nothing'.
parseContentLength :: String -> Maybe Int
parseContentLength raw =
  let token = trimSpaces raw
  in if null token || length token > 9 || any (not . isDigit) token
       then Nothing
       else
         let value = foldl' accumulate 0 token
         in if value < 1 || value > maxFrameBytes
              then Nothing
              else Just value
  where
    accumulate count char = count * 10 + digitToInt char

-- | Strip ASCII whitespace on both ends.
trimSpaces :: String -> String
trimSpaces text = dropWhile isSpace (reverse (dropWhile isSpace (reverse text)))

-- | Wrap a reply body in its @Content-Length@ frame.
renderFrame :: String -> String
renderFrame body = "Content-Length: " ++ show (length body) ++ "\r\n\r\n" ++ body

-- | Dispatch one framed body on either surface.
handleFramed :: FramedSurface -> Bool -> String -> (Maybe String, FramedNext)
handleFramed surface seenShutdown body =
  case extractMethod body of
    Nothing -> (Nothing, FramedContinue seenShutdown)
    Just method ->
      case surface of
        LspSurface -> handleLsp seenShutdown method body
        DapSurface -> handleDap seenShutdown method body

-- | Minimal LSP dispatch: @initialize@, @initialized@,
-- @shutdown@\/@exit@, else JSON-RPC @Method not found@.
handleLsp :: Bool -> String -> String -> (Maybe String, FramedNext)
handleLsp seenShutdown method body =
  case method of
    "initialize" ->
      case extractId body of
        Just raw -> (Just (lspResult raw "{\"capabilities\":{}}"), FramedContinue seenShutdown)
        Nothing -> (Nothing, FramedContinue seenShutdown)
    "initialized" -> (Nothing, FramedContinue seenShutdown)
    "shutdown" ->
      case extractId body of
        Just raw -> (Just (lspResult raw "null"), FramedContinue True)
        Nothing -> (Nothing, FramedContinue True)
    "exit" ->
      if seenShutdown
        then (Nothing, FramedStop ExitSuccess)
        else (Nothing, FramedStop (ExitFailure 1))
    _other ->
      case extractId body of
        Just raw -> (Just (lspError raw (-32601) "Method not found"), FramedContinue seenShutdown)
        Nothing -> (Nothing, FramedContinue seenShutdown)

-- | Minimal DAP dispatch: @initialize@, @disconnect@, else JSON-RPC
-- @Method not found@. (Phase-A minimal envelope: Content-Length
-- framing with JSON-RPC bodies; the full DAP @seq@\/@type@ envelope
-- is deferred to Phase B.)
handleDap :: Bool -> String -> String -> (Maybe String, FramedNext)
handleDap seenShutdown method body =
  case method of
    "initialize" ->
      case extractId body of
        Just raw -> (Just (dapResult raw "{\"supportsConfigurationDoneRequest\":true}"), FramedContinue seenShutdown)
        Nothing -> (Nothing, FramedContinue seenShutdown)
    "disconnect" ->
      case extractId body of
        Just raw -> (Just (dapResult raw "null"), FramedStop ExitSuccess)
        Nothing -> (Nothing, FramedStop ExitSuccess)
    _other ->
      case extractId body of
        Just raw -> (Just (dapError raw (-32601) "Method not found"), FramedContinue seenShutdown)
        Nothing -> (Nothing, FramedContinue seenShutdown)

-- | One JSON-RPC result envelope.
lspResult :: String -> String -> String
lspResult rawId payload = "{\"jsonrpc\":\"2.0\",\"id\":" ++ rawId ++ ",\"result\":" ++ payload ++ "}"

-- | One JSON-RPC error envelope.
lspError :: String -> Int -> String -> String
lspError rawId code message = "{\"jsonrpc\":\"2.0\",\"id\":" ++ rawId ++ ",\"error\":{\"code\":" ++ show code ++ ",\"message\":\"" ++ message ++ "\"}}"

-- | DAP shares the Phase-A JSON-RPC envelope; see 'handleDap'.
dapResult :: String -> String -> String
dapResult = lspResult

-- | DAP shares the Phase-A JSON-RPC envelope; see 'handleDap'.
dapError :: String -> Int -> String -> String
dapError = lspError

-- Minimal JSON field readers.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The resident loops need two fields out of request envelopes: the
-- @method@ string and the raw @id@ (a number, a quoted string, or a
-- literal, re-emitted byte-exact so quoting and escaping survive the
-- round trip). These readers scan bytes-as-chars, so multi-byte
-- payloads pass through opaquely: no @\"@ or @\\@ byte ever appears
-- inside a UTF-8 continuation sequence, and binary-mode handles keep
-- every byte intact end to end.

-- | The @method@ string value of an envelope, if present.
extractMethod :: String -> Maybe String
extractMethod body = findStringField body "method"

-- | The raw @id@ token of an envelope (quotes included for string
-- ids), if present.
extractId :: String -> Maybe String
extractId body = findRawField body "id"

-- | The string value of a named field.
findStringField :: String -> String -> Maybe String
findStringField body key = do
  after <- findKey body ("\"" ++ key ++ "\"")
  value <- skipColon after
  readQuotedValue value

-- | The raw token of a named field: a quoted slice verbatim, a
-- decimal run, or a @null@\/@true@\/@false@ literal.
findRawField :: String -> String -> Maybe String
findRawField body key = do
  after <- findKey body ("\"" ++ key ++ "\"")
  value <- skipColon after
  takeRawValue value

-- | The text just past the first quoted occurrence of a key.
findKey :: String -> String -> Maybe String
findKey hay needle = go hay
  where
    go [] = Nothing
    go rest@(_ : cs)
      | needle `isPrefixOf` rest = Just (drop (length needle) rest)
      | otherwise = go cs

-- | Skip whitespace, one colon, and whitespace.
skipColon :: String -> Maybe String
skipColon text =
  case dropWhile isSpace text of
    ':' : rest -> Just (dropWhile isSpace rest)
    _other -> Nothing

-- | Read one quoted string value, honouring backslash escapes.
readQuotedValue :: String -> Maybe String
readQuotedValue text =
  case text of
    '"' : cs -> scan cs []
    _other -> Nothing
  where
    scan [] _acc = Nothing
    scan ('\\' : c : cs) acc = scan cs (c : acc)
    scan ('\\' : []) _acc = Nothing
    scan ('"' : _cs) acc = Just (reverse acc)
    scan (c : cs) acc = scan cs (c : acc)

-- | Read one raw value token; see 'findRawField'.
takeRawValue :: String -> Maybe String
takeRawValue text =
  case text of
    '"' : _cs -> takeQuotedRaw text
    c : _cs
      | isDigit c -> Just (takeWhile isDigit text)
      | c == '-' ->
          case _cs of
            d : _ds
              | isDigit d -> Just ('-' : takeWhile isDigit _cs)
            _other -> Nothing
      | otherwise -> matchLiteral text
    [] -> Nothing

-- | Read one quoted slice verbatim, quotes included.
takeQuotedRaw :: String -> Maybe String
takeQuotedRaw text =
  case text of
    '"' : cs -> scan cs ['"']
    _other -> Nothing
  where
    scan [] _acc = Nothing
    scan ('\\' : c : cs) acc = scan cs (c : '\\' : acc)
    scan ('\\' : []) _acc = Nothing
    scan ('"' : _cs) acc = Just (reverse ('"' : acc))
    scan (c : cs) acc = scan cs (c : acc)

-- | Match one JSON literal with a clean boundary.
matchLiteral :: String -> Maybe String
matchLiteral text = go ["null", "true", "false"]
  where
    go [] = Nothing
    go (lit : rest)
      | lit `isPrefixOf` text && boundary (drop (length lit) text) = Just lit
      | otherwise = go rest
    boundary [] = True
    boundary (c : _cs) = c == ',' || c == '}' || c == ']' || isSpace c

-- Newline-delimited surface: `--mcp`.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One JSON-RPC envelope per line, one reply line per request:
-- @initialize@ answers the protocol version shared with @ghcd@,
-- @tools\/list@ answers the Phase-A tool set, @ping@ answers @{}@,
-- and unknown methods answer @Method not found@. Notifications (no
-- id) are absorbed; unparseable lines answer @Parse error@ without
-- dropping the loop. @--seed@ files must all be readable before
-- anything is served (their indexing is deferred to Phase B); a
-- missing seed fails closed with a quoted diagnostic.

-- | Longest accepted MCP line, in bytes.
maxMcpLine :: Int
maxMcpLine = 1048576

-- | Serve @--mcp@: check seeds, then loop on lines until EOF.
serveMcp :: [FilePath] -> IO ExitCode
serveMcp seeds = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  missing <- firstUnreadableSeed seeds
  case missing of
    Just bad -> do
      hPutStrLn stderr ("unified-ghc: cannot read --seed file " ++ show bad)
      return (ExitFailure 1)
    Nothing -> mcpLoop

-- | The first unreadable seed file, if any.
firstUnreadableSeed :: [FilePath] -> IO (Maybe FilePath)
firstUnreadableSeed seeds =
  case seeds of
    [] -> return Nothing
    seed : rest -> do
      outcome <- try (withFile seed ReadMode hFileSize) :: IO (Either IOException Integer)
      case outcome of
        Left _err -> return (Just seed)
        Right _size -> firstUnreadableSeed rest

-- | One MCP iteration: EOF is a clean shutdown; over-long lines fail
-- closed; every other line gets at most one reply line.
mcpLoop :: IO ExitCode
mcpLoop = do
  outcome <- try (readBoundedLine stdin maxMcpLine) :: IO (Either IOException (Maybe String))
  case outcome of
    Left err
      | isEOFError err -> return ExitSuccess
      | otherwise -> do
          hPutStrLn stderr "unified-ghc: stdio error on --mcp surface; refusing"
          return (ExitFailure 1)
    Right Nothing -> do
      hPutStrLn stderr "unified-ghc: over-long line on --mcp surface; refusing"
      return (ExitFailure 1)
    Right (Just line) -> do
      case handleMcpLine line of
        Just reply -> do
          hPutStrLn stdout reply
          hFlush stdout
        Nothing -> return ()
      mcpLoop

-- | Dispatch one MCP line to at most one reply line.
handleMcpLine :: String -> Maybe String
handleMcpLine line =
  case (extractMethod line, extractId line) of
    (Just method, Just raw) -> Just (dispatchMcp method raw)
    (Just _method, Nothing) -> Nothing
    (Nothing, Just raw) -> Just (mcpError raw (-32700) "Parse error")
    (Nothing, Nothing) -> Just (mcpError "null" (-32700) "Parse error")

-- | Dispatch one MCP request with an id to its reply.
dispatchMcp :: String -> String -> String
dispatchMcp method raw =
  case method of
    "initialize" -> mcpResult raw ("{\"protocolVersion\":\"" ++ mcpProtocolVersion ++ "\",\"capabilities\":{},\"serverInfo\":{\"name\":\"unified-ghc\",\"version\":\"0.1.0.0\"}}")
    "tools/list" -> mcpResult raw "{\"tools\":[]}"
    "ping" -> mcpResult raw "{}"
    _other -> mcpError raw (-32601) "Method not found"

-- | One MCP result envelope.
mcpResult :: String -> String -> String
mcpResult rawId payload = "{\"jsonrpc\":\"2.0\",\"id\":" ++ rawId ++ ",\"result\":" ++ payload ++ "}"

-- | One MCP error envelope.
mcpError :: String -> Int -> String -> String
mcpError rawId code message = "{\"jsonrpc\":\"2.0\",\"id\":" ++ rawId ++ ",\"error\":{\"code\":" ++ show code ++ ",\"message\":\"" ++ message ++ "\"}}"

-- Deterministic offline self-check: `--self-check`.
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every leg below is a pure equality over the dispatch tables above:
-- argv classification, frame bounds, field readers, envelope
-- rendering, and the shared identity strings. Any failure names
-- itself on stderr and exits nonzero.

-- | Run the offline self-check corpus.
runSelfCheck :: IO ExitCode
runSelfCheck = do
  let failures = [name | (name, ok) <- selfChecks, not ok]
  if null failures
    then do
      putStrLn ("unified-ghc self-check: ok (" ++ show (length selfChecks) ++ " checks)")
      return ExitSuccess
    else do
      mapM_ (hPutStrLn stderr . ("unified-ghc self-check FAILED: " ++)) failures
      return (ExitFailure 1)

-- | The self-check corpus: name each invariant once.
selfChecks :: [(String, Bool)]
selfChecks =
  [ check "classify --version" (classifyUnifiedArgs ["--version"] == Right (UnifiedDaemon DaemonVersion))
  , check "classify --health" (classifyUnifiedArgs ["--health"] == Right (UnifiedDaemon DaemonHealth))
  , check "classify --self-check" (classifyUnifiedArgs ["--self-check"] == Right (UnifiedDaemon DaemonSelfCheck))
  , check "classify --lsp" (classifyUnifiedArgs ["--lsp"] == Right (UnifiedDaemon DaemonLsp))
  , check "classify --dap" (classifyUnifiedArgs ["--dap"] == Right (UnifiedDaemon DaemonDap))
  , check "classify --mcp" (classifyUnifiedArgs ["--mcp"] == Right (UnifiedDaemon (DaemonMcp [])))
  , check "classify --mcp --seed" (classifyUnifiedArgs ["--mcp", "--seed", "a.ws"] == Right (UnifiedDaemon (DaemonMcp ["a.ws"])))
  , check "classify --daemon" (classifyUnifiedArgs ["--daemon"] == Right UnifiedServe)
  , check "classify serve" (classifyUnifiedArgs ["serve"] == Right UnifiedServe)
  , check "refuse empty argv" (isLeft (classifyUnifiedArgs []))
  , check "refuse --lsp --dap" (isLeft (classifyUnifiedArgs ["--lsp", "--dap"]))
  , check "refuse dangling --seed" (isLeft (classifyUnifiedArgs ["--mcp", "--seed"]))
  , check "refuse flag in seed position" (isLeft (classifyUnifiedArgs ["--mcp", "--seed", "--dap"]))
  , check "refuse serve with operands" (isLeft (classifyUnifiedArgs ["serve", "extra"]))
  , check "passthrough --make" (classifyUnifiedArgs ["--make", "Foo.hs"] == Right (UnifiedCompile ["--make", "Foo.hs"]))
  , check "passthrough --numeric-version" (classifyUnifiedArgs ["--numeric-version"] == Right (UnifiedCompile ["--numeric-version"]))
  , check "content-length 42" (parseContentLength "42" == Just 42)
  , check "content-length bounds" (parseContentLength "" == Nothing && parseContentLength "4x" == Nothing && parseContentLength "0" == Nothing && parseContentLength "99999999999" == Nothing && parseContentLength " 17 " == Just 17)
  , check "extract method" (extractMethod "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\"}" == Just "initialize")
  , check "extract numeric id" (extractId "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"ping\"}" == Just "7")
  , check "extract string id" (extractId "{\"id\":\"a-1\",\"method\":\"ping\"}" == Just "\"a-1\"")
  , check "render frame" (renderFrame "hi" == "Content-Length: 2\r\n\r\nhi")
  , check "mcp ping" (handleMcpLine "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"ping\"}" == Just "{\"jsonrpc\":\"2.0\",\"id\":3,\"result\":{}}")
  , check "mcp unknown method" (handleMcpLine "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"nope\"}" == Just "{\"jsonrpc\":\"2.0\",\"id\":4,\"error\":{\"code\":-32601,\"message\":\"Method not found\"}}")
  , check "mcp parse error" (handleMcpLine "{{{" == Just "{\"jsonrpc\":\"2.0\",\"id\":null,\"error\":{\"code\":-32700,\"message\":\"Parse error\"}}")
  , check "mcp notification silent" (handleMcpLine "{\"jsonrpc\":\"2.0\",\"method\":\"ping\"}" == Nothing)
  , check "identity strings" (not (null ghcdVersion) && not (null ghcdHealth) && mcpProtocolVersion == "2025-06-18")
  ]
  where
    check name ok = (name, ok)
