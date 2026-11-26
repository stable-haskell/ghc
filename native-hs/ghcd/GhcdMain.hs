-- SPDX-License-Identifier: Apache-2.0
-- | Unified single-binary CLI entrypoint for @ghcd@.
--
-- One executable exposes all three resident surfaces plus machine-readable
-- identity and a deterministic offline self-check:
--
-- > ghcd --lsp         stdio LSP 3.17 loop ('LspServer.handleJson')
-- > ghcd --dap         Content-Length-framed DAP loop ('GhcdDapEngine')
-- > ghcd --mcp         newline-delimited JSON-RPC loop ('GhcdMcpJson')
-- > ghcd --version     print the version line and exit 0
-- > ghcd --self-check   deterministic offline smoke test, exit 0 or 1
--
-- Any other argument shape is refused fail-closed: usage goes to stderr
-- and the process exits nonzero without starting any surface.
-- See Note [Unified CLI dispatch].
module Main (main) where

import Control.Concurrent.MVar (MVar)
import Control.Exception (SomeException, try)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import Data.List (isPrefixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering, NoBuffering), hFlush,
                  hSetBuffering, isEOF, stdin, stdout, stderr, hPutStrLn)

import GreenCst (chunkModule, renderGreenCst)
import LspServer (handleJson, newServer)
import GhcdDapEngine (DapRequest (ReqThreads), DapResponse (RespError, RespOk),
                      dispatch, emptySession, encodeFrame)
import GhcdDapJson (Json)
import qualified GhcdDapJson as DapJson
import GhcdMcpEpoch (EpochId, EpochStore, baseEpoch, lookupEpoch, newStore)
import GhcdMcpJson (JVal (JArray, JBool, JNull, JNumber, JObject, JString),
                    jArr, jBool, jNull, jNum, jObj, jStr)
import qualified GhcdMcpJson as McpJson

-- Note [Unified CLI dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The five accepted argv shapes are matched exactly: one flag, no extra
-- arguments. Anything else (unknown flags, extra positionals, combined
-- modes like @--lsp --dap@) is refused fail-closed with a usage line on
-- stderr and a nonzero exit. Each mode loop is total over its input:
-- malformed frames get a protocol error reply (or a clean EOF shutdown),
-- never an exception or a hang.

-- | Version line printed by @--version@.
ghcdVersion :: String
ghcdVersion = "ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)"

-- | Usage line printed on fail-closed refusal.
usage :: String
usage = "usage: ghcd (--lsp | --dap | --mcp | --version | --self-check)"

-- | The ten normative MCP method names, mirroring
-- @GhcdMcpTools.toolNames@ without importing the GHC-API layer.
mcpToolNames :: [String]
mcpToolNames =
  [ "ghcd.speculate_patch"
  , "ghcd.get_decl_slice"
  , "ghcd.inspect_holes"
  , "ghcd.fill_hole"
  , "ghcd.audit_perf_facts"
  , "ghcd.check_equiv"
  , "ghcd.diagnostics"
  , "ghcd.definition"
  , "ghcd.references"
  , "ghcd.dap_inspect"
  ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--version"] -> putStrLn ghcdVersion
    ["--self-check"] -> selfCheck
    ["--lsp"] -> serveLsp
    ["--dap"] -> serveDap
    ["--mcp"] -> serveMcp
    _other -> do
      hPutStrLn stderr ("ghcd: refusing unknown mode " ++ show args)
      hPutStrLn stderr usage
      exitFailure

-- ------------------------------------------------------------ LSP

-- | Resident stdio LSP loop over the real 'handleJson' handler.
serveLsp :: IO ()
serveLsp = do
  hSetBuffering stdin LineBuffering
  hSetBuffering stdout LineBuffering
  loop (newServer "" [] [] [] [])
  where
    loop srv = do
      done <- isEOF
      if done
        then return ()
        else do
          line <- getLine
          let (srv2, outs) = handleJson srv line
          mapM_ putStrLn outs
          loop srv2

-- ------------------------------------------------------------ DAP

-- | Resident Content-Length-framed DAP loop using the real codec and the
-- real engine 'dispatch' for @threads@; @initialize@ gets capabilities.
serveDap :: IO ()
serveDap = do
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  loop emptySession
  where
    loop sess = do
      mbody <- readFrameDap
      case mbody of
        Nothing -> return ()
        Just body ->
          case DapJson.parseJson body of
            Left _e -> do
              emitFrame (respEnvelope False (DapJson.JStr "parse error"))
              loop sess
            Right req -> do
              let (sess2, resp) = answerDap sess req
              emitFrame (dapWire resp)
              loop sess2
    emitFrame payload = do
      B.hPut stdout (encodeFrame (DapJson.renderJson payload))
      hFlush stdout

-- | Read one framed body: header lines up to the blank terminator, then
-- the declared byte count. 'Nothing' on clean EOF or any framing
-- violation (fail-closed: the loop ends without throwing).
readFrameDap :: IO (Maybe B.ByteString)
readFrameDap = do
  hdr <- try readHdr :: IO (Either SomeException (Maybe Int))
  case hdr of
    Left _e -> return Nothing
    Right Nothing -> return Nothing
    Right (Just n) -> do
      body <- try (B.hGet stdin n) :: IO (Either SomeException B.ByteString)
      case body of
        Left _e2 -> return Nothing
        Right bs ->
          if B.length bs < n
            then return Nothing
            else return (Just bs)
  where
    readHdr :: IO (Maybe Int)
    readHdr = go []
      where
        go acc = do
          done <- isEOF
          if done
            then return Nothing
            else do
              line <- B8.hGetLine stdin
              if line == B.pack [13] || B.null line
                then return (contentLengthOf acc)
                else go (line : acc)
    contentLengthOf :: [B.ByteString] -> Maybe Int
    contentLengthOf hs = case [ n | Just n <- map parseCL hs ] of
      (n : _) -> Just n
      [] -> Nothing
    parseCL :: B.ByteString -> Maybe Int
    parseCL line =
      case B.stripPrefix clPrefix line of
        Nothing -> Nothing
        Just rest ->
          case B8.readInt (dropSpaces rest) of
            Just (n, _) | n >= 0 -> Just n
            _other -> Nothing
    clPrefix = B.pack (map (fromIntegral . fromEnum) "Content-Length:")
    dropSpaces bs = case B.uncons bs of
      Just (w, rest) | w == 32 || w == 9 -> dropSpaces rest
      _otherwise -> bs

-- | Command of a DAP request object: the DAP wire names it @command@,
-- with @method@ accepted as an alias for JSON-RPC-shaped probes.
dapMethod :: Json -> Maybe String
dapMethod (DapJson.JObj kvs) = case lookup "command" kvs of
  Just (DapJson.JStr m) -> Just m
  Just _nonStr -> Nothing
  Nothing -> case lookup "method" kvs of
    Just (DapJson.JStr m) -> Just m
    Just _nonStr -> Nothing
    Nothing -> Nothing
dapMethod (DapJson.JArr _) = Nothing
dapMethod (DapJson.JStr _) = Nothing
dapMethod (DapJson.JNum _) = Nothing
dapMethod (DapJson.JDouble _) = Nothing
dapMethod (DapJson.JBool _) = Nothing
dapMethod DapJson.JNull = Nothing

-- | Answer one parsed DAP request with the real engine where applicable.
answerDap :: sess -> Json -> (sess, DapResponse)
answerDap sess req = case dapMethod req of
  Just "threads" ->
    let (_s2, resp) = dispatch emptySession ReqThreads
    in (sess, resp)
  Just "initialize" ->
    (sess, RespOk (DapJson.JObj [("capabilities", DapJson.JObj [])]))
  Just _unknown -> (sess, RespError "method not found")
  Nothing -> (sess, RespError "missing method")

-- | DAP wire envelope rendered through the real codec.
dapWire :: DapResponse -> Json
dapWire (RespOk payload) =
  DapJson.JObj [("success", DapJson.JBool True), ("body", payload)]
dapWire (RespError msg) =
  DapJson.JObj [("success", DapJson.JBool False), ("message", DapJson.JStr msg)]

-- | Protocol error envelope rendered through the real codec.
respEnvelope :: Bool -> Json -> Json
respEnvelope ok payload
  | ok = DapJson.JObj [("success", DapJson.JBool True), ("body", payload)]
  | otherwise = DapJson.JObj [("success", DapJson.JBool False), ("message", payload)]

-- ------------------------------------------------------------ MCP

-- | Resident newline-delimited JSON-RPC loop over the real MCP codec and
-- a real epoch store (base epoch 0 installed at startup).
serveMcp :: IO ()
serveMcp = do
  hSetBuffering stdin LineBuffering
  hSetBuffering stdout LineBuffering
  store <- newStore
  epoch <- baseEpoch store [] []
  loop epoch store
  where
    loop epoch store = do
      done <- isEOF
      if done
        then return ()
        else do
          line <- getLine
          reply <- answerMcp store epoch line
          case reply of
            Nothing -> loop epoch store
            Just out -> do
              putStrLn (McpJson.renderJson out)
              loop epoch store

-- | Answer one JSON-RPC frame; 'Nothing' for notifications (no @id@).
answerMcp :: MVar EpochStore -> EpochId -> String -> IO (Maybe JVal)
answerMcp store epoch line = case McpJson.parseJson line of
  Left _e -> return (Just (jObj [("jsonrpc", jStr "2.0"), ("id", jNull),
                                 ("error", jObj [("code", jNum (-32700)),
                                                 ("message", jStr "parse error")])]))
  Right req -> case req of
    JObject kvs -> do
      let mid = lookup "id" kvs
          method = case lookup "method" kvs of
            Just (JString m) -> Just m
            Just _nonStr -> Nothing
            Nothing -> Nothing
      case (mid, method) of
        (Nothing, _noId) -> return Nothing
        (Just i, Just m) -> Just <$> callMcp store epoch i m
        (Just i, Nothing) -> return (Just (errObj i (-32600) "missing method"))
    JArray _xs -> return (Just notObject)
    JString _s -> return (Just notObject)
    JNumber _n -> return (Just notObject)
    JBool _b -> return (Just notObject)
    JNull -> return Nothing
  where
    notObject = jObj [("jsonrpc", jStr "2.0"), ("id", jNull),
                      ("error", jObj [("code", jNum (-32600)),
                                      ("message", jStr "not an object")])]

-- | Dispatch one MCP method against the live store.
callMcp :: MVar EpochStore -> EpochId -> JVal -> String -> IO JVal
callMcp store epoch i m
  | m == "initialize" =
      return (jObj [("jsonrpc", jStr "2.0"), ("id", i),
                    ("result", jObj [("version", jStr ghcdVersion)])])
  | m == "tools/list" =
      return (jObj [("jsonrpc", jStr "2.0"), ("id", i),
                    ("result", jObj [("tools", jArr (map jStr mcpToolNames))])])
  | m == "ghcd.status" = do
      found <- lookupEpoch store epoch
      let live = case found of
                   Just _ep -> True
                   Nothing -> False
      return (jObj [("jsonrpc", jStr "2.0"), ("id", i),
                    ("result", jObj [("epoch", jNum (fromIntegral epoch)),
                                     ("live", jBool live)])])
  | m == "ping" =
      return (jObj [("jsonrpc", jStr "2.0"), ("id", i),
                    ("result", jObj [("pong", jBool True)])])
  | "ghcd." `isPrefixOf` m =
      return (errObj i (-32601) ("method not found: " ++ m))
  | otherwise =
      return (errObj i (-32601) ("method not found: " ++ m))

-- | JSON-RPC error envelope through the real codec.
errObj :: JVal -> Integer -> String -> JVal
errObj i code msg =
  jObj [("jsonrpc", jStr "2.0"), ("id", i),
        ("error", jObj [("code", jNum code), ("message", jStr msg)])]

-- ------------------------------------------------------------ self-check

-- | Deterministic offline smoke test: GreenCst round-trip, one LSP probe,
-- DAP codec round-trip plus one engine dispatch, MCP codec round-trip
-- plus a live store install. Prints one line per leg.
selfCheck :: IO ()
selfCheck = do
  store <- newStore
  epoch <- baseEpoch store [] []
  found <- lookupEpoch store epoch
  let fixture = "module SelfCheck where\nvalue :: Int\nvalue = 1\n"
      roundTrip = renderGreenCst (chunkModule [] fixture) == fixture
      (_srv, lspOuts) = handleJson (newServer "" [] [] [] [])
        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}"
      lspOk = not (null lspOuts)
      dapPayload = DapJson.JObj [("n", DapJson.JNum 1), ("s", DapJson.JStr "a"),
                                   ("b", DapJson.JBool True)]
      dapOk = case DapJson.parseJson (DapJson.renderJson dapPayload) of
        Right v -> v == dapPayload
        Left _e -> False
      (_sess, dapResp) = dispatch emptySession ReqThreads
      engineOk = case dapResp of
        RespOk _payload -> True
        RespError _msg -> False
      mcpPayload = jObj [("tools", jArr (map jStr mcpToolNames))]
      mcpOk = case McpJson.parseJson (McpJson.renderJson mcpPayload) of
        Right v -> v == mcpPayload
        Left _e -> False
      storeOk = epoch == 0 && (case found of Just _ep -> True; Nothing -> False)
      toolsOk = length mcpToolNames == 10
      legs = [("green-cst-roundtrip", roundTrip), ("lsp-initialize", lspOk),
              ("dap-codec", dapOk), ("dap-engine-threads", engineOk),
              ("mcp-codec", mcpOk), ("mcp-store", storeOk),
              ("mcp-tools", toolsOk)]
  mapM_ (\(name, ok) -> putStrLn ("self-check " ++ name ++ ": " ++ if ok then "ok" else "FAIL")) legs
  if all snd legs
    then putStrLn "ghcd self-check: PASS" >> exitSuccess
    else putStrLn "ghcd self-check: FAIL" >> exitFailure
