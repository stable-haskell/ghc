-- SPDX-License-Identifier: Apache-2.0
-- | In-process JSON-RPC framing for the @--dap@ and @--mcp@ legs.
--
-- Goal 0037 Phase E2 deepens the Phase B3b state machines
-- ('GHC.Driver.UnifiedDapMcp') with full @Content-Length@ JSON-RPC
-- request/response framing over stdio: @initialize@, @launch@,
-- @threads@, @evaluate@, @disconnect@ on the DAP leg and @initialize@,
-- @tools/list@, @tools/call@, @shutdown@ on the MCP leg. Every
-- transition stays in linked-in Haskell with no subprocess and no
-- scripting runtime (INV-COMP-006), and every malformed frame or
-- unknown method fails closed with zero further stdout bytes.
--
-- See Note [Unified DAP MCP RPC framing].
module GHC.Driver.UnifiedDapMcpRpc
  ( -- * Content-Length framing
    RpcFrameError (..)
  , renderRpcFrameError
  , maxRpcFrameBytes
  , frameRpcBody
  , parseRpcFrame
  , rpcUtf8Length
    -- * Minimal JSON-RPC envelope extraction
  , rpcMethodOf
  , rpcIdRawOf
  , rpcStringField
  , rpcStringArrayField
    -- * DAP JSON-RPC leg
  , handleDapRpcBody
  , runDapRpcSession
    -- * MCP JSON-RPC leg
  , handleMcpRpcBody
  , runMcpRpcSession
  ) where

import Data.Char (chr, isDigit, isSpace, ord)
import GHC.Driver.UnifiedDapMcp
  ( DapCommand (..)
  , DapResponse (..)
  , DapState (..)
  , McpRequest (..)
  , McpResponse (..)
  , McpState (..)
  , dapHandleCommand
  , mcpHandleRequest
  )

-- Note [Unified DAP MCP RPC framing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Each leg speaks @Content-Length@-framed JSON-RPC over stdio,
-- mirroring 'GHC.Driver.UnifiedLsp': 'frameRpcBody' renders one frame
-- (@Content-Length: N\r\n\r\nBODY@, @N@ counting UTF-8 bytes) and
-- 'parseRpcFrame' splits exactly one frame, failing closed
-- ('RpcFrameError') on a missing separator, a missing or malformed
-- length, an over-large body, or a truncated body. Bodies are JSON-RPC
-- 2.0 objects; the envelope extractors ('rpcMethodOf', 'rpcIdRawOf',
-- 'rpcStringField', 'rpcStringArrayField') are total substring scans
-- needing no parsing dependency: a missing key maps to 'Nothing',
-- which the validators then refuse fail-closed. Unknown methods answer
-- @-32601@ with an @id@ and stay silent without one; malformed JSON
-- answers @-32700@; state-machine refusals answer @-32002@, except
-- traffic on a terminal state (@DapDisconnected@, @McpClosed@) which
-- answers @-32600@; notifications (no @id@) still transition but emit
-- no bytes. DAP @threads@ answers the pinned 'dapThreadList' once
-- launched. Two runs of one framed script emit byte-identical bytes.

-- | How one RPC frame can fail: the session ends nonzero with zero
-- further stdout bytes.
-- See Note [Unified DAP MCP RPC framing].
data RpcFrameError
  = RpcNoSeparator
  | RpcNoContentLength
  | RpcBadContentLength String
  | RpcBodyTooLarge Int
  | RpcTruncated Int Int
  deriving (Eq, Show)

-- | Human-readable frame refusal for stderr.
-- See Note [Unified DAP MCP RPC framing].
renderRpcFrameError :: RpcFrameError -> String
renderRpcFrameError RpcNoSeparator = "missing header/body separator"
renderRpcFrameError RpcNoContentLength = "missing Content-Length header"
renderRpcFrameError (RpcBadContentLength raw) = "malformed Content-Length: " ++ raw
renderRpcFrameError (RpcBodyTooLarge n) = "body too large: " ++ show n ++ " bytes"
renderRpcFrameError (RpcTruncated want have) =
  "truncated body: want " ++ show want ++ " bytes, have " ++ show have

-- | Refuse bodies past 64 MiB before allocating anything.
-- See Note [Unified DAP MCP RPC framing].
maxRpcFrameBytes :: Int
maxRpcFrameBytes = 67108864

-- | Render one @Content-Length@-framed body (@N@ counts UTF-8 bytes).
-- See Note [Unified DAP MCP RPC framing].
frameRpcBody :: String -> String
frameRpcBody body =
  "Content-Length: " ++ show (rpcUtf8Length body) ++ "\r\n\r\n" ++ body

-- | Split exactly one frame, returning the body and the remainder.
-- See Note [Unified DAP MCP RPC framing].
parseRpcFrame :: String -> Either RpcFrameError (String, String)
parseRpcFrame input =
  case splitRpcHeaderBody input of
    Nothing -> Left RpcNoSeparator
    Just (header, rest) ->
      case findRpcContentLength (splitRpcLines header) of
        Nothing -> Left RpcNoContentLength
        Just raw ->
          case parseRpcDecimal (trimRpc raw) of
            Nothing -> Left (RpcBadContentLength raw)
            Just n ->
              if n > maxRpcFrameBytes
                then Left (RpcBodyTooLarge n)
                else case takeRpcUtf8Bytes n rest of
                  Nothing -> Left (RpcTruncated n (rpcUtf8Length rest))
                  Just (body, remaining) -> Right (body, remaining)

-- | Split headers from body on the first @\r\n\r\n@.
-- See Note [Unified DAP MCP RPC framing].
splitRpcHeaderBody :: String -> Maybe (String, String)
splitRpcHeaderBody input = go [] input
  where
    go _ [] = Nothing
    go acc ('\r' : '\n' : '\r' : '\n' : rest) = Just (reverse acc, rest)
    go acc (c : cs) = go (c : acc) cs

-- | Split on newlines; the trailing @\r@ is removed by 'trimRpc'.
-- See Note [Unified DAP MCP RPC framing].
splitRpcLines :: String -> [String]
splitRpcLines [] = [""]
splitRpcLines ('\n' : cs) = "" : splitRpcLines cs
splitRpcLines (c : cs) =
  case splitRpcLines cs of
    [] -> [[c]]
    (line : rest) -> (c : line) : rest

-- | Drop surrounding whitespace (including the header @\r@).
trimRpc :: String -> String
trimRpc = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | First @Content-Length@ header value, matched case-insensitively.
-- See Note [Unified DAP MCP RPC framing].
findRpcContentLength :: [String] -> Maybe String
findRpcContentLength [] = Nothing
findRpcContentLength (line : rest) =
  case break (== ':') line of
    (name, ':' : value) ->
      if mapLower (trimRpc name) == "content-length"
        then Just (trimRpc value)
        else findRpcContentLength rest
    (_, _) -> findRpcContentLength rest
  where
    mapLower [] = []
    mapLower (c : cs) = toLowerAscii c : mapLower cs
    toLowerAscii c
      | c >= 'A' && c <= 'Z' = chr (ord c + 32)
      | otherwise = c

-- | Total decimal parse: nonempty all-digit input only.
parseRpcDecimal :: String -> Maybe Int
parseRpcDecimal [] = Nothing
parseRpcDecimal chars =
  if all isDigit chars then Just (foldRpcDigits chars 0) else Nothing
  where
    foldRpcDigits [] acc = acc
    foldRpcDigits (c : cs) acc = foldRpcDigits cs (acc * 10 + digitVal c)
    digitVal '0' = 0
    digitVal '1' = 1
    digitVal '2' = 2
    digitVal '3' = 3
    digitVal '4' = 4
    digitVal '5' = 5
    digitVal '6' = 6
    digitVal '7' = 7
    digitVal '8' = 8
    digitVal '9' = 9
    digitVal _ = 0

-- | Take exactly @n@ UTF-8 bytes without splitting a character;
-- 'Nothing' when the input ends early or a character straddles the
-- boundary (both spell a truncated body).
-- See Note [Unified DAP MCP RPC framing].
takeRpcUtf8Bytes :: Int -> String -> Maybe (String, String)
takeRpcUtf8Bytes n chars = go n chars []
  where
    go 0 rest acc = Just (reverse acc, rest)
    go _ [] _ = Nothing
    go m (c : rest) acc =
      let enc = rpcUtf8Encode c
          k = length enc
      in if k > m then Nothing else go (m - k) rest (c : acc)

-- | UTF-8 byte length of a 'String' (what @Content-Length@ counts).
-- See Note [Unified DAP MCP RPC framing].
rpcUtf8Length :: String -> Int
rpcUtf8Length chars = sum (map (length . rpcUtf8Encode) chars)

-- | UTF-8 encoding of one character.
rpcUtf8Encode :: Char -> [Int]
rpcUtf8Encode c =
  let n = ord c
  in if n < 0x80
    then [n]
    else if n < 0x800
      then [0xC0 + n `div` 64, 0x80 + n `mod` 64]
      else if n < 0x10000
        then [0xE0 + n `div` 4096, 0x80 + (n `div` 64) `mod` 64, 0x80 + n `mod` 64]
        else
          [ 0xF0 + n `div` 262144
          , 0x80 + (n `div` 4096) `mod` 64
          , 0x80 + (n `div` 64) `mod` 64
          , 0x80 + n `mod` 64
          ]

-- | Drop until the first occurrence of a needle; the result starts
-- just after the needle. Total.
-- See Note [Unified DAP MCP RPC framing].
dropUntilRpc :: String -> String -> Maybe String
dropUntilRpc _ [] = Nothing
dropUntilRpc needle hay@(_ : cs) =
  if startsWithRpc needle hay
    then Just (drop (length needle) hay)
    else dropUntilRpc needle cs

-- | Prefix test for 'dropUntilRpc'.
startsWithRpc :: String -> String -> Bool
startsWithRpc [] _ = True
startsWithRpc _ [] = False
startsWithRpc (n : ns) (h : hs) = n == h && startsWithRpc ns hs

-- | Find @\"key\"@ then @:@ and return the text after the colon.
-- See Note [Unified DAP MCP RPC framing].
afterKeyColon :: String -> String -> Maybe String
afterKeyColon body key =
  case dropUntilRpc ("\"" ++ key ++ "\"") body of
    Nothing -> Nothing
    Just after ->
      case dropWhile isSpace after of
        (':' : rest) -> Just rest
        _ -> Nothing

-- | Parse a quoted string after leading spaces; returns the string
-- value and the remainder. Handles the standard escapes including
-- @\\uXXXX@; literal control characters refuse.
-- See Note [Unified DAP MCP RPC framing].
parseRpcQuoted :: String -> Maybe (String, String)
parseRpcQuoted input =
  case dropWhile isSpace input of
    ('"' : rest) -> go rest []
    _ -> Nothing
  where
    go [] _ = Nothing
    go ('"' : rest) acc = Just (reverse acc, rest)
    go ('\\' : c : rest) acc =
      case c of
        '"' -> go rest ('"' : acc)
        '\\' -> go rest ('\\' : acc)
        '/' -> go rest ('/' : acc)
        'b' -> go rest ('\b' : acc)
        'f' -> go rest ('\f' : acc)
        'n' -> go rest ('\n' : acc)
        'r' -> go rest ('\r' : acc)
        't' -> go rest ('\t' : acc)
        'u' ->
          case rest of
            (h1 : h2 : h3 : h4 : rest2) ->
              case hex4Rpc h1 h2 h3 h4 of
                Nothing -> Nothing
                Just n -> go rest2 (chr n : acc)
            _ -> Nothing
        _ -> Nothing
    go (c : rest) acc =
      if ord c < 0x20 then Nothing else go rest (c : acc)

-- | Four hex digits to an integer.
hex4Rpc :: Char -> Char -> Char -> Char -> Maybe Int
hex4Rpc h1 h2 h3 h4 =
  case (hexValRpc h1, hexValRpc h2, hexValRpc h3, hexValRpc h4) of
    (Just a, Just b, Just c, Just d) -> Just (a * 4096 + b * 256 + c * 16 + d)
    _ -> Nothing

-- | One hex digit to an integer.
hexValRpc :: Char -> Maybe Int
hexValRpc c
  | c >= '0' && c <= '9' = Just (ord c - ord '0')
  | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
  | otherwise = Nothing

-- | Parse a JSON number lexeme (kept as text, never @read@).
parseRpcNumber :: String -> Maybe (String, String)
parseRpcNumber input =
  let s1 = dropWhile isSpace input
      (neg, s2) =
        case s1 of
          ('-' : rest) -> (True, rest)
          _ -> (False, s1)
  in case span isDigit s2 of
    ([], _) -> Nothing
    (intPart, s3) ->
      let (fracPart, s4) =
            case s3 of
              ('.' : r) ->
                case span isDigit r of
                  ([], _) -> ("", s3)
                  (frac, r2) -> ('.' : frac, r2)
              _ -> ("", s3)
          (expPart, s5) =
            case s4 of
              (e : r) | e == 'e' || e == 'E' ->
                let (sign, r1) =
                      case r of
                        ('+' : r2) -> ("+", r2)
                        ('-' : r2) -> ("-", r2)
                        _ -> ("", r)
                in case span isDigit r1 of
                  ([], _) -> ("", s4)
                  (digits, r2) -> (e : sign ++ digits, r2)
              _ -> ("", s4)
          prefix = if neg then "-" else ""
      in Just (prefix ++ intPart ++ fracPart ++ expPart, s5)

-- | The @method@ string of a JSON-RPC body, if present and a string.
-- See Note [Unified DAP MCP RPC framing].
rpcMethodOf :: String -> Maybe String
rpcMethodOf body =
  case afterKeyColon body "method" of
    Nothing -> Nothing
    Just after ->
      case parseRpcQuoted after of
        Just (method, _) -> Just method
        Nothing -> Nothing

-- | The @id@ of a request rendered for echoing: numbers verbatim,
-- strings quoted; a missing @id@ marks a notification with no reply.
-- A present but ill-typed @id@ renders @null@.
-- See Note [Unified DAP MCP RPC framing].
rpcIdRawOf :: String -> Maybe String
rpcIdRawOf body =
  case afterKeyColon body "id" of
    Nothing -> Nothing
    Just after ->
      case dropWhile isSpace after of
        ('"' : _) ->
          case parseRpcQuoted after of
            Just (str, _) -> Just ("\"" ++ escapeRpc str ++ "\"")
            Nothing -> Just "null"
        (c : _)
          | c == '-' || isDigit c ->
            case parseRpcNumber after of
              Just (lexeme, _) -> Just lexeme
              Nothing -> Just "null"
        _ -> Just "null"

-- | A named string field anywhere in the body (used for @params@).
-- See Note [Unified DAP MCP RPC framing].
rpcStringField :: String -> String -> Maybe String
rpcStringField body key =
  case afterKeyColon body key of
    Nothing -> Nothing
    Just after ->
      case parseRpcQuoted after of
        Just (str, _) -> Just str
        Nothing -> Nothing

-- | A named array-of-strings field (used for DAP @capabilities@).
-- Empty arrays succeed; anything else is 'Nothing' (fail-closed).
-- See Note [Unified DAP MCP RPC framing].
rpcStringArrayField :: String -> String -> Maybe [String]
rpcStringArrayField body key =
  case afterKeyColon body key of
    Nothing -> Nothing
    Just after ->
      case dropWhile isSpace after of
        ('[' : rest) -> parseRpcStringList rest
        _ -> Nothing
  where
    parseRpcStringList rest =
      case dropWhile isSpace rest of
        (']' : _) -> Just []
        _ ->
          case parseRpcQuoted rest of
            Nothing -> Nothing
            Just (str, rest1) ->
              case dropWhile isSpace rest1 of
                (',' : rest2) ->
                  case parseRpcStringList rest2 of
                    Nothing -> Nothing
                    Just more -> Just (str : more)
                (']' : _) -> Just [str]
                _ -> Nothing

-- | Escape a string for JSON rendering.
escapeRpc :: String -> String
escapeRpc [] = []
escapeRpc (c : cs) =
  case c of
    '"' -> '\\' : '"' : escapeRpc cs
    '\\' -> '\\' : '\\' : escapeRpc cs
    '\b' -> '\\' : 'b' : escapeRpc cs
    '\f' -> '\\' : 'f' : escapeRpc cs
    '\n' -> '\\' : 'n' : escapeRpc cs
    '\r' -> '\\' : 'r' : escapeRpc cs
    '\t' -> '\\' : 't' : escapeRpc cs
    _ ->
      if ord c < 0x20
        then '\\' : 'u' : padHexRpc 4 (showHexRpc (ord c) "") ++ escapeRpc cs
        else c : escapeRpc cs

-- | Left-pad a hex rendering with @0@ to a fixed width.
padHexRpc :: Int -> String -> String
padHexRpc width digits = replicate (width - length digits) '0' ++ digits

-- | Lowercase hex rendering of a non-negative integer.
showHexRpc :: Int -> String -> String
showHexRpc n acc =
  if n < 16
    then hexDigitRpc n : acc
    else showHexRpc (n `div` 16) (hexDigitRpc (n `mod` 16) : acc)

-- | One lowercase hex digit.
hexDigitRpc :: Int -> Char
hexDigitRpc n
  | n == 0 = '0'
  | n == 1 = '1'
  | n == 2 = '2'
  | n == 3 = '3'
  | n == 4 = '4'
  | n == 5 = '5'
  | n == 6 = '6'
  | n == 7 = '7'
  | n == 8 = '8'
  | n == 9 = '9'
  | n == 10 = 'a'
  | n == 11 = 'b'
  | n == 12 = 'c'
  | n == 13 = 'd'
  | n == 14 = 'e'
  | n == 15 = 'f'
  | otherwise = '0'

-- | JSON-RPC success body for a rendered @id@ and a string result.
-- See Note [Unified DAP MCP RPC framing].
rpcResultBody :: String -> String -> String
rpcResultBody idRaw result =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ idRaw
    ++ ",\"result\":\"" ++ escapeRpc result ++ "\"}"

-- | JSON-RPC error body; a missing @id@ renders null.
-- See Note [Unified DAP MCP RPC framing].
rpcErrorBody :: Maybe String -> Int -> String -> String
rpcErrorBody mid code message =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ idOrNull
    ++ ",\"error\":{\"code\":" ++ show code
    ++ ",\"message\":\"" ++ escapeRpc message ++ "\"}}"
  where
    idOrNull =
      case mid of
        Just i -> i
        Nothing -> "null"

-- | 'True' for a minimally well-formed JSON object body: it opens
-- with @\{@ and closes with @\}@ after surrounding spaces. Anything
-- else (for example @"{{{"@) is malformed JSON (@-32700@).
isRpcObject :: String -> Bool
isRpcObject body =
  case dropWhile isSpace body of
    ('{' : _) ->
      case dropWhile isSpace (reverse body) of
        ('}' : _) -> True
        _ -> False
    _ -> False

-- | Map a DAP refusal to a JSON-RPC code: terminal-state traffic is
-- @-32600@, everything else is @-32002@ (unknown methods never reach
-- here; they answer @-32601@ at the envelope layer).
dapRefusedCode :: DapState -> Int
dapRefusedCode DapDisconnected = -32600
dapRefusedCode _ = -32002

-- | Map an MCP refusal to a JSON-RPC code: traffic on @McpClosed@ is
-- @-32600@, everything else is @-32002@.
mcpRefusedCode :: McpState -> Int
mcpRefusedCode McpClosed = -32600
mcpRefusedCode _ = -32002

-- | Build the 'DapCommand' for a known method; missing params map to
-- @""@ (or @[]@) so the validators refuse fail-closed.
dapCommandFor :: String -> String -> DapCommand
dapCommandFor "initialize" body =
  case rpcStringArrayField body "capabilities" of
    Just caps -> DapInitialize caps
    Nothing -> DapInitialize []
dapCommandFor "launch" body =
  case rpcStringField body "program" of
    Just program -> DapLaunch program
    Nothing -> DapLaunch ""
dapCommandFor "threads" _ = DapThreads
dapCommandFor "evaluate" body =
  case rpcStringField body "expression" of
    Just expr -> DapEvaluate expr
    Nothing -> DapEvaluate ""
dapCommandFor "disconnect" _ = DapDisconnect
dapCommandFor name _ = DapUnknown name

-- | Build the 'McpRequest' for a known method; missing params map to
-- @""@ so the validators refuse fail-closed.
mcpRequestFor :: String -> String -> McpRequest
mcpRequestFor "initialize" body =
  case rpcStringField body "protocolVersion" of
    Just version -> McpInitialize version
    Nothing -> McpInitialize ""
mcpRequestFor "tools/list" _ = McpListTools
mcpRequestFor "tools/call" body =
  case rpcStringField body "name" of
    Nothing -> McpCallTool "" ""
    Just name ->
      case rpcStringField body "arguments" of
        Just args -> McpCallTool name args
        Nothing -> McpCallTool name ""
mcpRequestFor "shutdown" _ = McpShutdown
mcpRequestFor name _ = McpUnknown name

-- | Handle one DAP JSON-RPC body: the new state plus zero or one
-- reply body (notifications never reply). Malformed JSON answers
-- @-32700@; missing methods answer @-32600@; unknown methods answer
-- @-32601@; state refusals answer @-32002@ (@-32600@ on terminal).
-- See Note [Unified DAP MCP RPC framing].
handleDapRpcBody :: DapState -> String -> (DapState, [String])
handleDapRpcBody st body =
  if not (isRpcObject body)
    then (st, [rpcErrorBody (rpcIdRawOf body) (-32700) "Parse error"])
    else case rpcMethodOf body of
      Nothing ->
        case rpcIdRawOf body of
          Nothing -> (st, [])
          Just i -> (st, [rpcErrorBody (Just i) (-32600) "Invalid request"])
      Just method ->
        if method == "initialize"
          || method == "launch"
          || method == "threads"
          || method == "evaluate"
          || method == "disconnect"
          then
            let cmd = dapCommandFor method body
                (stNext, resp) = dapHandleCommand st cmd
            in case rpcIdRawOf body of
              Nothing -> (stNext, [])
              Just i ->
                case resp of
                  DapOk msg -> (stNext, [rpcResultBody i msg])
                  DapRefused reason ->
                    (stNext, [rpcErrorBody (Just i) (dapRefusedCode st) reason])
          else case rpcIdRawOf body of
            Nothing -> (st, [])
            Just i ->
              (st, [rpcErrorBody (Just i) (-32601) "Method not found"])

-- | Handle one MCP JSON-RPC body with the same envelope codes as
-- 'handleDapRpcBody'.
-- See Note [Unified DAP MCP RPC framing].
handleMcpRpcBody :: McpState -> String -> (McpState, [String])
handleMcpRpcBody st body =
  if not (isRpcObject body)
    then (st, [rpcErrorBody (rpcIdRawOf body) (-32700) "Parse error"])
    else case rpcMethodOf body of
      Nothing ->
        case rpcIdRawOf body of
          Nothing -> (st, [])
          Just i -> (st, [rpcErrorBody (Just i) (-32600) "Invalid request"])
      Just method ->
        if method == "initialize"
          || method == "tools/list"
          || method == "tools/call"
          || method == "shutdown"
          then
            let req = mcpRequestFor method body
                (stNext, resp) = mcpHandleRequest st req
            in case rpcIdRawOf body of
              Nothing -> (stNext, [])
              Just i ->
                case resp of
                  McpOk msg -> (stNext, [rpcResultBody i msg])
                  McpRefused reason ->
                    (stNext, [rpcErrorBody (Just i) (mcpRefusedCode st) reason])
          else case rpcIdRawOf body of
            Nothing -> (st, [])
            Just i ->
              (st, [rpcErrorBody (Just i) (-32601) "Method not found"])

-- | Drive a framed DAP session to completion: the final state, the
-- process exit code, all framed stdout bytes, and any stderr
-- diagnostic. A malformed frame ends the session nonzero with zero
-- further stdout bytes.
-- See Note [Unified DAP MCP RPC framing].
runDapRpcSession :: DapState -> String -> (DapState, Int, String, String)
runDapRpcSession st input = go st input []
  where
    go cur rest out =
      if null rest
        then (cur, 0, concat (reverse out), "")
        else case parseRpcFrame rest of
          Left err ->
            ( cur
            , 1
            , concat (reverse out)
            , "unified-ghc --dap: malformed frame: " ++ renderRpcFrameError err ++ "\n"
            )
          Right (body, remaining) ->
            let (curNext, replies) = handleDapRpcBody cur body
                outNext = reverse (map frameRpcBody replies) ++ out
            in go curNext remaining outNext

-- | Drive a framed MCP session to completion with the same frame
-- discipline as 'runDapRpcSession'.
-- See Note [Unified DAP MCP RPC framing].
runMcpRpcSession :: McpState -> String -> (McpState, Int, String, String)
runMcpRpcSession st input = go st input []
  where
    go cur rest out =
      if null rest
        then (cur, 0, concat (reverse out), "")
        else case parseRpcFrame rest of
          Left err ->
            ( cur
            , 1
            , concat (reverse out)
            , "unified-ghc --mcp: malformed frame: " ++ renderRpcFrameError err ++ "\n"
            )
          Right (body, remaining) ->
            let (curNext, replies) = handleMcpRpcBody cur body
                outNext = reverse (map frameRpcBody replies) ++ out
            in go curNext remaining outNext
