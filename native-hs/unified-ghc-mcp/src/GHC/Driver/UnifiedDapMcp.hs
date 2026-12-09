-- SPDX-License-Identifier: Apache-2.0
-- | In-process @--dap@ and @--mcp@ service legs for the unified @ghc@
-- single binary (Goal 0037 Phase B3b, @INV-COMP-007@).
--
-- 'DapState' with 'dapHandleCommand' is the deterministic Debug Adapter
-- Protocol state machine (@initialize@, @launch@, @threads@, @evaluate@,
-- @disconnect@); 'McpState' with 'mcpHandleRequest' is the deterministic
-- Model Context Protocol state machine (@initialize@, @tools/list@,
-- @tools/call@, @shutdown@). Both legs run in linked-in Haskell with no
-- subprocess, no Python (@INV-COMP-006@), and no build-description
-- evaluation at dispatch time: every transition is a pure function of
-- the previous state and one command, and every refusal is fail-closed.
-- An uninitialized, unauthorized, already-finished, or unknown request
-- keeps the previous state and answers 'DapRefused' or 'McpRefused';
-- no request ever succeeds by default.
--
-- See Note [Unified DAP MCP services].
module GHC.Driver.UnifiedDapMcp
  ( DapState (..)
  , DapCommand (..)
  , DapResponse (..)
  , dapInitialState
  , dapCommandName
  , parseDapCommand
  , dapHandleCommand
  , renderDapResponse
  , dapThreadList
  , supportedDapCapabilities
  , McpState (..)
  , McpRequest (..)
  , McpResponse (..)
  , mcpInitialState
  , mcpMethodName
  , parseMcpRequest
  , mcpHandleRequest
  , renderMcpResponse
  , renderMcpToolList
  , supportedMcpTools
  , mcpProtocolVersion
  , dapServiceName
  , mcpServiceName
  , dapMcpUsesHadrian
  , dapMcpSpawnsSubprocess
  ) where

import Data.Char (isAlphaNum, isUpper)
import Data.List (intercalate, sort)

-- Note [Unified DAP MCP services]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One process serves both legs of the unified @ghc@ binary: @--dap@
-- drives a Debug Adapter Protocol debug session and @--mcp@ drives a
-- Model Context Protocol tool session. Each leg is a closed,
-- deterministic state machine over a small request type, handled
-- purely in-process:
--
-- * DAP walks @DapUninitialized -> DapInitialized -> DapLaunched@ and
--   ends at @DapDisconnected@. @initialize@ is accepted exactly once
--   and only when every named capability is honoured
--   ('supportedDapCapabilities'); @launch@ needs an initialized
--   session and a well-formed program path; @threads@ needs a launched
--   session and answers the pinned single-thread list
--   ('dapThreadList'); @evaluate@ needs a launched session and a
--   non-empty expression; @disconnect@ closes the session from any
--   live state. Anything else -- commands before their enabling state,
--   repeated @initialize@\/@launch@, unknown commands, traffic after
--   @disconnect@ -- is refused fail-closed with the pre-transition
--   state preserved.
-- * MCP walks @McpUninitialized -> McpReady@ and ends at @McpClosed@.
--   @initialize@ is accepted exactly once and only when the client
--   names 'mcpProtocolVersion' exactly (prefixes and suffixed drafts
--   are refused); @tools/list@ renders the pinned tool catalogue
--   ('renderMcpToolList'); @tools/call@ dispatches the two pinned
--   tools ('supportedMcpTools') with per-tool argument validation;
--   @shutdown@ closes the session. Anything else is refused
--   fail-closed with the pre-transition state preserved.
--
-- Both parsers ('parseDapCommand', 'parseMcpRequest') are total: a
-- missing argument position maps to @""@, which the validators then
-- refuse, so argument-count mistakes fail closed instead of crashing.
-- Rendering ('renderDapResponse', 'renderMcpResponse') is a fixed
-- @ok@\/@refused@ line prefix, so two runs of one session script emit
-- byte-identical bytes.

-- | Name of the in-process DAP service surfaced by @--dap@.
-- See Note [Unified DAP MCP services].
dapServiceName :: String
dapServiceName = "unified-ghc-dap"

-- | Name of the in-process MCP service surfaced by @--mcp@.
-- See Note [Unified DAP MCP services].
mcpServiceName :: String
mcpServiceName = "unified-ghc-mcp"

-- | Pinned MCP protocol version every @initialize@ must name exactly.
-- Prefixes, suffixes, and draft variants are refused.
-- See Note [Unified DAP MCP services].
mcpProtocolVersion :: String
mcpProtocolVersion = "2024-11-05"

-- | Capability tokens the in-process DAP leg honours: hover
-- evaluation, the only optional DAP surface the leg implements.
-- @initialize@ must name at least one of these; unknown tokens and
-- the empty set are refused fail-closed.
-- See Note [Unified DAP MCP services].
supportedDapCapabilities :: [String]
supportedDapCapabilities = ["supportsEvaluateForHovers"]

-- | Pinned @threads@ answer for a launched session: exactly one
-- deterministic thread, so two runs emit byte-identical bytes.
-- See Note [Unified DAP MCP services].
dapThreadList :: String
dapThreadList = "threads: 1: main"

-- | Tool names the in-process MCP leg dispatches. Anything else --
-- including longer names sharing a pinned prefix -- is refused.
-- See Note [Unified DAP MCP services].
supportedMcpTools :: [String]
supportedMcpTools = ["compile-status", "protocol-version"]

-- | DAP session states, in wire order. @DapDisconnected@ is terminal:
-- every further command is refused with the state preserved.
-- See Note [Unified DAP MCP services].
data DapState
  = DapUninitialized
  | DapInitialized
  | DapLaunched
  | DapDisconnected
  deriving (Eq, Show)

-- | One DAP request. 'DapUnknown' carries the raw command name so the
-- refusal can name it.
-- See Note [Unified DAP MCP services].
data DapCommand
  = DapInitialize [String]
  | DapLaunch String
  | DapThreads
  | DapEvaluate String
  | DapDisconnect
  | DapUnknown String
  deriving (Eq, Show)

-- | One DAP answer: success carries the result line, refusal carries
-- the fail-closed reason.
-- See Note [Unified DAP MCP services].
data DapResponse
  = DapOk String
  | DapRefused String
  deriving (Eq, Show)

-- | MCP session states, in wire order. @McpClosed@ is terminal: every
-- further request is refused with the state preserved.
-- See Note [Unified DAP MCP services].
data McpState
  = McpUninitialized
  | McpReady
  | McpClosed
  deriving (Eq, Show)

-- | One MCP request. 'McpUnknown' carries the raw method name so the
-- refusal can name it.
-- See Note [Unified DAP MCP services].
data McpRequest
  = McpInitialize String
  | McpListTools
  | McpCallTool String String
  | McpShutdown
  | McpUnknown String
  deriving (Eq, Show)

-- | One MCP answer: success carries the result line, refusal carries
-- the fail-closed reason.
-- See Note [Unified DAP MCP services].
data McpResponse
  = McpOk String
  | McpRefused String
  deriving (Eq, Show)

-- | 'True' for capability tokens the DAP leg honours.
-- See Note [Unified DAP MCP services].
isKnownDapCapability :: String -> Bool
isKnownDapCapability cap = cap `elem` supportedDapCapabilities

-- | First capability outside 'supportedDapCapabilities', if any.
-- See Note [Unified DAP MCP services].
firstUnknownCapability :: [String] -> Maybe String
firstUnknownCapability [] = Nothing
firstUnknownCapability (cap : rest)
  | isKnownDapCapability cap = firstUnknownCapability rest
  | otherwise = Just cap

-- | Validate an @initialize@ capability set: non-empty, all honoured.
-- See Note [Unified DAP MCP services].
validateDapCapabilities :: [String] -> Either String [String]
validateDapCapabilities [] =
  Left
    "dap-initialize refused: no capabilities (want supportsEvaluateForHovers)"
validateDapCapabilities caps =
  case firstUnknownCapability caps of
    Nothing -> Right caps
    Just bad ->
      Left ("dap-initialize refused: unknown capability: " ++ show bad)

-- | 'True' for characters allowed inside a Haskell module name.
-- See Note [Unified DAP MCP services].
isModuleChar :: Char -> Bool
isModuleChar c = isAlphaNum c || c == '_' || c == '.'

-- | 'True' for well-formed Haskell module names: a leading uppercase
-- letter followed by word characters or dots. @""@ is invalid.
-- See Note [Unified DAP MCP services].
isValidModuleName :: String -> Bool
isValidModuleName [] = False
isValidModuleName (c : rest) = isUpper c && all isModuleChar rest

-- | 'True' for characters allowed in a @launch@ program path.
-- See Note [Unified DAP MCP services].
isProgramChar :: Char -> Bool
isProgramChar c =
  isAlphaNum c
    || c == '/'
    || c == '.'
    || c == '_'
    || c == '-'
    || c == '+'

-- | 'True' for well-formed @launch@ program paths: non-empty and drawn
-- from 'isProgramChar'. @""@ is invalid.
-- See Note [Unified DAP MCP services].
isValidProgramPath :: String -> Bool
isValidProgramPath [] = False
isValidProgramPath path = all isProgramChar path

-- | Fresh DAP session: nothing is initialized yet.
-- See Note [Unified DAP MCP services].
dapInitialState :: DapState
dapInitialState = DapUninitialized

-- | Canonical wire name of a DAP command.
-- See Note [Unified DAP MCP services].
dapCommandName :: DapCommand -> String
dapCommandName (DapInitialize _) = "initialize"
dapCommandName (DapLaunch _) = "launch"
dapCommandName DapThreads = "threads"
dapCommandName (DapEvaluate _) = "evaluate"
dapCommandName DapDisconnect = "disconnect"
dapCommandName (DapUnknown name) = name

-- | Parse a DAP command name plus its positional arguments. Total: a
-- missing argument position maps to @""@, which the validators refuse,
-- so short argv fails closed instead of crashing.
-- See Note [Unified DAP MCP services].
parseDapCommand :: String -> [String] -> DapCommand
parseDapCommand "initialize" caps = DapInitialize caps
parseDapCommand "launch" (program : _) = DapLaunch program
parseDapCommand "launch" [] = DapLaunch ""
parseDapCommand "threads" _ = DapThreads
parseDapCommand "evaluate" (expr : _) = DapEvaluate expr
parseDapCommand "evaluate" [] = DapEvaluate ""
parseDapCommand "disconnect" _ = DapDisconnect
parseDapCommand name _ = DapUnknown name

-- | One deterministic DAP transition: the post-command state paired
-- with the answer. Refusals preserve the pre-command state.
-- See Note [Unified DAP MCP services].
dapHandleCommand :: DapState -> DapCommand -> (DapState, DapResponse)
dapHandleCommand DapDisconnected cmd =
  ( DapDisconnected
  , DapRefused
      ("dap refused: session disconnected (got " ++ dapCommandName cmd ++ ")")
  )
dapHandleCommand DapUninitialized (DapInitialize caps) =
  case validateDapCapabilities caps of
    Right _ -> (DapInitialized, DapOk "initialized")
    Left reason -> (DapUninitialized, DapRefused reason)
dapHandleCommand DapUninitialized (DapLaunch _) =
  (DapUninitialized, DapRefused "dap refused: initialize first (got launch)")
dapHandleCommand DapUninitialized DapThreads =
  (DapUninitialized, DapRefused "dap refused: initialize first (got threads)")
dapHandleCommand DapUninitialized (DapEvaluate _) =
  (DapUninitialized, DapRefused "dap refused: initialize first (got evaluate)")
dapHandleCommand DapUninitialized DapDisconnect =
  (DapUninitialized, DapRefused "dap refused: initialize first (got disconnect)")
dapHandleCommand DapUninitialized (DapUnknown name) =
  (DapUninitialized, DapRefused ("dap refused: unknown command: " ++ show name))
dapHandleCommand DapInitialized (DapInitialize _) =
  (DapInitialized, DapRefused "dap-initialize refused: already initialized")
dapHandleCommand DapInitialized (DapLaunch program)
  | isValidProgramPath program = (DapLaunched, DapOk ("launched: " ++ program))
  | otherwise =
      ( DapInitialized
      , DapRefused ("dap-launch refused: bad program: " ++ show program)
      )
dapHandleCommand DapInitialized (DapEvaluate _) =
  (DapInitialized, DapRefused "dap refused: launch first (got evaluate)")
dapHandleCommand DapInitialized DapThreads =
  (DapInitialized, DapRefused "dap refused: launch first (got threads)")
dapHandleCommand DapInitialized DapDisconnect =
  (DapDisconnected, DapOk "disconnected")
dapHandleCommand DapInitialized (DapUnknown name) =
  (DapInitialized, DapRefused ("dap refused: unknown command: " ++ show name))
dapHandleCommand DapLaunched (DapInitialize _) =
  (DapLaunched, DapRefused "dap-initialize refused: already initialized")
dapHandleCommand DapLaunched (DapLaunch _) =
  (DapLaunched, DapRefused "dap-launch refused: already launched")
dapHandleCommand DapLaunched DapThreads =
  (DapLaunched, DapOk dapThreadList)
dapHandleCommand DapLaunched (DapEvaluate expr)
  | null expr = (DapLaunched, DapRefused "dap-evaluate refused: empty expression")
  | otherwise = (DapLaunched, DapOk ("evaluated: " ++ expr))
dapHandleCommand DapLaunched DapDisconnect =
  (DapDisconnected, DapOk "disconnected")
dapHandleCommand DapLaunched (DapUnknown name) =
  (DapLaunched, DapRefused ("dap refused: unknown command: " ++ show name))

-- | Render a DAP answer as one deterministic line.
-- See Note [Unified DAP MCP services].
renderDapResponse :: DapResponse -> String
renderDapResponse (DapOk msg) = "dap-ok: " ++ msg
renderDapResponse (DapRefused reason) = "dap-refused: " ++ reason

-- | Fresh MCP session: nothing is initialized yet.
-- See Note [Unified DAP MCP services].
mcpInitialState :: McpState
mcpInitialState = McpUninitialized

-- | Canonical wire method of an MCP request.
-- See Note [Unified DAP MCP services].
mcpMethodName :: McpRequest -> String
mcpMethodName (McpInitialize _) = "initialize"
mcpMethodName McpListTools = "tools/list"
mcpMethodName (McpCallTool _ _) = "tools/call"
mcpMethodName McpShutdown = "shutdown"
mcpMethodName (McpUnknown name) = name

-- | Parse an MCP method name plus its positional arguments. Total: a
-- missing argument position maps to @""@, which the validators refuse,
-- so short argv fails closed instead of crashing.
-- See Note [Unified DAP MCP services].
parseMcpRequest :: String -> [String] -> McpRequest
parseMcpRequest "initialize" (version : _) = McpInitialize version
parseMcpRequest "initialize" [] = McpInitialize ""
parseMcpRequest "tools/list" _ = McpListTools
parseMcpRequest "tools/call" (name : args) = McpCallTool name (unwords args)
parseMcpRequest "tools/call" [] = McpCallTool "" ""
parseMcpRequest "shutdown" _ = McpShutdown
parseMcpRequest name _ = McpUnknown name

-- | Render the pinned tool catalogue: one line, tools sorted, so lane
-- completion order can never change the bytes.
-- See Note [Unified DAP MCP services].
renderMcpToolList :: String
renderMcpToolList = "tools: " ++ intercalate ", " (sort supportedMcpTools)

-- | Dispatch one tool call. 'Right' carries the deterministic result
-- line; 'Left' carries the fail-closed reason. Matching is exact:
-- longer names sharing a pinned prefix are unknown tools.
-- See Note [Unified DAP MCP services].
callMcpTool :: String -> String -> Either String String
callMcpTool "compile-status" arg
  | isValidModuleName arg = Right ("compile-status: " ++ arg ++ ": clean")
  | otherwise = Left ("mcp-call refused: bad module: " ++ show arg)
callMcpTool "protocol-version" [] =
  Right ("protocol-version: " ++ mcpProtocolVersion)
callMcpTool "protocol-version" arg =
  Left ("mcp-call refused: unexpected arguments: " ++ show arg)
callMcpTool name _ =
  Left ("mcp-call refused: unknown tool: " ++ show name)

-- | One deterministic MCP transition: the post-request state paired
-- with the answer. Refusals preserve the pre-request state.
-- See Note [Unified DAP MCP services].
mcpHandleRequest :: McpState -> McpRequest -> (McpState, McpResponse)
mcpHandleRequest McpClosed req =
  ( McpClosed
  , McpRefused
      ("mcp refused: session closed (got " ++ mcpMethodName req ++ ")")
  )
mcpHandleRequest McpUninitialized (McpInitialize version)
  | version == mcpProtocolVersion =
      (McpReady, McpOk ("ready: " ++ mcpProtocolVersion))
  | otherwise =
      ( McpUninitialized
      , McpRefused
          ("mcp-initialize refused: unsupported version: " ++ show version)
      )
mcpHandleRequest McpUninitialized McpListTools =
  (McpUninitialized, McpRefused "mcp refused: initialize first (got tools/list)")
mcpHandleRequest McpUninitialized (McpCallTool name _) =
  ( McpUninitialized
  , McpRefused
      ("mcp refused: initialize first (got tools/call " ++ show name ++ ")")
  )
mcpHandleRequest McpUninitialized McpShutdown =
  (McpUninitialized, McpRefused "mcp refused: initialize first (got shutdown)")
mcpHandleRequest McpUninitialized (McpUnknown name) =
  (McpUninitialized, McpRefused ("mcp refused: unknown method: " ++ show name))
mcpHandleRequest McpReady (McpInitialize _) =
  (McpReady, McpRefused "mcp-initialize refused: already initialized")
mcpHandleRequest McpReady McpListTools =
  (McpReady, McpOk renderMcpToolList)
mcpHandleRequest McpReady (McpCallTool name args) =
  case callMcpTool name args of
    Right answer -> (McpReady, McpOk answer)
    Left reason -> (McpReady, McpRefused reason)
mcpHandleRequest McpReady McpShutdown = (McpClosed, McpOk "closed")
mcpHandleRequest McpReady (McpUnknown name) =
  (McpReady, McpRefused ("mcp refused: unknown method: " ++ show name))

-- | Render an MCP answer as one deterministic line.
-- See Note [Unified DAP MCP services].
renderMcpResponse :: McpResponse -> String
renderMcpResponse (McpOk msg) = "mcp-ok: " ++ msg
renderMcpResponse (McpRefused reason) = "mcp-refused: " ++ reason

-- | 'False': Phase B3b serves both legs in-process with no
-- build-description evaluation at dispatch time.
-- See Note [Unified DAP MCP services].
dapMcpUsesHadrian :: Bool
dapMcpUsesHadrian = False

-- | 'False': both legs lower in linked-in Haskell, never in a
-- toolchain subprocess (@INV-COMP-006@).
-- See Note [Unified DAP MCP services].
dapMcpSpawnsSubprocess :: Bool
dapMcpSpawnsSubprocess = False
