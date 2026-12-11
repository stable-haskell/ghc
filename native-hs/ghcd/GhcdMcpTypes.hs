-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GHC2021 #-}
-- | Shared stable identities for @ghcd --mcp@: 'SymId', 'Span', 'FileId'.
--
-- 'SymId' is the stable symbol identity of PRD §0: @(UnitIdHash,
-- ModSymIdx, NameSpaceTag, OccStrIdx)@. It survives edits that change a
-- declaration body or signature — keying overlays on content hashes
-- instead would break symbol resolution on every keystroke.
module GhcdMcpTypes
  ( FileId
  , SymId (..)
  , symIdToString
  , symIdOf
  , NameSpaceTag (..)
  , Span (..)
  , spanToString
  , nullSpan
  , Severity (..)
  , fnv1a64
    -- * Slice 17 shared validation vocabulary
  , exceptionFilterNames
  , watchAccessTypes
  , findUnknownExceptionFilter
  , findBadWatchRefs
  , checkLogpointParts
    -- * W288-g09 tool-dispatch and framing vocabulary
  , canonicalMcpToolName
  , mcpMutationParamNames
  , stripFrameCr
  ) where

import Data.Bits (xor)
import Data.Char (ord)
import Data.Word (Word32, Word64)

type FileId = Word32

-- | Namespace tag: 0 = values, 1 = types, 2 = data constructors.
data NameSpaceTag = NsValue | NsType | NsDataCon
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Stable symbol identity (never a content hash).
data SymId = SymId
  { symUnit :: !Word64
  , symModIdx :: !Word32
  , symNs :: !NameSpaceTag
  , symOccIdx :: !Word32
  } deriving (Eq, Ord, Show)

symIdToString :: SymId -> String
symIdToString s =
  show (symUnit s) ++ "." ++ show (symModIdx s) ++ "."
    ++ show (fromEnum (symNs s)) ++ "." ++ show (symOccIdx s)

-- | Deterministic 'SymId' for @(unitName, moduleName, occName)@.
symIdOf :: String -> String -> String -> NameSpaceTag -> SymId
symIdOf unitName modName occ ns = SymId
  { symUnit = fnv1a64 unitName
  , symModIdx = fromIntegral (fnv1a64 modName `mod` 4294967291)
  , symNs = ns
  , symOccIdx = fromIntegral (fnv1a64 occ `mod` 4294967291)
  }

-- | Source span with 1-based lines/columns, matching the PRD tick
-- convention @source \<file>:\<sl>:\<sc>:\<el>:\<ec>@.
data Span = Span
  { spanFile :: !String
  , spanStartLine :: !Int
  , spanStartCol :: !Int
  , spanEndLine :: !Int
  , spanEndCol :: !Int
  } deriving (Eq, Show)

nullSpan :: String -> Span
nullSpan f = Span f 1 1 1 1

spanToString :: Span -> String
spanToString s =
  spanFile s ++ ":" ++ show (spanStartLine s) ++ ":" ++ show (spanStartCol s)
    ++ ":" ++ show (spanEndLine s) ++ ":" ++ show (spanEndCol s)

data Severity = SevError | SevWarning | SevInfo | SevHint
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | FNV-1a 64-bit content hash. Used for H_sig / H_sem style fingerprints
-- in the miniature checking core; determinism across runs is what matters,
-- not cryptographic strength.
fnv1a64 :: String -> Word64
fnv1a64 s = go 14695981039346656037 s
  where
    -- Strict tail recursion over the input (no 'foldl'): each 'Char'
    -- folds exactly as the old @map (fromIntegral . ord)@ element did,
    -- so the hash is byte-identical while no intermediate list is built.
    go :: Word64 -> String -> Word64
    go !h [] = h
    go !h (c : cs) = go (step h (fromIntegral (ord c))) cs
    step :: Word64 -> Word64 -> Word64
    step h b = (h `xor` b) * 1099511628211

-- Note [Slice 17 shared validation vocabulary]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The DAP engine ('GhcdDapEngine') and the MCP twins
-- ('GhcdMcpTools') share this exact validation vocabulary with zero
-- duplicated logic: the accepted exception-break filters, the
-- accepted data-breakpoint access types, the first-bad watchpoint
-- probe over known references, and the logpoint triple check. Every
-- refusal message is produced here once, so the LSP, DAP and MCP
-- surfaces agree verbatim.
--
-- See Note [Slice 17 shared validation vocabulary] at
-- 'exceptionFilterNames', 'watchAccessTypes',
-- 'findUnknownExceptionFilter', 'findBadWatchRefs' and
-- 'checkLogpointParts'.

-- | Accepted DAP exception-break filters. See Note [Slice 17 shared
-- validation vocabulary].
exceptionFilterNames :: [String]
exceptionFilterNames = ["all", "uncaught"]

-- | Accepted data-breakpoint access types. See Note [Slice 17 shared
-- validation vocabulary].
watchAccessTypes :: [String]
watchAccessTypes = ["read", "write", "readWrite"]

-- | First unknown exception filter, if any. See Note [Slice 17
-- shared validation vocabulary].
findUnknownExceptionFilter :: [String] -> Maybe String
findUnknownExceptionFilter filters = case filter (`notElem` exceptionFilterNames) filters of
  (bad : _rest) -> Just bad
  [] -> Nothing

-- | First bad watch assignment against known references, if any: an
-- unknown access type or an unknown reference. See Note [Slice 17
-- shared validation vocabulary].
findBadWatchRefs :: [Int] -> [(Int, String)] -> Maybe String
findBadWatchRefs knownRefs pairs = case filter badOne pairs of
  ((ref, a) : _rest)
    | a `notElem` watchAccessTypes -> Just ("unknown watchpoint access " ++ a)
    | otherwise -> Just ("unknown variablesReference " ++ show ref)
  [] -> Nothing
  where
    badOne (ref, a) = a `notElem` watchAccessTypes || ref `notElem` knownRefs

-- | Validate one logpoint's message, condition and hit threshold
-- against a maximum length: the normalized triple, or the stable
-- @malformed expression ...@ refusal. See Note [Slice 17 shared
-- validation vocabulary].
checkLogpointParts :: Int -> String -> String -> String
                   -> Either String (String, String, String)
checkLogpointParts maxLen msg cond hit
  | null msg = Left "malformed expression: empty log message"
  | length msg > maxLen = Left "malformed expression: log message too long"
  | length cond > maxLen = Left "malformed expression: condition too long"
  | not (null hit) && not (validHit hit) =
      Left ("malformed expression: bad hit condition " ++ hit)
  | otherwise = Right (take maxLen msg, cond, hit)
  where
    validHit :: String -> Bool
    validHit h = case reads h of
      [(n, "")] -> n > (0 :: Int)
      _otherwise -> False

-- Note [W288-g09 MCP tool effects and bounded framing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The dispatcher accepts two spellings of the tool namespace
-- (@ghcd.<tool>@ and the legacy @ghcd_<tool>@ aliases registered in
-- 'GhcdMcpTools.extraCallTools'). Classification must never depend on
-- which spelling a caller picked, so 'canonicalMcpToolName' folds the
-- underscore prefix to the dotted form before any lookup; names
-- outside the @ghcd@ namespace pass through unchanged and classify as
-- unknown downstream. 'mcpMutationParamNames' is the shared vocabulary
-- of parameter keys that request a state change (an edit payload, or
-- an apply/commit/write/overlay opt-in): a read-only tool carrying
-- one refuses fail-closed in 'GhcdMcpTools.checkReadOnlyToolParams'
-- instead of silently ignoring the caller's intent. Plan inputs such
-- as @new_name@ are deliberately absent: rename tools compute a plan
-- and mutate nothing. 'stripFrameCr' removes exactly one trailing
-- carriage return left by CRLF framing, so a payload ending in a
-- significant @\r\r@ keeps its final carriage return.
--
-- See Note [W288-g09 MCP tool effects and bounded framing] at
-- 'canonicalMcpToolName', 'mcpMutationParamNames' and 'stripFrameCr'.

-- | Fold a legacy @ghcd_<tool>@ spelling to canonical @ghcd.<tool>@.
-- See Note [W288-g09 MCP tool effects and bounded framing].
canonicalMcpToolName :: String -> String
canonicalMcpToolName ('g' : 'h' : 'c' : 'd' : '_' : rest) = "ghcd." ++ rest
canonicalMcpToolName other = other

-- | Parameter keys that request mutation. See Note
-- [W288-g09 MCP tool effects and bounded framing].
mcpMutationParamNames :: [String]
mcpMutationParamNames =
  ["edits", "replacement", "apply", "commit", "write", "overlay"]

-- | Drop one trailing @\r@ (CRLF framing). See Note
-- [W288-g09 MCP tool effects and bounded framing].
stripFrameCr :: String -> String
stripFrameCr s = case reverse s of
  ('\r' : reversed) -> reverse reversed
  _noCr -> s
