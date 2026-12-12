{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- | @ghcd --dap@ protocol engine (Slices 4-6): DAP request dispatcher over
-- a model debug session plus the native @rts_dap_trampoline@ GOT slot
-- toggle model.
--
-- The engine implements @setBreakpoints@, @threads@, @stackTrace@, @scopes@,
-- @variables@, @evaluate@, @stepIn@, @next@, @stepOut@, @stepDemand@,
-- @stepBack@, @continue@, @pause@, @setCondBp@, @clearCondBp@,
-- @checkCond@, and a one-atomic-8-byte GOT toggle:
-- untrapped slots point at the direct entry, trapped slots at
-- @rts_dap_trampoline@; @.text@ is never mutated (S7: toggle < 0.5ms).
-- Slice 6 adds the live pause -> inspect -> continue session
-- ('livePausedSession', 'parkLiveThread', 'ReqContinue') driven by
-- @ghcd --dap@ over framed JSON-RPC.
--
-- See Note [DAP stepping semantics], See Note [DAP variable references],
-- See Note [DAP framing], See Note [Paused TSO inspection], See Note
-- [DAP live session], and See Note [DAP GOT slot model] below.
module GhcdDapEngine
  ( -- * Model session
    ThreadId
  , FrameKind (..)
  , MaskState (..)
  , DapFrame (..)
  , HeapObj (..)
  , ModelFiber (..)
  , Session (..)
  , emptySession
  , addThread
  , withHeap
  , withRegistry
  , livePausedFiber
  , liveHeap
  , livePausedSession
  , parkLiveThread
    -- * Slice 16 shadow evaluation and hot-swap generation
  , ShadowEvalContext (..)
  , ShadowView (..)
  , shadowFuelMax
  , shadowContextOf
  , shadowInspect
  , shadowViewJson
  , setGeneration
    -- * Slice 17 exception filters, watchpoints and logpoints
  , Logpoint (..)
  , validExceptionFilters
  , validWatchAccess
  , findBadWatchRefs
  , findUnknownFilter
  , validateLogpoint
  , evalLogpointAt
    -- * Slice 18 rename preview and hot-swap epoch diff
  , HotSwapDiff (..)
  , hotSwapDiff
  , renameSymbolCheck
  , sessionBinders
    -- * Slice 19 epoch snapshot history navigation
  , epochHistoryDepth
  , epochHistoryJson
    -- * Slice 20 restartFrame and read-only hover evaluation
  , restartRefusal
  , validHoverIdent
  , hoverRefusal
  , heapObjName
  , hoverBindingOf
  , effectfulMarkers
    -- * Requests / responses
  , DapRequest (..)
  , DapResponse (..)
  , stepSafePoint
  , evalSafePoint
  , evalSafePointIn
  , frameSafePoint
  , atSafePoint
  , stoppedRefusal
  , stoppedRefusalIn
  , atSafePointIn
  , WaitReason (..)
  , waitReasonOf
  , waitReasonText
  , waitReasonJson
  , dapUsesUnsafeThreadSuspension
  , hsXStackJson
  , frameSourcePath
  , frameColumn
  , BpCond (..)
  , dispatch
  , maxScopedFrame
  , maxCondLen
  , dapUtf8ByteLength
  , maxSourceBytes
  , sourceRefusal
  , maxBpLine
  , maxBpCount
  , maxDapFrameBytes
  , maxDapHeaderBytes
  , maxJournalDepth
    -- * INV-COMP-008 epoch-pinned attach and wire validation
  , validateSeq
  , maxSeq
  , checkSeqOrder
  , validateThreadId
  , validateFrameId
  , attachAtGeneration
  , setBreakpointsAtGeneration
    -- * DAP framing
  , encodeFrame
  , decodeFrame
    -- * GOT slot toggle model
  , GotSlotState (..)
  , GotTable
  , newGotTable
  , toggleBreakpoint
  , gotSlot
    -- * Slice 7 cross-module binding
  , HomeModules
  , demoHomeModules
  , bindModuleBreakpoints
  , resolveFrameSpan
  , crossModuleLiveSession
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (find, intercalate, isInfixOf, isPrefixOf, isSuffixOf, sort, sortBy)
import Data.Char (isAlpha, isAlphaNum, isDigit, isUpper, ord, toLower)
import qualified Data.Foldable as Foldable
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8)
import GhcdDapJson (Json (..))
import qualified GhcdMcpTypes as McpTypes
import GotInfoLayout
  ( InfoId
  , InfoRegistry
  , emptyRegistry
  , gotSlotIndex
  , lookupCold
  )

-- Note [DAP stepping semantics]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Each frame carries a line cursor ('frameLine'..'frameEndLine') plus the
-- call (if any) issued at the current line ('frameCallTarget'). The three
-- line-stepping requests have genuinely distinct depth behavior:
--
-- * 'ReqNext' (step over) advances the innermost cursor and never pushes:
--   a completed frame is popped (returning to its caller, whose cursor
--   advances past the call).
-- * 'ReqStepIn' descends: at a call line it pushes a fresh callee frame
--   (depth + 1); at a non-call line it behaves like 'ReqNext'.
-- * 'ReqStepOut' returns from the innermost function: it pops exactly one
--   frame and advances the caller past the call (depth - 1).
-- When that call sits on the caller's last line, advancing past it
-- completes the caller too: completion cascades ('returnToCaller') to
-- the nearest caller whose cursor stays inside its span, so a stepped
-- fiber never carries a corrupt @line > endLine@ frame that would
-- refuse every later step and local inspection.
--
-- Every mutating step pushes a journal entry first, so 'ReqStepBack'
-- restores the recorded depth. See Note [DAP variable references] for how
-- a stopped frame's state is inspected, and See Note [DAP JSON codec] (in
-- GhcdDapJson) for the value grammar underneath.
--
-- Note [DAP variable references]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'ReqScopes' publishes two scopes per frame: Locals (variablesReference
-- @tid * 1000 + frameId@) and Registers (variablesReference
-- @tid * 1000 + frameId + 500@). 'ReqVariables' honors its reference:
-- scope-scheme references resolve against the live session (frame locals
-- name the line/kind/provenance/call, register refs list the fiber's
-- staged registers), heap-object ids resolve against the model heap
-- (constructor fields that are themselves heap ids stay navigable via
-- their own id, everything else carries reference 0), and anything else
-- is a machine-checkable error. Heap ids must avoid the scope-ref space
-- (quotient by 1000 naming a live thread with an in-range remainder);
-- the fixture heap uses small ids.
-- See Note [DAP stepping semantics] for how frames come to be stopped.
--
-- Note [Paused TSO inspection]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'ReqTsoState', 'ReqCostTrace', and 'ReqInspectPaused' are read-only
-- observers over one paused thread (Slice 4): they never push a journal
-- entry, never force a heap object, and never log an effect. TSO state
-- is the fiber's label, mask ('show' of 'MaskState'), blocker, frame
-- depth, demand-chain length, and staged registers. The cost-centre
-- trace is the innermost-first provenance chain ('frameProvenance' per
-- frame, mirroring the runtime @CostCentreStack.ccsPath@ order) plus
-- the active thunk-update depth; the eval trace is the demand chain,
-- the journal depth, and the logged-effects count. The runtime half of
-- this contract lives in @DapRuntimeGate.tsoStateOf@ /
-- @costCentreTraceOf@ / @evalTraceOf@ / @closureDescribe@ (same field
-- names, same fail-closed sentinels). Unknown threads refuse with a
-- stable @"unknown thread N"@ error; nothing else can fail.
--
-- Note [DAP framing]
-- ~~~~~~~~~~~~~~~~~~~
-- DAP frames run over strict 'B.ByteString' with UTF-8 byte counts (never
-- 'Char' lengths: a body containing U+2014 counts 3, not 1). Decoding
-- parses every @\r\n@-delimited header until the @\r\n\r\n@ terminator,
-- requires exactly one 'Content-Length', tolerates companions like
-- 'Content-Type', and takes exactly the declared bytes (short bodies
-- are violations). Duplicate or malformed 'Content-Length' headers
-- refuse fail-closed instead of picking a winner two readers may
-- disagree on; trailing spaces/tabs after the digits are accepted,
-- matching the resident loop's header parser. See Note [DAP wire
-- limits].
-- See Note [DAP JSON codec] for the body grammar.
--
-- Note [DAP GOT slot model]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The native @__ghc_entry_got[infoId]@ table (see GotInfoLayout) holds one
-- 8-byte entry address per 'InfoId', indexed directly by 'gotSlotIndex'.
-- The model tracks per-slot state abstractly ('SlotDirect' vs
-- 'SlotTrapped' standing for the direct entry vs the @rts_dap_trampoline@
-- address; link-time addresses have no meaning in a model process) over
-- the real 'InfoRegistry': toggling an unregistered id is a
-- machine-checkable error, never a fabricated slot. The 'IORef'-backed
-- 'GotTable' mirrors the one-atomic-store toggle for the timing bound.
-- See Note [DAP stepping semantics] for what a trapped slot triggers.
--
-- Note [B3 GHCD LSP MCP Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Unified batch-131 performance note for the @ghcd@ LSP/DAP/MCP/GreenCST
-- incremental checker. Every replacement below is output-identical to
-- the code it supersedes (same order, same elements, same rendering)
-- and removes a quadratic scan:
--
-- * @nub@ (pairwise @O(n^2)@ dedup) becomes 'ordNubDap' (one
--   'Set'-backed pass, @O(n log n)@, first-occurrence order kept) or
--   'dedupSortedDap' (one linear pass over an already-sorted list).
-- * @sort (nub xs)@ becomes @dedupSortedDap (sort xs)@: sorting is
--   @O(n log n)@ and the dedup pass is linear, identical output.
-- * The old 'nubSorted' (@filter (\/= y)@ per element, @O(n^2)@) is the
--   same first-occurrence dedup as 'ordNubDap', now in @O(n log n)@.
-- * Per-cursor and per-frame scans that rebuilt grouping maps per
--   query stay precomputed (see Note [Occurrence grouping] and Note
--   [Hover lookup indexes] in 'LspServer').
--
-- Request-bounded lists (single DAP request payloads, small watch
-- registries, fixed tool-name tables) intentionally stay plain lists:
-- 'Set' only pays off where the input grows with the workspace.
--
-- | Insertion-order duplicate removal via a 'Set' worklist:
-- @O(n log n)@, total. See Note [B3 GHCD LSP MCP Perf].
ordNubDap :: Ord a => [a] -> [a]
ordNubDap = go Set.empty
  where
    go _seen [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Adjacent-duplicate removal over a sorted list: @O(n)@, total.
-- See Note [B3 GHCD LSP MCP Perf].
dedupSortedDap :: Eq a => [a] -> [a]
dedupSortedDap [] = []
dedupSortedDap [x] = [x]
dedupSortedDap (x : y : rest)
  | x == y = dedupSortedDap (y : rest)
  | otherwise = x : dedupSortedDap (y : rest)

-- Note [DAP live session]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 6 drives a real pause -> inspect -> continue cycle over
-- Content-Length-framed JSON-RPC against @ghcd --dap@ (see
-- 'GhcdMain.answerDap', See Note [Unified CLI dispatch] there):
-- 'ReqSetBreakpoints' with a non-empty line list arms the trap and parks
-- the live paused fiber ('parkLiveThread', idempotent: a session that
-- already pauses thread 1 is returned unchanged, and live heap ids are
-- only installed when missing, so caller state is never clobbered);
-- clearing every breakpoint leaves the parked fiber in place until an
-- explicit @continue@ or @disconnect@. The 'ReqThreads' /
-- 'ReqStackTrace' / 'ReqScopes' / 'ReqVariables' / 'ReqEvaluate'
-- observers inspect the parked fiber without forcing (See Note [Paused
-- TSO inspection], See Note [DAP variable references]), the stepping
-- requests advance it with journal cover (See Note [DAP stepping
-- semantics]), and 'ReqContinue' resumes it with a read-only
-- acknowledgement (no journal entry: resume is not time travel).
-- Every request is fail-closed: unknown threads, out-of-range frames,
-- unresolvable references and expressions refuse with a stable message,
-- never an exception. The field vocabulary (label, mask, blockedOn,
-- depth, demandDepth, registers; frame name/kind/provenance/line/
-- endLine/callTarget) matches @DapRuntimeGate.tsoStateOf@ /
-- @costCentreTraceOf@ / @closureDescribe@ on the JVM side, so one client
-- renders both halves. While the JVM gate is disarmed the whole debug
-- path costs zero machine instructions (@DapRuntimeGate.isArmedFast@
-- constant-folds); the Haskell observers likewise never force a model
-- thunk.

-- ------------------------------------------------------------- model session

type ThreadId = Int

data FrameKind = ActiveFrame | ThunkUpdateFrame | CatchFrame
  deriving (Eq, Show)

data MaskState = Unmasked | MaskedInterruptible | MaskedUninterruptible
  deriving (Eq, Show)

-- | One dual stack-trace frame: the real continuation frame plus its
-- lexical producer provenance (@Info.lexicalCostCenterId@ chain), a line
-- cursor, and the call (if any) at the current line.
data DapFrame = DapFrame
  { frameName :: String
  , frameKind :: FrameKind
  , frameProvenance :: String
  , frameLine :: Int
  , frameEndLine :: Int
  , frameCallTarget :: Maybe String
  } deriving (Eq, Show)

-- | Model guest-heap object. 'HThunk' with 'thunkBlackhole' set mirrors a
-- blackholed thunk owned by a paused fiber.
data HeapObj
  = HThunk { thunkName :: String, thunkEnvW :: Int, thunkEnvR :: Int
           , thunkBlackhole :: Maybe ThreadId }
  | HCon { conName :: String, conFields :: [Int] }
  | HPrim Integer
  deriving (Eq, Show)

data ModelFiber = ModelFiber
  { fiberLabel :: String
  , fiberMask :: MaskState
  , fiberBlockedOn :: Maybe String
  , fiberFrames :: [DapFrame]
  , fiberDemandChain :: [Int]
  , fiberRegs :: [(String, String)]
  } deriving (Eq, Show)

data Session = Session
  { sessBreakpoints :: [(String, [Int])]
  , sessThreads :: [(ThreadId, ModelFiber)]
  , sessHeap :: [(Int, HeapObj)]
  , sessJournal :: [[(ThreadId, [DapFrame])]]
  , sessEffects :: [String]
  , sessGotRegistry :: InfoRegistry
  , sessGotTrapped :: [InfoId]
  , sessPaused :: [ThreadId]
  , sessConds :: Map.Map (String, Int) BpCond
  , sessGeneration :: !Int
  , sessExcFilters :: ![String]
  , sessWatchpoints :: ![(Int, String)]
  , sessLogpoints :: !(Map.Map (String, Int) Logpoint)
  } deriving (Eq, Show)

-- | One conditional logpoint: the message template plus the optional
-- gating condition and hit-count threshold (empty means absent).
-- See Note [Slice 17 exception filters, watchpoints and logpoints].
data Logpoint = Logpoint
  { lpMessage :: !String
  , lpCondition :: !String
  , lpHit :: !String
  } deriving (Eq, Show)

emptySession :: Session
emptySession = Session [] [] [] [] [] emptyRegistry [] [] Map.empty 0 [] [] Map.empty

addThread :: Session -> ThreadId -> ModelFiber -> Session
addThread s tid f =
  Session
    (sessBreakpoints s)
    ((tid, f) : filter ((/= tid) . fst) (sessThreads s))
    (sessHeap s)
    (sessJournal s)
    (sessEffects s)
    (sessGotRegistry s)
    (sessGotTrapped s)
    (sessPaused s)
    (sessConds s)
    (sessGeneration s)
    (sessExcFilters s)
    (sessWatchpoints s)
    (sessLogpoints s)

-- | Replace the model heap (total construction; no partial update).
withHeap :: Session -> [(Int, HeapObj)] -> Session
withHeap s heap =
  Session
    (sessBreakpoints s)
    (sessThreads s)
    heap
    (sessJournal s)
    (sessEffects s)
    (sessGotRegistry s)
    (sessGotTrapped s)
    (sessPaused s)
    (sessConds s)
    (sessGeneration s)
    (sessExcFilters s)
    (sessWatchpoints s)
    (sessLogpoints s)

-- | Replace the GOT registry and clear traps (total construction).
withRegistry :: Session -> InfoRegistry -> Session
withRegistry s reg =
  Session
    (sessBreakpoints s)
    (sessThreads s)
    (sessHeap s)
    (sessJournal s)
    (sessEffects s)
    reg
    []
    (sessPaused s)
    (sessConds s)
    (sessGeneration s)
    (sessExcFilters s)
    (sessWatchpoints s)
    (sessLogpoints s)

setThreads :: Session -> [(ThreadId, ModelFiber)] -> Session
setThreads s tf =
  Session
    (sessBreakpoints s)
    tf
    (sessHeap s)
    (sessJournal s)
    (sessEffects s)
    (sessGotRegistry s)
    (sessGotTrapped s)
    (sessPaused s)
    (sessConds s)
    (sessGeneration s)
    (sessExcFilters s)
    (sessWatchpoints s)
    (sessLogpoints s)

setFiberFrames :: ModelFiber -> [DapFrame] -> ModelFiber
setFiberFrames f fr =
  ModelFiber
    (fiberLabel f)
    (fiberMask f)
    (fiberBlockedOn f)
    fr
    (fiberDemandChain f)
    (fiberRegs f)

snapshotThreads :: Session -> [(ThreadId, [DapFrame])]
snapshotThreads s = map (\(tid, f) -> (tid, fiberFrames f)) (sessThreads s)

-- | One-thread snapshot for the journal: frames of @tid@ only
-- ('snapshotThreads' fallback when the thread is absent, which
-- the stepping callers never produce). See
-- Note [Bounded DAP journal and headers].
snapshotThread :: ThreadId -> Session -> [(ThreadId, [DapFrame])]
snapshotThread tid s = case lookupThread s tid of
  Just f -> [(tid, fiberFrames f)]
  Nothing -> snapshotThreads s

restoreThreads :: Session -> [(ThreadId, [DapFrame])] -> Session
restoreThreads s snap =
  setThreads s
    [ (tid, setFiberFrames f fr)
    | (tid, f) <- sessThreads s
    , let fr = case lookup tid snap of
            Just saved -> saved
            Nothing -> fiberFrames f
    ]

-- | The live paused fiber parked by 'parkLiveThread': @main@ stopped at
-- a call line over @strictAdd@, mirroring the posted-snapshot vocabulary
-- (See Note [DAP live session]). Total construction.
livePausedFiber :: ModelFiber
livePausedFiber = ModelFiber
  { fiberLabel = "fib-1"
  , fiberMask = Unmasked
  , fiberBlockedOn = Nothing
  , fiberFrames =
      [ DapFrame "main" ActiveFrame "Main.main (Main.hs:1:1)" 9 20 (Just "strictAdd")
      , DapFrame "strictAdd" ActiveFrame "Main.strictAdd (Main.hs:9:3)" 3 10 Nothing
      ]
  , fiberDemandChain = [11]
  , fiberRegs = [("r0", "Main.x"), ("w0", "42")]
  }

-- | Heap behind the live paused fiber: an unevaluated thunk, a thunk
-- blackholed by the paused fiber, a constructor over a thunk id, a
-- primitive, and a self-cyclic constructor (the deterministic fuel-cap
-- and cycle fixture for Slice 16 shadow inspection). Total
-- construction.
liveHeap :: [(Int, HeapObj)]
liveHeap =
  [ (11, HThunk "Main.x" 1 2 Nothing)
  , (12, HThunk "Main.y" 0 1 (Just 1))
  , (13, HCon "Main.Cons" [11, 42])
  , (14, HPrim 42)
  , (15, HCon "Main.Cyc" [15])
  ]

-- | A session with exactly the live paused fiber parked (thread 1) over
-- the live heap. Total construction. See Note [DAP live session].
livePausedSession :: Session
livePausedSession = addThread (withHeap emptySession liveHeap) 1 livePausedFiber

-- | Park the live paused fiber (thread 1) when nothing is parked there.
-- Idempotent and non-destructive: a session that already pauses thread 1
-- is returned unchanged, and live heap ids are installed only when the
-- session does not already bind them. See Note [DAP live session].
parkLiveThread :: Session -> Session
parkLiveThread s = case lookupThread s 1 of
  Just _paused -> s
  Nothing -> addThread (withHeap s (sessHeap s ++ missingLive)) 1 livePausedFiber
  where
    missingLive =
      [kv | kv@(vid, _obj) <- liveHeap, lookup vid (sessHeap s) == Nothing]

-- ------------------------------------------------------- requests/responses

-- | The eighteen DAP requests of the Slice 4-6 surface plus Slice 16. 'ReqToggleBp'
-- models the native GOT-slot toggle (@ghcd --dap --toggle-bp <infoId>@).
-- See Note [DAP GOT slot model]. The Slice 4 inspection requests
-- ('ReqInspectPaused', 'ReqTsoState', 'ReqCostTrace') are read-only
-- observers over a paused thread: frame bindings, TSO state, and the
-- cost-centre/eval trace. See Note [Paused TSO inspection]. The Slice 6
-- 'ReqContinue' request resumes a paused thread with a read-only
-- acknowledgement (no journal entry). See Note [DAP live session].
-- The Slice 16 requests ('ReqShadowInspect', 'ReqHotSwap',
-- 'ReqSyncBreakpoints') add fuel-capped structured value inspection
-- and atomic hot-swap generation tracking without touching the
-- Slice 4-6 shapes. See Note [Slice 16 shadow-eval structured
-- inspection and hot-swap generation]. The Slice 20 requests
-- ('ReqRestartFrame', 'ReqHoverEval') add snapshot-pinned frame
-- restart and a read-only hover inspector over snapshot bindings.
-- See Note [Slice 20 restartFrame and read-only hover evaluation].
-- The Slice 21 request ('ReqEvalWatchpoint') adds snapshot-pinned
-- read-only conditional watchpoint evaluation over one heap data
-- id. See Note [Slice 21 conditional watchpoint evaluation].
data DapRequest
  = ReqSetBreakpoints String [Int]
  | ReqThreads
  | ReqStackTrace ThreadId
  | ReqHsXStack ThreadId
  | ReqScopes ThreadId Int
  | ReqVariables Int
  | ReqEvaluate ThreadId String Bool
  | ReqStepIn ThreadId
  | ReqNext ThreadId
  | ReqStepOut ThreadId
  | ReqStepDemand ThreadId
  | ReqStepBack
  | ReqEpochHistory
  | ReqContinue ThreadId
  | ReqPause ThreadId
  | ReqSetCondBp String Int String (Maybe Int)
  | ReqClearCondBp String Int
  | ReqCheckCond ThreadId String Int
  | ReqToggleBp Int
  | ReqRestartFrame ThreadId Int Int
  | ReqHoverEval ThreadId Int String
  | ReqEvalWatchpoint ThreadId Int Int String Int
  | ReqInspectPaused ThreadId
  | ReqTsoState ThreadId
  | ReqCostTrace ThreadId
  | ReqShadowInspect ThreadId Int Int
  | ReqHotSwap Int
  | ReqSyncBreakpoints String [Int] Int
  | ReqSetExceptionBreakpoints [String] [(String, String)]
  | ReqDataBreakpointInfo Int
  | ReqSetDataBreakpoints [(Int, String)]
  | ReqSetLogpoint String Int String String String
  | ReqRenameSymbol String String
  | ReqHotSwapDiff Int [(String, String, Int, Int)] [(String, String, Int, Int)]
  deriving (Eq, Show)

-- | One breakpoint condition: an optional watch expression plus an
-- optional hit-count gate. Both are validated before they are
-- stored (see 'dispatch'): the expression must be a non-empty string
-- of bounded length, the hit count a positive integer.
-- See Note [DAP pause and conditional breakpoints].
data BpCond = BpCond
  { condExpr :: !(Maybe String)
  , condHit :: !(Maybe Int)
  } deriving (Eq, Show)

-- | 'RespOk' carries the response payload; 'RespError' carries a stable
-- machine-checkable message (no pretty-error scraping, §5.6 style).
data DapResponse
  = RespOk Json
  | RespError String
  deriving (Eq, Show)

jbool :: Bool -> Json
jbool = JBool

jstr :: String -> Json
jstr = JStr

jnum :: Int -> Json
jnum = JNum . fromIntegral

-- Note [DAP source-location mapping]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- DAP clients navigate by structured source, not by scraping
-- provenance text: every stack frame ('frameToJson' and
-- 'hsXFrameToJson' alike) now carries @source: {name, path}@ plus a
-- 1-based @column@, and every verified breakpoint ('breakpointsJson')
-- carries the same @source@ object for its file. The path is parsed
-- total-fashion from the provenance span
-- @Module.f (Path.hs:L:C)@ ('frameSourcePath' / 'frameColumn');
-- @name@ is the basename of that path. Synthetic frames without a
-- parseable span (the @call from X@ callee pushed by 'ReqStepIn')
-- fall back deterministically to the dotted frame name's module
-- prefix (@Lib.helper@ -> @Lib.hs@) at column 1, never to a crash or
-- an empty source a client cannot open. The frame's line cursor
-- ('frameLine') stays authoritative for @line@; the provenance line
-- is only validated numeric during the parse.
-- See Note [DAP stepping semantics] and Note [Cross-module DAP
-- binding].
--
-- See Note [DAP source-location mapping] at 'frameSourcePath',
-- 'frameColumn', 'frameToJson', 'hsXFrameToJson' and
-- 'breakpointsJson'.

-- | Basename of a source path (total: after the last @/@).
sourceBaseName :: String -> String
sourceBaseName p = reverse (takeWhile (/= '/') (reverse p))

-- | Split at the last separator (total).
splitLastColon :: String -> Maybe (String, String)
splitLastColon s = case break (== ':') (reverse s) of
  (afterRev, _sep : beforeRev) -> Just (reverse beforeRev, reverse afterRev)
  _missing -> Nothing

-- | Parse a non-empty digit string (total). Runs longer than nine
-- digits refuse: source lines/columns past @999999999@ name no span,
-- and an unbounded digit fold would wrap 'Int' into a bogus accepted
-- value (W295-g02). See Note [W295 unified DAP/MCP bounds].
parseNat :: String -> Maybe Int
parseNat s
  | length s > 9 = Nothing
  | null s = Nothing
  | all isDigit s =
      Just (foldl (\n d -> n * 10 + (fromEnum d - fromEnum '0')) 0 s)
  | otherwise = Nothing

-- | The @(path, line, column)@ inside a provenance @(...@ span
-- (total: 'Nothing' when absent or malformed).
provenanceSpan :: String -> Maybe (String, Int, Int)
provenanceSpan prov = do
  inner <- case dropWhile (/= '(') prov of
    (_open : rest) -> case break (== ')') rest of
      (txt, _close : _tail) -> Just txt
      _unterminated -> Nothing
    _noSpan -> Nothing
  (beforeCol, colS) <- splitLastColon inner
  (path, lineS) <- splitLastColon beforeCol
  col <- parseNat colS
  line <- parseNat lineS
  if null path || col < 1 then Nothing else Just (path, line, col)

-- | Deterministic fallback source for frames without a provenance
-- span: the frame name's module prefix plus @.hs@ (total).
fallbackSourcePath :: DapFrame -> String
fallbackSourcePath fr =
  let prefix = takeWhile (\c -> isAlphaNum c || c == '_' || c == '-')
                 (takeWhile (/= '.') (frameName fr))
  in if null prefix then "unknown.hs" else prefix ++ ".hs"

-- | Structured DAP @source@ for one frame. See Note [DAP
-- source-location mapping].
frameSourcePath :: DapFrame -> String
frameSourcePath fr = case provenanceSpan (frameProvenance fr) of
  Just (p, _line, _col) -> p
  Nothing -> fallbackSourcePath fr

-- | 1-based source column for one frame (fallback 1). See Note [DAP
-- source-location mapping].
frameColumn :: DapFrame -> Int
frameColumn fr = case provenanceSpan (frameProvenance fr) of
  Just (_p, _line, col) -> col
  Nothing -> 1

-- | DAP @source@ object for a path: basename as @name@, full @path@.
sourceJson :: String -> Json
sourceJson p = JObj [ ("name", jstr (sourceBaseName p)), ("path", jstr p) ]

frameToJson :: Int -> DapFrame -> Json
frameToJson i f = JObj
  [ ("id", jnum i)
  , ("name", jstr (frameName f))
  , ("kind", jstr (show (frameKind f)))
  , ("provenance", jstr (frameProvenance f))
  , ("source", sourceJson (frameSourcePath f))
  , ("line", jnum (frameLine f))
  , ("column", jnum (frameColumn f))
  , ("endLine", jnum (frameEndLine f))
  , ("callTarget", case frameCallTarget f of
      Just t -> jstr t
      Nothing -> JNull)
  ]

-- Note [HsXStack explicit frame inspection]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'ReqHsXStack' renders the explicit Haskell stack ('HsXStack', the
-- Java-side @bridge/rt/HsXStack@ vocabulary) as data: every frame
-- carries its 'frameToJson' fields plus a per-frame @safePoint@ flag
-- ('frameSafePoint': an active frame whose line cursor lies inside
-- its span), and the payload carries the depth plus a whole-stack
-- @atSafePoint@ (non-empty and 'stepSafePoint' clean). Inspection is
-- read-only and total: unknown threads refuse @unknown thread N@,
-- an empty or corrupt stack renders depth 0 / unsafe flags instead
-- of crashing, and no journal entry is pushed. Conditional hits
-- ('ReqCheckCond', See Note [DAP pause and conditional breakpoints])
-- pause only at a safe point: a value or hit-only gate evaluated on
-- a catch, blocked, empty or corrupt stack reports @paused:false@
-- with the session untouched, never a pause a stepper cannot honour.
--
-- See Note [HsXStack explicit frame inspection] at 'ReqHsXStack',
-- 'frameSafePoint', 'hsXStackJson', 'dispatch' and 'DapRuntimeGate'.

-- | Whether one frame sits at a safe point (active, cursor in span).
-- See Note [HsXStack explicit frame inspection].
frameSafePoint :: DapFrame -> Bool
frameSafePoint fr =
  frameKind fr == ActiveFrame
  && frameLine fr >= 1
  && frameLine fr <= frameEndLine fr

-- | Explicit HsXStack rendering of one frame (total).
-- See Note [HsXStack explicit frame inspection].
hsXFrameToJson :: Int -> DapFrame -> Json
hsXFrameToJson i f = JObj
  [ ("id", jnum i)
  , ("name", jstr (frameName f))
  , ("kind", jstr (show (frameKind f)))
  , ("provenance", jstr (frameProvenance f))
  , ("source", sourceJson (frameSourcePath f))
  , ("line", jnum (frameLine f))
  , ("column", jnum (frameColumn f))
  , ("endLine", jnum (frameEndLine f))
  , ("safePoint", jbool (frameSafePoint f))
  , ("callTarget", case frameCallTarget f of
      Just t -> jstr t
      Nothing -> JNull)
  ]

-- | Whole-stack safe point: non-empty and 'stepSafePoint' clean.
-- See Note [HsXStack explicit frame inspection].
atSafePoint :: ThreadId -> ModelFiber -> Bool
atSafePoint tid f = case fiberFrames f of
  [] -> False
  _frs -> case stepSafePoint tid f of
    Nothing -> True
    Just _msg -> False

-- | Explicit HsXStack payload for one thread ('Nothing' unknown).
-- See Note [HsXStack explicit frame inspection].
hsXStackJson :: Session -> ThreadId -> Maybe Json
hsXStackJson s tid = case lookupThread s tid of
  Nothing -> Nothing
  Just f -> Just (JObj
    [ ("thread", jnum tid)
    , ("hsXStack", JArr (zipWith hsXFrameToJson [1 ..] (fiberFrames f)))
    , ("depth", jnum (length (fiberFrames f)))
    , ("atSafePoint", jbool (atSafePointIn s tid f))
    , ("waitReason", case waitReasonOf s tid f of
        Just wr -> waitReasonJson wr
        Nothing -> JNull)
    ])

-- | Peek-without-forcing renderer over a heap association list:
-- unevaluated thunks render symbolically, blackholed thunks name their
-- owner fiber, and no model thunk is ever forced by rendering.
peekHeapList :: [(Int, HeapObj)] -> Int -> String
peekHeapList heap varId = case lookup varId heap of
  Nothing -> "<unknown var " ++ show varId ++ ">"
  Just (HThunk name w r Nothing) ->
    "<thunk: " ++ name ++ " +env(" ++ show w ++ "W," ++ show r ++ "R)>"
  Just (HThunk _name _w _r (Just k)) -> "<blackholed by paused Fiber #" ++ show k ++ ">"
  Just (HCon name fs) -> name ++ "(" ++ commaInts fs ++ ")"
  Just (HPrim n) -> show n
  where
    commaInts [] = []
    commaInts [x] = show x
    commaInts (x : xs) = show x ++ "," ++ commaInts xs

-- | Peek-without-forcing renderer for the model heap: unevaluated thunks
-- render symbolically, blackholed thunks name their owner fiber, and no
-- model thunk is ever forced by rendering.
peekHeap :: Session -> Int -> String
peekHeap s = peekHeapList (sessHeap s)

lookupThread :: Session -> ThreadId -> Maybe ModelFiber
lookupThread s tid = lookup tid (sessThreads s)

updateThread :: Session -> ThreadId -> ModelFiber -> Session
updateThread s tid f = setThreads s ((tid, f) : filter ((/= tid) . fst) (sessThreads s))

-- Note [Slice 22 no-op steps and scope reference range]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Two out-of-contract transitions used to succeed silently:
--
-- * A line step on a thread with an empty stack changes nothing, yet
--   journalled a snapshot, so 'ReqStepBack' later "restored" an
--   identical state and the epoch depth drifted. 'stepOutcome' now
--   journals and updates only when the step actually moved
--   (@stepped:true@); a no-op answers @stepped:false@ with the
--   session byte-identical.
-- * 'ReqScopes' encodes @tid * 1000 + frameId@ (Locals) and
--   @+ 500@ (Registers) per Note [DAP variable references]. Frame
--   ids above 'maxScopedFrame' (500) make the Locals reference alias
--   another frame's Registers range or the next thread's id, so
--   'resolveVariables' would answer the wrong data. Such frames now
--   refuse fail-closed instead of publishing an ambiguous reference.

-- | Deepest frame id 'ReqScopes' can address unambiguously.
-- See Note [Slice 22 no-op steps and scope reference range].
maxScopedFrame :: Int
maxScopedFrame = 500

-- Note [DAP step safe-points]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A line step ('ReqNext', 'ReqStepIn', 'ReqStepOut') is only defined
-- at a safe point: the thread is not blocked, the innermost frame is
-- an 'ActiveFrame' (a 'CatchFrame' handler or a 'ThunkUpdateFrame'
-- force has no source-line cursor to advance), and its line cursor
-- lies inside @[frameLine, frameEndLine]@. Outside a safe point the
-- step refuses fail-closed with the session (journal included)
-- untouched, mirroring the @paused thread N@ refusal. An empty
-- stack stays a no-op (@stepped:false@, See Note [Slice 22 no-op
-- steps and scope reference range]), and 'ReqStepDemand' -- whose
-- target is precisely a 'ThunkUpdateFrame' force -- is gated only
-- on the blocked check.
--
-- See Note [DAP step safe-points] at 'stepSafePoint'.

-- | Safe-point refusal for one line step, or 'Nothing' at a safe
-- point. See Note [DAP step safe-points].
stepSafePoint :: ThreadId -> ModelFiber -> Maybe String
stepSafePoint tid f = case fiberBlockedOn f of
  Just b -> Just ("blocked thread " ++ show tid ++ ": " ++ b)
  Nothing -> case fiberFrames f of
    [] -> Nothing
    (fr : _rest)
      | frameKind fr /= ActiveFrame ->
          Just ("not at safe point: " ++ show (frameKind fr)
                ++ " frame " ++ frameName fr)
      | frameLine fr < 1 || frameLine fr > frameEndLine fr ->
          Just ("not at safe point: bad line " ++ show (frameLine fr))
      | otherwise -> Nothing

-- Note [Shadow watch safe points]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'ReqEvaluate' (shadow peek and force-in-place alike) is only defined
-- over a suspended closure at a safe point ('atSafePoint', See Note
-- [HsXStack explicit frame inspection]): blocked, catch/thunk-update
-- topped, corrupt-line and empty stacks refuse fail-closed with the
-- session byte-identical, so no effect is logged and no thunk is peeked
-- or forced off a frame a stepper cannot honour ('evalSafePoint').
-- 'HsXStack' unwinding re-gates evaluation to the new top frame:
-- 'ReqStepOut' onto a catch frame or off the last frame makes the next
-- watch refuse until a safe frame is reached again. At a safe point
-- the transactional semantics are unchanged (thunk/value peek, effect
-- fence logged at the engine, blackhole forced only in place).
-- See Note [Shadow watch safe points] at 'evalSafePoint' and
-- 'DapRuntimeGate.pauseWhenValue'; the heap-aware form actually
-- gating 'ReqEvaluate' is in Note [Shadow watch heap-aware safe
-- points].
--
-- | Safe-point refusal for one watch evaluation, or 'Nothing' at a
-- safe point. See Note [Shadow watch safe points].
evalSafePoint :: ThreadId -> ModelFiber -> Maybe String
evalSafePoint tid f
  | atSafePoint tid f = Nothing
  | otherwise = Just (case stepSafePoint tid f of
      Just msg -> msg
      Nothing -> "not at safe point: empty stack thread " ++ show tid)

-- Note [Shadow watch heap-aware safe points]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'evalSafePoint' is session-free: it folds 'atSafePoint', which
-- reads only 'fiberBlockedOn' and the top frame. A fiber with
-- @blockedOn = Nothing@, an active top frame with its cursor in
-- span, but whose demand-chain head is a blackholed thunk therefore
-- passed the watch gate and was shadow-evaluated -- or, with
-- force-in-place, forced -- as if runnable, even though every line
-- step on the same fiber refuses (See Note [DAP blocked fiber wait
-- reasons]). 'evalSafePointIn' is the heap-aware form used by
-- 'ReqEvaluate': it gates on 'atSafePointIn' and reports the
-- 'waitRefusal' text verbatim (@blocked thread N: BlackHole #k ...
-- owned by Fiber #m@), so evaluation, stepping, variable inspection
-- ('stoppedRefusalIn') and conditional pauses all refuse on exactly
-- the same waits, session byte-identical. The session-free
-- 'evalSafePoint' remains for callers without a session to judge
-- against; no evaluation path in 'dispatch' uses it any more.
--
-- See Note [Shadow watch heap-aware safe points] at
-- 'evalSafePointIn' and 'dispatch'.

-- | Heap-aware safe-point refusal for one watch evaluation in one
-- session, or 'Nothing' at a safe point.
-- See Note [Shadow watch heap-aware safe points].
evalSafePointIn :: Session -> ThreadId -> ModelFiber -> Maybe String
evalSafePointIn s tid f
  | atSafePointIn s tid f = Nothing
  | otherwise = Just (case waitRefusal s tid f of
      Just msg -> msg
      Nothing -> case stepSafePoint tid f of
        Just msg -> msg
        Nothing -> "not at safe point: empty stack thread " ++ show tid)

-- | Blocked-thread refusal shared by 'ReqStepDemand'.
-- See Note [DAP step safe-points].
blockedRefusal :: ThreadId -> ModelFiber -> Maybe String
blockedRefusal tid f = case fiberBlockedOn f of
  Just b -> Just ("blocked thread " ++ show tid ++ ": " ++ b)
  Nothing -> Nothing

-- Note [DAP blocked fiber wait reasons]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'stepSafePoint' read only the free-text 'fiberBlockedOn', so a fiber
-- with @blockedOn = Nothing@ whose demand chain head is a blackholed
-- thunk (owned by any fiber, itself included) stepped -- and via
-- 'ReqStepDemand' forced -- as if runnable. 'waitReasonOf' surfaces the
-- wait structurally: a verbatim 'WaitMVar'/'WaitBlocked' from
-- 'fiberBlockedOn' (legacy refusal text preserved), else a demand
-- head 'HThunk' carrying a blackhole owner as
-- @WaitBlackHole var name owner@ (head only: a blackhole deeper in
-- the chain is a later demand, and the updating fiber's own plain
-- head is progress, not a wait). Every line step and 'ReqStepDemand'
-- refuse on it session-byte-identical via 'waitRefusal'
-- (@blocked thread N: <waitReasonText>@), 'atSafePointIn' folds it into
-- the whole-stack safe point used by 'hsXStackJson', the TSO snapshot
-- and conditional pauses, and the refusal is pure model inspection:
-- no host thread is ever suspended or stopped to probe a fiber
-- ('dapUsesUnsafeThreadSuspension' is 'False' by construction).
--
-- See Note [DAP blocked fiber wait reasons] at 'waitReasonOf',
-- 'waitReasonText', 'waitReasonJson', 'atSafePointIn', 'dispatch'.

-- | Why one fiber cannot step, or 'Nothing' when it is runnable.
-- See Note [DAP blocked fiber wait reasons].
data WaitReason
  = WaitMVar String
  | WaitBlocked String
  | WaitBlackHole Int String ThreadId
  deriving (Eq, Show)

-- | Classify one fiber's wait against the model heap (total).
-- See Note [DAP blocked fiber wait reasons].
waitReasonOf :: Session -> ThreadId -> ModelFiber -> Maybe WaitReason
waitReasonOf _s _tid f = case fiberBlockedOn f of
  Just b
    | "MVar" `isInfixOf` b -> Just (WaitMVar b)
    | otherwise -> Just (WaitBlocked b)
  Nothing -> case fiberDemandChain f of
    [] -> Nothing
    (vid : _rest) -> case lookup vid (sessHeap _s) of
      Just (HThunk name _w _r (Just owner)) -> Just (WaitBlackHole vid name owner)
      _other -> Nothing

-- | Stable refusal text for one wait reason (legacy text preserved
-- for verbatim blocked reasons). See Note [DAP blocked fiber wait reasons].
waitReasonText :: WaitReason -> String
waitReasonText (WaitMVar b) = b
waitReasonText (WaitBlocked b) = b
waitReasonText (WaitBlackHole vid name owner) =
  "BlackHole #" ++ show vid ++ " (" ++ name ++ ") owned by Fiber #" ++ show owner

-- | Structured @waitReason@ payload (@kind@ + @detail@).
-- See Note [DAP blocked fiber wait reasons].
waitReasonJson :: WaitReason -> Json
waitReasonJson wr = JObj
  [ ("kind", jstr (case wr of
      WaitMVar _b -> "mvar"
      WaitBlocked _b -> "blocked"
      WaitBlackHole _vid _name _owner -> "blackhole"))
  , ("detail", jstr (waitReasonText wr))
  ]

-- | Heap-aware blocked refusal: verbatim for 'fiberBlockedOn' waits
-- (via 'blockedRefusal'), derived for blackhole waits.
-- See Note [DAP blocked fiber wait reasons].
waitRefusal :: Session -> ThreadId -> ModelFiber -> Maybe String
waitRefusal s tid f = case blockedRefusal tid f of
  Just msg -> Just msg
  Nothing -> case waitReasonOf s tid f of
    Just wr -> Just ("blocked thread " ++ show tid ++ ": " ++ waitReasonText wr)
    Nothing -> Nothing

-- | Whole-stack safe point in one session ('atSafePoint' plus no
-- heap-derived wait). See Note [DAP blocked fiber wait reasons].
atSafePointIn :: Session -> ThreadId -> ModelFiber -> Bool
atSafePointIn s tid f = case waitRefusal s tid f of
  Just _msg -> False
  Nothing -> atSafePoint tid f

-- | Witness: stepping probes fibers by pure model inspection only;
-- no host-thread suspension primitive is used anywhere on this path.
-- See Note [DAP blocked fiber wait reasons].
dapUsesUnsafeThreadSuspension :: Bool
dapUsesUnsafeThreadSuspension = False

-- Note [Concurrent thread enumeration and stopped inspection]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Multiple live 'ModelFiber' TSOs coexist in one session ('addThread'
-- prepends, so raw @sessThreads@ order is insertion-reversed and
-- schedule-dependent). 'ReqThreads' therefore enumerates in canonical
-- thread-id order, and 'DapRuntimeGate.gateThreads' canonicalizes the
-- same way, so a client rendering every live fiber sees one stable
-- sequence regardless of spawn order. Enumeration itself is read-only
-- and total over every live fiber, stopped or running.
--
-- Variable inspection is stricter: 'ReqScopes' and the scope-shaped
-- 'ReqVariables' references (locals @tid * 1000 + frameId@, registers
-- @+ 500@) publish or resolve a stopped fiber's frame state, so they
-- refuse fail-closed unless the addressed fiber is stopped at a safe
-- point. The session-free 'stoppedRefusal' gates on 'atSafePoint'
-- (non-empty, unblocked, active top frame with its cursor in span);
-- 'stoppedRefusalIn' gates on the heap-aware 'atSafePointIn', folding
-- in the 'waitReasonOf' waits of Note [DAP blocked fiber wait
-- reasons], so a fiber blocked on a blackholed demand head refuses
-- inspection too. A running, blocked, blackhole-waiting, corrupt,
-- catch/thunk-update-topped or empty fiber refuses with the session
-- byte-identical and no variables leaked; heap-object references keep
-- their existing owner-free peek semantics (See Note [DAP variable
-- references]). This mirrors the 'ReqEvaluate' safe-point gate (See
-- Note [Shadow watch safe points]) on the inspection surface.
--
-- See Note [Concurrent thread enumeration and stopped inspection] at
-- 'stoppedRefusal', 'stoppedRefusalIn', 'resolveVariables' and
-- 'dispatch'.

-- | Stop-point refusal for variable inspection, or 'Nothing' when the
-- fiber is stopped at a safe point. See Note [Concurrent thread
-- enumeration and stopped inspection].
stoppedRefusal :: ThreadId -> ModelFiber -> Maybe String
stoppedRefusal tid f
  | atSafePoint tid f = Nothing
  | otherwise = Just ("thread " ++ show tid ++ " not stopped at safe point: "
                      ++ detail)
  where
    detail = case stepSafePoint tid f of
      Just msg -> msg
      Nothing -> "empty stack thread " ++ show tid

-- | Heap-aware stop-point refusal in one session ('atSafePointIn'
-- plus 'waitRefusal'), or 'Nothing' when stopped at a safe point.
-- See Note [Concurrent thread enumeration and stopped inspection].
stoppedRefusalIn :: Session -> ThreadId -> ModelFiber -> Maybe String
stoppedRefusalIn s tid f
  | atSafePointIn s tid f = Nothing
  | otherwise = Just ("thread " ++ show tid ++ " not stopped at safe point: "
                      ++ detail)
  where
    detail = case waitRefusal s tid f of
      Just msg -> msg
      Nothing -> case stepSafePoint tid f of
        Just msg -> msg
        Nothing -> "empty stack thread " ++ show tid

-- | 'ReqStepDemand' core: jump to the next thunk-force frame,
-- journalled. See Note [DAP step safe-points].
demandStep :: Session -> ThreadId -> ModelFiber -> (Session, DapResponse)
demandStep s tid f = case stepDemandFrames f of
  Nothing -> (s, RespOk (JObj [("atEnd", jbool True)]))
  Just (f', desc) ->
    let s' = pushJournal tid s
    in ( updateThread s' tid f'
       , RespOk (JObj [("atEnd", jbool False), ("demand", jstr desc)]) )

-- | Commit one line-step result: journal and update only on a real
-- move. See Note [Slice 22 no-op steps and scope reference range].
stepOutcome :: Session -> ThreadId -> (ModelFiber, Bool) -> (Session, DapResponse)
stepOutcome s tid (f', stepped)
  | stepped = ( updateThread (pushJournal tid s) tid f'
              , RespOk (JObj [("stepped", jbool True)]) )
  | otherwise = (s, RespOk (JObj [("stepped", jbool False)]))

-- | Most journal entries retained: older snapshots drop off, so a
-- long stepping session cannot grow the journal without bound.
-- The retained depth is the @knownDepth@ pin space of
-- 'ReqRestartFrame'. See Note [Bounded DAP journal and headers].
maxJournalDepth :: Int
maxJournalDepth = 1024

-- | Snapshot only the stepping thread's frames and push, capped
-- at 'maxJournalDepth': @ReqStepBack@ then unwinds exactly the
-- thread that stepped, never rewinding a sibling thread that
-- progressed independently since. See
-- Note [Bounded DAP journal and headers].
pushJournal :: ThreadId -> Session -> Session
pushJournal tid s =
  Session
    (sessBreakpoints s)
    (sessThreads s)
    (sessHeap s)
    (take maxJournalDepth (snapshotThread tid s : sessJournal s))
    (sessEffects s)
    (sessGotRegistry s)
    (sessGotTrapped s)
    (sessPaused s)
    (sessConds s)
    (sessGeneration s)
    (sessExcFilters s)
    (sessWatchpoints s)
    (sessLogpoints s)

-- | Advance one cursor line (total construction; the call annotation only
-- describes the line it was captured at).
advanceCursor :: DapFrame -> DapFrame
advanceCursor fr =
  DapFrame
    (frameName fr)
    (frameKind fr)
    (frameProvenance fr)
    (frameLine fr + 1)
    (frameEndLine fr)
    Nothing

-- | 1-based frame lookup (total: 'Nothing' outside the slice).
frameAt :: [DapFrame] -> Int -> Maybe DapFrame
frameAt frs i
  | i < 1 = Nothing
  | otherwise = go frs i
  where
    go [] _ = Nothing
    go (fr : rest) n
      | n == 1 = Just fr
      | otherwise = go rest (n - 1)

-- | Return to the caller below a popped frame: advance its cursor past
-- the call, cascading through any caller whose call sits on its last
-- line (advancing it would leave @line > endLine@). See Note [DAP
-- stepping semantics].
returnToCaller :: [DapFrame] -> [DapFrame]
returnToCaller [] = []
returnToCaller (caller : below)
  | frameLine caller >= frameEndLine caller = returnToCaller below
  | otherwise = advanceCursor caller : below

-- | 'ReqNext': advance the innermost cursor, never pushing; a completed
-- frame pops and its caller advances past the call. See Note [DAP stepping
-- semantics].
stepNext :: ModelFiber -> (ModelFiber, Bool)
stepNext f = case fiberFrames f of
  [] -> (f, False)
  (fr : rest)
    | frameLine fr < frameEndLine fr ->
        (setFiberFrames f (advanceCursor fr : rest), True)
    | otherwise -> (setFiberFrames f (returnToCaller rest), True)

-- | 'ReqStepIn': descend into the current call when there is one (depth
-- + 1), else behave like 'ReqNext'. See Note [DAP stepping semantics].
stepIn :: ModelFiber -> (ModelFiber, Bool)
stepIn f = case fiberFrames f of
  [] -> (f, False)
  (fr : rest) -> case frameCallTarget fr of
    Just callee ->
      let target =
            DapFrame callee ActiveFrame ("call from " ++ frameName fr) 1 1 Nothing
      in (setFiberFrames f (target : fr : rest), True)
    Nothing -> stepNext f

-- | 'ReqStepOut': return from the innermost function (depth - 1),
-- advancing the caller past the call. See Note [DAP stepping semantics].
stepOut :: ModelFiber -> (ModelFiber, Bool)
stepOut f = case fiberFrames f of
  [] -> (f, False)
  (_ : rest) -> (setFiberFrames f (returnToCaller rest), True)

-- | 'stepDemand': jump to the next 'ThunkUpdateFrame' force along the
-- fiber's lazy demand chain, skipping intermediate strict plumbing.
-- Returns the demanded thunk description, or 'Nothing' at chain end.
stepDemandFrames :: ModelFiber -> Maybe (ModelFiber, String)
stepDemandFrames f = case dropWhile ((/= ThunkUpdateFrame) . frameKind) (fiberFrames f) of
  [] -> Nothing
  (fr : rest) ->
    Just (setFiberFrames f rest, "demand: " ++ frameName fr ++ " <- " ++ frameProvenance fr)

data WatchMatch
  = WatchBlackholed ThreadId
  | WatchEffect String
  | WatchThunk String
  | WatchValue String
  | WatchUnknown
  deriving (Eq, Show)

matchWatch :: Session -> String -> WatchMatch
matchWatch s expr
  | Just prim <- find (`isInfixOfW` expr) ["writeMutVar#", "takeMVar#", "putMVar#", "ffiCall"] =
      WatchEffect prim
  | otherwise = case find (\(_, o) -> watchName o == expr) (sessHeap s) of
      Just (_, HThunk _ _ _ (Just k)) -> WatchBlackholed k
      Just (vid, HThunk {}) -> WatchThunk (peekHeap s vid)
      Just (vid, _) -> WatchValue (peekHeap s vid)
      Nothing -> WatchUnknown
  where
    watchName (HThunk name _ _ _) = name
    watchName (HCon name _) = name
    watchName (HPrim n) = show n
    isInfixOfW needle hay = any (needle `isPrefixOfW`) (tailsW hay)
    isPrefixOfW [] _ = True
    isPrefixOfW _ [] = False
    isPrefixOfW (x : xs) (y : ys) = x == y && isPrefixOfW xs ys
    tailsW [] = [[]]
    tailsW xs@(_ : rest) = xs : tailsW rest

-- | Resolve a variables reference (See Note [DAP variable references]):
-- frame scopes, fiber registers, then heap objects. Scope-shaped
-- references resolve only for a fiber stopped at a safe point;
-- 'Left' carries the complete fail-closed refusal (unstopped thread
-- or unknown reference). See Note [Concurrent thread enumeration and
-- stopped inspection].
resolveVariables :: Session -> Int -> Either String [Json]
resolveVariables s ref =
  let tid = ref `div` 1000
      lo = ref `mod` 1000
  in case lookupThread s tid of
    Just f ->
      let frs = fiberFrames f
      in case frameAt frs lo of
        Just fr -> stoppedScope tid f (localsVars fr)
        Nothing
          | lo >= 501 && lo <= 500 + length frs ->
              stoppedScope tid f (regsVars f)
          | otherwise -> heapOrUnknown
    Nothing -> heapOrUnknown
  where
    heapOrUnknown = case resolveHeap s ref of
      Just vars -> Right vars
      Nothing -> Left ("unknown variablesReference " ++ show ref)
    stoppedScope tid f vars = case stoppedRefusalIn s tid f of
      Just msg -> Left msg
      Nothing -> Right vars

localsVars :: DapFrame -> [Json]
localsVars fr =
  [ var "name" (frameName fr) 0
  , var "kind" (show (frameKind fr)) 0
  , var "provenance" (frameProvenance fr) 0
  , var "line" (show (frameLine fr)) 0
  , var "callTarget" (case frameCallTarget fr of
      Just t -> t
      Nothing -> "<none>") 0
  ]
  where
    var n v r = JObj [("name", jstr n), ("value", jstr v), ("variablesReference", jnum r)]

regsVars :: ModelFiber -> [Json]
regsVars f =
  [ JObj [("name", jstr n), ("value", jstr v), ("variablesReference", jnum 0)]
  | (n, v) <- fiberRegs f
  ]

resolveHeap :: Session -> Int -> Maybe [Json]
resolveHeap s vid = case lookup vid (sessHeap s) of
  Nothing -> Nothing
  Just (HThunk name w r Nothing) -> Just
    [ heapVar "name" name 0
    , heapVar "envWords" (show w) 0
    , heapVar "envRefs" (show r) 0
    ]
  Just (HThunk _ _ _ (Just k)) -> Just [heapVar "blackholedBy" (show k) 0]
  Just (HCon name fs) -> Just (heapVar "con" name 0 : zipWith fieldVar [0 :: Int ..] fs)
  Just (HPrim n) -> Just [heapVar "value" (show n) 0]
  where
    heapVar n v r =
      JObj [("name", jstr n), ("value", jstr v), ("variablesReference", jnum r)]
    fieldVar i fid = case lookup fid (sessHeap s) of
      Just _found -> heapVar ("field" ++ show i) (peekHeap s fid) fid
      Nothing -> heapVar ("field" ++ show i) (show fid) 0

-- ------------------------------------------- Slice 16 shadow evaluation

-- Note [Slice 16 shadow-eval structured inspection and hot-swap generation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'ReqStackTrace', 'ReqScopes', 'ReqVariables' and 'ReqEvaluate' keep
-- their exact Slice 4-6 response shapes (pinned by 'GhcdDapCheck'): the
-- structured value inspection lives in the new 'ReqShadowInspect'
-- request, which unifies the evaluated-vs-thunk distinction across the
-- DAP and MCP surfaces with one shared state vocabulary
-- (@value@/@thunk@/@blackholed@/@cyclic@/@fuel-exhausted@).
--
-- A 'ShadowEvalContext' is a pure snapshot of the heap plus a fuel
-- budget: inspection never forces a thunk, never writes the committed
-- heap, and the dispatch returns the session unchanged (the self-check
-- pins @fst (dispatch s req) == s@ for every shadow request). The fuel
-- ('shadowFuelMax', 64) bounds constructor-expansion depth; a negative
-- or over-cap fuel refuses fail-closed (@bad fuel N@), an unknown
-- reference refuses (@unknown variablesReference N@), and fuel 0 over
-- a constructor answers the @fuel-exhausted@ view instead of
-- suspending. Constructor fields that revisit an ancestor render
-- @\<cyclic N\>@ and classify the whole view @cyclic@ (the live heap's
-- id 15 is the deterministic self-cycle fixture). Thunks (including
-- blackholed ones) and primitives cost no fuel: peeking never forces.
--
-- Hot-swap generation ('sessGeneration') counts the @.mstg@/@.ast@
-- reloads observed by the session. 'ReqHotSwap' installs a generation
-- atomically (one total construction, no torn state) and re-verifies
-- every retained breakpoint line, so a reloaded target refreshes
-- source breakpoints cleanly. 'ReqSyncBreakpoints' rebinds only when
-- the client's generation matches the session's; anything else
-- refuses @stale generation K (current G)@ with the session
-- untouched. Every shadow and hot-swap answer carries its
-- @generation@, so a client detects staleness deterministically. The
-- MCP half ('GhcdMcpTools.mcpShadowInspect',
-- 'GhcdMcpTools.mcpHotSwapStatus', @ghcd.shadow_inspect@,
-- @ghcd.hotswap_status@) shares the state vocabulary; the MCP
-- generation is the epoch id, which a DAP client installs via
-- @hotSwap@ after a reload.
--
-- See Note [DAP variable references] for the reference scheme the
-- shadow children reuse, and See Note [DAP live session] for the
-- parked session the inspection observes.

-- | Fuel budget for one shadow inspection: the maximum constructor
-- expansion depth. See Note [Slice 16 shadow-eval structured
-- inspection and hot-swap generation].
shadowFuelMax :: Int
shadowFuelMax = 64

-- | A pure snapshot of the heap under inspection plus its fuel budget.
-- Inspection reads this snapshot only: the committed RTS heap is
-- never forced and never mutated. See Note [Slice 16 shadow-eval
-- structured inspection and hot-swap generation].
data ShadowEvalContext = ShadowEvalContext
  { secHeap :: ![(Int, HeapObj)]
  , secMaxFuel :: !Int
  } deriving (Eq, Show)

-- | Snapshot the session heap for shadow inspection (total: the
-- committed heap is shared by pointer, never copied by value on
-- this path, and never written). See Note [Slice 16 shadow-eval
-- structured inspection and hot-swap generation].
shadowContextOf :: Session -> ShadowEvalContext
shadowContextOf s = ShadowEvalContext (sessHeap s) shadowFuelMax

-- | One structured shadow view: an evaluated constructor or primitive
-- with navigable children, an unevaluated thunk, a thunk blackholed
-- by its owner fiber, a cyclic reference, or a fuel-exhausted
-- expansion. 'forced' is always 'False' on the wire. See Note
-- [Slice 16 shadow-eval structured inspection and hot-swap
-- generation].
data ShadowView
  = ShValue !String ![(String, String, Int)]
  | ShThunk !String
  | ShBlackhole !ThreadId
  | ShCyclic !Int
  | ShFuelExhausted !Int
  deriving (Eq, Show)

-- | Inspect one heap reference under a fuel budget without forcing or
-- mutating anything. Total and fail-closed: out-of-range fuel and
-- unknown references refuse with stable messages. See Note [Slice 16
-- shadow-eval structured inspection and hot-swap generation].
shadowInspect :: ShadowEvalContext -> Int -> Int -> Either String ShadowView
shadowInspect ctx ref fuel
  | fuel < 0 || fuel > secMaxFuel ctx = Left ("bad fuel " ++ show fuel)
  | otherwise = case lookup ref (secHeap ctx) of
      Nothing -> Left ("unknown variablesReference " ++ show ref)
      Just (HThunk name w r Nothing) ->
        Right (ShThunk ("<thunk: " ++ name ++ " +env(" ++ show w ++ "W," ++ show r ++ "R)>"))
      Just (HThunk _name _w _r (Just k)) -> Right (ShBlackhole k)
      Just (HPrim n) -> Right (ShValue (show n) [])
      Just (HCon _name _fs)
        | fuel <= 0 -> Right (ShFuelExhausted ref)
        | otherwise -> case renderDeep ctx [] fuel ref of
            (_rendered, True) -> Right (ShCyclic ref)
            (rendered, False) -> Right (ShValue rendered (childViews ctx ref))
  where
    childViews :: ShadowEvalContext -> Int -> [(String, String, Int)]
    childViews c vid = case lookup vid (secHeap c) of
      Just (HCon _name fs) -> zipWith (childView c) fs [0 :: Int ..]
      Just (HThunk _name _w _r _bh) -> []
      Just (HPrim _n) -> []
      Nothing -> []
    childView :: ShadowEvalContext -> Int -> Int -> (String, String, Int)
    childView c fid i = case lookup fid (secHeap c) of
      Just _found -> ("field" ++ show i, peekHeapList (secHeap c) fid, fid)
      Nothing -> ("field" ++ show i, show fid, 0)

-- | Deep constructor render under a depth budget with cycle
-- detection: the second component reports whether any field
-- revisited an ancestor. Thunks, blackholes and primitives render
-- symbolically at any depth (peeking never forces). See Note [Slice
-- 16 shadow-eval structured inspection and hot-swap generation].
renderDeep :: ShadowEvalContext -> [Int] -> Int -> Int -> (String, Bool)
renderDeep ctx visited depth vid = case lookup vid (secHeap ctx) of
  Nothing -> (show vid, False)
  Just (HThunk name w r Nothing) ->
    ("<thunk: " ++ name ++ " +env(" ++ show w ++ "W," ++ show r ++ "R)>", False)
  Just (HThunk _name _w _r (Just k)) ->
    ("<blackholed by paused Fiber #" ++ show k ++ ">", False)
  Just (HPrim n) -> (show n, False)
  Just (HCon name fs)
    | vid `elem` visited -> ("<cyclic " ++ show vid ++ ">", True)
    | depth <= 0 -> ("<fuel-exhausted " ++ show vid ++ ">", False)
    | otherwise ->
        let (parts, sawCycle) = renderFields ctx (vid : visited) (depth - 1) fs
        in (name ++ "(" ++ intercalate "," parts ++ ")", sawCycle)

-- | Render one constructor field list at a shared depth budget. See
-- Note [Slice 16 shadow-eval structured inspection and hot-swap
-- generation].
renderFields :: ShadowEvalContext -> [Int] -> Int -> [Int] -> ([String], Bool)
renderFields _ctx _visited _depth [] = ([], False)
renderFields ctx visited depth (f : fs) =
  let (r1, c1) = renderDeep ctx visited depth f
      (rs, c2) = renderFields ctx visited depth fs
  in (r1 : rs, c1 || c2)

-- | Wire rendering of one shadow view: the reference, the session
-- generation, the shared state vocabulary, the symbolic render, the
-- navigable children, and @forced: False@. See Note [Slice 16
-- shadow-eval structured inspection and hot-swap generation].
shadowViewJson :: Int -> Int -> ShadowView -> Json
shadowViewJson gen ref view = JObj
  [ ("variablesReference", jnum ref)
  , ("generation", jnum gen)
  , ("state", jstr (viewState view))
  , ("result", jstr (viewRendered view))
  , ("children", JArr (map childJson (viewChildren view)))
  , ("forced", jbool False)
  ]
  where
    viewState v = case v of
      ShValue _rendered _children -> "value"
      ShThunk _rendered -> "thunk"
      ShBlackhole _owner -> "blackholed"
      ShCyclic _at -> "cyclic"
      ShFuelExhausted _at -> "fuel-exhausted"
    viewRendered v = case v of
      ShValue rendered _children -> rendered
      ShThunk rendered -> rendered
      ShBlackhole owner -> "<blackholed by paused Fiber #" ++ show owner ++ ">"
      ShCyclic at -> "<cyclic " ++ show at ++ ">"
      ShFuelExhausted at -> "<fuel-exhausted " ++ show at ++ ">"
    viewChildren v = case v of
      ShValue _rendered children -> children
      ShThunk _rendered -> []
      ShBlackhole _owner -> []
      ShCyclic _at -> []
      ShFuelExhausted _at -> []
    childJson (name, rendered, childRef) = JObj
      [ ("name", jstr name)
      , ("value", jstr rendered)
      , ("variablesReference", jnum childRef)
      ]

-- | Install a hot-swap generation atomically (one total
-- construction). See Note [Slice 16 shadow-eval structured
-- inspection and hot-swap generation].
setGeneration :: Session -> Int -> Session
setGeneration s g =
  Session
    (sessBreakpoints s)
    (sessThreads s)
    (sessHeap s)
    (sessJournal s)
    (sessEffects s)
    (sessGotRegistry s)
    (sessGotTrapped s)
    (sessPaused s)
    (sessConds s)
    g
    (sessExcFilters s)
    (sessWatchpoints s)
    (sessLogpoints s)

-- | Install a breakpoint list with its condition-table pruning (the
-- shared core of 'ReqSetBreakpoints' and 'ReqSyncBreakpoints').
-- See Note [DAP pause and conditional breakpoints].
applyBreakpoints :: Session -> String -> [Int] -> Session
applyBreakpoints s file ls =
  let bps = (file, ls) : filter ((/= file) . fst) (sessBreakpoints s)
      live = [(f, l) | (f, lns) <- bps, l <- lns]
      conds' = Map.filterWithKey (\(f, l) _cond -> (f, l) `elem` live) (sessConds s)
  in Session bps (sessThreads s) (sessHeap s) (sessJournal s)
       (sessEffects s) (sessGotRegistry s) (sessGotTrapped s)
       (sessPaused s) conds' (sessGeneration s)
       (sessExcFilters s) (sessWatchpoints s) (sessLogpoints s)

-- | Verified-line payload shared by the breakpoint setters, each
-- entry carrying its file's @source@ object. See Note [DAP pause and
-- conditional breakpoints] and Note [DAP source-location mapping].
breakpointsJson :: String -> [Int] -> Json
breakpointsJson file ls = JObj
  [ ("breakpoints"
    , JArr [ JObj [ ("verified", jbool True)
                  , ("line", jnum l)
                  , ("source", sourceJson file) ] | l <- ls ]) ]

-- Note [DAP epoch-pinned attach and breakpoints]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 (strict cache and daemon epoch invalidation) requires
-- every debug operation to fail closed on a stale epoch: the
-- compiler, RTS and codegen fingerprint is the session generation
-- ('sessGeneration', installed by 'ReqHotSwap'), and any caller whose
-- generation disagrees must refuse with
-- @stale generation K (current G)@ instead of reusing an incompatible
-- artifact ('ReqSyncBreakpoints' and 'ReqHotSwapDiff' already do).
-- The attach path ('launch' via 'parkLiveThread') and plain
-- 'ReqSetBreakpoints' carried no such pin, so a stale pre-reload
-- client could park the live fiber or rebind breakpoints at the wrong
-- epoch. 'attachAtGeneration' parks the live fiber only at a matching
-- generation and 'setBreakpointsAtGeneration' installs a breakpoint
-- list only at a match; both refuse @bad generation N@ for negatives
-- and @stale generation K (current G)@ for mismatches with the
-- session byte-identical, reusing the Slice 16 refusal vocabulary.
-- 'validateSeq' validates one DAP wire sequence number (negatives
-- refuse @bad seq N@); 'validateThreadId' and 'validateFrameId' pin
-- the 1-based id contract with the exact @unknown thread N@ /
-- @unknown frame N@ messages 'dispatch' already emits, so wiring them
-- into the wire layer cannot change any pinned refusal string.
-- See Note [Slice 16 shadow-eval structured inspection and hot-swap
-- generation] for the generation contract underneath.
--
-- See Note [DAP epoch-pinned attach and breakpoints] at
-- 'validateSeq', 'validateThreadId', 'validateFrameId',
-- 'attachAtGeneration' and 'setBreakpointsAtGeneration'.

-- | Validate one DAP wire sequence number: negatives and values above
-- 'maxSeq' refuse fail-closed (an unknown seq names no DAP peer).
-- See Note [DAP epoch-pinned attach and breakpoints] and
-- Note [DAP wire limits].
validateSeq :: Int -> Either String Int
validateSeq s
  | s < 0 = Left ("bad seq " ++ show s)
  | s > maxSeq = Left ("bad seq " ++ show s)
  | otherwise = Right s

-- | Largest accepted DAP wire sequence number (signed 32-bit max, the
-- width DAP clients emit). Larger seq values are unknown to every peer
-- and refuse fail-closed. See Note [DAP wire limits].
maxSeq :: Int
maxSeq = 2147483647

-- | Validate @next@ against the last accepted @prev@: both must be
-- valid seq numbers and @next@ must strictly advance, so a replayed
-- or out-of-order (unknown) seq refuses @stale seq N (after P)@
-- fail-closed instead of being applied twice.
-- See Note [DAP wire limits].
checkSeqOrder :: Int -> Int -> Either String Int
checkSeqOrder prev next = case (validateSeq prev, validateSeq next) of
  (Left e, _any) -> Left e
  (_any, Left e) -> Left e
  (Right p, Right n)
    | n <= p -> Left ("stale seq " ++ show n ++ " (after " ++ show p ++ ")")
    | otherwise -> Right n

-- | Validate one DAP thread id (1-based; anything else names no
-- thread). See Note [DAP epoch-pinned attach and breakpoints].
validateThreadId :: ThreadId -> Either String ThreadId
validateThreadId t
  | t < 1 = Left ("unknown thread " ++ show t)
  | otherwise = Right t

-- | Validate one DAP frame id (1-based; anything else names no
-- frame). See Note [DAP epoch-pinned attach and breakpoints].
validateFrameId :: Int -> Either String Int
validateFrameId f
  | f < 1 = Left ("unknown frame " ++ show f)
  | otherwise = Right f

-- | Attach (launch/park the live fiber) only at the caller's pinned
-- generation: a mismatch refuses with the session untouched.
-- See Note [DAP epoch-pinned attach and breakpoints].
attachAtGeneration :: Session -> Int -> (Session, DapResponse)
attachAtGeneration s known
  | known < 0 = (s, RespError ("bad generation " ++ show known))
  | known /= sessGeneration s =
      (s, RespError ("stale generation " ++ show known
                     ++ " (current " ++ show (sessGeneration s) ++ ")"))
  | otherwise =
      ( parkLiveThread s
      , RespOk (JObj [ ("attached", jbool True)
                     , ("threadId", jnum 1)
                     , ("generation", jnum known) ]) )

-- | Install one breakpoint list only at the caller's pinned
-- generation. The epoch gate runs first (INV-COMP-008), then the
-- source and line checks; every refusal leaves the session
-- byte-identical. See Note [DAP epoch-pinned attach and breakpoints].
setBreakpointsAtGeneration :: Session -> String -> [Int] -> Int
                           -> (Session, DapResponse)
setBreakpointsAtGeneration s file ls known
  | known < 0 = (s, RespError ("bad generation " ++ show known))
  | known /= sessGeneration s =
      (s, RespError ("stale generation " ++ show known
                     ++ " (current " ++ show (sessGeneration s) ++ ")"))
  | Just msg <- sourceRefusal file = (s, RespError msg)
  | otherwise = case checkBpCount ls of
      Left msg -> (s, RespError msg)
      Right ok -> case badBpLine ok of
        Just bad -> (s, RespError ("bad breakpoint line " ++ show bad))
        Nothing ->
          ( applyBreakpoints s file ok
          , RespOk (JObj [ ("generation", jnum known)
                         , ("breakpoints", JArr
                             [ JObj [ ("verified", jbool True)
                                    , ("line", jnum l) ] | l <- ok ]) ]) )

-- ------------------------------------------------- paused TSO inspection

-- | TSO snapshot of one fiber (total: 'Nothing' for an unknown thread).
-- See Note [Paused TSO inspection].
tsoStateJson :: Session -> ThreadId -> Maybe Json
tsoStateJson s tid = case lookupThread s tid of
  Nothing -> Nothing
  Just f -> Just (JObj
    [ ("thread", jnum tid)
    , ("label", jstr (fiberLabel f))
    , ("mask", jstr (show (fiberMask f)))
    , ("blockedOn", case fiberBlockedOn f of
        Just b -> jstr b
        Nothing -> JNull)
    , ("waitReason", case waitReasonOf s tid f of
        Just wr -> waitReasonJson wr
        Nothing -> JNull)
    , ("depth", jnum (length (fiberFrames f)))
    , ("demandDepth", jnum (length (fiberDemandChain f)))
    , ("registers", JArr
        [ JObj [("name", jstr n), ("value", jstr v)]
        | (n, v) <- fiberRegs f ])
    ])

-- | Cost-centre/eval trace of one fiber (total: 'Nothing' for an unknown
-- thread). See Note [Paused TSO inspection].
costTraceJson :: Session -> ThreadId -> Maybe Json
costTraceJson s tid = case lookupThread s tid of
  Nothing -> Nothing
  Just f -> Just (JObj
    [ ("thread", jnum tid)
    , ("costCentres", JArr (map (jstr . frameProvenance) (fiberFrames f)))
    , ("current", case fiberFrames f of
        (fr : _) -> jstr (frameProvenance fr)
        [] -> JNull)
    , ("evalTrace", JObj
        [ ("demandChain", JArr (map jnum (fiberDemandChain f)))
        , ("journalDepth", jnum (length (sessJournal s)))
        , ("effectsLogged", jnum (length (sessEffects s))) ])
    ])

-- | Full paused-thread inspection: TSO state, per-frame bindings, the
-- peek-without-forcing renders of the demand-chain closures, and the
-- cost-centre/eval trace. Total: 'Nothing' for an unknown thread.
-- See Note [Paused TSO inspection].
inspectPausedJson :: Session -> ThreadId -> Maybe Json
inspectPausedJson s tid = case lookupThread s tid of
  Nothing -> Nothing
  Just f -> case (tsoStateJson s tid, costTraceJson s tid) of
    (Just tso, Just cost) -> Just (JObj
      [ ("thread", jnum tid)
      , ("tso", tso)
      , ("frames", JArr (zipWith frameToJson [1 ..] (fiberFrames f)))
      , ("bindings", JArr (concatMap frameBindings (zip [1 ..] (fiberFrames f))))
      , ("closures", JArr (map closureJson (fiberDemandChain f)))
      , ("costTrace", cost)
      ])
    _missing -> Nothing
  where
    frameBindings (i, fr) =
      [ JObj [ ("frame", jnum i)
             , ("name", jstr n)
             , ("value", jstr v)
             , ("variablesReference", JNum r) ]
      | JObj fields <- localsVars fr
      , Just (JStr n) <- [lookup "name" fields]
      , Just (JStr v) <- [lookup "value" fields]
      , Just (JNum r) <- [lookup "variablesReference" fields]
      ]
    closureJson vid = JObj
      [ ("id", jnum vid)
      , ("rendered", jstr (peekHeap s vid))
      ]

-- | Nonnegative DAP info id to dense 'InfoId' (total: negatives refuse).
toInfoId :: Int -> Maybe InfoId
toInfoId n =
  let w = fromIntegral n :: InfoId
  in if n >= 0 && fromIntegral w == n then Just w else Nothing

-- Note [DAP wire limits]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Every DAP input is bounded before it is acted on, so a hostile or
-- stale client can neither exhaust the host nor smuggle an
-- out-of-contract transition past the gate (Goal 0037 @ghcd --dap@):
--
-- * JSON documents refuse oversize input (@> maxJsonBytes@ bytes) and
--   over-nested input (deeper than 'maxJsonDepth') fail-closed inside
--   'GhcdDapJson.parseJson'; frames refuse a declared
--   @Content-Length@ above 'maxDapFrameBytes' inside 'decodeFrame'
--   before buffering the body. The two byte caps agree (1 MiB), so a
--   frame that passes the header cap always fits the document cap.
-- * Breakpoint lists refuse an empty source (@missing source@), a
--   non-positive or out-of-range line (@bad breakpoint line N@,
--   valid range @1..maxBpLine@) and an over-long list (@too many
--   breakpoints N (max M)@) with the session byte-identical, through
--   'ReqSetBreakpoints', 'setBreakpointsAtGeneration' and
--   'ReqSyncBreakpoints' alike; conditional breakpoints validate the
--   same line range plus the 'ReqSetCondBp' condition gates.
-- * Step\/pause transitions consult both pause sets: 'DapRuntimeGate'
--   steps refuse when the thread is paused on either the scheduler
--   side ('GPause') or the wire side ('ReqPause'), and every refusal
--   journals nothing (See Note [Gate pause protocol] there).
-- * Generation pins run before any other check: negative generations
--   refuse @bad generation N@ and mismatches refuse
--   @stale generation K (current G)@ with the session untouched.
-- * Wire seq numbers refuse fail-closed: 'validateSeq' refuses
--   negatives and values above 'maxSeq' (@bad seq N@), and
--   'checkSeqOrder' refuses a replayed or out-of-order seq
--   (@stale seq N (after P)@), so an unknown seq is never applied.
-- * Framing refuses fail-closed: a duplicate 'Content-Length' header
--   (@duplicate Content-Length@) or a malformed one (sign, trailing
--   garbage, digit overflow: @bad Content-Length@) never decodes a
--   body, and a truncated header or body (@missing header
--   terminator@ \/ @short body@) decodes nothing.
--
-- See Note [DAP wire limits] at 'maxDapFrameBytes', 'maxBpLine',
-- 'maxBpCount', 'decodeFrame', 'badBpLine' and 'dispatch'.

-- Note [Bounded DAP journal and headers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Two unbounded-growth surfaces refuse fail-closed. The step
-- journal ('pushJournal') snapshots only the stepping thread and
-- retains at most 'maxJournalDepth' entries (oldest drop off), so
-- @ReqStepBack@ unwinds one thread's own history and a long
-- stepping session cannot grow the journal without bound.
-- 'decodeFrame' searches the header terminator only within the
-- first 'maxDapHeaderBytes' bytes: a header block beyond the cap
-- refuses @header too large@ instead of scanning an arbitrarily
-- large buffer for a terminator that may never come, while the
-- body itself is still sliced from the full input by the
-- declared length.
--
-- See Note [Bounded DAP journal and headers] at 'maxJournalDepth',
-- 'pushJournal', 'maxDapHeaderBytes' and 'decodeFrame'.

-- | Largest accepted DAP frame body in bytes (1 MiB, matching
-- 'GhcdDapJson.maxJsonBytes'): larger declared @Content-Length@
-- values refuse fail-closed before the body is buffered.
-- See Note [DAP wire limits].
maxDapFrameBytes :: Int
maxDapFrameBytes = 1048576

-- | Largest accepted DAP header block in bytes (64 KiB): a
-- terminator beyond the cap refuses @header too large@. See
-- Note [Bounded DAP journal and headers].
maxDapHeaderBytes :: Int
maxDapHeaderBytes = 65536

-- | Largest accepted breakpoint line. Lines outside @1..maxBpLine@
-- name no span and refuse fail-closed. See Note [DAP wire limits].
maxBpLine :: Int
maxBpLine = 1000000

-- | Most breakpoints accepted per file in one request. Longer lists
-- refuse fail-closed with the session untouched.
-- See Note [DAP wire limits].
maxBpCount :: Int
maxBpCount = 1024

-- | First invalid breakpoint line ('Nothing' when every line is a
-- valid 1-based source line within 'maxBpLine'). Out-of-range lines
-- name no span and refuse fail-closed.
-- See Note [Cross-module DAP binding] and Note [DAP wire limits].
badBpLine :: [Int] -> Maybe Int
badBpLine [] = Nothing
badBpLine (l : rest)
  | l < 1 || l > maxBpLine = Just l
  | otherwise = badBpLine rest

-- | Fail-closed per-file breakpoint count gate: 'Left' names the
-- refusal, 'Right' carries the list through. See Note [DAP wire
-- limits].
checkBpCount :: [Int] -> Either String [Int]
checkBpCount ls
  | length ls > maxBpCount =
      Left ("too many breakpoints " ++ show (length ls)
            ++ " (max " ++ show maxBpCount ++ ")")
  | otherwise = Right ls

-- Note [DAP pause and conditional breakpoints]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'ReqPause' records a thread in the pause set (idempotent) and
-- 'ReqContinue' clears it; the four stepping requests refuse a
-- paused thread with a stable @"paused thread N"@ error and push no
-- journal entry, exactly the 'DapRuntimeGate' pause protocol
-- (See Note [Gate pause protocol] there): a step and a pause racing
-- on the same thread resolve to step-applied or clean refusal, never
-- to a torn state. 'ReqStepBack' stays available while paused (as in
-- the gate, only the stepping constructors consult the pause set).
-- 'ReqSetCondBp' records a validated @(condition, hitCount)@ gate
-- per @(file, line)@: an empty source, an out-of-range line
-- (@1..maxBpLine@, See Note [DAP wire limits]), an
-- empty condition with no hit count, an over-long condition
-- (@> 1024@ chars) and a non-positive hit count all refuse
-- fail-closed with the session untouched. 'ReqClearCondBp' drops
-- the entry (idempotent). 'ReqCheckCond' evaluates the recorded
-- gate exactly like 'DapRuntimeGate.pauseWhenValue': a plain-value
-- watch pauses the thread (@paused:true@), thunks, effect fences
-- and unresolvable watches never pause; a location with no recorded
-- gate reports @paused:false@. A hit-count-only gate pauses
-- conservatively: the model session tracks no execution counts, so
-- failing safe means stopping, never sailing past. Replacing a
-- file's breakpoints drops its stale gates (a cleared line keeps no
-- gate). Every refusal names a stable message and leaves the session
-- byte-identical; malformed thread and frame ids refuse instead of
-- hanging. Unknown threads refuse @"unknown thread N"@, and ids below
-- 1 refuse before any pause-set or snapshot check, so a poisoned id
-- can never alias a live thread. The gate's scheduler-side 'GPause'
-- validates identically (See Note [Gate pause protocol] in
-- DapRuntimeGate). See Note [DAP source-location mapping] for the
-- structured @source@/@column@ frame and breakpoint mapping.
--
-- See Note [DAP pause and conditional breakpoints] at 'BpCond',
-- 'dispatch', 'setPaused', 'setConds', 'pauseThread' and
-- 'maxCondLen'.

-- | Longest accepted breakpoint condition: longer expressions refuse
-- fail-closed instead of entering the gate table.
-- See Note [DAP pause and conditional breakpoints].
maxCondLen :: Int
maxCondLen = 1024

-- Note [W295 unified DAP/MCP bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Wire budgets measure UTF-8 bytes, never 'Char's: the MCP surface
-- moved to 'GhcdMcpEpoch.utf8ByteLength' in W292-g07 because a
-- multibyte string undercounts its wire size by up to 4x, and the
-- DAP condition gates ('ReqEvaluate', 'ReqSetCondBp', and the
-- 'DapRuntimeGate' mirrors) now measure the same way via
-- 'dapUtf8ByteLength' (ASCII counts are unchanged, so every pinned
-- refusal string below stays byte-identical). Breakpoint source
-- paths likewise bound at 'maxSourceBytes' UTF-8 bytes through the
-- one 'sourceRefusal' gate shared by the three breakpoint installers
-- and the conditional-breakpoint pair, so an over-long path refuses
-- fail-closed instead of entering the session table unbounded.
--
-- See Note [W295 unified DAP/MCP bounds] at 'dapUtf8ByteLength',
-- 'maxSourceBytes', 'sourceRefusal' and 'parseNat'.

-- | UTF-8 byte length of a wire string (total, strict fold). Mirrors
-- 'GhcdMcpEpoch.utf8ByteLength' field-for-field.
-- See Note [W295 unified DAP/MCP bounds].
dapUtf8ByteLength :: String -> Int
dapUtf8ByteLength = Foldable.foldl' (\acc c -> acc + charBytes c) 0
  where
    charBytes c
      | ord c < 128 = 1
      | ord c < 2048 = 2
      | ord c < 65536 = 3
      | otherwise = 4

-- | Longest accepted breakpoint source path, in UTF-8 bytes: longer
-- paths name no workspace file and refuse fail-closed.
-- See Note [W295 unified DAP/MCP bounds].
maxSourceBytes :: Int
maxSourceBytes = 4096

-- | The one source-path gate: empty refuses @missing source@ and a
-- path over 'maxSourceBytes' UTF-8 bytes refuses
-- @source path too long (max N)@. See Note [W295 unified DAP/MCP
-- bounds].
sourceRefusal :: String -> Maybe String
sourceRefusal file
  | null file = Just "missing source"
  | dapUtf8ByteLength file > maxSourceBytes =
      Just ("source path too long (max " ++ show maxSourceBytes ++ ")")
  | otherwise = Nothing

-- | Replace the pause set (total construction).
-- See Note [DAP pause and conditional breakpoints].
setPaused :: Session -> [ThreadId] -> Session
setPaused s p =
  Session
    (sessBreakpoints s)
    (sessThreads s)
    (sessHeap s)
    (sessJournal s)
    (sessEffects s)
    (sessGotRegistry s)
    (sessGotTrapped s)
    p
    (sessConds s)
    (sessGeneration s)
    (sessExcFilters s)
    (sessWatchpoints s)
    (sessLogpoints s)

-- | Replace the breakpoint-condition table (total construction).
-- See Note [DAP pause and conditional breakpoints].
setConds :: Session -> Map.Map (String, Int) BpCond -> Session
setConds s c =
  Session
    (sessBreakpoints s)
    (sessThreads s)
    (sessHeap s)
    (sessJournal s)
    (sessEffects s)
    (sessGotRegistry s)
    (sessGotTrapped s)
    (sessPaused s)
    c
    (sessGeneration s)
    (sessExcFilters s)
    (sessWatchpoints s)
    (sessLogpoints s)

-- | Record one thread paused (idempotent).
-- See Note [DAP pause and conditional breakpoints].
pauseThread :: Session -> ThreadId -> Session
pauseThread s tid
  | tid `elem` sessPaused s = s
  | otherwise = setPaused s (tid : sessPaused s)

-- | Record one thread resumed (idempotent clear).
-- See Note [DAP pause and conditional breakpoints].
resumeThread :: Session -> ThreadId -> Session
resumeThread s tid = setPaused s (filter (/= tid) (sessPaused s))

-- Note [Slice 17 exception filters, watchpoints and logpoints]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'ReqSetExceptionBreakpoints' installs the DAP exception-break
-- filter set atomically: only 'validExceptionFilters' (@all@,
-- caught vs uncaught via @uncaught@) are accepted, and every
-- @exceptionOptions@ entry validates its filter and its path
-- (unknown filters refuse @unknown exception filter F@, empty paths
-- refuse @bad exception path P@) with the session untouched.
-- 'ReqDataBreakpointInfo' describes one heap reference (thunk,
-- blackholed thunk, constructor closure or primitive) as a
-- watchpoint candidate -- class plus supported access types -- without
-- forcing it; unknown references refuse @unknown
-- variablesReference N@. 'ReqSetDataBreakpoints' installs the
-- watchpoints atomically: unknown references and access types
-- outside 'validWatchAccess' refuse fail-closed.
-- 'ReqSetLogpoint' installs one conditional logpoint ('Logpoint'):
-- the message, condition and hit condition validate through
-- 'validateLogpoint' (empty or over-long messages and conditions,
-- and non-numeric or non-positive hit thresholds, refuse as
-- @malformed expression ...@), then store atomically.
-- 'evalLogpointAt' evaluates a stored logpoint's gate on a session
-- snapshot with bounded, peek-only semantics: an empty condition
-- emits, a plain-value watch emits, and thunks, blackholes, effect
-- fences and unresolvable watches suppress -- unevaluated thunks and
-- 'BlackHole's are never forced and no session is ever written. The
-- 'DapRuntimeGate' actions ('GSetExceptionBreakpoints',
-- 'GDataBreakpointInfo', 'GSetDataBreakpoints', 'GSetLogpoint')
-- delegate to 'dispatch', so engine and gate agree verbatim on
-- every refusal (@paused thread N@, unknown filter, malformed
-- expression, invalid frame/variable reference, stale generation).
--
-- See Note [Slice 17 exception filters, watchpoints and logpoints]
-- at 'validExceptionFilters', 'validWatchAccess', 'validateLogpoint',
-- 'evalLogpointAt', 'dispatch' and 'Logpoint'.

-- | Accepted DAP exception-break filters, shared with the MCP
-- twin via 'McpTypes.exceptionFilterNames' (zero duplicated logic).
-- See Note [Slice 17 exception filters, watchpoints and logpoints].
validExceptionFilters :: [String]
validExceptionFilters = McpTypes.exceptionFilterNames

-- | Accepted data-breakpoint access types, shared with the MCP twin
-- via 'McpTypes.watchAccessTypes' (zero duplicated logic).
-- See Note [Slice 17 exception filters, watchpoints and logpoints].
validWatchAccess :: [String]
validWatchAccess = McpTypes.watchAccessTypes

-- | Replace the exception-break filter set (total construction).
-- See Note [Slice 17 exception filters, watchpoints and logpoints].
setExcFilters :: Session -> [String] -> Session
setExcFilters s fs =
  Session
    (sessBreakpoints s)
    (sessThreads s)
    (sessHeap s)
    (sessJournal s)
    (sessEffects s)
    (sessGotRegistry s)
    (sessGotTrapped s)
    (sessPaused s)
    (sessConds s)
    (sessGeneration s)
    fs
    (sessWatchpoints s)
    (sessLogpoints s)

-- | Replace the data-breakpoint table (total construction).
-- See Note [Slice 17 exception filters, watchpoints and logpoints].
setWatchpoints :: Session -> [(Int, String)] -> Session
setWatchpoints s ws =
  Session
    (sessBreakpoints s)
    (sessThreads s)
    (sessHeap s)
    (sessJournal s)
    (sessEffects s)
    (sessGotRegistry s)
    (sessGotTrapped s)
    (sessPaused s)
    (sessConds s)
    (sessGeneration s)
    (sessExcFilters s)
    ws
    (sessLogpoints s)

-- | Replace the logpoint table (total construction).
-- See Note [Slice 17 exception filters, watchpoints and logpoints].
setLogpoints :: Session -> Map.Map (String, Int) Logpoint -> Session
setLogpoints s ls =
  Session
    (sessBreakpoints s)
    (sessThreads s)
    (sessHeap s)
    (sessJournal s)
    (sessEffects s)
    (sessGotRegistry s)
    (sessGotTrapped s)
    (sessPaused s)
    (sessConds s)
    (sessGeneration s)
    (sessExcFilters s)
    (sessWatchpoints s)
    ls

-- | First unknown exception filter, if any, shared with the MCP
-- twin via 'McpTypes.findUnknownExceptionFilter'. See Note [Slice 17
-- exception filters, watchpoints and logpoints].
findUnknownFilter :: [String] -> Maybe String
findUnknownFilter = McpTypes.findUnknownExceptionFilter

-- | First malformed exception option, if any: an unknown filter or
-- an empty path. See Note [Slice 17 exception filters, watchpoints
-- and logpoints].
findBadOption :: [(String, String)] -> Maybe String
findBadOption opts = case filter badOne opts of
  ((f, _p) : _rest)
    | f `notElem` validExceptionFilters -> Just ("unknown exception filter " ++ f)
  ((_f, p) : _rest) -> Just ("bad exception path " ++ p)
  [] -> Nothing
  where
    badOne (f, p) = f `notElem` validExceptionFilters || null p

-- | First bad watch assignment against known references, shared
-- with the MCP twin via 'McpTypes.findBadWatchRefs' (zero duplicated
-- logic). See Note [Slice 17 exception filters, watchpoints and
-- logpoints].
findBadWatchRefs :: [Int] -> [(Int, String)] -> Maybe String
findBadWatchRefs = McpTypes.findBadWatchRefs

-- | First malformed data breakpoint, if any, against the live
-- session heap. See Note [Slice 17 exception filters, watchpoints
-- and logpoints].
findBadWatch :: Session -> [(Int, String)] -> Maybe String
findBadWatch s pairs = findBadWatchRefs (map fst (sessHeap s)) pairs

-- | Heap class of one heap object for watchpoint candidates. Total.
-- See Note [Slice 17 exception filters, watchpoints and logpoints].
heapClass :: HeapObj -> String
heapClass obj = case obj of
  HThunk _name _w _r Nothing -> "thunk"
  HThunk _name _w _r (Just _k) -> "blackholed"
  HCon _name _fs -> "closure"
  HPrim _n -> "primitive"

-- | Validate one logpoint's message, condition and hit threshold
-- through 'McpTypes.checkLogpointParts' (zero duplicated logic with
-- the MCP twin). See Note [Slice 17 exception filters, watchpoints
-- and logpoints].
validateLogpoint :: String -> String -> String -> Either String Logpoint
validateLogpoint msg cond hit = case McpTypes.checkLogpointParts maxCondLen msg cond hit of
  Left err -> Left err
  Right (m, c, h) -> Right (Logpoint m c h)

-- | Evaluate one logpoint gate on a session snapshot without forcing
-- anything: an empty condition emits the message, a plain-value
-- watch emits, and thunks, blackholes, effect fences and
-- unresolvable watches suppress ('Nothing'). Malformed logpoints
-- refuse ('Left'); the session is never written. See Note [Slice 17
-- exception filters, watchpoints and logpoints].
evalLogpointAt :: Session -> ThreadId -> Logpoint -> Either String (Maybe String)
evalLogpointAt s tid lp = case validateLogpoint (lpMessage lp) (lpCondition lp) (lpHit lp) of
  Left err -> Left err
  Right good -> case lookupThread s tid of
    Nothing -> Left ("unknown thread " ++ show tid)
    Just _thread
      | null (lpCondition good) -> Right (Just (lpMessage good))
      | otherwise -> case matchWatch s (lpCondition good) of
          WatchValue _rendered -> Right (Just (lpMessage good))
          WatchThunk _rendered -> Right Nothing
          WatchBlackholed _k -> Right Nothing
          WatchEffect _prim -> Right Nothing
          WatchUnknown -> Right Nothing

-- Note [Slice 19 epoch snapshot history navigation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'ReqEpochHistory' is a read-only introspection over the immutable
-- recorded snapshot history: every mutating step ('ReqStepIn',
-- 'ReqNext', 'ReqStepOut', 'ReqStepDemand') pushes the pre-step
-- thread frames first ('pushJournal'), so the journal is an
-- append-only list of immutable snapshots and 'ReqStepBack'
-- navigates exactly one entry back. 'epochHistoryDepth' reports
-- the navigable depth, 'epochHistoryJson' renders
-- @{"depth","generation","atEpochZero"}@, and @atEpochZero@ is
-- 'True' exactly when no step has been recorded (empty journal at
-- generation 0). A @stepBack@ (or its @reverseContinue@ twin, which
-- shares the request) at epoch 0 refuses fail-closed with the
-- pinned @empty journal: nothing to step back to@ message through
-- 'DapRuntimeGate' ('GStepBack' delegates to this dispatch.
-- See Note [Gate pause protocol] there, and the
-- @regression-stepback-empty-refuses@ pin in 'DapRuntimeGateCheck'):
-- the refusal mutates nothing, so a later step still succeeds and
-- repeated observers stay byte-identical. Stale hot-swap clients
-- keep their Slice 16 @stale generation K (current G)@ refusal
-- ('ReqHotSwap', 'ReqHotSwapDiff'); history navigation never
-- consults generations, only journal depth.
--
-- See Note [Slice 19 epoch snapshot history navigation] at
-- 'ReqEpochHistory', 'epochHistoryDepth' and 'epochHistoryJson'.

-- | Navigable history depth: the number of immutable recorded
-- snapshots a @stepBack@ can still restore. See Note [Slice 19
-- epoch snapshot history navigation].
epochHistoryDepth :: Session -> Int
epochHistoryDepth = length . sessJournal

-- | Render the epoch snapshot history introspection:
-- @{"depth","generation","atEpochZero"}@. Total and read-only:
-- the session is never mutated. See Note [Slice 19 epoch snapshot
-- history navigation].
epochHistoryJson :: Session -> Json
epochHistoryJson s =
  JObj [ ("depth", jnum (epochHistoryDepth s))
       , ("generation", jnum (sessGeneration s))
       , ("atEpochZero", jbool (null (sessJournal s)))
       ]

-- Note [Slice 20 restartFrame and read-only hover evaluation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 20 adds two snapshot-pinned debug requests over the live
-- session, both fail-closed and both heap-neutral on refusal:
--
-- * 'ReqRestartFrame' unwinds the thread's frame stack back to the
--   addressed frame (frames above it are dropped, the frame itself
--   becomes innermost again) and pushes one journal entry first, so
--   a later 'ReqStepBack' still restores the pre-restart stack. The
--   client pins the snapshot it restarted from (@knownDepth@ must
--   equal the journal depth): a stale pin refuses with
--   @stale snapshot D (current C)@ before any lookup. Unknown
--   threads, out-of-range frames, paused threads, catch frames,
--   uninterruptibly masked fibers and native\/FFI frames
--   (@native:@\/@ffi:@-prefixed names, which the model runtime owns
--   and the inspector must never re-enter) all refuse with the
--   session untouched; the heap is never mutated.
-- * 'ReqHoverEval' is the read-only expression inspector behind
--   @evaluate@ with a @hover@ context: the expression must be one
--   simple snapshot binding (a Haskell identifier of bounded
--   length). Anything else refuses without forcing: expressions
--   carrying mutating or IO markers refuse as
--   @refusing effectful expression@, anything else malformed as
--   @bad expression@. A valid identifier resolves against the
--   frame's snapshot bindings only (register names, frame names,
--   then heap-object names, all rendered through the
--   peek-without-forcing renderer); an unresolvable name refuses as
--   @unknown symbol@. The response carries no @variablesReference@,
--   so no raw heap handle escapes into arbitrary client code
--   (INV-HEAP-005: the snapshot renders strings, never closures),
--   and the session (journal included) is returned unchanged.
--
-- See Note [Slice 20 restartFrame and read-only hover evaluation]
-- at 'ReqRestartFrame', 'ReqHoverEval', 'restartRefusal',
-- 'validHoverIdent', 'hoverRefusal', 'hoverBindingOf' and
-- 'heapObjName'.

-- | Whether a frame may be restarted: catch frames (whose handler
-- context the model cannot rebuild), uninterruptibly masked fibers
-- and native\/FFI frames (owned by the model runtime) refuse
-- fail-closed. See Note [Slice 20 restartFrame and read-only hover
-- evaluation].
restartRefusal :: ModelFiber -> DapFrame -> Int -> Maybe String
restartRefusal f fr i
  | frameKind fr == CatchFrame =
      Just ("cannot restart catch frame " ++ show i)
  | fiberMask f == MaskedUninterruptible =
      Just ("cannot restart uninterruptible frame " ++ show i)
  | "native:" `isPrefixOf` frameName fr
    || "ffi:" `isPrefixOf` frameName fr =
      Just ("cannot restart native frame " ++ frameName fr)
  | otherwise = Nothing

-- | Valid hover identifiers: one simple or dot-qualified Haskell
-- name of bounded length (every dot-separated segment leads with a
-- letter or underscore, then alphanumerics, underscores or primes).
-- Anything else is refused before any resolution. See Note [Slice
-- 20 restartFrame and read-only hover evaluation].
validHoverIdent :: String -> Bool
validHoverIdent expr =
  length expr >= 1 && length expr <= 64
  && all validSeg (splitDot expr)
  && not (null (splitDot expr))
  where
    validSeg :: String -> Bool
    validSeg [] = False
    validSeg (c : cs) = (isAlpha c || c == '_') && all identChar cs
    identChar :: Char -> Bool
    identChar d = isAlphaNum d || d == '_' || d == '\''
    splitDot :: String -> [String]
    splitDot [] = [[]]
    splitDot ('.' : rest) = [] : splitDot rest
    splitDot (c : rest) = case splitDot rest of
      (w : ws) -> (c : w) : ws
      [] -> [[c]]

-- | Lowercased mutating\/IO markers: any expression carrying one of
-- these refuses as effectful before any resolution. Single-symbol
-- operators are matched raw; word markers are matched against the
-- lowercased expression so @PUT@ cannot smuggle @putStrLn@ past the
-- gate. See Note [Slice 20 restartFrame and read-only hover
-- evaluation].
effectfulMarkers :: [String]
effectfulMarkers =
  ["<-", "=", "!", ";", "(", ")", "[", "]", "{", "}", "\"", ":", "+"
  , "-", "*", "/", "<", ">", "&", "|", "\\", "$", "@", "#", "%", "^", "~"
  , "`", "?", ",", " ", "\t", "do", "io", "put", "get", "write", "read", "take"
  , "unsafe", "perform", "ffi", "ccall", "foreign", "throw", "catch"
  , "mask", "fork", "kill", "atomically", "mvar", "tvar", "chan"
  , "thread", "yield", "alloc", "free", "then", "else", "let", "where"
  , "case", "of", "if"]

-- | Refusal for a non-identifier hover expression: effectful
-- markers fail closed as effectful, anything else malformed as a
-- bad expression. See Note [Slice 20 restartFrame and read-only
-- hover evaluation].
hoverRefusal :: String -> String
hoverRefusal expr
  | any (`isInfixOf` map toLower expr) effectfulMarkers =
      "refusing effectful expression: " ++ expr
  | otherwise = "bad expression: not a simple snapshot binding: " ++ expr

-- | The display name of a heap object for hover resolution:
-- constructor and thunk names, or the primitive value. See Note
-- [Slice 20 restartFrame and read-only hover evaluation].
heapObjName :: HeapObj -> String
heapObjName (HThunk name _w _r _k) = name
heapObjName (HCon name _fs) = name
heapObjName (HPrim n) = show n

-- | Resolve a hover identifier against the frame's snapshot
-- bindings: register names first, then frame names, then
-- heap-object names rendered peek-without-forcing. 'Nothing' is an
-- unknown symbol (the caller reports it). The heap association list
-- is only read, never forced or extended. See Note [Slice 20
-- restartFrame and read-only hover evaluation].
hoverBindingOf :: Session -> ModelFiber -> String -> Maybe (String, String)
hoverBindingOf s f expr =
  case lookup expr (fiberRegs f) of
    Just desc -> Just (desc, "binding")
    Nothing -> case [fr | fr <- fiberFrames f, frameName fr == expr] of
      (fr : _rest) ->
        Just (frameName fr ++ " at line " ++ show (frameLine fr)
              ++ " (" ++ frameProvenance fr ++ ")", "frame")
      [] -> case [vid | (vid, o) <- sessHeap s, heapObjName o == expr] of
        (vid : _rest) -> case lookup vid (sessHeap s) of
          Just (HThunk _w _x _y _z) ->
            Just (peekHeapList (sessHeap s) vid, "thunk")
          Just _con ->
            Just (peekHeapList (sessHeap s) vid, "value")
          Nothing -> Nothing
        [] -> Nothing

dispatch :: Session -> DapRequest -> (Session, DapResponse)
dispatch s (ReqSetBreakpoints file ls)
  | Just msg <- sourceRefusal file = (s, RespError msg)
  | otherwise = case checkBpCount ls of
      Left msg -> (s, RespError msg)
      Right ok -> case badBpLine ok of
        Just bad -> (s, RespError ("bad breakpoint line " ++ show bad))
        Nothing -> (applyBreakpoints s file ok, RespOk (breakpointsJson file ok))

-- | 'ReqThreads': enumerate every live fiber in canonical thread-id
-- order. Read-only and total over stopped and running fibers alike.
-- See Note [Concurrent thread enumeration and stopped inspection].
dispatch s ReqThreads =
  ( s
  , RespOk (JObj [ ("threads", JArr (map threadJson ordered)) ]))
  where
    ordered = sortBy (\a b -> compare (fst a) (fst b)) (sessThreads s)
    threadJson (tid, f) =
      JObj [ ("id", jnum tid)
           , ("name", jstr (fiberLabel f))
           , ("mask", jstr (show (fiberMask f)))
           ]

dispatch s (ReqStackTrace tid)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f ->
        ( s
        , RespOk (JObj [ ("stackFrames", JArr (zipWith frameToJson [1 ..] (fiberFrames f)))
                       , ("totalFrames", jnum (length (fiberFrames f))) ]))

-- | 'ReqHsXStack': explicit HsXStack frame inspection (read-only).
-- See Note [HsXStack explicit frame inspection].
dispatch s (ReqHsXStack tid)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | otherwise = case hsXStackJson s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just j -> (s, RespOk j)

-- | 'ReqScopes': publish scope references only for a fiber stopped
-- at a safe point; unstopped fibers refuse fail-closed. See Note
-- [Concurrent thread enumeration and stopped inspection].
dispatch s (ReqScopes tid frameId)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | frameId < 1 = (s, RespError ("unknown frame " ++ show frameId))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f
        | Just msg <- stoppedRefusalIn s tid f ->
            (s, RespError msg)
        | frameId > length (fiberFrames f) ->
            (s, RespError ("unknown frame " ++ show frameId))
        | frameId > maxScopedFrame ->
            (s, RespError ("frame " ++ show frameId
                           ++ " exceeds variablesReference range (max "
                           ++ show maxScopedFrame ++ ")"))
        | otherwise ->
            ( s
            , RespOk (JObj [ ("scopes"
                             , JArr [ JObj [ ("name", jstr "Locals")
                                           , ("variablesReference", jnum (tid * 1000 + frameId)) ]
                                    , JObj [ ("name", jstr "Registers")
                                           , ("variablesReference", jnum (tid * 1000 + frameId + 500)) ]
                                    ]) ]))

-- | 'ReqVariables': scope-shaped references resolve only for a fiber
-- stopped at a safe point ('resolveVariables' carries the refusal).
-- See Note [Concurrent thread enumeration and stopped inspection].
dispatch s (ReqVariables ref) = case resolveVariables s ref of
  Left msg -> (s, RespError msg)
  Right vars -> (s, RespOk (JObj [("variables", JArr vars)]))

-- | Watch evaluation: transactional shadow semantics at a safe point
-- only ('evalSafePointIn', See Note [Shadow watch safe points] and
-- Note [Shadow watch heap-aware safe points]). A watch
-- over a blackholed thunk reports the owner instead of deadlocking; an
-- effectful watch aborts deterministically with a
-- 'PureFenceAbort'-style message.
dispatch s (ReqEvaluate tid expr forceInPlace)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | dapUtf8ByteLength expr > maxCondLen =
      (s, RespError ("bad evaluate expression: too long (max "
                     ++ show maxCondLen ++ ")"))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just thread -> case evalSafePointIn s tid thread of
        Just msg -> (s, RespError msg)
        Nothing -> case matchWatch s expr of
          WatchBlackholed k ->
            if forceInPlace
            then (s, RespOk (JObj [("result", jstr ("<forced in place on Fiber #" ++ show k ++ ">"))
                                  , ("type", jstr "forced")]))
            else (s, RespOk (JObj [("result", jstr ("<blackholed by paused Fiber #" ++ show k ++ ">"))
                                  , ("type", jstr "thunk")]))
          WatchEffect prim ->
            ( Session (sessBreakpoints s) (sessThreads s) (sessHeap s) (sessJournal s)
                ((expr ++ " :: " ++ prim) : sessEffects s)
                (sessGotRegistry s) (sessGotTrapped s)
                (sessPaused s) (sessConds s) (sessGeneration s)
                (sessExcFilters s) (sessWatchpoints s) (sessLogpoints s)
            , RespOk (JObj [ ("result", jstr ("<effectful watch blocked: " ++ prim
                                             ++ " -- click Force In-Place to execute>"))
                           , ("type", jstr "fence") ]))
          WatchThunk rendered ->
            (s, RespOk (JObj [("result", jstr rendered), ("type", jstr "thunk")]))
          WatchValue rendered ->
            (s, RespOk (JObj [("result", jstr rendered), ("type", jstr "value")]))
          WatchUnknown ->
            (s, RespError ("cannot resolve watch " ++ show expr))

dispatch s (ReqStepIn tid)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | tid `elem` sessPaused s = (s, RespError ("paused thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f -> case waitRefusal s tid f of
        Just msg -> (s, RespError msg)
        Nothing -> case stepSafePoint tid f of
          Just msg -> (s, RespError msg)
          Nothing -> stepOutcome s tid (stepIn f)

dispatch s (ReqNext tid)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | tid `elem` sessPaused s = (s, RespError ("paused thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f -> case waitRefusal s tid f of
        Just msg -> (s, RespError msg)
        Nothing -> case stepSafePoint tid f of
          Just msg -> (s, RespError msg)
          Nothing -> stepOutcome s tid (stepNext f)

dispatch s (ReqStepOut tid)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | tid `elem` sessPaused s = (s, RespError ("paused thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f -> case waitRefusal s tid f of
        Just msg -> (s, RespError msg)
        Nothing -> case stepSafePoint tid f of
          Just msg -> (s, RespError msg)
          Nothing -> stepOutcome s tid (stepOut f)

dispatch s (ReqStepDemand tid)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | tid `elem` sessPaused s = (s, RespError ("paused thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f -> case waitRefusal s tid f of
        Just msg -> (s, RespError msg)
        Nothing -> demandStep s tid f

dispatch s ReqStepBack = case sessJournal s of
  [] -> (s, RespError "empty journal: nothing to step back to")
  (snap : rest) ->
    let s' = Session (sessBreakpoints s) (sessThreads s) (sessHeap s) rest
          (sessEffects s) (sessGotRegistry s) (sessGotTrapped s)
          (sessPaused s) (sessConds s) (sessGeneration s)
          (sessExcFilters s) (sessWatchpoints s) (sessLogpoints s)
    in (restoreThreads s' snap, RespOk (JObj [("restored", jbool True)]))

-- | 'ReqEpochHistory': report the immutable snapshot history depth
-- without mutating it. Total: always succeeds. See Note [Slice 19
-- epoch snapshot history navigation].
dispatch s ReqEpochHistory = (s, RespOk (epochHistoryJson s))

-- | 'ReqRestartFrame': unwind the thread's stack back to the
-- addressed frame against a pinned snapshot depth, pushing one
-- journal entry first. Unknown threads, stale pins, unknown frames
-- and unrestartable frames refuse with the session untouched; the
-- heap is never mutated. See Note [Slice 20 restartFrame and
-- read-only hover evaluation].
dispatch s (ReqRestartFrame tid frameId knownDepth)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | frameId < 1 = (s, RespError ("unknown frame " ++ show frameId))
  | tid `elem` sessPaused s = (s, RespError ("paused thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f
        | knownDepth /= length (sessJournal s) ->
            (s, RespError ("stale snapshot " ++ show knownDepth
                           ++ " (current "
                           ++ show (length (sessJournal s)) ++ ")"))
        | otherwise -> case frameAt (fiberFrames f) frameId of
            Nothing -> (s, RespError ("unknown frame " ++ show frameId))
            Just fr -> case restartRefusal f fr frameId of
              Just msg -> (s, RespError msg)
              Nothing ->
                let s2 = pushJournal tid s
                    frs2 = drop (frameId - 1) (fiberFrames f)
                in ( updateThread s2 tid (setFiberFrames f frs2)
                   , RespOk (JObj [ ("restarted", jbool True)
                                  , ("frameId", jnum frameId) ]))

-- | 'ReqHoverEval': resolve one simple snapshot binding read-only
-- over the addressed frame. Unknown threads\/frames, non-identifier
-- or effectful expressions and unknown symbols refuse with the
-- session (journal included) untouched; the heap is never forced or
-- extended and no heap handle escapes. See Note [Slice 20
-- restartFrame and read-only hover evaluation].
dispatch s (ReqHoverEval tid frameId expr)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | frameId < 1 = (s, RespError ("unknown frame " ++ show frameId))
  | tid `elem` sessPaused s = (s, RespError ("paused thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f -> case frameAt (fiberFrames f) frameId of
        Nothing -> (s, RespError ("unknown frame " ++ show frameId))
        Just _fr
          | not (validHoverIdent expr) ->
              (s, RespError (hoverRefusal expr))
          | otherwise -> case hoverBindingOf s f expr of
              Just (rendered, kind) ->
                (s, RespOk (JObj [ ("result", jstr rendered)
                                 , ("type", jstr kind) ]))
              Nothing -> (s, RespError ("unknown symbol " ++ expr))

-- Note [Slice 21 conditional watchpoint evaluation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 21 adds 'ReqEvalWatchpoint': read-only evaluation of one
-- watch condition against one heap data id, pinned to a snapshot
-- depth. The request carries @(threadId, frameId, dataId,
-- condition, knownDepth)@ and is heap-neutral in every path: the
-- session (journal included) is returned unchanged on success and
-- on every refusal, and no heap object is ever forced.
--
-- * The thread must be live (a paused thread refuses like every
--   other stepping request), known, and the snapshot pin must equal
--   the journal depth: a stale client refuses with @stale snapshot
--   D (current C)@ before any lookup.
-- * The frame must exist and the data id must name the heap:
--   unknown frames refuse as @unknown frame N@ and unresolvable
--   data ids as @unknown variablesReference R@ (the Slice 17
--   vocabulary), so a watch can never dangle off a dead snapshot.
-- * The condition must be one simple snapshot binding (the
--   'validHoverIdent' gate): mutating\/IO markers refuse as
--   @refusing effectful expression ...@ and anything else malformed
--   as @bad expression ...@ (the shared 'hoverRefusal' taxonomy),
--   before any resolution or forcing.
-- * The condition resolves through 'hoverBindingOf' (registers,
--   frame names, then heap names, all peek-without-forcing); an
--   unresolvable name refuses as @unknown symbol X@. The answer
--   carries strings only (@dataId@, @condition@, @value@, @type@,
--   @verified@) and no @variablesReference@, so no raw closure
--   escapes into arbitrary client code (INV-HEAP-005).
--
-- See Note [Slice 21 conditional watchpoint evaluation] at
-- 'ReqEvalWatchpoint'.

-- | 'ReqEvalWatchpoint': read-only conditional watchpoint
-- evaluation over one heap data id at a pinned snapshot depth. Every
-- path returns the session unchanged; refusals never force the heap
-- and never leak a handle. See Note [Slice 21 conditional
-- watchpoint evaluation].
dispatch s (ReqEvalWatchpoint tid frameId dataId cond knownDepth)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | frameId < 1 = (s, RespError ("unknown frame " ++ show frameId))
  | tid `elem` sessPaused s = (s, RespError ("paused thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f
        | knownDepth /= length (sessJournal s) ->
            (s, RespError ("stale snapshot " ++ show knownDepth
                           ++ " (current "
                           ++ show (length (sessJournal s)) ++ ")"))
        | otherwise -> case frameAt (fiberFrames f) frameId of
            Nothing -> (s, RespError ("unknown frame " ++ show frameId))
            Just _fr -> case lookup dataId (sessHeap s) of
              Nothing ->
                (s, RespError ("unknown variablesReference "
                               ++ show dataId))
              Just _obj
                | not (validHoverIdent cond) ->
                    (s, RespError (hoverRefusal cond))
                | otherwise -> case hoverBindingOf s f cond of
                    Just (rendered, kind) ->
                      (s, RespOk (JObj [ ("dataId", jstr (show dataId))
                                       , ("condition", jstr cond)
                                       , ("value", jstr rendered)
                                       , ("type", jstr kind)
                                       , ("verified", jbool True) ]))
                    Nothing ->
                      (s, RespError ("unknown symbol " ++ cond))

-- | 'ReqContinue': resume a paused thread with a read-only
-- acknowledgement (no journal entry: resume is not time travel).
-- Total: unknown threads refuse fail-closed; the pause set clears.
-- See Note [DAP live session] and
-- See Note [DAP pause and conditional breakpoints].
dispatch s (ReqContinue tid)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just _paused ->
        ( resumeThread s tid
        , RespOk (JObj [("continued", jbool True), ("threadId", jnum tid)]))

-- | 'ReqPause': record a thread paused (idempotent). Total:
-- unknown threads refuse fail-closed instead of hanging a client
-- waiting on a stop event that can never arrive.
-- See Note [DAP pause and conditional breakpoints].
dispatch s (ReqPause tid)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just _live ->
        ( pauseThread s tid
        , RespOk (JObj [("paused", jbool True), ("threadId", jnum tid)]))

-- | 'ReqSetCondBp': validate and record one breakpoint gate.
-- See Note [DAP pause and conditional breakpoints].
dispatch s (ReqSetCondBp file line expr hit)
  | Just msg <- sourceRefusal file = (s, RespError msg)
  | line < 1 || line > maxBpLine =
      (s, RespError ("bad breakpoint line " ++ show line))
  | null expr && hit == Nothing =
      (s, RespError "bad condition: empty condition")
  | dapUtf8ByteLength expr > maxCondLen =
      (s, RespError "bad condition: condition too long")
  | otherwise = case hit of
      Just h | h < 1 ->
        (s, RespError ("bad hitCondition: " ++ show h))
      _ok ->
        ( setConds s (Map.insert (file, line) (BpCond (optExpr expr) hit) (sessConds s))
        , RespOk (JObj [ ("verified", jbool True)
                       , ("line", jnum line) ]) )
  where
    optExpr e
      | null e = Nothing
      | otherwise = Just e

-- | 'ReqClearCondBp': drop one breakpoint gate (idempotent).
-- See Note [DAP pause and conditional breakpoints].
dispatch s (ReqClearCondBp file line)
  | Just msg <- sourceRefusal file = (s, RespError msg)
  | line < 1 || line > maxBpLine =
      (s, RespError ("bad breakpoint line " ++ show line))
  | otherwise =
      ( setConds s (Map.delete (file, line) (sessConds s))
      , RespOk (JObj [("cleared", jbool True), ("line", jnum line)]))

-- | 'ReqCheckCond': evaluate one recorded gate like
-- 'DapRuntimeGate.pauseWhenValue' (a plain value pauses; thunks,
-- fences and unknown watches never do; a hit-only gate pauses
-- conservatively; no gate means no pause).
-- See Note [DAP pause and conditional breakpoints].
dispatch s (ReqCheckCond tid file line)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | Just msg <- sourceRefusal file = (s, RespError msg)
  | line < 1 || line > maxBpLine =
      (s, RespError ("bad breakpoint line " ++ show line))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just live
        | not (atSafePointIn s tid live) ->
            (s, RespOk (JObj [("paused", jbool False)]))
        | otherwise -> case Map.lookup (file, line) (sessConds s) of
        Nothing -> (s, RespOk (JObj [("paused", jbool False)]))
        Just cond -> case condExpr cond of
          Just expr -> case matchWatch s expr of
            WatchValue _rendered ->
              ( pauseThread s tid
              , RespOk (JObj [("paused", jbool True)]))
            _noPause ->
              (s, RespOk (JObj [("paused", jbool False)]))
          Nothing ->
            ( pauseThread s tid
            , RespOk (JObj [("paused", jbool True)]))

dispatch s (ReqInspectPaused tid)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | otherwise = case inspectPausedJson s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just j -> (s, RespOk j)

dispatch s (ReqTsoState tid)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | otherwise = case tsoStateJson s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just j -> (s, RespOk j)

dispatch s (ReqCostTrace tid)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | otherwise = case costTraceJson s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just j -> (s, RespOk j)

-- | 'ReqShadowInspect': fuel-capped structured value inspection over
-- the shadow snapshot. Read-only: the session is returned unchanged.
-- See Note [Slice 16 shadow-eval structured inspection and hot-swap
-- generation].
dispatch s (ReqShadowInspect tid ref fuel)
  | tid < 1 = (s, RespError ("unknown thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just _live -> case shadowInspect (shadowContextOf s) ref fuel of
        Left err -> (s, RespError err)
        Right view -> (s, RespOk (shadowViewJson (sessGeneration s) ref view))

-- | 'ReqHotSwap': install a hot-swap generation atomically and
-- re-verify every retained breakpoint line. See Note [Slice 16
-- shadow-eval structured inspection and hot-swap generation].
dispatch s (ReqHotSwap gen)
  | gen < 0 = (s, RespError ("bad generation " ++ show gen))
  | gen < sessGeneration s =
      (s, RespError ("epoch-rollback " ++ show gen
                     ++ " (current " ++ show (sessGeneration s) ++ ")"))
  | otherwise =
      let s2 = setGeneration s gen
      in (s2, RespOk (JObj
           [ ("generation", jnum gen)
           , ("breakpoints", JArr
               [ JObj [ ("file", jstr f)
                      , ("line", jnum l)
                      , ("verified", jbool True) ]
               | (f, ls) <- sessBreakpoints s2, l <- ls ]) ]))

-- | 'ReqSyncBreakpoints': rebind a file's breakpoints only at a
-- matching generation; a stale client refuses fail-closed with the
-- session untouched. See Note [Slice 16 shadow-eval structured
-- inspection and hot-swap generation].
dispatch s (ReqSyncBreakpoints file ls known)
  | known < 0 = (s, RespError ("bad generation " ++ show known))
  | known /= sessGeneration s =
      (s, RespError ("stale generation " ++ show known
                     ++ " (current " ++ show (sessGeneration s) ++ ")"))
  | Just msg <- sourceRefusal file = (s, RespError msg)
  | otherwise = case checkBpCount ls of
      Left msg -> (s, RespError msg)
      Right ok -> case badBpLine ok of
        Just bad -> (s, RespError ("bad breakpoint line " ++ show bad))
        Nothing ->
          ( applyBreakpoints s file ok
          , RespOk (JObj [ ("generation", jnum known)
                         , ("breakpoints", JArr
                             [ JObj [ ("verified", jbool True)
                                    , ("line", jnum l) ] | l <- ok ]) ]))

dispatch s (ReqToggleBp rawId) = case toInfoId rawId of
  Nothing -> (s, RespError ("bad info id " ++ show rawId))
  Just iid -> case lookupCold iid (sessGotRegistry s) of
    Nothing -> (s, RespError ("unknown info id " ++ show rawId))
    Just _known ->
      let trapped = sessGotTrapped s
          isTrapped = iid `elem` trapped
          trapped' =
            if isTrapped then filter (/= iid) trapped else iid : trapped
          s' = Session (sessBreakpoints s) (sessThreads s) (sessHeap s)
            (sessJournal s) (sessEffects s) (sessGotRegistry s) trapped'
            (sessPaused s) (sessConds s) (sessGeneration s)
            (sessExcFilters s) (sessWatchpoints s) (sessLogpoints s)
      in ( s'
         , RespOk (JObj [ ("infoId", jnum rawId)
                        , ("slot", jnum (gotSlotIndex iid))
                        , ("trapped", jbool (not isTrapped)) ]) )

-- | 'ReqSetExceptionBreakpoints': install the exception-break
-- filter set atomically. Unknown filters refuse fail-closed with
-- the session untouched; exception options validate the same way.
-- See Note [Slice 17 exception filters, watchpoints and logpoints].
dispatch s (ReqSetExceptionBreakpoints filters opts) =
  case findUnknownFilter filters of
    Just bad -> (s, RespError ("unknown exception filter " ++ bad))
    Nothing -> case findBadOption opts of
      Just msg -> (s, RespError msg)
      Nothing ->
        ( setExcFilters s (ordNubDap filters)
        , RespOk (JObj [("filters", JArr (map jstr (ordNubDap filters)))]))

-- | 'ReqDataBreakpointInfo': describe one heap reference as a
-- watchpoint candidate without forcing it: the reference, its heap
-- class and the supported access types. Unknown references refuse
-- fail-closed.
-- See Note [Slice 17 exception filters, watchpoints and logpoints].
dispatch s (ReqDataBreakpointInfo ref) = case lookup ref (sessHeap s) of
  Nothing -> (s, RespError ("unknown variablesReference " ++ show ref))
  Just obj ->
    ( s
    , RespOk (JObj [ ("dataId", jstr (show ref))
                   , ("class", jstr (heapClass obj))
                   , ("accessTypes", JArr (map jstr validWatchAccess))
                   , ("canWatch", jbool True) ]))

-- | 'ReqSetDataBreakpoints': install thunk/MVar/closure watchpoints
-- atomically over heap references. Unknown references and unknown
-- access types refuse fail-closed with the session untouched.
-- See Note [Slice 17 exception filters, watchpoints and logpoints].
dispatch s (ReqSetDataBreakpoints pairs) = case findBadWatch s pairs of
  Just msg -> (s, RespError msg)
  Nothing ->
    ( setWatchpoints s pairs
    , RespOk (JObj [("breakpoints", JArr (map watchJson pairs))]))
  where
    watchJson (ref, access) = JObj
      [ ("dataId", jstr (show ref))
      , ("accessType", jstr access)
      , ("verified", jbool True)
      ]

-- | 'ReqSetLogpoint': install one conditional logpoint without
-- forcing anything: the message, condition and hit condition
-- validate first (malformed expressions refuse fail-closed), then
-- the entry stores atomically. See Note [Slice 17 exception
-- filters, watchpoints and logpoints].
dispatch s (ReqSetLogpoint file line msg cond hit)
  | line < 1 = (s, RespError ("bad breakpoint line " ++ show line))
  | Just srcMsg <- sourceRefusal file = (s, RespError srcMsg)
  | otherwise = case validateLogpoint msg cond hit of
      Left err -> (s, RespError err)
      Right lp ->
        ( setLogpoints s (Map.insert (file, line) lp (sessLogpoints s))
        , RespOk (JObj [ ("verified", jbool True)
                       , ("line", jnum line) ]))

-- | 'ReqRenameSymbol': preview a rename against the live session's
-- binders without mutating anything. The old name must be bound by a
-- live thread (label, frame or call target); the new name validates
-- through 'renameSymbolCheck' (See Note [Slice 18 rename preview
-- and hot-swap epoch diff]). Every refusal leaves the session
-- untouched.
dispatch s (ReqRenameSymbol old new)
  | old `notElem` sessionBinders s =
      (s, RespError ("rename-no-symbol: unknown symbol: " ++ old))
  | otherwise = case renameSymbolCheck (sessionBinders s) old new of
      Left err -> (s, RespError err)
      Right () ->
        ( s
        , RespOk (JObj [ ("oldName", jstr old)
                       , ("newName", jstr new)
                       , ("generation", jnum (sessGeneration s))
                       , ("affected", JArr
                           [ JObj [ ("threadId", jnum tid)
                                  , ("name", jstr n) ]
                           | (tid, n) <- renameHits s old ]) ]))
  where
    renameHits :: Session -> String -> [(ThreadId, String)]
    renameHits sess want =
      dedupSortedDap (sort [(tid, n)
                | (tid, f) <- sessThreads sess
                , n <- fiberLabel f
                      : map frameName (fiberFrames f)
                      ++ concatMap callTgt (fiberFrames f)
                , n == want])
    callTgt :: DapFrame -> [String]
    callTgt fr = case frameCallTarget fr of
      Just t -> [t]
      Nothing -> []

-- | 'ReqHotSwapDiff': diff two posted function inventories at the
-- session generation, reporting the exact changed, added and removed
-- functions plus the retained breakpoints they invalidate (See Note
-- [Slice 18 rename preview and hot-swap epoch diff]). A stale
-- @known@ generation refuses with the session untouched.
dispatch s (ReqHotSwapDiff known oldFns newFns)
  | known < 0 = (s, RespError ("bad generation " ++ show known))
  | known /= sessGeneration s =
      (s, RespError ("stale generation " ++ show known
                     ++ " (current " ++ show (sessGeneration s) ++ ")"))
  | otherwise =
      let d = hotSwapDiff oldFns newFns (sessBreakpoints s)
      in (s, RespOk (hotSwapJson (sessGeneration s) d))

-- ------------------------------------------------- Slice 7 cross-module

-- Note [Cross-module DAP binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'HomeModules' is the imported-home-module directory: each known
-- module names its @(firstLine, lastLine)@ source span. 'bindModuleBreakpoints'
-- resolves one @setBreakpoints@ location against it: 'Left' names the
-- failure fail-closed (@unknown module M@ for a module outside the
-- home set, @unknown span M:L@ for a line outside the module span);
-- 'Right' carries @(module, line)@ pairs in request order. An empty
-- line list clears the module's breakpoints ('Right []').
-- 'resolveFrameSpan' resolves one stopped-frame location the same way,
-- rendering the canonical @(module, line, provenance)@ triple whose
-- provenance names the exact module, file, line, and CCS frame
-- (@M.f (M.hs:L:1)@). 'crossModuleLiveSession' is the two-module paused
-- fixture the acceptance check steps across: @Main.main@ stopped at a
-- call over @Lib.helper@, so 'ReqStackTrace', 'ReqScopes', and
-- 'ReqEvaluate' name the exact module\/line\/CCS frame per frame.
-- Wire-level spans additionally refuse non-positive lines ('badBpLine'
-- at 'ReqSetBreakpoints') and unknown threads\/frames stay refused by
-- the Slice 6 observers (See Note [DAP live session]).
--
-- See Note [DAP live session] for the single-module session this
-- extends, and See Note [DAP variable references] for the reference
-- scheme the cross-module frames reuse.

-- | Imported home modules: each known module names its @(firstLine,
-- lastLine)@ source span. See Note [Cross-module DAP binding].
type HomeModules = Map.Map String (Int, Int)

-- | Demo home set: @Main@ (@Main.hs:1..20@) importing @Lib@
-- (@Lib.hs:1..15@). See Note [Cross-module DAP binding].
demoHomeModules :: HomeModules
demoHomeModules = Map.fromList [("Main", (1, 20)), ("Lib", (1, 15))]

-- | Normalize a breakpoint source to a module name: the basename after
-- the last @/@, with one @.hs@ suffix stripped, so @src\/Lib.hs@,
-- @Lib.hs@, and @Lib@ all name @Lib@. Total on every input.
normaliseModule :: String -> String
normaliseModule raw = stripHsSuffix (baseName raw)
  where
    baseName s = reverse (takeWhile (/= '/') (reverse s))
    stripHsSuffix n
      | ".hs" `isSuffixOf` n = take (length n - 3) n
      | otherwise = n

-- | Bind one module's breakpoint lines against the home set. Unknown
-- modules and out-of-span lines refuse fail-closed; the empty list
-- clears. See Note [Cross-module DAP binding].
bindModuleBreakpoints :: HomeModules -> String -> [Int]
                      -> Either String [(String, Int)]
bindModuleBreakpoints homes raw ls = case Map.lookup mname homes of
  Nothing -> Left ("unknown module " ++ raw)
  Just (lo, hi) -> go lo hi ls
  where
    mname = normaliseModule raw
    go _ _ [] = Right []
    go lo hi (l : rest)
      | l < lo || l > hi = Left ("unknown span " ++ mname ++ ":" ++ show l)
      | otherwise = case go lo hi rest of
          Left err -> Left err
          Right bound -> Right ((mname, l) : bound)

-- | Resolve one stopped-frame location to its canonical @(module,
-- line, provenance)@ triple. Unknown modules and out-of-span lines
-- refuse fail-closed with the same vocabulary as
-- 'bindModuleBreakpoints'. See Note [Cross-module DAP binding].
resolveFrameSpan :: HomeModules -> String -> Int
                 -> Either String (String, Int, String)
resolveFrameSpan homes raw l = case Map.lookup mname homes of
  Nothing -> Left ("unknown module " ++ raw)
  Just (lo, hi)
    | l < lo || l > hi -> Left ("unknown span " ++ mname ++ ":" ++ show l)
    | otherwise -> Right (mname, l, mname ++ ".frame (" ++ mname ++ ".hs:" ++ show l ++ ":1)")
  where
    mname = normaliseModule raw

-- | Two-module paused fiber: @Main.main@ stopped at a call over
-- @Lib.helper@, mirroring the live vocabulary (See Note [DAP live
-- session]). Total construction.
crossModuleLiveFiber :: ModelFiber
crossModuleLiveFiber = ModelFiber
  { fiberLabel = "fib-1"
  , fiberMask = Unmasked
  , fiberBlockedOn = Nothing
  , fiberFrames =
      [ DapFrame "main" ActiveFrame "Main.main (Main.hs:9:1)" 9 20 (Just "Lib.helper")
      , DapFrame "helper" ActiveFrame "Lib.helper (Lib.hs:5:3)" 5 15 Nothing
      ]
  , fiberDemandChain = [11]
  , fiberRegs = [("r0", "Lib.helper"), ("w0", "7")]
  }

-- | Session with exactly the cross-module paused fiber parked (thread
-- 1) over the live heap. Total construction. See Note [Cross-module
-- DAP binding].
crossModuleLiveSession :: Session
crossModuleLiveSession =
  addThread (withHeap emptySession liveHeap) 1 crossModuleLiveFiber

-- ------------------------------------------------------------------- framing

-- | Encode a DAP body with @Content-Length@ framing. The count is UTF-8
-- bytes ('B.length'), never 'Char' units; See Note [DAP framing].
encodeFrame :: B.ByteString -> B.ByteString
encodeFrame body =
  BL.toStrict
    (BB.toLazyByteString
      (BB.stringUtf8 "Content-Length: "
        <> BB.intDec (B.length body)
        <> BB.stringUtf8 "\r\n\r\n"))
  <> body

-- | Decode one @Content-Length@ frame; 'Left' names the framing violation.
-- Parses every @\r\n@-delimited header until @\r\n\r\n@, tolerating
-- companions like @Content-Type@; See Note [DAP framing].
decodeFrame :: B.ByteString -> Either String B.ByteString
decodeFrame bs =
  let probe = B.take (maxDapHeaderBytes + 4) bs
      (hdr, rest) = B.breakSubstring "\r\n\r\n" probe
  in if B.null rest
     then Left (if B.length bs > maxDapHeaderBytes
                then "GhcdDapEngine.decodeFrame: header too large"
                else "GhcdDapEngine.decodeFrame: missing header terminator")
     else case contentLengthValues (splitHeaders hdr) of
       [] -> Left "GhcdDapEngine.decodeFrame: missing Content-Length"
       (_cl1 : _cl2 : _cls) ->
         Left "GhcdDapEngine.decodeFrame: duplicate Content-Length"
       [Nothing] -> Left "GhcdDapEngine.decodeFrame: bad Content-Length"
       [Just n]
         | n > maxDapFrameBytes ->
             Left "GhcdDapEngine.decodeFrame: frame too large"
         | otherwise ->
             -- The body is sliced from the full input (the probe
             -- above may end inside it); see
             -- Note [Bounded DAP journal and headers].
             let body = B.drop (B.length hdr + 4) bs
             in if B.length body >= n
                then Right (B.take n body)
                else Left "GhcdDapEngine.decodeFrame: short body"

splitHeaders :: B.ByteString -> [B.ByteString]
splitHeaders hdr = map stripCR (B.split 0x0A hdr)
  where
    stripCR l = case B.unsnoc l of
      Just (pre, 0x0D) -> pre
      _noCR -> l

-- | One parse result per @Content-Length@ header line, in order:
-- 'Nothing' marks a malformed value. Collecting every occurrence (not
-- just the first) lets 'decodeFrame' refuse duplicates fail-closed.
-- See Note [DAP framing] and Note [DAP wire limits].
contentLengthValues :: [B.ByteString] -> [Maybe Int]
contentLengthValues [] = []
contentLengthValues (l : ls) = case B.stripPrefix "Content-Length:" l of
  Just v -> parseDecimal (B.dropWhile isClSpace v) : contentLengthValues ls
  Nothing -> contentLengthValues ls

isClSpace :: Word8 -> Bool
isClSpace w = w == 0x20 || w == 0x09

parseDecimal :: B.ByteString -> Maybe Int
parseDecimal v0
  | B.null v = Nothing
  | otherwise = go (Just 0) v
  where
    -- Trailing spaces/tabs after the digits are accepted (matching
    -- the resident loop's parser); any other trailing byte, a sign,
    -- or digit overflow refuses. See Note [DAP wire limits].
    v = B.dropWhileEnd isClSpace v0
    -- Total and overflow-closed: a digit run longer than 'maxBound'
    -- refuses ('Nothing', reported as a framing violation) instead of
    -- wrapping 'Int' arithmetic into a small accepted length.
    -- Strict tail recursion over 'B.uncons' (no 'B.foldl''): the
    -- accumulator is forced at every byte, so a long digit run cannot
    -- build a thunk chain.
    go :: Maybe Int -> B.ByteString -> Maybe Int
    go !acc bs = case B.uncons bs of
      Nothing -> acc
      Just (w, rest) -> go (step acc w) rest
    step Nothing _ = Nothing
    step (Just a) w
      | w >= 0x30 && w <= 0x39 =
          let d = fromIntegral (w - 0x30) :: Int
          in if a <= ((maxBound :: Int) - d) `div` 10
             then Just (a * 10 + d)
             else Nothing
      | otherwise = Nothing

-- ------------------------------------------------------- GOT slot toggle

-- | Model slot state: 'SlotDirect' stands for the direct entry address,
-- 'SlotTrapped' for the @rts_dap_trampoline@ address. Link-time addresses
-- have no meaning in a model process; the layout (registry-backed slots
-- indexed by 'gotSlotIndex') is what this models. See Note [DAP GOT slot
-- model].
data GotSlotState = SlotDirect | SlotTrapped
  deriving (Eq, Show)

-- | Native @__ghc_entry_got[infoId]@ slot table model: one entry per
-- 'InfoId', each independently toggleable with one atomic store.
newtype GotTable = GotTable (IORef (Map.Map InfoId GotSlotState))

-- | Fresh table: every registered slot holds the direct entry.
newGotTable :: [InfoId] -> IO GotTable
newGotTable iids =
  GotTable <$> newIORef (Map.fromList [(i, SlotDirect) | i <- iids])

-- | Flip one slot; 'Nothing' when the id is not registered (total: never
-- fabricates a slot). See Note [DAP GOT slot model].
toggleBreakpoint :: GotTable -> InfoId -> IO (Maybe GotSlotState)
toggleBreakpoint (GotTable ref) iid = do
  m <- readIORef ref
  case Map.lookup iid m of
    Nothing -> return Nothing
    Just cur ->
      let next = case cur of
            SlotDirect -> SlotTrapped
            SlotTrapped -> SlotDirect
      in writeIORef ref (Map.insert iid next m) >> return (Just next)

-- | Current slot state; 'Nothing' when the id is not registered.
gotSlot :: GotTable -> InfoId -> IO (Maybe GotSlotState)
gotSlot (GotTable ref) iid = Map.lookup iid <$> readIORef ref

-- Note [Slice 18 rename preview and hot-swap epoch diff]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 18 shares one rename vocabulary and one epoch-diff core
-- across the DAP engine, the runtime gate and the MCP parity tools:
--
-- * 'renameSymbolCheck' validates a new name against the home binder
--   set: a dotted target whose module part is not a valid Haskell
--   module identifier (each segment starts uppercase, the rest is
--   alphanumerics, underscores or primes) refuses as
--   @rename-bad-module@; a well-formed qualified target (a move
--   across the module boundary) refuses as @rename-foreign-symbol@;
--   empty, reserved-word and operator spellings refuse as
--   @rename-reserved-name@; and a new name already bound by another
--   home binder (shadow/capture) refuses as @rename-collision@. The
--   codes and messages match the LSP 'RenameRefusal' wire codes in
--   'LspServer' and the MCP rename-plan codes in 'GhcdMcpTools', so
--   all three surfaces refuse identically. External package symbols
--   never reach this check: DAP resolves the old name through
--   'sessionBinders' (live threads only) and MCP through its epoch
--   declaration map, so anything outside home refuses as
--   @rename-no-symbol@/@unknown symbol@ before validation.
-- * 'hotSwapDiff' diffs two posted function inventories
--   (@(function, file, startLine, endLine)@ rows, the epoch's
--   declaration spans on the MCP side): @changed@ names both
--   inventories with different locations, @added@ only the new one,
--   @removed@ only the old one, and @affectedBreakpoints@ the
--   retained @(file, line)@ breakpoints covered by an invalidated
--   (removed or changed) location. Every list is sorted, so repeated
--   diffs agree byte-for-byte.
-- * 'sessionBinders' is the DAP home set: every live fiber label,
--   frame name and call target, sorted. 'hotSwapJson' renders a
--   'HotSwapDiff' with its generation, and the 'ReqRenameSymbol' /
--   'ReqHotSwapDiff' dispatch cases keep both requests read-only: a
--   refusal or a preview never writes the session. The DAP half is
--   completed by the 'GHotSwapDiff'/'GRenameSymbol' gate actions and
--   the MCP half by 'GhcdMcpTools.mcpRenameSymbol' /
--   'GhcdMcpTools.mcpHotSwapDiff' over immutable epoch snapshots.
--
-- See Note [Slice 18 rename preview and hot-swap epoch diff] at
-- 'HotSwapDiff', 'hotSwapDiff', 'renameSymbolCheck',
-- 'sessionBinders' and 'hotSwapJson'.

-- | Hot-swap epoch diff: the exact changed, added and removed
-- function names plus the retained breakpoints they invalidate.
-- See Note [Slice 18 rename preview and hot-swap epoch diff].
data HotSwapDiff = HotSwapDiff
  { hsdChanged :: ![String]
  , hsdAdded :: ![String]
  , hsdRemoved :: ![String]
  , hsdAffected :: ![(String, Int)]
  } deriving (Eq, Show)

-- | Diff two function inventories (@(function, file, startLine,
-- endLine)@ rows) against retained breakpoints: changed names are
-- present in both with different locations, added only in the new
-- inventory, removed only in the old one, and affected breakpoints
-- are retained @(file, line)@ breakpoints covered by an invalidated
-- (removed or changed) location. Every list is sorted. Total.
-- See Note [Slice 18 rename preview and hot-swap epoch diff].
hotSwapDiff :: [(String, String, Int, Int)] -> [(String, String, Int, Int)]
            -> [(String, [Int])] -> HotSwapDiff
hotSwapDiff oldFns newFns bps = HotSwapDiff changed added removed affected
  where
    oldMap :: Map.Map String (String, Int, Int)
    oldMap = Map.fromList [(n, (f, s, e)) | (n, f, s, e) <- oldFns]
    newMap :: Map.Map String (String, Int, Int)
    newMap = Map.fromList [(n, (f, s, e)) | (n, f, s, e) <- newFns]
    changed :: [String]
    changed = sort [n | (n, loc) <- Map.toList newMap
                      , case Map.lookup n oldMap of
                          Just loc0 -> loc /= loc0
                          Nothing -> False]
    added :: [String]
    added = sort [n | n <- Map.keys newMap, not (Map.member n oldMap)]
    removed :: [String]
    removed = sort [n | n <- Map.keys oldMap, not (Map.member n newMap)]
    invLocs :: [(String, Int, Int)]
    invLocs = [(f, s, e) | n <- removed ++ changed
                         , Just (f, s, e) <- [Map.lookup n oldMap]]
    affected :: [(String, Int)]
    affected = dedupSortedDap (sort [(f, l) | (f, ls) <- bps, l <- ls
                                 , (ff, s, e) <- invLocs
                                 , f == ff, s <= l, l <= e])

-- | Validate a rename target against the home binder set: dotted
-- targets split into module verification ('rename-bad-module' for an
-- invalid module identifier, 'rename-foreign-symbol' for a
-- well-formed move across the module boundary), reserved spellings
-- refuse, and a new name already bound by another home binder
-- (shadow/capture) collides. The old name is already resolved by the
-- caller. See Note [Slice 18 rename preview and hot-swap epoch
-- diff].
renameSymbolCheck :: [String] -> String -> String -> Either String ()
renameSymbolCheck home old new
  | '.' `elem` new = case splitModuleNew new of
      Just m | not (validModuleId m) ->
        Left ("rename-bad-module: invalid module identifier: " ++ new)
      _otherwise ->
        Left ("rename-foreign-symbol: target outside home modules: " ++ new)
  | reservedRename new =
      Left ("rename-reserved-name: reserved rename target: " ++ new)
  | new /= old && new `elem` home =
      Left ("rename-collision: rename target already bound: " ++ new)
  | otherwise = Right ()

-- | Module part of a dotted rename target: all but the last segment,
-- or 'Nothing' for a bare name. Local twin of the 'LspServer'
-- helper (See Note [Slice 18 rename preview and hot-swap epoch
-- diff]).
splitModuleNew :: String -> Maybe String
splitModuleNew s = case splitDots18 s of
  segs@(_ : _ : _) ->
    Just (intercalate "." (take (length segs - 1) segs))
  _bare -> Nothing

-- | Dotted-spelling splitter (never empty). Local twin of the
-- 'LspServer' helper (See Note [Slice 18 rename preview and
-- hot-swap epoch diff]).
splitDots18 :: String -> [String]
splitDots18 [] = [[]]
splitDots18 ('.' : rest) = [] : splitDots18 rest
splitDots18 (c : rest) = case splitDots18 rest of
  (w : ws) -> (c : w) : ws
  [] -> [[c]]

-- | 'True' for dot-separated Haskell module identifiers: one or more
-- segments, each starting with an uppercase letter followed by
-- alphanumerics, underscores or primes. Mirrors
-- 'LspServer.isValidModuleId' (See Note [Slice 18 rename preview
-- and hot-swap epoch diff]).
validModuleId :: String -> Bool
validModuleId s = case splitDots18 s of
  [] -> False
  (seg : rest) -> all validSeg (seg : rest)
  where
    validSeg :: String -> Bool
    validSeg (c : cs) = isUpper c && all validChar cs
    validSeg [] = False
    validChar :: Char -> Bool
    validChar c = isAlphaNum c || c == '_' || c == '\''

-- | 'True' for new names the renamer must never introduce: empty
-- text, reserved words, and operator spellings. Mirrors
-- 'LspServer' single-file validation (See Note [Slice 18 rename
-- preview and hot-swap epoch diff]).
reservedRename :: String -> Bool
reservedRename s = case s of
  "" -> True
  _uR1 | s `elem` renameReserved -> True
       | otherwise -> not (isPlainIdent s)
  where
    renameReserved :: [String]
    renameReserved =
      ["case", "class", "data", "default", "deriving", "do", "else"
      , "foreign", "hiding", "if", "import", "in", "infix", "infixl"
      , "infixr", "instance", "let", "module", "newtype", "of"
      , "qualified", "then", "type", "where", "_"]
    isPlainIdent :: String -> Bool
    isPlainIdent (c : cs) =
      (isAlpha c || c == '_') && all isIdentChar cs
    isPlainIdent [] = False
    isIdentChar :: Char -> Bool
    isIdentChar c = isAlphaNum c || c == '_' || c == '\''

-- | The DAP home binder set: every live fiber label, frame name and
-- call target, sorted. See Note [Slice 18 rename preview and
-- hot-swap epoch diff].
sessionBinders :: Session -> [String]
sessionBinders s = dedupSortedDap (sort
  [n | (_tid, f) <- sessThreads s
     , n <- fiberLabel f
           : map frameName (fiberFrames f)
           ++ concatMap callTgt (fiberFrames f)])
  where
    callTgt :: DapFrame -> [String]
    callTgt fr = case frameCallTarget fr of
      Just t -> [t]
      Nothing -> []

-- | Wire rendering of one 'HotSwapDiff' with its generation.
-- See Note [Slice 18 rename preview and hot-swap epoch diff].
hotSwapJson :: Int -> HotSwapDiff -> Json
hotSwapJson gen d = JObj
  [ ("generation", jnum gen)
  , ("changed", JArr (map jstr (hsdChanged d)))
  , ("added", JArr (map jstr (hsdAdded d)))
  , ("removed", JArr (map jstr (hsdRemoved d)))
  , ("affectedBreakpoints", JArr
      [ JObj [ ("file", jstr f), ("line", jnum l) ]
      | (f, l) <- hsdAffected d ])
  ]
