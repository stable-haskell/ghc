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
    -- * Requests / responses
  , DapRequest (..)
  , DapResponse (..)
  , BpCond (..)
  , dispatch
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
import Data.List (find, isSuffixOf)
import qualified Data.Map.Strict as Map
import GhcdDapJson (Json (..))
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
-- requires 'Content-Length', tolerates companions like 'Content-Type',
-- and takes exactly the declared bytes (short bodies are violations).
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
  } deriving (Eq, Show)

emptySession :: Session
emptySession = Session [] [] [] [] [] emptyRegistry [] [] Map.empty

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
-- blackholed by the paused fiber, a constructor over a thunk id, and a
-- primitive. Total construction.
liveHeap :: [(Int, HeapObj)]
liveHeap =
  [ (11, HThunk "Main.x" 1 2 Nothing)
  , (12, HThunk "Main.y" 0 1 (Just 1))
  , (13, HCon "Main.Cons" [11, 42])
  , (14, HPrim 42)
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

-- | The fifteen DAP requests of the Slice 4-6 surface. 'ReqToggleBp'
-- models the native GOT-slot toggle (@ghcd --dap --toggle-bp <infoId>@).
-- See Note [DAP GOT slot model]. The Slice 4 inspection requests
-- ('ReqInspectPaused', 'ReqTsoState', 'ReqCostTrace') are read-only
-- observers over a paused thread: frame bindings, TSO state, and the
-- cost-centre/eval trace. See Note [Paused TSO inspection]. The Slice 6
-- 'ReqContinue' request resumes a paused thread with a read-only
-- acknowledgement (no journal entry). See Note [DAP live session].
data DapRequest
  = ReqSetBreakpoints String [Int]
  | ReqThreads
  | ReqStackTrace ThreadId
  | ReqScopes ThreadId Int
  | ReqVariables Int
  | ReqEvaluate ThreadId String Bool
  | ReqStepIn ThreadId
  | ReqNext ThreadId
  | ReqStepOut ThreadId
  | ReqStepDemand ThreadId
  | ReqStepBack
  | ReqContinue ThreadId
  | ReqPause ThreadId
  | ReqSetCondBp String Int String (Maybe Int)
  | ReqClearCondBp String Int
  | ReqCheckCond ThreadId String Int
  | ReqToggleBp Int
  | ReqInspectPaused ThreadId
  | ReqTsoState ThreadId
  | ReqCostTrace ThreadId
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

frameToJson :: Int -> DapFrame -> Json
frameToJson i f = JObj
  [ ("id", jnum i)
  , ("name", jstr (frameName f))
  , ("kind", jstr (show (frameKind f)))
  , ("provenance", jstr (frameProvenance f))
  , ("line", jnum (frameLine f))
  , ("endLine", jnum (frameEndLine f))
  , ("callTarget", case frameCallTarget f of
      Just t -> jstr t
      Nothing -> JNull)
  ]

-- | Peek-without-forcing renderer for the model heap: unevaluated thunks
-- render symbolically, blackholed thunks name their owner fiber, and no
-- model thunk is ever forced by rendering.
peekHeap :: Session -> Int -> String
peekHeap s varId = case lookup varId (sessHeap s) of
  Nothing -> "<unknown var " ++ show varId ++ ">"
  Just (HThunk name w r Nothing) ->
    "<thunk: " ++ name ++ " +env(" ++ show w ++ "W," ++ show r ++ "R)>"
  Just (HThunk _ _ _ (Just k)) -> "<blackholed by paused Fiber #" ++ show k ++ ">"
  Just (HCon name fs) -> name ++ "(" ++ commaInts fs ++ ")"
  Just (HPrim n) -> show n
  where
    commaInts [] = []
    commaInts [x] = show x
    commaInts (x : xs) = show x ++ "," ++ commaInts xs

lookupThread :: Session -> ThreadId -> Maybe ModelFiber
lookupThread s tid = lookup tid (sessThreads s)

updateThread :: Session -> ThreadId -> ModelFiber -> Session
updateThread s tid f = setThreads s ((tid, f) : filter ((/= tid) . fst) (sessThreads s))

pushJournal :: Session -> Session
pushJournal s =
  Session
    (sessBreakpoints s)
    (sessThreads s)
    (sessHeap s)
    (snapshotThreads s : sessJournal s)
    (sessEffects s)
    (sessGotRegistry s)
    (sessGotTrapped s)
    (sessPaused s)
    (sessConds s)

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

-- | 'ReqNext': advance the innermost cursor, never pushing; a completed
-- frame pops and its caller advances past the call. See Note [DAP stepping
-- semantics].
stepNext :: ModelFiber -> (ModelFiber, Bool)
stepNext f = case fiberFrames f of
  [] -> (f, False)
  (fr : rest)
    | frameLine fr < frameEndLine fr ->
        (setFiberFrames f (advanceCursor fr : rest), True)
    | otherwise -> case rest of
        [] -> (setFiberFrames f [], True)
        (caller : below) ->
          (setFiberFrames f (advanceCursor caller : below), True)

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
  (_ : rest) -> case rest of
    [] -> (setFiberFrames f [], True)
    (caller : below) ->
      (setFiberFrames f (advanceCursor caller : below), True)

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
-- frame scopes, fiber registers, then heap objects; 'Nothing' is an
-- unknown reference (the caller reports it).
resolveVariables :: Session -> Int -> Maybe [Json]
resolveVariables s ref =
  let tid = ref `div` 1000
      lo = ref `mod` 1000
  in case lookupThread s tid of
    Just f ->
      let frs = fiberFrames f
      in case frameAt frs lo of
        Just fr -> Just (localsVars fr)
        Nothing
          | lo >= 501 && lo <= 500 + length frs -> Just (regsVars f)
          | otherwise -> resolveHeap s ref
    Nothing -> resolveHeap s ref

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

-- | First non-positive breakpoint line ('Nothing' when every line is a
-- valid 1-based source line). Non-positive lines name no span and
-- refuse fail-closed. See Note [Cross-module DAP binding].
badBpLine :: [Int] -> Maybe Int
badBpLine [] = Nothing
badBpLine (l : rest)
  | l < 1 = Just l
  | otherwise = badBpLine rest

-- Note [DAP pause and conditional breakpoints]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'ReqPause' records a thread in the pause set (idempotent) and
-- 'ReqContinue' clears it; the four stepping requests refuse a
-- paused thread with a stable @"paused thread N"@ error and push no
-- journal entry, exactly the 'DapRuntimeGate' pause protocol (See
-- Note [Gate pause protocol] there): a step and a pause racing on
-- the same thread resolve to step-applied or clean refusal, never to
-- a torn state. 'ReqStepBack' stays available while paused (as in
-- the gate, only the stepping constructors consult the pause set).
-- 'ReqSetCondBp' records a validated @(condition, hitCount)@ gate
-- per @(file, line)@: an empty source, a non-positive line, an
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
-- hanging. Unknown threads refuse @"unknown thread N"@; unlike the
-- gate's scheduler-side 'GPause' (which never validates), the wire
-- engine refuses to pause a thread that does not exist.
--
-- See Note [DAP pause and conditional breakpoints] at 'BpCond',
-- 'dispatch', 'setPaused', 'setConds', 'pauseThread' and
-- 'maxCondLen'.

-- | Longest accepted breakpoint condition: longer expressions refuse
-- fail-closed instead of entering the gate table.
-- See Note [DAP pause and conditional breakpoints].
maxCondLen :: Int
maxCondLen = 1024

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

dispatch :: Session -> DapRequest -> (Session, DapResponse)
dispatch s (ReqSetBreakpoints file ls) = case badBpLine ls of
  Just bad -> (s, RespError ("bad breakpoint line " ++ show bad))
  Nothing ->
    let bps = (file, ls) : filter ((/= file) . fst) (sessBreakpoints s)
        live = [(f, l) | (f, lns) <- bps, l <- lns]
        conds' = Map.filterWithKey (\(f, l) _cond -> (f, l) `elem` live) (sessConds s)
    in ( Session bps (sessThreads s) (sessHeap s) (sessJournal s)
             (sessEffects s) (sessGotRegistry s) (sessGotTrapped s)
             (sessPaused s) conds'
       , RespOk (JObj [ ("breakpoints"
                        , JArr [ JObj [ ("verified", jbool True)
                                      , ("line", jnum l) ] | l <- ls ]) ]))

dispatch s ReqThreads =
  ( s
  , RespOk (JObj [ ("threads", JArr (map threadJson (sessThreads s))) ]))
  where
    threadJson (tid, f) =
      JObj [ ("id", jnum tid)
           , ("name", jstr (fiberLabel f))
           , ("mask", jstr (show (fiberMask f)))
           ]

dispatch s (ReqStackTrace tid) = case lookupThread s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just f ->
    ( s
    , RespOk (JObj [ ("stackFrames", JArr (zipWith frameToJson [1 ..] (fiberFrames f)))
                   , ("totalFrames", jnum (length (fiberFrames f))) ]))

dispatch s (ReqScopes tid frameId) = case lookupThread s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just f
    | frameId < 1 || frameId > length (fiberFrames f) ->
        (s, RespError ("unknown frame " ++ show frameId))
    | otherwise ->
        ( s
        , RespOk (JObj [ ("scopes"
                         , JArr [ JObj [ ("name", jstr "Locals")
                                       , ("variablesReference", jnum (tid * 1000 + frameId)) ]
                                , JObj [ ("name", jstr "Registers")
                                       , ("variablesReference", jnum (tid * 1000 + frameId + 500)) ]
                                ]) ]))

dispatch s (ReqVariables ref) = case resolveVariables s ref of
  Nothing -> (s, RespError ("unknown variablesReference " ++ show ref))
  Just vars -> (s, RespOk (JObj [("variables", JArr vars)]))

-- | Watch evaluation: transactional shadow semantics. A watch over a
-- blackholed thunk reports the owner instead of deadlocking; an effectful
-- watch aborts deterministically with a 'PureFenceAbort'-style message.
dispatch s (ReqEvaluate tid expr forceInPlace) = case lookupThread s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just _thread -> case matchWatch s expr of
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
          (sessPaused s) (sessConds s)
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
  | tid `elem` sessPaused s = (s, RespError ("paused thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f ->
        let s' = pushJournal s
            (f', stepped) = stepIn f
        in ( updateThread s' tid f'
           , RespOk (JObj [("stepped", jbool stepped)]) )

dispatch s (ReqNext tid)
  | tid `elem` sessPaused s = (s, RespError ("paused thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f ->
        let s' = pushJournal s
            (f', stepped) = stepNext f
        in ( updateThread s' tid f'
           , RespOk (JObj [("stepped", jbool stepped)]) )

dispatch s (ReqStepOut tid)
  | tid `elem` sessPaused s = (s, RespError ("paused thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f ->
        let s' = pushJournal s
            (f', stepped) = stepOut f
        in ( updateThread s' tid f'
           , RespOk (JObj [("stepped", jbool stepped)]) )

dispatch s (ReqStepDemand tid)
  | tid `elem` sessPaused s = (s, RespError ("paused thread " ++ show tid))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just f -> case stepDemandFrames f of
        Nothing -> (s, RespOk (JObj [("atEnd", jbool True)]))
        Just (f', desc) ->
          let s' = pushJournal s
          in ( updateThread s' tid f'
             , RespOk (JObj [("atEnd", jbool False), ("demand", jstr desc)]) )

dispatch s ReqStepBack = case sessJournal s of
  [] -> (s, RespError "empty journal: nothing to step back to")
  (snap : rest) ->
    let s' = Session (sessBreakpoints s) (sessThreads s) (sessHeap s) rest
          (sessEffects s) (sessGotRegistry s) (sessGotTrapped s)
          (sessPaused s) (sessConds s)
    in (restoreThreads s' snap, RespOk (JObj [("restored", jbool True)]))

-- | 'ReqContinue': resume a paused thread with a read-only
-- acknowledgement (no journal entry: resume is not time travel).
-- Total: unknown threads refuse fail-closed; the pause set clears.
-- See Note [DAP live session] and
-- See Note [DAP pause and conditional breakpoints].
dispatch s (ReqContinue tid) = case lookupThread s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just _paused ->
    ( resumeThread s tid
    , RespOk (JObj [("continued", jbool True), ("threadId", jnum tid)]))

-- | 'ReqPause': record a thread paused (idempotent). Total:
-- unknown threads refuse fail-closed instead of hanging a client
-- waiting on a stop event that can never arrive.
-- See Note [DAP pause and conditional breakpoints].
dispatch s (ReqPause tid) = case lookupThread s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just _live ->
    ( pauseThread s tid
    , RespOk (JObj [("paused", jbool True), ("threadId", jnum tid)]))

-- | 'ReqSetCondBp': validate and record one breakpoint gate.
-- See Note [DAP pause and conditional breakpoints].
dispatch s (ReqSetCondBp file line expr hit)
  | null file = (s, RespError "missing source")
  | line < 1 = (s, RespError ("bad breakpoint line " ++ show line))
  | null expr && hit == Nothing =
      (s, RespError "bad condition: empty condition")
  | length expr > maxCondLen =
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
  | null file = (s, RespError "missing source")
  | line < 1 = (s, RespError ("bad breakpoint line " ++ show line))
  | otherwise =
      ( setConds s (Map.delete (file, line) (sessConds s))
      , RespOk (JObj [("cleared", jbool True), ("line", jnum line)]))

-- | 'ReqCheckCond': evaluate one recorded gate like
-- 'DapRuntimeGate.pauseWhenValue' (a plain value pauses; thunks,
-- fences and unknown watches never do; a hit-only gate pauses
-- conservatively; no gate means no pause).
-- See Note [DAP pause and conditional breakpoints].
dispatch s (ReqCheckCond tid file line)
  | line < 1 = (s, RespError ("bad breakpoint line " ++ show line))
  | otherwise = case lookupThread s tid of
      Nothing -> (s, RespError ("unknown thread " ++ show tid))
      Just _live -> case Map.lookup (file, line) (sessConds s) of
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

dispatch s (ReqInspectPaused tid) = case inspectPausedJson s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just j -> (s, RespOk j)

dispatch s (ReqTsoState tid) = case tsoStateJson s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just j -> (s, RespOk j)

dispatch s (ReqCostTrace tid) = case costTraceJson s tid of
  Nothing -> (s, RespError ("unknown thread " ++ show tid))
  Just j -> (s, RespOk j)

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
            (sessPaused s) (sessConds s)
      in ( s'
         , RespOk (JObj [ ("infoId", jnum rawId)
                        , ("slot", jnum (gotSlotIndex iid))
                        , ("trapped", jbool (not isTrapped)) ]) )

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
  let (hdr, rest) = B.breakSubstring "\r\n\r\n" bs
  in if B.null rest
     then Left "GhcdDapEngine.decodeFrame: missing header terminator"
     else case findContentLength (splitHeaders hdr) of
       Nothing -> Left "GhcdDapEngine.decodeFrame: missing Content-Length"
       Just n ->
         let body = B.drop 4 rest
         in if B.length body >= n
            then Right (B.take n body)
            else Left "GhcdDapEngine.decodeFrame: short body"

splitHeaders :: B.ByteString -> [B.ByteString]
splitHeaders hdr = map stripCR (B.split 0x0A hdr)
  where
    stripCR l = case B.unsnoc l of
      Just (pre, 0x0D) -> pre
      _noCR -> l

findContentLength :: [B.ByteString] -> Maybe Int
findContentLength [] = Nothing
findContentLength (l : ls) = case B.stripPrefix "Content-Length:" l of
  Just v -> parseDecimal (B.dropWhile isSpaceW v)
  Nothing -> findContentLength ls
  where
    isSpaceW w = w == 0x20 || w == 0x09

parseDecimal :: B.ByteString -> Maybe Int
parseDecimal v
  | B.null v = Nothing
  | otherwise = B.foldl' step (Just 0) v
  where
    step Nothing _ = Nothing
    step (Just a) w
      | w >= 0x30 && w <= 0x39 = Just (a * 10 + fromIntegral (w - 0x30))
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
