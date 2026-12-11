{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | BCOv2 register-bytecode reference interpreter.
--
-- Executes verified 'BcoV2Module' artifacts from "BcoV2Ast" over the
-- dual-bank register machine of
-- @lode\/GIP-modernizing-ghc-bytecode-and-interpreter.md@ (sections 2.3,
-- 2.4, 2.5, 3.3, 3.6, 3.7):
--
-- * The Haskell stack is explicit: 'Frame' carries return, update,
--   catch, mask, oversaturation, application, and enter continuations
--   with suspended activations, resume PCs, and per-PC liveness maps.
--   The host Haskell call stack is never load-bearing for interpreted
--   control flow (INV-STACK-001, INV-STACK-002): the trampoline 'go'
--   loop in 'runFunction' is tail-recursive, non-tail calls push
--   'RetFrame', and tail calls reuse the incoming continuation, so
--   100k tail-calls and 100k join-loops run in O(1) host frame depth.
-- * GC discipline (GIP 3.6): bank identity determines pointerhood
--   (@W@ is never scanned); liveness comes from the owning
--   function's 'LiveRefMap' at the active or suspended PC; 'gcRoots'
--   is the precise root tracer and 'collectGarbage' clears dead @R@
--   slots before state is published, so whole-window scans never
--   retain dead objects (INV-HEAP-002: only live slots are semantic
--   roots).
-- * Blackholing: entering a thunk under evaluation raises
--   'BlackholeError' @"<<loop>>"@; completed updates memoize for
--   'Updatable' thunks and trap re-entry for 'SingleEntry' thunks.
-- * Value shapes mirror the @MstgAst@ lanes reused by @StgToMstg@:
--   representation spellings (@int@, @word64@, @addr@, @float@,
--   @double@, @lifted@, @unlifted@) and update modes (@reentrant@,
--   @updatable@, @single-entry@); see 'litValue'.
-- * Divergence notes (reference profile): only synchronous exceptions
--   are delivered (masking gates foreign classification, not sync
--   delivery); @PByteArray@\/@PMutVar@ prims fail closed; recursive
--   value groups allocate via destination-prebinding (see 'AllocThunk'
--   handling); labels and heap-derived addresses have no runtime
--   values ('litValue' fails closed, GIP 3.7).
module BcoV2Interp
  ( -- * Values
    InterpValue (..)
  , RefVal (..)
  , ClosureVal (..)
  , ThunkState (..)
  , Addr
    -- * Continuations and activations
  , MaskState (..)
  , RetData (..)
  , RetTarget (..)
  , Frame (..)
  , frameTarget
  , Activation (..)
    -- * Machine and configuration
  , ForeignImpl
  , Config (..)
  , Machine (..)
  , Outcome (..)
  , InterpError (..)
    -- * Entry points
  , initMachine
  , stepMachine
  , runFunction
  , runFunctionTrace
    -- * GC discipline (GIP 3.6)
  , liveRegsAt
  , gcRoots
  , heapRefs
  , collectGarbage
    -- * Value-shape compatibility and rendering
  , litValue
  , renderValue
  , parseHex
    -- * B3 fused scans (See Note [B3 BcoV2 HostVm Perf])
  , gcRootsB3
  , heapRefsB3
  , findFunB3
  , checkRecRefsB3
  , memberRefSetB3
  , parseHexB3
    -- * Fused stack-arith/compare superinstructions and compact
    -- branch dispatch (PureTH splice loop; see Note [Fused Prim Branch])
  , fusedPrimW
  , relTarget
  , dispatchTable
  ) where

import qualified Data.ByteString as B
import Data.Bits
  ( (.&.)
  , (.|.)
  , complement
  , countLeadingZeros
  , countTrailingZeros
  , popCount
  , shiftL
  , shiftR
  , xor
  )
import Data.Char (digitToInt, isHexDigit)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Word (Word16, Word32, Word64)
import GHC.Float
  ( castDoubleToWord64
  , castFloatToWord32
  , castWord32ToFloat
  , castWord64ToDouble
  )

import BcoV2Ast
  ( ArityInfo (..)
  , BcoV2Const (..)
  , BcoV2Fun (..)
  , BreakInfo (..)
  , BcoV2Import (..)
  , BcoV2Module (..)
  , CallSite (..)
  , CallTarget (..)
  , ClosureDesc (..)
  , ClosureSite (..)
  , ConDesc (..)
  , ConSite (..)
  , CondTest (..)
  , ConstPool (..)
  , EnvLayout (..)
  , FieldRep (..)
  , ForeignDesc (..)
  , ForeignSite (..)
  , FunRef (..)
  , Instr (..)
  , LiveRefMap (..)
  , Operand (..)
  , PrimDesc (..)
  , PrimFamily (..)
  , PrimSite (..)
  , RecGroupSite (..)
  , RegR (..)
  , RegW (..)
  , ResultSlot (..)
  , ReturnSite (..)
  , ScalarRep (..)
  , SwitchSite (..)
  , UpdateMode (..)
  , liveRefsAt
  , resultRefCount
  , resultScalarCount
  )

-- ---------------------------------------------------------------------------
-- Values
-- ---------------------------------------------------------------------------

-- | Lifted heap values. Scalar lanes live in 'IW'; everything here is a
-- GC reference owned either by an activation bank, a frame, or the heap.
data RefVal
  = RInt !Integer
  | RChar !Int
  | RBytes !B.ByteString
  | RText !String
  | RNullAddr
  | RFloat !Word32
  | RDouble !Word64
  | RLabel !String !String
  | RCon !ConDesc ![InterpValue]
  | RClos !ClosureVal
  | RPap !ClosureVal ![InterpValue]
  | RThunk !Addr
  deriving (Eq, Show)

-- | One machine word: either a scalar or a traced reference. Bank
-- membership is positional (which bank map holds it), never inferred
-- from this type.
data InterpValue
  = IW !Word64
  | IR !RefVal
  deriving (Eq, Show)

-- | Code value: entry code reference plus captured environment banks.
data ClosureVal = ClosureVal
  { cvDesc :: !ClosureDesc
  , cvUnit :: !String
  , cvModule :: !String
  , cvW :: ![Word64]
  , cvR :: ![InterpValue]
  } deriving (Eq, Show)

-- | Heap address of a suspended computation.
type Addr = Int

-- | Suspension states. 'Busy' marks a thunk under evaluation so
-- re-entry raises 'BlackholeError'; 'EnteredOnce' traps re-entry of
-- 'SingleEntry' thunks, which carry no memoized value by definition.
data ThunkState
  = Unevaluated !ClosureVal
  | Busy
  | EnteredOnce
  | Done !InterpValue
  | Failed !String
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Continuations (INV-STACK-001, INV-STACK-002)
-- ---------------------------------------------------------------------------

-- | Asynchronous-exception mask state of the running activation.
data MaskState
  = MaskNone
  | MaskUnint
  | MaskInt
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Normal return target: caller activation snapshot, resume PC, and
-- ordered result destinations.
data RetData = RetData
  { rdAct :: !Activation
  , rdResume :: !Int
  , rdRes :: ![ResultSlot]
  } deriving (Eq, Show)

-- | Where the current activation's result vector goes. Every 'Frame'
-- constructor below is the suspended form of one of these targets
-- (see 'frameTarget'), so delivery never invents destinations.
data RetTarget
  = ToCaller !RetData
  | ToApplyFun ![InterpValue] !RetTarget
  | ToEnterReg !Activation !RegR
  | ToUpdate !Addr !UpdateMode !RetTarget
  | ToTop
  deriving (Eq, Show)

-- | Explicit Haskell continuation stack. Suspended callers retain
-- their own activation, precise resume PC, and liveness context;
-- recording only the running frame would lose roots (GIP 2.5).
data Frame
  = RetFrame !RetData
  | UpdateFrame !Addr !UpdateMode !RetTarget
  | CatchFrame !Activation !Int
  | MaskFrame !MaskState
  | OversatApFrame ![InterpValue] !RetTarget
  | ApContFrame ![InterpValue] !RetTarget
  | EnterFrame !Activation !RegR
  deriving (Eq, Show)

-- | Suspended form of a return target. 'OversatApFrame' records
-- overapplication leftovers from a known call site; 'ApContFrame'
-- records a generic-apply continuation (unknown function or
-- evaluate-then-apply). Both deliver identically; provenance differs.
frameTarget :: RetTarget -> Maybe Frame
frameTarget (ToCaller rd) = Just (RetFrame rd)
frameTarget (ToApplyFun args tgt) = Just (ApContFrame args tgt)
frameTarget (ToEnterReg act dst) = Just (EnterFrame act dst)
frameTarget (ToUpdate addr mode tgt) = Just (UpdateFrame addr mode tgt)
frameTarget ToTop = Nothing

-- | Activation: bank contents, captured environment, and code
-- position. No unique live Haskell state hides in host locals: every
-- safepoint publishes exactly this record (plus the frame stack).
data Activation = Activation
  { actUnit :: !String
  , actModule :: !String
  , actFun :: !Word32
  , actPC :: !Int
  , actW :: !(Map Int Word64)
  , actR :: !(Map Int RefVal)
  , actEnvW :: ![Word64]
  , actEnvR :: ![InterpValue]
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Configuration, machine, errors
-- ---------------------------------------------------------------------------

-- | Host implementation behind one linked foreign name. The interpreter
-- never calls host code except through this table, and unknown names
-- fail closed ('ForeignError') instead of falling through to code
-- symbols: the foreign namespace is isolated by construction.
type ForeignImpl = [InterpValue] -> Either InterpError [InterpValue]

-- | Static machine configuration: linked modules, cross-module
-- resolver (built by @BcoV2Bundle.linkBundle@), isolated foreign
-- table, execution fuel, and breakpoint policy.
data Config = Config
  { cfgModules :: !(Map (String, String) BcoV2Module)
  , cfgResolve :: (String, String, String) -> Maybe (String, String, Word32)
  , cfgForeign :: !(Map String ForeignImpl)
  , cfgFuel :: !Int
  , cfgBreakAsError :: !Bool
  }

-- | Whole machine state threaded through the trampoline. The
-- configuration travels inside so stepping and GC helpers need only
-- this one record. 'mCafs' memoizes top-level (meaning capture-free,
-- module-local) updatable suspensions: every 'AllocThunk' of the same
-- @(unit, module, worker)@ reuses one heap address, so self-referential
-- CAFs ('bad = bad') re-enter 'Busy' instead of spinning on fresh
-- addresses, and shared thunks memoize across uses (INV-RTS-003: CAF
-- state is owned by the RTS, never by host initialization).
data Machine = Machine
  { mAct :: !Activation
  , mStack :: ![Frame]
  , mHeap :: !(Map Addr ThunkState)
  , mNext :: !Addr
  , mCafs :: !(Map (String, String, Word32) Addr)
  , mMask :: !MaskState
  , mFuel :: !Int
  , mMaxDepth :: !Int
  , mLive :: !(Map Word32 LiveRefMap)
  , mCfg :: !Config
  }

-- | One trampoline step: finish with a value, continue with the next
-- state, or fail. Host recursion never grows with interpreted depth:
-- 'stepMachine' and the delivery loops below are iterative over the
-- explicit 'mStack'.
data Outcome
  = OFinish !InterpValue
  | OCont !Machine
  | OFail !InterpError

-- | Structured failures. Every malformed artifact or illegal runtime
-- transition fails closed with one of these; no partial results leak.
data InterpError
  = OutOfFuel
  | BadPC !Int
  | UnknownFunction !String !String !Word32
  | UnknownImport !String !String !String
  | ArityMismatch !String
  | TypeError !String
  | ValueError !String
  | PrimError !String
  | CallError !String
  | ConError !String
  | FieldError !String
  | EnvError !String
  | SwitchError !String
  | TagError !String
  | ThunkError !String
  | ClosureError !String
  | BlackholeError !String
  | UncaughtException !InterpValue
  | Rethrown !String
  | MaskError !String
  | CatchError !String
  | ForeignError !String
  | ConstError !String
  | BreakHit !String
  | TopArityError !String
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Lookup helpers
-- ---------------------------------------------------------------------------

-- | Total indexing: out-of-range reads fail closed instead of
-- throwing host exceptions.
atIdx :: [a] -> Int -> Maybe a
atIdx xs i
  | i < 0 = Nothing
  | otherwise = go xs i
  where
    go [] _ = Nothing
    go (y : _) 0 = Just y
    go (_ : ys) n = go ys (n - 1)

atWord :: [a] -> Word32 -> Maybe a
atWord xs w = atIdx xs (fromIntegral w)

regKey :: Word16 -> Int
regKey = fromIntegral

currentModule :: Machine -> Activation -> Either InterpError BcoV2Module
currentModule m act =
  case Map.lookup (actUnit act, actModule act) (cfgModules (mCfg m)) of
    Nothing -> Left (UnknownFunction (actUnit act) (actModule act) (actFun act))
    Just mdl -> Right mdl

currentFun :: BcoV2Module -> Activation -> Either InterpError BcoV2Fun
currentFun mdl act =
  case atWord (modFuns mdl) (actFun act) of
    Nothing -> Left (UnknownFunction (actUnit act) (actModule act) (actFun act))
    Just f -> Right f

codeAt :: BcoV2Fun -> Int -> Either InterpError Instr
codeAt f pc =
  case atIdx (funCode f) pc of
    Nothing -> Left (BadPC pc)
    Just i -> Right i

-- | Live reference registers for a function at a PC. PCs with no map
-- entry contribute no roots: unmapped states retain nothing.
liveRegsAt :: Machine -> Word32 -> Int -> [Int]
liveRegsAt m fi pc =
  case Map.lookup fi (mLive m) >>= (`liveRefsAt` pc) of
    Nothing -> []
    Just rs -> map (regKey . regR) rs

-- | Constant-pool entry as a value. 'CWord' carries scalar bits (read
-- through 'OpW' context as 'IW'); reference destinations box it as
-- 'RInt'. Larger immediates live here per GIP 3.2 rule 7.
constValue :: BcoV2Const -> Either InterpError InterpValue
constValue (CWord _ w) = Right (IW w)
constValue (CBytes bs) = Right (IR (RBytes bs))
constValue (CText s) = Right (IR (RText s))

-- | Operand read. 'OpVoid' carries a zero-width argument and produces
-- no value; callers count it toward application arity (GIP 1.2, 2.4).
evalOperand :: ConstPool -> Activation -> Operand -> Either InterpError (Maybe InterpValue)
evalOperand _ _ OpVoid = Right Nothing
evalOperand _ act (OpW r) =
  case Map.lookup (regKey (regW r)) (actW act) of
    Nothing -> Left (TypeError ("uninitialized W" ++ show (regW r)))
    Just w -> Right (Just (IW w))
evalOperand _ act (OpR r) =
  case Map.lookup (regKey (regR r)) (actR act) of
    Nothing -> Left (TypeError ("uninitialized R" ++ show (regR r)))
    Just v -> Right (Just (IR v))
evalOperand pool _ (OpPool i) = fmap Just (poolValue pool i)

poolValue :: ConstPool -> Word32 -> Either InterpError InterpValue
poolValue pool i =
  case atWord (poolEntries pool) i of
    Nothing -> Left (ConstError ("pool index out of range: " ++ show i))
    Just c -> constValue c

-- | Write one result destination. Bank correspondence is enforced:
-- scalars never land in @R@ and references never land in @W@.
writeResult :: Activation -> ResultSlot -> InterpValue -> Either InterpError Activation
writeResult act (ResW r) (IW w) =
  Right act { actW = Map.insert (regKey (regW r)) w (actW act) }
writeResult act (ResR r) (IR v) =
  Right act { actR = Map.insert (regKey (regR r)) v (actR act) }
writeResult _ dst v =
  Left (TypeError ("result bank mismatch: " ++ show dst ++ " <- " ++ renderValue v))

writeResults :: Activation -> [ResultSlot] -> [InterpValue] -> Either InterpError Activation
writeResults act dsts vals
  | length dsts /= length vals =
      Left (CallError ("result count mismatch: " ++ show (length dsts) ++ " vs " ++ show (length vals)))
  | otherwise = go act dsts vals
  where
    go a [] [] = Right a
    go a (d : ds) (v : vs) = writeResult a d v >>= \a' -> go a' ds vs
    go _ _ _ = Left (CallError "result count mismatch")

-- | Scalar payload of a value for bank assignment at call boundaries.
asWord :: InterpValue -> Either InterpError Word64
asWord (IW w) = Right w
asWord (IR v) = case v of
  RInt i -> Right (fromInteger i)
  RChar c -> Right (fromIntegral c)
  RFloat f -> Right (fromIntegral f)
  RDouble d -> Right d
  _ -> Left (TypeError ("not a scalar-valued reference: " ++ renderRef v))

-- ---------------------------------------------------------------------------
-- GC discipline (GIP 3.6)
-- ---------------------------------------------------------------------------

-- | Precise roots: live @R@ slots of the active activation at its PC,
-- live slots of every suspended activation at its resume PC, values
-- held by apply frames, and the pending exception register of catch
-- frames. Dead slots are never scanned; see 'collectGarbage'.
gcRoots :: Machine -> [RefVal]
gcRoots m = activeRoots ++ concatMap frameRoots (mStack m)
  where
    act = mAct m
    pick banks live = [v | k <- live, Just v <- [Map.lookup k banks]]
    activeRoots = pick (actR act) (liveRegsAt m (actFun act) (actPC act))
    frameRoots fr = case fr of
      RetFrame rd -> pick (actR (rdAct rd)) (liveRegsAt m (actFun (rdAct rd)) (rdResume rd))
      EnterFrame saved _ -> pick (actR saved) (liveRegsAt m (actFun saved) (actPC saved))
      CatchFrame saved h -> pick (actR saved) (liveRegsAt m (actFun saved) h)
      ApContFrame args _ -> [v | IR v <- args]
      OversatApFrame extra _ -> [v | IR v <- extra]
      UpdateFrame _ _ _ -> []
      MaskFrame _ -> []

-- | References retained by the heap itself: memoized values and
-- captured environments of unevaluated suspensions.
heapRefs :: Map Addr ThunkState -> [RefVal]
heapRefs heap = concatMap stateRefs (Map.elems heap)
  where
    stateRefs st = case st of
      Done (IR v) -> [v]
      Done (IW _) -> []
      Unevaluated cv -> [v | IR v <- cvR cv]
      Busy -> []
      EnteredOnce -> []
      Failed _ -> []

-- | Publish discipline (GIP 3.6 steps 2-3): restrict every owned @R@
-- bank to its live set, clearing dead slots so the host collector
-- cannot retain them through a reusable window. Returns the cleaned
-- machine and the number of cleared slots.
collectGarbage :: Machine -> (Machine, Int)
collectGarbage m = (m { mAct = act', mStack = stack' }, nAct + nStack)
  where
    (act', nAct) = cleanAct (mAct m) (actPC (mAct m))
    (stack', nStack) = cleanFrames (mStack m) 0
    liveSet fi pc = Map.fromList [(k, ()) | k <- liveRegsAt m fi pc]
    cleanBanks banks fi pc =
      let live = liveSet fi pc
          kept = Map.filterWithKey (\k _ -> Map.member k live) banks
       in (kept, Map.size banks - Map.size kept)
    cleanAct act pc =
      let (banks, n) = cleanBanks (actR act) (actFun act) pc
       in (act { actR = banks }, n)
    cleanFrames frs n0 = go frs [] n0
    go [] acc n = (reverse acc, n)
    go (fr : rest) acc n = case fr of
      RetFrame rd ->
        let (act2, n1) = cleanAct (rdAct rd) (rdResume rd)
         in go rest (RetFrame rd { rdAct = act2 } : acc) (n + n1)
      EnterFrame saved dst ->
        let (act2, n1) = cleanAct saved (actPC saved)
         in go rest (EnterFrame act2 dst : acc) (n + n1)
      CatchFrame saved h ->
        let (act2, n1) = cleanAct saved h
         in go rest (CatchFrame act2 h : acc) (n + n1)
      _ -> go rest (fr : acc) n

-- ---------------------------------------------------------------------------
-- Entry points
-- ---------------------------------------------------------------------------

-- | Build the initial machine for a module-local entry function.
initMachine
  :: Config -> (String, String) -> String -> [InterpValue] -> Either InterpError Machine
initMachine cfg (unit, modul) name args = do
  mdl <- maybe (Left (UnknownFunction unit modul 0)) Right
    (Map.lookup (unit, modul) (cfgModules cfg))
  (fi, fun) <- findFun mdl
  checkEntryArity fun
  let (ws, rs) = splitBanks args
  checkPayload fun (length ws) (length rs)
  let live = Map.fromList (modLive mdl)
      act = Activation unit modul fi 0 (banks ws) (banks rs) [] []
  Right Machine
    { mAct = act
    , mStack = []
    , mHeap = Map.empty
    , mNext = 0
    , mCafs = Map.empty
    , mMask = MaskNone
    , mFuel = cfgFuel cfg
    , mMaxDepth = 0
    , mLive = live
    , mCfg = cfg
    }
  where
    findFun mdl =
      case [ (fi, f) | (fi, f) <- zip [0 ..] (modFuns mdl), funName f == name ] of
        [] -> Left (UnknownFunction unit modul 0)
        ((fi, f) : _) -> Right (fi, f)
    checkEntryArity fun
      | length args == appArity (funArity fun) = Right ()
      | otherwise =
          Left (ArityMismatch ("entry " ++ name ++ ": want " ++ show (appArity (funArity fun))
            ++ " logical args, got " ++ show (length args)))
    splitBanks = foldr push ([], [])
      where
        push (IW w) (wacc, racc) = (w : wacc, racc)
        push (IR v) (wacc, racc) = (wacc, v : racc)
    banks xs = Map.fromList (zip [0 ..] xs)
    checkPayload fun nw nr
      | nw == scalarPayloadCount (funArity fun)
      , nr == refPayloadCount (funArity fun) = Right ()
      | otherwise =
          Left (ArityMismatch ("entry " ++ name ++ ": payload mismatch"))

-- | Single trampoline step. The exported stepping primitive behind
-- 'runFunction': debuggers and safepoint walks drive the machine
-- through this function, never through host recursion.
stepMachine :: Machine -> Outcome
stepMachine m
  | mFuel m <= 0 = OFail OutOfFuel
  | otherwise = case currentModule m (mAct m) of
      Left err -> OFail err
      Right mdl -> case currentFun mdl (mAct m) of
        Left err -> OFail err
        Right fun -> case codeAt fun (actPC (mAct m)) of
          Left err -> OFail err
          Right instr ->
            execInstr (m { mFuel = mFuel m - 1 }) mdl fun (length (funCode fun)) instr

-- | Run to completion. The loop is tail-recursive over explicit
-- states: host frame depth stays O(1) regardless of interpreted
-- tail-call or join-loop depth.
runFunction
  :: Config -> (String, String) -> String -> [InterpValue] -> Either InterpError InterpValue
runFunction cfg modName name args = fmap fst (runDispatch cfg modName name args)

-- | Run to completion, also reporting the maximum continuation-stack
-- depth observed. Evidence for the O(1) frame-depth obligation:
-- tail-call and join loops must not grow this number with iteration
-- count.
runFunctionTrace
  :: Config -> (String, String) -> String -> [InterpValue]
  -> Either InterpError (InterpValue, Int)
runFunctionTrace = runDispatch

-- Note [Fused Prim Branch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- The PureTH splice loop spends its steps on @Prim@ arith/compare
-- immediately followed by @BrCond@. 'runDispatch' therefore fetches
-- through a per-function 'dispatchTable' cache (built once per
-- function, keyed by @(unit, module, fun)@) instead of the linear
-- 'atIdx' walk per step, and executes a fusible @Prim@ + @BrCond@
-- adjacent pair as one superinstruction charging two fuel units
-- (one per original instruction, so @OutOfFuel@ timing is unchanged;
-- with fewer than two fuel units left the pair falls back to single
-- stepping). Fusion is observationally identical to the two steps:
-- inputs are evaluated against the pre-instruction banks, the single
-- @ResW@ output is installed before the branch test reads it, a taken
-- branch bounds-checks exactly like 'relJump', and a not-taken branch
-- advances to @pc+2@ which the next fetch refuses with 'BadPC' if it
-- fell off the end. Structurally unfusible pairs (non-@ResW@ or
-- multi-output sites, signed quot/rem/shift, floating lanes) fall
-- back to the legacy single-step path with identical errors.
runDispatch
  :: Config -> (String, String) -> String -> [InterpValue]
  -> Either InterpError (InterpValue, Int)
runDispatch cfg modName name args =
  initMachine cfg modName name args >>= go Map.empty
  where
    go !cache !m = case stepFused cache m of
      (OFinish v, _) -> Right (v, mMaxDepth m)
      (OFail err, _) -> Left err
      (OCont m', cache') ->
        let depth = length (mStack m')
         in go cache' (m' { mMaxDepth = max (mMaxDepth m') depth })

-- | One compact-dispatch step: indexed fetch plus optional
-- @Prim@+@BrCond@ fusion. Returns the (possibly extended) cache.
stepFused :: Map.Map (String, String, Word32) (IM.IntMap Instr)
          -> Machine -> (Outcome, Map.Map (String, String, Word32) (IM.IntMap Instr))
stepFused cache m
  | mFuel m <= 0 = (OFail OutOfFuel, cache)
  | otherwise = case currentModule m (mAct m) of
      Left err -> (OFail err, cache)
      Right mdl -> case currentFun mdl (mAct m) of
        Left err -> (OFail err, cache)
        Right fun ->
          let key = (actUnit (mAct m), actModule (mAct m), actFun (mAct m))
              (tbl, cache') = case Map.lookup key cache of
                Just t -> (t, cache)
                Nothing ->
                  let t = dispatchTable (funCode fun)
                   in (t, Map.insert key t cache)
              pc = actPC (mAct m)
              codeLen = IM.size tbl
          in case IM.lookup pc tbl of
            Nothing -> (OFail (BadPC pc), cache')
            Just instr@(Prim s)
              | mFuel m >= 2 ->
                  case IM.lookup (pc + 1) tbl of
                    Just (BrCond test scrut disp) ->
                      case execFusedPrimBr s test scrut disp m mdl fun codeLen of
                        Just out -> (out, cache')
                        Nothing -> single cache' m mdl fun codeLen instr
                    _ -> single cache' m mdl fun codeLen instr
              | otherwise -> single cache' m mdl fun codeLen instr
            Just instr -> single cache' m mdl fun codeLen instr
  where
    single c m' mdl fun codeLen instr =
      (execInstr (m' { mFuel = mFuel m' - 1 }) mdl fun codeLen instr, c)

-- | Indexed instruction fetch for compact branch dispatch: @O(log n)@
-- per step after one @O(n)@ build, replacing the per-step linear
-- 'atIdx' walk over @funCode@.
dispatchTable :: [Instr] -> IM.IntMap Instr
dispatchTable code = IM.fromList (zip [0 ..] code)

-- | Bounds-checked relative branch target. Refuses negative
-- (underflow) and @>= codeLen@ targets deterministically as 'BadPC'
-- of the computed target, exactly like the legacy 'jumpTo' check.
relTarget :: Int -> Int -> Int -> Either InterpError Int
relTarget codeLen pc disp =
  let target = pc + 1 + disp
   in if target < 0 || target >= codeLen then Left (BadPC target) else Right target

-- | Fused @Prim@ (single @ResW@ output) + @BrCond@ superinstruction.
-- 'Nothing' means structurally unfusible: the caller single-steps the
-- @Prim@, which reproduces every legacy error (uninitialized input,
-- void input, output-count mismatch) unchanged.
execFusedPrimBr :: Word32 -> CondTest -> RegW -> Int
                -> Machine -> BcoV2Module -> BcoV2Fun -> Int -> Maybe Outcome
execFusedPrimBr s test scrut disp m mdl fun codeLen = do
  site <- atWord (funPrimSites fun) s
  outs <- case psOuts site of
    [ResW r] -> Just r
    _ -> Nothing
  vals <- case mapM (evalPrimHole (mAct m)) (psIns site) of
    Right vs -> Just vs
    Left _ -> Nothing
  w <- case fusedPrimW (psPrim site) vals of
    Just (Right [x]) -> Just x
    _ -> Nothing
  let act = mAct m
      act' = act { actW = Map.insert (regKey (regW outs)) w (actW act) }
  scrutVal <- case Map.lookup (regKey (regW scrut)) (actW act') of
    Just v -> Just v
    Nothing -> Nothing
  -- Displacement is relative to the 'BrCond' at @pc+1@, exactly as
  -- when it executes standalone in the following step.
  pure $
    if (scrutVal == 0) == (test == CondZero)
      then case relTarget codeLen (actPC act + 1) disp of
             Left err -> OFail err
             Right target ->
               OCont (charged m)
                 { mAct = act' { actPC = target } }
      else OCont (charged m) { mAct = act' { actPC = actPC act + 2 } }
  where
    charged m' = m' { mFuel = mFuel m' - 2 }
    evalPrimHole act op = do
      mv <- evalOperand (modConsts mdl) act op
      maybe (Left (PrimError "void prim input")) Right mv

-- ---------------------------------------------------------------------------
-- Instruction execution
-- ---------------------------------------------------------------------------

liftM :: Either InterpError Machine -> Outcome
liftM = either OFail OCont

advance :: Machine -> Activation -> Outcome
advance m act = OCont m { mAct = act { actPC = actPC act + 1 } }

relJump :: Machine -> Activation -> Int -> Int -> Outcome
relJump m act disp codeLen = case relTarget codeLen (actPC act) disp of
  Left err -> OFail err
  Right target -> OCont m { mAct = act { actPC = target } }

execInstr :: Machine -> BcoV2Module -> BcoV2Fun -> Int -> Instr -> Outcome
execInstr m mdl fun codeLen instr = case instr of
  MovW dst src -> case Map.lookup (regKey (regW src)) (actW act) of
    Nothing -> OFail (TypeError ("uninitialized W" ++ show (regW src)))
    Just w -> advance m act { actW = Map.insert (regKey (regW dst)) w (actW act) }
  ConstW dst c -> case poolValue (modConsts mdl) c of
    Left err -> OFail err
    Right (IW w) -> advance m act { actW = Map.insert (regKey (regW dst)) w (actW act) }
    Right v -> OFail (TypeError ("ConstW of reference: " ++ renderValue v))
  MovR dst src -> case Map.lookup (regKey (regR src)) (actR act) of
    Nothing -> OFail (TypeError ("uninitialized R" ++ show (regR src)))
    Just v -> advance m act { actR = Map.insert (regKey (regR dst)) v (actR act) }
  ConstR dst c -> case poolValue (modConsts mdl) c of
    Left err -> OFail err
    Right (IR v) -> advance m act { actR = Map.insert (regKey (regR dst)) v (actR act) }
    Right (IW w) ->
      advance m act { actR = Map.insert (regKey (regR dst)) (RInt (toInteger w)) (actR act) }
  LoadEnvW dst i -> case atIdx (actEnvW act) (fromIntegral i) of
    Nothing -> OFail (EnvError ("scalar env index out of range: " ++ show i))
    Just w -> advance m act { actW = Map.insert (regKey (regW dst)) w (actW act) }
  LoadEnvR dst i -> case atIdx (actEnvR act) (fromIntegral i) of
    Nothing -> OFail (EnvError ("reference env index out of range: " ++ show i))
    Just (IR v) -> advance m act { actR = Map.insert (regKey (regR dst)) v (actR act) }
    Just v -> OFail (TypeError ("scalar env value in R position: " ++ renderValue v))
  AllocCon s -> allocCon s m mdl fun
  LoadFieldW dst src fld -> case Map.lookup (regKey (regR src)) (actR act) of
    Just (RCon _ fields) -> case atIdx fields (fromIntegral fld) of
      Just (IW w) ->
        advance m act { actW = Map.insert (regKey (regW dst)) w (actW act) }
      Just v -> OFail (FieldError ("reference field in W position: " ++ renderValue v))
      Nothing -> OFail (FieldError ("field index out of range: " ++ show fld))
    Just v -> OFail (FieldError ("load field of non-constructor: " ++ renderRef v))
    Nothing -> OFail (TypeError ("uninitialized R" ++ show (regR src)))
  LoadFieldR dst src fld -> case Map.lookup (regKey (regR src)) (actR act) of
    Just (RCon _ fields) -> case atIdx fields (fromIntegral fld) of
      Just (IR v) ->
        advance m act { actR = Map.insert (regKey (regR dst)) v (actR act) }
      Just v -> OFail (FieldError ("scalar field in R position: " ++ renderValue v))
      Nothing -> OFail (FieldError ("field index out of range: " ++ show fld))
    Just v -> OFail (FieldError ("load field of non-constructor: " ++ renderRef v))
    Nothing -> OFail (TypeError ("uninitialized R" ++ show (regR src)))
  Tag dst src -> case Map.lookup (regKey (regR src)) (actR act) of
    Just (RCon desc _) ->
      advance m act { actW = Map.insert (regKey (regW dst)) (fromIntegral (conTag desc)) (actW act) }
    Just v -> OFail (TagError ("tag of non-constructor: " ++ renderRef v))
    Nothing -> OFail (TypeError ("uninitialized R" ++ show (regR src)))
  AllocFun s -> allocFun s False m mdl fun
  AllocThunk s -> allocFun s True m mdl fun
  AllocRecGroup s -> allocRecGroup s m mdl fun
  Prim s -> execPrimSite s m mdl fun
  Jmp d -> relJump m act d codeLen
  BrCond test scrut d -> case Map.lookup (regKey (regW scrut)) (actW act) of
    Nothing -> OFail (TypeError ("uninitialized W" ++ show (regW scrut)))
    Just w
      | (w == 0) == (test == CondZero) -> relJump m act d codeLen
      | otherwise -> advance m act
  Switch s -> execSwitch s m mdl fun
  Enter r -> case Map.lookup (regKey (regR r)) (actR act) of
    Nothing -> OFail (TypeError ("uninitialized R" ++ show (regR r)))
    Just v -> enterClosure m act r v
  CallKnown s -> execCallSite s False False m mdl fun
  Apply s -> execCallSite s True False m mdl fun
  TailCallKnown s -> execCallSite s False True m mdl fun
  TailApply s -> execCallSite s True True m mdl fun
  Return s -> case atWord (funReturns fun) s of
    Nothing -> OFail (CallError ("return site out of range: " ++ show s))
    Just site -> case evalArgs (retArgs site) of
      Left err -> OFail err
      Right vals -> returnValue m vals
  ForeignCall s -> execForeign s m mdl fun
  Poll ->
    let (m', _) = collectGarbage m
     in advance m' (mAct m')
  Break -> case breakOccAt of
    occ | cfgBreakAsError (mCfg m) -> OFail (BreakHit occ)
        | otherwise -> advance m act
  where
    act = mAct m
    pool = modConsts mdl
    evalArgs ops = do
      mvs <- mapM (evalOperand pool act) ops
      mapM_ requireValue mvs
      Right [v | Just v <- mvs]
    requireValue Nothing = Left (CallError "void argument where a value is required")
    requireValue (Just _) = Right ()
    breakOccAt =
      case [occ | (fi, entries) <- modDebug mdl, fi == actFun act
                , (pc, info) <- entries, pc == actPC act, let occ = breakOcc info] of
        (occ : _) -> occ
        [] -> "unknown"

-- | Constructor allocation: arguments are evaluated against the old
-- banks first (parallel-copy: sources stay rooted until every field
-- is installed), then the reference is published whole.
allocCon :: Word32 -> Machine -> BcoV2Module -> BcoV2Fun -> Outcome
allocCon s m mdl fun = liftM $ do
  let act = mAct m
  site <- maybe (Left (CallError ("constructor site out of range: " ++ show s))) Right
    (atWord (funConSites fun) s)
  mvs <- mapM (evalOperand (modConsts mdl) act) (csConArgs site)
  vals <- mapM requireConArg mvs
  let fields = conFields (csCon site)
  if length vals /= length fields
    then Left (ConError "constructor argument count does not match field layout")
    else do
      mapM_ checkField (zip fields vals)
      let act' = act { actR = Map.insert (regKey (regR (csDst site)))
                        (RCon (csCon site) vals) (actR act) }
      Right m { mAct = act' { actPC = actPC act' + 1 } }
  where
    requireConArg Nothing = Left (ConError "void constructor argument")
    requireConArg (Just v) = Right v
    checkField (FW _, IW _) = Right ()
    checkField (FR _, IR _) = Right ()
    checkField (fl, v) =
      Left (ConError ("constructor bank mismatch: " ++ show fl ++ " <- " ++ renderValue v))

-- | Closure/thunk allocation. Plain functions evaluate the
-- environment first and publish the whole value (parallel-copy).
-- 'AllocThunk' additionally pre-binds the destination register to the
-- fresh suspension before evaluating the environment, which is the
-- reference knot-tying rule enabling self-referential (recursive)
-- thunks; sibling recursion uses 'AllocRecGroup'. Capture-free
-- updatable module-local thunks (top-level CAFs) share one heap
-- address per @(unit, module, worker)@ in 'mCafs': re-allocation
-- reuses the existing address without touching 'mNext' or the heap,
-- so 'bad = bad' re-enters 'Busy' and shared thunks memoize.
allocFun :: Word32 -> Bool -> Machine -> BcoV2Module -> BcoV2Fun -> Outcome
allocFun s isThunk m mdl fun = liftM $ do
  let act = mAct m
  site <- maybe (Left (ClosureError ("closure site out of range: " ++ show s))) Right
    (atWord (funClosureSites fun) s)
  let desc = clsDesc site
      pool = modConsts mdl
      -- CAF key for a capture-free updatable module-local suspension.
      -- 'Nothing' allocates fresh (functions, single-entry thunks,
      -- captures, and cross-module imports never share).
      cafReuse = case cloEntry desc of
        LocalFun fi
          | isThunk
          , cloUpdate desc == Updatable
          , null (clsEnvArgs site)
          , null (envScalars (cloEnv desc))
          , null (envRefs (cloEnv desc)) ->
              Just (actUnit act, actModule act, fi)
        _ -> Nothing
  whenThunkChecks desc
  if isThunk
    then case cafReuse >>= (`Map.lookup` mCafs m) of
      Just addr -> do
        let act' = act { actR = Map.insert (regKey (regR (clsDst site))) (RThunk addr) (actR act)
                       , actPC = actPC act + 1 }
        Right m { mAct = act' }
      Nothing -> do
        let addr = mNext m
            prebound = act { actR = Map.insert (regKey (regR (clsDst site))) (RThunk addr) (actR act) }
        (envW', envR') <- closureEnv pool prebound (clsEnvArgs site) (cloEnv desc)
        let cv' = ClosureVal desc (actUnit act) (actModule act) envW' envR'
            act' = prebound { actPC = actPC prebound + 1 }
            cafs' = case cafReuse of
              Just key -> Map.insert key addr (mCafs m)
              Nothing -> mCafs m
        Right m { mAct = act', mHeap = Map.insert addr (Unevaluated cv') (mHeap m)
                , mNext = addr + 1, mCafs = cafs' }
    else do
      (envW, envR) <- closureEnv pool act (clsEnvArgs site) (cloEnv desc)
      let cv = ClosureVal desc (actUnit act) (actModule act) envW envR
          act' = act { actR = Map.insert (regKey (regR (clsDst site))) (RClos cv) (actR act)
                     , actPC = actPC act + 1 }
      Right m { mAct = act' }
  where
    whenThunkChecks desc
      | not isThunk = Right ()
      | cloUpdate desc == Reentrant =
          Left (ThunkError "reentrant closure cannot suspend: use AllocFun")
      | appArity (cloArity desc) /= 0 =
          Left (ThunkError "thunk entry takes no arguments")
      | otherwise = Right ()

-- | Environment capture against a layout: scalar and reference counts
-- must match exactly, with bank correspondence per argument.
closureEnv :: ConstPool -> Activation -> [Operand] -> EnvLayout
           -> Either InterpError ([Word64], [InterpValue])
closureEnv pool act ops layout = do
  mvs <- mapM (evalOperand pool act) ops
  vals <- mapM requireEnvArg mvs
  let ws = [w | IW w <- vals]
      rs = [v | v@(IR _) <- vals]
  if length ws == length (envScalars layout) && length rs == length (envRefs layout)
     && length vals == length ws + length rs
    then Right (ws, [v | v@(IR _) <- vals])
    else Left (ClosureError "environment bank does not match layout")
  where
    requireEnvArg Nothing = Left (ClosureError "void environment argument")
    requireEnvArg (Just v) = Right v

-- | Recursive group allocation with atomic publication: thunk members
-- are pre-bound to fresh addresses (backpatching: member environments
-- may reference thunk siblings), every environment is evaluated,
-- function values are built, and only then are thunk heaps filled and
-- references published. Environments referencing a function member's
-- own destination fail closed, since function values do not exist
-- until their environment is evaluated.
allocRecGroup :: Word32 -> Machine -> BcoV2Module -> BcoV2Fun -> Outcome
allocRecGroup s m mdl fun = liftM $ do
  let act = mAct m
  grp <- maybe (Left (ClosureError ("recursive group out of range: " ++ show s))) Right
    (atWord (funRecGroups fun) s)
  let members = rgMembers grp
      pool = modConsts mdl
  if null members
    then Left (ClosureError "empty recursive group")
    else do
      mapM_ checkThunkArity members
      let thunkKeys = [regKey (regR (clsDst site)) | site <- members, isThunkSite site]
          addrOf = Map.fromList (zip thunkKeys [mNext m ..])
          funDsts = [regKey (regR (clsDst site)) | site <- members, not (isThunkSite site)]
      mapM_ (checkRefs funDsts) members
      let prebound = Map.foldrWithKey bindThunk act addrOf
      envs <- mapM (memberEnv pool prebound) members
      fillGroup m prebound addrOf (zip members envs)
  where
    isThunkSite site = cloUpdate (clsDesc site) /= Reentrant
    checkThunkArity site
      | isThunkSite site && appArity (cloArity (clsDesc site)) /= 0 =
          Left (ThunkError "thunk entry takes no arguments")
      | otherwise = Right ()
    bindThunk key a bound =
      bound { actR = Map.insert key (RThunk a) (actR bound) }
    checkRefs funDsts site = mapM_ checkOp (clsEnvArgs site)
      where
        checkOp (OpR r)
          | regKey (regR r) `elem` funDsts =
              Left (ClosureError "recursive group: function member referenced before publication")
          | otherwise = Right ()
        checkOp _ = Right ()
    memberEnv pool prebound site = closureEnv pool prebound (clsEnvArgs site) (cloEnv (clsDesc site))
    fillGroup m0 prebound addrOf siteEnvs = do
      let funBinds = [(clsDst site, cv) | (site, (ws, rs)) <- siteEnvs
                                        , not (isThunkSite site)
                                        , let cv = ClosureVal (clsDesc site) (actUnit prebound)
                                                        (actModule prebound) ws rs]
          act1 = foldr (\(dst, cv) a -> a { actR = Map.insert (regKey (regR dst)) (RClos cv) (actR a) })
                       prebound funBinds
          thunkEnvs = [(key, site, ws, rs) | (site, (ws, rs)) <- siteEnvs
                                           , isThunkSite site
                                           , let key = regKey (regR (clsDst site))]
          heap1 = foldr insertThunk (mHeap m0) thunkEnvs
          insertThunk (key, site, ws, rs) h =
            case Map.lookup key addrOf of
              Just a -> Map.insert a (Unevaluated (ClosureVal (clsDesc site) (actUnit prebound)
                                                    (actModule prebound) ws rs)) h
              Nothing -> h
          act2 = act1 { actPC = actPC act1 + 1 }
      Right m0 { mAct = act2, mHeap = heap1, mNext = mNext m0 + Map.size addrOf }

-- ---------------------------------------------------------------------------
-- Result delivery (iterative over the explicit stack)
-- ---------------------------------------------------------------------------

-- | Deliver a result vector to the continuation on top of the stack.
-- The loop below is tail-recursive: popping any number of update,
-- handler, or mask frames never grows the host stack.
returnValue :: Machine -> [InterpValue] -> Outcome
returnValue m0 vals0 = go m0 vals0
  where
    go m vals = case mStack m of
      [] -> case vals of
        [v] -> OFinish v
        _ -> OFail (TopArityError ("top-level result vector of length " ++ show (length vals)))
      (fr : frs) -> case fr of
        RetFrame rd -> case writeResults (rdAct rd) (rdRes rd) vals of
          Left err -> OFail err
          Right act' -> OCont m { mAct = act' { actPC = rdResume rd }, mStack = frs }
        UpdateFrame addr mode tgt -> case vals of
          [v] -> case Map.lookup addr (mHeap m) of
            Just Busy ->
              let heap' = Map.insert addr (completeWith mode v) (mHeap m)
               in deliverTo (m { mHeap = heap', mStack = frs }) tgt vals
            _ -> OFail (ThunkError "update of non-suspended thunk")
          _ -> OFail (ThunkError "update with result vector")
        CatchFrame _ _ -> go (m { mStack = frs }) vals
        MaskFrame prior -> go (m { mStack = frs, mMask = prior }) vals
        -- The saved activation already points past the originating
        -- 'Enter' (see 'enterClosure'): resume it as-is, or the
        -- instruction after 'Enter' is skipped and its destination
        -- reads uninitialized.
        EnterFrame saved dst -> case vals of
          [IR v] ->
            let saved' = saved { actR = Map.insert (regKey (regR dst)) v (actR saved) }
             in OCont m { mAct = saved', mStack = frs }
          [v] -> OFail (TypeError ("enter returned scalar: " ++ renderValue v))
          _ -> OFail (CallError "enter with result vector")
        ApContFrame args tgt -> case vals of
          [v] -> applyValue (m { mStack = frs }) v args tgt
          _ -> OFail (CallError "apply continuation with result vector")
        OversatApFrame extra tgt -> case vals of
          [v] -> applyValue (m { mStack = frs }) v extra tgt
          _ -> OFail (CallError "oversaturation continuation with result vector")
    completeWith Updatable v = Done v
    completeWith SingleEntry _ = EnteredOnce
    completeWith Reentrant v = Done v

-- | Deliver a result vector to an explicit target by suspending it as
-- a frame and re-entering 'returnValue'.
deliverTo :: Machine -> RetTarget -> [InterpValue] -> Outcome
deliverTo m tgt vals = case frameTarget tgt of
  Just fr -> returnValue (m { mStack = fr : mStack m }) vals
  Nothing
    | null (mStack m) -> returnValue m vals
    | otherwise -> OFail (CallError "stale top-level target")

-- | Evaluate a lifted value to WHNF and continue. Thunks suspend via
-- 'UpdateFrame'; re-entering a 'Busy' thunk raises 'BlackholeError'
-- @"<<loop>>"@ (GIP 2.6); values are already WHNF.
enterClosure :: Machine -> Activation -> RegR -> RefVal -> Outcome
enterClosure m act dst ref = case ref of
  RThunk addr -> case Map.lookup addr (mHeap m) of
    Just (Unevaluated cv) -> case cloUpdate (cvDesc cv) of
      Reentrant -> OFail (ThunkError "reentrant suspension: allocate with AllocFun")
      mode ->
        let heap' = Map.insert addr Busy (mHeap m)
            resumed = act { actPC = actPC act + 1 }
            tgt = ToEnterReg resumed dst
         in setupEntry m heap' cv [] (UpdateFrame addr mode tgt : mStack m)
    Just Busy -> OFail (BlackholeError "<<loop>>")
    Just EnteredOnce -> OFail (ThunkError "single-entry thunk entered twice")
    Just (Done v) -> writeBack v
    Just (Failed e) -> OFail (Rethrown e)
    Nothing -> OFail (ThunkError ("unknown thunk address: " ++ show addr))
  _ -> advance m act
  where
    writeBack (IR v) =
      advance m act { actR = Map.insert (regKey (regR dst)) v (actR act) }
    writeBack v = OFail (TypeError ("enter returned scalar: " ++ renderValue v))

-- | Generic application: resolve the function value and apply it to
-- the argument vector under the given target, using the machine's own
-- stack as the base. PAP merging recurs in tail position over the
-- collected arguments.
applyValue :: Machine -> InterpValue -> [InterpValue] -> RetTarget -> Outcome
applyValue m func args tgt = case func of
  IR (RClos cv) -> applyClosure m cv [] args tgt
  IR (RPap cv collected) -> applyClosure m cv collected args tgt
  IR (RThunk addr) -> case Map.lookup addr (mHeap m) of
    Just (Unevaluated cv) -> case cloUpdate (cvDesc cv) of
      Reentrant -> OFail (ThunkError "reentrant suspension: allocate with AllocFun")
      mode ->
        let heap' = Map.insert addr Busy (mHeap m)
            fr = UpdateFrame addr mode (ToApplyFun args tgt)
         in setupEntry (m { mHeap = heap' }) heap' cv [] (fr : mStack m)
    Just (Done v) -> applyValue m v args tgt
    Just Busy -> OFail (BlackholeError "<<loop>>")
    Just EnteredOnce -> OFail (ThunkError "single-entry thunk entered twice")
    Just (Failed e) -> OFail (Rethrown e)
    Nothing -> OFail (ThunkError ("unknown thunk address: " ++ show addr))
  IR v -> OFail (CallError ("apply non-function value: " ++ renderRef v))
  IW w -> OFail (CallError ("apply scalar value: " ++ show w))

-- | Saturated, partial, and oversaturated application of a code value
-- (GIP 2.4): exact arity calls the entry, underapplication allocates
-- a PAP, and overapplication evaluates the taken prefix with an
-- 'ApContFrame' continuation for the leftovers.
applyClosure :: Machine -> ClosureVal -> [InterpValue] -> [InterpValue] -> RetTarget -> Outcome
applyClosure m cv collected args tgt = case compare (length inputs) targetArity of
  LT -> deliverTo m tgt [IR (RPap cv inputs)]
  EQ -> enterWith inputs tgt
  GT ->
    let (taken, extra) = splitAt targetArity inputs
     in enterWith taken (ToApplyFun extra tgt)
  where
    inputs = collected ++ args
    targetArity = appArity (cloArity (cvDesc cv))
    enterWith vals t = case frameTarget t of
      Just fr -> setupEntry m (mHeap m) cv vals (fr : mStack m)
      Nothing
        | null (mStack m) -> setupEntry m (mHeap m) cv vals []
        | otherwise -> OFail (CallError "stale top-level target")

-- | Install argument banks and enter a closure entry under a fully
-- specified stack. Entry code addresses resolve relative to the
-- closure's defining module; cross-module entries go through the
-- machine resolver (built from linked exports).
setupEntry :: Machine -> Map Addr ThunkState -> ClosureVal -> [InterpValue] -> [Frame] -> Outcome
setupEntry m heap cv vals newStack = case entryAddr of
    Left err -> OFail err
    Right (unit, modul, fi) -> case Map.lookup (unit, modul) (cfgModules (mCfg m)) of
      Nothing -> OFail (UnknownFunction unit modul fi)
      Just targetMod -> case atWord (modFuns targetMod) fi of
        Nothing -> OFail (UnknownFunction unit modul fi)
        Just targetFun
          | length (envScalars (funEnv targetFun)) == length (cvW cv)
          , length (envRefs (funEnv targetFun)) == length (cvR cv) ->
              let (ws, rs) = splitArgs vals
                  live = Map.fromList (modLive targetMod)
                  act = Activation unit modul fi 0 (Map.fromList (zip [0 ..] ws))
                          (Map.fromList (zip [0 ..] rs)) (cvW cv) (cvR cv)
               in OCont m { mAct = act, mStack = newStack, mHeap = heap, mLive = live }
          | otherwise -> OFail (EnvError "closure environment does not match entry layout")
  where
    entryAddr = case cloEntry (cvDesc cv) of
      LocalFun g -> Right (cvUnit cv, cvModule cv, g)
      ImportFun i -> resolveImport (cvUnit cv) (cvModule cv) i
    resolveImport unit modul i = do
      mdl <- maybe (Left (UnknownFunction unit modul 0)) Right
        (Map.lookup (unit, modul) (cfgModules (mCfg m)))
      imp <- maybe (Left (UnknownImport unit modul ("#" ++ show i))) Right
        (atWord (modImports mdl) i)
      -- The import linked (it is listed with a proper name) but the
      -- configuration provides no implementation: a capability gap
      -- outside the reference profile, failing closed as 'PrimError'.
      -- Only dangling references stay 'UnknownImport'.
      maybe (Left (PrimError ("unimplemented import: " ++ impUnit imp ++ "." ++ impModule imp ++ "." ++ impName imp))) Right
        ((cfgResolve (mCfg m)) (impUnit imp, impModule imp, impName imp))

-- | Split call arguments into scalar and reference banks in order.
splitArgs :: [InterpValue] -> ([Word64], [RefVal])
splitArgs = foldr push ([], [])
  where
    push (IW w) (ws, rs) = (w : ws, rs)
    push (IR v) (ws, rs) = (ws, v : rs)

-- ---------------------------------------------------------------------------
-- Call sites, tail calls, and the current continuation
-- ---------------------------------------------------------------------------

resolveFunRef :: Machine -> Activation -> FunRef -> Either InterpError (String, String, Word32)
resolveFunRef m act fr = case fr of
  LocalFun g -> Right (actUnit act, actModule act, g)
  ImportFun i -> do
    mdl <- maybe (Left (UnknownFunction (actUnit act) (actModule act) 0)) Right
      (Map.lookup (actUnit act, actModule act) (cfgModules (mCfg m)))
    imp <- maybe (Left (UnknownImport (actUnit act) (actModule act) ("#" ++ show i))) Right
      (atWord (modImports mdl) i)
    -- Listed but unimplemented: capability gap, fail closed ('PrimError').
    maybe (Left (PrimError ("unimplemented import: " ++ impUnit imp ++ "." ++ impModule imp ++ "." ++ impName imp))) Right
      ((cfgResolve (mCfg m)) (impUnit imp, impModule imp, impName imp))

-- | Tail-call target scan: the incoming continuation below any
-- discarded update, handler, or mask frames. Discarded busy thunks
-- fail visibly so later entries re-raise instead of blackholing.
-- The scan is tail-recursive over the explicit stack.
currentTarget :: Machine -> (RetTarget, [Frame], Map Addr ThunkState)
currentTarget m = scan (mStack m) (mHeap m)
  where
    scan [] heap = (ToTop, [], heap)
    scan (fr : frs) heap = case fr of
      RetFrame rd -> (ToCaller rd, frs, heap)
      ApContFrame args tgt -> (ToApplyFun args tgt, frs, heap)
      OversatApFrame extra tgt -> (ToApplyFun extra tgt, frs, heap)
      EnterFrame saved dst -> (ToEnterReg saved dst, frs, heap)
      UpdateFrame addr _ _ -> scan frs (discard addr heap)
      CatchFrame _ _ -> scan frs heap
      MaskFrame _ -> scan frs heap
    discard addr heap = case Map.lookup addr heap of
      Just Busy -> Map.insert addr (Failed "discarded by tail call") heap
      _ -> heap

execCallSite :: Word32 -> Bool -> Bool -> Machine -> BcoV2Module -> BcoV2Fun -> Outcome
execCallSite s isApply isTail m mdl fun = case liftArgs of
  Left err -> OFail err
  Right (m', tgt, funcVal, vals) -> case funcVal of
    UseClosure cv -> applyClosure m' cv [] vals tgt
    UseValue fv -> applyValue m' fv vals tgt
  where
    liftArgs = do
      let act = mAct m
      site <- maybe (Left (CallError ("call site out of range: " ++ show s))) Right
        (atWord (funCallSites fun) s)
      checkTargetKind site
      mvs <- mapM (evalOperand (modConsts mdl) act) (csArgs site)
      vals <- mapM requireCallArg mvs
      checkArity site vals
      checkShape site
      funcVal <- resolveTarget site
      let (tgt, rest, heap') =
            if isTail
              then currentTarget m
              else (ToCaller (RetData act (actPC act + 1) (csResults site)), mStack m, mHeap m)
          m' = m { mStack = rest, mHeap = heap' }
      Right (m', tgt, funcVal, vals)
    checkTargetKind site = case (isApply, csTarget site) of
      (False, KnownTarget _) -> Right ()
      (True, UnknownTarget _) -> Right ()
      _ -> Left (CallError "call instruction targets incompatible call site")
    requireCallArg Nothing = Left (CallError "call argument count mismatch")
    requireCallArg (Just v) = Right v
    checkArity site vals = do
      let wantApp = appArity (csArity site)
          (ws, rs) = splitArgs vals
      if length (csArgs site) /= wantApp
        then Left (CallError "call site operand count disagrees with site arity")
        else if length ws /= scalarPayloadCount (csArity site)
                || length rs /= refPayloadCount (csArity site)
          then Left (CallError "call payload does not match site arity")
          else Right ()
    checkShape site
      | isTail =
          if null (csResults site) then Right ()
          else Left (CallError "tail call carries results")
      | length (csResults site)
          == resultScalarCount (csShape site) + resultRefCount (csShape site) = Right ()
      | otherwise = Left (CallError "call result count does not match result shape")
    resolveTarget site = case csTarget site of
      KnownTarget fr -> do
        (unit, modul, fi) <- resolveFunRef m (mAct m) fr
        targetMod <- maybe (Left (UnknownFunction unit modul fi)) Right
          (Map.lookup (unit, modul) (cfgModules (mCfg m)))
        targetFun <- maybe (Left (UnknownFunction unit modul fi)) Right
          (atWord (modFuns targetMod) fi)
        if null (envScalars (funEnv targetFun)) && null (envRefs (funEnv targetFun))
          then let desc = ClosureDesc (LocalFun fi) (EnvLayout [] []) (funArity targetFun) Reentrant
                in Right (UseClosure (ClosureVal desc unit modul [] []))
          else Left (CallError "known call to nested entry without environment")
      UnknownTarget r -> do
        v <- maybe (Left (TypeError ("uninitialized R" ++ show (regR r)))) Right
          (Map.lookup (regKey (regR r)) (actR (mAct m)))
        Right (UseValue (IR v))

-- | Resolved call function: a known entry (applied directly) or a
-- runtime value (applied generically).
data CallFunc
  = UseClosure !ClosureVal
  | UseValue !InterpValue
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Primitive sites (GIP 3.3): control effects plus typed word arithmetic
-- ---------------------------------------------------------------------------

execPrimSite :: Word32 -> Machine -> BcoV2Module -> BcoV2Fun -> Outcome
execPrimSite s m mdl fun = case liftSite of
  Left err -> OFail err
  Right (site, mvs) -> case primFamily (psPrim site) of
    PRaise -> throwOutcome m (psPrim site) mvs
    PCatch -> liftM (execCatch m (psPrim site) mvs)
    POther _ -> liftM (execMask m (psPrim site) mvs)
    PByteArray -> OFail (PrimError "bytearray prims are not in the reference profile")
    PMutVar -> OFail (PrimError "mutvar prims are not in the reference profile")
    _ -> liftM $ do
      outs <- case fusedPrimW (psPrim site) mvs of
                Just r -> r
                Nothing -> execPrim (psPrim site) mvs
      if length outs /= length (psOuts site)
        then Left (PrimError "prim output count does not match site")
        else do
          let paired = zip (psOuts site) outs
          act' <- foldr step (Right (mAct m)) paired
          Right m { mAct = act' { actPC = actPC act' + 1 } }
  where
    liftSite = do
      site <- maybe (Left (PrimError ("prim site out of range: " ++ show s))) Right
        (atWord (funPrimSites fun) s)
      mvs <- mapM (evalPrimArg (mAct m)) (psIns site)
      Right (site, mvs)
    evalPrimArg act op = do
      mv <- evalOperand (modConsts mdl) act op
      maybe (Left (PrimError "void prim input")) Right mv
    step (ResW r, w) acc = do
      a <- acc
      Right a { actW = Map.insert (regKey (regW r)) w (actW a) }
    step (ResR r, w) acc = do
      a <- acc
      Right a { actR = Map.insert (regKey (regR r)) (RInt (toInteger w)) (actR a) }

-- | Synchronous raise: unwind to the nearest 'CatchFrame', failing
-- busy thunks on the way so re-entry re-raises instead of hanging.
-- With no handler in scope the throw finishes as 'UncaughtException'.
throwOutcome :: Machine -> PrimDesc -> [InterpValue] -> Outcome
throwOutcome m desc mvs
  | primOp desc /= "throw" = OFail (PrimError ("unknown raise op: " ++ primOp desc))
  | otherwise = case mvs of
      [ex] -> finishThrow m (throwUnwind m ex) ex
      _ -> OFail (PrimError "throw takes one argument")

-- | Finish a throw: 'throwUnwind' leaves an empty stack with an
-- unchanged activation when no handler exists; surface that as
-- 'UncaughtException' instead of continuing into unrelated code.
finishThrow :: Machine -> Machine -> InterpValue -> Outcome
finishThrow before after ex
  | null (mStack after) && mAct before == mAct after = OFail (UncaughtException ex)
  | otherwise = OCont after

-- | Synchronous throw delivery. Only 'CatchFrame' handles; update
-- frames fail, everything else is discarded. Tail-recursive over the
-- explicit stack.
throwUnwind :: Machine -> InterpValue -> Machine
throwUnwind m0 ex = go m0
  where
    go m = case mStack m of
      [] -> m
      (fr : frs) -> case fr of
        CatchFrame saved h ->
          m { mAct = (saved { actR = Map.insert 0 exRef (actR saved), actPC = h })
            , mStack = frs }
        UpdateFrame addr _ _ ->
          go (m { mStack = frs, mHeap = failBusy addr (mHeap m) })
        _ -> go (m { mStack = frs })
    exRef = case ex of
      IR v -> v
      IW w -> RInt (toInteger w)
    failBusy addr heap = case Map.lookup addr heap of
      Just Busy -> Map.insert addr (Failed (renderValue ex)) heap
      _ -> heap

-- | Handler push/pop sites. The handler PC arrives as a scalar
-- (usually a pooled 'CWord'); the exception value is installed in
-- @R0@ on delivery. Only synchronous delivery is modeled: masking
-- gates foreign classification, never sync throw delivery.
execCatch :: Machine -> PrimDesc -> [InterpValue] -> Either InterpError Machine
execCatch m desc mvs = case primOp desc of
  "pushHandler" -> case mvs of
    [IW pc]
      | pc < fromIntegral (maxBound :: Int) ->
          let h = fromIntegral pc
              act' = (mAct m) { actPC = actPC (mAct m) + 1 }
           in Right m { mAct = act'
                      , mStack = CatchFrame (mAct m) h : mStack m }
    _ -> Left (CatchError "pushHandler takes one PC argument")
  "popHandler" -> case (mvs, mStack m) of
    ([], CatchFrame _ _ : frs) ->
      Right m { mAct = (mAct m) { actPC = actPC (mAct m) + 1 }, mStack = frs }
    ([], _) -> Left (CatchError "popHandler without handler frame")
    _ -> Left (CatchError "popHandler takes no arguments")
  _ -> Left (PrimError ("unknown catch op: " ++ primOp desc))

-- | Masking sites. Mask state is advisory for synchronous execution
-- (sync throws always deliver) and gates foreign-call
-- classification at the boundary.
execMask :: Machine -> PrimDesc -> [InterpValue] -> Either InterpError Machine
execMask m desc mvs = case (primOp desc, mvs) of
  ("maskUnint", []) ->
    Right (pushMask MaskUnint)
  ("maskInt", []) ->
    Right (pushMask MaskInt)
  ("unmask", []) -> case mStack m of
    (MaskFrame prior : frs) ->
      Right m { mAct = (mAct m) { actPC = actPC (mAct m) + 1 }, mStack = frs, mMask = prior }
    _ -> Left (MaskError "unmask without mask frame")
  _ -> Left (PrimError ("unknown mask op: " ++ primOp desc))
  where
    pushMask next =
      m { mAct = (mAct m) { actPC = actPC (mAct m) + 1 }
        , mStack = MaskFrame (mMask m) : mStack m
        , mMask = next
        }

-- | Switch over a scalar scrutinee with absolute PC targets. No
-- match and no default fails closed.
execSwitch :: Word32 -> Machine -> BcoV2Module -> BcoV2Fun -> Outcome
execSwitch s m _mdl fun = liftM $ do
  let act = mAct m
  site <- maybe (Left (SwitchError ("switch site out of range: " ++ show s))) Right
    (atWord (funSwitches fun) s)
  scrut <- maybe (Left (TypeError "uninitialized switch scrutinee")) Right
    (Map.lookup (regKey (regW (swScrut site))) (actW act))
  case lookup scrut (swAlts site) of
    Just target -> checkTarget target
    Nothing -> case swDefault site of
      Just target -> checkTarget target
      Nothing -> Left (SwitchError ("no alternative for " ++ show scrut))
  where
    checkTarget target = do
      let n = length (funCode fun)
      if target < 0 || target >= n
        then Left (SwitchError ("switch target out of range: " ++ show target))
        else Right m { mAct = (mAct m) { actPC = target } }

-- | Foreign calls through the isolated host table. Unknown names,
-- arity mismatches, and result-count mismatches fail closed; the
-- interpreter never calls host code except through 'cfgForeign'.
execForeign :: Word32 -> Machine -> BcoV2Module -> BcoV2Fun -> Outcome
execForeign s m mdl fun = liftM $ do
  let act = mAct m
  site <- maybe (Left (ForeignError ("foreign site out of range: " ++ show s))) Right
    (atWord (funForeignSites fun) s)
  let desc = fsDesc site
  impl <- maybe (Left (ForeignError ("unknown foreign: " ++ forName desc))) Right
    (Map.lookup (forName desc) (cfgForeign (mCfg m)))
  mvs <- mapM (evalForeignArg act) (fsArgs site)
  if length mvs /= length (forArgs desc)
    then Left (ForeignError ("foreign argument count mismatch: " ++ forName desc))
    else do
      outs <- impl mvs
      if length outs /= length (forResults desc)
        then Left (ForeignError ("foreign result count mismatch: " ++ forName desc))
        else do
          act' <- writeResults act (fsResults site) outs
          Right m { mAct = act' { actPC = actPC act' + 1 } }
  where
    evalForeignArg act op = do
      mv <- evalOperand (modConsts mdl) act op
      maybe (Left (ForeignError "void foreign argument")) Right mv

-- ---------------------------------------------------------------------------
-- Typed word arithmetic (GIP 3.3 generic PRIM descriptor)
-- ---------------------------------------------------------------------------

maskFor :: ScalarRep -> Either InterpError Word64
maskFor rep = case rep of
  SVoid -> Left (PrimError "void prim lane")
  SInt8 -> Right 0xFF
  SInt16 -> Right 0xFFFF
  SInt32 -> Right 0xFFFFFFFF
  SWord8 -> Right 0xFF
  SWord16 -> Right 0xFFFF
  SWord32 -> Right 0xFFFFFFFF
  SFloat -> Right 0xFFFFFFFF
  _ -> Right maxBound

bitWidth :: ScalarRep -> Either InterpError Int
bitWidth rep = case rep of
  SInt8 -> Right 8
  SWord8 -> Right 8
  SInt16 -> Right 16
  SWord16 -> Right 16
  SInt32 -> Right 32
  SWord32 -> Right 32
  SFloat -> Right 32
  SVoid -> Left (PrimError "void prim lane")
  _ -> Right 64

isSignedLane :: PrimFamily -> Bool
isSignedLane PInt = True
isSignedLane _ = False

toSigned :: ScalarRep -> Word64 -> Either InterpError Integer
toSigned rep w = do
  n <- bitWidth rep
  mask <- maskFor rep
  let v = toInteger w .&. toInteger mask
  Right (if v >= 2 ^ (n - 1) then v - 2 ^ n else v)

-- | Fused stack-arith/compare fast path over raw 'Word64' lanes
-- (See Note [Fused Prim Branch]). 'Nothing' declines fusion (signed
-- quot\/rem\/shr, floating lanes, arity mismatches, unknown ops) and
-- the caller falls back to 'execPrim', whose errors are reproduced
-- unchanged. Covered ops agree with 'execPrim' exactly: masking with
-- the lane mask is the @mod 2^n@ wrap of the legacy 'Integer' path
-- (for @n = 64@ the mask is 'maxBound' and 'Word64' overflow wraps),
-- and unsigned quot\/rem by zero fail with the same 'PrimError'.
fusedPrimW :: PrimDesc -> [InterpValue] -> Maybe (Either InterpError [Word64])
fusedPrimW desc mvs = do
  mask <- either (const Nothing) Just (maskFor (primWidth desc))
  ws <- either (const Nothing) Just (mapM asWord mvs)
  let fam = primFamily desc
      op = primOp desc
      signed = isSignedLane fam
      cmp1 r = Just (Right [bool r])
      bool True = 1 :: Word64
      bool False = 0
  case (fam, op, ws) of
    (f, o, [a, b])
      | (f == PInt || f == PWord || f == PNarrow) && not (signed && o `elem` cmpOps) ->
          case o of
            "add" -> bin ((a + b) .&. mask)
            "sub" -> bin ((a - b) .&. mask)
            "mul" -> bin ((a * b) .&. mask)
            "and" -> bin (a .&. b .&. mask)
            "or" -> bin ((a .|. b) .&. mask)
            "xor" -> bin ((a `xor` b) .&. mask)
            "shl" -> bin (shiftMasked mask a (toInteger b))
            "shr" | not signed ->
              bin (((if b >= 64 then 0 else a `shiftR` fromIntegral b)) .&. mask)
            "quot" | not signed -> quotRemW "quot by zero" (a `quot` b)
            "rem" | not signed -> quotRemW "rem by zero" (a `rem` b)
            -- Unsigned compares only (guard excludes signed): legacy
            -- 'compareOp' with signed=False compares raw words.
            "eq" -> cmp1 (a == b)
            "ne" -> cmp1 (a /= b)
            "lt" -> cmp1 (a < b)
            "le" -> cmp1 (a <= b)
            "gt" -> cmp1 (a > b)
            "ge" -> cmp1 (a >= b)
            _ -> Nothing
      where
        bin x = Just (Right [x])
        quotRemW msg r
          | b == 0 = Just (Left (PrimError msg))
          | otherwise = Just (Right [r .&. mask])
    (f, o, [a])
      | f == PInt || f == PWord || f == PNarrow ->
          case o of
            "neg" -> Just (Right [negate a .&. mask])
            "not" -> Just (Right [complement a .&. mask])
            _ -> Nothing
    (PPopCnt, "popCount", [a]) -> Just (Right [fromIntegral (popCount a)])
    (PClz, "clz", [a]) -> Just (Right [fromIntegral (countLeadingZeros a)])
    (PCtz, "ctz", [a]) -> Just (Right [fromIntegral (countTrailingZeros a)])
    (PChar, o, [a, b]) -> case o of
      "eq" -> cmp1 (a == b)
      "ne" -> cmp1 (a /= b)
      "lt" -> cmp1 (a < b)
      "le" -> cmp1 (a <= b)
      "gt" -> cmp1 (a > b)
      "ge" -> cmp1 (a >= b)
      _ -> Nothing
    (PChar, o, [a]) -> case o of
      "ord" -> Just (Right [a])
      "chr" -> Just (Right [a])
      _ -> Nothing
    _ -> Nothing
  where
    cmpOps = ["eq", "ne", "lt", "le", "gt", "ge"]

-- | One typed arithmetic operation. Inputs and outputs are raw words;
-- signedness comes from the family, lane width from the descriptor.
execPrim :: PrimDesc -> [InterpValue] -> Either InterpError [Word64]
execPrim desc mvs = do
  ws <- mapM asWord mvs
  mask <- maskFor (primWidth desc)
  n <- bitWidth (primWidth desc)
  let wrap r = Right [fromInteger (r `mod` (2 ^ n :: Integer))]
      signed = isSignedLane (primFamily desc)
  case (primFamily desc, primOp desc, ws) of
    (PQuotRem, "quotRem", [a, b]) -> do
      sa <- toSigned (primWidth desc) a
      sb <- toSigned (primWidth desc) b
      if sb == 0
        then Left (PrimError "quotRem by zero")
        else Right [ fromInteger ((sa `quot` sb) `mod` (2 ^ n :: Integer))
                   , fromInteger ((sa `rem` sb) `mod` (2 ^ n :: Integer))]
    (fam, op, [a, b]) | fam == PInt || fam == PWord || fam == PNarrow ->
      case op of
        "add" -> wrap (toInteger a + toInteger b)
        "sub" -> wrap (toInteger a - toInteger b)
        "mul" -> wrap (toInteger a * toInteger b)
        "and" -> Right [a .&. b .&. mask]
        "or" -> Right [(a .|. b) .&. mask]
        "xor" -> Right [(a `xor` b) .&. mask]
        "shl" -> Right [shiftMasked mask a (toInteger b)]
        "shr" | signed -> do
          sa <- toSigned (primWidth desc) a
          wrap (sa `shiftR` fromInteger (toInteger b))
        "shr" -> Right [(a `shiftR` fromInteger (toInteger b)) .&. mask]
        "quot" | signed -> do
          sa <- toSigned (primWidth desc) a
          sb <- toSigned (primWidth desc) b
          if sb == 0 then Left (PrimError "quot by zero") else wrap (sa `quot` sb)
        "quot" ->
          if b == 0 then Left (PrimError "quot by zero")
          else Right [(a `quot` b) .&. mask]
        "rem" | signed -> do
          sa <- toSigned (primWidth desc) a
          sb <- toSigned (primWidth desc) b
          if sb == 0 then Left (PrimError "rem by zero") else wrap (sa `rem` sb)
        "rem" ->
          if b == 0 then Left (PrimError "rem by zero")
          else Right [(a `rem` b) .&. mask]
        cmp | cmp `elem` ["eq", "ne", "lt", "le", "gt", "ge"] -> do
          r <- compareOp signed (primWidth desc) cmp a b
          Right [r]
        _ -> Left (PrimError ("unknown int op: " ++ op))
    (fam, op, [a]) | fam == PInt || fam == PWord || fam == PNarrow ->
      case op of
        "neg" -> wrap (negate (toInteger a))
        "not" -> Right [complement a .&. mask]
        _ -> Left (PrimError ("unknown unary int op: " ++ op))
    (PPopCnt, "popCount", [a]) -> Right [fromIntegral (popCount a)]
    (PClz, "clz", [a]) -> Right [fromIntegral (countLeadingZeros a)]
    (PCtz, "ctz", [a]) -> Right [fromIntegral (countTrailingZeros a)]
    (PDouble, op, [a, b]) -> doubleBin op a b
    (PDouble, op, [a]) -> doubleUn op a
    (PFloat, op, [a, b]) -> floatBin op a b
    (PFloat, op, [a]) -> floatUn op a
    (PChar, op, [a, b]) -> case op of
      "eq" -> Right [bool (a == b)]
      "ne" -> Right [bool (a /= b)]
      "lt" -> Right [bool (a < b)]
      "le" -> Right [bool (a <= b)]
      "gt" -> Right [bool (a > b)]
      "ge" -> Right [bool (a >= b)]
      _ -> Left (PrimError ("unknown char op: " ++ op))
    -- 'ord#' (Char# -> Int#) and 'chr#' (Int# -> Char#) are unchecked
    -- scalar identity casts on the W bank: a Char# is already its
    -- codepoint word, matching GHC's unchecked semantics.
    (PChar, op, [a]) -> case op of
      "ord" -> Right [a]
      "chr" -> Right [a]
      _ -> Left (PrimError ("unknown char op: " ++ op))
    _ -> Left (PrimError ("prim arity mismatch: " ++ show (primFamily desc)
      ++ "." ++ primOp desc ++ " / " ++ show (length ws)))
  where
    bool True = 1
    bool False = 0

shiftMasked :: Word64 -> Word64 -> Integer -> Word64
shiftMasked mask a s
  | s < 0 = 0
  | s >= 64 = 0
  | otherwise = (a `shiftL` fromInteger s) .&. mask

compareOp :: Bool -> ScalarRep -> String -> Word64 -> Word64 -> Either InterpError Word64
compareOp signed rep op a b = do
  sa <- toSigned rep a
  sb <- toSigned rep b
  let r = if signed then cmpI sa sb else cmpW a b
  Right (if r then 1 else 0)
  where
    cmpI x y = applyCmp op (compare x y)
    cmpW x y = applyCmp op (compare x y)
    applyCmp "eq" EQ = True
    applyCmp "eq" _ = False
    applyCmp "ne" EQ = False
    applyCmp "ne" _ = True
    applyCmp "lt" LT = True
    applyCmp "lt" _ = False
    applyCmp "le" GT = False
    applyCmp "le" _ = True
    applyCmp "gt" GT = True
    applyCmp "gt" _ = False
    applyCmp "ge" LT = False
    applyCmp "ge" _ = True
    applyCmp _ _ = False

doubleBin :: String -> Word64 -> Word64 -> Either InterpError [Word64]
doubleBin op a b =
  let x = castWord64ToDouble a
      y = castWord64ToDouble b
   in case op of
        "add" -> Right [castDoubleToWord64 (x + y)]
        "sub" -> Right [castDoubleToWord64 (x - y)]
        "mul" -> Right [castDoubleToWord64 (x * y)]
        "div" -> Right [castDoubleToWord64 (x / y)]
        "eq" -> Right [bool (x == y)]
        "ne" -> Right [bool (x /= y)]
        "lt" -> Right [bool (x < y)]
        "le" -> Right [bool (x <= y)]
        "gt" -> Right [bool (x > y)]
        "ge" -> Right [bool (x >= y)]
        _ -> Left (PrimError ("unknown double op: " ++ op))
  where
    bool True = 1
    bool False = 0

doubleUn :: String -> Word64 -> Either InterpError [Word64]
doubleUn op a = case op of
  "neg" -> Right [castDoubleToWord64 (negate (castWord64ToDouble a))]
  _ -> Left (PrimError ("unknown unary double op: " ++ op))

floatBin :: String -> Word64 -> Word64 -> Either InterpError [Word64]
floatBin op a b =
  let x = castWord32ToFloat (fromIntegral a)
      y = castWord32ToFloat (fromIntegral b)
   in case op of
        "add" -> Right [pack (x + y)]
        "sub" -> Right [pack (x - y)]
        "mul" -> Right [pack (x * y)]
        "div" -> Right [pack (x / y)]
        "eq" -> Right [bool (x == y)]
        "ne" -> Right [bool (x /= y)]
        "lt" -> Right [bool (x < y)]
        "le" -> Right [bool (x <= y)]
        "gt" -> Right [bool (x > y)]
        "ge" -> Right [bool (x >= y)]
        _ -> Left (PrimError ("unknown float op: " ++ op))
  where
    pack f = fromIntegral (castFloatToWord32 f)
    bool True = 1
    bool False = 0

floatUn :: String -> Word64 -> Either InterpError [Word64]
floatUn op a = case op of
  "neg" -> Right [fromIntegral (castFloatToWord32 (negate (castWord32ToFloat (fromIntegral a))))]
  _ -> Left (PrimError ("unknown unary float op: " ++ op))

-- ---------------------------------------------------------------------------
-- Value-shape compatibility (StgToMstg / MstgAst lanes)
-- ---------------------------------------------------------------------------

-- | Interpret one @(representation spelling, literal text)@ pair as a
-- reference value, mirroring the @MstgLit@ shapes emitted by
-- @StgToMstg@: @int@-family and @word@-family spellings parse decimal
-- 'NumberLit' text, @char@ parses a codepoint, @float@\/@double@
-- parse 'FloatBits'\/'DoubleBits' hex patterns, and @void@
-- ('RubbishLit') has no value. Heap-derived @addr@ literals and code
-- labels fail closed: they need a target lifetime rule (GIP 3.7) or a
-- loader, never a bare word.
litValue :: ScalarRep -> String -> Either InterpError RefVal
litValue rep text = case rep of
  SVoid -> Left (ValueError "void/rubbish has no runtime value")
  SInt -> parseDec text
  SInt8 -> parseDec text
  SInt16 -> parseDec text
  SInt32 -> parseDec text
  SInt64 -> parseDec text
  SWord -> parseNonNeg text
  SWord8 -> parseNonNeg text
  SWord16 -> parseNonNeg text
  SWord32 -> parseNonNeg text
  SWord64 -> parseNonNeg text
  SChar -> case reads text of
    [(i, "")] | i >= 0 && i <= 0x10FFFF -> Right (RChar (fromInteger (i :: Integer)))
    _ -> Left (ValueError ("bad char literal: " ++ text))
  SFloat -> RFloat <$> parseHex32 text
  SDouble -> RDouble <$> parseHex64 text
  SAddr _ -> Left (ValueError "addr literal needs a target lifetime rule")
  where
    parseDec s = case reads s of
      [(i, "")] -> Right (RInt i)
      _ -> Left (ValueError ("bad numeric literal: " ++ s))
    parseNonNeg s = case reads s of
      [(i, "")] | (i :: Integer) >= 0 -> Right (RInt i)
      _ -> Left (ValueError ("bad word literal: " ++ s))

parseHex32 :: String -> Either InterpError Word32
parseHex32 s = fromInteger <$> parseHex s 8 "float bits"

parseHex64 :: String -> Either InterpError Word64
parseHex64 s = fromInteger <$> parseHex s 16 "double bits"

parseHex :: String -> Int -> String -> Either InterpError Integer
parseHex s digits what
  | null s || length s > digits || any (not . isHexDigit) s =
      Left (ValueError ("bad " ++ what ++ ": " ++ s))
  | otherwise = Right (goHex 0 s)
  where
    -- | Total strict hex accumulation replacing the former qualified
    -- Data.List strict-fold site; identical output on every input, with
    -- the accumulator forced at every digit (no lazy left-nest leak).
    goHex :: Integer -> String -> Integer
    goHex acc [] = acc
    goHex acc (c : cs) =
      let acc' = acc * 16 + toInteger (digitToInt c)
      in acc' `seq` goHex acc' cs

-- | Human-readable rendering for diagnostics and test oracles.
renderValue :: InterpValue -> String
renderValue (IW w) = "W(" ++ show w ++ ")"
renderValue (IR v) = renderRef v

renderRef :: RefVal -> String
renderRef (RInt i) = "I(" ++ show i ++ ")"
renderRef (RChar c) = "C(" ++ show c ++ ")"
renderRef (RBytes bs) = "bytes[" ++ show (B.length bs) ++ "]"
renderRef (RText s) = show s
renderRef RNullAddr = "nullAddr"
renderRef (RFloat w) = "F(" ++ show w ++ ")"
renderRef (RDouble w) = "D(" ++ show w ++ ")"
renderRef (RLabel a b) = "label(" ++ a ++ "," ++ b ++ ")"
renderRef (RCon desc args) =
  conName desc ++ "(" ++ unwords (map renderValue args) ++ ")"
renderRef (RClos cv) = "closure(" ++ closureEntry (cvDesc cv) ++ ")"
renderRef (RPap cv args) =
  "pap(" ++ closureEntry (cvDesc cv) ++ "," ++ show (length args) ++ ")"
renderRef (RThunk a) = "thunk#" ++ show a

closureEntry :: ClosureDesc -> String
closureEntry desc = case cloEntry desc of
  LocalFun g -> "local#" ++ show g
  ImportFun i -> "import#" ++ show i

-- Note [B3 BcoV2 HostVm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The BCOv2/HostVm slice walks (register census, pool/site indexing,
-- artifact framing, linking, dataflow verification, interpreter
-- root/heap scans, class-pool parsing, cabal condition evaluation,
-- and the ARM64 assembler) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, rebuilt
-- strict bytes per section, and concatenated subtrees with '(++)':
-- quadratic in the instruction, site, export, pool-entry, and
-- declaration counts. The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap' membership replaces the
-- seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated strict
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 BcoV2 HostVm Perf]).
--
-- This module contributes the interpreter-scan side: 'gcRoots'
-- chains per-frame lists with '(++)' spines; 'heapRefs' materializes
-- the whole heap value list before folding; entry lookup re-scans
-- functions linearly per activation; recursive-group publication
-- tests 'elem' per operand against the member list; and 'parseHex'
-- folds lazily. The B3 entry points accumulate roots as difference
-- lists, fold the heap map in one pass, index entry functions in a
-- strict 'Map', test publication against a strict 'Set', and fold
-- hex strictly, with outputs and refusals identical to the legacy
-- paths.

-- | Precise roots with difference-list frame accumulation instead of
-- '(++)' spines; the list equals 'gcRoots' exactly, element for
-- element (See Note [B3 BcoV2 HostVm Perf]).
gcRootsB3 :: Machine -> [RefVal]
gcRootsB3 m = pickRootsB3 (actR act) (liveRegsAt m (actFun act) (actPC act))
  ++ framesB3 (mStack m) []
  where
    act = mAct m
    framesB3 = foldr (\fr acc -> (frameRootsB3 m fr ++) . acc) id

-- | Live-bank projection shared by the B3 root scan
-- (See Note [B3 BcoV2 HostVm Perf]).
pickRootsB3 :: Map Int RefVal -> [Int] -> [RefVal]
pickRootsB3 banks live = [v | k <- live, Just v <- [Map.lookup k banks]]

-- | Per-frame roots for the B3 scan; mirrors the legacy case
-- analysis exactly (See Note [B3 BcoV2 HostVm Perf]).
frameRootsB3 :: Machine -> Frame -> [RefVal]
frameRootsB3 m fr = case fr of
  RetFrame rd -> pickRootsB3 (actR (rdAct rd)) (liveRegsAt m (actFun (rdAct rd)) (rdResume rd))
  EnterFrame saved _ -> pickRootsB3 (actR saved) (liveRegsAt m (actFun saved) (actPC saved))
  CatchFrame saved h -> pickRootsB3 (actR saved) (liveRegsAt m (actFun saved) h)
  ApContFrame args _ -> [v | IR v <- args]
  OversatApFrame extra _ -> [v | IR v <- extra]
  UpdateFrame _ _ _ -> []
  MaskFrame _ -> []

-- | Heap-retained references in one map fold with no intermediate
-- value list; equals 'heapRefs' exactly
-- (See Note [B3 BcoV2 HostVm Perf]).
heapRefsB3 :: Map Addr ThunkState -> [RefVal]
heapRefsB3 = Map.foldrWithKey (\_ st acc -> stateRefsB3 st ++ acc) []
  where
    stateRefsB3 st = case st of
      Done (IR v) -> [v]
      Done (IW _) -> []
      Unevaluated cv -> [v | IR v <- cvR cv]
      Busy -> []
      EnteredOnce -> []
      Failed _ -> []

-- | Entry-function lookup through a strict name index instead of the
-- linear rescan; the result (including the 'UnknownFunction'
-- refusal) matches the 'initMachine' search exactly
-- (See Note [B3 BcoV2 HostVm Perf]).
findFunB3 :: (String, String) -> BcoV2Module -> String -> Either InterpError (Int, BcoV2Fun)
findFunB3 (unit, modul) mdl name =
  case Map.lookup name nameMap of
    Nothing -> Left (UnknownFunction unit modul 0)
    Just found -> Right found
  where
    nameMap = Map.fromListWith (\_ old -> old)
      [(funName f, (fi, f)) | (fi, f) <- zip [0 :: Int ..] (modFuns mdl)]

-- | Function-member destination set of a recursive group, for O(log
-- N) publication checks (See Note [B3 BcoV2 HostVm Perf]).
memberRefSetB3 :: RecGroupSite -> Set Int
memberRefSetB3 grp = Set.fromList
  [ regKey (regR (clsDst site))
  | site <- rgMembers grp
  , cloUpdate (clsDesc site) == Reentrant
  ]

-- | Recursive-group publication gate against the precomputed member
-- set: referenced-before-publication members fail closed exactly as
-- the legacy 'elem' scan refuses them
-- (See Note [B3 BcoV2 HostVm Perf]).
checkRecRefsB3 :: Set Int -> [Operand] -> Either InterpError ()
checkRecRefsB3 funDsts = mapM_ checkOp
  where
    checkOp (OpR r)
      | regKey (regR r) `Set.member` funDsts =
          Left (ClosureError "recursive group: function member referenced before publication")
      | otherwise = Right ()
    checkOp _ = Right ()

-- | Strict hex fold; equal to 'parseHex' on every input with no
-- lazy-accumulator space leak (See Note [B3 BcoV2 HostVm Perf]).
parseHexB3 :: String -> Int -> String -> Either InterpError Integer
parseHexB3 s digits what
  | null s || length s > digits || any (not . isHexDigit) s =
      Left (ValueError ("bad " ++ what ++ ": " ++ s))
  | otherwise = Right (goHexB3 0 s)
  where
    -- | Total strict hex accumulation replacing the former qualified
    -- Data.List strict-fold site; identical output on every input, with
    -- the accumulator forced at every digit (no lazy left-nest leak).
    goHexB3 :: Integer -> String -> Integer
    goHexB3 acc [] = acc
    goHexB3 acc (c : cs) =
      let acc' = acc * 16 + toInteger (digitToInt c)
      in acc' `seq` goHexB3 acc' cs
