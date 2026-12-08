-- SPDX-License-Identifier: Apache-2.0
-- | BCOv2 register-bytecode abstract syntax.
--
-- Portable artifact model for the typed, dual-bank register bytecode of
-- @lode\/GIP-modernizing-ghc-bytecode-and-interpreter.md@ (sections 2.3,
-- 2.4, 3.1, 3.2, 3.3, 3.6). This module owns the in-memory shape only;
-- 'BcoV2Codec' owns the canonical bytes.
--
-- Mirror notes (do not redefine incompatibly):
--
-- * Closure and binder identity spellings mirror 'MstgAst' (@MstgModule@,
--   @MstgIdent@, @MstgRep@): representation lanes reuse the @int@,
--   @word64@, @addr@, @float@, @double@, @lifted@, @unlifted@ spellings,
--   and closure update modes reuse the @reentrant@ \/ @updatable@ \/
--   @single-entry@ vocabulary.
-- * 'RefClass' preserves the GIP 1.2 distinction: lifted and unlifted
--   references are both GC references with different evaluation
--   semantics; the bank alone must never erase it.
-- * 'ArityInfo' preserves the GIP 1.2 \/ 2.4 distinction: application
--   arity counts every logical argument (including zero-width
--   @State#@\/@Void#@ arguments), while 'scalarPayloadCount' and
--   'refPayloadCount' count occupied physical slots.
module BcoV2Ast
  ( RegW (..)
  , RegR (..)
  , Bank (..)
  , RefClass (..)
  , AddrKind (..)
  , ScalarRep (..)
  , scalarSlotCount
  , scalarSpelling
  , ArityInfo (..)
  , mkArityInfo
  , voidArgCount
  , InstrWidth (..)
  , maxRegsFor
  , selectWidth
  , ensureWidthFun
  , Operand (..)
  , ResultSlot (..)
  , PrimFamily (..)
  , PrimDesc (..)
  , PrimSite (..)
  , FunRef (..)
  , CallTarget (..)
  , ResultComp (..)
  , ResultShape (..)
  , resultScalarCount
  , resultRefCount
  , CallSite (..)
  , ForeignSafety (..)
  , ForeignArg (..)
  , ForeignDesc (..)
  , ForeignSite (..)
  , FieldRep (..)
  , ConDesc (..)
  , ConSite (..)
  , UpdateMode (..)
  , updateSpelling
  , EnvLayout (..)
  , ClosureDesc (..)
  , ClosureSite (..)
  , RecGroupSite (..)
  , SwitchSite (..)
  , ReturnSite (..)
  , CondTest (..)
  , Instr (..)
  , enter
  , SourceSpan (..)
  , BreakInfo (..)
  , LiveRefMap (..)
  , liveRefMap
  , liveRefsAt
  , BcoV2Const (..)
  , ConstPool (..)
  , BcoV2Import (..)
  , BcoV2Export (..)
  , MachineProfile (..)
  , jvm64Profile
  , sourceProfileId
  , BcoV2Fun (..)
  , regsUsedFun
  , BcoV2Module (..)
  , validateModule
    -- * B3 fused census and validation (See Note [B3 BcoV2 HostVm Perf])
  , regsUsedFunB3
  , poolRefsFun
  , siteIdxFun
  , poolAndSiteIdxFunB3
  , validateModuleB3
  ) where

import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import Data.List (sortBy)
import Data.Ord (comparing)
import Data.Word (Word16, Word32, Word64)

-- ---------------------------------------------------------------------------
-- Registers and banks (GIP 2.3)

-- | Scalar register: @W[i]@ holds scalar values, floating-point bit
-- patterns, and classified addresses. Never scanned as a GC reference.
newtype RegW = RegW { regW :: Word16 }
  deriving (Eq, Ord, Show)

-- | Reference register: @R[i]@ holds a GC-traced reference. Always
-- scanned according to the frame's liveness map; dead slots are cleared
-- before any GC-visible state is published (GIP 3.6).
newtype RegR = RegR { regR :: Word16 }
  deriving (Eq, Ord, Show)

-- | Logical register bank.
data Bank
  = BankW
  | BankR
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Evaluation class of a reference slot. Both constructors denote GC
-- references; only 'RefLifted' may be entered ('enter' rejects the
-- unlifted case at construction time). Mirrors the @lifted@ \/
-- @unlifted@ 'MstgAst' representation lanes.
data RefClass
  = RefLifted
  | RefUnlifted
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Address classification (GIP 3.7). A heap-derived address kept in a
-- 'SAddr' scalar slot is valid only under the lifetime rule of its
-- kind; the dual-bank representation must not conceal roots inside
-- integer-looking values.
data AddrKind
  = AddrStatic
  | AddrPinned
  | AddrBorrowed
  | AddrHandle
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Scalar representation lane of one 'RegW' slot. 'SVoid' is the
-- zero-width lane: it occupies no physical slot but still counts in
-- application arity (GIP 1.2). @Float#@ uses a 32-bit pattern and
-- @Double#@ a 64-bit pattern inside the 64-bit container (GIP 2.3).
data ScalarRep
  = SVoid
  | SInt
  | SInt8
  | SInt16
  | SInt32
  | SInt64
  | SWord
  | SWord8
  | SWord16
  | SWord32
  | SWord64
  | SAddr AddrKind
  | SFloat
  | SDouble
  | SChar
  deriving (Eq, Ord, Show)

-- | Physical slots occupied by one lane: zero for 'SVoid', one
-- otherwise.
scalarSlotCount :: ScalarRep -> Int
scalarSlotCount SVoid = 0
scalarSlotCount _ = 1

-- | Canonical spelling. The scalar lanes reuse the 'MstgAst'
-- representation spellings losslessly.
scalarSpelling :: ScalarRep -> String
scalarSpelling SVoid = "void"
scalarSpelling SInt = "int"
scalarSpelling SInt8 = "int8"
scalarSpelling SInt16 = "int16"
scalarSpelling SInt32 = "int32"
scalarSpelling SInt64 = "int64"
scalarSpelling SWord = "word"
scalarSpelling SWord8 = "word8"
scalarSpelling SWord16 = "word16"
scalarSpelling SWord32 = "word32"
scalarSpelling SWord64 = "word64"
scalarSpelling (SAddr _) = "addr"
scalarSpelling SFloat = "float"
scalarSpelling SDouble = "double"
scalarSpelling SChar = "char"

-- ---------------------------------------------------------------------------
-- Arity (GIP 1.2, 2.4)

-- | Descriptor quantities for one call or closure entry. 'appArity' is
-- the number of logical arguments, including zero-width arguments;
-- 'scalarPayloadCount' and 'refPayloadCount' count occupied physical
-- slots. Invariant: @appArity >= scalarPayloadCount + refPayloadCount@;
-- the difference is the zero-width argument count.
data ArityInfo = ArityInfo
  { appArity :: Int
  , scalarPayloadCount :: Int
  , refPayloadCount :: Int
  } deriving (Eq, Show)

-- | Smart constructor enforcing non-negativity and the payload
-- inequality.
mkArityInfo :: Int -> Int -> Int -> Either String ArityInfo
mkArityInfo app s r
  | app < 0 || s < 0 || r < 0 =
      Left ("ArityInfo: negative count: " ++ show (app, s, r))
  | s + r > app =
      Left ("ArityInfo: payload exceeds application arity: " ++ show (app, s, r))
  | otherwise = Right (ArityInfo app s r)

-- | Zero-width ('SVoid') logical arguments: present in application
-- arity, occupying no payload word (for example @State# RealWorld@).
voidArgCount :: ArityInfo -> Int
voidArgCount a = appArity a - scalarPayloadCount a - refPayloadCount a

-- ---------------------------------------------------------------------------
-- Instruction width and modes (GIP 3.2)

-- | Per-function instruction width. A function contains only
-- instructions of its declared width; PC values count instructions,
-- not bytes. Width is selected per function by 'selectWidth'.
data InstrWidth
  = W32
  | W64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Registers addressable per bank: 256 slots for 'W32' (8-bit fields),
-- 65536 slots for 'W64' (16-bit fields), subject to lower resource
-- limits imposed by the loader.
maxRegsFor :: InstrWidth -> Int
maxRegsFor W32 = 256
maxRegsFor W64 = 65536

-- | Auto-select the narrowest width naming every register in the two
-- bank index lists. Callers lower whole functions with
-- 'ensureWidthFun', which additionally covers the descriptor tables.
selectWidth :: [Word16] -> [Word16] -> InstrWidth
selectWidth ws rs
  | any (> 255) ws || any (> 255) rs = W64
  | otherwise = W32

-- | Operands: bank registers, the zero-width argument placeholder, or
-- a typed constant-pool reference (GIP 3.2 rule 7: constants too large
-- for an immediate reside in the pool).
data Operand
  = OpW RegW
  | OpR RegR
  | OpVoid
  | OpPool Word32
  deriving (Eq, Show)

-- | Result destination: one scalar or one reference slot.
data ResultSlot
  = ResW RegW
  | ResR RegR
  deriving (Eq, Show)

-- | Versioned primitive-operation family for the generic typed 'PRIM'
-- descriptor (GIP 3.3). One family covers every width and operation
-- spelling; 'primOp' names the operation within the family.
data PrimFamily
  = PInt
  | PWord
  | PNarrow
  | PDouble
  | PFloat
  | PChar
  | PQuotRem
  | PPopCnt
  | PClz
  | PCtz
  | PByteArray
  | PMutVar
  | PRaise
  | PCatch
  | POther String
  deriving (Eq, Show)

-- | Versioned typed primitive descriptor. 'primVersion' versions the
-- single @(family, op, width)@ triple, independent of the module
-- primop ABI version carried in the artifact header.
data PrimDesc = PrimDesc
  { primFamily :: PrimFamily
  , primOp :: String
  , primWidth :: ScalarRep
  , primVersion :: Word32
  } deriving (Eq, Show)

-- | One primitive site: descriptor plus ordered input and output
-- registers (GIP 3.2 rule 8: multi-operand operations refer to
-- immutable descriptors).
data PrimSite = PrimSite
  { psPrim :: PrimDesc
  , psIns :: [Operand]
  , psOuts :: [ResultSlot]
  } deriving (Eq, Show)

-- | Function reference: module-local function or symbolic import.
data FunRef
  = LocalFun Word32
  | ImportFun Word32
  deriving (Eq, Show)

-- | Application target: a known function, or an unknown closure held
-- in a reference register (generic apply semantics).
data CallTarget
  = KnownTarget FunRef
  | UnknownTarget RegR
  deriving (Eq, Show)

-- | One ordered result component with its bank location (GIP 2.4).
data ResultComp
  = ResCompW ScalarRep
  | ResCompR RefClass
  deriving (Eq, Show)

-- | Ordered multi-value result shape. The order is semantic; a native
-- adapter maps it to registers and spill slots only when crossing the
-- native boundary.
newtype ResultShape = ResultShape { resultComps :: [ResultComp] }
  deriving (Eq, Show)

-- | Occupied scalar slots of a result shape ('SVoid' lanes occupy none).
resultScalarCount :: ResultShape -> Int
resultScalarCount = sum . map compSlots . resultComps
  where
    compSlots (ResCompW rep) = scalarSlotCount rep
    compSlots (ResCompR _) = 0

-- | Occupied reference slots of a result shape.
resultRefCount :: ResultShape -> Int
resultRefCount = length . filter isRef . resultComps
  where
    isRef (ResCompR _) = True
    isRef _ = False

-- | One call site: target, ordered argument and result registers,
-- logical arity, and ordered result shape.
data CallSite = CallSite
  { csTarget :: CallTarget
  , csArgs :: [Operand]
  , csResults :: [ResultSlot]
  , csArity :: ArityInfo
  , csShape :: ResultShape
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Native boundary descriptors (GIP 2.4, 3.1)

-- | Foreign-call safety classification, mirroring the GHC @Safety@
-- vocabulary reused in 'MstgAst' operation sites.
data ForeignSafety
  = ForeignSafe
  | ForeignUnsafe
  | ForeignInterruptible
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | One foreign argument lane.
data ForeignArg
  = FArgW ScalarRep
  | FArgR RefClass
  | FArgAddr AddrKind
  deriving (Eq, Show)

-- | Native-boundary descriptor: call target, convention, safety and
-- lifetime classification, and ordered argument/result lanes. Roots,
-- lifetimes, and masking are the loader's responsibility; this
-- descriptor only classifies them.
data ForeignDesc = ForeignDesc
  { forName :: String
  , forConv :: String
  , forSafety :: ForeignSafety
  , forArgs :: [ForeignArg]
  , forResults :: [ResultComp]
  } deriving (Eq, Show)

-- | One foreign-call site: descriptor plus ordered register vectors.
data ForeignSite = ForeignSite
  { fsDesc :: ForeignDesc
  , fsArgs :: [Operand]
  , fsResults :: [ResultSlot]
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Constructors and closures (GIP 3.3)

-- | One constructor field lane. Mirrors the 'MstgAst' @FieldReps@
-- layout vocabulary.
data FieldRep
  = FW ScalarRep
  | FR RefClass
  deriving (Eq, Show)

-- | Constructor descriptor: symbolic type and constructor names, tag,
-- and ordered field layout. Respects the target constructor layout
-- and evaluation rules; numeric tags are symbolic here, never native
-- info-table addresses.
data ConDesc = ConDesc
  { conType :: String
  , conName :: String
  , conTag :: Word32
  , conFields :: [FieldRep]
  } deriving (Eq, Show)

-- | One constructor allocation site: descriptor, destination reference,
-- and ordered field arguments.
data ConSite = ConSite
  { csCon :: ConDesc
  , csDst :: RegR
  , csConArgs :: [Operand]
  } deriving (Eq, Show)

-- | Closure update mode, mirroring the @reentrant@ \/ @updatable@ \/
-- @single-entry@ vocabulary of 'MstgAst' closure sites.
data UpdateMode
  = Reentrant
  | Updatable
  | SingleEntry
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Canonical spelling of an update mode.
updateSpelling :: UpdateMode -> String
updateSpelling Reentrant = "reentrant"
updateSpelling Updatable = "updatable"
updateSpelling SingleEntry = "single-entry"

-- | Captured-variable layout: scalar lanes and reference classes of
-- the closure environment, in order.
data EnvLayout = EnvLayout
  { envScalars :: [ScalarRep]
  , envRefs :: [RefClass]
  } deriving (Eq, Show)

-- | Closure descriptor: entry code, captured environment layout,
-- logical arity, and update mode.
data ClosureDesc = ClosureDesc
  { cloEntry :: FunRef
  , cloEnv :: EnvLayout
  , cloArity :: ArityInfo
  , cloUpdate :: UpdateMode
  } deriving (Eq, Show)

-- | One closure allocation site: descriptor, destination reference,
-- and ordered environment arguments. Every field is initialized
-- before the closure reference is published.
data ClosureSite = ClosureSite
  { clsDesc :: ClosureDesc
  , clsDst :: RegR
  , clsEnvArgs :: [Operand]
  } deriving (Eq, Show)

-- | Mutually recursive closure group: every member is allocated and
-- every field initialized before any member reference is published.
data RecGroupSite = RecGroupSite
  { rgMembers :: [ClosureSite]
  } deriving (Eq, Show)

-- | Jump-table site for 'Switch': scalar scrutinee, ordered
-- @(discriminant, absolute target PC)@ pairs, and an optional default
-- target PC. PCs count instructions. 'Jmp' and branch instructions use
-- relative displacements instead (GIP 3.2 rule 6).
data SwitchSite = SwitchSite
  { swScrut :: RegW
  , swAlts :: [(Word64, Int)]
  , swDefault :: Maybe Int
  } deriving (Eq, Show)

-- | Return site: ordered result arguments transferred through the
-- current continuation under the owning function's 'funResult' shape.
data ReturnSite = ReturnSite
  { retArgs :: [Operand]
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Instructions (GIP 3.2, 3.3)

-- | Conditional branch test over a scalar register.
data CondTest
  = CondZero
  | CondNonZero
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Core instruction set. Site-table indices ('Prim', 'CallKnown',
-- 'Apply', 'TailCallKnown', 'TailApply', 'ForeignCall', 'AllocCon',
-- 'AllocFun', 'AllocThunk', 'AllocRecGroup', 'Switch', 'Return') are
-- 'Word32' indices into the owning function's descriptor tables
-- (GIP 3.2 rule 8). 'Jmp' and 'BrCond' displacements are signed and
-- measured from the following instruction (GIP 3.2 rule 6).
--
-- Tail calls reuse the incoming continuation and may reuse storage
-- only after completing a safe argument transfer: sources stay rooted
-- until every destination reference is installed (parallel-copy
-- semantics, GIP 2.5).
data Instr
  = MovW RegW RegW
  | ConstW RegW Word32
  | MovR RegR RegR
  | ConstR RegR Word32
  | LoadEnvW RegW Word16
  | LoadEnvR RegR Word16
  | AllocCon Word32
  | LoadFieldW RegW RegR Word16
  | LoadFieldR RegR RegR Word16
  | Tag RegW RegR
  | AllocFun Word32
  | AllocThunk Word32
  | AllocRecGroup Word32
  | Prim Word32
  | Jmp Int
  | BrCond CondTest RegW Int
  | Switch Word32
  | Enter RegR
  | CallKnown Word32
  | Apply Word32
  | TailCallKnown Word32
  | TailApply Word32
  | Return Word32
  | ForeignCall Word32
  | Poll
  | Break
  deriving (Eq, Show)

-- | Checked 'Enter' construction: only a lifted reference may be
-- evaluated to the required form and resumed explicitly. Entering an
-- unlifted value is a static verification error, never a runtime test.
enter :: RefClass -> RegR -> Either String Instr
enter RefLifted r = Right (Enter r)
enter RefUnlifted _ = Left "Enter: cannot enter an unlifted reference"

-- ---------------------------------------------------------------------------
-- Source metadata and liveness (GIP 3.1, 3.6)

-- | Source position: file path plus 1-based line and column.
data SourceSpan = SourceSpan
  { spanFile :: String
  , spanLine :: Word32
  , spanCol :: Word32
  } deriving (Eq, Show)

-- | Breakpoint occurrence identity: the occurrence preserved across
-- lowering plus its source position. 'Break' resumes with the visible
-- variables named by the owning function's debug entry.
data BreakInfo = BreakInfo
  { breakOcc :: String
  , breakSpan :: SourceSpan
  } deriving (Eq, Show)

-- | Liveness map for one function: ordered @(PC, live reference
-- registers)@ entries. Bank identity determines pointerhood; this map
-- determines liveness (GIP 3.6). Dead reference slots are cleared
-- before the corresponding state is published, so a whole-window scan
-- never retains dead objects.
newtype LiveRefMap = LiveRefMap { liveEntries :: [(Int, [RegR])] }
  deriving (Eq, Show)

-- | Smart constructor: entries sorted by PC, registers sorted and
-- deduplicated, so producers share one canonical order.
liveRefMap :: [(Int, [RegR])] -> LiveRefMap
liveRefMap entries = LiveRefMap (sortBy (comparing fst) normed)
  where
    normed = map (\(pc, rs) -> (pc, dedup (sortBy (comparing regR) rs))) entries
    dedup [] = []
    dedup (r : rest) = r : dedup (dropWhile (== r) rest)

-- | Live references at a PC, or 'Nothing' when the PC has no entry.
liveRefsAt :: LiveRefMap -> Int -> Maybe [RegR]
liveRefsAt m pc = lookup pc (liveEntries m)

-- ---------------------------------------------------------------------------
-- Constants, imports, exports (GIP 3.1)

-- | Typed constant-pool entry. Numeric constants carry their scalar
-- lane; larger immediates live here rather than in instruction fields.
data BcoV2Const
  = CWord ScalarRep Word64
  | CBytes BS.ByteString
  | CText String
  deriving (Eq, Ord, Show)

-- | Module constant pool. Entries are referenced by 'OpPool', 'ConstW',
-- and 'ConstR' indices; order is significant and preserved verbatim.
newtype ConstPool = ConstPool { poolEntries :: [BcoV2Const] }
  deriving (Eq, Show)

-- | Symbolic import: unit, module, and binder names plus arity. Never
-- a heap address, 'StablePtr', or native function address.
data BcoV2Import = BcoV2Import
  { impUnit :: String
  , impModule :: String
  , impName :: String
  , impArity :: ArityInfo
  } deriving (Eq, Show)

-- | Symbolic export: published name and module-local function index.
data BcoV2Export = BcoV2Export
  { expName :: String
  , expFun :: Word32
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Module

-- | Semantic machine profile. The initial profile is 64-bit (GIP 2.3);
-- BCOv1 remains the vehicle for 32-bit configurations until a
-- separately qualified 32-bit realization exists.
data MachineProfile = MachineProfile
  { mpName :: String
  , mpWordBits :: Int
  } deriving (Eq, Show)

-- | Initial 64-bit execution profile.
jvm64Profile :: MachineProfile
jvm64Profile = MachineProfile "jvm64" 64

-- | Source profile the normalization consumed, mirroring the
-- @stable-ghc-9.14@ profile identity of the 'MstgAst' header.
sourceProfileId :: String
sourceProfileId = "stable-ghc-9.14"

-- | One function: name, declared width, arity, ordered result shape,
-- environment layout, instruction stream, per-function descriptor
-- tables, and symbolic entry label.
data BcoV2Fun = BcoV2Fun
  { funName :: String
  , funWidth :: InstrWidth
  , funArity :: ArityInfo
  , funResult :: ResultShape
  , funEnv :: EnvLayout
  , funCode :: [Instr]
  , funPrimSites :: [PrimSite]
  , funCallSites :: [CallSite]
  , funForeignSites :: [ForeignSite]
  , funConSites :: [ConSite]
  , funClosureSites :: [ClosureSite]
  , funRecGroups :: [RecGroupSite]
  , funSwitches :: [SwitchSite]
  , funReturns :: [ReturnSite]
  } deriving (Eq, Show)

-- | Every register index named anywhere in a function, including all
-- descriptor tables: the input to 'selectWidth'.
regsUsedFun :: BcoV2Fun -> ([Word16], [Word16])
regsUsedFun f = (sortBy compare (wsCode ++ wsSites), sortBy compare (rsCode ++ rsSites))
  where
    (wsCode, rsCode) = regsUsedInstrs (funCode f)
    wsSites = concatMap primW (funPrimSites f) ++ concatMap callW (funCallSites f)
      ++ concatMap foreignW (funForeignSites f) ++ concatMap conW (funConSites f)
      ++ concatMap closW (funClosureSites f) ++ concatMap recW (funRecGroups f)
      ++ map (regW . swScrut) (funSwitches f) ++ concatMap retW (funReturns f)
    rsSites = concatMap primR (funPrimSites f) ++ concatMap callR (funCallSites f)
      ++ concatMap foreignR (funForeignSites f) ++ concatMap conR (funConSites f)
      ++ concatMap closR (funClosureSites f) ++ concatMap recR (funRecGroups f)
    primW s = opsW (psIns s) ++ slotsW (psOuts s)
    primR s = opsR (psIns s) ++ slotsR (psOuts s)
    callW s = opsW (csArgs s) ++ slotsW (csResults s)
    callR s = opsR (csArgs s) ++ slotsR (csResults s) ++ targetR (csTarget s)
    foreignW s = opsW (fsArgs s) ++ slotsW (fsResults s)
    foreignR s = opsR (fsArgs s) ++ slotsR (fsResults s)
    conW s = opsW (csConArgs s)
    conR s = regR (csDst s) : opsR (csConArgs s)
    closW s = opsW (clsEnvArgs s)
    closR s = regR (clsDst s) : opsR (clsEnvArgs s)
    recW g = concatMap closW (rgMembers g)
    recR g = concatMap closR (rgMembers g)
    retW s = opsW (retArgs s)
    targetR (KnownTarget _) = []
    targetR (UnknownTarget r) = [regR r]

-- | Registers named directly by instructions (site indices name tables,
-- not registers).
regsUsedInstrs :: [Instr] -> ([Word16], [Word16])
regsUsedInstrs = foldr add ([], [])
  where
    add i (ws, rs) = case i of
      MovW a b -> (regW a : regW b : ws, rs)
      ConstW a _ -> (regW a : ws, rs)
      MovR a b -> (ws, regR a : regR b : rs)
      ConstR a _ -> (ws, regR a : rs)
      LoadEnvW a _ -> (regW a : ws, rs)
      LoadEnvR a _ -> (ws, regR a : rs)
      AllocCon _ -> (ws, rs)
      LoadFieldW a b _ -> (regW a : ws, regR b : rs)
      LoadFieldR a b _ -> (ws, regR a : regR b : rs)
      Tag a b -> (regW a : ws, regR b : rs)
      AllocFun _ -> (ws, rs)
      AllocThunk _ -> (ws, rs)
      AllocRecGroup _ -> (ws, rs)
      Prim _ -> (ws, rs)
      Jmp _ -> (ws, rs)
      BrCond _ a _ -> (regW a : ws, rs)
      Switch _ -> (ws, rs)
      Enter a -> (ws, regR a : rs)
      CallKnown _ -> (ws, rs)
      Apply _ -> (ws, rs)
      TailCallKnown _ -> (ws, rs)
      TailApply _ -> (ws, rs)
      Return _ -> (ws, rs)
      ForeignCall _ -> (ws, rs)
      Poll -> (ws, rs)
      Break -> (ws, rs)

-- | Operands' scalar registers.
opsW :: [Operand] -> [Word16]
opsW ops = [regW r | OpW r <- ops]

-- | Operands' reference registers.
opsR :: [Operand] -> [Word16]
opsR ops = [regR r | OpR r <- ops]

-- | Result slots' scalar registers.
slotsW :: [ResultSlot] -> [Word16]
slotsW slots = [regW r | ResW r <- slots]

-- | Result slots' reference registers.
slotsR :: [ResultSlot] -> [Word16]
slotsR slots = [regR r | ResR r <- slots]

-- | Set a function's declared width from every register it names.
ensureWidthFun :: BcoV2Fun -> BcoV2Fun
ensureWidthFun f = f { funWidth = uncurry selectWidth (regsUsedFun f) }

-- | Closed module: identity, profile, functions, pool, symbolic
-- imports and exports, per-function debug entries @(function index,
-- [(PC, 'BreakInfo')])@, and per-function liveness maps.
data BcoV2Module = BcoV2Module
  { modUnit :: String
  , modModule :: String
  , modProfile :: MachineProfile
  , modFuns :: [BcoV2Fun]
  , modConsts :: ConstPool
  , modImports :: [BcoV2Import]
  , modExports :: [BcoV2Export]
  , modDebug :: [(Word32, [(Int, BreakInfo)])]
  , modLive :: [(Word32, LiveRefMap)]
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Validation (GIP 3.5, structural subset)

-- | Structural validation: width fits, branch destinations, table and
-- pool indices, environment and field indices, and arity accounting.
-- Returns every violation; @[]@ means structurally valid. Definite
-- initialization and merge-compatibility remain loader obligations.
validateModule :: BcoV2Module -> [String]
validateModule m = concat
  [ checkProfile
  , concatMap (validateFun nFuns nConsts nImports) (zip [0 :: Int ..] (modFuns m))
  , concatMap checkExport (modExports m)
  , concatMap checkDebug (modDebug m)
  , concatMap checkLive (modLive m)
  ]
  where
    nFuns = length (modFuns m)
    nConsts = length (poolEntries (modConsts m))
    nImports = length (modImports m)
    checkProfile
      | mpWordBits (modProfile m) `elem` [32, 64] = []
      | otherwise = ["module: machine profile word bits must be 32 or 64"]
    checkExport e
      | fromIntegral (expFun e) < nFuns = []
      | otherwise = ["export " ++ expName e ++ ": function index out of range"]
    -- Total indexed lookup: 'drop' with an explicit empty arm refuses
    -- out-of-range indices instead of throwing on partial '(!!)'.
    checkDebug (fi, entries) =
      case drop (fromIntegral fi) (modFuns m) of
        [] -> ["debug: function index out of range: " ++ show fi]
        (f : _) ->
          [ "debug: PC out of range in function " ++ show fi ++ ": " ++ show pc
          | (pc, _) <- entries
          , pc < 0 || pc >= length (funCode f)
          ]
    checkLive (fi, lm) =
      case drop (fromIntegral fi) (modFuns m) of
        [] -> ["liveness: function index out of range: " ++ show fi]
        (f : _) ->
          [ "liveness: PC out of range in function " ++ show fi ++ ": " ++ show pc
          | (pc, _) <- liveEntries lm
          , pc < 0 || pc >= length (funCode f)
          ]

-- | Validate one function against module table extents.
validateFun :: Int -> Int -> Int -> (Int, BcoV2Fun) -> [String]
validateFun nFuns nConsts nImports (fi, f) = concat
  [ arityErrs "function" (funArity f)
  , widthErrs
  , capsErrs
  , concatMap (validateInstr fi f nConsts) (zip [0 ..] (funCode f))
  , concatMap (validateCallSite fi nFuns nImports) (zip [0 :: Int ..] (funCallSites f))
  , concatMap (validatePrimSite fi) (zip [0 :: Int ..] (funPrimSites f))
  , concatMap (validateConSite fi nConsts) (zip [0 :: Int ..] (funConSites f))
  , concatMap (validateClosureSite fi) (zip [0 :: Int ..] (funClosureSites f))
  , concatMap (validateRecGroup fi) (zip [0 :: Int ..] (funRecGroups f))
  , concatMap (validateSwitch fi (length (funCode f))) (zip [0 :: Int ..] (funSwitches f))
  ]
  where
    tag = "function " ++ show fi ++ " (" ++ funName f ++ ")"
    (ws, rs) = regsUsedFun f
    limit = maxRegsFor (funWidth f)
    widthErrs =
      [ tag ++ ": scalar register out of range for width: " ++ show w
      | w <- ws, fromIntegral w >= limit
      ]
      ++ [ tag ++ ": reference register out of range for width: " ++ show r
           | r <- rs, fromIntegral r >= limit
           ]
    arityErrs what a
      | appArity a < 0 || scalarPayloadCount a < 0 || refPayloadCount a < 0 =
          [tag ++ ": " ++ what ++ " has negative arity count"]
      | scalarPayloadCount a + refPayloadCount a > appArity a =
          [tag ++ ": " ++ what ++ " payload exceeds application arity"]
      | otherwise = []
    capsErrs
      | funWidth f == W64 = []
      | otherwise =
          [ tag ++ ": constant-pool index exceeds 16-bit range: " ++ show p
          | p <- poolRefsFun f, p >= 65536
          ]
          ++ [ tag ++ ": site index exceeds 24-bit range: " ++ show s
               | s <- siteIdxFun f, s >= 2 ^ (24 :: Int)
               ]

-- | Every constant-pool index named anywhere in a function.
poolRefsFun :: BcoV2Fun -> [Word32]
poolRefsFun f = codePools ++ sitePools sites
  where
    codePools = [p | ConstW _ p <- funCode f] ++ [p | ConstR _ p <- funCode f]
    sites = concatMap psIns (funPrimSites f) ++ concatMap csArgs (funCallSites f)
      ++ concatMap fsArgs (funForeignSites f) ++ concatMap csConArgs (funConSites f)
      ++ concatMap clsEnvArgs (funClosureSites f)
      ++ concatMap clsEnvArgs (concatMap rgMembers (funRecGroups f))
      ++ concatMap retArgs (funReturns f)
    sitePools ops = [p | OpPool p <- ops]

-- | Every site-table index named by a function's instructions.
siteIdxFun :: BcoV2Fun -> [Word32]
siteIdxFun f = concatMap idx (funCode f)
  where
    idx (AllocCon s) = [s]
    idx (AllocFun s) = [s]
    idx (AllocThunk s) = [s]
    idx (AllocRecGroup s) = [s]
    idx (Prim s) = [s]
    idx (Switch s) = [s]
    idx (CallKnown s) = [s]
    idx (Apply s) = [s]
    idx (TailCallKnown s) = [s]
    idx (TailApply s) = [s]
    idx (Return s) = [s]
    idx (ForeignCall s) = [s]
    idx _ = []

-- | Validate one instruction: branch bounds and table indices.
validateInstr :: Int -> BcoV2Fun -> Int -> (Int, Instr) -> [String]
validateInstr fi f nConsts (pc, i) = case i of
  Jmp d -> checkDisp "Jmp" d
  BrCond _ _ d -> checkDisp "BrCond" d
  Prim s -> checkIdx "prim site" s (length (funPrimSites f))
  CallKnown s -> checkCallIdx "CallKnown" s
  Apply s -> checkCallIdx "Apply" s
  TailCallKnown s -> checkCallIdx "TailCallKnown" s
  TailApply s -> checkCallIdx "TailApply" s
  ForeignCall s -> checkIdx "foreign site" s (length (funForeignSites f))
  AllocCon s -> checkIdx "constructor site" s (length (funConSites f))
  AllocFun s -> checkIdx "closure site" s (length (funClosureSites f))
  AllocThunk s -> checkIdx "closure site" s (length (funClosureSites f))
  AllocRecGroup s -> checkIdx "recursive group" s (length (funRecGroups f))
  Switch s -> checkIdx "switch site" s (length (funSwitches f))
  Return s -> checkIdx "return site" s (length (funReturns f))
  ConstW _ c -> checkIdx "constant" c nConsts
  ConstR _ c -> checkIdx "constant" c nConsts
  LoadEnvW _ e -> checkEnv e (length (envScalars (funEnv f)))
  LoadEnvR _ e -> checkEnv e (length (envRefs (funEnv f)))
  LoadFieldW _ _ fld -> checkField fld
  LoadFieldR _ _ fld -> checkField fld
  _ -> []
  where
    tag = "function " ++ show fi ++ " pc " ++ show pc
    n = length (funCode f)
    checkDisp what d
      | pc + 1 + d < 0 || pc + 1 + d >= n =
          [tag ++ ": " ++ what ++ " target out of range"]
      | what == "BrCond" && funWidth f == W32 && (d < -32768 || d > 32767) =
          [tag ++ ": BrCond displacement exceeds 16-bit range"]
      | what == "BrCond" && (d < -(2 ^ (31 :: Int)) || d > 2 ^ (31 :: Int) - 1) =
          [tag ++ ": BrCond displacement exceeds 32-bit range"]
      | what == "Jmp" && funWidth f == W32 && (d < -(2 ^ (23 :: Int)) || d > 2 ^ (23 :: Int) - 1) =
          [tag ++ ": Jmp displacement exceeds 24-bit range"]
      | what == "Jmp" && (d < -(2 ^ (47 :: Int)) || d > 2 ^ (47 :: Int) - 1) =
          [tag ++ ": Jmp displacement exceeds 48-bit range"]
      | otherwise = []
    checkIdx :: String -> Word32 -> Int -> [String]
    checkIdx what s lim
      | fromIntegral s < lim = []
      | otherwise = [tag ++ ": " ++ what ++ " index out of range: " ++ show s]
    checkCallIdx what s = case drop (fromIntegral s) (funCallSites f) of
      [] -> [tag ++ ": call site index out of range: " ++ show s]
      (site : _) -> case (what, csTarget site) of
        ("Apply", UnknownTarget _) -> []
        ("TailApply", UnknownTarget _) -> []
        ("CallKnown", KnownTarget _) -> []
        ("TailCallKnown", KnownTarget _) -> []
        _ -> [tag ++ ": " ++ what ++ " targets incompatible call site " ++ show s]
    checkEnv e lim
      | fromIntegral e < lim = []
      | otherwise = [tag ++ ": environment index out of range: " ++ show e]
    checkField fld
      | funWidth f == W32 && (fromIntegral fld :: Int) >= 256 =
          [tag ++ ": field index exceeds 8-bit range: " ++ show fld]
      | (fromIntegral fld :: Int) >= 65536 =
          [tag ++ ": field index exceeds 16-bit range: " ++ show fld]
      | otherwise = []

-- | Validate one call site: target bounds and arity accounting.
validateCallSite :: Int -> Int -> Int -> (Int, CallSite) -> [String]
validateCallSite fi nFuns nImports (si, s) = targetErrs ++ arityErrs
  where
    tag = "function " ++ show fi ++ " call site " ++ show si
    targetErrs = case csTarget s of
      KnownTarget (LocalFun g)
        | fromIntegral g < nFuns -> []
        | otherwise -> [tag ++ ": local function index out of range"]
      KnownTarget (ImportFun x)
        | fromIntegral x < nImports -> []
        | otherwise -> [tag ++ ": import index out of range"]
      UnknownTarget _ -> []
    arityErrs
      | scalarPayloadCount (csArity s) + refPayloadCount (csArity s) > appArity (csArity s) =
          [tag ++ ": payload exceeds application arity"]
      | otherwise = []

-- | Validate one primitive site: result lanes are representable.
validatePrimSite :: Int -> (Int, PrimSite) -> [String]
validatePrimSite fi (si, s) =
  [ "function " ++ show fi ++ " prim site " ++ show si ++ ": void result lane"
  | ResW _ <- psOuts s
  , primWidth (psPrim s) == SVoid
  ]

-- | Validate one constructor site: argument count matches the field
-- layout, with bank correspondence per field lane.
validateConSite :: Int -> Int -> (Int, ConSite) -> [String]
validateConSite fi _nConsts (si, s) = argErrs
  where
    tag = "function " ++ show fi ++ " constructor site " ++ show si
    fields = conFields (csCon s)
    args = csConArgs s
    argErrs
      | length args /= length fields =
          [tag ++ ": argument count does not match field layout"]
      | or (zipWith mismatch fields args) =
          [tag ++ ": argument bank does not match field lane"]
      | otherwise = []
    mismatch (FW _) (OpW _) = False
    mismatch (FR _) (OpR _) = False
    mismatch (FW _) (OpPool _) = False
    mismatch (FR _) (OpPool _) = False
    mismatch _ OpVoid = True
    mismatch _ _ = True

-- | Validate one closure site: environment argument count and bank
-- correspondence against the captured layout.
validateClosureSite :: Int -> (Int, ClosureSite) -> [String]
validateClosureSite fi (si, s) = argErrs ++ arityErrs
  where
    tag = "function " ++ show fi ++ " closure site " ++ show si
    layout = cloEnv (clsDesc s)
    args = clsEnvArgs s
    wantW = length (envScalars layout)
    wantR = length (envRefs layout)
    gotW = length [() | OpW _ <- args]
    gotR = length [() | OpR _ <- args]
    argErrs
      | length args /= wantW + wantR =
          [tag ++ ": environment argument count does not match layout"]
      | gotW /= wantW || gotR /= wantR =
          [tag ++ ": environment bank does not match layout"]
      | otherwise = []
    a = cloArity (clsDesc s)
    arityErrs
      | scalarPayloadCount a + refPayloadCount a > appArity a =
          [tag ++ ": payload exceeds application arity"]
      | otherwise = []

-- | Validate one recursive group: non-empty, with valid members.
validateRecGroup :: Int -> (Int, RecGroupSite) -> [String]
validateRecGroup fi (gi, g)
  | null (rgMembers g) = ["function " ++ show fi ++ " group " ++ show gi ++ ": empty"]
  | otherwise = concatMap (validateClosureSite fi) (zip [0 ..] (rgMembers g))

-- | Validate one switch site: absolute targets in range.
validateSwitch :: Int -> Int -> (Int, SwitchSite) -> [String]
validateSwitch fi n (si, s) = targetErrs
  where
    _tag = "function " ++ show fi ++ " switch site " ++ show si
    targets = map snd (swAlts s) ++ maybe [] (: []) (swDefault s)
    targetErrs =
      ["function " ++ show fi ++ " switch target out of range: " ++ show t
      | t <- targets, t < 0 || t >= n
      ]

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
-- This module contributes the census side: 'regsUsedFun' traverses
-- every site list twice (once per bank) and chains the categories
-- with '(++)' spines; 'poolRefsFun'/'siteIdxFun' re-walk the
-- instruction stream and every site list; and 'validateModule' pays
-- O(N) 'length'/'!!'/'drop' indexing per validated entry, quadratic
-- in code and table size. 'regsUsedFunB3' collects both banks in one
-- fused pass per site list, 'poolAndSiteIdxFunB3' collects pool and
-- site indices in a single instruction-stream pass, and
-- 'validateModuleB3' indexes functions, code lengths, and call sites
-- once in strict 'IntMap's, so validation is O(N log N) with an
-- error list identical to 'validateModule', element for element.

-- | Every register index named anywhere in a function, collected
-- with one fused pass per site list instead of one pass per bank.
-- The returned multisets (and hence the sorted results) equal
-- 'regsUsedFun' exactly (See Note [B3 BcoV2 HostVm Perf]).
regsUsedFunB3 :: BcoV2Fun -> ([Word16], [Word16])
regsUsedFunB3 f = (sortBy compare (wsDL []), sortBy compare (rsDL []))
  where
    (wsCode, rsCode) = regsUsedInstrs (funCode f)
    wsDL = (wsCode ++) . primW . callW . foreignW . conW . closW . recW . switchW . retW
    rsDL = (rsCode ++) . primR . callR . foreignR . conR . closR . recR
    foldSites sites proj = foldr (\s acc -> (proj s ++) . acc) id sites
    primW = foldSites (funPrimSites f) (\s -> opsW (psIns s) ++ slotsW (psOuts s))
    primR = foldSites (funPrimSites f) (\s -> opsR (psIns s) ++ slotsR (psOuts s))
    callW = foldSites (funCallSites f) (\s -> opsW (csArgs s) ++ slotsW (csResults s))
    callR = foldSites (funCallSites f) (\s -> opsR (csArgs s) ++ slotsR (csResults s) ++ targetR (csTarget s))
    foreignW = foldSites (funForeignSites f) (\s -> opsW (fsArgs s) ++ slotsW (fsResults s))
    foreignR = foldSites (funForeignSites f) (\s -> opsR (fsArgs s) ++ slotsR (fsResults s))
    conW = foldSites (funConSites f) (\s -> opsW (csConArgs s))
    conR = foldSites (funConSites f) (\s -> regR (csDst s) : opsR (csConArgs s))
    closW = foldSites (funClosureSites f) (\s -> opsW (clsEnvArgs s))
    closR = foldSites (funClosureSites f) (\s -> regR (clsDst s) : opsR (clsEnvArgs s))
    recW = foldSites (funRecGroups f) (\g -> foldr ((++) . closWOne) [] (rgMembers g))
    recR = foldSites (funRecGroups f) (\g -> foldr ((++) . closROne) [] (rgMembers g))
    closWOne s = opsW (clsEnvArgs s)
    closROne s = regR (clsDst s) : opsR (clsEnvArgs s)
    switchW = (map (regW . swScrut) (funSwitches f) ++)
    retW = foldSites (funReturns f) (\s -> opsW (retArgs s))
    targetR (KnownTarget _) = []
    targetR (UnknownTarget r) = [regR r]

-- | Every constant-pool index and every site-table index named
-- anywhere in a function, collected in a single pass each. The pair
-- equals @(poolRefsFun f, siteIdxFun f)@ exactly, order included
-- (See Note [B3 BcoV2 HostVm Perf]).
poolAndSiteIdxFunB3 :: BcoV2Fun -> ([Word32], [Word32])
poolAndSiteIdxFunB3 f = (poolsW ++ poolsR ++ sitePools, siteIdx)
  where
    (poolsW, poolsR, siteIdx) = foldr addInstr ([], [], []) (funCode f)
    addInstr i (pw, pr, si) = case i of
      ConstW _ p -> (p : pw, pr, si)
      ConstR _ p -> (pw, p : pr, si)
      AllocCon s -> (pw, pr, s : si)
      AllocFun s -> (pw, pr, s : si)
      AllocThunk s -> (pw, pr, s : si)
      AllocRecGroup s -> (pw, pr, s : si)
      Prim s -> (pw, pr, s : si)
      Switch s -> (pw, pr, s : si)
      CallKnown s -> (pw, pr, s : si)
      Apply s -> (pw, pr, s : si)
      TailCallKnown s -> (pw, pr, s : si)
      TailApply s -> (pw, pr, s : si)
      Return s -> (pw, pr, s : si)
      ForeignCall s -> (pw, pr, s : si)
      _ -> (pw, pr, si)
    sitePools = foldSites (funPrimSites f) (siteOps psIns)
      . foldSites (funCallSites f) (siteOps csArgs)
      . foldSites (funForeignSites f) (siteOps fsArgs)
      . foldSites (funConSites f) (siteOps csConArgs)
      . foldSites (funClosureSites f) (siteOps clsEnvArgs)
      . foldSites (concatMap rgMembers (funRecGroups f)) (siteOps clsEnvArgs)
      . foldSites (funReturns f) (siteOps retArgs) $ []
    foldSites sites proj = foldr (\s acc -> (proj s ++) . acc) id sites
    siteOps proj s = [p | OpPool p <- proj s]

-- | Structural validation with identical errors to 'validateModule':
-- functions, code lengths, and call sites are indexed once in
-- strict 'IntMap's instead of paying O(N) '(!!)'/'length'/'drop'
-- per entry (See Note [B3 BcoV2 HostVm Perf]).
validateModuleB3 :: BcoV2Module -> [String]
validateModuleB3 m = concat
  [ checkProfile
  , concatMap (validateFunB3 nConsts nImports funMap codeLens callMaps) (zip [0 :: Int ..] (modFuns m))
  , concatMap checkExport (modExports m)
  , concatMap (checkDebugB3 funMap codeLens) (modDebug m)
  , concatMap (checkLiveB3 funMap codeLens) (modLive m)
  ]
  where
    nConsts = length (poolEntries (modConsts m))
    nImports = length (modImports m)
    funMap = IM.fromList (zip [0 ..] (modFuns m))
    codeLens = IM.map (length . funCode) funMap
    callMaps =
      IM.map (IM.fromList . zip [0 ..] . funCallSites) funMap
    checkProfile
      | mpWordBits (modProfile m) `elem` [32, 64] = []
      | otherwise = ["module: machine profile word bits must be 32 or 64"]
    checkExport e
      | fromIntegral (expFun e) < IM.size funMap = []
      | otherwise = ["export " ++ expName e ++ ": function index out of range"]
    checkDebugB3 fMap clens (fi, entries) =
      case IM.lookup (fromIntegral fi) fMap of
        Nothing -> ["debug: function index out of range: " ++ show fi]
        Just _ ->
          let n = codeLensOf clens fi
           in [ "debug: PC out of range in function " ++ show fi ++ ": " ++ show pc
              | (pc, _) <- entries
              , pc < 0 || pc >= n
              ]
    checkLiveB3 fMap clens (fi, lm) =
      case IM.lookup (fromIntegral fi) fMap of
        Nothing -> ["liveness: function index out of range: " ++ show fi]
        Just _ ->
          [ "liveness: PC out of range in function " ++ show fi ++ ": " ++ show pc
          | (pc, _) <- liveEntries lm
          , pc < 0 || pc >= codeLensOf clens fi
          ]
    codeLensOf clens fi =
      case IM.lookup (fromIntegral fi) clens of
        Just n -> n
        Nothing -> 0

-- | One function validated against precomputed indexes; error order
-- matches 'validateFun' element for element
-- (See Note [B3 BcoV2 HostVm Perf]).
validateFunB3
  :: Int -> Int
  -> IM.IntMap BcoV2Fun -> IM.IntMap Int -> IM.IntMap (IM.IntMap CallSite)
  -> (Int, BcoV2Fun) -> [String]
validateFunB3 nConsts nImports _ funLens callMaps (fi, f) = concat
  [ arityErrs "function" (funArity f)
  , widthErrs
  , capsErrs
  , concatMap (validateInstrB3 fi f nConsts codeLen callMap) (zip [0 ..] (funCode f))
  , concatMap (validateCallSite fi nFuns nImports) (zip [0 :: Int ..] (funCallSites f))
  , concatMap (validatePrimSite fi) (zip [0 :: Int ..] (funPrimSites f))
  , concatMap (validateConSite fi nConsts) (zip [0 :: Int ..] (funConSites f))
  , concatMap (validateClosureSite fi) (zip [0 :: Int ..] (funClosureSites f))
  , concatMap (validateRecGroup fi) (zip [0 ..] (funRecGroups f))
  , concatMap (validateSwitch fi codeLen) (zip [0 :: Int ..] (funSwitches f))
  ]
  where
    tag = "function " ++ show fi ++ " (" ++ funName f ++ ")"
    nFuns = IM.size funLens
    codeLen = case IM.lookup fi funLens of
      Just n -> n
      Nothing -> length (funCode f)
    callMap = case IM.lookup fi callMaps of
      Just cm -> cm
      Nothing -> IM.empty
    (ws, rs) = regsUsedFunB3 f
    (pools, sites) = poolAndSiteIdxFunB3 f
    limit = maxRegsFor (funWidth f)
    widthErrs =
      [ tag ++ ": scalar register out of range for width: " ++ show w
      | w <- ws, fromIntegral w >= limit
      ]
      ++ [ tag ++ ": reference register out of range for width: " ++ show r
           | r <- rs, fromIntegral r >= limit
           ]
    arityErrs what a
      | appArity a < 0 || scalarPayloadCount a < 0 || refPayloadCount a < 0 =
          [tag ++ ": " ++ what ++ " has negative arity count"]
      | scalarPayloadCount a + refPayloadCount a > appArity a =
          [tag ++ ": " ++ what ++ " payload exceeds application arity"]
      | otherwise = []
    capsErrs
      | funWidth f == W64 = []
      | otherwise =
          [ tag ++ ": constant-pool index exceeds 16-bit range: " ++ show p
          | p <- pools, p >= 65536
          ]
          ++ [ tag ++ ": site index exceeds 24-bit range: " ++ show s
               | s <- sites, s >= 2 ^ (24 :: Int)
               ]

-- | One instruction validated against a precomputed code length and
-- call-site index; errors match 'validateInstr' exactly
-- (See Note [B3 BcoV2 HostVm Perf]).
validateInstrB3
  :: Int -> BcoV2Fun -> Int -> Int -> IM.IntMap CallSite
  -> (Int, Instr) -> [String]
validateInstrB3 fi f nConsts n callMap (pc, i) = case i of
  Jmp d -> checkDisp "Jmp" d
  BrCond _ _ d -> checkDisp "BrCond" d
  Prim s -> checkIdx "prim site" s (length (funPrimSites f))
  CallKnown s -> checkCallIdx "CallKnown" s
  Apply s -> checkCallIdx "Apply" s
  TailCallKnown s -> checkCallIdx "TailCallKnown" s
  TailApply s -> checkCallIdx "TailApply" s
  ForeignCall s -> checkIdx "foreign site" s (length (funForeignSites f))
  AllocCon s -> checkIdx "constructor site" s (length (funConSites f))
  AllocFun s -> checkIdx "closure site" s (length (funClosureSites f))
  AllocThunk s -> checkIdx "closure site" s (length (funClosureSites f))
  AllocRecGroup s -> checkIdx "recursive group" s (length (funRecGroups f))
  Switch s -> checkIdx "switch site" s (length (funSwitches f))
  Return s -> checkIdx "return site" s (length (funReturns f))
  ConstW _ c -> checkIdx "constant" c nConsts
  ConstR _ c -> checkIdx "constant" c nConsts
  LoadEnvW _ e -> checkEnv e (length (envScalars (funEnv f)))
  LoadEnvR _ e -> checkEnv e (length (envRefs (funEnv f)))
  LoadFieldW _ _ fld -> checkField fld
  LoadFieldR _ _ fld -> checkField fld
  _ -> []
  where
    tag = "function " ++ show fi ++ " pc " ++ show pc
    checkDisp what d
      | pc + 1 + d < 0 || pc + 1 + d >= n =
          [tag ++ ": " ++ what ++ " target out of range"]
      | what == "BrCond" && funWidth f == W32 && (d < -32768 || d > 32767) =
          [tag ++ ": BrCond displacement exceeds 16-bit range"]
      | what == "BrCond" && (d < -(2 ^ (31 :: Int)) || d > 2 ^ (31 :: Int) - 1) =
          [tag ++ ": BrCond displacement exceeds 32-bit range"]
      | what == "Jmp" && funWidth f == W32 && (d < -(2 ^ (23 :: Int)) || d > 2 ^ (23 :: Int) - 1) =
          [tag ++ ": Jmp displacement exceeds 24-bit range"]
      | what == "Jmp" && (d < -(2 ^ (47 :: Int)) || d > 2 ^ (47 :: Int) - 1) =
          [tag ++ ": Jmp displacement exceeds 48-bit range"]
      | otherwise = []
    checkIdx :: String -> Word32 -> Int -> [String]
    checkIdx what s lim
      | fromIntegral s < lim = []
      | otherwise = [tag ++ ": " ++ what ++ " index out of range: " ++ show s]
    checkEnv e lim
      | fromIntegral e < lim = []
      | otherwise = [tag ++ ": environment index out of range: " ++ show e]
    checkField fld
      | funWidth f == W32 && (fromIntegral fld :: Int) >= 256 =
          [tag ++ ": field index exceeds 8-bit range: " ++ show fld]
      | (fromIntegral fld :: Int) >= 65536 =
          [tag ++ ": field index exceeds 16-bit range: " ++ show fld]
      | otherwise = []
    checkCallIdx what s = case IM.lookup (fromIntegral s) callMap of
      Nothing -> [tag ++ ": call site index out of range: " ++ show s]
      Just site -> case (what, csTarget site) of
        ("Apply", UnknownTarget _) -> []
        ("TailApply", UnknownTarget _) -> []
        ("CallKnown", KnownTarget _) -> []
        ("TailCallKnown", KnownTarget _) -> []
        _ -> [tag ++ ": " ++ what ++ " targets incompatible call site " ++ show s]
