-- SPDX-License-Identifier: Apache-2.0
-- | General @MSTG 3.0 \/ JSTG -> x86-64 SysV CodeAtom@ lowerer with
-- 'GotInfoLayout' (post-TNTC closure headers, dense @__ghc_entry_got@
-- slots, split cold @__ghc_info_table@).
--
-- 'compileX86Module' lowers an arbitrary 'MstgModule' (0-pass or
-- 'MstgOpt'-optimized: use 'compileX86ModuleWithOpt') into per-binding
-- CAS-keyed 'CodeAtom's plus an 'InfoRegistry' (@__ghc_info_table@ cold
-- bytes plus the ordered @__ghc_entry_got@ symbol table).
-- 'compileX86AstDoc' lifts a @JSTG@ 'AstDoc' through 'MstgBridge' first.
--
-- Supported surface (fail-closed with @refuse-x86_64:@ reasons outside
-- it): unboxed @Int#@\/@Word#@ literals and primops, heap byte arrays
-- (@ByteArray#@\/@MutableByteArray#@ per (See Note [Heap byte arrays] below)),
-- top-level and
-- @let@-bound functions with direct GOT-indirect calls (tail
-- self-recursion becomes a loop), heap data constructors with
-- 'packClosureHeader' headers and shift\/mask tag dispatch, memoized
-- zero-argument thunks, higher-order @KindFun@ closures applied through
-- @__ghc_entry_got@, and multi-lane unboxed tuples.
--
-- Register convention (SysV AMD64):
--
-- * Arguments arrive in @[RDI,RSI,RDX,RCX,R8,R9]@; arguments 7 and 8
--   arrive on the stack at @[RBP+16]@ and @[RBP+24]@. Every function
--   spills its whole argument vector to frame slots at the loop head,
--   so calls (which clobber the argument registers) never lose inputs.
-- * Return lanes are @[RAX,RDX,RCX,R8]@ (up to 4 unboxed-tuple lanes).
-- * Scratch\/temporaries are the caller-saved @RAX@, @RCX@, @RDX@,
--   @RSI@, @RDI@, @R8@-@R11@. @RBX@ and @R12@-@R14@ are never touched.
-- * @R15@ is the bump-arena pointer: set once by the entry @mmap@
--   prelude, never modified elsewhere. @RBP@ is the frame pointer.
--
-- Fixed frame (@frameBytes = 336@, a multiple of 16):
-- @push RBP; mov RBP,RSP; sub RSP,336@, with epilogue
-- @mov RSP,RBP; pop RBP; ret@. Negative-@RBP@ layout: staging scratch
-- slots 0..7 at @-(8*(i+1))@ (i.e. @-8@..@-64@); user spill slots from
-- @-72@ downward, 8 bytes each, at most 26 live scalars (refuse
-- @frame overflow@ beyond); 'primScratchSlot' @= -288@; 'tmpSlot'
-- @= -296@ (in-frame cell spill for stubs); outgoing stack arguments at
-- @[RSP+0]@\/@[RSP+8]@; incoming stack arguments at @[RBP+16]@\/@[RBP+24]@.
--
-- Staging rationale: every call argument (likewise tuple lane,
-- constructor field and closure-apply argument) is evaluated into @RAX@
-- and parked in an @RBP@-anchored scratch slot before any argument
-- register is loaded. A callee frame lives strictly below the caller
-- @RSP@, and the scratch slots sit above it, so thunk-forcing calls
-- issued while staging later arguments can never clobber parked lanes.
--
-- Cross-atom references live in the 'cxFixups' sidecar (@atomRelocs@
-- stays @[]@): at code byte offset 'xfOffset' sits a 4-byte disp32.
-- 'X86Rel32': @disp = (symVMA(xfTarget)+addend) - (siteVMA+4)@.
-- 'X86Got32': @xfTarget@ is a function\/stub symbol; @slot@ is its
-- index in 'cxGotSyms'; @disp = (gotBase + 8*slot + addend) -
-- (siteVMA+4)@. The pseudo-target @__ghc_entry_got@ addresses the GOT
-- base itself (@disp = gotBase + addend - (siteVMA+4)@) and is used by
-- generic closure application.
module MstgToX86_64Atoms
  ( X86FixupKind (..)
  , X86Fixup (..)
  , CompiledX86 (..)
  , compileX86Module
  , compileX86ModuleWithEntry
  , compileX86ModuleWithOpt
  , optimizeX86Module
  , compileX86AstDoc
  , x86EntryFor
  , checkX86Frame
  , checkX86Spill
  , checkX86FrameLayout
  , checkX86SlotOffsets
  , checkX86StagingCount
  , planX86SpillRun
  , x86CalleeSavedRegs
  , x86PrimScratchRegs
  , checkX86HeldReg
  , x86ReservedRegs
  , checkX86Scratch
  , checkX86RegTables
  , x86LinkReachable
  , x86ResolveAll
  , wordCmpPrimOps
  , nubOrdB3
  , nubLastB3
  , sortNubB3
  , reachSetB3
  ) where

import qualified Data.ByteString as B
import CodeAtom
  ( ArchABI (..)
  , AtomLayout (..)
  , CodeAtom (..)
  , Store
  , layoutAtoms
  , mkAtom
  )
import Control.Monad (foldM)
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Int (Int32)
import Data.List (elemIndex, sortBy)
import Data.Maybe (catMaybes)
import Data.Ord (comparing)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word16, Word32, Word64)
import GHC.Float (castDoubleToWord64, castWord32ToFloat)
import GotInfoLayout
  ( ClosureKind (..)
  , ColdInfoEntry (..)
  , InfoId
  , InfoRegistry
  , coldTableToBytes
  , emptyRegistry
  , packClosureHeader
  , registerInfo
  , unRegistry
  )
import Jstg.Ast (AstDoc)
import MstgAst
  ( MstgAlt (..)
  , MstgAltCon (..)
  , MstgAltType (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgConLayout (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRep (..)
  , MstgRhs (..)
  , freeVarsExpr
  , llvmPhaseBProfile
  )
import MstgBridge (fromJstgDoc)
import MstgLint (LintError (..))
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import Numeric (readHex)
import X86_64BinaryEncode
  ( Cond (..)
  , Reg (..)
  , encAddRI32
  , encAddRR
  , encAddsdRR
  , encAndRI32
  , encAndRR
  , encBswapR
  , encCallMemRip
  , encCallR
  , encCallRel32
  , encCmpRI32
  , encCmpRI8
  , encCmpRR
  , encCqo
  , encCvtsi2sdR64
  , encCvttsd2siR64
  , encDivR
  , encDivsdRR
  , encIdivR
  , encImulRR
  , encJccRel32
  , encJmpRel32
  , encMovqFromXmm
  , encMovqToXmm
  , encMulsdRR
  , encSubsdRR
  , encSqrtsdR
  , encUcomisdRR
  , encXorpdRR
  , encLeaRip
  , encLzcntRR
  , encMovAbs64
  , encMovLoad
  , encMovRI32
  , encMovRR
  , encMovSIBLoad
  , encMovStore
  , encMovzx8
  , encMovzx8Mem
  , encNegR
  , encOrRR
  , encPop
  , encPopcntRR
  , encPush
  , encRet
  , encSarByCL
  , encSarRI8
  , encSetCC
  , encShlByCL
  , encShlRI8
  , encShrByCL
  , encShrRI8
  , encStoreM8
  , encSubRI32
  , encSubRR
  , encSyscall
  , encTestRR
  , encTzcntRR
  , encXorRR
  )

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): the module-assembly
-- passes below used to scan plain association lists once per query.
-- 'sortNubB3' replaces the quadratic insertion sort plus @foldr@-@elem@
-- dedup with one 'Set.fromList'/'Set.toAscList' round trip; 'nubOrdB3'
-- (first occurrence, exactly 'Data.List.nub' for 'Ord' elements) and
-- 'nubLastB3' (last occurrence, exactly the old @foldr@-@elem@ 'nubStr':
-- reverse, dedup, reverse) replace the quadratic dedup walks; and
-- 'reachSetB3' replaces the visited-list graph walk with a
-- visited-'Set.Set' worklist, so repeated membership tests over function
-- names, reachability sets, and thunk keys cost O(log N) each. Slot
-- assignment, emission order, and every refusal diagnostic are
-- unchanged: 'reachOrdered'/'unreachOrdered' still follow 'allSorted'
-- order and 'reachSetB3' is consulted for membership only.
-- See Note [B3 Codegen Atoms Perf].

-- | First-occurrence-wins deduplication: exactly 'Data.List.nub' for
-- 'Ord' elements, in O(N log N) via a membership set.
-- See Note [B3 Codegen Atoms Perf].
nubOrdB3 :: Ord a => [a] -> [a]
nubOrdB3 = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Last-occurrence-wins deduplication: exactly the old
-- @foldr (\x acc -> if x `elem` acc then acc else x : acc) []@
-- 'nubStr', in O(N log N). Reversing turns last-wins into first-wins
-- and back.
-- See Note [B3 Codegen Atoms Perf].
nubLastB3 :: Ord a => [a] -> [a]
nubLastB3 = reverse . nubOrdB3 . reverse

-- | Ascending unique list: exactly @nubStr (sortStr xs)@ and
-- @sortStr (nubStr xs)@ for 'Ord' elements, in one O(N log N) pass.
-- See Note [B3 Codegen Atoms Perf].
sortNubB3 :: Ord a => [a] -> [a]
sortNubB3 = Set.toAscList . Set.fromList

-- | Reachable-name set over an edge map from entry worklist roots:
-- exactly the membership accepted by the old visited-list 'reachFrom',
-- in O((V + E) log V) via a visited set.
-- See Note [B3 Codegen Atoms Perf].
reachSetB3 :: Map.Map String [String] -> [String] -> Set.Set String
reachSetB3 edges = go Set.empty
  where
    go seen [] = seen
    go seen (q : qs)
      | q `Set.member` seen = go seen qs
      | otherwise = go (Set.insert q seen) (Map.findWithDefault [] q edges ++ qs)

-- ------------------------------------------------------------ result

-- | Cross-atom fixup kind: PC-relative @rel32@ call versus
-- GOT-indirect @call [RIP+disp32]@.
data X86FixupKind = X86Rel32 | X86Got32
  deriving (Eq, Show, Enum, Bounded)

-- | One sidecar fixup: at 'xfOffset' (into the owning atom's code
-- bytes) sits a 4-byte disp32 referencing 'xfTarget' plus 'xfAddend'.
data X86Fixup = X86Fixup
  { xfOffset :: Int
  , xfKind :: X86FixupKind
  , xfTarget :: String
  , xfAddend :: Int
  }
  deriving (Eq, Show)

-- | One linked unit: CAS-keyed atoms, the fixup sidecar keyed by atom
-- id, the info registry, serialized cold bytes, ordered GOT symbols
-- ('InfoId' order for functions), and the entry symbol.
data CompiledX86 = CompiledX86
  { cxAtoms :: [CodeAtom]
  , cxStore :: Store
  , cxRegistry :: InfoRegistry
  , cxColdBytes :: B.ByteString
  , cxGotSyms :: [String]
  , cxEntry :: String
  , cxFixups :: Map.Map String [X86Fixup]
  }
  deriving (Eq, Show)

-- | Linker-visible entry symbol per architecture (fail-closed: non-x86_64
-- architectures refuse instead of crashing, so native-image linking can
-- never observe a partial 'error' call).
x86EntryFor :: ArchABI -> Either String String
x86EntryFor LinuxX86_64 = Right "main"
x86EntryFor arch = refuse ("x86_64 only, got " ++ show arch)

-- | Fail-closed refusal prefix.
refuse :: String -> Either String a
refuse why = Left ("refuse-x86_64: " ++ why)

-- | Unsigned comparison primops this lane lowers; must stay identical
-- to the AArch64 lane's list (single-binary NCG parity surface, checked
-- by "MultiArchNativeCompiler").
wordCmpPrimOps :: [String]
wordCmpPrimOps =
  [ "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#"
  , "eqWord64#", "neWord64#", "ltWord64#", "leWord64#", "gtWord64#", "geWord64#"
  ]

-- | Pseudo-target addressing the GOT base itself (generic apply).
ghcEntryGotX86 :: String
ghcEntryGotX86 = "__ghc_entry_got"

-- | Shared @rt.print_u64@ decimal printer symbol.
printSymName :: String
printSymName = "rt.print_u64"

-- | Check that the target is an x86-64 ABI we can emit.
checkArch :: ArchABI -> Either String ()
checkArch LinuxX86_64 = Right ()
checkArch arch = refuse ("x86_64 only, got " ++ show arch)

-- ------------------------------------------------------------ mini assembler

-- | Byte assembler with cross-atom fixups and intra-atom local labels.
data AsmX = AsmX
  { axChunks :: [B.ByteString]
  , axLen :: Int
  , axFixups :: [(Int, X86FixupKind, String, Int)]
  , axLocals :: [(Int, Int)]
  , axLabels :: Map.Map Int Int
  , axNext :: Int
  }

emptyAsmX :: AsmX
emptyAsmX = AsmX [] 0 [] [] Map.empty 0

emitB :: B.ByteString -> AsmX -> AsmX
emitB bs a = a {axChunks = bs : axChunks a, axLen = axLen a + B.length bs}

-- | Emit instruction bytes ending in a zero disp32 and record the
-- cross-atom fixup for it.
emitFixupX :: B.ByteString -> X86FixupKind -> String -> Int -> AsmX -> AsmX
emitFixupX bs k t add a =
  emitB bs (a {axFixups = axFixups a ++ [(axLen a + B.length bs - 4, k, t, add)]})

newLabelX :: AsmX -> (Int, AsmX)
newLabelX a = (axNext a, a {axNext = axNext a + 1})

defLabelX :: Int -> AsmX -> AsmX
defLabelX l a = a {axLabels = Map.insert l (axLen a) (axLabels a)}

-- | Emit @rel32@ instruction bytes ending in a zero disp32 branching to
-- a local label (patched at finish).
branchLocalX :: B.ByteString -> Int -> AsmX -> AsmX
branchLocalX bs l a =
  emitB bs (a {axLocals = axLocals a ++ [(axLen a + B.length bs - 4, l)]})

spliceLE32 :: B.ByteString -> Int -> Int32 -> Either String B.ByteString
spliceLE32 bs off v
  | off < 0 || off + 4 > B.length bs = refuse "local fixup out of bounds"
  | otherwise =
      Right
        ( B.concat
            [ B.take off bs
            , B.pack
                [ fromIntegral v
                , fromIntegral (v `shiftR` 8)
                , fromIntegral (v `shiftR` 16)
                , fromIntegral (v `shiftR` 24)
                ]
            , B.drop (off + 4) bs
            ]
        )

finishAsmX :: AsmX -> Either String (B.ByteString, [(Int, X86FixupKind, String, Int)])
finishAsmX a = do
  let bytes = B.concat (reverse (axChunks a))
  patched <- foldM patchOne bytes (axLocals a)
  Right (patched, axFixups a)
  where
    patchOne bs (off, lab) = do
      tgt <- maybe (refuse "undefined local label") Right (Map.lookup lab (axLabels a))
      let disp = toInteger tgt - (toInteger off + 4)
      if disp < -2147483648 || disp > 2147483647
        then refuse "local branch out of range"
        else spliceLE32 bs off (fromInteger disp)

-- ------------------------------------------------------------ frame layout

frameBytes :: Int
frameBytes = 336

-- | Call-argument staging slot @i@ (0-based): @-(8*(i+1))@.
scratchOff :: Int -> Int
scratchOff i = -(8 * (i + 1))

-- | User spill slot @k@ (0-based): @-(72 + 8*k)@.
userOff :: Int -> Int
userOff k = -(72 + 8 * k)

maxSlots :: Int
maxSlots = 26

primScratchSlot :: Int
primScratchSlot = -288

tmpSlot :: Int
tmpSlot = -296

-- Note [w188-09 NCG frame and register gates]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'frameBytes', the spill windows built on it, and the argument\/lane
-- register tables used to be bare constants: a typo silently emitted a
-- misaligned @RSP@, a slot outside the frame, or a scratch allocation in
-- a callee-saved or otherwise reserved register. 'checkX86FrameLayout'
-- pins the whole layout (frame total 16-aligned; staging window, user
-- window, prim scratch and 'tmpSlot' pairwise disjoint inside
-- @(-frameBytes, 0)@); 'checkX86Spill' gates every allocated slot;
-- 'checkX86RegTables' gates the argument, lane and apply tables against
-- 'x86ReservedRegs'. 'emitFunction' and 'emitStub' run both gates first,
-- so a bad constant fails the whole compile fail-closed instead of
-- emitting a corrupt atom.
-- See Note [w188-09 NCG frame and register gates] in 'AArch64NcgAbiOps'.

-- | Fail unless the module frame total keeps calls 16-aligned: positive
-- and a multiple of 16 (@push RBP@ aligns @RSP@; the @sub@ must preserve
-- it).
checkX86Frame :: Either String Int
checkX86Frame
  | frameBytes <= 0 = refuse "frame total is not positive"
  | frameBytes `mod` 16 /= 0 = refuse "frame total is not 16-byte aligned"
  | otherwise = Right frameBytes

-- | Fail unless @off@ is an 8-byte @RBP@-relative spill slot of this
-- frame: @-frameBytes <= off < 0@, 8-aligned.
checkX86Spill :: String -> Int -> Either String Int
checkX86Spill what off
  | off >= 0 = refuse (what ++ ": spill offset is not below RBP")
  | off `mod` 8 /= 0 = refuse (what ++ ": spill offset is not 8-aligned")
  | off < -frameBytes = refuse (what ++ ": spill slot escapes the frame")
  | otherwise = Right off

-- | Pin the whole frame layout: staging window, user window, prim scratch
-- and 'tmpSlot' pairwise disjoint inside @(-frameBytes, 0)@.
checkX86FrameLayout :: Either String ()
checkX86FrameLayout = do
  _ <- checkX86Frame
  mapM_ (checkX86Spill "staging") [scratchOff i | i <- [0 .. 7]]
  mapM_ (checkX86Spill "user") [userOff k | k <- [0 .. maxSlots - 1]]
  _ <- checkX86Spill "prim-scratch" primScratchSlot
  _ <- checkX86Spill "tmp" tmpSlot
  if scratchOff 7 >= userOff 0 + 8
    && userOff (maxSlots - 1) >= primScratchSlot + 8
    && tmpSlot + 8 <= primScratchSlot
    && tmpSlot >= -frameBytes
    then Right ()
    else refuse "frame windows overlap"

-- | Registers the backend must never allocate as scratch: callee-saved
-- (@RBX@, @R12@--@R14@), the frame\/stack pointers and the bump-arena
-- pointer (@R15@, pinned once by the entry prelude).
x86ReservedRegs :: [Reg]
x86ReservedRegs = [RBX, RSP, RBP, R12, R13, R14, R15]

-- | Fail when @r@ is reserved (see 'x86ReservedRegs').
checkX86Scratch :: Reg -> Either String Reg
checkX86Scratch r
  | r `elem` x86ReservedRegs = refuse ("scratch aliases a reserved register: " ++ show r)
  | otherwise = Right r

-- Note [w290-g04 x86 callee-saved discipline]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- SysV AMD64 callee-saved general registers are @RBX@, @RBP@ and
-- @R12@--@R15@; this backend additionally pins @R15@ as the bump-arena
-- pointer and never saves @RBX@\/@R12@--@R14@ in a prologue (only
-- @push RBP@ makes @RBP@ safe to own). A held Haskell variable allocated
-- to a callee-saved register would therefore corrupt the caller's state
-- across the first call. 'x86CalleeSavedRegs' names the file,
-- 'x86PrimScratchRegs' the @RAX@\/@R10@\/@R11@ primop lane scratch the
-- register-table gate must also cover, and 'checkX86HeldReg' is the
-- boundary 'lookupVar' applies to any variable-to-register binding.
-- See Note [w290-g04 x86 callee-saved discipline].

-- | SysV callee-saved file (@RBX@, @RBP@, @R12@--@R15@; @R15@ is the
-- arena pointer here, '@x86ReservedRegs' without @RSP@).
x86CalleeSavedRegs :: [Reg]
x86CalleeSavedRegs = [RBX, RBP, R12, R13, R14, R15]

-- | Primop lane scratch ('emitPrimOp' stages operands in @R10@\/@R11@
-- and returns in @RAX@); pinned by 'checkX86RegTables'.
x86PrimScratchRegs :: [Reg]
x86PrimScratchRegs = [RAX, R10, R11]

-- | Fail unless @r@ may hold a Haskell variable across a call: caller
-- saved and unreserved (never callee-saved, frame pointer, stack
-- pointer, or the arena pointer).
-- See Note [w290-g04 x86 callee-saved discipline].
checkX86HeldReg :: Reg -> Either String Reg
checkX86HeldReg r
  | r `elem` x86ReservedRegs =
      refuse ("held variable aliases a reserved register (callee-saved/frame/arena; prologue saves only RBP): " ++ show r)
  | otherwise = Right r

-- | Pin the register tables: every argument, lane and apply register is
-- usable scratch (caller-saved, unreserved), and each table is pairwise
-- distinct within itself (a duplicated lane would silently overwrite an
-- earlier staged value; overlap across tables is by design).
checkX86RegTables :: Either String ()
checkX86RegTables = do
  mapM_ checkX86Scratch (argRegs ++ laneRegs ++ applyRegs ++ x86PrimScratchRegs)
  mapM_ checkDistinct [("argRegs", argRegs), ("laneRegs", laneRegs), ("applyRegs", applyRegs)]
  mapM_ checkX86IncomingArgOff x86IncomingArgOffs
  where
    checkDistinct (what, regs)
      | Set.size (Set.fromList regs) == length regs = Right ()
      | otherwise = refuse (what ++ ": register table has a duplicate entry")

-- | Incoming argument registers (first 6 of up to 8 arguments).
argRegs :: [Reg]
argRegs = [RDI, RSI, RDX, RCX, R8, R9]

-- | Unboxed-tuple return lanes (up to 4 lanes).
laneRegs :: [Reg]
laneRegs = [RAX, RDX, RCX, R8]

-- | Generic-apply argument registers (closure travels in @RDI@).
applyRegs :: [Reg]
applyRegs = [RSI, RDX, RCX, R8, R9]

-- | Incoming stack-argument offsets (@[RBP+16]@\/@[RBP+24]@ for
-- arguments 7 and 8, above the saved @RBP@ and return address).
x86IncomingArgOffs :: [Int]
x86IncomingArgOffs = [16, 24]

-- | Fail unless @off@ is a stack-argument offset strictly above the
-- saved-@RBP@\/return-address pair (never inside the negative-offset
-- spill frame) and 8-aligned.
checkX86IncomingArgOff :: Int -> Either String Int
checkX86IncomingArgOff off
  | off < 16 = refuse ("incoming stack-arg offset is not above saved RBP/return address: " ++ show off)
  | off `mod` 8 /= 0 = refuse ("incoming stack-arg offset is not 8-aligned: " ++ show off)
  | otherwise = Right off

-- Note [w289-g04 x86 monotonic slot allocation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'allocSlots' used to derive the next user index from the @Map@ sizes
-- of @envSlots@\/@envThunks@: inserting a binder that shadows an
-- existing one replaces its entry (size unchanged), so the next
-- allocation reissued a live slot and silently aliased the two
-- variables. Allocation is now monotone in the lowest (most negative)
-- offset ever allocated in the environment lineage ('usedSlots'), so a
-- shadow always receives a fresh slot and deep shadow nesting refuses
-- @frame overflow@ instead of aliasing. 'checkX86SlotOffsets' pins the
-- allocation contract (each slot valid via 'checkX86Spill', consecutive
-- slots exactly 8 bytes apart descending, hence distinct).
-- See Note [w289-g04 x86 monotonic slot allocation].

-- Note [w290-g04 x86 user-window slot runs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Mirror of the AArch64 user-window gate (See Note [w290-g04 user-window
-- slot runs] in "MstgToArm64Atoms"): 'checkX86SlotOffsets' used to accept
-- any in-frame descending run, including @[-296]@ ('tmpSlot', the cell
-- nested thunk stubs spill into), @[-288]@ ('primScratchSlot'), runs
-- ending in either, and runs inside the staging window @-8..-64@.
-- Every offset is now pinned to the user window
-- @[userOff (maxSlots-1) .. userOff 0]@ = @[-272 .. -72]@.
-- See Note [w290-g04 x86 user-window slot runs].

-- | Fail unless @offs@ is a valid descending run of user-window frame
-- slots, each exactly 8 bytes below its predecessor (hence pairwise
-- distinct and disjoint from staging, prim-scratch and 'tmpSlot').
-- See Note [w290-g04 x86 user-window slot runs].
checkX86SlotOffsets :: String -> [Int] -> Either String ()
checkX86SlotOffsets what offs = do
  mapM_ checkUser offs
  go offs
  where
    checkUser off
      | off > userOff 0 =
          refuse (what ++ ": user slot aliases the staging window above userOff 0: " ++ show off)
      | off < userOff (maxSlots - 1) =
          refuse (what ++ ": user slot escapes the user window toward primScratchSlot/tmpSlot: " ++ show off)
      | otherwise = checkX86Spill what off
    go (a : b : rest)
      | a - b == 8 = go (b : rest)
      | otherwise = refuse (what ++ ": slot offsets are not a distinct descending 8-stepped run")
    go _ = Right ()

-- | Plan a run of @n@ consecutive user slots starting at user index
-- @k@: the exact offsets 'allocSlots' may hand out, validated as one
-- run before any binder is bound to them (See Note [w290-g04 x86
-- user-window slot runs]). A negative count or a run reaching the
-- prim-scratch\/tmp cells refuses fail-closed.
planX86SpillRun :: Int -> Int -> Either String [Int]
planX86SpillRun k n
  | n < 0 = refuse ("spill run count is negative: " ++ show n)
  | k < 0 = refuse ("spill run starts at a negative user index: " ++ show k)
  | otherwise = do
      let offs = [userOff (k + i) | i <- [0 .. n - 1]]
      checkX86SlotOffsets "spill-run" offs
      Right offs

-- | Fail unless a call-staging plan of @n@ lanes fits the 8-slot
-- staging window @scratchOff 0..7@: lane 8 would land on @userOff 0@
-- and silently alias the first user spill slot. 'stageArgs' gates its
-- 'maxArity' through this check.
-- See Note [w290-g04 x86 user-window slot runs].
checkX86StagingCount :: Int -> Either String Int
checkX86StagingCount n
  | n < 0 = refuse ("staging lane count is negative: " ++ show n)
  | n > 8 = refuse "staging lane count exceeds 8 (lane 8 aliases userOff 0)"
  | otherwise = Right n

-- | Number of user slots ever allocated in this environment lineage:
-- one past the largest index @k@ with @userOff k@ present in the
-- slot\/thunk maps (monotone; see Note above), 0 when none.
usedSlots :: Env -> Int
usedSlots env = foldr step 0 allOffs
  where
    step off acc
      | off <= -72 && off `mod` 8 == 0 = max acc ((-(off + 72)) `div` 8 + 1)
      | otherwise = acc
    allOffs = Map.elems (envSlots env) ++ map fst (Map.elems (envThunks env))

-- ------------------------------------------------------------ shared runtime

-- | Entry prelude: @mmap@ a 16 MB bump arena, pin it in @R15@. Fails
-- the process with @exit(1)@ when the kernel refuses the mapping.
buildMmapPreludeX :: AsmX -> AsmX
buildMmapPreludeX b0 =
  let b1 = emitB (encMovRI32 RDI 0) b0
      b2 = emitB (encMovRI32 RSI 0x4000000) b1
      b3 = emitB (encMovRI32 RDX 3) b2
      b4 = emitB (encMovRI32 R10 0x22) b3
      b5 = emitB (encMovAbs64 R8 0xFFFFFFFFFFFFFFFF) b4
      b6 = emitB (encMovRI32 R9 0) b5
      b7 = emitB (encMovRI32 RAX 9) b6
      b8 = emitB encSyscall b7
      b9 = emitB (encCmpRI8 RAX 0xFF) b8
      (lOk, b10) = newLabelX b9
      b11 = branchLocalX (encJccRel32 CNE 0) lOk b10
      b12 = emitB (encMovRI32 RDI 1) b11
      b13 = emitB (encMovRI32 RAX 60) b12
      b14 = emitB encSyscall b13
      b15 = defLabelX lOk b14
   in emitB (encMovRR R15 RAX) b15

-- | Shared @rt.print_u64@: print @RDI@ as unsigned decimal. Uses the
-- red zone @[RSP-64, RSP)@ as a 64-byte digit buffer (no calls inside
-- except @write@, which touches no stack), so @RSP@ is never moved.
-- Clobbers @RAX@, @RCX@, @RDX@, @RSI@, @RDI@, @R10@; preserves the rest.
buildPrintX86 :: AsmX
buildPrintX86 =
  let b0 = emptyAsmX
      b1 = emitB (encMovRR RAX RDI) b0
      b2 = emitB (encMovRR RSI RSP) b1
      b3 = emitB (encSubRI32 RSI 2) b2
      b4 = emitB (encMovRI32 R10 10) b3
      b5 = emitB (encStoreM8 R10 RSI 1) b4
      b6 = emitB (encTestRR RAX RAX) b5
      (lLoop, b7) = newLabelX b6
      (lWrite, b8) = newLabelX b7
      b9 = branchLocalX (encJccRel32 CNE 0) lLoop b8
      b10 = emitB (encMovRI32 R10 48) b9
      b11 = emitB (encStoreM8 R10 RSI 0) b10
      b12 = emitB (encSubRI32 RSI 1) b11
      b13 = branchLocalX (encJmpRel32 0) lWrite b12
      b14 = defLabelX lLoop b13
      b15 = emitB (encMovRI32 RCX 10) b14
      b16 = emitB (encXorRR RDX RDX) b15
      b17 = emitB (encDivR RCX) b16
      b18 = emitB (encMovRR R10 RDX) b17
      b19 = emitB (encAddRI32 R10 48) b18
      b20 = emitB (encStoreM8 R10 RSI 0) b19
      b21 = emitB (encSubRI32 RSI 1) b20
      b22 = emitB (encTestRR RAX RAX) b21
      b23 = branchLocalX (encJccRel32 CNE 0) lLoop b22
      b24 = defLabelX lWrite b23
      b25 = emitB (encAddRI32 RSI 1) b24
      b26 = emitB (encMovRR R10 RSP) b25
      b27 = emitB (encSubRR R10 RSI) b26
      b28 = emitB (encMovRR RDX R10) b27
      b29 = emitB (encMovRI32 RDI 1) b28
      b30 = emitB (encMovRI32 RAX 1) b29
      b31 = emitB encSyscall b30
   in emitB encRet b31

-- | Print @RAX@ then @exit(0)@. No @ret@: the entry atom never returns.
emitPrintAndExit :: AsmX -> AsmX
emitPrintAndExit b =
  let b1 = emitB (encMovRR RDI RAX) b
      b2 = emitFixupX (encCallRel32 0) X86Rel32 printSymName 0 b1
      b3 = emitB (encMovRI32 RDI 0) b2
      b4 = emitB (encMovRI32 RAX 60) b3
   in emitB encSyscall b4

-- ------------------------------------------------------------ compile env

-- | Register\/stack environment: function args spill to frame slots,
-- @let@ scalars spill to frame slots, heap thunks map to memo cells.
data Env = Env
  { envRegs :: Map.Map MstgIdent Reg
  , envSlots :: Map.Map MstgIdent Int
  , envThunks :: Map.Map MstgIdent (Int, InfoId)
  , envSelf :: String
  , envInfoIds :: Map.Map String InfoId
  }

emptyEnv :: String -> Map.Map String InfoId -> Env
emptyEnv self slots = Env Map.empty Map.empty Map.empty self slots

lookupVar :: Env -> MstgIdent -> Either String (Either Reg Int)
lookupVar env ident =
  case Map.lookup ident (envRegs env) of
    Just r -> case checkX86HeldReg r of
      Left e -> Left e
      Right _ -> Right (Left r)
    Nothing -> case Map.lookup ident (envSlots env) of
      Just off -> Right (Right off)
      Nothing -> refuse ("unbound variable: " ++ show ident)

-- | Move a variable into a register.
emitVarMove :: Reg -> Either Reg Int -> AsmX -> AsmX
emitVarMove dst (Left src)
  | dst == src = id
  | otherwise = emitB (encMovRR dst src)
emitVarMove dst (Right off) = emitB (encMovLoad dst RBP off)

-- | Spill @RAX@ into a frame slot.
emitSpill :: Int -> AsmX -> AsmX
emitSpill off = emitB (encMovStore RAX RBP off)

-- ------------------------------------------------------------ literals

parseNumberLit :: String -> Either String Word64
parseNumberLit text =
  case reads text :: [(Integer, String)] of
    [(n, "")] | n >= 0 -> Right (fromIntegral (n :: Integer))
    [(n, "")] -> Right (fromIntegral (fromIntegral n :: Int))
    _ -> refuse ("bad numeric literal: " ++ text)

litWord :: MstgLit -> Either String Word64
litWord (NumberLit _ text) = parseNumberLit text
litWord (CharLit text) = case text of
  [c] -> Right (fromIntegral (fromEnum c))
  _ -> refuse ("bad char literal: " ++ text)
litWord NullAddrLit = Right 0
-- See Note [Double-precision floating point] in X86_64BinaryEncode:
-- @DoubleBits@ holds 16 hex digits of the IEEE-754 binary64 pattern;
-- @FloatBits@ holds 8 hex digits of the binary32 pattern, widened
-- exactly like 'MstgToWasmGc.litDouble'.
litWord (DoubleBits bits) = doubleBits 16 bits
litWord (FloatBits bits) = do
  w <- doubleBits 8 bits
  Right (castDoubleToWord64 (realToFrac (castWord32ToFloat (fromIntegral w :: Word32)) :: Double))
litWord lit = refuse ("unsupported literal: " ++ show lit)

-- | Decode an exact-width hex bit pattern (see 'litWord').
doubleBits :: Int -> String -> Either String Word64
doubleBits width bits = case (length bits == width, readHex bits) of
  (True, [(w, "")]) | w <= limit -> Right w
  _ -> refuse ("bad float bits: " ++ bits)
  where
    limit = if width == 8 then 0xFFFFFFFF else 0xFFFFFFFFFFFFFFFF

-- | Evaluate an argument into a register (forcing thunks).
emitArgInto :: Env -> Ctx -> Reg -> MstgArg -> AsmX -> Either String AsmX
emitArgInto _ _ctx dst (MLitArg lit) b = do
  v <- litWord lit
  Right (emitB (encMovAbs64 dst v) b)
emitArgInto env ctx dst (MVarArg ident) b = emitVarInto env ctx dst ident b

-- ------------------------------------------------------------ primops

-- Note [Heap byte arrays]
-- GHC 9.14 lowers the @ByteArray#@\/@MutableByteArray#@ kernel used by
-- the Tier-2 @bytearray-compare-copy@ canonical cell to six single-value
-- spellings (its STG kernel needs @newByteArray#@, @writeWord8Array#@,
-- @unsafeFreezeByteArray#@, @indexWord8Array#@, @copyByteArray#@ and
-- @compareByteArrays#@ alongside the already-supported @Word64#@
-- arithmetic). MSTG carries these state-erased: the @State#@ token is
-- threaded above MSTG by the real pipeline, so @newByteArray#@ takes the
-- size and yields the array pointer, @writeWord8Array#@\/@copyByteArray#@
-- yield @0@, and @unsafeFreezeByteArray#@ is the identity (mirroring the
-- @wasmByteArray*#@ intrinsics in 'MstgToWasmGc', which already erase
-- state the same way).
--
-- Layout on the @R15@ bump arena: one 8-byte length header word followed
-- by the payload rounded up to 8 bytes (@ADD 7@ then @AND -8@, i.e.
-- @0xFFFFFFF8@, which is exact under @AND r64, imm32@ sign extension;
-- the arena stays 8-aligned exactly like constructor cells). The header
-- is descriptive only; element access adds the 8-byte header bias after
-- the index. @newByteArray#@ leaves the payload uninitialized like GHC
-- (the WasmGC lane zero-fills via @array.new_default@: uninitialized
-- reads are out of contract on every lane). @compareByteArrays#@ returns
-- the first differing byte difference (@a - b@, @memcmp@ order) or @0@.
-- Boxed @Array#@\/@SmallArray#@ and multi-result carry primops
-- (@plusWord2#@, @addIntC#@, @subIntC#@) stay refused (documented next
-- gaps). Only @MOVZX r64, BYTE [base]@ is a new encoder
-- ('encMovzx8Mem', @48 0f b6 06@ per @clang -target
-- x86_64-unknown-linux-gnu@, with the memory form executed by
-- 'X86_64SimOracle'); every other byte is a proven @MOV@\/@ADD@\/@SUB@\/
-- @AND@\/@CMP@\/@TEST@\/@Jcc@ base, and the copy\/compare loops simulate
-- on both slides in 'X86_64CodegenCheck'.
--
-- Note [Word-lane arithmetic and conversions]
-- GHC 9.14 lowers @Word#@\/@Word64#@\/@Int64#@ arithmetic to the
-- @*Word#@\/@*Word64#@\/@*Int64#@ primop spellings (real tier1\/tier2
-- STG censuses: @word2Int#@ x17 in @word-bitops@, x38 in
-- @carry-overflow@; @plusWord64#@\/@timesWord64#@\/@subWord64#@,
-- @intToInt64#@\/@int64ToWord64#@, @word64ToWord#@ across @fib@,
-- @nqueens@, @bytestring-builder-binary@), while @MstgToWasmGc@ already
-- accepts the whole family on its @i64@ lane. The 64-bit machine model
-- (INV-COMP-003) makes every conversion below the identity; arithmetic
-- reuses the proven @ADD@\/@SUB@\/@IMUL@\/@IDIV@\/@DIV@ sequences;
-- @narrow8\/16Word#@ mask via @AND r64, imm32@ (mirroring
-- @MstgToWasmGc.narrowMask@) while @narrow32Word#@ shifts (@SHL 32@ then
-- @SHR 32@) because @AND r64, imm32@ sign-extends @0xFFFFFFFF@ to the
-- identity. Unsigned @Word@ @\/@ @Word64@ comparisons are lowered with
-- the carry-flag @SETcc@ conditions (@SETB@\/@SETBE@\/@SETA@\/@SETAE@,
-- mirroring the AArch64 @LO@\/@LS@\/@HI@\/@HS@ lane in
-- Note [Unsigned Word comparisons] in "Arm64MstgCodegen"); the Word
-- bit-count\/byteswap primop family is lowered per
-- Note [Word bit-count and byteswap] in @X86_64BinaryEncode@. See also
-- Note [General variable shifts] there.
--
-- | Lower one @MPrimOp@ into @RAX@. Scratch: @R10@, @R11@.
emitPrimOp :: Env -> Ctx -> String -> [MstgArg] -> AsmX -> Either String AsmX
emitPrimOp env ctx op args b = case (op, args) of
  ("+#", [a, c]) -> arith encAddRR a c b
  ("+#", _) -> refuse "arity: +# wants 2 args"
  ("-#", [a, c]) -> arith encSubRR a c b
  ("-#", _) -> refuse "arity: -# wants 2 args"
  ("*#", [a, c]) -> arith encImulRR a c b
  ("*#", _) -> refuse "arity: *# wants 2 args"
  ("quotInt#", [a, c]) -> do
    b1 <- evalBinOperands a c b
    let b2 = emitB (encMovRR RAX R10) b1
        b3 = emitB encCqo b2
    Right (emitB (encIdivR R11) b3)
  ("quotInt#", _) -> refuse "arity: quotInt# wants 2 args"
  ("quotWord#", [a, c]) -> do
    b1 <- evalBinOperands a c b
    let b2 = emitB (encMovRR RAX R10) b1
        b3 = emitB (encXorRR RDX RDX) b2
    Right (emitB (encDivR R11) b3)
  ("quotWord#", _) -> refuse "arity: quotWord# wants 2 args"
  ("remInt#", [a, c]) -> do
    b1 <- evalBinOperands a c b
    let b2 = emitB (encMovRR RAX R10) b1
        b3 = emitB encCqo b2
        b4 = emitB (encIdivR R11) b3
    Right (emitB (encMovRR RAX RDX) b4)
  ("remInt#", _) -> refuse "arity: remInt# wants 2 args"
  ("remWord#", [a, c]) -> do
    b1 <- evalBinOperands a c b
    let b2 = emitB (encMovRR RAX R10) b1
        b3 = emitB (encXorRR RDX RDX) b2
        b4 = emitB (encDivR R11) b3
    Right (emitB (encMovRR RAX RDX) b4)
  ("remWord#", _) -> refuse "arity: remWord# wants 2 args"
  ("negateInt#", [a]) -> do
    b1 <- emitArgInto env ctx RAX a b
    Right (emitB (encNegR RAX) b1)
  ("negateInt#", _) -> refuse "arity: negateInt# wants 1 arg"
  ("==#", [a, c]) -> cmpOp CE a c b
  ("==#", _) -> refuse "arity: ==# wants 2 args"
  ("/=#", [a, c]) -> cmpOp CNE a c b
  ("/=#", _) -> refuse "arity: /=# wants 2 args"
  ("<#", [a, c]) -> cmpOp CL a c b
  ("<#", _) -> refuse "arity: <# wants 2 args"
  ("<=#", [a, c]) -> cmpOp CLE a c b
  ("<=#", _) -> refuse "arity: <=# wants 2 args"
  (">#", [a, c]) -> cmpOp CG a c b
  (">#", _) -> refuse "arity: ># wants 2 args"
  (">=#", [a, c]) -> cmpOp CGE a c b
  (">=#", _) -> refuse "arity: >=# wants 2 args"
  -- Unsigned lane: identical CMP\/SETcc pair, carry-flag condition
  -- (unsigned < = CB, <= = CBE, > = CA, >= = CAE; EQ\/NE unchanged).
  ("eqWord#", [a, c]) -> cmpOp CE a c b
  ("eqWord#", _) -> refuse "arity: eqWord# wants 2 args"
  ("neWord#", [a, c]) -> cmpOp CNE a c b
  ("neWord#", _) -> refuse "arity: neWord# wants 2 args"
  ("ltWord#", [a, c]) -> cmpOp CB a c b
  ("ltWord#", _) -> refuse "arity: ltWord# wants 2 args"
  ("leWord#", [a, c]) -> cmpOp CBE a c b
  ("leWord#", _) -> refuse "arity: leWord# wants 2 args"
  ("gtWord#", [a, c]) -> cmpOp CA a c b
  ("gtWord#", _) -> refuse "arity: gtWord# wants 2 args"
  ("geWord#", [a, c]) -> cmpOp CAE a c b
  ("geWord#", _) -> refuse "arity: geWord# wants 2 args"
  ("eqWord64#", [a, c]) -> cmpOp CE a c b
  ("eqWord64#", _) -> refuse "arity: eqWord64# wants 2 args"
  ("neWord64#", [a, c]) -> cmpOp CNE a c b
  ("neWord64#", _) -> refuse "arity: neWord64# wants 2 args"
  ("ltWord64#", [a, c]) -> cmpOp CB a c b
  ("ltWord64#", _) -> refuse "arity: ltWord64# wants 2 args"
  ("leWord64#", [a, c]) -> cmpOp CBE a c b
  ("leWord64#", _) -> refuse "arity: leWord64# wants 2 args"
  ("gtWord64#", [a, c]) -> cmpOp CA a c b
  ("gtWord64#", _) -> refuse "arity: gtWord64# wants 2 args"
  ("geWord64#", [a, c]) -> cmpOp CAE a c b
  ("geWord64#", _) -> refuse "arity: geWord64# wants 2 args"
  ("andI#", [a, c]) -> arith encAndRR a c b
  ("andI#", _) -> refuse "arity: andI# wants 2 args"
  ("and#", [a, c]) -> arith encAndRR a c b
  ("and#", _) -> refuse "arity: and# wants 2 args"
  ("orI#", [a, c]) -> arith encOrRR a c b
  ("orI#", _) -> refuse "arity: orI# wants 2 args"
  ("or#", [a, c]) -> arith encOrRR a c b
  ("or#", _) -> refuse "arity: or# wants 2 args"
  ("xorI#", [a, c]) -> arith encXorRR a c b
  ("xorI#", _) -> refuse "arity: xorI# wants 2 args"
  ("xor#", [a, c]) -> arith encXorRR a c b
  ("xor#", _) -> refuse "arity: xor# wants 2 args"
  -- See Note [Word-lane arithmetic and conversions].
  ("int2Word#", [a]) -> identMove a b
  ("int2Word#", _) -> refuse "arity: int2Word# wants 1 arg"
  ("word2Int#", [a]) -> identMove a b
  ("word2Int#", _) -> refuse "arity: word2Int# wants 1 arg"
  ("intToInt64#", [a]) -> identMove a b
  ("intToInt64#", _) -> refuse "arity: intToInt64# wants 1 arg"
  ("int64ToInt#", [a]) -> identMove a b
  ("int64ToInt#", _) -> refuse "arity: int64ToInt# wants 1 arg"
  ("int64ToWord64#", [a]) -> identMove a b
  ("int64ToWord64#", _) -> refuse "arity: int64ToWord64# wants 1 arg"
  ("word64ToInt64#", [a]) -> identMove a b
  ("word64ToInt64#", _) -> refuse "arity: word64ToInt64# wants 1 arg"
  ("word64ToWord#", [a]) -> identMove a b
  ("word64ToWord#", _) -> refuse "arity: word64ToWord# wants 1 arg"
  ("wordToWord64#", [a]) -> identMove a b
  ("wordToWord64#", _) -> refuse "arity: wordToWord64# wants 1 arg"
  ("word8ToWord#", [a]) -> identMove a b
  ("word8ToWord#", _) -> refuse "arity: word8ToWord# wants 1 arg"
  ("word16ToWord#", [a]) -> identMove a b
  ("word16ToWord#", _) -> refuse "arity: word16ToWord# wants 1 arg"
  ("word32ToWord#", [a]) -> identMove a b
  ("word32ToWord#", _) -> refuse "arity: word32ToWord# wants 1 arg"
  ("narrow8Word#", [a]) -> narrowMask 0xFF a b
  ("narrow8Word#", _) -> refuse "arity: narrow8Word# wants 1 arg"
  ("narrow16Word#", [a]) -> narrowMask 0xFFFF a b
  ("narrow16Word#", _) -> refuse "arity: narrow16Word# wants 1 arg"
  -- @narrow32Word#@ uses @SHL 32@\/@SHR 32@: x86-64 @AND r64, imm32@
  -- sign-extends the immediate, so @0xFFFFFFFF@ would be the identity.
  ("narrow32Word#", [a]) -> narrowMask32 a b
  ("narrow32Word#", _) -> refuse "arity: narrow32Word# wants 1 arg"
  ("plusWord#", [a, c]) -> arith encAddRR a c b
  ("plusWord#", _) -> refuse "arity: plusWord# wants 2 args"
  ("minusWord#", [a, c]) -> arith encSubRR a c b
  ("minusWord#", _) -> refuse "arity: minusWord# wants 2 args"
  ("timesWord#", [a, c]) -> arith encImulRR a c b
  ("timesWord#", _) -> refuse "arity: timesWord# wants 2 args"
  ("plusWord64#", [a, c]) -> arith encAddRR a c b
  ("plusWord64#", _) -> refuse "arity: plusWord64# wants 2 args"
  ("subWord64#", [a, c]) -> arith encSubRR a c b
  ("subWord64#", _) -> refuse "arity: subWord64# wants 2 args"
  ("timesWord64#", [a, c]) -> arith encImulRR a c b
  ("timesWord64#", _) -> refuse "arity: timesWord64# wants 2 args"
  ("quotWord64#", [a, c]) -> do
    b1 <- evalBinOperands a c b
    let b2 = emitB (encMovRR RAX R10) b1
        b3 = emitB (encXorRR RDX RDX) b2
    Right (emitB (encDivR R11) b3)
  ("quotWord64#", _) -> refuse "arity: quotWord64# wants 2 args"
  ("remWord64#", [a, c]) -> do
    b1 <- evalBinOperands a c b
    let b2 = emitB (encMovRR RAX R10) b1
        b3 = emitB (encXorRR RDX RDX) b2
        b4 = emitB (encDivR R11) b3
    Right (emitB (encMovRR RAX RDX) b4)
  ("remWord64#", _) -> refuse "arity: remWord64# wants 2 args"
  ("plusInt64#", [a, c]) -> arith encAddRR a c b
  ("plusInt64#", _) -> refuse "arity: plusInt64# wants 2 args"
  ("subInt64#", [a, c]) -> arith encSubRR a c b
  ("subInt64#", _) -> refuse "arity: subInt64# wants 2 args"
  ("timesInt64#", [a, c]) -> arith encImulRR a c b
  ("timesInt64#", _) -> refuse "arity: timesInt64# wants 2 args"
  ("quotInt64#", [a, c]) -> do
    b1 <- evalBinOperands a c b
    let b2 = emitB (encMovRR RAX R10) b1
        b3 = emitB encCqo b2
    Right (emitB (encIdivR R11) b3)
  ("quotInt64#", _) -> refuse "arity: quotInt64# wants 2 args"
  ("remInt64#", [a, c]) -> do
    b1 <- evalBinOperands a c b
    let b2 = emitB (encMovRR RAX R10) b1
        b3 = emitB encCqo b2
        b4 = emitB (encIdivR R11) b3
    Right (emitB (encMovRR RAX RDX) b4)
  ("remInt64#", _) -> refuse "arity: remInt64# wants 2 args"
  ("negateInt64#", [a]) -> do
    b1 <- emitArgInto env ctx RAX a b
    Right (emitB (encNegR RAX) b1)
  ("negateInt64#", _) -> refuse "arity: negateInt64# wants 1 arg"
  ("uncheckedIShl#", [a, c]) -> shiftOp encShlRI8 encShlByCL a c b
  ("uncheckedIShl#", _) -> refuse "arity: uncheckedIShl# wants 2 args"
  ("uncheckedIShr#", [a, c]) -> shiftOp encSarRI8 encSarByCL a c b
  ("uncheckedIShr#", _) -> refuse "arity: uncheckedIShr# wants 2 args"
  ("uncheckedShiftL#", [a, c]) -> shiftOp encShlRI8 encShlByCL a c b
  ("uncheckedShiftL#", _) -> refuse "arity: uncheckedShiftL# wants 2 args"
  ("uncheckedShiftRL#", [a, c]) -> shiftOp encShrRI8 encShrByCL a c b
  ("uncheckedShiftRL#", _) -> refuse "arity: uncheckedShiftRL# wants 2 args"
  ("uncheckedIShiftL#", [a, c]) -> shiftOp encShlRI8 encShlByCL a c b
  ("uncheckedIShiftL#", _) -> refuse "arity: uncheckedIShiftL# wants 2 args"
  ("uncheckedIShiftRA#", [a, c]) -> shiftOp encSarRI8 encSarByCL a c b
  ("uncheckedIShiftRA#", _) -> refuse "arity: uncheckedIShiftRA# wants 2 args"
  ("uncheckedIShiftRL#", [a, c]) -> shiftOp encShrRI8 encShrByCL a c b
  ("uncheckedIShiftRL#", _) -> refuse "arity: uncheckedIShiftRL# wants 2 args"
  -- See Note [Word bit-count and byteswap] in X86_64BinaryEncode.
  ("popCnt64#", [a]) -> bitOp encPopcntRR a b
  ("popCnt64#", _) -> refuse "arity: popCnt64# wants 1 arg"
  ("popCnt#", [a]) -> bitOp encPopcntRR a b
  ("popCnt#", _) -> refuse "arity: popCnt# wants 1 arg"
  ("clz64#", [a]) -> bitOp encLzcntRR a b
  ("clz64#", _) -> refuse "arity: clz64# wants 1 arg"
  ("clz#", [a]) -> bitOp encLzcntRR a b
  ("clz#", _) -> refuse "arity: clz# wants 1 arg"
  ("ctz64#", [a]) -> bitOp encTzcntRR a b
  ("ctz64#", _) -> refuse "arity: ctz64# wants 1 arg"
  ("ctz#", [a]) -> bitOp encTzcntRR a b
  ("ctz#", _) -> refuse "arity: ctz# wants 1 arg"
  ("byteSwap64#", [a]) -> bswapOp a b
  ("byteSwap64#", _) -> refuse "arity: byteSwap64# wants 1 arg"
  ("byteSwap#", [a]) -> bswapOp a b
  ("byteSwap#", _) -> refuse "arity: byteSwap# wants 1 arg"
  -- See Note [Double-precision floating point] in X86_64BinaryEncode:
  -- doubles ride GPRs as their @u64@ bit patterns; @XMM0@\/@XMM1@ are
  -- scratch. Result in @RAX@; scratch @R10@, @R11@ (@RCX@ for the
  -- two-@SETcc@ comparisons, as in 'shiftOp').
  ("+##", [a, c]) -> f64bin encAddsdRR a c b
  ("+##", _) -> refuse "arity: +## wants 2 args"
  ("-##", [a, c]) -> f64bin encSubsdRR a c b
  ("-##", _) -> refuse "arity: -## wants 2 args"
  ("*##", [a, c]) -> f64bin encMulsdRR a c b
  ("*##", _) -> refuse "arity: *## wants 2 args"
  ("/##", [a, c]) -> f64bin encDivsdRR a c b
  ("/##", _) -> refuse "arity: /## wants 2 args"
  ("negateDouble#", [a]) -> f64neg a b
  ("negateDouble#", _) -> refuse "arity: negateDouble# wants 1 arg"
  ("sqrtDouble#", [a]) -> f64sqrt a b
  ("sqrtDouble#", _) -> refuse "arity: sqrtDouble# wants 1 arg"
  ("==##", [a, c]) -> f64cmp2 CE CNP encAndRR a c b
  ("==##", _) -> refuse "arity: ==## wants 2 args"
  ("/=##", [a, c]) -> f64cmp2 CNE CP encOrRR a c b
  ("/=##", _) -> refuse "arity: /=## wants 2 args"
  ("<##", [a, c]) -> f64cmp2 CB CNP encAndRR a c b
  ("<##", _) -> refuse "arity: <## wants 2 args"
  ("<=##", [a, c]) -> f64cmp2 CBE CNP encAndRR a c b
  ("<=##", _) -> refuse "arity: <=## wants 2 args"
  (">##", [a, c]) -> f64cmp1 CA a c b
  (">##", _) -> refuse "arity: >## wants 2 args"
  (">=##", [a, c]) -> f64cmp1 CAE a c b
  (">=##", _) -> refuse "arity: >=## wants 2 args"
  ("int2Double#", [a]) -> do
    b1 <- emitArgInto env ctx R10 a b
    let b2 = emitB (encCvtsi2sdR64 0 R10) b1
    Right (emitB (encMovqFromXmm RAX 0) b2)
  ("int2Double#", _) -> refuse "arity: int2Double# wants 1 arg"
  ("word2Double#", [a]) -> f64word a b
  ("word2Double#", _) -> refuse "arity: word2Double# wants 1 arg"
  ("double2Int#", [a]) -> do
    b1 <- emitArgInto env ctx R10 a b
    let b2 = emitB (encMovqToXmm 0 R10) b1
    Right (emitB (encCvttsd2siR64 RAX 0) b2)
  ("double2Int#", _) -> refuse "arity: double2Int# wants 1 arg"
  ("tagToEnum#", [a]) -> do
    b1 <- emitArgInto env ctx RAX a b
    Right b1
  ("tagToEnum#", _) -> refuse "arity: tagToEnum# wants 1 arg"
  ("dataToTagSmall#", [a]) -> do
    b1 <- emitArgInto env ctx RAX a b
    Right b1
  ("dataToTagSmall#", _) -> refuse "arity: dataToTagSmall# wants 1 arg"
  -- See Note [Heap byte arrays].
  ("newByteArray#", [a]) -> byteNew a b
  ("newByteArray#", _) -> refuse "arity: newByteArray# wants 1 arg"
  ("writeWord8Array#", [a, c, d]) -> byteWrite a c d b
  ("writeWord8Array#", _) -> refuse "arity: writeWord8Array# wants 3 args"
  ("indexWord8Array#", [a, c]) -> byteIndex a c b
  ("indexWord8Array#", _) -> refuse "arity: indexWord8Array# wants 2 args"
  ("copyByteArray#", [a, c, d, e, f]) -> byteCopy a c d e f b
  ("copyByteArray#", _) -> refuse "arity: copyByteArray# wants 5 args"
  ("compareByteArrays#", [a, c, d, e, f]) -> byteCompare a c d e f b
  ("compareByteArrays#", _) -> refuse "arity: compareByteArrays# wants 5 args"
  ("unsafeFreezeByteArray#", [a]) -> identMove a b
  ("unsafeFreezeByteArray#", _) -> refuse "arity: unsafeFreezeByteArray# wants 1 arg"
  (name, _) -> refuse ("unsupported primop: " ++ name)
  where
    evalBinOperands a c b0 = do
      b1 <- emitArgInto env ctx R10 a b0
      let b2 = emitB (encMovStore R10 RBP primScratchSlot) b1
      b3 <- emitArgInto env ctx R11 c b2
      Right (emitB (encMovLoad R10 RBP primScratchSlot) b3)
    arith enc a c b0 = do
      b1 <- evalBinOperands a c b0
      Right (emitB (encMovRR RAX R10) (emitB (enc R10 R11) b1))
    cmpOp cond a c b0 = do
      b1 <- evalBinOperands a c b0
      let b2 = emitB (encCmpRR R10 R11) b1
          b3 = emitB (encSetCC cond RAX) b2
      Right (emitB (encMovzx8 RAX RAX) b3)
    -- See Note [Word-lane arithmetic and conversions]: the 64-bit
    -- machine model makes every conversion below the identity move.
    identMove a b0 = emitArgInto env ctx RAX a b0
    -- See Note [Word bit-count and byteswap] in X86_64BinaryEncode:
    -- @POPCNT@\/@LZCNT@\/@TZCNT r64, r64@ share the ModRM form, so the
    -- argument rides in @RAX@ as both source and destination.
    bitOp enc a b0 = do
      b1 <- emitArgInto env ctx RAX a b0
      Right (emitB (enc RAX RAX) b1)
    -- See Note [Word bit-count and byteswap] in X86_64BinaryEncode:
    -- @BSWAP@ takes no ModRM, so the single register is the whole form.
    bswapOp a b0 = do
      b1 <- emitArgInto env ctx RAX a b0
      Right (emitB (encBswapR RAX) b1)
    -- See Note [Double-precision floating point] in X86_64BinaryEncode:
    -- binary op through @XMM0@\/@XMM1@ (@ADDSD XMM0, XMM1@ shape),
    -- result bits back to @RAX@.
    f64bin enc a c b0 = do
      b1 <- evalBinOperands a c b0
      let b2 = emitB (encMovqToXmm 0 R10) b1
          b3 = emitB (encMovqToXmm 1 R11) b2
          b4 = emitB (enc 0 1) b3
      Right (emitB (encMovqFromXmm RAX 0) b4)
    -- See Note [Double-precision floating point]: @XORPD XMM0, XMM0@
    -- zeroes, then @SUBSD XMM0, XMM1@ negates through @XMM1@.
    f64neg a b0 = do
      b1 <- emitArgInto env ctx R10 a b0
      let b2 = emitB (encXorpdRR 0 0) b1
          b3 = emitB (encMovqToXmm 1 R10) b2
          b4 = emitB (encSubsdRR 0 1) b3
      Right (emitB (encMovqFromXmm RAX 0) b4)
    -- See Note [Double-precision floating point]: @SQRTSD XMM0, XMM0@.
    f64sqrt a b0 = do
      b1 <- emitArgInto env ctx R10 a b0
      let b2 = emitB (encMovqToXmm 0 R10) b1
          b3 = emitB (encSqrtsdR 0 0) b2
      Right (emitB (encMovqFromXmm RAX 0) b3)
    -- See Note [Double-precision floating point]: @UCOMISD@ plus two
    -- @SETcc@ combined (unordered-sensitive rows only); @RAX@\/@RCX@
    -- are zeroed before the flags read because @SETcc@ writes one byte.
    f64cmp2 cc1 cc2 comb a c b0 = do
      b1 <- evalBinOperands a c b0
      let b2 = emitB (encXorRR RAX RAX) b1
          b3 = emitB (encXorRR RCX RCX) b2
          b4 = emitB (encMovqToXmm 0 R10) b3
          b5 = emitB (encMovqToXmm 1 R11) b4
          b6 = emitB (encUcomisdRR 0 1) b5
          b7 = emitB (encSetCC cc1 RAX) b6
          b8 = emitB (encSetCC cc2 RCX) b7
      Right (emitB (comb RAX RCX) b8)
    -- See Note [Double-precision floating point]: @UCOMISD@ plus one
    -- @SETcc@ (unordered already reads false for @>@\/@>=@).
    f64cmp1 cc a c b0 = do
      b1 <- evalBinOperands a c b0
      let b2 = emitB (encXorRR RAX RAX) b1
          b3 = emitB (encMovqToXmm 0 R10) b2
          b4 = emitB (encMovqToXmm 1 R11) b3
          b5 = emitB (encUcomisdRR 0 1) b4
      Right (emitB (encSetCC cc RAX) b5)
    -- See Note [Double-precision floating point]: the @word2Double#@
    -- round-to-odd expansion (@TEST@\/@JS@ past the correction, else
    -- @t = (x>>1)|(x&1)@, convert signed, double).
    f64word a b0 = do
      b1 <- emitArgInto env ctx R10 a b0
      let (lBig, b2) = newLabelX b1
          (lDone, b3) = newLabelX b2
          b4 = emitB (encTestRR R10 R10) b3
          b5 = branchLocalX (encJccRel32 CS 0) lBig b4
          b6 = emitB (encCvtsi2sdR64 0 R10) b5
          b7 = branchLocalX (encJmpRel32 0) lDone b6
          b8 = defLabelX lBig b7
          b9 = emitB (encMovRR R11 R10) b8
          b10 = emitB (encShrRI8 R11 1) b9
          b11 = emitB (encAndRI32 R10 1) b10
          b12 = emitB (encOrRR R11 R10) b11
          b13 = emitB (encCvtsi2sdR64 0 R11) b12
          b14 = emitB (encAddsdRR 0 0) b13
          b15 = defLabelX lDone b14
      Right (emitB (encMovqFromXmm RAX 0) b15)
    narrowMask mask a b0 = do
      b1 <- emitArgInto env ctx RAX a b0
      Right (emitB (encAndRI32 RAX mask) b1)
    narrowMask32 a b0 = do
      b1 <- emitArgInto env ctx RAX a b0
      let b2 = emitB (encShlRI8 RAX 32) b1
      Right (emitB (encShrRI8 RAX 32) b2)
    -- See Note [General variable shifts] in X86_64BinaryEncode.
    shiftOp encI encR a c b0 = case c of
      MLitArg lit -> do
        v <- litWord lit
        b1 <- emitArgInto env ctx RAX a b0
        Right (emitB (encI RAX (fromIntegral (v .&. 63))) b1)
      MVarArg _ -> do
        b1 <- emitArgInto env ctx RAX a b0
        let b2 = emitB (encMovStore RAX RBP primScratchSlot) b1
        b3 <- emitArgInto env ctx RCX c b2
        let b4 = emitB (encMovLoad RAX RBP primScratchSlot) b3
        Right (emitB (encR RAX) b4)
    -- See Note [Heap byte arrays]: header cell on the @R15@ bump arena.
    byteNew a b0 = do
      b1 <- emitArgInto env ctx R10 a b0
      let b2 = emitB (encMovRR R11 R15) b1
          b3 = emitB (encMovStore R10 R15 0) b2
          b4 = emitB (encAddRI32 R10 7) b3
          b5 = emitB (encAndRI32 R10 (-8)) b4
          b6 = emitB (encAddRI32 R10 8) b5
          b7 = emitB (encMovRR RAX R11) b6
      Right (emitB (encAddRR R15 R10) b7)
    -- See Note [Heap byte arrays]: store one byte past the header.
    byteWrite a c d b0 = do
      b1 <- emitArgInto env ctx R8 a b0
      let b2 = emitB (encMovStore R8 RBP primScratchSlot) b1
      b3 <- emitArgInto env ctx R9 c b2
      let b4 = emitB (encMovLoad R8 RBP primScratchSlot) b3
      b5 <- emitArgInto env ctx R10 d b4
      let b6 = emitB (encAddRR R8 R9) b5
          b7 = emitB (encAddRI32 R8 8) b6
          b8 = emitB (encStoreM8 R10 R8 0) b7
      Right (emitB (encXorRR RAX RAX) b8)
    -- See Note [Heap byte arrays]: zero-extended byte load.
    byteIndex a c b0 = do
      b1 <- evalBinOperands a c b0
      let b2 = emitB (encAddRR R10 R11) b1
          b3 = emitB (encAddRI32 R10 8) b2
      Right (emitB (encMovzx8Mem RAX R10 0) b3)
    -- See Note [Heap byte arrays]: byte copy loop, result @0@.
    byteCopy a c d e f b0 = do
      (b1, lDone, lLoop) <- bytePtrPair a c d e f b0
      let b2 = emitB (encMovzx8Mem R11 R8 0) b1
          b3 = emitB (encStoreM8 R11 R9 0) b2
          b4 = emitB (encAddRI32 R8 1) b3
          b5 = emitB (encAddRI32 R9 1) b4
          b6 = emitB (encSubRI32 R10 1) b5
          b7 = branchLocalX (encJccRel32 CNE 0) lLoop b6
          b8 = defLabelX lDone b7
      Right (emitB (encXorRR RAX RAX) b8)
    -- See Note [Heap byte arrays]: first-difference compare, @memcmp@ order.
    byteCompare a c d e f b0 = do
      (b1, lDone, lLoop) <- bytePtrPair a c d e f b0
      let (lDiff, b2) = newLabelX b1
          (lEnd, b3) = newLabelX b2
          b4 = emitB (encMovzx8Mem R11 R8 0) b3
          b5 = emitB (encMovzx8Mem RCX R9 0) b4
          b6 = emitB (encCmpRR R11 RCX) b5
          b7 = branchLocalX (encJccRel32 CNE 0) lDiff b6
          b8 = emitB (encAddRI32 R8 1) b7
          b9 = emitB (encAddRI32 R9 1) b8
          b10 = emitB (encSubRI32 R10 1) b9
          b11 = branchLocalX (encJccRel32 CNE 0) lLoop b10
          b12 = defLabelX lDone b11
          b13 = emitB (encXorRR RAX RAX) b12
          b14 = branchLocalX (encJmpRel32 0) lEnd b13
          b15 = defLabelX lDiff b14
          b16 = emitB (encMovRR RAX R11) b15
          b17 = emitB (encSubRR RAX RCX) b16
          b18 = defLabelX lEnd b17
      Right b18
    -- | Stage two @(array, index)@ pairs into pointer registers and emit
    -- the counted-loop head: returns the body with @R8@\/@R9@ pointing
    -- at the first bytes, @R10@ holding the count, and the @(done, loop)@
    -- labels with the empty-count exit plus the loop label defined.
    bytePtrPair a c d e f b0 = do
      b1 <- emitArgInto env ctx R8 a b0
      let b2 = emitB (encMovStore R8 RBP primScratchSlot) b1
      b3 <- emitArgInto env ctx R9 c b2
      let b4 = emitB (encMovLoad R8 RBP primScratchSlot) b3
          b5 = emitB (encAddRR R8 R9) b4
          b6 = emitB (encAddRI32 R8 8) b5
          b7 = emitB (encMovStore R8 RBP primScratchSlot) b6
      b8 <- emitArgInto env ctx R9 d b7
      let b9 = emitB (encMovStore R9 RBP tmpSlot) b8
      b10 <- emitArgInto env ctx R10 e b9
      let b11 = emitB (encMovLoad R9 RBP tmpSlot) b10
          b12 = emitB (encAddRR R9 R10) b11
          b13 = emitB (encAddRI32 R9 8) b12
          b14 = emitB (encMovLoad R8 RBP primScratchSlot) b13
      b15 <- emitArgInto env ctx R10 f b14
      let (lDone, b16) = newLabelX b15
          (lLoop, b17) = newLabelX b16
          b18 = emitB (encTestRR R10 R10) b17
          b19 = branchLocalX (encJccRel32 CE 0) lDone b18
          b20 = defLabelX lLoop b19
      Right (b20, lDone, lLoop)

-- ------------------------------------------------------------ expressions

-- | Resolve a callee to its GOT symbol. Locally-bound values are
-- refused (no shadowing: a local applied as a function is outside the
-- subset).
resolveCall :: Env -> Ctx -> MstgIdent -> Either String String
resolveCall env _ctx ident
  | Map.member ident (envRegs env)
      || Map.member ident (envSlots env)
      || Map.member ident (envThunks env) =
      refuse ("cannot apply a locally-bound value as a function: " ++ show ident)
  | otherwise = case Map.lookup (miName ident) (envInfoIds env) of
      Just _ -> Right ("fn." ++ miName ident)
      Nothing -> refuse ("unknown call target: " ++ show ident)

-- | Stage an argument vector into caller scratch slots @-8..-8*k@ so
-- thunk forcing on later arguments never clobbers earlier lanes.
stageArgs :: String -> Int -> Env -> Ctx -> [MstgArg] -> AsmX -> Either String AsmX
stageArgs label maxArity env ctx args b0
  | length args > maxArity = refuse label
  | otherwise = do
      _ <- checkX86StagingCount maxArity
      go (0 :: Int) args b0
  where
    go _ [] b = Right b
    go i (a : rest) b = do
      b1 <- emitArgInto env ctx RAX a b
      go (i + 1) rest (emitB (encMovStore RAX RBP (scratchOff i)) b1)

-- | Load staged arguments into @argRegs@; arguments 7 and 8 additionally
-- go to the outgoing area @[RSP+0]@\/@[RSP+8]@ and to our own incoming
-- slots @[RBP+16]@\/@[RBP+24]@ (the tail loop re-reads them from there).
emitCallArgs :: Env -> Ctx -> [MstgArg] -> AsmX -> Either String AsmX
emitCallArgs env ctx args b0 = do
  b1 <- stageArgs "call arity exceeds 8 arguments" 8 env ctx args b0
  let n = length args
      -- Total: 'zip' over the (statically 6-long) register table can never
      -- index out of bounds; 'stageArgs' already refused arities above 8.
      loadReg acc (i, r) = emitB (encMovLoad r RBP (scratchOff i)) acc
      -- Total: explicit strict recursion over loaded registers (no bare 'foldl'').
      loadAllRegs a [] = a
      loadAllRegs a (pr : rest) =
        let a' = loadReg a pr in a' `seq` loadAllRegs a' rest
      b2 = loadAllRegs b1 (zip [0 ..] (take (min n 6) argRegs))
      storeStack acc i =
        let a1 = emitB (encMovLoad RAX RBP (scratchOff i)) acc
            a2 = emitB (encMovStore RAX RBP (16 + 8 * (i - 6))) a1
         in emitB (encMovStore RAX RSP (8 * (i - 6))) a2
      -- Total: explicit strict recursion over stack slots (no bare 'foldl'').
      storeAllStack :: AsmX -> Int -> AsmX
      storeAllStack a i
        | i >= n = a
        | otherwise =
            let a' = storeStack a i in a' `seq` storeAllStack a' (i + 1)
      b3 = storeAllStack b2 6
  Right b3

-- | Emit a GOT-indirect call; tail self-calls become a loop jump.
emitCall :: Env -> Ctx -> MstgIdent -> [MstgArg] -> Bool -> Int -> AsmX -> Either String AsmX
emitCall env ctx fun args isTail loopLabel b
  | isTail && notLocal && ("fn." ++ miName fun) == envSelf env = do
      b1 <- emitCallArgs env ctx args b
      Right (branchLocalX (encJmpRel32 0) loopLabel b1)
  | Map.member fun (envThunks env) =
      refuse ("cannot apply a thunk as a function: " ++ show fun)
  | Map.member fun (envRegs env) || Map.member fun (envSlots env) =
      emitApply env ctx fun args b
  | otherwise = do
      sym <- resolveCall env ctx fun
      b1 <- emitCallArgs env ctx args b
      Right (emitFixupX (encCallMemRip 0) X86Got32 sym 0 b1)
  where
    notLocal =
      not (Map.member fun (envRegs env))
        && not (Map.member fun (envSlots env))
        && not (Map.member fun (envThunks env))

-- | Generic closure application: the callee is a heap @KindFun@
-- closure pointer. Loads the header, extracts the @InfoId@ with
-- @SHR #32@, addresses @__ghc_entry_got@, and calls through the slot
-- with the closure in @RDI@ and arguments from @RSI@.
emitApply :: Env -> Ctx -> MstgIdent -> [MstgArg] -> AsmX -> Either String AsmX
emitApply env ctx cloIdent args b = do
  loc <- lookupVar env cloIdent
  b1 <- stageArgs "closure application exceeds 7 arguments" 7 env ctx args b
  let n = length args
      b2 = emitVarMove RDI loc b1
      -- Total: 'zip' over the (statically 5-long) apply table can never
      -- index out of bounds; 'stageArgs' already refused arities above 7.
      loadA acc (i, r) = emitB (encMovLoad r RBP (scratchOff i)) acc
      -- Total: explicit strict recursion over loaded registers (no bare 'foldl'').
      loadAllA a [] = a
      loadAllA a (pr : rest) =
        let a' = loadA a pr in a' `seq` loadAllA a' rest
      b3 = loadAllA b2 (zip [0 ..] (take (min n 5) applyRegs))
      storeS acc i =
        let a1 = emitB (encMovLoad RAX RBP (scratchOff i)) acc
            a2 = emitB (encMovStore RAX RBP (16 + 8 * (i - 5))) a1
         in emitB (encMovStore RAX RSP (8 * (i - 5))) a2
      -- Total: explicit strict recursion over stack slots (no bare 'foldl'').
      storeAllS :: AsmX -> Int -> AsmX
      storeAllS a i
        | i >= n = a
        | otherwise =
            let a' = storeS a i in a' `seq` storeAllS a' (i + 1)
      b4 = storeAllS b3 5
      b5 = emitB (encMovLoad R10 RDI 0) b4
      b6 = emitB (encShrRI8 R10 32) b5
      b7 = emitFixupX (encLeaRip R11 0) X86Got32 ghcEntryGotX86 0 b6
      b8 = emitB (encMovSIBLoad R11 R11 R10 3) b7
  Right (emitB (encCallR R11) b8)

-- | Move a variable (or force a thunk variable) into a register.
-- Forcing a thunk loads its self-contained cell into @RDI@ and calls
-- the stub through @__ghc_entry_got[stubSlot]@; the result is in @RAX@.
emitVarInto :: Env -> Ctx -> Reg -> MstgIdent -> AsmX -> Either String AsmX
emitVarInto env ctx dst ident b =
  case Map.lookup ident (envThunks env) of
    Just (cellOff, stubSlot) -> do
      sym <- maybe (refuse "internal: thunk stub symbol missing") Right (Map.lookup stubSlot (ctxStubSyms ctx))
      let b1 = emitB (encMovLoad RDI RBP cellOff) b
          b2 = emitFixupX (encCallMemRip 0) X86Got32 sym 0 b1
      Right (if dst == RAX then b2 else emitB (encMovRR dst RAX) b2)
    Nothing -> do
      loc <- lookupVar env ident
      Right (emitVarMove dst loc b)

-- | Expression lowering. Result lands in @RAX@ (tuples: @RAX@, @RDX@,
-- @RCX@, @R8@). 'isTail' enables self-tail-call loops to 'loopLabel'.
emitExpr :: Env -> MstgExpr -> Bool -> Int -> Ctx -> AsmX -> Either String AsmX
emitExpr env expr isTail loopLabel ctx b = case expr of
  MLit lit -> do
    v <- litWord lit
    Right (emitB (encMovAbs64 RAX v) b)
  MVar ident -> emitVarInto env ctx RAX ident b
  MApp fun args -> emitCall env ctx fun args isTail loopLabel b
  MDirectCall fun args _ -> emitCall env ctx fun args isTail loopLabel b
  MPureRecCall fun args _ _ -> emitCall env ctx fun args isTail loopLabel b
  MOp (MPrimOp name) args _ _ -> emitPrimOp env ctx name args b
  MOp op _ _ _ -> refuse ("unsupported operation: " ++ show op)
  MUnboxedReturn _ args -> emitTupleArgs env ctx args b
  MLet rec binds body -> emitLet env rec binds body isTail loopLabel ctx b
  MLetNoEscape rec binds body -> emitLet env rec binds body isTail loopLabel ctx b
  MCase scrut bndr altType alts -> emitCase env scrut bndr altType alts isTail loopLabel ctx b
  MCon con args -> emitAllocCon env ctx con args b
  MAllocCon _ con args -> emitAllocCon env ctx con args b
  MTick _ inner -> emitExpr env inner isTail loopLabel ctx b
  MChargeBytes _ inner -> emitExpr env inner isTail loopLabel ctx b
  MSpeculativeEval _ fast _ -> emitExpr env fast isTail loopLabel ctx b
  MAllocSelector n con scrut -> emitSelector env ctx n con scrut b
  MRegionVirtualCon con args -> emitAllocCon env ctx con args b
  MTmcLoop {} -> refuse "MTmcLoop needs --opt-mstg worker-tier desugaring first"
  MManagedSlice {} -> refuse "MManagedSlice is outside the native subset"
  MSimdCountedLoop {} -> refuse "MSimdCountedLoop is outside the native subset"
  MMakeHaskellWeak {} -> refuse "MMakeHaskellWeak is outside the native subset"

emitTupleArgs :: Env -> Ctx -> [MstgArg] -> AsmX -> Either String AsmX
emitTupleArgs env ctx args b0 = do
  b1 <- stageArgs "unboxed tuple exceeds 4 lanes" 4 env ctx args b0
  let n = length args
  -- Total: 'zip' over the (statically 4-long) lane table can never index
  -- out of bounds; 'stageArgs' already refused arities above 4.
  Right (loadLanes b1 (zip [0 ..] (take n laneRegs)))
  where
    -- Total: explicit strict recursion over tuple lanes (no bare 'foldl'').
    loadLanes a [] = a
    loadLanes a ((i, r) : rest) =
      let a' = emitB (encMovLoad r RBP (scratchOff i)) a
      in a' `seq` loadLanes a' rest

-- | Single-field selector: @rax = payload[n]@ of the heap object.
-- Applied to a thunk variable this projects the memo cell itself
-- (never forcing), which is the sanctioned primitive for observing
-- memo state (@done@).
emitSelector :: Env -> Ctx -> Int -> MstgIdent -> MstgArg -> AsmX -> Either String AsmX
emitSelector env ctx n _con scrut b = case scrut of
  MVarArg ident -> case Map.lookup ident (envThunks env) of
    Just (cellOff, _) ->
      Right
        ( emitB (encMovLoad RAX R10 (8 * (n + 1)))
            (emitB (encMovLoad R10 RBP cellOff) b)
        )
    Nothing -> strictPath
  MLitArg _ -> refuse "selector over a literal is outside the native subset"
  where
    strictPath = do
      b1 <- emitArgInto env ctx R10 scrut b
      Right (emitB (encMovLoad RAX R10 (8 * (n + 1))) b1)

-- ------------------------------------------------------------ module context

-- | Per-constructor layout: 'InfoId', tag, closure kind.
data ConInfo = ConInfo
  { ciId :: InfoId
  , ciTag :: Word16
  , ciKind :: ClosureKind
  }
  deriving (Eq, Show)

-- | A captured variable: the ident plus the stub slot when the capture
-- is itself a (cell-pointer) thunk, 'Nothing' for strict values.
type Capture = (MstgIdent, Maybe InfoId)

-- | Module-level lowering context (everything 'emitExpr' needs beyond 'Env').
data Ctx = Ctx
  { ctxArch :: ArchABI
  , ctxConInfo :: Map.Map String ConInfo
  , ctxFunSlots :: Map.Map String InfoId
  -- | Let-thunk stubs keyed by @show body@:
  -- @(stubSym, InfoId, body, captures)@.
  , ctxThunkMap :: Map.Map String (String, InfoId, MstgExpr, [Capture])
  , ctxSelTargets :: [MstgIdent]
  -- | Stub 'InfoId' to stub symbol (for thunk-forcing calls).
  , ctxStubSyms :: Map.Map InfoId String
  }

-- | True when a zero-arg @let@ binding needs a heap memo cell: lifted
-- (@ptr@\/@lifted@) bindings or bindings explicitly inspected via a selector.
-- Unlifted scalar (@int@\/@word@) bindings evaluate strictly into frame slots.
needsHeapThunk :: [MstgIdent] -> MstgBinder -> Bool
needsHeapThunk selIds b =
  binderReps b `elem` [[MstgRep "ptr"], [MstgRep "lifted"]]
    || binderIdent b `elem` selIds

-- | Collect variables scrutinized by @MAllocSelector@\/@MSelector@.
-- Every 'MstgExpr'\/'MstgRhs' constructor is matched explicitly (no silent
-- catch-all), so a future constructor trips @-Wincomplete-patterns@ instead
-- of silently skipping a nested selector target.
collectSelectorTargets :: MstgExpr -> [MstgIdent]
collectSelectorTargets expr = case expr of
  MAllocSelector _ _ (MVarArg i) -> [i]
  MAllocSelector _ _ (MLitArg _) -> []
  MLet _ binds body -> concatMap rhsSels binds ++ collectSelectorTargets body
  MLetNoEscape _ binds body -> concatMap rhsSels binds ++ collectSelectorTargets body
  MCase scrut _ _ alts -> collectSelectorTargets scrut ++ concatMap (\(MstgAlt _ _ rhs) -> collectSelectorTargets rhs) alts
  MTick _ inner -> collectSelectorTargets inner
  MChargeBytes _ inner -> collectSelectorTargets inner
  MSpeculativeEval _ fast fallback -> collectSelectorTargets fast ++ collectSelectorTargets fallback
  MTmcLoop _ _ body _ _ _ -> collectSelectorTargets body
  MSimdCountedLoop _ _ _ body -> collectSelectorTargets body
  MApp _ _ -> []
  MVar _ -> []
  MLit _ -> []
  MCon _ _ -> []
  MOp _ _ _ _ -> []
  MDirectCall _ _ _ -> []
  MPureRecCall _ _ _ _ -> []
  MUnboxedReturn _ _ -> []
  MAllocCon _ _ _ -> []
  MRegionVirtualCon _ _ -> []
  MManagedSlice _ _ _ -> []
  MMakeHaskellWeak _ _ _ -> []
  where
    rhsSels (MstgBind _ rhs) = case rhs of
      MSelector _ _ (MVarArg i) -> [i]
      MSelector _ _ (MLitArg _) -> []
      MClosure _ _ _ _ body _ _ -> collectSelectorTargets body
      MThunk inner -> collectSelectorTargets inner
      MSingleEntry inner -> collectSelectorTargets inner
      MConRhs _ _ _ _ -> []

-- | All top-level function binders in a module (refuses non-function items).
collectFns :: MstgModule -> Either String [(MstgBinder, MstgRhs)]
collectFns mm = concat <$> mapM itemFns (mstgItems mm)
  where
    itemFns (MBindGroup _ binds) = mapM bindFn binds
    itemFns (MStringItem b _) = refuse ("string items are outside the native subset: " ++ miName (binderIdent b))
    bindFn (MstgBind b rhs@(MClosure {})) = Right (b, rhs)
    bindFn (MstgBind b _) = refuse ("top-level non-function binding is outside the native subset: " ++ miName (binderIdent b))

-- | Walk an expression collecting heap let-thunk bodies (@show@-keyed).
-- Every 'MstgExpr'\/'MstgRhs' constructor is matched explicitly (no silent
-- catch-all), so a future constructor trips @-Wincomplete-patterns@ instead
-- of silently dropping a nested thunk body.
collectThunks :: [MstgIdent] -> MstgExpr -> [(String, MstgExpr)]
collectThunks selIds expr = case expr of
  MLet _ binds body -> concatMap rhsThunks binds ++ collectThunks selIds body
  MLetNoEscape _ binds body -> concatMap rhsThunks binds ++ collectThunks selIds body
  MCase scrut _ _ alts -> collectThunks selIds scrut ++ concatMap (\(MstgAlt _ _ rhs) -> collectThunks selIds rhs) alts
  MTick _ inner -> collectThunks selIds inner
  MChargeBytes _ inner -> collectThunks selIds inner
  MSpeculativeEval _ fast fallback -> collectThunks selIds fast ++ collectThunks selIds fallback
  MTmcLoop _ _ body _ _ _ -> collectThunks selIds body
  MSimdCountedLoop _ _ _ body -> collectThunks selIds body
  MAllocSelector _ _ _ -> []
  MApp _ _ -> []
  MVar _ -> []
  MLit _ -> []
  MCon _ _ -> []
  MOp _ _ _ _ -> []
  MDirectCall _ _ _ -> []
  MPureRecCall _ _ _ _ -> []
  MUnboxedReturn _ _ -> []
  MAllocCon _ _ _ -> []
  MRegionVirtualCon _ _ -> []
  MManagedSlice _ _ _ -> []
  MMakeHaskellWeak _ _ _ -> []
  where
    rhsThunks (MstgBind b rhs) = case rhs of
      MClosure _ _ _ [] body _ _
        | needsHeapThunk selIds b -> (show body, body) : collectThunks selIds body
        | otherwise -> collectThunks selIds body
      MThunk inner
        | needsHeapThunk selIds b -> (show inner, inner) : collectThunks selIds inner
        | otherwise -> collectThunks selIds inner
      MSingleEntry inner
        | needsHeapThunk selIds b -> (show inner, inner) : collectThunks selIds inner
        | otherwise -> collectThunks selIds inner
      MClosure _ _ _ _ body _ _ -> collectThunks selIds body
      MSelector _ _ _ -> []
      MConRhs _ _ _ _ -> []

-- ------------------------------------------------------------ let / case / con

-- | Exactly one slot, or an internal error.
singleSlot :: [Int] -> Either String Int
singleSlot [off] = Right off
singleSlot _ = refuse "internal: slot allocation mismatch"

allocSlots :: Env -> Int -> Either String [Int]
allocSlots env n = do
  let used = usedSlots env
  if n < 0 || used + n > maxSlots
    then refuse "frame overflow: too many live let-bound scalars"
    else planX86SpillRun used n

-- | Lower @let@\/@let-no-escape@. Strict values spill to frame slots;
-- zero-argument closures become memoized GOT-forced thunk cells.
emitLet :: Env -> Bool -> [MstgBind] -> MstgExpr -> Bool -> Int -> Ctx -> AsmX -> Either String AsmX
emitLet env rec binds body isTail loopLabel ctx b
  | rec = refuse "recursive let is outside the native subset (use top-level recursion)"
  | otherwise = do
      offs <- allocSlots env (length binds)
      (env2, b2) <- bindAll env offs binds b
      emitExpr env2 body isTail loopLabel ctx b2
  where
    bindAll e [] [] acc = Right (e, acc)
    bindAll e (off : rest) (MstgBind binder rhs : more) acc = do
      (e2, acc2) <- bindOne e off binder rhs acc
      bindAll e2 rest more acc2
    bindAll _ _ _ _ = refuse "internal: let slot/bind count mismatch"
    bindOne e off binder rhs acc = case rhs of
      MClosure _ _ _ (_ : _) _ _ _ -> refuse ("local function is outside the native subset: " ++ miName (binderIdent binder))
      MClosure _ _ _ [] fbody _ _ -> bindZeroArg e off binder fbody acc
      MThunk fbody -> bindZeroArg e off binder fbody acc
      MSingleEntry fbody -> bindZeroArg e off binder fbody acc
      MConRhs _ con args _ -> do
        b1 <- emitAllocCon e ctx con args acc
        Right (e {envSlots = Map.insert (binderIdent binder) off (envSlots e)}, emitSpill off b1)
      MSelector n con scrut -> do
        b1 <- emitSelector e ctx n con scrut acc
        Right (e {envSlots = Map.insert (binderIdent binder) off (envSlots e)}, emitSpill off b1)
    bindZeroArg e off binder fbody acc
      | needsHeapThunk (ctxSelTargets ctx) binder = bindThunk e off binder fbody acc
      | otherwise = do
          b1 <- emitExpr e fbody False 0 ctx acc
          Right (e {envSlots = Map.insert (binderIdent binder) off (envSlots e)}, emitSpill off b1)
    bindThunk e off binder fbody acc = do
      let key = show fbody
      (_, stubSlot, _, caps) <- maybe (refuse "internal: thunk stub missing") Right (Map.lookup key (ctxThunkMap ctx))
      let hdr = packClosureHeader stubSlot 0 KindThunk
          b1 = emitB (encMovAbs64 R10 hdr) acc
          b2 = emitB (encMovStore R10 R15 0) b1
          b3 = emitB (encMovRI32 R10 0) b2
          b4 = emitB (encMovStore R10 R15 8) b3
          b5 = emitB (encMovStore R10 R15 16) b4
      (_, bCaps) <- storeThunkCaps e (0 :: Int) caps b5
      let cellBytes = 24 + 8 * length caps
          b6 = emitB (encMovStore R15 RBP off) bCaps
          b7 = emitB (encAddRI32 R15 (fromIntegral cellBytes)) b6
          e2 = e {envThunks = Map.insert (binderIdent binder) (off, stubSlot) (envThunks e)}
      Right (e2, b7)
    storeThunkCaps e2 _ [] acc = Right (e2, acc)
    storeThunkCaps e2 idx ((ident, mbStub) : rest) acc = do
      acc1 <- case mbStub of
        Just _ -> case Map.lookup ident (envThunks e2) of
          Just (cellOff, _) -> Right (emitB (encMovLoad R10 RBP cellOff) acc)
          Nothing -> refuse ("thunk capture shape mismatch: " ++ show ident)
        Nothing -> do
          loc <- lookupVar e2 ident
          Right (emitVarMove R10 loc acc)
      storeThunkCaps e2 (idx + 1) rest (emitB (encMovStore R10 R15 (24 + 8 * idx)) acc1)

-- | Lower @case@: unboxed comparisons, ADT tag dispatch, tuple
-- lanes, and default fallthrough. Payload binders spill to frame slots.
emitCase :: Env -> MstgExpr -> MstgBinder -> MstgAltType -> [MstgAlt] -> Bool -> Int -> Ctx -> AsmX -> Either String AsmX
emitCase env scrut bndr altType alts isTail loopLabel ctx b = case altType of
  MMultiAlt _ -> emitTupleCase env scrut bndr alts isTail loopLabel ctx b
  MAlgAlt _ -> emitTagCase env scrut bndr alts isTail loopLabel ctx b
  MPrimAlt _ -> emitPrimCase env scrut bndr alts isTail loopLabel ctx b
  MPolyAlt -> emitPrimCase env scrut bndr alts isTail loopLabel ctx b

emitTupleCase :: Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Bool -> Int -> Ctx -> AsmX -> Either String AsmX
emitTupleCase env scrut _bndr alts isTail loopLabel ctx b = case alts of
  [MstgAlt MDefaultAlt binders rhs] -> do
    b1 <- emitExpr env scrut False 0 ctx b
    bindTuple env binders rhs b1
  _ -> refuse "unboxed-tuple case wants a single default alternative"
  where
    bindTuple e binders rhs acc = do
      if length binders > 4
        then refuse "unboxed tuple exceeds 4 lanes"
        else Right ()
      offs <- allocSlots e (length binders)
      -- Total: zipping offsets with the (statically 4-long) lane table can
      -- never index out of bounds; longer binders were refused above.
      let pairs = zip offs (take (length offs) laneRegs)
          e2 =
            e
              { envSlots =
                  Map.fromList (zip (map binderIdent binders) offs)
                    `Map.union` envSlots e
              }
          acc1 = storeAll acc pairs
          storeLane a (off, r) = emitB (encMovStore r RBP off) a
          -- Total: explicit strict recursion over spill lanes (no bare 'foldl'').
          storeAll a [] = a
          storeAll a (pr : rest) =
            let a' = storeLane a pr in a' `seq` storeAll a' rest
      emitExpr e2 rhs isTail loopLabel ctx acc1

-- | Lower @case@ on an unboxed scalar: @MLitAlt@ chains plus an
-- optional trailing @MDefaultAlt@. The scrutinee spills to a frame
-- slot first so every alternative observes the same value.
emitPrimCase :: Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Bool -> Int -> Ctx -> AsmX -> Either String AsmX
emitPrimCase env scrut bndr alts isTail loopLabel ctx b = do
  b1 <- emitExpr env scrut False 0 ctx b
  offs0 <- allocSlots env 1
  off <- singleSlot offs0
  let b2 = emitSpill off b1
      e0 = env {envSlots = Map.insert (binderIdent bndr) off (envSlots env)}
      (lEnd, b3) = newLabelX b2
  emitAlts e0 off lEnd alts b3
  where
    emitAlts _ _ lEnd [] acc = Right (defLabelX lEnd acc)
    emitAlts e off lEnd (MstgAlt MDefaultAlt binders rhs : rest) acc = do
      (e2, acc1) <- bindExtra e binders off acc
      acc2 <- emitExpr e2 rhs isTail loopLabel ctx acc1
      emitAlts e off lEnd rest (branchLocalX (encJmpRel32 0) lEnd acc2)
    emitAlts e off lEnd (MstgAlt (MLitAlt lit) binders rhs : rest) acc = do
      v <- litWord lit
      (e2, acc1) <- bindExtra e binders off acc
      let (lNext, acc2) = newLabelX acc1
          acc3 = cmpLit off v lNext acc2
      acc4 <- emitExpr e2 rhs isTail loopLabel ctx acc3
      emitAlts e off lEnd rest (defLabelX lNext (branchLocalX (encJmpRel32 0) lEnd acc4))
    emitAlts _ _ _ (MstgAlt (MDataAlt _) _ _ : _) _ =
      refuse "data alternative in an unboxed case (use MAlgAlt)"
    cmpLit slot v lNext acc =
      let sv = fromIntegral v :: Int
          acc0 = emitB (encMovLoad R10 RBP slot) acc
       in if sv >= -128 && sv <= 127
            then branchLocalX (encJccRel32 CNE 0) lNext (emitB (encCmpRI8 R10 (fromIntegral sv)) acc0)
            else
              if sv >= -2147483648 && sv <= 2147483647
                then branchLocalX (encJccRel32 CNE 0) lNext (emitB (encCmpRI32 R10 (fromIntegral sv)) acc0)
                else
                  branchLocalX (encJccRel32 CNE 0) lNext
                    ( emitB (encCmpRR R10 R11)
                        (emitB (encMovLoad R10 RBP slot) (emitB (encMovAbs64 R11 v) acc))
                    )
    bindExtra e [] _ acc = Right (e, acc)
    bindExtra e (binder : _) slot acc = do
      offs2 <- allocSlots e 1
      off2 <- singleSlot offs2
      let acc1 = emitB (encMovStore R10 RBP off2) (emitB (encMovLoad R10 RBP slot) acc)
      Right (e {envSlots = Map.insert (binderIdent binder) off2 (envSlots e)}, acc1)

-- | Lower @case@ on a heap constructor: load the header, shift out
-- the tag, chain @MDataAlt@ comparisons, fall through to @MDefaultAlt@.
-- Payload fields spill to frame slots inside each matched arm.
emitTagCase :: Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Bool -> Int -> Ctx -> AsmX -> Either String AsmX
emitTagCase env scrut bndr alts isTail loopLabel ctx b = do
  b1 <- emitExpr env scrut False 0 ctx b
  ptrOffs <- allocSlots env 1
  ptrOff <- singleSlot ptrOffs
  let b2 = emitSpill ptrOff b1
      e0 = env {envSlots = Map.insert (binderIdent bndr) ptrOff (envSlots env)}
      (lEnd, b3) = newLabelX b2
  emitAlts e0 ptrOff lEnd alts b3
  where
    emitAlts _ _ lEnd [] acc = Right (defLabelX lEnd acc)
    emitAlts e ptrOff lEnd (MstgAlt MDefaultAlt binders rhs : rest) acc = do
      let accPtr = emitB (encMovLoad R10 RBP ptrOff) acc
      (e2, acc1) <- bindPayload e binders accPtr
      acc2 <- emitExpr e2 rhs isTail loopLabel ctx acc1
      emitAlts e ptrOff lEnd rest (branchLocalX (encJmpRel32 0) lEnd acc2)
    emitAlts e ptrOff lEnd (MstgAlt (MDataAlt con) binders rhs : rest) acc = do
      ConInfo _ tag _ <- maybe (refuse ("unknown constructor: " ++ miName con)) Right (Map.lookup (miName con) (ctxConInfo ctx))
      let (lNext, acc0) = newLabelX acc
          accPtr = emitB (encMovLoad R10 RBP ptrOff) acc0
          accHdr = emitB (encMovLoad R11 R10 0) accPtr
          accShr = emitB (encShrRI8 R11 8) accHdr
          accMsk = emitB (encAndRI32 R11 0xFFFF) accShr
          accCmp = branchLocalX (encJccRel32 CNE 0) lNext (emitB (encCmpRI32 R11 (fromIntegral tag)) accMsk)
      (e2, acc1) <- bindPayload e binders accCmp
      acc2 <- emitExpr e2 rhs isTail loopLabel ctx acc1
      emitAlts e ptrOff lEnd rest (defLabelX lNext (branchLocalX (encJmpRel32 0) lEnd acc2))
    emitAlts _ _ _ (MstgAlt (MLitAlt _) _ _ : _) _ =
      refuse "literal alternative in an algebraic case (use MPrimAlt)"
    bindPayload e [] acc = Right (e, acc)
    bindPayload e binders acc = do
      offs <- allocSlots e (length binders)
      let pairs = zip binders offs
          e2 = e {envSlots = foldr (\(bd, off) m -> Map.insert (binderIdent bd) off m) (envSlots e) pairs}
          emitLoad a (bd, off) =
            emitB (encMovStore R11 RBP off)
              (emitB (encMovLoad R11 R10 (8 * (fieldIndex bd binders + 1))) a)
          -- Total: explicit strict recursion over payload lanes (no bare 'foldl'').
          loadAll a [] = a
          loadAll a (pr : rest) =
            let a' = emitLoad a pr in a' `seq` loadAll a' rest
      Right (e2, loadAll acc pairs)

-- | Position of a binder in its alternative's binder list.
fieldIndex :: MstgBinder -> [MstgBinder] -> Int
fieldIndex bd = go 0
  where
    go _ [] = 0
    go n (x : xs)
      | binderIdent x == binderIdent bd = n
      | otherwise = go (n + 1) xs

-- ------------------------------------------------------------ functions

-- | Frame prologue: @push RBP; mov RBP,RSP; sub RSP,336@.
emitPrologue :: AsmX -> AsmX
emitPrologue b0 =
  let b1 = emitB (encPush RBP) b0
      b2 = emitB (encMovRR RBP RSP) b1
   in emitB (encSubRI32 RSP (fromIntegral frameBytes)) b2

-- | Frame epilogue: restore @RSP@, @pop RBP@, @ret@.
emitEpilogue :: AsmX -> AsmX
emitEpilogue b0 =
  let b1 = emitB (encMovRR RSP RBP) b0
      b2 = emitB (encPop RBP) b1
   in emitB encRet b2

funSym :: MstgIdent -> String
funSym ident = "fn." ++ miName ident

-- | Emit one top-level function atom. Entry atoms get the @mmap@
-- prelude plus print-and-exit; workers get a plain frame and @ret@.
emitFunction :: ArchABI -> Ctx -> Bool -> MstgBinder -> MstgRhs -> Either String (CodeAtom, [X86Fixup])
emitFunction arch ctx isEntry binder rhs = case rhs of
  MClosure _ _ _ args body _ _ -> do
    let sym = funSym (binderIdent binder)
        name = miName (binderIdent binder)
    if length args > 8
      then refuse ("function arity exceeds 8 arguments: " ++ name)
      else Right ()
    -- The frame layout and register tables are checked before any byte is
    -- emitted (See Note [w188-09 NCG frame and register gates]).
    _ <- checkX86FrameLayout
    _ <- checkX86RegTables
    let env0 = emptyEnv sym (ctxFunSlots ctx)
        b0 = emitPrologue emptyAsmX
        b1 = if isEntry then buildMmapPreludeX b0 else b0
    offs <- allocSlots env0 (length args)
    let (lLoop, b1a) = newLabelX b1
        b2 = defLabelX lLoop b1a
        -- Total: the spill pairs zip offsets with the (statically 6-long)
        -- register table, so no partial list indexing can occur; arguments
        -- past the table spill via the stack slots instead.
        b4 = spillAll b2 (zip3 [0 :: Int ..] offs (argRegs ++ repeat RAX))
        spillArg acc (i, off, r)
          | i < length argRegs = emitB (encMovStore r RBP off) acc
          | otherwise = emitB (encMovStore RAX RBP off) (emitB (encMovLoad RAX RBP (16 + 8 * (i - 6))) acc)
        -- Total: explicit strict recursion over spilled registers (no bare 'foldl'').
        spillAll a [] = a
        spillAll a (pr : rest) =
          let a' = spillArg a pr in a' `seq` spillAll a' rest
        env1 =
          env0
            { envSlots =
                Map.fromList (zip (map binderIdent args) offs)
                  `Map.union` envSlots env0
            }
    b5 <- emitExpr env1 body True lLoop ctx b4
    let b6 = if isEntry then emitPrintAndExit b5 else emitEpilogue b5
    (code, rawFix) <- finishAsmX b6
    let aid = if isEntry then "prog." ++ name ++ ".entry" else sym
        exports = if isEntry then ["main", "_main", sym] else [sym]
    Right (mkAtom arch aid code B.empty 16 [] exports [], [X86Fixup o k t ad | (o, k, t, ad) <- rawFix])
  _ -> refuse ("top-level right-hand side is not a function: " ++ miName (binderIdent binder))

-- | Emit one let-thunk force stub: @RDI@ carries the cell pointer
-- (flat captures stored at @[RDI, #24 + 8*i]@); the fast path returns
-- @[RDI, #8]@ immediately when @[RDI, #16] != 0@, and the slow path
-- loads captures into frame slots, evaluates the body, and memoizes
-- the result.
emitStub :: ArchABI -> Ctx -> String -> InfoId -> MstgExpr -> [Capture] -> Either String (CodeAtom, [X86Fixup])
emitStub arch ctx sym _iid body caps = do
  _ <- checkX86FrameLayout
  _ <- checkX86RegTables
  let env0 = emptyEnv sym (ctxFunSlots ctx)
      b0 = emitPrologue emptyAsmX
      b1 = emitB (encMovLoad R10 RDI 16) b0
      b2 = emitB (encTestRR R10 R10) b1
      (lHit, b3) = newLabelX b2
      b4 = branchLocalX (encJccRel32 CNE 0) lHit b3
      -- In-frame cell spill: nested stubs and callees own deeper frames,
      -- so they can never clobber this slot.
      b5 = emitB (encMovStore RDI RBP tmpSlot) b4
  (env1, bCaps) <- spillCaptures env0 (0 :: Int) caps b5
  b6 <- emitExpr env1 body False 0 ctx bCaps
  let b7 = emitB (encMovLoad RDI RBP tmpSlot) b6
      b8 = emitB (encMovStore RAX RDI 8) b7
      b9 = emitB (encMovRI32 R10 1) b8
      b10 = emitB (encMovStore R10 RDI 16) b9
      b11 = defLabelX lHit b10
      b12 = emitB (encMovLoad RAX RDI 8) b11
      b13 = emitEpilogue b12
  (code, rawFix) <- finishAsmX b13
  Right (mkAtom arch sym code B.empty 16 [] [sym] [], [X86Fixup o k t ad | (o, k, t, ad) <- rawFix])
  where
    spillCaptures e _ [] acc = Right (e, acc)
    spillCaptures e idx ((ident, mbStub) : rest) acc = do
      offs1 <- allocSlots e 1
      off <- singleSlot offs1
      let accLoad = emitB (encMovLoad R10 RDI (24 + 8 * idx)) acc
          acc1 = emitB (encMovStore R10 RBP off) accLoad
          e1 = case mbStub of
            Just slot -> e {envThunks = Map.insert ident (off, slot) (envThunks e)}
            Nothing -> e {envSlots = Map.insert ident off (envSlots e)}
      spillCaptures e1 (idx + 1) rest acc1

-- ------------------------------------------------------------ driver

-- | Entry-binder selection: @--entry@ name, else @main@, else the first
-- top-level function.
selectEntry :: String -> [MstgBinder] -> Either String MstgBinder
selectEntry want binders =
  case [b | b <- binders, miName (binderIdent b) == want] of
    (b : _) -> Right b
    []
      | want == "main" -> case binders of
          (b : _) -> Right b
          [] -> refuse "module has no top-level functions"
      | otherwise -> refuse ("entry function not found: " ++ want)

-- | Pointer-position bitmap for a constructor layout: bit @i@ set when field
-- @i@ is a heap reference. Scalar spellings are @int@\/@word@\/@char@\/
-- @bool@\/@float@\/@double@ (sized variants included); everything else is a
-- heap reference.
conBitmap :: MstgConLayout -> Word64
conBitmap layout = case layout of
  UnboxedLayout _ -> 0
  FieldReps reps -> go 0 0 reps
    where
      go _ acc [] = acc
      go i acc (r : rs)
        | isScalarRep (repSpelling r) = go (i + 1) acc rs
        | otherwise = go (i + 1) (acc .|. (1 `shiftL` i)) rs
      isScalarRep s =
        s `elem` ["int", "word", "char", "bool", "float", "double"]
          || s `elem` ["int8", "int16", "int32", "int64", "word8", "word16", "word32", "word64"]

-- | 'KindFun' for function-typed constructors, 'KindCon' otherwise.
conKind :: MstgDataCon -> ClosureKind
conKind (MstgDataCon con tycon _ _ _)
  | miName tycon `elem` ["Fun", "PAP", "Closure"] = KindFun
  | take 5 (miName con) == "MkFun" = KindFun
  | take 5 (miName con) == "MkPap" = KindFun
  | otherwise = KindCon

-- | Compile with an explicit entry-binder name.
compileX86ModuleWithEntry :: ArchABI -> String -> MstgModule -> Either String CompiledX86
compileX86ModuleWithEntry arch entryName mm = do
  checkArch arch
  fns <- collectFns mm
  let binders = map fst fns
  entryBinder <- selectEntry entryName binders
  let entryStr = miName (binderIdent entryBinder)
      fnNames = [miName (binderIdent b) | b <- binders]
      allSorted = sortNubB3 fnNames
      allSortedSet = Set.fromList allSorted
      fnEdges =
        Map.fromList
          [ ( miName (binderIdent b)
            , [miName i | i <- freeVarsExpr body, i `notElem` map binderIdent args, miName i `Set.member` allSortedSet]
            )
          | (b, MClosure _ _ _ args body _ _) <- fns
          ]
      hasFunCon = any (\dc -> conKind dc == KindFun) (mstgDataCons mm)
      directlyCalled = concat (Map.elems fnEdges)
      directlyCalledSet = Set.fromList directlyCalled
      funConTargets =
        if not hasFunCon
          then []
          else [miName (binderIdent b) | (b, MClosure _ _ _ (arg0 : _) _ _ _) <- fns, miName (binderIdent b) /= entryStr, miName (binderIdent b) `Set.notMember` directlyCalledSet, binderReps arg0 == [MstgRep "ptr"]]
      reachSet = reachSetB3 fnEdges (entryStr : funConTargets)
      reachOrdered = entryStr : filter (/= entryStr) (filter (`Set.member` reachSet) allSorted)
      reachOrderedSet = Set.fromList reachOrdered
      unreachOrdered = filter (`Set.notMember` reachOrderedSet) allSorted
      bodies = [(b, body) | (b, MClosure _ _ _ _ body _ _) <- fns]
      selIds = concatMap (collectSelectorTargets . snd) bodies
      reachBodies = [(b, body) | (b, body) <- bodies, miName (binderIdent b) `Set.member` reachOrderedSet]
      allThunkPairs = concatMap (collectThunks selIds . snd) bodies
      allThunkKeys = nubLastB3 (map fst allThunkPairs)
      reachThunkKeys = nubLastB3 (concatMap (map fst . collectThunks selIds . snd) reachBodies)
      reachThunkKeySet = Set.fromList reachThunkKeys
      unreachThunkKeys = filter (`Set.notMember` reachThunkKeySet) allThunkKeys
      nReachFns = length reachOrdered
      nReachThunks = length reachThunkKeys
      nUnreachFns = length unreachOrdered
      nAllThunks = length allThunkKeys
      funIds =
        Map.fromList
          ( zip reachOrdered ([0 ..] :: [InfoId])
              ++ zip unreachOrdered ([fromIntegral (nReachFns + nReachThunks) ..] :: [InfoId])
          )
      stubIds =
        Map.fromList
          ( zip reachThunkKeys ([fromIntegral nReachFns ..] :: [InfoId])
              ++ zip unreachThunkKeys ([fromIntegral (nReachFns + nReachThunks + nUnreachFns) ..] :: [InfoId])
          )
      nFns = nReachFns + nUnreachFns
      nThunks = nAllThunks
  -- Flat-closure capture classification: every let-thunk body maps to its
  -- locally-free variables (globals resolve directly and need no passing).
  let conNames = [miName con | MstgDataCon con _ _ _ _ <- mstgDataCons mm]
      globals = fnNames ++ conNames
  capMap <- classifyThunkCaptures selIds globals stubIds fns
  -- Constructor table: declared tags, kinds, bitmaps; ids follow stubs.
  conInfos <- assignCons (fromIntegral (nFns + nThunks)) (mstgDataCons mm)
  let resolveConIid dc defIid
        | conKind dc == KindFun =
            let explicit = drop 6 (miName (case dc of MstgDataCon c _ _ _ _ -> c))
             in case Map.lookup explicit funIds of
                  Just fiid -> fiid
                  Nothing -> case funConTargets of
                    (fn0 : _) -> Map.findWithDefault defIid fn0 funIds
                    [] -> defIid
        | otherwise = defIid
      conMap = Map.fromList [(miName con, ConInfo (resolveConIid dc iid) tag (conKind dc)) | (dc@(MstgDataCon con _ _ _ _), (iid, tag)) <- conInfos]
  thunkSpecs <- mapM (mkThunkSpec stubIds capMap allThunkPairs) (zip [(0 :: Int) ..] (reachThunkKeys ++ unreachThunkKeys))
  let stubSymMap = Map.fromList [(iid, sym) | (_, (sym, iid, _, _)) <- thunkSpecs]
      ctx =
        Ctx
          { ctxArch = arch
          , ctxConInfo = conMap
          , ctxFunSlots = funIds
          , ctxThunkMap = Map.fromList thunkSpecs
          , ctxSelTargets = selIds
          , ctxStubSyms = stubSymMap
          }
  -- Registry: functions, then thunk stubs, then constructors.
  reg0 <- buildRegistry fns funIds
  reg1 <- buildThunkRegistry (Map.toList (ctxThunkMap ctx)) reg0
  reg2 <- buildConRegistry conInfos reg1
  let cold = coldTableToBytes (regEntries reg2)
      reachStubSyms = [sym | k <- reachThunkKeys, Just (sym, _, _, _) <- [Map.lookup k (ctxThunkMap ctx)]]
      gotSyms = [funSymByName n | n <- reachOrdered] ++ reachStubSyms
  (printAtom, printFix) <- buildPrintAtomX86 arch
  entrySym <- x86EntryFor arch
  fnResults <- mapM (emitFn ctx entryStr) fns
  stubResults <- mapM (emitStubA ctx) (Map.toList (ctxThunkMap ctx))
  let pairAtoms = fnResults ++ stubResults
      atoms = map fst pairAtoms ++ [printAtom]
      fixmap = Map.fromList ([(atomId a, fx) | (a, fx) <- pairAtoms] ++ [(atomId printAtom, printFix)])
      store = Map.fromList [(atomId a, a) | a <- atoms]
  Right
    ( CompiledX86
        { cxAtoms = atoms
        , cxStore = store
        , cxRegistry = reg2
        , cxColdBytes = cold
        , cxGotSyms = gotSyms
        , cxEntry = entrySym
        , cxFixups = fixmap
        }
    )
  where
    emitFn ctxF entryWanted (binder, rhs) =
      emitFunction arch ctxF (miName (binderIdent binder) == entryWanted) binder rhs
    emitStubA ctxS (_, (sym, iid, stubBody, caps)) = emitStub arch ctxS sym iid stubBody caps
    -- See Note [B3 Codegen Atoms Perf]: the old quadratic 'nubStr',
    -- 'reachFrom', and 'sortStr' locals now live as the indexed top-level
    -- 'nubLastB3', 'reachSetB3', and 'sortNubB3'.
    assignCons _ [] = Right []
    assignCons next (dc@(MstgDataCon _ _ tag _ _) : rest) = do
      restAssigned <- assignCons (next + 1) rest
      Right ((dc, (next, fromIntegral tag)) : restAssigned)
    buildRegistry fnsIds funIdsMap = foldM addFn emptyRegistry (map fst fnsIds)
      where
        addFn reg binder = do
          let name = miName (binderIdent binder)
          iid <- maybe (refuse "internal: missing fun slot") Right (Map.lookup name funIdsMap)
          let arity = case lookup name [(miName (binderIdent b), length args) | (b, MClosure _ _ _ args _ _ _) <- fnsIds] of
                Just n -> fromIntegral n
                Nothing -> 0
          registerInfo iid (ColdInfoEntry 0 0 0 0 0 KindFun arity) reg
    buildThunkRegistry stubs reg = foldM addStub reg stubs
      where
        addStub r (_, (_, iid, _, _)) =
          registerInfo iid (ColdInfoEntry 0 2 0 0 0 KindThunk 0) r
    buildConRegistry conInfos reg = foldM addCon reg conInfos
      where
        addCon r (dc@(MstgDataCon _ _ _ arity layout), (iid, _)) = do
          let bitmap = conBitmap layout
              n = fromIntegral arity :: Word16
          registerInfo iid (ColdInfoEntry bitmap n 0 0 0 (conKind dc) n) r
    regEntries reg = Map.toList (unRegistry reg)
    funSymByName n = "fn." ++ n

-- | Build one stub spec for a let-thunk body key.
mkThunkSpec :: Map.Map String InfoId -> Map.Map String [Capture] -> [(String, MstgExpr)] -> (Int, String) -> Either String (String, (String, InfoId, MstgExpr, [Capture]))
mkThunkSpec stubIds capMap thunkPairs (i, k) = do
  iid <- maybe (refuse "internal: thunk slot missing") Right (Map.lookup k stubIds)
  caps <- maybe (refuse "internal: unclassified thunk") Right (Map.lookup k capMap)
  body <- findBody k thunkPairs
  Right (k, ("thunk.s" ++ show i, iid, body, caps))
  where
    findBody key bs = case [b | (tk, b) <- bs, tk == key] of
      (b : _) -> Right b
      [] -> refuse ("internal: missing thunk body for key " ++ key)

-- | Classify every let-thunk body's locally-free variables to flat-closure
-- captures. Globals resolve directly; unbound idents are refused; the same
-- body key must classify identically at every site.
classifyThunkCaptures :: [MstgIdent] -> [String] -> Map.Map String InfoId -> [(MstgBinder, MstgRhs)] -> Either String (Map.Map String [Capture])
classifyThunkCaptures selIds globals slots fns = foldM walkFn Map.empty fns
  where
    walkFn acc (_, MClosure _ _ _ args body _ _) = walkExpr (argEnv args) body acc
    walkFn acc _ = Right acc
    argEnv args = Map.fromList [(binderIdent a, (False, Nothing)) | a <- args]
    isThunkBind b (MClosure _ _ _ [] _ _ _) = needsHeapThunk selIds b
    isThunkBind b (MThunk _) = needsHeapThunk selIds b
    isThunkBind b (MSingleEntry _) = needsHeapThunk selIds b
    isThunkBind _ _ = False
    keyOf b (MClosure _ _ _ [] bd _ _) | needsHeapThunk selIds b = Just (show bd)
    keyOf b (MThunk bd) | needsHeapThunk selIds b = Just (show bd)
    keyOf b (MSingleEntry bd) | needsHeapThunk selIds b = Just (show bd)
    keyOf _ _ = Nothing
    walkRhs benv b rhs acc = case rhs of
      MClosure _ _ _ [] body _ _
        | needsHeapThunk selIds b -> record benv body acc >>= walkExpr benv body
        | otherwise -> walkExpr benv body acc
      MClosure _ _ _ _ body _ _ -> walkExpr benv body acc
      MThunk body
        | needsHeapThunk selIds b -> record benv body acc >>= walkExpr benv body
        | otherwise -> walkExpr benv body acc
      MSingleEntry body
        | needsHeapThunk selIds b -> record benv body acc >>= walkExpr benv body
        | otherwise -> walkExpr benv body acc
      _ -> Right acc
    walkExpr benv expr acc = case expr of
      MLet _ binds rest -> bindWalk benv binds rest acc
      MLetNoEscape _ binds rest -> bindWalk benv binds rest acc
      MCase scrut bndr _ alts -> do
        acc1 <- walkExpr benv scrut acc
        foldM (walkAlt (extendAlt benv bndr)) acc1 alts
      MTick _ inner -> walkExpr benv inner acc
      MChargeBytes _ inner -> walkExpr benv inner acc
      MSpeculativeEval _ fast fallback -> walkExpr benv fast acc >>= walkExpr benv fallback
      _ -> Right acc
    bindWalk benv binds rest acc = do
      let benv2 = foldr (\(MstgBind b rhs) m -> Map.insert (binderIdent b) (isThunkBind b rhs, keyOf b rhs) m) benv binds
      acc1 <- foldM (\a (MstgBind b rhs) -> walkRhs benv2 b rhs a) acc binds
      walkExpr benv2 rest acc1
    walkAlt benv acc (MstgAlt _ binders rhs) =
      walkExpr (foldr (\b m -> Map.insert (binderIdent b) (False, Nothing) m) benv binders) rhs acc
    extendAlt benv bndr = Map.insert (binderIdent bndr) (False, Nothing) benv
    record benv body acc = do
      caps <- mapM (classCap benv) [i | i <- freeVarsExpr body, miName i `notElem` globals]
      case Map.lookup (show body) acc of
        Nothing -> Right (Map.insert (show body) caps acc)
        Just old
          | old == caps -> Right acc
          | otherwise -> refuse "thunk capture shape mismatch across sites"
    classCap benv ident = case Map.lookup ident benv of
      Just (True, Just k) -> case Map.lookup k slots of
        Just s -> Right (ident, Just s)
        Nothing -> refuse "internal: thunk capture slot missing"
      Just (True, Nothing) -> refuse ("internal: thunk capture without key: " ++ show ident)
      Just (False, _) -> Right (ident, Nothing)
      Nothing -> refuse ("unbound variable in thunk body: " ++ show ident)

-- | Print atom for the shared decimal printer.
buildPrintAtomX86 :: ArchABI -> Either String (CodeAtom, [X86Fixup])
buildPrintAtomX86 arch = do
  (code, rawFix) <- finishAsmX buildPrintX86
  Right (mkAtom arch printSymName code B.empty 16 [] [printSymName] [], [X86Fixup o k t ad | (o, k, t, ad) <- rawFix])

-- | Compile, defaulting the entry to @main@ (or the first function).
compileX86Module :: ArchABI -> MstgModule -> Either String CompiledX86
compileX86Module arch = compileX86ModuleWithEntry arch "main"

-- | Optionally run the 6-pass 'MstgOpt' pipeline over a module.
optimizeX86Module :: Bool -> MstgModule -> Either String MstgModule
optimizeX86Module False mm = Right mm
optimizeX86Module True mm =
  case runMstgPipeline (defaultOptEnv llvmPhaseBProfile) defaultPipeline mm of
    Left errs -> refuse ("mstg-opt failed: " ++ show [lintScope e | e <- errs])
    Right mm2 -> Right mm2

-- | Compile, optionally running the 6-pass 'MstgOpt' pipeline first.
compileX86ModuleWithOpt :: ArchABI -> Bool -> MstgModule -> Either String CompiledX86
compileX86ModuleWithOpt arch doOpt mm = do
  mm2 <- optimizeX86Module doOpt mm
  compileX86Module arch mm2

-- | Lift a JSTG document and compile it.
compileX86AstDoc :: ArchABI -> AstDoc -> Either String CompiledX86
compileX86AstDoc arch doc = do
  mm <- case fromJstgDoc llvmPhaseBProfile doc of
    Left err -> refuse ("jstg bridge failed: " ++ err)
    Right m -> Right m
  compileX86Module arch mm

-- | Heap constructor allocation on the @R15@ bump arena. Stages payload
-- arguments before touching @R15@ so thunk allocations inside arguments
-- never overwrite the partially initialized constructor cell.
emitAllocCon :: Env -> Ctx -> MstgIdent -> [MstgArg] -> AsmX -> Either String AsmX
emitAllocCon env ctx con args b = do
  ConInfo iid tag kind <- maybe (refuse ("unknown constructor: " ++ miName con)) Right (Map.lookup (miName con) (ctxConInfo ctx))
  b1 <- stageArgs "constructor arity exceeds 8 fields" 8 env ctx args b
  let hdr = packClosureHeader iid tag kind
      b2 = emitB (encMovAbs64 R10 hdr) b1
      b3 = emitB (encMovStore R10 R15 0) b2
      b4 = storeFields b3 0
      -- Total: explicit strict recursion over field indices (no bare 'foldl'').
      storeFields :: AsmX -> Int -> AsmX
      storeFields acc i
        | i >= length args = acc
        | otherwise =
            let acc' = emitB (encMovStore R11 R15 (8 * (i + 1))) (emitB (encMovLoad R11 RBP (scratchOff i)) acc)
            in acc' `seq` storeFields acc' (i + 1)
      n = 1 + length args
      b5 = emitB (encMovRR RAX R15) b4
  Right (emitB (encAddRI32 R15 (fromIntegral (8 * n))) b5)

-- ------------------------------------------------------------ link & resolve

-- | Walk the reachable DAG from the entry symbol.
--
-- Returns the entry atom first and all remaining reachable atoms sorted
-- by @(sccHash, atomId)@: deterministic and independent of store
-- insertion order. Unreachable atoms (decoys) are dropped here, so they
-- can never reach any emitted image. Fails on unknown entry symbols,
-- unresolvable fixup targets, duplicate exports among reachable atoms,
-- and arch mismatches. The @__ghc_entry_got@ pseudo-target addresses
-- the GOT base and is not a link edge.
x86LinkReachable :: CompiledX86 -> Either String [CodeAtom]
x86LinkReachable cx = do
  let store = cxStore cx
      arch = LinuxX86_64
      index :: Map.Map String [String]
      index =
        Map.fromListWith (++) [(e, [atomId a]) | a <- Map.elems store, e <- atomExports a]
  entryId <- case Map.lookup (cxEntry cx) index of
    Just [i] -> Right i
    Just _ -> refuse ("duplicate entry symbol: " ++ cxEntry cx)
    Nothing -> refuse ("entry symbol not exported: " ++ cxEntry cx)
  let fixupsOf i = Map.findWithDefault [] i (cxFixups cx)
      go :: Set.Set String -> [String] -> Either String (Set.Set String)
      go seen [] = Right seen
      go seen (i : rest)
        | i `Set.member` seen = go seen rest
        | otherwise = case Map.lookup i store of
            Nothing -> refuse ("atom id not in store: " ++ i)
            Just a -> do
              if atomArch a /= arch
                then refuse ("arch mismatch in atom: " ++ i)
                else Right ()
              tgts <- mapM (resolveTarget index) (fixupsOf i)
              go (Set.insert i seen) (catMaybes tgts ++ rest)
      resolveTarget ix xf
        | xfKind xf == X86Got32 && xfTarget xf == ghcEntryGotX86 = Right Nothing
        | otherwise = case Map.lookup (xfTarget xf) ix of
            Nothing -> refuse ("unresolved fixup target: " ++ xfTarget xf)
            Just [j] -> Right (Just j)
            Just _ -> refuse ("duplicate export: " ++ xfTarget xf)
      resolveGotAtom ix sym = case Map.lookup sym ix of
        Just [j] -> Right j
        Just _ -> refuse ("duplicate GOT symbol export: " ++ sym)
        Nothing -> refuse ("GOT symbol not exported: " ++ sym)
  -- Every GOT slot name is a link root too: 'funConTargets' (e.g. the
  -- @add3@ worker applied only through a 'KindFun' closure header) are
  -- referenced solely via '__ghc_entry_got' slots, exactly like the ARM64
  -- carrier atom's 'Abs64' slot relocs keep them reachable there.
  gotIds <- mapM (resolveGotAtom index) (cxGotSyms cx)
  seen <- go Set.empty (entryId : gotIds)
  atoms <- mapM (\i -> maybe (refuse ("atom id not in store: " ++ i)) Right (Map.lookup i store)) (Set.toList seen)
  mapM_ (checkDup index) atoms
  entryAtom <- maybe (refuse ("atom id not in store: " ++ entryId)) Right (Map.lookup entryId store)
  let rest = sortBy (comparing (\a -> (atomSccHash a, atomId a))) (filter ((/= entryId) . atomId) atoms)
  Right (entryAtom : rest)
  where
    checkDup ix a =
      mapM_
        ( \e -> case Map.lookup e ix of
            Just (_ : _ : _) -> refuse ("duplicate export: " ++ e)
            _ -> Right ()
        )
        (atomExports a)

-- | Layout atoms and patch every sidecar fixup: 'X86Rel32' against the
-- linked symbol table, 'X86Got32' against @gotBase + 8*slot@ (or @gotBase@
-- for the @__ghc_entry_got@ pseudo-target). Patched atoms keep identical
-- lengths, so the layout stays stable across passes.
x86ResolveAll :: Word64 -> Word64 -> Word64 -> CompiledX86 -> [CodeAtom] -> Either String [CodeAtom]
x86ResolveAll codeBase rodataBase gotBase cx atoms = do
  lay <- case layoutAtoms atoms of
    Left err -> refuse ("layout failed: " ++ err)
    Right l -> Right l
  let triples = zip3 (alAtoms lay) (alCodeOffs lay) (alRodataOffs lay)
      vmaOf a co ro =
        if B.null (atomCode a)
          then rodataBase + fromIntegral ro
          else codeBase + fromIntegral co
      symList = [(e, vmaOf a co ro) | (a, co, ro) <- triples, e <- atomExports a]
  case [e | (e, _) <- symList, length (filter (== e) (map fst symList)) > 1] of
    (dup : _) -> refuse ("duplicate export: " ++ dup)
    [] -> Right ()
  let symMap = Map.fromList symList
  mapM (patchAtom symMap) triples
  where
    vmaOfT (a, co, ro) =
      if B.null (atomCode a)
        then rodataBase + fromIntegral ro
        else codeBase + fromIntegral co
    patchAtom symMap t@(a, _, _) = do
      let base = vmaOfT t
          code = atomCode a
          fixs = Map.findWithDefault [] (atomId a) (cxFixups cx)
      code2 <- foldM (applyFix base symMap) code fixs
      if B.length code2 /= B.length code
        then refuse ("patched length changed in atom: " ++ atomId a)
        else Right ()
      Right (a {atomCode = code2})
    applyFix base symMap bs xf = do
      let off = xfOffset xf
      if off < 0 || off + 4 > B.length bs
        then refuse ("fixup out of bounds in atom (offset " ++ show off ++ ")")
        else Right ()
      tgt <- case xfKind xf of
        X86Rel32 -> case Map.lookup (xfTarget xf) symMap of
          Nothing -> refuse ("unresolved X86Rel32 target: " ++ xfTarget xf)
          Just v -> Right (toInteger v + toInteger (xfAddend xf))
        X86Got32
          | xfTarget xf == ghcEntryGotX86 -> Right (toInteger gotBase + toInteger (xfAddend xf))
          | otherwise -> case elemIndex (xfTarget xf) (cxGotSyms cx) of
              Nothing -> refuse ("unknown GOT symbol: " ++ xfTarget xf)
              Just s -> Right (toInteger gotBase + 8 * toInteger s + toInteger (xfAddend xf))
      let site = toInteger base + toInteger off
          disp = tgt - (site + 4)
      if disp < -2147483648 || disp > 2147483647
        then refuse "disp32 overflow"
        else Right ()
      Right (spliceFixup bs off (fromInteger disp))
    spliceFixup :: B.ByteString -> Int -> Int32 -> B.ByteString
    spliceFixup bs off v =
      B.concat
        [ B.take off bs
        , B.pack
            [ fromIntegral v
            , fromIntegral (v `shiftR` 8)
            , fromIntegral (v `shiftR` 16)
            , fromIntegral (v `shiftR` 24)
            ]
        , B.drop (off + 4) bs
        ]
