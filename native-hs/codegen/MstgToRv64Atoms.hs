-- SPDX-License-Identifier: Apache-2.0
-- | @MSTG 3.0 \/ JSTG -> riscv64 Linux CodeAtom@ lowerer with
-- 'GotInfoLayout' (post-TNTC closure headers, dense @__ghc_entry_got@
-- slots, split cold @__ghc_info_table@).
--
-- 'compileRv64Module' lowers an arbitrary 'MstgModule' (0-pass or
-- 'MstgOpt'-optimized: use 'compileRv64ModuleWithOpt') into per-binding
-- 'Rv64Atom's plus an 'InfoRegistry' (@__ghc_info_table@ cold bytes plus
-- the ordered @__ghc_entry_got@ symbol table). 'compileRv64AstDoc' lifts
-- a @JSTG@ 'AstDoc' through 'MstgBridge' first.
--
-- Supported surface (fail-closed with @refuse-rv64:@ reasons outside
-- it): unboxed @Int#@/@Word#@ literals and primops, top-level and
-- @let@-bound functions with direct PC-relative calls (tail self-recursion
-- becomes a loop), heap data constructors with 'packClosureHeader'
-- headers and shift\/mask tag dispatch, memoized zero-argument thunks
-- forced through @__ghc_entry_got@ stub slots, higher-order @KindFun@
-- closures applied through @__ghc_entry_got@, and multi-lane unboxed
-- tuples.
--
-- Register convention (riscv64 Linux psABI):
--
-- * Arguments arrive in @[A0..A7]@. Every function spills its whole
--   argument vector to frame slots at the loop head, so calls (which
--   clobber the argument registers) never lose inputs.
-- * Return lanes are @[A0..A3]@ (up to 4 unboxed-tuple lanes).
-- * Scratch\/temporaries are @T0@-@T6@. @S1@ is never touched.
-- * @S11@ is the bump-arena pointer: set once by the entry @mmap@
--   prelude, never modified elsewhere. @FP@ is the frame pointer
--   (@FP@\/@S0@ = x8).
--
-- Fixed frame (@frameBytes = 512@): @addi SP,SP,-512@, @sd RA@\/@sd FP@
-- to the save area, @addi FP,SP,512@, with epilogue @ld RA@\/@ld FP@,
-- @addi SP,SP,512@, @jalr@. Negative-@FP@ layout: staging scratch slots
-- 0..7 at @-(24+8*i)@ (i.e. @-24@..@-80@); user spill slots from @-88@
-- downward, 8 bytes each, at most 26 live scalars (refuse @frame
-- overflow@ beyond); 'primScratchSlot' @= -296@; 'tmpSlot' @= -304@
-- (in-frame cell spill for stubs); @RA@\/@FP@ saves live at
-- @[SP+192]@\/@[SP+184]@, clear of every @FP@-relative slot.
--
-- Staging rationale: every call argument (likewise tuple lane,
-- constructor field and closure-apply argument) is evaluated into @A0@
-- and parked in an @FP@-anchored scratch slot before any argument
-- register is loaded. A callee frame lives strictly below the caller
-- @SP@, and the scratch slots sit above it, so thunk-forcing calls
-- issued while staging later arguments can never clobber parked lanes.
--
-- Cross-atom references live in the 'rvFixups' sidecar. At code byte
-- offset 'rxfOffset' sits one placeholder instruction word:
-- 'Rv64Jal': @jal@ with zero offset;
-- @disp = (symVMA(rxfTarget)+addend) - siteVMA@, patched by the linker
-- into the 20-bit @J@-type field.
-- 'Rv64GotAuipc': @auipc@ with zero immediate, first half of a
-- PC-relative GOT pair; 'Rv64GotLd': @ld@ with zero offset, second
-- half of a GOT-slot-LOAD pair (loads through the addressed slot);
-- 'Rv64GotAddi': @addi@ with zero offset, second half of a
-- GOT-base-ADDRESS pair (materializes the addressed slot VMA itself,
-- no load). Every pair shares one target symbol (so the linker can
-- split @(slotVMA + addend) - auipcSiteVMA@ across the pair): thunk
-- forcing and direct calls address a function\/stub slot via
-- @Auipc@\/@Ld@; generic closure application addresses the
-- GOT-base-denoting symbol (whose slot VMA is the GOT base) via
-- @Auipc@\/@Addi@ while the slot index itself arrives in a register
-- (@header >> 32@, scaled by 8).
module MstgToRv64Atoms
  ( Rv64Arch (..)
  , Rv64FixupKind (..)
  , Rv64Fixup (..)
  , Rv64Atom (..)
  , CompiledRv64 (..)
  , compileRv64Module
  , compileRv64ModuleWith
  , compileRv64ModuleWithOpt
  , compileRv64ModuleWithEntry
  , compileRv64AstDoc
  , rv64LinkReachable
  , argRegs
  , applyRegs
  , laneRegs
  , indexReg
  , checkSelectorIndex
  , nubOrdB3
  , nubLastB3
  , sortNubB3
  , reachSetB3
  , foldStrictB3
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL)
import Data.Word (Word16, Word32, Word64)
import qualified Data.Map.Strict as Map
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
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import qualified Data.Set as Set

import Rv64BinaryEncode
  ( Reg (..)
  , regCode
  , encAdd
  , encSub
  , encMul
  , encDiv
  , encDivu
  , encRem
  , encRemu
  , encAnd
  , encOr
  , encXor
  , encSll
  , encSrl
  , encSra
  , encSlt
  , encSltu
  , encAddi
  , encAndi
  , encOri
  , encXori
  , encSlti
  , encSltiu
  , encSlli
  , encSrli
  , encSrai
  , encLd
  , encLbu
  , encJalr
  , encSd
  , encSb
  , encBeq
  , encBne
  , encBlt
  , encBge
  , encBltu
  , encBgeu
  , encLui
  , encAuipc
  , encJal
  , encEcall
  , li64
  , encodeWord32LE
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
-- visited-'Set.Set' worklist ('rv64LinkReachable' likewise threads a
-- visited set while accumulating the identical order), so repeated
-- membership tests over function names, reachability sets, atom ids,
-- and thunk keys cost O(log N) each. Slot assignment, emission order,
-- and every refusal diagnostic are unchanged: 'reachOrdered' still
-- follows 'allSorted' order and 'reachSetB3' is consulted for
-- membership only.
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

-- | Ascending unique list: exactly @sortStr (nubStr xs)@ for 'Ord'
-- elements, in one O(N log N) pass.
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

-- | riscv64 architecture flavour. 'LinuxRv64' is the object-level psABI
-- name consumed by the ELF emitter and checker; 'Rv64Linux' is the
-- spelled-out alias for the same target.
data Rv64Arch = LinuxRv64 | Rv64Linux
  deriving (Eq, Show, Enum, Bounded)

-- | Cross-atom fixup kind: PC-relative @jal@, the @auipc@ first half
-- of a PC-relative GOT pair, and the @ld@ (load through the slot)
-- versus @addi@ (materialize the slot address) second halves.
data Rv64FixupKind = Rv64Jal | Rv64GotAuipc | Rv64GotLd | Rv64GotAddi
  deriving (Eq, Show, Enum, Bounded)

-- | One sidecar fixup: at 'rxfOffset' (into the owning atom's code
-- bytes) sits one placeholder instruction word referencing 'rxfTarget'
-- plus 'rxfAddend'.
data Rv64Fixup = Rv64Fixup
  { rxfOffset :: Int
  , rxfKind :: Rv64FixupKind
  , rxfTarget :: String
  , rxfAddend :: Int
  }
  deriving (Eq, Show)

-- | One linked unit: the code bytes plus the fixup sidecar.
data Rv64Atom = Rv64Atom
  { ratomName :: String
  , ratomCode :: B.ByteString
  , ratomFixups :: [Rv64Fixup]
  }
  deriving (Eq, Show)

-- | One linked unit: atoms, the info registry, serialized cold bytes,
-- ordered GOT symbols ('InfoId' order for functions), the entry
-- symbol, and the fixup sidecar keyed by atom name. Each projection
-- exists under both the @rv@-prefixed spelling (linker/checker
-- consumers) and the @crv@-prefixed spelling (ELF-emitter consumer);
-- both spellings always carry identical values.
data CompiledRv64 = CompiledRv64
  { rvAtoms :: [Rv64Atom]
  , rvRegistry :: InfoRegistry
  , rvColdBytes :: B.ByteString
  , rvGotSyms :: [String]
  , rvEntry :: String
  , rvFixups :: Map.Map String [Rv64Fixup]
  , crvAtoms :: [Rv64Atom]
  , crvRegistry :: InfoRegistry
  , crvColdBytes :: B.ByteString
  , crvGotSyms :: [String]
  , crvEntry :: String
  , crvFixups :: Map.Map String [Rv64Fixup]
  }
  deriving (Eq, Show)

-- | Fail-closed refusal prefix.
refuse :: String -> Either String a
refuse why = Left ("refuse-rv64: " ++ why)

-- | Shared @rt.print_u64@ decimal printer symbol.
printSymName :: String
printSymName = "rt.print_u64"

-- | Pseudo-target addressing the GOT base itself (generic closure
-- application scales @__ghc_entry_got[header >> 32]@ by 8).
ghcEntryGotRv64 :: String
ghcEntryGotRv64 = "__ghc_entry_got"

-- | Linker-visible entry symbol.
entrySym :: String
entrySym = "main"

-- | Check that the target names a riscv64 Linux ABI we can emit.
checkArch :: Rv64Arch -> Either String ()
checkArch LinuxRv64 = Right ()
checkArch Rv64Linux = Right ()

-- | Sanity check on the sibling encoder's register numbering
-- (psABI: @A0 = x10@, @S11 = x27@, @T0 = x5@).
checkAbi :: Either String ()
checkAbi
  | regCode RZero == 0
      && regCode RA == 1
      && regCode SP == 2
      && regCode FP == 8
      && regCode A0 == 10
      && regCode A7 == 17
      && regCode S11 == 27
      && regCode T0 == 5 =
      Right ()
  | otherwise = Left "refuse-rv64: unexpected Rv64BinaryEncode register codes"

-- ------------------------------------------------------------ mini assembler

-- | Byte assembler with cross-atom fixups and intra-atom local labels.
-- Local branches store their rebuild closure (@Int -> Word32@, taking
-- the byte displacement) so 'finishAsmR' can re-encode them once the
-- label position is known.
data AsmR = AsmR
  { axChunks :: [B.ByteString]
  , axLen :: Int
  , axFixups :: [(Int, Rv64FixupKind, String, Int)]
  , axLocals :: [(Int, Int -> Word32, (Int, Int), Int)]
  , axLabels :: Map.Map Int Int
  , axNext :: Int
  }

emptyAsmR :: AsmR
emptyAsmR = AsmR [] 0 [] [] Map.empty 0

emitW :: Word32 -> AsmR -> AsmR
emitW w a = a {axChunks = encodeWord32LE w : axChunks a, axLen = axLen a + 4}

emitWs :: [Word32] -> AsmR -> AsmR
emitWs ws a = foldr emitW a (reverse ws)

-- | Emit placeholder instruction word plus the cross-atom fixup for it.
emitFixupR :: Word32 -> Rv64FixupKind -> String -> Int -> AsmR -> AsmR
emitFixupR w k t ad a =
  emitW w (a {axFixups = axFixups a ++ [(axLen a, k, t, ad)]})

newLabelR :: AsmR -> (Int, AsmR)
newLabelR a = (axNext a, a {axNext = axNext a + 1})

defLabelR :: Int -> AsmR -> AsmR
defLabelR l a = a {axLabels = Map.insert l (axLen a) (axLabels a)}

-- | Emit a local-branch instruction with zero displacement, patched at
-- finish. The @(lo, hi)@ pair is the displacement range the branch
-- class supports.
branchLocalR :: (Int -> Word32) -> (Int, Int) -> Int -> AsmR -> AsmR
branchLocalR mk range l a =
  emitW (mk 0) (a {axLocals = axLocals a ++ [(axLen a, mk, range, l)]})

-- | B-type local range (even offsets in @[-4096,4094]@).
bRange :: (Int, Int)
bRange = (-4096, 4094)

-- | J-type local range (even offsets in @[-1048576,1048574]@).
jRange :: (Int, Int)
jRange = (-1048576, 1048574)

spliceBS :: B.ByteString -> Int -> B.ByteString -> Either String B.ByteString
spliceBS bs off new
  | off < 0 || off + B.length new > B.length bs =
      refuse "local fixup out of bounds"
  | otherwise =
      Right (B.concat [B.take off bs, new, B.drop (off + B.length new) bs])

finishAsmR :: AsmR -> Either String (B.ByteString, [(Int, Rv64FixupKind, String, Int)])
finishAsmR a = do
  let bytes = B.concat (reverse (axChunks a))
  patched <- foldE patchOne bytes (axLocals a)
  Right (patched, axFixups a)
  where
    patchOne bs (off, mk, (lo, hi), lab) = do
      tgt <- maybe (refuse "undefined local label") Right (Map.lookup lab (axLabels a))
      let disp = tgt - off
      if disp `mod` 2 /= 0 || disp < lo || disp > hi
        then refuse "local branch out of range"
        else spliceBS bs off (encodeWord32LE (mk disp))

-- | Left-to-right 'Either' fold (avoids @Control.Monad@).
foldE :: (b -> a -> Either String b) -> b -> [a] -> Either String b
foldE _ z [] = Right z
foldE f z (x : xs) = case f z x of
  Left err -> Left err
  Right z2 -> foldE f z2 xs

-- | 'Either' map (avoids @Control.Monad@).
mapE :: (a -> Either String b) -> [a] -> Either String [b]
mapE _ [] = Right []
mapE f (x : xs) = case f x of
  Left err -> Left err
  Right y -> case mapE f xs of
    Left err2 -> Left err2
    Right ys -> Right (y : ys)

-- | 'Either' traverse discarding results.
mapE_ :: (a -> Either String b) -> [a] -> Either String ()
mapE_ f = foldE step ()
  where
    step _ x = case f x of
      Left err -> Left err
      Right _ -> Right ()

-- Note [B3 Rv64 strict total folds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Builder threading is a strict left fold over small vectors (register
-- restores, spills, payload stores). The sites below used lazy 'foldl',
-- which builds one thunk per element and space-leaks on wider vectors;
-- 'foldStrictB3' is the total strict equivalent: identical output on
-- every input, with the accumulator forced at each step. Index ranges
-- use the visibly-total 'take n [0 ..]' spelling (identical indices on
-- every input, empty case visibly '[]').
-- See Note [B3 Codegen Atoms Perf].
foldStrictB3 :: (b -> a -> b) -> b -> [a] -> b
foldStrictB3 _ z [] = z
foldStrictB3 f z (x : xs) = let z' = f z x in z' `seq` foldStrictB3 f z' xs

-- ------------------------------------------------------------ frame layout

frameBytes :: Int
frameBytes = 512

-- | Call-argument staging slot @i@ (0-based): @-(24+8*i)@.
scratchOff :: Int -> Int
scratchOff i = -(24 + 8 * i)

-- | User spill slot @k@ (0-based): @-(88+8*k)@.
userOff :: Int -> Int
userOff k = -(88 + 8 * k)

maxSlots :: Int
maxSlots = 26

primScratchSlot :: Int
primScratchSlot = -296

tmpSlot :: Int
tmpSlot = -304

-- | @SP@-relative @RA@\/@FP@ save offsets (clear of every @FP@-slot).
raSaveOff :: Int
raSaveOff = 192

fpSaveOff :: Int
fpSaveOff = 184

-- | Incoming argument registers (up to 8 arguments).
argRegs :: [Reg]
argRegs = [A0, A1, A2, A3, A4, A5, A6, A7]

-- | Unboxed-tuple return lanes (up to 4 lanes).
laneRegs :: [Reg]
laneRegs = [A0, A1, A2, A3]

-- | Generic-apply argument registers (closure travels in @A0@).
applyRegs :: [Reg]
applyRegs = [A1, A2, A3, A4, A5, A6, A7]

-- | Total register-vector lookup. Arity guards ('stageArgs' plus explicit
-- length checks) keep every call site in range; this helper fails closed
-- with 'refuse' instead of partial list indexing if one is ever
-- bypassed, so an out-of-range index is a 'Left', never an exception.
indexReg :: String -> [Reg] -> Int -> Either String Reg
indexReg what regs i = case drop i regs of
  (r : _) | i >= 0 -> Right r
  _ -> refuse (what ++ " register index out of range: " ++ show i)

-- ------------------------------------------------------------ shared runtime

-- | Entry prelude: @mmap@ a 16 MB bump arena, pin it in @S11@. Fails
-- the process with @exit(1)@ when the kernel refuses the mapping
-- (@mmap@ returns @-errno@, i.e. an unsigned value @>= -4096@).
buildMmapPreludeR :: AsmR -> AsmR
buildMmapPreludeR b0 =
  let b1 = emitW (encAddi A0 RZero 0) b0
      b2 = emitW (encLui A1 0x1000) b1
      b3 = emitW (encAddi A2 RZero 3) b2
      b4 = emitW (encAddi A3 RZero 0x22) b3
      b5 = emitWs (li64 A4 0xFFFFFFFFFFFFFFFF) b4
      b6 = emitW (encAddi A5 RZero 0) b5
      b7 = emitWs (li64 A7 222) b6
      b8 = emitW encEcall b7
      b9 = emitWs (li64 T0 0xFFFFFFFFFFFFF000) b8
      (lOk, b10) = newLabelR b9
      b11 = branchLocalR (encBltu A0 T0) bRange lOk b10
      b12 = emitW (encAddi A0 RZero 1) b11
      b13 = emitWs (li64 A7 93) b12
      b14 = emitW encEcall b13
      b15 = defLabelR lOk b14
   in emitW (encAddi S11 A0 0) b15

-- | Shared @rt.print_u64@: print @A0@ as unsigned decimal. Uses the
-- frame area @[FP-128,FP-64)@ as a 64-byte digit buffer (no calls
-- inside except @write@, which touches no caller stack), so @SP@ is
-- never moved. Clobbers @A0@-@A2@, @A7@, @T0@/@T1@/@T3@/@T4@;
-- preserves the rest (notably @S11@, @FP@, @RA@).
buildPrintRv64 :: AsmR
buildPrintRv64 =
  let (lLoop, bL) = newLabelR emptyAsmR
      (lFinal, _) = newLabelR bL
      b0 = emptyAsmR
      b1 = emitPrologue b0
      b2 = emitW (encAddi T1 FP (-64)) b1
      b2a = emitW (encSb T3 T1 (-1)) (emitW (encAddi T3 RZero 10) b2)
      b3 = emitW (encAddi T0 T1 (-1)) b2a
      b4 = emitW (encAddi T3 RZero 10) b3
      b5 = branchLocalR (encBgeu A0 T3) bRange lLoop b4
      b6 = defLabelR lFinal b5
      b7 = emitW (encAddi T4 A0 48) b6
      b8 = emitW (encAddi T0 T0 (-1)) b7
      b9 = emitW (encSb T4 T0 0) b8
      b10 = emitW (encAddi A1 T0 0) b9
      b11 = emitW (encSub A2 T1 T0) b10
      b12 = emitW (encAddi A0 RZero 1) b11
      b13 = emitWs (li64 A7 64) b12
      b14 = emitW encEcall b13
      b15 = emitEpilogue b14
      b16 = defLabelR lLoop b15
      b17 = emitW (encRemu T4 A0 T3) b16
      b18 = emitW (encAddi T4 T4 48) b17
      b19 = emitW (encAddi T0 T0 (-1)) b18
      b20 = emitW (encSb T4 T0 0) b19
      b21 = emitW (encDivu A0 A0 T3) b20
      b22 = branchLocalR (encBgeu A0 T3) bRange lLoop b21
   in branchLocalR (encJal RZero) jRange lFinal b22

-- | Print @A0@ then @exit(0)@. No @ret@: the entry atom never returns.
emitPrintAndExit :: AsmR -> AsmR
emitPrintAndExit b =
  let b1 = emitFixupR (encJal RA 0) Rv64Jal printSymName 0 b
      b2 = emitW (encAddi A0 RZero 0) b1
      b3 = emitWs (li64 A7 93) b2
   in emitW encEcall b3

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
    Just r -> Right (Left r)
    Nothing -> case Map.lookup ident (envSlots env) of
      Just off -> Right (Right off)
      Nothing -> refuse ("unbound variable: " ++ show ident)

-- | Move a variable into a register.
emitVarMove :: Reg -> Either Reg Int -> AsmR -> AsmR
emitVarMove dst (Left src) = emitW (encAddi dst src 0)
emitVarMove dst (Right off) = emitW (encLd dst FP off)

-- | Spill @A0@ into a frame slot.
emitSpill :: Int -> AsmR -> AsmR
emitSpill off = emitW (encSd A0 FP off)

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
litWord lit = refuse ("unsupported literal: " ++ show lit)

-- | Signed 12-bit immediate view of a numeric literal (for @I@-type
-- fast paths); 'Nothing' selects the full materialization path.
imm12 :: MstgLit -> Maybe Int
imm12 (NumberLit _ text) = case reads text :: [(Integer, String)] of
  [(n, "")] | n >= -2048 && n <= 2047 -> Just (fromInteger n)
  _ -> Nothing
imm12 _ = Nothing

-- | Evaluate an argument into a register (forcing thunks).
emitArgInto :: Env -> Ctx -> Reg -> MstgArg -> AsmR -> Either String AsmR
emitArgInto _ _ dst (MLitArg lit) b = do
  v <- litWord lit
  Right (emitWs (li64 dst v) b)
emitArgInto env ctx dst (MVarArg ident) b = emitVarInto env ctx dst ident b

-- ------------------------------------------------------------ primops

-- | Lower one @MPrimOp@ into @A0@. Scratch: @T0@, @T1@.
emitPrimOp :: Env -> Ctx -> String -> [MstgArg] -> AsmR -> Either String AsmR
emitPrimOp env ctx op args b = case (op, args) of
  ("+#", [a, c]) -> arith encAdd encAddi id a c b
  ("+#", _) -> refuse "arity: +# wants 2 args"
  ("-#", [a, c]) -> arith encSub encAddi negate a c b
  ("-#", _) -> refuse "arity: -# wants 2 args"
  ("*#", [a, c]) -> rrm encMul a c b
  ("*#", _) -> refuse "arity: *# wants 2 args"
  ("quotInt#", [a, c]) -> rrm encDiv a c b
  ("quotInt#", _) -> refuse "arity: quotInt# wants 2 args"
  ("quotWord#", [a, c]) -> rrm encDivu a c b
  ("quotWord#", _) -> refuse "arity: quotWord# wants 2 args"
  ("remInt#", [a, c]) -> rrm encRem a c b
  ("remInt#", _) -> refuse "arity: remInt# wants 2 args"
  ("remWord#", [a, c]) -> rrm encRemu a c b
  ("remWord#", _) -> refuse "arity: remWord# wants 2 args"
  ("negateInt#", [a]) -> do
    b1 <- emitArgInto env ctx T0 a b
    Right (emitW (encSub A0 RZero T0) b1)
  ("negateInt#", _) -> refuse "arity: negateInt# wants 1 arg"
  ("==#", [a, c]) -> cmpOp "==#" a c b
  ("==#", _) -> refuse "arity: ==# wants 2 args"
  ("/=#", [a, c]) -> cmpOp "/=#" a c b
  ("/=#", _) -> refuse "arity: /=# wants 2 args"
  ("<#", [a, c]) -> cmpOp "<#" a c b
  ("<#", _) -> refuse "arity: <# wants 2 args"
  ("<=#", [a, c]) -> cmpOp "<=#" a c b
  ("<=#", _) -> refuse "arity: <=# wants 2 args"
  (">#", [a, c]) -> cmpOp ">#" a c b
  (">#", _) -> refuse "arity: ># wants 2 args"
  (">=#", [a, c]) -> cmpOp ">=#" a c b
  (">=#", _) -> refuse "arity: >=# wants 2 args"
  ("andI#", [a, c]) -> arith encAnd encAndi id a c b
  ("andI#", _) -> refuse "arity: andI# wants 2 args"
  ("and#", [a, c]) -> arith encAnd encAndi id a c b
  ("and#", _) -> refuse "arity: and# wants 2 args"
  ("orI#", [a, c]) -> arith encOr encOri id a c b
  ("orI#", _) -> refuse "arity: orI# wants 2 args"
  ("or#", [a, c]) -> arith encOr encOri id a c b
  ("or#", _) -> refuse "arity: or# wants 2 args"
  ("xorI#", [a, c]) -> arith encXor encXori id a c b
  ("xorI#", _) -> refuse "arity: xorI# wants 2 args"
  ("xor#", [a, c]) -> arith encXor encXori id a c b
  ("xor#", _) -> refuse "arity: xor# wants 2 args"
  ("sll#", [a, c]) -> shiftOp encSll encSlli a c b
  ("sll#", _) -> refuse "arity: sll# wants 2 args"
  ("srl#", [a, c]) -> shiftOp encSrl encSrli a c b
  ("srl#", _) -> refuse "arity: srl# wants 2 args"
  ("sra#", [a, c]) -> shiftOp encSra encSrai a c b
  ("sra#", _) -> refuse "arity: sra# wants 2 args"
  ("uncheckedIShl#", [a, c]) -> shiftOp encSll encSlli a c b
  ("uncheckedIShl#", _) -> refuse "arity: uncheckedIShl# wants 2 args"
  ("uncheckedIShr#", [a, c]) -> shiftOp encSra encSrai a c b
  ("uncheckedIShr#", _) -> refuse "arity: uncheckedIShr# wants 2 args"
  ("uncheckedShiftRL#", [a, c]) -> shiftOp encSrl encSrli a c b
  ("uncheckedShiftRL#", _) -> refuse "arity: uncheckedShiftRL# wants 2 args"
  ("tagToEnum#", [a]) -> emitArgInto env ctx A0 a b
  ("tagToEnum#", _) -> refuse "arity: tagToEnum# wants 1 arg"
  ("dataToTagSmall#", [a]) -> emitArgInto env ctx A0 a b
  ("dataToTagSmall#", _) -> refuse "arity: dataToTagSmall# wants 1 arg"
  (name, _) -> refuse ("unsupported primop: " ++ name)
  where
    evalBinOperands a c b0 = do
      b1 <- emitArgInto env ctx T0 a b0
      let b2 = emitW (encSd T0 FP primScratchSlot) b1
      b3 <- emitArgInto env ctx T1 c b2
      Right (emitW (encLd T0 FP primScratchSlot) b3)
    rrm enc a c b0 = do
      b1 <- evalBinOperands a c b0
      Right (emitW (enc A0 T0 T1) b1)
    arith encR encI adj a c b0 = case c of
      MLitArg lit -> case imm12 lit of
        Just k
          | adj k >= -2048 && adj k <= 2047 -> do
              b1 <- emitArgInto env ctx T0 a b0
              Right (emitW (encI A0 T0 (adj k)) b1)
          | otherwise -> rrm encR a c b0
        Nothing -> rrm encR a c b0
      MVarArg _ -> rrm encR a c b0
    shiftOp encR encI a c b0 = case c of
      MLitArg lit -> case litWord lit of
        Right v -> do
          b1 <- emitArgInto env ctx T0 a b0
          Right (emitW (encI A0 T0 (fromIntegral (v .&. 63))) b1)
        Left err -> Left err
      MVarArg _ -> do
        b1 <- evalBinOperands a c b0
        Right (emitW (encR A0 T0 T1) b1)
    cmpOp cmp a c b0 = case (cmp, c) of
      ("==#", MLitArg (NumberLit _ "0")) -> do
        b1 <- emitArgInto env ctx T0 a b0
        Right (emitW (encSltiu A0 T0 1) b1)
      ("<#", MLitArg lit) -> case imm12 lit of
        Just k -> do
          b1 <- emitArgInto env ctx T0 a b0
          Right (emitW (encSlti A0 T0 k) b1)
        Nothing -> fullCmp cmp a c b0
      _ -> fullCmp cmp a c b0
    fullCmp cmp a c b0 = do
      b1 <- evalBinOperands a c b0
      finishCmp cmp b1
    finishCmp cmp b1 = case cmp of
      "==#" ->
        Right (emitW (encSltiu A0 T0 1) (emitW (encXor T0 T0 T1) b1))
      "/=#" ->
        Right (emitW (encSltu A0 RZero T0) (emitW (encXor T0 T0 T1) b1))
      "<#" ->
        Right (emitW (encSlt A0 T0 T1) b1)
      "<=#" ->
        Right (emitW (encXori A0 T0 1) (emitW (encSlt T0 T1 T0) b1))
      ">#" ->
        Right (emitW (encSlt A0 T1 T0) b1)
      ">=#" ->
        Right (emitW (encXori A0 T0 1) (emitW (encSlt T0 T0 T1) b1))
      _ -> refuse ("unsupported comparison: " ++ cmp)

-- ------------------------------------------------------------ expressions

-- | Resolve a callee to its function symbol. Locally-bound values are
-- refused (no shadowing: a local applied as a function is either a
-- higher-order closure, handled by 'emitApply', or outside the subset).
resolveCall :: Env -> Ctx -> MstgIdent -> Either String String
resolveCall env _ctx ident
  | Map.member ident (envRegs env)
      || Map.member ident (envSlots env)
      || Map.member ident (envThunks env) =
      refuse ("cannot apply a locally-bound value as a function: " ++ show ident)
  | otherwise = case Map.lookup (miName ident) (envInfoIds env) of
      Just _ -> Right ("fn." ++ miName ident)
      Nothing -> refuse ("unknown call target: " ++ show ident)

-- | Stage an argument vector into caller scratch slots @-24-8*k@ so
-- thunk forcing on later arguments never clobbers earlier lanes.
stageArgs :: String -> Int -> Env -> Ctx -> [MstgArg] -> AsmR -> Either String AsmR
stageArgs label maxArity env ctx args b0
  | length args > maxArity = refuse label
  | otherwise = go (0 :: Int) args b0
  where
    go _ [] b = Right b
    go i (a : rest) b = do
      b1 <- emitArgInto env ctx A0 a b
      go (i + 1) rest (emitW (encSd A0 FP (scratchOff i)) b1)

-- | Load staged arguments into @argRegs@.
emitCallArgs :: Env -> Ctx -> [MstgArg] -> AsmR -> Either String AsmR
emitCallArgs env ctx args b0 = do
  b1 <- stageArgs "call arity exceeds 8 arguments" 8 env ctx args b0
  let n = length args
  regs <- mapM (indexReg "call argument" argRegs) [0 .. n - 1]
  -- See Note [B3 Rv64 strict total folds].
  let b2 = foldStrictB3 (\acc (i, r) -> emitW (encLd r FP (scratchOff i)) acc) b1 (zip [(0 :: Int) ..] regs)
  Right b2

-- | Emit a direct call; tail self-calls become a loop jump.
emitCall :: Env -> Ctx -> MstgIdent -> [MstgArg] -> Bool -> Int -> AsmR -> Either String AsmR
emitCall env ctx fun args isTail loopLabel b
  | isTail && notLocal && ("fn." ++ miName fun) == envSelf env = do
      b1 <- emitCallArgs env ctx args b
      Right (branchLocalR (encJal RZero) jRange loopLabel b1)
  | Map.member fun (envThunks env) =
      refuse ("cannot apply a thunk as a function: " ++ show fun)
  | Map.member fun (envRegs env) || Map.member fun (envSlots env) =
      emitApply env ctx fun args b
  | otherwise = do
      sym <- resolveCall env ctx fun
      b1 <- emitCallArgs env ctx args b
      let b2 = emitFixupR (encAuipc T2 0) Rv64GotAuipc sym 0 b1
          b3 = emitFixupR (encLd T2 T2 0) Rv64GotLd sym 0 b2
      Right (emitW (encJalr RA T2 0) b3)
  where
    notLocal =
      not (Map.member fun (envRegs env))
        && not (Map.member fun (envSlots env))
        && not (Map.member fun (envThunks env))

-- | Generic closure application: the callee is a heap @KindFun@
-- closure pointer. Loads the header, extracts the @InfoId@ with
-- @SRLI #32@, materializes the GOT base with an @auipc@\/@addi@
-- pair over the GOT-base-denoting symbol (an address, never a load:
-- loading would read the first slot's function VMA instead of the
-- base), scales the slot index by 8, and calls through
-- @got[InfoId]@ with the closure in @A0@ and arguments from @A1@.
emitApply :: Env -> Ctx -> MstgIdent -> [MstgArg] -> AsmR -> Either String AsmR
emitApply env ctx cloIdent args b = do
  loc <- lookupVar env cloIdent
  b1 <- stageArgs "closure application exceeds 7 arguments" 7 env ctx args b
  let n = length args
      b2 = emitVarMove A0 loc b1
  regs <- mapM (indexReg "closure-apply argument" applyRegs) [0 .. n - 1]
  -- See Note [B3 Rv64 strict total folds].
  let b3 = foldStrictB3 (\acc (i, r) -> emitW (encLd r FP (scratchOff i)) acc) b2 (zip [(0 :: Int) ..] regs)
      b4 = emitW (encLd T1 A0 0) b3
      b5 = emitW (encSrli T1 T1 32) b4
      b6 = emitFixupR (encAuipc T2 0) Rv64GotAuipc (ctxGotBase ctx) 0 b5
      b7 = emitFixupR (encAddi T2 T2 0) Rv64GotAddi (ctxGotBase ctx) 0 b6
      b8 = emitW (encSlli T1 T1 3) b7
      b9 = emitW (encAdd T2 T2 T1) b8
      b10 = emitW (encLd T2 T2 0) b9
  Right (emitW (encJalr RA T2 0) b10)

-- | Move a variable (or force a thunk variable) into a register.
-- Forcing a thunk loads its self-contained cell into @A0@ and calls
-- the stub GOT-indirectly (@auipc@\/@ld@ of the stub slot, then
-- @jalr@); the result returns in @A0@.
emitVarInto :: Env -> Ctx -> Reg -> MstgIdent -> AsmR -> Either String AsmR
emitVarInto env ctx dst ident b =
  case Map.lookup ident (envThunks env) of
    Just (cellOff, stubSlot) -> do
      sym <- maybe (refuse "internal: thunk stub symbol missing") Right (Map.lookup stubSlot (ctxStubSyms ctx))
      let b1 = emitW (encLd A0 FP cellOff) b
          b2 = emitFixupR (encAuipc T2 0) Rv64GotAuipc sym 0 b1
          b3 = emitFixupR (encLd T2 T2 0) Rv64GotLd sym 0 b2
          b4 = emitW (encJalr RA T2 0) b3
      Right (if dst == A0 then b4 else emitW (encAddi dst A0 0) b4)
    Nothing -> do
      loc <- lookupVar env ident
      Right (emitVarMove dst loc b)

-- | Expression lowering. Result lands in @A0@ (tuples: @A0@-@A3@).
-- 'isTail' enables self-tail-call loops to 'loopLabel'.
emitExpr :: Env -> MstgExpr -> Bool -> Int -> Ctx -> AsmR -> Either String AsmR
emitExpr env expr isTail loopLabel ctx b = case expr of
  MLit lit -> do
    v <- litWord lit
    Right (emitWs (li64 A0 v) b)
  MVar ident -> emitVarInto env ctx A0 ident b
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

emitTupleArgs :: Env -> Ctx -> [MstgArg] -> AsmR -> Either String AsmR
emitTupleArgs env ctx args b0 = do
  b1 <- stageArgs "unboxed tuple exceeds 4 lanes" 4 env ctx args b0
  let n = length args
  regs <- mapM (indexReg "tuple lane" laneRegs) [0 .. n - 1]
  -- See Note [B3 Rv64 strict total folds].
  Right (foldStrictB3 (\acc (i, r) -> emitW (encLd r FP (scratchOff i)) acc) b1 (zip [(0 :: Int) ..] regs))

-- | Selector-index bound: the field load is @encLd A0,T0,#8*(n+1)@
-- and 'encLd' keeps only the low 12 bits of its offset, so an
-- out-of-range index would silently read the wrong word instead of
-- failing. 'checkSelectorIndex' refuses negative indices (underflow
-- below the object base) and indices whose byte offset leaves the
-- signed 12-bit immediate (@n > 254@), before any word is emitted.
checkSelectorIndex :: Int -> Either String Int
checkSelectorIndex n
  | toInteger n < 0 = refuse ("selector index underflow: " ++ show n)
  | 8 * (toInteger n + 1) > 2047 =
      refuse ("selector index out of 12-bit atom bound: " ++ show n)
  | otherwise = Right n

-- | Single-field selector: @a0 = payload[n]@ of the heap object.
-- Applied to a thunk variable this projects the memo cell itself
-- (never forcing), which is the sanctioned primitive for observing
-- memo state (@done@).
emitSelector :: Env -> Ctx -> Int -> MstgIdent -> MstgArg -> AsmR -> Either String AsmR
emitSelector env ctx n _con scrut b = do
  _ <- checkSelectorIndex n
  case scrut of
    MVarArg ident -> case Map.lookup ident (envThunks env) of
      Just (cellOff, _) ->
        Right
          ( emitW (encLd A0 T0 (8 * (n + 1)))
              (emitW (encLd T0 FP cellOff) b)
          )
      Nothing -> strictPath
    MLitArg _ -> refuse "selector over a literal is outside the native subset"
  where
    strictPath = do
      b1 <- emitArgInto env ctx T0 scrut b
      Right (emitW (encLd A0 T0 (8 * (n + 1))) b1)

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
  { ctxConInfo :: Map.Map String ConInfo
  , ctxFunSlots :: Map.Map String InfoId
  -- | Let-thunk stubs keyed by @show body@:
  -- @(stubSym, InfoId, body, captures)@.
  , ctxThunkMap :: Map.Map String (String, InfoId, MstgExpr, [Capture])
  , ctxSelTargets :: [MstgIdent]
  -- | Stub 'InfoId' to stub symbol (for thunk-forcing calls).
  , ctxStubSyms :: Map.Map InfoId String
  -- | GOT-base-denoting symbol: the first GOT entry, whose slot VMA is
  -- the GOT base (used by generic closure application).
  , ctxGotBase :: String
  }

-- | True when a zero-arg @let@ binding needs a heap memo cell: lifted
-- (@ptr@\/@lifted@) bindings or bindings explicitly inspected via a selector.
-- Unlifted scalar (@int@\/@word@) bindings evaluate strictly into frame slots.
needsHeapThunk :: [MstgIdent] -> MstgBinder -> Bool
needsHeapThunk selIds b =
  binderReps b `elem` [[MstgRep "ptr"], [MstgRep "lifted"]]
    || binderIdent b `elem` selIds

-- | Collect variables scrutinized by @MAllocSelector@\/@MSelector@.
collectSelectorTargets :: MstgExpr -> [MstgIdent]
collectSelectorTargets expr = case expr of
  MAllocSelector _ _ (MVarArg i) -> [i]
  MLet _ binds body -> concatMap rhsSels binds ++ collectSelectorTargets body
  MLetNoEscape _ binds body -> concatMap rhsSels binds ++ collectSelectorTargets body
  MCase scrut _ _ alts -> collectSelectorTargets scrut ++ concatMap (\(MstgAlt _ _ rhs) -> collectSelectorTargets rhs) alts
  MTick _ inner -> collectSelectorTargets inner
  MChargeBytes _ inner -> collectSelectorTargets inner
  MSpeculativeEval _ fast fallback -> collectSelectorTargets fast ++ collectSelectorTargets fallback
  _ -> []
  where
    rhsSels (MstgBind _ rhs) = case rhs of
      MSelector _ _ (MVarArg i) -> [i]
      MClosure _ _ _ _ body _ _ -> collectSelectorTargets body
      MThunk inner -> collectSelectorTargets inner
      MSingleEntry inner -> collectSelectorTargets inner
      _ -> []

-- | All top-level function binders in a module (refuses non-function items).
collectFns :: MstgModule -> Either String [(MstgBinder, MstgRhs)]
collectFns mm = concat <$> mapE itemFns (mstgItems mm)
  where
    itemFns (MBindGroup _ binds) = mapE bindFn binds
    itemFns (MStringItem b _) = refuse ("string items are outside the native subset: " ++ miName (binderIdent b))
    bindFn (MstgBind b rhs@(MClosure {})) = Right (b, rhs)
    bindFn (MstgBind b _) = refuse ("top-level non-function binding is outside the native subset: " ++ miName (binderIdent b))

-- | Walk an expression collecting heap let-thunk bodies (@show@-keyed).
collectThunks :: [MstgIdent] -> MstgExpr -> [(String, MstgExpr)]
collectThunks selIds expr = case expr of
  MLet _ binds body -> concatMap rhsThunks binds ++ collectThunks selIds body
  MLetNoEscape _ binds body -> concatMap rhsThunks binds ++ collectThunks selIds body
  MCase scrut _ _ alts -> collectThunks selIds scrut ++ concatMap (\(MstgAlt _ _ rhs) -> collectThunks selIds rhs) alts
  MTick _ inner -> collectThunks selIds inner
  MChargeBytes _ inner -> collectThunks selIds inner
  MSpeculativeEval _ fast fallback -> collectThunks selIds fast ++ collectThunks selIds fallback
  _ -> []
  where
    rhsThunks (MstgBind b rhs) = case rhs of
      MClosure _ _ _ [] body _ _
        | needsHeapThunk selIds b -> (show body, body) : collectThunks selIds body
        | otherwise -> collectThunks selIds body
      MThunk body
        | needsHeapThunk selIds b -> (show body, body) : collectThunks selIds body
        | otherwise -> collectThunks selIds body
      MSingleEntry body
        | needsHeapThunk selIds b -> (show body, body) : collectThunks selIds body
        | otherwise -> collectThunks selIds body
      MClosure _ _ _ _ body _ _ -> collectThunks selIds body
      _ -> []

-- ------------------------------------------------------------ let / case / con

-- | Exactly one slot, or an internal error.
singleSlot :: [Int] -> Either String Int
singleSlot [off] = Right off
singleSlot _ = refuse "internal: slot allocation mismatch"

allocSlots :: Env -> Int -> Either String [Int]
allocSlots env n = do
  let used = Map.size (envSlots env) + Map.size (envThunks env)
  if used + n > maxSlots
    then refuse "frame overflow: too many live let-bound scalars"
    else Right [userOff (used + i) | i <- [0 .. n - 1]]

-- | Lower @let@\/@let-no-escape@. Strict values spill to frame slots;
-- zero-argument closures become memoized GOT-forced thunk cells.
emitLet :: Env -> Bool -> [MstgBind] -> MstgExpr -> Bool -> Int -> Ctx -> AsmR -> Either String AsmR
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
      let hdr :: Word64
          hdr = packClosureHeader stubSlot 0 KindThunk
          b1 = emitWs (li64 T0 hdr) acc
          b2 = emitW (encSd T0 S11 0) b1
          b3 = emitW (encSd RZero S11 8) b2
          b4 = emitW (encSb RZero S11 16) b3
      (_, bCaps) <- storeThunkCaps e (0 :: Int) caps b4
      let cellBytes = 24 + 8 * length caps
          b6 = emitW (encSd S11 FP off) bCaps
          b7 = emitW (encAddi S11 S11 cellBytes) b6
          e2 = e {envThunks = Map.insert (binderIdent binder) (off, stubSlot) (envThunks e)}
      Right (e2, b7)
    storeThunkCaps e2 _ [] acc = Right (e2, acc)
    storeThunkCaps e2 idx ((ident, mbStub) : rest) acc = do
      acc1 <- case mbStub of
        Just _ -> case Map.lookup ident (envThunks e2) of
          Just (cellOff, _) -> Right (emitW (encLd T0 FP cellOff) acc)
          Nothing -> refuse ("thunk capture shape mismatch: " ++ show ident)
        Nothing -> do
          loc <- lookupVar e2 ident
          Right (emitVarMove T0 loc acc)
      storeThunkCaps e2 (idx + 1) rest (emitW (encSd T0 S11 (24 + 8 * idx)) acc1)

-- | Lower @case@: fused comparison branches, unboxed comparisons, ADT
-- tag dispatch, tuple lanes, and default fallthrough. Payload binders
-- spill to frame slots inside each matched arm.
emitCase :: Env -> MstgExpr -> MstgBinder -> MstgAltType -> [MstgAlt] -> Bool -> Int -> Ctx -> AsmR -> Either String AsmR
emitCase env scrut bndr altType alts isTail loopLabel ctx b = case altType of
  MMultiAlt _ -> emitTupleCase env scrut bndr alts isTail loopLabel ctx b
  MAlgAlt _ -> emitTagCase env scrut bndr alts isTail loopLabel ctx b
  MPrimAlt _ -> emitPrimCase env scrut bndr alts isTail loopLabel ctx b
  MPolyAlt -> emitPrimCase env scrut bndr alts isTail loopLabel ctx b

emitTupleCase :: Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Bool -> Int -> Ctx -> AsmR -> Either String AsmR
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
      regs <- mapM (indexReg "tuple lane" laneRegs) (take (length offs) [(0 :: Int) ..])
      let e2 =
            e
              { envSlots =
                  Map.fromList (zip (map binderIdent binders) offs)
                    `Map.union` envSlots e
              }
          -- See Note [B3 Rv64 strict total folds].
          acc1 = foldStrictB3 (\a (off, r) -> emitW (encSd r FP off) a) acc (zip offs regs)
      emitExpr e2 rhs isTail loopLabel ctx acc1

-- | Lower @case@ on an unboxed scalar: fused comparison branches when
-- the scrutinee is a comparison primop over dead binders, otherwise
-- @MLitAlt@ chains plus an optional trailing @MDefaultAlt@. The
-- scrutinee spills to a frame slot first so every alternative
-- observes the same value.
emitPrimCase :: Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Bool -> Int -> Ctx -> AsmR -> Either String AsmR
emitPrimCase env scrut bndr alts isTail loopLabel ctx b =
  case matchFused scrut bndr alts of
    Just (op, a, c, rTrue, rFalse) -> emitFused env a c op rTrue rFalse isTail loopLabel ctx b
    Nothing -> emitLitChain env scrut bndr alts isTail loopLabel ctx b
  where
    emitFused e a c op rTrue rFalse tl ll cc acc = do
      b1 <- evalFusedOperands e cc a c acc
      let (lTrue, b2) = newLabelR b1
          (lEnd, b3) = newLabelR b2
      b4 <- fuseBranch op lTrue b3
      b6 <- emitExpr e rFalse tl ll cc b4
      let b7 = branchLocalR (encJal RZero) jRange lEnd b6
          b8 = defLabelR lTrue b7
      b9 <- emitExpr e rTrue tl ll cc b8
      Right (defLabelR lEnd b9)
    fuseBranch o l acc2 = case o of
      "==#" -> Right (branchLocalR (encBeq T0 T1) bRange l acc2)
      "/=#" -> Right (branchLocalR (encBne T0 T1) bRange l acc2)
      "<#" -> Right (branchLocalR (encBlt T0 T1) bRange l acc2)
      "<=#" -> Right (branchLocalR (encBge T1 T0) bRange l acc2)
      ">#" -> Right (branchLocalR (encBlt T1 T0) bRange l acc2)
      ">=#" -> Right (branchLocalR (encBge T0 T1) bRange l acc2)
      _ -> refuse ("unsupported fused comparison: " ++ o)
    evalFusedOperands e cc x y acc0 = do
      acc1 <- emitArgInto e cc T0 x acc0
      let acc2 = emitW (encSd T0 FP primScratchSlot) acc1
      acc3 <- emitArgInto e cc T1 y acc2
      Right (emitW (encLd T0 FP primScratchSlot) acc3)

-- | Match a fusable comparison case: scrutinee @op a c@ with @op@ one
-- of the six comparisons, exactly @1@- and @0@\/default-alternatives
-- with empty binder lists, and a case binder dead in both right-hand
-- sides. Returns @(op, a, c, trueRhs, falseRhs)@.
matchFused :: MstgExpr -> MstgBinder -> [MstgAlt] -> Maybe (String, MstgArg, MstgArg, MstgExpr, MstgExpr)
matchFused (MOp (MPrimOp op) [a, c] _ _) bndr alts
  | op == "==#" || op == "/=#" || op == "<#" || op == "<=#" || op == ">#" || op == ">=#" =
      case alts of
        [MstgAlt (MLitAlt (NumberLit _ "1")) [] rT, altF] -> falseAlt rT altF
        [altF, MstgAlt (MLitAlt (NumberLit _ "1")) [] rT] -> falseAlt rT altF
        _ -> Nothing
  where
    falseAlt rT (MstgAlt MDefaultAlt [] rF) = checkDead rT rF
    falseAlt rT (MstgAlt (MLitAlt (NumberLit _ "0")) [] rF) = checkDead rT rF
    falseAlt _ _ = Nothing
    checkDead rT rF
      | binderIdent bndr `elem` freeVarsExpr rT = Nothing
      | binderIdent bndr `elem` freeVarsExpr rF = Nothing
      | otherwise = Just (op, a, c, rT, rF)
matchFused _ _ _ = Nothing

-- | Lower @case@ on an unboxed scalar via literal chains.
emitLitChain :: Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Bool -> Int -> Ctx -> AsmR -> Either String AsmR
emitLitChain env scrut bndr alts isTail loopLabel ctx b = do
  b1 <- emitExpr env scrut False 0 ctx b
  offs0 <- allocSlots env 1
  off <- singleSlot offs0
  let b2 = emitSpill off b1
      e0 = env {envSlots = Map.insert (binderIdent bndr) off (envSlots env)}
      (lEnd, b3) = newLabelR b2
  emitAlts e0 off lEnd alts b3
  where
    emitAlts _ _ lEnd [] acc = Right (defLabelR lEnd acc)
    emitAlts e off lEnd (MstgAlt MDefaultAlt binders rhs : rest) acc = do
      (e2, acc1) <- bindExtra e binders off acc
      acc2 <- emitExpr e2 rhs isTail loopLabel ctx acc1
      emitAlts e off lEnd rest (branchLocalR (encJal RZero) jRange lEnd acc2)
    emitAlts e off lEnd (MstgAlt (MLitAlt lit) binders rhs : rest) acc = do
      v <- litWord lit
      (e2, acc1) <- bindExtra e binders off acc
      let (lNext, acc2) = newLabelR acc1
          acc3 = cmpLit off v lNext acc2
      acc4 <- emitExpr e2 rhs isTail loopLabel ctx acc3
      emitAlts e off lEnd rest (defLabelR lNext (branchLocalR (encJal RZero) jRange lEnd acc4))
    emitAlts _ _ _ (MstgAlt (MDataAlt _) _ _ : _) _ =
      refuse "data alternative in an unboxed case (use MAlgAlt)"
    cmpLit slot v lNext acc =
      let acc0 = emitW (encLd T0 FP slot) acc
          acc1 = emitWs (li64 T1 v) acc0
       in branchLocalR (encBne T0 T1) bRange lNext acc1
    bindExtra e [] _ acc = Right (e, acc)
    bindExtra e (binder : _) slot acc = do
      offs2 <- allocSlots e 1
      off2 <- singleSlot offs2
      let acc1 = emitW (encSd T0 FP off2) (emitW (encLd T0 FP slot) acc)
      Right (e {envSlots = Map.insert (binderIdent binder) off2 (envSlots e)}, acc1)

-- | Lower @case@ on a heap constructor: load the header, shift out
-- the tag, chain @MDataAlt@ comparisons, fall through to @MDefaultAlt@.
-- Payload fields spill to frame slots inside each matched arm.
emitTagCase :: Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Bool -> Int -> Ctx -> AsmR -> Either String AsmR
emitTagCase env scrut bndr alts isTail loopLabel ctx b = do
  b1 <- emitExpr env scrut False 0 ctx b
  ptrOffs <- allocSlots env 1
  ptrOff <- singleSlot ptrOffs
  let b2 = emitSpill ptrOff b1
      e0 = env {envSlots = Map.insert (binderIdent bndr) ptrOff (envSlots env)}
      (lEnd, b3) = newLabelR b2
  emitAlts e0 ptrOff lEnd alts b3
  where
    emitAlts _ _ lEnd [] acc = Right (defLabelR lEnd acc)
    emitAlts e ptrOff lEnd (MstgAlt MDefaultAlt binders rhs : rest) acc = do
      let accPtr = emitW (encLd T0 FP ptrOff) acc
      (e2, acc1) <- bindPayload e binders accPtr
      acc2 <- emitExpr e2 rhs isTail loopLabel ctx acc1
      emitAlts e ptrOff lEnd rest (branchLocalR (encJal RZero) jRange lEnd acc2)
    emitAlts e ptrOff lEnd (MstgAlt (MDataAlt con) binders rhs : rest) acc = do
      ConInfo _ tag _ <- maybe (refuse ("unknown constructor: " ++ miName con)) Right (Map.lookup (miName con) (ctxConInfo ctx))
      let (lNext, acc0) = newLabelR acc
          accPtr = emitW (encLd T0 FP ptrOff) acc0
          accHdr = emitW (encLd T1 T0 0) accPtr
          accShr = emitW (encSrli T1 T1 8) accHdr
          -- Zero-extend the low 16 tag bits (@andi@ only keeps 12).
          accLo = emitW (encSlli T1 T1 48) accShr
          accMsk = emitW (encSrli T1 T1 48) accLo
          accTag = emitWs (li64 T2 (fromIntegral tag)) accMsk
          accCmp = branchLocalR (encBne T1 T2) bRange lNext accTag
      (e2, acc1) <- bindPayload e binders accCmp
      acc2 <- emitExpr e2 rhs isTail loopLabel ctx acc1
      emitAlts e ptrOff lEnd rest (defLabelR lNext (branchLocalR (encJal RZero) jRange lEnd acc2))
    emitAlts _ _ _ (MstgAlt (MLitAlt _) _ _ : _) _ =
      refuse "literal alternative in an algebraic case (use MPrimAlt)"
    bindPayload e [] acc = Right (e, acc)
    bindPayload e binders acc = do
      offs <- allocSlots e (length binders)
      let pairs = zip binders offs
          e2 = e {envSlots = foldr (\(bd, off) m -> Map.insert (binderIdent bd) off m) (envSlots e) pairs}
          emitLoad a (bd, off) =
            emitW (encSd T1 FP off)
              (emitW (encLd T1 T0 (8 * (fieldIndex bd binders + 1))) a)
      -- See Note [B3 Rv64 strict total folds].
      Right (e2, foldStrictB3 emitLoad acc pairs)

-- | Position of a binder in its alternative's binder list.
fieldIndex :: MstgBinder -> [MstgBinder] -> Int
fieldIndex bd = go 0
  where
    go _ [] = 0
    go n (x : xs)
      | binderIdent x == binderIdent bd = n
      | otherwise = go (n + 1) xs

-- ------------------------------------------------------------ functions

-- | Frame prologue: @addi SP,SP,-512@, save @RA@\/@FP@, @addi FP,SP,512@.
emitPrologue :: AsmR -> AsmR
emitPrologue b0 =
  let b1 = emitW (encAddi SP SP (-frameBytes)) b0
      b2 = emitW (encSd RA SP raSaveOff) b1
      b3 = emitW (encSd FP SP fpSaveOff) b2
   in emitW (encAddi FP SP frameBytes) b3

-- | Frame epilogue: restore @RA@\/@FP@\/@SP@, @jalr x0,0(RA)@.
emitEpilogue :: AsmR -> AsmR
emitEpilogue b0 =
  let b1 = emitW (encLd RA SP raSaveOff) b0
      b2 = emitW (encLd FP SP fpSaveOff) b1
      b3 = emitW (encAddi SP SP frameBytes) b2
   in emitW (encJalr RZero RA 0) b3

funSym :: MstgIdent -> String
funSym ident = "fn." ++ miName ident

-- | Emit one top-level function atom with a plain frame and @ret@.
emitFunction :: Ctx -> MstgBinder -> MstgRhs -> Either String (Rv64Atom, [Rv64Fixup])
emitFunction ctx binder rhs = case rhs of
  MClosure _ _ _ args body _ _ -> do
    let sym = funSym (binderIdent binder)
        name = miName (binderIdent binder)
    if length args > 8
      then refuse ("function arity exceeds 8 arguments: " ++ name)
      else Right ()
    let env0 = emptyEnv sym (ctxFunSlots ctx)
        b0 = emitPrologue emptyAsmR
    offs <- allocSlots env0 (length args)
    argRs <- mapM (indexReg "function argument" argRegs) (take (length offs) [(0 :: Int) ..])
    let (lLoop, b1a) = newLabelR b0
        b2 = defLabelR lLoop b1a
        -- See Note [B3 Rv64 strict total folds].
        b4 = foldStrictB3 (\acc (off, r) -> emitW (encSd r FP off) acc) b2 (zip offs argRs)
        env1 =
          env0
            { envSlots =
                Map.fromList (zip (map binderIdent args) offs)
                  `Map.union` envSlots env0
            }
    b5 <- emitExpr env1 body True lLoop ctx b4
    let b6 = emitEpilogue b5
    (code, rawFix) <- finishAsmR b6
    Right (Rv64Atom sym code [], [Rv64Fixup o k t ad | (o, k, t, ad) <- rawFix])
  _ -> refuse ("top-level right-hand side is not a function: " ++ miName (binderIdent binder))

-- | Emit the entry atom: @mmap@ prelude, zeroed argument lanes, a
-- direct call to the user entry closure, then print-and-exit. The
-- entry atom never returns.
buildEntryAtom :: String -> Int -> Either String (Rv64Atom, [Rv64Fixup])
buildEntryAtom entryStr arity = do
  -- The entry atom zeroes the incoming argument lanes with one @addi@
  -- each and the lane vector is 8 wide; a wider entry would silently
  -- drop lanes (only the later function-body check would fail). Refuse
  -- eagerly so the diagnostic names the entry.
  if arity < 0 || arity > 8
    then refuse ("entry arity out of 0..8 bound: " ++ show arity ++ " for " ++ entryStr)
    else Right ()
  let b0 = emitPrologue emptyAsmR
      b1 = buildMmapPreludeR b0
      -- See Note [B3 Rv64 strict total folds].
      b2 = foldStrictB3 (\acc r -> emitW (encAddi r RZero 0) acc) b1 (take arity argRegs)
      b3 = emitFixupR (encJal RA 0) Rv64Jal ("fn." ++ entryStr) 0 b2
      b4 = emitPrintAndExit b3
  (code, rawFix) <- finishAsmR b4
  Right (Rv64Atom entrySym code [], [Rv64Fixup o k t ad | (o, k, t, ad) <- rawFix])

-- | Emit one let-thunk force stub: @A0@ carries the cell pointer
-- (flat captures stored at @[A0, #24 + 8*i]@, value at @[A0, #8]@,
-- done byte at @[A0, #16]@). The fast path returns @[A0, #8]@
-- immediately when the done byte is set; the slow path loads captures
-- into frame slots, evaluates the body, memoizes the result, rewrites
-- the header to @KindInd@ (single-force), sets the done byte, and
-- returns the memoized value.
emitStub :: Ctx -> String -> InfoId -> MstgExpr -> [Capture] -> Either String (Rv64Atom, [Rv64Fixup])
emitStub ctx sym iid body caps = do
  let env0 = emptyEnv sym (ctxFunSlots ctx)
      (lHit, s1) = newLabelR emptyAsmR
      (lEnd, _) = newLabelR s1
      b0 = emitPrologue emptyAsmR
      b1 = emitW (encLbu T0 A0 16) b0
      b2 = branchLocalR (encBne T0 RZero) bRange lHit b1
      b3 = emitW (encSd A0 FP tmpSlot) b2
  (env1, bCaps) <- spillCaptures env0 (0 :: Int) caps b3
  b5 <- emitExpr env1 body False 0 ctx bCaps
  let b6 = emitW (encLd T0 FP tmpSlot) b5
      b7 = emitW (encSd A0 T0 8) b6
      hdr = packClosureHeader iid 0 KindInd
      b8 = emitWs (li64 T1 hdr) b7
      b9 = emitW (encSd T1 T0 0) b8
      b10 = emitW (encAddi T1 RZero 1) b9
      b11 = emitW (encSb T1 T0 16) b10
      b12 = emitW (encLd A0 T0 8) b11
      b13 = branchLocalR (encJal RZero) jRange lEnd b12
      b14 = defLabelR lHit b13
      b15 = emitW (encLd A0 A0 8) b14
      b16 = defLabelR lEnd b15
      b17 = emitEpilogue b16
  (code, rawFix) <- finishAsmR b17
  Right (Rv64Atom sym code [], [Rv64Fixup o k t ad | (o, k, t, ad) <- rawFix])
  where
    spillCaptures e _ [] acc = Right (e, acc)
    spillCaptures e idx ((ident, mbStub) : rest) acc = do
      offs1 <- allocSlots e 1
      off <- singleSlot offs1
      let accLoad = emitW (encLd T0 A0 (24 + 8 * idx)) acc
          acc1 = emitW (encSd T0 FP off) accLoad
          e1 = case mbStub of
            Just slot -> e {envThunks = Map.insert ident (off, slot) (envThunks e)}
            Nothing -> e {envSlots = Map.insert ident off (envSlots e)}
      spillCaptures e1 (idx + 1) rest acc1

-- ------------------------------------------------------------ driver

-- | Register one top-level function binder in the info registry.
addFnR :: Map.Map String InfoId -> [(MstgBinder, MstgRhs)] -> InfoRegistry -> MstgBinder -> Either String InfoRegistry
addFnR funIds fns reg binder = do
  let name = miName (binderIdent binder)
  iid <- maybe (refuse "internal: missing fun slot") Right (Map.lookup name funIds)
  let arity = case lookup name [(miName (binderIdent b), length args) | (b, MClosure _ _ _ args _ _ _) <- fns] of
        Just n -> fromIntegral n
        Nothing -> 0
  registerInfo iid (ColdInfoEntry 0 0 0 0 0 KindFun arity) reg

-- | Register one let-thunk stub in the info registry.
addStubR :: InfoRegistry -> (String, (String, InfoId, MstgExpr, [Capture])) -> Either String InfoRegistry
addStubR r (_, (_, iid, _, _)) =
  registerInfo iid (ColdInfoEntry 0 2 0 0 0 KindThunk 0) r

-- | Register one constructor in the info registry.
addConR :: InfoRegistry -> (MstgDataCon, (InfoId, Word16)) -> Either String InfoRegistry
addConR r (dc@(MstgDataCon _ _ _ arity layout), (iid, _)) = do
  let bitmap = conBitmap layout
      n = fromIntegral arity :: Word16
  registerInfo iid (ColdInfoEntry bitmap n 0 0 0 (conKind dc) n) r

-- | Entry-binder selection: the requested entry when one is given
-- (failing closed on an unknown name), else @main@, else the first
-- top-level function.
selectEntry :: Maybe String -> [MstgBinder] -> Either String MstgBinder
selectEntry wanted binders = case wanted of
  Just name -> case [b | b <- binders, miName (binderIdent b) == name] of
    (b : _) -> Right b
    [] -> refuse ("unknown entry function: " ++ name)
  Nothing ->
    case [b | b <- binders, miName (binderIdent b) == entrySym] of
      (b : _) -> Right b
      [] -> case binders of
        (b : _) -> Right b
        [] -> refuse "module has no top-level functions"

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

-- | Compile, defaulting the entry to @main@ (or the first function).
compileRv64Module :: MstgModule -> Either String CompiledRv64
compileRv64Module = compileRv64ModuleWith Nothing

-- | Compile with an optional explicit entry symbol: @Nothing@ keeps
-- the default (@main@, else the first function); @Just name@ selects
-- the top-level function @name@ and fails closed when it is absent.
compileRv64ModuleWith :: Maybe String -> MstgModule -> Either String CompiledRv64
compileRv64ModuleWith wanted mm = do
  _ <- checkAbi
  fns <- collectFns mm
  let binders = map fst fns
  entryBinder <- selectEntry wanted binders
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
  thunkSpecs <- mapE (mkThunkSpec stubIds capMap allThunkPairs) (zip [(0 :: Int) ..] (reachThunkKeys ++ unreachThunkKeys))
  let stubSymMap = Map.fromList [(iid, sym) | (_, (sym, iid, _, _)) <- thunkSpecs]
      ctx =
        Ctx
          { ctxConInfo = conMap
          , ctxFunSlots = funIds
          , ctxThunkMap = Map.fromList thunkSpecs
          , ctxSelTargets = selIds
          , ctxStubSyms = stubSymMap
          , ctxGotBase = ghcEntryGotRv64
          }
      entryArity = case [length args | (b, MClosure _ _ _ args _ _ _) <- fns, miName (binderIdent b) == entryStr] of
        (n : _) -> n
        [] -> 0
  -- Registry: functions, then thunk stubs, then constructors.
  reg0 <- foldE (addFnR funIds fns) emptyRegistry (map fst fns)
  reg1 <- foldE addStubR reg0 (Map.toList (ctxThunkMap ctx))
  reg2 <- foldE addConR reg1 conInfos
  let cold = coldTableToBytes (Map.toList (unRegistry reg2))
      reachStubSyms = [sym | k <- reachThunkKeys, Just (sym, _, _, _) <- [Map.lookup k (ctxThunkMap ctx)]]
      gotSyms = [funSymByName n | n <- reachOrdered] ++ reachStubSyms
  (printAtom, printFix) <- buildPrintAtom
  (entryAtom, entryFix) <- buildEntryAtom entryStr entryArity
  fnResults <- mapE (uncurry (emitFunction ctx)) fns
  stubResults <- mapE (emitStubA ctx) (Map.toList (ctxThunkMap ctx))
  let pairAtoms = (entryAtom, entryFix) : fnResults ++ stubResults
      atoms = map fst pairAtoms ++ [printAtom]
      fixmap =
        Map.fromList
          ( [(ratomName a, fx) | (a, fx) <- pairAtoms]
              ++ [(ratomName printAtom, printFix)]
          )
  Right
    ( CompiledRv64
        { rvAtoms = atoms
        , rvRegistry = reg2
        , rvColdBytes = cold
        , rvGotSyms = gotSyms
        , rvEntry = entrySym
        , rvFixups = fixmap
        , crvAtoms = atoms
        , crvRegistry = reg2
        , crvColdBytes = cold
        , crvGotSyms = gotSyms
        , crvEntry = entrySym
        , crvFixups = fixmap
        }
    )
  where
    emitStubA ctxS (_, (sym, iid, stubBody, caps)) = emitStub ctxS sym iid stubBody caps
    -- See Note [B3 Codegen Atoms Perf]: the old quadratic 'reachFrom',
    -- 'nubStr', and 'sortStr' locals now live as the indexed top-level
    -- 'reachSetB3', 'nubLastB3', and 'sortNubB3'.
    assignCons _ [] = Right []
    assignCons next (dc@(MstgDataCon _ _ tag _ _) : rest) = do
      restAssigned <- assignCons (next + 1) rest
      Right ((dc, (next, fromIntegral tag)) : restAssigned)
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
classifyThunkCaptures selIds globals slots fns = foldE walkFn Map.empty fns
  where
    walkFn acc (_, MClosure _ _ _ args body _ _) = walkExpr (argEnv args) body acc
    walkFn acc _ = Right acc
    argEnv args = [(binderIdent a, (False, Nothing)) | a <- args]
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
        foldE (walkAlt (extendAlt benv bndr)) acc1 alts
      MTick _ inner -> walkExpr benv inner acc
      MChargeBytes _ inner -> walkExpr benv inner acc
      MSpeculativeEval _ fast fallback -> walkExpr benv fast acc >>= walkExpr benv fallback
      _ -> Right acc
    bindWalk benv binds rest acc = do
      let benv2 = [(binderIdent b, (isThunkBind b rhs, keyOf b rhs)) | MstgBind b rhs <- binds] ++ benv
      acc1 <- foldE (\a (MstgBind b rhs) -> walkRhs benv2 b rhs a) acc binds
      walkExpr benv2 rest acc1
    walkAlt benv acc (MstgAlt _ binders rhs) =
      walkExpr ([(binderIdent b, (False, Nothing)) | b <- binders] ++ benv) rhs acc
    extendAlt benv bndr = (binderIdent bndr, (False, Nothing)) : benv
    record benv body acc = do
      caps <- mapE (classCap benv) [i | i <- freeVarsExpr body, miName i `notElem` globals]
      case Map.lookup (show body) acc of
        Nothing -> Right (Map.insert (show body) caps acc)
        Just old
          | old == caps -> Right acc
          | otherwise -> refuse "thunk capture shape mismatch across sites"
    classCap benv ident = case lookup ident benv of
      Just (True, Just k) -> case Map.lookup k slots of
        Just s -> Right (ident, Just s)
        Nothing -> refuse "internal: thunk capture slot missing"
      Just (True, Nothing) -> refuse ("internal: thunk capture without key: " ++ show ident)
      Just (False, _) -> Right (ident, Nothing)
      Nothing -> refuse ("unbound variable in thunk body: " ++ show ident)

-- | Print atom for the shared decimal printer.
buildPrintAtom :: Either String (Rv64Atom, [Rv64Fixup])
buildPrintAtom = do
  (code, rawFix) <- finishAsmR buildPrintRv64
  Right (Rv64Atom printSymName code [], [Rv64Fixup o k t ad | (o, k, t, ad) <- rawFix])

-- | Optionally run the 6-pass 'MstgOpt' pipeline over a module.
optimizeRv64Module :: Bool -> MstgModule -> Either String MstgModule
optimizeRv64Module False mm = Right mm
optimizeRv64Module True mm =
  case runMstgPipeline (defaultOptEnv llvmPhaseBProfile) defaultPipeline mm of
    Left errs -> refuse ("mstg-opt failed: " ++ show errs)
    Right mm2 -> Right mm2

-- | Compile, optionally running the 6-pass 'MstgOpt' pipeline first.
compileRv64ModuleWithOpt :: Rv64Arch -> Bool -> MstgModule -> Either String CompiledRv64
compileRv64ModuleWithOpt arch doOpt mm = do
  checkArch arch
  mm2 <- optimizeRv64Module doOpt mm
  compileRv64Module mm2

-- | Compile with an explicit entry symbol (as carried by @--entry@),
-- optionally running the 6-pass 'MstgOpt' pipeline first. Fails
-- closed when no top-level function carries the entry name.
compileRv64ModuleWithEntry :: Rv64Arch -> Bool -> String -> MstgModule -> Either String CompiledRv64
compileRv64ModuleWithEntry arch doOpt entry mm = do
  checkArch arch
  mm2 <- optimizeRv64Module doOpt mm
  compileRv64ModuleWith (Just entry) mm2

-- | Lift a JSTG document (under the Phase-B profile) and compile it.
compileRv64AstDoc :: AstDoc -> Either String CompiledRv64
compileRv64AstDoc doc = do
  mm <- case fromJstgDoc llvmPhaseBProfile doc of
    Left err -> refuse ("jstg bridge failed: " ++ err)
    Right m -> Right m
  compileRv64Module mm

-- | Heap constructor allocation on the @S11@ bump arena. Stages payload
-- arguments before touching @S11@ so thunk allocations inside arguments
-- never overwrite the partially initialized constructor cell.
emitAllocCon :: Env -> Ctx -> MstgIdent -> [MstgArg] -> AsmR -> Either String AsmR
emitAllocCon env ctx con args b = do
  ConInfo iid tag kind <- maybe (refuse ("unknown constructor: " ++ miName con)) Right (Map.lookup (miName con) (ctxConInfo ctx))
  b1 <- stageArgs "constructor arity exceeds 8 fields" 8 env ctx args b
  let hdr = packClosureHeader iid tag kind
      b2 = emitWs (li64 T0 hdr) b1
      b3 = emitW (encSd T0 S11 0) b2
      -- See Note [B3 Rv64 strict total folds]: the visibly-total
      -- 'take' spelling (identical indices on every input).
      b4 =
        foldStrictB3
          (\acc i -> emitW (encSd T1 S11 (8 * (i + 1))) (emitW (encLd T1 FP (scratchOff i)) acc))
          b3
          (take (length args) [(0 :: Int) ..])
      n = 1 + length args
      b5 = emitW (encAddi A0 S11 0) b4
  Right (emitW (encAddi S11 S11 (8 * n)) b5)

-- ------------------------------------------------------------ link & resolve

-- | Walk the reachable DAG from the entry symbol.
--
-- Returns the entry atom first and all remaining reachable atoms sorted
-- by 'ratomName': deterministic and independent of store insertion
-- order. Unreachable atoms (decoys) are dropped here, so they can
-- never reach any emitted image. Fails on unknown entry symbols,
-- unresolvable fixup targets, and duplicate atom names. Every GOT
-- fixup target is a link edge (thunk stubs and generic-apply base
-- symbols alike), so their atoms are kept reachable.
rv64LinkReachable :: CompiledRv64 -> Either String [Rv64Atom]
rv64LinkReachable cx = do
  let store = Map.fromList [(ratomName a, a) | a <- rvAtoms cx]
      atomNames = map ratomName (rvAtoms cx)
      index = Map.fromListWith (++) [(n, [n]) | n <- atomNames]
  entryId <- case Map.lookup (rvEntry cx) index of
    Just [i] -> Right i
    Just _ -> refuse ("duplicate entry symbol: " ++ rvEntry cx)
    Nothing -> refuse ("entry symbol not exported: " ++ rvEntry cx)
  let fixupsOf i = case Map.lookup i (rvFixups cx) of
        Just fxs -> fxs
        Nothing -> case Map.lookup i store of
          Just a -> ratomFixups a
          Nothing -> []
      -- See Note [B3 Codegen Atoms Perf]: visited-set worklist; the
      -- accumulated order is exactly the old visited-list order.
      go :: Set.Set String -> [String] -> [String] -> Either String [String]
      go _ acc [] = Right acc
      go seen acc (i : rest)
        | i `Set.member` seen = go seen acc rest
        | otherwise = case Map.lookup i store of
            Nothing -> refuse ("atom id not in store: " ++ i)
            Just _ -> do
              tgts <- mapE (resolveTarget index) (fixupsOf i)
              go (Set.insert i seen) (i : acc) (catMay tgts ++ rest)
      resolveTarget ix xf
        | rxfTarget xf == ghcEntryGotRv64 = Right Nothing
        | otherwise = case Map.lookup (rxfTarget xf) ix of
            Nothing -> refuse ("unresolved fixup target: " ++ rxfTarget xf)
            Just [j] -> Right (Just j)
            Just _ -> refuse ("duplicate export: " ++ rxfTarget xf)
      resolveGotAtom ix sym = case Map.lookup sym ix of
        Just [j] -> Right j
        Just _ -> refuse ("duplicate GOT symbol export: " ++ sym)
        Nothing -> refuse ("GOT symbol not exported: " ++ sym)
  -- Every GOT slot name is a link root too: 'funConTargets' (e.g. an
  -- @add3@ worker applied only through a 'KindFun' closure header) are
  -- referenced solely via '__ghc_entry_got' slots.
  gotIds <- mapE (resolveGotAtom index) (rvGotSyms cx)
  seen <- go Set.empty [] (entryId : gotIds)
  atoms <- mapE (\i -> maybe (refuse ("atom id not in store: " ++ i)) Right (Map.lookup i store)) seen
  mapE_
    ( \a -> case Map.lookup (ratomName a) index of
        Just (_ : _ : _) -> refuse ("duplicate export: " ++ ratomName a)
        _ -> Right ()
    )
    atoms
  entryAtom <- maybe (refuse ("atom id not in store: " ++ entryId)) Right (Map.lookup entryId store)
  let rest = sortAtoms (filter ((/= entryId) . ratomName) atoms)
  Right (entryAtom : rest)
  where
    catMay = foldr (\x acc -> case x of Just v -> v : acc; Nothing -> acc) []
    sortAtoms = foldr insA []
      where
        insA x [] = [x]
        insA x (y : ys)
          | ratomName x <= ratomName y = x : y : ys
          | otherwise = y : insA x ys
