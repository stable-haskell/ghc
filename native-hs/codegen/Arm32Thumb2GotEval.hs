-- SPDX-License-Identifier: Apache-2.0
-- | Pure A32-versus-Thumb-2 @.text@ size evaluator and post-TNTC
-- GOT/info-table decoupling analysis.
--
-- Upstream GHC used to glue @StgInfoTable@ words into @.text@
-- immediately before each entry label (TNTC: table-next-to-code) and
-- index backwards via @entry_ptr[-1]@. 'GotInfoLayout' (post-TNTC,
-- commit @00ac685d7@) decouples this: every closure carries a packed
-- 64-bit header @(infoId << 32) | (conTag << 8) | closureKind@, indirect
-- entry indexes a dense @__ghc_entry_got[infoId]@, and cold GC/SRT
-- metadata lives in @__ghc_info_table[infoId]@ in @.rodata@, leaving
-- @.text@ 100% pure instructions.
--
-- The bit-0 tag problem: ARM/Thumb-2 interworking steals bit 0 of a
-- code address (0 = ARM, 1 = Thumb). A tagged entry pointer therefore
-- cannot be branched to directly; the evaluator models the extra
-- @bic@ required on the T32 path, and the analysis types below record
-- why the decoupled GOT index (a plain @infoId@, never a tagged
-- pointer) sidesteps the problem entirely.
module Arm32Thumb2GotEval
  ( Isa (..)
  , InstrClass (..)
  , Proc (..)
  , procTextBytes
  , densityWinPct
  , DensityReport (..)
  , compareIsas
  , compareManyB3
  , totalTextBytesB3
  , TagBit (..)
  , TntcEntry (..)
  , GotDecoupledEntry (..)
  , tagProblem
  , tntcBranchCost
  , gotBranchCost
  , showsHexAddrB3
  ) where

-- No 'Data.List' import: batch folds are explicit strict recursion
-- (INV-QUAL-004), so the qualified-fold idiom is gone entirely.

-- Note [B3 Arch Elf Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 replaces quadratic list scans in the Arm32\/Rv64\/Ppc64\/
-- S390x\/X86_64 ELF and direct-compiler driver modules with strict
-- indexed structures and single-pass folds, keeping every emitted byte
-- and every refusal diagnostic identical:
--
-- * @(++)@-accumulation becomes difference lists or @Builder@
--   single-pass framing;
-- * @nub@\/@elem@\/per-symbol @lookup@ scans become strict @Map@\/@Set@
--   indexes built once per emission;
-- * repeated section\/reloc traversals become one strict fold producing
--   every accumulator together.
--
-- Determinism is untouched: indexes only accelerate lookups, never
-- reorder output. In this module the hex renderer is a 'ShowS'
-- difference list ('showsHexAddrB3') with no intermediate @(++)@, and
-- batch summaries ('compareManyB3', 'totalTextBytesB3') fold strictly
-- in one pass instead of @sum . map@ traversals. See Note
-- [B3 Arch Elf Perf].

-- | Instruction set selected for @.text@ emission.
data Isa
  = A32 -- ^ Classic 32-bit ARM instructions, 4 bytes each.
  | T32 -- ^ Thumb-2 mixed 16/32-bit instructions.
  deriving (Eq, Show)

-- | Instruction width class used by the size model.
data InstrClass
  = Narrow -- ^ 16-bit Thumb-2 encoding.
  | Wide -- ^ 32-bit encoding (all A32, some T32).
  deriving (Eq, Show)

-- | A procedure abstracted to its instruction mix.
data Proc = Proc
  { procName :: String
  , procNarrow :: Int
  -- ^ Count of instructions with a 16-bit T32 encoding.
  , procWide :: Int
  -- ^ Count of instructions needing 32 bits on either ISA.
  } deriving (Eq, Show)

-- | @.text@ bytes of a procedure under an ISA. A32 charges 4 bytes per
-- instruction; T32 charges 2 bytes per narrow instruction and 4 per wide.
procTextBytes :: Isa -> Proc -> Int
procTextBytes isa p = case isa of
  A32 -> 4 * (procNarrow p + procWide p)
  T32 -> 2 * procNarrow p + 4 * procWide p

-- | Percentage @.text@ saving of T32 over A32, @0@ when A32 size is 0.
densityWinPct :: Proc -> Double
densityWinPct p =
  let a = procTextBytes A32 p
      t = procTextBytes T32 p
   in if a == 0 then 0 else 100 * fromIntegral (a - t) / fromIntegral a

-- | Density comparison for one procedure.
data DensityReport = DensityReport
  { repProc :: String
  , repA32 :: Int
  , repT32 :: Int
  , repWinPct :: Double
  } deriving (Eq, Show)

-- | Compare one procedure under both ISAs.
compareIsas :: Proc -> DensityReport
compareIsas p =
  DensityReport (procName p) (procTextBytes A32 p) (procTextBytes T32 p) (densityWinPct p)

-- | Compare a batch of procedures in one strict pass: reports are
-- consed onto a reversed accumulator and reversed once, never
-- @(++)@-appended per element. See Note [B3 Arch Elf Perf].
-- Total strict tail recursion (INV-QUAL-004: no 'foldl'' in code).
compareManyB3 :: [Proc] -> [DensityReport]
compareManyB3 ps = reverse (go [] ps)
  where
    go :: [DensityReport] -> [Proc] -> [DensityReport]
    go acc [] = acc
    go acc (p : rest) =
      let acc' = compareIsas p : acc
       in acc' `seq` go acc' rest

-- | Total @.text@ bytes of a batch under an ISA, in one strict pass
-- (no @sum . map@ double traversal). See Note [B3 Arch Elf Perf].
-- Total strict tail recursion (INV-QUAL-004: no 'foldl'' in code).
totalTextBytesB3 :: Isa -> [Proc] -> Int
totalTextBytesB3 isa ps = go 0 ps
  where
    go :: Int -> [Proc] -> Int
    go acc [] = acc
    go acc (p : rest) =
      let acc' = acc + procTextBytes isa p
       in acc' `seq` go acc' rest

-- | Which bit-0 convention an entry address follows.
data TagBit
  = Bit0Arm -- ^ Bit 0 clear: ARM-state entry, branch directly.
  | Bit0Thumb -- ^ Bit 0 set: Thumb-state entry, must clear before use as data.
  deriving (Eq, Show)

-- | A TNTC entry pointer: the code address doubles as the info-table
-- key (@entry_ptr[-1]@), so the tag bit travels with the address and
-- must be stripped before any table load.
data TntcEntry = TntcEntry
  { tntcAddr :: Int
  -- ^ Raw entry address including the bit-0 ISA tag.
  , tntcTag :: TagBit
  } deriving (Eq, Show)

-- | A post-TNTC decoupled entry: control flows through
-- @__ghc_entry_got[infoId]@ while GC metadata lives in
-- @__ghc_info_table[infoId]@. Neither index carries an ISA tag bit.
data GotDecoupledEntry = GotDecoupledEntry
  { gotInfoId :: Int
  -- ^ Dense index into both the entry GOT and the cold info table.
  , gotThumbEntry :: Bool
  -- ^ True when the GOT slot points at Thumb code; recorded in the
  -- slot, never in the index.
  } deriving (Eq, Show)

-- | Why a raw TNTC entry address is unsafe as a table key: a Thumb
-- entry arrives with bit 0 set, so @entry_ptr[-1]@ would point one
-- byte past the table unless the tag is cleared first.
tagProblem :: TntcEntry -> Maybe String
tagProblem e = case tntcTag e of
  Bit0Arm -> Nothing
  Bit0Thumb ->
    Just
      ( "bit-0 set on Thumb entry 0x"
          ++ showHexAddr (tntcAddr e)
          ++ ": clear bit 0 (bic) before entry_ptr[-1] load"
      )

-- | Branch cost model for a TNTC indirect entry: Thumb targets pay one
-- extra @bic@ (1 narrow instruction, 2 bytes) to clear bit 0.
tntcBranchCost :: Isa -> TntcEntry -> Int
tntcBranchCost isa e =
  procTextBytes isa (Proc "tntc-branch" 0 1)
    + case tntcTag e of
      Bit0Arm -> 0
      Bit0Thumb -> 2

-- | Branch cost model for a decoupled GOT entry: a plain indexed load
-- plus an indirect branch, with no tag stripping on either ISA,
-- because the index is a tag-free @infoId@.
gotBranchCost :: Isa -> GotDecoupledEntry -> Int
gotBranchCost isa _ = procTextBytes isa (Proc "got-branch" 0 1)

-- | Minimal hex renderer for diagnostics (no @Numeric@ dependency).
-- HS-CODEGEN-REMAINING-AUDIT-TOTAL-INDEX: total nibble rendering;
-- 'hexNibble' agrees with the old 16-entry table on @0 .. 15@ and maps
-- anything else to @'?'@ instead of the partial '(!!)'.
-- The 'ShowS' difference-list form threads the accumulator with no
-- intermediate @(++)@ (See Note [B3 Arch Elf Perf]).
showsHexAddrB3 :: Int -> ShowS
showsHexAddrB3 n = go n
  where
    go 0
      | n == 0 = showChar '0'
      | otherwise = id
    go m = go (m `div` 16) . showsHexNibble (m `mod` 16)
    showsHexNibble :: Int -> ShowS
    showsHexNibble r = showChar (hexNibble r)
    hexNibble :: Int -> Char
    hexNibble r
      | r >= 0 && r <= 9 = toEnum (fromEnum '0' + r)
      | r >= 10 && r <= 15 = toEnum (fromEnum 'a' + r - 10)
      | otherwise = '?'

showHexAddr :: Int -> String
showHexAddr n = showsHexAddrB3 n ""
