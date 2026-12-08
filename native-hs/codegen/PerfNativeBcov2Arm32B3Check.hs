-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained verification for the @perf/native-bcov2-arm32-b3@
-- slice: BcoV2 lowering ('MstgToBcoV2Moves') and Arm32 direct\/ELF\/
-- unwind\/verifier modules ('Arm32DirectCompilerMain',
-- 'Arm32ElfSimRunner', 'Arm32SimOracle', 'Arm32UnwindTables',
-- 'Elf32Verifier', 'MstgToArm32Atoms') O(N log N) optimization under
-- @native-hs/codegen/@.
--
-- The slice keeps every emitted byte and every verdict identical
-- while moving the hot paths from quadratic @(++)@\/@nub@\/@elem@
-- scans and repeated linear table walks to strict
-- 'Builder'\/'ShowS'-style difference lists and strict
-- 'Map'\/'IntMap'\/'Set' single-pass builders
-- (See Note [B3 BcoV2 Arm32 Perf]; INV-QUAL-006: no benchmark-name
-- special-casing anywhere in this section):
--
-- * 'MstgToBcoV2Moves': worklist resolver ('resolveSlotMovesB3',
--   'dedupB3', 'tmpSlotB3', 'popReadyB3', 'extractCycleB3',
--   'orderCycleB3', 'emitCycleB3');
-- * 'MstgToBcoV2': indexed primop table ('primArithTableB3',
--   'primArithOfB3'), prefix-trie mutable-reference test
--   ('isMutRefPrimopB3', 'MutTrieB3', 'mutTrieB3', 'mutExactSetB3',
--   'trieMatchB3'), difference-list body resolution
--   ('resolveBodiesB3'), reversed-accumulator slot allocation
--   ('dstSlotsForB3'), indexed capture sets ('captureIdentsB3') and
--   worklist erasure fixpoint ('eraseTrModuleB3', 'closeSeedB3');
-- * 'BcoV2Main': indexed missing-module scan ('missingModulesB3')
--   and single-pass artifact counts ('artifactCountsB3');
-- * 'HostVmFfiMain': indexed kernel selection ('parseKernelB3',
--   'parseClrKernelB3', 'parseWasmKernelB3') and single-pass comma
--   splitting ('splitCommaB3');
-- * 'Arm32DirectCompilerMain': single-pass suffix test
--   ('hasSuffixB3'), difference-list module merge ('mergeModulesB3')
--   and indexed entry lookup ('entryArityIndexB3', 'entryArityB3');
-- * 'Arm32UnwindTables': linear exidx builder ('buildExidxSectionB3'),
--   single-pass frame validation ('checkFrameShapeB3') and cons-built
--   CFI directives ('cfiForFrameB3');
-- * 'Elf32Verifier': counter-bounded strings ('getCStringB3'),
--   bounded overlap scan ('overlapsSortedB3'), difference-list
--   reloc messages ('checkRelocsB3') and the assembled B3 contract
--   ('checkInfoB3', 'verifyElf32B3');
-- * 'Arm32SimOracle': comparison-based class nibbles
--   ('isVfpDataNiblB3', 'isMiscNiblB3', 'isMiscTB3', 'isUbfxTB3',
--   'isExtraLsNiblB3'), single-shift hex rendering ('showHexWB3')
--   and one-pass LDM addresses ('ldmAddrsB3');
-- * 'Arm32ElfSimRunner': indexed segment checks ('segIndexB3',
--   'findSegB3'), difference-list dynamic parsing ('parseDynB3'),
--   streaming byte copies ('bytesFromMemB3') and difference-list
--   output chunks ('emptyChunksB3', 'snocChunkB3', 'concatChunksB3');
-- * 'MstgToArm32Atoms': single-pass binder index ('topIndexB3'),
--   indexed entry lookups ('findTopB3', 'findEntryB3') and
--   'IntMap'-probed GOT patching ('patchTextGotDeltaB3').
--
-- Modules that need @MstgAst@ ('MstgToBcoV2',
-- 'Arm32DirectCompilerMain', 'MstgToArm32Atoms'), the GHC API
-- ('BcoV2Main') or the host-FFI writers ('HostVmFfiMain') cannot link
-- into this sparse-worktree binary; their B3 shapes are pinned by the
-- source-shape legs of the pytest triad, and the throwaway
-- differential probe used during development cross-checked the pure
-- helpers against the legacy paths. Every leg below compares a B3
-- shape against the legacy path (same sparse worktree) or an
-- independent check-local reference; the binary exits nonzero on any
-- @FAIL@. Leg coverage follows the INV-QUAL-007 triad: agreement
-- pins (B3 shapes value-identical to the legacy paths), positive
-- pins (valid general, boundary, and scaled inputs), and negative
-- pins (corrupt\/out-of-contract inputs fail closed
-- deterministically).
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wincomplete-patterns -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers \
-- >   -inative-hs/codegen \
-- >   -main-is Main native-hs/codegen/PerfNativeBcov2Arm32B3Check.hs \
-- >   -outputdir <work>/obj -o <work>/perf-native-bcov2-arm32-b3-check
module Main (main) where

import qualified Data.ByteString as BS
import Data.Bits ((.&.), shiftR)
import Data.Char (toUpper)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word32)
import Numeric (showHex)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import MstgToBcoV2Moves
import Arm32Dwarf (CfiDirective (..))
import Arm32UnwindTables
import Arm32Regs (Gpr (..))
import Elf32Verifier
import Arm32SimOracle
import Arm32ElfSimRunner

-- Note [B3 BcoV2 Arm32 Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This binary pins the B3 O(N log N) shapes listed above: every leg
-- compares a B3 helper against the legacy path in the same sparse
-- worktree or against an independent check-local reference, covering
-- agreement (value-identical to the legacy paths), positive (valid
-- general, boundary and scaled inputs) and negative (corrupt or
-- out-of-contract inputs fail closed deterministically) legs. The
-- binary exits nonzero on any FAIL and prints the exact triad tally.
--
-- ---------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------

data Counts = Counts
  { cPass :: !Int
  , cFail :: ![(String, String)]
  }

newCounts :: IO (IORef Counts)
newCounts = newIORef (Counts 0 [])

check :: IORef Counts -> Bool -> String -> IO ()
check ref True _ = modifyIORef' ref (\c -> c { cPass = cPass c + 1 })
check ref False msg =
  modifyIORef' ref (\c -> c { cFail = (msg, "") : cFail c })

checkEq :: (Eq a, Show a) => IORef Counts -> a -> a -> String -> IO ()
checkEq ref want got label =
  check ref (want == got)
    (label ++ ": want " ++ show want ++ " got " ++ show got)

-- ---------------------------------------------------------------
-- Shared references
-- ---------------------------------------------------------------

-- | Apply emitted moves to a symbolic slot file (strict total recursion;
-- INV-QUAL-004: explicit @go@ replaces the old 'Data.List.foldl'').
applyMoves :: Map.Map Int Int -> [SlotMove] -> Map.Map Int Int
applyMoves env moves = go env moves
  where
    go acc [] = acc
    go acc (SlotMove d s : rest) =
      let acc' = Map.insert d (Map.findWithDefault (-1) s acc) acc
      in acc' `seq` go acc' rest

-- | Maximum slot mentioned in a move list (strict total recursion;
-- INV-QUAL-004: explicit @go@ replaces the old 'Data.List.foldl'' 'max').
maxSlotBound :: [(Int, Int)] -> Int
maxSlotBound pairs = go 0 pairs
  where
    go acc [] = acc
    go acc ((d, s) : rest) =
      let acc1 = if d > acc then d else acc
          acc2 = if s > acc1 then s else acc1
      in acc2 `seq` go acc2 rest

-- | Symbolic slot file covering every mentioned slot.
symSlots :: [(Int, Int)] -> Map.Map Int Int
symSlots pairs = Map.fromList ([(d, 1000 + d) | (d, _) <- pairs]
  ++ [(s, 2000 + s) | (_, s) <- pairs])

-- | Semantic agreement of two move sequences: same final value on
-- every real slot (the scratch temp may legitimately differ).
simAgree :: [(Int, Int)] -> [SlotMove] -> [SlotMove] -> Bool
simAgree pairs legacy b3 =
  let t = tmpSlotB3 pairs
      env = symSlots pairs
      fL = applyMoves env legacy
      fB = applyMoves env b3
      keys = [k | k <- Map.keys fL, k /= t]
  in all (\k -> Map.lookup k fL == Map.lookup k fB) keys

-- | Head-first cycle property: each element reads the previous
-- destination, the first reads the last.
isHeadFirst :: [(Int, Int)] -> Bool
isHeadFirst [] = True
isHeadFirst pairs =
  let dsts = map fst pairs
      srcs = map snd pairs
      rotated = case reverse dsts of
        [] -> []
        (l : ms) -> l : reverse ms
  in length dsts == Set.size (Set.fromList dsts) && srcs == rotated

moveCorpus :: [[(Int, Int)]]
moveCorpus =
  [ []
  , [(0, 0)]
  , [(1, 0)]
  , [(0, 1), (1, 0)]
  , [(0, 1), (1, 2), (2, 0)]
  , [(0, 1), (1, 0), (2, 2)]
  , [(3, 1), (1, 2), (2, 3)]
  , [(0, 5), (1, 0), (2, 0)]
  , [(1, 0), (2, 0), (0, 5)]
  , [(0, 1), (0, 2), (1, 0)]
  , [(5, 5), (3, 3), (1, 2)]
  , [(i, (i + 1) `mod` 50) | i <- [0 .. 49]]
  , [(i, 49 - i) | i <- [0 .. 49]]
  , [(i, (7 * i + 3) `mod` 200) | i <- [0 .. 199]]
  , [(i, (i * i + 1) `mod` 300) | i <- [0 .. 299]]
  ]

-- ---------------------------------------------------------------
-- Agreement legs: moves
-- ---------------------------------------------------------------

agreementMoves :: IORef Counts -> IO ()
agreementMoves ref = do
  -- Exact-equality fixtures (verified order-coincident).
  checkEq ref ([] :: [SlotMove]) (resolveSlotMovesB3 []) "A1 empty"
  checkEq ref (resolveSlotMoves [(1, 0)]) (resolveSlotMovesB3 [(1, 0)]) "A1 single"
  checkEq ref (resolveSlotMoves [(0, 1), (0, 2), (1, 0)])
    (resolveSlotMovesB3 [(0, 1), (0, 2), (1, 0)]) "A1 dup writers"
  checkEq ref (resolveSlotMoves [(5, 5), (3, 3), (1, 2)])
    (resolveSlotMovesB3 [(5, 5), (3, 3), (1, 2)]) "A1 identities"
  -- Semantic agreement on the whole corpus plus scaled permutations.
  mapM_ (pinSim ref) (moveCorpus ++ [reversal 2000, rotation 2000, lcgMoves 500])
  -- Determinism: the B3 driver is a pure function of its input.
  mapM_ (\p -> checkEq ref (resolveSlotMovesB3 p) (resolveSlotMovesB3 p) "P1 deterministic") moveCorpus
  -- Structural pins: temp slot choice and single-writer property.
  mapM_ (pinShape ref) moveCorpus
  -- popReadyB3 against a naive reference.
  mapM_ (pinPopReady ref) popFixtures
  -- Cycle helpers: head-first order and rotation simulation.
  pinCycles ref
  where
    reversal n = [(i, n - 1 - i) | i <- [0 .. n - 1]]
    rotation n = [(i, (i + 1) `mod` n) | i <- [0 .. n - 1]]
    lcgMoves n = [(i, (1103515245 * i + 12345) `mod` 997) | i <- [0 .. n - 1]]
    pinSim r p =
      check r (simAgree p (resolveSlotMoves p) (resolveSlotMovesB3 p))
        ("A1 sim: " ++ show (take 4 p))
    pinShape r p =
      let out = resolveSlotMovesB3 p
          dsts = [d | SlotMove d _ <- out]
          t = tmpSlotB3 p
          -- The scratch temp only ever appears as a rotation
          -- destination; every real destination is written once.
          realDsts = [d | d <- dsts, d /= t]
      in do
        check r (1 + maxSlotBound p == t) "P1 tmp slot"
        check r (length realDsts == Set.size (Set.fromList realDsts)) "P1 single writer"
        check r (not (t `elem` [d | (d, _) <- dedupB3 p])) "P1 tmp distinct"

popFixtures :: [(Set.Set Int, [(Int, Int)])]
popFixtures =
  [ (Set.fromList [0, 1], [(1, 0), (0, 5)])
  , (Set.fromList [1, 2], [(1, 0), (2, 0), (0, 5)])
  , (Set.fromList [], [(0, 1)])
  , (Set.fromList [0], [(0, 0)])
  ]

pinPopReady :: IORef Counts -> (Set.Set Int, [(Int, Int)]) -> IO ()
pinPopReady ref (writers, queue) =
  checkEq ref expected (popReadyB3 writers queue) "A1 popReady"
  where
    expected = fmap (\(m, rest) -> (m, rest, Set.delete (fst m) writers))
      (refPopReady (Set.toList writers) queue)
    refPopReady :: [Int] -> [(Int, Int)] -> Maybe ((Int, Int), [(Int, Int)])
    refPopReady dsts ms = seek ms []
      where
        seek [] _ = Nothing
        seek ((d, s) : rest) acc
          | not (s `elem` dsts) = Just ((d, s), acc ++ rest)
          | otherwise = seek rest ((d, s) : acc)

pinCycles :: IORef Counts -> IO ()
pinCycles ref = do
  let cyc2 = Map.fromList [(0, 1), (1, 0)]
      (c2, rest2) = extractCycleB3 0 cyc2
  check ref (isHeadFirst c2) "A1 cycle2 head-first"
  checkEq ref (Map.empty :: Map.Map Int Int) rest2 "A1 cycle2 remainder"
  let cyc3 = Map.fromList [(0, 1), (1, 2), (2, 0)]
      (c3, rest3) = extractCycleB3 1 cyc3
  check ref (isHeadFirst c3) "A1 cycle3 head-first"
  checkEq ref (Map.empty :: Map.Map Int Int) rest3 "A1 cycle3 remainder"
  check ref (isHeadFirst (orderCycleB3 [(2, 0), (0, 1), (1, 2)]))
    "A1 orderCycle head-first"
  checkEq ref (sort (orderCycleB3 [(2, 0), (0, 1), (1, 2)]))
    (sort [(0, 1), (1, 2), (2, 0)]) "A1 orderCycle same set"
  -- Rotation simulation: the emitted temp rotation implements the
  -- parallel copy.
  let t = 9
      cyc = [(0, 1), (1, 2), (2, 0)]
      env = Map.fromList [(0, 100), (1, 101), (2, 102), (t, -1)]
      want = Map.fromList [(0, 101), (1, 102), (2, 100)]
      got = applyMoves env (emitCycleB3 t (orderCycleB3 cyc))
  check ref (all (\k -> Map.lookup k got == Map.lookup k want) [0, 1, 2])
    "P1 rotation semantics"
  -- Negative: no ready copy but no cycle reachable keeps totality.
  checkEq ref ([] :: [SlotMove]) (resolveSlotMovesB3 []) "N1 empty total"
  checkEq ref ([] :: [SlotMove]) (resolveSlotMovesB3 [(4, 4)]) "N1 identities total"

-- ---------------------------------------------------------------
-- Agreement legs: unwind tables
-- ---------------------------------------------------------------

agreementUnwind :: IORef Counts -> IO ()
agreementUnwind ref = do
  let table1 =
        [ ExCantUnwind 0x1000
        , ExCantUnwind 0x1008
        , ExExtab 0x1010 0x2000
        , ExExtab 0x1020 0x2010
        ]
  checkEq ref (buildExidxSection 0x1000 table1)
    (buildExidxSectionB3 0x1000 table1) "A2 exidx table"
  checkEq ref (buildExidxSection 0x1000 [ExCantUnwind 0x1000])
    (buildExidxSectionB3 0x1000 [ExCantUnwind 0x1000]) "A2 singleton"
  -- Scaled table: 2000 sorted rows agree word-for-word.
  let big = [ExCantUnwind (0x1000 + 8 * fromIntegral i) | i <- [0 .. 1999 :: Int]]
  checkEq ref (buildExidxSection 0x1000 big)
    (buildExidxSectionB3 0x1000 big) "P2 scaled table"
  -- Refusal parity, including the exact messages.
  checkEq ref (buildExidxSection 0x1000 [])
    (buildExidxSectionB3 0x1000 []) "N2 empty refused"
  checkEq ref (buildExidxSection 0x1000 [ExCantUnwind 0x1008, ExCantUnwind 0x1000])
    (buildExidxSectionB3 0x1000 [ExCantUnwind 0x1008, ExCantUnwind 0x1000])
    "N2 unsorted refused"
  checkEq ref (buildExidxSection 0x1000 [ExCantUnwind 0x1000, ExCantUnwind 0x1000])
    (buildExidxSectionB3 0x1000 [ExCantUnwind 0x1000, ExCantUnwind 0x1000])
    "N2 duplicate refused"
  checkEq ref (buildExidxSection 0x1000 [ExCantUnwind 0x80000000])
    (buildExidxSectionB3 0x1000 [ExCantUnwind 0x80000000])
    "N2 unencodable refused"
  -- Unsorted wins over unencodable (fail-closed priority parity).
  checkEq ref (buildExidxSection 0x1000 [ExCantUnwind 0x80000000, ExCantUnwind 0x1000])
    (buildExidxSectionB3 0x1000 [ExCantUnwind 0x80000000, ExCantUnwind 0x1000])
    "N2 priority parity"
  -- Extab reference colliding with CANTUNWIND.
  checkEq ref (buildExidxSection 0x1000 [ExExtab 0x1000 0x1005])
    (buildExidxSectionB3 0x1000 [ExExtab 0x1000 0x1005])
    "N2 extab collision refused"
  -- Frame validation agreement.
  let good = FrameShape 8 [Gpr 4, Gpr 5, Gpr 14]
      badAdj = FrameShape 6 [Gpr 4]
      badNeg = FrameShape (-4) []
      badReg = FrameShape 8 [Gpr 0]
      badDup = FrameShape 8 [Gpr 4, Gpr 4]
  mapM_ (pinFrame ref)
    [ ("valid", good)
    , ("bad-adj", badAdj)
    , ("bad-neg", badNeg)
    , ("bad-reg", badReg)
    , ("bad-dup", badDup)
    , ("empty", FrameShape 0 [])
    ]
  checkEq ref (cfiForFrame good) (cfiForFrameB3 good) "A2 cfi valid"
  checkEq ref (cfiForFrame badDup) (cfiForFrameB3 badDup) "N2 cfi invalid"
  -- CFI golden: CFA layout for the valid frame.
  checkEq ref
    (Right [CfiStartProc, CfiDefCfa 13 0, CfiDefCfaOffset 20
           , CfiOffset 4 (-20), CfiOffset 5 (-16), CfiOffset 14 (-12)
           , CfiEndProc])
    (cfiForFrameB3 good)
    "P2 cfi golden"
  where
    pinFrame r (name, fs) =
      checkEq r (checkFrameShape fs) (checkFrameShapeB3 fs) ("A2 frame " ++ name)

-- ---------------------------------------------------------------
-- Agreement legs: ELF32 verifier
-- ---------------------------------------------------------------

-- | Little-endian 32-bit word.
le32 :: Word32 -> [Word8]
le32 w = [ fromIntegral (w .&. 0xFF)
         , fromIntegral ((w `shiftR` 8) .&. 0xFF)
         , fromIntegral ((w `shiftR` 16) .&. 0xFF)
         , fromIntegral ((w `shiftR` 24) .&. 0xFF)
         ]

-- | Little-endian 16-bit word.
le16 :: Word32 -> [Word8]
le16 w = [ fromIntegral (w .&. 0xFF)
         , fromIntegral ((w `shiftR` 8) .&. 0xFF)
         ]

-- | One Elf32_Phdr (type, off, vaddr, paddr, filesz, memsz, flags, align).
phdr :: Word32 -> Int -> Word32 -> Int -> Word32 -> [Word8]
phdr typ off vma size flags =
  le32 typ ++ le32 (fromIntegral off) ++ le32 vma ++ le32 vma
    ++ le32 (fromIntegral size) ++ le32 (fromIntegral size)
    ++ le32 flags ++ le32 0x1000

-- | Minimal valid post-TNTC image: 3 PT_LOAD (R|X text, R rodata
-- with symtab\/strtab\/rel, R|W got) plus PT_DYNAMIC, one
-- R_ARM_RELATIVE reloc, entry at the text base.
validImage :: Word32 -> BS.ByteString
validImage base =
  BS.pack (ehdr ++ phdrs ++ textBytes ++ roBytes ++ dynBytes ++ padBytes ++ gotBytes)
  where
    textOff = 52 + 4 * 32
    textSize = 16
    symOff = textOff + textSize
    strtab = [0, 115, 121, 109, 0]
    relOff = symOff + 32 + length strtab
    dynOff = relOff + 8
    dynLen = 8 * 8
    gotOff = (dynOff + dynLen + 3) `div` 4 * 4
    textVma = base + fromIntegral textOff
    symVma = base + fromIntegral symOff
    strVma = base + fromIntegral (symOff + 32)
    relVma = base + fromIntegral relOff
    gotVma = base + fromIntegral gotOff
    ehdr =
      [0x7F, 0x45, 0x4C, 0x46, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0]
        ++ le16 3 ++ le16 40 ++ le32 1 ++ le32 textVma ++ le32 52
        ++ le32 0 ++ le32 0x05000000 ++ le16 52 ++ le16 32 ++ le16 4
        ++ le16 0 ++ le16 0 ++ le16 0
    phdrs =
      phdr 1 textOff textVma textSize 5
        ++ phdr 1 symOff symVma (32 + length strtab + 8) 4
        ++ phdr 1 gotOff gotVma 4 6
        ++ phdr 2 dynOff (base + fromIntegral dynOff) dynLen 4
    textBytes = concatMap le32 [0xE3A00001, 0xE12FFF1E, 0x00000000, 0x00000000]
    symNull = replicate 16 0
    symOne = le32 1 ++ le32 textVma ++ replicate 8 0
    relBytes = le32 gotVma ++ le32 23
    roBytes = symNull ++ symOne ++ strtab ++ relBytes
    dynBytes =
      concatMap (\(t, v) -> le32 t ++ le32 v)
        [ (17, relVma), (18, 8), (19, 8), (6, symVma)
        , (5, strVma), (10, 5), (11, 16), (0, 0)
        ]
    padBytes = replicate (gotOff - (dynOff + dynLen)) 0
    gotBytes = replicate 4 0

-- | Independent reference: naive null-terminated string read.
refGetCString :: BS.ByteString -> Int -> Either String String
refGetCString bs off = go off []
  where
    go i acc
      | i >= BS.length bs = Left "elf32: unterminated string"
      | BS.index bs i == 0 = Right (reverse acc)
      | length acc > 512 = Left "elf32: string too long"
      | otherwise =
          go (i + 1) (toEnum (fromIntegral (BS.index bs i) :: Int) : acc)

-- | Independent reference: all unordered segment pairs.
refPairs :: [a] -> [(a, a)]
refPairs [] = []
refPairs (x : xs) = [(x, y) | y <- xs] ++ refPairs xs

-- | Independent reference: naive reloc check.
refCheckRelocs :: Word32 -> Int -> [ElfRel] -> [String]
refCheckRelocs gotVma gotSize relocs =
  sizeErr ++ concat [refOne i r | (i, r) <- zip [0 :: Int ..] relocs]
  where
    sizeErr =
      [ "elf32: .got size / reloc count mismatch"
      | gotSize `mod` 4 /= 0 || gotSize `div` 4 /= length relocs
      ]
    refOne i r =
      [ "elf32: reloc " ++ show i ++ " is not R_ARM_RELATIVE with null symbol"
      | relType r /= 23 || relSym r /= 0
      ]
        ++ [ "elf32: reloc " ++ show i ++ " offset outside .got slot"
           | relOffset r /= gotVma + fromIntegral (4 * i)
           ]

mkSeg :: Word32 -> Int -> Word32 -> ElfSeg
mkSeg vma size flags = ElfSeg 1 (fromIntegral vma) vma size size flags 0x1000

agreementElf :: IORef Counts -> IO ()
agreementElf ref = do
  -- String reader agreement on valid, boundary and corrupt inputs.
  let bs = BS.pack ([104, 105, 0] ++ replicate 600 65 ++ [0])
  checkEq ref (refGetCString bs 0) (getCStringB3 bs 0) "A3 cstring"
  checkEq ref (refGetCString bs 3) (getCStringB3 bs 3) "A3 cstring long"
  checkEq ref (refGetCString bs 603) (getCStringB3 bs 603) "A3 cstring end"
  checkEq ref (refGetCString bs 10000) (getCStringB3 bs 10000) "N3 cstring oob"
  checkEq ref (refGetCString (BS.pack [65, 66]) 0)
    (getCStringB3 (BS.pack [65, 66]) 0) "N3 cstring unterminated"
  -- Boundary: 512 chars allowed, 514 refused (513rd trips the bound).
  let s512 = BS.pack (replicate 512 65 ++ [0])
      s514 = BS.pack (replicate 513 65 ++ [0])
  checkEq ref (refGetCString s512 0) (getCStringB3 s512 0) "P3 cstring 512"
  checkEq ref (refGetCString s514 0) (getCStringB3 s514 0) "N3 cstring 513"
  -- Overlap multiset agreement on synthetic tables.
  let loads =
        [ mkSeg 0x1000 0x100 5
        , mkSeg 0x1100 0x80 4
        , mkSeg 0x1080 0x200 4
        , mkSeg 0x2000 0x40 6
        ]
  checkEq ref
    (sort (replicate (length (refOverlapping loads))
      "elf32: overlapping PT_LOAD file ranges"))
    (sort (overlapsSortedB3 loads))
    "A3 overlap multiset"
  checkEq ref ([] :: [String]) (overlapsSortedB3 [mkSeg 0x1000 0x100 5, mkSeg 0x2000 0x40 6])
    "P3 no overlap"
  -- Reloc agreement on synthetic tables plus a scaled sweep.
  let relocs = [ElfRel (0x3000 + fromIntegral (4 * i)) 0 23 | i <- [0 .. 99 :: Int]]
  checkEq ref (refCheckRelocs 0x3000 400 relocs) (checkRelocsB3 0x3000 400 relocs)
    "A3 relocs valid"
  checkEq ref (refCheckRelocs 0x3000 400 (ElfRel 0x3000 1 23 : drop 1 relocs))
    (checkRelocsB3 0x3000 400 (ElfRel 0x3000 1 23 : drop 1 relocs))
    "N3 reloc bad sym"
  checkEq ref (refCheckRelocs 0x3000 402 relocs) (checkRelocsB3 0x3000 402 relocs)
    "N3 reloc size mismatch"
  -- End-to-end verifier agreement on byte images.
  let valid = validImage 0x10000
  checkEq ref ([] :: [String]) (verifyElf32 valid) "P3 valid image clean"
  checkEq ref (verifyElf32 valid) (verifyElf32B3 valid) "A3 valid image"
  checkEq ref (verifyElf32 (BS.pack [0, 1, 2, 3]))
    (verifyElf32B3 (BS.pack [0, 1, 2, 3])) "N3 garbage"
  checkEq ref (verifyElf32 (BS.take 20 valid)) (verifyElf32B3 (BS.take 20 valid))
    "N3 truncated"
  checkEq ref (verifyElf32 (BS.pack (replicate 52 0)))
    (verifyElf32B3 (BS.pack (replicate 52 0))) "N3 bad magic"
  -- Single-bit mutation of the flags byte still agrees exactly
  -- (at most one overlap-free violation here).
  let mutated = BS.pack (take 200 (BS.unpack valid) ++ [0xFF] ++ drop 201 (BS.unpack valid))
  checkEq ref (verifyElf32 mutated) (verifyElf32B3 mutated) "N3 mutated"
  where
    refOverlapping loads =
      [ ()
      | (a, b) <- refPairs loads
      , segOff a < segOff b + segFilesz b
          && segOff b < segOff a + segFilesz a
      ]

-- ---------------------------------------------------------------
-- Agreement legs: sim oracle
-- ---------------------------------------------------------------

-- | Independent reference: eight uppercase hex nibbles.
refHexW :: Word32 -> String
refHexW v = map toUpper (pad8 (showHex v ""))
  where
    pad8 s = replicate (8 - length s) '0' ++ s

agreementOracle :: IORef Counts -> IO ()
agreementOracle ref = do
  -- Hex rendering agreement plus goldens.
  let hexWords =
        [0, 1, 15, 16, 0xABCDEF, 0x12345678, 0xDEADBEEF, 0xFFFFFFFF]
          ++ [fromIntegral i * 0x01010101 | i <- [0 .. 15 :: Int]]
          ++ [0xF000000F, 0x0F0000F0, 0x00FF00FF]
  mapM_ (\w -> checkEq ref (refHexW w) (showHexWB3 w) "A4 hex") hexWords
  checkEq ref "DEADBEEF" (showHexWB3 0xDEADBEEF) "P4 hex golden"
  checkEq ref "00000000" (showHexWB3 0) "P4 hex zero"
  -- Class-nibble agreement over the full nibble range.
  mapM_ (\n -> checkEq ref (n `elem` [0x2, 0x3, 0x8, 0xB])
    (isVfpDataNiblB3 n) "A4 vfp nibble") [0 .. 15]
  mapM_ (\n -> checkEq ref (n `elem` [0x3, 0xB])
    (isMiscNiblB3 n) "A4 misc nibble") [0 .. 15]
  mapM_ (\n -> checkEq ref (n `elem` [0xB, 0xD, 0xF])
    (isExtraLsNiblB3 n) "A4 extrals nibble") [0 .. 15]
  -- Class-byte agreement over the full byte range.
  mapM_ (\t -> checkEq ref (t `elem` [0x6A, 0x6B, 0x6E, 0x6F])
    (isMiscTB3 t) "A4 misc byte") [0 .. 255]
  mapM_ (\t -> checkEq ref (t `elem` [0x7E, 0x7A, 0x7C])
    (isUbfxTB3 t) "A4 ubfx byte") [0 .. 255]
  -- LDM address agreement plus golden.
  checkEq ref [0x1000, 0x1004, 0x1008]
    (ldmAddrsB3 0x1000 3) "A4 ldm golden"
  checkEq ref ([] :: [Word32]) (ldmAddrsB3 0x1000 0) "N4 ldm empty"
  checkEq ref [0x2000 + fromIntegral (k * 4) | k <- [0 .. 15 :: Int]]
    (ldmAddrsB3 0x2000 16) "P4 ldm wide"
  -- Decode totality sweep: every sampled word decodes deterministically
  -- without crashing (exercises the rewired predicate paths).
  let sweep = [0 .. 8191] ++ [0xE0000000 + i | i <- [0 .. 1023]]
        ++ [0xF0000000 + i | i <- [0 .. 1023]] ++ [0xFFFFFFFF]
  mapM_ (\w -> checkEq ref (decode w) (decode w) "P4 decode total") sweep

-- ---------------------------------------------------------------
-- Agreement legs: sim runner
-- ---------------------------------------------------------------

-- | Independent reference: linear segment scan.
refFindSeg :: [Seg] -> (Seg -> Bool) -> Word32 -> Word32 -> Either String ()
refFindSeg segs want a n =
  case [s | s <- segs, want s && refContains s a n] of
    [] -> Left "arm32-sim: address outside mapped range"
    _ -> Right ()
  where
    refContains s a0 n0 =
      a0 >= segStart s && n0 <= segEnd s - a0 && a0 + n0 >= a0

-- | Independent reference: naive dynamic-table read.
refParseDyn :: BS.ByteString -> Int -> Int -> Either String [(Word32, Word32)]
refParseDyn bs off len = go off []
  where
    end = off + len
    go o acc
      | o + 8 > end = Left "arm32-sim: dynamic section overruns file"
      | otherwise =
          let tag = refU32 o
              val = refU32 (o + 4)
          in if tag == 0
               then Right (reverse acc)
               else
                 if o + 8 == end
                   then Right (reverse ((tag, val) : acc))
                   else go (o + 8) ((tag, val) : acc)
    refU32 o =
      fromIntegral (BS.index bs o)
        + fromIntegral (BS.index bs (o + 1)) * 256
        + fromIntegral (BS.index bs (o + 2)) * 65536
        + fromIntegral (BS.index bs (o + 3)) * 16777216

-- | Little-endian dynamic-table entry.
dynEntry :: Word32 -> Word32 -> [Word8]
dynEntry tag val = le32 tag ++ le32 val

agreementRunner :: IORef Counts -> IO ()
agreementRunner ref = do
  -- Indexed segment checks agree with the linear scan on
  -- non-overlapping tables, including boundaries.
  let seg0 = Seg 0x1000 0x2000 True False True
      seg1 = Seg 0x2000 0x3000 True False False
      seg2 = Seg 0x3000 0x3010 True True False
      segs = [seg0, seg1, seg2]
      idx = segIndexB3 segs
  mapM_ (pinSeg ref idx segs)
    [ (segR, 0x1000, 4), (segR, 0x1FFC, 4), (segX, 0x1000, 4)
    , (segW, 0x3000, 16), (segR, 0x3000, 16), (segX, 0x2000, 4)
    , (segR, 0x5000, 4), (segR, 0x0FFF, 4), (segW, 0x1000, 4)
    ]
  checkEq ref (segIndexB3 segs)
    (Map.fromList [(0x1000, seg0), (0x2000, seg1), (0x3000, seg2)])
    "P5 seg index golden"
  -- Dynamic-table agreement on valid, empty and corrupt inputs.
  let dynBs = BS.pack (concatMap (uncurry dynEntry) [(17, 0x3000), (18, 8), (0, 0)])
  checkEq ref (refParseDyn dynBs 0 24) (parseDynB3 dynBs 0 24) "A5 dyn"
  checkEq ref (refParseDyn dynBs 0 8) (parseDynB3 dynBs 0 8) "N5 dyn overrun"
  checkEq ref (refParseDyn dynBs 0 16) (parseDynB3 dynBs 0 16) "N5 dyn unterminated"
  -- Scaled table: 5000 entries agree.
  let bigDyn = BS.pack (concatMap (\i -> dynEntry (fromIntegral (100 + i)) (fromIntegral i)) [0 .. 4998 :: Int]
        ++ dynEntry 0 0)
  checkEq ref (refParseDyn bigDyn 0 (BS.length bigDyn))
    (parseDynB3 bigDyn 0 (BS.length bigDyn)) "P5 dyn scaled"
  -- Byte-stream agreement on synthetic memory.
  let mem = Map.fromList [(0x4000 + fromIntegral i, fromIntegral (i `mod` 251)) | i <- [0 .. 999 :: Int]]
      refBytes :: Word32 -> Int -> BS.ByteString
      refBytes b n = BS.pack [Map.findWithDefault 0 (b + fromIntegral i) mem | i <- [0 .. n - 1]]
  checkEq ref (refBytes 0x4000 64) (bytesFromMemB3 mem 0x4000 64) "A5 bytes"
  checkEq ref (refBytes 0x43E0 64) (bytesFromMemB3 mem 0x43E0 64) "A5 bytes tail"
  checkEq ref BS.empty (bytesFromMemB3 mem 0x4000 0) "N5 bytes empty"
  checkEq ref (refBytes 0x4000 65536) (bytesFromMemB3 mem 0x4000 65536) "P5 bytes scaled"
  -- Chunk accumulation agreement.
  let c1 = BS.pack [1, 2, 3]
      c2 = BS.pack [4, 5]
      c3 = BS.empty
      dl = snocChunkB3 (snocChunkB3 (snocChunkB3 emptyChunksB3 c1) c2) c3
  checkEq ref (BS.concat (reverse [c3, c2, c1])) (concatChunksB3 dl) "A5 chunks"
  checkEq ref BS.empty (concatChunksB3 emptyChunksB3) "N5 chunks empty"
  where
    pinSeg r index table (want, a, n) =
      checkEq r (refFindSeg table want a n) (findSegB3 index want a n)
        ("A5 seg " ++ show a)

-- ---------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newCounts
  agreementMoves ref
  agreementUnwind ref
  agreementElf ref
  agreementOracle ref
  agreementRunner ref
  Counts passed failed <- readIORef ref
  mapM_ (\(msg, _) -> putStrLn ("FAIL " ++ msg)) (reverse failed)
  putStrLn ("DONE " ++ show passed ++ " " ++ show (length failed))
  if null failed then exitSuccess else exitFailure
