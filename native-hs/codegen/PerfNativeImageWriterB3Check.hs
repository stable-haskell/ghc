{-# OPTIONS_GHC -Wall -Werror -Wincomplete-patterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | B3 performance-slice check for the Mach-O\/ELF\/PE\/DWARF\/ClassFile
-- image writers and the envelope packager under @native-hs\/codegen@.
--
-- Every optimisation in this slice is byte-identical by construction;
-- this suite pins that contract three ways (INV-QUAL-007):
--
-- * Agreement: the fused\/indexed B3 entry points agree with embedded
--   copies of the pre-B3 logic (list-based @elem@ heap walk,
--   quadratic @n `elem` rest@ symbol check, @dedup . sort@ member
--   gate, per-pair @`elem` abbrevAttrs@ scan, @cies@ list walk,
--   @0 `elem` tags@ scan, @.pdata@ emit\/audit) on generated and
--   hand-built edge inputs.
-- * Positive: real emission round-trips (archive write\/read\/audit,
--   ELF32 PIE bytes, @.debug_abbrev@\/@.debug_str@ tables, @.pdata@
--   tables, @.eh_frame@ census) pass with identical B3 bytes.
-- * Linear scaling: 4x workloads complete with a generous
--   sub-quadratic wall-clock bound (12x; linear predicts ~4x,
--   quadratic ~16x).
-- * Negative refusal: corrupt, duplicate, dangling, truncated, and
--   out-of-contract inputs fail closed with the historical
--   diagnostics.
--
-- Only the slice subset whose transitive closure is present in a
-- sparse worktree is exercised live here ('DeterministicArchive',
-- 'Elf32Writer', 'GotInfoLayout', 'ImageWriterDwarfSections',
-- 'ImageWriterElfAudit', 'ImageWriterPeChained'); the remaining owned
-- lanes ('CodeAtom', 'ClassFileWriter', 'ElfWriter', 'ElfVerifier',
-- 'EnvelopePackager', 'ExecutableJarAssembler', 'GotInfoLlvmEmitter',
-- 'GotInfoMachOPatcher', 'ImageWriterCodesign', 'ImageWriterDwarfDebug',
-- 'ImageWriterElfRelr', 'ImageWriterUniversal') carry byte-identical
-- B3 aliases plus indexed helpers pinned statically by the triad and
-- verified against the full source closure.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Control.Exception (evaluate)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DeterministicArchive
import Elf32Writer
import GotInfoLayout
import ImageWriterDwarfSections
import ImageWriterElfAudit
import ImageWriterPeChained

-- ---------------------------------------------------------------------------
-- harness
-- ---------------------------------------------------------------------------

type Counts = IORef (Int, Int)

bump :: Counts -> Bool -> IO ()
bump ref True = modifyIORef' ref (\(p, f) -> (p + 1, f))
bump ref False = modifyIORef' ref (\(p, f) -> (p, f + 1))

ok :: Counts -> String -> Bool -> IO ()
ok ref name cond = do
  bump ref cond
  if cond
    then putStrLn ("ok " ++ name)
    else hPutStrLn stderr ("FAIL: " ++ name)

okFails :: Counts -> String -> Either String a -> IO ()
okFails ref name r = case r of
  Right _ -> do
    bump ref False
    hPutStrLn stderr ("FAIL (expected failure): " ++ name)
  Left _ -> do
    bump ref True
    putStrLn ("ok " ++ name)

expectRight :: Counts -> String -> Either String a -> IO a
expectRight ref name r = case r of
  Right a -> bump ref True >> return a
  Left e -> do
    bump ref False
    hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e)
    error ("fatal: " ++ name)

-- ---------------------------------------------------------------------------
-- deterministic input generation (own LCG; no weather in the oracle)
-- ---------------------------------------------------------------------------

lcg :: Word32 -> Word32
lcg s = s * 1103515245 + 12345

stream :: Int -> Word32 -> [Word32]
stream n seed = take n (drop 1 (iterate lcg seed))

-- ---------------------------------------------------------------------------
-- embedded pre-B3 oracles (the replaced logic, kept only in this check)
-- ---------------------------------------------------------------------------

-- | Oracle: the pre-B3 list-based heap walk (@elem@ seen-list).
legacyTraceHeap
  :: (InfoId -> Maybe ColdInfoEntry)
  -> Map.Map Word64 [Word64]
  -> [Word64]
  -> Either String [Word64]
legacyTraceHeap lookCold heap roots = go roots [] []
  where
    go [] _ acc = Right (sort acc)
    go (a : work) seen acc
      | a `elem` seen = go work seen acc
      | otherwise = case Map.lookup a heap of
          Nothing -> Left ("traceHeap: missing heap object " ++ show a)
          Just [] -> Left ("traceHeap: empty object " ++ show a)
          Just (hdr : payload) -> do
            let iid = unpackInfoId hdr
            entry <- maybe (Left ("traceHeap: unknown InfoId " ++ show iid)) Right
              (lookCold iid)
            let total = fromIntegral (iePtrWords entry + ieNonPtrWords entry)
            if length payload < total
              then Left ("traceHeap: short payload at " ++ show a)
              else Right ()
            let nPtrs = fromIntegral (iePtrWords entry) :: Int
                ptrs =
                  [ w
                  | (j, w) <- zip [0 ..] payload
                  , j < nPtrs
                  , (iePtrBitmap entry `shiftR` j) .&. 1 == 1
                  ]
            go (ptrs ++ work) (a : seen) (a : acc)

-- | Oracle: the pre-B3 quadratic duplicate scan.
legacyCheckUnique :: [String] -> Either String ()
legacyCheckUnique [] = Right ()
legacyCheckUnique (n : rest)
  | n `elem` rest = Left ("emitElf32PIE: duplicate symbol: " ++ show n)
  | otherwise = legacyCheckUnique rest

-- | Oracle: the pre-B3 @dedup . sort@ shape.
legacyDedupSort :: Ord a => [a] -> [a]
legacyDedupSort = dedup . sort
  where
    dedup [] = []
    dedup [x] = [x]
    dedup (x : rest@(y : _))
      | x == y = dedup rest
      | otherwise = x : dedup rest

-- | Oracle: the pinned abbrev pairs per code, decoded from the
-- real 'emitDebugAbbrev' bytes (independent of the B3 'Set').
-- The table below mirrors the module's pinned four-code abbrev
-- table; the @b3agree-abbrevset-decoded@ leg proves it against the
-- wire bytes on every run.
legacyAbbrevPairs :: Word64 -> [(Word64, Word64)]
legacyAbbrevPairs code
  | code == 1 =
      [(0x25, 0x0E), (0x13, 0x05), (0x03, 0x0E),
       (0x1B, 0x0E), (0x11, 0x01), (0x55, 0x23)]
  | code == 2 =
      [(0x03, 0x0E), (0x11, 0x01), (0x12, 0x08), (0x3F, 0x0C)]
  | code == 3 = [(0x11, 0x01), (0x12, 0x08)]
  | code == 4 = [(0x03, 0x0E), (0x02, 0x18)]
  | otherwise = []

-- | Oracle: the pre-B3 per-pair @`elem`@ abbrev scan.
legacyAbbrevMember :: Word64 -> (Word64, Word64) -> Bool
legacyAbbrevMember code pair = pair `elem` legacyAbbrevPairs code

decodeUleb :: B.ByteString -> Int -> Maybe (Word64, Int)
decodeUleb bs off = go off 0 0
  where
    go i shift acc
      | i >= B.length bs = Nothing
      | otherwise =
          let w = fromIntegral (B.index bs i) :: Word64
              acc' = acc .|. ((w .&. 0x7F) `shiftL` shift)
           in if w .&. 0x80 == 0
                then Just (acc', i + 1)
                else go (i + 1) (shift + 7) acc'

-- | Decode the real @.debug_abbrev@ wire bytes into
-- @(code, [(attr, form)])@, independent of both the legacy and B3
-- membership paths.
decodeAbbrevBlob :: B.ByteString -> Maybe [(Word64, [(Word64, Word64)])]
decodeAbbrevBlob bs = goDecls 0
  where
    goDecls off = case decodeUleb bs off of
      Nothing -> Nothing
      Just (0, o1)
        | o1 == B.length bs -> Just []
        | otherwise -> Nothing
      Just (code, o1) -> case decodeUleb bs o1 of
        Nothing -> Nothing
        Just (_, o2)
          | o2 >= B.length bs -> Nothing
          | otherwise -> case goPairs (o2 + 1) [] of
              Nothing -> Nothing
              Just (pairs, o3) -> ((code, pairs) :) <$> goDecls o3
    goPairs off acc = case decodeUleb bs off of
      Nothing -> Nothing
      Just (0, o1) -> case decodeUleb bs o1 of
        Just (0, o2) -> Just (reverse acc, o2)
        _ -> Nothing
      Just (attr, o1) -> case decodeUleb bs o1 of
        Nothing -> Nothing
        Just (form, o2) -> goPairs o2 ((attr, form) : acc)

-- | Oracle: the pre-B3 @0 `elem` tags@ scan.
legacyTerminated :: [Word64] -> Bool
legacyTerminated tags = 0 `elem` tags

-- ---------------------------------------------------------------------------
-- fixtures
-- ---------------------------------------------------------------------------

conEntry :: Word64 -> Word16 -> ColdInfoEntry
conEntry ptrBits nonPtrs = ColdInfoEntry
  { iePtrBitmap = ptrBits
  , ieNonPtrWords = nonPtrs
  , iePtrWords = 1
  , ieSrtOffset = 0
  , ieCostCenterId = 0
  , ieClosureKind = KindCon
  , ieArity = 0
  }

testRegistry :: InfoRegistry
testRegistry = case registerInfo 7 (conEntry 1 0) emptyRegistry of
  Left e -> error e
  Right r1 -> case registerInfo 9 (conEntry 0 1) r1 of
    Left e -> error e
    Right r2 -> r2

lookTest :: InfoId -> Maybe ColdInfoEntry
lookTest = flip lookupCold testRegistry

hdr7 :: Word64
hdr7 = packClosureHeader 7 0 KindCon

hdr9 :: Word64
hdr9 = packClosureHeader 9 0 KindCon

-- | Diamond heap: root points at two cons sharing one leaf.
diamondHeap :: Map.Map Word64 [Word64]
diamondHeap = Map.fromList
  [ (0x1000, [hdr7, 0x2000])
  , (0x2000, [hdr7, 0x3000])
  , (0x3000, [hdr9, 11, 12])
  ]

-- | Chain heap of @n@ cons cells (each points at the next).
chainHeap :: Int -> Map.Map Word64 [Word64]
chainHeap n = Map.fromList
  [ (addr i, if i + 1 < n then [hdr7, addr (i + 1)] else [hdr9, 1, 2])
  | i <- [0 .. n - 1]
  ]
  where
    addr i = 0x1000 + fromIntegral i * 0x10

u32le :: Word32 -> [Word8]
u32le w =
  [ fromIntegral w
  , fromIntegral (w `shiftR` 8)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 24)
  ]

-- | One @.eh_frame@ record: the length covers the CIE id word plus
-- the body, so the walker advances @off + 4 + len@ per record.
ehRecord :: Word32 -> [Word8] -> [Word8]
ehRecord cieId body =
  u32le (fromIntegral (4 + length body)) ++ u32le cieId ++ body

-- | CIE body: version 1 plus padding to a 12-byte body (16-byte
-- record length, 20 bytes on the wire with the length prefix).
cieBody :: [Word8]
cieBody = 1 : replicate 11 0

-- | FDE body filler (8 bytes: 12-byte record length).
fdeBody :: [Word8]
fdeBody = replicate 8 0

-- | Valid body: one CIE (record length 16) plus @n@ FDEs chained to
-- CIE start 0.  The FDE at wire offset @20 + 16*i@ carries
-- @cieId = off + 4@, so @cieStart = off + 4 - cieId = 0@.
ehValid :: Int -> B.ByteString
ehValid nFde = B.pack (concat (ehRecord 0 cieBody : fdes))
  where
    fdes = [ehRecord (fromIntegral (24 + 16 * i)) fdeBody | i <- [0 .. nFde - 1]]

pdataFns :: Int -> [RuntimeFunction]
pdataFns n =
  [ RuntimeFunction (0x1000 + fromIntegral i * 0x10)
      (0x1000 + fromIntegral i * 0x10 + 0x8)
      (0x2000 + fromIntegral (i `mod` 8) * 4)
  | i <- [0 .. n - 1]
  ]

symCorpus :: Int -> Word32 -> [(String, Word32)]
symCorpus n seed =
  [(name w i, 0x1000 + fromIntegral i) | (i, w) <- zip [0 .. n - 1] (stream n seed)]
  where
    name w i = "sym_" ++ show (w `mod` 97) ++ "_" ++ show i

archMembers :: Int -> [ArchiveMember]
archMembers n =
  [ ArchiveMember ("m" ++ show i ++ ".o") ["s" ++ show i] (B.pack [1, 2, 3])
  | i <- [0 .. n - 1]
  ]

-- | Time an IO action in seconds.
timeIt :: IO a -> IO (a, Double)
timeIt act = do
  t0 <- getCurrentTime
  a <- act
  t1 <- getCurrentTime
  return (a, realToFrac (diffUTCTime t1 t0))

-- | Sub-quadratic bound: 4x input must finish within 12x time
-- (linear predicts ~4x, quadratic ~16x), plus slack for noise.
bounded :: Double -> Double -> Bool
bounded t1 t4 = t4 <= 12 * t1 + 0.5

-- ---------------------------------------------------------------------------
-- agreement legs (B3 vs embedded pre-B3 oracles)
-- ---------------------------------------------------------------------------

agreeTraceHeap :: Counts -> IO ()
agreeTraceHeap ref = do
  ok ref "b3agree-traceheap-diamond"
    (traceHeapViaColdInfoTableB3 lookTest diamondHeap [0x1000]
      == legacyTraceHeap lookTest diamondHeap [0x1000])
  ok ref "b3agree-traceheap-duproots"
    (traceHeapViaColdInfoTableB3 lookTest diamondHeap [0x1000, 0x1000, 0x2000]
      == legacyTraceHeap lookTest diamondHeap [0x1000, 0x1000, 0x2000])
  ok ref "b3agree-traceheap-emptyroots"
    (traceHeapViaColdInfoTableB3 lookTest diamondHeap []
      == legacyTraceHeap lookTest diamondHeap [])
  ok ref "b3agree-traceheap-chain200"
    (traceHeapViaColdInfoTableB3 lookTest (chainHeap 200) [0x1000]
      == legacyTraceHeap lookTest (chainHeap 200) [0x1000])
  ok ref "b3agree-traceheap-exact"
    (traceHeapViaColdInfoTableB3 lookTest diamondHeap [0x1000]
      == Right [0x1000, 0x2000, 0x3000])

agreeCheckSyms :: Counts -> IO ()
agreeCheckSyms ref = do
  let clean = symCorpus 200 7
  case clean of
    [] -> ok ref "b3agree-checksyms-nonempty" False
    (first : _) -> do
      let dupEnd = clean ++ [first]
          dupStart = (fst first, 0x9999) : drop 1 clean
      ok ref "b3agree-checksyms-clean"
        (checkSymsB3 clean == legacyCheckUnique (map fst clean))
      ok ref "b3agree-checksyms-dupend"
        (checkSymsB3 dupEnd == legacyCheckUnique (map fst dupEnd))
      ok ref "b3agree-checksyms-dupstart"
        (checkSymsB3 dupStart == legacyCheckUnique (map fst dupStart))
      ok ref "b3agree-checksyms-dupmsg"
        (checkSymsB3 dupEnd
          == Left ("emitElf32PIE: duplicate symbol: " ++ show (fst first)))

agreeDedupSorted :: Counts -> IO ()
agreeDedupSorted ref = do
  let corpora =
        [ [1 .. 500] :: [Word32]
        , reverse [1 .. 500]
        , map (`mod` 97) (stream 2000 13)
        , []
        , [42]
        ]
  ok ref "b3agree-dedupsorted"
    (and [dedupSortedB3 (sort c) == legacyDedupSort c | c <- corpora])

agreeSortMembers :: Counts -> IO ()
agreeSortMembers ref = do
  let ms = archMembers 50
      shuffled = reverse ms
  ok ref "b3agree-sortmembers-order"
    (sortMembersB3 shuffled == Right (sort shuffled))
  ok ref "b3agree-sortmembers-write"
    (writeDeterministicArchiveB3 ms == writeDeterministicArchive ms)

agreeAbbrevSet :: Counts -> IO ()
agreeAbbrevSet ref = do
  let codes = [0 .. 5] :: [Word64]
      pairs = [(0x25, 0x0E), (0x13, 0x05), (0x03, 0x0E), (0x11, 0x01),
               (0x99, 0x99), (0, 0), (0x02, 0x18), (0x3F, 0x0C)]
  ok ref "b3agree-abbrevset"
    (and [ Set.member p (abbrevPairSetB3 c) == legacyAbbrevMember c p
         | c <- codes, p <- pairs
         ])
  ok ref "b3agree-abbrevset-decoded"
    (decodeAbbrevBlob emitDebugAbbrev
      == Just [(c, legacyAbbrevPairs c) | c <- [1 .. 4]]
      && fmap (map (\(c, ps) -> (c, sort ps)))
          (decodeAbbrevBlob emitDebugAbbrev)
        == Just [(c, Set.toList (abbrevPairSetB3 c)) | c <- [1 .. 4]])

agreeEhFrame :: Counts -> IO ()
agreeEhFrame ref = do
  ok ref "b3agree-ehframe-sizes"
    (and [ checkEhFrameBytesB3 (ehValid n) == checkEhFrameBytes (ehValid n)
         | n <- [0, 1, 2, 5, 40]
         ])
  ok ref "b3agree-ehframe-census"
    (checkEhFrameBytesB3 (ehValid 2)
      == Right (EhFrameInfo 16 1 2))

agreeDynTerm :: Counts -> IO ()
agreeDynTerm ref = do
  let tagLists = [[], [0], [1, 2], [2, 0, 3], [1 .. 100], [5, 4 .. 1]]
  ok ref "b3agree-dynterm"
    (and [dynamicTerminatedB3 ts == legacyTerminated ts | ts <- tagLists])

agreePdata :: Counts -> IO ()
agreePdata ref = do
  let fns = pdataFns 5
      bad = reverse fns
  emitOk <- expectRight ref "b3setup-pdata-emit" (emitPdata fns)
  ok ref "b3agree-pdata-emit"
    (emitPdataB3 fns == emitPdata fns)
  ok ref "b3agree-pdata-emit-bad"
    (emitPdataB3 bad == emitPdata bad)
  auditOk <- expectRight ref "b3setup-pdata-audit" (auditPdata emitOk 0x1000 0x2000 0x2000 0x3000)
  ok ref "b3agree-pdata-audit"
    (auditPdataB3 emitOk 0x1000 0x2000 0x2000 0x3000
      == auditPdata emitOk 0x1000 0x2000 0x2000 0x3000)
  ok ref "b3agree-pdata-report"
    (pdrByteSize auditOk == B.length emitOk)

agreeArchive :: Counts -> IO ()
agreeArchive ref = do
  let ms = archMembers 12
  blob <- expectRight ref "b3setup-archive-write" (writeDeterministicArchive ms)
  ok ref "b3agree-archive-write"
    (writeDeterministicArchiveB3 ms == writeDeterministicArchive ms)
  ok ref "b3agree-archive-read"
    (readArchiveMembersB3 blob == readArchiveMembers blob)
  ok ref "b3agree-archive-audit"
    (auditDeterministicArchiveB3 blob == auditDeterministicArchive blob)

-- ---------------------------------------------------------------------------
-- scaling legs (4x workload within the 12x sub-quadratic bound, B3 only)
-- ---------------------------------------------------------------------------

scaleTraceHeap :: Counts -> IO ()
scaleTraceHeap ref = do
  let run n = do
        let h = chainHeap n
        (_, t) <- timeIt (evaluate (either (const 0) length
          (traceHeapViaColdInfoTableB3 lookTest h [0x1000])))
        return t
  t1 <- run 3000
  t4 <- run 12000
  ok ref "b3scale-traceheap" (bounded t1 t4)

scaleCheckSyms :: Counts -> IO ()
scaleCheckSyms ref = do
  let run n = do
        let s = symCorpus n 21
        (_, t) <- timeIt (evaluate (either (const False) (const True)
          (checkSymsB3 s)))
        return t
  t1 <- run 4000
  t4 <- run 16000
  ok ref "b3scale-checksyms" (bounded t1 t4)

scaleDedupSorted :: Counts -> IO ()
scaleDedupSorted ref = do
  let run n = do
        let c = map (`mod` 1009) (stream n 5)
        (_, t) <- timeIt (evaluate (length (dedupSortedB3 (sort c))))
        return t
  t1 <- run 8000
  t4 <- run 32000
  ok ref "b3scale-dedupsorted" (bounded t1 t4)

scaleEhFrame :: Counts -> IO ()
scaleEhFrame ref = do
  let run n = do
        let b = ehValid n
        (_, t) <- timeIt (evaluate (either (const 0) ehLength
          (checkEhFrameBytesB3 b)))
        return t
  t1 <- run 1500
  t4 <- run 6000
  ok ref "b3scale-ehframe" (bounded t1 t4)

scalePdata :: Counts -> IO ()
scalePdata ref = do
  let run n = do
        let fns = pdataFns n
        (_, t) <- timeIt (evaluate (either (const 0) B.length
          (emitPdataB3 fns)))
        return t
  t1 <- run 2000
  t4 <- run 8000
  ok ref "b3scale-pdata" (bounded t1 t4)

-- ---------------------------------------------------------------------------
-- positive legs (valid boundary and real-corpus inputs pass)
-- ---------------------------------------------------------------------------

posArchive :: Counts -> IO ()
posArchive ref = do
  let ms = archMembers 10
  blob <- expectRight ref "b3setup-pos-archive" (writeDeterministicArchive ms)
  rows <- expectRight ref "b3setup-pos-read" (readArchiveMembers blob)
  ok ref "b3pos-archive-names"
    (map fst rows == sort (map amName ms))
  ok ref "b3pos-archive-bytes"
    (all ((== B.pack [1, 2, 3]) . snd) rows)

posElf32 :: Counts -> IO ()
posElf32 ref = do
  let textWords = [0xE3A00001, 0xE12FFF1E] :: [Word32]
      rodata = [] :: [Word8]
      syms = [("main", 0x11000)] :: [(String, Word32)]
  blob <- expectRight ref "b3setup-pos-elf32" (emitElf32PIE textWords rodata [] syms)
  ok ref "b3pos-elf32-emit"
    (emitElf32PIEB3 textWords rodata [] syms == Right blob)
  ok ref "b3pos-elf32-magic"
    (B.take 4 blob == B.pack [0x7F, 0x45, 0x4C, 0x46])

posAbbrevStr :: Counts -> IO ()
posAbbrevStr ref = do
  rep <- expectRight ref "b3setup-pos-abbrev" (auditDebugAbbrev emitDebugAbbrev)
  ok ref "b3pos-abbrev-audit"
    (auditDebugAbbrevB3 emitDebugAbbrev == Right rep)
  let names = [B.pack [0x61, 0x6C, 0x70, 0x68, 0x61], B.pack [0x62, 0x65, 0x74, 0x61]]
  strBlob <- expectRight ref "b3setup-pos-str" (emitDebugStr names)
  strRep <- expectRight ref "b3setup-pos-straudit" (auditDebugStr strBlob names)
  ok ref "b3pos-str-roundtrip"
    (emitDebugStrB3 names == Right strBlob
      && auditDebugStrB3 strBlob names == Right strRep)

posPdata :: Counts -> IO ()
posPdata ref = do
  let fns = pdataFns 4
  blob <- expectRight ref "b3setup-pos-pdata" (emitPdata fns)
  rep <- expectRight ref "b3setup-pos-pdataaudit"
    (auditPdata blob 0x1000 0x2000 0x2000 0x3000)
  ok ref "b3pos-pdata-roundtrip"
    (emitPdataB3 fns == Right blob
      && auditPdataB3 blob 0x1000 0x2000 0x2000 0x3000 == Right rep)

posDynTerm :: Counts -> IO ()
posDynTerm ref = do
  ok ref "b3pos-dynterm-empty" (dynamicTerminatedB3 [] == False)
  ok ref "b3pos-dynterm-hit" (dynamicTerminatedB3 [7, 0, 3] == True)

-- ---------------------------------------------------------------------------
-- negative legs (corrupt inputs fail closed with historical diagnostics)
-- ---------------------------------------------------------------------------

negArchive :: Counts -> IO ()
negArchive ref = do
  let bytes = B.pack [1, 2, 3]
      dupMembers =
        [ ArchiveMember "dup.o" ["a"] bytes, ArchiveMember "dup.o" ["b"] bytes ]
      dupSyms =
        [ ArchiveMember "x.o" ["s"] bytes, ArchiveMember "y.o" ["s"] bytes ]
  okFails ref "b3neg-archive-dupmember" (writeDeterministicArchiveB3 dupMembers)
  okFails ref "b3neg-archive-dupsym" (writeDeterministicArchiveB3 dupSyms)
  okFails ref "b3neg-archive-badmagic"
    (readArchiveMembersB3 (B.pack [0, 1, 2, 3, 4, 5, 6, 7, 8]))
  okFails ref "b3neg-archive-truncated"
    (readArchiveMembersB3 (B.take 4 archiveMagic))
  okFails ref "b3neg-archive-auditmagic"
    (auditDeterministicArchiveB3 (B.pack [0x21, 0x3C, 0, 0]))
  ok ref "b3neg-archive-dupmsg"
    (writeDeterministicArchiveB3 dupMembers
      == Left "ar: duplicate member name")

negElf32 :: Counts -> IO ()
negElf32 ref = do
  let dupSyms = [("a", 1), ("b", 2), ("a", 3)] :: [(String, Word32)]
      emptyName = [("", 1)] :: [(String, Word32)]
      nonAscii = [("caf\233", 1)] :: [(String, Word32)]
  okFails ref "b3neg-elf32-dupsym" (checkSymsB3 dupSyms)
  okFails ref "b3neg-elf32-emptyname" (checkSymsB3 emptyName)
  okFails ref "b3neg-elf32-nonascii" (checkSymsB3 nonAscii)
  ok ref "b3neg-elf32-dupmsg"
    (checkSymsB3 dupSyms == Left "emitElf32PIE: duplicate symbol: \"a\"")

negTraceHeap :: Counts -> IO ()
negTraceHeap ref = do
  okFails ref "b3neg-traceheap-missing"
    (traceHeapViaColdInfoTableB3 lookTest diamondHeap [0x9999])
  okFails ref "b3neg-traceheap-emptyobj"
    (traceHeapViaColdInfoTableB3 lookTest (Map.singleton 0x1000 []) [0x1000])
  okFails ref "b3neg-traceheap-unknowniid"
    (traceHeapViaColdInfoTableB3 lookTest
      (Map.singleton 0x1000 [packClosureHeader 42 0 KindCon, 7]) [0x1000])
  okFails ref "b3neg-traceheap-short"
    (traceHeapViaColdInfoTableB3 lookTest
      (Map.singleton 0x1000 [hdr7]) [0x1000])
  ok ref "b3neg-traceheap-missingmsg"
    (traceHeapViaColdInfoTableB3 lookTest diamondHeap [0x9999]
      == legacyTraceHeap lookTest diamondHeap [0x9999])

negEhFrame :: Counts -> IO ()
negEhFrame ref = do
  okFails ref "b3neg-ehframe-tooshort"
    (checkEhFrameBytesB3 (B.pack [1, 2, 3]))
  okFails ref "b3neg-ehframe-fdefirst"
    (checkEhFrameBytesB3 (B.pack (ehRecord 24 fdeBody)))
  okFails ref "b3neg-ehframe-dangling"
    (checkEhFrameBytesB3
      (B.pack (ehRecord 0 cieBody ++ ehRecord 99 fdeBody)))
  okFails ref "b3neg-ehframe-trailing"
    (checkEhFrameBytesB3 (B.append (ehValid 1) (B.pack [0])))
  ok ref "b3neg-ehframe-agree-bad"
    (checkEhFrameBytesB3 (B.pack (ehRecord 0 cieBody ++ ehRecord 99 fdeBody))
      == checkEhFrameBytes (B.pack (ehRecord 0 cieBody ++ ehRecord 99 fdeBody)))

negPdata :: Counts -> IO ()
negPdata ref = do
  okFails ref "b3neg-pdata-unsorted"
    (emitPdataB3 (reverse (pdataFns 3)))
  okFails ref "b3neg-pdata-overlap"
    (emitPdataB3 [RuntimeFunction 0x1000 0x1020 0x2000
                 , RuntimeFunction 0x1010 0x1030 0x2004])
  okFails ref "b3neg-pdata-truncated"
    (auditPdataB3 (B.pack [1 .. 11]) 0x1000 0x2000 0x2000 0x3000)
  okFails ref "b3neg-pdata-zerounwind"
    (emitPdataB3 [RuntimeFunction 0x1000 0x1010 0])
  okFails ref "b3neg-wx"
    (auditSectionWXB3 [SectionPerm ".text" 0xA0000000])
  ok ref "b3neg-pdata-wxmsg"
    (auditSectionWXB3 [SectionPerm ".text" 0xA0000000]
      == Left "pechained: W^X violated by .text")

-- ---------------------------------------------------------------------------
-- main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  agreeTraceHeap ref
  agreeCheckSyms ref
  agreeDedupSorted ref
  agreeSortMembers ref
  agreeAbbrevSet ref
  agreeEhFrame ref
  agreeDynTerm ref
  agreePdata ref
  agreeArchive ref
  scaleTraceHeap ref
  scaleCheckSyms ref
  scaleDedupSorted ref
  scaleEhFrame ref
  scalePdata ref
  posArchive ref
  posElf32 ref
  posAbbrevStr ref
  posPdata ref
  posDynTerm ref
  negArchive ref
  negElf32 ref
  negTraceHeap ref
  negEhFrame ref
  negPdata ref
  (passed, failed) <- readIORef ref
  let total = passed + failed
  putStrLn ("b3img: " ++ show passed ++ "/" ++ show total ++ " checks passed")
  if failed /= 0 then exitFailure else return ()
