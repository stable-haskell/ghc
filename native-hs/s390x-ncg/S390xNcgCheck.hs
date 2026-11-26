-- SPDX-License-Identifier: Apache-2.0
-- | Slice 1 check suite: @s390x@ NCG encoder, big-endian ELF64 writer,
-- differential simulator oracle, and canonical-kernel differentials.
--
-- Groups:
--
-- * @gEncode@: byte-exact encoder goldens (every word below follows
--   the IBM Principles of Operation field layout; the length table
--   mirrors @instrLength@ through an independent literal);
-- * @gMatConst@: positive materialisation battery, executed on the
--   oracle against expected values;
-- * @gNeg@: refusal tests (invalid registers, out-of-range
--   immediates\/displacements\/masks, unresolved labels, odd and
--   out-of-range relocations, misaligned bases, corrupt ELF images,
--   unknown opcodes, fuel exhaustion);
-- * @gKernels@: differential kernel runs (@fib@, @tak@, @collatz@,
--   @tailSum@, @CSG@ increment loop, @CSG@ fail path, @LARL@);
-- * @gElf@: writer\/verifier round trip plus header pins;
-- * @gRegression@: pinned whole-kernel bytes and image bytes that
--   must never change without a deliberate golden update.
module Main (main) where

import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word64)
import qualified Data.ByteString as B
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import S390xBinaryEncode
import S390xElf64Writer
import S390xSimOracle

-- | One named check.
type Check = (String, Bool)

-- | Code base and stack/heap addresses for the differential runs.
codeBase, stackPtr, counterAddr :: Word64
codeBase = 0x10000
stackPtr = 0x8000
counterAddr = 0x9000

-- | Assemble @is@ at 'codeBase' and run @label@ with @regs@.
runEntry :: [S390xInstr] -> String -> [(Int, Word64)] -> Either String Cpu
runEntry is label regs = do
  prog <- loadProc codeBase is
  entry <- maybe (Left "s390x-check: no entry") Right (entryAddr prog label)
  runProc prog entry regs stackPtr 2000000

-- | Run @label@ and return @%r2@.
runR2 :: [S390xInstr] -> String -> [(Int, Word64)] -> Either String Word64
runR2 is label regs = fmap (`readReg` 2) (runEntry is label regs)

-- | Raw code bytes of an assembled image, in address order.
progBytes :: Prog -> [Word8]
progBytes prog =
  [b | (_, b) <- Map.toAscList (progCode prog)]

-- ---------------------------------------------------------------------------
-- Haskell reference models (the differential side of each kernel check).
-- ---------------------------------------------------------------------------

hsFib :: Word64 -> Word64
hsFib 0 = 0
hsFib 1 = 1
hsFib n = hsFib (n - 1) + hsFib (n - 2)

hsTak :: Integer -> Integer -> Integer -> Integer
hsTak x y z
  | x <= y = z
  | otherwise = hsTak (hsTak (x - 1) y z) (hsTak (y - 1) z x) (hsTak (z - 1) x y)

hsCollatz :: Word64 -> Word64
hsCollatz = go 0
  where
    go :: Word64 -> Word64 -> Word64
    go steps 1 = steps
    go steps n
      | n `mod` 2 == 0 = go (steps + 1) (n `div` 2)
      | otherwise = go (steps + 1) (3 * n + 1)

hsTailSum :: Word64 -> Word64
hsTailSum n = n * (n + 1) `div` 2

-- ---------------------------------------------------------------------------
-- Canonical kernels (Slice 1 instruction sequences).
-- ---------------------------------------------------------------------------

-- | @fib(n)@: recursive, @r2@ in\/out. Frame: 24B @%r15@ spill.
fibKernel :: [S390xInstr]
fibKernel =
  [ SLabel "fib"
  , SCGHI r2 1
  , SBRC 12 "fib_base"
  , SAGHI r15 (-24)
  , SSTG r14 0 r15
  , SSTG r2 8 r15
  , SAGHI r2 (-1)
  , SBRASL r14 "fib"
  , SSTG r2 16 r15
  , SLG r2 8 r15
  , SAGHI r2 (-2)
  , SBRASL r14 "fib"
  , SLG r3 16 r15
  , SAGR r2 r3
  , SLG r14 0 r15
  , SAGHI r15 24
  , SBR r14
  , SLabel "fib_base"
  , SBR r14
  ]

-- | @tak(x,y,z)@: @r2,r3,r4@ in, @r2@ out. Frame: 48B spill.
takKernel :: [S390xInstr]
takKernel =
  [ SLabel "tak"
  , SCGR r2 r3
  , SBRC 12 "tak_base"
  , SAGHI r15 (-48)
  , SSTG r14 0 r15
  , SSTG r2 8 r15
  , SSTG r3 16 r15
  , SSTG r4 24 r15
  , SLG r2 8 r15
  , SAGHI r2 (-1)
  , SLG r3 16 r15
  , SLG r4 24 r15
  , SBRASL r14 "tak"
  , SSTG r2 32 r15
  , SLG r2 16 r15
  , SAGHI r2 (-1)
  , SLG r3 24 r15
  , SLG r4 8 r15
  , SBRASL r14 "tak"
  , SSTG r2 40 r15
  , SLG r2 24 r15
  , SAGHI r2 (-1)
  , SLG r3 8 r15
  , SLG r4 16 r15
  , SBRASL r14 "tak"
  , SLGR r4 r2
  , SLG r2 32 r15
  , SLG r3 40 r15
  , SBRASL r14 "tak"
  , SLG r14 0 r15
  , SAGHI r15 48
  , SBR r14
  , SLabel "tak_base"
  , SLGR r2 r4
  , SBR r14
  ]

-- | @collatz(n)@: iterative step count, @r2@ in\/out.
collatzKernel :: [S390xInstr]
collatzKernel =
  [ SLabel "coll"
  , SLGHI r3 0
  , SLabel "cloop"
  , SCGHI r2 1
  , SBRC 8 "cdone"
  , SLGR r4 r2
  , SSRLG r4 1
  , SLGR r5 r2
  , SSGR r5 r4
  , SSGR r5 r4
  , SCGHI r5 0
  , SBRC 8 "ceven"
  , SLGHI r4 3
  , SMSGR r2 r4
  , SAGHI r2 1
  , SAGHI r3 1
  , SBRC 15 "cloop"
  , SLabel "ceven"
  , SLGR r2 r4
  , SAGHI r3 1
  , SBRC 15 "cloop"
  , SLabel "cdone"
  , SLGR r2 r3
  , SBR r14
  ]

-- | @tailSum(n)@: iterative accumulator, @r2@ in\/out.
tailSumKernel :: [S390xInstr]
tailSumKernel =
  [ SLabel "tsum"
  , SLGR r3 r2
  , SLGHI r2 0
  , SLabel "tloop"
  , SCGHI r3 0
  , SBRC 8 "tdone"
  , SAGR r2 r3
  , SAGHI r3 (-1)
  , SBRC 15 "tloop"
  , SLabel "tdone"
  , SBR r14
  ]

-- | @CSG@ increment loop: @N@ increments of the word at @counterAddr@.
csgKernel :: Word64 -> [S390xInstr]
csgKernel n =
  [ SLabel "csgloop"
  , SLGFI r6 (fromIntegral counterAddr)
  , SLGHI r3 0
  , SLabel "cloop"
  , SCGHI r3 (fromIntegral n)
  , SBRC 10 "cdone"
  , SLG r1 0 r6
  , SLGR r2 r1
  , SAGHI r2 1
  , SCSG r1 r2 0 r6
  , SBCR 14 r0 -- serialization barrier
  , SAGHI r3 1
  , SBRC 15 "cloop"
  , SLabel "cdone"
  , SBR r14
  ]

-- | @CSG@ fail path: wrong expected value loads memory and sets @CC=1@.
-- Returns the loaded word (41) iff the @CC==1@ branch is taken.
csgFailKernel :: [S390xInstr]
csgFailKernel =
  [ SLabel "csgfail"
  , SLGFI r6 (fromIntegral counterAddr)
  , SLGHI r1 41
  , SSTG r1 0 r6
  , SLGHI r1 999
  , SLGHI r2 7
  , SCSG r1 r2 0 r6
  , SBRC 4 "wasLow"
  , SLGHI r2 0
  , SBRC 15 "cout"
  , SLabel "wasLow"
  , SLGR r2 r1
  , SLabel "cout"
  , SBR r14
  ]

-- | @LARL@ resolution: @r5@ must equal the address of @theTarget@.
larlKernel :: [S390xInstr]
larlKernel =
  [ SLabel "larlT"
  , SLARL r5 "theTarget"
  , SBR r14
  , SLabel "theTarget"
  , SBR r14
  ]

-- ---------------------------------------------------------------------------
-- Encoder goldens.
-- ---------------------------------------------------------------------------

-- | Encode a label-free instruction to raw bytes.
encB :: S390xInstr -> Maybe [Word8]
encB i = case encodeInstr i of
  Just (Just (SWord bs)) -> Just bs
  _ -> Nothing

gEncode :: [Check]
gEncode =
  [ ("iihf", encB (SIIHF r1 0x12345678) == Just [0xC0, 0x18, 0x12, 0x34, 0x56, 0x78])
  , ("iilf", encB (SIILF r1 0x12345678) == Just [0xC0, 0x19, 0x12, 0x34, 0x56, 0x78])
  , ("lgfi-pos", encB (SLGFI r1 42) == Just [0xC0, 0x11, 0x00, 0x00, 0x00, 0x2A])
  , ("lgfi-neg", encB (SLGFI r1 (-1)) == Just [0xC0, 0x11, 0xFF, 0xFF, 0xFF, 0xFF])
  , ("lghi-pos", encB (SLGHI r1 1) == Just [0xA7, 0x19, 0x00, 0x01])
  , ("lghi-neg", encB (SLGHI r2 (-1)) == Just [0xA7, 0x29, 0xFF, 0xFF])
  , ("aghi-neg", encB (SAGHI r2 (-1)) == Just [0xA7, 0x2B, 0xFF, 0xFF])
  , ("cghi", encB (SCGHI r2 1) == Just [0xA7, 0x2F, 0x00, 0x01])
  , ("mghi", encB (SMGHI r3 3) == Just [0xA7, 0x3D, 0x00, 0x03])
  , ("agr", encB (SAGR r1 r2) == Just [0xB9, 0x08, 0x00, 0x12])
  , ("sgr", encB (SSGR r1 r2) == Just [0xB9, 0x09, 0x00, 0x12])
  , ("lgr", encB (SLGR r2 r1) == Just [0xB9, 0x04, 0x00, 0x21])
  , ("cgr", encB (SCGR r2 r3) == Just [0xB9, 0x20, 0x00, 0x23])
  , ("msgr", encB (SMSGR r2 r4) == Just [0xB9, 0x0C, 0x00, 0x24])
  , ("bcr-14-0", encB (SBCR 14 r0) == Just [0x07, 0xE0])
  , ("br-r14", encB (SBR r14) == Just [0x07, 0xFE])
  , ("stg", encB (SSTG r1 0 r2) == Just [0xE3, 0x10, 0x20, 0x00, 0x00, 0x24])
  , ("lg", encB (SLG r2 8 r15) == Just [0xE3, 0x20, 0xF0, 0x08, 0x00, 0x04])
  , ("csg", encB (SCSG r1 r3 0 r2) == Just [0xEB, 0x13, 0x20, 0x00, 0x00, 0x30])
  , ("srlg", encB (SSRLG r4 1) == Just [0xEB, 0x40, 0x00, 0x01, 0x00, 0x0C])
  , ("len-rr", instrLen (SBCR 14 r0) == 2)
  , ("len-br", instrLen (SBR r14) == 2)
  , ("len-rre", instrLen (SAGR r1 r2) == 4)
  , ("len-ri", instrLen (SLGHI r1 1) == 4)
  , ("len-brc", instrLen (SBRC 15 "x") == 4)
  , ("len-ril", instrLen (SIIHF r1 0) == 6)
  , ("len-rxy", instrLen (SSTG r1 0 r2) == 6)
  , ("len-rsy", instrLen (SSRLG r4 1) == 6)
  , ("len-rs", instrLen (SCSG r1 r2 0 r3) == 6)
  , ("len-meta", instrLen (SLabel "x") == 0)
  , ("em-s390", emS390 == 22)
  , ("elfdata-msb", elfDataMSB == 2)
  , ("elfclass-64", elfClass64 == 2)
  , ("reloc-pc16dbl", relocNumber RK_PC16DBL == 17)
  , ("reloc-pc32dbl", relocNumber RK_PC32DBL == 19)
  , ("reloc-abs64", relocNumber RK_ABS64 == 22)
  , ("brc-fwd", fmap progBytes (loadProc codeBase [SBRC 15 "t", SLabel "t"])
      == Right [0xA7, 0xF4, 0x00, 0x02])
  , ("brasl-fwd", fmap progBytes (loadProc codeBase [SBRASL r14 "t", SLabel "t"])
      == Right [0xC0, 0xE5, 0x00, 0x00, 0x00, 0x03])
  , ("larl-fwd", fmap progBytes (loadProc codeBase [SLARL r5 "t", SLabel "t"])
      == Right [0xC0, 0x50, 0x00, 0x00, 0x00, 0x03])
  , ("brc-back", fmap progBytes (loadProc codeBase
      [SLabel "t", SLGHI r1 1, SBRC 15 "t"])
      == Right [0xA7, 0x19, 0x00, 0x01, 0xA7, 0xF4, 0xFF, 0xFE])
  ]

-- ---------------------------------------------------------------------------
-- Positive materialisation battery.
-- ---------------------------------------------------------------------------

matBattery :: [Word64]
matBattery =
  [ 0, 1, 42
  , 0x7FFF, 0x8000, 0xFFFF
  , 0x7FFFFFFF, 0x80000000, 0xFFFFFFFF
  , 0x100000000, 0x1234567887654321, 0xFFFFFFFFFFFFFFFF
  ]

matLane :: Word64 -> [S390xInstr]
matLane w = [SLabel "m"] ++ matConst r2 w ++ [SBR r14]

gMatConst :: [Check]
gMatConst =
  -- Literal-pool-free budget: every constant in at most two instructions.
  [ ("mat-budget-" ++ show w, length (matConst r2 w) <= 2
      && not (null (matConst r2 w)))
  | w <- matBattery
  ]
  ++ [ ("mat-lghi", matConst r2 42 == [SLGHI r2 42])
     , ("mat-lgfi", matConst r2 0x12345678 == [SLGFI r2 0x12345678])
     , ("mat-lgfi-neg", matConst r2 0xFFFFFFFF80000000 == [SLGFI r2 (-2147483648)])
     , ("mat-pair", matConst r2 0x100000000 == [SIIHF r2 1, SIILF r2 0])
     , ("mat-pair-neg",
         matConst r2 0xFFFFFFFEFFFFFFFF == [SIIHF r2 0xFFFFFFFE, SIILF r2 0xFFFFFFFF])
     ]
  ++ [ ("mat-exec-" ++ show w, runR2 (matLane w) "m" [] == Right w)
     | w <- matBattery
     ]

-- ---------------------------------------------------------------------------
-- Negative (refusal) tests: every malformed input fails closed.
-- ---------------------------------------------------------------------------

-- | 'True' iff the result is a 'Left' whose message contains @frag@.
failsWith :: Either String a -> String -> Bool
failsWith (Left msg) frag = frag `isInfixOf` msg
failsWith (Right _) _ = False

gNeg :: [Check]
gNeg =
  [ ("neg-mkreg-16", mkReg 16 == Nothing)
  , ("neg-mkreg-neg", mkReg (-1) == Nothing)
  , ("neg-mkreg-ok", mkReg 0 == Just (Reg 0) && mkReg 15 == Just (Reg 15))
  , ("neg-reg-agr", encodeInstr (SAGR (Reg 16) r1) == Nothing)
  , ("neg-reg-brasl", encodeInstr (SBRASL (Reg 99) "x") == Nothing)
  , ("neg-reg-larl", encodeInstr (SLARL (Reg (-1)) "x") == Nothing)
  , ("neg-reg-csg", encodeInstr (SCSG r1 r2 0 (Reg 16)) == Nothing)
  , ("neg-disp-stg-hi", encodeInstr (SSTG r1 4096 r2) == Nothing)
  , ("neg-disp-stg-neg", encodeInstr (SSTG r1 (-1) r2) == Nothing)
  , ("neg-disp-lg-hi", encodeInstr (SLG r1 4096 r2) == Nothing)
  , ("neg-disp-csg-hi", encodeInstr (SCSG r1 r2 4096 r3) == Nothing)
  , ("neg-shift-hi", encodeInstr (SSRLG r1 64) == Nothing)
  , ("neg-shift-neg", encodeInstr (SSRLG r1 (-1)) == Nothing)
  , ("neg-lghi-hi", encodeInstr (SLGHI r1 32768) == Nothing)
  , ("neg-lghi-lo", encodeInstr (SLGHI r1 (-32769)) == Nothing)
  , ("neg-aghi-hi", encodeInstr (SAGHI r1 32768) == Nothing)
  , ("neg-mask-brc", encodeInstr (SBRC 16 "x") == Nothing)
  , ("neg-mask-bcr", encodeInstr (SBCR (-1) r0) == Nothing)
  , ("neg-unresolved",
      loadProc codeBase [SBRASL r14 "nope"] `failsWith` "unresolved")
  , ("neg-unresolved-brc",
      loadProc codeBase [SBRC 15 "nope"] `failsWith` "unresolved")
  , ("neg-odd-base",
      loadProc (codeBase + 1) [SBR r14] `failsWith` "misaligned")
  , ("neg-odd-pc32",
      resolveReloc RK_PC32DBL 0x10000 0x10001 `failsWith` "odd")
  , ("neg-odd-pc16",
      resolveReloc RK_PC16DBL 0x10000 0x10001 `failsWith` "odd")
  , ("neg-range-pc16",
      resolveReloc RK_PC16DBL 0 0x20000 `failsWith` "out of range")
  , ("neg-range-pc32",
      resolveReloc RK_PC32DBL 0 0x100000000 `failsWith` "out of range")
  , ("neg-unknown-opcode",
      decodeAt (Map.fromList [(0x10000, 0xFF)]) 0x10000 `failsWith` "unknown opcode")
  , ("neg-truncated-fetch",
      decodeAt (Map.fromList [(0x10000, 0xA7)]) 0x10000 `failsWith` "fetch outside")
  , ("neg-fuel",
      runR2 [SLabel "spin", SBRC 15 "spin"] "spin" [] `failsWith` "fuel exhausted")
  , ("neg-elf-empty", (emitS390xExec codeBase [] :: Either String B.ByteString)
      `failsWith` "empty")
  , ("neg-elf-odd", (emitS390xExec codeBase [0x07] :: Either String B.ByteString)
      `failsWith` "odd")
  ]

-- ---------------------------------------------------------------------------
-- Differential kernel checks (simulator vs Haskell model, pinned values).
-- ---------------------------------------------------------------------------

gKernels :: [Check]
gKernels =
  [ ("fib-10", runR2 fibKernel "fib" [(2, 10)] == Right 55)
  , ("fib-10-model", hsFib 10 == 55)
  , ("fib-20", runR2 fibKernel "fib" [(2, 20)] == Right 6765)
  , ("fib-20-model", hsFib 20 == 6765)
  , ("tak-6-3-1", runR2 takKernel "tak" [(2, 6), (3, 3), (4, 1)]
      == Right (fromIntegral (hsTak 6 3 1)))
  , ("tak-pin", hsTak 6 3 1 == 3)
  , ("tak-10-6-2", runR2 takKernel "tak" [(2, 10), (3, 6), (4, 2)]
      == Right (fromIntegral (hsTak 10 6 2)))
  , ("tak-12-8-4", runR2 takKernel "tak" [(2, 12), (3, 8), (4, 4)]
      == Right (fromIntegral (hsTak 12 8 4)))
  , ("collatz-6", runR2 collatzKernel "coll" [(2, 6)] == Right 8)
  , ("collatz-6-model", hsCollatz 6 == 8)
  , ("collatz-27", runR2 collatzKernel "coll" [(2, 27)] == Right 111)
  , ("collatz-27-model", hsCollatz 27 == 111)
  , ("tailsum-100", runR2 tailSumKernel "tsum" [(2, 100)] == Right 5050)
  , ("tailsum-100-model", hsTailSum 100 == 5050)
  , ("tailsum-100k", runR2 tailSumKernel "tsum" [(2, 100000)]
      == Right (hsTailSum 100000))
  , ("csg-loop", csgLoopCount 1000 == Right 1000)
  , ("csg-fail", runR2 csgFailKernel "csgfail" [] == Right 41)
  , ("larl-addr", larlTarget == larlGot)
  ]
  where
    csgLoopCount :: Word64 -> Either String Word64
    csgLoopCount n = do
      cpu <- runEntry (csgKernel n) "csgloop" []
      Right (readMem64 cpu counterAddr)
    larlTarget :: Either String Word64
    larlTarget = do
      prog <- loadProc codeBase larlKernel
      maybe (Left "no theTarget") Right (entryAddr prog "theTarget")
    larlGot :: Either String Word64
    larlGot = fmap (`readReg` 5) (runEntry larlKernel "larlT" [])

-- ---------------------------------------------------------------------------
-- ELF writer/verifier checks.
-- ---------------------------------------------------------------------------

gElf :: [Check]
gElf =
  [ ("elf-roundtrip", verifyS390xExec imgBytes == Right img)
  , ("elf-entry", imgEntry img == codeBase + 0x1000)
  , ("elf-textbase", imgTextBase img == codeBase + 0x1000)
  , ("elf-text", imgText img == fibBytes)
  , ("elf-len", B.length imgBytes == s390xImageLen (length fibBytes))
  , ("elf-magic", take 4 (B.unpack (B.take 16 imgBytes))
      == [0x7F, 0x45, 0x4C, 0x46])
  , ("elf-class-data", B.index imgBytes 4 == 2 && B.index imgBytes 5 == 2)
  , ("elf-machine", B.index imgBytes 18 == 0 && B.index imgBytes 19 == 22)
  , ("elf-neg-truncated",
      verifyS390xExec (B.take 100 imgBytes) `failsWith` "too short")
  , ("elf-neg-magic",
      verifyS390xExec (0x00 `B.cons` B.drop 1 imgBytes) `failsWith` "magic")
  , ("elf-neg-class32",
      verifyS390xExec (patchAt 4 1 imgBytes) `failsWith` "ELFCLASS64")
  , ("elf-neg-le",
      verifyS390xExec (patchAt 5 1 imgBytes) `failsWith` "big-endian")
  , ("elf-neg-machine",
      verifyS390xExec (patchAt 19 40 imgBytes) `failsWith` "EM_S390")
  , ("elf-neg-entry-odd",
      verifyS390xExec (patchEntryOdd imgBytes) `failsWith` "misaligned")
  ]
  where
    fibBytes :: [Word8]
    fibBytes = case loadProc codeBase fibKernel of
      Right prog -> progBytes prog
      Left _ -> []
    imgBytes :: B.ByteString
    imgBytes = case emitS390xExec codeBase fibBytes of
      Right bs -> bs
      Left _ -> B.empty
    img :: S390xImage
    img = S390xImage (codeBase + 0x1000) (codeBase + 0x1000) fibBytes
    patchAt :: Int -> Word8 -> B.ByteString -> B.ByteString
    patchAt at v bs =
      B.concat [B.take at bs, B.singleton v, B.drop (at + 1) bs]
    -- Flip the entry low byte to an odd value (entry offset is 24).
    patchEntryOdd :: B.ByteString -> B.ByteString
    patchEntryOdd bs =
      let lo = B.index bs 31
          oddLo = if lo `mod` 2 == 0 then lo + 1 else lo
      in patchAt 31 oddLo bs

-- ---------------------------------------------------------------------------
-- Regression pins: whole-artifact bytes that must never silently change.
-- ---------------------------------------------------------------------------

gRegression :: [Check]
gRegression =
  [ ("regression-fib-len", fibLen == 80)
  , ("regression-fib-head",
      take 4 fibBytes == [0xA7, 0x2F, 0x00, 0x01])
  , ("regression-fib-tail",
      drop (fibLen - 2) fibBytes == [0x07, 0xFE])
  , ("regression-fib10", runR2 fibKernel "fib" [(2, 10)] == Right 55)
  , ("regression-tailsum100", runR2 tailSumKernel "tsum" [(2, 100)] == Right 5050)
  , ("regression-collatz27", runR2 collatzKernel "coll" [(2, 27)] == Right 111)
  , ("regression-tak-pin", hsTak 12 8 4 == 5)
  , ("regression-elf-head",
      B.unpack (B.take 24 elfHeadBytes)
        == [0x7F, 0x45, 0x4C, 0x46, 2, 2, 1, 0]
          ++ replicate 8 0
          ++ [0, 2, 0, 22, 0, 0, 0, 1])
  ]
  where
    fibBytes :: [Word8]
    fibBytes = case loadProc codeBase fibKernel of
      Right prog -> progBytes prog
      Left _ -> []
    fibLen :: Int
    fibLen = length fibBytes
    elfHeadBytes :: B.ByteString
    elfHeadBytes = case emitS390xExec codeBase fibBytes of
      Right bs -> bs
      Left _ -> B.empty

-- ---------------------------------------------------------------------------
-- Runner.
-- ---------------------------------------------------------------------------

allChecks :: [Check]
allChecks = concat
  [ gEncode, gMatConst, gNeg, gKernels, gElf, gRegression ]

main :: IO ()
main = do
  results <- mapM runOne allChecks
  let total = length results
      failed = length (filter not results)
  putStrLn ("s390x-ncg: " ++ show (total - failed) ++ "/" ++ show total ++ " passed")
  if failed /= 0
    then do
      hPutStrLn stderr ("s390x-ncg: " ++ show failed ++ " FAILURES")
      exitFailure
    else return ()
  where
    runOne :: Check -> IO Bool
    runOne (label, ok) = do
      putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
      return ok
