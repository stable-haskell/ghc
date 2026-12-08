{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Oracle suite for the pure-Haskell LLVM @.bc@ writer (Slice A1 Part 2).
--
-- Checks the bitstream container ('Bitstream') with spec-grounded
-- byte assertions plus an independent bit reader, then emits LLVM IR
-- modules covering the full Slice A1 instruction/type surface and
-- validates every emitted @.bc@ against four external oracles:
-- @llvm-bcanalyzer@, @llvm-dis@ 21, @opt -passes='verify,default<O2>'@,
-- @llvm-dis@ 16, and @clang -O2@ link/run tests with OS-specific
-- dead-strip flags (@-dead_strip@ on Mach-O, @--gc-sections@ on ELF).
-- (exit codes, stdout, and dead-stripping via @\/usr\/bin\/nm@).
-- Also asserts deterministic byte-identity and compact binary size.
--
-- Build and run (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -outputdir \/tmp\/wt-llvm-a1-build \\
--   -inative-hs\/llvm --make native-hs\/llvm\/LlvmBitcodeWriterCheck.hs \\
--   -o \/tmp\/wt-llvm-a1-build\/check && \/tmp\/wt-llvm-a1-build\/check
-- @
module Main (main) where

import Bitstream
import LlvmBitcodeAst
import LlvmBitcodeWriter

import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.List (isInfixOf, isPrefixOf)
import Data.Word (Word64)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath (takeFileName, (</>))
import System.Info (os)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

-- ---------------------------------------------------------------------------
-- * Harness
-- ---------------------------------------------------------------------------

-- | A named check returning success.
type Check = (String, IO Bool)

runCheck :: Check -> IO Bool
runCheck (name, act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

require :: String -> Bool -> IO Bool
require _ True = return True
require ctx False = do
  hPutStrLn stderr ("check failed: " ++ ctx)
  return False

-- ---------------------------------------------------------------------------
-- * Independent bit reader (LSB-first, per the bitstream format)
-- ---------------------------------------------------------------------------

-- | Read @w@ bits LSB-first starting at bit @p@.
readBits :: ByteString -> Int -> Int -> (Word64, Int)
readBits bs p w = (go 0 0, p + w)
  where
    go acc i
      | i >= w    = acc
      | otherwise =
          let byte = BS.index bs ((p + i) `div` 8)
              bit = (fromIntegral byte `shiftR` ((p + i) `mod` 8)) .&. (1 :: Word64)
          in go (acc .|. (bit `shiftL` i)) (i + 1)

-- | Read a @w@-bit-group VBR integer.
readVBR :: ByteString -> Int -> Int -> (Word64, Int)
readVBR bs = go 0 0
  where
    go acc sh p w =
      let (g, p') = readBits bs p w
          acc' = acc .|. ((g .&. ((1 `shiftL` (w - 1)) - 1)) `shiftL` sh)
      in if (g `shiftR` (w - 1)) .&. 1 == 1
         then go acc' (sh + w - 1) p' w
         else (acc', p')

-- | Bit length of the encoding.
encLen :: ByteString -> Int
encLen bs = BS.length bs * 8

-- ---------------------------------------------------------------------------
-- * Bitstream unit checks
-- ---------------------------------------------------------------------------

bitChecks :: [Check]
bitChecks =
  [ ("emitBits packs LSB-first", return (and
      [ runBW (emitBits 0xAB 8) == BS.pack [0xAB]
      , runBW (emitBits 0x1234 16) == BS.pack [0x34, 0x12]
      , runBW (emitBits 3 2 >> emitBits 1 8) == BS.pack [0x07, 0x00]
      , runBW (emitBits 0 0) == BS.empty
      ]))
  , ("emitVBR byte shapes", return (and
      [ runBW (emitVBR 13 8) == BS.pack [0x0D]
      , runBW (emitVBR 300 8) == BS.pack [0xAC, 0x02]
      , runBW (emitVBR 2 4) == BS.pack [0x02]
      ]))
  , ("emitVBR round-trips", return (all roundTrip
      [0, 1, 31, 32, 127, 128, 300, 16383, 16384
      , 0xFFFFFFFF, 0xFFFFFFFFFFFFFFFF]))
  , ("emitChar6 codes", return (and
      [ encChar6 'a' == 0, encChar6 'm' == 12, encChar6 'z' == 25
      , encChar6 'A' == 26, encChar6 'Z' == 51
      , encChar6 '0' == 52, encChar6 '9' == 61
      , encChar6 '.' == 62, encChar6 '_' == 63
      ]))
  , ("emitBlob layout", return (and
      [ runBW (emitBlob (BS.pack [0x68, 0x69]))
          == BS.pack [0x02, 0x00, 0x00, 0x00, 0x68, 0x69, 0x00, 0x00]
      , runBW (emitBlob BS.empty) == BS.pack [0x00, 0x00, 0x00, 0x00]
      ]))
  , ("nested blocks close exactly", return nestedBlocksOk)
  , ("defineAbbrev and emitAbbrev round-trip", return abbrevRoundTrip)
  ]
  where
    roundTrip v =
      let bs = runBW (emitVBR v 8)
          (back, pos) = readVBR bs 0 8
      in back == v && pos == encLen bs
    encChar6 c =
      let (v, _) = readBits (runBW (emitChar6 c)) 0 6
      in v

-- | Nested blocks: outer 8 holds a record, inner block 17 with two
-- records, then a trailing record. Verifies ENTER ids, widths, NumWords
-- agreement and exact END placement with the independent reader.
nestedBlocksOk :: Bool
nestedBlocksOk =
  let bs = runBW $ do
        emitMagic
        enterBlock 8 2
        emitUnabbrev 1 [2]
        enterBlock 17 2
        emitUnabbrev 1 [2]
        emitUnabbrev 7 [32]
        exitBlock
        emitUnabbrev 2 [1, 2, 3]
        exitBlock
      -- outer content: 20 + 76 (inner ENTER: 14 bits, pad to
      -- 32, NumWords) + 64 (inner content) + 32 (trailing) + 32
      -- (END: 2 bits, pad to 32) = 224 bits (7 words); the 20-bit
      -- record misaligns the inner ENTER so its NumWords word lands
      -- at bit 160, not 128. Total = magic(4) + hdr(8) + 28 = 40.
      lenOk = BS.length bs == 40
  in lenOk && walkTop bs 32
  where
    walkTop bs pos =
      let (code, p1) = readBits bs pos 2
          (bid, p2) = readVBR bs p1 8
          (nw, p3) = readVBR bs p2 4
          p4 = pad32 p3
          (nwords, p5) = readBits bs p4 32
      in code == 1 && bid == 8 && nw == 2 && nwords == 7
         && walkInner bs p5 (p5 + fromIntegral nwords * 32)
    walkInner bs pos end =
      -- record [1,2]: 2+6+6+6 = 20 bits
      let (cd1, p1) = readBits bs pos 2
          (r1, p2) = readVBR bs p1 6
          (n1, p3) = readVBR bs p2 6
          (o1, p4) = readVBR bs p3 6
          -- inner ENTER: 2 + vbr8(17) + vbr4(2) + align + nwords
          (ce, p5) = readBits bs p4 2
          (bide, p6) = readVBR bs p5 8
          (nwe, p7) = readVBR bs p6 4
          p8 = pad32 p7
          (nwde, p9) = readBits bs p8 32
          innerEnd = p9 + fromIntegral nwde * 32
          -- inner records: [1,2] (20 bits) then [7,1,32] (26 bits)
          (ci1, q1) = readBits bs p9 2
          (ri1, q2) = readVBR bs q1 6
          (ni1, q3) = readVBR bs q2 6
          (oi1, q4) = readVBR bs q3 6
          (ci2, q5) = readBits bs q4 2
          (ri2, q6) = readVBR bs q5 6
          (ni2, q7) = readVBR bs q6 6
          (oi2, q8) = readVBR bs q7 6
          -- END_BLOCK of inner, then trailing [2,3,1,2,3], then outer END
          (cend, q9) = readBits bs q8 2
          q10 = pad32 q9
          (ct, r1') = readBits bs q10 2
          (rt, r2) = readVBR bs r1' 6
          (nt, r3) = readVBR bs r2 6
          (ot1, r4) = readVBR bs r3 6
          (ot2, r5) = readVBR bs r4 6
          (ot3, r6) = readVBR bs r5 6
          (cend2, r7) = readBits bs r6 2
          r8 = pad32 r7
      in cd1 == 3 && r1 == 1 && n1 == 1 && o1 == 2
         && ce == 1 && bide == 17 && nwe == 2 && nwde == 2
         && ci1 == 3 && ri1 == 1 && ni1 == 1 && oi1 == 2
         && ci2 == 3 && ri2 == 7 && ni2 == 1 && oi2 == 32
         && cend == 0 && q10 == innerEnd
         && ct == 3 && rt == 2 && nt == 3
         && ot1 == 1 && ot2 == 2 && ot3 == 3
         && cend2 == 0 && r8 == end
    pad32 p = (p + 31) `div` 32 * 32

-- | Abbreviations with every operand kind, decoded by the independent
-- reader: @[OpLit 11, OpFixed 3]@ then @[OpLit 1, OpBlob]@.
abbrevRoundTrip :: Bool
abbrevRoundTrip =
  let bs = runBW $ do
        enterBlock 12 4
        aid <- defineAbbrev [OpLit 11, OpFixed 3]
        emitAbbrev aid [AVWord 5]
        bid <- defineAbbrev [OpLit 1, OpBlob]
        emitAbbrev bid [AVBlob (BS.pack [0xAA, 0xBB, 0xCC])]
        exitBlock
      -- DEFINE_ABBREV: id(4b)=2, nops vbr5=2,
      --   lit: isbit + vbr8(11), fixed: isbit + enc(001) + vbr5(3)
      --   = 4+5+(1+8)+(1+3+5) = 27 bits
      -- emitAbbrev 4: id(4b)=4 + fixed3(5) = 7 bits -> 34 bits total
      -- DEFINE_ABBREV 2: 4+5+(1+8)+(1+3) = 22 bits; emitAbbrev 5:
      --   id(4b)=5, blob: vbr6(3) + align + 3 bytes + pad = 6+26+32 = 64
      -- total: 27 + 7 + 22 + 4 (id) + 6 (vbr6) = 66 bits -> align 96
      -- + 32 (bytes) = 128 bits, +2 END -> 130 -> pad 160 bits (5 words)
      -- total = hdr(8) + 20 = 28 bytes
      lenOk = BS.length bs == 28
  -- Skip the 8-byte ENTER_SUBBLOCK header: abbreviations start at bit 64.
  in lenOk && decode (BS.drop 8 bs)
  where
    decode bs =
      let (ce, p1) = readBits bs 0 4
          (nops, p2) = readVBR bs p1 5
          (is1, p3) = readBits bs p2 1
          (lit, p4) = readVBR bs p3 8
          (is2, p5) = readBits bs p4 1
          (enc, p6) = readBits bs p5 3
          (wid, p7) = readVBR bs p6 5
          (aid, p8) = readBits bs p7 4
          (fx, _) = readBits bs p8 3
      in ce == 2 && nops == 2 && is1 == 1 && lit == 11
         && is2 == 0 && enc == 1 && wid == 3
         && aid == 4 && fx == 5

-- ---------------------------------------------------------------------------
-- * IR modules under test
-- ---------------------------------------------------------------------------

i1, i8, i32, i64 :: LlvmType
i1 = TyInt 1
i8 = TyInt 8
i32 = TyInt 32
i64 = TyInt 64

dbl, flt, ptr :: LlvmType
dbl = TyDouble
flt = TyFloat
ptr = TyPtr

c1, c32, c64 :: Integer -> LlvmValue
c1 n = ValConst (ConstInt i1 n)
c32 n = ValConst (ConstInt i32 n)
c64 n = ValConst (ConstInt i64 n)

dc :: Double -> LlvmValue
dc n = ValConst (ConstDouble n)

strBytes :: String -> ByteString
strBytes s = BS.pack (map (fromIntegral . fromEnum) s)

-- | A defined function with default linkage/visibility.
funcDef :: String -> CallConv -> LlvmType -> [(LlvmType, [LlvmAttr])]
        -> [LlvmAttr] -> [LlvmBlock] -> LlvmFunc
funcDef name cc ret params attrs body = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = cc
  , funRetType = ret
  , funParams = params
  , funRetAttrs = []
  , funAttrs = attrs
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just body
  }

-- | An external declaration.
funcDecl :: String -> LlvmType -> LlvmFunc
funcDecl name (TyFun ret ps _) = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = ret
  , funParams = zip ps (repeat [])
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Nothing
  }
funcDecl _ _ = error "funcDecl: not a function type"

ftSadd, ftCtlz, ftMemcpy :: LlvmType
ftSadd = TyFun (TyStruct False [i64, i1]) [i64, i64] False
ftCtlz = TyFun i64 [i64, i1] False
ftMemcpy = TyFun TyVoid [ptr, ptr, i64, i1] False

-- | Coverage module: every type, linkage, CC and instruction surface.
modA :: LlvmModule
modA = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = "cov"
  , modGlobals =
      [ LlvmGlobal "ext_global" LExternal VDefault False i32
          Nothing Nothing Nothing UANone []
      , LlvmGlobal "internal_counter" LInternal VDefault False i64
          (Just (ConstInt i64 0)) Nothing (Just 8) UANone []
      , LlvmGlobal "private_blob" LPrivate VDefault True (TyArray 16 i8)
          (Just (ConstArray (replicate 16 (ConstInt i8 0))))
          (Just "__DATA,__data") (Just 16) UANone []
      , LlvmGlobal "weak_str" LWeakOdr VDefault True (TyArray 6 i8)
          (Just (ConstCString (strBytes "hello"))) Nothing Nothing UANone []
      , LlvmGlobal "struct_init" LInternal VDefault True struct3366
          (Just (ConstStruct [ConstInt i64 1, ConstInt i64 2
                             , ConstDouble 3.0]))
          Nothing (Just 8) UANone []
      , LlvmGlobal "array_init" LInternal VDefault True (TyArray 4 i32)
          (Just (ConstArray (map (ConstInt i32) [1, 2, 3, 4])))
          Nothing (Just 16) UANone []
      ]
  , modAliases =
      [ LlvmAlias "counter_alias" LInternal VDefault i64
          "internal_counter" UANone
      ]
  , modFuncs =
      [ funcDecl "llvm.memcpy.p0.p0.i64" ftMemcpy
      , funcDecl "llvm.ctlz.i64" ftCtlz
      , funcDecl "llvm.sadd.with.overflow.i64" ftSadd
      , fArith, fLoop, fFwdUse, fSwitch, fMemops, fAtomics, fMulti, fVec
      , fFast, fCaller, fGhc, fTail, fMemset, fWeak, fPriv
      ]
  , modThinLtoSummary = False
  }
  where
    struct3366 = TyStruct False [i64, i64, dbl]

-- | ALU, FP, casts, comparisons and select.
fArith :: LlvmFunc
fArith = funcDef "arith" CCC i64
  [(i64, []), (i64, []), (dbl, []), (dbl, [])] [ANounwind, AUwtable 2]
  [LlvmBlock "entry"
    [ IBinop BAdd [NoSignedWrap] i64 (ValArg 0) (ValArg 1)
    , IBinop BSub [] i64 (ValTmp 0) (c64 1)
    , IBinop BMul [NoUnsignedWrap] i64 (ValTmp 1) (ValTmp 0)
    , IBinop BUDiv [] i64 (ValTmp 2) (c64 7)
    , IBinop BSRem [] i64 (ValTmp 3) (ValTmp 0)
    , IBinop BShl [NoUnsignedWrap, NoSignedWrap] i64 (ValTmp 4) (c64 2)
    , IBinop BAShr [Exact] i64 (ValTmp 5) (c64 1)
    , IBinop BAnd [] i64 (ValTmp 6) (c64 255)
    , IBinop BOr [] i64 (ValTmp 7) (ValTmp 1)
    , IBinop BXor [] i64 (ValTmp 8) (ValTmp 0)
    , IBinop BFAdd [] dbl (ValArg 2) (ValArg 3)
    , IBinop BFMul [] dbl (ValTmp 10) (dc 2.0)
    , IBinop BFDiv [] dbl (ValTmp 11) (ValArg 2)
    , IBinop BFRem [] dbl (ValTmp 12) (dc 1.5)
    , IBinop BFSub [] dbl (ValTmp 13) (ValArg 3)
    , IFNeg dbl (ValTmp 14)
    , ICast CSIToFP (ValTmp 9) dbl
    , ICast CFPToSI (ValTmp 15) i64
    , ICast CTrunc (ValTmp 17) i32
    , ICast CZExt (ValTmp 18) i64
    , ICast CBitCast (ValTmp 19) dbl
    , ICast CFPToUI (ValTmp 20) i32
    , ICast CUIToFP (ValTmp 21) flt
    , ICast CFPExt (ValTmp 22) dbl
    , ICast CFPTrunc (ValTmp 23) flt
    , ICast CPtrToInt (ValGlobal "ext_global") i64
    , ICast CIntToPtr (c64 0) ptr
    , ICmp ICmpEq i64 (ValTmp 9) (ValTmp 19)
    , ICmp ICmpSgt i64 (ValTmp 9) (ValTmp 19)
    , ICmp ICmpUlt i64 (ValTmp 9) (ValTmp 19)
    , FCmp FCmpOeq dbl (ValTmp 15) (ValTmp 20)
    , FCmp FCmpUne dbl (ValTmp 15) (ValTmp 20)
    , FCmp FCmpOrd dbl (ValTmp 15) (ValTmp 20)
    , ISelect i64 (ValTmp 28) (ValTmp 2) (ValTmp 1)
    , IRet (Just (i64, ValTmp 33))
    ]]

-- | Forward reference through a result-type-dependent operand: the
-- @use@ block is laid out before its dominator @pre@, so the
-- 'IAtomicRMW' value operand (@ValTmp 1@) is defined in a later
-- basic block. The writer must resolve it from the pre-populated
-- whole-body map instead of throwing @forward reference in type
-- collection@ (the @llvm-phaseb-main@ failure class: a back-edge-style
-- forward reference through type collection, as also exercised by
-- 'fLoop' for the ascribed-operand position).
fFwdUse :: LlvmFunc
fFwdUse = funcDef "fwduse" CCC i64 [(ptr, []), (i64, [])] [ANounwind]
  [ LlvmBlock "entry" [IBr "pre"]
  , LlvmBlock "use"
    [ IAtomicRMW RMWAdd (ValArg 0) (ValTmp 1) AOSeqCst SyncSystem
        False (Just 8)
    , IRet (Just (i64, ValTmp 0))
    ]
  , LlvmBlock "pre"
    [ IBinop BAdd [] i64 (ValArg 1) (c64 1)
    , IBr "use"
    ]
  ]

-- | Loop with forward phi back-edge references.
fLoop :: LlvmFunc
fLoop = funcDef "loop" CCC i64 [(i64, [])] [ANounwind]
  [ LlvmBlock "entry" [IBr "loop"]
  , LlvmBlock "loop"
    [ IPhi i64 [(c64 0, "entry"), (ValTmp 2, "loop")]
    , IPhi i64 [(c64 0, "entry"), (ValTmp 3, "loop")]
    , IBinop BAdd [] i64 (ValTmp 0) (ValTmp 1)
    , IBinop BAdd [] i64 (ValTmp 1) (c64 1)
    , ICmp ICmpUlt i64 (ValTmp 3) (ValArg 0)
    , ICondBr (ValTmp 4) "loop" "exit"
    ]
  , LlvmBlock "exit" [IRet (Just (i64, ValTmp 2))]
  ]

-- | Switch with three cases and a default.
fSwitch :: LlvmFunc
fSwitch = funcDef "switchf" CCC i32 [(i32, [])] [ANounwind]
  [ LlvmBlock "entry"
    [ ISwitch i32 (ValArg 0) "default"
      [(ConstInt i32 1, "one"), (ConstInt i32 2, "two")
      , (ConstInt i32 3, "three")]
    ]
  , LlvmBlock "one" [IRet (Just (i32, c32 10))]
  , LlvmBlock "two" [IRet (Just (i32, c32 20))]
  , LlvmBlock "three" [IRet (Just (i32, c32 30))]
  , LlvmBlock "default" [IRet (Just (i32, c32 0))]
  ]

-- | GEP, alloca, aligned/volatile loads and stores.
fMemops :: LlvmFunc
fMemops = funcDef "memops" CCC i64 [(ptr, [ANonNull]), (i64, [])] [ANounwind]
  [LlvmBlock "entry"
    [ IGetElementPtr True (TyArray 100 i64) (ValArg 0) [c64 0, ValArg 1]
    , ILoad i64 (ValTmp 0) (Just 8) False
    , ILoad i64 (ValTmp 0) (Just 8) True
    , IStore (ValTmp 1) (ValTmp 0) (Just 8) False
    , IStore (ValTmp 2) (ValTmp 0) (Just 16) True
    , IAlloca i64 (c64 1) (Just 8)
    , IStore (ValTmp 2) (ValTmp 3) (Just 8) False
    , ILoad i64 (ValTmp 3) (Just 8) False
    , IRet (Just (i64, ValTmp 4))
    ]]

-- | Atomic load/store, fences, cmpxchg and atomicrmw.
fAtomics :: LlvmFunc
fAtomics = funcDef "atomics" CCC i64 [(ptr, [])] [ANounwind]
  [LlvmBlock "entry"
    [ ILoadAtomic i64 (ValArg 0) 8 AOSeqCst SyncSystem
    , IStoreAtomic (ValTmp 0) (ValArg 0) 8 AOSeqCst SyncSystem
    , IFence AOSeqCst SyncSystem
    , IFence AOAcquire SyncSingleThread
    , ICmpXchg True (ValArg 0) (ValTmp 0) (c64 0)
        AOSeqCst AOMonotonic SyncSingleThread (Just 8)
    , IExtractValue (ValTmp 1) [0]
    , IAtomicRMW RMWAdd (ValArg 0) (ValTmp 2)
        AOSeqCst SyncSystem True (Just 8)
    , IRet (Just (i64, ValTmp 3))
    ]]

-- | Multi-value struct returns with extract/insertvalue.
fMulti :: LlvmFunc
fMulti = funcDef "multi" CCC structTy [(i64, [])] [ANounwind]
  [LlvmBlock "entry"
    [ ICall TailNone CCC ftSadd (ValGlobal "llvm.sadd.with.overflow.i64")
        [ValArg 0, c64 10] []
    , IExtractValue (ValTmp 0) [0]
    , IExtractValue (ValTmp 0) [1]
    , ILoad structTy (ValGlobal "struct_init") Nothing False
    , IInsertValue (ValTmp 3) (ValTmp 1) [0]
    , ICast CZExt (ValTmp 2) i64
    , IInsertValue (ValTmp 4) (ValTmp 5) [1]
    , IRet (Just (structTy, ValTmp 6))
    ]]
  where
    structTy = TyStruct False [i64, i64, dbl]

-- | Vector extract/insert/shuffle.
fVec :: LlvmFunc
fVec = funcDef "vec" CCC vec4 [(vec4, []), (i32, [])] [ANounwind]
  [LlvmBlock "entry"
    [ IExtractElement (ValArg 0) (c32 0)
    , IBinop BAdd [] i32 (ValTmp 0) (ValArg 1)
    , IInsertElement (ValArg 0) (ValTmp 1) (c32 2)
    , IShuffleVector (ValTmp 2) (ValArg 0) mask
    , IRet (Just (vec4, ValTmp 3))
    ]]
  where
    vec4 = TyVector 4 i32
    mask = ValConst (ConstVector
      [ConstInt i32 3, ConstInt i32 2, ConstInt i32 1, ConstInt i32 0])

-- | fastcc helper in a MachO text section.
fFast :: LlvmFunc
fFast = (funcDef "f8a" CCFast i64 [(i64, [])] [ANounwind]
  [LlvmBlock "entry"
    [ IBinop BAdd [] i64 (ValArg 0) (c64 1)
    , IRet (Just (i64, ValTmp 0))
    ]])
  { funLinkage = LInternal
  , funSection = Just "__TEXT,__text"
  , funAlign = Just 16
  }

-- | Caller exercising tail calls, prefix data and the ctlz intrinsic.
fCaller :: LlvmFunc
fCaller = (funcDef "f8c" CCC i64 [(i64, [])] [ANounwind]
  [LlvmBlock "entry"
    [ ICall TailCall CCFast (TyFun i64 [i64] False) (ValGlobal "f8a")
        [ValArg 0] []
    , ICall TailNone CCC ftCtlz (ValGlobal "llvm.ctlz.i64")
        [ValTmp 0, c1 0] []
    , IRet (Just (i64, ValTmp 1))
    ]])
  { funPrefixData = Just (i64, ConstInt i64 57005) }

-- | ghccc self tail-jump with six register parameters.
fGhc :: LlvmFunc
fGhc = funcDef "f8g" CCGhc i64 (map (, []) (replicate 6 i64)) [ANounwind]
  [ LlvmBlock "entry"
    [ ICmp ICmpEq i64 (ValArg 0) (c64 0)
    , ICondBr (ValTmp 0) "yes" "no"
    ]
  , LlvmBlock "yes" [IRet (Just (i64, ValArg 1))]
  , LlvmBlock "no"
    [ IBinop BSub [] i64 (ValArg 0) (c64 1)
    , ICall TailMustTail CCGhc ftG (ValGlobal "f8g")
        [ValTmp 1, ValArg 1, ValArg 2, ValArg 3, ValArg 4, ValArg 5] []
    , IRet (Just (i64, ValTmp 2))
    ]
  ]
  where
    ftG = TyFun i64 (replicate 6 i64) False

-- | tailcc leaf.
fTail :: LlvmFunc
fTail = funcDef "f8t" CCTail i32 [(i32, [])] [ANounwind]
  [LlvmBlock "entry" [IRet (Just (i32, ValArg 0))]]

-- | Void function: memcpy call plus an unreachable block.
fMemset :: LlvmFunc
fMemset = funcDef "f8mem" CCC TyVoid [(ptr, []), (ptr, [])] [ANounwind]
  [ LlvmBlock "entry"
    [ IAlloca i64 (c64 1) (Just 8)
    , ICall TailNone CCC ftMemcpy (ValGlobal "llvm.memcpy.p0.p0.i64")
        [ValTmp 0, ValArg 0, c64 8, c1 0] []
    , IRet Nothing
    ]
  , LlvmBlock "dead" [IUnreachable]
  ]

-- | weak_odr and private helpers.
fWeak :: LlvmFunc
fWeak = (funcDef "fweak" CCC i32 [(i32, [])] [ANounwind]
  [LlvmBlock "entry" [IRet (Just (i32, ValArg 0))]])
  { funLinkage = LWeakOdr }

fPriv :: LlvmFunc
fPriv = (funcDef "fpriv" CCC i64 [(i64, [])] [ANounwind]
  [LlvmBlock "entry"
    [ IBinop BMul [] i64 (ValArg 0) (c64 3)
    , IRet (Just (i64, ValTmp 0))
    ]])
  { funLinkage = LPrivate }

-- ---------------------------------------------------------------------------
-- * Executable test modules
-- ---------------------------------------------------------------------------

-- | Exit-code test with an unreferenced external helper for dead-strip.
modB :: LlvmModule
modB = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = "exit42"
  , modGlobals = []
  , modAliases = []
  , modFuncs =
      [ funcDef "dead_helper" CCC i32 [] []
          [LlvmBlock "entry" [IRet (Just (i32, c32 0))]]
      , funcDef "main" CCC i32 [] []
          [LlvmBlock "entry" [IRet (Just (i32, c32 42))]]
      ]
  , modThinLtoSummary = False
  }

-- | Stdout test via @puts@.
modC :: LlvmModule
modC = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = "hello"
  , modGlobals =
      [ LlvmGlobal "msg" LPrivate VDefault True (TyArray 16 i8)
          (Just (ConstCString (strBytes "llvm-bitcode-ok")))
          Nothing Nothing UAGlobal []
      ]
  , modAliases = []
  , modFuncs =
      [ funcDecl "puts" (TyFun i32 [ptr] False)
      , funcDef "main" CCC i32 [] []
          [LlvmBlock "entry"
            [ IGetElementPtr True (TyArray 16 i8) (ValGlobal "msg")
                [c64 0, c64 0]
            , ICall TailNone CCC (TyFun i32 [ptr] False)
                (ValGlobal "puts") [ValTmp 0] []
            , IRet (Just (i32, c32 0))
            ]]
      ]
  , modThinLtoSummary = False
  }

-- | ghccc mutual musttail state machine: ping/pong count up to 7,
-- accumulating the triangular sum 0+1+...+6 = 21.
modD :: LlvmModule
modD = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = "state"
  , modGlobals = []
  , modAliases = []
  , modFuncs = [ping, pong, mainD]
  , modThinLtoSummary = False
  }
  where
    six = replicate 6 i64
    ftS = TyFun i64 six False
    ping = (funcDef "ping" CCGhc i64 (map (, []) six) [ANounwind]
      [ LlvmBlock "entry"
        [ ICmp ICmpEq i64 (ValArg 0) (c64 7)
        , ICondBr (ValTmp 0) "yes" "no"
        ]
      , LlvmBlock "yes" [IRet (Just (i64, ValArg 1))]
      , LlvmBlock "no"
        [ IBinop BAdd [] i64 (ValArg 0) (c64 1)
        , IBinop BAdd [] i64 (ValArg 1) (ValArg 0)
        , ICall TailMustTail CCGhc ftS (ValGlobal "pong")
            [ValTmp 1, ValTmp 2, ValArg 2, ValArg 3, ValArg 4, ValArg 5] []
        , IRet (Just (i64, ValTmp 3))
        ]
      ])
      { funLinkage = LInternal }
    pong = (funcDef "pong" CCGhc i64 (map (, []) six) [ANounwind]
      [ LlvmBlock "entry"
        [ ICmp ICmpEq i64 (ValArg 0) (c64 7)
        , ICondBr (ValTmp 0) "yes" "no"
        ]
      , LlvmBlock "yes" [IRet (Just (i64, ValArg 1))]
      , LlvmBlock "no"
        [ IBinop BAdd [] i64 (ValArg 0) (c64 1)
        , IBinop BAdd [] i64 (ValArg 1) (ValArg 0)
        , ICall TailMustTail CCGhc ftS (ValGlobal "ping")
            [ValTmp 1, ValTmp 2, ValArg 2, ValArg 3, ValArg 4, ValArg 5] []
        , IRet (Just (i64, ValTmp 3))
        ]
      ])
      { funLinkage = LInternal }
    mainD = funcDef "main" CCC i32 [] []
      [LlvmBlock "entry"
        [ ICall TailNone CCGhc ftS (ValGlobal "ping")
            [c64 0, c64 0, c64 0, c64 0, c64 0, c64 0] []
        , ICast CTrunc (ValTmp 0) i32
        , IRet (Just (i32, ValTmp 1))
        ]]

-- | ThinLTO summary module: a global with an initializer referencing
-- another global, an alias, and a caller/callee pair so the summary
-- reference lists are non-trivial.
modE :: LlvmModule
modE = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = "thinlto"
  , modGlobals =
      [ LlvmGlobal "e_counter" LInternal VDefault False i64
          (Just (ConstInt i64 0)) Nothing (Just 8) UANone []
      , LlvmGlobal "e_seed" LInternal VDefault True i64
          (Just (ConstAdd
                  (ConstPtrToInt i64 (ConstGlobalAddr "e_counter"))
                  (ConstInt i64 7)))
          Nothing (Just 8) UANone []
      ]
  , modAliases =
      [ LlvmAlias "e_counter_alias" LInternal VDefault i64
          "e_counter" UANone
      ]
  , modFuncs =
      [ funcDef "e_add" CCC i64 [(i64, [])] []
          [LlvmBlock "entry"
            [ IBinop BAdd [] i64 (ValArg 0) (c64 1)
            , IRet (Just (i64, ValTmp 0))
            ]]
      , funcDef "main" CCC i32 [] []
          [LlvmBlock "entry"
            [ ICall TailNone CCC (TyFun i64 [i64] False)
                (ValGlobal "e_add") [c64 41] []
            , ICast CTrunc (ValTmp 0) i32
            , IRet (Just (i32, ValTmp 1))
            ]]
      ]
  , modThinLtoSummary = True
  }

-- ---------------------------------------------------------------------------
-- * External oracles and entry point
-- ---------------------------------------------------------------------------

-- | All oracle artifacts stay outside the worktree.
tmpRoot :: FilePath
tmpRoot = "/tmp/wt-llvm-a1-oracle"

-- Note [LLVM tool discovery]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Tool binaries resolve in priority order: the @*_BIN@ env entry wins, then
-- the pinned @/nix/store@ toolchain (exact versioned pin, checked with
-- 'doesFileExist'), then @PATH@ via 'findExecutable', then a non-store
-- system fallback (e.g. @/usr/bin/clang@, also existence-checked), else
-- @Nothing@ (clean @SKIP ... (tool absent)@). Store pins resolve BEFORE
-- @PATH@ so a stray LLVM 21 on @PATH@ can never hijack the pinned LLVM 16
-- oracle (task-87514); non-store system defaults such as @/usr/bin/clang@
-- and @/usr/bin/nm@ resolve AFTER @PATH@ so a Nix toolchain wins, and
-- Linux runners without the macOS store hash fall through to @PATH@
-- cleanly. A missing tool is never invoked (no @posix_spawnp: does not
-- exist@ crash). This is the shared contract; every LLVM check below and
-- in the sibling check modules implements the same order.
pinnedLLVM21Dir :: FilePath
pinnedLLVM21Dir = "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"

pinnedLLVM16Dir :: FilePath
pinnedLLVM16Dir = "/nix/store/1hy3d8aydg0cvzzi8yvj976p7j9cbxpm-llvm-16.0.6/bin"

-- | 'resolveBinIn envVar tool pinnedDir': env dir first (when the tool
-- exists there), then the pinned store dir, then @PATH@. Never a missing
-- path. Pinned-before-@PATH@ keeps a stray LLVM 21 on @PATH@ from
-- hijacking the pinned LLVM 16 oracle (task-87514).
resolveBinIn :: String -> String -> FilePath -> IO (Maybe FilePath)
resolveBinIn envVar tool pinnedDir = do
  mEnv <- lookupEnv envVar
  case mEnv of
    Just dir | not (null dir) -> do
      ok <- doesFileExist (dir </> tool)
      if ok then return (Just (dir </> tool)) else checkPinned
    _ -> checkPinned
  where
    checkPinned = do
      let cand = pinnedDir </> tool
      ok <- doesFileExist cand
      if ok then return (Just cand) else findExecutable tool

-- | 'resolveToolFile envVar pinnedFile': env file first, then the pinned
-- file when it is a @/nix/store@ pin and exists, then @PATH@ by basename,
-- then a non-store system fallback (only when it exists). Never a missing
-- path. System defaults such as @/usr/bin/clang@ and @/usr/bin/nm@
-- resolve AFTER @PATH@ so a Nix toolchain wins.
resolveToolFile :: String -> FilePath -> IO (Maybe FilePath)
resolveToolFile envVar pinned = do
  mEnv <- lookupEnv envVar
  case mEnv of
    Just p | not (null p) -> do
      ok <- doesFileExist p
      if ok then return (Just p) else checkPinned
    _ -> checkPinned
  where
    isStore = "/nix/store/" `isPrefixOf` pinned
    checkPinned
      | isStore = do
          ok <- doesFileExist pinned
          if ok then return (Just pinned) else checkPath
      | otherwise = checkPath
    checkPath = do
      mFound <- findExecutable (takeFileName pinned)
      case mFound of
        Just p -> return (Just p)
        Nothing
          | isStore -> return Nothing
          | otherwise -> do
              ok <- doesFileExist pinned
              return (if ok then Just pinned else Nothing)

-- | External oracle binaries; 'Nothing' means the tool is absent and its
-- legs SKIP instead of failing.
data ExtTools = ExtTools
  { extBcanalyzer21 :: !(Maybe FilePath)
  , extDis21 :: !(Maybe FilePath)
  , extOpt21 :: !(Maybe FilePath)
  , extDis16 :: !(Maybe FilePath)
  }

-- | Run an external tool, reporting its stderr on failure. Exception-safe:
-- a vanished binary reports failure instead of crashing the harness with
-- @posix_spawnp: does not exist@.
runTool :: String -> [String] -> IO Bool
runTool cmd args = do
  r <- try (readProcessWithExitCode cmd args "")
    :: IO (Either SomeException (ExitCode, String, String))
  case r of
    Right (ExitSuccess, _, _) -> return True
    Right (ExitFailure n, _, err) -> do
      hPutStrLn stderr ("FAILED: " ++ unwords (cmd : args)
        ++ " (exit " ++ show n ++ ")\n" ++ err)
      return False
    Left e -> do
      hPutStrLn stderr ("FAILED: " ++ unwords (cmd : args)
        ++ "\n" ++ show e)
      return False

-- | Report a named sub-result in @PASS/FAIL@ form.
report :: String -> Bool -> IO Bool
report name ok = do
  ok' <- require name ok
  putStrLn ((if ok' then "PASS " else "FAIL ") ++ name)
  return ok'

-- | Report an external leg: @SKIP@ when the tool is absent (never a
-- failure), @PASS\/FAIL@ otherwise.
extLeg :: String -> Maybe FilePath -> [String] -> IO Bool
extLeg name Nothing _ = do
  putStrLn ("SKIP " ++ name ++ " (tool absent)")
  return True
extLeg name (Just bin) args = report name =<< runTool bin args

-- | Full oracle battery for one emitted module: byte determinism,
-- LLVM 21 @llvm-bcanalyzer@, @llvm-dis@ and
-- @opt -passes='verify,default\<O2\>'@, LLVM 16 @llvm-dis@, and a
-- compact-binary assertion against the LLVM 21 disassembly.
checkModule :: ExtTools -> String -> LlvmModule -> Bool -> IO Bool
checkModule tools name m wantCompact = do
  let bc = tmpRoot ++ "/" ++ name ++ ".bc"
      ll21 = tmpRoot ++ "/" ++ name ++ "-21.ll"
      ll16 = tmpRoot ++ "/" ++ name ++ "-16.ll"
      optBc = tmpRoot ++ "/" ++ name ++ "-opt.bc"
  writeBitcodeFile bc m
  fileBs <- BS.readFile bc
  det <- report (name ++ " deterministic")
    (fileBs == encodeModule m)
  ban <- extLeg (name ++ " bcanalyzer-21") (extBcanalyzer21 tools) [bc]
  dis21 <- extLeg (name ++ " llvm-dis-21") (extDis21 tools) ["-o", ll21, bc]
  optOk <- extLeg (name ++ " opt-verify-O2") (extOpt21 tools)
    ["-passes=verify,default<O2>", "-o", optBc, bc]
  dis16 <- extLeg (name ++ " llvm-dis-16") (extDis16 tools) ["-o", ll16, bc]
  -- Compactness is only meaningful for substantive modules: even
  -- @llvm-as@ emits 4-5x the textual size on tiny modules (fixed
  -- container overhead: ident, strtab, metadata-kind boilerplate).
  sizeOk <- if not wantCompact
    then return True
    else do
      llBs <- BS.readFile ll21
      report (name ++ " binary<textual")
        (BS.length fileBs < BS.length llBs)
  return (and [det, ban, dis21, optOk, dis16, sizeOk])

-- Note [Dead-strip skip propagation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'linkExe' is the only producer of @tmpRoot/<name>@ executables in this
-- suite ('checkExit' and 'checkStdout' link through it). When clang is
-- absent ('Nothing') no executable is ever produced, so downstream legs
-- that inspect the executable ('checkDeadStrip') MUST gate on the clang
-- resolution too and SKIP: gating on @nm@ alone runs @nm@ on a
-- non-existent file and misreports a tool-absence SKIP as a dead-strip
-- FAIL (x86_64-linux-9 job-1674: @SKIP modB exit@ followed by
-- @FAIL modB dead-strip dead_helper@). Conversely, when clang is
-- present the link was attempted, so a missing executable is a link
-- failure and must fail closed, never SKIP. The @nm@-absent SKIP is
-- retained for the (present-clang, absent-@nm@) corner.
--
-- Note [OS-specific dead-strip link flags]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Mach-O @ld64@ dead-strips unreachable atoms with @-dead_strip@, but
-- GNU @ld@ rejects that spelling outright (x86_64-linux-9 job-1677):
--
-- @
-- ld: Error: unable to disambiguate: -dead_strip (did you mean --dead_strip ?)
-- @
--
-- so an unconditional @-Wl,-dead_strip@ fails every link leg on ELF
-- (@check failed: modE exit=42@). ELF links therefore use
-- @-Wl,--gc-sections@, which can only collect what lives in its own
-- section, so the ELF leg also passes @-ffunction-sections@ and
-- @-fdata-sections@: the @.bc@ is compiled by the same @clang@
-- invocation, so the flags apply to its codegen and the unreferenced
-- @dead_helper@ section is collected. @linkFlagsFor@ keeps the
-- selection pure so the w239 triad pins the mapping (@darwin@ goes to
-- @-Wl,-dead_strip@, every other host OS goes to @-Wl,--gc-sections@).
-- See Note [Dead-strip skip propagation].
--
-- | Dead-strip link flags for a host OS (@System.Info.os@).
linkFlagsFor :: String -> [String]
linkFlagsFor hostOs
  | hostOs == "darwin" = ["-O2", "-Wl,-dead_strip"]
  | otherwise = ["-O2", "-ffunction-sections", "-fdata-sections", "-Wl,--gc-sections"]

-- | Link an emitted module with @clang -O2@ plus the OS-specific
-- dead-strip flags. See Note [OS-specific dead-strip link flags].
-- 'Nothing' means clang is absent: the link leg SKIPs.
linkExe :: Maybe FilePath -> String -> IO (Bool, FilePath)
linkExe Nothing name = do
  putStrLn ("SKIP " ++ name ++ " link (tool absent)")
  return (False, tmpRoot ++ "/" ++ name)
linkExe (Just clangBin) name = do
  let bc = tmpRoot ++ "/" ++ name ++ ".bc"
      exe = tmpRoot ++ "/" ++ name
  ok <- runTool clangBin (linkFlagsFor os ++ [bc, "-o", exe])
  return (ok, exe)

-- | Linked program must exit with the expected code.
-- 'Nothing' means clang is absent: the leg SKIPs.
checkExit :: Maybe FilePath -> String -> Int -> IO Bool
checkExit Nothing name _ = do
  putStrLn ("SKIP " ++ name ++ " exit (tool absent)")
  return True
checkExit (Just clangBin) name want = do
  (linked, exe) <- linkExe (Just clangBin) name
  got <- if not linked
    then return False
    else do
      (code, _out, _err) <- readProcessWithExitCode exe [] ""
      return (code == ExitFailure want)
  report (name ++ " exit=" ++ show want) got

-- | Linked program must print the expected stdout on success.
-- 'Nothing' means clang is absent: the leg SKIPs.
checkStdout :: Maybe FilePath -> String -> String -> IO Bool
checkStdout Nothing name _ = do
  putStrLn ("SKIP " ++ name ++ " stdout (tool absent)")
  return True
checkStdout (Just clangBin) name want = do
  (linked, exe) <- linkExe (Just clangBin) name
  got <- if not linked
    then return False
    else do
      (code, out, _err) <- readProcessWithExitCode exe [] ""
      return (code == ExitSuccess && out == want)
  report (name ++ " stdout") got

-- | The unreferenced helper must be dead-stripped from the binary.
-- The link tool gates the leg: 'Nothing' clang means 'linkExe' was
-- intentionally skipped (no @exe@ was ever produced), so the leg SKIPs
-- even when @nm@ is present. When clang is present the link was
-- attempted, so a missing @exe@ (link failure) or a surviving symbol
-- fails closed. 'Nothing' @nm@ with present clang also SKIPs (tool
-- absent); enforcement is unchanged when both tools are present.
-- See Note [Dead-strip skip propagation].
checkDeadStrip :: Maybe FilePath -> Maybe FilePath -> String -> String -> IO Bool
checkDeadStrip Nothing _ name _ = do
  putStrLn ("SKIP " ++ name ++ " dead-strip (tool absent)")
  return True
checkDeadStrip (Just _) Nothing name _ = do
  putStrLn ("SKIP " ++ name ++ " dead-strip (tool absent)")
  return True
checkDeadStrip (Just _) (Just nmBin) name sym = do
  let exe = tmpRoot ++ "/" ++ name
  exeOk <- doesFileExist exe
  if not exeOk
    then do
      hPutStrLn stderr ("FAILED: missing link output for dead-strip: " ++ exe)
      report (name ++ " dead-strip " ++ sym) False
    else do
      r <- try (readProcessWithExitCode nmBin [exe] "")
        :: IO (Either SomeException (ExitCode, String, String))
      case r of
        Right (code, out, _err) ->
          report (name ++ " dead-strip " ++ sym)
            (code == ExitSuccess && not (sym `isInfixOf` out))
        Left e -> do
          hPutStrLn stderr ("FAILED: " ++ nmBin ++ " " ++ exe ++ "\n" ++ show e)
          report (name ++ " dead-strip " ++ sym) False

main :: IO ()
main = do
  bcanalyzer <- resolveBinIn "LLVM21_BIN" "llvm-bcanalyzer" pinnedLLVM21Dir
  dis21 <- resolveBinIn "LLVM21_BIN" "llvm-dis" pinnedLLVM21Dir
  opt21 <- resolveBinIn "LLVM21_BIN" "opt" pinnedLLVM21Dir
  dis16 <- resolveBinIn "LLVM16_BIN" "llvm-dis" pinnedLLVM16Dir
  clangBin <- resolveToolFile "CLANG_BIN" "/usr/bin/clang"
  nmBin <- resolveToolFile "NM_BIN" "/usr/bin/nm"
  let tools = ExtTools bcanalyzer dis21 opt21 dis16
  createDirectoryIfMissing True tmpRoot
  unit <- mapM runCheck bitChecks
  a <- checkModule tools "modA" modA True
  b <- checkModule tools "modB" modB False
  c <- checkModule tools "modC" modC False
  d <- checkModule tools "modD" modD False
  e <- checkModule tools "modE" modE False
  bRun <- checkExit clangBin "modB" 42
  bStrip <- checkDeadStrip clangBin nmBin "modB" "dead_helper"
  cRun <- checkStdout clangBin "modC" "llvm-bitcode-ok\n"
  dRun <- checkExit clangBin "modD" 21
  eRun <- checkExit clangBin "modE" 42
  let ok = and (unit ++ [a, b, c, d, e, bRun, bStrip, cRun, dRun, eRun])
  putStrLn (if ok then "ALL CHECKS PASSED" else "CHECKS FAILED")
  unless ok exitFailure
