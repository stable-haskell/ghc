-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
-- | End-to-end acceptance suite for Slice 1 + Slice 2 direct native image emission.
--
-- Covers: encoder spot checks, reloc patching (including range-overflow
-- failures), reachable-DAG linking with ten decoy atoms, in-place slot
-- patching, deterministic Mach-O\/ELF emission, structural verification
-- (plus negative tamper tests), and live execution of every Mach-O binary
-- on @aarch64-darwin@ with an empty environment (zero @as@\/@ld@\/@codesign@).
-- Slice 2 adds: PE32+ exe\/DLL emission and verification (ARM64\/AMD64),
-- @MH_DYLIB@ emission with live @dlopen@\/@dlsym@ execution, @ET_DYN@ @.so@
-- emission with hash-table verification, heap-allocated ADT programs
-- (@treesum@, @nqueens8@), and incremental in-place Mach-O slot patching
-- with page-local re-signing under 5 ms.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL, shiftR, xor)
import Data.Int (Int64)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word64)
import Foreign.Ptr (FunPtr)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Posix.DynamicLinker (RTLDFlags (..), dlclose, dlopen, dlsym)
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Arm64MstgCodegen
import CodeAtom
import ElfVerifier
import ElfWriter
import MachOVerifier
import MachOWriter
import PeCoffVerifier
import PeCoffWriter

-- | Call a @(Int64 -> IO Int64)@ function pointer (dynamic FFI stub).
foreign import ccall "dynamic" mkFun1 :: FunPtr (Int64 -> IO Int64) -> (Int64 -> IO Int64)

-- | Call a @(Int64 -> Int64 -> IO Int64)@ function pointer.
foreign import ccall "dynamic" mkFun2 :: FunPtr (Int64 -> Int64 -> IO Int64) -> (Int64 -> Int64 -> IO Int64)

-- ------------------------------------------------------------ harness

-- | @(passed, failed)@ counters.
type Counts = IORef (Int, Int)

bump :: Counts -> Bool -> IO ()
bump ref True = modifyIORef' ref (\(p, f) -> (p + 1, f))
bump ref False = modifyIORef' ref (\(p, f) -> (p, f + 1))

-- | Record a boolean check.
ok :: Counts -> String -> Bool -> IO ()
ok ref name cond = do
  bump ref cond
  if cond then return () else hPutStrLn stderr ("FAIL: " ++ name)

-- | Record an @Either String a@ check, returning the payload on success.
okE :: Counts -> String -> Either String a -> IO (Maybe a)
okE ref name r = case r of
  Right a -> bump ref True >> return (Just a)
  Left e -> bump ref False >> hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e) >> return Nothing

-- | Expect an @Either@ to fail.
okFails :: Counts -> String -> Either String a -> IO ()
okFails ref name r = case r of
  Left _ -> bump ref True
  Right _ -> bump ref False >> hPutStrLn stderr ("FAIL (expected failure): " ++ name)

expectRight :: Counts -> String -> Either String a -> IO a
expectRight ref name r = case r of
  Right a -> bump ref True >> return a
  Left e -> bump ref False >> hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e) >> error ("fatal: " ++ name)

-- | Total head for test preconditions.
headE :: String -> [a] -> Either String a
headE what xs = case xs of
  (x : _) -> Right x
  [] -> Left ("empty list: " ++ what)

-- ------------------------------------------------------------ unit: encoders

unitEncoders :: Counts -> IO ()
unitEncoders ref = do
  ok ref "encSvc" (encSvc 0 == 0xD4000001)
  ok ref "encRet" (encRet 30 == 0xD65F03C0)
  ok ref "encMovz" (encMovz 0 1 0 == 0xD2800020)
  ok ref "encBl" (encBl == 0x94000000)
  ok ref "encB" (encB == 0x14000000)
  ok ref "encCbz" (encCbz64 2 == 0xB4000002)
  ok ref "encStpPre" (encStpPre64 29 30 31 (-16) == 0xA9BF7BFD)
  ok ref "encLdpPost" (encLdpPost64 29 30 31 16 == 0xA8C17BFD)
  ok ref "encMovX0X1" (encOrr64 0 31 1 == 0xAA0103E0)
  ok ref "encAddReg" (encAddReg64 0 0 1 == 0x8B010000)
  ok ref "encMovk" (encMovk 16 0x20 1 == 0xF2A00410)
  ok ref "encStrb" (encStrb 6 1 == 0x39000026)
  ok ref "encLsr" (encLsr64 2 0 1 == 0xD341FC02)
  ok ref "encLsl" (encLsl64 2 0 1 == 0xD37FF802)
  ok ref "encBCond" (encBCond CondLE == 0x5400000D)

-- ------------------------------------------------------------ unit: relocs

unitRelocs :: Counts -> IO ()
unitRelocs ref = do
  ok ref "branch26-fwd" (applyCodeReloc 0x1000 Arm64Branch26 0x1100 0x14000000 == Right 0x14000040)
  ok ref "branch26-back" (applyCodeReloc 0x1100 Arm64Branch26 0x1000 0x14000000 == Right 0x17FFFFC0)
  okFails ref "branch26-overflow" (applyCodeReloc place Arm64Branch26 (place + 0x10000000) 0x14000000)
  okFails ref "branch26-misaligned" (applyCodeReloc 0x1000 Arm64Branch26 0x1101 0x14000000)
  okFails ref "cond19-overflow" (applyCodeReloc place Arm64CondBranch19 (place + 0x200000) 0x54000000)
  ok ref "cond19-ok" (applyCodeReloc 0x1000 Arm64CondBranch19 0x1100 0x54000000 == Right 0x54000800)
  ok ref "adr-ok" (applyCodeReloc 0x1000 Arm64Adr21 0x1100 0x10000000 == Right 0x10000800)
  okFails ref "adr-overflow" (applyCodeReloc place Arm64Adr21 (place + 0x100000) 0x10000000)
  ok ref "page21-ok" (applyCodeReloc 0x100000400 Arm64Page21 0x100001234 0x90000000 == Right 0xB0000000)
  okFails ref "page21-overflow" (applyCodeReloc place Arm64Page21 (place + 0x100000000) 0x90000000)
  let addOld = encAddImm64 1 1 0
  ok
    ref
    "pageoff12-add"
    ( case applyCodeReloc 0x1000 Arm64PageOff12 0x2123 addOld of
        Right w -> (w `div` 1024) `mod` 4096 == 0x123
        Left _ -> False
    )
  let ldrOld = encLdr64 0 1 0
  okFails ref "pageoff12-ldr-misaligned" (applyCodeReloc 0x1000 Arm64PageOff12 0x1004 ldrOld)
  ok ref "pageoff12-ldr-ok" (applyCodeReloc 0x1000 Arm64PageOff12 0x1008 ldrOld == Right (ldrOld + (1 `shiftL` 10)))
  ok ref "abs64-ok" (patchAbs64 (B.replicate 8 0) 0 0x1122334455667788 == Right (B.pack [0x88, 0x77, 0x66, 0x55, 0x44, 0x33, 0x22, 0x11]))
  okFails ref "abs64-oob" (patchAbs64 (B.replicate 8 0) 4 0)
  okFails ref "abs64-in-code-reloc" (applyCodeReloc 0 Abs64 0 0)
  where
    place = 0x100000000 :: Word64

-- ------------------------------------------------------------ unit: linker

-- | Lower one program and bundle it with ten decoys.
programStore :: JstgScalarProg -> Either String (Store, [CodeAtom])
programStore prog = do
  atoms <- lowerScalar DarwinArm64 prog
  let decoys = decoyAtoms DarwinArm64
      store = Map.fromList [(atomId a, a) | a <- atoms ++ decoys]
  Right (store, atoms)

unitLinker :: Counts -> IO ()
unitLinker ref = do
  (store, atoms) <- expectRight ref "lower-fib20" (programStore ProgFib20)
  entryAtom <- expectRight ref "entry-atom" (headE "fib20 atoms" atoms)
  reach <- expectRight ref "reachable-fib20" (linkReachable DarwinArm64 store "_main")
  reachHead <- expectRight ref "reachable-head" (headE "reachable fib20" reach)
  ok ref "dce-drops-decoys" (length reach == length atoms)
  ok ref "entry-first" (atomId reachHead == "prog.fib20.entry")
  ok ref "order-deterministic" (linkReachable DarwinArm64 store "_main" == Right reach)
  -- Decoy bytes and symbols must not appear in linked blobs.
  img <- expectRight ref "link-fib20" (linkAtoms DarwinArm64 0x100000000 0x100002000 store "_main")
  let decoyHit j = B.pack (map (fromIntegral . fromEnum) ("DECOY-" ++ show j ++ "-")) `B.isInfixOf` liCode img
  ok ref "dce-no-decoy-bytes" (not (or [decoyHit j | j <- [0 .. 9 :: Int]]))
  ok ref "dce-no-decoy-syms" (not (any (\(n, _, _) -> take 6 n == "decoy.") (liSymbols img)))
  -- Error paths.
  okFails ref "unknown-entry" (linkReachable DarwinArm64 store "nope.missing")
  printAtom <- expectRight ref "print-atom" (findPrint reach)
  let printDup = printAtom {atomId = "rt.print.dupe"}
      dupStore = Map.insert (atomId printDup) printDup store
  okFails ref "duplicate-export" (linkReachable DarwinArm64 dupStore "_main")
  let badArch = entryAtom {atomArch = LinuxArm64}
      badStore = Map.insert (atomId badArch) badArch store
  okFails ref "arch-mismatch" (linkReachable DarwinArm64 badStore "_main")
  let badAlign = entryAtom {atomId = "bad.align", atomAlign = 3, atomExports = ["bad.align.sym"]}
  okFails ref "bad-align" (layoutAtoms [badAlign])
  lay <- expectRight ref "layout-fib20" (layoutAtoms atoms)
  case alCodeOffs lay of
    (o : _) -> ok ref "layout-sane" (o == 0 && alCodeSize lay >= sum (map (B.length . atomCode) atoms))
    [] -> ok ref "layout-sane" False
  -- In-place slot patching.
  patched <- expectRight ref "patch-fit" (patchAtomInImage img (entryAtom {atomCode = B.take (B.length (atomCode entryAtom) - 4) (atomCode entryAtom) `B.append` B.pack [0x1F, 0x20, 0x03, 0xD5]}))
  ok ref "patch-changes-image" (liCode patched /= liCode img)
  ok ref "patch-keeps-vma" (liEntryVma patched == liEntryVma img)
  let tooBig = entryAtom {atomCode = atomCode entryAtom `B.append` B.singleton 0}
  okFails ref "patch-too-big" (patchAtomInImage img tooBig)
  let wrongExports = entryAtom {atomExports = ["other"]}
  okFails ref "patch-exports-changed" (patchAtomInImage img wrongExports)
  let unknown = mkAtom DarwinArm64 "ghost" B.empty B.empty 4 [] [] []
  okFails ref "patch-unknown" (patchAtomInImage img unknown)
  where
    findPrint reach = case [a | a <- reach, printSym `elem` atomExports a] of
      [p] -> Right p
      _ -> Left "print atom not uniquely reachable" :: Either String CodeAtom

-- ------------------------------------------------------------ images: Mach-O

-- | Flip one byte (for negative tamper tests).
flipByte :: Int -> B.ByteString -> B.ByteString
flipByte off bs
  | off < 0 || off >= B.length bs = bs
  | otherwise =
      B.concat [B.take off bs, B.singleton (B.index bs off `xor` 0xFF), B.drop (off + 1) bs]

-- | Emit, verify, determinism-check, and tamper-test one Mach-O image.
-- Returns the image bytes for the live-execution stage.
machoImage :: Counts -> JstgScalarProg -> IO (Maybe B.ByteString)
machoImage ref prog = do
  let name = progName prog
  (store, atoms) <- expectRight ref ("lower-" ++ name) (programStore prog)
  reach <- expectRight ref ("reachable-" ++ name) (linkReachable DarwinArm64 store "_main")
  ok ref ("dce-" ++ name) (length reach == length atoms)
  img <- expectRight ref ("macho-emit-" ++ name) (emitMachO reach "_main" name)
  info <- expectRight ref ("macho-verify-" ++ name) (verifyMachO img)
  ok ref ("macho-entry-" ++ name) (miEntryVma info == machOEntryVma (miEntryFileOff info))
  ok ref ("macho-syms-" ++ name) (any ((== "_main") . fst) (miSymbols info))
  ok ref ("macho-no-decoy-syms-" ++ name) (not (any (\(n, _) -> take 6 n == "decoy.") (miSymbols info)))
  ok ref ("macho-no-decoy-bytes-" ++ name) (not (any (`B.isInfixOf` img) (map decoyMarker [0 .. 9 :: Int])))
  img2 <- expectRight ref ("macho-emit2-" ++ name) (emitMachO reach "_main" name)
  ok ref ("macho-deterministic-" ++ name) (img == img2)
  okFails ref ("macho-tamper-code-" ++ name) (verifyMachO (flipByte (miEntryFileOff info) img))
  okFails ref ("macho-tamper-magic-" ++ name) (verifyMachO (flipByte 0 img))
  okFails ref ("macho-tamper-truncate-" ++ name) (verifyMachO (B.take (B.length img - 100) img))
  return (Just img)
  where
    decoyMarker j = B.pack (map (fromIntegral . fromEnum) ("DECOY-" ++ show j ++ "-"))

machOEntryVma :: Int -> Word64
machOEntryVma off = 0x100000000 + fromIntegral off

-- ------------------------------------------------------------ images: ELF

elfImage :: Counts -> ElfKind -> ElfMachine -> [CodeAtom] -> String -> String -> IO (Maybe B.ByteString)
elfImage ref kind machine atoms entry tag = do
  img <- expectRight ref ("elf-emit-" ++ tag) (emitElf kind machine atoms entry)
  info <- expectRight ref ("elf-verify-" ++ tag) (verifyElf kind machine img)
  ok ref ("elf-entry-" ++ tag) (any ((== entry) . fst) (eiSymbols info))
  img2 <- expectRight ref ("elf-emit2-" ++ tag) (emitElf kind machine atoms entry)
  ok ref ("elf-deterministic-" ++ tag) (img == img2)
  okFails ref ("elf-tamper-magic-" ++ tag) (verifyElf kind machine (flipByte 0 img))
  okFails ref ("elf-tamper-entry-" ++ tag) (verifyElf kind machine (corruptEntry img))
  return (Just img)
  where
    -- Zero the e_entry field (bytes 24..32): entry must land in .text.
    corruptEntry bs = B.concat [B.take 24 bs, B.replicate 8 0, B.drop 32 bs]

unitElf :: Counts -> IO ()
unitElf ref = do
  linuxAtoms <- expectRight ref "lower-linux-hello" (lowerScalar LinuxArm64 ProgHello)
  let linuxStore = Map.fromList [(atomId a, a) | a <- linuxAtoms ++ decoyAtoms LinuxArm64]
  linuxReach <- expectRight ref "reachable-linux-hello" (linkReachable LinuxArm64 linuxStore "main")
  ok ref "dce-linux" (length linuxReach == length linuxAtoms)
  _ <- elfImage ref ElfPie ElfAarch64 linuxReach "main" "linux-hello-pie"
  _ <- elfImage ref ElfExec ElfAarch64 linuxReach "main" "linux-hello-exec"
  fibAtoms <- expectRight ref "lower-linux-fib" (lowerScalar LinuxArm64 ProgFib20)
  let fibStore = Map.fromList [(atomId a, a) | a <- fibAtoms ++ decoyAtoms LinuxArm64]
  fibReach <- expectRight ref "reachable-linux-fib" (linkReachable LinuxArm64 fibStore "main")
  _ <- elfImage ref ElfPie ElfAarch64 fibReach "main" "linux-fib-pie"
  let xStore = Map.fromList [(atomId a, a) | a <- linuxX86_64ExitAtoms]
  xReach <- expectRight ref "reachable-x86" (linkReachable LinuxX86_64 xStore "main")
  _ <- elfImage ref ElfPie ElfX86_64 xReach "main" "x86-exit-pie"
  _ <- elfImage ref ElfExec ElfX86_64 xReach "main" "x86-exit-exec"
  -- Cross-arch rejection.
  okFails ref "elf-arch-reject" (emitElf ElfPie ElfAarch64 linuxX86_64ExitAtoms "main")
  okFails ref "macho-arch-reject" (emitMachO linuxX86_64ExitAtoms "_main" "x86")

-- ------------------------------------------------------------ images: PE32+

-- | Little-endian 32-bit word builder.
wordLE32 :: Word32 -> B.ByteString
wordLE32 w =
  B.pack
    [ fromIntegral (w .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 24) .&. 0xFF)
    ]

-- | Count non-overlapping occurrences of a needle in a haystack.
countOcc :: B.ByteString -> B.ByteString -> Int
countOcc needle hay
  | B.null needle = 0
  | otherwise = go hay 0
  where
    go bs n = case B.breakSubstring needle bs of
      (_, after)
        | B.null after -> n
        | otherwise -> go (B.drop (B.length needle) after) (n + 1)

-- | Emit, verify, determinism-check, and tamper-test one PE32+ image.
peImage :: Counts -> PeArch -> PeKind -> [CodeAtom] -> String -> [(String, [String])] -> [String] -> IO (Maybe B.ByteString)
peImage ref arch kind atoms entry imports wantExports = do
  let tag = show arch ++ "-" ++ show kind ++ "-" ++ entry
  img <- expectRight ref ("pe-emit-" ++ tag) (emitPe arch kind atoms entry imports)
  info <- expectRight ref ("pe-verify-" ++ tag) (verifyPe arch kind img)
  ok ref ("pe-kind-" ++ tag) (piKind info == kind && piArch info == arch)
  ok ref ("pe-exports-nonempty-" ++ tag) (not (null (piExports info)))
  ok ref ("pe-exports-sorted-" ++ tag) (map fst (piExports info) == wantExports)
  ok ref ("pe-imports-" ++ tag) (piImports info == imports)
  img2 <- expectRight ref ("pe-emit2-" ++ tag) (emitPe arch kind atoms entry imports)
  ok ref ("pe-deterministic-" ++ tag) (img == img2)
  okFails ref ("pe-tamper-dos-" ++ tag) (verifyPe arch kind (flipByte 0 img))
  okFails ref ("pe-tamper-sig-" ++ tag) (verifyPe arch kind (flipByte 0x40 img))
  okFails ref ("pe-tamper-machine-" ++ tag) (verifyPe arch kind (flipByte 0x44 img))
  okFails ref ("pe-tamper-truncate-" ++ tag) (verifyPe arch kind (B.take (B.length img - 100) img))
  return (Just img)

unitPE :: Counts -> IO ()
unitPE ref = do
  darFib <- expectRight ref "lower-pe-darwin-fib" (lowerScalar DarwinArm64 ProgFib20)
  let dStore = Map.fromList [(atomId a, a) | a <- darFib]
  dReach <- expectRight ref "reachable-pe-darwin-fib" (linkReachable DarwinArm64 dStore "_main")
  let darExports = ["_main", "main", "rt.print_u64"]
      k32 = [("KERNEL32.dll", ["ExitProcess"])]
  _ <- peImage ref PeArm64 PeExe dReach "_main" k32 darExports
  _ <- peImage ref PeArm64 PeDll dReach "_main" [] darExports
  xReach <- expectRight ref "reachable-pe-x86" (linkReachable LinuxX86_64 (Map.fromList [(atomId a, a) | a <- linuxX86_64ExitAtoms]) "main")
  _ <- peImage ref PeAmd64 PeExe xReach "main" k32 ["_main", "main"]
  _ <- peImage ref PeAmd64 PeDll xReach "main" [] ["_main", "main"]
  -- Synthetic Abs64 atom: .reloc must carry exactly its DIR64 entries.
  let absCode = B.replicate 8 0
      absAtom = mkAtom LinuxX86_64 "pe.abs.entry" absCode B.empty 8 [RelocFixup 0 Abs64 "pe.abs.target" 0] ["main"] []
      tgtAtom = mkAtom LinuxX86_64 "pe.abs.tgt" (B.pack [0xC0, 0x03, 0x5F, 0xD6]) B.empty 4 [] ["pe.abs.target"] []
      absStore = Map.fromList [(atomId a, a) | a <- [absAtom, tgtAtom]]
  absReach <- expectRight ref "reachable-pe-abs" (linkReachable LinuxX86_64 absStore "main")
  absImg <- expectRight ref "pe-emit-abs" (emitPe PeAmd64 PeExe absReach "main" [])
  absInfo <- expectRight ref "pe-verify-abs" (verifyPe PeAmd64 PeExe absImg)
  ok ref "pe-abs64-relocs" (piRelocs absInfo == 1)
  absImg2 <- expectRight ref "pe-emit-abs2" (emitPe PeAmd64 PeExe absReach "main" [])
  ok ref "pe-abs64-deterministic" (absImg == absImg2)
  -- Cross-arch rejection.
  okFails ref "pe-cross-amd64-darwin" (emitPe PeAmd64 PeExe dReach "_main" [])
  okFails ref "pe-cross-arm64-x86" (emitPe PeArm64 PeExe xReach "main" [])

-- ------------------------------------------------------------ shared libs: Mach-O dylib

-- | Patch one word of a hand-laid function body (VMA base 0).
patchWord :: B.ByteString -> Int -> RelocKind -> Word64 -> Either String B.ByteString
patchWord bs idx kind target = do
  let off = 4 * idx
      place = fromIntegral off :: Word64
  w <- readWord32LE bs off
  w' <- applyCodeReloc place kind target w
  writeWord32LE bs off w'
  where
    readWord32LE b o
      | o < 0 || o + 4 > B.length b = Left "patchWord: out of bounds"
      | otherwise =
          let g i = fromIntegral (B.index b (o + i)) :: Word32
           in Right (g 0 .|. (g 1 `shiftL` 8) .|. (g 2 `shiftL` 16) .|. (g 3 `shiftL` 24))
    writeWord32LE b o v =
      let nb = wordLE32 v
       in Right (B.concat [B.take o b, nb, B.drop (o + 4) b])

-- | @_add_squares x0,x1 = x0*x0 + x1*x1@ as raw atoms (no print\/exit).
addSquaresAtom :: CodeAtom
addSquaresAtom =
  let code =
        B.concat
          [ wordLE32 (encMul64 2 0 0)
          , wordLE32 (encMul64 3 1 1)
          , wordLE32 (encAddReg64 0 2 3)
          , wordLE32 (encRet 30)
          ]
   in mkAtom DarwinArm64 "dylib.add_squares" code B.empty 4 [] ["_add_squares"] []

-- | Iterative @_fib(n)@ as raw atoms: @(x1,x2)=(0,1)@ loop.
fibFuncAtom :: Either String CodeAtom
fibFuncAtom = do
  let raw =
        [ encMovz 1 0 0 -- 0: x1 = 0
        , encMovz 2 1 0 -- 1: x2 = 1
        , encCbz64 0 -- 2: cbz x0, done(8)
        , encAddReg64 3 1 2 -- 3: loop: x3 = x1 + x2
        , encOrr64 1 31 2 -- 4: x1 = x2
        , encOrr64 2 31 3 -- 5: x2 = x3
        , encSubImm64 0 0 1 -- 6: x0--
        , encCbnz64 0 -- 7: cbnz x0, loop(3)
        , encOrr64 0 31 1 -- 8: done: x0 = x1
        , encRet 30 -- 9: ret
        ]
      base = B.concat (map wordLE32 raw)
  b1 <- patchWord base 2 Arm64CondBranch19 (8 * 4)
  b2 <- patchWord b1 7 Arm64CondBranch19 (3 * 4)
  Right (mkAtom DarwinArm64 "dylib.fib" b2 B.empty 4 [] ["_fib"] [])

unitDylib :: Counts -> IO ()
unitDylib ref = do
  -- Trie unit checks (pure, loader-independent).
  ok ref "trie-single-compat" (buildTrie "_main" 7 == buildTrieMulti [("_main", 7)])
  ok ref "trie-sorted" (buildTrieMulti [("b", 2), ("a", 1)] == buildTrieMulti [("a", 1), ("b", 2)])
  ok ref "trie-deterministic" (buildTrieMulti [("a", 1), ("_fib", 9)] == buildTrieMulti [("a", 1), ("_fib", 9)])
  -- Fib program as a dylib: every export must verify through the trie.
  (fibStore, _) <- expectRight ref "lower-dylib-fib" (programStore ProgFib20)
  fibReach <- expectRight ref "reachable-dylib-fib" (linkReachable DarwinArm64 fibStore "_main")
  dlib <- expectRight ref "dylib-emit-fib" (emitMachODylib fibReach "_main" "fibdylib")
  dinfo <- expectRight ref "dylib-verify-fib" (verifyMachODylib dlib)
  ok ref "dylib-syms" (not (null (miSymbols dinfo)) && any ((== "_main") . fst) (miSymbols dinfo))
  okFails ref "dylib-rejected-as-exec" (verifyMachO dlib)
  dlib2 <- expectRight ref "dylib-emit2-fib" (emitMachODylib fibReach "_main" "fibdylib")
  ok ref "dylib-deterministic" (dlib == dlib2)
  okFails ref "dylib-tamper-magic" (verifyMachODylib (flipByte 0 dlib))
  okFails ref "dylib-tamper-code" (verifyMachODylib (flipByte (B.length dlib `div` 2) dlib))
  okFails ref "dylib-tamper-truncate" (verifyMachODylib (B.take (B.length dlib - 64) dlib))
  -- Live dlopen\/dlsym execution of hand-built function atoms.
  fibF <- expectRight ref "dylib-fib-func" fibFuncAtom
  let atoms = [fibF, addSquaresAtom]
  flib <- expectRight ref "dylib-emit-func" (emitMachODylib atoms "_fib" "testlib")
  _ <- okE ref "dylib-verify-func" (verifyMachODylib flib)
  pid <- getProcessID
  tmpBase <- lookupEnv "TMPDIR"
  let dir = case tmpBase of
        Just d -> d
        Nothing -> "/tmp"
      path = dir ++ "/img-wo8-dylib-" ++ show pid ++ "-testlib.dylib"
  B.writeFile path flib
  setFileMode path 0o755
  dl <- dlopen path [RTLD_NOW, RTLD_LOCAL]
  addPtr <- dlsym dl "add_squares"
  fibPtr <- dlsym dl "fib"
  r1 <- mkFun2 addPtr 3 4
  ok ref "dlopen-add-squares" (r1 == 25)
  r2 <- mkFun2 addPtr 5 12
  ok ref "dlopen-add-squares-2" (r2 == 169)
  r3 <- mkFun1 fibPtr 20
  ok ref "dlopen-fib20" (r3 == 6765)
  r4 <- mkFun1 fibPtr 0
  ok ref "dlopen-fib0" (r4 == 0)
  dlclose dl

-- ------------------------------------------------------------ shared libs: ELF .so

-- | Emit, verify, determinism-check, and tamper-test one @ET_DYN@ image.
soImage :: Counts -> ElfMachine -> [CodeAtom] -> String -> String -> IO (Maybe B.ByteString)
soImage ref machine atoms entry tag = do
  img <- expectRight ref ("so-emit-" ++ tag) (emitElfShared machine atoms entry)
  info <- expectRight ref ("so-verify-" ++ tag) (verifyElfShared machine img)
  ok ref ("so-syms-" ++ tag) (not (null (esiSymbols info)) && any ((== entry) . fst) (esiSymbols info))
  ok ref ("so-buckets-" ++ tag) (esiHashBuckets info >= 1)
  img2 <- expectRight ref ("so-emit2-" ++ tag) (emitElfShared machine atoms entry)
  ok ref ("so-deterministic-" ++ tag) (img == img2)
  okFails ref ("so-tamper-magic-" ++ tag) (verifyElfShared machine (flipByte 0 img))
  okFails ref ("so-tamper-type-" ++ tag) (verifyElfShared machine (flipByte 16 img))
  okFails ref ("so-tamper-bucket-" ++ tag) (verifyElfShared machine (flipByte (esiHashOff info) img))
  okFails ref ("so-tamper-dynnull-" ++ tag) (verifyElfShared machine (flipByte (esiDynOff info) img))
  okFails ref ("so-tamper-truncate-" ++ tag) (verifyElfShared machine (B.take (B.length img - 64) img))
  return (Just img)

unitElfShared :: Counts -> IO ()
unitElfShared ref = do
  fibAtoms <- expectRight ref "lower-so-fib" (lowerScalar LinuxArm64 ProgFib20)
  let fibStore = Map.fromList [(atomId a, a) | a <- fibAtoms]
  fibReach <- expectRight ref "reachable-so-fib" (linkReachable LinuxArm64 fibStore "main")
  _ <- soImage ref ElfAarch64 fibReach "main" "aarch64-fib"
  let xStore = Map.fromList [(atomId a, a) | a <- linuxX86_64ExitAtoms]
  xReach <- expectRight ref "reachable-so-x86" (linkReachable LinuxX86_64 xStore "main")
  _ <- soImage ref ElfX86_64 xReach "main" "x86-exit"
  -- Synthetic Abs64 atom: .rela.dyn must be non-empty and verify.
  let absAtom = mkAtom LinuxArm64 "so.abs.entry" (B.replicate 8 0) B.empty 8 [RelocFixup 0 Abs64 "so.abs.target" 0] ["main"] []
      tgtAtom = mkAtom LinuxArm64 "so.abs.tgt" (B.pack [0xC0, 0x03, 0x5F, 0xD6]) B.empty 4 [] ["so.abs.target"] []
      absStore = Map.fromList [(atomId a, a) | a <- [absAtom, tgtAtom]]
  absReach <- expectRight ref "reachable-so-abs" (linkReachable LinuxArm64 absStore "main")
  absImg <- expectRight ref "so-emit-abs" (emitElfShared ElfAarch64 absReach "main")
  absInfo <- expectRight ref "so-verify-abs" (verifyElfShared ElfAarch64 absImg)
  ok ref "so-abs64-rela" (esiRelaCount absInfo >= 1)
  okFails ref "so-cross-arch" (emitElfShared ElfX86_64 fibReach "main")

-- ------------------------------------------------------------ differential oracles (heap ADTs)

-- | Pure-Haskell reference: perfect binary tree of depth @d@, leaves 1.
treeRef :: Int -> Int
treeRef 0 = 1
treeRef d = treeRef (d - 1) + treeRef (d - 1)

-- | Pure-Haskell reference: count @n@-queens solutions by backtracking.
queensRef :: Int -> Int
queensRef n = length (solve 0 [])
  where
    solve row placed
      | row == n = [placed]
      | otherwise = concat [solve (row + 1) (c : placed) | c <- [0 .. n - 1], safe row c 0 placed]
    safe _ _ _ [] = True
    safe row c d (q : qs) = c /= q && abs (c - q) /= d + 1 && safe row c (d + 1) qs

unitDiff :: Counts -> IO ()
unitDiff ref = do
  ok ref "diff-treesum" (treeRef 7 == 128)
  ok ref "diff-treesum-expected" (progExpected ProgTreeSum == "128\n")
  ok ref "diff-nqueens" (queensRef 8 == 92)
  ok ref "diff-nqueens-expected" (progExpected ProgNQueens8 == "92\n")

-- ------------------------------------------------------------ in-place slot patching

-- | Replace the @CMP x2, #20@ loop-bound word with @#21@ (fib20 -> fib21).
-- (The @MOVZ x3, #20@ word is dead: the loop compares against an immediate.)
fib21Replacement :: CodeAtom -> Either String CodeAtom
fib21Replacement entry = do
  let old = wordLE32 (encCmpImm64 2 20)
      new = wordLE32 (encCmpImm64 2 21)
      code = atomCode entry
  if countOcc old code /= 1
    then Left "fib21Replacement: loop-bound word not unique"
    else Right entry {atomCode = swapFirst old new code}
  where
    swapFirst o n bs = case B.breakSubstring o bs of
      (pre, after) -> B.concat [pre, n, B.drop (B.length o) after]

unitPatch :: Counts -> IO ()
unitPatch ref = do
  (fibStore, _) <- expectRight ref "lower-patch-fib" (programStore ProgFib20)
  fibReach <- expectRight ref "reachable-patch-fib" (linkReachable DarwinArm64 fibStore "_main")
  execImg <- expectRight ref "patch-base-emit" (emitMachO fibReach "_main" "fib20")
  entryAtom <- expectRight ref "patch-entry-atom" (headE "fib20 entry" fibReach)
  repl <- expectRight ref "patch-replacement" (fib21Replacement entryAtom)
  (patched, ps) <- do
    r <- patchMachOAtomInPlace fibReach "_main" execImg repl
    case r of
      Right v -> bump ref True >> return v
      Left e -> bump ref False >> hPutStrLn stderr ("FAIL: patch-in-place: " ++ e) >> error "fatal: patch-in-place"
  ok ref "patch-time-under-5ms" (ps < 5000000000)
  _ <- okE ref "patch-reverify" (verifyMachO patched)
  patched2IO <- patchMachOAtomInPlace fibReach "_main" execImg repl
  case patched2IO of
    Right (patched2, _) -> ok ref "patch-deterministic" (patched == patched2)
    Left e -> ok ref ("patch-deterministic: " ++ e) False
  -- Live execution of the patched image (PID-unique path: macOS caches
  -- code-signing verdicts per vnode).
  pid <- getProcessID
  tmpBase <- lookupEnv "TMPDIR"
  let dir = case tmpBase of
        Just d -> d
        Nothing -> "/tmp"
      path = dir ++ "/img-wo8-fib21patched-" ++ show pid
  B.writeFile path patched
  setFileMode path 0o755
  (code, out, err) <- readCreateProcessWithExitCode ((proc path []) {env = Just []}) ""
  ok ref "patch-live-exit" (code == ExitSuccess)
  ok ref "patch-live-stdout" (out == "10946\n")
  ok ref "patch-live-stderr" (null err)
  -- Error paths: oversized, exports-changed, and unknown replacements.
  let tooBig = entryAtom {atomCode = atomCode entryAtom `B.append` B.singleton 0}
  rBig <- patchMachOAtomInPlace fibReach "_main" execImg tooBig
  case rBig of
    Left _ -> bump ref True
    Right _ -> bump ref False >> hPutStrLn stderr "FAIL (expected failure): patch-too-big-live"
  let wrongExports = entryAtom {atomExports = ["other"]}
  rExp <- patchMachOAtomInPlace fibReach "_main" execImg wrongExports
  case rExp of
    Left _ -> bump ref True
    Right _ -> bump ref False >> hPutStrLn stderr "FAIL (expected failure): patch-exports-changed-live"
  let unknown = mkAtom DarwinArm64 "ghost" B.empty B.empty 4 [] [] []
  rUnk <- patchMachOAtomInPlace fibReach "_main" execImg unknown
  case rUnk of
    Left _ -> bump ref True
    Right _ -> bump ref False >> hPutStrLn stderr "FAIL (expected failure): patch-unknown-live"

-- ------------------------------------------------------------ live execution

-- | Write a Mach-O image to @dir@, @chmod 0755@ it, and run it directly
-- with an empty environment (no @PATH@, no toolchain): the kernel and
-- @dyld@ load the ad-hoc-signed image with zero external helpers.
runLive :: Counts -> String -> String -> B.ByteString -> String -> IO ()
runLive ref dir name img want = do
  let path = dir ++ "/img-wo8-" ++ name
  B.writeFile path img
  setFileMode path 0o755
  (code, out, err) <- readCreateProcessWithExitCode ((proc path []) {env = Just []}) ""
  ok ref ("live-exit-" ++ name) (code == ExitSuccess)
  ok ref ("live-stdout-" ++ name) (out == want)
  ok ref ("live-stderr-" ++ name) (null err)

-- ------------------------------------------------------------ main

allProgs :: [JstgScalarProg]
allProgs = [minBound .. maxBound]

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  unitEncoders ref
  unitRelocs ref
  unitLinker ref
  -- Mach-O images for every program (structural + determinism + tamper).
  machImgs <- mapM (machoImage ref) allProgs
  -- ELF images (structural only; execution happens on Linux).
  unitElf ref
  -- Slice 2: PE32+ exes/DLLs, Mach-O dylibs (+live dlopen), ELF shared libs,
  -- differential heap-ADT oracles, and in-place slot patching.
  unitPE ref
  unitDylib ref
  unitElfShared ref
  unitDiff ref
  unitPatch ref
  -- Patched-image re-emission still verifies (in-place slot patching).
  (fibStore, _) <- expectRight ref "lower-fib20-re" (programStore ProgFib20)
  fibImg <- expectRight ref "link-fib20-re" (linkAtoms DarwinArm64 0x100000000 0x100002000 fibStore "_main")
  case liLayout fibImg of
    lay -> case alAtoms lay of
      (entry : _) -> do
        let repl = entry {atomCode = B.take (B.length (atomCode entry) - 4) (atomCode entry) `B.append` B.pack [0x1F, 0x20, 0x03, 0xD5]}
        patched <- expectRight ref "repatch-fib20" (patchAtomInImage fibImg repl)
        reemit <- expectRight ref "reemit-patched" (emitMachO (alAtoms (liLayout patched)) "_main" "fib20")
        _ <- okE ref "reverify-patched" (verifyMachO reemit)
        return ()
      [] -> ok ref "repatch-nonempty" False
  -- Live execution with PATH unset.
  tmpBase <- lookupEnv "TMPDIR"
  let dir = case tmpBase of
        Just d -> d
        Nothing -> "/tmp"
  mapM_
    ( \(prog, mimg) -> case mimg of
        Just img -> runLive ref dir (progName prog) img (progExpected prog)
        Nothing -> ok ref ("live-skip-" ++ progName prog) False
    )
    (zip allProgs machImgs)
  (passed, failed) <- readIORef ref
  putStrLn ("WO8-IMAGE-WRITER: " ++ show passed ++ " passed, " ++ show failed ++ " failed (" ++ show (length allProgs) ++ " live programs)")
  if failed > 0 then exitFailure else return ()
