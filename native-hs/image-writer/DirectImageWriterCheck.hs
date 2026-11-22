-- SPDX-License-Identifier: Apache-2.0
-- | End-to-end acceptance suite for Slice 1 direct native image emission.
--
-- Covers: encoder spot checks, reloc patching (including range-overflow
-- failures), reachable-DAG linking with ten decoy atoms, in-place slot
-- patching, deterministic Mach-O\/ELF emission, structural verification
-- (plus negative tamper tests), and live execution of every Mach-O binary
-- on @aarch64-darwin@ with an empty environment (zero @as@\/@ld@\/@codesign@).
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits (shiftL, xor)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Arm64MstgCodegen
import CodeAtom
import ElfVerifier
import ElfWriter
import MachOVerifier
import MachOWriter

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
