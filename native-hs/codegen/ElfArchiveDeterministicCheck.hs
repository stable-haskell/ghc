-- SPDX-License-Identifier: Apache-2.0
-- | GOAL 0037 triad: reproducible ELF/archve symbol tables, zeroed
-- @ar@ stamps, and truncated section-header refusal. (+): valid inputs
-- emit canonical bytes. (-): truncated/overflow/tampered inputs fail
-- closed. Regression: symbol order, nonzero-stamp reader acceptance,
-- and huge-@e_shoff@ handling failed before the fix.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits (shiftR, (.&.))
import Data.Word (Word64)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import CodeAtom (ArchABI (..), CodeAtom, mkAtom)
import DeterministicArchive
import ElfVerifier (ElfInfo (..), verifyElf)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElf)

ret :: B.ByteString
ret = B.pack [0xC0, 0x03, 0x5F, 0xD6]

atomZeta, atomAlpha :: CodeAtom
atomZeta = mkAtom LinuxArm64 "t.zeta" ret B.empty 4 [] ["zeta", "main"] []
atomAlpha = mkAtom LinuxArm64 "t.alpha" ret B.empty 4 [] ["alpha"] []

patch :: Int -> B.ByteString -> B.ByteString -> B.ByteString
patch off bytes bs = B.concat [B.take off bs, bytes, B.drop (off + B.length bytes) bs]

u64le :: Word64 -> B.ByteString
u64le w = B.pack [fromIntegral ((w `shiftR` (8 * i)) .&. 0xFF) | i <- [0 .. 7 :: Int]]

check :: String -> Bool -> IO ()
check name cond = if cond then pure () else do
  hPutStrLn stderr ("FAIL: " ++ name)
  exitFailure

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

symNames :: Either String B.ByteString -> [String]
symNames (Right bs) = case verifyElf ElfPie ElfAarch64 bs of
  Right info -> map fst (eiSymbols info)
  Left _ -> []
symNames (Left _) = []

main :: IO ()
main = do
  -- (+) reproducible ELF symbol table: name-sorted in both atom orders.
  let elf1 = emitElf ElfPie ElfAarch64 [atomZeta, atomAlpha] "main"
      elf2 = emitElf ElfPie ElfAarch64 [atomAlpha, atomZeta] "main"
  check "elf-symtab-sorted-forward" (symNames elf1 == ["alpha", "main", "zeta"])
  check "elf-symtab-sorted-permuted" (symNames elf2 == ["alpha", "main", "zeta"])
  check "elf-repeat-identical" (elf1 == emitElf ElfPie ElfAarch64 [atomZeta, atomAlpha] "main")
  -- (+) deterministic archive: member order and zero stamp are sealed.
  let mB = ArchiveMember "b.o" ["zsym"] (B.pack [2, 2, 2])
      mA = ArchiveMember "a.o" ["asym"] (B.pack [1])
      ar1 = writeDeterministicArchive [mB, mA]
      ar2 = writeDeterministicArchive [mA, mB]
  check "ar-permuted-identical" (ar1 == ar2)
  case ar1 of
    Right ar -> do
      check "ar-audit-ok" (auditDeterministicArchive ar == Right [("a.o", 1), ("b.o", 3)])
      check "ar-read-ok" (readArchiveMembers ar == Right [("a.o", B.pack [1]), ("b.o", B.pack [2, 2, 2])])
      -- First header (the / index) starts at 8: mtime@24 uid@36 gid@42.
      check "ar-stamp-zero" (B.take 1 (B.drop 24 ar) == B.pack [0x30]
        && B.take 1 (B.drop 36 ar) == B.pack [0x30]
        && B.take 1 (B.drop 42 ar) == B.pack [0x30])
      -- (-) nonzero mtime refused by reader and auditor alike.
      let badStamp = patch 24 (B.pack [0x39]) ar
      check "ar-nonzero-mtime-read-refused" (isLeft (readArchiveMembers badStamp))
      check "ar-nonzero-mtime-audit-refused" (isLeft (auditDeterministicArchive badStamp))
      -- (-) truncated archive (cut mid-member) refused.
      check "ar-truncated-refused" (isLeft (readArchiveMembers (B.take (B.length ar - 1) ar)))
      -- (-) truncated section headers refused, no exception escape.
      case elf1 of
        Right elf -> do
          check "elf-truncated-shdr-refused"
            (isLeft (verifyElf ElfPie ElfAarch64 (B.take (B.length elf - 1) elf)))
          check "elf-huge-shoff-refused"
            (isLeft (verifyElf ElfPie ElfAarch64 (patch 40 (u64le 0xFFFFFFFFFFFFFFF0) elf)))
          check "elf-huge-phoff-refused"
            (isLeft (verifyElf ElfPie ElfAarch64 (patch 32 (u64le 0xFFFFFFFFFFFFFFF0) elf)))
        Left e -> check ("elf-emit" ++ e) False
    Left e -> check ("ar-emit" ++ e) False
  putStrLn "ElfArchiveDeterministicCheck: PASS"
