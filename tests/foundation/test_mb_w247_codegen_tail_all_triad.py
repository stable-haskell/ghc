#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 codegen totality triad: X86_64/S390x/Rv64/Jar/MachO/GotInfo (w247).

Defect (fixed in this slice, INV-QUAL-004):

* ``native-hs/codegen/X86_64SimOracle.hs`` and
  ``native-hs/codegen/Rv64SimOracle.hs`` built ``sectIndex`` through the
  strict library fold and sized the image span with the partial
  ``minimum``/``maximum`` pair (crash on ``[]``).
* ``native-hs/codegen/S390xElfReloc.hs`` threaded three big-endian
  readers and the symbol-name reader through lazy ``foldl`` and the
  PLT/GOT census through the strict library fold.
* ``native-hs/codegen/CodeAtom.hs`` packed offsets and patched relocs
  through the strict library fold (conditional ``Data.List`` import on
  old ``base``).
* ``native-hs/codegen/MstgToWasmGcHostFfi.hs`` and
  ``native-hs/codegen/MstgToCilHostFfi.hs`` decided allowlist scope
  through the strict library fold; the Wasm kernel declaration helper
  additionally crashed the compiler with ``error`` on a parse failure.
* ``native-hs/codegen/MstgToBcoV2Moves.hs`` chose the temp slot with
  lazy ``foldl max`` at two sites.
* ``native-hs/codegen/MultiArchCasStore.hs`` and
  ``native-hs/codegen/GotInfoLayout.hs`` assembled little-endian words
  through lazy ``foldl``.
* ``native-hs/codegen/JarWriter.hs`` hashed entries through
  ``BS.foldl'``.
* ``native-hs/codegen/MachOVerifier.hs`` anchored the entry VMA with
  the partial ``minimum`` (crash on ``[]``).

Fix (same eleven owned files; the other four owned files audit clean
and are unchanged):

* total strict explicit tail recursion everywhere (accumulator forced
  at every step): ``sectIndex``/``x86SpanBoundsB3``/``rv64SpanBoundsB3``,
  ``getU32B3``/``getU64B3``/``countRelaCensusB3``,
  ``packOffsetsB3``/``patchBoth``, ``matchJsAllowlistAnyB3``/
  ``matchClrAllowlistAnyB3``, ``maxSlotB3``, ``getU64B3``/``getLE64B3``,
  index-walk ``crc32``, ``minVmaB3`` (``(0, 0)``/``0`` on ``[]``,
  identical results on non-empty inputs);
* ``jsImpD`` keeps its type and returns a fail-closed empty-owner
  declaration on the unreachable parse failure (refused by
  ``checkJsOwnerText``) instead of ``error``.
* ``foldl'`` is not in the GHC 9.8.4 Prelude, so no new ``Data.List``
  strict-fold import is introduced anywhere.

Triad layout (INV-QUAL-007), pinned to pre-fix ancestor
``77c89158e2360cef38d1d87525aaf27c758b6b90`` (never ``HEAD``):

* regression: the ancestor carries the exact defect patterns while
  the worktree is clean; the probe pins the ``[]`` identities and the
  strict-fold/maximum/CRC/kernel-decl identities;
* positive (+): total helpers and neighboring total lookups behave
  on valid inputs (first-wins index, offset packing, layout, move
  semantics, ULEB/cold-table roundtrips, kernel gates);
* negative (-): out-of-bounds reads, short records, bad alignment,
  unresolved relocs, closed capabilities, closure smuggling, garbage
  archives, and truncated ULEBs all refuse closed.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# Pre-fix ancestor pin (never HEAD: the worktree under test carries
# the fix, so HEAD content must differ from this commit).
ANCESTOR = "77c89158e2360cef38d1d87525aaf27c758b6b90"

OWNED = [
    "native-hs/codegen/X86_64SimOracle.hs",
    "native-hs/codegen/S390xElfReloc.hs",
    "native-hs/codegen/Rv64SimOracle.hs",
    "native-hs/codegen/CodeAtom.hs",
    "native-hs/codegen/MstgToWasmGcHostFfi.hs",
    "native-hs/codegen/MstgToCilHostFfi.hs",
    "native-hs/codegen/MstgToBcoV2Moves.hs",
    "native-hs/codegen/ExecutableJarAssembler.hs",
    "native-hs/codegen/S390xDwarf.hs",
    "native-hs/codegen/Rv64ElfVerifier.hs",
    "native-hs/codegen/MultiArchCasStore.hs",
    "native-hs/codegen/MachOVerifier.hs",
    "native-hs/codegen/JarWriter.hs",
    "native-hs/codegen/GotInfoMachOPatcher.hs",
    "native-hs/codegen/GotInfoLayout.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

# Banned outside comments/string literals: partial Prelude calls,
# partial list extrema, bare Read, (!!), lazy foldl, ANY foldl-prime
# token (not in the GHC 9.8.4 Prelude: explicit strict tail recursion
# instead), and error.
BANNED = [
    r"\bhead\b", r"\btail\b", r"\binit\b", r"\blast\b",
    r"\bfromJust\b", r"\bundefined\b",
    r"\bmaximum\b", r"\bminimum\b", r"\bread\b",
    r"!!", r"\bfoldl\b(?!')", r"foldl'", r"\berror\b",
]

# Every new Note title this slice introduces, with its defining file:
# each must have a Note definition and a See reference in that file.
NOTE_TITLES = {
    "native-hs/codegen/MstgToWasmGcHostFfi.hs": ["B3 Wasm Host FFI Total Folds"],
    "native-hs/codegen/MstgToCilHostFfi.hs": ["B3 CLR Host FFI Total Folds"],
    "native-hs/codegen/MachOVerifier.hs": ["B3 MachO Total Entry Anchor"],
    "native-hs/codegen/X86_64SimOracle.hs": ["B3 Multi-Arch NCG Perf"],
    "native-hs/codegen/Rv64SimOracle.hs": ["B3 Multi-Arch NCG Perf"],
    "native-hs/codegen/S390xElfReloc.hs": ["B3 Arch Elf Perf"],
    "native-hs/codegen/CodeAtom.hs": ["B3 Native Image Writer Perf"],
    "native-hs/codegen/GotInfoLayout.hs": ["B3 Native Image Writer Perf"],
    "native-hs/codegen/MstgToBcoV2Moves.hs": ["B3 BcoV2 Arm32 Perf"],
    "native-hs/codegen/MultiArchCasStore.hs": ["B3 Codegen Atoms Perf"],
    "native-hs/codegen/JarWriter.hs": ["HsCodegenCompileSpeed CRC-32"],
}

REGRESSION_LINES = (
    "PASS regression/sectIndex-first-wins",
    "PASS regression/sectIndex-rv64-first-wins",
    "PASS regression/spanBounds-empty-is-zero",
    "PASS regression/spanBounds-takes-extremes",
    "PASS regression/getU32BE-roundtrip",
    "PASS regression/census-counts",
    "PASS regression/maxSlot-empty-is-one",
    "PASS regression/maxSlot-takes-max",
    "PASS regression/crc32-vectors",
    "PASS regression/packOffsets-empty",
    "PASS regression/jsAllowlist-any",
    "PASS regression/clrAllowlist-any",
    "PASS regression/minVma-empty-is-zero",
    "PASS regression/getU64LE-roundtrip",
    "PASS regression/getLE64-roundtrip",
    "PASS regression/kernel-decls-total",
)

POSITIVE_LINES = (
    "PASS positive/uleb128-roundtrip",
    "PASS positive/fibRef-ten",
    "PASS positive/encBlrX16-word",
    "PASS positive/coldEntry-roundtrip",
    "PASS positive/layoutAtoms-two-atoms",
    "PASS positive/resolveSlotMoves-swap",
    "PASS positive/resolveSlotMoves-chain-agrees",
    "PASS positive/word64LE-roundtrip",
)

NEGATIVE_LINES = (
    "PASS negative/coldEntry-short-refuses",
    "PASS negative/layoutAtoms-bad-align-refuses",
    "PASS negative/unresolved-reloc-refuses",
    "PASS negative/checkJsHostImport-closed-refuses",
    "PASS negative/checkClrHostImport-closure-refuses",
    "PASS negative/depRawsB3-garbage-refuses",
    "PASS negative/decodeUleb-truncated-refuses",
)

PROBE = """-- SPDX-License-Identifier: Apache-2.0
-- | w247 probe: total strict folds, total bounds, fail-closed edges.
module Main (main) where

import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import System.Exit (exitFailure, exitSuccess)

import qualified X86_64SimOracle as X86
import qualified Rv64SimOracle as Rv64
import qualified S390xElfReloc as S390x
  ( RelaEntry (..)
  , countRelaCensusB3
  , getU32B3
  , getU64B3
  )
import S390xBinaryEncode (SRelocKind (..), relocNumber)
import CodeAtom
  ( ArchABI (..)
  , CodeAtom (..)
  , RelocFixup (..)
  , RelocKind (..)
  , layoutAtomsB3
  , mkAtom
  , packOffsetsB3
  , placeAndPatchB3
  )
import MstgToWasmGcHostFfi
  ( WasmKernel (..)
  , checkJsHostImport
  , matchJsAllowlistAnyB3
  , wasmKernelDecls
  )
import MstgToCilHostFfi (checkClrHostImport, matchClrAllowlistAnyB3)
import HostVmFfiAst
  ( HostCallSafety (..)
  , HostFfiPolicy (..)
  , HostImportDecl (..)
  , HostMemberKind (..)
  , HostSig (..)
  , HostTarget (..)
  , HostType (..)
  , defaultHostFfiPolicy
  )
import MstgToBcoV2Moves
  ( SlotMove (..)
  , maxSlotB3
  , resolveSlotMoves
  , resolveSlotMovesB3
  , tmpSlotB3
  )
import JarWriter (crc32)
import GotInfoLayout
  ( ClosureKind (..)
  , ColdInfoEntry (..)
  , coldEntryFromBytes
  , coldEntryToBytes
  , getLE64B3
  )
import MultiArchCasStore (getU64B3)
import MachOVerifier (minVmaB3)
import ExecutableJarAssembler (depRawsB3)
import S390xDwarf (decodeUleb, encodeUleb)
import GotInfoMachOPatcher (encBlrX16, fibRef, word64LEB3)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> return True
check name False = putStrLn ("FAIL " ++ name) >> return False

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

isRight :: Either String a -> Bool
isRight (Right _) = True
isRight (Left _) = False

idxAt :: [Int] -> Int -> Int
idxAt (v : _) 0 = v
idxAt (_ : vs) n = idxAt vs (n - 1)
idxAt [] _ = 0

setAt :: Int -> Int -> [Int] -> [Int]
setAt 0 v (_ : vs) = v : vs
setAt n v (x : vs) = x : setAt (n - 1) v vs
setAt _ _ [] = []

applySeq :: [Int] -> [SlotMove] -> [Int]
applySeq vals [] = vals
applySeq vals (SlotMove d s : ms) =
  applySeq (setAt d (idxAt vals s) vals) ms

openJsPol :: HostFfiPolicy
openJsPol = defaultHostFfiPolicy { hfpAllowJsFfi = True }

openClrPol :: HostFfiPolicy
openClrPol = defaultHostFfiPolicy { hfpAllowClrFfi = True }

coldSample :: ColdInfoEntry
coldSample = ColdInfoEntry 7 2 3 4 5 KindFun 6

atomA :: CodeAtom
atomA = mkAtom LinuxX86_64 "a" (B.pack [1, 2, 3, 4]) B.empty 8 [] ["e_a"] []

atomB :: CodeAtom
atomB = mkAtom LinuxX86_64 "b" (B.pack [5, 6]) B.empty 8 [] ["e_b"] []

main :: IO ()
main = do
  results <- sequence
    [ check "regression/sectIndex-first-wins"
        (X86.sectIndex [("a", 1 :: Int), ("b", 2), ("a", 3)]
          == Map.fromList [("a", 1), ("b", 2)])
    , check "regression/sectIndex-rv64-first-wins"
        (Rv64.sectIndex [("a", 1 :: Int), ("b", 2), ("a", 3)]
          == Map.fromList [("a", 1), ("b", 2)])
    , check "regression/spanBounds-empty-is-zero"
        (X86.x86SpanBoundsB3 [] == (0, 0)
          && Rv64.rv64SpanBoundsB3 [] == (0, 0))
    , check "regression/spanBounds-takes-extremes"
        (X86.x86SpanBoundsB3 [(10, 20), (5, 30)] == (5, 30)
          && Rv64.rv64SpanBoundsB3 [(10, 20), (5, 30)] == (5, 30))
    , check "regression/getU32BE-roundtrip"
        (S390x.getU32B3 (B.pack [0x01, 0x02, 0x03, 0x04]) 0 == 0x01020304
          && S390x.getU64B3 (B.pack [0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08]) 0
            == 0x0102030405060708)
    , check "regression/census-counts"
        (S390x.countRelaCensusB3
          [ S390x.RelaEntry 0 1 (relocNumber RK_PLT32DBL) 0
          , S390x.RelaEntry 8 2 (relocNumber RK_GOTENT) 0
          , S390x.RelaEntry 16 3 0xFFFFFFFF 0
          ] == (1, 1))
    , check "regression/maxSlot-empty-is-one"
        (maxSlotB3 [] == 0 && tmpSlotB3 [] == 1)
    , check "regression/maxSlot-takes-max"
        (maxSlotB3 [3, 7, 2] == 7 && tmpSlotB3 [(3, 7), (1, 2)] == 8)
    , check "regression/crc32-vectors"
        (crc32 (B.pack (map (fromIntegral . fromEnum) "123456789")) == 0xCBF43926
          && crc32 B.empty == 0x00000000)
    , check "regression/packOffsets-empty"
        (packOffsetsB3 [] == ([], 0)
          && packOffsetsB3 [(8, 4), (8, 4)] == ([0, 8], 12))
    , check "regression/jsAllowlist-any"
        (matchJsAllowlistAnyB3 ["globalThis.*"] "globalThis.Array"
          && not (matchJsAllowlistAnyB3 ["other.*"] "globalThis.Array")
          && not (matchJsAllowlistAnyB3 [] "globalThis.Array"))
    , check "regression/clrAllowlist-any"
        (matchClrAllowlistAnyB3 ["System.Runtime"] "[System.Runtime]System.Text.StringBuilder"
          && not (matchClrAllowlistAnyB3 ["Other"] "[System.Runtime]System.Text.StringBuilder"))
    , check "regression/minVma-empty-is-zero"
        (minVmaB3 [] == 0 && minVmaB3 [5, 3, 9] == 3)
    , check "regression/getU64LE-roundtrip"
        (getU64B3 (B.pack [8, 7, 6, 5, 4, 3, 2, 1]) 0 == 0x0102030405060708)
    , check "regression/getLE64-roundtrip"
        (getLE64B3 (B.pack [1, 0, 0, 0, 0, 0, 0, 0]) 0 == 1)
    , check "regression/kernel-decls-total"
        (and [ isRight (checkJsHostImport openJsPol d)
             | k <- [WJ1, WJ2, WJ3, WJ4]
             , d <- fst (wasmKernelDecls k)
             ]
          && all (not . null . fst . wasmKernelDecls) [WJ1, WJ2, WJ3, WJ4])
    , check "positive/uleb128-roundtrip"
        (decodeUleb (encodeUleb 300) == Right (300 :: Word64, 2))
    , check "positive/fibRef-ten"
        (fibRef 10 == 55)
    , check "positive/encBlrX16-word"
        (encBlrX16 == 0xD63F0200)
    , check "positive/coldEntry-roundtrip"
        (coldEntryFromBytes (coldEntryToBytes coldSample) == Right coldSample)
    , check "positive/layoutAtoms-two-atoms"
        (case layoutAtomsB3 [atomA, atomB] of
          Right _ -> packOffsetsB3 [(8, 4), (8, 2)] == ([0, 8], 10)
          Left _ -> False)
    , check "positive/resolveSlotMoves-swap"
        (take 2 (applySeq [10, 20, 0] (resolveSlotMovesB3 [(0, 1), (1, 0)]))
          == [20, 10])
    , check "positive/resolveSlotMoves-chain-agrees"
        (resolveSlotMovesB3 [(1, 0), (2, 1)]
          == resolveSlotMoves [(1, 0), (2, 1)])
    , check "positive/word64LE-roundtrip"
        (B.unpack (word64LEB3 1) == [1, 0, 0, 0, 0, 0, 0, 0])
    , check "negative/coldEntry-short-refuses"
        (isLeft (coldEntryFromBytes (B.pack [1, 2, 3])))
    , check "negative/layoutAtoms-bad-align-refuses"
        (isLeft (layoutAtomsB3
          [mkAtom LinuxX86_64 "c" (B.pack [1]) B.empty 3 [] ["e_c"] []]))
    , check "negative/unresolved-reloc-refuses"
        (case layoutAtomsB3
               [mkAtom LinuxX86_64 "e" (B.pack [1, 2, 3, 4]) B.empty 8
                  [RelocFixup 0 Abs64 "missing" 0] ["e"] []] of
          Right lay -> isLeft (placeAndPatchB3 LinuxX86_64 0x1000 0x2000 "e" lay)
          Left _ -> False)
    , check "negative/checkJsHostImport-closed-refuses"
        (case fst (wasmKernelDecls WJ1) of
          (d : _) -> isLeft (checkJsHostImport defaultHostFfiPolicy d)
          [] -> False)
    , check "negative/checkClrHostImport-closure-refuses"
        (isLeft (checkClrHostImport openClrPol
          (HostImportDecl HostClr HostUnsafe "x" (HMKStaticMethod "m")
            (HostSig [] (HTRawClosureForbidden "C")) "hs" "T" 1)))
    , check "negative/depRawsB3-garbage-refuses"
        (isLeft (depRawsB3 (B.pack [0, 1, 2, 3])))
    , check "negative/decodeUleb-truncated-refuses"
        (isLeft (decodeUleb [0x80]))
    ]
  if and results then exitSuccess else exitFailure
"""


def _strip_hs(text: str) -> str:
    """Drop ``--`` comments and string/char literals (code stays)."""
    out: list[str] = []
    for line in text.splitlines():
        buf: list[str] = []
        i = 0
        in_str = False
        in_chr = False
        while i < len(line):
            c = line[i]
            if in_str:
                if c == "\\":
                    i += 2
                    continue
                if c == '"':
                    in_str = False
                i += 1
                continue
            if in_chr:
                if c == "\\":
                    i += 2
                    continue
                if c == "'":
                    in_chr = False
                i += 1
                continue
            if c == '"':
                in_str = True
                i += 1
                continue
            if c == "'" and i + 2 < len(line) and line[i + 2] == "'":
                i += 3
                continue
            if c == "-" and i + 1 < len(line) and line[i + 1] == "-":
                break
            buf.append(c)
            i += 1
        out.append("".join(buf))
    return "\n".join(out)


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents (EACCES)."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents (EACCES)."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_exists(path: Path) -> bool:
    """``exists`` that fails closed on unreadable parents (EACCES)."""
    try:
        return path.exists()
    except OSError:
        return False


def _resolve_ghc(name: str) -> str | None:
    candidates = [
        shutil.which(name),
        os.path.expanduser(f"~/.ghcup/bin/{name}"),
    ]
    for cand in candidates:
        if cand and _safe_is_file(Path(cand)) and os.access(cand, os.X_OK):
            return cand
    return None


def _include_flags() -> list[str]:
    return [f"-i{d}" for d in sorted((ROOT / "native-hs").iterdir())
            if _safe_is_dir(d)]


def _extra_link_flags() -> list[str]:
    """Link flags for the probe executable (job-1681, linux-9 SHA256).

    ``MstgCasHasher`` binds ``CC_SHA256`` on Darwin (in libSystem, no
    extra flags) but OpenSSL ``SHA256`` from ``-lcrypto`` elsewhere; the
    probe transitively imports it via ``CodeAtom``/``MultiArchCasStore``,
    so the link needs ``-optl-lcrypto`` off Darwin.
    """
    extra_link = ([] if sys.platform == "darwin" else ["-optl-lcrypto"])
    return extra_link


def _pgm_flags() -> list[str]:
    """Clang toolchain repair when ``gcc`` is absent from ``PATH``.

    Every flag is guarded by the same existence probe (failing closed
    to ``[]`` when the store path is unreadable), so a locked-down
    runner keeps the plain toolchain instead of aborting the suite
    (``test_linux9_ghcup_perm_triad`` stays clean).
    """
    if shutil.which("gcc") is not None:
        return []
    clang = shutil.which("clang")
    if clang is None or not _safe_is_file(Path(clang)):
        return []
    return [
        "-pgmP", clang + " -E -undef -traditional",
        "-pgmc", clang,
        "-pgma", clang,
        "-pgml", clang,
    ]


def _strict_compile(ghc: str, tmp: Path) -> subprocess.CompletedProcess[str]:
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [ghc, "--make", "-fno-code", *STRICT_FLAGS, *_pgm_flags(),
         *_include_flags(),
         *(str(ROOT / f) for f in OWNED),
         "-outputdir", str(objdir), "-hidir", str(objdir),
         "-odir", str(objdir), "-stubdir", str(objdir)],
        capture_output=True, text=True, timeout=1200, cwd=str(ROOT),
    )


def _build_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    tmp.mkdir(parents=True, exist_ok=True)
    src = tmp / "MbW247Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "probe-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / "probe"
    extra_link = ([] if sys.platform == "darwin" else ["-optl-lcrypto"])
    build = subprocess.run(
        [ghc, "--make", *STRICT_FLAGS, *_pgm_flags(), *extra_link,
         *_include_flags(),
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=1200, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
    )
    return build, run


def _git_show(commit: str, rel: str) -> str:
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "show", f"{commit}:{rel}"],
        capture_output=True, text=True, timeout=60,
    )
    assert proc.returncode == 0, f"git show {commit}:{rel} failed"
    return proc.stdout


class MbW247CodegenTailAllTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc984 = _resolve_ghc("ghc-9.8.4")
        assert cls.ghc984 is not None, "ghc-9.8.4 not found (PATH/~/.ghcup/bin)"
        cls.ghc9141 = _resolve_ghc("ghc-9.14.1")
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        # ONE shared tempfile -outputdir per GHC: both compiles finish
        # in ~2 minutes without rebuilding each other's artifacts.
        cls.strict984 = _strict_compile(cls.ghc984, tmp / "s984")
        if cls.ghc9141 is not None:
            cls.strict9141 = _strict_compile(cls.ghc9141, tmp / "s9141")
        else:
            cls.strict9141 = None
        cls.probe_build, cls.probe_run = _build_probe(cls.ghc984, tmp / "p")
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- static guard: zero partials / lazy folds in owned code ----

    def test_static_guard_zero_partials(self) -> None:
        for rel in OWNED:
            text = (ROOT / rel).read_text(encoding="utf-8")
            code = _strip_hs(text)
            with self.subTest(file=rel):
                for pat in BANNED:
                    self.assertIsNone(
                        re.search(pat, code),
                        msg=f"{rel}: banned pattern {pat!r} in code",
                    )

    def test_static_guard_zero_fold_prime_tokens(self) -> None:
        for rel in OWNED:
            text = (ROOT / rel).read_text(encoding="utf-8")
            with self.subTest(file=rel):
                self.assertNotIn(
                    "foldl'", text,
                    msg=f"{rel}: foldl' token survives (not in GHC 9.8.4 Prelude)",
                )

    def test_static_guard_no_leaked_build_products(self) -> None:
        leaked: list[str] = []
        for base in (ROOT / "native-hs", ROOT / "tests"):
            for p in base.rglob("*"):
                if p.suffix in (".hi", ".o", ".dyn_hi", ".dyn_o",
                                ".p_hi", ".p_o"):
                    leaked.append(str(p.relative_to(ROOT)))
        self.assertEqual(leaked, [])

    def test_fix_notes_present(self) -> None:
        for rel, titles in NOTE_TITLES.items():
            text = (ROOT / rel).read_text(encoding="utf-8")
            for title in titles:
                with self.subTest(file=rel, note=title):
                    self.assertIn(f"Note [{title}]", text)
                    self.assertIn(f"See Note [{title}]", text)

    def test_fix_helpers_present(self) -> None:
        helpers = {
            "native-hs/codegen/X86_64SimOracle.hs": ["x86SpanBoundsB3", "sectIndex"],
            "native-hs/codegen/Rv64SimOracle.hs": ["rv64SpanBoundsB3", "sectIndex"],
            "native-hs/codegen/S390xElfReloc.hs": ["getU32B3", "getU64B3", "countRelaCensusB3"],
            "native-hs/codegen/CodeAtom.hs": ["packOffsetsB3", "patchBoth"],
            "native-hs/codegen/MstgToWasmGcHostFfi.hs": ["matchJsAllowlistAnyB3"],
            "native-hs/codegen/MstgToCilHostFfi.hs": ["matchClrAllowlistAnyB3"],
            "native-hs/codegen/MstgToBcoV2Moves.hs": ["maxSlotB3", "tmpSlotB3"],
            "native-hs/codegen/MultiArchCasStore.hs": ["getU64B3"],
            "native-hs/codegen/GotInfoLayout.hs": ["getLE64B3"],
            "native-hs/codegen/JarWriter.hs": ["goCrcB3"],
            "native-hs/codegen/MachOVerifier.hs": ["minVmaB3"],
        }
        for rel, names in helpers.items():
            text = (ROOT / rel).read_text(encoding="utf-8")
            for name in names:
                with self.subTest(file=rel, helper=name):
                    self.assertIn(name, text)

    # -- regression: ancestor carried the defects, worktree is clean -

    def test_ancestor_pins_prefix_defects(self) -> None:
        # Strict library folds at the ancestor (seven files).
        for rel in (
            "native-hs/codegen/X86_64SimOracle.hs",
            "native-hs/codegen/Rv64SimOracle.hs",
            "native-hs/codegen/S390xElfReloc.hs",
            "native-hs/codegen/CodeAtom.hs",
            "native-hs/codegen/MstgToWasmGcHostFfi.hs",
            "native-hs/codegen/MstgToCilHostFfi.hs",
            "native-hs/codegen/JarWriter.hs",
        ):
            old = _git_show(ANCESTOR, rel)
            with self.subTest(file=rel):
                self.assertIn("foldl'", old)
        # Lazy folds at the ancestor (four files).
        for rel in (
            "native-hs/codegen/S390xElfReloc.hs",
            "native-hs/codegen/MstgToBcoV2Moves.hs",
            "native-hs/codegen/MultiArchCasStore.hs",
            "native-hs/codegen/GotInfoLayout.hs",
        ):
            old = _strip_hs(_git_show(ANCESTOR, rel))
            with self.subTest(file=rel):
                self.assertIsNotNone(re.search(r"\bfoldl\b(?!')", old))
        # Partial extrema at the ancestor (three files).
        for rel, needle in (
            ("native-hs/codegen/X86_64SimOracle.hs", "minimum (map fst spans)"),
            ("native-hs/codegen/Rv64SimOracle.hs", "minimum (map fst spans)"),
            ("native-hs/codegen/MachOVerifier.hs", "minimum (map snd syms)"),
        ):
            with self.subTest(file=rel):
                self.assertIn(needle, _strip_hs(_git_show(ANCESTOR, rel)))
        # Compiler crash helper at the ancestor (one file).
        old_wasm = _strip_hs(
            _git_show(ANCESTOR, "native-hs/codegen/MstgToWasmGcHostFfi.hs"))
        self.assertIsNotNone(re.search(r"\berror\b", old_wasm))
        # Worktree is clean: no defect pattern survives in owned code.
        for rel in OWNED:
            code = _strip_hs((ROOT / rel).read_text(encoding="utf-8"))
            with self.subTest(file=rel):
                self.assertIsNone(re.search(r"\bfoldl\b(?!')", code))
                self.assertIsNone(re.search(r"\berror\b", code))
                self.assertIsNone(re.search(r"\bminimum\b", code))
                self.assertIsNone(re.search(r"\bmaximum\b", code))

    # -- live strict compilation under both GHCs -------------------

    def test_strict_compile_ghc_984(self) -> None:
        self.assertEqual(
            self.strict984.returncode, 0,
            msg="ghc-9.8.4 strict build failed:\n"
            + (self.strict984.stdout + self.strict984.stderr)[-4000:],
        )

    def test_strict_compile_ghc_9141(self) -> None:
        if self.ghc9141 is None:
            self.skipTest("ghc-9.14.1 absent on this host")
        assert self.strict9141 is not None
        self.assertEqual(
            self.strict9141.returncode, 0,
            msg="ghc-9.14.1 strict build failed:\n"
            + (self.strict9141.stdout + self.strict9141.stderr)[-4000:],
        )

    # -- probe: build clean, run green -----------------------------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed:\n"
            + (self.probe_build.stdout + self.probe_build.stderr)[-4000:],
        )

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg="probe failed:\n" + self.probe_out[-4000:],
        )
        self.assertNotIn("FAIL ", self.probe_out)

    def test_regression_lines(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_positive_lines(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_negative_lines_fail_closed(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)


if __name__ == "__main__":
    unittest.main()
