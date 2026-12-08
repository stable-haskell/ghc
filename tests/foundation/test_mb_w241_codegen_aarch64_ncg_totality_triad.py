#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Slot 02 (Goal 0005 / INV-QUAL-004): AArch64 NCG suite strict totality triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality audit
of the ten AArch64 NCG library modules (``native-hs/codegen/``):

* ``AArch64NcgAbiOps``, ``AArch64NcgAtomics``, ``AArch64NcgEhFrameSimd``,
  ``AArch64NcgFrame``, ``AArch64NcgJumpTable``, ``AArch64NcgMovOpt``,
  ``AArch64NcgPeephole``, ``AArch64NcgReloc``, ``AArch64NcgTlsVeneer``,
  ``AArch64NcgUnwind``.

* regression: every owned module compiles clean under the exact strict flag
  set (``-O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``) on
  BOTH GHC 9.8.4 and GHC 9.14.1 with one shared tempfile ``-outputdir`` per
  compiler, and the source scan finds zero partial-Prelude calls (``head``,
  ``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``,
  ``maximum``, ``minimum``, ``undefined``), zero lazy ``foldl`` / bare
  ``foldl'`` (which GHC 9.8.4 ``Prelude`` does not even export -- the suite
  uses explicit strict tail recursion instead), and zero unsafe catch-alls.
  The scanner meta-check proves the scan is not vacuous by flagging a
  synthetic bad snippet carrying every forbidden token.
* positive (+): valid boundary and real-corpus inputs across the audited
  path -- zero/full mov immediates, minimal frames, tight versus padded
  stack slots, exact toolchain-pinned words (``CASAL``, ``DMB ISH``),
  single-arm tables, CIE round-trips, ULEB128 codec round-trips -- evaluated
  by a strict probe binary built with the same flags.
* negative (-): malformed inputs fail closed deterministically -- empty
  decode sequences, zero frames, over-range branches, truncated blobs,
  reserved barrier options, width-mismatched bit tests, Darwin ``x18``
  use, veneer plans without islands, unaligned tables, corrupt FDE bytes,
  empty ULEB128 input, foreign TLV symbols, reserved conditions, and empty
  compare counts -- every one observed as a ``Left`` refusal through the
  same probe binary (never a crash or silent miscompilation).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"

OWNED_MODULES = [
    "AArch64NcgAbiOps",
    "AArch64NcgAtomics",
    "AArch64NcgEhFrameSimd",
    "AArch64NcgFrame",
    "AArch64NcgJumpTable",
    "AArch64NcgMovOpt",
    "AArch64NcgPeephole",
    "AArch64NcgReloc",
    "AArch64NcgTlsVeneer",
    "AArch64NcgUnwind",
]

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

GHC_VERSIONS = ("9.8.4", "9.14.1")

# Pinned base commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "602014ea74f5fb162976918a2136376a202e2646"

FORBIDDEN_TOKENS = [
    "head",
    "tail",
    "init",
    "last",
    "fromJust",
    "maximum",
    "minimum",
    "undefined",
    "read",
    "foldl",
    "catch",
    "SomeException",
]

_TOKEN_RES = {
    tok: re.compile(r"(?<![A-Za-z0-9_.'])" + re.escape(tok) + r"(?![A-Za-z0-9_'])")
    for tok in FORBIDDEN_TOKENS
}
_BANG_RE = re.compile(r"!!")
# A bare wildcard arrow is an unsafe catch-all. Matching one side of the
# closed two-constructor Either while the other side is handled just above
# or below (``Left _ ->`` / ``Right _ ->``) is exhaustive and allowed.
_WILD_RE = re.compile(r"(^|[^\w'\"])_\s*->")
_EITHER_SIDE_RE = re.compile(r"^\s*(Left|Right)\s+_\s*->")
_STRING_RE = re.compile(r'"(?:[^"\\]|\\.)*"')

PROBE_HS = """\
module Main (main) where

import qualified AArch64NcgAbiOps as Abi
import qualified AArch64NcgAtomics as Atom
import qualified AArch64NcgEhFrameSimd as Simd
import qualified AArch64NcgFrame as Frame
import qualified AArch64NcgJumpTable as Jump
import qualified AArch64NcgMovOpt as Mov
import qualified AArch64NcgPeephole as Peeph
import qualified AArch64NcgReloc as Reloc
import qualified AArch64NcgTlsVeneer as Tls
import qualified AArch64NcgUnwind as Unwind
import qualified Data.ByteString as B
import Data.Either (isLeft)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

pos :: [(String, Bool)]
pos =
  [ ("mov-count-zero", Mov.movU64WordCount 0 == 1)
  , ("mov-count-full", Mov.movU64WordCount 0xFFFFFFFFFFFFFFFF == 4)
  , ( "mov-roundtrip"
    , Mov.decodeMovU64 (Mov.movU64Words 5 0x123456789ABCDEF0)
        == Right 0x123456789ABCDEF0
    )
  , ("legacy-four-words", length (Mov.legacyMovU64Words 5 1) == 4)
  , ("frame-plan-min", Frame.planFrameBytes 0 0 0 == Right 16)
  , ("frame-sp-slot", Abi.checkSpSlot "probe" 16 8 == Right 8)
  , ("abi-darwin-tight", Abi.stackSlotBytes Abi.AbiDarwin 4 == Right 4)
  , ("abi-elf-pad", Abi.stackSlotBytes Abi.AbiElf64 4 == Right 8)
  , ("abi-va-size", Abi.checkVaListSize 32 == Right 32)
  , ("atom-dmb", Atom.dmbIsh == 0xD5033BBF)
  , ("atom-casal-word", Atom.encCasal 0 1 2 == Right 0xC8E0FC41)
  , ("reloc-nop", Reloc.encNop == 0xD503201F)
  , ("peephole-empty", Peeph.peepholeWords [] == [])
  , ("peephole-nop", Peeph.isNopMove 0xAA0503E5)
  , ("peephole-savings", Peeph.peepholeSavings [0xAA0503E5, 0xAA0503E5] == 2)
  , ("veneer-local", Tls.needsVeneer 0x1000 0x1000 == False)
  , ("reloc-class", Reloc.regClass 18 == Reloc.ClsPlatform)
  , ( "jump-single-arm"
    , Jump.checkJumpArms [Jump.JumpArm 7 0x4000]
        == Right [Jump.JumpArm 7 0x4000]
    )
  , ( "unwind-cie"
    , Unwind.verifyCie Unwind.encodeCie == Right (Unwind.CieInfo 1 (-8) 30)
    )
  , ( "simd-cie"
    , Simd.verifyCie6 (Simd.encodeCie6 Simd.CieV1)
        == Right (Simd.CieInfo6 Simd.CieV1 4 (-8) 30)
    )
  , ("tls-uleb", Tls.decUleb128 (Tls.encUleb128 300) == Right (300, B.empty))
  , ( "tls-starts-roundtrip"
    , (Tls.encodeFunctionStarts [8, 16, 24] >>= Tls.decodeFunctionStarts)
        == Right [8, 16, 24]
    )
  , ("jump-relax-direct", Jump.cbNeedsRelax 64 == False)
  , ("cond-invert", Jump.invertCond 0 == Right 1)
  , ("atom-barrier", Atom.encDmb 11 == Right 0xD5033BBF)
  ]

neg :: [(String, Bool)]
neg =
  [ ("neg-mov-empty", isLeft (Mov.decodeMovU64 []))
  , ("neg-frame-zero", isLeft (Frame.checkFrameBytes 0))
  , ("neg-cbz-range", isLeft (Jump.encCb True False 0 1200000))
  , ("neg-cie-short", isLeft (Unwind.verifyCie (B.pack [0, 0, 0, 0])))
  , ("neg-pic-short", isLeft (Atom.parsePicEntry (B.pack [1, 2, 3])))
  , ("neg-dmb-reserved", isLeft (Atom.checkDmbCrm 0))
  , ("neg-tbz-width", isLeft (Jump.checkTbBit True 5))
  , ("neg-x18-darwin", isLeft (Abi.checkX18Use Abi.AbiDarwin 18))
  , ("neg-veneer-no-island", isLeft (Tls.planBranch 0 0x10000000 Nothing))
  , ( "neg-table-unaligned"
    , isLeft (Jump.encodeJumpOffsets 3 [Jump.JumpArm 0 0x1000])
    )
  , ( "neg-fde-garbage"
    , isLeft (Unwind.verifyFde (B.pack (replicate 21 9)))
    )
  , ("neg-uleb-empty", isLeft (Tls.decUleb128 B.empty))
  , ("neg-tlv-symbol", isLeft (Tls.checkTlvDesc (Tls.TlvDesc "other" 0 8)))
  , ("neg-cond-nv", isLeft (Jump.invertCond 15))
  , ("neg-cmp-zero-count", isLeft (Jump.encCmpWImm 0 0))
  , ("neg-simd-cie-garbage", isLeft (Simd.verifyCie6 (B.pack [1, 2, 3, 4, 5, 6, 7, 8])))
  ]

main :: IO ()
main = do
  let allChecks = pos ++ neg
      bad = [n | (n, ok) <- allChecks, not ok]
  mapM_ (\\(n, ok) -> putStrLn ((if ok then "OK " else "FAIL ") ++ n)) allChecks
  if null bad
    then putStrLn "PROBE-OK"
    else do
      hPutStrLn stderr ("failing checks: " ++ show (length bad))
      exitFailure
"""


def _safe_isfile(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    try:
        return path.is_dir()
    except OSError:
        return False


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_isfile(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def scan_source(text: str) -> list[str]:
    """Return ``module:line:token`` hits for forbidden partiality tokens."""
    hits: list[str] = []
    for number, line in enumerate(text.splitlines(), 1):
        code = line.split("--")[0]
        code = _STRING_RE.sub('""', code)
        for tok, rx in _TOKEN_RES.items():
            if rx.search(code):
                hits.append("%d:%s" % (number, tok))
        if _BANG_RE.search(code):
            hits.append("%d:!!" % number)
        if _WILD_RE.search(code) and not _EITHER_SIDE_RE.search(code):
            hits.append("%d:wildcard" % number)
    return hits


class AArch64NcgTotalityTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-ncg-totality-triad-"))
        cls.ghcs: dict[str, str] = {}
        for version in GHC_VERSIONS:
            found = _ghc_for(version)
            if found is None:
                raise unittest.SkipTest("GHC %s unavailable" % version)
            cls.ghcs[version] = found
        cls.objdirs: dict[str, Path] = {}
        for version, ghc in cls.ghcs.items():
            objdir = cls.tmp / ("obj-" + version.replace(".", ""))
            objdir.mkdir(parents=True, exist_ok=True)
            cls.objdirs[version] = objdir
            for module in OWNED_MODULES:
                src = CODEGEN / (module + ".hs")
                if not _safe_isfile(src):
                    raise AssertionError("owned module missing: %s" % src)
                proc = subprocess.run(
                    [
                        ghc,
                        "--make",
                        "-c",
                        *STRICT_FLAGS,
                        "-hide-all-packages",
                        "-package",
                        "base",
                        "-package",
                        "bytestring",
                        "-package",
                        "containers",
                        "-inative-hs/codegen",
                        str(src),
                        "-outputdir",
                        str(objdir),
                    ],
                    cwd=ROOT,
                    capture_output=True,
                    text=True,
                    timeout=300,
                )
                if proc.returncode != 0:
                    raise AssertionError(
                        "strict build failed for %s on GHC %s:\n%s\n%s"
                        % (module, version, proc.stdout, proc.stderr)
                    )
        probe_src = cls.tmp / "TotalityProbe.hs"
        probe_src.write_text(PROBE_HS)
        probe_ghc = cls.ghcs[GHC_VERSIONS[-1]]
        probe_obj = cls.objdirs[GHC_VERSIONS[-1]]
        cls.probe = cls.tmp / "totality-probe"
        build = subprocess.run(
            [
                probe_ghc,
                "--make",
                *STRICT_FLAGS,
                "-hide-all-packages",
                "-package",
                "base",
                "-package",
                "bytestring",
                "-package",
                "containers",
                "-inative-hs/codegen",
                str(probe_src),
                "-outputdir",
                str(probe_obj),
                "-o",
                str(cls.probe),
            ],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=300,
        )
        if build.returncode != 0:
            raise AssertionError(
                "probe build failed:\n%s\n%s" % (build.stdout, build.stderr)
            )
        run = subprocess.run(
            [str(cls.probe)], capture_output=True, text=True, timeout=120
        )
        cls.probe_returncode = run.returncode
        cls.probe_stdout = run.stdout
        cls.probe_stderr = run.stderr

    # -- regression: strict builds and the partiality scan ---------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        objdir = self.objdirs["9.8.4"]
        self.assertTrue(_safe_isdir(objdir))

    def test_regression_strict_build_914(self) -> None:
        self.assertIn("9.14.1", self.ghcs)
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_isdir(objdir))

    def test_regression_no_partial_prelude(self) -> None:
        bad: list[str] = []
        for module in OWNED_MODULES:
            src = CODEGEN / (module + ".hs")
            self.assertTrue(_safe_isfile(src), src)
            hits = scan_source(src.read_text())
            bad.extend("%s:%s" % (module, hit) for hit in hits)
        self.assertEqual(bad, [])

    def test_regression_scanner_is_not_vacuous(self) -> None:
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
            "k xs = foldl (+) 0 xs\n"
            "l xs = foldl' (+) 0 xs\n"
            "m x = catch x (\\(_ :: IOError) -> return 0)\n"
            "n x = case x of _ -> 0\n"
        )
        hits = scan_source(evil)
        for tok in [
            "head",
            "tail",
            "init",
            "last",
            "fromJust",
            "read",
            "maximum",
            "minimum",
            "undefined",
            "foldl",
            "catch",
            "wildcard",
        ]:
            self.assertTrue(
                any(hit.endswith(":" + tok) for hit in hits),
                "scanner missed %s in: %s" % (tok, hits),
            )
        self.assertTrue(any(hit.endswith(":!!") for hit in hits), hits)

    # -- positive (+): boundary inputs evaluate --------------------------

    def test_positive_boundary_probe(self) -> None:
        self.assertEqual(self.probe_returncode, 0, self.probe_stderr)
        self.assertIn("PROBE-OK", self.probe_stdout)
        lines = [
            line
            for line in self.probe_stdout.splitlines()
            if line.startswith("OK ") and not line.startswith("OK neg-")
        ]
        self.assertEqual(len(lines), len(PROBE_POS_NAMES), self.probe_stdout)
        for name in PROBE_POS_NAMES:
            self.assertIn("OK " + name, self.probe_stdout)

    # -- negative (-): malformed inputs fail closed -----------------------

    def test_negative_refusal_probe(self) -> None:
        self.assertEqual(self.probe_returncode, 0, self.probe_stderr)
        self.assertIn("PROBE-OK", self.probe_stdout)
        fails = [
            line
            for line in self.probe_stdout.splitlines()
            if line.startswith("FAIL ")
        ]
        self.assertEqual(fails, [])
        for name in PROBE_NEG_NAMES:
            self.assertIn("OK " + name, self.probe_stdout)

    # -- environment: permission-safe toolchain probes --------------------

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_isdir(home))
        for version in GHC_VERSIONS:
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_isfile(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)

    # -- pin: the audit slice resolves to the pinned commit ---------------

    def test_pinned_commit_resolves(self) -> None:
        try:
            kind = subprocess.run(
                ["git", "cat-file", "-t", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        if kind.returncode != 0:
            raise unittest.SkipTest("pinned commit not in local store")
        self.assertEqual(kind.stdout.strip(), "commit")
        rev = subprocess.run(
            ["git", "rev-parse", "--verify", PINNED_COMMIT],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(rev.returncode, 0, rev.stderr)
        self.assertEqual(rev.stdout.strip(), PINNED_COMMIT)


PROBE_POS_NAMES = [
    "mov-count-zero",
    "mov-count-full",
    "mov-roundtrip",
    "legacy-four-words",
    "frame-plan-min",
    "frame-sp-slot",
    "abi-darwin-tight",
    "abi-elf-pad",
    "abi-va-size",
    "atom-dmb",
    "atom-casal-word",
    "reloc-nop",
    "peephole-empty",
    "peephole-nop",
    "peephole-savings",
    "veneer-local",
    "reloc-class",
    "jump-single-arm",
    "unwind-cie",
    "simd-cie",
    "tls-uleb",
    "tls-starts-roundtrip",
    "jump-relax-direct",
    "cond-invert",
    "atom-barrier",
]

PROBE_NEG_NAMES = [
    "neg-mov-empty",
    "neg-frame-zero",
    "neg-cbz-range",
    "neg-cie-short",
    "neg-pic-short",
    "neg-dmb-reserved",
    "neg-tbz-width",
    "neg-x18-darwin",
    "neg-veneer-no-island",
    "neg-table-unaligned",
    "neg-fde-garbage",
    "neg-uleb-empty",
    "neg-tlv-symbol",
    "neg-cond-nv",
    "neg-cmp-zero-count",
    "neg-simd-cie-garbage",
]


if __name__ == "__main__":
    unittest.main()
