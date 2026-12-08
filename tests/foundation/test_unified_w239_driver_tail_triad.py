#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave 239 task: driver Stackage/prune/PureJVM tail totality
(Goal 0005 / INV-QUAL-004) + triad.

Owned scope (exactly these fourteen modules, nothing else)::

    native-hs/driver/PureJvmWorkloadCorpus.hs
    native-hs/driver/SourceToJar.hs
    native-hs/driver/StackageDagPlanner.hs
    native-hs/driver/StackagePixelFacet.hs
    native-hs/driver/StackageTestRunner.hs
    native-hs/driver/PureJvmBootLinker.hs
    native-hs/driver/DemoHighlightsBuilder.hs
    native-hs/driver/MetadataPruneCompact.hs
    native-hs/driver/MetadataPruneMain.hs
    native-hs/driver/MetadataPruneTransport.hs
    native-hs/driver/PruneCore.hs
    native-hs/driver/SelfHostedCompilerMain.hs
    native-hs/driver/UnifiedBackend.hs
    native-hs/driver/StagePolicyIO.hs
    tests/foundation/test_unified_w239_driver_tail_triad.py (this file)

Audit contract (INV-QUAL-004): zero ``foldl`` substring in the
stripped code of the three repaired modules (explicit strict tail
recursion everywhere, so GHC 9.8.4 and 9.14.1 agree without any
left-walk combinator); zero lazy ``foldl`` and zero bare ``foldl'``
elsewhere (remaining use sites are qualified ``Data.List.foldl'`` /
``Text.foldl'`` only); zero real partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``,
``maximum``, ``minimum``, ``undefined``, ``error``) and zero
``case reads`` across all fourteen owned modules. The pre-fix tree
(ancestor ``dac28315``) carried exactly six lazy/partial sites, all
repaired with value-identical total strict tail walks:

* ``StackagePixelFacet.hs``: three lazy ``foldl`` sites (``adlerBytes``
  tuple walk, ``crc32`` word walk, inner 8-bit ``bit`` walk) are now
  the explicit tail recursions ``goAdler`` / ``goCrc`` / ``goBits``
  with unchanged steps and per-step ``seq`` forcing.
* ``PureJvmBootLinker.hs``: two lazy ``foldl`` sites
  (``boundIdentsExpr`` ``goAlt`` set walk, ``manifestHeaders`` line
  walk) are now the explicit tail recursions ``goAlts`` / ``goLines``
  with unchanged steps; the same slice converts the adjacent strict
  walks (``strictSum`` via ``goStrictSum``, duplicate-module
  ``counts`` via ``goCounts``, ``distinctTargets`` via
  ``goDistinct``) so the module carries no ``foldl`` at all.
* ``StackageDagPlanner.hs``: the guarded partial
  ``maximum (Map.elems waveMap)`` is now the total strict tail walk
  ``goMax`` from ``0`` (empty map yields 0, levels are non-negative:
  value-identical), and the provably non-empty ``maximum (w : ...)``
  in ``testReadyWaves`` is now the tail walk ``goRaise`` from ``w``
  over the same spine; Tarjan edge visits (``visitAll``) and Kahn
  layering (``insertAll`` / ``decAll`` / ``decOne``) use the same
  explicit strict shape, so the module carries no ``foldl`` at all.

The other eleven owned modules needed no edit (audit verdict: zero
real partial tokens and only the grandfathered qualified strict
walks; the remaining hits are comments, string literals and total
pattern bindings such as ``headValue``). Every ``Note [...]`` title
set is identical to the ancestor. Remaining ``_ ->`` arms are total
matches on closed shapes, proven by the strict compile itself
(``-Wincomplete-uni-patterns -Werror``).

* regression: the pre-fix ancestor ``dac28315`` (NOT HEAD) names all six
  defect sites (verified live via ``git show``); the static legs below
  fail on that text and pin the byte-level consequence: every owned
  module typechecks to ``-fno-code`` under the exact strict set on GHC
  9.14.1, and the twelve version-agnostic owned modules additionally on
  GHC 9.8.4.
* positive (+): strict-clean compilation everywhere compilable (shared
  ``-outputdir`` per GHC, separate wrapper ``-outputdir`` only where
  the ``Data.ByteString`` identity is shadowed); three self-authored
  probes drive the repaired walks end to end -- a 17/17 planner probe
  (empty/diamond/test-delay/cycle/exclusion waves plus an independent
  SHA-256 golden), a PNG probe whose bytes Python verifies
  independently (per-chunk CRC-32 replays the repaired ``crc32`` walk,
  ``zlib.decompress`` replays the repaired ``adlerBytes`` walk, all 24
  pixel rows match the verdict palette, byte-identical across both
  GHCs), and an 8/8 ``manifestHeaders`` probe on 9.14.1.
* negative (-): version exclusions fail closed with live evidence --
  the ``JumpedTo`` probe compiles on 9.14.1 but is refused by GHC
  9.8.4's older ``ghc`` API with the exact pre-existing
  ``Not in scope`` signature (pinning why ``PureJvmBootLinker`` cannot
  compile on 9.8.4), and ``SelfHostedCompilerMain`` without the
  RTS-hook wrapper is refused for ``pruneStoredLinksZip`` (pinning why
  the wrapper is load-bearing); adversarial manifest inputs, cyclic /
  excluded planner inputs and the empty-report pixel surface behave
  deterministically, and zero ``.hi``/``.o`` artifacts remain under
  ``native-hs/``.

Live legs compile owned modules and the probes with the strict set,
``-outputdir``/``-hidir``/``-odir`` inside ``tempfile.TemporaryDirectory``,
then run the probes and require every marker. Dep closures resolve
through the real in-repo source dirs (driver/jstg/native-cli/mstg/plan/
frontend-tools/codegen); the only stubs are the documented host-hook
wrappers (the w228 precedent): one ``Data.ByteString`` re-export
wrapper adding two total never-executed RTS-hook stubs for the
``SelfHostedCompilerMain`` gate. Every owned file is fully typechecked
and warned upon, and the probes link only real owned code plus stubs.

Two pre-existing version facts bound the 9.8.4 gate (both live-pinned
below, neither introduced nor repaired here): (1) out-of-scope
``native-hs/mstg/StgToMstg.hs`` (byte-identical to the ancestor) matches
the 9.14-only GHC API constructor ``JumpedTo``, so the
``PureJvmBootLinker`` closure cannot compile on 9.8.4; (2)
``SelfHostedCompilerMain.hs`` binds the RTS-only host hooks
``BS.readDirStoredZip`` / ``BS.pruneStoredLinksZip`` provided by
``SelfHostedBootstrapDriver`` at stage-2 link time, so host GHCs need
the re-export wrapper. The pinned toolchain remains GHC 9.14.
"""
from __future__ import annotations

import json
import os
import re
import struct
import subprocess
import tempfile
import unittest
import zlib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"

# Pre-fix tree carrying the six lazy/partial sites (never HEAD).
ANCESTOR = "dac28315aa630cf89a46034008876d041f1cba20"

# Repaired modules: every strict walk there is an explicit strict tail
# recursion, so the bare substring ``foldl`` must not appear in their
# stripped code at all. The remaining owned modules keep the
# grandfathered qualified spellings (``Data.List.foldl'`` /
# ``Text.foldl'``) pinned by the qualified-only gate below.
REPAIRED_NOFOLDL = [
    "StackagePixelFacet.hs",
    "StackageDagPlanner.hs",
    "PureJvmBootLinker.hs",
]

OWNED_12 = [
    "PureJvmWorkloadCorpus.hs",
    "SourceToJar.hs",
    "StackageDagPlanner.hs",
    "StackagePixelFacet.hs",
    "StackageTestRunner.hs",
    "DemoHighlightsBuilder.hs",
    "MetadataPruneCompact.hs",
    "MetadataPruneMain.hs",
    "MetadataPruneTransport.hs",
    "PruneCore.hs",
    "UnifiedBackend.hs",
    "StagePolicyIO.hs",
]

OWNED_EXTRA_914 = [
    "PureJvmBootLinker.hs",
    "SelfHostedCompilerMain.hs",
]

OWNED_ALL = OWNED_12 + OWNED_EXTRA_914

INCLUDE_DIRS = [
    "-inative-hs/driver",
    "-inative-hs/jstg",
    "-inative-hs/native-cli",
    "-inative-hs/mstg",
    "-inative-hs/plan",
    "-inative-hs/frontend-tools",
    "-inative-hs/codegen",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

# Lazy foldl: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])(foldl)(?![\w'])")
# Every foldl' use must be qualified (Data.List.foldl' or Text.foldl')
# or the qualified import line itself.
FOLDPRIME_LINE_RE = re.compile(r"foldl'")
FOLDPRIME_OK_RE = re.compile(
    r"import qualified Data\.List \(foldl'\)|Data\.List\.foldl'|Text\.foldl'"
)
# Partial Prelude tokens (word-shaped; readFile/readIORef/readMaybe and
# total bindings such as headValue never match thanks to \b).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust|maximum|minimum|undefined|error)\b"
    r"|(?<![\w'])read\b"
)
NOTE_RE = re.compile(r"Note \[([^\]]+)\]")

PROBE_PLAN_SRC = """module PlanProbe (main) where

import StackageDagPlanner
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = hPutStrLn stderr ("FAIL " ++ name) >> exitFailure

mkNode :: String -> [String] -> [String] -> DepNode
mkNode n ds ts = DepNode n "1.0" ds ts Nothing False

main :: IO ()
main = do
  let e = planWaves []
  check "empty-waves" (wpWaves e == [])
  check "empty-cycles" (wpCycles e == [])
  check "empty-blocked" (wpBlocked e == [])
  check "empty-testready" (wpTestReady e == [])
  let dag = [mkNode "a" ["b","c"] [], mkNode "b" ["d"] [], mkNode "c" ["d"] [], mkNode "d" [] []]
      p = planWaves dag
  check "diamond-waves" (wpWaves p == [["d"],["b","c"],["a"]])
  check "diamond-cycles" (wpCycles p == [])
  let dagT = [mkNode "lib" [] [], mkNode "seed" [] ["lib"]]
      pT = planWaves dagT
  check "testready-lib" (lookup "lib" (wpTestReady pT) == Just 0)
  check "testready-seed" (lookup "seed" (wpTestReady pT) == Just 0)
  let dagT2 = [mkNode "lib" [] [], mkNode "mid" ["lib"] [], mkNode "seed" [] ["mid"]]
      pT2 = planWaves dagT2
  check "testready-delayed" (lookup "seed" (wpTestReady pT2) == Just 1)
  let s = planWaves [mkNode "s" ["s"] []]
  check "selfloop-wave" (wpWaves s == [["s"]])
  check "selfloop-cycle" (wpCycles s == [["s"]])
  let x = planWaves [DepNode "bad" "1" [] [] (Just "win") False, mkNode "top" ["bad"] []]
  check "excluded-wave" (wpWaves x == [])
  check "excluded-blocked" (length (wpBlocked x) == 2)
  check "sha256-abc" (hexSha256 "abc" == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  check "buildkey-deterministic" (buildKey "a" "b" "c" "d" ["e"] "f" == buildKey "a" "b" "c" "d" ["e"] "f")
  check "buildkey-differs" (buildKey "a" "b" "c" "d" ["e"] "f" /= buildKey "A" "b" "c" "d" ["e"] "f")
  check "nubord" (nubOrd [3,1,2,1,3 :: Int] == [3,1,2])
  putStrLn "probe: 17/17 ok"
"""

PROBE_PNG_SRC = """module PngProbe (main) where

import StackagePixelFacet (emitPixelJson, emitPixelPng)
import StackageReportEmitter (CampaignReport(..), PackageRecord(..), SuiteRecord(..))
import Data.Word (Word8)

suite :: SuiteRecord
suite = SuiteRecord
  { srPackage = "p"
  , srSuite = "s"
  , srOrigin = "o"
  , srSuiteType = "t"
  , srProfile = "pr"
  , srNativeExit = Just 0
  , srTargetExit = Just 0
  , srVerdict = "pass-exact"
  , srDetail = ""
  , srGraalExit = Nothing
  , srGraalVerdict = ""
  , srGraalDetail = ""
  , srRepro = ""
  , srBuildKey = ""
  , srTestKey = ""
  }

emptyRep :: CampaignReport
emptyRep = CampaignReport "s" "u" "c" "t" "a" "seed" "ts" "gs" 0 0 []

oneRep :: CampaignReport
oneRep = CampaignReport "snap" "up" "cc" "t" "abi" "seed" "ts" "gs" 0 0
  [PackageRecord "p" "1.0" "pr" [] 0 "key" "built" [suite]]

main :: IO ()
main = do
  putStrLn ("JSON-EMPTY: " ++ emitPixelJson emptyRep)
  putStrLn ("JSON-ONE: " ++ emitPixelJson oneRep)
  putStrLn ("PNG: " ++ unwords (map show (emitPixelPng oneRep :: [Word8])))
"""

PROBE_MANIFEST_SRC = """module ManifestProbe (main) where

import qualified Data.ByteString.Char8 as BSC
import PureJvmBootLinker (manifestHeaders)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = hPutStrLn stderr ("FAIL " ++ name) >> exitFailure

run :: String -> [(String, String)]
run s = case manifestHeaders (BSC.pack s) of r -> r

main :: IO ()
main = do
  check "simple" (run "Name: foo\\r\\nVersion: 1\\r\\n\\r\\n" == [("Name","foo"),("Version","1")])
  check "continuation" (run "X: ab\\r\\n cd\\r\\n\\r\\n" == [("X","abcd")])
  check "empty" (run "" == [])
  check "blank-lines" (run "\\r\\n\\r\\nName: n\\r\\n\\r\\n" == [("Name","n")])
  check "orphan-continuation" (run " : orphan\\r\\nName: n\\r\\n" == [("Name","n")])
  check "no-colon" (run "garbage\\r\\nName: n\\r\\n" == [("Name","n")])
  check "crlf-split" (run "A: 1\\r\\nB: 2\\r\\n" == [("A","1"),("B","2")])
  check "trims-spaces" (run "K:   v  \\r\\n" == [("K","v")])
  putStrLn "probe: 8/8 ok"
"""

PROBE_JUMP_SRC = """module JumpProbe where

import GHC.Stg.Syntax

isJump :: StgRhs -> Bool
isJump (StgRhsClosure _ _ JumpedTo _ _ _) = True
isJump _ = False
"""

# Host-compile stand-in for the two RTS-only host hooks bound by
# SelfHostedCompilerMain (wired by SelfHostedBootstrapDriver at stage-2
# link time): re-exports the real bytestring API unchanged and adds two
# total never-executed stubs. -fno-code warning gates only.
STUB_BYTESTRING = """{-# LANGUAGE PackageImports #-}
module Data.ByteString (module Export, readDirStoredZip, pruneStoredLinksZip) where

import "bytestring" Data.ByteString as Export

readDirStoredZip :: FilePath -> IO Export.ByteString
readDirStoredZip _ =
  ioError (userError "w239 stub: readDirStoredZip is an RTS host hook")

pruneStoredLinksZip :: Export.ByteString -> FilePath -> Export.ByteString -> IO Export.ByteString
pruneStoredLinksZip _ _ _ =
  ioError (userError "w239 stub: pruneStoredLinksZip is an RTS host hook")
"""


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return chr(10).join(out)


def _code(name: str) -> str:
    return (DRIVER / name).read_text(encoding="utf-8")


def _ancestor(name: str) -> str:
    proc = subprocess.run(
        ["git", "show", f"{ANCESTOR}:native-hs/driver/{name}"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    assert proc.returncode == 0, f"ancestor {ANCESTOR} missing {name}: {proc.stderr[-500:]}"
    return proc.stdout


def _is_file_guarded(cand: Path) -> bool:
    # Every .ghcup / host-store probe routes through here so unreadable
    # or over-long paths (PermissionError, a subclass of OSError) fail
    # closed instead of aborting the gate.
    try:
        return cand.is_file()
    except (OSError, PermissionError):
        return False


def _ghc_candidates(version: str) -> list[Path]:
    home = Path(os.path.expanduser("~"))
    return [
        home / ".ghcup" / "bin" / f"ghc-{version}",
        home / ".ghcup" / "bin" / "ghc",
    ]


def _find_ghc(version: str, env_key: str) -> str | None:
    env = os.environ.get(env_key, "")
    if env and _is_file_guarded(Path(env)):
        return env
    for cand in _ghc_candidates(version):
        if _is_file_guarded(cand):
            return str(cand)
    try:
        cands = sorted(Path("/nix/store").glob(f"*ghc-{version}*/bin/ghc"))
    except (OSError, PermissionError):
        return None
    for cand in cands:
        if _is_file_guarded(cand):
            return str(cand)
    return None


def find_ghc914() -> str | None:
    return _find_ghc("9.14", "PINNED_GHC914")


def find_ghc984() -> str | None:
    return _find_ghc("9.8.4", "PINNED_GHC984")


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def run_ghc_strict(ghc: str, outdir: str, extra_args: list[str],
                   targets: list[str]) -> subprocess.CompletedProcess[str]:
    cmd = [ghc, "--make", *STRICT_FLAGS, *INCLUDE_DIRS, *extra_args,
           "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
           "-fno-code",
           *[f"native-hs/driver/{t}" for t in targets]]
    return subprocess.run(cmd, cwd=str(ROOT), stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, text=True, timeout=1800)


def compile_only(ghc: str, outdir: str, extra_includes: list[str], src: str,
                 extra_pkgs: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    """Typecheck one module without linking (for library-shaped probes)."""
    cmd = [ghc, "--make", "-O0", *extra_includes]
    for pkg in (extra_pkgs or []):
        cmd += ["-package", pkg]
    cmd += ["-fno-code", "-outputdir", outdir, "-hidir", outdir, "-odir", outdir, src]
    return subprocess.run(cmd, cwd=str(ROOT), stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, text=True, timeout=1800)


def build_exe(ghc: str, outdir: str, extra_includes: list[str], src: str,
              exe: str, main_is: str | None = None,
              extra_pkgs: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    cmd = [ghc, "--make", "-O0", *extra_includes]
    for pkg in (extra_pkgs or []):
        cmd += ["-package", pkg]
    if main_is is not None:
        cmd += ["-main-is", main_is]
    cmd += ["-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
            "-o", exe, src]
    return subprocess.run(cmd, cwd=str(ROOT), stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, text=True, timeout=1800)


def verify_png_oracle(png_line: str) -> None:
    """Independent PNG oracle: replays the repaired crc32/adlerBytes walks.

    Every chunk CRC-32 is rechecked with zlib (the repaired ``crc32``
    walk), ``zlib.decompress`` validates the adler-32 trailer (the
    repaired ``adlerBytes`` walk), and all pixel rows must match the
    verdict palette of the one-package/one-suite fixture.
    """
    raw = bytes(map(int, png_line.split()))
    assert raw[:8] == bytes([137, 80, 78, 71, 13, 10, 26, 10]), "png signature"
    pos, chunks = 8, []
    while pos < len(raw):
        (ln,) = struct.unpack(">I", raw[pos:pos + 4])
        typ = raw[pos + 4:pos + 8]
        data = raw[pos + 8:pos + 8 + ln]
        (crc,) = struct.unpack(">I", raw[pos + 8 + ln:pos + 12 + ln])
        assert (zlib.crc32(typ + data) & 0xFFFFFFFF) == crc, (typ, ln)
        chunks.append((typ, data))
        pos += 12 + ln
    assert [t for t, _ in chunks] == [b"IHDR", b"IDAT", b"IEND"]
    (w, h) = struct.unpack(">II", chunks[0][1][:8])
    assert (w, h) == (16, 24), (w, h)
    px = zlib.decompress(chunks[1][1])
    assert len(px) == h * (1 + w * 3), len(px)
    expect = [(46, 160, 67)] * 8 + [(46, 160, 67)] * 8 + [(139, 148, 158)] * 8
    for i in range(h):
        row = px[i * (1 + w * 3):(i + 1) * (1 + w * 3)]
        assert row[0] == 0, i
        er, eg, eb = expect[i]
        assert row[1:] == bytes([er, eg, eb]) * w, i


class StrictCompilationTests(unittest.TestCase):
    def test_ghc984_present_with_expected_version(self) -> None:
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc984 is not None
        self.assertTrue(ghc_version(ghc984).startswith("9.8"),
                        f"9.8 gate ran on {ghc_version(ghc984)}")

    def test_ghc914_present_with_expected_version_or_skip(self) -> None:
        ghc914 = find_ghc914()
        if ghc914 is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        self.assertTrue(ghc_version(ghc914).startswith("9.14"),
                        f"9.14 gate ran on {ghc_version(ghc914)}")

    def test_ghc914_strict_gate_or_skip(self) -> None:
        """Records the 9.14 skip when the strict legs below cannot run it."""
        if find_ghc914() is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")

    def test_twelve_base_modules_clean_both_ghcs_shared_outdir(self) -> None:
        # One shared -outputdir per GHC across every strict check below.
        # GHC 9.8.4 is required; GHC 9.14.1 legs run only when present.
        ghcs: list[tuple[str, str]] = []
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available")
        assert ghc984 is not None
        ghcs.append((ghc984, "9.8.4"))
        ghc914 = find_ghc914()
        if ghc914 is not None:
            ghcs.append((ghc914, "9.14"))
        for ghc, tag in ghcs:
            with tempfile.TemporaryDirectory(prefix=f"w239-strict-{tag}-") as tmp:
                outdir = str(Path(tmp) / "obj")
                os.makedirs(outdir, exist_ok=True)
                proc = run_ghc_strict(ghc, outdir, [], OWNED_12)
                self.assertEqual(proc.returncode, 0,
                                 f"strict compile of base 12 failed on GHC {tag}:\n"
                                 f"{proc.stderr[-4000:]}")

    def test_bootlinker_clean_914_with_ghc_api(self) -> None:
        ghc = find_ghc914()
        if ghc is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w239-strict-914-ghcapi-") as tmp:
            outdir = str(Path(tmp) / "obj")
            os.makedirs(outdir, exist_ok=True)
            proc = run_ghc_strict(ghc, outdir, ["-package", "ghc", "-package", "ghc-boot"],
                                  ["PureJvmBootLinker.hs"])
            self.assertEqual(proc.returncode, 0,
                             f"strict compile of PureJvmBootLinker failed:\n"
                             f"{proc.stderr[-4000:]}")

    def test_selfhosted_clean_914_via_hook_wrapper(self) -> None:
        # SelfHostedCompilerMain binds the RTS-only host hooks
        # BS.readDirStoredZip / BS.pruneStoredLinksZip (wired by
        # SelfHostedBootstrapDriver at stage-2 link time). The gate
        # typechecks the owned file against a wrapper that re-exports
        # the real bytestring API plus two total never-executed stubs.
        # Separate -outputdir: the wrapper shadows the Data.ByteString
        # identity, so sharing the base -outputdir would be invalid.
        ghc = find_ghc914()
        if ghc is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w239-strict-914-shim-") as tmp:
            stubdir = str(Path(tmp) / "stubs" / "Data")
            os.makedirs(stubdir, exist_ok=True)
            (Path(tmp) / "stubs" / "Data" / "ByteString.hs").write_text(
                STUB_BYTESTRING, encoding="utf-8")
            outdir = str(Path(tmp) / "obj")
            os.makedirs(outdir, exist_ok=True)
            proc = run_ghc_strict(
                ghc, outdir,
                ["-package", "ghc", "-package", "ghc-boot",
                 "-i" + str(Path(tmp) / "stubs")],
                ["SelfHostedCompilerMain.hs"])
            self.assertEqual(proc.returncode, 0,
                             f"strict compile of SelfHostedCompilerMain failed:\n"
                             f"{proc.stderr[-4000:]}")

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_ancestor_is_pinned_commit(self) -> None:
        proc = subprocess.run(
            ["git", "cat-file", "-e", f"{ANCESTOR}^{{commit}}"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, f"ancestor {ANCESTOR} is not a commit")

    def test_ancestor_carries_all_six_defect_sites(self) -> None:
        pixel = _ancestor("StackagePixelFacet.hs")
        self.assertIn("= foldl step (1 :: Word32, 0 :: Word32)", pixel)
        self.assertIn("xor 0xFFFFFFFF . foldl step 0xFFFFFFFF", pixel)
        self.assertIn("foldl bit (c `xor` fromIntegral w)", pixel)
        linker = _ancestor("PureJvmBootLinker.hs")
        self.assertIn("MCase s b _ alts -> foldl goAlt", linker)
        self.assertIn("(cur, acc) = foldl step (Nothing, [])", linker)
        planner = _ancestor("StackageDagPlanner.hs")
        self.assertIn("maximum (Map.elems waveMap)", planner)
        self.assertIn("maximum\n            (w :", planner)

    def test_zero_lazy_foldl_anywhere(self) -> None:
        for name in OWNED_ALL:
            hits = [ln.strip() for ln in strip_noise(_code(name)).splitlines()
                    if LAZY_FOLDL_RE.search(ln)]
            self.assertEqual(hits, [], f"lazy foldl in {name}")

    def test_foldprime_only_qualified(self) -> None:
        for name in OWNED_ALL:
            hits = [ln.strip() for ln in strip_noise(_code(name)).splitlines()
                    if FOLDPRIME_LINE_RE.search(ln)
                    and not FOLDPRIME_OK_RE.search(ln)]
            self.assertEqual(hits, [], f"unqualified foldl' in {name}")

    def test_zero_foldl_in_repaired_modules(self) -> None:
        # The three repaired modules use explicit strict tail recursion
        # only: even the bare substring ``foldl`` must not appear in
        # their stripped code (comments and string literals excluded).
        for name in REPAIRED_NOFOLDL:
            hits = [ln.strip() for ln in strip_noise(_code(name)).splitlines()
                    if "foldl" in ln]
            self.assertEqual(hits, [], f"foldl remains in repaired {name}")

    def test_zero_partials(self) -> None:
        for name in OWNED_ALL:
            hits = [ln.strip() for ln in strip_noise(_code(name)).splitlines()
                    if PARTIAL_RE.search(ln)]
            self.assertEqual(hits, [], f"partial Prelude call in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED_ALL:
            hits = [ln.strip() for ln in strip_noise(_code(name)).splitlines()
                    if "!!" in ln]
            self.assertEqual(hits, [], f"(!!) in {name}")

    def test_no_reads_case(self) -> None:
        for name in OWNED_ALL:
            self.assertNotIn("case reads", strip_noise(_code(name)),
                             f"partial-adjacent reads site remains in {name}")

    def test_repaired_markers_present(self) -> None:
        # Explicit strict tail recursions (value-identical to the old
        # strict left walks) plus per-step ``seq`` forcing; the repaired
        # modules carry no ``foldl`` and no qualified import for it.
        pixel = _code("StackagePixelFacet.hs")
        self.assertIn("goAdler (1 :: Word32) (0 :: Word32) bs", pixel)
        self.assertIn("goCrc 0xFFFFFFFF", pixel)
        self.assertIn("goBits (acc `xor` fromIntegral w) (8 :: Int)", pixel)
        self.assertIn("x1 `seq` y1 `seq` goAdler x1 y1 ws", pixel)
        self.assertIn("acc' `seq` goCrc acc' rest", pixel)
        self.assertNotIn("foldl", strip_noise(pixel))
        self.assertNotIn("import qualified Data.List (foldl')", pixel)
        linker = _code("PureJvmBootLinker.hs")
        self.assertIn("goAlts (Set.insert (binderIdent b) (go acc s)) alts", linker)
        self.assertIn("goLines (Nothing, []) (BSC.lines payload)", linker)
        self.assertIn("goStrictSum 0 xs", linker)
        self.assertIn("goCounts Map.empty", linker)
        self.assertIn("goDistinct [] xs", linker)
        self.assertNotIn("foldl", strip_noise(linker))
        self.assertNotIn("import qualified Data.List (foldl')", linker)
        planner = _code("StackageDagPlanner.hs")
        self.assertIn("goMax 0 (Map.elems waveMap)", planner)
        self.assertIn("goRaise w [Map.findWithDefault 0 d tw | d <- deps p]", planner)
        self.assertIn("visitAll st0 (Map.findWithDefault [] v graph)", planner)
        self.assertIn("insertAll levels zero", planner)
        self.assertIn("decAll dg zero", planner)
        self.assertNotIn("foldl", strip_noise(planner))
        self.assertNotIn("import qualified Data.List (foldl')", planner)

    def test_notes_identical_to_ancestor(self) -> None:
        # Several owned modules legitimately carry zero Notes; the gate
        # pins the per-file title set identical to the ancestor either way.
        for name in OWNED_ALL:
            old = sorted(NOTE_RE.findall(_ancestor(name)))
            new = sorted(NOTE_RE.findall(_code(name)))
            self.assertEqual(new, old, f"Note titles changed in {name}")


class PositiveTests(unittest.TestCase):
    # The plan/PNG probes are version-agnostic: GHC 9.8.4 always runs
    # them, GHC 9.14.1 runs them only when present (its legs skip with
    # "GHC 9.14.1 unavailable on this host" otherwise).

    def _run_plan_probe(self, ghc: str, tag: str) -> None:
        with tempfile.TemporaryDirectory(prefix=f"w239-plan-probe-{tag}-") as tmp:
            src = str(Path(tmp) / "PlanProbe.hs")
            Path(src).write_text(PROBE_PLAN_SRC, encoding="utf-8")
            outdir = str(Path(tmp) / "obj")
            os.makedirs(outdir, exist_ok=True)
            exe = str(Path(tmp) / "probe")
            proc = build_exe(ghc, outdir, ["-inative-hs/driver", "-inative-hs/jstg"],
                             src, exe, main_is="PlanProbe")
            self.assertEqual(proc.returncode, 0,
                             f"probe build failed on GHC {tag}:\n{proc.stderr[-4000:]}")
            run = subprocess.run([exe], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                 text=True, timeout=600)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            self.assertIn("probe: 17/17 ok", run.stdout)
            passes = [ln for ln in run.stdout.splitlines() if ln.startswith("PASS ")]
            self.assertEqual(len(passes), 17, f"too few PASS lines on GHC {tag}")

    def test_plan_probe_17_of_17_on_ghc984(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 for execution gate")
        assert ghc is not None
        self._run_plan_probe(ghc, "9.8.4")

    def test_plan_probe_17_of_17_on_ghc914(self) -> None:
        ghc = find_ghc914()
        if ghc is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        self._run_plan_probe(ghc, "9.14")

    def _run_png_probe(self, ghc: str, tag: str) -> str:
        with tempfile.TemporaryDirectory(prefix=f"w239-png-probe-{tag}-") as tmp:
            src = str(Path(tmp) / "PngProbe.hs")
            Path(src).write_text(PROBE_PNG_SRC, encoding="utf-8")
            outdir = str(Path(tmp) / "obj")
            os.makedirs(outdir, exist_ok=True)
            exe = str(Path(tmp) / "probe")
            proc = build_exe(ghc, outdir, ["-inative-hs/driver", "-inative-hs/jstg"],
                             src, exe, main_is="PngProbe")
            self.assertEqual(proc.returncode, 0,
                             f"probe build failed on GHC {tag}:\n{proc.stderr[-4000:]}")
            run = subprocess.run([exe], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                 text=True, timeout=600)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            return run.stdout

    def _check_png_oracle(self, stdout: str) -> None:
        lines = dict(ln.split(": ", 1) for ln in stdout.splitlines() if ": " in ln)
        empty = json.loads(lines["JSON-EMPTY"])
        self.assertEqual(empty["cells"], [])
        self.assertEqual(empty["summary"]["cells"], 0)
        self.assertEqual(empty["summary"]["targets"],
                         {"native-ghc914": 0, "jvm-temurin25": 0, "jvm-graalvm25": 0})
        self.assertEqual(empty["summary"]["verdicts"], {})
        one = json.loads(lines["JSON-ONE"])
        self.assertEqual(len(one["cells"]), 3)
        self.assertEqual(one["summary"]["cells"], 3)
        self.assertEqual(sorted(c["verdict"] for c in one["cells"]),
                         ["graal-not-run", "native-pass", "pass-exact"])
        self.assertEqual(one["summary"]["targets"],
                         {"native-ghc914": 1, "jvm-temurin25": 1, "jvm-graalvm25": 1})
        verify_png_oracle(lines["PNG"])

    def test_png_oracle_on_ghc984(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 for execution gate")
        assert ghc is not None
        self._check_png_oracle(self._run_png_probe(ghc, "9.8.4"))

    def test_png_oracle_byte_identical_on_ghc914(self) -> None:
        ghc914 = find_ghc914()
        if ghc914 is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 for execution gate")
        assert ghc984 is not None
        out984 = self._run_png_probe(ghc984, "9.8.4")
        out914 = self._run_png_probe(ghc914, "9.14")
        self.assertEqual(out914, out984,
                         "PNG/JSON probe output differs across GHCs")
        self._check_png_oracle(out914)

    def test_manifest_probe_8_of_8_on_914(self) -> None:
        # 9.14-specific: the boot-linker closure needs the 9.14-only GHC
        # API (JumpedTo), so this leg skips where 9.14.1 is absent.
        ghc = find_ghc914()
        if ghc is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w239-manifest-probe-914-") as tmp:
            src = str(Path(tmp) / "ManifestProbe.hs")
            Path(src).write_text(PROBE_MANIFEST_SRC, encoding="utf-8")
            outdir = str(Path(tmp) / "obj")
            os.makedirs(outdir, exist_ok=True)
            exe = str(Path(tmp) / "probe")
            proc = build_exe(ghc, outdir, INCLUDE_DIRS, src, exe,
                             main_is="ManifestProbe",
                             extra_pkgs=["ghc", "ghc-boot"])
            self.assertEqual(proc.returncode, 0,
                             f"probe build failed:\n{proc.stderr[-4000:]}")
            run = subprocess.run([exe], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                 text=True, timeout=600)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            self.assertIn("probe: 8/8 ok", run.stdout)
            passes = [ln for ln in run.stdout.splitlines() if ln.startswith("PASS ")]
            self.assertEqual(len(passes), 8, "too few PASS lines")


class NegativeTests(unittest.TestCase):
    def test_jumpedto_refused_on_ghc984(self) -> None:
        # Out-of-scope native-hs/mstg/StgToMstg.hs (unchanged from the
        # ancestor) matches the 9.14-only GHC API constructor JumpedTo;
        # that is why the PureJvmBootLinker closure cannot compile on
        # GHC 9.8.4. This leg pins the 9.8.4 refusal live.
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available")
        assert ghc984 is not None
        with tempfile.TemporaryDirectory(prefix="w239-jump-984-") as tmp:
            src = str(Path(tmp) / "JumpProbe.hs")
            Path(src).write_text(PROBE_JUMP_SRC, encoding="utf-8")
            bad_dir = str(Path(tmp) / "bad")
            os.makedirs(bad_dir, exist_ok=True)
            bad_proc = compile_only(ghc984, bad_dir, [], src, extra_pkgs=["ghc"])
            self.assertNotEqual(bad_proc.returncode, 0,
                                "JumpProbe unexpectedly compiled on GHC 9.8.4")
            self.assertIn("JumpedTo", bad_proc.stderr)
            self.assertIn("Not in scope", bad_proc.stderr)

    def test_jumpedto_accepted_on_ghc914(self) -> None:
        # 9.14-specific leg: the same probe compiles on GHC 9.14.1.
        ghc914 = find_ghc914()
        if ghc914 is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        with tempfile.TemporaryDirectory(prefix="w239-jump-914-") as tmp:
            src = str(Path(tmp) / "JumpProbe.hs")
            Path(src).write_text(PROBE_JUMP_SRC, encoding="utf-8")
            ok_dir = str(Path(tmp) / "ok")
            os.makedirs(ok_dir, exist_ok=True)
            ok_proc = compile_only(ghc914, ok_dir, [], src, extra_pkgs=["ghc"])
            self.assertEqual(ok_proc.returncode, 0,
                             f"JumpProbe should compile on 9.14:\n{ok_proc.stderr[-2000:]}")

    def test_stgtomstg_jumpedto_preexisting_unchanged(self) -> None:
        proc = subprocess.run(
            ["git", "diff", ANCESTOR, "--", "native-hs/mstg/StgToMstg.hs"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, "",
                         "out-of-scope StgToMstg.hs changed; 9.8.4 exclusion must be re-audited")
        tree = (ROOT / "native-hs" / "mstg" / "StgToMstg.hs").read_text(encoding="utf-8")
        self.assertIn("JumpedTo", tree)
        probe = subprocess.run(
            ["git", "show", f"{ANCESTOR}:native-hs/mstg/StgToMstg.hs"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)
        self.assertEqual(probe.returncode, 0)
        self.assertIn("JumpedTo", probe.stdout)

    def test_selfhosted_without_wrapper_fails_closed(self) -> None:
        # Without the RTS-hook wrapper the owned SelfHostedCompilerMain
        # must be refused for pruneStoredLinksZip (never silently built).
        # 9.14-specific leg: only that compiler reaches this gate.
        ghc = find_ghc914()
        if ghc is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w239-selfhosted-neg-") as tmp:
            outdir = str(Path(tmp) / "obj")
            os.makedirs(outdir, exist_ok=True)
            proc = run_ghc_strict(ghc, outdir, [], ["SelfHostedCompilerMain.hs"])
            self.assertNotEqual(proc.returncode, 0,
                                "SelfHostedCompilerMain compiled without the hook wrapper")
            self.assertIn("pruneStoredLinksZip", proc.stderr)

    def test_ghcup_guard_fails_closed_on_oserror(self) -> None:
        self.assertFalse(_is_file_guarded(Path("/nonexistent-w239-guard")))
        self.assertFalse(_is_file_guarded(Path("/" + "x" * 5000)))
        # A PermissionError (OSError subclass) from a locked-down .ghcup
        # entry must fail closed to False, never propagate.
        from unittest import mock as _mock

        with _mock.patch.object(
            Path, "is_file", side_effect=PermissionError(13, "denied")
        ):
            self.assertFalse(_is_file_guarded(Path.home() / ".ghcup" / "bin" / "ghc"))
        # ... and the finder itself must survive it end to end.
        with _mock.patch.object(
            Path, "is_file", side_effect=PermissionError(13, "denied")
        ):
            self.assertIsNone(_find_ghc("9.14", "PINNED_GHC914_W239_MISSING"))

    def test_zero_hi_o(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()


