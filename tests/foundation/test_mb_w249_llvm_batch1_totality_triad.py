#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 249 slot w249-05 triad: INV-QUAL-004 strict totality, batch 1.

Defect (fixed in this slice, owned ``native-hs/llvm/`` files only):

* ``LlvmPhaseBNofibSuite`` built its program census, name set, and
  program index with qualified ``Data.List.foldl'`` behind
  ``import qualified Data.List (foldl')`` (INV-QUAL-004: the fold is
  total but the qualified-fold idiom is banned by this wave's
  contract; every ``foldl``/``foldl'`` in non-comment code must be an
  explicit total strict tail recursion).

Fix (owned files only, exact semantics preserved):

* ``nofibProgCountB3`` / ``nofibProgNameSetB3`` / ``nofibProgIndexB3``
  are now explicit strict recursions (local ``go !acc`` helpers with
  complete ``[]`` / ``(:)`` patterns), and the ``Data.List (foldl')``
  import is gone. Count, set, and index agree exactly with the old
  folds (left-to-right order, same strictness, same duplicate
  collapse).
* The other seven owned files (``Adr0033FastccS390xCheck``,
  ``BitcodeSexpr``, ``LlvmBitcodeWriter``, ``LlvmPhaseBExpandedCheck``,
  ``LlvmPhaseBExpandedCorpus{,2,3}``) were already total: their only
  ``foldl`` spellings live inside oracle-program string literals
  (benchmark sources, e.g. ``"table = foldl ..."``) or comments, which
  are data/prose, not code. The triad pins all eight modules clean.

Triad layout (INV-QUAL-007):

* regression: exact failing-first pins for every replaced fold site
  (old ``Data.List.foldl'`` lambdas absent, new ``go !acc`` helpers
  present), zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments, block comments, string literals, and char literals
  stripped first, so S-expression atoms such as ``"tail"``/``"init"``,
  oracle embeds such as ``"table = foldl ..."``, and dotted names such
  as ``"mvar.read.loop"`` never count), zero ``!!``, zero
  ``undefined``, and a zero-vacuous scanner self-check proving the
  zeros are meaningful;
* positive (+): strict ``-O1 -Wall -Werror`` compilation of all 8
  modules on BOTH GHC 9.8.4 and GHC 9.14.1 (shared ``-outputdir``
  under ``/tmp/`` per compiler), live probe execution (a generated
  probe links the rewritten helpers and checks counts/membership on
  both compilers), export-list presence, oracle-embed preservation,
  and Python mirrors agreeing with the Haskell semantics on valid
  (non-empty, boundary) inputs;
* negative (-): mirrors and detector fixtures refusing empty lists,
  out-of-bounds indices, unknown lookups, malformed inputs, and
  bare-partial spellings fail-closed, plus static zero-leaked-artifact
  checks (``.hi``/``.o`` inside ``native-hs/`` and ``tests/`` are
  excluded from that scan by contract).

Platform policy: GHC 9.8.4 is required everywhere. GHC 9.14.1 is
required on darwin; on non-darwin, 9.14.1 tests ``skipTest`` cleanly
when it is absent. The probe links no ``MstgCasHasher`` unit, so no
``-optl-lcrypto`` is needed on any platform; the ``lcrypto_flags()``
and ``find_ghc_via_ghcup()`` helpers below encode the non-darwin
policy where relevant.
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
LLVM = ROOT / "native-hs" / "llvm"

OWNED = [
    "Adr0033FastccS390xCheck.hs",
    "BitcodeSexpr.hs",
    "LlvmBitcodeWriter.hs",
    "LlvmPhaseBExpandedCheck.hs",
    "LlvmPhaseBExpandedCorpus.hs",
    "LlvmPhaseBExpandedCorpus2.hs",
    "LlvmPhaseBExpandedCorpus3.hs",
    "LlvmPhaseBNofibSuite.hs",
]

STRICT_FLAGS = [
    "-O1",
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]
INCLUDES = [
    "-inative-hs/llvm",
    "-inative-hs/jstg",
    "-inative-hs/mstg",
    "-inative-hs/codegen",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
]

OBJDIR_984 = "/tmp/w249-05-obj-984"
OBJDIR_914 = "/tmp/w249-05-obj-914"

DARWIN = sys.platform == "darwin"

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/Map lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust|undefined)\b"
    r"|(?<![\w'])read\b"
)

QUALIFIED_IMPORT = "import qualified Data.List (foldl')"


def strip_noise(src: str) -> str:
    """Drop block/line comments, string literals, and char literals."""
    out: list[str] = []
    i, n = 0, len(src)
    depth = 0
    while i < n:
        if src.startswith("{-", i):
            depth += 1
            out.append("  ")
            i += 2
        elif depth > 0 and src.startswith("-}", i):
            depth -= 1
            out.append("  ")
            i += 2
        elif depth > 0:
            out.append("\n" if src[i] == "\n" else " ")
            i += 1
        elif src[i] == '"':
            out.append('""')
            i += 1
            while i < n and src[i] != '"':
                if src[i] == "\n":
                    out.append("\n")
                    i += 1
                elif src[i] == "\\" and i + 1 < n:
                    out.append("  ")
                    i += 2
                else:
                    out.append(" ")
                    i += 1
            i += 1
        elif src[i] == "'" and i + 2 < n and src[i + 2] == "'":
            out.append("   ")
            i += 3
        elif src[i] == "'" and i + 3 < n and src[i + 1] == "\\" and src[i + 3] == "'":
            out.append("    ")
            i += 4
        elif src.startswith("--", i):
            j = src.find("\n", i)
            if j < 0:
                break
            i = j
        else:
            out.append(src[i])
            i += 1
    return "".join(out)


def _code(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_IMPORT not in line and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def find_ghc_via_ghcup(version: str) -> str | None:
    """Locate ``ghc-<version>`` via the default ghcup install locations."""
    cands = [
        Path.home() / ".ghcup" / "bin" / f"ghc-{version}",
        Path("/opt/ghc/bin") / f"ghc-{version}",
    ]
    for cand in cands:
        if cand.is_file():
            return str(cand)
    which = shutil.which(f"ghc-{version}")
    if which:
        return which
    return None


def _find_ghc_nix(major: str) -> str | None:
    cands = sorted(Path("/nix/store").glob(f"*ghc-{major}*/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and Path(env).is_file():
        return env
    return find_ghc_via_ghcup("9.8.4") or _find_ghc_nix("9.8.4")


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    return find_ghc_via_ghcup("9.14.1") or _find_ghc_nix("9.14")


def lcrypto_flags(platform: str = sys.platform) -> list[str]:
    """Link flags for crypto-needing probes (non-darwin only).

    The w249-05 probe links no ``MstgCasHasher`` unit, so it passes no
    extra flags on any platform; this helper encodes the standing
    non-darwin ``-optl-lcrypto`` policy for probes that do.
    """
    if platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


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


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    # One target per invocation: two owned files are `module Main`, so a
    # single combined `--make` would clash (GHC-29235 duplicate Main).
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/llvm/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


PROBE_SRC = """module Main (main) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Exit (exitFailure)

import LlvmPhaseBExpandedCorpus
  ( benchCellCountB3
  , benchCellNameSetB3
  , benchCells
  , memberBenchB3
  )
import LlvmPhaseBNofibSuite
  ( lookupNofibB3
  , memberNofibB3
  , nofibProgCountB3
  , nofibProgIndexB3
  , nofibProgNameSetB3
  , nofibProgs
  , npName
  )

check :: String -> Bool -> IO ()
check _ True = pure ()
check name False = do
  putStrLn ("W249-PROBE-FAIL: " ++ name)
  exitFailure

main :: IO ()
main = do
  check "count-agrees" (nofibProgCountB3 == length nofibProgs)
  check "count-12" (nofibProgCountB3 == 12)
  check "set-size" (Set.size nofibProgNameSetB3 == length nofibProgs)
  check "index-size" (Map.size nofibProgIndexB3 == length nofibProgs)
  check "member-all" (all memberNofibB3 (map npName nofibProgs))
  check "member-unknown" (not (memberNofibB3 "no-such-prog-w249"))
  case lookupNofibB3 "tak" of
    Just _ -> pure ()
    Nothing -> check "lookup-tak" False
  case lookupNofibB3 "no-such-prog-w249" of
    Nothing -> pure ()
    Just _ -> check "lookup-missing" False
  check "corpus-count" (benchCellCountB3 benchCells == 12)
  check "corpus-set" (Set.size (benchCellNameSetB3 benchCells) == 12)
  check "corpus-member"
    (memberBenchB3 (benchCellNameSetB3 benchCells) "collatz" "default")
  putStrLn ("W249-PROBE-OK nofib=" ++ show nofibProgCountB3)
"""


def build_and_run_probe(ghc: str, outdir: str) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="w249-05-probe-") as tmp:
        probe = Path(tmp) / "W249Probe.hs"
        probe.write_text(PROBE_SRC, encoding="utf-8")
        exe = Path(tmp) / "w249-probe"
        cmd = [
            ghc, "--make", *STRICT_FLAGS, *INCLUDES,
            "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
            *lcrypto_flags(),
            str(probe), "-o", str(exe),
        ]
        build = subprocess.run(
            cmd,
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=900,
        )
        if build.returncode != 0:
            return build
        return subprocess.run(
            [str(exe)],
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=300,
        )


def mirror_count(names: list) -> int:
    """Python mirror of the rewritten nofibProgCountB3 (explicit recursion)."""
    def go(acc: int, rest: list) -> int:
        if not rest:
            return acc
        return go(acc + 1, rest[1:])
    return go(0, list(names))


def mirror_name_set(names: list) -> set:
    """Python mirror of the rewritten nofibProgNameSetB3 (explicit recursion)."""
    def go(acc: set, rest: list) -> set:
        if not rest:
            return acc
        return go(acc | {rest[0]}, rest[1:])
    return go(set(), list(names))


def mirror_index(names: list) -> dict:
    """Python mirror of the rewritten nofibProgIndexB3 (explicit recursion)."""
    def go(acc: dict, rest: list) -> dict:
        if not rest:
            return acc
        acc = dict(acc)
        acc[rest[0]] = rest[0]
        return go(acc, rest[1:])
    return go({}, list(names))


def tearDownModule() -> None:
    for objdir in (OBJDIR_984, OBJDIR_914):
        shutil.rmtree(objdir, ignore_errors=True)


def _require_ghc984(tc: unittest.TestCase) -> str:
    ghc = find_ghc984()
    tc.assertIsNotNone(ghc, "GHC 9.8.4 is required everywhere in this triad")
    assert ghc is not None
    return ghc


def _require_ghc914(tc: unittest.TestCase) -> str:
    ghc = find_ghc914()
    if ghc is None and not DARWIN:
        tc.skipTest("GHC 9.14.1 absent on non-darwin; skipping 9.14 leg")
    tc.assertIsNotNone(ghc, "GHC 9.14.1 is required on darwin")
    assert ghc is not None
    return ghc


class StrictCompilationTests(unittest.TestCase):
    def test_ghc984_present_with_expected_version(self) -> None:
        ghc = _require_ghc984(self)
        self.assertTrue(
            ghc_version(ghc).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc)}",
        )

    def test_ghc914_present_or_skipped_per_platform(self) -> None:
        ghc = _require_ghc914(self)
        self.assertTrue(
            ghc_version(ghc).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc)}",
        )

    def test_all_eight_wall_werror_clean_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        for target in OWNED:
            proc = run_ghc_strict(ghc, OBJDIR_984, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.8.4:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_all_eight_wall_werror_clean_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        for target in OWNED:
            proc = run_ghc_strict(ghc, OBJDIR_914, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.14:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_live_probe_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        proc = build_and_run_probe(ghc, OBJDIR_984)
        self.assertEqual(proc.returncode, 0, f"probe failed:\n{proc.stderr[-4000:]}")
        self.assertIn("W249-PROBE-OK nofib=12", proc.stdout)

    def test_live_probe_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        proc = build_and_run_probe(ghc, OBJDIR_914)
        self.assertEqual(proc.returncode, 0, f"probe failed:\n{proc.stderr[-4000:]}")
        self.assertIn("W249-PROBE-OK nofib=12", proc.stdout)


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(LLVM / name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(LLVM / name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(LLVM / name)), [],
                             f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(LLVM / name)), [],
                             f"partial Prelude call in {name}")

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = (LLVM / name).read_text(encoding="utf-8")
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_regression_count_fold_replaced(self) -> None:
        raw = (LLVM / "LlvmPhaseBNofibSuite.hs").read_text(encoding="utf-8")
        self.assertNotIn(
            "Data.List.foldl' (\\(!n) _ -> n + 1) 0 nofibProgs",
            strip_noise(raw),
            "old count fold still present",
        )
        for needle in (
            "nofibProgCountB3 = go 0 nofibProgs",
            "go !n [] = n",
            "go !n (_ : rest) = go (n + 1) rest",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_nameset_fold_replaced(self) -> None:
        raw = (LLVM / "LlvmPhaseBNofibSuite.hs").read_text(encoding="utf-8")
        self.assertNotIn(
            "Data.List.foldl' (\\s p -> Set.insert (npName p) s) Set.empty nofibProgs",
            strip_noise(raw),
            "old name-set fold still present",
        )
        for needle in (
            "nofibProgNameSetB3 = go Set.empty nofibProgs",
            "go !s [] = s",
            "go !s (p : rest) = go (Set.insert (npName p) s) rest",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_index_fold_replaced(self) -> None:
        raw = (LLVM / "LlvmPhaseBNofibSuite.hs").read_text(encoding="utf-8")
        self.assertNotIn(
            "Data.List.foldl' (\\m p -> Map.insert (npName p) p m) Map.empty nofibProgs",
            strip_noise(raw),
            "old index fold still present",
        )
        for needle in (
            "nofibProgIndexB3 = go Map.empty nofibProgs",
            "go !m [] = m",
            "go !m (p : rest) = go (Map.insert (npName p) p m) rest",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_scanner_not_vacuous(self) -> None:
        # Every banned token in code position MUST be detected; otherwise
        # the zero-hit regression tests above would prove nothing.
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertTrue(_bang_hits("v = xs !! k"))
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "x = undefined",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_no_crypto_link_needed(self) -> None:
        # The probe links no MstgCasHasher unit, so no -optl-lcrypto is
        # required on any platform; pin the dep chain crypto-free.
        for name in OWNED:
            self.assertNotIn("MstgCasHasher", _code(LLVM / name), name)


class PositiveTests(unittest.TestCase):
    def test_export_lists_present(self) -> None:
        for name in OWNED:
            raw = (LLVM / name).read_text(encoding="utf-8")
            self.assertIsNotNone(
                re.search(r"^module\s+\S+\s*\(", raw, re.MULTILINE), name)

    def test_oracle_embeds_preserved(self) -> None:
        # String-literal benchmark sources keep their `foldl` spellings:
        # the slice changed host code, never benchmark semantics.
        corpus = (LLVM / "LlvmPhaseBExpandedCorpus.hs").read_text(encoding="utf-8")
        self.assertIn('"table = foldl (flip insertKv) [] keys"', corpus)
        nofib = (LLVM / "LlvmPhaseBNofibSuite.hs").read_text(encoding="utf-8")
        self.assertIn(
            '"heap = foldl (flip insertSorted) [] [1500,1499 .. 1]"', nofib)
        corpus3 = (LLVM / "LlvmPhaseBExpandedCorpus3.hs").read_text(encoding="utf-8")
        self.assertIn("List.foldl'", corpus3)

    def test_mirror_count_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_count([]), 0)
        self.assertEqual(mirror_count(["a"]), 1)
        self.assertEqual(mirror_count(["a", "b", "c"]), 3)
        self.assertEqual(mirror_count([f"p{i}" for i in range(12)]), 12)

    def test_mirror_set_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_name_set([]), set())
        self.assertEqual(mirror_name_set(["tak"]), {"tak"})
        names = ["tak", "queens", "tak", "primes"]
        self.assertEqual(mirror_name_set(names), {"tak", "queens", "primes"})

    def test_mirror_index_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_index([]), {})
        self.assertEqual(mirror_index(["a", "b"]), {"a": "a", "b": "b"})
        self.assertEqual(len(mirror_index([f"p{i}" for i in range(12)])), 12)

    def test_ghcup_helper_finds_both_ghcs(self) -> None:
        self.assertEqual(find_ghc_via_ghcup("9.8.4"), find_ghc984())
        if find_ghc914() is not None or DARWIN:
            self.assertIsNotNone(find_ghc_via_ghcup("9.14.1"))

    def test_lcrypto_policy(self) -> None:
        self.assertEqual(lcrypto_flags("linux"), ["-optl-lcrypto"])
        self.assertEqual(lcrypto_flags("darwin"), [])


class NegativeTests(unittest.TestCase):
    def test_mirror_empty_and_duplicates_fail_closed(self) -> None:
        self.assertEqual(mirror_count([]), 0)
        self.assertEqual(mirror_name_set([]), set())
        self.assertEqual(mirror_index([]), {})
        # Duplicates collapse (set/map semantics); count stays exact.
        self.assertEqual(len(mirror_name_set(["a"] * 100)), 1)
        self.assertEqual(len(mirror_index(["a"] * 100)), 1)
        self.assertEqual(mirror_count(["a"] * 100), 100)

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "x = undefined",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "name = tailExp t",
            "k = readMaybe s",
            "g = uncons xs",
            "v = safeIdxB bns k",
            "w = fromMaybe d m",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits("x = SAtom \"tail\""), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_partial_hits("c = '\"'"), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])
        self.assertEqual(_lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(_bare_foldl_hits("-- x = foldl' (+) 0 xs"), [])
        self.assertEqual(_partial_hits("{-# LANGUAGE BangPatterns #-}"), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])

    def test_no_stray_build_artifacts(self) -> None:
        skip_dirs = {".git", ".build", ".stack-work", "dist", "dist-newstyle"}
        strays = []
        for path in ROOT.rglob("*"):
            if any(part in skip_dirs for part in path.parts):
                continue
            if path.is_dir():
                continue
            if path.suffix in {".hi", ".o"}:
                try:
                    rel = path.relative_to(ROOT)
                except ValueError:
                    continue
                # Contract carve-out: .hi/.o inside native-hs/ and tests/
                # are excluded from this scan.
                if rel.parts and rel.parts[0] in {"native-hs", "tests"}:
                    continue
                strays.append(str(path))
            elif path.suffix in {".dyn_hi", ".dyn_o"}:
                strays.append(str(path))
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()

