#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 226 triad: strict totality audit across the unified-driver demo slice.

Owned ``native-hs/driver/`` modules (unified-ghc-single-binary /
Goal 0037 / INV-QUAL-004):

* ``DemoHighlightsAccept`` — differential acceptance verdicts,
* ``DemoHighlightsCatalog`` — seven-app manifest table,
* ``DemoHighlightsCli`` — pinned CLI vectors and triad checks,
* ``DemoHighlightsMain`` — operator CLI entry point,
* ``NofibScalingCheck`` — scaling dataset auditor,
* ``NofibScalingRunner`` — multi-speed scaling runner,
* ``PerfMstgDriverB3Check`` — driver-speed equivalence probe,
* ``BundleCliVerify`` — bundle manifest-line verifier.

Audit outcome: two owned modules carried real partial spellings and
were repaired with behaviour-identical total helpers (comments and
``Note [...]`` blocks preserved):

* ``DemoHighlightsAccept`` used bare ``Data.List.foldl'`` behind
  ``import qualified Data.List (foldl')``; the count pass is now a
  strict structural recursion (``countVerdicts`` with bang patterns).
* ``PerfMstgDriverB3Check`` used ``init`` (``moduleOfRef``), ``last``
  (``oldEntryModule``) and ``(!!)`` (flush corpus probe); they are now
  ``unsnoc``-based splitting, ``lastMaybe`` and ``indexMaybe``.

The other six modules were already total in real code (``reads``-based
``readReps``, ``readFile``/``readIORef`` IO, total ``Maybe`` lookups).
All remaining ``head``/``tail``/``last``/``read``-shaped tokens live
inside ``--`` comments or string literals and are preserved verbatim.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/``(!!)``/partial
  tokens (comments and string literals stripped first), exact total
  shapes present, strict ``-Wall -Werror`` compilation of all 8
  modules (each with a tempdir ``-outputdir``/``-hidir``/``-odir``/
  ``-o``) on BOTH GHC 9.8.4 and GHC 9.14, zero ``.hi``/``.o`` under
  ``native-hs/``, plus a runnable strict probe and the self-contained
  check binaries;
* positive (+): Python mirrors agree with the total shapes on valid
  (non-empty, boundary) inputs, preserved corpus constants (7 apps,
  7 CLI vectors, 12 NoFib programs), and probe/check-binary success
  cases;
* negative (-): mirrors and probe refuse empty/unknown/malformed
  inputs fail-closed, plus detector fixtures refusing bare-partial
  spellings while ignoring oracle strings and comments.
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
DRIVER = ROOT / "native-hs" / "driver"

OWNED = [
    "DemoHighlightsAccept.hs",
    "DemoHighlightsCatalog.hs",
    "DemoHighlightsCli.hs",
    "DemoHighlightsMain.hs",
    "NofibScalingCheck.hs",
    "NofibScalingRunner.hs",
    "PerfMstgDriverB3Check.hs",
    "BundleCliVerify.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/driver",
    "-inative-hs/jstg",
    "-inative-hs/mstg",
    "-inative-hs/ghcd",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; reads/readFile/readIORef never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def owned_text(name: str) -> str:
    return (DRIVER / name).read_text(encoding="utf-8")


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if BARE_FOLDL_RE.search(line)]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _is_file(path: Path) -> bool:
    """Fail-closed existence probe (macOS ``.ghcup`` shims may raise)."""
    try:
        return path.is_file()
    except OSError:
        return False


def find_ghc(version: str) -> str | None:
    """Resolve one GHC by version: env pin, nix store, ghcup, then PATH."""
    env = os.environ.get("PINNED_GHC" + version.replace(".", ""), "")
    if env and _is_file(Path(env)):
        return env
    store = Path("/nix/store")
    try:
        is_store_dir = store.is_dir()
    except OSError:
        is_store_dir = False
    if is_store_dir:
        try:
            found = sorted(store.glob(f"*ghc-{version}*/bin/ghc*"))
        except OSError:
            found = []
        for cand in found:
            try:
                if cand.is_file() and os.access(cand, os.X_OK):
                    return str(cand)
            except OSError:
                continue
    cands = [
        Path.home() / ".ghcup" / "bin" / f"ghc-{version}",
        Path.home() / ".ghcup" / "bin" / "ghc",
        Path(f"/opt/ghc/{version}/bin/ghc-{version}"),
    ]
    for cand in cands:
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    return shutil.which(f"ghc-{version}") or shutil.which("ghc")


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


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def base_env() -> dict[str, str]:
    return dict(os.environ)


# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact total shapes --------------------------
    "r-cli-triad",
    "r-cli-counts",
    "r-catalog-count",
    "r-catalog-covers",
    "r-closure-sorted",
    "r-accept-count",
    "r-accept-agree",
    "r-verify-selfcheck",
    "r-parse-roundtrip",
    "r-vector-names",
    # -- positive: preserved driver behavior ---------------------
    "p-normalise",
    "p-compare",
    "p-label-match",
    "p-label-diff",
    "p-blocker-total",
    "p-manifest-fields",
    # -- negative: fail-closed refusals ----------------------------
    "n-empty-oracle",
    "n-nonzero-rc",
    "n-diverging",
    "n-malformed-line",
]

PROBE = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import BundleCliVerify
  (ManifestLine (..), bundleCliVerifySelfCheck, parseManifestLine)
import DemoHighlightsAccept (allMatch, renderResultsJson, verdictLabel, verdictOf)
import DemoHighlightsBuilder (SliceOutcome (..))
import DemoHighlightsCatalog
  (AppManifest (..), AppName (..), allApps, appManifest, catalog,
   closureTarballs, closureUnits)
import DemoHighlightsCli
  (CliVector (..), clamMatch, classifyBlocker, cliVectors, compareCli,
   negativeCases, normalizeCliOutput, triadChecks)
import InTreeMstgPipeline (SelfCheckItem (..))

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W226 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectEq
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> a -> IO ()
expectEq ref name want got
  | want == got = report ref name True (show got)
  | otherwise =
      report ref name False ("want " ++ show want ++ " got " ++ show got)

mkOutcome :: String -> Bool -> SliceOutcome
mkOutcome name m = SliceOutcome
  { soSlice = name
  , soApp = AppHscolour
  , soUnitId = "u"
  , soNativeRc = 0
  , soNativeMs = 1
  , soNativeRunMs = 1
  , soNativeWarmMs = 0
  , soJvmRc = 0
  , soJvmMs = 2
  , soJvmRunMs = 2
  , soJvmWarmMs = 0
  , soJvm2Rc = 0
  , soJvm2Ms = 3
  , soJvm2RunMs = 3
  , soJvm2WarmMs = 0
  , soDocsEmitted = 1
  , soDocsLinked = 1
  , soNativeOut = "out\n"
  , soJvmOut = "out\n"
  , soJvm2Out = "out\n"
  , soDetail = "ok"
  , soMatch = m
  }

manifestLine :: String
manifestLine = "manifest: legs=2 key=K executables=E emitted=1 reused=0"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  let vMatch = verdictOf (mkOutcome "s1" True)
      vDiff = verdictOf (mkOutcome "s2" False)
      doc = renderResultsJson "gen" "tool" "jvm" "jvm2" [vMatch, vDiff]
  -- -- regression: exact total shapes ---------------------------
  expectEq ref "r-cli-triad" True (all snd triadChecks)
  expectEq ref "r-cli-counts" (7, 3) (length cliVectors, length negativeCases)
  expectEq ref "r-catalog-count" 7 (length catalog)
  expectEq ref "r-catalog-covers" True
    (all (\a -> amApp (appManifest a) == a) allApps)
  expectEq ref "r-closure-sorted" (closureUnits, closureTarballs)
    (sort closureUnits, sort closureTarballs)
  expectEq ref "r-accept-count" True
    ("\"slices\": 2" `isInfixOf` doc && "\"matched\": 1" `isInfixOf` doc)
  expectEq ref "r-accept-agree" (True, False, True)
    (allMatch [vMatch], allMatch [vMatch, vDiff], allMatch [])
  expectEq ref "r-verify-selfcheck" True
    (all sciPassed bundleCliVerifySelfCheck)
  expectEq ref "r-parse-roundtrip"
    (Just (ManifestLine "2" "K" "E" "1" "0"))
    (parseManifestLine manifestLine)
  -- -- positive: preserved driver behavior ------------------------
  expectEq ref "p-normalise" "a\nb\n" (normalizeCliOutput "a\r\nb  \n")
  expectEq ref "p-compare" True
    (clamMatch (compareCli "x\n" 0 "x\n" 0))
  expectEq ref "p-label-match" "MATCH byte-identical" (verdictLabel vMatch)
  expectEq ref "p-label-diff" True ("DIFF" `isInfixOf` verdictLabel vDiff)
  expectEq ref "p-blocker-total" 7 (length (map classifyBlocker allApps))
  expectEq ref "p-manifest-fields" (Just "2")
    (fmap mlLegs (parseManifestLine manifestLine))
  -- -- negative: fail-closed refusals ------------------------------
  expectEq ref "n-empty-oracle" False
    (clamMatch (compareCli "" 0 "" 0))
  expectEq ref "n-nonzero-rc" False
    (clamMatch (compareCli "x" 0 "x" 1))
  expectEq ref "n-diverging" False
    (clamMatch (compareCli "alpha" 0 "MUTATED" 0))
  expectEq ref "n-malformed-line" Nothing
    (parseManifestLine "manifest: legs=2")
  -- vector names stay non-empty (pinned contract)
  expectEq ref "r-vector-names" True
    (all (not . null . cvName) cliVectors)
  fails <- readIORef ref
  putStrLn ("W226 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w226-driver-demo-total-probe: FAILURES" >> exitFailure
    else return ()
"""


def mirror_count_verdicts(matches: list[bool]) -> tuple[int, int]:
    """Python mirror of `countVerdicts` (strict single pass, no foldl')."""
    total = 0
    matched = 0
    for m in matches:
        total += 1
        if m:
            matched += 1
    return (total, matched)


def mirror_last_maybe(xs: list[str]) -> str | None:
    """Python mirror of `lastMaybe` (total `last`)."""
    acc = None
    for x in xs:
        acc = x
    return acc


def mirror_index_maybe(n: int, xs: list[str]) -> str | None:
    """Python mirror of `indexMaybe` (total `(!!)`)."""
    if n < 0:
        return None
    if n < len(xs):
        return xs[n]
    return None


def mirror_rstrip(line: str) -> str:
    """Python mirror of the single-pass `rstrip` in `normalizeCliOutput`."""
    kept = 0
    for i, c in enumerate(line, start=1):
        if c != " ":
            kept = i
    return line[:kept]


def mirror_normalize(out: str) -> str:
    """Python mirror of `normalizeCliOutput` (CR strip, rstrip, unlines)."""
    stripped = out.replace("\r", "")
    parts = stripped.split("\n")
    if parts and parts[-1] == "":
        parts = parts[:-1]
    if not parts:
        return ""
    return "\n".join(mirror_rstrip(line) for line in parts) + "\n"


def mirror_read_reps(s: str) -> int | None:
    """Python mirror of `readReps` (fully-consumed `Int`, negatives kept)."""
    if not s:
        return None
    body = s[1:] if s[0] in ("+", "-") else s
    if not body or not all(c.isdigit() for c in body):
        return None
    try:
        return int(s)
    except ValueError:
        return None


class SourcePinsTest(unittest.TestCase):
    """Regression: zero partial calls in owned code."""

    def test_no_bare_foldl_in_code(self) -> None:
        for name in OWNED:
            with self.subTest(file=name):
                self.assertEqual(
                    _bare_foldl_hits(owned_text(name)), [],
                    "bare foldl' in " + name)

    def test_no_foldl_anywhere_in_code(self) -> None:
        for name in OWNED:
            with self.subTest(file=name):
                clean = strip_noise(owned_text(name))
                self.assertNotIn("foldl'", clean, "foldl' in " + name)

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            with self.subTest(file=name):
                self.assertEqual(
                    _lazy_foldl_hits(owned_text(name)), [],
                    "lazy foldl in " + name)

    def test_zero_bang(self) -> None:
        for name in OWNED:
            with self.subTest(file=name):
                self.assertEqual(
                    _bang_hits(owned_text(name)), [], "(!!) in " + name)

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            with self.subTest(file=name):
                self.assertEqual(
                    _partial_hits(owned_text(name)), [],
                    "partial Prelude call in " + name)

    def test_total_shapes_present(self) -> None:
        accept = owned_text("DemoHighlightsAccept.hs")
        for needle in (
            "countVerdicts",
            "go !n !m [] = (n, m)",
            "go !n !m (sv : rest)",
        ):
            self.assertIn(needle, accept, f"missing total shape: {needle}")
        check = owned_text("PerfMstgDriverB3Check.hs")
        for needle in (
            "lastMaybe",
            "indexMaybe",
            "unsnoc parts",
            "indexMaybe 2 flushCorpus",
            "go 0 (y : _) = Just y",
        ):
            self.assertIn(needle, check, f"missing total shape: {needle}")

    def test_note_blocks_preserved(self) -> None:
        accept = owned_text("DemoHighlightsAccept.hs")
        self.assertIn("B3: single-pass", accept)
        catalog = owned_text("DemoHighlightsCatalog.hs")
        self.assertIn("B3: single-pass", catalog)
        cli = owned_text("DemoHighlightsCli.hs")
        self.assertIn("Note [DemoHighlightsCli vectors]", cli)
        verify = owned_text("BundleCliVerify.hs")
        self.assertIn(
            "Note [Unified driver bundle CLI verification]", verify)


class PositiveTests(unittest.TestCase):
    """Positive (+): mirrors agree with the total shapes on valid inputs."""

    def test_mirror_count_verdicts_agrees(self) -> None:
        self.assertEqual(mirror_count_verdicts([]), (0, 0))
        self.assertEqual(mirror_count_verdicts([True]), (1, 1))
        self.assertEqual(mirror_count_verdicts([True, False, True]), (3, 2))
        self.assertEqual(mirror_count_verdicts([False, False]), (2, 0))

    def test_mirror_last_maybe_agrees(self) -> None:
        self.assertEqual(mirror_last_maybe(["A.main"]), "A.main")
        self.assertEqual(mirror_last_maybe(["a", "b", "c"]), "c")

    def test_mirror_index_maybe_agrees(self) -> None:
        rows = ["k1", "k2", "k3", "k4"]
        self.assertEqual(mirror_index_maybe(0, rows), "k1")
        self.assertEqual(mirror_index_maybe(2, rows), "k3")
        self.assertEqual(mirror_index_maybe(3, rows), "k4")

    def test_mirror_normalize_agrees(self) -> None:
        self.assertEqual(mirror_normalize("a\r\nb  \n"), "a\nb\n")
        self.assertEqual(mirror_normalize("x\n"), "x\n")
        self.assertEqual(mirror_normalize("41\n1\n2\n"), "41\n1\n2\n")

    def test_mirror_read_reps_agrees(self) -> None:
        self.assertEqual(mirror_read_reps("3"), 3)
        self.assertEqual(mirror_read_reps("-2"), -2)
        self.assertEqual(mirror_read_reps("0"), 0)

    def test_corpus_constants_preserved(self) -> None:
        cli = owned_text("DemoHighlightsCli.hs")
        for needle in (
            "hscolour-html-cli",
            "alex-charset-cli",
            "happy-nameset-cli",
            "shellcheck-ast-cli",
            "cabal-version-cli",
            "ghcup-tar-cli",
            "pandoc-doc-cli",
        ):
            self.assertIn(needle, cli, f"lost CLI vector: {needle}")
        catalog = owned_text("DemoHighlightsCatalog.hs")
        for needle in (
            "AppHscolour",
            "AppAlex",
            "AppHappy",
            "AppShellCheck",
            "AppCabalInstall",
            "AppGhcup",
            "AppPandoc",
        ):
            self.assertIn(needle, catalog, f"lost app: {needle}")


class NegativeTests(unittest.TestCase):
    """Negative (-): mirrors refuse degenerate inputs; detectors bite."""

    def test_mirror_refuses_degenerate_inputs(self) -> None:
        self.assertIsNone(mirror_last_maybe([]))
        self.assertIsNone(mirror_index_maybe(2, []))
        self.assertIsNone(mirror_index_maybe(4, ["a", "b"]))
        self.assertIsNone(mirror_index_maybe(-1, ["a"]))
        self.assertEqual(mirror_normalize(""), "")
        self.assertIsNone(mirror_read_reps(""))
        self.assertIsNone(mirror_read_reps("12x"))
        self.assertIsNone(mirror_read_reps("1.5"))
        self.assertIsNone(mirror_read_reps("abc"))
        self.assertIsNone(mirror_read_reps("--3"))

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_ignores_oracle_strings_and_comments(self) -> None:
        self.assertEqual(_bare_foldl_hits('x = "foldl\' sq 0"'), [])
        self.assertEqual(_bare_foldl_hits("x = 1 -- foldl' tail last"), [])
        self.assertEqual(_bang_hits('x = "a !! b"'), [])
        self.assertEqual(_partial_hits('x = "head tail last"'), [])
        self.assertEqual(_partial_hits("x = 1 -- head tail last read"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        self.assertTrue(_partial_hits("y = head xs"))
        self.assertTrue(_partial_hits("y = tail xs"))
        self.assertTrue(_partial_hits("y = init xs"))
        self.assertTrue(_partial_hits("y = last xs"))
        self.assertTrue(_partial_hits("y = read s"))
        self.assertTrue(_partial_hits("y = fromJust m"))
        self.assertTrue(_bang_hits("y = xs !! 0"))
        self.assertTrue(_lazy_foldl_hits("y = foldl (+) 0 xs"))


class StrictCompilationTests(unittest.TestCase):
    """Strict -Wall -Werror build of the eight owned modules on both GHCs.

    Every owned module builds in its own tempdir ``-outputdir`` (with
    matching ``-hidir``/``-odir`` and ``-o``) so zero ``.hi``/``.o``
    land under ``native-hs/``.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs: dict[str, str | None] = {
            "9.8.4": find_ghc("9.8.4"),
            "9.14": find_ghc("9.14"),
        }
        cls.env = base_env()
        cls.results: dict[str, subprocess.CompletedProcess[str]] = {}
        for version, ghc in cls.ghcs.items():
            if ghc is None:
                continue
            for name in OWNED:
                stem = name.removesuffix(".hs")
                tmp = tempfile.mkdtemp(prefix=f"w226-driver-demo-total-{version}-")
                obj = os.path.join(tmp, "obj")
                os.makedirs(obj, exist_ok=True)
                cls.results[f"{version}/{stem}"] = run(
                    [ghc, "--make", "-c", *INCLUDES, "-package", "ghc",
                     f"native-hs/driver/{name}", *STRICT_FLAGS,
                     "-outputdir", obj, "-hidir", obj, "-odir", obj,
                     "-o", os.path.join(obj, stem + ".o")],
                    cls.env,
                    timeout=900,
                )

    def test_both_ghcs_found_with_expected_versions(self) -> None:
        for version, ghc in self.ghcs.items():
            self.assertIsNotNone(ghc, f"no GHC {version} available")
            assert ghc is not None
            got = ghc_version(ghc)
            self.assertTrue(
                got.startswith(version),
                f"GHC {version} gate ran on {got}")

    def test_strict_clean_all_owned_both_ghcs(self) -> None:
        for key, proc in self.results.items():
            with self.subTest(target=key):
                self.assertEqual(
                    proc.returncode, 0,
                    msg=f"strict build failed for {key}:\n" + proc.stdout[-4000:])

    def test_no_stray_build_products_in_repo(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class StrictProbeTest(unittest.TestCase):
    """Strict probe build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w226-driver-demo-total-probe-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W226DriverDemoTotalProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        cls.env = base_env()
        ghc = find_ghc("9.14") or find_ghc("9.8.4")
        cls.ghc = ghc
        cls.probe_bin = tmp / "bin" / "w226-driver-demo-total-probe"
        cls.b3_bin = tmp / "bin" / "w226-b3check"
        cls.demo_bin = tmp / "bin" / "w226-demo-highlights"
        cls.nofib_bin = tmp / "bin" / "w226-nofib-run"
        obj = tmp / "obj"
        if ghc is None:
            cls.build_proc = None
            cls.probe_proc = None
            cls.probe_output = ""
            cls.b3_proc = None
            cls.b3_output = ""
            cls.demo_proc = None
            cls.nofib_proc = None
            return
        cls.build_proc = run(
            [ghc, "--make", "-O1", *STRICT_FLAGS,
             *INCLUDES, "-package", "ghc",
             "-i" + str(tmp), str(probe),
             "-outputdir", str(obj),
             "-hidir", str(obj), "-odir", str(obj),
             "-o", str(cls.probe_bin)],
            cls.env,
            timeout=900,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], cls.env, timeout=600)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""
        # Self-contained check binaries and pure CLI legs.
        cls.b3_proc = None
        cls.b3_output = ""
        b3_build = run(
            [ghc, "--make", "-O1", *STRICT_FLAGS,
             *INCLUDES, "-package", "ghc",
             "native-hs/driver/PerfMstgDriverB3Check.hs",
             "-outputdir", str(obj),
             "-hidir", str(obj), "-odir", str(obj),
             "-o", str(cls.b3_bin)],
            cls.env,
            timeout=900,
        )
        if b3_build.returncode == 0:
            cls.b3_proc = run([str(cls.b3_bin)], cls.env, timeout=600)
            cls.b3_output = cls.b3_proc.stdout
        demo_build = run(
            [ghc, "--make", "-O1", *STRICT_FLAGS,
             *INCLUDES, "-package", "ghc",
             "native-hs/driver/DemoHighlightsMain.hs",
             "-outputdir", str(obj),
             "-hidir", str(obj), "-odir", str(obj),
             "-o", str(cls.demo_bin)],
            cls.env,
            timeout=900,
        )
        if demo_build.returncode == 0:
            cls.demo_proc = run(
                [str(cls.demo_bin), "tarballs"], cls.env, timeout=300)
        else:
            cls.demo_proc = None
        nofib_build = run(
            [ghc, "--make", "-O1", *STRICT_FLAGS,
             *INCLUDES,
             "native-hs/driver/NofibScalingRunner.hs",
             "-outputdir", str(obj),
             "-hidir", str(obj), "-odir", str(obj),
             "-o", str(cls.nofib_bin)],
            cls.env,
            timeout=900,
        )
        if nofib_build.returncode == 0:
            cls.nofib_proc = run(
                [str(cls.nofib_bin), "--only", "tak", "--reps", "1"],
                cls.env, timeout=300)
        else:
            cls.nofib_proc = None

    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertIsNotNone(self.ghc, "no GHC available for strict build")
        assert self.build_proc is not None
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror probe build of the w226 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w226 driver-demo-total probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W226 SUMMARY failures=0", self.probe_output)

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W226 {name} PASS", self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])

    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W226 {name} PASS", self.probe_output)

    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W226 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)

    def test_regression_b3check_suite_passes(self) -> None:
        self.assertIsNotNone(self.b3_proc, msg="b3check build failed first")
        assert self.b3_proc is not None
        self.assertEqual(
            self.b3_proc.returncode, 0,
            msg="PerfMstgDriverB3Check suite failed:\n" + self.b3_output[-4000:])
        for needle in (
            "PASS regression-entry-module-last-wins",
            "PASS regression-flush-capped",
            "PASS positive-live-single-root",
        ):
            self.assertIn(needle, self.b3_output)

    def test_positive_demo_tarballs_leg(self) -> None:
        self.assertIsNotNone(self.demo_proc, msg="demo-highlights build failed")
        assert self.demo_proc is not None
        self.assertEqual(self.demo_proc.returncode, 0)
        self.assertIn(".tar.gz", self.demo_proc.stdout)

    def test_positive_nofib_tak_cell(self) -> None:
        self.assertIsNotNone(self.nofib_proc, msg="nofib-run build failed")
        assert self.nofib_proc is not None
        self.assertEqual(self.nofib_proc.returncode, 0)
        self.assertIn('"program": "tak"', self.nofib_proc.stdout)


if __name__ == "__main__":
    unittest.main()
