#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 223 triad: total Prelude audit across the WasmGC live slice.

Owned ``native-hs/wasmgc/`` modules: ``WasmGcLiveCheck``,
``WasmGcLiveNofibCorpus``, ``WasmGcLiveRunner``, ``WasmGcPhase2Check``
(mstg-multibackend / INV-QUAL-004).

Audit outcome: all four modules were already total in real code. The
single code-level strict fold goes through qualified
``Data.List.foldl'`` behind ``import qualified Data.List (foldl')``
(portable on GHC 9.8.4, whose ``Prelude`` lacks ``foldl'``, and GHC
9.14); every lookup is fail-closed ``Maybe`` (``kernelByProgramName`` /
``kernelByProgramNameB3`` with a ``(k : _)`` / ``[]`` spine match,
``nofibKernelByName`` with a ``[]`` / ``(k : ks)`` walk,
``parseLiveStdout`` / ``firstLineOf`` with wildcard ``[]`` arms,
``meanDouble`` with an explicit empty case, ``ascending`` with
``[]`` / ``[_]`` / ``(a : b : rest)`` arms). All remaining
``foldl'`` / ``!!`` / ``read``-shaped tokens live inside embedded
native-oracle ``String`` literals or ``--`` comments and are preserved
verbatim: changing them would alter oracle stdout/behavior (same
convention as the CLR live-tiers audit).

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/``(!!)``/partial
  tokens (comments and string literals stripped first), exact total
  shapes present, strict ``-Wall -Werror`` compilation of all 4
  modules (each with a tempdir ``-outputdir``/``-hidir``/``-odir``;
  the two ``Main`` modules build separately) on BOTH GHC 9.8.4 and
  GHC 9.14, zero ``.hi``/``.o`` under ``native-hs/``, and a runnable
  probe pinning lookup/mean/parse/firstline agreement plus corpus
  counts;
* positive (+): qualified-``foldl'`` idiom in the runner, preserved
  corpus constants (12 NoFib kernels, 39 bench cells), Python mirrors
  agreeing with the total shapes on valid (non-empty, boundary)
  inputs, and probe success cases;
* negative (-): mirrors and probe refusing empty/unknown/malformed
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
WASMG = ROOT / "native-hs" / "wasmgc"

OWNED = [
    "WasmGcLiveCheck.hs",
    "WasmGcLiveNofibCorpus.hs",
    "WasmGcLiveRunner.hs",
    "WasmGcPhase2Check.hs",
]

# The only owned module whose Haskell code performs a strict fold: it
# must carry the qualified import and spell every use qualified.
FOLD_MODULES = [
    "WasmGcLiveRunner.hs",
]

# Owned modules with no code-level fold: `foldl'` must be absent from
# code (oracle-string/comment occurrences are stripped first).
NOFOLD_MODULES = [
    "WasmGcLiveCheck.hs",
    "WasmGcLiveNofibCorpus.hs",
    "WasmGcPhase2Check.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/wasmgc",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
    "-inative-hs/codegen",
]

QUALIFIED_IMPORT = "import qualified Data.List (foldl')"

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
    return (WASMG / name).read_text(encoding="utf-8")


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


def find_ghc(version: str) -> str | None:
    """Resolve one GHC by version: env pin, nix store, ghcup, then PATH.

    Nix-provided GHCs come first: they carry a working assembler/CPP
    driver even under a scrubbed devshell PATH, where a ghcup GHC
    fails with ``tool 'gcc' not found`` (CPP in ``MstgCasHasher`` needs
    it even under ``-fno-code``; the ``-O1`` probe needs it too).
    """
    env = os.environ.get(f"PINNED_GHC{version.replace('.', '')}", "")
    # job-1646: pathlib stat probes raise PermissionError when a
    # candidate's parent dir is unreadable (e.g. /root/.ghcup for
    # non-root); fail closed to the next probe.
    try:
        if env and Path(env).is_file():
            return env
    except OSError:
        pass
    store = Path("/nix/store")
    try:
        store_ok = store.is_dir()
    except OSError:
        store_ok = False
    if store_ok:
        found = sorted(store.glob(f"*ghc-{version}/bin/ghc-{version}"))
        live: list[Path] = []
        for cand in found:
            try:
                if cand.is_file() and os.access(cand, os.X_OK):
                    live.append(cand)
            except OSError:
                continue
        found = live
        if found:
            return str(found[0])
        if version.startswith("9.14"):
            oracle = sorted(store.glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
            if oracle:
                return str(oracle[0])
    cands = [
        Path.home() / ".ghcup" / "bin" / f"ghc-{version}",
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
    "r-mean-agree",
    "r-parse-agree",
    "r-firstline-agree",
    "r-kernel-agree",
    "r-nofib-agree",
    "r-cell-resolves",
    "r-nofib-resolves",
    "r-nofib-count",
    "r-bench-count",
    "r-interleave",
    # -- positive: preserved runner/corpus behavior ----------------
    "p-mean-values",
    "p-slug",
    "p-kernel-hit",
    "p-parse-values",
    "p-firstline-values",
    "p-nofib-tak",
    "p-nofib-live-name",
    # -- negative: fail-closed refusals ----------------------------
    "n-parse-junk",
    "n-parse-short",
    "n-parse-empty",
    "n-kernel-miss",
    "n-nofib-miss",
    "n-nofib-empty",
    "n-firstline-empty",
]

PROBE = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import WasmGcLiveBenchCorpus
  ( liveBenchCells
  )
import WasmGcLiveNofibCorpus
  ( LiveNofibKernel (..)
  , liveNofibKernels
  , nofibKernelByName
  , nofibKernelByNameB3
  )
import WasmGcLiveRunner
  ( cellKernel
  , firstLineOf
  , firstLineOfB3
  , interleavePairsB3
  , kernelByProgramName
  , kernelByProgramNameB3
  , meanDouble
  , meanDoubleB3
  , nofibKernelOf
  , parseLiveStdout
  , parseLiveStdoutB3
  , slugOf
  )

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W223 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectEq
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> a -> IO ()
expectEq ref name want got
  | want == got = report ref name True (show got)
  | otherwise =
      report ref name False ("want " ++ show want ++ " got " ++ show got)

expectJust :: IORef Int -> String -> Maybe a -> IO ()
expectJust ref name got = case got of
  Just _ -> report ref name True "Just"
  Nothing -> report ref name False "got Nothing"

expectNothing :: IORef Int -> String -> Maybe a -> IO ()
expectNothing ref name got = case got of
  Nothing -> report ref name True "Nothing"
  Just _ -> report ref name False "got Just"

liveSample :: String
liveSample = "fib20\n11\n22\n33\n44\n55\n"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact total shapes ---------------------------
  expectEq ref "r-mean-agree" (meanDouble [1, 2, 3], meanDouble [])
    (meanDoubleB3 [1, 2, 3], meanDoubleB3 [])
  expectEq ref "r-parse-agree" (parseLiveStdout liveSample)
    (parseLiveStdoutB3 liveSample)
  expectEq ref "r-firstline-agree" (firstLineOf "a\nb", firstLineOf "")
    (firstLineOfB3 "a\nb", firstLineOfB3 "")
  expectEq ref "r-kernel-agree"
    (kernelByProgramName "fib:default")
    (kernelByProgramNameB3 "fib:default")
  expectEq ref "r-nofib-agree"
    (nofibKernelByName "tak")
    (nofibKernelByNameB3 "tak")
  case liveBenchCells of
    [] -> report ref "r-cell-resolves" False "no bench cells"
    (c : _) -> expectEq ref "r-cell-resolves" True
      (cellKernel c /= Nothing)
  expectEq ref "r-nofib-resolves" True
    (all ((/= Nothing) . nofibKernelOf) liveNofibKernels)
  expectEq ref "r-nofib-count" 12 (length liveNofibKernels)
  expectEq ref "r-bench-count" 39 (length liveBenchCells)
  expectEq ref "r-interleave" ["a", "b", "c", "d"]
    (interleavePairsB3 [("a", "b"), ("c", "d")])
  -- -- positive: preserved runner/corpus behavior -----------------
  expectEq ref "p-mean-values" (0 :: Double, 2.0 :: Double)
    (meanDoubleB3 [], meanDoubleB3 [1, 2, 3])
  expectEq ref "p-slug" "a-b-c" (slugOf "a:b/c")
  expectJust ref "p-kernel-hit" (kernelByProgramNameB3 "fib:default")
  expectEq ref "p-parse-values" (Just ("fib20", [11, 22, 33, 44, 55 :: Double]))
    (parseLiveStdoutB3 liveSample)
  expectEq ref "p-firstline-values" (Just "a", Nothing)
    (firstLineOfB3 "a\nb", firstLineOfB3 "")
  case nofibKernelByName "tak" of
    Just k -> expectEq ref "p-nofib-tak" "tak" (lnkBenchmark k)
    Nothing -> report ref "p-nofib-tak" False "nofib tak missing"
  case nofibKernelByNameB3 "tak" of
    Just k -> expectEq ref "p-nofib-live-name" "nofib:tak" (lnkLiveName k)
    Nothing -> report ref "p-nofib-live-name" False "nofib tak missing (B3)"
  -- -- negative: fail-closed refusals ------------------------------
  expectEq ref "n-parse-junk" (Nothing :: Maybe (String, [Double]))
    (parseLiveStdoutB3 "junk")
  expectEq ref "n-parse-short" (Nothing :: Maybe (String, [Double]))
    (parseLiveStdoutB3 "x\n")
  expectEq ref "n-parse-empty" (Nothing :: Maybe (String, [Double]))
    (parseLiveStdoutB3 "")
  expectNothing ref "n-kernel-miss" (kernelByProgramNameB3 "no-such-program")
  expectNothing ref "n-nofib-miss" (nofibKernelByName "no-such-benchmark")
  expectNothing ref "n-nofib-empty" (nofibKernelByName "")
  expectEq ref "n-firstline-empty" (Nothing :: Maybe String)
    (firstLineOfB3 "")
  fails <- readIORef ref
  putStrLn ("W223 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w223-wasmgc-live-total-probe: FAILURES" >> exitFailure
    else return ()
"""


def mirror_mean(xs: list[float]) -> float:
    """Python mirror of `meanDoubleB3` (single strict pass, empty gives 0)."""
    total = 0.0
    n = 0
    for x in xs:
        total += x
        n += 1
    if n == 0:
        return 0
    return total / n


def mirror_slug(name: str) -> str:
    """Python mirror of `slugOf` (colon/slash become dashes)."""
    return "".join("-" if c in (":", "/") else c for c in name)


def mirror_first_line(out: str) -> str | None:
    """Python mirror of `firstLineOfB3` (skip CR, stop at first LF)."""
    if out == "":
        return None
    acc: list[str] = []
    for c in out:
        if c == "\r":
            continue
        if c == "\n":
            break
        acc.append(c)
    return "".join(acc)


class SourcePinsTest(unittest.TestCase):
    """Regression: qualified folds and zero partial calls in owned code."""

    def test_qualified_foldl_import_where_used(self) -> None:
        for name in FOLD_MODULES:
            text = owned_text(name)
            self.assertIn(
                QUALIFIED_IMPORT,
                text,
                "qualified foldl' import missing in " + name)
            self.assertIn(
                "Data.List.foldl'",
                text,
                "qualified foldl' use missing in " + name)

    def test_no_unqualified_foldl_import(self) -> None:
        for name in OWNED:
            text = owned_text(name)
            self.assertNotRegex(
                text, r"(?m)^import Data\.List \(.*foldl'",
                "unqualified foldl' import in " + name)

    def test_no_bare_foldl_in_code(self) -> None:
        for name in OWNED:
            with self.subTest(file=name):
                self.assertEqual(
                    _bare_foldl_hits(owned_text(name)), [],
                    "bare foldl' in " + name)

    def test_no_foldl_in_nofold_modules(self) -> None:
        for name in NOFOLD_MODULES:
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
        runner = owned_text("WasmGcLiveRunner.hs")
        for needle in (
            "import qualified Data.List (foldl')",
            "Data.List.foldl' step",
            "kernelIndexB3",
            "firstLineOfB3 [] = Nothing",
            "meanDouble [] = 0",
        ):
            self.assertIn(needle, runner, f"missing total shape: {needle}")
        nofib = owned_text("WasmGcLiveNofibCorpus.hs")
        for needle in (
            "nofibIndexB3",
            "go [] = Nothing",
            "go (k : ks)",
        ):
            self.assertIn(needle, nofib, f"missing total shape: {needle}")
        check = owned_text("WasmGcLiveCheck.hs")
        for needle in (
            "ascending [] = True",
            "ascending [_] = True",
        ):
            self.assertIn(needle, check, f"missing total shape: {needle}")


class PositiveTests(unittest.TestCase):
    """Positive (+): mirrors agree with the total shapes on valid inputs."""

    def test_mirror_mean_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_mean([]), 0)
        self.assertEqual(mirror_mean([1, 2, 3]), 2.0)
        self.assertAlmostEqual(mirror_mean([0.5, 1.5]), 1.0)

    def test_mirror_slug_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_slug("a:b/c"), "a-b-c")
        self.assertEqual(mirror_slug("x2n1"), "x2n1")
        self.assertEqual(mirror_slug("tail-sum:int64"), "tail-sum-int64")

    def test_mirror_first_line_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_first_line("a\nb"), "a")
        self.assertEqual(mirror_first_line("x\r\ny"), "x")
        self.assertEqual(mirror_first_line("41\n1\n2\n"), "41")

    def test_corpus_constants_preserved(self) -> None:
        nofib = owned_text("WasmGcLiveNofibCorpus.hs")
        for needle in (
            'LiveNofibKernel "tak"',
            'LiveNofibKernel "queens"',
            'LiveNofibKernel "primes"',
            'LiveNofibKernel "bernoulli"',
            'LiveNofibKernel "ackermann"',
            "nofibKernelByNameB3",
            "nofibIndexB3",
        ):
            self.assertIn(needle, nofib, f"lost corpus shape: {needle}")


class NegativeTests(unittest.TestCase):
    """Negative (-): mirrors refuse degenerate inputs; detectors bite."""

    def test_mirror_refuses_degenerate_inputs(self) -> None:
        self.assertIsNone(mirror_first_line(""))
        self.assertEqual(mirror_mean([]), 0)
        self.assertEqual(mirror_slug(""), "")

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_ignores_oracle_strings_and_comments(self) -> None:
        self.assertEqual(_bare_foldl_hits('x = "foldl\' sq 0"'), [])
        self.assertEqual(_bare_foldl_hits("x = 1 -- foldl' tail last"), [])
        self.assertEqual(_bang_hits('x = "a !! b"'), [])
        self.assertEqual(_partial_hits('x = "head tail last"'), [])
        self.assertEqual(_partial_hits("x = 1 -- head tail last read"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        self.assertTrue(_partial_hits("y = head xs"))
        self.assertTrue(_partial_hits("y = last xs"))
        self.assertTrue(_partial_hits("y = read s"))
        self.assertTrue(_partial_hits("y = fromJust m"))
        self.assertTrue(_bang_hits("y = xs !! 0"))
        self.assertTrue(_lazy_foldl_hits("y = foldl (+) 0 xs"))


class StrictCompilationTests(unittest.TestCase):
    """Strict -Wall -Werror build of the four owned modules on both GHCs.

    The two ``Main`` modules (``WasmGcLiveCheck``, ``WasmGcPhase2Check``)
    cannot share one ``--make`` invocation (duplicate ``Main``), so each
    owned module builds in its own tempdir ``-outputdir``.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs: dict[str, str | None] = {
            "9.8.4": find_ghc("9.8.4"),
            "9.14.1": find_ghc("9.14.1"),
        }
        cls.env = base_env()
        cls.results: dict[str, subprocess.CompletedProcess[str]] = {}
        for version, ghc in cls.ghcs.items():
            if ghc is None:
                continue
            for name in OWNED:
                stem = name.removesuffix(".hs")
                tmp = tempfile.mkdtemp(prefix=f"w223-live-total-{version}-")
                obj = os.path.join(tmp, "obj")
                os.makedirs(obj, exist_ok=True)
                cls.results[f"{version}/{stem}"] = run(
                    [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                     *INCLUDES,
                     "-outputdir", obj, "-hidir", obj, "-odir", obj,
                     f"native-hs/wasmgc/{name}"],
                    cls.env,
                    timeout=900,
                )

    def test_both_ghcs_found_with_expected_versions(self) -> None:
        for version, ghc in self.ghcs.items():
            self.assertIsNotNone(ghc, f"no GHC {version} available")
            assert ghc is not None
            got = ghc_version(ghc)
            self.assertTrue(
                got.startswith(version.rsplit(".", 1)[0]),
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
        tmp = Path(tempfile.mkdtemp(prefix="w223-live-total-probe-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W223WasmgcLiveTotalProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        cls.env = base_env()
        ghc = find_ghc("9.14.1") or find_ghc("9.8.4")
        cls.ghc = ghc
        cls.probe_bin = tmp / "bin" / "w223-wasmgc-live-total-probe"
        obj = tmp / "obj"
        if ghc is None:
            cls.build_proc = None
            cls.probe_proc = None
            cls.probe_output = ""
            return
        cls.build_proc = run(
            [ghc, "--make", "-O1", *STRICT_FLAGS,
             *INCLUDES,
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

    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertIsNotNone(self.ghc, "no GHC available for strict build")
        assert self.build_proc is not None
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror probe build of the w223 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w223 wasmgc-live-total probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W223 SUMMARY failures=0", self.probe_output)

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W223 {name} PASS", self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])

    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W223 {name} PASS", self.probe_output)

    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W223 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()
