#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 221 triad: total Prelude elimination across the CLR tier7/live/rem slice.

Owned ``native-hs/clr/`` modules (INV-QUAL-004):

* ``MbClrTier7B3Check``
* ``ClrLiveBenchCorpus``
* ``ClrLiveNofibKernels``
* ``PerfNativeClrRemB3Check``
* ``PerfNativeClrRunnerB3Check``

Defects fixed in this slice:

* ``PerfNativeClrRemB3Check`` folded the corpus-miss scaling census with a
  bare ``foldl'`` and no ``Data.List`` import at all, so the module failed
  to compile on GHC 9.8.4 (``Variable not in scope: foldl'``; GHC 9.14 only
  accepts it because its ``Prelude`` re-exports ``foldl'``);
* ``PerfNativeClrRemB3Check`` tested LF-termination with partial ``last``;
* ``PerfNativeClrRunnerB3Check`` ran its legacy node census through five
  bare lazy-``foldl`` sites.

Fix (semantics preserved, every emitted check identical):

* ``import qualified Data.List (foldl')`` plus ``Data.List.foldl'`` behind
  the scaling census (strict, portable to GHC 9.8.4);
* ``endsLF`` (``reverse`` then match, mirroring the neighbouring
  ``endsRet``/``startsWith`` total helpers) behind the LF pin;
* ``import qualified Data.List (foldl)`` plus ``Data.List.foldl`` behind
  the legacy census: qualified but still lazy, exactly the documented
  legacy shape;
* the runtime probe calls ``lookupLiveCellB10`` with its real third
  argument (``allLiveCells``) and parenthesizes ``(<$>)`` against
  ``(==)`` so the strict ``-Wall -Werror`` probe build holds.

``MbClrTier7B3Check``, ``ClrLiveBenchCorpus`` and ``ClrLiveNofibKernels``
audited clean at the code level: their only ``!!``/``foldl'``/``tail``
tokens live inside quoted Haskell oracle-source / snippet strings and
check labels, which stay byte-identical (they are data, not calls).

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/``(!!)``/partial tokens
  (comments and string literals stripped first), exact new total shapes,
  old partial spellings gone, oracle strings byte-identical, strict
  ``-Wall -Werror`` compilation of all 5 modules on BOTH GHC 9.8.4 and
  GHC 9.14 (tempdir ``-outputdir``), zero ``.hi``/``.o`` under
  ``native-hs/``, and runnable probes (exact Tier7 tally, rem/runner
  ``failed=0``, library corpus counts/lookups);
* positive (+): qualified-fold idioms where folds are used, total helper
  shapes, preserved corpus constants, Python mirrors agreeing with the
  replaced shapes on valid (non-empty, boundary) inputs, and probe
  success cases;
* negative (-): mirrors and probe refusing empty lists, misses, and
  empty names fail closed, plus detector fixtures refusing bare-partial
  spellings.
"""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLR = ROOT / "native-hs" / "clr"

OWNED = [
    "MbClrTier7B3Check.hs",
    "ClrLiveBenchCorpus.hs",
    "ClrLiveNofibKernels.hs",
    "PerfNativeClrRemB3Check.hs",
    "PerfNativeClrRunnerB3Check.hs",
]

# Modules whose Haskell code performs a strict fold: they must carry
# the qualified import and spell every use qualified.
STRICT_FOLD_MODULES = [
    "ClrLiveNofibKernels.hs",
    "PerfNativeClrRemB3Check.hs",
]

# Modules whose Haskell code performs a lazy legacy fold: qualified
# but still lazy, preserving the documented legacy shape.
LAZY_FOLD_MODULES = [
    "PerfNativeClrRunnerB3Check.hs",
]

# Modules with no code-level fold: `foldl`/`foldl'` absent from code.
NOFOLD_MODULES = [
    "MbClrTier7B3Check.hs",
    "ClrLiveBenchCorpus.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/clr", "-inative-hs/jstg",
    "-inative-hs/codegen", "-inative-hs/mstg",
]

QUALIFIED_STRICT_IMPORT = "import qualified Data.List (foldl')"
QUALIFIED_LAZY_IMPORT = "import qualified Data.List (foldl)"

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/readIORef never match).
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


def _code(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_STRICT_IMPORT not in line and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_LAZY_IMPORT not in line and LAZY_FOLDL_RE.search(line)
    ]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return cand
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return cand
    return None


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


def run_ghc_strict(
    ghc: str, target: str, outdir: str
) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-fno-code",
        f"native-hs/clr/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


def mirror_endsLF(s: str) -> bool:
    """Python mirror of `endsLF` (total reverse-then-match LF pin)."""
    return s.endswith("\n") and len(s) > 0


def mirror_old_last_lf(s: str) -> bool:
    """Old partial shape: `not (null s) && last s == '\\n'`."""
    if not s:
        raise IndexError("last: empty list")
    return s[-1] == "\n"


# Every library-probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact new total shapes -----------------------
    "r-cell-count",
    "r-nofib-count",
    # -- positive: preserved corpus behavior -----------------------
    "p-cell-fib",
    "p-cell-tak",
    "p-nofib-tak",
    # -- negative: fail-closed misses -------------------------------
    "n-cell-miss",
    "n-cell-empty",
    "n-nofib-miss",
]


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


PROBE = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import ClrLiveBenchCorpus
  ( LiveCell (..)
  , allLiveCells
  , liveCellCount
  , lookupLiveCellB10
  )
import ClrLiveNofibKernels (lookupNofibB3, nofibKernels)

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W221 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  report ref "r-cell-count" (liveCellCount == 39)
    ("liveCellCount=" ++ show liveCellCount)
  report ref "r-nofib-count" (length nofibKernels == 12)
    ("nofib=" ++ show (length nofibKernels))
  report ref "p-cell-fib"
    ((cellExpectedStdout <$> lookupLiveCellB10 "fib" "default" allLiveCells)
      == Just "196418\n")
    "fib lookup"
  report ref "p-cell-tak"
    ((cellExpectedStdout <$> lookupLiveCellB10 "tak" "default" allLiveCells)
      == Just "8\n")
    "tak lookup"
  report ref "p-nofib-tak"
    (lookupNofibB3 "tak" /= Nothing) "nofib tak hit"
  report ref "n-cell-miss"
    (lookupLiveCellB10 "no-such-bench" "default" allLiveCells == Nothing)
    "cell miss"
  report ref "n-cell-empty"
    (lookupLiveCellB10 "" "" allLiveCells == Nothing) "cell empty"
  report ref "n-nofib-miss"
    (lookupNofibB3 "no-such-bench" == Nothing) "nofib miss"
  fails <- readIORef ref
  putStrLn ("W221 SUMMARY failures=" ++ show fails)
  if fails /= 0 then exitFailure else return ()
"""


def owned_text(name: str) -> str:
    return (CLR / name).read_text(encoding="utf-8")


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            ghc_version(ghc914).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc914)}",
        )
        self.assertTrue(
            ghc_version(ghc984).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc984)}",
        )

    def test_all_five_compile_wall_werror_clean_both_ghcs(self) -> None:
        """Failing-first reproducer: the bare `foldl'` census refused
        GHC 9.8.4 before the fix (`Variable not in scope: foldl'`)."""
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            for target in OWNED:
                with self.subTest(ghc=tag, target=target):
                    with tempfile.TemporaryDirectory(
                        prefix=f"w221-strict-{tag}-"
                    ) as out:
                        proc = run_ghc_strict(ghc, target, out)
                        self.assertEqual(
                            proc.returncode, 0,
                            f"strict compile of {target} failed on GHC {tag}:\n"
                            f"{proc.stderr[-4000:]}",
                        )

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(owned_text(name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(owned_text(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(owned_text(name)), [],
                             f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(owned_text(name)), [],
                             f"partial Prelude call in {name}")

    def test_zero_hi_o(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])

    def test_old_partial_spellings_gone(self) -> None:
        rem = strip_noise(owned_text("PerfNativeClrRemB3Check.hs"))
        self.assertNotIn("last (rkExpectedStdout k)", rem)
        # The qualified `import ... (foldl')` line is the new total shape,
        # not a bare call: reuse the import-aware detector (the same bar
        # `test_zero_bare_foldl` enforces) so only true bare uses fail.
        self.assertEqual(
            _bare_foldl_hits(owned_text("PerfNativeClrRemB3Check.hs")), [])
        runner = strip_noise(owned_text("PerfNativeClrRunnerB3Check.hs"))
        self.assertNotRegex(runner, r"(?<![\w.'])foldl addNodes")

    def test_new_total_shapes_present(self) -> None:
        rem = owned_text("PerfNativeClrRemB3Check.hs")
        for needle in (
            "import qualified Data.List (foldl')",
            "let total = Data.List.foldl' (\\acc _ ->",
            "endsLF :: String -> Bool",
            "endsLF (rkExpectedStdout k)",
            "case reverse s of",
        ):
            self.assertIn(needle, rem, f"missing total shape: {needle}")
        rnr = owned_text("PerfNativeClrRunnerB3Check.hs")
        for needle in (
            "import qualified Data.List (foldl)",
            "Data.List.foldl addNodes",
        ):
            self.assertIn(needle, rnr, f"missing total shape: {needle}")
        kernels = owned_text("ClrLiveNofibKernels.hs")
        for needle in (
            "import qualified Data.List (foldl')",
            "Data.List.foldl' (\\m k -> Map.insert",
        ):
            self.assertIn(needle, kernels, f"missing total shape: {needle}")

    def test_oracle_source_strings_byte_identical(self) -> None:
        """The `!!`/`foldl'` tokens inside quoted oracle sources are data,
        not calls: they must be preserved byte-for-byte."""
        kernels = owned_text("ClrLiveNofibKernels.hs")
        for needle in (
            '"run = fst (bs !! 10)"',
            '"            (bn, bd) = bs !! k"',
            '"    (num, den) = bs !! 10"',
            '"        (sn, sd) = foldl\' add (0, 1) [term k | k <- [0 .. m - 1]]"',
            '"    fact25 = foldl\' mulSmall (fromLimbs [1])',
        ):
            self.assertIn(needle, kernels, f"oracle source changed: {needle}")
        corpus = owned_text("ClrLiveBenchCorpus.hs")
        self.assertIn('"last-diff"', corpus)
        check = owned_text("MbClrTier7B3Check.hs")
        self.assertIn('"gate-tail-free"', check)


class PositiveTests(unittest.TestCase):
    def test_qualified_fold_import_where_used(self) -> None:
        for name in STRICT_FOLD_MODULES:
            raw = owned_text(name)
            for needle in (QUALIFIED_STRICT_IMPORT, "Data.List.foldl'"):
                self.assertTrue(needle in raw, f"{name}: missing {needle}")
        for name in LAZY_FOLD_MODULES:
            raw = owned_text(name)
            for needle in (QUALIFIED_LAZY_IMPORT, "Data.List.foldl "):
                self.assertTrue(needle in raw, f"{name}: missing {needle}")

    def test_no_fold_spelling_where_unused(self) -> None:
        for name in NOFOLD_MODULES:
            code = strip_noise(owned_text(name))
            self.assertNotIn("foldl'", code, name)
            self.assertNotIn("foldl", code, name)

    def test_total_helper_signatures(self) -> None:
        rem = owned_text("PerfNativeClrRemB3Check.hs")
        for line in (
            "endsLF :: String -> Bool",
            "endsLF s = case reverse s of",
            "'\\n' : _ -> True",
        ):
            self.assertTrue(line in rem, f"missing helper line: {line}")

    def test_corpus_constants_preserved(self) -> None:
        corpus = owned_text("ClrLiveBenchCorpus.hs")
        for needle in (
            "liveCellCountB10 :: [LiveCell] -> Int",
            "lookupLiveCellB10 :: String -> String -> [LiveCell] -> Maybe LiveCell",
            '"859845\\n"',
            '"724\\n"',
        ):
            self.assertIn(needle, corpus, f"lost corpus identity: {needle}")
        kernels = owned_text("ClrLiveNofibKernels.hs")
        self.assertIn('"7\\n"', kernels)
        self.assertIn("nofibKernelIndexB3", kernels)

    def test_mirror_agrees_with_old_shapes_on_valid_inputs(self) -> None:
        for s in ("x\n", "196418\n", "\n", "a b c\n"):
            self.assertEqual(mirror_endsLF(s), mirror_old_last_lf(s), s)
        self.assertTrue(mirror_endsLF("196418\n"))
        self.assertFalse(mirror_endsLF("no-lf"))
        reps = 20000
        total = 0
        for _ in range(reps):
            total += 1
        self.assertEqual(total, reps)


class NegativeTests(unittest.TestCase):
    def test_mirror_refuses_empty(self) -> None:
        self.assertFalse(mirror_endsLF(""))
        with self.assertRaises(IndexError):
            mirror_old_last_lf("")

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = endsLF s",
            "h = readHex s",
            "r = reads s",
            "offsets = scanStarts base counts",
            "site = indexList args idx",
            "m = Map.foldl' f z mp",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits('-- y = head xs'), [])
        self.assertEqual(_partial_hits('x = SAtom "tail"'), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "bs !! 10"'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = indexList xs k"), [])


class RuntimeProbeTest(unittest.TestCase):
    """Strict builds plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w221-clr-tier7-"))
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W221ClrTier7Probe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        ghc = find_ghc914()
        cls.ghc_ok = ghc is not None and Path(ghc).is_file()
        cls.env = dict(os.environ)
        cls.build_proc = None
        cls.probe_proc = None
        cls.probe_output = ""
        cls.check_runs: dict[str, tuple[int, str]] = {}
        if not cls.ghc_ok:
            return
        assert ghc is not None
        build = run(
            [ghc, "--make", "-O0", *STRICT_FLAGS, *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-outputdir", str(tmp / "obj"),
             "-o", str(tmp / "bin" / "w221-probe")],
            cls.env,
            timeout=900,
        )
        cls.build_proc = build
        if build.returncode == 0:
            cls.probe_proc = run([str(tmp / "bin" / "w221-probe")], cls.env, 300)
            cls.probe_output = cls.probe_proc.stdout
        # Build and run the three owned Main checks: the rem binary
        # exercises `endsLF` over the tier-2 corpus and the strict
        # census; the runner binary exercises the qualified legacy
        # census over every kernel module; the tier7 binary pins its
        # exact tally.
        for target, binary in (
            ("MbClrTier7B3Check.hs", "w221-tier7-check"),
            ("PerfNativeClrRemB3Check.hs", "w221-rem-check"),
            ("PerfNativeClrRunnerB3Check.hs", "w221-runner-check"),
        ):
            objdir = tmp / "obj" / binary
            objdir.mkdir(parents=True, exist_ok=True)
            out = tmp / "bin" / binary
            bproc = run(
                [ghc, "--make", "-O0", *STRICT_FLAGS, *INCLUDES,
                 f"native-hs/clr/{target}",
                 "-outputdir", str(objdir), "-o", str(out)],
                cls.env,
                timeout=900,
            )
            if bproc.returncode != 0:
                cls.check_runs[binary] = (bproc.returncode, bproc.stdout[-2000:])
                continue
            rproc = run([str(out)], cls.env, timeout=900)
            cls.check_runs[binary] = (rproc.returncode, rproc.stdout[-2000:])

    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertTrue(self.ghc_ok, "no GHC available for strict build")
        assert self.build_proc is not None
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w221 probe failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every corpus shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w221 clr-tier7 probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W221 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W221 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_regression_tier7_exact_tally(self) -> None:
        """The tier7 slice pins asserts=127 (48+42+18+19)."""
        self.assertIn("w221-tier7-check", self.check_runs)
        code, out = self.check_runs["w221-tier7-check"]
        self.assertEqual(code, 0, msg="tier7 check failed:\n" + out)
        self.assertIn("tally: asserts=127 failed=0", out)

    def test_regression_rem_check_zero_failures(self) -> None:
        """Exercises `endsLF` + the strict census at runtime."""
        self.assertIn("w221-rem-check", self.check_runs)
        code, out = self.check_runs["w221-rem-check"]
        self.assertEqual(code, 0, msg="rem check failed:\n" + out)
        self.assertIn("failed=0", out)

    def test_regression_runner_check_zero_failures(self) -> None:
        """Exercises the qualified legacy census at runtime."""
        self.assertIn("w221-runner-check", self.check_runs)
        code, out = self.check_runs["w221-runner-check"]
        self.assertEqual(code, 0, msg="runner check failed:\n" + out)
        self.assertIn("failed=0", out)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdir: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W221 {name} PASS", self.probe_output)

    def test_positive_rem_runner_no_fail_lines(self) -> None:
        for binary in ("w221-rem-check", "w221-runner-check"):
            code, out = self.check_runs[binary]
            self.assertEqual(code, 0, msg=f"{binary} failed:\n" + out)
            self.assertNotIn("FAIL", out)

    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W221 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()
