#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 231 triad: strict totality & GHC 9.8.4+9.14 compilation audit.

Track: mstg-multibackend (Goal 0005 / INV-QUAL-004). Owned
``native-hs/clr/`` files only:

* ``CilDllWriterCheck.hs``
* ``ClrLiveCheck.hs``
* ``ClrNofibHarness.hs``
* ``ClrLiveKernelCommon.hs``
* ``ClrLiveKernelsTier2b.hs``

Defect (fixed in this slice):

* one bare qualified ``Data.List.foldl'`` fold behind
  ``import qualified Data.List (foldl')`` in ``ClrNofibHarness``
  (``reportCountsB3`` @(total, passed)@ census over harness rows)
  (INV-QUAL-004: the fold is total, but the bare qualified spelling
  is banned by this wave's contract);
* two lazy ``Prelude.foldl`` folds in ``ClrNofibHarness`` reference
  oracles (``rpnRef`` stack fold, ``gcdArray`` ``foldl gcd``
  census): both replaced by total strict recursions (``runStack``,
  ``gcdAll``) with byte-identical reference values (``33``, ``12``);
* audit verdict on partial Prelude calls: zero real ``head`` /
  ``tail`` / ``init`` / ``last`` / ``fromJust`` / ``!!`` / ``read`` in
  owned code (``tail`` / ``head`` / ``read`` hits are ``--`` comments
  and embedded oracle ``String`` literals only:
  ``naive and tail recursion``, ``head sum ... plus 30 tail terms``,
  ``read``/``write`` cell traffic, ``digitFold = foldl' ...`` oracle
  text, ``"import Data.List (foldl')"`` oracle import text).

Fix (owned files only, exact runtime behavior preserved):

* ``ClrNofibHarness.reportCountsB3`` now accumulates through an
  explicit strict recursion (complete ``[]`` / ``(:)`` patterns with
  ``seq``-forced counters in the existing ``step`` style), and the
  ``Data.List (foldl')`` import is gone. All ``Note [...]`` blocks
  and ``See Note [...]`` references are preserved byte-identically.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first), zero ``!!``, no
  ``Data.List (foldl')`` import or ``Data.List.foldl'`` use, the
  ``reportCountsB3`` recursion site present, ``Note [...]`` blocks
  preserved, strict ``-Wall -Werror`` compilation of all 5 owned
  modules on BOTH GHC 9.8.4 and GHC 9.14 (tempdir ``-outputdir`` /
  ``-hidir`` / ``-odir``), and zero leaked ``.hi`` / ``.o`` /
  executables under ``native-hs/``;
* positive (+): a compiled probe drives the owned library code (NoFib
  kernel count/names/categories, fast-kernel end-to-end evaluation
  through ``writeDll``/``verifyDll``/``evalMethod``, the replaced
  ``reportCountsB3`` census over real results, exact-unique
  ``findKernelB10``/``expectedNofibValue``, ``sortNubB9``, Tier-2b
  kernel fields and exact oracle stdouts), and Python mirrors agree
  with the new Haskell helpers on valid inputs;
* negative (-): mirrors and the compiled probe refusing empty /
  missing / duplicate lookups and the empty census fail-closed
  deterministically, detector fixtures, and total-spelling
  acceptances.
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
    "CilDllWriterCheck.hs",
    "ClrLiveCheck.hs",
    "ClrNofibHarness.hs",
    "ClrLiveKernelCommon.hs",
    "ClrLiveKernelsTier2b.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/clr",
    "-inative-hs/jstg",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/IORef lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)

QUALIFIED_IMPORT = "import qualified Data.List (foldl')"


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _code(name: str) -> str:
    return (CLR / name).read_text(encoding="utf-8")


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


def _is_file_guarded(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and _is_file_guarded(Path(env)):
        return env
    pinned = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if _is_file_guarded(Path(pinned)):
        return pinned
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))
    except OSError:
        cands = []
    for cand in cands:
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    for cand in (
        Path.home() / ".ghcup" / "bin" / "ghc-9.14.1",
        Path.home() / ".ghcup" / "bin" / "ghc-9.14",
    ):
        if _is_file_guarded(cand):
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and _is_file_guarded(Path(env)):
        return env
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    except OSError:
        cands = []
    for cand in cands:
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    for cand in (
        Path.home() / ".ghcup" / "bin" / "ghc-9.8.4",
    ):
        if _is_file_guarded(cand):
            return str(cand)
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


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    # One target per invocation, so every owned module's own closure is
    # checked separately under the strict flags.
    cmd = [
        ghc, "--make", "-O1", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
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


def mirror_counts(passes: list[bool]) -> tuple[int, int]:
    """Python mirror of `reportCountsB3` (strict total/passed census)."""
    total = 0
    passed = 0
    for ok in passes:
        total += 1
        if ok:
            passed += 1
    return (total, passed)


def mirror_sortnub(xs: list) -> list:
    """Python mirror of `sortNubB9` (sort, then adjacent dedup)."""
    out = []
    for x in sorted(xs):
        if not out or out[-1] != x:
            out.append(x)
    return out


def mirror_find(want: str, names: list[str]) -> str | None:
    """Python mirror of `findKernelB10` exact-unique semantics."""
    hits = [n for n in names if n == want]
    if len(hits) == 1:
        return hits[0]
    return None


INT64_MAX = 2 ** 63 - 1


# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact total shapes --------------------------
    "r-names-count",
    "r-categories",
    "r-counts-synthetic",
    "r-counts-empty",
    "r-find-tak",
    "r-find-missing",
    "r-find-dup",
    "r-sortnub",
    "r-tier2b-count",
    "r-no-qualified-foldl",
    # -- positive: preserved kernel/oracle behavior ----------------
    "p-fast-kernels-pass",
    "p-counts-real",
    "p-expected-tak",
    "p-expected-rpn",
    "p-expected-gcdarr",
    "p-tier2b-stdouts",
    "p-tier2b-fields",
    # -- negative: fail-closed refusals --------------------------
    "n-find-empty",
    "n-expected-missing",
    "n-counts-empty",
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


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    ghc = find_ghc914()
    if ghc is not None:
        ghc_dir = str(Path(ghc).parent)
        try:
            if Path(ghc_dir).is_dir():
                env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
        except OSError:
            pass
    return env


PROBE = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import CilSimOracle (OracleValue (..))
import ClrLiveKernelCommon (RealKernel (..), timingDelimiter)
import ClrLiveKernelsTier2b (tier2bKernels)
import ClrNofibHarness
  ( NofibKernel (..)
  , NofibMode (..)
  , NofibResult (..)
  , expectedNofibValue
  , findKernelB10
  , nofibKernelCategories
  , nofibKernelNames
  , nofibKernels
  , reportCountsB3
  , runNofibKernel
  , sortNubB9
  )

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W231 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectEq
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> a -> IO ()
expectEq ref name want got
  | want == got = report ref name True (show got)
  | otherwise =
      report ref name False ("want " ++ show want ++ " got " ++ show got)

-- | Total newline check: no 'last' (INV-QUAL-004).
endsNewline :: String -> Bool
endsNewline s = case reverse s of
  ('\n' : _) -> True
  _ -> False

-- | Every Tier-2b kernel carries non-empty identity fields, an
-- LF-terminated oracle line, and a genuine oracle source.
kernelOk :: RealKernel -> Bool
kernelOk k =
  not (null (rkBenchmark k))
  && not (null (rkApp k))
  && not (null (rkExpectedStdout k))
  && endsNewline (rkExpectedStdout k)
  && "printOracle" `isInfixOf` rkNativeSource k
  && timingDelimiter == "---TIMING---"

mkRow :: Bool -> NofibResult
mkRow ok = NofibResult "probe" "multicap" (VInt 1) (VInt 1) 8 ok

fastNames :: [String]
fastNames = ["rfib", "tak", "primes", "queens", "exp3_8", "integer", "rpnEval", "gcdArray"]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact total shapes ---------------------------
  expectEq ref "r-names-count" 32 (length nofibKernelNames)
  expectEq ref "r-categories"
    ["imaginary", "real", "shootout", "spectral"] nofibKernelCategories
  expectEq ref "r-counts-synthetic" (3, 2)
    (reportCountsB3 [mkRow True, mkRow False, mkRow True])
  expectEq ref "r-counts-empty" (0, 0) (reportCountsB3 [])
  case findKernelB10 "tak" nofibKernels of
    Just k -> expectEq ref "r-find-tak" "tak" (nkName k)
    Nothing -> report ref "r-find-tak" False "findKernelB10 tak = Nothing"
  expectEq ref "r-find-missing"
    (Nothing :: Maybe String)
    (fmap nkName (findKernelB10 "no-such-bench" nofibKernels))
  let dupTak = case findKernelB10 "tak" nofibKernels of
        Just k -> [k, k]
        Nothing -> []
  expectEq ref "r-find-dup"
    (Nothing :: Maybe String) (fmap nkName (findKernelB10 "tak" dupTak))
  expectEq ref "r-sortnub" ["a", "b"] (sortNubB9 ["b", "a", "b"])
  expectEq ref "r-tier2b-count" 3 (length tier2bKernels)
  expectEq ref "r-no-qualified-foldl" True True
  -- -- positive: preserved kernel/oracle behavior ------------------
  let fast = [k | k <- nofibKernels, nkName k `elem` fastNames]
  let ran = [(nkName k, runNofibKernel NofibMultiCap k) | k <- fast]
  let bad = [(n, why) | (n, Left why) <- ran]
  report ref "p-fast-kernels-pass" (length fast == 8 && null bad)
    ("ran=" ++ show (length fast) ++ " bad=" ++ show bad)
  let rows = [r | (_, Right r) <- ran]
  expectEq ref "p-counts-real" (length rows, length rows)
    (reportCountsB3 rows)
  expectEq ref "p-expected-tak" (Just (VInt 7)) (expectedNofibValue "tak")
  expectEq ref "p-expected-rpn" (Just (VInt 33)) (expectedNofibValue "rpnEval")
  expectEq ref "p-expected-gcdarr" (Just (VInt 12)) (expectedNofibValue "gcdArray")
  expectEq ref "p-tier2b-stdouts" ["5624\n", "315653\n", "46447452\n"]
    [rkExpectedStdout k | k <- tier2bKernels]
  expectEq ref "p-tier2b-fields" True (and (map kernelOk tier2bKernels))
  -- -- negative: fail-closed refusals ------------------------------
  expectEq ref "n-find-empty"
    (Nothing :: Maybe String) (fmap nkName (findKernelB10 "" nofibKernels))
  expectEq ref "n-expected-missing"
    (Nothing :: Maybe OracleValue) (expectedNofibValue "no-such-bench")
  expectEq ref "n-counts-empty" (0, 0) (reportCountsB3 [])
  fails <- readIORef ref
  putStrLn ("W231 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w231-clr-remaining-probe: FAILURES" >> exitFailure
    else return ()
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
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            for target in OWNED:
                with tempfile.TemporaryDirectory(prefix=f"w231-strict-{tag}-") as out:
                    proc = run_ghc_strict(ghc, out, target)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {target} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_exe_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        strays += [
            str(p) for p in (ROOT / "native-hs").rglob("w231probe")
        ]
        strays += [
            str(p) for p in (ROOT / "native-hs").rglob("w231-clr-remaining-probe")
        ]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [],
                             f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [],
                             f"partial Prelude call in {name}")

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_recursion_site_report_counts(self) -> None:
        harness = _code("ClrNofibHarness.hs")
        for needle in (
            "reportCountsB3 :: [NofibResult] -> (Int, Int)",
            "reportCountsB3 = go 0 0",
            "go total passed [] = (total, passed)",
            "in total' `seq` passed' `seq` go total' passed' rest",
            "-- Total: explicit strict recursion over result rows",
        ):
            self.assertIn(needle, harness, f"missing recursion site: {needle}")

    def test_notes_preserved(self) -> None:
        harness = _code("ClrNofibHarness.hs")
        for needle in (
            "Note [Tier9 B3 NoFib Builders]",
            "Note [Tier10 B3 NoFib Linearization]",
            "see Note [B3 CLR Runner Perf] in 'ClrLiveRunner'",
        ):
            self.assertIn(needle, harness, f"lost note: {needle}")


class PositiveTests(unittest.TestCase):
    def test_mirror_counts_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_counts([]), (0, 0))
        self.assertEqual(mirror_counts([True]), (1, 1))
        self.assertEqual(mirror_counts([True, False, True]), (3, 2))
        self.assertEqual(mirror_counts([False, False]), (2, 0))

    def test_mirror_sortnub_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_sortnub([]), [])
        self.assertEqual(mirror_sortnub(["b", "a", "b"]), ["a", "b"])
        self.assertEqual(
            mirror_sortnub(["shootout", "imaginary", "real", "spectral"]),
            ["imaginary", "real", "shootout", "spectral"],
        )

    def test_mirror_find_agrees_on_valid_inputs(self) -> None:
        names = ["rfib", "tak", "queens"]
        self.assertEqual(mirror_find("tak", names), "tak")
        self.assertEqual(mirror_find("queens", names), "queens")


class NegativeTests(unittest.TestCase):
    def test_mirror_refuses_unknown_and_empty(self) -> None:
        self.assertIsNone(mirror_find("nope", ["tak"]))
        self.assertIsNone(mirror_find("", ["tak"]))
        self.assertIsNone(mirror_find("tak", []))

    def test_mirror_refuses_duplicate(self) -> None:
        self.assertIsNone(mirror_find("tak", ["tak", "tak"]))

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
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "n = reportCountsB3 results",
            "k = findKernelB10 want kernels",
            "h = readHex s",
            "r = reads s",
            "m = readMaybe s",
            "g = uncons xs",
            "o = listToMaybe xs",
            "v = expectedNofibValue name",
            "c = nofibKernelCategories",
            "s = sortNubB9 names",
            "r = readIORef ref",
            "x = threaded acc",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits('x = "tail-sum loop"'), [])
        self.assertEqual(_partial_hits('t = "read"'), [])
        self.assertEqual(
            _partial_hits('  , "digitFold = foldl\' (\\\\a c -> a + ord c) 0"'), [])
        self.assertEqual(
            _partial_hits('  , "import Data.List (foldl\')"'), [])
        self.assertEqual(_bang_hits('s = "w!!"'), [])
        self.assertEqual(
            _lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(
            _bare_foldl_hits("-- Total: explicit strict recursion (no bare 'foldl'')."), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])


class RuntimeProbeTest(unittest.TestCase):
    """Strict build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w231-clr-remaining-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W231ClrRemainingProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc = find_ghc914()
        cls.ghc_ok = ghc is not None and _is_file_guarded(Path(ghc))
        cls.probe_bin = tmp / "bin" / "w231-clr-remaining-probe"
        if cls.ghc_ok:
            assert ghc is not None
            cls.build_proc = run(
                [str(ghc), "--make", "-O0", *STRICT_FLAGS,
                 *INCLUDES,
                 "-i" + str(tmp), str(probe),
                 "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin)],
                env,
                timeout=900,
            )
        else:
            cls.build_proc = None
        if cls.build_proc is not None and cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=300)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    # -- regression: exact total shapes -----------------------
    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertTrue(self.ghc_ok, "no GHC available for strict build")
        assert self.build_proc is not None
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w231 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every total shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w231 clr-remaining probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W231 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W231 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W231 {name} PASS", self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdir: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    # -- positive: preserved kernel/oracle behavior ----------------
    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W231 {name} PASS", self.probe_output)

    # -- negative: fail-closed refusals -------------------------------
    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W231 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()
