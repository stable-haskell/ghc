#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 222 triad: total Prelude audit across the CLR live-tier slice.

Owned ``native-hs/clr/`` modules: ``ClrLiveKernelsTier1``,
``ClrLiveKernelsTier2``, ``ClrLiveKernelsTier3``, ``ClrLiveKernelsTier4``,
``ClrLiveNofibCorpus`` (mstg-multibackend / INV-QUAL-004).

Audit outcome: all five modules were already total in real code. Every
fold goes through strict qualified ``Data.List.foldl'`` behind
``import qualified Data.List (foldl')`` (portable on GHC 9.8.4, whose
``Prelude`` lacks ``foldl'``, and GHC 9.14, whose ``Prelude``
re-exports it); every lookup is fail-closed ``Maybe``
(``lookupProgram``/``lookupProgramB3``/``memberProgramB3`` with an
explicit ``firstHit`` spine match); ``snocB3``/``appendB3`` are total
``foldr``/difference-list combinators. All remaining ``foldl'``,
``tail``/``last``/``read``-shaped tokens live inside embedded oracle
``String`` literals or ``--`` comments and are preserved verbatim:
changing them would alter oracle stdout/behavior.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/``(!!)``/partial
  tokens (comments and string literals stripped first), exact total
  shapes present, strict ``-Wall -Werror`` compilation of all 5
  modules on BOTH GHC 9.8.4 and GHC 9.14 (tempdir ``-outputdir``),
  zero ``.hi``/``.o`` under ``native-hs/``, and a runnable probe
  pinning tier/corpus counts, lookup uniqueness, and kernel fields;
* positive (+): qualified-``foldl'`` idiom in all 5 modules, total
  helper shapes, preserved corpus oracle constants and tier kernel
  identities, Python mirrors agreeing with the total shapes on valid
  (non-empty, boundary) inputs, and probe success cases;
* negative (-): mirrors and probe refusing empty/unknown/duplicate
  lookups and empty membership probes fail-closed, plus detector
  fixtures refusing bare-partial spellings while ignoring oracle
  strings and comments.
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
CLR = ROOT / "native-hs" / "clr"

OWNED = [
    "ClrLiveKernelsTier1.hs",
    "ClrLiveKernelsTier2.hs",
    "ClrLiveKernelsTier3.hs",
    "ClrLiveKernelsTier4.hs",
    "ClrLiveNofibCorpus.hs",
]

# Every owned module performs a strict fold: each must carry the
# qualified import and spell every use qualified.
FOLD_MODULES = list(OWNED)

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = ["-inative-hs/clr"]

QUALIFIED_IMPORT = "import qualified Data.List (foldl')"

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/Map lookups never match).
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


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    for cand in cands:
        if cand.is_file():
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


def run_ghc_strict(ghc: str, outdir: str) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-fno-code",
        *(f"native-hs/clr/{n}" for n in OWNED),
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


def mirror_snoc(xs: list, y) -> list:
    """Python mirror of `snocB3` (single-pass snoc)."""
    return [*xs, y]


def mirror_append(chunks: list[list]) -> list:
    """Python mirror of `appendB3` (difference-list splice)."""
    out: list = []
    for chunk in chunks:
        out = [*out, *chunk]
    return out


def mirror_lookup(want: str, programs: list[tuple[str, str]]):
    """Python mirror of `lookupProgramB3` exact-unique semantics."""
    hits = [p for p in programs if p[0] == want]
    if len(hits) == 1:
        return hits[0]
    return None


def mirror_count(programs: list) -> int:
    """Python mirror of `programCountB3` (strict single-pass count)."""
    n = 0
    for _ in programs:
        n += 1
    return n


# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact total shapes --------------------------
    "r-tier1-count",
    "r-tier2-count",
    "r-tier3-count",
    "r-tier4-count",
    "r-corpus-count",
    "r-corpus-countB3",
    "r-lookup-tak",
    "r-lookup-missing",
    "r-lookup-dup-unique",
    "r-member-present",
    "r-member-absent",
    "r-names-consistent",
    # -- positive: preserved kernel/oracle behavior ----------------
    "p-kernel-fields",
    "p-tier1-collatz-stdout",
    "p-native-oracle-shape",
    # -- negative: fail-closed refusals ----------------------------
    "n-lookup-empty",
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
        if Path(ghc_dir).is_dir():
            env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


PROBE = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import ClrLiveKernelCommon (RealKernel (..))
import ClrLiveKernelsTier1 (tier1Kernels)
import ClrLiveKernelsTier2 (tier2Kernels)
import ClrLiveKernelsTier3 (tier3Kernels)
import ClrLiveKernelsTier4 (tier4Kernels)
import ClrLiveNofibCorpus
  ( LiveProgram (..)
  , allPrograms
  , lookupProgram
  , lookupProgramB3
  , memberProgramB3
  , programCountB3
  , programNames
  )

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W222 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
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

-- | Every kernel carries non-empty identity fields, an LF-terminated
-- oracle line, and a genuine oracle source.
kernelOk :: RealKernel -> Bool
kernelOk k =
  not (null (rkBenchmark k))
  && not (null (rkApp k))
  && not (null (rkExpectedStdout k))
  && endsNewline (rkExpectedStdout k)
  && "printOracle" `isInfixOf` rkNativeSource k

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact total shapes ---------------------------
  expectEq ref "r-tier1-count" 10 (length tier1Kernels)
  expectEq ref "r-tier2-count" 10 (length tier2Kernels)
  expectEq ref "r-tier3-count" 12 (length tier3Kernels)
  expectEq ref "r-tier4-count" 4 (length tier4Kernels)
  expectEq ref "r-corpus-count" 12 (length allPrograms)
  expectEq ref "r-corpus-countB3" 12 programCountB3
  case lookupProgram "tak" of
    Just prog ->
      expectEq ref "r-lookup-tak" "7\n" (lpExpectedStdout prog)
    Nothing -> report ref "r-lookup-tak" False "lookupProgram tak = Nothing"
  expectEq ref "r-lookup-missing"
    (Nothing :: Maybe LiveProgram) (lookupProgram "no-such-bench")
  let dupTak = case lookupProgram "tak" of
        Just prog -> [prog, prog]
        Nothing -> []
  expectEq ref "r-lookup-dup-unique"
    (Nothing :: Maybe LiveProgram) (lookupProgramB3 "tak" dupTak)
  expectEq ref "r-member-present" True (memberProgramB3 "queens")
  expectEq ref "r-member-absent" False (memberProgramB3 "no-such-bench")
  expectEq ref "r-names-consistent"
    (map lpBench allPrograms) programNames
  -- -- positive: preserved kernel/oracle behavior ------------------
  expectEq ref "p-kernel-fields" True
    (and (map kernelOk tier1Kernels)
     && and (map kernelOk tier2Kernels)
     && and (map kernelOk tier3Kernels)
     && and (map kernelOk tier4Kernels))
  expectEq ref "p-tier1-collatz-stdout" ["859845\n"]
    [rkExpectedStdout k | k <- tier1Kernels, rkBenchmark k == "collatz"]
  expectEq ref "p-native-oracle-shape" True
    (and ["run ::" `isInfixOf` rkNativeSource k | k <- tier1Kernels]
     && and [not (null (lpSource p)) | p <- allPrograms])
  -- -- negative: fail-closed refusals ------------------------------
  expectEq ref "n-lookup-empty"
    (Nothing :: Maybe LiveProgram) (lookupProgram "")
  fails <- readIORef ref
  putStrLn ("W222 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w222-clr-live-tiers-probe: FAILURES" >> exitFailure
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
            with tempfile.TemporaryDirectory(prefix=f"w222-strict-{tag}-") as out:
                proc = run_ghc_strict(ghc, out)
                self.assertEqual(
                    proc.returncode, 0,
                    f"strict compile failed on GHC {tag}:\n"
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

    def test_total_shapes_present(self) -> None:
        for name in OWNED[:4]:
            raw = owned_text(name)
            for needle in (
                "snocB3 :: [a] -> a -> [a]",
                "snocB3 xs y = foldr (:) [y] xs",
                "appendB3 :: [[a]] -> [a]",
                "appendB3 chunks = Data.List.foldl'",
                "See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'",
            ):
                self.assertIn(needle, raw, f"{name}: missing {needle}")
        corpus = owned_text("ClrLiveNofibCorpus.hs")
        for needle in (
            "lookupProgram :: String -> Maybe LiveProgram",
            "lookupProgramB3 :: String -> [LiveProgram] -> Maybe LiveProgram",
            "firstHit [] = Nothing",
            "firstHit (prog : rest)",
            "programCountB3 = Data.List.foldl'",
            "programNameSetB3 = Data.List.foldl'",
            "memberProgramB3 = flip Set.member programNameSetB3",
        ):
            self.assertIn(needle, corpus, f"missing total shape: {needle}")


class PositiveTests(unittest.TestCase):
    def test_qualified_foldl_import_where_used(self) -> None:
        for name in FOLD_MODULES:
            raw = owned_text(name)
            for needle in (QUALIFIED_IMPORT, "Data.List.foldl'"):
                self.assertTrue(needle in raw, f"{name}: missing {needle}")

    def test_corpus_oracle_constants_preserved(self) -> None:
        corpus = owned_text("ClrLiveNofibCorpus.hs")
        for needle in (
            'takSrc "7\\n"',
            'fibheapsSrc "6765\\n"',
            'queensSrc "724\\n"',
            'primesSrc "25\\n"',
            'wheelSieveSrc "168\\n"',
            'digitsOfE1Src "2718281828\\n"',
            'integrateSrc "332833500\\n"',
            'rfibSrc "832040\\n"',
            'exp38Src "6561\\n"',
            'ackermannSrc "125\\n"',
            'paraffinsSrc "16796\\n"',
        ):
            self.assertIn(needle, corpus, f"lost oracle constant: {needle}")

    def test_tier_kernel_identities_preserved(self) -> None:
        tier1 = owned_text("ClrLiveKernelsTier1.hs")
        self.assertIn('"live-collatz-default" "859845\\n"', tier1)
        self.assertIn("tier1Kernels =", tier1)
        tier3 = owned_text("ClrLiveKernelsTier3.hs")
        self.assertIn("ffiHelperCSource :: String", tier3)
        self.assertIn("tier3Kernels =", tier3)
        tier4 = owned_text("ClrLiveKernelsTier4.hs")
        self.assertIn("helloJstgDoc :: String", tier4)
        self.assertIn("tier4Kernels =", tier4)

    def test_mirror_agrees_with_total_shapes_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_snoc([1, 2], 3), [1, 2, 3])
        self.assertEqual(mirror_snoc([], 9), [9])
        self.assertEqual(mirror_append([[1, 2], [3], []]), [1, 2, 3])
        self.assertEqual(mirror_append([]), [])
        progs = [("tak", "7\n"), ("queens", "724\n")]
        self.assertEqual(mirror_lookup("tak", progs), ("tak", "7\n"))
        self.assertEqual(mirror_lookup("queens", progs), ("queens", "724\n"))
        self.assertEqual(mirror_count(progs), 2)
        self.assertEqual(mirror_count([]), 0)


class NegativeTests(unittest.TestCase):
    def test_mirror_refuses_unknown(self) -> None:
        progs = [("tak", "7\n")]
        self.assertIsNone(mirror_lookup("nope", progs))
        self.assertIsNone(mirror_lookup("", progs))
        self.assertIsNone(mirror_lookup("tak", []))

    def test_mirror_refuses_duplicate(self) -> None:
        progs = [("tak", "7\n"), ("tak", "7\n")]
        self.assertIsNone(mirror_lookup("tak", progs))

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
            "n = programCountB3",
            "ok = memberProgramB3 name",
            "h = readHex s",
            "r = reads s",
            "prog = lookupProgramB3 want programs",
            "out = appendB3 chunks",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits('x = "tail-sum loop"'), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_partial_hits("  , \"kernel count seed = foldl' (+) 0\""), [])
        self.assertEqual(_bang_hits('s = "accounts !! w"'), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = indexList xs k"), [])


class RuntimeProbeTest(unittest.TestCase):
    """Strict build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w222-clr-live-tiers-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W222ClrLiveTiersProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc = find_ghc914()
        cls.ghc_ok = ghc is not None and Path(ghc).is_file()
        cls.probe_bin = tmp / "bin" / "w222-clr-live-tiers-probe"
        cls.build_proc = run(
            [str(ghc), "--make", "-O0", *STRICT_FLAGS,
             *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin)],
            env,
            timeout=900,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=300)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    # -- regression: exact total shapes -----------------------
    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertTrue(self.ghc_ok, "no GHC available for strict build")
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w222 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every total shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w222 clr-live-tiers probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W222 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W222 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W222 {name} PASS", self.probe_output)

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
                self.assertIn(f"W222 {name} PASS", self.probe_output)

    # -- negative: fail-closed refusals -------------------------------
    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W222 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()


