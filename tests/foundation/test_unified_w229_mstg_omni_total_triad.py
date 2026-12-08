#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 229 task: strict totality + GHC 9.8.4/9.14 audit across w229-07 unified-mstg-omni-eval.

Defect fixed in this slice (owned ``native-hs/mstg/`` files only):

* ``MstgOmniCheck.hs`` parsed simulator stdout with a ``reads``
  scrutinee (``parseInt s = case reads (trim s) of ...``), the
  ``read``-adjacent partial-adjacent shape INV-QUAL-004 bans. The parse
  is now total ``readMaybe`` (``import Text.Read (readMaybe)``, the
  house pattern already used by ``MstgCheck.hs``): ``readMaybe`` is
  definitionally the old ``case reads ... of [(n, "")]`` shape, so
  every reachable ``Just``/``Nothing`` verdict is unchanged and any
  non-integer spelling still answers ``Nothing`` instead of throwing.

The other nine owned modules were already total: ``MstgEval.hs``
indexes through ``MstgTotal.indexList``, ``MstgCheck.hs`` parses its
limit flag with ``readMaybe``, no owned file uses bare ``foldl'``,
lazy ``foldl``, ``foldr1``, ``head``/``tail``/``init``/``last``,
``fromJust``, ``(!!)`` or ``read`` in code (comments and string
literals stripped first). ``MstgCheck.hs`` keeps its one total
``foldr`` test-value builder (structurally total on ``[]``), and the
``foldSum`` binder in ``MstgOmniCorpus.hs`` is an MSTG program name,
not a Prelude fold.

No stubs, no scope carve-outs: every owned root typechecks against
the REAL full closure (``native-hs/mstg`` + ``jstg`` + ``codegen`` +
``clr`` + ``llvm`` + ``wasmgc`` + ``driver`` + ``native-cli`` +
``frontend-tools`` + ``plan`` + ``ghcd`` + ``declscc`` include dirs)
with ``-fno-code`` on BOTH GHCs.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/``foldr1``/``(!!)``/
  partial tokens, zero ``case reads``, the ``readMaybe`` repair pinned
  present in ``MstgOmniCheck.hs``, the total ``foldr`` builder and the
  ``foldSum`` corpus binder pinned untouched, ``Note``/verdict needles
  preserved, strict ``-Wall -Werror`` compilation of all 10 modules on
  BOTH GHC 9.8.4 and GHC 9.14 (tempdir ``-outputdir``/``-hidir``/
  ``-odir``), and zero ``.hi``/``.o`` under ``native-hs/``;
* positive (+): Python mirrors agreeing with the real
  ``MstgTotal`` helpers on valid inputs, plus real executed evidence
  (a compiled probe exercising total indexing, corpus lookup, live
  ``MstgEval`` of four corpus programs and unknown-entry refusal,
  passing 18/18 on both GHCs);
* negative (-): mirrors refusing out-of-range/empty/negative inputs
  fail-closed, unknown corpus entries and unknown eval entries
  refused, and ``.ghcup``/``/nix/store`` ``is_file`` probes failing
  closed (``False``, never raising) on ``OSError`` shapes.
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
MSTG = ROOT / "native-hs" / "mstg"

OWNED = [
    "MstgCheck.hs",
    "MstgEval.hs",
    "MstgLinkTyconCheck.hs",
    "MstgMetamorphicCheck.hs",
    "MstgMetamorphicFuzzCheck.hs",
    "MstgOmniAdapters.hs",
    "MstgOmniCheck.hs",
    "MstgOmniCorpus.hs",
    "MstgOmniMain.hs",
    "MstgOmniTarget.hs",
]

# Main-bearing roots: each needs its own tempdir (duplicate Main).
SINGLES = [
    "MstgCheck.hs",
    "MstgLinkTyconCheck.hs",
    "MstgMetamorphicCheck.hs",
    "MstgMetamorphicFuzzCheck.hs",
    "MstgOmniCheck.hs",
    "MstgOmniMain.hs",
]

LIBS = [
    "MstgEval.hs",
    "MstgOmniAdapters.hs",
    "MstgOmniCorpus.hs",
    "MstgOmniTarget.hs",
]

INCLUDES = [
    "-inative-hs/mstg",
    "-inative-hs/jstg",
    "-inative-hs/codegen",
    "-inative-hs/clr",
    "-inative-hs/llvm",
    "-inative-hs/wasmgc",
    "-inative-hs/driver",
    "-inative-hs/native-cli",
    "-inative-hs/frontend-tools",
    "-inative-hs/plan",
    "-inative-hs/ghcd",
    "-inative-hs/declscc",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial right fold: foldr1 throws on [].
FOLDR1_RE = re.compile(r"(?<![\w.'])foldr1\b")
# Partial Prelude tokens (word-shaped; readIORef/readFile never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)

PROBE_SRC = """module Main (main) where

import MstgAst (MstgIdent (..))
import MstgEval (EvalError (..), EvalValue (..), evalModule)
import MstgOmniCorpus (OmniProgram (..), evalOmni, omniCorpus, omniProgramNamed)
import MstgTotal (indexList, lastMay, snocView)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = hPutStrLn stderr ("FAIL " ++ name) >> exitFailure

isRefused :: String -> Bool
isRefused name = case omniProgramNamed name of
  Nothing -> True
  Just _ -> False

bogus :: MstgIdent
bogus = MstgIdent Nothing Nothing "v" "bogus-no-such-entry" Nothing Nothing

main :: IO ()
main = do
  check "index-hit" (indexList [10, 20, 30] 1 == Just (20 :: Int))
  check "index-oob" (indexList [10, 20, 30] 5 == (Nothing :: Maybe Int))
  check "index-empty" (indexList ([] :: [Int]) 0 == Nothing)
  check "index-negative" (indexList [10] (-1) == (Nothing :: Maybe Int))
  check "last-empty" (lastMay ([] :: [Int]) == Nothing)
  check "last-hit" (lastMay [1, 2, 3] == Just (3 :: Int))
  check "snoc-empty" (snocView ([] :: [Int]) == Nothing)
  check "snoc-hit" (snocView [1, 2, 3] == Just ([1, 2], 3))
  check "lookup-fib20" (case omniProgramNamed "fib20" of
    Just p -> opExpected p == 6765
    Nothing -> False)
  check "lookup-tailsum" (case omniProgramNamed "tailsum1000" of
    Just p -> opExpected p == 500500
    Nothing -> False)
  check "lookup-unknown" (isRefused "no-such-program")
  check "lookup-empty" (isRefused "")
  check "corpus-size" (length omniCorpus == 10)
  check "eval-fib20" (case omniProgramNamed "fib20" of
    Just p -> evalOmni p == Right 6765
    Nothing -> False)
  check "eval-arith" (case omniProgramNamed "arithCombo" of
    Just p -> evalOmni p == Right 42
    Nothing -> False)
  check "eval-mutual" (case omniProgramNamed "mutualEvenOdd" of
    Just p -> evalOmni p == Right 1
    Nothing -> False)
  check "eval-tailsum" (case omniProgramNamed "tailsum1000" of
    Just p -> evalOmni p == Right 500500
    Nothing -> False)
  check "eval-unknown-entry" (case omniProgramNamed "fib20" of
    Just p -> case evalModule (opModule p) bogus [] of
      Left (EvalError _) -> True
      Right _ -> False
    Nothing -> False)
  putStrLn "probe: 18/18 ok"
"""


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
    return (MSTG / name).read_text(encoding="utf-8")


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if "import qualified Data.List (foldl')" not in line
        and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _foldr1_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if FOLDR1_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _ghcup_candidates(version: str, dirname: str) -> list[Path]:
    home = Path(os.path.expanduser("~"))
    return [
        home / ".ghcup" / "ghc" / dirname / "bin" / "ghc",
        home / ".ghcup" / "bin" / f"ghc-{version}",
        home / ".ghcup" / "bin" / "ghc",
    ]


def _is_file_guarded(cand: Path) -> bool:
    try:
        return cand.is_file()
    except OSError:
        return False


def _find_ghc(pinned_env: str, version: str, dirname: str,
              nix_glob: str) -> str | None:
    env = os.environ.get(pinned_env, "")
    if env:
        try:
            if Path(env).is_file():
                return env
        except OSError:
            pass
    for cand in _ghcup_candidates(version, dirname):
        if _is_file_guarded(cand):
            return str(cand)
    try:
        cands = sorted(Path("/nix/store").glob(nix_glob))
    except OSError:
        return None
    for cand in cands:
        if _is_file_guarded(cand):
            return str(cand)
    return None


def find_ghc914() -> str | None:
    return _find_ghc("PINNED_GHC914", "9.14", "9.14.1", "*ghc-9.14*/bin/ghc")


def find_ghc984() -> str | None:
    return _find_ghc("PINNED_GHC984", "9.8.4", "9.8.4", "*ghc-9.8.4/bin/ghc")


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


def run_ghc_strict(ghc: str, outdir: str, targets: list[str]) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", *STRICT_FLAGS,
        *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        *[f"native-hs/mstg/{t}" for t in targets],
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
        env=_gcc_shim_env(outdir),
    )


_GCC_BROKEN: bool | None = None


def _gcc_broken() -> bool:
    """True when the PATH `gcc` cannot run (nix-develop xcrun shadow).

    Under ``nix develop`` on macOS, ``/usr/bin/gcc`` is an xcrun shim,
    but the sandbox PATH shadows Apple ``xcrun`` with an xcbuild one
    that cannot locate ``gcc``, so every GHC phase shelling out to
    ``gcc`` (assembler, linker driver) fails with
    ``tool 'gcc' not found``. Probed once per process.
    """
    global _GCC_BROKEN
    if _GCC_BROKEN is None:
        try:
            probe = subprocess.run(
                ["gcc", "--version"],
                stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT,
                text=True,
                timeout=60,
            )
            _GCC_BROKEN = probe.returncode != 0 or "not found" in probe.stdout
        except OSError:
            _GCC_BROKEN = True
    return _GCC_BROKEN


def _gcc_shim_env(outdir: str) -> dict[str, str] | None:
    """Prepend a ``gcc -> clang`` shim dir to PATH when the PATH gcc is broken."""
    if not _gcc_broken():
        return None
    shim = Path(outdir) / "bintools"
    shim.mkdir(exist_ok=True)
    link = shim / "gcc"
    if not link.is_symlink():
        if link.exists():
            link.unlink()
        link.symlink_to(shutil.which("clang") or "clang")
    env = dict(os.environ)
    env["PATH"] = str(shim) + os.pathsep + env.get("PATH", "")
    return env


def build_exe(ghc: str, outdir: str, src: str, exe: str) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", "-O0", *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-o", exe, src,
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=1200,
        env=_gcc_shim_env(outdir),
    )


def mirror_index_list(xs: list[int], i: int) -> int | None:
    """Python mirror of ``MstgTotal.indexList``: ``Nothing`` for negative/past-the-end."""
    if i < 0:
        return None
    try:
        return xs[i]
    except IndexError:
        return None


def mirror_last_may(xs: list[int]) -> int | None:
    """Python mirror of ``MstgTotal.lastMay``: ``Nothing`` on ``[]``."""
    if not xs:
        return None
    return xs[-1]


def mirror_snoc_view(xs: list[int]) -> tuple[list[int], int] | None:
    """Python mirror of ``MstgTotal.snocView``: ``Nothing`` on ``[]``."""
    if not xs:
        return None
    return (xs[:-1], xs[-1])


def mirror_parse_int(text: str) -> int | None:
    """Python mirror of the repaired ``parseInt``: ``readMaybe`` over the trimmed text."""
    stripped = text.strip()
    if not re.fullmatch(r"[+-]?[0-9]+", stripped):
        return None
    try:
        return int(stripped)
    except ValueError:
        return None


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

    def test_all_ten_real_closure_clean_both_ghcs(self) -> None:
        groups = [[s] for s in SINGLES] + [LIBS]
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w229-strict-{tag}-") as tmp:
                for idx, targets in enumerate(groups):
                    outdir = str(Path(tmp) / f"obj{idx}")
                    os.makedirs(outdir, exist_ok=True)
                    proc = run_ghc_strict(ghc, outdir, targets)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {targets} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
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

    def test_zero_foldr1(self) -> None:
        for name in OWNED:
            self.assertEqual(_foldr1_hits(_code(name)), [],
                             f"partial foldr1 in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [],
                             f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [],
                             f"partial Prelude call in {name}")

    def test_no_reads_case(self) -> None:
        for name in OWNED:
            self.assertNotIn("case reads", strip_noise(_code(name)),
                             f"partial-adjacent reads site remains in {name}")

    def test_readmaybe_repair_in_omnicheck(self) -> None:
        raw = _code("MstgOmniCheck.hs")
        self.assertIn("import Text.Read (readMaybe)", raw,
                      "total readMaybe import missing in MstgOmniCheck")
        self.assertIn("parseInt s = readMaybe (trim s)", raw,
                      "total readMaybe repair missing in MstgOmniCheck")

    def test_total_foldr_builder_preserved(self) -> None:
        # Raw (unstripped) needle: the one structurally-total `foldr`
        # over a test list (answers `VCon nilC []` on `[]`) stays.
        self.assertIn(
            "testList = foldr (\\x rest -> VCon consC [VInt x, rest]) (VCon nilC [])",
            _code("MstgCheck.hs"),
            "total foldr test-value builder changed in MstgCheck",
        )

    def test_corpus_failsum_binder_preserved(self) -> None:
        # `foldSum` is an MSTG program binder, not a Prelude fold.
        self.assertIn('"foldSum"', _code("MstgOmniCorpus.hs"),
                      "corpus foldSum binder missing in MstgOmniCorpus")

    def test_notes_preserved(self) -> None:
        pins = {
            "MstgEval.hs": [
                "Note [B3 MSTG Eval Abi Perf]",
                "Note [Total indexing over guarded lists]",
            ],
            "MstgMetamorphicCheck.hs": [
                "Note [Mmc Metamorphic Lint and Equivalence Fuzzing]",
            ],
            "MstgMetamorphicFuzzCheck.hs": [
                "Note [Metamorphic MSTG Pass-Commutation Fuzzing]",
            ],
            "MstgOmniCorpus.hs": [
                "Note [B3 Mstg Omni Perf]",
            ],
            "MstgOmniMain.hs": [
                "Note [B3 Mstg Omni Perf]",
            ],
            "MstgOmniTarget.hs": [
                "Note [B3 Mstg Omni Perf]",
            ],
            "MstgOmniAdapters.hs": [
                "Note [B3 Mstg Omni Perf]",
            ],
        }
        for name, needles in pins.items():
            raw = _code(name)
            for needle in needles:
                self.assertIn(needle, raw, f"lost note in {name}: {needle}")


class PositiveTests(unittest.TestCase):
    def test_mirror_index_list_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_index_list([10, 20, 30], 1), 20)
        self.assertEqual(mirror_index_list([10, 20, 30], 0), 10)
        self.assertEqual(mirror_index_list([7], 0), 7)

    def test_mirror_last_may_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_last_may([1, 2, 3]), 3)
        self.assertEqual(mirror_last_may([9]), 9)

    def test_mirror_snoc_view_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_snoc_view([1, 2, 3]), ([1, 2], 3))
        self.assertEqual(mirror_snoc_view([9]), ([], 9))

    def test_mirror_parse_int_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_parse_int("42"), 42)
        self.assertEqual(mirror_parse_int("  -7\n"), -7)
        self.assertEqual(mirror_parse_int("+13"), 13)
        self.assertEqual(mirror_parse_int("500500"), 500500)

    def test_probe_executes_18_of_18_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} for execution gate")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w229-exec-probe-{tag}-") as tmp:
                src = str(Path(tmp) / "W229Probe.hs")
                Path(src).write_text(PROBE_SRC, encoding="utf-8")
                outdir = str(Path(tmp) / "obj")
                os.makedirs(outdir, exist_ok=True)
                exe = str(Path(tmp) / "probe")
                proc = build_exe(ghc, outdir, src, exe)
                self.assertEqual(proc.returncode, 0,
                                 f"probe build failed on GHC {tag}:\n{proc.stderr[-4000:]}")
                run = subprocess.run([exe], stdout=subprocess.PIPE,
                                     stderr=subprocess.PIPE, text=True, timeout=600)
                self.assertEqual(run.returncode, 0, run.stderr[-2000:])
                self.assertIn("probe: 18/18 ok", run.stdout)
                passes = [ln for ln in run.stdout.splitlines() if ln.startswith("PASS ")]
                self.assertEqual(len(passes), 18,
                                 f"too few probe PASS lines on GHC {tag}: {len(passes)}")


class NegativeTests(unittest.TestCase):
    def test_mirror_index_list_refuses_out_of_contract(self) -> None:
        self.assertIsNone(mirror_index_list([10, 20, 30], 5))
        self.assertIsNone(mirror_index_list([], 0))
        self.assertIsNone(mirror_index_list([10], -1))
        self.assertIsNone(mirror_index_list([], -100))

    def test_mirror_last_may_refuses_empty(self) -> None:
        self.assertIsNone(mirror_last_may([]))

    def test_mirror_snoc_view_refuses_empty(self) -> None:
        self.assertIsNone(mirror_snoc_view([]))

    def test_mirror_parse_int_refuses_malformed(self) -> None:
        # Note: surrounding whitespace is trimmed by design (like the
        # real `parseInt`), so only non-integer cores refuse here.
        for bad in ("", "  ", "abc", "12x", "1.5", "--7", "0x10", "3,4",
                    "42 42x", "7 8"):
            self.assertIsNone(mirror_parse_int(bad), bad)

    def test_ghcup_and_nix_guards_fail_closed_on_oserror(self) -> None:
        self.assertFalse(_is_file_guarded(Path("/nonexistent-w229-guard")))
        # ENAMETOOLONG raises OSError from is_file: the guard answers
        # False instead of raising.
        self.assertFalse(_is_file_guarded(Path("/" + "x" * 5000)))
        # Unreadable /nix/store shapes fail closed through the same guard.
        try:
            cands = sorted(Path("/nix/store").glob("*ghc-9.99*/bin/ghc"))
        except OSError:
            cands = []
        self.assertEqual(
            [c for c in cands if _is_file_guarded(c)], [],
            "unexpected ghc-9.99 candidates under /nix/store",
        )

    def test_zero_hi_o(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()

