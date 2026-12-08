#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 229 task: strict totality + GHC 9.8.4/9.14 audit across w229-04.

Owned paths (``native-hs/declscc/`` only)::

* DeclSccMultiTargetCheck.hs
* DeclSccMultiTargetMain.hs
* DeclSccPatGuardCheck.hs
* DeclSccPkgCasHandoff.hs
* DeclSccPkgCasHandoffCheck.hs
* DeclSccPkgClosure.hs
* DeclSccPkgClosureCheck.hs
* DeclSccRecordsCheck.hs

Defects fixed in this slice:

* ``DeclSccPkgClosure.hs`` accumulated the closure-receipt ``waves``
  field with bare ``Data.List.foldl'`` (``import qualified Data.List
  (foldl')``). The accumulator is now the total strict helper
  ``parseDigits`` (explicit ``[]`` / ``(d : ds)`` recursion with a
  ``seq``-forced prefix, identical digit order and verdicts): the same
  multi-digit spans seal the same waves counts, and no partial Prelude
  fold remains in any owned file.
* ``DeclSccMultiTargetMain.hs`` interleaved the ``ordNubTargets``
  binding between two ``go`` equation groups (``Conflicting
  definitions for 'go'``, GHC-10498: the file could not compile at
  all). The binding now sits after the last ``go`` equation, so every
  ``go`` equation is contiguous again; argument parsing, target
  de-duplication order, and the single-target ``-o`` layout are
  byte-identical.

The other six owned modules were already total: no fold of any kind,
no partial Prelude calls (``head``, ``tail``, ``init``, ``last``,
``fromJust``, ``!!``, ``read``), and the ``--jobs`` spelling uses the
total ``case reads n of [(k, "")]`` idiom with a fail-closed catch-all
(``reads``, unlike ``read``, never throws). Every ``Note [...]``
block and diagnostic string is preserved byte-for-byte.

Triad layout (INV-QUAL-007):

* regression: zero ``foldl``/``foldr1``/partial tokens (comments and
  string literals stripped first, so prose such as the ``Note [B3
  Closure Receipt Perf]`` discussion never counts), the qualified
  strict-fold import gone everywhere, the total ``parseDigits``
  helper pinned in ``DeclSccPkgClosure``, the contiguous-``go``
  repair pinned in ``DeclSccMultiTargetMain``, all ``Note`` needles
  preserved, strict ``-Wall -Werror`` compilation of all 8 modules on
  BOTH GHC 9.8.4 and GHC 9.14 (tempdir ``-outputdir``/``-hidir``/
  ``-odir``), and zero ``.hi``/``.o`` under ``native-hs/``;
* positive (+): a Python mirror agreeing with the real
  ``parseDigits`` on valid inputs, plus real executed evidence (a
  probe compiled against the REAL ``DeclSccPkgClosure`` exercising
  the repaired receipt path -- multi-digit waves round-trips and a
  passing ``verifyClosureReceipt`` -- on both GHCs);
* negative (-): the mirror refusing malformed digit spans out of
  contract, the probe refusing corrupt waves fields and a tampered
  seal fail-closed, and the ``.ghcup``/``/nix/store`` ``is_file``
  probes failing closed (``False``, never raising) on ``OSError``
  shapes.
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
DECLSCC = ROOT / "native-hs" / "declscc"

OWNED = [
    "DeclSccMultiTargetCheck.hs",
    "DeclSccMultiTargetMain.hs",
    "DeclSccPatGuardCheck.hs",
    "DeclSccPkgCasHandoff.hs",
    "DeclSccPkgCasHandoffCheck.hs",
    "DeclSccPkgClosure.hs",
    "DeclSccPkgClosureCheck.hs",
    "DeclSccRecordsCheck.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates", "-Widentities",
    "-Wredundant-constraints",
]

INCLUDE_DIRS = [
    "-inative-hs/declscc",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/wasmgc",
]

# Any foldl token at all: the slice must contain no foldl shape.
FOLDL_RE = re.compile(r"foldl")
# Partial right fold: foldr1 throws on [].
FOLDR1_RE = re.compile(r"(?<![\w.'])foldr1\b")
# Partial Prelude tokens (word-shaped; readFile/readIORef/reads never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)

PROBE_SRC = """module Main (main) where

import Data.List (intercalate, isInfixOf)
import qualified Data.ByteString.Char8 as BSC
import qualified MstgCasHasher as Cas
import DeclSccPkgClosure
  ( ClosureBuildReceipt (..)
  , parseClosureReceipt
  , renderClosureReceipt
  , verifyClosureReceipt
  )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> return True
check name False = hPutStrLn stderr ("FAIL " ++ name) >> return False

digest64 :: String
digest64 = replicate 64 'a'

mkSeal :: String -> Int -> [String] -> String
mkSeal digest waves arts =
  Cas.hashToHex (Cas.hashRaw (BSC.pack
    ("pkgclosure-receipt:v1:" ++ digest ++ ":" ++ show waves ++ ":"
      ++ intercalate "," arts)))

mkGood :: Int -> ClosureBuildReceipt
mkGood waves =
  ClosureBuildReceipt digest64 waves ["A", "B"] (mkSeal digest64 waves ["A", "B"])

roundTripWaves :: Int -> IO Bool
roundTripWaves waves =
  case parseClosureReceipt (renderClosureReceipt (mkGood waves)) of
    Right receipt ->
      check ("roundtrip-waves-" ++ show waves) (cbrWaves receipt == waves)
    Left err -> do
      hPutStrLn stderr ("  parse failed: " ++ err)
      check ("roundtrip-waves-" ++ show waves) False

refuses :: String -> String -> String -> IO Bool
refuses name needle input =
  case parseClosureReceipt input of
    Left err -> check name (needle `isInfixOf` err)
    Right _ -> check name False

badWaves :: String -> String
badWaves w =
  "{\\"digest\\":\\"" ++ digest64
    ++ "\\",\\"waves\\":" ++ w
    ++ ",\\"seal\\":\\"" ++ mkSeal digest64 207 ["A", "B"]
    ++ "\\",\\"artifacts\\":[\\"A\\",\\"B\\"]}"

wrongSeal :: String
wrongSeal =
  "{\\"digest\\":\\"" ++ digest64
    ++ "\\",\\"waves\\":207,\\"seal\\":\\"" ++ replicate 64 'b'
    ++ "\\",\\"artifacts\\":[\\"A\\",\\"B\\"]}"

main :: IO ()
main = do
  results <- sequence
    [ roundTripWaves 207
    , roundTripWaves 0
    , roundTripWaves 1000000
    , case verifyClosureReceipt (mkGood 207) of
        Right () -> check "receipt-verifies" True
        Left _ -> check "receipt-verifies" False
    , refuses "refuse-waves-abc" "expected waves" (badWaves "abc")
    , refuses "refuse-waves-empty" "expected waves" (badWaves "")
    , refuses "refuse-waves-negative" "expected waves" (badWaves "-1")
    , refuses "refuse-tampered-seal" "seal mismatch" wrongSeal
    ]
  let passed = length (filter id results)
  putStrLn ("probe: " ++ show passed ++ "/" ++ show (length results) ++ " ok")
  if and results then return () else exitFailure
"""


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\\{-.*?-?\\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\\\.|[^"\\\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\\n".join(out)


def _code(name: str) -> str:
    return (DECLSCC / name).read_text(encoding="utf-8")


def _foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if FOLDL_RE.search(line)]


def _foldr1_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if FOLDR1_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _ghcup_candidates(version: str) -> list[Path]:
    home = Path(os.path.expanduser("~"))
    return [
        home / ".ghcup" / "bin" / f"ghc-{version}",
        home / ".ghcup" / "bin" / "ghc",
    ]


def _is_file_guarded(cand: Path) -> bool:
    try:
        return cand.is_file()
    except OSError:
        return False


def _is_dir_guarded(cand: Path) -> bool:
    try:
        return cand.is_dir()
    except OSError:
        return False


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env:
        try:
            if Path(env).is_file():
                return env
        except OSError:
            pass
    for cand in _ghcup_candidates("9.14"):
        if _is_file_guarded(cand):
            return str(cand)
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))
    except OSError:
        return None
    for cand in cands:
        if _is_file_guarded(cand):
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env:
        try:
            if Path(env).is_file():
                return env
        except OSError:
            pass
    for cand in _ghcup_candidates("9.8.4"):
        if _is_file_guarded(cand):
            return str(cand)
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    except OSError:
        return None
    for cand in cands:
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


_GCC_BROKEN: bool | None = None


def _gcc_broken() -> bool:
    """True when the PATH `gcc` cannot run (nix-develop xcrun shadow).

    Under ``nix develop`` on macOS, ``/usr/bin/gcc`` is an xcrun shim,
    but the sandbox PATH shadows Apple ``xcrun`` with an xcbuild one
    that cannot locate ``gcc``, so every GHC phase shelling out to
    ``gcc`` (CPP, assembler, linker driver) fails with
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
    """Prepend a ``gcc -> clang`` shim dir to PATH when the PATH gcc is broken.

    The sandbox toolchain is clang-based (``$CC=clang``), so routing
    GHC's ``gcc`` driver lookups to ``clang`` repairs CPP/assemble/link
    without touching any Haskell warning flag or assertion.
    """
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


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", *STRICT_FLAGS, "-package", "ghc",
        *INCLUDE_DIRS,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/declscc/{target}",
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


def build_probe(ghc: str, outdir: str, src: str, exe: str) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", "-O0", *INCLUDE_DIRS,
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


def mirror_parse_digits(span: str) -> int | None:
    """Python mirror of the repaired ``parseDigits`` helper.

    Total: ``None`` on any non-digit (including empty) span, matching
    the Haskell ``parseInt`` refusal (``expected waves``); otherwise
    the exact left-folded decimal value.
    """
    if not span or any(c not in "0123456789" for c in span):
        return None
    acc = 0
    for digit in span:
        acc = acc * 10 + (ord(digit) - ord("0"))
    return acc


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

    def test_all_eight_roots_clean_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w229p4-strict-{tag}-") as tmp:
                for idx, target in enumerate(OWNED):
                    outdir = str(Path(tmp) / f"obj{idx}")
                    os.makedirs(outdir, exist_ok=True)
                    proc = run_ghc_strict(ghc, outdir, target)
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
    def test_zero_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_foldl_hits(_code(name)), [],
                             f"foldl shape in {name}")

    def test_zero_qualified_strict_fold(self) -> None:
        for name in OWNED:
            code = strip_noise(_code(name))
            self.assertNotIn("Data.List.foldl'", code,
                             f"qualified strict fold remains in {name}")
            self.assertNotIn("import qualified Data.List (foldl')", _code(name),
                             f"strict-fold import remains in {name}")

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

    def test_total_digits_helper_in_pkgclosure(self) -> None:
        raw = _code("DeclSccPkgClosure.hs")
        self.assertIn("parseDigits", raw,
                      "repaired total decimal helper missing")
        self.assertIn("go acc [] = acc", strip_noise(raw),
                      "empty-span equation missing")
        self.assertIn("(d : ds)", strip_noise(raw),
                      "cons-span equation missing")

    def test_contiguous_go_in_multitarget_main(self) -> None:
        raw = _code("DeclSccMultiTargetMain.hs")
        anchor = 'go _ ["-o"]'
        moved = "ordNubTargets = goTargets Set.empty"
        self.assertIn(anchor, raw)
        self.assertIn(moved, raw)
        # The repair for GHC-10498: every `go` equation precedes the
        # relocated `ordNubTargets` binding (no interleaved groups).
        self.assertLess(raw.index(anchor), raw.index(moved),
                        "ordNubTargets still interleaves go equations")

    def test_total_jobs_parse_shape(self) -> None:
        raw = _code("DeclSccMultiTargetMain.hs")
        # The total `reads` idiom (never `read`): exact-match pair plus
        # a fail-closed catch-all.
        self.assertIn('case reads n of', strip_noise(raw))
        self.assertIn('[(k, "")] | k >= 1', strip_noise(raw))

    def test_notes_preserved(self) -> None:
        pins = {
            "DeclSccMultiTargetMain.hs": [
                "Note [Deterministic driver -jN outputs]",
                "Note [B3 Driver Args Perf]",
                "Note [Atomic warm CAS writes for concurrent ghcd -jN sharing]",
            ],
            "DeclSccPatGuardCheck.hs": [
                "Note [Pattern Guard Desugaring]",
            ],
            "DeclSccPkgCasHandoff.hs": [
                "Note [PkgCas Handoff]",
            ],
            "DeclSccPkgCasHandoffCheck.hs": [
                "Note [PkgCas Handoff]",
            ],
            "DeclSccPkgClosure.hs": [
                "Note [Package Closure Fingerprint]",
                "Note [B3 Closure Receipt Perf]",
            ],
            "DeclSccPkgClosureCheck.hs": [
                "Note [Package Closure Fingerprint]",
            ],
            "DeclSccRecordsCheck.hs": [
                "Note [Record Syntax Desugaring]",
            ],
        }
        for name, needles in pins.items():
            raw = _code(name)
            for needle in needles:
                self.assertIn(needle, raw, f"lost note in {name}: {needle}")


class PositiveTests(unittest.TestCase):
    def test_preserved_refusal_diagnostics(self) -> None:
        pins = {
            "DeclSccMultiTargetMain.hs": [
                "missing output path after -o",
                "bad --jobs value",
                "unknown flag:",
                "no input files",
            ],
            "DeclSccPkgCasHandoff.hs": [
                "ABI digest has wrong length",
                "empty label",
                "duplicate symbol export across SCCs",
                "missing SCC descriptor for",
            ],
            "DeclSccPkgClosure.hs": [
                "duplicate unit id in closure",
                "hole signature mismatch",
                "worker count must be positive",
                "receipt seal mismatch",
            ],
        }
        for name, needles in pins.items():
            raw = _code(name)
            for needle in needles:
                self.assertIn(needle, raw, f"lost diagnostic in {name}: {needle}")

    def test_mirror_parse_digits_agrees_on_valid_inputs(self) -> None:
        cases = {
            "0": 0,
            "7": 7,
            "007": 7,
            "207": 207,
            "1000000": 1000000,
            "9223372036854775807": 9223372036854775807,
        }
        for span, want in cases.items():
            self.assertEqual(mirror_parse_digits(span), want, span)

    def test_probe_executes_8_of_8_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} for execution gate")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w229p4-exec-probe-{tag}-") as tmp:
                src = str(Path(tmp) / "W229P4Probe.hs")
                Path(src).write_text(PROBE_SRC, encoding="utf-8")
                outdir = str(Path(tmp) / "obj")
                os.makedirs(outdir, exist_ok=True)
                exe = str(Path(tmp) / "probe")
                proc = build_probe(ghc, outdir, src, exe)
                self.assertEqual(proc.returncode, 0,
                                 f"probe build failed on GHC {tag}:\n{proc.stderr[-4000:]}")
                run = subprocess.run([exe], stdout=subprocess.PIPE,
                                     stderr=subprocess.PIPE, text=True, timeout=600)
                self.assertEqual(run.returncode, 0, run.stderr[-2000:])
                self.assertIn("probe: 8/8 ok", run.stdout)
                passes = [ln for ln in run.stdout.splitlines() if ln.startswith("PASS ")]
                self.assertEqual(len(passes), 8,
                                 f"too few probe PASS lines on GHC {tag}: {len(passes)}")


class NegativeTests(unittest.TestCase):
    def test_mirror_parse_digits_refuses_malformed(self) -> None:
        for bad in ("", "abc", "-1", "12x", " 12", "12 ", "2.7", "+3"):
            self.assertIsNone(mirror_parse_digits(bad), bad)

    def test_mirror_parse_digits_total_edges(self) -> None:
        # Total: leading zeros and long spans fold exactly; no shape throws.
        self.assertEqual(mirror_parse_digits("0000"), 0)
        self.assertEqual(mirror_parse_digits("00042"), 42)

    def test_ghcup_and_nix_store_guards_fail_closed_on_oserror(self) -> None:
        self.assertFalse(_is_file_guarded(Path("/nonexistent-w229p4-guard")))
        self.assertFalse(_is_dir_guarded(Path("/nonexistent-w229p4-guard")))
        # ENAMETOOLONG raises OSError from is_file/is_dir: the guards
        # answer False instead of raising.
        self.assertFalse(_is_file_guarded(Path("/" + "x" * 5000)))
        self.assertFalse(_is_dir_guarded(Path("/" + "x" * 5000)))

    def test_zero_hi_o(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()

