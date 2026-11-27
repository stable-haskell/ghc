# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the PureTH Slice 6 burndown expansion.

Slice 6 extends the hermetic PureTH stack to the next
highest-frequency upstream TH/QuasiQuotes testsuite shapes while
keeping ``runIO`` / arbitrary ``IO`` fail-closed:

* ``makeLenses``-style record field accessor/lens generation
  (``lensTripleFor`` names the exact ``view``/``set``/``over`` rule);
* ``deriveJSON``-style sum/product constructor tags (``jsonTagFor``);
* typed splices (``[|| ... ||]`` quotes evaluate, ``$$(...)`` splices
  evaluate through BCOv2 and splice back as literals);
* nested quasiquoters with source-location preservation
  (``expandNestedQuasiLoc`` threads the occurrence ``SpliceLoc``
  through unchanged; ``expandNestedLoc`` does the same for nested
  splice expansion).

Regression: the stale-count figure is not the contract -- the report
table must equal the live classification of
``docs/testing/testsuite-catalog.json``; nested expansion must stay
byte-deterministic with its span preserved; and ``newName`` hygiene
must survive nested expansion (seed-separated uniques, disjoint
binders, render-identical lens groups).

Positive (+): valid ``deriveJSON``-like, ``makeLenses``-like,
typed-splice, and QuasiQuote splices expand identically to the
expected AST/output -- through the real ``ghc-pure-th`` driver, through
a ``-Wall -Werror`` Haskell probe compiled with ``ghc`` on ``PATH``,
and through the committed ``pure-th-check`` acceptance suite
(``>= 1150`` assertions, ``0`` failures, ``0`` skips).

Negative (-): impure ``runIO`` / ``qRunIO`` / filesystem / network /
clock / environment / ``unsafePerformIO`` / foreign-import /
unknown-quoter / non-deterministic splice attempts fail closed with an
explicit hermeticity error (gate category on stderr, nonzero exit, no
artifact). A truncated catalog fails closed with no report.

Zero-``iserv`` (``INV-COMP-006``): every live leg runs under a
``PATH`` whose only entries are logging toolchain shims and
``/nonexistent-poison``, then asserts the shim log stayed empty.
"""

from __future__ import annotations

import importlib.util
import json
import os
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "run_pureth_burndown.py"
CATALOG = ROOT / "docs/testing/testsuite-catalog.json"
REPORT = ROOT / "docs/reports" / "pureth-burndown.json"
GATE_SOURCE = ROOT / "native-hs" / "pure-th" / "PureThImpurityGate.hs"
DERIVE_SOURCE = ROOT / "native-hs" / "pure-th" / "PureThDerive.hs"
DRIVER = ROOT / ".build" / "native-cli" / "bin" / "ghc-pure-th"
CHECK_BIN = ROOT / ".build" / "native-cli" / "bin" / "pure-th-check"

PURE = "pure-admitted"

SHIM_NAMES = (
    "iserv",
    "ghc-iserv",
    "ghc-iserv-dyn",
    "java",
    "dotnet",
    "wasmtime",
    "qemu-aarch64",
    "qemu-riscv64",
    "python3",
)

# (label, unit source, exact expected stdout): every positive shape.
POSITIVE_CASES: list[tuple[str, str, str]] = [
    ("deriveJSON-like", "[d| data Payment = Card Int | Cash Int |]",
     "data Payment  = Card Int|Cash Int \n\n"),
    ("makeLenses-like", "[d| data Point = MkPoint { px :: Int, py :: Int } |]",
     "data Point  = MkPoint{px :: Int,py :: Int} \n\n"),
    ("typed-quote", "[|| 6 * 7 ||]", "[|| (6 * 7) ||]\n"),
    ("typed-splice", "$$(6 * 7)", "42\n"),
    ("nested-typed", "[|| $(6 * 7) ||]", "[|| 42 ||]\n"),
    ("quasi-sql", "[sql|select 1|]", '(Database.query "select 1")\n'),
    ("quasi-regex", "[regex|a+b|]", '(Text.Regex.compile "a+b")\n'),
]

# (label, unit source, expected gate category on stderr): every refusal.
NEGATIVE_CASES: list[tuple[str, str, str]] = [
    ("runIO", "$(runIO x)", "CatRunIO"),
    ("qRunIO", "$(qRunIO x)", "CatRunIO"),
    ("readFile", "$(readFile x)", "CatFileIO"),
    ("socket", "$(socket x)", "CatNetworkIO"),
    ("clock", "$(getCurrentTime)", "CatClockIO"),
    ("getenv", "[| getEnv x |]", "CatEnvIO"),
    ("unsafe", "[| unsafePerformIO x |]", "CatUnsafePerform"),
    ("foreign-import", "[d| foreign import ccall f :: Int -> IO Int |]",
     "CatForeignImport"),
    ("unknown-quoter", "[evil|runIO now|]", "CatRunIO"),
    ("empty", "", "parse error"),
    ("unclosed-quasi", "[sql|select 1", "parse error"),
]

SLICE6_PROBE = r"""-- Slice 6 burndown library probe (compiled -Wall -Werror).
module Main (main) where

import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import PureThAst
import PureThDerive
import PureThParser
import PureThReify

note :: String -> Bool -> IO Bool
note _ True = return True
note label False = do
  hPutStrLn stderr ("FAIL: " ++ label)
  return False

sampleEnv :: ReifyEnv
sampleEnv = case parseDecs psrc of
  Right ds -> envFromDecs ds
  Left _ -> emptyReifyEnv
  where
    psrc = "data Point a = MkPoint { px :: a, py :: Int }; data Two = A | B"

main :: IO ()
main = do
  let px = mkNameQ Nothing "px"
      (v, s, o) = lensTripleFor px
  results <- sequence
    [ note "lens triple"
        (nameBase v == "viewPx" && nameBase s == "setPx" && nameBase o == "overPx")
    , note "json tag" (jsonTagFor (mkNameQ Nothing "Card") == "Card")
    , note "span renders" (renderSpliceLoc (SpliceLoc 3 7) == "3:7")
    , note "default span" (defaultSpliceLoc == SpliceLoc 1 1)
    , note "depths separate" (nestedSeed 42 1 /= nestedSeed 42 2)
    , case makeLenses sampleEnv 42 (mkNameQ Nothing "Point") of
        Right ds -> do
          let bound = any (bindsName v) ds
                && any (bindsName s) ds
                && any (bindsName o) ds
          r1 <- note "lens group binds triple" bound
          r2 <- note "lens group size" (length ds == 12)
          case makeLenses sampleEnv 43 (mkNameQ Nothing "Point") of
            Right ds2 -> do
              r3 <- note "lens renders agree" (map renderDec ds == map renderDec ds2)
              r4 <- note "lens uniques differ" (ds /= ds2)
              r5 <- note "seed witness" bindsWitness
              return (r1 && r2 && r3 && r4 && r5)
            Left _ -> note "lens seed 43 expands" False
        Left _ -> note "lens seed 42 expands" False
    , case deriveJSON sampleEnv (mkNameQ Nothing "Two") of
        Right [toJ, _] ->
          note "json sum tags"
            ("\"A\"" `isInfixOf` renderDec toJ && "\"B\"" `isInfixOf` renderDec toJ)
        _ -> note "json sum expands" False
    , case expandNestedQuasiLoc (SpliceLoc 3 7) "sql" "select 1" of
        Right (e, loc) ->
          note "nested qq span+render"
            (loc == SpliceLoc 3 7 && renderExp e == "(Database.query \"select 1\")")
        Left _ -> note "nested qq expands" False
    , case expandNestedQuasiPatLoc (SpliceLoc 3 7) "regex" "a+b" of
        Right (p, loc) ->
          note "nested qq pat span+render"
            (loc == SpliceLoc 3 7 && renderPat p == "\"a+b\"")
        Left _ -> note "nested qq pat expands" False
    , case expandNestedQuasiLoc (SpliceLoc 3 7) "evil" "runIO" of
        Left _ -> note "nested evil refused" True
        Right _ -> note "nested evil refused" False
    ]
  if and results
    then putStrLn "slice6-probe: GREEN"
    else exitFailure
  where
    bindsName n d = case d of
      SigD m _ -> m == n
      FunD m _ -> m == n
      _ -> False
    bindsWitness =
      let d42 = FunD (newName 42 "tmp" 1) []
          d43 = FunD (newName 43 "tmp" 1) []
      in bindersDisjoint [d42] [d43] && not (bindersDisjoint [d42] [d42])
"""


def _load_script():
    spec = importlib.util.spec_from_file_location("run_pureth_burndown", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["run_pureth_burndown"] = mod
    spec.loader.exec_module(mod)
    return mod


burndown = _load_script()


def _report():
    return json.loads(REPORT.read_text(encoding="utf-8"))


def _poisoned_env(shimdir: Path) -> dict:
    shimdir.mkdir(parents=True, exist_ok=True)
    log = shimdir / "shim.log"
    if log.exists():
        log.unlink()
    for name in SHIM_NAMES:
        shim = shimdir / name
        shim.write_text(
            "#!/bin/sh\n" + 'echo "SHIM_HIT $0 $@" >> "' + str(log) + '"\n' + "exit 99\n",
            encoding="utf-8",
        )
        shim.chmod(shim.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    env = {"PATH": str(shimdir) + ":/nonexistent-poison"}
    for key in ("HOME", "TMPDIR", "LANG", "LC_ALL", "TZ"):
        if key in os.environ:
            env[key] = os.environ[key]
    return env


def _shim_hits(shimdir: Path) -> int:
    log = shimdir / "shim.log"
    if not log.exists():
        return 0
    return len([line for line in log.read_text(encoding="utf-8").splitlines() if line.strip()])


def _ensure_binaries() -> None:
    if DRIVER.is_file() and CHECK_BIN.is_file():
        return
    proc = subprocess.run(
        [sys.executable, str(SCRIPT), "--no-verify"],
        capture_output=True,
        text=True,
        timeout=600,
        cwd=ROOT,
    )
    assert proc.returncode == 0, "burndown build failed:\n" + proc.stderr[-3000:]


def _pinned_ghc() -> str:
    ghc = shutil.which("ghc")
    assert ghc is not None, "no ghc on PATH (need pinned 9.14)"
    proc = subprocess.run(
        [ghc, "--version"], capture_output=True, text=True, timeout=120
    )
    assert "9.14" in (proc.stdout + proc.stderr), (
        "refusing non-9.14 ghc: " + (proc.stdout.strip() or proc.stderr.strip())
    )
    return ghc


class RegressionTest(unittest.TestCase):
    def test_report_matches_live_classification(self):
        """The report table must equal the live classifier output."""
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        universe = sorted(
            burndown.select_universe(catalog["tests"]), key=lambda t: t["id"]
        )
        table = []
        for test in universe:
            bucket, reason = burndown.classify(test)
            entry: dict = {"id": test["id"], "bucket": bucket, "reason": reason}
            if bucket == PURE:
                entry["shape_hint"] = burndown.shape_hint(test)
            table.append(entry)
        self.assertEqual(table, _report()["tests"],
                         "burndown report drifted from the classifier")
        self.assertEqual(
            _report()["catalog"]["sha256"],
            burndown._sha256_file(CATALOG),
            "catalog changed since report",
        )

    def test_report_verification_green_floor(self):
        verification = _report()["verification"]
        self.assertIsNotNone(verification, "report must carry live verification")
        counts = verification["pure_th_check"]
        self.assertGreaterEqual(counts["assertions"], 1150,
                                "slice 6 must extend the acceptance suite")
        self.assertEqual(counts["failures"], 0)
        self.assertEqual(counts["skips"], 0)
        self.assertEqual(verification["shim_invocations"], 0)

    def test_nested_expansion_deterministic_span_preserved(self):
        """Nested typed splices expand byte-identically (span preserved)."""
        _ensure_binaries()
        with tempfile.TemporaryDirectory(prefix="pureth-slice6-reg-") as tmp:
            workdir = Path(tmp)
            env = _poisoned_env(workdir / "shims")
            probe = workdir / "nested.unit"
            probe.write_text("[|| $(6 * 7) ||]", encoding="utf-8")
            first = subprocess.run(
                [str(DRIVER), "--expand", str(probe)],
                capture_output=True, text=True, timeout=120, env=env,
            )
            second = subprocess.run(
                [str(DRIVER), "--expand", str(probe)],
                capture_output=True, text=True, timeout=120, env=env,
            )
            self.assertEqual(first.returncode, 0, first.stderr[-1000:])
            self.assertEqual(first.stdout, "[|| 42 ||]\n")
            self.assertEqual(first.stdout, second.stdout,
                             "nested expansion must be deterministic")
            self.assertEqual(_shim_hits(workdir / "shims"), 0)

    def test_hygiene_witness_in_source(self):
        """The hygiene witness must exist in the shipped library."""
        derive = DERIVE_SOURCE.read_text(encoding="utf-8")
        eval_source = (ROOT / "native-hs" / "pure-th" / "PureThBcoV2Eval.hs").read_text(
            encoding="utf-8"
        )
        for symbol in ("bindersDisjoint", "nestedSeed", "lensTripleFor",
                       "jsonTagFor", "expandNestedQuasiLoc", "SpliceLoc"):
            self.assertIn(symbol, derive, symbol + " missing from PureThDerive")
        self.assertIn("expandNestedLoc", eval_source,
                      "expandNestedLoc missing from PureThBcoV2Eval")


class PositiveTest(unittest.TestCase):
    def test_valid_shapes_expand_identically(self):
        _ensure_binaries()
        with tempfile.TemporaryDirectory(prefix="pureth-slice6-pos-") as tmp:
            workdir = Path(tmp)
            env = _poisoned_env(workdir / "shims")
            for label, source, want in POSITIVE_CASES:
                probe = workdir / (label + ".unit")
                probe.write_text(source, encoding="utf-8")
                gate = subprocess.run(
                    [str(DRIVER), "--check-hermetic", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertEqual(gate.returncode, 0,
                                 label + " gate refused:\n" + gate.stderr)
                self.assertEqual(gate.stdout.strip(), "hermetic: clean")
                expand = subprocess.run(
                    [str(DRIVER), "--expand", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertEqual(expand.returncode, 0,
                                 label + " expand failed:\n" + expand.stderr)
                self.assertEqual(expand.stdout, want,
                                 label + " expansion changed")
                again = subprocess.run(
                    [str(DRIVER), "--expand", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertEqual(expand.stdout, again.stdout,
                                 label + " must expand deterministically")
            self.assertEqual(_shim_hits(workdir / "shims"), 0,
                             "no shim may fire")

    def test_haskell_probe_wall_werror_green(self):
        """Slice 6 library shapes, compiled -Wall -Werror with ghc on PATH."""
        ghc = _pinned_ghc()
        with tempfile.TemporaryDirectory(prefix="pureth-slice6-hs-") as tmp:
            workdir = Path(tmp)
            src = workdir / "Slice6Probe.hs"
            src.write_text(SLICE6_PROBE, encoding="utf-8")
            out = workdir / "slice6-probe"
            objdir = workdir / "obj"
            objdir.mkdir()
            build = subprocess.run(
                [ghc, "--make", "-O1", "-Wall", "-Werror",
                 "-hide-all-packages", "-package", "base",
                 "-inative-hs/pure-th", "-inative-hs/codegen",
                 "-inative-hs/mstg", "-inative-hs/jstg",
                 str(src), "-outputdir", str(objdir), "-o", str(out)],
                capture_output=True, text=True, timeout=600, cwd=ROOT,
            )
            self.assertEqual(build.returncode, 0,
                             "probe must compile -Wall -Werror:\n"
                             + build.stderr[-3000:])
            env = _poisoned_env(workdir / "shims")
            run = subprocess.run(
                [str(out)], capture_output=True, text=True,
                timeout=120, env=env, cwd=ROOT,
            )
            self.assertEqual(run.returncode, 0,
                             "probe failed:\n" + run.stderr[-2000:])
            self.assertIn("slice6-probe: GREEN", run.stdout)
            self.assertEqual(_shim_hits(workdir / "shims"), 0)

    def test_pure_th_check_green_poisoned(self):
        _ensure_binaries()
        with tempfile.TemporaryDirectory(prefix="pureth-slice6-check-") as tmp:
            env = _poisoned_env(Path(tmp) / "shims")
            proc = subprocess.run(
                [str(CHECK_BIN)], capture_output=True, text=True,
                timeout=300, env=env, cwd=ROOT,
            )
            self.assertEqual(proc.returncode, 0,
                             "pure-th-check failed:\n" + proc.stderr[-2000:])
            counts = {}
            for line in proc.stdout.splitlines():
                if line.startswith(("assertions:", "failures:", "skips:")):
                    key, _, value = line.partition(":")
                    counts[key] = int(value.strip())
            self.assertGreaterEqual(counts.get("assertions", -1), 1150)
            self.assertEqual(counts.get("failures"), 0)
            self.assertEqual(counts.get("skips"), 0)
            self.assertEqual(_shim_hits(Path(tmp) / "shims"), 0)


class NegativeTest(unittest.TestCase):
    def test_impure_shapes_fail_closed_explicit(self):
        _ensure_binaries()
        with tempfile.TemporaryDirectory(prefix="pureth-slice6-neg-") as tmp:
            workdir = Path(tmp)
            env = _poisoned_env(workdir / "shims")
            for label, source, want in NEGATIVE_CASES:
                probe = workdir / (label + ".unit")
                probe.write_text(source, encoding="utf-8")
                proc = subprocess.run(
                    [str(DRIVER), "--check-hermetic", str(probe)],
                    capture_output=True, text=True, timeout=120, env=env,
                )
                self.assertNotEqual(proc.returncode, 0, label + " must refuse")
                self.assertIn(want, proc.stderr + proc.stdout,
                              label + " must name " + want)
                self.assertTrue((proc.stderr + proc.stdout).strip(),
                                label + " must explain the refusal")
            # Non-determinism refuses deterministically: same verdict twice.
            probe = workdir / "clock.unit"
            probe.write_text("$(getCurrentTime)", encoding="utf-8")
            first = subprocess.run(
                [str(DRIVER), "--check-hermetic", str(probe)],
                capture_output=True, text=True, timeout=120, env=env,
            )
            second = subprocess.run(
                [str(DRIVER), "--check-hermetic", str(probe)],
                capture_output=True, text=True, timeout=120, env=env,
            )
            self.assertNotEqual(first.returncode, 0)
            self.assertEqual(first.stderr, second.stderr,
                             "refusal must be deterministic")
            self.assertEqual(_shim_hits(workdir / "shims"), 0,
                             "refusals must not exec shims")

    def test_truncated_catalog_fails_closed(self):
        with tempfile.TemporaryDirectory(prefix="pureth-slice6-neg-") as tmp:
            broken = Path(tmp) / "catalog.json"
            broken.write_text('{"tests": [{"id": ', encoding="utf-8")
            proc = subprocess.run(
                [sys.executable, str(SCRIPT),
                 "--catalog", str(broken),
                 "--out", str(Path(tmp) / "out.json"),
                 "--no-verify"],
                capture_output=True, text=True, timeout=120, cwd=ROOT,
            )
            self.assertNotEqual(proc.returncode, 0,
                                "truncated catalog must fail closed")
            self.assertFalse((Path(tmp) / "out.json").exists(),
                             "no report on corrupt input")


if __name__ == "__main__":
    unittest.main()
