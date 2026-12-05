"""INV-QUAL-007 triad for Batch 125 native-driver general performance (Plan B3).

The owned ``native-hs/driver/`` slice paid O(N^2) list appends,
``nub`` duplicate scans, and repeated linear lookups on growing
inputs: ``pSource ++ [arg]`` per argv word, ``nub``-based duplicate
and sorted-unique checks over document/license/class inventories,
``elem``/``lookup`` probes rebuilt per call, and ``concatMap``
escaping with per-character intermediate strings. The repair replaces
them with ``Data.Set``/``Data.Map.Strict`` probes, hoisted per-kind
spelling pools, a reversed accumulator, strict ``foldl'`` folds, and a
``ShowS`` difference-list renderer. Zero new CLI flags
(INV-QUAL-006), zero benchmark-specific special-casing, identical
outputs and fail-closed refusals.

INV-QUAL-007 triad mapping (all legs live in this module plus the
standalone Haskell check it builds and runs):

* regression: the exact new shapes absent pre-fix (``strictSortedUnique``,
  ``hasDuplicates``/``hasDuplicateBindings``/``hasNoDuplicates``,
  ``firstDupSorted``, ``nubOrd``, hoisted per-kind spelling pools and
  key sets, ``pSourcesRev``, strict ``foldl'`` folds, ``ShowS``
  escaping) plus the absence of every remaining ``nub`` call in the
  owned files, and the live ``PerfNativeDriverPlanB3Check`` agreement
  that cannot pass on the pre-fix tree (the new entry points and pools
  do not exist there).
* positive (+): valid general behaviour that must stay green -- the
  live check binary builds clean under the full strict flag set and
  every leg passes (census/canonical goldens, receipt render/parse
  round-trips, gate reuse, policy goldens, slice ordering, capture
  chunk agreement, completion determinism); the flag-sprawl audit
  reports nothing attributable to this batch (zero new flags;
  repo-wide registry drift is pre-existing and reported separately);
  every edited module keeps its export list.
* negative (-): refusals and fail-closed behaviour -- corrupt receipts,
  duplicate bindings, escaping paths, bad validators/caps, unknown
  executables, and malformed manifests all refuse deterministically
  (proved inside the check binary); no benchmark, symbol, or constant
  token appears in any new or edited code (INV-QUAL-006); no edited
  library module grows CLI surface.

No timing assertions: this lane pins the mechanism (set/map probes,
hoisted tables, strict folds, byte-identical rendering), never
wall-clock ratios. This module never skips: an unavailable pinned GHC
leg fails loudly instead of passing vacuously.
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
CHECK = DRIVER / "PerfNativeDriverPlanB3Check.hs"

PINNED_GHC = os.environ.get(
    "PINNED_GHC",
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc",
)
JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3",
)

# Owned production files for this batch: the ONLY .hs modules this
# slice may touch (plus the new Check file and this triad).
OWNED = (
    "BootArchiveReuse.hs",
    "BootCanonicalJson.hs",
    "BootEnvelopeCensus.hs",
    "BootNativeGate.hs",
    "BootNativeMint.hs",
    "BootNativeReceipt.hs",
    "CanonicalMultibackendCompile.hs",
    "Capture.hs",
    "CliHelpAndCompletions.hs",
    "CompilerFrontendPipePolicy.hs",
    "CompilerPolicy.hs",
    "DriverBinding.hs",
    "DriverSlice.hs",
)

# Regression pins: new shapes absent pre-fix (each fails on the old tree).
REGRESSION_PINS = (
    (DRIVER / "BootArchiveReuse.hs", "strictSortedUnique"),
    (DRIVER / "BootArchiveReuse.hs", "hasDuplicates"),
    (DRIVER / "BootArchiveReuse.hs", "firstDupSorted"),
    (DRIVER / "BootArchiveReuse.hs", "manifestKeySet"),
    (DRIVER / "BootArchiveReuse.hs", "executableAttributeSet"),
    (DRIVER / "BootArchiveReuse.hs", "import qualified Data.Set as Set"),
    (DRIVER / "BootNativeReceipt.hs", "hasDuplicateBindings"),
    (DRIVER / "BootNativeReceipt.hs", "receiptKeySet"),
    (DRIVER / "BootNativeReceipt.hs", "foldl' step 0 text"),
    (DRIVER / "BootNativeReceipt.hs", "build :: String -> ShowS"),
    (DRIVER / "CompilerPolicy.hs", "hasNoDuplicates"),
    (DRIVER / "CompilerPolicy.hs", "import qualified Data.Map.Strict as Map"),
    (DRIVER / "CompilerPolicy.hs", "validPathEnv :: Map.Map String String"),
    (DRIVER / "CliHelpAndCompletions.hs", "nubOrd"),
    (DRIVER / "CliHelpAndCompletions.hs", "spellingsJvmPool"),
    (DRIVER / "CliHelpAndCompletions.hs", "spellingsUnifiedSet"),
    (DRIVER / "CliHelpAndCompletions.hs", "extensionNameSet"),
    (DRIVER / "CliHelpAndCompletions.hs", "valueFlagSet"),
    (DRIVER / "CliHelpAndCompletions.hs", "foldl' step [0 .. length ys] xs"),
    (DRIVER / "DriverSlice.hs", "pSourcesRev"),
    (DRIVER / "DriverBinding.hs", "isHexLowerChar"),
    (CHECK, "PerfNativeDriverPlanB3Check: all legs passed"),
)

# Export-list spot pins: these names must stay exported (INV-QUAL-004
# module discipline; the batch preserves every export list).
EXPORT_PINS = (
    (DRIVER / "BootArchiveReuse.hs", "declineForFresh"),
    (DRIVER / "BootArchiveReuse.hs", "parseBootArchiveManifest"),
    (DRIVER / "BootNativeReceipt.hs", "renderBootNativeReceiptJson"),
    (DRIVER / "BootNativeReceipt.hs", "parseBootNativeReceipt"),
    (DRIVER / "BootNativeReceipt.hs", "isHexSha256"),
    (DRIVER / "CompilerPolicy.hs", "compilerPolicyWithDarwinFrontend"),
    (DRIVER / "CompilerPolicy.hs", "darwinRuntimeBaseline"),
    (DRIVER / "CompilerPolicy.hs", "wrapStageArgv"),
    (DRIVER / "CliHelpAndCompletions.hs", "suggestUnknownFlag"),
    (DRIVER / "CliHelpAndCompletions.hs", "levenshtein"),
    (DRIVER / "CliHelpAndCompletions.hs", "allKnownSpellings"),
    (DRIVER / "DriverSlice.hs", "parseArgs"),
    (DRIVER / "DriverSlice.hs", "TooManySources"),
)

# New-logic regions must carry zero benchmark tokens (INV-QUAL-006).
# Only distinctive multi-character names are listed: short fragments
# such as "tak"/"fib" occur inside ordinary words ("take") and would
# false-positive on untouched code.
FORBIDDEN_TOKENS = (
    "nofib",
    "bernoulli",
    "pidigits",
    "wheel-sieve",
    "sentinel",
    "showkernel",
    "benchmark-suite",
)


def _text(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _code_text(path: Path) -> str:
    """File text with the order-preserving ``nubOrd`` name and quoted
    ``'nub'`` comment mentions removed, so a word-boundary ``nub`` hit
    is always a genuine remaining quadratic call."""
    return _text(path).replace("nubOrd", "").replace("'nub'", "")


def _scannable_text(path: Path) -> str:
    """File text minus this triad's own ``FORBIDDEN_TOKENS`` definition
    block, so the token audit cannot false-positive on the denylist
    itself."""
    text = _text(path)
    start = text.find("FORBIDDEN_TOKENS = (")
    if start < 0:
        return text
    end = text.find(")", start)
    if end < 0:
        return text
    return text[:start] + text[end + 1 :]


def _ghc_or_fail() -> str:
    ghc = PINNED_GHC
    if not (Path(ghc).is_file() and os.access(ghc, os.X_OK)):
        raise AssertionError(f"live Haskell leg unavailable: no pinned GHC at {ghc}")
    return ghc


def _env() -> dict[str, str]:
    env = dict(os.environ)
    env["JAVA_HOME"] = JAVA_HOME
    env["PATH"] = os.path.join(JAVA_HOME, "bin") + os.pathsep + env.get("PATH", "")
    return env


def _build_and_run(ghc: str, tmp: Path) -> subprocess.CompletedProcess[str]:
    obj = tmp / "obj"
    obj.mkdir(parents=True, exist_ok=True)
    out = tmp / "bin" / "perf-native-driver-plan-b3-check"
    out.parent.mkdir(parents=True, exist_ok=True)
    build = subprocess.run(
        [
            ghc, "--make", "-O1",
            "-Wall", "-Werror", "-Wcompat",
            "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
            "-Widentities", "-Wredundant-constraints",
            "-Wmissing-export-lists",
            "-threaded", "-rtsopts",
            "-hide-all-packages",
            "-package", "base", "-package", "bytestring",
            "-package", "containers", "-package", "directory",
            "-package", "filepath", "-package", "text", "-package", "unix",
            "-inative-hs/driver", "-inative-hs/jstg",
            str(CHECK),
            "-outputdir", str(obj), "-o", str(out),
        ],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT), env=_env(),
    )
    if build.returncode != 0:
        raise AssertionError(
            "check binary build failed:\n" + build.stdout[-4000:] + build.stderr[-4000:]
        )
    run = subprocess.run(
        [str(out)], capture_output=True, text=True, timeout=300,
        cwd=str(ROOT), env=_env(),
    )
    return run


class RegressionPinsTests(unittest.TestCase):
    """Regression: lane source pins absent pre-fix."""

    def test_source_pins_present(self) -> None:
        for path, token in REGRESSION_PINS:
            with self.subTest(path=path.name, token=token):
                self.assertTrue(path.is_file(), f"missing owned file {path}")
                self.assertIn(token, _text(path), f"missing pin {token}")

    def test_no_nub_calls_in_owned_files(self) -> None:
        for name in OWNED:
            with self.subTest(module=name):
                text = _code_text(DRIVER / name)
                self.assertIsNone(
                    re.search(r"\bnub\b", text),
                    f"remaining nub call in owned file {name}",
                )

    def test_export_lists_preserved(self) -> None:
        for path, token in EXPORT_PINS:
            with self.subTest(path=path.name, token=token):
                self.assertIn(token, _text(path), f"export lost {token}")


class PositiveTests(unittest.TestCase):
    """Positive (+): the live check builds clean and every leg passes."""

    def test_check_binary_builds_and_passes(self) -> None:
        ghc = _ghc_or_fail()
        with tempfile.TemporaryDirectory(prefix="perf-b3-") as raw:
            run = _build_and_run(ghc, Path(raw))
        self.assertEqual(run.returncode, 0, msg=run.stderr[-4000:])
        self.assertIn(
            "PerfNativeDriverPlanB3Check: all legs passed", run.stdout,
        )

    def test_flag_sprawl_audit_clean(self) -> None:
        # Repo-wide ``--check`` is red on pre-existing registry drift
        # (349 problems with and without this batch, verified by a
        # stash comparison; zero entries reference any batch file), so
        # this leg pins exactly what the batch controls: the audit
        # reports no problem attributable to an owned, Check, or triad
        # file. Regenerating the registry (``--write``) would touch
        # out-of-scope docs/reports and is explicitly not done here.
        probe = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT), env=_env(),
        )
        report = probe.stdout + probe.stderr
        batch_tokens = list(OWNED) + [
            "PerfNativeDriverPlanB3Check",
            "test_perf_native_driver_plan_b3_triad",
        ]
        hits = [token for token in batch_tokens if token in report]
        self.assertEqual(hits, [], msg=report[-4000:])


class NegativeTests(unittest.TestCase):
    """Negative (-): refusals stay fail-closed, zero benchmark tokens."""

    def test_no_benchmark_tokens(self) -> None:
        targets = [DRIVER / name for name in OWNED] + [CHECK, Path(__file__)]
        for path in targets:
            with self.subTest(path=path.name):
                lowered = _scannable_text(path).lower()
                for token in FORBIDDEN_TOKENS:
                    self.assertNotIn(
                        token, lowered,
                        f"benchmark token {token!r} in {path.name}",
                    )

    def test_no_new_cli_surface_in_libraries(self) -> None:
        for name in OWNED:
            with self.subTest(module=name):
                text = _text(DRIVER / name)
                is_main = re.search(r"^module Main\b", text, re.M) is not None
                if is_main:
                    continue
                self.assertNotIn("getArgs", text, f"CLI surface in {name}")
                self.assertNotIn("getProgName", text, f"CLI surface in {name}")

    def test_check_takes_no_flags(self) -> None:
        text = _text(CHECK)
        self.assertNotIn("getArgs", text)
        self.assertNotIn("GetOpt", text)
        # Word-boundary match: the export name ``wrapStageArgv`` must
        # not count as an argv binding.
        self.assertIsNone(re.search(r"\bargv\b", text))


if __name__ == "__main__":
    unittest.main()
