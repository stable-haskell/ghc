# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 137 native Stackage-driver performance (B3).

The owned ``native-hs/driver/`` Stackage DAG/classifier/triage/driver
slice plus the PureJvm corpus runner paid O(N^2) list appends,
``nub``-based duplicate scans, and repeated linear package/module
lookups on growing inputs: ``optWorkloads ++ [name]`` per workload
flag, ``notElem workloadNames`` validation scans, linear
``lookupWorkload`` filters, ``nub`` dedup across snapshot/report/pixel
inventories, ``elem`` probes rebuilt per stanza/dependency call, Tarjan
on-stack ``elem`` scans, fixpoint excluded-cone rescans, Kahn
``maximum`` recomputation per layer, per-bucket ``length [..]``
tallies, four-pass framework-summary scans, per-character alphabet
walks, ``2 ^`` bit arithmetic, left-nested ``(++)`` JSON/markdown
rendering, and O(N) ``filter`` environment merges. The repair replaces
them with strict ``Data.Set``/``Data.Map.Strict`` probes, hoisted
alphabet/probe tables, a reversed argv accumulator, a single-pass
summary fold with first-match-wins precedence, ``shiftL``/mask bit
arithmetic, strict ``foldl'`` folds, and ``ShowS`` difference-list
renderers. Zero new CLI flags (INV-QUAL-006), zero benchmark-specific
special-casing, identical outputs and fail-closed refusals.

INV-QUAL-007 triad mapping (all legs live in this module plus the
standalone Haskell check it builds and runs):

* regression: the exact new shapes absent pre-fix (``nubOrd``,
  ``qShowS``/``jsonEscapeShowS``/``bytesToHexShowS``,
  ``nixAlphabetMap``/``b64AlphabetMap``, ``workloadMap``,
  ``driverNameSet``/``hasDriver``, ``bootOracleSet``,
  ``jvmFromSourceSet``, ``closureSet``/``yamlKeySet``/``pairSet``/
  ``waveIndex``, ``revWorkloads``/``nameSet``, ``renderQuotedList``/
  ``renderPackages``/``renderPasses``, ``onStkOf``/``reverseDeps``,
  ``emitEntryShowS``/``objMap``, ``targetCounts``, ``jsonStrShowS``)
  plus the absence of every remaining ``nub`` call in the owned
  files, and the live ``PerfNativeStackageDriverB3Check`` agreement
  that cannot pass on the pre-fix tree (the new entry points do not
  exist there).
* positive (+): valid general behaviour that must stay green -- the
  live check binary builds clean under the full strict flag set and
  every leg passes (classifier profiles, DAG waves/cycles/blockers/
  keys, triage taxonomy/JSON/dispositions, driver lookup, hash
  encodings, pixel/report/snapshot rendering and round-trips,
  single-pass summaries, hermetic process echo, 63-workload corpus
  index); the flag-sprawl audit reports nothing attributable to this
  batch (zero new flags); every edited module keeps its export list.
* negative (-): refusals and fail-closed behaviour -- corrupt
  snapshots/sizes, unknown workloads, out-of-alphabet hashes, and
  diverged legs all refuse deterministically (proved inside the
  check binary); no benchmark, symbol, or constant token appears in
  any new or edited code (INV-QUAL-006; the workload corpus keeps
  its pre-existing canonical program names, which are data, not
  special-casing); no edited library module grows CLI surface; the
  check binary takes no flags.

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
CHECK = DRIVER / "PerfNativeStackageDriverB3Check.hs"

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
    "StackageClassifier.hs",
    "StackageConformanceMain.hs",
    "StackageDagPlanner.hs",
    "StackageDiffTriage.hs",
    "StackageDiffTriageMain.hs",
    "StackageDrivers.hs",
    "StackageHashUtil.hs",
    "StackagePixelFacet.hs",
    "StackageProcess.hs",
    "StackageReportEmitter.hs",
    "StackageSnapshotModel.hs",
    "StackageTestRunner.hs",
    "PureJvmSuiteRunner.hs",
    "PureJvmWorkloadCorpus.hs",
)

# Regression pins: new shapes absent pre-fix (each fails on the old tree).
REGRESSION_PINS = (
    (DRIVER / "StackageClassifier.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "StackageClassifier.hs", "ghcInternalSet"),
    (DRIVER / "StackageClassifier.hs", "systemLibSet"),
    (DRIVER / "StackageClassifier.hs", "ffiExtSet"),
    (DRIVER / "StackageClassifier.hs", "nubOrd"),
    (DRIVER / "StackageConformanceMain.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "StackageConformanceMain.hs", "bootOracleSet"),
    (DRIVER / "StackageConformanceMain.hs", "jvmFromSourceSet"),
    (DRIVER / "StackageConformanceMain.hs", "closureSet"),
    (DRIVER / "StackageConformanceMain.hs", "yamlKeySet"),
    (DRIVER / "StackageConformanceMain.hs", "pairSet"),
    (DRIVER / "StackageConformanceMain.hs", "waveIndex"),
    (DRIVER / "StackageConformanceMain.hs", "nubOrd"),
    (DRIVER / "StackageDagPlanner.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "StackageDagPlanner.hs", "onStkOf"),
    (DRIVER / "StackageDagPlanner.hs", "reverseDeps"),
    (DRIVER / "StackageDagPlanner.hs", "nubOrd"),
    (DRIVER / "StackageDiffTriage.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "StackageDiffTriage.hs", "qShowS"),
    (DRIVER / "StackageDiffTriage.hs", "maybeRcShowS"),
    (DRIVER / "StackageDiffTriageMain.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "StackageDrivers.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "StackageDrivers.hs", "driverNameSet"),
    (DRIVER / "StackageDrivers.hs", "hasDriver"),
    (DRIVER / "StackageDrivers.hs", "nubOrd"),
    (DRIVER / "StackageHashUtil.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "StackageHashUtil.hs", "nixAlphabetMap"),
    (DRIVER / "StackageHashUtil.hs", "b64AlphabetMap"),
    (DRIVER / "StackageHashUtil.hs", "bytesToHexShowS"),
    (DRIVER / "StackageHashUtil.hs", "nixAlphabetVal"),
    (DRIVER / "StackageHashUtil.hs", "b64AlphabetVal"),
    (DRIVER / "StackageHashUtil.hs", "nubOrd"),
    (DRIVER / "StackagePixelFacet.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "StackagePixelFacet.hs", "qShowS"),
    (DRIVER / "StackagePixelFacet.hs", "targetCounts"),
    (DRIVER / "StackagePixelFacet.hs", "nubOrd"),
    (DRIVER / "StackageProcess.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "StackageProcess.hs", "Map.union (Map.fromList extraEnv"),
    (DRIVER / "StackageReportEmitter.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "StackageReportEmitter.hs", "qShowS"),
    (DRIVER / "StackageReportEmitter.hs", "renderQuotedList"),
    (DRIVER / "StackageReportEmitter.hs", "renderPackages"),
    (DRIVER / "StackageReportEmitter.hs", "nubOrd"),
    (DRIVER / "StackageSnapshotModel.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "StackageSnapshotModel.hs", "jsonEscapeShowS"),
    (DRIVER / "StackageSnapshotModel.hs", "emitEntryShowS"),
    (DRIVER / "StackageSnapshotModel.hs", "objMap"),
    (DRIVER / "StackageSnapshotModel.hs", "nubOrd"),
    (DRIVER / "StackageTestRunner.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "StackageTestRunner.hs", "first matching line per"),
    (DRIVER / "StackageTestRunner.hs", "nubOrd"),
    (DRIVER / "PureJvmSuiteRunner.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "PureJvmSuiteRunner.hs", "jsonStrShowS"),
    (DRIVER / "PureJvmSuiteRunner.hs", "revWorkloads"),
    (DRIVER / "PureJvmSuiteRunner.hs", "renderPasses"),
    (DRIVER / "PureJvmWorkloadCorpus.hs", "Note [B3 Stackage Driver Perf]"),
    (DRIVER / "PureJvmWorkloadCorpus.hs", "workloadMap"),
    (DRIVER / "PureJvmWorkloadCorpus.hs", "nubOrd"),
    (CHECK, "PerfNativeStackageDriverB3Check: all legs passed"),
)

# Export-list spot pins: these names must stay exported (INV-QUAL-004
# module discipline; the batch preserves every export list).
EXPORT_PINS = (
    (DRIVER / "StackageClassifier.hs", "classifyPackage"),
    (DRIVER / "StackageClassifier.hs", "classifyTestSuite"),
    (DRIVER / "StackageClassifier.hs", "profileLabel"),
    (DRIVER / "StackageDagPlanner.hs", "planWaves"),
    (DRIVER / "StackageDagPlanner.hs", "tarjanSCC"),
    (DRIVER / "StackageDagPlanner.hs", "buildKey"),
    (DRIVER / "StackageDagPlanner.hs", "testKey"),
    (DRIVER / "StackageDiffTriage.hs", "compareDiffTriage"),
    (DRIVER / "StackageDiffTriage.hs", "triageLabel"),
    (DRIVER / "StackageDiffTriage.hs", "pruneUnsupported"),
    (DRIVER / "StackageDrivers.hs", "driverFor"),
    (DRIVER / "StackageDrivers.hs", "driverNames"),
    (DRIVER / "StackageHashUtil.hs", "expectedHex"),
    (DRIVER / "StackageHashUtil.hs", "fileShaHex"),
    (DRIVER / "StackagePixelFacet.hs", "emitPixelJson"),
    (DRIVER / "StackagePixelFacet.hs", "emitPixelPng"),
    (DRIVER / "StackageProcess.hs", "runBounded"),
    (DRIVER / "StackageReportEmitter.hs", "emitReportJson"),
    (DRIVER / "StackageReportEmitter.hs", "emitReportMarkdown"),
    (DRIVER / "StackageSnapshotModel.hs", "emitSnapshotJson"),
    (DRIVER / "StackageSnapshotModel.hs", "parseSnapshotJson"),
    (DRIVER / "StackageTestRunner.hs", "compareLegs"),
    (DRIVER / "StackageTestRunner.hs", "normalizeOutput"),
    (DRIVER / "StackageTestRunner.hs", "parseFrameworkSummary"),
    (DRIVER / "PureJvmWorkloadCorpus.hs", "lookupWorkload"),
    (DRIVER / "PureJvmWorkloadCorpus.hs", "workloadNames"),
    (DRIVER / "PureJvmWorkloadCorpus.hs", "allWorkloads"),
)

# New-logic regions must carry zero benchmark tokens (INV-QUAL-006).
# Only distinctive multi-character names are listed: the workload
# corpus legitimately names canonical programs (fib/tak/collatz, NoFib
# programs) as data, which is not benchmark special-casing, so those
# short names are excluded here to avoid false positives on
# pre-existing corpus content.
FORBIDDEN_TOKENS = (
    "pidigits",
    "sentinel",
    "showkernel",
    "benchmark-suite",
)


def _text(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _code_text(path: Path) -> str:
    """File text with the order-preserving ``nubOrd`` name removed, so a
    word-boundary ``nub`` hit is always a genuine remaining quadratic
    call."""
    return _text(path).replace("nubOrd", "")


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
    deps = tmp / "deps"
    deps.mkdir(parents=True, exist_ok=True)
    # MstgCasHasher lives in native-hs/jstg, outside this sparse
    # worktree checkout: materialize the tracked source read-only
    # into the temp build dir (never into the working tree).
    show = subprocess.run(
        ["git", "show", "HEAD:native-hs/jstg/MstgCasHasher.hs"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if show.returncode != 0:
        raise AssertionError("cannot materialize MstgCasHasher from git")
    (deps / "MstgCasHasher.hs").write_text(show.stdout, encoding="utf-8")
    out = tmp / "bin" / "perf-native-stackage-driver-b3-check"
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
            "-package", "filepath", "-package", "process",
            "-inative-hs/driver", "-i" + str(deps),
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


class ScopeTests(unittest.TestCase):
    """Scope: the lane touches only its owned paths."""

    def test_subjects_present(self) -> None:
        for name in OWNED:
            with self.subTest(module=name):
                self.assertTrue((DRIVER / name).is_file(), f"missing owned file {name}")
        self.assertTrue(CHECK.is_file(), "missing Check file")
        self.assertTrue(Path(__file__).is_file(), "missing triad file")

    def test_lane_touches_only_owned_paths(self) -> None:
        probe = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            capture_output=True, text=True, timeout=120,
            cwd=str(ROOT), env=_env(),
        )
        self.assertEqual(probe.returncode, 0, msg=probe.stderr[-2000:])
        allowed = {f"native-hs/driver/{name}" for name in OWNED}
        allowed.add("native-hs/driver/PerfNativeStackageDriverB3Check.hs")
        allowed.add("tests/bench/test_perf_native_stackage_driver_b3_triad.py")
        touched = []
        for line in probe.stdout.splitlines():
            path = line[3:].strip().split(" -> ")[-1].strip().strip('"')
            if path:
                touched.append(path)
        unexpected = [p for p in touched if p not in allowed]
        self.assertEqual(unexpected, [], msg=f"out-of-lane edits: {unexpected}")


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
    """Positive (+): the live check builds and every leg passes."""

    def test_check_binary_builds_and_passes(self) -> None:
        ghc = _ghc_or_fail()
        with tempfile.TemporaryDirectory(prefix="perf-b3-") as raw:
            run = _build_and_run(ghc, Path(raw))
        self.assertEqual(run.returncode, 0, msg=run.stderr[-4000:])
        self.assertIn(
            "PerfNativeStackageDriverB3Check: all legs passed", run.stdout,
        )

    def test_check_binary_takes_no_flags(self) -> None:
        text = _text(CHECK)
        self.assertNotIn("getArgs", text)
        self.assertNotIn("GetOpt", text)
        self.assertIsNone(re.search(r"\bargv\b", text))

    def test_flag_sprawl_audit_clean(self) -> None:
        # Repo-wide ``--check`` is red on pre-existing registry drift;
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
            "PerfNativeStackageDriverB3Check",
            "test_perf_native_stackage_driver_b3_triad",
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


if __name__ == "__main__":
    unittest.main()
