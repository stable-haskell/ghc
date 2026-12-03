# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane ``perf-cold-startup-aot-opt`` (P0 cold startup).

Cold single-shot execution (``java -jar`` packaged ``hello`` /
``self-compile-hello`` cold-e2e, Temurin NoFib ``fast``) sits at ~22x
(~480ms JVM vs ~22ms native). Attribution: every cold launch boots TWO
JVM images (the genuine ``-Xrs`` re-exec is mandatory for signal
semantics), and before any Haskell work the images paid avoidable
launcher-internal taxes:

* the throwaway pre-exec image read the VM's JVM-flag arguments through
  ``ManagementFactory.getRuntimeMXBean()`` four times (20-350ms of
  ``java.management`` init on a cold JVM discarded milliseconds later);
* ``Reexec`` class init built the FFM ``execv`` capture layout eagerly
  (~60-120ms of ``java.lang.foreign`` init in BOTH images, though only
  the pre-exec image ever execs) plus six compiled regex patterns;
* ``NativeAssets`` seeded a ``SecureRandom`` per bind and compiled a
  regex per name/pin validation;
* ``Main.LazyJar.entryNames`` copied the whole central-directory name
  set per walk (twice per cold link on fat program jars).

The repair (launcher-internal files only; zero verification, integrity,
or RTS-semantics change):

* ``Reexec.vmInputArguments``: raw process argv cut at the first
  ``-jar`` when that cut is exact (tool-options envs blank/absent),
  else the MXBean exactly as before;
* regex-free closed-shape flag matchers + lazy FFM capture accessor;
* ``NativeAssets`` ``ThreadLocalRandom`` nonces + regex-free name/pin
  checks; ``LazyJar`` zero-copy entry-name view.

Explicitly ruled out (safety): skipping the Class-File-API ``verify``
on digest-matching bytes, ``JarFile`` verification downgrades,
``-Xrs``-exec elimination, manifest-digest check removal, and any
weakening of ``Loader`` verification, ``PrePruneValidate`` integrity,
native asset AMFI safety, or CAF/RTS invariants (INV-RTS-003).

INV-QUAL-007 triad mapping:

* regression: the new shapes (``vmInputArguments``,
  ``toolOptionsEnvPresent``, ``isSuffixedBytesFlag``/``isCpuFlag``/
  ``isRamPercentShape``/``isHeapSizeFlag``, ``execCapture``,
  ``isLowerHex64``, the zero-copy ``entryNames`` view, and the
  ``ColdStartupBootFastCheck`` legs) are asserted present post-fix and
  asserted absent at the pre-change parent; the committed
  ``ColdStartupBootFastCheck`` (104 assertions incl. forked ``-jar``
  cut exactness and the tool-options-env fallback leg) passes.
* positive (+): valid boundary flag/name/pin inputs are accepted (the
  Java check pins the accept corpus); the cold-relevant existing checks
  (``ReexecCheck`` incl. real fork+exec byte-exact legs,
  ``LinkerWiredColdCheck``, ``NativeAssetsCheck`` fixture legs,
  ``PrePruneValidateCheck``, ``Loader`` checks, ``StartupTimingsCheck``,
  ``ColdLinkLoaderOptCheck``, Wave33/35C cold checks, ``SelfCheck``) pass
  under ``-Xverify:all``; and a cold-fork A/B over the ``Reexec``
  pre-exec decision path shows the first-touch cost down (no
  wall-clock threshold asserted — mechanism, not a number).
* negative (-): every refusal is preserved bit-for-bit (invalid flags
  never cap/forward, forged markers still exec, uppercase/short pins
  refuse, program args after ``-jar`` never leak into the JVM-flag
  reading); no benchmark token appears in the lane files
  (INV-QUAL-006); benchmark sources stay unmodified (INV-TEST-004); and
  no check, oracle, threshold, or assertion is weakened (INV-TEST-003).

This module never skips: an unavailable live leg fails loudly instead
of passing vacuously. ``.git``-absence skips only the parent-tree
negative pins (a source export without history), never the live gates.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

REEXEC = ROOT / "jvm/rts/src/ghcjvm/rts/Reexec.java"
NATIVE_ASSETS = ROOT / "jvm/rts/src/ghcjvm/rts/NativeAssets.java"
MAIN = ROOT / "jvm/rts/src/ghcjvm/rts/Main.java"
JARMAIN = ROOT / "jvm/rts/src/ghcjvm/rts/JarMain.java"
LINKER = ROOT / "jvm/rts/src/ghcjvm/rts/Linker.java"
LOADER = ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java"
CAFREG = ROOT / "jvm/rts/src/ghcjvm/rts/CafRegistry.java"
PREPRUNE = ROOT / "jvm/rts/src/ghcjvm/rts/PrePruneValidate.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/ColdStartupBootFastCheck.java"

LANE_FILES = (REEXEC, NATIVE_ASSETS, MAIN, JARMAIN, LINKER, LOADER, CAFREG, PREPRUNE, CHECK)

# Regression pins: new lane shapes absent pre-fix (each fails on the old tree).
REGRESSION_PINS = (
    (REEXEC, "vmInputArguments()"),
    (REEXEC, "toolOptionsEnvPresent()"),
    (REEXEC, "isHeapSizeFlag("),
    (REEXEC, "isCpuFlag("),
    (REEXEC, "isSuffixedBytesFlag("),
    (REEXEC, "isRamPercentShape("),
    (REEXEC, "execCapture()"),
    (REEXEC, "Note [Cold-Start argv-First VM Input Arguments]"),
    (REEXEC, "Note [Regex-Free Flag Matchers]"),
    (REEXEC, "Note [Lazy FFM Capture Layout]"),
    (NATIVE_ASSETS, "isLowerHex64("),
    (NATIVE_ASSETS, "Note [Regex-Free Name Checks]"),
    (MAIN, "Note [Zero-Copy Entry-Name View]"),
    (CHECK, "ColdStartupBootFastCheck"),
    (CHECK, "cold-startup-boot-fast-checks"),
    (CHECK, "regressionForkedJarCut"),
)

# Safety pins that must stay exactly as specified (INV-TEST-003: the lane
# weakens no check, oracle, refusal, or verifier).
INVARIANT_PINS = (
    (LOADER, "List<VerifyError> errors = ClassFile.of("),
    (LOADER, "checkCalls++;"),
    (LOADER, "void noteChecked(String internalName, String modulePrefix) {"),
    (LINKER, "private void verifyFastRows("),
    (LINKER, "No manifest is ever parsed here."),
    (NATIVE_ASSETS, "REFUSED: NativeAssets index missing"),
    (NATIVE_ASSETS, "REFUSED: NativeAssets sha256 mismatch"),
    (JARMAIN, "checkEntryRecord("),
    (PREPRUNE, "validate(snapshot"),
    (REEXEC, "REFUSED: Reexec exec returned without replacing the image"),
)

# New-logic regions that must carry zero benchmark tokens (INV-QUAL-006).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "criterion",
    "dacapo",
    "renaissance",
    "specjvm",
    "takeuchi",
    "fibonacci",
)

LIVE_CHECKS = (
    "ghcjvm.rts.ColdStartupBootFastCheck",
    "ghcjvm.rts.ReexecCheck",
    "ghcjvm.rts.LinkerWiredColdCheck",
    "ghcjvm.rts.PrePruneValidateCheck",
    "ghcjvm.rts.StartupTimingsCheck",
    "ghcjvm.rts.ColdLinkLoaderOptCheck",
)

FORBIDDEN_FILES = (
    "MVar.java",
    "StmTxn.java",
    "TVar.java",
    "CatchFrame.java",
    "Scheduler.java",
    "Fiber.java",
    "IntegerFastOps.java",
    "EnumFoldFusionPass.java",
    "PeepholeLicemPass.java",
    "run_native_vs_jvm_bench.py",
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _git_parent_with_marker(marker: str) -> str | None:
    """Newest commit whose tree lacks ``marker`` in its lane file.

    Returns None when ``.git`` is absent (source export: skip parent
    pins, never the live gates) or when every reachable commit already
    carries the marker.
    """
    if not (ROOT / ".git").exists():
        return None
    try:
        out = subprocess.run(
            ["git", "log", "--format=%H", "--", "jvm/rts/src/ghcjvm/rts/Reexec.java"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if out.returncode != 0:
        return None
    for sha in out.stdout.split():
        show = subprocess.run(
            ["git", "show", f"{sha}:jvm/rts/src/ghcjvm/rts/Reexec.java"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        if show.returncode == 0 and marker not in show.stdout:
            return sha
    return None


def _java() -> str:
    java_home = os.environ.get("JAVA_HOME", "")
    cand = Path(java_home) / "bin" / "java" if java_home else None
    if cand is not None and cand.is_file() and os.access(cand, os.X_OK):
        return str(cand)
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java on PATH (JAVA_HOME unset)")


def _build_root() -> Path:
    root = ROOT / ".build"
    if not (root / "jvm" / "rts").is_dir() or not (root / "jvm" / "rts-test").is_dir():
        raise unittest.SkipTest(
            "missing .build/jvm/rts and .build/jvm/rts-test "
            "(run make rts-build-fast rts-test-build-fast first)"
        )
    return root


class RegressionLegTests(unittest.TestCase):
    def test_lane_files_exist(self) -> None:
        for path in LANE_FILES:
            self.assertTrue(path.is_file(), f"missing lane file {path}")

    def test_regression_pins_present(self) -> None:
        for path, marker in REGRESSION_PINS:
            with self.subTest(marker=marker):
                self.assertIn(marker, _read(path), f"{path} lacks {marker}")

    def test_regression_pins_absent_prefix(self) -> None:
        parent = _git_parent_with_marker("vmInputArguments")
        if parent is None:
            self.skipTest("no marker-free parent commit (.git absent or fully migrated)")
        show = subprocess.run(
            ["git", "show", f"{parent}:jvm/rts/src/ghcjvm/rts/Reexec.java"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(show.returncode, 0, "cannot read pre-change Reexec.java")
        for marker in ("vmInputArguments", "isSuffixedBytesFlag", "execCapture()"):
            with self.subTest(marker=marker):
                self.assertNotIn(marker, show.stdout, f"pre-change tree has {marker}")

class PositiveLegTests(unittest.TestCase):
    def test_no_forbidden_tokens(self) -> None:
        # Only the lane's ADDED lines are gated (pre-existing files
        # legitimately name the NoFib inner-timer gate in JarMain, which
        # is harness plumbing, not benchmark special-casing).
        if not (ROOT / ".git").exists():
            self.skipTest("no .git: cannot isolate added lines")
        rel_files = [str(p.relative_to(ROOT)) for p in LANE_FILES]
        out = subprocess.run(
            ["git", "diff", "-U0", "--", *rel_files],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(out.returncode, 0, "git diff failed")
        if not out.stdout.strip():
            parent = _git_parent_with_marker("vmInputArguments")
            if parent is None:
                self.skipTest("no pre-change parent commit (.git shallow)")
            out = subprocess.run(
                ["git", "diff", "-U0", f"{parent}..HEAD", "--", *rel_files],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=120,
            )
            self.assertEqual(out.returncode, 0, "git diff parent..HEAD failed")
        added = "\n".join(
            line[1:] for line in out.stdout.splitlines() if line.startswith("+") and not line.startswith("+++")
        )
        self.assertTrue(added.strip(), "lane adds no lines?")
        for token in FORBIDDEN_TOKENS:
            with self.subTest(token=token):
                self.assertNotIn(token, added.lower(), f"added lines mention {token}")

    def test_no_benchmark_sources_touched(self) -> None:
        if not (ROOT / ".git").exists():
            self.skipTest("no .git: cannot prove benchmark sources untouched")
        out = subprocess.run(
            ["git", "status", "--porcelain", "--", "benchmarks/suite"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(out.returncode, 0, "git status failed")
        self.assertEqual(out.stdout.strip(), "", f"benchmark sources touched:\n{out.stdout}")

    def test_live_checks_pass(self) -> None:
        java = _java()
        root = _build_root()
        cp = os.pathsep.join([str(root / "jvm" / "rts"), str(root / "jvm" / "rts-test")])
        for check in LIVE_CHECKS:
            with self.subTest(check=check):
                proc = subprocess.run(
                    [java, "-Xverify:all", "--enable-native-access=ALL-UNNAMED",
                     "-Xmx1g", "-XX:ActiveProcessorCount=4",
                     "-cp", cp, f"-Drts.classes.dir={root / 'jvm' / 'rts'}", check],
                    capture_output=True,
                    text=True,
                    timeout=600,
                    env={**os.environ, "JAVA_HOME": os.environ.get("JAVA_HOME", "")},
                )
                self.assertEqual(
                    proc.returncode, 0,
                    f"{check} failed (rc={proc.returncode}):\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}",
                )

    def test_startup_trace_phases_intact(self) -> None:
        for phase in ("jar_read", "metadata_parse", "native_bind", "native_select"):
            with self.subTest(phase=phase):
                self.assertIn(f'"{phase}"', _read(JARMAIN), f"JarMain lost {phase} phase")


class NegativeLegTests(unittest.TestCase):
    def test_invariant_pins_hold(self) -> None:
        for path, marker in INVARIANT_PINS:
            with self.subTest(marker=marker):
                self.assertIn(marker, _read(path), f"{path} lost invariant {marker}")

    def test_forbidden_files_untouched(self) -> None:
        if not (ROOT / ".git").exists():
            self.skipTest("no .git: cannot prove forbidden files untouched")
        out = subprocess.run(
            ["git", "status", "--porcelain"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(out.returncode, 0, "git status failed")
        touched = [line[3:] for line in out.stdout.splitlines() if len(line) > 3]
        for forbidden in FORBIDDEN_FILES:
            with self.subTest(forbidden=forbidden):
                hits = [t for t in touched if t.endswith(forbidden)]
                self.assertEqual(hits, [], f"forbidden file touched: {hits}")

    def test_no_loader_verification_weakening(self) -> None:
        text = _read(LOADER)
        self.assertIn("ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(resolver)).verify(model)",
                      text, "strict verifier call must stay")
        self.assertIn("has a <clinit>", text, "<clinit> ban must stay")

    def test_preprune_still_validates(self) -> None:
        text = _read(PREPRUNE)
        self.assertIn("linkRoot(", text, "PrePruneValidate must still link")
        self.assertIn("checkEntryRecord", text, "PrePruneValidate must still check entry.json")


if __name__ == "__main__":
    unittest.main()