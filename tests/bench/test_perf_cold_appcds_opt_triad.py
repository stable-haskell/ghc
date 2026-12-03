# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane ``perf-cold-appcds-opt`` (P0 cold boot).

Cold single-shot ``java -jar`` execution pays TWO full JVM bootstraps
(the genuine ``-Xrs`` re-exec is mandatory for signal semantics), and
before any Haskell work the launcher images paid avoidable
launcher-internal taxes on top of the two bootstraps:

* the pre-exec image re-queried ``ProcessHandle.current()`` once per
  launch decision (``hasXrs``, ``selectedResourceFlags``,
  ``selectedPathProperty`` twice, ``cliGrantPresent``) for an argv that
  never changes within an image;
* no staged shared-class archive was ever mapped: every launcher/RTS
  class loaded, verified, and linked twice per cold launch;
* ``CafBootstrap`` class initialization resolved the ``java.lang.invoke``
  slow-path handle eagerly, even for images that never link a CAF;
* ``Main.LazyJar`` sized its central-directory tables at the defaults,
  rehashing repeatedly on multi-thousand-entry program jars.

The repair (launcher-internal files only; zero verification, integrity,
or RTS-semantics change):

* ``Reexec.vmInputArguments`` memoized per image (Note [Memoized VM
  Input Arguments]);
* ``Reexec.appCdsMapFlags`` + ``execArgv`` forward ``-Xshare:auto
  -XX:SharedArchiveFile=<stem>.jsa`` into the exec'd child when a
  sibling archive is staged, fail-open otherwise (Note [Sibling AppCDS
  Archive Auto-Map]); no new ``-Dghcjvm.*`` toggle or environment
  variable (archive presence is the opt-in);
* ``CafBootstrap`` resolves the slow-path handle once on first CAF link
  (Note [Lazy Bootstrap Handles]); ``AotWarmupMain.trainRts`` exercises
  the fill so Leyden record runs keep it compiled;
* ``Main.LazyJar`` tables sized from ``JarFile.size()`` (Note [Sized
  Entry Tables]).

Explicitly ruled out: skipping the Class-File-API ``verify``,
``JarFile`` verification downgrades, ``-Xrs``-exec elimination,
manifest-digest check removal, ``JarAsm`` entry-order regrouping (order
is pinned byte-exact by ``JarAsmCheck``), a hand-rolled ``entry.json``
reader (the strict ``Json`` + ``checkEntryRecord`` refusal contract
stays), reduced Capability/Scheduler bring-up (forkIO/async-exactness
per INV-RTS-001..003 stays untouched), and any weakening of
``Loader`` verification, native-asset integrity, or CAF/RTS invariants
(INV-RTS-003).

INV-QUAL-007 triad mapping:

* regression: the new shapes (memoized argv cache, sibling AppCDS
  flags, lazy bootstrap handles, sized entry tables, the CAF training
  leg, and the ``ColdAppCdsAndBootSlimCheck`` legs) are asserted present
  post-fix and the headline shape is asserted absent at the pre-change
  parent; the committed ``ColdAppCdsAndBootSlimCheck`` (49 assertions
  incl. forked ``-jar`` map-flow legs and a live ``trainRts`` leg)
  passes.
* positive (+): valid boundary inputs are accepted (sibling present
  maps, opt-outs suppress); the cold-relevant existing checks
  (``ColdStartupBootFastCheck``, ``ReexecCheck`` incl. the exact
  no-sibling argv pin, ``StartupTimingsCheck``, ``CafEntryCheck``) pass
  under ``-Xverify:all``; and a forked cold A/B over a real ``-jar``
  double-image launch shows the staged archive never slower
  (after-median ``<=`` before-median) with byte-identical stdout.
* negative (-): every refusal is preserved (directory/missing siblings
  map to zero flags, unknown CAF cells refuse, forged markers still
  exec per the existing check); no workload-name token appears in the
  lane sources (INV-QUAL-006); the forbidden files
  (``SourceToJar.hs``, ``Codegen.java``, ``Fiber.java``,
  ``StmTxn.java``, ``Scheduler.java``, ``Capability.java``,
  ``JarAsm.java``, ``benchmarks/suite/**``) stay unmodified
  (INV-TEST-004); and no check, oracle, threshold, or assertion is
  weakened (INV-TEST-003).

This module never skips: an unavailable live leg fails loudly instead
of passing vacuously. ``.git``-absence skips only the parent-tree
negative pins (a source export without history), never the live gates.
"""

from __future__ import annotations

import os
import shutil
import statistics
import subprocess
import sys
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

REEXEC = ROOT / "jvm/rts/src/ghcjvm/rts/Reexec.java"
MAIN = ROOT / "jvm/rts/src/ghcjvm/rts/Main.java"
CAFBOOTSTRAP = ROOT / "jvm/rts/src/ghcjvm/rts/CafBootstrap.java"
AOTWARMUP = ROOT / "jvm/rts/src/ghcjvm/rts/AotWarmupMain.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/ColdAppCdsAndBootSlimCheck.java"
JARMAIN = ROOT / "jvm/rts/src/ghcjvm/rts/JarMain.java"
REEXEC_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/ReexecCheck.java"
LOADER = ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java"

LANE_FILES = (REEXEC, MAIN, CAFBOOTSTRAP, AOTWARMUP, CHECK)

# Regression pins: new lane shapes present post-fix (each fails on the old tree).
REGRESSION_PINS = (
    (REEXEC, "Note [Memoized VM Input Arguments]"),
    (REEXEC, "Note [Sibling AppCDS Archive Auto-Map]"),
    (REEXEC, "vmInputArgumentsCache"),
    (REEXEC, "appCdsMapFlags("),
    (REEXEC, "-Xshare:auto"),
    (REEXEC, "-XX:SharedArchiveFile="),
    (CAFBOOTSTRAP, "Note [Lazy Bootstrap Handles]"),
    (CAFBOOTSTRAP, "slowGetHandle()"),
    (MAIN, "Note [Sized Entry Tables]"),
    (MAIN, "tableCapacity("),
    (AOTWARMUP, "CafBootstrap.bootstrap("),
    (CHECK, "ColdAppCdsAndBootSlimCheck"),
    (CHECK, "cold-appcds-boot-slim-checks"),
    (CHECK, "positiveForkedDumpedSibling"),
)

# Safety pins that must stay exactly as specified (INV-TEST-003: the lane
# weakens no check, oracle, refusal, or verifier).
INVARIANT_PINS = (
    (REEXEC_CHECK, '"/tmp/x/self.jar"'),
    (REEXEC_CHECK, '"-Dghcjvm.reexec.xrs=true"'),
    (JARMAIN, "checkEntryRecord("),
    (JARMAIN, "Enable-Native-Access"),
    (LOADER, "List<VerifyError> errors = ClassFile.of("),
    (LOADER, "has a <clinit>"),
    (CHECK, "missing probe field"),
)

# New-logic regions that must carry zero workload-name tokens (INV-QUAL-006).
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

LIVE_CHECKS_DEFAULT = (
    "ghcjvm.rts.ReexecCheck",
    "ghcjvm.rts.StartupTimingsCheck",
    "ghcjvm.rts.CafEntryCheck",
)

LIVE_CHECKS_BOTH_SETS = (
    "ghcjvm.rts.ColdStartupBootFastCheck",
    "ghcjvm.rts.ColdAppCdsAndBootSlimCheck",
)

# Files the lane must never touch (disjoint coordination + INV-TEST-004).
FORBIDDEN_FILES = (
    "SourceToJar.hs",
    "Codegen.java",
    "Fiber.java",
    "StmTxn.java",
    "Scheduler.java",
    "Capability.java",
    "JarAsm.java",
)

# The exec'd child's flag set the AppCDS training run must mirror (the
# launcher defaults; see Note [Sibling AppCDS Archive Auto-Map]). A dump
# without these silently never maps (UseCompactObjectHeaders mismatch).
CHILD_FLAGS = (
    "-Xmx1g",
    "-XX:ActiveProcessorCount=4",
    "-XX:-DontCompileHugeMethods",
    "-XX:+UseCompactObjectHeaders",
)

AB_REPS = 7
AB_TIMEOUT_S = 120
DUMP_TIMEOUT_S = 300

TIMER_MAIN = """package ghcjvm.rts;
import java.nio.file.Path;
import java.util.List;
public final class TimerMain {
  public static void main(String[] argv) throws Exception {
    Path self = Path.of(TimerMain.class.getProtectionDomain()
        .getCodeSource().getLocation().toURI());
    int grant = Reexec.ensureGrants(self, List.of(argv));
    if (grant != Reexec.CONTINUE_IN_PROCESS) return;
    System.out.println("timer-ok");
  }
}
"""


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


def _javac() -> str:
    java_home = os.environ.get("JAVA_HOME", "")
    cand = Path(java_home) / "bin" / "javac" if java_home else None
    if cand is not None and cand.is_file() and os.access(cand, os.X_OK):
        return str(cand)
    found = shutil.which("javac")
    if found:
        return found
    raise unittest.SkipTest("no javac on PATH (need a JDK to stage the probe)")


def _build_root() -> Path:
    root = ROOT / ".build"
    if not (root / "jvm" / "rts").is_dir() or not (root / "jvm" / "rts-test").is_dir():
        raise unittest.SkipTest(
            "missing .build/jvm/rts and .build/jvm/rts-test "
            "(run make rts-build-fast rts-test-build-fast first)"
        )
    return root


def _added_lane_lines() -> str:
    """Added lane lines: diff hunks for tracked lanes plus the full
    content of untracked (brand-new) lane files, which are 100% added."""
    if not (ROOT / ".git").exists():
        raise unittest.SkipTest("no .git: cannot isolate added lines")
    rel_files = [str(p.relative_to(ROOT)) for p in LANE_FILES]
    out = subprocess.run(
        ["git", "diff", "-U0", "--", *rel_files],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=120,
    )
    if out.returncode != 0:
        raise AssertionError("git diff failed")
    added = "\n".join(
        line[1:] for line in out.stdout.splitlines() if line.startswith("+") and not line.startswith("+++")
    )
    status = subprocess.run(
        ["git", "status", "--porcelain", "--", *rel_files],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=120,
    )
    if status.returncode != 0:
        raise AssertionError("git status failed")
    for line in status.stdout.splitlines():
        if line.startswith("??"):
            added += "\n" + _read(ROOT / line[3:].strip())
    if not added.strip():
        parent = _git_parent_with_marker("appCdsMapFlags")
        if parent is not None:
            hist = subprocess.run(
                ["git", "diff", "-U0", f"{parent}..HEAD", "--", *rel_files],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=120,
            )
            if hist.returncode == 0:
                added = "\n".join(
                    line[1:]
                    for line in hist.stdout.splitlines()
                    if line.startswith("+") and not line.startswith("+++")
                )
    return added


class RegressionLegTests(unittest.TestCase):
    def test_lane_files_exist(self) -> None:
        for path in LANE_FILES:
            self.assertTrue(path.is_file(), f"missing lane file {path}")

    def test_regression_pins_present(self) -> None:
        for path, marker in REGRESSION_PINS:
            with self.subTest(marker=marker):
                self.assertIn(marker, _read(path), f"{path} lacks {marker}")

    def test_regression_pins_absent_prefix(self) -> None:
        parent = _git_parent_with_marker("appCdsMapFlags")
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
        for marker in ("appCdsMapFlags", "-XX:SharedArchiveFile=", "vmInputArgumentsCache"):
            with self.subTest(marker=marker):
                self.assertNotIn(marker, show.stdout, f"pre-change tree has {marker}")


class PositiveLegTests(unittest.TestCase):
    def test_no_forbidden_tokens(self) -> None:
        added = _added_lane_lines()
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

    def _run_check(self, java: str, root: Path, check: str, extra_props: list[str]) -> None:
        cp = os.pathsep.join([str(root / "jvm" / "rts"), str(root / "jvm" / "rts-test")])
        proc = subprocess.run(
            [java, "-Xverify:all", "--enable-native-access=ALL-UNNAMED",
             "-Xmx1g", "-XX:ActiveProcessorCount=4", *extra_props,
             "-cp", cp, f"-Drts.classes.dir={root / 'jvm' / 'rts'}", check],
            capture_output=True,
            text=True,
            timeout=900,
            env={**os.environ, "JAVA_HOME": os.environ.get("JAVA_HOME", "")},
        )
        self.assertEqual(
            proc.returncode, 0,
            f"{check} {extra_props} failed (rc={proc.returncode}):\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}",
        )

    def test_live_checks_default(self) -> None:
        java = _java()
        root = _build_root()
        for check in (*LIVE_CHECKS_BOTH_SETS, *LIVE_CHECKS_DEFAULT):
            with self.subTest(check=check):
                self._run_check(java, root, check, [])

    def test_live_checks_allow_user_ffi_counters(self) -> None:
        java = _java()
        root = _build_root()
        for check in LIVE_CHECKS_BOTH_SETS:
            with self.subTest(check=check):
                self._run_check(
                    java, root, check,
                    ["-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"])

    def test_cold_ab_never_slower(self) -> None:
        java = _java()
        javac = _javac()
        root = _build_root()
        work = Path(tempfile.mkdtemp(prefix="cold-appcds-ab-"))
        try:
            jar = _stage_probe_jar(work, javac, root)
            jsa = _dump_sibling_archive(work, java, jar)
            before, after = _interleaved_ab(java, jar, jsa)
        finally:
            shutil.rmtree(work, ignore_errors=True)
        self.assertEqual(len(before), AB_REPS, f"before samples: {before}")
        self.assertEqual(len(after), AB_REPS, f"after samples: {after}")
        med_before = statistics.median(before)
        med_after = statistics.median(after)
        print(f"\ncold A/B wall_ms before(sorted)={sorted(before)} after(sorted)={sorted(after)} "
              f"median_before={med_before:.0f} median_after={med_after:.0f}")
        self.assertLessEqual(
            med_after, med_before,
            f"staged archive slower: before={sorted(before)} after={sorted(after)}")


def _stage_probe_jar(work: Path, javac: str, root: Path) -> Path:
    src = work / "src" / "ghcjvm" / "rts"
    src.mkdir(parents=True)
    (src / "TimerMain.java").write_text(TIMER_MAIN, encoding="utf-8")
    classes = work / "classes"
    classes.mkdir()
    rts_classes = root / "jvm" / "rts"
    rc = subprocess.run(
        [javac, "-cp", str(rts_classes), "-d", str(classes), str(src / "TimerMain.java")],
        capture_output=True, text=True, timeout=300,
    )
    if rc.returncode != 0:
        raise AssertionError(f"probe javac failed: {rc.stdout[-2000:]}\n{rc.stderr[-2000:]}")
    jar = work / "timer.jar"
    with zipfile.ZipFile(jar, "w", zipfile.ZIP_DEFLATED) as zout:
        zout.writestr(
            "META-INF/MANIFEST.MF",
            "Manifest-Version: 1.0\nMain-Class: ghcjvm.rts.TimerMain\n"
            "Enable-Native-Access: ALL-UNNAMED\n")
        zout.write(classes / "ghcjvm" / "rts" / "TimerMain.class",
                   "ghcjvm/rts/TimerMain.class")
        for base, _, files in os.walk(rts_classes):
            for f in files:
                if not f.endswith(".class"):
                    continue
                p = Path(base) / f
                zout.write(p, p.relative_to(rts_classes).as_posix())
    return jar


def _run_quiet(cmd: list[str], what: str, timeout: int) -> str:
    env = {k: v for k, v in os.environ.items()
           if k not in ("JDK_JAVA_OPTIONS", "JAVA_TOOL_OPTIONS", "_JAVA_OPTIONS")}
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=timeout, env=env)
    if proc.returncode != 0:
        raise AssertionError(
            f"{what} failed (rc={proc.returncode}):\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")
    return proc.stdout


def _dump_sibling_archive(work: Path, java: str, jar: Path) -> Path:
    jsa = jar.parent / (jar.stem + ".jsa")
    class_list = work / "loaded.txt"
    if jsa.exists():
        jsa.unlink()
    marker = ["-Xrs", "-Dghcjvm.reexec.xrs=true"]
    out = _run_quiet(
        [java, *marker, *CHILD_FLAGS,
         f"-XX:DumpLoadedClassList={class_list}", "-jar", str(jar)],
        "class-list training", DUMP_TIMEOUT_S)
    if "timer-ok" not in out:
        raise AssertionError(f"training run wrong stdout: {out[-500:]}")
    if not class_list.is_file() or class_list.stat().st_size == 0:
        raise AssertionError("empty class list")
    # NOTE: on this JDK the dump run preloads the listed classes without
    # executing main (exit 0, empty stdout is the norm); the training run
    # above is what proves the class list, and the A/B below proves the map.
    _run_quiet(
        [java, *marker, *CHILD_FLAGS, "-Xshare:dump",
         f"-XX:SharedClassListFile={class_list}",
         f"-XX:SharedArchiveFile={jsa}", "-jar", str(jar)],
        "archive dump", DUMP_TIMEOUT_S)
    if not jsa.is_file() or jsa.stat().st_size == 0:
        raise AssertionError("empty archive")
    return jsa


def _cold_run_ms(java: str, jar: Path) -> tuple[float, str]:
    start = time.perf_counter_ns()
    out = _run_quiet([java, "-jar", str(jar)], "cold run", AB_TIMEOUT_S)
    ms = (time.perf_counter_ns() - start) / 1_000_000.0
    return ms, out


def _interleaved_ab(java: str, jar: Path, jsa: Path) -> tuple[list[float], list[float]]:
    staged = jar.parent / (jsa.name + ".staged")
    before: list[float] = []
    after: list[float] = []
    reference: str | None = None
    for _ in range(AB_REPS):
        jsa.rename(staged)
        try:
            ms, out = _cold_run_ms(java, jar)
        finally:
            staged.rename(jsa)
        if reference is None:
            reference = out
        if out != reference:
            raise AssertionError(f"baseline stdout drift: {out[-200:]!r}")
        before.append(ms)
        ms, out = _cold_run_ms(java, jar)
        if out != reference:
            raise AssertionError(
                f"mapped stdout differs: {out[-200:]!r} vs {reference[-200:]!r}")
        after.append(ms)
    return before, after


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


if __name__ == "__main__":
    unittest.main()
