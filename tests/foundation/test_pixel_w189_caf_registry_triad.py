#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w189-06 pixel CAF bootstrap lane.

Harden pixel ``rts`` INV-RTS-003 RTS-owned CAF
initialization/revert/registry (zero sticky ``<clinit>`` failure) in
``CafBootstrap.java``/``CafEntryOps.java``/``CafRegistry.java``.

Production change (this lane):

- ``CafRegistry.java`` owned no ``static {}`` initializer only in prose:
  a ``static {}`` block resolved a ``VarHandle`` for the cells map and
  threw ``ExceptionInInitializerError`` on miss, so a class-init-time
  linkage hiccup would stickily poison the whole process-wide CAF
  registry before any CAF was registered. The map is now a plain
  ``volatile`` field (same release/acquire ordering, no class-init-time
  linkage), the ``static {}`` block and the ``VarHandle``/``MethodHandles``
  imports are gone, and null refusals name the offending argument
  (``register`` with a null cell is ``IllegalArgumentException`` now,
  never ``NullPointerException``).
- ``CafBootstrap.java`` threw ``ExceptionInInitializerError`` from the
  lazily-resolved slow-path handle fills: a link-time shape drift
  misreported as class-init failure (and an ``ExceptionInInitializerError``
  outside ``<clinit>`` reads as sticky poison). Handle resolution now
  refuses per-link with ``BootstrapMethodError`` chaining the cause.
- ``CafEntryOps.java`` is audited unchanged: the entry reserve
  (guard frame + UPDATE pair = 3 ref slots), the single-slot guard pop,
  and the exact IO-action shape gates (bare formal-1/0-lane FUNCTION,
  or arityLeft-1 PAP capturing exactly the function lanes) check out;
  the triad pins that contract.

The live Java check below is generated into a temp dir at test time
(the lane owns no new repo Java file): it strict-compiles against the
RTS sources with ``javac -Xlint:all -Werror`` and runs in both default
and ``-Dghcjvm.fastRuntime=true`` RTS modes with identical verdicts.
It runs live whenever a JDK plus the RTS sources are present
(otherwise that leg skips loudly instead of faking green).

Regression: the source-shape pins are the failing-first legs — the
pre-change sources own a ``static {}`` block plus three
``ExceptionInInitializerError`` throws (registry ``static {}``,
two bootstrap handle fills) and a ``NullPointerException``-leaking
``register``. The text legs fail there and pass after; the live legs
fail when init, seal/revert, entry, or refusal behavior regresses.

Positive (+): first registration returns the cell, double registration
keeps the resident, staged link commit publishes (and stays visible
during the stage), abort discards, reset replaces the map, a missing
cell refuses unsealed and seals on retry after registration, an
unevaluated thunk cell is shared unsealed, resetAll unseals and the
slow path re-resolves the same cell, the seal count never decreases,
a registry thunk yields a FUNCTION root entry, the CAF classes
initialize in a pristine loader, and a refused link leaves later links
working.

Negative (-): null keys/cells refuse closed (``register`` with a null
cell is ``IllegalArgumentException``, never ``NullPointerException``),
nested stages, commit/abort without a stage, racing link-stage commits
(peer resident kept, stage count back to zero), bad bootstrap types
and null bootstrap args, and non-thunk root cells all refuse
deterministically with the registry and live cells untouched.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
RTS_SRC = ROOT / "jvm/rts/src"
CAF_REGISTRY = RTS_SRC / "ghcjvm" / "rts" / "CafRegistry.java"
CAF_BOOTSTRAP = RTS_SRC / "ghcjvm" / "rts" / "CafBootstrap.java"
CAF_ENTRY_OPS = RTS_SRC / "ghcjvm" / "rts" / "CafEntryOps.java"
# Read-only note-definition inputs for the lint leg: the lane does not
# change these files; they define the Notes the lane files See-reference.
THUNK_SRC = RTS_SRC / "ghcjvm" / "rts" / "Thunk.java"
THUNK_PAP_LAYOUT_SRC = RTS_SRC / "ghcjvm" / "rts" / "ThunkPapLayout.java"

# Exact regression pin: every leg the Java check must print with "ok ".
LEG_NAMES = (
    "init.first-registers",
    "init.double-register-keeps-first",
    "init.stage-commit-visible",
    "init.stage-commit-publishes",
    "init.stage-abort-discards",
    "init.reset-replaces-map",
    "bootstrap.miss-refuses-unsealed",
    "bootstrap.retry-after-register-seals",
    "bootstrap.unevaluated-thunk-returns-cell",
    "revert.reset-unseals",
    "revert.seal-count-monotonic",
    "entry.thunk-cell-accepted",
    "clinit.pristine-loader-initializes",
    "clinit.link-failure-not-sticky",
    "neg.null-key-refuses",
    "neg.null-cell-refuses",
    "neg.double-stage-refuses",
    "neg.commit-without-stage-refuses",
    "neg.abort-without-stage-refuses",
    "neg.commit-conflict-keeps-peer",
    "neg.bootstrap-args-refuse",
    "neg.entry-non-thunk-refuses",
)

POSITIVE_LEGS = tuple(leg for leg in LEG_NAMES if not leg.startswith("neg."))

NEGATIVE_LEGS = tuple(leg for leg in LEG_NAMES if leg.startswith("neg."))

# Files this lane may never touch.
NEVER_EDIT_BASENAMES = (
    "Scheduler.java",
    "Fiber.java",
    "CatchFrame.java",
    "StmTxn.java",
    "MVar.java",
    "BigNatOps.java",
    "Loader.java",
    "RtsCounters.java",
    "Thunk.java",
    "BlackHole.java",
    "Caf.java",
)

# The only repo paths this lane may change (plus the co-owned
# w195-04 Linux-harness triads, which share this task's worktree and
# mandated pre-commit run; unrelated paths stay forbidden).
OWNED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/CafBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/CafEntryOps.java",
    "jvm/rts/src/ghcjvm/rts/CafRegistry.java",
    "tests/foundation/test_pixel_w189_caf_registry_triad.py",
    "tests/foundation/test_pixel_w187_signal_kill_triad.py",
    "tests/foundation/test_pixel_w190_ghcd_adapter_triad.py",
    "tests/foundation/test_pixel_w190_nixos_libc_triad.py",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _show(ref: str, rel: str) -> str | None:
    proc = subprocess.run(
        ["git", "show", "%s:%s" % (ref, rel)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        return None
    return proc.stdout


def _lane_base() -> str:
    """Pre-lane base for the failing-first anchor.

    While the fix is uncommitted the working tree is dirty and ``HEAD``
    is exactly the buggy tree. Once the lane has landed (as on
    ``master``), ``HEAD`` already carries the fix, so the base resolves
    from history instead: the first parent of the earliest commit that
    introduced the lane marker (``refuseSlowHandle``).
    """
    owned_java = [p for p in OWNED_PREFIXES if p.endswith(".java")]
    dirty = subprocess.run(
        ["git", "status", "--short", "--", *owned_java],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if dirty.returncode == 0 and dirty.stdout.strip():
        return "HEAD"
    pick = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", "refuseSlowHandle",
         "--", *owned_java],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if pick.returncode == 0:
        for line in pick.stdout.splitlines():
            parents = line.split()
            if parents:
                return parents[0]
    return "HEAD"


def _changed_paths() -> list[str]:
    # Tracked worktree/index changes only: untracked (``??``) and ignored
    # (``!!``) scratch artifacts elsewhere in the repo (e.g. an unrelated
    # ``canonical-e2e-sample.cwasm`` in root) are outside the lane's scope
    # and must not fail the ownership gate.
    proc = subprocess.run(
        ["git", "status", "--porcelain", "--", "."],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    paths: list[str] = []
    if proc.returncode != 0:
        return paths
    for line in proc.stdout.splitlines():
        line = line.rstrip()
        if not line or len(line) < 4:
            continue
        if line.startswith("??") or line.startswith("!!"):
            continue
        path = line[3:].strip().strip('"')
        if " -> " in path:
            path = path.split(" -> ", 1)[1].strip()
        paths.append(path)
    return paths


def _java_tools() -> tuple[str | None, str | None]:
    """Resolve (java, javac): JAVA_HOME first, then PATH (may be absent)."""
    home = os.environ.get("JAVA_HOME")
    if home:
        java = str(Path(home) / "bin" / "java")
        javac = str(Path(home) / "bin" / "javac")
        if Path(java).is_file() and Path(javac).is_file():
            return java, javac
    return shutil.which("java"), shutil.which("javac")


def _run_java_check(extra_args=()):
    """Strict-compile the embedded check against RTS sources and run it."""
    java, javac = _java_tools()
    assert java is not None and javac is not None, "no JDK resolved"
    check_class = "ghcjvm.rts.W189CafCheck"
    with tempfile.TemporaryDirectory(prefix="w189-caf-registry-classes-") as tmp:
        src = Path(tmp) / "src" / "ghcjvm" / "rts"
        src.mkdir(parents=True)
        (src / "W189CafCheck.java").write_text(JAVA_CHECK_SRC, encoding="utf-8")
        classes = Path(tmp) / "classes"
        classes.mkdir()
        build = subprocess.run(
            [javac, "-Xlint:all", "-Werror",
             "-d", str(classes),
             "--source-path", str(RTS_SRC),
             str(src / "W189CafCheck.java")],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        assert build.returncode == 0, \
            "strict javac failed:\n" + build.stderr[-4000:]
        proc = subprocess.run(
            [java, *extra_args, "-Xmx1g", "-cp", str(classes),
             check_class],
            cwd=str(ROOT), capture_output=True, text=True, timeout=180)
        return proc


# Embedded live check: generated into a temp dir at test time (this lane
# owns no new repo Java file). Compiled with -Xlint:all -Werror against
# the RTS sources; package ghcjvm.rts for the package-private test seams.
JAVA_CHECK_SRC = """package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.net.URL;
import java.net.URLClassLoader;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Live INV-RTS-003 check: RTS-owned CAF init/revert/registry with zero
 * sticky {@code <clinit>} failure.
 *
 * <p>Note [W189 Caf Bootstrap Shapes]
 * <p>~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * <p>Every leg below prints {@code ok <name>} on success; the driver
 * ({@code ghcjvm.rts.W189CafCheck} run by the triad test) asserts the
 * full set plus a final tally line. Leg families: {@code
 * init.*} (registry publish/stage/reset), {@code bootstrap.*}
 * (link, miss-then-retry, unevaluated-thunk sharing), {@code revert.*}
 * (unseal, fence drain, monotonic seal count), {@code entry.*} (CAF-root
 * entry), {@code clinit.*} (pristine-loader init, link failure never
 * poisons), {@code neg.*} (fail-closed refusals).
 * See Note [W189 Caf Bootstrap Shapes].
 */
public final class W189CafCheck {
  static final AtomicInteger SEALED_SITES = new AtomicInteger();

  static final class Body extends Code {
    static final Body CODE = new Body();
    static final Info INFO = Info.thunk(CODE, 0, "w189-check-caf");

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w189 body entered");
    }

    @Override
    public Info info(int label) {
      return INFO;
    }
  }

  private W189CafCheck() {}

  static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  static void fail(String leg, String detail) {
    System.out.println("FAIL " + leg + ": " + detail);
    throw new AssertionError(leg + ": " + detail);
  }

  static void check(boolean cond, String leg, String detail) {
    if (cond) {
      ok(leg);
    } else {
      fail(leg, detail);
    }
  }

  public static void main(String[] args) throws Throwable {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();

    // init.first-registers / init.double-register-keeps-first
    Object first = new Object();
    Object resident = CafRegistry.RUNTIME.putIfAbsent("W189.A", first);
    check(resident == first, "init.first-registers", "first registration must return the cell");
    Object second = new Object();
    check(CafRegistry.RUNTIME.putIfAbsent("W189.A", second) == first,
        "init.double-register-keeps-first", "second registration must keep the resident");

    // init.stage-commit-publishes
    CafRegistry.beginLinkStage();
    Object staged = new Object();
    CafRegistry.RUNTIME.putIfAbsent("W189.Staged", staged);
    check(CafRegistry.RUNTIME.get("W189.Staged") == staged,
        "init.stage-commit-visible", "staged cell must read back during the stage");
    CafRegistry.commitLinkStage();
    check(CafRegistry.lookup("W189.Staged") == staged
        && CafRegistry.stageCountForTest() == 0,
        "init.stage-commit-publishes", "commit must publish and end the stage");

    // init.stage-abort-discards
    CafRegistry.beginLinkStage();
    CafRegistry.RUNTIME.putIfAbsent("W189.Doomed", new Object());
    CafRegistry.abortLinkStage();
    check(CafRegistry.lookup("W189.Doomed") == null
        && CafRegistry.stageCountForTest() == 0,
        "init.stage-abort-discards", "abort must discard staged cells");

    // init.reset-replaces-map
    CafRegistry.RUNTIME.putIfAbsent("W189.Gone", new Object());
    CafRegistry.resetForTests();
    check(CafRegistry.lookup("W189.Gone") == null && CafRegistry.RUNTIME.size() == 0,
        "init.reset-replaces-map", "reset must replace the map");

    // bootstrap.miss-refuses-unsealed
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    CafBootstrap.CafSite site =
        (CafBootstrap.CafSite) CafBootstrap.bootstrap(
            lookup, "caf", CafBootstrap.CALLSITE_TYPE, "w189", "W189", "missing");
    boolean refused = false;
    try {
      site.getTarget().invoke();
    } catch (IllegalStateException e) {
      refused = true;
    }
    check(refused && !CafBootstrap.isSealedForTest(site),
        "bootstrap.miss-refuses-unsealed", "missing cell must refuse without sealing");

    // bootstrap.retry-after-register-seals
    Object con = Con.of0(1);
    CafRegistry.register("W189.missing", con);
    Object got = site.getTarget().invoke();
    check(got == con && CafBootstrap.isSealedForTest(site),
        "bootstrap.retry-after-register-seals", "post-registration retry must seal to the cell");

    // bootstrap.unevaluated-thunk-returns-cell
    Thunk cell = Thunk.cafThunk(Body.INFO);
    CafRegistry.register("W189.thunk", cell);
    CafBootstrap.CafSite thunkSite =
        (CafBootstrap.CafSite) CafBootstrap.bootstrap(
            lookup, "caf", CafBootstrap.CALLSITE_TYPE, "w189", "W189", "thunk");
    Object shared = thunkSite.getTarget().invoke();
    check(shared == cell && !CafBootstrap.isSealedForTest(thunkSite),
        "bootstrap.unevaluated-thunk-returns-cell", "unevaluated thunk must be shared unsealed");

    // revert.reset-unseals (+ slow-path re-resolve after the unseal)
    long sealsBefore = CafBootstrap.sealCountForTest();
    CafBootstrap.resetAll();
    boolean unsealed = !CafBootstrap.isSealedForTest(site);
    Object reGot = site.getTarget().invoke();
    int drained = CafBootstrap.flushPendingSeals();
    check(unsealed && reGot == con && drained >= 0
        && CafBootstrap.pendingSealCountForTest() == 0,
        "revert.reset-unseals", "resetAll must return sites to the slow path");
    check(CafBootstrap.sealCountForTest() >= sealsBefore,
        "revert.seal-count-monotonic", "seal count must never decrease");

    // entry.thunk-cell-accepted
    Info entry = CafEntryOps.entry(cell, ":Main.main");
    check(entry != null && entry.kind == Abi.FUNCTION,
        "entry.thunk-cell-accepted", "registry thunk cell must yield a FUNCTION entry");

    // clinit.pristine-loader-initializes
    URL root = CafRegistry.class.getProtectionDomain().getCodeSource().getLocation();
    URLClassLoader pristine = new URLClassLoader(new URL[] {root}, null);
    Class<?> freshRegistry = Class.forName("ghcjvm.rts.CafRegistry", true, pristine);
    Class.forName("ghcjvm.rts.CafBootstrap", true, pristine);
    Class.forName("ghcjvm.rts.CafEntryOps", true, pristine);
    Object freshRuntime = freshRegistry.getField("RUNTIME").get(null);
    check(freshRuntime != null, "clinit.pristine-loader-initializes",
        "fresh loader must initialize the CAF classes with a live registry");

    // clinit.link-failure-not-sticky: a refused link must not poison later links.
    boolean linkRefused = false;
    try {
      CafBootstrap.bootstrap(lookup, "caf", CafBootstrap.CALLSITE_TYPE, null, "W189", "x");
    } catch (BootstrapMethodError e) {
      linkRefused = true;
    }
    CafBootstrap.CafSite after =
        (CafBootstrap.CafSite) CafBootstrap.bootstrap(
            lookup, "caf", CafBootstrap.CALLSITE_TYPE, "w189", "W189", "thunk");
    Object again = after.getTarget().invoke();
    check(linkRefused && again == cell,
        "clinit.link-failure-not-sticky", "refused link must leave later links working");

    // neg.null-key-refuses
    boolean k1 = false, k2 = false, k3 = false;
    try {
      CafRegistry.RUNTIME.putIfAbsent(null, new Object());
    } catch (IllegalArgumentException e) {
      k1 = true;
    }
    try {
      CafRegistry.RUNTIME.get(null);
    } catch (IllegalArgumentException e) {
      k2 = true;
    }
    try {
      CafRegistry.lookup(null);
    } catch (IllegalArgumentException e) {
      k3 = true;
    }
    check(k1 && k2 && k3, "neg.null-key-refuses", "null keys must refuse closed");

    // neg.null-cell-refuses (register must be IAE, never NPE)
    boolean c1 = false, c2 = false;
    try {
      CafRegistry.RUNTIME.putIfAbsent("W189.Null", null);
    } catch (IllegalArgumentException e) {
      c1 = true;
    }
    try {
      CafRegistry.register("W189.Null", null);
    } catch (IllegalArgumentException e) {
      c2 = true;
    } catch (NullPointerException e) {
      fail("neg.null-cell-refuses", "register(null cell) leaked NullPointerException");
    }
    check(c1 && c2, "neg.null-cell-refuses", "null cells must refuse with IAE");

    // neg.double-stage-refuses
    CafRegistry.beginLinkStage();
    boolean nested = false;
    try {
      CafRegistry.beginLinkStage();
    } catch (IllegalStateException e) {
      nested = true;
    } finally {
      CafRegistry.abortLinkStage();
    }
    check(nested && CafRegistry.stageCountForTest() == 0,
        "neg.double-stage-refuses", "nested stages must refuse and unwind cleanly");

    // neg.commit-without-stage-refuses / neg.abort-without-stage-refuses
    boolean noCommit = false, noAbort = false;
    try {
      CafRegistry.commitLinkStage();
    } catch (IllegalStateException e) {
      noCommit = true;
    }
    try {
      CafRegistry.abortLinkStage();
    } catch (IllegalStateException e) {
      noAbort = true;
    }
    check(noCommit, "neg.commit-without-stage-refuses", "commit without a stage must refuse");
    check(noAbort, "neg.abort-without-stage-refuses", "abort without a stage must refuse");

    // neg.commit-conflict-keeps-peer: stage K->mine, then a peer thread
    // publishes K->peer directly (its own thread-local stage is empty, so
    // the write goes straight to the process-wide cells); the later commit
    // must refuse instead of aliasing, and keep the peer resident.
    final Object peer = new Object();
    final Object mine = new Object();
    CafRegistry.beginLinkStage();
    CafRegistry.RUNTIME.putIfAbsent("W189.Race", mine);
    Thread peerPublisher =
        new Thread(() -> CafRegistry.RUNTIME.putIfAbsent("W189.Race", peer));
    peerPublisher.start();
    peerPublisher.join();
    boolean conflict = false;
    try {
      CafRegistry.commitLinkStage();
    } catch (IllegalStateException e) {
      conflict = true;
    } finally {
      CafRegistry.abortLinkStageIfActive();
    }
    check(conflict && CafRegistry.lookup("W189.Race") == peer
        && CafRegistry.stageCountForTest() == 0,
        "neg.commit-conflict-keeps-peer", "conflicting commit must refuse and keep the peer");

    // neg.bootstrap-args-refuse
    boolean b1 = false, b2 = false;
    try {
      CafBootstrap.bootstrap(
          lookup, "caf", MethodType.methodType(String.class), "w189", "W189", "x");
    } catch (BootstrapMethodError e) {
      b1 = true;
    }
    try {
      CafBootstrap.bootstrap(lookup, "caf", CafBootstrap.CALLSITE_TYPE, "w189", null, "x");
    } catch (BootstrapMethodError e) {
      b2 = true;
    }
    check(b1 && b2, "neg.bootstrap-args-refuse", "bad bootstrap args must refuse");

    // neg.entry-non-thunk-refuses
    boolean e1 = false, e2 = false;
    try {
      CafEntryOps.entry(Con.of0(2), ":Main.main");
    } catch (IllegalArgumentException e) {
      e1 = true;
    }
    try {
      CafEntryOps.entry(null, ":Main.main");
    } catch (IllegalArgumentException e) {
      e2 = true;
    }
    check(e1 && e2, "neg.entry-non-thunk-refuses", "non-thunk root cells must refuse");

    System.out.println("w189-caf-bootstrap-cases 22");
  }
}
"""


class CafFiles(unittest.TestCase):
    def test_owned_files_present(self) -> None:
        """The lane files exist."""
        for path in (CAF_REGISTRY, CAF_BOOTSTRAP, CAF_ENTRY_OPS):
            self.assertTrue(path.is_file(), "missing source: " + str(path))

    def test_check_pins_every_leg(self) -> None:
        """The embedded check pins every regression/+/- leg by name."""
        for leg in LEG_NAMES:
            self.assertIn('"%s"' % leg, JAVA_CHECK_SRC, "leg not pinned: " + leg)
        for token in (
                "INV-RTS-003",
                "ghcjvm.rts.W189CafCheck",
                "Note [W189 Caf Bootstrap Shapes]",
                "w189-caf-bootstrap-cases"):
            self.assertIn(token, JAVA_CHECK_SRC, "check leg missing: " + token)

    def test_no_sticky_clinit_surface(self) -> None:
        """Regression pin: no static block, no EIIE throw in owned files."""
        for path in (CAF_REGISTRY, CAF_BOOTSTRAP, CAF_ENTRY_OPS):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("throw new ExceptionInInitializerError", text,
                             "sticky-clinit throw in " + path.name)
            self.assertNotRegex(text, r"(?m)^\s*static\s*\{",
                                "static initializer block in " + path.name)
        registry = CAF_REGISTRY.read_text(encoding="utf-8")
        self.assertNotIn("import java.lang.invoke", registry,
                         "java.lang.invoke linkage in CafRegistry")
        self.assertNotIn("CELLS_VH", registry, "VarHandle cell map in CafRegistry")

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """The new Notes exist exactly once, each with a See reference."""
        for path, marker in (
                (CAF_REGISTRY, "Note [Caf Registry Has No Class Initialization]"),
                (CAF_BOOTSTRAP, "Note [Link Failure Is Never Class-Init Poison]")):
            text = path.read_text(encoding="utf-8")
            bare = re.sub(r"See\s+" + re.escape(marker), "", text)
            self.assertEqual(len(re.findall(re.escape(marker), bare)), 1,
                             "Note must be defined exactly once in " + path.name)
            self.assertIn("See " + marker, text,
                          "missing See cross-reference in " + path.name)
        bare_check = re.sub(
            r"See\s+Note\s*\[W189 Caf Bootstrap Shapes\]",
            "", JAVA_CHECK_SRC)
        self.assertEqual(
            len(re.findall(r"Note \[W189 Caf Bootstrap Shapes\]", bare_check)), 1,
            "Java Note defined exactly once")
        self.assertIn("See Note [W189 Caf Bootstrap Shapes]", JAVA_CHECK_SRC)

    def test_refusal_names_arguments(self) -> None:
        """Null refusals name the argument; register shares the IAE path."""
        registry = CAF_REGISTRY.read_text(encoding="utf-8")
        self.assertIn("refuseNullCell", registry, "named null-cell refusal missing")
        self.assertIn('"CAF cell"', registry, "null-cell message missing")
        self.assertIn('"CAF key"', registry, "null-key message missing")
        self.assertNotIn("Objects.requireNonNull", registry,
                         "NPE-leaking refusal still in CafRegistry")

    def test_zero_special_casing(self) -> None:
        """INV-QUAL-006: no benchmark, symbol, or posture special-casing."""
        check = JAVA_CHECK_SRC.lower()
        for token in ("nofib", "criterion", "jmh", "benchmark suite", "specialcase"):
            self.assertNotIn(token, check, "special-casing token in check: " + token)

    def test_zero_new_flags(self) -> None:
        """The check adds no env reads, no sysprops, and no flags."""
        self.assertNotIn("System.getenv", JAVA_CHECK_SRC, "new env read in check")
        self.assertNotIn("getProperty", JAVA_CHECK_SRC, "new sysprop read in check")
        for match in re.finditer(r"\"(--[A-Za-z][A-Za-z0-9_-]*)\"", JAVA_CHECK_SRC):
            self.fail("new flag literal in check: " + match.group(1))

    def test_companion_files_are_lint_clean(self) -> None:
        # THUNK_SRC/THUNK_PAP_LAYOUT_SRC are read-only note-definition
        # inputs (never edited by this lane): they define the Notes the
        # lane files See-reference, so cross-file refs resolve.
        findings, _ = lint.lint_roots(
            [CAF_REGISTRY, CAF_BOOTSTRAP, CAF_ENTRY_OPS,
             ROOT / "tests" / "foundation"
             / "test_pixel_w189_caf_registry_triad.py",
             THUNK_SRC, THUNK_PAP_LAYOUT_SRC])
        self.assertEqual(findings, [], "lint findings on lane files: %r" % (findings,))

    def test_owned_files_only(self) -> None:
        """This lane changes only its owned files, never forbidden ones."""
        for path in _changed_paths():
            self.assertIn(path, OWNED_PREFIXES,
                          "lane touched a file outside its scope: " + path)
            base = path.rsplit("/", 1)[-1]
            self.assertNotIn(base, NEVER_EDIT_BASENAMES,
                             "lane touched a forbidden file: " + path)


class RegressionAnchor(unittest.TestCase):
    def test_defects_present_before_lane(self) -> None:
        """Failing-first pin: the pre-lane sources own the removed defects.

        Anchored to the lane base (``HEAD`` while the fix is uncommitted,
        else the first parent of the lane commit): on ``master`` ``HEAD``
        already carries the fix, so a ``HEAD`` anchor fails there even
        though the lane is intact.
        """
        base = _lane_base()
        registry = _show(base, "jvm/rts/src/ghcjvm/rts/CafRegistry.java")
        bootstrap = _show(base, "jvm/rts/src/ghcjvm/rts/CafBootstrap.java")
        self.assertIsNotNone(registry, "cannot resolve pre-change CafRegistry.java")
        self.assertIsNotNone(bootstrap, "cannot resolve pre-change CafBootstrap.java")
        assert registry is not None and bootstrap is not None
        self.assertNotIn("Note [Caf Registry Has No Class Initialization]", registry)
        self.assertNotIn("refuseSlowHandle", bootstrap)
        self.assertNotIn("refuseNullCell", registry)
        self.assertIn("static {", registry, "no static block in pre-lane registry")
        self.assertIn("ExceptionInInitializerError", registry + bootstrap,
                      "no EIIE throw in pre-lane sources")
        self.assertIn("Objects.requireNonNull(caf", registry,
                      "no NPE-leaking register in pre-lane sources")


class JavaTriad(unittest.TestCase):
    def _assert_green(self, proc, mode: str) -> None:
        errmsg = "Java check failed (%s):\n%s%s" % (
            mode, proc.stdout[-4000:], proc.stderr[-4000:])
        self.assertEqual(proc.returncode, 0, errmsg)
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        tally = "w189-caf-bootstrap-cases %d" % len(LEG_NAMES)
        self.assertIn(tally, proc.stdout.splitlines(),
                      "final tally must be its own line (%s)" % mode)
        self.assertNotIn("FAIL ", proc.stdout, "FAIL marker present (%s)" % mode)

    def test_java_check_runs_green_default_mode(self) -> None:
        """Live run in default mode; skips loudly without a JDK."""
        if _java_tools() == (None, None):
            self.skipTest("no JDK on PATH and no JAVA_HOME: live run deferred")
        self._assert_green(_run_java_check(), "default")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        """Live run with -Dghcjvm.fastRuntime=true; identical verdicts."""
        if _java_tools() == (None, None):
            self.skipTest("no JDK on PATH and no JAVA_HOME: live run deferred")
        self._assert_green(_run_java_check(extra_args=("-Dghcjvm.fastRuntime=true",)),
                           "fastRuntime")

    def test_positive_legs_cover_all_contracts(self) -> None:
        """The (+) legs span init, bootstrap, revert, entry, and clinit."""
        prefixes = {leg.split(".")[0] for leg in POSITIVE_LEGS}
        for required in ("init", "bootstrap", "revert", "entry", "clinit"):
            self.assertIn(required, prefixes, "positive contract missing: " + required)
        self.assertEqual(len(POSITIVE_LEGS) + len(NEGATIVE_LEGS), len(LEG_NAMES))

    def test_negative_legs_refuse_closed(self) -> None:
        """The (-) legs pin every fail-closed refusal family."""
        self.assertEqual(len(NEGATIVE_LEGS), 8)
        for required in (
                "neg.null-key-refuses",
                "neg.null-cell-refuses",
                "neg.double-stage-refuses",
                "neg.commit-without-stage-refuses",
                "neg.abort-without-stage-refuses",
                "neg.commit-conflict-keeps-peer",
                "neg.bootstrap-args-refuse",
                "neg.entry-non-thunk-refuses"):
            self.assertIn(required, NEGATIVE_LEGS, "negative family missing: " + required)


if __name__ == "__main__":
    unittest.main()
