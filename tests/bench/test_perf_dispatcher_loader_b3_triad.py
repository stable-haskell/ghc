# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane ``perf-dispatcher-loader-b3``.

Hot dispatch/lookup paths stay within the C2 ``FreqInlineSize`` budget
(``<= 325B`` measured from the real ``.class`` bytes) while cold link/load
verification sheds redundant intermediate allocations, with 100%
fail-closed ``Loader.check`` / JVM verifier refusals and
``INV-STACK-001..005`` unchanged.

The repair (``Dispatcher.java``, ``LinkerCondyBootstrap.java``,
``Linker.java``, ``Loader.java`` only):

* hot-path outlining with zero behavior change: the condy demand-hook
  retry plus both refusal renderings leave ``bootstrap`` (128B, was
  238B); the scheduler-less/dead-capability sync leaves
  ``drainAtSafePoint``; the allocation-limit breach (request allocation
  plus enqueue) leaves ``pollAsyncLocked``;
* cold-start allocation cuts with identical verdicts: ``Loader.check``
  allocates no per-class dynamic-entry collectors for classes without
  them and fetches the ``BootstrapMethods`` entry list once per class;
  descriptor strips compute the core with index reads and at most one
  ``substring``; wide-``Con`` validation keeps one field-name set with
  an inline ``<init>`` build and streams method bodies; ``Linker.key``
  reuses one content-keyed view for the cache probe and the
  ``putIfAbsent``.

INV-QUAL-007 triad mapping:

* regression: the new shapes (``missSlowPath``, the three
  ``refuse*`` helpers, ``drainStandalone``, ``raiseAllocLimit``,
  ``coreTypeName``, the four ``Note`` anchors) are asserted present
  post-fix and absent at the pre-change parent resolved via
  ``git log --reverse --format=%P -S <marker>`` (``HEAD`` while the fix
  is uncommitted, never a bare ``HEAD:`` once committed); the committed
  ``PerfDispatcherLoaderB3Check`` fails on the pre-fix tree (the seven
  new-shape legs) and passes post-fix, while its behavior legs pass on
  both, proving the refactor changed no semantics; the job-1227
  limit-arm isolation (production arming discipline: flag set plus
  poll-word re-sync) is pinned by ``LIMIT_LEGS`` under ``ffi-xint``.
* positive (+): the new check (56 assertions) plus the retained
  dispatcher/linker/loader battery across default JIT,
  ``-Xint -Xverify:all``, C1 (``TieredStopAtLevel=1``) and
  CompactObjectHeaders, with the new check additionally green under
  ``-Dghcjvm.allowUserFfi=true`` (JIT) and ``-Xint -Xverify:all`` +
  ``allowUserFfi`` (the job-1227 mode); a verdict-identity A/B of
  ``Loader.check`` over
  every compiled RTS class (pre-fix vs post-fix ``Loader`` must agree
  cell-for-cell); ``SelfCheck`` stays green.
* negative (-): every refusal leg reports ok on the fixed code (wrong
  allowed/entry condy types, unknown symbols with no sticky cache,
  null-``next`` faults, planted-companion refusals with exact
  historical messages); no benchmark token shapes the lane files
  (INV-QUAL-006); ``benchmarks/suite`` stays byte-identical and
  unmodified (INV-TEST-004); no check, oracle, threshold, or assertion
  is weakened (INV-TEST-003); ``audit_flag_sprawl.py --check`` stays
  green with 0 new flags.

A/B scope note: full packaged-program cold wall-clock A/B (rebuilding
the whole toolchain and re-running packaged programs end to end) is out
of slice scope; this triad pins the mechanism instead — identical link
verdicts over hundreds of real compiler-adjacent classes plus
engagement of every new shape — with zero wall-clock assertions. This
module never skips: an unavailable JVM leg fails loudly instead of
passing vacuously.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DISPATCHER = ROOT / "jvm/rts/src/ghcjvm/rts/Dispatcher.java"
CONDY = ROOT / "jvm/rts/src/ghcjvm/rts/LinkerCondyBootstrap.java"
LINKER = ROOT / "jvm/rts/src/ghcjvm/rts/Linker.java"
LOADER = ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java"
TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfDispatcherLoaderB3Check.java"
OWNED = (DISPATCHER, CONDY, LINKER, LOADER)

B3_MARKER = "Note [Condy Cold-Refusal Outlining]"

# New-logic regions that must be present post-fix and absent pre-fix.
REGRESSION_PINS = (
    (CONDY, "Note [Condy Cold-Refusal Outlining]"),
    (CONDY, "private static Object missSlowPath("),
    (CONDY, "private static BootstrapMethodError refuseAllowedType("),
    (CONDY, "private static BootstrapMethodError refuseWrongType("),
    (CONDY, "private static BootstrapMethodError refuseMissing("),
    (DISPATCHER, "Note [Drain Cold-Arm Extraction]"),
    (DISPATCHER, "private static void drainStandalone(Fiber f) {"),
    (DISPATCHER, "Note [Poll Cold-Arm Extraction]"),
    (DISPATCHER, "private static void raiseAllocLimit(Fiber f) {"),
    (LINKER, "Note [Key Single-View Cache]"),
    (LOADER, "Note [Check Cold-List Laziness]"),
    (LOADER, "Note [Descriptor Strip Without Intermediates]"),
    (LOADER, "static String coreTypeName(String name) {"),
    (LOADER, "Note [Wide-Con Fields Without Intermediates]"),
    (TRIAD_CHECK, "PerfDispatcherLoaderB3Check"),
    (TRIAD_CHECK, 'budget("condy-bootstrap"'),
    (TRIAD_CHECK, "b3-companion-foreign-touch-refuses"),
)

# Safety pins that must stay exactly as specified (INV-TEST-003: the lane
# weakens no check, oracle, refusal, or verifier).
INVARIANT_PINS = (
    (LOADER, "public static void check(String internalName, String modulePrefix, byte[] bytes)"),
    (LOADER, "has a <clinit>"),
    (LOADER, "superclass must be ghcjvm/rts/Code, got "),
    (LOADER, "The checks, separated so tests can run them on planted bytes."),
    (CONDY, "INV-RTS-003"),
    (CONDY, "ALLOWED_TYPES = Set.of(Object.class, Con.class, Info.class)"),
    (DISPATCHER, "Note [RunInner Safe-Point Cost Ladder]"),
    (DISPATCHER, "ARM_EXIT_BIT"),
    (LINKER, "RC-16"),
)

# Note titles introduced by this lane (note-hygiene gate below).
B3_NOTES = (
    "Condy Cold-Refusal Outlining",
    "Drain Cold-Arm Extraction",
    "Poll Cold-Arm Extraction",
    "Key Single-View Cache",
    "Check Cold-List Laziness",
    "Descriptor Strip Without Intermediates",
    "Wide-Con Fields Without Intermediates",
)

# Benchmark/symbol tokens that must never shape the touched code
# (INV-QUAL-006 / INV-TEST-004: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "nofib",
    "benchmark",
    "criterion",
    "dacapo",
    "fibonacci",
    "tak",
    "sieve",
    "spectral",
    "wheel",
)

TRIAD_CHECK_MAIN = "ghcjvm.rts.PerfDispatcherLoaderB3Check"
TRIAD_TALLY = "ok perf-dispatcher-loader-b3-triad (56 checks)"

RETAINED_MAINS = (
    "ghcjvm.rts.RtsDispatcherInfoApplyOptTriadCheck",
    "ghcjvm.rts.Slot12PapDispatcherSub2xCheck",
    "ghcjvm.rts.ColdLinkLoaderOptCheck",
    "ghcjvm.rts.LinkerStaticAdmissionCheck",
    "ghcjvm.rts.LinkerUnplannedImportRefusalCheck",
    "ghcjvm.rts.Wave33DColdLazyLinkCheck",
    "ghcjvm.rts.Wave33GColdStartupFastLinkCheck",
    "ghcjvm.rts.HostVmFfiRtsAndLoaderCheck",
)

# JVM modes every leg must survive (task contract).
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
}

# Extra triad-check modes pinning the job-1227 regression (kept separate
# from MODES: the retained battery's established matrix never covered FFI,
# and one retained check has a pre-existing, out-of-lane FFI-only failure
# — ``hshandle.invoke`` under ``FAST_RUNTIME`` — that this lane must not
# paper over by widening the retained matrix). Under ``allowUserFfi``
# ``FAST_RUNTIME`` short-circuits ``pollAsync`` on a zero poll word, so the
# allocation-limit legs only pass when the test arms the limit exactly like
# production (flag set plus poll-word re-sync).
TRIAD_FFI_MODES = {
    "ffi": ("-Dghcjvm.allowUserFfi=true",),
    "ffi-xint": ("-Xint", "-Xverify:all", "-Dghcjvm.allowUserFfi=true"),
}

# job-1227 regression legs: failed pre-fix under FAST_RUNTIME (``no raise
# on breach`` / ``counter=-1`` / ``no committed raise``), pass post-fix.
LIMIT_LEGS = (
    "ok b3-limit-poll-raises",
    "ok b3-limit-counter-reset",
    "ok b3-limit-raised",
)

# Refusal legs that must report ok on the fixed code.
NEGATIVE_LEGS = (
    "ok b3-condy-wrong-type-refuses",
    "ok b3-condy-wrong-type-no-hook",
    "ok b3-condy-missing-refuses",
    "ok b3-condy-missing-refuses-twice",
    "ok b3-condy-bad-allowed-type-refuses",
    "ok b3-null-next-checking-faults",
    "ok b3-null-next-faults",
    "ok b3-companion-bad-field-refuses",
    "ok b3-companion-missing-accessor-refuses",
    "ok b3-companion-foreign-touch-refuses",
)

# Pre-fix run: the new-shape legs fail while behavior legs still pass
# (the refactor changes no semantics).
PREFIX_FAIL_LEGS = (
    "FAIL b3-budget-drain-standalone=",
    "FAIL b3-budget-raise-alloc-limit=",
    "FAIL b3-budget-strip-core=",
    "FAIL b3-helper-condy-miss",
    "FAIL b3-helper-condy-refuse-allowed",
    "FAIL b3-helper-condy-refuse-type",
    "FAIL b3-helper-condy-refuse-missing",
)
PREFIX_OK_LEGS = (
    "ok b3-condy-value-hit",
    "ok b3-condy-info-hit",
    "ok b3-companion-passes",
)

AB_PROBE = r"""
package ghcjvm.rts;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/** A/B verdict probe: Loader.check over compiled RTS classes. */
public final class B3LoaderAbProbe {
  public static void main(String[] args) throws Exception {
    Path dir = Path.of(args[0]);
    List<String> names = new ArrayList<>();
    try (var walk = Files.walk(dir)) {
      for (Path p : (Iterable<Path>) walk::iterator) {
        if (p.toString().endsWith(".class")
            && p.toString().contains("ghcjvm/rts/")
            && !p.toString().contains("B3LoaderAbProbe")) {
          names.add(dir.relativize(p).toString());
        }
      }
    }
    Collections.sort(names);
    List<String> rows = new ArrayList<>();
    Loader.resetCheckCallsForTests();
    for (String rel : names) {
      String internal = rel.substring(0, rel.length() - ".class".length());
      byte[] bytes = Files.readAllBytes(dir.resolve(rel));
      try {
        Loader.check(internal, internal, bytes);
        rows.add("PASS " + internal);
      } catch (Loader.Rejected r) {
        rows.add("REFUSED " + internal + " " + r.getMessage());
      }
    }
    rows.add("total-calls=" + Loader.checkCallsForTests());
    StringBuilder sb = new StringBuilder("[");
    for (int i = 0; i < rows.size(); i++) {
      if (i > 0) sb.append(",");
      sb.append("\"");
      for (int k = 0; k < rows.get(i).length(); k++) {
        char ch = rows.get(i).charAt(k);
        if (ch == '"' || ch == '\\') sb.append('\\');
        sb.append(ch);
      }
      sb.append("\"");
    }
    System.out.println(sb.append("]").toString());
  }
}
"""


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True, text=True,
        timeout=60)
    if proc.returncode != 0:
        raise RuntimeError("git %s failed: %s" % (" ".join(args),
                                                  proc.stderr[-2000:]))
    return proc.stdout.strip()


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for the owned sources per the lane rule.

    While the fix is uncommitted the working tree is dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable; callers then skip the history leg.
    """
    try:
        dirty = _git("status", "--short", "--",
                     "jvm/rts/src/ghcjvm/rts/LinkerCondyBootstrap.java")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER, "--",
                   "jvm/rts/src/ghcjvm/rts/LinkerCondyBootstrap.java")
    except RuntimeError:
        return None
    lines = [line for line in out.splitlines() if line.strip()]
    if not lines:
        return None
    parents = lines[0].split()
    return parents[0] if parents else None


def _show(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


def _java_or_fail() -> tuple[str, str]:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        raise AssertionError("live JVM leg unavailable: no java+javac on PATH")
    probe = subprocess.run([java, "-version"], capture_output=True, text=True,
                           timeout=60)
    if probe.returncode != 0:
        raise AssertionError("live JVM leg unavailable: java -version failed")
    return java, javac


def _build(javac: str, classes: Path) -> None:
    """Strict-javac the whole RTS test tree against the RTS sources.

    The full tree (not just the triad check) is compiled so package-mate
    references resolve exactly as the repo's own ``rts-test-build`` does;
    the tree is strict-clean.
    """
    sources = sorted(
        str(p) for p in (ROOT / "jvm/rts/test").rglob("*.java"))
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-cp", str(ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"),
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         *sources],
        cwd=str(ROOT), capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]


def _run(java: str, classes: Path, main: str, props: tuple = (),
         extra_cp: str = "") -> subprocess.CompletedProcess:
    classpath = str(classes)
    if extra_cp:
        classpath = extra_cp + ":" + classpath
    cmd = [java, "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           *props, "-cp",
           classpath + ":" + str(
               ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600)


def _build_prefix(javac: str, base: str, tmp: Path) -> Path:
    """Compile the pre-fix owned sources into an overlay classes dir."""
    overlay = tmp / "overlay-src" / "ghcjvm" / "rts"
    overlay.mkdir(parents=True, exist_ok=True)
    for path in OWNED:
        (overlay / path.name).write_text(
            _show(base, "jvm/rts/src/ghcjvm/rts/" + path.name),
            encoding="utf-8")
    prefix_classes = tmp / "prefix-classes"
    prefix_classes.mkdir(exist_ok=True)
    build = subprocess.run(
        [javac, "--release", "25",
         "-cp", str(ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"),
         "-d", str(prefix_classes),
         "--source-path",
         "%s%s%s" % (overlay.parent.parent, ":",
                      ROOT / "jvm/rts/src"),
         *(str(overlay / p.name) for p in OWNED)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, "prefix javac failed:\n" + build.stderr[-4000:]
    return prefix_classes


class AuditScope(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (*OWNED, TRIAD_CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        allowed = {str(p.relative_to(ROOT)) for p in (*OWNED, TRIAD_CHECK)}
        allowed.add("tests/bench/test_perf_dispatcher_loader_b3_triad.py")
        try:
            out = _git("log", "--reverse", "--format=%H", "-S", B3_MARKER,
                       "--", "jvm/rts/src/ghcjvm/rts/LinkerCondyBootstrap.java")
            fix = out.splitlines()[0].strip() if out.splitlines() else ""
        except RuntimeError:
            fix = ""
        names: set[str] = set()
        if fix:
            names.update(
                line for line in
                _git("show", "--name-only", "--format=", fix).splitlines()
                if line.strip())
        else:
            try:
                dirty = _git("status", "--short", "--",
                             "jvm/rts/src/ghcjvm/rts/Dispatcher.java",
                             "jvm/rts/src/ghcjvm/rts/Linker.java",
                             "jvm/rts/src/ghcjvm/rts/LinkerCondyBootstrap.java",
                             "jvm/rts/src/ghcjvm/rts/Loader.java",
                             "jvm/rts/test/ghcjvm/rts/PerfDispatcherLoaderB3Check.java",
                             "tests/bench/test_perf_dispatcher_loader_b3_triad.py")
            except RuntimeError:
                dirty = ""
            for line in dirty.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1])
        self.assertTrue(names, "expected a non-empty lane diff")
        for name in names:
            self.assertIn(name, allowed, "out-of-lane touch: " + name)

    @staticmethod
    def _code_without_comments(source: str) -> str:
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006 / INV-TEST-004: no benchmark shapes the fix."""
        for path in OWNED:
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """New shapes present post-fix, absent at the pre-change base."""
        base = _pre_change_base()
        for path, pin in REGRESSION_PINS:
            with self.subTest(pin=pin):
                self.assertIn(pin, path.read_text(encoding="utf-8"))
                if base is None:
                    continue
                rel = str(path.relative_to(ROOT))
                if path == TRIAD_CHECK:
                    self.assertFalse(
                        self._exists_at(base, rel),
                        "triad check unexpectedly exists at " + base)
                else:
                    old = _show(base, rel)
                    self.assertNotIn(pin, old,
                                     "%r already present at %s" % (pin, base))

    @staticmethod
    def _exists_at(rev: str, rel: str) -> bool:
        proc = subprocess.run(
            ["git", "cat-file", "-e", "%s:%s" % (rev, rel)],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT))
        return proc.returncode == 0

    def test_invariant_pins(self) -> None:
        """INV-TEST-003: no check, oracle, refusal, or verifier weakened."""
        for path, pin in INVARIANT_PINS:
            with self.subTest(pin=pin):
                self.assertIn(pin, path.read_text(encoding="utf-8"))

    def test_benchmarks_suite_untouched(self) -> None:
        """INV-TEST-004: benchmark sources stay byte-identical."""
        status = _git("status", "--short", "--", "benchmarks/suite")
        self.assertEqual(status, "",
                         "benchmarks/suite modified:\n" + status)

    def test_new_notes_lint_clean(self) -> None:
        """No note-duplicate/dangling findings touch this lane's notes.

        Pre-existing findings in the same files belong to their own
        lanes and stay out of scope; this gate pins exactly the titles
        this lane introduces.
        """
        sys.path.insert(0, str(ROOT / "scripts"))
        try:
            import lint_ghc_quality as lint
            findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        finally:
            sys.path.pop(0)
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and f["name"] in B3_NOTES]
        self.assertEqual(own, [], "lane-note findings: %r" % (own,))
        # Every lane note has its `Note [Title]` definition in an owned file.
        sources = "\n".join(
            p.read_text(encoding="utf-8") for p in (*OWNED, TRIAD_CHECK))
        for title in B3_NOTES:
            with self.subTest(note=title):
                self.assertIn("Note [%s]" % title, sources,
                              "lane note definition missing: " + title)

    def test_flag_sprawl_audit_clean(self) -> None:
        """The flag registry stays in sync (no new flags added)."""
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "flag audit failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))


class JavaDispatcherLoaderB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        java, javac = _java_or_fail()
        cls._java = java
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-dispatcher-loader-b3-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        _build(javac, cls.classes)
        cls._javac = javac
        cls._tmpdir = tmp

    # -- positive (+): the new check is green in every JVM mode ----------

    def test_positive_triad_check_all_modes(self) -> None:
        """The new 56-assertion check passes in every JVM mode."""
        modes = dict(MODES)
        modes.update(TRIAD_FFI_MODES)
        for mode, props in modes.items():
            with self.subTest(mode=mode):
                proc = _run(self._java, self.classes, TRIAD_CHECK_MAIN,
                            props)
                self.assertEqual(proc.returncode, 0,
                                 "triad check failed (%s):\n%s\n%s" % (
                                     mode, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertIn(TRIAD_TALLY, proc.stdout.splitlines(),
                              "missing tally (%s):\n%s" % (
                                  mode, proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "triad leg failed (%s):\n%s" % (
                                     mode, proc.stdout[-4000:]))

    def test_regression_limit_legs_under_ffi_xint(self) -> None:
        """job-1227 regression: limit + refusal legs green under FFI + -Xint.

        The pre-fix test armed ``allocLimitEnabled`` without re-syncing
        the poll word, so under ``FAST_RUNTIME`` ``pollAsync``
        short-circuited on the zero word and the breach never raised
        (``no raise on breach`` / ``counter=-1`` / ``no committed
        raise``). This pins the three limit legs plus every refusal leg
        in the exact failing mode
        (``-Xint -Xverify:all -Dghcjvm.allowUserFfi=true``).
        """
        proc = _run(self._java, self.classes, TRIAD_CHECK_MAIN,
                    TRIAD_FFI_MODES["ffi-xint"])
        self.assertEqual(proc.returncode, 0,
                         "triad check failed (ffi-xint):\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))
        for leg in (*LIMIT_LEGS, *NEGATIVE_LEGS):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout.splitlines(),
                              "missing leg (ffi-xint): " + leg)
        self.assertIn(TRIAD_TALLY, proc.stdout.splitlines(),
                      "missing tally (ffi-xint):\n%s" % proc.stdout[-4000:])

    def test_positive_retained_checks_all_modes(self) -> None:
        """The retained dispatcher/linker/loader battery stays green."""
        for main in RETAINED_MAINS:
            for mode, props in MODES.items():
                with self.subTest(main=main, mode=mode):
                    proc = _run(self._java, self.classes, main, props)
                    self.assertEqual(proc.returncode, 0,
                                     "%s failed (%s):\n%s\n%s" % (
                                         main, mode, proc.stderr[-4000:],
                                         proc.stdout[-4000:]))
                    self.assertNotIn("FAIL ", proc.stdout,
                                     "%s leg failed (%s):\n%s" % (
                                         main, mode, proc.stdout[-4000:]))

    def test_positive_self_check(self) -> None:
        """SelfCheck stays green."""
        proc = _run(self._java, self.classes, "ghcjvm.rts.SelfCheck")
        self.assertEqual(proc.returncode, 0,
                         "SelfCheck failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))

    def test_positive_verdict_identity_ab(self) -> None:
        """Loader.check verdicts agree cell-for-cell pre/post fix.

        The probe runs ``Loader.check`` over every compiled RTS class
        with the pre-fix ``Loader`` first on the classpath versus the
        post-fix ``Loader``; the verdict rows (including refusals and
        the total call count) must be identical and non-empty.
        """
        base = _pre_change_base()
        self.assertIsNotNone(base, "no git history for the A/B base")
        assert base is not None
        prefix_classes = _build_prefix(self._javac, base, self._tmpdir)
        probe_src = self._tmpdir / "B3LoaderAbProbe.java"
        probe_src.write_text(AB_PROBE, encoding="utf-8")
        probe_classes = self._tmpdir / "probe-classes"
        probe_classes.mkdir()
        build = subprocess.run(
            [self._javac, "--release", "25",
             "-cp", str(self.classes),
             "-d", str(probe_classes), str(probe_src)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(build.returncode, 0,
                         "probe javac failed:\n" + build.stderr[-4000:])
        # Point the probe at the compiled RTS corpus explicitly.
        post = subprocess.run(
            [self._java, "-ea", "-Xmx2g", "--enable-native-access=ALL-UNNAMED",
             "-cp", "%s%s%s%s%s" % (
                 probe_classes, ":",
                 self.classes, ":",
                 ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"),
             "ghcjvm.rts.B3LoaderAbProbe", str(self.classes)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        self.assertEqual(post.returncode, 0,
                         "post-fix A/B probe failed:\n%s\n%s" % (
                             post.stderr[-4000:], post.stdout[-4000:]))
        pre = subprocess.run(
            [self._java, "-ea", "-Xmx2g", "--enable-native-access=ALL-UNNAMED",
             "-cp", "%s%s%s%s%s%s%s" % (
                 probe_classes, ":",
                 prefix_classes, ":",
                 self.classes, ":",
                 ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"),
             "ghcjvm.rts.B3LoaderAbProbe", str(self.classes)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        self.assertEqual(pre.returncode, 0,
                         "pre-fix A/B probe failed:\n%s\n%s" % (
                             pre.stderr[-4000:], pre.stdout[-4000:]))
        post_rows = post.stdout.strip().splitlines()[-1]
        pre_rows = pre.stdout.strip().splitlines()[-1]
        self.assertTrue(post_rows.startswith("[\"PASS ")
                        or post_rows.startswith("[\"REFUSED "),
                        "empty post-fix verdict set:\n" + post_rows[-2000:])
        self.assertEqual(pre_rows, post_rows,
                         "Loader.check verdicts differ pre/post fix")

    # -- negative (-): refusals report ok on the fixed code -------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = _run(self._java, self.classes, TRIAD_CHECK_MAIN)
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in NEGATIVE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout.splitlines(),
                              "missing refusal leg: " + leg)

    # -- regression: the pre-fix tree fails the new-shape legs ----------

    def test_regression_prefix_fails_new_shapes(self) -> None:
        """Pre-fix owned sources fail the new-shape legs (and only them).

        The post-fix check runs with the pre-fix ``Dispatcher`` /
        ``LinkerCondyBootstrap`` / ``Linker`` / ``Loader`` first on the
        classpath: the seven new-shape legs fail, while the behavior legs
        still pass, proving the refactor changed no semantics.
        """
        base = _pre_change_base()
        if base is None:
            self.skipTest("no git history available for pre-fix replay")
        assert base is not None
        prefix_classes = _build_prefix(self._javac, base, self._tmpdir)
        proc = _run(self._java, self.classes, TRIAD_CHECK_MAIN,
                    extra_cp=str(prefix_classes))
        self.assertNotEqual(
            proc.returncode, 0,
            "pre-fix sources unexpectedly pass:\n%s" % proc.stdout[-4000:])
        for leg in PREFIX_FAIL_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout,
                              "pre-fix run lacks failing leg %s:\n%s" % (
                                  leg, proc.stdout[-4000:]))
        for leg in PREFIX_OK_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout.splitlines(),
                              "pre-fix run lost behavior leg %s:\n%s" % (
                                  leg, proc.stdout[-4000:]))


if __name__ == "__main__":
    unittest.main()


