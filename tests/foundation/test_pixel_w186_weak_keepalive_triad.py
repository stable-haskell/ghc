# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for pixel w186-07: Weak#/keepAlive#/touch# fail-closed gates.

Owned paths only: ``jvm/compiler/src/ghcjvm/compiler/WeakFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/KeepAliveFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/TouchFamily.java``.

Pre-fix defects:

* ``WeakFamily`` (all five handlers: ``mkWeak#``, ``mkWeakNoFinalizer#``,
  ``addCFinalizerToWeak#``, ``deRefWeak#``, ``finalizeWeak#``) and
  ``KeepAliveFamily`` (``keepAlive#``) never resolved their ``State#``
  operand. A malformed program threading a live word or reference value
  through the ``State#`` position sailed past every Codegen gate -- the
  reference/word lane checks never resolve that position -- and emitted
  as if well-formed (observed pre-fix: the handler marched into
  emission instead of refusing). Admission owns the same shape, but the
  sibling control handlers (``ContinuationFamily.checkControlState``,
  ``PromptTagFamily``) pin it zero-width as defence in depth; these six
  did not.
* ``TouchFamily`` (emitter-only by the ``PerfCodegenPrimMiscB3Check``
  ``NO_HANDLERS``/``NO_CODEGEN_OWNED``/``NO_CONTROL_EFFECTS`` pins)
  checked physical slot arity but not slot values: a right-sized array
  carrying a corrupt (negative) local index reached the classfile
  ``aload`` and surfaced as the classfile API's own un-attributed
  refusal.

Fix (owned paths only): each ``WeakFamily`` handler resolves its
``State#`` position (``mkWeak#`` 3, ``mkWeakNoFinalizer#`` 2,
``addCFinalizerToWeak#`` 5, reads 1) against the zero-width pin and
refuses with ``<op> expects a zero-width State# argument``; the gate
runs after the lane gates so exact-arity all-word probes still report
their lane witness first (``CompilerFamiliesAuditCheck`` pass-through
legs). ``KeepAliveFamily`` pins position 1 the same way (``keepAlive#
expects a zero-width State# argument``), after the kept/action lane
check. ``TouchFamily`` keeps its ``(1, 0)`` arity guard and additionally
refuses a negative arg slot with op attribution; valid slots emit
byte-identical code. All cold builders stay outlined so the ``< 325``
byte method budgets hold.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the new guard literals are present in the three files and
  absent at the pre-fix parent (``git -S`` marker, falling back to
  ``HEAD`` when uncommitted); the slice adds no new scoped-lint
  findings (three pre-existing ``note-duplicate`` See-refs in
  ``WeakFamily.java`` are reported, not edited); the standalone audit
  (207 checks), weak-tag, and prim-misc checks stay green; and the
  Java driver below reports its full green-leg set.
* positive (+): every pinned ``Primops`` Spec arity still matches; the
  handler/emitter census is unchanged (weak bijection, keepalive owned
  singleton, touch emitter-only); valid-shape emission is unchanged
  (touch/weak/keepalive legs inside the existing checks); and the
  driver order legs prove the new gates never over-fire (all-word
  probes still report their lane witness, never the state message).
* negative (-): the driver feeds a live word local through each
  ``State#`` position (five weak ops plus keepAlive) and corrupt slot
  shapes/indices through the touch emitter; every one refuses
  fail-closed with the exact attributed message and no crash.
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
COMP = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
PRIMOPS = COMP / "Primops.java"

WEAK_SRC = COMP / "WeakFamily.java"
KEEP_SRC = COMP / "KeepAliveFamily.java"
TOUCH_SRC = COMP / "TouchFamily.java"

# (file, marker literal introduced by this fix). The marker doubles as
# the failing-first predicate: present after, absent at the pre-fix parent.
MARKERS: tuple[tuple[str, str], ...] = (
    ("WeakFamily.java", "expects a zero-width State# argument"),
    ("WeakFamily.java", "requireState(op, 3, m, name);"),
    ("WeakFamily.java", "requireState(op, 5, m, name);"),
    ("KeepAliveFamily.java", "keepAlive# expects a zero-width State# argument"),
    ("TouchFamily.java", "want a non-negative arg slot"),
)

# (primop, Spec args, Spec results) pinned against live Primops rows.
SPEC_PINS: tuple[tuple[str, int, int], ...] = (
    ("mkWeak#", 4, 2),
    ("mkWeakNoFinalizer#", 3, 2),
    ("addCFinalizerToWeak#", 6, 2),
    ("deRefWeak#", 2, 3),
    ("finalizeWeak#", 2, 3),
    ("keepAlive#", 3, 1),
    ("touch#", 2, 1),
)

SPEC_RE = re.compile(r'SPECS\.put\("%s", new Spec\((\d+), (\d+),')

EXPECTED_AUDIT_CHECKS = 207

DRIVER_MAIN = "W186WeakKeepAliveDriver"

DRIVER_SRC = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Pixel w186-07 driver: every State#/slot refusal below must fail closed
 * with its attributed message, and the lane-before-state order legs must
 * keep reporting the lane witness (the new gates never over-fire).
 */
public final class W186WeakKeepAliveDriver {
  private W186WeakKeepAliveDriver() {}

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      throw new AssertionError(leg);
    }
    System.out.println("ok " + leg);
  }

  private static Ident ident(String tag, int i) {
    String name = tag + i;
    return new Ident(name, "value", null, null, "var", name, null, i);
  }

  private static OpE operation(String op, List<Arg> args, List<Rep> results) {
    return new OpE(new Op("primop", op, null, null, null, null, null), args, results, null);
  }

  private static List<Arg> vargs(String tag, int n) {
    List<Arg> out = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      out.add(new VarArg(ident(tag, i)));
    }
    return out;
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("w186-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  /** Method whose probe idents ride the given lanes (true = reference). */
  private static Codegen.Method lanes(Codegen cg, String tag, boolean[] ref) {
    Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
    for (int i = 0; i < ref.length; i++) {
      m.locals.put(ident(tag, i).key(), new Codegen.Local(16 + i, ref[i]));
    }
    m.next = 64;
    return m;
  }

  private static void expectFailure(String leg, Handler handler, OpE op, Codegen.Method m,
      CodegenCtx ctx, String wantExact) {
    try {
      handler.lower(op, new Codegen.Tail(), m, ctx);
    } catch (Codegen.Failure f) {
      check(leg, wantExact.equals(f.getMessage()), "got: " + f.getMessage());
      return;
    }
    check(leg, false, "malformed input admitted");
  }

  private static void expectLaneFirst(String leg, Handler handler, OpE op, Codegen.Method m,
      CodegenCtx ctx, String witness) {
    try {
      handler.lower(op, new Codegen.Tail(), m, ctx);
    } catch (Codegen.Failure f) {
      String msg = f.getMessage() == null ? "" : f.getMessage();
      check(leg, msg.contains(witness) && !msg.contains("zero-width"), "got: " + f.getMessage());
      return;
    }
    check(leg, false, "malformed input admitted");
  }

  private static void expectEmitterRefusal(String leg, Primops.Emitter emitter, int[] a, int[] r,
      String wantFragment) {
    try {
      emitter.emit(null, a, r);
    } catch (IllegalArgumentException e) {
      String msg = e.getMessage() == null ? "" : e.getMessage();
      check(leg, msg.contains(wantFragment), "got: " + e.getMessage());
      return;
    }
    check(leg, false, "malformed slots admitted");
  }

  public static void main(String[] argv) throws Exception {
    Codegen cg = codegen("W186");
    CodegenCtx ctx = context(cg);
    WeakFamily weak = new WeakFamily();
    KeepAliveFamily keep = new KeepAliveFamily();
    Primops.Emitter touch = new TouchFamily().emitters().get("touch#");

    // Negative: a live word local in the State# position refuses fail-closed.
    expectFailure("w186.weak-mk-state", weak.handlers().get("mkWeak#"),
        operation("mkWeak#", vargs("s", 4), List.of()),
        lanes(cg, "s", new boolean[] {true, true, true, false}), ctx,
        "mkWeak# expects a zero-width State# argument");
    expectFailure("w186.weak-mknofin-state", weak.handlers().get("mkWeakNoFinalizer#"),
        operation("mkWeakNoFinalizer#", vargs("t", 3), List.of()),
        lanes(cg, "t", new boolean[] {true, true, false}), ctx,
        "mkWeakNoFinalizer# expects a zero-width State# argument");
    expectFailure("w186.weak-addc-state", weak.handlers().get("addCFinalizerToWeak#"),
        operation("addCFinalizerToWeak#", vargs("u", 6), List.of()),
        lanes(cg, "u", new boolean[] {true, true, false, true, true, false}), ctx,
        "addCFinalizerToWeak# expects a zero-width State# argument");
    expectFailure("w186.weak-deref-state", weak.handlers().get("deRefWeak#"),
        operation("deRefWeak#", vargs("v", 2), List.of()),
        lanes(cg, "v", new boolean[] {true, false}), ctx,
        "deRefWeak# expects a zero-width State# argument");
    expectFailure("w186.weak-finalize-state", weak.handlers().get("finalizeWeak#"),
        operation("finalizeWeak#", vargs("w", 2), List.of()),
        lanes(cg, "w", new boolean[] {true, false}), ctx,
        "finalizeWeak# expects a zero-width State# argument");
    expectFailure("w186.keepalive-state", keep.handlers().get("keepAlive#"),
        operation("keepAlive#", vargs("k", 3), List.of(Rep.LIFTED)),
        lanes(cg, "k", new boolean[] {true, false, true}), ctx,
        "keepAlive# expects a zero-width State# argument");

    // Negative: corrupt touch# slot shapes and indices refuse with attribution.
    expectEmitterRefusal("w186.touch-arity-truncated", touch, new int[0], new int[0],
        "physical slot arity");
    expectEmitterRefusal("w186.touch-arity-surplus-args", touch, new int[] {0, 1}, new int[0],
        "physical slot arity");
    expectEmitterRefusal("w186.touch-arity-surplus-results", touch, new int[] {0}, new int[] {0},
        "physical slot arity");
    expectEmitterRefusal("w186.touch-slot-negative", touch, new int[] {-1}, new int[0],
        "physical slot");

    // Positive order: exact-arity all-word probes still report the lane
    // witness first (the new state gates never over-fire).
    expectLaneFirst("w186.weak-lane-first", weak.handlers().get("mkWeak#"),
        operation("mkWeak#", vargs("q", 4), List.of()),
        lanes(cg, "q", new boolean[] {false, false, false, false}), ctx, "key");
    expectLaneFirst("w186.keepalive-lane-first", keep.handlers().get("keepAlive#"),
        operation("keepAlive#", vargs("z", 3), List.of(Rep.LIFTED)),
        lanes(cg, "z", new boolean[] {false, false, true}), ctx, "reference-lane");

    System.out.println("w186-driver PASS");
  }
}
"""

GREEN_LEGS = (
    "ok w186.weak-mk-state",
    "ok w186.weak-mknofin-state",
    "ok w186.weak-addc-state",
    "ok w186.weak-deref-state",
    "ok w186.weak-finalize-state",
    "ok w186.keepalive-state",
    "ok w186.touch-arity-truncated",
    "ok w186.touch-arity-surplus-args",
    "ok w186.touch-arity-surplus-results",
    "ok w186.touch-slot-negative",
    "ok w186.weak-lane-first",
    "ok w186.keepalive-lane-first",
    "w186-driver PASS",
)

ORDER_LEGS = (
    "ok w186.weak-lane-first",
    "ok w186.keepalive-lane-first",
)

REFUSAL_LEGS = tuple(
    leg for leg in GREEN_LEGS if leg not in ORDER_LEGS and leg != "w186-driver PASS"
)


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _git(*argv: str) -> str:
    proc = subprocess.run(
        ["git", *argv], cwd=str(ROOT), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError("git %s failed: %s"
                             % (" ".join(argv), proc.stderr[-1000:]))
    return proc.stdout


def _fix_parent(marker: str, rel: str) -> str:
    """Parent commit before the marker landed.

    Resolves via ``git log --reverse --format=%P -S <marker>`` (no
    ``-n 1``); falls back to ``HEAD`` when the marker is uncommitted.
    """
    status = _git("status", "--porcelain", "--", rel)
    if status.strip():
        return "HEAD"
    for line in _git("log", "--reverse", "--format=%P", "-S", marker,
                     "--", rel).splitlines():
        line = line.strip()
        if line:
            return line.split()[0]
    return "HEAD"


def _show(rev: str, rel: str) -> str:
    return _git("show", "%s:%s" % (rev, rel))


def _load_lint():
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "lint_ghc_quality", str(ROOT / "scripts" / "lint_ghc_quality.py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _java_home() -> Path | None:
    env = os.environ.get("JAVA_HOME")
    if env:
        home = Path(env)
        if (home / "bin" / "java").is_file():
            return home
    which = shutil.which("java")
    if which:
        return Path(which).resolve().parents[1]
    return None


def _javac() -> Path | None:
    env = os.environ.get("JAVA_HOME")
    if env and (Path(env) / "bin" / "javac").is_file():
        return Path(env) / "bin" / "javac"
    which = shutil.which("javac")
    return Path(which) if which else None


def _build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        candidate = Path(raw)
        return candidate if candidate.is_absolute() else ROOT / candidate
    return ROOT / ".build"


BUILD_ROOT = _build_root()

_CHECK_OUT: dict[str, str] = {}


def _run_java(cls: str) -> str:
    """Run a standalone compiler check against the built modules."""
    if cls in _CHECK_OUT:
        return _CHECK_OUT[cls]
    home = _java_home()
    if home is None or not (home / "bin" / "java").is_file():
        raise unittest.SkipTest("no java runtime available")
    cp = ":".join(str(BUILD_ROOT / "jvm" / m)
                  for m in ("rts", "rts-test", "validator",
                            "compiler", "compiler-test"))
    for mod in ("rts", "validator", "compiler", "compiler-test"):
        if not (BUILD_ROOT / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    proc = subprocess.run(
        [str(home / "bin" / "java"), "--enable-native-access=ALL-UNNAMED",
         "-Xmx1g", "-cp", cp, cls],
        cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, text=True, timeout=600, check=False)
    if proc.returncode != 0:
        # Surface both streams: the check prints failing legs to stdout,
        # so a stderr-only error (job-1601 rc=1 with empty stderr) hides
        # the cause.
        raise AssertionError("%s rc=%d stdout=%s stderr=%s"
                             % (cls, proc.returncode, proc.stdout[-4000:],
                                proc.stderr[-2000:]))
    _CHECK_OUT[cls] = proc.stdout
    return proc.stdout


_DRIVER_OUT: dict[str, str] = {}


def _run_driver() -> str:
    """Compile and run the w186 handler/emitter driver (cached per session)."""
    if "out" in _DRIVER_OUT:
        return _DRIVER_OUT["out"]
    javac = _javac()
    home = _java_home()
    if javac is None or home is None:
        raise unittest.SkipTest("no java toolchain available")
    cp = ":".join(str(BUILD_ROOT / "jvm" / m)
                  for m in ("rts", "validator", "compiler"))
    for mod in ("rts", "validator", "compiler"):
        if not (BUILD_ROOT / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    tmp = tempfile.TemporaryDirectory(prefix="w186-driver-")
    _DRIVER_OUT["_tmp"] = tmp
    src_dir = Path(tmp.name) / "src" / "ghcjvm" / "compiler"
    src_dir.mkdir(parents=True)
    (src_dir / (DRIVER_MAIN + ".java")).write_text(DRIVER_SRC, encoding="utf-8")
    classes = Path(tmp.name) / "classes"
    classes.mkdir()
    proc = subprocess.run(
        [str(javac), "-Xlint:all", "-Werror", "--release", "25",
         "-d", str(classes), "-cp", cp, str(src_dir / (DRIVER_MAIN + ".java"))],
        cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, text=True, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError("driver javac failed:\n" + proc.stdout + proc.stderr)
    proc = subprocess.run(
        [str(home / "bin" / "java"), "--enable-native-access=ALL-UNNAMED",
         "-Xmx1g", "-cp", str(classes) + ":" + cp,
         "ghcjvm.compiler." + DRIVER_MAIN],
        cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, text=True, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError("driver rc=%d stdout=%s stderr=%s"
                             % (proc.returncode, proc.stdout[-2000:],
                                proc.stderr[-2000:]))
    _DRIVER_OUT["out"] = proc.stdout
    return proc.stdout


class WeakKeepAliveRegression(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_guard_literals_present(self) -> None:
        for rel, literal in MARKERS:
            text = (COMP / rel).read_text(encoding="utf-8")
            self.assertIn(literal, text,
                          "missing guard in %s: %s" % (rel, literal))

    def test_guards_absent_before_fix(self) -> None:
        """Failing-first: no guard literal existed at the pre-fix parent."""
        for rel, literal in MARKERS:
            parent = _fix_parent(literal, str((COMP / rel).relative_to(ROOT)))
            old = _show(parent, str((COMP / rel).relative_to(ROOT)))
            self.assertNotIn(literal, old,
                             "guard predates the fix in %s: %s" % (rel, literal))

    def test_no_new_lint_findings(self) -> None:
        """This slice adds no scoped-lint findings.

        Three ``note-duplicate`` See-refs pre-exist in
        ``WeakFamily.java`` (verified identical on the untouched tree
        via ``git stash``); they are out of scope and stay reported,
        not edited. The gate fails on any finding my edits introduce.
        """
        import collections
        lint = _load_lint()
        now, _ = lint.lint_roots([WEAK_SRC, KEEP_SRC, TOUCH_SRC])
        with tempfile.TemporaryDirectory(prefix="w186-lint-") as tmp:
            old_paths = []
            for src in (WEAK_SRC, KEEP_SRC, TOUCH_SRC):
                rel = str(src.relative_to(ROOT))
                content = _show("HEAD", rel)
                probe = Path(tmp) / src.name
                probe.write_text(content, encoding="utf-8")
                old_paths.append(probe)
            before, _ = lint.lint_roots(old_paths)
        sig = lambda fs: collections.Counter(  # noqa: E731
            (f.get("rule"), f.get("name"), f.get("message")) for f in fs)
        added = list((sig(now) - sig(before)).elements())
        self.assertEqual(added, [],
                         "new lint findings from this slice: %r" % (added,))

    def test_java_audit_check_green(self) -> None:
        out = _run_java("ghcjvm.compiler.CompilerFamiliesAuditCheck")
        self.assertIn("families-audit-checks %d" % EXPECTED_AUDIT_CHECKS, out)

    def test_java_weak_tag_check_green(self) -> None:
        out = _run_java("ghcjvm.compiler.PerfCodegenWeakTagB3Check")
        self.assertRegex(out, r"perf-codegen-weak-tag-b3-cases \d+")
        self.assertNotIn("FAIL", out)

    def test_java_prim_misc_check_green(self) -> None:
        out = _run_java("ghcjvm.compiler.PerfCodegenPrimMiscB3Check")
        self.assertRegex(out, r"perf-codegen-prim-misc-b3-cases \d+")
        self.assertNotIn("FAIL", out)

    def test_driver_green(self) -> None:
        out = _run_driver()
        for leg in GREEN_LEGS:
            self.assertIn(leg, out, "driver leg missing: " + leg)


class WeakKeepAlivePositive(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_spec_arities_match_pins(self) -> None:
        text = PRIMOPS.read_text(encoding="utf-8")
        for op, arity, results in SPEC_PINS:
            found = re.search(SPEC_RE.pattern % re.escape(op), text)
            self.assertIsNotNone(found, "no Spec row for " + op)
            self.assertEqual(int(found.group(1)), arity,
                             "Spec arity drift for " + op)
            self.assertEqual(int(found.group(2)), results,
                             "Spec result drift for " + op)

    def test_census_unchanged(self) -> None:
        weak = WEAK_SRC.read_text(encoding="utf-8")
        for op in ("mkWeak#", "mkWeakNoFinalizer#", "addCFinalizerToWeak#",
                   "deRefWeak#", "finalizeWeak#"):
            self.assertIn('"%s"' % op, weak, "weak row missing: " + op)
        keep = KEEP_SRC.read_text(encoding="utf-8")
        self.assertIn('Map.of("keepAlive#", KeepAliveFamily::emitKeepAlive)', keep)
        self.assertIn("CONTROL_EFFECTS", keep)
        touch = TOUCH_SRC.read_text(encoding="utf-8")
        self.assertIn("NO_HANDLERS", touch)
        self.assertIn("NO_CODEGEN_OWNED", touch)
        self.assertIn("NO_CONTROL_EFFECTS", touch)
        self.assertIn('out.put("touch#", checked("touch#", 1, 0', touch)

    def test_new_gates_never_overfire(self) -> None:
        """Lane-before-state order: all-word probes report the lane witness."""
        out = _run_driver()
        for leg in ORDER_LEGS:
            self.assertIn(leg, out, "order leg missing: " + leg)


class WeakKeepAliveNegative(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_state_and_slot_refusals(self) -> None:
        out = _run_driver()
        for leg in REFUSAL_LEGS:
            self.assertIn(leg, out, "refusal leg missing: " + leg)

    def test_no_silent_admission(self) -> None:
        out = _run_driver()
        self.assertIn("w186-driver PASS", out)
        self.assertNotIn("NOT OK", out)


if __name__ == "__main__":
    unittest.main()


