# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the pixel thread/delay/spark slice (w186-08).

``ForkFamily`` and ``ThreadFamily`` served ``fork#``/``forkOn#``/
``myThreadId#``/``threadStatus#``/``labelThread#``/``threadLabel#``/
``isCurrentThreadBound#`` (plus the ``killThread#`` refusing stub, and the
``delay#`` refusing stub in ``DelayFamily``) with raw slot indexing and no
physical-slot arity guard, while their sibling (``SparkFamily``,
``ArrayFamily``) fails malformed slot arrays closed with an
``IllegalArgumentException`` naming the op. A malformed call therefore
surfaced as the JVM's own ``ArrayIndexOutOfBoundsException`` with no op
attribution (truncated slots), or was silently accepted (surplus slots,
notably a State# token counted as a physical arg slot on the zero-arg
``myThreadId#``/``isCurrentThreadBound#`` lanes, and a short
``threadStatus#`` result bank silently dropping one of the three unboxed
status lanes). The fix wraps every fork/thread row and the ``delay#``
stub in a ``checked()`` guard backed by one outlined cold ``refuseArity``
builder (``.concat`` assembly, no ``invokedynamic`` in hot paths or
checked helpers); valid arities emit byte-identical bodies (the
``ForkEmitCheck``/``ThreadEmitCheck``/``DelayEmitCheck``/``SparkEmitCheck``
suites stay green). ``SparkFamily`` (``par#``/``spark#``/``getSpark#``/
``numSparks#``) already guarded correctly and is pinned unchanged.

* Regression: the exact failing-first reproducer — truncated slot arrays
  for ``fork#``/``forkOn#``/``threadStatus#``/``labelThread#``/
  ``threadLabel#`` threw ``ArrayIndexOutOfBoundsException`` before the fix
  (``fork#`` truncated ``(0,1)``: ``Index 0 out of bounds for length 0``;
  ``threadStatus#`` short results ``(1,2)``: ``Index 2 out of bounds for
  length 2``), and surplus slots were silently accepted (``fork#``
  ``(2,1)`` and the ``myThreadId#`` token-as-slot ``(1,1)`` emitted
  ``no-throw``). Every malformed shape now refuses with
  ``IllegalArgumentException`` naming the op and the arity.
* Positive (+): valid slot shapes emit without refusal (the two blocking
  stubs still reach their refusing ``IllegalStateException`` on exact
  slots), the ``delay#`` handler keeps its logical token arity
  (``args.size() != 2``) and lane gates, and the four repo emit/run
  suites stay green (``ForkEmitCheck`` 12, ``ThreadEmitCheck`` 91,
  ``DelayEmitCheck`` family 31, ``SparkEmitCheck`` family 57 +
  registered 7).
* Negative (-): corrupt schedules refuse fail-closed — empty and
  far-off slot arrays on every row, the ``delay#``/``killThread#``
  blocking-handler token-arity legs (arity-one/three, ``us-ref-lane``),
  and the ``threadStatus#`` short/long/surplus admission legs.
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

FORK_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
               / "compiler" / "ForkFamily.java")
THREAD_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                 / "compiler" / "ThreadFamily.java")
DELAY_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "DelayFamily.java")
SPARK_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "SparkFamily.java")

# op -> (physical arg slots, physical result slots), per the Primops Spec
# shapes (State#/VOID tokens are zero-width and elided from both arrays).
FORK_ROWS = {
    "fork#": (1, 1),
    "forkOn#": (2, 1),
}

THREAD_ROWS = {
    "myThreadId#": (0, 1),
    "threadStatus#": (1, 3),
    "killThread#": (2, 0),
    "labelThread#": (2, 0),
    "threadLabel#": (1, 2),
    "isCurrentThreadBound#": (0, 1),
}

DELAY_ROWS = {
    "delay#": (1, 0),
}

SPARK_ROWS = {
    "par#": (1, 1),
    "spark#": (1, 1),
    "getSpark#": (0, 2),
    "numSparks#": (0, 1),
}

# Blocking stubs: exact slots reach the refusing IllegalStateException;
# malformed slots now refuse with the op-attributed arity IAE instead.
STUB_ROWS = {"killThread#", "delay#"}

HARNESS_ROWS = (
    ("fork", "fork#", 1, 1),
    ("fork", "forkOn#", 2, 1),
    ("thread", "myThreadId#", 0, 1),
    ("thread", "threadStatus#", 1, 3),
    ("thread", "killThread#", 2, 0),
    ("thread", "labelThread#", 2, 0),
    ("thread", "threadLabel#", 1, 2),
    ("thread", "isCurrentThreadBound#", 0, 1),
    ("delay", "delay#", 1, 0),
    ("spark", "par#", 1, 1),
    ("spark", "spark#", 1, 1),
    ("spark", "getSpark#", 0, 2),
    ("spark", "numSparks#", 0, 1),
)

HARNESS_JAVA = r"""
import ghcjvm.compiler.DelayFamily;
import ghcjvm.compiler.ForkFamily;
import ghcjvm.compiler.Primops;
import ghcjvm.compiler.SparkFamily;
import ghcjvm.compiler.ThreadFamily;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

public final class W186ThreadSparkProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w186-thread-spark: " + name);
    } else {
      System.out.println("FAIL w186-thread-spark: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  record Row(String fam, String op, int args, int results) {}

  static final List<Row> ROWS = List.of(
      new Row("fork", "fork#", 1, 1),
      new Row("fork", "forkOn#", 2, 1),
      new Row("thread", "myThreadId#", 0, 1),
      new Row("thread", "threadStatus#", 1, 3),
      new Row("thread", "killThread#", 2, 0),
      new Row("thread", "labelThread#", 2, 0),
      new Row("thread", "threadLabel#", 1, 2),
      new Row("thread", "isCurrentThreadBound#", 0, 1),
      new Row("delay", "delay#", 1, 0),
      new Row("spark", "par#", 1, 1),
      new Row("spark", "spark#", 1, 1),
      new Row("spark", "getSpark#", 0, 2),
      new Row("spark", "numSparks#", 0, 1));

  static Primops.Emitter emitterOf(Row row) {
    Primops.Emitter e = switch (row.fam()) {
      case "fork" -> new ForkFamily().emitters().get(row.op());
      case "thread" -> new ThreadFamily().emitters().get(row.op());
      case "delay" -> new DelayFamily().emitters().get(row.op());
      default -> new SparkFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new IllegalStateException("missing emitter: " + row.op());
    }
    return e;
  }

  static boolean isStub(Row row) {
    return row.op().equals("killThread#") || row.op().equals("delay#");
  }

  static int[] slots(int n) {
    int[] s = new int[n];
    for (int i = 0; i < n; i++) {
      s[i] = i;
    }
    return s;
  }

  static String attempt(Primops.Emitter e, int args, int results) {
    try {
      ClassDesc cd = ClassDesc.of("w186.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, slots(args), slots(results));
            cb.return_();
          }));
      return "no-throw";
    } catch (IllegalArgumentException expected) {
      return "IAE:" + expected.getMessage();
    } catch (IllegalStateException refusing) {
      return "ISE:" + refusing.getMessage();
    } catch (Throwable t) {
      return t.getClass().getName() + ":" + t.getMessage();
    }
  }

  static void regressionArity(Row row) {
    Primops.Emitter e = emitterOf(row);
    List<int[]> shapes = new ArrayList<>();
    if (row.args() > 0) {
      shapes.add(new int[] {row.args() - 1, row.results()});
    }
    shapes.add(new int[] {row.args() + 1, row.results()});
    if (row.results() > 0) {
      shapes.add(new int[] {row.args(), row.results() - 1});
    }
    shapes.add(new int[] {row.args(), row.results() + 1});
    for (int[] shape : shapes) {
      String verdict = attempt(e, shape[0], shape[1]);
      String leg = "regression arity-refusal " + row.op()
          + " (" + shape[0] + "," + shape[1] + ")";
      boolean ok = verdict.startsWith("IAE:") && verdict.contains(row.op())
          && verdict.contains("arity");
      check(ok, leg, "saw " + verdict + " want op-naming arity IAE");
    }
  }

  static void positiveEmit(Row row) {
    Primops.Emitter e = emitterOf(row);
    String verdict = attempt(e, row.args(), row.results());
    if (isStub(row)) {
      boolean ok = verdict.startsWith("ISE:")
          && verdict.contains("must be emitted by Codegen");
      check(ok, "positive stub-refusal " + row.op(), "saw " + verdict);
    } else {
      check("no-throw".equals(verdict), "positive emit " + row.op(),
          "saw " + verdict);
    }
  }

  static void negativeEmpty(Row row) {
    if (row.args() == 0 && row.results() == 0) {
      return;
    }
    Primops.Emitter e = emitterOf(row);
    String verdict = attempt(e, 0, 0);
    boolean ok = verdict.startsWith("IAE:") && verdict.contains(row.op())
        && verdict.contains("arity");
    check(ok, "negative empty-slots " + row.op(), "saw " + verdict);
  }

  public static void main(String[] args) {
    for (Row row : ROWS) {
      regressionArity(row);
    }
    for (Row row : ROWS) {
      positiveEmit(row);
    }
    for (Row row : ROWS) {
      negativeEmpty(row);
    }
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
"""


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _java() -> str:
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        return found
    # Nix-store fallback (same layout the repo pins via nix develop).
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Build compiler, compile the scratch probe, run it; cache stdout."""
    if "out" in _HARNESS_OUT:
        return _HARNESS_OUT["out"]
    java = _java()
    build_root = ROOT / ".build"
    for mod in ("rts", "compiler"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    # Rebuild through the repo fast path so the probe exercises the fix.
    proc = subprocess.run(
        ["python3", "scripts/jvm_module_build_fast.py", "compiler"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "jvm_module_build_fast.py compiler rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w186-thread-spark-"))
    (tmp / "W186ThreadSparkProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W186ThreadSparkProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "W186ThreadSparkProbe"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d stdout=%s stderr=%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _HARNESS_OUT["out"] = out
    return out


_CHECK_OUT: dict[str, str] = {}


def _run_check(cls: str, *args: str) -> str:
    """Run one repo compiler check; the triad never weakens its assertions."""
    key = cls + "\x00" + "\x00".join(args)
    if key in _CHECK_OUT:
        return _CHECK_OUT[key]
    java = _java()
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "validator",
                            "compiler", "compiler-test"))
    for mod in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, cls, *args],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (cls, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _CHECK_OUT[key] = out
    return out


def _malformed_shapes(args: int, results: int) -> list[tuple[int, int]]:
    """One-dimension-off slot shapes (mirrors the probe's regression legs)."""
    shapes = [(args + 1, results), (args, results + 1)]
    if args > 0:
        shapes.append((args - 1, results))
    if results > 0:
        shapes.append((args, results - 1))
    return shapes


class ThreadSparkGuardFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every fork/thread/delay row is arity-guarded; spark stays pinned."""
        for family, rows in ((FORK_FAMILY, FORK_ROWS),
                             (THREAD_FAMILY, THREAD_ROWS),
                             (DELAY_FAMILY, DELAY_ROWS),
                             (SPARK_FAMILY, SPARK_ROWS)):
            text = family.read_text(encoding="utf-8")
            self.assertIn("refuseArity", text, "no guard builder: " + str(family))
            self.assertIn("checked(String op", text, "no guard: " + str(family))
            for op, (want_args, want_results) in rows.items():
                needle = 'checked("%s", %d, %d,' % (op, want_args, want_results)
                self.assertIn(needle, text, "unguarded row: " + op)
            # Cold builder keeps string assembly out of hot paths/checked
            # helpers: .concat chains, never + inside the refusal builder.
            m = re.search(r"private static IllegalArgumentException refuseArity"
                          r"\(.*?\{.*?\n  \}", text, re.DOTALL)
            self.assertIsNotNone(m, "refuseArity builder missing: " + str(family))
            self.assertNotIn("+", m.group(0).split("return ")[1],
                             "hot-path string concat: " + str(family))

    def test_blocking_handler_token_arity_pins(self) -> None:
        """The blocking handlers keep their logical token-arity gates."""
        delay = DELAY_FAMILY.read_text(encoding="utf-8")
        self.assertIn("if (args.size() != 2)", delay)
        self.assertIn('"delay# expects Int# and State# arguments"', delay)
        thread = THREAD_FAMILY.read_text(encoding="utf-8")
        self.assertIn("if (args.size() != 3)", thread)
        self.assertIn('"killThread# expects ThreadId#, exception, and State# arguments"',
                      thread)


class ThreadSparkRegression(unittest.TestCase):
    def test_malformed_slots_refuse_with_arity(self) -> None:
        """Regression: truncated/surplus slots fail closed naming op+arity."""
        out = _harness_out()
        for _, op, args, results in HARNESS_ROWS:
            for shape in _malformed_shapes(args, results):
                leg = ("ok w186-thread-spark: regression arity-refusal %s (%d,%d)"
                       % (op, shape[0], shape[1]))
                self.assertIn(leg, out,
                              "regression leg failed for %s %s:\n%s"
                              % (op, shape, out[-3000:]))
        self.assertIn("ALL OK", out)


class ThreadSparkPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_suites_stay_green(self) -> None:
        """Positive (+): exact slots emit; blocking stubs refuse; suites pass."""
        out = _harness_out()
        for _, op, _, _ in HARNESS_ROWS:
            if op in STUB_ROWS:
                self.assertIn(
                    "ok w186-thread-spark: positive stub-refusal " + op, out,
                    "stub leg failed for " + op)
            else:
                self.assertIn("ok w186-thread-spark: positive emit " + op,
                              out, "positive emit failed for " + op)
        self.assertIn("ALL OK", out)
        # The repo emit/run legs for the touched rows stay green.
        fork = _run_check("ghcjvm.compiler.ForkEmitCheck")
        self.assertIn("fork-emit-check PASS 12", fork)
        thread = _run_check("ghcjvm.compiler.ThreadEmitCheck")
        self.assertIn("thread-emit-checks 91", thread)
        self.assertIn("ok emission-status-once", thread)
        self.assertIn("ok emission-forFiber-once", thread)
        delay = _run_check("ghcjvm.compiler.DelayEmitCheck", "family")
        self.assertIn("delayemit-checks 31", delay)
        spark = _run_check("ghcjvm.compiler.SparkEmitCheck", "family")
        self.assertIn("spark-emit-check PASS 57", spark)
        registered = _run_check("ghcjvm.compiler.SparkEmitCheck", "registered")
        self.assertIn("spark-emit-registered PASS 7", registered)


class ThreadSparkNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): empty banks and handler/admission refusals hold."""
        out = _harness_out()
        for _, op, args, results in HARNESS_ROWS:
            if args == 0 and results == 0:
                continue
            self.assertIn("ok w186-thread-spark: negative empty-slots " + op,
                          out, "negative leg missing: " + op)
        delay = _run_check("ghcjvm.compiler.DelayEmitCheck", "family")
        for leg in ("ok ordinary-emitter-refusal",
                    "ok arity-one",
                    "ok arity-three",
                    "ok us-ref-lane"):
            self.assertIn(leg, delay, "delay refusal leg missing: " + leg)
        thread = _run_check("ghcjvm.compiler.ThreadEmitCheck")
        for leg in ("ok threadStatus-zero-args",
                    "ok threadStatus-surplus-args",
                    "ok threadStatus-missing-state",
                    "ok threadStatus-short-results",
                    "ok myThreadId-surplus-args",
                    "ok myThreadId-short-results"):
            self.assertIn(leg, thread, "thread refusal leg missing: " + leg)


if __name__ == "__main__":
    unittest.main()

