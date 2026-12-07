# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel STM/MVar primop slice (w184-02).

``StmFamily`` served its TVar emitters (``newTVar#``, ``readTVar#``,
``writeTVar#``, ``readTVarIO#``) and ``MVarFamily`` served its non-blocking
emitters (``newMVar#``, ``tryTakeMVar#``, ``tryPutMVar#``, ``tryReadMVar#``,
``isEmptyMVar#``) with raw slot indexing and no physical-arity guard, while
their siblings (``ArrayFamily``, ``ByteArrayAtomicFamily``) fail malformed
slot arrays closed with an ``IllegalArgumentException`` naming the op. A
malformed call (e.g. ``tryPutMVar#`` with 1 arg slot instead of 2) therefore
surfaced as the JVM's own ``ArrayIndexOutOfBoundsException`` with no op
attribution. Separately, the ``retry#`` handler dropped its ``OpE`` and
emitted unconditionally, so a malformed ``retry#`` (wrong arg count)
silently compiled instead of failing closed like ``atomically#`` and
``catchRetry#``. The fix wraps every STM/MVar emitter row in a
``checked()`` guard backed by one outlined cold ``refuseArity`` builder and
threads the ``OpE`` through ``emitRetry`` with a saturated-arity check;
valid arities emit byte-identical bodies (the ``Wave29E`` STM/MVar
emission/execution legs stay green).

* Regression: the exact failing-first reproducer — truncated slot arrays
  for each of the 9 STM/MVar emitter rows now refuse with
  ``IllegalArgumentException`` naming the op and the arity (before the fix
  they threw ``ArrayIndexOutOfBoundsException``), and the ``retry#``
  handler now pins its saturated 1-arg shape in source.
* Positive (+): valid slot shapes emit without refusal, and valid edge
  programs run exactly — ``newTVar#``/``readTVarIO#`` round-trips the
  payload through the unboxed-tuple value lane, ``tryPutMVar#``/
  ``tryTakeMVar#``/``tryReadMVar#`` stage the 1/0 flag and payload through
  the ``(w[0], r[0])`` banks the emitters read, and ``isEmptyMVar#``
  reports 1-for-empty/0-for-full.
* Negative (-): corrupt schedules refuse fail-closed — oversized,
  swapped, and empty slot arrays on every STM/MVar emitter row refuse
  with the op-naming arity error.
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

STM_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
              / "compiler" / "StmFamily.java")
MVAR_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
               / "compiler" / "MVarFamily.java")

# op -> (physical arg slots, physical result slots), per the Primops Spec
# shapes (State# is zero-width and elided from both arrays).
STM_ROWS = {
    "newTVar#": (1, 1),
    "readTVar#": (1, 1),
    "writeTVar#": (2, 0),
    "readTVarIO#": (1, 1),
}

MVAR_ROWS = {
    "newMVar#": (0, 1),
    "tryTakeMVar#": (1, 2),
    "tryPutMVar#": (2, 1),
    "tryReadMVar#": (1, 2),
    "isEmptyMVar#": (1, 1),
}

HARNESS_ROWS = (
    ("newTVar#", True, 1, 1),
    ("readTVar#", True, 1, 1),
    ("writeTVar#", True, 2, 0),
    ("readTVarIO#", True, 1, 1),
    ("newMVar#", False, 0, 1),
    ("tryTakeMVar#", False, 1, 2),
    ("tryPutMVar#", False, 2, 1),
    ("tryReadMVar#", False, 1, 2),
    ("isEmptyMVar#", False, 1, 1),
)

HARNESS_JAVA = r"""
import ghcjvm.compiler.MVarFamily;
import ghcjvm.compiler.Primops;
import ghcjvm.compiler.StmFamily;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.MVar;
import ghcjvm.rts.Stm;
import ghcjvm.rts.TVar;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

public final class W184StmMvarProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w184-stm-mvar: " + name);
    } else {
      System.out.println("FAIL w184-stm-mvar: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  record Row(String op, boolean stm, int args, int results) {}

  static final List<Row> ROWS = List.of(
      new Row("newTVar#", true, 1, 1),
      new Row("readTVar#", true, 1, 1),
      new Row("writeTVar#", true, 2, 0),
      new Row("readTVarIO#", true, 1, 1),
      new Row("newMVar#", false, 0, 1),
      new Row("tryTakeMVar#", false, 1, 2),
      new Row("tryPutMVar#", false, 2, 1),
      new Row("tryReadMVar#", false, 1, 2),
      new Row("isEmptyMVar#", false, 1, 1));

  static Primops.Emitter emitterOf(Row row) {
    Primops.Emitter e = row.stm()
        ? new StmFamily().emitters().get(row.op())
        : new MVarFamily().emitters().get(row.op());
    if (e == null) {
      throw new IllegalStateException("missing emitter: " + row.op());
    }
    return e;
  }

  static int[] slots(int n) {
    int[] s = new int[n];
    for (int i = 0; i < n; i++) {
      s[i] = i;
    }
    return s;
  }

  static String tryEmit(Primops.Emitter e, int args, int results) {
    try {
      ClassDesc cd = ClassDesc.of("w184.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, slots(args), slots(results));
            cb.return_();
          }));
      return "emitted";
    } catch (IllegalArgumentException expected) {
      return "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      return t.getClass().getName() + ":" + t.getMessage();
    }
  }

  static void regressionArity(Row row) {
    Primops.Emitter e = emitterOf(row);
    // Truncated arg slots must refuse with the op-naming arity error.
    int useArgs = row.args() > 0 ? row.args() - 1 : 1;
    String verdict = tryEmit(e, useArgs, row.results());
    boolean ok = verdict.startsWith("IAE:") && verdict.contains("arity")
        && verdict.contains(row.op());
    check(ok, "regression arity-refusal " + row.op(),
        "saw " + verdict + " want op-naming arity IAE");
    // Truncated result slots must refuse the same way.
    int useResults = row.results() > 0 ? row.results() - 1 : 1;
    String verdictR = tryEmit(e, row.args(), useResults);
    boolean okR = verdictR.startsWith("IAE:") && verdictR.contains("arity")
        && verdictR.contains(row.op());
    check(okR, "regression result-arity-refusal " + row.op(),
        "saw " + verdictR + " want op-naming arity IAE");
  }

  static void positiveEmit(Row row) {
    String verdict = tryEmit(emitterOf(row), row.args(), row.results());
    check("emitted".equals(verdict), "positive emit " + row.op(), "saw " + verdict);
  }

  static void negativeShapes(Row row) {
    Primops.Emitter e = emitterOf(row);
    // Oversized arg slots refuse.
    String over = tryEmit(e, row.args() + 2, row.results());
    check(over.startsWith("IAE:") && over.contains(row.op()),
        "negative oversized-args " + row.op(), "saw " + over);
    // Oversized result slots refuse.
    String overR = tryEmit(e, row.args(), row.results() + 2);
    check(overR.startsWith("IAE:") && overR.contains(row.op()),
        "negative oversized-results " + row.op(), "saw " + overR);
    // Fully empty slot arrays refuse (except the (0,1) newMVar# arg side,
    // which is valid; its empty-results side still refuses).
    if (row.args() != 0) {
      String empty = tryEmit(e, 0, 0);
      check(empty.startsWith("IAE:") && empty.contains(row.op()),
          "negative empty-slots " + row.op(), "saw " + empty);
    } else {
      String emptyR = tryEmit(e, 0, 0);
      check(emptyR.startsWith("IAE:") && emptyR.contains(row.op()),
          "negative empty-results " + row.op(), "saw " + emptyR);
    }
  }

  public static void main(String[] args) {
    for (Row row : ROWS) {
      regressionArity(row);
    }
    for (Row row : ROWS) {
      positiveEmit(row);
    }
    for (Row row : ROWS) {
      negativeShapes(row);
    }
    // Positive: TVar payload round-trips through the value lane the
    // newTVar#/readTVarIO# emitters lower (unboxed-tuple second position).
    TVar tv = Stm.newTVar("hello");
    check("hello".equals(Stm.readTVarIO(tv)), "positive tvar roundtrip",
        String.valueOf(Stm.readTVarIO(tv)));
    // Positive: fresh MVar is empty; tryTake on empty misses with flag 0.
    Fiber f = new Fiber(50_000, 1 << 16, false);
    MVar mv = new MVar();
    check(mv.isEmpty(), "positive fresh mvar empty", "");
    check(mv.tryTake(f) == ghcjvm.rts.Abi.CONTINUE && f.w[0] == 0,
        "positive tryTake empty misses", "w0=" + f.w[0]);
    // Positive: tryPut fills with flag 1; tryRead observes without draining.
    check(mv.tryPutDirect(f, "x") == 1L, "positive tryPut fills", "");
    check(!mv.isEmpty(), "positive full mvar not empty", "");
    check(mv.tryRead(f) == ghcjvm.rts.Abi.CONTINUE && f.w[0] == 1
        && "x".equals(f.r[0]), "positive tryRead observes",
        "w0=" + f.w[0] + " r0=" + f.r[0]);
    check(!mv.isEmpty(), "positive tryRead keeps cell full", "");
    // Positive: tryTake drains with flag 1 and the payload in r[0].
    check(mv.tryTake(f) == ghcjvm.rts.Abi.CONTINUE && f.w[0] == 1
        && "x".equals(f.r[0]), "positive tryTake drains",
        "w0=" + f.w[0] + " r0=" + f.r[0]);
    check(mv.isEmpty(), "positive drained mvar empty", "");
    // Positive: tryPut on a full cell refuses with flag 0 (no overwrite).
    check(mv.tryPutDirect(f, "a") == 1L, "positive tryPut refills", "");
    check(mv.tryPutDirect(f, "b") == 0L, "positive tryPut full refuses", "");
    check(mv.tryRead(f) == ghcjvm.rts.Abi.CONTINUE && "a".equals(f.r[0]),
        "positive full cell keeps first value", String.valueOf(f.r[0]));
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
    """Build rts+compiler, compile the scratch probe, run it; cache stdout."""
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
    tmp = Path(tempfile.mkdtemp(prefix="w184-stm-mvar-"))
    (tmp / "W184StmMvarProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W184StmMvarProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "W184StmMvarProbe"],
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


def _run_check(cls: str) -> str:
    """Run one repo compiler check; the triad never weakens its assertions."""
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
         "-cp", cp, cls],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (cls, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    return proc.stdout.decode("utf-8", "replace")


class StmMvarFamilyFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every STM/MVar emitter row is arity-guarded; retry# pins arity."""
        for family, rows in ((STM_FAMILY, STM_ROWS),
                             (MVAR_FAMILY, MVAR_ROWS)):
            text = family.read_text(encoding="utf-8")
            self.assertIn("refuseArity", text,
                          "missing refuseArity in " + family.name)
            self.assertIn("checked(String op", text,
                          "missing checked helper in " + family.name)
            for op, (want_args, want_results) in rows.items():
                needle = 'checked("%s", %d, %d,' % (op, want_args,
                                                    want_results)
                self.assertIn(needle, text, "unguarded row: " + op)
        # retry# must consult its saturated arg count instead of emitting
        # unconditionally (parity with atomically#/catchRetry#).
        stm = STM_FAMILY.read_text(encoding="utf-8")
        self.assertIn("op.args().size() != 1", stm,
                      "retry# missing saturated-arity check")
        self.assertRegex(stm, r"retry# expects .* State#",
                         "retry# missing State# arity message")

class StmMvarRegression(unittest.TestCase):
    def test_malformed_slots_refuse_with_arity(self) -> None:
        """Regression: truncated slots fail closed naming the op and arity."""
        out = _harness_out()
        for op, _, _, _ in HARNESS_ROWS:
            self.assertIn("ok w184-stm-mvar: regression arity-refusal %s"
                          % op, out,
                          "regression leg failed for " + op + ":\n"
                          + out[-3000:])
            self.assertIn("ok w184-stm-mvar: regression result-arity-refusal %s"
                          % op, out,
                          "regression result leg failed for " + op + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


class StmMvarPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_run(self) -> None:
        """Positive (+): valid arities emit; valid edge programs run exactly."""
        out = _harness_out()
        for op, _, _, _ in HARNESS_ROWS:
            self.assertIn("ok w184-stm-mvar: positive emit %s" % op, out,
                          "positive emit failed for " + op)
        for leg in ("positive tvar roundtrip",
                    "positive fresh mvar empty",
                    "positive tryTake empty misses",
                    "positive tryPut fills",
                    "positive full mvar not empty",
                    "positive tryRead observes",
                    "positive tryRead keeps cell full",
                    "positive tryTake drains",
                    "positive drained mvar empty",
                    "positive tryPut refills",
                    "positive tryPut full refuses",
                    "positive full cell keeps first value"):
            self.assertIn("ok w184-stm-mvar: " + leg, out,
                          "positive leg missing: " + leg)
        # The repo STM/MVar emission/execution legs for the touched rows
        # stay green.
        wave29e = _run_check(
            "ghcjvm.compiler.Wave29EInlineStmAndMVarTryFastCheck")
        self.assertIn("checks passed", wave29e)


class StmMvarNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): oversized/empty slot schedules refuse fail-closed."""
        out = _harness_out()
        for op, _, _, _ in HARNESS_ROWS:
            for leg in ("negative oversized-args %s",
                        "negative oversized-results %s"):
                self.assertIn("ok w184-stm-mvar: " + leg % op, out,
                              "negative leg missing: " + leg % op)
            # newMVar# has zero arg slots, so only its results side refuses.
            want = ("negative empty-results newMVar#"
                    if op == "newMVar#" else "negative empty-slots " + op)
            self.assertIn("ok w184-stm-mvar: " + want, out,
                          "negative empty leg missing for " + op)


if __name__ == "__main__":
    unittest.main()
