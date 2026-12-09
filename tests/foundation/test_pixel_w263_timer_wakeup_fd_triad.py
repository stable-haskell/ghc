#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w263 $pure parity for timer/wakeup fd setters.

Live Pixel failure (``pixel-out/temurin-jar/junit.xml``, ``T12852``):
``TimerManager.cleanup1`` / ``TimerManager.$wloop`` refuse
``setIOManagerWakeupFd`` and ``Event.Thread.ensureIOManagerIsRunning``
refuses ``setTimerManagerControlFd``. Both are the exact pinned
``foreign ccall unsafe static`` shapes ``(int32, void#) -> []``
(``CInt -> IO ()`` in ``GHC.Internal.Event.TimerManager`` /
``GHC.Internal.Event.Thread``).

Diagnosis: ``Admission`` (``timerManagerControlFd`` /
``ioManagerWakeupFd`` via ``voidInt32Foreign``), eager ``Codegen``
(``emitTimerManagerControlFd`` / ``emitIOManagerWakeupFd`` into
``PosixFdOps`` long legs) and ``JvmDirectWorkerLowering``
(``isW259TimerControlFdOp`` / ``isW259IoWakeupFdOp`` into the same legs)
already admit and lower the exact shapes. The ``$pure`` worker
(``PureWorkerLowering``) did not: ``voidForeignKind`` admitted only
``__hscore_set_errno`` and (W261) ``setIOManagerControlFd``, and the
emitter ``multiKase`` / ``kase`` void-foreign dispatch named only
``freeHaskellFunPtr`` / ``__hscore_set_errno`` -- so a ``$pure`` worker
containing either setter stayed refused instead of sequencing the
record-only publish. In ``JvmDirectWorkerLowering`` the two labels were
also absent from ``DEDICATED_FOREIGN_LABELS``, leaving them eligible
for the generic user-FFI indy path instead of their dedicated legs.

Fix (owned paths only): ``PureWorkerLowering`` admits both labels in
``voidForeignKind`` (exact Admission shape, every other conv/safety/
target/function-flag/arity/result/lane axis refused), sequences them
through a void ``(##)`` multi case into the same ``PosixFdOps``
``(long) -> void`` legs the eager and ``$jvmDirect`` paths call
(``EventManagerStore`` carries the twin record-only ``(int)`` cells,
exercised below), and the emitter dispatch routes every
``voidForeignKind`` label (including the W261 control fd). The two
labels join ``JvmDirectWorkerLowering.DEDICATED_FOREIGN_LABELS``.

Triad mapping:

* regression: the new Pure markers and the direct dedicated-set line
  are present now and absent at the pre-fix parent; the
  Admission/Codegen/RTS legs mirrored are present at both. The gate
  probe below fails (not just on markers) against pre-fix classes:
  ``voidForeignKind`` returns null for both setters.
* positive (+): gate probe admits the exact shapes in both strict
  lowerings (fd var, numeric ``int32`` literal, rubbish token,
  void-multi sequencing); runtime probe publishes/readbacks
  ``-1``/``0``/``7`` through ``PosixFdOps`` and the
  ``EventManagerStore`` twins.
* negative (-): one-axis mutants (conv/safety/target/function-flag/
  arity/result/token/operand-lane/cross-label) refuse every gate;
  out-of-int32 runtime publishes refuse loudly with no store.

Portability: probes compile scratch sources (tempdir, never committed)
with ``cached_javac`` against the built ``.build/jvm`` classes and run
on the build JVM with no network and no Haskell compilation. No lock
is held around the unittest run itself (the build lock belongs to
``make`` only).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
SELF = Path(__file__).resolve()
COMP_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
PURE = COMP_SRC / "PureWorkerLowering.java"
DIRECT = COMP_SRC / "JvmDirectWorkerLowering.java"
ADMISSION = COMP_SRC / "Admission.java"
CODEGEN = COMP_SRC / "Codegen.java"
FDOPS = RTS_SRC / "PosixFdOps.java"
EVTSTORE = RTS_SRC / "EventManagerStore.java"

# New-per-fix markers: (path, marker). Present now, absent pre-fix.
NEW_MARKERS: tuple[tuple[Path, str], ...] = (
    (PURE, "TIMER_MANAGER_CONTROL_FD_LABEL"),
    (PURE, "IO_MANAGER_WAKEUP_FD_LABEL"),
    (PURE, "CD_PURE_FDOPS"),
    (PURE, "MT_PURE_SET_TIMER_CONTROL_FD"),
    (PURE, "MT_PURE_SET_IO_WAKEUP_FD"),
    (PURE, "W263"),
    (DIRECT, "Admission.TIMER_MANAGER_CONTROL_FD_LABEL, Admission.IO_MANAGER_WAKEUP_FD_LABEL"),
)

# Mirrored-leg markers: present now AND at the pre-fix base.
KEPT_MARKERS: tuple[tuple[Path, str], ...] = (
    (ADMISSION, "boolean timerManagerControlFd(OpE op)"),
    (ADMISSION, "boolean ioManagerWakeupFd(OpE op)"),
    (CODEGEN, "emitTimerManagerControlFd"),
    (CODEGEN, "emitIOManagerWakeupFd"),
    (DIRECT, "isW259TimerControlFdOp"),
    (DIRECT, "isW259IoWakeupFdOp"),
    (FDOPS, "public static void setTimerManagerControlFd(long fd)"),
    (FDOPS, "public static void setIOManagerWakeupFd(long fd)"),
    (EVTSTORE, "public static void setTimerManagerControlFd(int fd)"),
    (EVTSTORE, "public static void setIOManagerWakeupFd(int fd)"),
    (PURE, "voidForeignKind"),
)

POSITIVE_LEGS: tuple[str, ...] = (
    "gate-pure-timer-void",
    "gate-pure-timer-multi",
    "gate-pure-timer-lit",
    "gate-pure-wakeup-void",
    "gate-pure-wakeup-multi",
    "gate-direct-timer-void",
    "gate-direct-wakeup-void",
    "gate-direct-dedicated",
    "run-timer-record",
    "run-timer-minus1",
    "run-wakeup-record",
    "run-wakeup-minus1",
    "run-evtstore-timer",
    "run-evtstore-wakeup",
)

NEGATIVE_LEGS: tuple[str, ...] = (
    "neg-gate-conv",
    "neg-gate-safety",
    "neg-gate-target",
    "neg-gate-function",
    "neg-gate-arity",
    "neg-gate-result",
    "neg-gate-token",
    "neg-gate-operand",
    "neg-gate-label",
    "run-timer-wide-refused",
    "run-wakeup-wide-refused",
)

GATE_PROBE_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Function;

/** w263 gate probe: $pure/$jvmDirect timer/wakeup fd gates, admit/refuse. */
public final class W263GateProbe {
  private W263GateProbe() {}

  static Ident vid(String key, String name) {
    return new Ident(key, "binding", "x", "M", "v", name, "", 0);
  }

  static Arg var(String key, String name) {
    return new VarArg(vid(key, name));
  }

  static Arg voidTok() {
    return new VarArg(new Ident("v-void", "binding", "x",
        "GHC.Internal.Prim", "v", "void#", "", 0));
  }

  static Arg rubbishTok() {
    return new LitArg(new Lit("rubbish", null, null, null, null, null, null, null));
  }

  static Arg numLit(String type, String value) {
    return new LitArg(new Lit("number", type, value, null, null, null, null, null));
  }

  static Op foreignOp(String label, String conv, String safety,
      String target, Boolean isFunction) {
    return new Op("foreign", label, null, conv, safety, target, isFunction);
  }

  static OpE op(String label, List<Arg> args, List<Rep> results) {
    return new OpE(foreignOp(label, "ccall", "unsafe", "static", Boolean.TRUE),
        args, results, null);
  }

  static CaseE voidCase(OpE scrut) {
    Ident hash = new Ident("k-hashhash", "data", "", "", "", "(##)", "", 0);
    LitE body = new LitE(new Lit("number", "int", "1", null, null, null, null, null));
    return new CaseE(scrut, null, new AltType("multi", 0, null, null),
        List.of(new Alt("data", hash, null, List.of(), body)));
  }

  static Map<String, Rep> scope() {
    Map<String, Rep> scope = new HashMap<>();
    scope.put("v-void", Rep.VOID);
    scope.put("v-fd", Rep.INT32);
    scope.put("v-name", Rep.ADDR);
    scope.put("v-w64", Rep.WORD64);
    return scope;
  }

  static Rep laneOf(Arg a, Map<String, Rep> scope) {
    if (a instanceof VarArg va) {
      if ("void#".equals(va.id().name())) {
        return Rep.VOID;
      }
      return scope.get(va.id().key());
    }
    if (a instanceof LitArg la && la.lit() != null) {
      Lit l = la.lit();
      if ("number".equals(l.kind())) {
        try {
          return Rep.scalarNamed(l.type());
        } catch (IllegalArgumentException unknown) {
          return null;
        }
      }
      if ("rubbish".equals(l.kind())) {
        return Rep.VOID;
      }
      if ("string".equals(l.kind()) || "null-addr".equals(l.kind())
          || "label".equals(l.kind())) {
        return Rep.ADDR;
      }
    }
    return null;
  }

  static void admit(boolean ok, String leg) {
    if (ok) {
      System.out.println("RUN " + leg + " ok admitted");
      return;
    }
    System.out.println("RUN " + leg + " FAIL refused-exact-shape");
    throw new AssertionError(leg + ": exact shape refused");
  }

  static void admitKind(String kind, String want, String leg) {
    if (want.equals(kind)) {
      System.out.println("RUN " + leg + " ok admitted");
      return;
    }
    System.out.println("RUN " + leg + " FAIL kind=" + kind);
    throw new AssertionError(leg + ": want " + want + " got " + kind);
  }

  static void refuse(boolean admitted, String leg, String detail) {
    if (!admitted) {
      System.out.println("RUN " + leg + " ok " + detail);
      return;
    }
    System.out.println("RUN " + leg + " FAIL admitted-mutant");
    throw new AssertionError(leg + ": mutant admitted: " + detail);
  }

  public static void main(String[] argv) {
    Map<String, Rep> scope = scope();
    Function<Arg, Rep> lanes = a -> laneOf(a, scope);
    Arg fd = var("v-fd", "fd");
    Arg name = var("v-name", "name");
    Arg w64 = var("v-w64", "w");

    OpE timer = op("setTimerManagerControlFd", List.of(fd, voidTok()), List.of());
    OpE wakeup = op("setIOManagerWakeupFd", List.of(fd, voidTok()), List.of());

    // Positive: $pure voidForeignKind + void-multi admit the exact shapes.
    admitKind(PureWorkerLowering.voidForeignKind(timer, scope),
        "setTimerManagerControlFd", "gate-pure-timer-void");
    admit(PureWorkerLowering.isVoidForeignMulti(voidCase(timer), scope),
        "gate-pure-timer-multi");
    admitKind(PureWorkerLowering.voidForeignKind(
        op("setTimerManagerControlFd",
            List.of(numLit("int32", "-1"), rubbishTok()), List.of()), scope),
        "setTimerManagerControlFd", "gate-pure-timer-lit");
    admitKind(PureWorkerLowering.voidForeignKind(wakeup, scope),
        "setIOManagerWakeupFd", "gate-pure-wakeup-void");
    admit(PureWorkerLowering.isVoidForeignMulti(voidCase(wakeup), scope),
        "gate-pure-wakeup-multi");

    // Positive: $jvmDirect gates + dedicated set admit the exact shapes.
    admit(JvmDirectWorkerLowering.isW259TimerControlFdOp(timer, lanes),
        "gate-direct-timer-void");
    admit(JvmDirectWorkerLowering.isW259VoidMultiOp(timer, lanes),
        "gate-direct-timer-void");
    admit(JvmDirectWorkerLowering.isW259IoWakeupFdOp(wakeup, lanes),
        "gate-direct-wakeup-void");
    admit(JvmDirectWorkerLowering.isW259VoidMultiOp(wakeup, lanes),
        "gate-direct-wakeup-void");
    admit(JvmDirectWorkerLowering.DEDICATED_FOREIGN_LABELS.contains("setTimerManagerControlFd")
        && JvmDirectWorkerLowering.DEDICATED_FOREIGN_LABELS.contains("setIOManagerWakeupFd"),
        "gate-direct-dedicated");
    System.out.println("W263-GATE-POS-OK");

    // Negative: one-axis mutants refuse every gate in both lowerings.
    OpE capiTimer = new OpE(
        foreignOp("setTimerManagerControlFd", "capi", "unsafe", "static", Boolean.TRUE),
        List.of(fd, voidTok()), List.of(), null);
    refuse(PureWorkerLowering.voidForeignKind(capiTimer, scope) != null,
        "neg-gate-conv", "capi-timer-pure");
    refuse(JvmDirectWorkerLowering.isW259TimerControlFdOp(capiTimer, lanes),
        "neg-gate-conv", "capi-timer-direct");
    OpE safeWakeup = new OpE(
        foreignOp("setIOManagerWakeupFd", "ccall", "safe", "static", Boolean.TRUE),
        List.of(fd, voidTok()), List.of(), null);
    refuse(PureWorkerLowering.voidForeignKind(safeWakeup, scope) != null,
        "neg-gate-safety", "safe-wakeup-pure");
    refuse(JvmDirectWorkerLowering.isW259IoWakeupFdOp(safeWakeup, lanes),
        "neg-gate-safety", "safe-wakeup-direct");
    OpE dynTimer = new OpE(
        foreignOp("setTimerManagerControlFd", "ccall", "unsafe", "dynamic", Boolean.TRUE),
        List.of(fd, voidTok()), List.of(), null);
    refuse(PureWorkerLowering.voidForeignKind(dynTimer, scope) != null,
        "neg-gate-target", "dynamic-timer-pure");
    refuse(JvmDirectWorkerLowering.isW259TimerControlFdOp(dynTimer, lanes),
        "neg-gate-target", "dynamic-timer-direct");
    OpE noFnWakeup = new OpE(
        foreignOp("setIOManagerWakeupFd", "ccall", "unsafe", "static", Boolean.FALSE),
        List.of(fd, voidTok()), List.of(), null);
    refuse(PureWorkerLowering.voidForeignKind(noFnWakeup, scope) != null,
        "neg-gate-function", "nonfunction-wakeup-pure");
    refuse(JvmDirectWorkerLowering.isW259IoWakeupFdOp(noFnWakeup, lanes),
        "neg-gate-function", "nonfunction-wakeup-direct");
    refuse(PureWorkerLowering.voidForeignKind(
        op("setTimerManagerControlFd", List.of(fd), List.of()), scope) != null,
        "neg-gate-arity", "timer-arity-1-pure");
    refuse(JvmDirectWorkerLowering.isW259TimerControlFdOp(
        op("setTimerManagerControlFd", List.of(fd, voidTok(), voidTok()), List.of()), lanes),
        "neg-gate-arity", "timer-arity-3-direct");
    refuse(PureWorkerLowering.voidForeignKind(
        op("setIOManagerWakeupFd", List.of(fd, voidTok(), voidTok()), List.of()), scope) != null,
        "neg-gate-arity", "wakeup-arity-3-pure");
    refuse(JvmDirectWorkerLowering.isW259IoWakeupFdOp(
        op("setIOManagerWakeupFd", List.of(), List.of()), lanes),
        "neg-gate-arity", "wakeup-arity-0-direct");
    refuse(PureWorkerLowering.voidForeignKind(
        op("setTimerManagerControlFd", List.of(fd, voidTok()), List.of(Rep.INT32)), scope) != null,
        "neg-gate-result", "timer-int32-pure");
    refuse(JvmDirectWorkerLowering.isW259IoWakeupFdOp(
        op("setIOManagerWakeupFd", List.of(fd, voidTok()), List.of(Rep.INT32)), lanes),
        "neg-gate-result", "wakeup-int32-direct");
    refuse(PureWorkerLowering.voidForeignKind(
        op("setTimerManagerControlFd", List.of(fd, name), List.of()), scope) != null,
        "neg-gate-token", "timer-addr-token-pure");
    refuse(JvmDirectWorkerLowering.isW259IoWakeupFdOp(
        op("setIOManagerWakeupFd", List.of(fd, fd), List.of()), lanes),
        "neg-gate-token", "wakeup-int32-token-direct");
    refuse(PureWorkerLowering.voidForeignKind(
        op("setTimerManagerControlFd", List.of(w64, voidTok()), List.of()), scope) != null,
        "neg-gate-operand", "timer-word64-fd-pure");
    refuse(JvmDirectWorkerLowering.isW259IoWakeupFdOp(
        op("setIOManagerWakeupFd", List.of(name, voidTok()), List.of()), lanes),
        "neg-gate-operand", "wakeup-addr-fd-direct");
    refuse(PureWorkerLowering.voidForeignKind(
        op("setIOManagerWakeupFd", List.of(numLit("word64", "7"), voidTok()), List.of()), scope) != null,
        "neg-gate-operand", "wakeup-word64-lit-pure");
    // Cross-label confusion never admits: each label pins its own cell.
    refuse(JvmDirectWorkerLowering.isW259TimerControlFdOp(wakeup, lanes),
        "neg-gate-label", "wakeup-as-timer-direct");
    refuse(JvmDirectWorkerLowering.isW259IoWakeupFdOp(timer, lanes),
        "neg-gate-label", "timer-as-wakeup-direct");
    admitKind(PureWorkerLowering.voidForeignKind(wakeup, scope),
        "setIOManagerWakeupFd", "gate-pure-wakeup-void");
    System.out.println("W263-GATE-NEG-OK");
  }
}
"""

RUN_PROBE_JAVA = r"""
package ghcjvm.rts;

/** w263 run probe: the exact RTS legs the timer/wakeup setters call. */
public final class W263RunProbe {
  private static int failures = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("RUN " + name + " ok " + detail);
    } else {
      failures++;
      System.out.println("RUN " + name + " FAIL " + detail);
    }
  }

  private static void checkRefused(Runnable r, String leg) {
    try {
      r.run();
      check(leg, false, "no refusal");
    } catch (IllegalStateException e) {
      check(leg, e.getMessage() != null && e.getMessage().contains("REFUSED"),
          String.valueOf(e.getMessage()));
    }
  }

  public static void main(String[] args) {
    // Positive: PosixFdOps registry publish/readback (eager/$jvmDirect/$pure leg).
    PosixFdOps.setTimerManagerControlFd(7L);
    check("run-timer-record", PosixFdOps.getTimerManagerControlFd() == 7, "7");
    PosixFdOps.setTimerManagerControlFd(-1L);
    check("run-timer-minus1", PosixFdOps.getTimerManagerControlFd() == -1, "-1");
    PosixFdOps.setIOManagerWakeupFd(0L);
    check("run-wakeup-record", PosixFdOps.getIOManagerWakeupFd() == 0, "0");
    PosixFdOps.setIOManagerWakeupFd(-1L);
    check("run-wakeup-minus1", PosixFdOps.getIOManagerWakeupFd() == -1, "-1");

    // Positive: EventManagerStore twin record-only cells.
    EventManagerStore.setTimerManagerControlFd(9);
    check("run-evtstore-timer", EventManagerStore.timerManagerControlFd() == 9, "9");
    EventManagerStore.setIOManagerWakeupFd(11);
    check("run-evtstore-wakeup", EventManagerStore.ioManagerWakeupFd() == 11, "11");
    EventManagerStore.setTimerManagerControlFd(-1);
    EventManagerStore.setIOManagerWakeupFd(-1);

    // Negative: out-of-int32 lane values refuse loudly and store nothing.
    PosixFdOps.setTimerManagerControlFd(5L);
    checkRefused(() -> PosixFdOps.setTimerManagerControlFd(1L << 40),
        "run-timer-wide-refused");
    check("run-timer-wide-refused", PosixFdOps.getTimerManagerControlFd() == 5, "kept-5");
    PosixFdOps.setIOManagerWakeupFd(6L);
    checkRefused(() -> PosixFdOps.setIOManagerWakeupFd(-(1L << 40)),
        "run-wakeup-wide-refused");
    check("run-wakeup-wide-refused", PosixFdOps.getIOManagerWakeupFd() == 6, "kept-6");

    if (failures > 0) {
      System.out.println("W263-RUN-FAILURES " + failures);
      System.exit(1);
    }
    System.out.println("W263-RUN-ALL-OK");
  }
}
"""


def _env() -> dict[str, str]:
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY", "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8", errors="replace")


def _git(*argv: str) -> str:
    proc = subprocess.run(
        ["git", *argv], cwd=str(ROOT), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=60, check=False)
    if proc.returncode != 0:
        raise AssertionError("git %s failed: %s"
                             % (" ".join(argv), proc.stderr[-1000:]))
    return proc.stdout


def _parent_rev() -> str:
    """Parent of the commit introducing this file, else HEAD^ (no slow scans)."""
    intro = subprocess.run(
        ["git", "log", "--diff-filter=A", "-n", "1", "--format=%P", "--",
         str(SELF.relative_to(ROOT))],
        cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, text=True, timeout=60, check=False)
    if intro.returncode == 0 and intro.stdout.strip():
        return intro.stdout.strip().split()[0]
    return _git("rev-parse", "HEAD^").strip()


def _built_classes() -> tuple[Path, Path]:
    rts = ROOT / ".build" / "jvm" / "rts"
    comp = ROOT / ".build" / "jvm" / "compiler"
    if not rts.is_dir() or not comp.is_dir():
        raise unittest.SkipTest("built classes unavailable (.build/jvm/...)")
    return (rts, comp)


def _java_bin() -> str:
    home = os.environ.get("JAVA_HOME", "")
    if home and (Path(home) / "bin" / "java").is_file():
        return str(Path(home) / "bin" / "java")
    found = shutil.which("java")
    if not found:
        raise unittest.SkipTest("no java on PATH and no JAVA_HOME")
    return found


def _run_probe(java_src: str, package: str, class_name: str,
               classpath: list[Path]) -> str:
    with tempfile.TemporaryDirectory() as td:
        pkg_dir = Path(td) / Path(*package.split("."))
        pkg_dir.mkdir(parents=True)
        src = pkg_dir / (class_name + ".java")
        src.write_text(java_src, encoding="utf-8")
        classes = cached_javac([src], classpath=classpath)
        cp = os.pathsep.join([str(classes)] + [str(p) for p in classpath])
        proc = subprocess.run(
            [_java_bin(), "-cp", cp, package + "." + class_name],
            env=_env(), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=180, check=False)
        out = proc.stdout + proc.stderr
        if proc.returncode != 0:
            raise AssertionError("probe %s failed rc=%d:\n%s"
                                 % (class_name, proc.returncode, out[-3000:]))
        return proc.stdout


class TestW263TimerWakeupFdTriad(unittest.TestCase):
    # ---- regression: new markers absent at the pre-fix parent ----
    def test_regression_markers_absent_at_parent(self) -> None:
        try:
            rev = _parent_rev()
        except (AssertionError, OSError) as exc:
            raise unittest.SkipTest(f"no parent commit to compare: {exc}") from exc
        for path, marker in NEW_MARKERS:
            rel = str(path.relative_to(ROOT))
            shown = subprocess.run(
                ["git", "show", f"{rev}:{rel}"], cwd=str(ROOT), env=_env(),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=60, check=False)
            if shown.returncode != 0:
                continue  # path itself is new in this fix; nothing to regress
            self.assertNotIn(
                marker, shown.stdout,
                f"marker {marker!r} already present at parent in {rel}")

    def test_regression_kept_legs_present_at_parent(self) -> None:
        try:
            rev = _parent_rev()
        except (AssertionError, OSError) as exc:
            raise unittest.SkipTest(f"no parent commit to compare: {exc}") from exc
        for path, marker in KEPT_MARKERS:
            rel = str(path.relative_to(ROOT))
            shown = subprocess.run(
                ["git", "show", f"{rev}:{rel}"], cwd=str(ROOT), env=_env(),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=60, check=False)
            if shown.returncode != 0:
                continue
            self.assertIn(
                marker, shown.stdout,
                f"kept marker {marker!r} missing at parent in {rel}")

    # ---- positive: static wiring pins ----
    def test_positive_markers_present(self) -> None:
        for path, marker in NEW_MARKERS:
            self.assertIn(marker, _read(path), f"{marker!r} missing from {path.name}")
        for path, marker in KEPT_MARKERS:
            self.assertIn(marker, _read(path), f"kept {marker!r} missing from {path.name}")

    def test_positive_pure_scan_and_dispatch_wiring(self) -> None:
        text = _read(PURE)
        for pin in ("Admission.TIMER_MANAGER_CONTROL_FD_LABEL.equals(op.op().name())",
                    "Admission.IO_MANAGER_WAKEUP_FD_LABEL.equals(op.op().name())",
                    'invokestatic(CD_PURE_FDOPS, "setTimerManagerControlFd"',
                    'invokestatic(CD_PURE_FDOPS, "setIOManagerWakeupFd"',
                    '"setTimerManagerControlFd"', '"setIOManagerWakeupFd"'):
            self.assertIn(pin, text, f"pure pin {pin!r} missing")

    def test_positive_direct_dedicated_wiring(self) -> None:
        text = _read(DIRECT)
        for pin in ("isW259TimerControlFdOp(op, lanes)",
                    "isW259IoWakeupFdOp(op, lanes)",
                    "Admission.TIMER_MANAGER_CONTROL_FD_LABEL, Admission.IO_MANAGER_WAKEUP_FD_LABEL",
                    'invokestatic(CD_PIXEL_FDOPS, "setTimerManagerControlFd"',
                    'invokestatic(CD_PIXEL_FDOPS, "setIOManagerWakeupFd"'):
            self.assertIn(pin, text, f"direct pin {pin!r} missing")

    # ---- positive (+)/negative (-): gate probe over both strict lowerings ----
    def test_positive_and_negative_gate_probe(self) -> None:
        rts_dir, comp_dir = _built_classes()
        out = _run_probe(GATE_PROBE_JAVA, "ghcjvm.compiler", "W263GateProbe",
                         [comp_dir, rts_dir])
        self.assertIn("W263-GATE-POS-OK", out)
        self.assertIn("W263-GATE-NEG-OK", out)
        self.assertNotIn("FAIL", out)
        for leg in POSITIVE_LEGS:
            if leg.startswith("gate-"):
                self.assertIn(f"RUN {leg} ok", out, f"missing positive leg {leg}")
        for leg in NEGATIVE_LEGS:
            if leg.startswith("neg-gate-"):
                self.assertIn(f"RUN {leg} ok", out, f"missing negative leg {leg}")

    # ---- positive (+)/negative (-): runtime probe over the exact RTS legs ----
    def test_positive_and_negative_runtime_probe(self) -> None:
        rts_dir, _comp_dir = _built_classes()
        out = _run_probe(RUN_PROBE_JAVA, "ghcjvm.rts", "W263RunProbe", [rts_dir])
        self.assertIn("W263-RUN-ALL-OK", out)
        self.assertNotIn("FAIL", out)
        for leg in POSITIVE_LEGS:
            if leg.startswith("run-"):
                self.assertIn(f"RUN {leg} ok", out, f"missing positive leg {leg}")
        for leg in NEGATIVE_LEGS:
            if leg.startswith("run-"):
                self.assertIn(f"RUN {leg} ok", out, f"missing negative leg {leg}")

    def test_negative_no_banned_history_scan(self) -> None:
        hits = find_banned_git_log_s([SELF])
        self.assertEqual(hits, [], f"banned slow history scan in triad: {hits}")


if __name__ == "__main__":
    unittest.main()

