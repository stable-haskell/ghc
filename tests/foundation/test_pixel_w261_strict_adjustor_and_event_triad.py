#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w261 strict-worker parity for env/event/adjustor rows.

Live gap: ``Admission.java`` / ``Codegen.java`` admit and lower the W260
environment-write rows ``setenv(addr, addr, int32, void#) -> int32`` and
``__hsbase_unsetenv(addr, void#) -> int32`` (into the guest-overlay
``EnvOps`` legs), the W260 IO-manager control-fd row
``setIOManagerControlFd(int32, void#) -> []`` (into the record-only
``EventManagerStore`` cell), and the generic user-FFI row admits
``createAdjustor(addr, addr, addr, void#) -> addr`` (routed by
``MallocOps.invokeForeign``'s pre-plan switch into the private
``createAdjustorStub`` upcall-stub leg). The strict ``$pure``
(``PureWorkerLowering``) and ``$jvmDirect`` (``JvmDirectWorkerLowering``)
workers refused all four shapes, so strict workers containing them stayed
eager (or, for ``$jvmDirect``, risked the generic downcall path).

Fix (owned paths only): both strict lowerings mirror the exact
Admission/generic shapes fail-closed on every conv/safety/target/
function-flag/arity/result/lane axis:

* ``$pure``: ``isEnvSetenvOp`` / ``isEnvUnsetenvOp`` /
  ``isCreateAdjustorOp`` value gates plus the ``envAdjustorForeign``
  emitter (``EnvOps.setenv`` / ``EnvOps.unsetenv`` with ``i2l``;
  ``createAdjustor`` through ``MallocOps.invokeForeign`` with the exact
  generic signature ``addr,addr,addr->addr``), and
  ``setIOManagerControlFd`` joins ``voidForeignKind`` sequenced through a
  void ``(##)`` multi case into ``EventManagerStore`` (``l2i`` narrow).
* ``$jvmDirect``: ``isW261SetenvOp`` / ``isW261UnsetenvOp`` /
  ``isW261IoControlFdOp`` / ``isW261CreateAdjustorOp`` gates wired into
  the W259 value/void multi machinery and the value-position Scan; the
  four labels join ``DEDICATED_FOREIGN_LABELS`` (never the generic indy
  downcall); ``createAdjustor`` joins the dirty sequencing firewall
  (each execution mints a fresh stub segment, so a replay would diverge)
  while the env/event rows stay replay-idempotent outside it.

Triad mapping:

* regression: every new gate/emitter/descriptor marker is present now
  and absent at the pre-fix parent (parent of the commit introducing
  this file, else ``HEAD^``); the Admission/Codegen/RTS legs this parity
  mirrors are present both now and at the parent.
* positive (+): a compiler-package gate probe admits the exact shapes
  in both strict lowerings (including the label-literal middle lane of
  ``createAdjustor`` and the void-multi IO-control sequencing), and a
  runtime probe exercises the exact RTS legs (EnvOps set/get/unset
  round-trip, IO-control record/readback, ``invokeForeign``
  ``createAdjustor`` stub mint + ``freeHaskellFunPtr`` release).
* negative (-): one-axis mutants (conv/safety/target/function-flag/
  arity/result/token/operand-lane/plain-``unsetenv``/``putenv``/
  cross-label) refuse every new gate in both lowerings; runtime
  empty/'=' names answer -1, null Addr and out-of-int32 overwrite lanes
  refuse loudly, and a double ``freeHaskellFunPtr`` release refuses.

Portability: probes compile scratch sources (tempdir, never committed)
with ``cached_javac`` against the built ``.build/jvm`` classes and run on
the build JVM with no network and no Haskell compilation. The JDK is
resolved from the pre-exported ``JAVA_HOME`` / ``PATH`` by
``_jvm_test_cache`` -- never a nested ``nix develop``. No lock is held
around the unittest run itself (the build lock belongs to ``make``).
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
ENVOPS = RTS_SRC / "EnvOps.java"
EVTSTORE = RTS_SRC / "EventManagerStore.java"
MALLOPS = RTS_SRC / "MallocOps.java"

# New-per-fix markers: (path, marker). Present now, absent pre-fix.
NEW_MARKERS: tuple[tuple[Path, str], ...] = (
    (PURE, "isEnvSetenvOp"),
    (PURE, "isEnvUnsetenvOp"),
    (PURE, "isCreateAdjustorOp"),
    (PURE, "envAdjustorForeign"),
    (PURE, "loadPureAdjustorMiddle"),
    (PURE, "CD_PURE_ENVOPS"),
    (PURE, "MT_PURE_ENVOPS_SETENV"),
    (PURE, "MT_PURE_ENVOPS_UNSETENV"),
    (PURE, "MT_PURE_SET_IO_CONTROL_FD"),
    (PURE, "MT_PURE_INVOKE_FOREIGN"),
    (PURE, "W261"),
    (DIRECT, "isW261SetenvOp"),
    (DIRECT, "isW261UnsetenvOp"),
    (DIRECT, "isW261IoControlFdOp"),
    (DIRECT, "isW261CreateAdjustorOp"),
    (DIRECT, "isW261ValueMultiOp"),
    (DIRECT, "w261AdjustorMiddle"),
    (DIRECT, "CD_W261_ENVOPS"),
    (DIRECT, "MT_W261_SETENV"),
    (DIRECT, "MT_W261_UNSETENV"),
    (DIRECT, "MT_W261_SET_IO_CONTROL_FD"),
    (DIRECT, "MT_W261_INVOKE_FOREIGN"),
    (DIRECT, "W261"),
)

# Mirrored-leg markers: present now AND at the pre-fix base.
KEPT_MARKERS: tuple[tuple[Path, str], ...] = (
    (ADMISSION, "boolean setenvForeign(OpE op)"),
    (ADMISSION, "boolean unsetenvForeign(OpE op)"),
    (ADMISSION, "boolean ioManagerControlFd(OpE op)"),
    (CODEGEN, "emitSetenvForeign"),
    (CODEGEN, "emitUnsetenvForeign"),
    (CODEGEN, "emitIOManagerControlFd"),
    (ENVOPS, "public static int setenv(Addr name, Addr value, long overwrite)"),
    (ENVOPS, "public static int unsetenv(Addr name)"),
    (EVTSTORE, "public static void setIOManagerControlFd(int fd)"),
    (MALLOPS, "createAdjustorStub"),
    (MALLOPS, "public static Object invokeForeign(String symbol, String sig, Object[] args)"),
    (PURE, "voidForeignKind"),
    (DIRECT, "isW259TimerControlFdOp"),
)

POSITIVE_LEGS: tuple[str, ...] = (
    "gate-pure-setenv",
    "gate-pure-unsetenv",
    "gate-pure-adjustor",
    "gate-pure-adjustor-label",
    "gate-pure-ioctl-void",
    "gate-pure-ioctl-multi",
    "gate-direct-setenv",
    "gate-direct-unsetenv",
    "gate-direct-adjustor",
    "gate-direct-ioctl-void",
    "gate-direct-dedicated",
    "gate-direct-dirty-adjustor",
    "run-setenv-new",
    "run-getenv-roundtrip",
    "run-setenv-overwrite",
    "run-unsetenv-known",
    "run-unsetenv-absent",
    "run-ioctl-record",
    "run-adjustor-mint",
    "run-adjustor-release",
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
    "neg-gate-plain-unsetenv",
    "run-setenv-empty-name",
    "run-setenv-equals-name",
    "run-unsetenv-empty-name",
    "run-setenv-null-name",
    "run-unsetenv-null",
    "run-setenv-overwrite-lane",
    "run-adjustor-double-free",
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

/** w261 gate probe: the new $pure/$jvmDirect gates, admit and refuse. */
public final class W261GateProbe {
  private W261GateProbe() {}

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

  static Arg numLit(String type, String value) {
    return new LitArg(new Lit("number", type, value, null, null, null, null, null));
  }

  static Arg labelLit(String name, String what) {
    return new LitArg(new Lit("label", null, null, null, null, null, name, what));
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
    scope.put("v-name", Rep.ADDR);
    scope.put("v-val", Rep.ADDR);
    scope.put("v-over", Rep.INT32);
    scope.put("v-fd", Rep.INT32);
    scope.put("v-hptr", Rep.ADDR);
    scope.put("v-typ", Rep.ADDR);
    scope.put("v-w64", Rep.WORD64);
    scope.put("v-i32", Rep.INT32);
    return scope;
  }

  /** $jvmDirect lane view: scope vars, declared numeric literals, ADDR lits. */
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
      if ("char".equals(l.kind())) {
        return Rep.WORD;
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
    Arg name = var("v-name", "name");
    Arg val = var("v-val", "value");
    Arg over = var("v-over", "overwrite");
    Arg fd = var("v-fd", "fd");
    Arg hptr = var("v-hptr", "hptr");
    Arg typ = var("v-typ", "typ");
    Arg mid = labelLit("zdmainzdMainzdMainzumkCallback", "function");
    Arg w64 = var("v-w64", "w");

    OpE setenv = op("setenv", List.of(name, val, over, voidTok()), List.of(Rep.INT32));
    OpE unsetenv = op("__hsbase_unsetenv", List.of(name, voidTok()), List.of(Rep.INT32));
    OpE adjustor = op("createAdjustor", List.of(hptr, mid, typ, voidTok()),
        List.of(Rep.ADDR));
    OpE adjustorVar = op("createAdjustor", List.of(hptr, val, typ, voidTok()),
        List.of(Rep.ADDR));
    OpE ioctl = op("setIOManagerControlFd", List.of(fd, voidTok()), List.of());

    // Positive: $pure gates admit the exact shapes.
    admit(PureWorkerLowering.isEnvSetenvOp(setenv, scope), "gate-pure-setenv");
    admit(PureWorkerLowering.isEnvSetenvOp(
        op("setenv", List.of(name, val, numLit("int32", "1"), voidTok()),
            List.of(Rep.INT32)), scope), "gate-pure-setenv");
    admit(PureWorkerLowering.isEnvUnsetenvOp(unsetenv, scope), "gate-pure-unsetenv");
    admit(PureWorkerLowering.isCreateAdjustorOp(adjustor, scope), "gate-pure-adjustor");
    admit(PureWorkerLowering.isCreateAdjustorOp(adjustorVar, scope),
        "gate-pure-adjustor-label");
    admitKind(PureWorkerLowering.voidForeignKind(ioctl, scope),
        "setIOManagerControlFd", "gate-pure-ioctl-void");
    admit(PureWorkerLowering.isVoidForeignMulti(voidCase(ioctl), scope),
        "gate-pure-ioctl-multi");

    // Positive: $jvmDirect gates admit the exact shapes.
    admit(JvmDirectWorkerLowering.isW261SetenvOp(setenv, lanes), "gate-direct-setenv");
    admit(JvmDirectWorkerLowering.isW261UnsetenvOp(unsetenv, lanes),
        "gate-direct-unsetenv");
    admit(JvmDirectWorkerLowering.isW261CreateAdjustorOp(adjustor, lanes),
        "gate-direct-adjustor");
    admit(JvmDirectWorkerLowering.isW261IoControlFdOp(ioctl, lanes),
        "gate-direct-ioctl-void");
    admit(JvmDirectWorkerLowering.isW259VoidMultiOp(ioctl, lanes),
        "gate-direct-ioctl-void");
    admit(JvmDirectWorkerLowering.isW259ValueMultiOp(setenv, lanes),
        "gate-direct-setenv");
    admit(JvmDirectWorkerLowering.DEDICATED_FOREIGN_LABELS.contains("setenv")
        && JvmDirectWorkerLowering.DEDICATED_FOREIGN_LABELS.contains("__hsbase_unsetenv")
        && JvmDirectWorkerLowering.DEDICATED_FOREIGN_LABELS.contains("setIOManagerControlFd")
        && JvmDirectWorkerLowering.DEDICATED_FOREIGN_LABELS.contains("createAdjustor"),
        "gate-direct-dedicated");
    admit(JvmDirectWorkerLowering.isW259DirtyForeignOp(adjustor),
        "gate-direct-dirty-adjustor");
    if (JvmDirectWorkerLowering.isW259DirtyForeignOp(setenv)) {
      throw new AssertionError("setenv must stay out of the dirty firewall");
    }
    System.out.println("W261-GATE-POS-OK");

    // Negative: one-axis mutants refuse every new gate in both lowerings.
    OpE capiSetenv = new OpE(
        foreignOp("setenv", "capi", "unsafe", "static", Boolean.TRUE),
        List.of(name, val, over, voidTok()), List.of(Rep.INT32), null);
    refuse(PureWorkerLowering.isEnvSetenvOp(capiSetenv, scope),
        "neg-gate-conv", "capi-setenv-pure");
    refuse(JvmDirectWorkerLowering.isW261SetenvOp(capiSetenv, lanes),
        "neg-gate-conv", "capi-setenv-direct");
    OpE safeAdjustor = new OpE(
        foreignOp("createAdjustor", "ccall", "safe", "static", Boolean.TRUE),
        List.of(hptr, mid, typ, voidTok()), List.of(Rep.ADDR), null);
    refuse(PureWorkerLowering.isCreateAdjustorOp(safeAdjustor, scope),
        "neg-gate-safety", "safe-adjustor-pure");
    refuse(JvmDirectWorkerLowering.isW261CreateAdjustorOp(safeAdjustor, lanes),
        "neg-gate-safety", "safe-adjustor-direct");
    OpE dynIoctl = new OpE(
        foreignOp("setIOManagerControlFd", "ccall", "unsafe", "dynamic", Boolean.TRUE),
        List.of(fd, voidTok()), List.of(), null);
    refuse(PureWorkerLowering.voidForeignKind(dynIoctl, scope) != null,
        "neg-gate-target", "dynamic-ioctl-pure");
    refuse(JvmDirectWorkerLowering.isW261IoControlFdOp(dynIoctl, lanes),
        "neg-gate-target", "dynamic-ioctl-direct");
    OpE noFnUnsetenv = new OpE(
        foreignOp("__hsbase_unsetenv", "ccall", "unsafe", "static", Boolean.FALSE),
        List.of(name, voidTok()), List.of(Rep.INT32), null);
    refuse(PureWorkerLowering.isEnvUnsetenvOp(noFnUnsetenv, scope),
        "neg-gate-function", "nonfunction-unsetenv-pure");
    refuse(JvmDirectWorkerLowering.isW261UnsetenvOp(noFnUnsetenv, lanes),
        "neg-gate-function", "nonfunction-unsetenv-direct");
    refuse(PureWorkerLowering.isEnvSetenvOp(
        op("setenv", List.of(name, val, voidTok()), List.of(Rep.INT32)), scope),
        "neg-gate-arity", "setenv-arity-3-pure");
    refuse(JvmDirectWorkerLowering.isW261SetenvOp(
        op("setenv", List.of(name, val, over, voidTok(), voidTok()),
            List.of(Rep.INT32)), lanes),
        "neg-gate-arity", "setenv-arity-5-direct");
    refuse(PureWorkerLowering.isEnvUnsetenvOp(
        op("__hsbase_unsetenv", List.of(voidTok()), List.of(Rep.INT32)), scope),
        "neg-gate-arity", "unsetenv-arity-1-pure");
    refuse(JvmDirectWorkerLowering.isW261CreateAdjustorOp(
        op("createAdjustor", List.of(hptr, mid, voidTok()), List.of(Rep.ADDR)), lanes),
        "neg-gate-arity", "adjustor-arity-3-direct");
    refuse(PureWorkerLowering.voidForeignKind(
        op("setIOManagerControlFd", List.of(fd), List.of()), scope) != null,
        "neg-gate-arity", "ioctl-arity-1-pure");
    refuse(PureWorkerLowering.isEnvSetenvOp(
        op("setenv", List.of(name, val, over, voidTok()), List.of()), scope),
        "neg-gate-result", "setenv-void-pure");
    refuse(JvmDirectWorkerLowering.isW261UnsetenvOp(
        op("__hsbase_unsetenv", List.of(name, voidTok()), List.of(Rep.ADDR)), lanes),
        "neg-gate-result", "unsetenv-addr-direct");
    refuse(PureWorkerLowering.isCreateAdjustorOp(
        op("createAdjustor", List.of(hptr, mid, typ, voidTok()),
            List.of(Rep.INT32)), scope),
        "neg-gate-result", "adjustor-int32-pure");
    refuse(JvmDirectWorkerLowering.isW261IoControlFdOp(
        op("setIOManagerControlFd", List.of(fd, voidTok()), List.of(Rep.INT32)), lanes),
        "neg-gate-result", "ioctl-int32-direct");
    refuse(PureWorkerLowering.isEnvSetenvOp(
        op("setenv", List.of(name, val, over, name), List.of(Rep.INT32)), scope),
        "neg-gate-token", "setenv-addr-token-pure");
    refuse(JvmDirectWorkerLowering.isW261UnsetenvOp(
        op("__hsbase_unsetenv", List.of(name, name), List.of(Rep.INT32)), lanes),
        "neg-gate-token", "unsetenv-addr-token-direct");
    refuse(PureWorkerLowering.isEnvSetenvOp(
        op("setenv", List.of(name, val, w64, voidTok()), List.of(Rep.INT32)), scope),
        "neg-gate-operand", "setenv-word64-overwrite-pure");
    refuse(JvmDirectWorkerLowering.isW261SetenvOp(
        op("setenv", List.of(name, val, w64, voidTok()), List.of(Rep.INT32)), lanes),
        "neg-gate-operand", "setenv-word64-overwrite-direct");
    refuse(PureWorkerLowering.isEnvUnsetenvOp(
        op("__hsbase_unsetenv", List.of(over, voidTok()), List.of(Rep.INT32)), scope),
        "neg-gate-operand", "unsetenv-int32-name-pure");
    refuse(JvmDirectWorkerLowering.isW261CreateAdjustorOp(
        op("createAdjustor", List.of(over, mid, typ, voidTok()),
            List.of(Rep.ADDR)), lanes),
        "neg-gate-operand", "adjustor-int32-hptr-direct");
    refuse(PureWorkerLowering.voidForeignKind(
        op("setIOManagerControlFd", List.of(w64, voidTok()), List.of()), scope) != null,
        "neg-gate-operand", "ioctl-word64-fd-pure");
    refuse(JvmDirectWorkerLowering.isW261IoControlFdOp(
        op("setIOManagerControlFd", List.of(name, voidTok()), List.of()), lanes),
        "neg-gate-operand", "ioctl-addr-fd-direct");
    // Cross-label confusion and the refused twins never admit.
    refuse(PureWorkerLowering.isEnvSetenvOp(unsetenv, scope),
        "neg-gate-label", "unsetenv-as-setenv-pure");
    refuse(JvmDirectWorkerLowering.isW261UnsetenvOp(setenv, lanes),
        "neg-gate-label", "setenv-as-unsetenv-direct");
    refuse(PureWorkerLowering.isCreateAdjustorOp(
        op("freeHaskellFunctionPtr", List.of(hptr, mid, typ, voidTok()),
            List.of(Rep.ADDR)), scope),
        "neg-gate-label", "freehp-as-adjustor-pure");
    refuse(PureWorkerLowering.isEnvUnsetenvOp(
        op("unsetenv", List.of(name, voidTok()), List.of(Rep.INT32)), scope),
        "neg-gate-plain-unsetenv", "plain-unsetenv-pure");
    refuse(JvmDirectWorkerLowering.isW261UnsetenvOp(
        op("unsetenv", List.of(name, voidTok()), List.of(Rep.INT32)), lanes),
        "neg-gate-plain-unsetenv", "plain-unsetenv-direct");
    refuse(PureWorkerLowering.isEnvSetenvOp(
        op("putenv", List.of(name, val, over, voidTok()), List.of(Rep.INT32)), scope),
        "neg-gate-plain-unsetenv", "putenv-pure");
    refuse(JvmDirectWorkerLowering.isW261SetenvOp(
        op("putenv", List.of(name, val, over, voidTok()), List.of(Rep.INT32)), lanes),
        "neg-gate-plain-unsetenv", "putenv-direct");
    System.out.println("W261-GATE-NEG-OK");
  }
}
"""

RUN_PROBE_JAVA = r"""
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;

/** w261 run probe: the exact RTS legs the strict workers call. */
public final class W261RunProbe {
  private static int failures = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("RUN " + name + " ok " + detail);
    } else {
      failures++;
      System.out.println("RUN " + name + " FAIL " + detail);
    }
  }

  private static Addr subst(String s) {
    return Addr.staticBytes(s.getBytes(StandardCharsets.UTF_8));
  }

  private static boolean isNull(Addr a) {
    return a == Addr.nullAddr();
  }

  private static String decode(Addr a) {
    byte[] payload = (byte[]) a.owner;
    int start = (int) a.token;
    return new String(payload, start, payload.length - start, StandardCharsets.UTF_8);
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
    String key = "W261_TRIAD_ENV_KEY";
    // Positive: EnvOps guest-overlay round-trip (the $pure/$jvmDirect legs).
    int rc = EnvOps.setenv(subst(key), subst("alpha"), 1L);
    check("run-setenv-new", rc == 0, "rc=" + rc);
    Addr got = EnvOps.getenv(subst(key));
    check("run-getenv-roundtrip", !isNull(got) && "alpha".equals(decode(got)),
        "got=" + (isNull(got) ? "null" : decode(got)));
    rc = EnvOps.setenv(subst(key), subst("beta"), 1L);
    got = EnvOps.getenv(subst(key));
    check("run-setenv-overwrite", rc == 0 && "beta".equals(decode(got)), "rc=" + rc);
    rc = EnvOps.unsetenv(subst(key));
    check("run-unsetenv-known", rc == 0 && isNull(EnvOps.getenv(subst(key))),
        "rc=" + rc);
    rc = EnvOps.unsetenv(subst(key));
    check("run-unsetenv-absent", rc == 0, "rc=" + rc);

    // Positive: IO-manager control-fd record/readback.
    EventManagerStore.setIOManagerControlFd(-1);
    check("run-ioctl-record", EventManagerStore.ioManagerControlFd() == -1, "-1");
    EventManagerStore.setIOManagerControlFd(7);
    check("run-ioctl-record", EventManagerStore.ioManagerControlFd() == 7, "7");

    // Positive: createAdjustor through the public invokeForeign entry
    // (three-value array: hptr, ignored label lane, type string "v").
    Addr hptr = subst("w261-hptr");
    Object stubObj = MallocOps.invokeForeign("createAdjustor", "addr,addr,addr->addr",
        new Object[] {hptr, subst("w261-label"), subst("v")});
    Addr stub = stubObj instanceof Addr a ? a : null;
    check("run-adjustor-mint", stub != null && !isNull(stub), "stub=" + stub);
    if (stub != null) {
      MallocOps.freeHaskellFunPtr(stub);
      check("run-adjustor-release", true, "released once");
      checkRefused(() -> MallocOps.freeHaskellFunPtr(stub), "run-adjustor-double-free");
    }

    // Negative: empty/'=' names answer -1 (C EINVAL), never store.
    check("run-setenv-empty-name", EnvOps.setenv(subst(""), subst("v"), 1L) == -1, "rc");
    check("run-setenv-equals-name", EnvOps.setenv(subst("A=B"), subst("v"), 1L) == -1,
        "rc");
    check("run-unsetenv-empty-name", EnvOps.unsetenv(subst("")) == -1, "rc");
    // Negative: null Addr arguments and out-of-int32 overwrite refuse loudly.
    checkRefused(() -> EnvOps.setenv(null, subst("v"), 1L), "run-setenv-null-name");
    checkRefused(() -> EnvOps.unsetenv(null), "run-unsetenv-null");
    checkRefused(() -> EnvOps.setenv(subst(key), subst("v"), 0x1_0000_0000L),
        "run-setenv-overwrite-lane");

    if (failures > 0) {
      System.out.println("W261-RUN-FAILURES " + failures);
      System.exit(1);
    }
    System.out.println("W261-RUN-ALL-OK");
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


class TestW261StrictAdjustorAndEventTriad(unittest.TestCase):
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
        for pin in ("isEnvSetenvOp(op, scope)", "isEnvUnsetenvOp(op, scope)",
                    "isCreateAdjustorOp(op, scope)",
                    "Admission.IO_MANAGER_CONTROL_FD_LABEL.equals(op.op().name())",
                    'invokestatic(CD_PURE_ENVOPS, "setenv"',
                    'invokestatic(CD_PURE_ENVOPS, "unsetenv"',
                    '"setIOManagerControlFd"'):
            self.assertIn(pin, text, f"pure pin {pin!r} missing")

    def test_positive_direct_scan_and_dispatch_wiring(self) -> None:
        text = _read(DIRECT)
        for pin in ("isW261SetenvOp(op, lanes)", "isW261CreateAdjustorOp(op, lanes)",
                    "Admission.SETENV_LABEL, Admission.UNSETENV_LABEL",
                    "Admission.IO_MANAGER_CONTROL_FD_LABEL, CREATE_ADJUSTOR_LABEL",
                    'invokestatic(CD_W261_ENVOPS, "setenv"',
                    'invokestatic(CD_W261_ENVOPS, "unsetenv"',
                    '"setIOManagerControlFd"'):
            self.assertIn(pin, text, f"direct pin {pin!r} missing")

    # ---- positive (+): gate probe admits exact shapes, refuses mutants ----
    def test_positive_and_negative_gate_probe(self) -> None:
        rts_dir, comp_dir = _built_classes()
        out = _run_probe(GATE_PROBE_JAVA, "ghcjvm.compiler", "W261GateProbe",
                         [comp_dir, rts_dir])
        self.assertIn("W261-GATE-POS-OK", out)
        self.assertIn("W261-GATE-NEG-OK", out)
        self.assertNotIn("FAIL", out)
        for leg in POSITIVE_LEGS:
            if leg.startswith("gate-"):
                self.assertIn(f"RUN {leg} ok", out, f"missing positive leg {leg}")
        for leg in NEGATIVE_LEGS:
            if leg.startswith("neg-gate-"):
                self.assertIn(f"RUN {leg} ok", out, f"missing negative leg {leg}")

    # ---- positive (+): runtime probe over the exact RTS legs ----
    def test_positive_and_negative_runtime_probe(self) -> None:
        rts_dir, _comp_dir = _built_classes()
        out = _run_probe(RUN_PROBE_JAVA, "ghcjvm.rts", "W261RunProbe", [rts_dir])
        self.assertIn("W261-RUN-ALL-OK", out)
        self.assertNotIn("FAIL", out)
        for leg in POSITIVE_LEGS:
            if leg.startswith("run-"):
                self.assertIn(f"RUN {leg} ok", out, f"missing positive leg {leg}")
        for leg in NEGATIVE_LEGS:
            if leg.startswith("run-"):
                self.assertIn(f"RUN {leg} ok", out, f"missing negative leg {leg}")

    # ---- negative (-): refused twins carry no strict-worker literal ----
    def test_negative_putenv_absent_and_plain_unsetenv_unpinned(self) -> None:
        # The gate probe refuses the plain "unsetenv" label dynamically in
        # both lowerings; statically, no file here pins a PUTENV row.
        for path in (PURE, DIRECT, ADMISSION):
            self.assertNotIn('"putenv"', _read(path),
                             f"putenv literal in {path.name}")
        self.assertNotIn("PUTENV_LABEL", _read(ADMISSION))

    def test_negative_no_banned_history_scan(self) -> None:
        hits = find_banned_git_log_s([SELF])
        self.assertEqual(hits, [], f"banned slow history scan in triad: {hits}")


if __name__ == "__main__":
    unittest.main()

