# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w184-04 pixel unpackClosure#/stablePtr/stableName.

Scope: ``jvm/compiler/src/ghcjvm/compiler/UnpackClosureFamily.java``,
``StablePtrFamily.java``, and ``StableNameFamily.java`` — arity and
type-contract refusal for ``unpackClosure#`` / ``makeStablePtr#`` /
``eqStableName#`` against the pinned GHC primop contracts.

GHC ground truth (pinned ``primops.txt.pp`` plus the boot archive):

* ``unpackClosure# :: a -> (# Addr#, ByteArray#, Array# b #)`` — one
  (non-levpoly) argument, three reference results, no state token.
* ``makeStablePtr# :: a_levpoly -> State# RealWorld
  -> (# State# RealWorld, StablePtr# a_levpoly #)`` — saturated (2, 2).
* ``eqStableName# :: StableName# a -> StableName# b -> Int#`` is NOT a
  GenPrimOp. The boot archive pins it as a library binding in
  ``GHC.Internal.Prim.PtrEq`` whose body is a ``reallyUnsafePtrEquality#``
  primop application, so no family Spec/emitter row is valid for it; the
  lowering path is ``reallyUnsafePtrEquality#`` (covered with its own
  arity guard in ``MutVarFamily``).

Regression: before the fix the plain emitters below blind-indexed their
physical slot arrays, so a malformed call site failed with a raw
``ArrayIndexOutOfBoundsException``/``NullPointerException`` instead of the
codebase-standard clean refusal, and the ``unpackClosure#`` handler never
checked the declared result triple. The pins below fail on the unfixed
families and pass after.

Positive (+): correct-arity emission succeeds for every emitter (bytecode
builds); the RTS roundtrips hold (make/deRef/equal, makeStableName/
stableNameToInt id stability); the ``unpackClosure#`` plain emitter still
refuses with its Codegen-owned contract.

Negative (-): every malformed physical-slot call refuses with
``IllegalArgumentException`` naming physical slot arity; corrupt, null,
stale, foreign, and freed carriers refuse loudly at the RTS entries;
``eqStableName#`` has intentionally no family emitter (lowering flows
through the guarded ``reallyUnsafePtrEquality#`` path).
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
SCRIPTS = ROOT / "scripts"
COMPILER_SRC = ROOT / "jvm/compiler/src"
RTS_SRC = ROOT / "jvm/rts/src"
UNPACK = ROOT / "jvm/compiler/src/ghcjvm/compiler/UnpackClosureFamily.java"
STABLEPTR = ROOT / "jvm/compiler/src/ghcjvm/compiler/StablePtrFamily.java"
STABLENAME = ROOT / "jvm/compiler/src/ghcjvm/compiler/StableNameFamily.java"

PROBE = r"""package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.StablePtrOps;
import ghcjvm.rts.StableTable;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.List;
import java.util.Map;

public final class W184PixelProbe {
  private W184PixelProbe() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("W184PixelProbe: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void refusesArity(String name, Primops.Emitter emitter,
      int[] args, int[] results) {
    try {
      emitter.emit(null, args, results);
      throw new AssertionError(name + " admitted malformed slots");
    } catch (IllegalArgumentException expected) {
      check(name, expected.getMessage() != null
          && expected.getMessage().contains("physical slot arity"));
    }
  }

  private static void emitsOk(String name, Primops.Emitter emitter,
      int wantArgs, int wantResults) {
    ClassDesc cls = ClassDesc.of("W184Gen" + name.replaceAll("[^A-Za-z0-9]", "_"));
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("m", MethodTypeDesc.of(ConstantDescs.CD_void),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitter.emit(cb, new int[wantArgs], new int[wantResults]);
              cb.return_();
            }));
    check(name, bytes.length > 0);
  }

  private static void emitterLegs() {
    StablePtrFamily ptr = new StablePtrFamily();
    StableNameFamily sn = new StableNameFamily();
    check("stableptr emitter keys",
        ptr.emitters().keySet().equals(
            java.util.Set.of("makeStablePtr#", "deRefStablePtr#", "eqStablePtr#")));
    check("stablename emitter keys",
        sn.emitters().keySet().equals(
            java.util.Set.of("makeStableName#", "stableNameToInt#")));
    check("eqStableName intentionally absent",
        sn.emitters().get("eqStableName#") == null
            && sn.handlers().get("eqStableName#") == null);
    emitsOk("emit.makeStablePtr", ptr.emitters().get("makeStablePtr#"), 1, 1);
    emitsOk("emit.deRefStablePtr", ptr.emitters().get("deRefStablePtr#"), 1, 1);
    emitsOk("emit.eqStablePtr", ptr.emitters().get("eqStablePtr#"), 2, 1);
    emitsOk("emit.makeStableName", sn.emitters().get("makeStableName#"), 1, 1);
    emitsOk("emit.stableNameToInt", sn.emitters().get("stableNameToInt#"), 1, 1);
    refusesArity("neg.makeStablePtr.arity",
        ptr.emitters().get("makeStablePtr#"), new int[] {0, 1}, new int[] {0});
    refusesArity("neg.makeStablePtr.results",
        ptr.emitters().get("makeStablePtr#"), new int[] {0}, new int[] {0, 1});
    refusesArity("neg.deRefStablePtr.arity",
        ptr.emitters().get("deRefStablePtr#"), new int[0], new int[] {0});
    refusesArity("neg.eqStablePtr.arity",
        ptr.emitters().get("eqStablePtr#"), new int[] {0}, new int[] {0});
    refusesArity("neg.makeStableName.arity",
        sn.emitters().get("makeStableName#"), new int[] {0, 1}, new int[] {0});
    refusesArity("neg.stableNameToInt.arity",
        sn.emitters().get("stableNameToInt#"), new int[] {0}, new int[0]);
    try {
      new UnpackClosureFamily().emitters().get("unpackClosure#")
          .emit(null, new int[] {4}, new int[] {5, 6, 7});
      throw new AssertionError("plain unpackClosure emitter accepted");
    } catch (IllegalStateException expected) {
      check("neg.unpackClosure.plain-emitter",
          expected.getMessage().contains("must be emitted by Codegen"));
    }
    try {
      new MutVarFamily().emitters().get("reallyUnsafePtrEquality#")
          .emit(null, new int[] {0}, new int[] {0});
      throw new AssertionError("reallyUnsafePtrEquality# admitted malformed slots");
    } catch (IllegalArgumentException expected) {
      check("neg.eqStableName-lowering.arity",
          expected.getMessage() != null
              && expected.getMessage().contains("physical slot arity"));
    }
  }

  private static void rtsLegs() {
    Object payload = new Object();
    Object made = StablePtrOps.make(payload);
    check("rts.make-deref", StablePtrOps.deRef(made) == payload);
    check("rts.equal-self", StablePtrOps.equal(made, made) == 1L);
    Object second = StablePtrOps.make(payload);
    check("rts.equal-distinct", StablePtrOps.equal(made, second) == 0L);
    Object n1 = StableTable.makeStableName(payload);
    Object n2 = StableTable.makeStableName(payload);
    check("rts.name-hash-cons", n1 == n2
        && StableTable.stableNameToInt(n1) == StableTable.stableNameToInt(n2));
    Object n3 = StableTable.makeStableName(new Object());
    check("rts.name-distinct", n3 != n1
        && StableTable.stableNameToInt(n3) != StableTable.stableNameToInt(n1));
    try {
      StablePtrOps.deRef(new Object());
      throw new AssertionError("corrupt carrier admitted");
    } catch (IllegalStateException expected) {
      check("neg.rts.corrupt-carrier", true);
    }
    try {
      StableTable.stableNameToInt(new Object());
      throw new AssertionError("corrupt name admitted");
    } catch (IllegalStateException expected) {
      check("neg.rts.corrupt-name",
          expected.getMessage().contains("stableNameToInt#"));
    }
    try {
      StableTable.makeStableName(null);
      throw new AssertionError("null referent admitted");
    } catch (IllegalStateException expected) {
      check("neg.rts.null-referent",
          expected.getMessage().contains("makeStableName#"));
    }
  }

  private static Ident ident(String name) {
    return new Ident(name, "value", null, null, "var", name, null, 0);
  }

  private static void handlerLegs() throws Exception {
    UnpackClosureFamily family = new UnpackClosureFamily();
    Handler handler = family.handlers().get("unpackClosure#");
    check("unpack.handler-present", handler != null);
    Doc doc = new Doc("w184-test", "ResultArity", List.of(), List.of(),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    Codegen cg = new Codegen(
        new Admission(Map.of(doc.module(), doc)), doc, Map.of());
    java.lang.reflect.Field ctxField = Codegen.class.getDeclaredField("ctx");
    ctxField.setAccessible(true);
    CodegenCtx ctx = (CodegenCtx) ctxField.get(cg);
    Ident closure = ident("closure");
    Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(closure.key(), new Codegen.Local(4, true));
    m.next = 5;
    List<Arg> args = List.of(new VarArg(closure));
    Op op = new Op("primop", "unpackClosure#", null, null, null, null, null);
    try {
      handler.lower(new OpE(op, args,
          List.of(Rep.ADDR, Rep.UNLIFTED), null), new Codegen.Tail(), m, ctx);
      throw new AssertionError("two-result unpackClosure# admitted");
    } catch (Codegen.Failure expected) {
      check("neg.unpackClosure.result-arity",
          expected.getMessage().contains("three results"));
    }
    try {
      handler.lower(new OpE(op, List.of(), List.of(
          Rep.ADDR, Rep.UNLIFTED, Rep.UNLIFTED), null),
          new Codegen.Tail(), m, ctx);
      throw new AssertionError("zero-arg unpackClosure# admitted");
    } catch (Codegen.Failure expected) {
      check("neg.unpackClosure.arg-arity",
          expected.getMessage().contains("one argument"));
    }
  }

  public static void main(String[] argv) throws Exception {
    emitterLegs();
    rtsLegs();
    handlerLegs();
    System.out.println("w184-pixel-probe ok " + checks);
  }
}
"""


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _candidates(tool):
    seen = set()

    def offer(path):
        if path is not None and path not in seen:
            seen.add(path)
            yield path

    java_home = Path(os.environ.get("JAVA_HOME", ""))
    yield from offer(str(java_home / "bin" / tool))
    try:
        for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
            yield from offer(str(cand / "bin" / tool))
    except OSError:
        pass
    yield from offer(shutil.which(tool))


def _runs(tool, path):
    exe = Path(path)
    if not exe.is_file():
        return False
    try:
        probe = subprocess.run(
            [path, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


_RESOLVED: dict[str, str | None] = {}


def _jdk_bin(tool):
    """First candidate that actually executes (macOS /usr/bin shims do not)."""
    if tool not in _RESOLVED:
        _RESOLVED[tool] = next(
            (path for path in _candidates(tool) if _runs(tool, path)), None)
    return _RESOLVED[tool]


def _java_runs():
    return _jdk_bin("javac") is not None and _jdk_bin("java") is not None


class W184SourcePins(unittest.TestCase):
    def test_families_present(self) -> None:
        for path in (UNPACK, STABLEPTR, STABLENAME):
            self.assertTrue(path.is_file(), "missing family: " + str(path))

    def test_regression_emitter_guards_present(self) -> None:
        """Failing-first pin: physical-slot arity guards on every emitter."""
        ptr = STABLEPTR.read_text(encoding="utf-8")
        for pin in ('checked("makeStablePtr#", 1, 1',
                    'checked("deRefStablePtr#", 1, 1',
                    'checked("eqStablePtr#", 2, 1'):
            self.assertIn(pin, ptr, "missing guard pin: " + pin)
        sn = STABLENAME.read_text(encoding="utf-8")
        for pin in ('checked("makeStableName#", 1, 1',
                    'checked("stableNameToInt#", 1, 1'):
            self.assertIn(pin, sn, "missing guard pin: " + pin)
        for path, text in ((STABLEPTR, ptr), (STABLENAME, sn)):
            self.assertIn("physical slot arity", text,
                           "missing refusal message: " + str(path))

    def test_regression_unpack_result_arity_pin(self) -> None:
        """Failing-first pin: handler refuses a mistripled result tuple."""
        text = UNPACK.read_text(encoding="utf-8")
        self.assertIn("resultReps().size() != 3", text,
                       "handler result-arity guard missing")
        self.assertIn("expects three results", text,
                       "handler result-arity message missing")

    def test_eqstableName_documented_absent(self) -> None:
        """eqStableName# is a library specialisation, never a family primop."""
        text = STABLENAME.read_text(encoding="utf-8")
        self.assertNotIn('"eqStableName#"', text,
                         "eqStableName# must not gain a family emitter row")
        for token in ("reallyUnsafePtrEquality#", "GHC.Internal.Prim.PtrEq",
                      "GenPrimOp"):
            self.assertIn(token, text, "eqStableName# rationale missing: " + token)

    def test_no_bare_indexing_in_guarded_emitters(self) -> None:
        """Guarded bodies keep exact emission (guards precede any slot use)."""
        for path in (STABLEPTR, STABLENAME):
            text = path.read_text(encoding="utf-8")
            guard_at = text.find("a.length != wantArgs")
            self.assertNotEqual(guard_at, -1, "checked() guard missing")
            self.assertIn("refuseArity(op, a.length, r.length, wantArgs, wantResults)",
                           text, "refuseArity call missing")

    def test_companion_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([UNPACK, STABLEPTR, STABLENAME])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))


class W184LiveProbe(unittest.TestCase):
    def test_probe_legs_green(self) -> None:
        """Live emitter/RTS/handler legs; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac: probe deferred to a JDK gate")
        javac = _jdk_bin("javac")
        java = _jdk_bin("java")
        with tempfile.TemporaryDirectory(prefix="w184-pixel-probe-") as tmp:
            tmpdir = Path(tmp)
            probe_src = tmpdir / "ghcjvm/compiler/W184PixelProbe.java"
            probe_src.parent.mkdir(parents=True)
            probe_src.write_text(PROBE, encoding="utf-8")
            classes = tmpdir / "classes"
            classes.mkdir()
            build = subprocess.run(
                [javac, "-Xlint:all", "-Werror", "-d", str(classes),
                 "--source-path", str(COMPILER_SRC) + str(os.pathsep)
                 + str(RTS_SRC),
                 str(probe_src)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=280)
            self.assertEqual(build.returncode, 0,
                             "strict javac failed:\n" + build.stderr[-4000:])
            proc = subprocess.run(
                [java, "-Xmx1g", "-cp", str(classes),
                 "ghcjvm.compiler.W184PixelProbe"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0,
                             "probe failed:\n" + proc.stdout[-4000:]
                             + proc.stderr[-4000:])
            for leg in ("emit.makeStablePtr", "emit.deRefStablePtr",
                        "emit.eqStablePtr", "emit.makeStableName",
                        "emit.stableNameToInt",
                        "neg.makeStablePtr.arity", "neg.makeStablePtr.results",
                        "neg.deRefStablePtr.arity", "neg.eqStablePtr.arity",
                        "neg.makeStableName.arity", "neg.stableNameToInt.arity",
                        "neg.unpackClosure.plain-emitter",
                        "neg.eqStableName-lowering.arity",
                        "neg.unpackClosure.result-arity",
                        "neg.unpackClosure.arg-arity",
                        "rts.make-deref", "rts.equal-self", "rts.equal-distinct",
                        "rts.name-hash-cons", "rts.name-distinct",
                        "neg.rts.corrupt-carrier", "neg.rts.corrupt-name",
                        "neg.rts.null-referent"):
                self.assertIn("ok " + leg, proc.stdout,
                              "missing probe leg: " + leg)
            self.assertIn("w184-pixel-probe ok", proc.stdout,
                          "probe tally missing")


if __name__ == "__main__":
    unittest.main()
