#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w295-p04): fail-closed speculation + kind gates.

Regression: ForeignPtrIntrinsic (speculative dispatcher) crashed with raw
NPE on null carriers/null formal lists instead of declining like the
hardened BytePack lane; UnpackClosureFamily checked only result count, so
wrong-kind lanes (INT in an Addr# slot) emitted verifier-invalid bytecode;
JarAsm kept lowercase-``meta-inf`` stale signatures beside our manifest;
OptimisticEval canonical guards NPE'd on a null-key constructor guard.
Positive: valid unpack kinds emit, normal guards canonicalize, uppercase
signatures strip, lib classes merge. Negative: every malformed shape above
declines/refuses cleanly, valid shapes untouched.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
CSRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
CPJAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS = ROOT / ".build" / "jvm" / "rts"
OWNED = ["ForeignPtrIntrinsic.java", "BytePackIntrinsic.java", "UnpackClosureFamily.java", "JarAsm.java", "OptimisticEval.java"]
PROBE = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.io.*; import java.lang.classfile.*; import java.lang.constant.*;
import java.nio.file.*; import java.util.*; import java.util.zip.*;
public final class W295Probe {
  static int failures;
  static void ck(String n, boolean ok) { System.out.println((ok ? "ok " : "FAIL ") + n); if (!ok) failures++; }
  static Ident id(String k) { return new Ident(k, "value", null, null, "var", k, null, 0); }
  public static void main(String[] x) throws Exception {
    Doc doc = new Doc("ghc-internal", "GHC.Internal.ForeignPtr", List.of(), List.of(), Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    Codegen cg = new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
    java.lang.reflect.Field f = Codegen.class.getDeclaredField("ctx"); f.setAccessible(true);
    CodegenCtx ctx = (CodegenCtx) f.get(cg);
    Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
    Ident wfn = id("$waddForeignPtrConcFinalizer");
    ck("reg-fp-null-closure-declines", !ForeignPtrIntrinsic.emitFastPathIfApplicable(cg, wfn, null, m));
    Closure nullArgs = new Closure(null, null, List.of(), null, null, List.of(), false);
    ck("reg-fp-null-args-declines", !ForeignPtrIntrinsic.emitFastPathIfApplicable(cg, wfn, nullArgs, m));
    ck("neg-fp-all-null-declines", !ForeignPtrIntrinsic.emitFastPathIfApplicable(null, null, null, null));
    Closure nullReps = new Closure(null, null, List.of(), List.of(new Binder(id("a"), null, false), new Binder(id("b"), null, false)), null, List.of(), false);
    ck("neg-fp-null-reps-declines", !ForeignPtrIntrinsic.emitFastPathIfApplicable(cg, wfn, nullReps, m));
    java.lang.reflect.Method lift = BytePackIntrinsic.class.getDeclaredMethod("isLiftedFormal", Binder.class);
    lift.setAccessible(true);
    boolean nullBinderOk = false, nullRepsOk = false;
    try { nullBinderOk = Boolean.FALSE.equals(lift.invoke(null, (Object) null)); } catch (Exception e) { nullBinderOk = false; }
    try { nullRepsOk = Boolean.FALSE.equals(lift.invoke(null, new Binder(id("a"), null, false))); } catch (Exception e) { nullRepsOk = false; }
    ck("reg-bytepack-null-lifted-formal", nullBinderOk && nullRepsOk);
    ck("pos-bytepack-lifted-formal", Boolean.TRUE.equals(lift.invoke(null, new Binder(id("a"), List.of(Rep.LIFTED), false))));
    // UnpackClosure kind gate (inside a real ClassFile build so emission runs).
    Handler h = new UnpackClosureFamily().handlers().get("unpackClosure#");
    Op op = new Op("primop", "unpackClosure#", null, null, null, null, null);
    ck("reg-unpack-wrong-kind-refused", unpackMsg(cg, ctx, h, op, List.of(Rep.INT, Rep.UNLIFTED, Rep.UNLIFTED)).contains("Addr#"));
    ck("neg-unpack-null-kind-refused", unpackMsg(cg, ctx, h, op, Arrays.asList(Rep.ADDR, null, Rep.UNLIFTED)).contains("Addr#"));
    ck("neg-unpack-two-results-refused", unpackMsg(cg, ctx, h, op, List.of(Rep.ADDR, Rep.UNLIFTED)).contains("three results"));
    ck("pos-unpack-valid-kinds-emit", unpackMsg(cg, ctx, h, op, List.of(Rep.ADDR, Rep.UNLIFTED, Rep.UNLIFTED)).equals("EMITTED"));
    // OptimisticEval guard canonicalization.
    Ident var = id("x"), con = id("K"), conNull = new Ident(null, "value", null, null, "var", "K", null, 0);
    ck("reg-opt-null-con-key-empty", OptimisticEval.canonicalRuntimeGuards(List.of(new OptimisticEval.RuntimeGuard(var, conNull))).isEmpty());
    ck("pos-opt-single-guard-kept", OptimisticEval.canonicalRuntimeGuards(List.of(new OptimisticEval.RuntimeGuard(var, con))).size() == 1);
    ck("neg-opt-conflicting-cons-empty", OptimisticEval.canonicalRuntimeGuards(List.of(new OptimisticEval.RuntimeGuard(var, con), new OptimisticEval.RuntimeGuard(var, id("Z")))).isEmpty());
    jarLegs();
    System.out.println("failures=" + failures); if (failures != 0) System.exit(1);
  }
  static String unpackMsg(Codegen cg, CodegenCtx ctx, Handler h, Op op, List<Rep> kinds) {
    String[] msg = {"EMITTED"};
    Ident closure = id("closure");
    ClassDesc cls = ClassDesc.of("W295Gen" + Math.abs(String.valueOf(kinds).hashCode()));
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_Object);
    ClassFile.of().build(cls, clb -> clb.withMethodBody("m", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
      Codegen.Method mm = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
      mm.locals.put(closure.key(), new Codegen.Local(4, true)); mm.next = 5;
      try { h.lower(new OpE(op, List.of(new VarArg(closure)), kinds, null), new Codegen.Tail(), mm, ctx); }
      catch (Throwable t) { msg[0] = String.valueOf(t.getMessage()); cb.iconst_0().ireturn(); }
    }));
    return msg[0];
  }
  static void jarLegs() throws Exception {
    Path base = Files.createTempDirectory("w295jar");
    Path cls = Files.createDirectories(base.resolve("cls")), rts = Files.createDirectories(base.resolve("rts"));
    Files.write(cls.resolve("A.class"), new byte[] {1}); Files.write(rts.resolve("R.class"), new byte[] {2});
    Path dep = base.resolve("dep.jar");
    try (ZipOutputStream z = new ZipOutputStream(Files.newOutputStream(dep))) {
      for (String e : new String[] {"lib/Lib.class", "meta-inf/FOO.SF", "META-INF/BAR.SF", "META-INF/MANIFEST.MF", "meta-inf/sign.rsa"}) {
        z.putNextEntry(new ZipEntry(e)); z.write(new byte[] {7}); z.closeEntry();
      }
    }
    Path out = base.resolve("out.jar");
    JarAsm.assemble(cls, rts, List.of(dep), new EntryRecord("main", ":Main", "main", ":Main", true), null, out);
    List<String> names = JarAsm.verify(out);
    ck("reg-jarasm-lowercase-sig-stripped", names.stream().noneMatch(n -> n.toLowerCase(Locale.ROOT).endsWith(".sf") || n.toLowerCase(Locale.ROOT).endsWith(".rsa")));
    ck("pos-jarasm-lib-and-manifest-kept", names.contains("lib/Lib.class") && names.contains("META-INF/MANIFEST.MF") && names.size() == 5);
  }
}
"""
LEGS = ("reg-fp-null-closure-declines", "reg-fp-null-args-declines", "neg-fp-all-null-declines", "neg-fp-null-reps-declines", "reg-bytepack-null-lifted-formal", "pos-bytepack-lifted-formal", "reg-unpack-wrong-kind-refused", "neg-unpack-null-kind-refused", "neg-unpack-two-results-refused", "pos-unpack-valid-kinds-emit", "reg-opt-null-con-key-empty", "pos-opt-single-guard-kept", "neg-opt-conflicting-cons-empty", "reg-jarasm-lowercase-sig-stripped", "pos-jarasm-lib-and-manifest-kept")

def _jdk():
    home = Path(os.environ.get("JAVA_HOME", ""))
    if (home / "bin" / "javac").is_file():
        return home / "bin"
    hits = sorted(Path("/nix/store").glob("*-temurin-bin-25*/bin/javac")) if Path("/nix/store").is_dir() else []
    if hits:
        return hits[-1].parent
    w = shutil.which("javac")
    return Path(w).parent if w else None

class W295Triad(unittest.TestCase):
    def test_probe_legs(self):
        jdk = _jdk()
        if jdk is None or not CPJAR.is_file() or not RTS.is_dir():
            raise unittest.SkipTest("needs JDK and built compiler/rts jars")
        with tempfile.TemporaryDirectory(prefix="w295-", dir="/tmp") as td:
            src = Path(td) / "W295Probe.java"
            src.write_text(PROBE, encoding="utf-8")
            sources = [src] + [CSRC / n for n in OWNED]
            classes = cached_javac(sources, classpath=[CPJAR, RTS], javac_bin=str(jdk / "javac"))
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([str(jdk / "java"), "-cp", f"{classes}:{CPJAR}:{RTS}", "ghcjvm.compiler.W295Probe"], capture_output=True, text=True, timeout=180, env=env, cwd=str(ROOT))
        self.assertEqual(out.returncode, 0, out.stdout[-1500:] + out.stderr[-600:])
        for leg in LEGS:
            self.assertIn(f"ok {leg}", out.stdout)

    def test_source_pins(self):
        fp = (CSRC / "ForeignPtrIntrinsic.java").read_text(encoding="utf-8")
        self.assertIn("W295 ForeignPtr Entry Guards", fp)
        self.assertIn("expects Addr#/reference/reference results", (CSRC / "UnpackClosureFamily.java").read_text(encoding="utf-8"))
        self.assertIn("W295 Case-Insensitive Jar Metadata", (CSRC / "JarAsm.java").read_text(encoding="utf-8"))
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)

if __name__ == "__main__":
    unittest.main()
