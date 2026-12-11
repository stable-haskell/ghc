#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w284-s3c: tight-worker slot reuse + CP trim, budget gates kept.

Pre-fix `Method.alloc` never rewound: mutually exclusive eager-case arms in
tight workers (`$pure`/`$direct`/optimistic-eager) each allocated fresh temps,
so maxLocals (and every auto StackMap frame's locals list) grew by the SUM of
arm temps though one arm runs; small word literals also paid a two-slot
CP Long `ldc` per compare. Fix (Note [Sibling-Arm Slot Rewind]): checkpoint
after locals live across arms, rewind between arms (result slot and merge
reads are pre-checkpoint; provenance maps are identity-keyed so a reused
slot number under a fresh Local never collides), and `loadWordConstant`
emits iconst+i2l for -1..5 (no CP Long), ldc otherwise. Rewind never crosses
a case boundary. POOL_SAFE/METHODS_SAFE (60000) Stage-1 gating in compile()
is untouched and still refuses before ClassFile.build (oversized modules
like Data.Sequence.Internal).
Positive (+): slot numbers repeat across rewound arms; iconst values -1..5
carry zero CP Longs and evaluate exactly; 6/-2/99 keep one Long. Negative
(-): checkpoints 1 and beyond next fail closed leaving next unchanged;
60001 pool / 60001 methods throw the Stage-1 POOL_SAFE/METHODS_SAFE refusal.
Regression: pre-fix shapes (no checkpoint API, ldc-per-literal, no Note)
fail the structural legs.
"""
from __future__ import annotations
import glob, os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CG = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
CTX = ROOT / "jvm/compiler/src/ghcjvm/compiler/CodegenCtx.java"
COMP = ROOT / ".build/jvm/compiler"; RTS = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.compiler;
import java.lang.classfile.*; import java.lang.classfile.constantpool.LongEntry;
import java.lang.constant.*; import java.lang.reflect.*; import sun.misc.Unsafe;
public final class W284S3cCheck {
  static void ok(String n, boolean b) { System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  static Unsafe unsafe() throws Exception { Field f = Unsafe.class.getDeclaredField("theUnsafe"); f.setAccessible(true); return (Unsafe) f.get(null); }
  static final class L extends ClassLoader { Class<?> def(String n, byte[] b) { return defineClass(n, b, 0, b.length); } }
  static byte[] build(Method lwc, long w, String cn) throws Exception {
    return ClassFile.of().build(ClassDesc.of(cn), clb -> clb.withMethodBody("f",
      MethodTypeDesc.of(ConstantDescs.CD_long), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
      cb -> { try { lwc.invoke(null, cb, w); } catch (ReflectiveOperationException e) { throw new RuntimeException(e); } cb.lreturn(); }));
  }
  static long longs(byte[] b) { var cp = ClassFile.of().parse(b).constantPool(); long n = 0;
    for (int i = 1; i < cp.size(); i++) { if (cp.entryByIndex(i) instanceof LongEntry) { n++; i++; } } return n; }
  public static void main(String[] a) throws Exception {
    Unsafe u = unsafe(); Class<?> mc = Class.forName("ghcjvm.compiler.Codegen$Method");
    Codegen.Method m = (Codegen.Method) u.allocateInstance(mc);
    long off = u.objectFieldOffset(mc.getDeclaredField("next")); u.putInt(m, off, 2);
    ok("w284s3c.arm-first-slot", m.alloc(false).slot() == 2);
    int cp = m.slotCheckpoint(); ok("w284s3c.checkpoint", cp == 4);
    ok("w284s3c.arm-temps", m.alloc(false).slot() == 4 && m.alloc(true).slot() == 6);
    m.rewindSlots(cp);
    ok("w284s3c.sibling-reuse", m.alloc(false).slot() == 4 && m.alloc(true).slot() == 6);
    int before = m.slotCheckpoint();
    boolean lo = false, hi = false;
    try { m.rewindSlots(1); } catch (Codegen.Failure e) { lo = e.getMessage().contains("outside [2,"); }
    try { m.rewindSlots(before + 2); } catch (Codegen.Failure e) { hi = e.getMessage().contains("outside [2,"); }
    ok("w284s3c.neg-checkpoints", lo && hi && m.slotCheckpoint() == before);
    Method lwc = Codegen.class.getDeclaredMethod("loadWordConstant", CodeBuilder.class, long.class); lwc.setAccessible(true);
    for (long w : new long[] {-1, 0, 1, 3, 5}) {
      byte[] b = build(lwc, w, "w284.P" + (w + 2));
      Object v = new L().def("w284.P" + (w + 2), b).getMethod("f").invoke(null);
      ok("w284s3c.iconst-" + w, longs(b) == 0 && (Long) v == w);
    }
    for (long w : new long[] {-2, 6, 99}) {
      byte[] b = build(lwc, w, "w284.Q" + (w + 3));
      Object v = new L().def("w284.Q" + (w + 3), b).getMethod("f").invoke(null);
      ok("w284s3c.ldc-" + w, longs(b) == 1 && (Long) v == w);
    }
    ok("w284s3c.safe-constants", ClassLimits.POOL_SAFE == 60000 && ClassLimits.METHODS_SAFE == 60000);
    ClassLimits.requireStage1Footprint(null, 60000, 60000);
    String poolMsg = "", methMsg = "";
    try { ClassLimits.requireStage1Footprint("Data.Sequence.Internal", 60001, 0); } catch (Codegen.Failure e) { poolMsg = e.getMessage(); }
    try { ClassLimits.requireStage1Footprint(null, 0, 60001); } catch (Codegen.Failure e) { methMsg = e.getMessage(); }
    ok("w284s3c.neg-oversize", poolMsg.contains("POOL_SAFE=60000") && poolMsg.contains("Data.Sequence.Internal")
        && methMsg.contains("METHODS_SAFE=60000"));
    System.out.println("w284s3c all cases passed");
  }
}
"""
def _jdk() -> Path:
    h = os.environ.get("JAVA_HOME", "")
    if h and (Path(h) / "bin/javac").is_file(): return Path(h)
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/javac"))
    return Path(hits[-1]).parent.parent if hits else Path("/usr/libexec/java_home")
class W284S3cTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.jdk = _jdk(); cls.tmp = tempfile.TemporaryDirectory(prefix="w284s3c-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W284S3cCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS], extra_flags=("-nowarn",), javac_bin=str(cls.jdk / "bin/javac"))
    def test_regression_structure(self) -> None:
        cg, ctx = CG.read_text(encoding="utf-8"), CTX.read_text(encoding="utf-8")
        self.assertIn("Note [Sibling-Arm Slot Rewind]", cg); self.assertIn("Note [Sibling-Arm Slot Rewind Ctx Surface]", ctx)
        self.assertEqual(cg.count("this.ctx.slotCheckpoint(m)"), 3); self.assertEqual(cg.count("this.ctx.rewindSlots(m, armBase)"), 5)
        self.assertEqual(cg.count("loadWordConstant("), 4); self.assertIn("cb.iconst_m1()", cg)
        self.assertLess(cg.index("requireStage1Footprint(ownerPretty, poolFloorEstimate("), cg.index("ClassFile.of().build(thisClass"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        p = subprocess.run([str(self.jdk / "bin/java"), "-Xverify:all", "-cp", f"{self.cp}{os.pathsep}{COMP}{os.pathsep}{RTS}",
                            "ghcjvm.compiler.W284S3cCheck"], capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for mk in ("ok w284s3c.arm-first-slot", "ok w284s3c.checkpoint", "ok w284s3c.arm-temps", "ok w284s3c.sibling-reuse",
                   "ok w284s3c.neg-checkpoints", "ok w284s3c.iconst--1", "ok w284s3c.iconst-0", "ok w284s3c.iconst-5",
                   "ok w284s3c.ldc--2", "ok w284s3c.ldc-99", "ok w284s3c.safe-constants", "ok w284s3c.neg-oversize",
                   "w284s3c all cases passed"):
            self.assertIn(mk, p.stdout)
if __name__ == "__main__": unittest.main()
