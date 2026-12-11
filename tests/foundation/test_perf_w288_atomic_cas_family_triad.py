#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-e05): atomic CAS family emitter fast lane.
Perf defect: every CAS/fetch emit paid a per-slot conditional bounds scan
(two compares + branch per slot, plus a helper call) inside checked().
Fix: accumulate slots branchlessly into one OR word, test once
((slotOr >>> 16) != 0 subsumes negative and >0xFFFF, JVMS max_locals u2);
only a bad word cold-delegates to the attributed refuseSlot/checkSlots scanner. Emitted bytecode is byte-identical, so RTS VarHandle seq-cst
ordering (INV-RTS-004) is untouched. Regression: exact arity texts.
Positive: ByteArray CAS witnesses + contended fetchAdd, OffAddr/
AddrPointer stubs verify (casWord/casAddr pinned), slot 65535 admits,
2k classfile emit loop. Negative: negative/65536/MIN_VALUE slots and
null builder/slots refuse attributedly.
"""
from __future__ import annotations
import os, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
WORK = ROOT / ".build" / "w288-e05"
COMP = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
FAMS = [COMP / n for n in ("ByteArrayAtomicFamily.java", "AddrPointerAtomicFamily.java", "OffAddrAtomicFamily.java")]
JAVA = r'''
import ghcjvm.compiler.*;
import ghcjvm.rts.*;
import java.lang.classfile.*; import java.lang.constant.*; import java.lang.invoke.*;
import java.nio.charset.StandardCharsets;
import java.util.function.Consumer; import static java.lang.constant.ConstantDescs.*;
public class Harness {
  static void ck(boolean c, String n) { if (!c) throw new AssertionError(n); }
  static Primops.Emitter emBA(String op) { return new ByteArrayAtomicFamily().emitters().get(op); }
  static Primops.Emitter emOff(String op) { return new OffAddrAtomicFamily().emitters().get(op); }
  static Primops.Emitter emPtr(String op) { return new AddrPointerAtomicFamily().emitters().get(op); }
  static String err(Primops.Emitter e, int[] a, int[] r) {
    try { ClassFile.of().build(ClassDesc.of("W288Probe"), clb -> clb.withMethodBody("p",
        MethodTypeDesc.of(CD_void), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> { e.emit(cb, a, r); cb.return_(); })); return "emitted"; }
    catch (IllegalArgumentException ex) { return ex.getMessage(); } }
  static String errNull(Primops.Emitter e, int[] a, int[] r) {
    try { e.emit(null, a, r); return "emitted"; } catch (IllegalArgumentException ex) { return ex.getMessage(); } }
  static MethodHandle stub(String name, String target, Class<?> ret, Class<?>[] ps,
      MethodTypeDesc mt, Primops.Emitter e, int[] a, int[] r, Consumer<CodeBuilder> tail) throws Throwable {
    byte[] b = ClassFile.of().build(ClassDesc.of(name), clb -> clb.withMethodBody("op", mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> { e.emit(cb, a, r); tail.accept(cb); }));
    ck(ClassFile.of().verify(b).isEmpty(), "verify-" + name);
    ck(new String(b, StandardCharsets.ISO_8859_1).contains(target), "target-" + name);
    var lk = MethodHandles.lookup().defineHiddenClass(b, true);
    return lk.findStatic(lk.lookupClass(), "op", MethodType.methodType(ret, ps)); }
  public static void main(String[] z) throws Throwable {
    switch (z[0]) {
      case "regression" -> {
        ck(err(emBA("casIntArray#"), new int[] {0, 1, 2}, new int[] {0})
            .equals("bytearrayatomic casIntArray# emitter physical slot arity: saw (3,1), want (4,1)"), "ba-arity");
        ck(err(emOff("atomicCasWordAddr#"), new int[] {0, 1}, new int[] {0})
            .equals("offaddratomic cas:atomic emitter physical slot arity: saw (2,1), want (3,1)"), "off-arity");
        ck(err(emPtr("atomicCasAddrAddr#"), new int[] {0, 1}, new int[] {0})
            .equals("addrpointeratomic atomicCasAddrAddr# emitter physical slot arity: saw (2,1), want (3,1)"), "ptr-arity"); }
      case "positive" -> positive();
      case "negative" -> negative();
      default -> throw new AssertionError("case"); }
    System.out.println("CASE-OK " + z[0]); }
  static void positive() throws Throwable {
    var cas = stub("W288Cas", "casWord", long.class, new Class<?>[] {Object.class, long.class, long.class, long.class},
        MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long, CD_long), emBA("casIntArray#"),
        new int[] {0, 1, 3, 5}, new int[] {7}, cb -> { cb.lload(7); cb.lreturn(); });
    ByteArray b = ByteArrayOps.newByteArray(8);
    ck((long) cas.invokeExact((Object) b, 0L, 0L, 41L) == 0L, "cas-win-witness");
    ck((long) cas.invokeExact((Object) b, 0L, 0L, 99L) == 41L, "cas-lose-witness");
    ck(ByteArrayOps.atomicReadWord(b, 0) == 41L, "cas-value");
    var fa = stub("W288Fa", "fetchAddWord", long.class, new Class<?>[] {Object.class, long.class, long.class},
        MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long), emBA("fetchAddIntArray#"),
        new int[] {0, 1, 3}, new int[] {5}, cb -> { cb.lload(5); cb.lreturn(); });
    Thread[] ts = new Thread[8]; long[] acc = {0};
    for (int t = 0; t < ts.length; t++) { ts[t] = new Thread(() -> {
      try { for (int i = 0; i < 5000; i++) acc[0] += (long) fa.invokeExact((Object) b, 0L, 1L); }
      catch (Throwable e) { throw new AssertionError(e); } }); ts[t].start(); }
    for (Thread t : ts) t.join();
    ck(ByteArrayOps.atomicReadWord(b, 0) == 40041L, "fetchadd-total");
    ClassDesc cdAddr = ClassDesc.of("ghcjvm.rts.Addr");
    stub("W288Off", "casWord", long.class, new Class<?>[] {Addr.class, long.class, long.class},
        MethodTypeDesc.of(CD_long, cdAddr, CD_long, CD_long), emOff("atomicCasWordAddr#"),
        new int[] {0, 1, 3}, new int[] {5}, cb -> { cb.lload(5); cb.lreturn(); });
    stub("W288Ptr", "casAddr", Addr.class, new Class<?>[] {Addr.class, Addr.class, Addr.class},
        MethodTypeDesc.of(cdAddr, cdAddr, cdAddr, cdAddr), emPtr("atomicCasAddrAddr#"),
        new int[] {0, 1, 2}, new int[] {3}, cb -> { cb.aload(3); cb.areturn(); });
    ck(err(emBA("casIntArray#"), new int[] {0, 1, 3, 65535}, new int[] {7}).equals("emitted"), "slot-65535");
    var e = emBA("casIntArray#"); int[] a = {0, 1, 3, 5}, r = {7};
    var mtCas = MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long, CD_long);
    long t0 = System.nanoTime(); int total = 0;
    for (int i = 0; i < 2000; i++) { byte[] bb = ClassFile.of().build(ClassDesc.of("W288Loop"),
        clb -> clb.withMethodBody("op", mtCas, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> { e.emit(cb, a, r); cb.lload(7); cb.lreturn(); })); total += bb.length; }
    ck(total > 0, "emit-loop-total"); System.out.println("emit-loop-ms " + (System.nanoTime() - t0) / 1_000_000); }
  static void negative() {
    ck(err(emBA("casIntArray#"), new int[] {0, -1, 3, 5}, new int[] {7})
        .equals("bytearrayatomic casIntArray# emitter bad physical slot: saw -1, want [0, 65535]"), "ba-neg");
    ck(err(emBA("casIntArray#"), new int[] {0, 1, 3, 65536}, new int[] {7}).contains("saw 65536"), "ba-big");
    ck(err(emBA("casIntArray#"), new int[] {0, 1, 3, 5}, new int[] {Integer.MIN_VALUE}).contains("saw -2147483648"), "ba-min");
    ck(errNull(emBA("casIntArray#"), new int[] {0, 1, 3, 5}, new int[] {7})
        .equals("bytearrayatomic casIntArray# emitter null CodeBuilder"), "ba-nullcb");
    ck(err(emBA("casIntArray#"), null, new int[] {7}).contains("saw (-1,1)"), "ba-nullslots");
    ck(err(emOff("atomicCasWordAddr#"), new int[] {0, 65536, 3}, new int[] {5})
        .equals("offaddratomic cas:atomic emitter slot index out of bounds: arg 1 saw 65536, want [0, 65535]"), "off-big");
    ck(errNull(emOff("atomicCasWordAddr#"), new int[] {0, 1, 3}, new int[] {5}).contains("saw null carrier or slots"), "off-nullcb");
    ck(err(emPtr("atomicCasAddrAddr#"), new int[] {0, 1, 2}, new int[] {-1})
        .equals("addrpointeratomic atomicCasAddrAddr# emitter slot index out of bounds: result 0 saw -1, want [0, 65535]"), "ptr-neg");
    ck(err(emPtr("atomicCasAddrAddr#"), null, new int[] {0}).contains("saw null carrier or slots"), "ptr-nullslots"); }
}
'''
class W288AtomicCasTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.javac = resolve_javac(); cls.java = str(Path(cls.javac).parent / "java")
        assert Path(cls.java).is_file(), "java sibling of javac not found"
        build = subprocess.run([sys.executable, "scripts/jvm_module_build_fast.py", "compiler"],
                               cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, (build.stdout + build.stderr)[-2000:]
        WORK.mkdir(parents=True, exist_ok=True); src = WORK / "Harness.java"; src.write_text(JAVA, encoding="utf-8")
        cls.classes = cached_javac([src], classpath=[ROOT / ".build" / "jvm" / "rts",
                                       ROOT / ".build" / "jvm" / "compiler"], javac_bin=cls.javac, timeout_s=300)
        cls.cp = os.pathsep.join(map(str, [cls.classes, ROOT / ".build" / "jvm" / "rts", ROOT / ".build" / "jvm" / "compiler"]))
    def run_case(self, case: str) -> None:
        p = subprocess.run([self.java, "--enable-native-access=ALL-UNNAMED", "-cp", self.cp, "Harness", case],
                           cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout[-2000:] + p.stderr[-2000:]); self.assertIn(f"CASE-OK {case}", p.stdout)
    def test_regression_exact_arity_texts(self) -> None: self.run_case("regression")
    def test_positive_real_cas_and_emit_loop(self) -> None: self.run_case("positive")
    def test_negative_fail_closed(self) -> None: self.run_case("negative")
    def test_branchless_fast_lane_pinned(self) -> None:
        for path in FAMS:
            text = path.read_text(encoding="utf-8")
            self.assertIn("(slotOr >>> 16) != 0", text, f"no branchless lane: {path.name}")
            self.assertNotIn("compareAndExchange", text, f"emitter bypasses RTS lane: {path.name}")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
