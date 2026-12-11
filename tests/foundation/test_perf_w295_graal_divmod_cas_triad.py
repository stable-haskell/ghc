#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w295-e01): Graal divmod/CAS/Show fast lanes.
Defect: atomic-primops-cas 13.51x -- emit guards paid two tableswitches
per CAS emit; BigNat probes paid per-limb walks; digit counts paid a
5-pass search; tiny Show paid unsigned divmods. Fix (INV-RTS-004
untouched: RTS VarHandle lanes own seq-cst ordering; fallbacks exact):
arity-specialized emit guards, view trim scan, lz-estimate digit count,
pair-table tiny Show, direct-view scalar loads.
Regression: digit/render oracles (seams + 0..200), quotRem vs BigInteger,
typed CAS descriptor. Positive: floor derivation, show, CAS win/lose +
contended fetchAdd. Negative: CCE, attributed refusals, declines null.
"""
from __future__ import annotations
import os, subprocess, sys, unittest; from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]; WORK = ROOT / ".build" / "w295-e01"
COMP = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"; RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
FAMS = [COMP / n for n in ("ByteArrayAtomicFamily.java", "AddrPointerAtomicFamily.java", "OffAddrAtomicFamily.java")]
JAVA = r'''
package ghcjvm.rts; import ghcjvm.compiler.*; import java.lang.classfile.*; import java.lang.constant.*; import java.lang.invoke.*;
import java.math.BigInteger; import java.nio.charset.StandardCharsets; import java.util.*;
import java.util.function.Consumer; import static java.lang.constant.ConstantDescs.*;
public class Harness {
  static Info info(int t) { return new Info(null, 0, 0, "T", 1, 0, 1, 0, t, new byte[0]); }
  static ByteArray ba(long... ls) { ByteArray b = new ByteArray(ls.length << 3); for (int i = 0; i < ls.length; i++) b.writeInt64(i << 3, ls[i]); return b; }
  static Con r1(int tag, long... ls) { return new Con.R1(info(tag), ba(ls)); }
  static void ck(boolean c, String n) { if (!c) throw new AssertionError(n); }
  static Primops.Emitter emBA(String op) { return new ByteArrayAtomicFamily().emitters().get(op); } static Primops.Emitter emOff(String op) { return new OffAddrAtomicFamily().emitters().get(op); }
  static Primops.Emitter emPtr(String op) { return new AddrPointerAtomicFamily().emitters().get(op); } static long[] limbsOf(BigInteger v) { int n = Math.max(1, (v.bitLength() + 63) / 64); long[] o = new long[n];
    BigInteger m = BigInteger.ONE.shiftLeft(64);
    for (int i = 0; i < n; i++) { BigInteger[] qr = v.divideAndRemainder(m); o[i] = qr[1].longValue(); v = qr[0]; } return o; }
  static BigInteger mag(long[] ls) { BigInteger v = BigInteger.ZERO; for (int i = ls.length - 1; i >= 0; i--) v = v.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(ls[i]))); return v; }
  static String err(Primops.Emitter e, int[] a, int[] r) { try { ClassFile.of().build(ClassDesc.of("ghcjvm.rts.W295Probe"), clb -> clb.withMethodBody("p",
        MethodTypeDesc.of(CD_void), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> { e.emit(cb, a, r); cb.return_(); })); return "emitted"; }
    catch (IllegalArgumentException ex) { return ex.getMessage(); } }
  static MethodHandle stub(String name, String target, Class<?> ret, Class<?>[] ps,
      MethodTypeDesc mt, Primops.Emitter e, int[] a, int[] r, Consumer<CodeBuilder> tail) throws Throwable {
    byte[] b = ClassFile.of().build(ClassDesc.of("ghcjvm.rts." + name), clb -> clb.withMethodBody("op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> { e.emit(cb, a, r); tail.accept(cb); }));
    ck(ClassFile.of().verify(b).isEmpty() && new String(b, StandardCharsets.ISO_8859_1).contains(target), "stub-" + name);
    var lk = MethodHandles.lookup().defineHiddenClass(b, true); return lk.findStatic(lk.lookupClass(), "op", MethodType.methodType(ret, ps)); }
  public static void main(String[] z) throws Throwable {
    switch (z[0]) { case "regression" -> regression(); case "positive" -> positive(); case "negative" -> negative(); default -> throw new AssertionError("case"); }
    System.out.println("CASE-OK " + z[0]); }
  static void regression() {
    List<Long> vals = new ArrayList<>(List.of(0L, 1L, 9L, 10L, 99L, 100L, 101L, Long.MAX_VALUE, Long.MIN_VALUE, -1L));
    for (long p = 10L; p <= Long.MAX_VALUE / 10L; p *= 10L) { vals.add(p - 1); vals.add(p); vals.add(p + 1); } vals.add(0x8AC7230489E7FFFFL); vals.add(0x8AC7230489E80000L);
    Random rnd = new Random(295); for (int i = 0; i < 300; i++) vals.add(rnd.nextLong());
    for (long u : vals) { String want = Long.toUnsignedString(u);
      ck(new String(BigNatFastArithShow.decimalBytesSingleUnsigned(u, false), StandardCharsets.US_ASCII).equals(want), "render-" + u); ck(BigNatFastArithShow.decimalDigitsUnsigned(u) == want.length(), "digits-" + u);
      if (u != 0L) ck(new String(BigNatFastArithShow.decimalBytesSingleUnsigned(u, true), StandardCharsets.US_ASCII).equals("-" + want), "negrender-" + u); }
    for (long u = 0; u <= 200; u++) {
      ck(new String(BigNatFastArithShow.decimalBytesSingleUnsigned(u, false), StandardCharsets.US_ASCII).equals(Long.toString(u)), "tiny-" + u); ck(new String(BigNatFastArithShow.decimalBytesSingleUnsigned(u, true), StandardCharsets.US_ASCII).equals(u == 0 ? "0" : "-" + u), "tinyneg-" + u); }
    BigInteger two64 = BigInteger.ONE.shiftLeft(64);
    BigInteger[] dividends = {two64.pow(3).subtract(BigInteger.ONE), two64.pow(2).add(BigInteger.valueOf(12345)), new BigInteger("340282366920938463463374607431768211455")};
    BigInteger[] divisors = {BigInteger.valueOf(97), two64.subtract(BigInteger.ONE), BigInteger.valueOf(Long.MAX_VALUE)};
    for (BigInteger av : dividends) for (BigInteger bv : divisors) { long[] al = limbsOf(av), bl = limbsOf(bv);
      if (al.length <= bl.length || al.length > 4 || bl.length > 3 || al.length <= 2) continue;
      long[][] qr = BigNatFastArithShow.quotRemTruncSmall(r1(2, al), r1(2, bl), al.length, bl.length); BigInteger[] want = av.divideAndRemainder(bv);
      ck(qr != null && mag(qr[0]).equals(want[0]) && mag(qr[1]).equals(want[1]), "qr-" + bv); }
    byte[] b = ClassFile.of().build(ClassDesc.of("ghcjvm.rts.W295Cas"), clb -> clb.withMethodBody("op",
        MethodTypeDesc.of(CD_long, ClassDesc.of("ghcjvm.rts.ByteArray"), CD_long, CD_long, CD_long),
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> { emBA("casIntArray#").emit(cb, new int[] {0, 1, 3, 5}, new int[] {7}); cb.lload(7); cb.lreturn(); }));
    String s = new String(b, StandardCharsets.ISO_8859_1); ck(s.contains("(Lghcjvm/rts/ByteArray;JJJ)J") && !s.contains("(Ljava/lang/Object;JJJ)J") && s.contains("casWord"), "typed-cas"); }
  static void positive() throws Throwable {
    var adj = BigNatFastArithShow.deriveFloorFromTrunc(new Con.W1(info(1), -7L), new Con.W1(info(1), 2L),
        new Con.W1(info(1), -3L), new Con.W1(info(1), -1L), info(1), info(2), info(3));
    ck(adj != null && ((Con.W1) adj.r0).w0 == -4L && ((Con.W1) adj.r1).w0 == 1L, "floor-derivation"); BigInteger v = BigInteger.ONE.shiftLeft(200).subtract(BigInteger.ONE);
    ck(new String(BigNatOps.integerToStringBytes(r1(2, limbsOf(v))), StandardCharsets.US_ASCII).equals(v.toString()), "show200"); ck(BigNatOps.integerShowLength(r1(2, limbsOf(v))) == v.toString().length(), "showlen200");
    var cas = stub("W295CasObj", "casWord", long.class, new Class<?>[] {Object.class, long.class, long.class, long.class},
        MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long, CD_long), emBA("casIntArray#"),
        new int[] {0, 1, 3, 5}, new int[] {7}, cb -> { cb.lload(7); cb.lreturn(); });
    ByteArray arr = ByteArrayOps.newByteArray(8); ck((long) cas.invokeExact((Object) arr, 0L, 0L, 41L) == 0L, "cas-win");
    ck((long) cas.invokeExact((Object) arr, 0L, 0L, 99L) == 41L, "cas-lose"); ck(ByteArrayOps.atomicReadWord(arr, 0) == 41L, "cas-value");
    var fa = stub("W295Fa", "fetchAddWord", long.class, new Class<?>[] {Object.class, long.class, long.class},
        MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long), emBA("fetchAddIntArray#"),
        new int[] {0, 1, 3}, new int[] {5}, cb -> { cb.lload(5); cb.lreturn(); });
    Thread[] ts = new Thread[4]; for (int t = 0; t < ts.length; t++) { ts[t] = new Thread(() -> {
      try { for (int i = 0; i < 2000; i++) { long ign = (long) fa.invokeExact((Object) arr, 0L, 1L); } } catch (Throwable e) { throw new AssertionError(e); } }); ts[t].start(); }
    for (Thread t : ts) t.join(); ck(ByteArrayOps.atomicReadWord(arr, 0) == 8041L, "fetchadd-total");
    stub("W295Off", "casWord", long.class, new Class<?>[] {Addr.class, long.class, long.class},
        MethodTypeDesc.of(CD_long, ClassDesc.of("ghcjvm.rts.Addr"), CD_long, CD_long), emOff("atomicCasWordAddr#"),
        new int[] {0, 1, 3}, new int[] {5}, cb -> { cb.lload(5); cb.lreturn(); });
    stub("W295Ptr", "casAddr", Addr.class, new Class<?>[] {Addr.class, Addr.class, Addr.class},
        MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Addr"), ClassDesc.of("ghcjvm.rts.Addr"), ClassDesc.of("ghcjvm.rts.Addr"), ClassDesc.of("ghcjvm.rts.Addr")),
        emPtr("atomicCasAddrAddr#"), new int[] {0, 1, 2}, new int[] {3}, cb -> { cb.aload(3); cb.areturn(); });
    ck(err(emBA("casIntArray#"), new int[] {0, 1, 3, 65535}, new int[] {7}).equals("emitted"), "slot-65535"); }
  static void negative() throws Throwable {
    var cas = stub("W295Neg", "casWord", long.class, new Class<?>[] {Object.class, long.class, long.class, long.class},
        MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long, CD_long), emBA("casIntArray#"),
        new int[] {0, 1, 3, 5}, new int[] {7}, cb -> { cb.lload(7); cb.lreturn(); });
    boolean cce = false; try { long ign = (long) cas.invokeExact((Object) "not-a-bytearray", 0L, 0L, 1L); } catch (ClassCastException e) { cce = true; }
    ck(cce, "wrong-carrier-cce");
    ck(err(emBA("casIntArray#"), new int[] {0, 1, 2}, new int[] {0}).equals("bytearrayatomic casIntArray# emitter physical slot arity: saw (3,1), want (4,1)"), "ba-arity"); ck(err(emBA("casIntArray#"), new int[] {0, -1, 3, 5}, new int[] {7}).equals("bytearrayatomic casIntArray# emitter bad physical slot: saw -1, want [0, 65535]"), "ba-neg");
    ck(err(emBA("casIntArray#"), new int[] {0, 1, 3, 65536}, new int[] {7}).contains("saw 65536"), "ba-big");
    String nullMsg; try { emBA("casIntArray#").emit(null, new int[] {0, 1, 3, 5}, new int[] {7}); nullMsg = "emitted"; }
      catch (IllegalArgumentException ex) { nullMsg = ex.getMessage(); }
    ck(nullMsg.equals("bytearrayatomic casIntArray# emitter null CodeBuilder"), "ba-nullcb");
    ck(err(emOff("atomicCasWordAddr#"), new int[] {0, 1}, new int[] {0}).equals("offaddratomic cas:atomic emitter physical slot arity: saw (2,1), want (3,1)"), "off-arity"); ck(err(emOff("atomicCasWordAddr#"), new int[] {0, 65536, 3}, new int[] {5}).equals("offaddratomic cas:atomic emitter slot index out of bounds: arg 1 saw 65536, want [0, 65535]"), "off-big");
    ck(err(emPtr("atomicCasAddrAddr#"), new int[] {0, 1}, new int[] {0}).equals("addrpointeratomic atomicCasAddrAddr# emitter physical slot arity: saw (2,1), want (3,1)"), "ptr-arity");
    ck(err(emPtr("atomicCasAddrAddr#"), new int[] {0, 1, 2}, new int[] {-1}).equals("addrpointeratomic atomicCasAddrAddr# emitter slot index out of bounds: result 0 saw -1, want [0, 65535]"), "ptr-neg");
    ck(err(emPtr("atomicCasAddrAddr#"), null, new int[] {0}).contains("saw null carrier or slots"), "ptr-nullslots"); ck(BigNatFastArithShow.quotRemTruncSmall(r1(2, 5L), r1(2, 7L), 1, 1) == null, "qr-decline-lt");
    ck(BigNatFastArithShow.quotRemTruncSmall(r1(2, 5L, 1L), r1(2, 7L), 2, 1) == null, "qr-decline-small");
    ck(BigNatFastArithShow.deriveFloorFromTrunc(new Con.W1(info(2), -1L), new Con.W1(info(1), 2L),
        new Con.W1(info(1), -3L), new Con.W1(info(1), -1L), info(1), info(2), info(3)) == null, "floor-decline-badtag");
    ck(BigNatFastArithShow.deriveFloorFromTrunc(new Con.W1(info(1), -7L), new Con.W1(info(1), 2L),
        null, new Con.W1(info(1), -1L), info(1), info(2), info(3)) == null, "floor-decline-nullq"); }
}
'''
class W295Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.javac = resolve_javac(); cls.java = str(Path(cls.javac).parent / "java")
        assert Path(cls.java).is_file(), "java sibling of javac not found"
        pairs = ((RTS / "BigNatFastArithShow.java", ROOT / ".build/jvm/rts/ghcjvm/rts/BigNatFastArithShow.class"),
                 (FAMS[0], ROOT / ".build/jvm/compiler/ghcjvm/compiler/ByteArrayAtomicFamily.class"))
        if any(not c.is_file() or c.stat().st_mtime_ns < p.stat().st_mtime_ns for p, c in pairs):
            p = subprocess.run(["make", "rts-build-fast", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        WORK.mkdir(parents=True, exist_ok=True); src = WORK / "Harness.java"; src.write_text(JAVA, encoding="utf-8")
        cls.classes = cached_javac([src, *FAMS], classpath=[ROOT / ".build" / "jvm" / "rts", ROOT / ".build" / "jvm" / "compiler"], javac_bin=cls.javac, timeout_s=300)
        cls.cp = os.pathsep.join(map(str, [cls.classes, ROOT / ".build" / "jvm" / "rts", ROOT / ".build" / "jvm" / "compiler"]))
    def run_case(self, case: str) -> None:
        p = subprocess.run([self.java, "--enable-native-access=ALL-UNNAMED", "-cp", self.cp, "ghcjvm.rts.Harness", case], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout[-2000:] + p.stderr[-2000:]); self.assertIn(f"CASE-OK {case}", p.stdout)
    def test_regression_oracles_and_typed_cas(self) -> None: self.run_case("regression")
    def test_positive_floor_show_cas_fetchadd(self) -> None: self.run_case("positive")
    def test_negative_fail_closed(self) -> None: self.run_case("negative")
    def test_fast_lane_pins(self) -> None:
        for path in FAMS:
            text = path.read_text(encoding="utf-8")
            self.assertIn("W295-01", text, f"no w295 guard note: {path.name}")
            self.assertIn("(slotOr >>> 16) != 0", text, f"no branchless test: {path.name}")
            self.assertNotIn("switch (wantResults)", text, f"per-emit results switch remains: {path.name}")
            self.assertNotIn("compareAndExchange", text, f"emitter bypasses RTS lane: {path.name}")
        fast = (RTS / "BigNatFastArithShow.java").read_text(encoding="utf-8")
        for pin in ("SMALL_PAIRS", "numberOfLeadingZeros(u)", "vw[n - 1] == 0L"): self.assertIn(pin, fast, pin)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
