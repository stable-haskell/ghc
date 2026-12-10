#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w273-s3a <dynamic>/<wrapper> FFM + weak001/stableptr003.

Regression (fail pre-fix): invokeForeign("<wrapper>", ...) refused
"unresolved C symbol <wrapper>" (the ffi007 wrap leg reached the RTS with
no generic wrapper arm), and a <dynamic> call through a null FunPtr threw
the FFM IllegalArgumentException instead of the RTS REFUSED dialect.
Positive: dynamic to native &abs, dynamic to a void adjustor (ffi007
call_io shape), <wrapper> builds a stub the <dynamic> leg then invokes
and freeHaskellFunPtr releases once, weak001's 10000x mkWeakPtr+mkWeak
loop never faults and the pass reclaims dead Addr keys, stableptr003's
10000 carriers name identically across two passes with distinct ids.
Negative: null/junk dynamic targets and null/junk/malformed-sig wrapper
closures all refuse with IllegalStateException.
"""
import subprocess, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
BUILD = REPO / ".build" / "jvm"
CP = ":".join(str(BUILD / m) for m in ("compiler", "rts", "validator"))
PROBE = r"""
package ghcjvm.rts;
public final class W273DynWeakProbe {
  static int fails = 0; static boolean cbRan = false;
  static void check(String n, boolean c, String d) {
    System.out.println((c ? "PASS " : "FAIL ") + n + " " + d); if (!c) fails++; }
  static void refuses(String n, Runnable r) {
    try { r.run(); check(n, false, "no-throw"); }
    catch (IllegalStateException e) { check(n, true, "refused"); }
    catch (Throwable t) { check(n, false, "wrong-type " + t.getClass().getSimpleName()); } }
  static final Object UNIT = new Con.C0(Info.constructor("W273.Unit", 1, new byte[0]));
  static final Info BOX = Info.constructor("W273.Box", 1, new byte[] {Abi.REP_REF});
  static final Info WBOX = Info.constructor("W273.Int", 1, new byte[] {Abi.REP_WORD});
  static final class PlainCode extends Code {
    public int run(int l, Fiber f) { cbRan = true; return Abi.DONE; }
    public Info info(int l) { return null; } }
  static Thunk ioThunk() {
    return Thunk.of0(Info.block(new PlainCode(), 0, Abi.THUNK, "w273-io", 0, 0, 0, 0)); }
  static Object pap1() {
    return Pap.ofFunction(Info.blockWithFormal(new PlainCode(), 0, Abi.FUNCTION, "w273-pap", 0, 0, 1, 0, 0)); }
  static Addr cString(String s) {
    Addr a = MallocOps.malloc(s.length() + 1);
    for (int i = 0; i < s.length(); i++) a.writeInt8Off(i, (byte) s.charAt(i));
    a.writeInt8Off(s.length(), (byte) 0); return a; }
  static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false); f.pushInfo(Stop.frame(0, 1)); return f; }
  static Fiber parkOn(MVar m) {
    Fiber f = fresh(); f.next = ReEnter.frame();
    if (m.take(f) != Abi.BLOCK || f.state != FiberState.BLOCKED) throw new AssertionError("park");
    return f; }
  public static void main(String[] x) throws Exception {
    Object r = MallocOps.invokeForeign("<dynamic>", "addr,int32->int32",
        new Object[] {MallocOps.resolveLabel("abs"), -7L});
    check("dyn-native-abs", r instanceof Number n && n.longValue() == 7L, "r=" + r);
    // Regression: <wrapper> leg builds a stub; <dynamic> invokes it (ffi007).
    cbRan = false;
    Addr stub = (Addr) MallocOps.invokeForeign("<wrapper>", "lifted->void", new Object[] {ioThunk()});
    check("wrapper-stub", stub != null, "stub built");
    Object rv = MallocOps.invokeForeign("<dynamic>", "addr->void", new Object[] {stub});
    check("wrapper-dyn-void", rv == null && cbRan, "cbRan=" + cbRan);
    MallocOps.freeHaskellFunPtr(stub);
    refuses("wrapper-double-free", () -> MallocOps.freeHaskellFunPtr(stub));
    // Pinned createAdjustor void leg still serves through <dynamic>.
    cbRan = false; Addr typeAddr = cString("v");
    Addr adj = MallocOps.createAdjustor(StablePtrOps.make(ioThunk()), Addr.nullAddr(), typeAddr);
    check("dyn-adj-void", MallocOps.invokeForeign("<dynamic>", "addr->void",
        new Object[] {adj}) == null && cbRan, "cbRan=" + cbRan);
    MallocOps.freeHaskellFunPtr(adj); MallocOps.free(typeAddr);
    // Regression: null dynamic target refuses in the RTS dialect (not FFM IAE).
    refuses("dyn-null", () -> MallocOps.invokeForeign("<dynamic>", "addr->void",
        new Object[] {Addr.nullAddr()}));
    refuses("dyn-junk", () -> MallocOps.invokeForeign("<dynamic>", "addr->void",
        new Object[] {"junk"}));
    refuses("wrap-null", () -> MallocOps.invokeForeign("<wrapper>", "lifted->void",
        new Object[] {null}));
    refuses("wrap-junk", () -> MallocOps.invokeForeign("wrapper", "lifted->void",
        new Object[] {"junk"}));
    refuses("wrap-badsig", () -> MallocOps.invokeForeign("<wrapper>", "lifted,bogus->void",
        new Object[] {ioThunk()}));
    refuses("wrap-noarrow", () -> MallocOps.invokeForeign("<wrapper>", "liftedvoid",
        new Object[] {ioThunk()}));
    // weak001: 10000x (mkWeakPtr Nothing + addFinalizer mkWeak) never faults.
    Weak.resetForTest(); Fiber wf = fresh();
    Object nothing = new Con.C0(Info.constructor("W273.Nothing", 2, new byte[0]));
    int faults = 0, oks = 0;
    for (int i = 0; i < 10000; i++) {
      Addr k = MallocOps.malloc(100);
      if (Weak.mkNoFinalizer(wf, k, nothing) == Abi.FAULT) { faults++; break; }
      Object act = Thunk.of0(Info.block(new PlainCode(), 0, Abi.THUNK, "w273-fin", 0, 0, 0, 0));
      if (Weak.mk(wf, k, k, act) == Abi.FAULT) { faults++; break; }
      oks++; }
    check("weak001-loop", faults == 0 && oks == 10000 && Weak.registrySize() == 20000,
        "oks=" + oks + " size=" + Weak.registrySize());
    // Addr keys: live pass keeps, dead pass reclaims and sweeps.
    Weak.resetForTest(); Fiber mut = fresh(); Fiber parked = parkOn(new MVar());
    Addr k = MallocOps.malloc(100);
    Weak.mk(mut, k, k, pap1()); Weak w = (Weak) mut.r[0];
    WeakTrace.PassResult live = WeakTrace.runPass(parked,
        new RootSnapshot.Builder().addFiber(parked).statics(java.util.List.of(k)).build());
    WeakTrace.PassResult dead = WeakTrace.runPass(parked,
        new RootSnapshot.Builder().addFiber(parked).build());
    boolean missed = Weak.deRef(mut, w) == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY;
    check("weak001-addrkey-pass", !live.aborted && live.deaths == 0 && !dead.aborted
        && dead.deaths == 1 && missed && Weak.registrySize() == 0,
        "live=" + live.deaths + " dead=" + dead.deaths + " size=" + Weak.registrySize());
    // stableptr003: 10000 carriers, two passes, identical + distinct names.
    int mism = 0, coll = 0; java.util.HashSet<Long> ids = new java.util.HashSet<>();
    for (int i = 0; i < 10000; i++) {
      Object el = switch (i % 4) {
        case 0 -> new Con.R1(BOX, UNIT);
        case 1 -> settled();
        case 2 -> pap1();
        default -> new Con.W1(WBOX, (long) i); };
      Object n1 = StableTable.makeStableName(el);
      long a = StableTable.stableNameToInt(n1);
      if (StableTable.makeStableName(el) != n1) mism++;
      if (!ids.add(a)) coll++; }
    check("stableptr003-10000", mism == 0 && coll == 0, "mism=" + mism + " coll=" + coll);
    refuses("sn-null", () -> StableTable.makeStableName(null));
    refuses("sn-toint-junk", () -> StableTable.stableNameToInt("junk"));
    System.out.println(fails == 0 ? "W273_DYN_WEAK_OK" : "FAILURES=" + fails);
    if (fails > 0) System.exit(1);
  }
  static Thunk settled() { Thunk t = ioThunk(); t.publish(new Con.R1(BOX, UNIT)); return t; }
}
"""
class RtsFfiDynamicWeakTriadTests(unittest.TestCase):
    def test_ffi_dynamic_weak(self):
        if not all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator")):
            self.skipTest("compiler/rts/validator not built (make *-build-fast)")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp) / "ghcjvm" / "rts"; td.mkdir(parents=True)
            src = td / "W273DynWeakProbe.java"; src.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([src], [BUILD / "compiler", BUILD / "rts", BUILD / "validator"])
            r = subprocess.run(["java", "--enable-native-access=ALL-UNNAMED", "-cp", f"{cls}:{CP}",
                                "ghcjvm.rts.W273DynWeakProbe"], capture_output=True, text=True, timeout=300)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("W273_DYN_WEAK_OK", r.stdout)
if __name__ == "__main__":
    unittest.main()
