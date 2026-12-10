#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w272-s3c ffi/should_run RTS stable/weak/ForeignPtr/FunPtr.

Regression (fail pre-fix): settled ThunkW1/PrimResult thunks chased through
payloadIfIndirect named the shared marker singleton (stableptr003 scalar
shapes collided onto one StableName); addCFinalizerToWeak# refused the pinned
&free label without ghcjvm.allowUserFfi (fptr01/fptr02 faulted), and the
libc-free leg ignored flag, freeing ptr instead of env for flag-1 finalizers.
Positive: StableName identity/toInt, settled-thunk chase, stableptr005
make/free/remake + eq/deRef, weak001 Addr-key mk across the registry trigger,
&free flag0 frees ptr / flag1 frees env, createAdjustor stub builds and
freeHaskellFunPtr releases once. Negative: null/junk carriers, stale/double
StablePtrs, unknown/bad-flag C finalizers all refuse.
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
public final class W272FfiStableWeakProbe {
  static int fails = 0;
  static void check(String n, boolean c, String d) {
    System.out.println((c ? "PASS " : "FAIL ") + n + " " + d); if (!c) fails++;
  }
  static void refuses(String n, Runnable r) {
    try { r.run(); check(n, false, "no-throw"); }
    catch (IllegalStateException e) { check(n, true, "refused"); }
  }
  static final Object UNIT = new Con.C0(Info.constructor("W272.Unit", 1, new byte[0]));
  static final Info BOX = Info.constructor("W272.Box", 1, new byte[] {Abi.REP_REF});
  static final Info WBOX = Info.constructor("W272.Int", 1, new byte[] {Abi.REP_WORD});
  static final class PlainCode extends Code {
    public int run(int l, Fiber f) { return Abi.DONE; } public Info info(int l) { return null; }
  }
  static Thunk.ThunkW1 settledW1(long v) {
    Thunk.ThunkW1[] h = new Thunk.ThunkW1[1];
    Code c = new Code() {
      public int run(int l, Fiber f) { h[0].updateW1(v); return Abi.DONE; }
      public Info info(int l) { return null; } };
    Thunk.ThunkW1 t = new Thunk.ThunkW1(Info.block(c, 0, Abi.THUNK, "w272-w1", 0, 0, 0, 0), WBOX);
    h[0] = t; Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false); t.claimUnevaluated(f); c.run(0, f); return t;
  }
  static Thunk.PrimResult settledPrim(long v) {
    Thunk.PrimResult[] h = new Thunk.PrimResult[1];
    Code c = new Code() {
      public int run(int l, Fiber f) { h[0].updatePrim(v); return Abi.DONE; }
      public Info info(int l) { return null; } };
    Thunk.PrimResult t = new Thunk.PrimResult(Info.block(c, 0, Abi.THUNK, "w272-pr", 0, 0, 0, 0));
    h[0] = t; Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false); t.claimUnevaluated(f); c.run(0, f); return t;
  }
  static boolean closed(Addr a) { return ((NativeSegment) a.owner).isClosed(); }
  static Fiber fiber() { Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false); f.pushInfo(Stop.frame(0, 1)); return f; }
  static Object action() {
    return Pap.ofFunction(Info.blockWithFormal(new PlainCode(), 0, Abi.FUNCTION, "w272-act", 0, 0, 1, 0, 0));
  }
  public static void main(String[] x) {
    Object p1 = new Con.R1(BOX, UNIT), p2 = new Con.R1(BOX, UNIT);
    Object n1 = StableTable.makeStableName(p1);
    check("sn-same", n1 == StableTable.makeStableName(p1), "same object one entry");
    check("sn-distinct", StableTable.makeStableName(p2) != n1, "distinct objects");
    check("sn-toint", StableTable.stableNameToInt(n1) == StableTable.stableNameToInt(StableTable.makeStableName(p1))
        && StableTable.stableNameToInt(n1) != StableTable.stableNameToInt(StableTable.makeStableName(p2)), "toInt identity");
    Thunk th = Thunk.of0(Info.block(new PlainCode(), 0, Abi.THUNK, "w272-th", 0, 0, 0, 0)); th.publish(p1);
    check("sn-settled-thunk", StableTable.makeStableName(th) == n1, "indirection chase");
    // Regression: settled scalar thunks must not collide on the marker singleton.
    Thunk.ThunkW1 w1a = settledW1(1), w1b = settledW1(2);
    check("sn-w1-distinct", w1a.isW1Evaluated() && StableTable.makeStableName(w1a) != StableTable.makeStableName(w1b), "settled distinct W1 thunks, distinct names");
    check("sn-w1-same", StableTable.makeStableName(w1a) == StableTable.makeStableName(w1a), "repeat naming stable"); Thunk.PrimResult pa = settledPrim(1), pb = settledPrim(2);
    check("sn-prim-distinct", pa.isPrimEvaluated() && StableTable.makeStableName(pa) != StableTable.makeStableName(pb), "settled distinct PrimResults, distinct names");
    check("sn-prim-same", StableTable.makeStableName(pa) == StableTable.makeStableName(pa), "repeat naming stable");
    refuses("sn-null", () -> StableTable.makeStableName(null));
    refuses("sn-toint-junk", () -> StableTable.stableNameToInt("junk")); refuses("sn-toint-null", () -> StableTable.stableNameToInt(null));
    // stableptr005 shape: make/free/remake, eq by carrier identity, deRef.
    Object a = StablePtrOps.make(p1), b = StablePtrOps.make(p2), c1 = StablePtrOps.make(p1), c2 = StablePtrOps.make(p1);
    check("sp-deref", StablePtrOps.deRef(a) == p1, "deRef A");
    check("sp-eq", StablePtrOps.equal(a, a) == 1L && StablePtrOps.equal(c1, c2) == 0L, "carrier identity, not payload");
    StablePtrOps.free(a); StablePtrOps.free(b); StablePtrOps.free(c1); StablePtrOps.free(c2);
    Object a2 = StablePtrOps.make(p1);
    check("sp005-remake", StablePtrOps.deRef(a2) == p1, "remake after freeing all");
    refuses("sp-stale-deref", () -> StablePtrOps.deRef(a)); refuses("sp-double-free", () -> StablePtrOps.free(a));
    refuses("sp-make-null", () -> StablePtrOps.make(null));
    refuses("sp-eq-junk", () -> StablePtrOps.equal(a2, "junk"));
    StablePtrOps.free(a2);
    // weak001 shape: Addr keys across the registry trigger fault nothing.
    Weak.resetForTest(); Fiber wf = fiber();
    boolean okAsm = true; String det = "";
    for (int i = 0; i < 300; i++) {
      Addr k = MallocOps.malloc(100);
      int st = Weak.mk(wf, k, k, action());
      if (st == Abi.FAULT) { okAsm = false; det = "fault@" + i; break; }
      if (st == Abi.YIELD) { det = "trigger@" + i; break; }
    }
    check("weak001-addr-key", okAsm, det);
    // ForeignPtr C finalizers via pinned &free (no allowUserFfi grant here).
    Addr freeFn = MallocOps.finalizerFreeAddress();
    Weak.resetForTest(); wf = fiber(); Weak.mkNoFinalizer(wf, p1, UNIT);
    Object weak = wf.r[0]; Addr data = MallocOps.malloc(24);
    int stAdd = Weak.addC(wf, freeFn, data, 0L, Addr.nullAddr(), weak);
    check("addfree-flag0-admit", stAdd == Abi.RETURN && wf.w[0] == 1, "st=" + stAdd);
    int stFin = Weak.finalizeExplicit(wf, weak);
    check("free-flag0-frees-ptr", stFin == Abi.RETURN && closed(data), "ptr freed");
    Weak.resetForTest(); wf = fiber(); Weak.mkNoFinalizer(wf, p1, UNIT); weak = wf.r[0];
    Addr env = MallocOps.malloc(24), data2 = MallocOps.malloc(24);
    stAdd = Weak.addC(wf, freeFn, data2, 1L, env, weak);
    check("addfree-flag1-admit", stAdd == Abi.RETURN && wf.w[0] == 1, "st=" + stAdd);
    stFin = Weak.finalizeExplicit(wf, weak);
    check("free-flag1-frees-env", stFin == Abi.RETURN && closed(env) && !closed(data2), "env freed, ptr kept");
    MallocOps.free(data2);
    // FunPtr: adjustor stub builds; freeHaskellFunPtr releases exactly once.
    Addr stub = (Addr) MallocOps.invokeForeign("createAdjustor", "()->addr",
        new Object[] {StablePtrOps.make("x"), Addr.nullAddr(),
            Addr.staticBytes("wpp".getBytes(java.nio.charset.StandardCharsets.UTF_8))});
    check("funptr-stub", stub != null, "adjustor built");
    MallocOps.freeHaskellFunPtr(stub);
    refuses("funptr-double-free", () -> MallocOps.freeHaskellFunPtr(stub));
    // Negative C-finalizer admission.
    Weak.resetForTest(); wf = fiber(); Weak.mkNoFinalizer(wf, p1, UNIT); weak = wf.r[0];
    check("addc-unknown-refuses", Weak.addC(wf, Addr.pure(424242L), Addr.nullAddr(), 0L, Addr.nullAddr(), weak) == Abi.FAULT, "pure junk fp");
    check("addc-junk-poolflag-refuses", Weak.addC(wf, "junk", Addr.nullAddr(), 0L, Addr.nullAddr(), weak) == Abi.FAULT
        && Weak.addC(wf, LibdwDisabled.poolReleaseAddress(), Addr.nullAddr(), 1L, Addr.nullAddr(), weak) == Abi.FAULT, "junk fp + no-libdw flag1");
    System.out.println(fails == 0 ? "W272_FFI_STABLE_WEAK_OK" : "FAILURES=" + fails);
    if (fails > 0) System.exit(1);
  }
}
"""
class RtsFfiStableWeakTriadTests(unittest.TestCase):
    def test_ffi_stable_weak(self):
        if not all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator")):
            self.skipTest("compiler/rts/validator not built (make *-build-fast)")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp) / "ghcjvm" / "rts"; td.mkdir(parents=True)
            src = td / "W272FfiStableWeakProbe.java"; src.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([src], [BUILD / "compiler", BUILD / "rts", BUILD / "validator"])
            r = subprocess.run(["java", "--enable-native-access=ALL-UNNAMED", "-cp", f"{cls}:{CP}",
                                "ghcjvm.rts.W272FfiStableWeakProbe"], capture_output=True, text=True, timeout=300)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("W272_FFI_STABLE_WEAK_OK", r.stdout)
if __name__ == "__main__":
    unittest.main()
