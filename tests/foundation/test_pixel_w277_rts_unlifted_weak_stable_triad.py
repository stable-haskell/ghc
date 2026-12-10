#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w277 unlifted StablePtr#/Weak# RTS backing.

Regression: a suspended Thunk finalizer action was published verbatim by
finalizeWeak#, so generated code casting the action lane to Closure died
ClassCastException; bare FUNCTION Info actions/keys faulted at mkWeak#;
word-lane StablePtr# carriers (Addr.pure(id)/Long id, its AddrRep shape)
refused at deRefStablePtr#/eqStablePtr# and in StablePtrCells stores.
Positive: MutableByteArray#/MutVar# keys admitted and pass-tracked (live
roots keep the weak, absent roots claim it), Thunk/Info actions publish as
Closure and run, word-lane carriers resolve by live id in Ops and cells.
Negative: unknown word-lane ids, junk keys, Con/RaiseClosure actions refuse.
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
import java.util.List;
public final class W277UnliftedProbe {
  static int fails = 0; static boolean thunkRan = false;
  static void check(String n, boolean c, String d) {
    System.out.println((c ? "PASS " : "FAIL ") + n + " " + d); if (!c) fails++;
  }
  static void refuses(String n, Runnable r) {
    try { r.run(); check(n, false, "no-throw"); }
    catch (IllegalStateException e) { check(n, true, "refused"); }
  }
  static final Object UNIT = new Con.C0(Info.constructor("W277.Unit", 1, new byte[0]));
  static final Info BOX = Info.constructor("W277.Box", 1, new byte[] {Abi.REP_REF});
  static final class PlainCode extends Code {
    public int run(int l, Fiber f) { thunkRan = true; return Abi.DONE; }
    public Info info(int l) { return null; }
  }
  static Fiber fiber() { Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false); f.pushInfo(Stop.frame(0, 1)); return f; }
  static Fiber parked() { Fiber p = fiber(); p.next = ReEnter.frame();
    if (new MVar().take(p) != Abi.BLOCK) throw new AssertionError("park"); return p; }
  static Object thunkAction() { return Thunk.of0(Info.block(new PlainCode(), 0, Abi.THUNK, "w277-th", 0, 0, 0, 0)); }
  static Object infoAction() { return Info.blockWithFormal(new PlainCode(), 0, Abi.FUNCTION, "w277-info", 0, 0, 1, 0, 0); }
  static Object papAction() { return Pap.ofFunction(Info.blockWithFormal(new PlainCode(), 0, Abi.FUNCTION, "w277-pap", 0, 0, 1, 0, 0)); }
  static WeakTrace.PassResult pass(Object... statics) throws Exception {
    Fiber pk = parked();
    var b = new RootSnapshot.Builder().addFiber(pk);
    if (statics.length > 0) b.statics(List.of(statics));
    return WeakTrace.runPass(pk, b.build());
  }
  public static void main(String[] x) throws Exception {
    ByteArray mba = ByteArrayOps.newByteArray(16);
    MutVar mv = new MutVar(UNIT); Object box = new Con.R1(BOX, UNIT);
    // Regression: Thunk action publishes as Closure (no ClassCastException) and runs.
    Weak.resetForTest(); Fiber f = fiber();
    int st = Weak.mk(f, mba, box, thunkAction());
    check("reg-thunk-action-admitted", st == Abi.RETURN, "st=" + st + " " + f.faultMessage());
    Weak w = (Weak) f.r[0]; Weak.finalizeExplicit(f, w);
    Object published = f.r[0];
    check("reg-thunk-action-is-closure", f.w[0] == 1 && published instanceof Closure, "cls=" + published.getClass().getName());
    Fiber run = fiber(); run.pushInfo(Stop.frame(0, 1));
    int ast = Apply.applyVoid(run, published);
    for (int i = 0; i < 16 && ast != Abi.DONE && ast != Abi.FAULT; i++) ast = Dispatcher.run(run);
    check("reg-thunk-action-runs", thunkRan, "ast=" + ast);
    // Regression: bare FUNCTION Info as action and as key/value.
    Weak.resetForTest(); f = fiber();
    st = Weak.mk(f, infoAction(), mba, infoAction());
    check("reg-info-action-key-admitted", st == Abi.RETURN, "st=" + st + " " + f.faultMessage());
    w = (Weak) f.r[0]; Weak.finalizeExplicit(f, w);
    check("reg-info-action-is-closure", f.w[0] == 1 && f.r[0] instanceof Closure, "flag=" + f.w[0]);
    // Positive: MutableByteArray#/MutVar# key tracking through the pass.
    Weak.resetForTest(); f = fiber(); Weak.mkNoFinalizer(f, mba, box);
    check("pos-mba-key-live", pass(mba).deaths == 0, "static mba roots the key");
    check("pos-mba-key-dead", pass().deaths == 1, "absent mba claims death");
    Weak.resetForTest(); f = fiber(); Weak.mk(f, mv, box, papAction());
    check("pos-mutvar-key-live", pass(mv).deaths == 0, "static mutvar roots the key");
    Weak.resetForTest(); f = fiber(); Weak.mkNoFinalizer(f, mba, box);
    check("pos-mba-via-mutvar-live", pass(new MutVar(mba)).deaths == 0, "mba reachable via MutVar contents");
    // Positive: word-lane StablePtr# carriers (AddrRep id) in Ops and cells.
    Object sp = StablePtrOps.make(mba); long id = ((StableTable.StablePtr) sp).id;
    check("pos-wordlane-deref", StablePtrOps.deRef(Addr.pure(id)) == mba && StablePtrOps.deRef(Long.valueOf(id)) == mba, "Addr/Long id both resolve");
    check("pos-wordlane-eq", StablePtrOps.equal(Addr.pure(id), sp) == 1L && StablePtrOps.equal(Long.valueOf(id), Addr.pure(id)) == 1L, "carrier identity");
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(16);
    StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 0, Addr.pure(id));
    StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 8, Long.valueOf(id));
    check("pos-cells-wordlane", StablePtrCells.readWord8ArrayAsStablePtr(pinned, 0) == sp
        && StablePtrCells.readWord8ArrayAsStablePtr(pinned, 8) == sp, "cells store/load identical carrier");
    Object spKey = sp;
    Weak.resetForTest(); f = fiber();
    check("pos-stableptr-key", Weak.mkNoFinalizer(f, spKey, box) == Abi.RETURN, "StablePtr(MBA) as weak key");
    StablePtrOps.free(Addr.pure(id));
    refuses("pos-wordlane-free-stale", () -> StablePtrOps.deRef(sp));
    // Negative: unknown ids and non-callable/junk shapes refuse closed.
    refuses("neg-wordlane-unknown-addr", () -> StablePtrOps.deRef(Addr.pure(1L << 40)));
    refuses("neg-wordlane-unknown-long", () -> StablePtrOps.deRef(Long.valueOf(1L << 40)));
    refuses("neg-cells-unknown-addr", () -> StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 0, Addr.pure(1L << 40)));
    Weak.resetForTest(); f = fiber();
    check("neg-con-action", Weak.mk(f, box, box, box) == Abi.FAULT, "Con data is not callable");
    check("neg-junk-key", Weak.mkNoFinalizer(f, "junk", box) == Abi.FAULT, "String key refused");
    Object rc = new Thunk.RaiseClosure(new HsException("W277.Ex", box));
    check("neg-raise-action", Weak.mk(f, box, box, rc) == Abi.FAULT, "RaiseClosure refused as action");
    System.out.println(fails == 0 ? "W277_UNLIFTED_OK" : "FAILURES=" + fails);
    if (fails > 0) System.exit(1);
  }
}
"""
class RtsUnliftedWeakStableTriadTests(unittest.TestCase):
    def test_unlifted_weak_stable(self):
        if not all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator")):
            self.skipTest("compiler/rts/validator not built (make *-build-fast)")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp) / "ghcjvm" / "rts"; td.mkdir(parents=True)
            src = td / "W277UnliftedProbe.java"; src.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([src], [BUILD / "compiler", BUILD / "rts", BUILD / "validator"])
            r = subprocess.run(["java", "--enable-native-access=ALL-UNNAMED", "-cp", f"{cls}:{CP}",
                                "ghcjvm.rts.W277UnliftedProbe"], capture_output=True, text=True, timeout=300)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("W277_UNLIFTED_OK", r.stdout)
if __name__ == "__main__":
    unittest.main()
