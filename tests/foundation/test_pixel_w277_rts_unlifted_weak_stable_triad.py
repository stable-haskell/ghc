#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w277 unlifted StablePtr#/Weak# RTS backing.

Regression: a suspended Thunk finalizer action was published verbatim by
finalizeWeak#, so generated code casting the action lane to Closure died
ClassCastException; bare FUNCTION Info actions/keys faulted at mkWeak#;
and (w277fix316, user-approved replacement of the numeric pure profile)
word-lane StablePtr# carriers (Addr.pure(id)/Long id, its AddrRep shape)
resolved by live id on the pure profile, so pure deRef/equal/free and
lifted cell writes accepted a bare numeric word as a carrier.
Positive: MutableByteArray#/MutVar# keys admitted and pass-tracked (live
roots keep the weak, absent roots claim it), Thunk/Info actions publish as
Closure and run; on the pure profile the genuine StablePtr object
derefs/compares/stores/loads and roots a weak key, while on the explicit
ghcjvm.allowUserFfi=true lane (restored in finally) the original
word-lane checks resolve, store, and free by live id.
Negative: on the pure profile Addr.pure(id)/Long(id) refuse at
deRef/equal/free and at lifted cell writes even for a live id, without
destroying the registered genuine carrier or freeing it; unknown ids,
junk keys, and Con/RaiseClosure actions refuse on every profile.
"""
from __future__ import annotations
import glob
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/rts/src"
TIMEOUT = 600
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
    // w277fix316: pure profile (allowUserFfi cleared) refuses numeric carriers
    // even for a live id; genuine object works; refusals destroy nothing.
    Object sp = StablePtrOps.make(mba); long id = ((StableTable.StablePtr) sp).id;
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(16);
    String prevProfile = System.getProperty("ghcjvm.allowUserFfi");
    try {
      System.clearProperty("ghcjvm.allowUserFfi");
      check("pos-genuine-deref", StablePtrOps.deRef(sp) == mba, "genuine carrier derefs pure");
      check("pos-genuine-eq", StablePtrOps.equal(sp, sp) == 1L, "genuine carrier equals itself pure");
      StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 0, sp);
      check("pos-genuine-cell", StablePtrCells.readWord8ArrayAsStablePtr(pinned, 0) == sp, "genuine carrier stores/loads pure");
      Object spKey = sp;
      Weak.resetForTest(); f = fiber();
      check("pos-stableptr-key", Weak.mkNoFinalizer(f, spKey, box) == Abi.RETURN, "StablePtr(MBA) as weak key");
      refuses("neg-pure-deref-addr", () -> StablePtrOps.deRef(Addr.pure(id)));
      refuses("neg-pure-deref-long", () -> StablePtrOps.deRef(Long.valueOf(id)));
      refuses("neg-pure-eq-addr", () -> StablePtrOps.equal(Addr.pure(id), sp));
      refuses("neg-pure-eq-long", () -> StablePtrOps.equal(sp, Long.valueOf(id)));
      refuses("neg-pure-free-addr", () -> StablePtrOps.free(Addr.pure(id)));
      refuses("neg-pure-free-long", () -> StablePtrOps.free(Long.valueOf(id)));
      check("neg-pure-carrier-live", StablePtrOps.deRef(sp) == mba, "refused pure frees did not destroy the carrier");
      refuses("neg-pure-write-addr", () -> StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 0, Addr.pure(id)));
      refuses("neg-pure-write-long", () -> StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 0, Long.valueOf(id)));
      check("neg-pure-cell-intact", StablePtrCells.readWord8ArrayAsStablePtr(pinned, 0) == sp, "refused pure writes did not destroy the registered carrier");
      // Negative: unknown ids and non-callable/junk shapes refuse closed.
      refuses("neg-wordlane-unknown-addr", () -> StablePtrOps.deRef(Addr.pure(1L << 40)));
      refuses("neg-wordlane-unknown-long", () -> StablePtrOps.deRef(Long.valueOf(1L << 40)));
      refuses("neg-cells-unknown-addr", () -> StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 0, Addr.pure(1L << 40)));
      Weak.resetForTest(); f = fiber();
      check("neg-con-action", Weak.mk(f, box, box, box) == Abi.FAULT, "Con data is not callable");
      check("neg-junk-key", Weak.mkNoFinalizer(f, "junk", box) == Abi.FAULT, "String key refused");
      Object rc = new Thunk.RaiseClosure(new HsException("W277.Ex", box));
      check("neg-raise-action", Weak.mk(f, box, box, rc) == Abi.FAULT, "RaiseClosure refused as action");
      // Positive (preserved): original word-lane checks, FFI lane only.
      String beforeFfi = System.getProperty("ghcjvm.allowUserFfi");
      try {
        System.setProperty("ghcjvm.allowUserFfi", "true");
        check("pos-wordlane-deref", StablePtrOps.deRef(Addr.pure(id)) == mba && StablePtrOps.deRef(Long.valueOf(id)) == mba, "Addr/Long id both resolve");
        check("pos-wordlane-eq", StablePtrOps.equal(Addr.pure(id), sp) == 1L && StablePtrOps.equal(Long.valueOf(id), Addr.pure(id)) == 1L, "carrier identity");
        // Raw FFI stores cannot overwrite a registered pure cell.
        refuses("negative.ffi-protected-cell", () -> StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 0, Addr.pure(id)));
        ByteArray words = ByteArrayOps.newPinnedByteArray(16);
        StablePtrCells.writeWord8ArrayAsStablePtr(words, 0, Addr.pure(id));
        refuses("negative.ffi-nonword", () -> StablePtrCells.writeWord8ArrayAsStablePtr(words, 8, Long.valueOf(id)));
        StablePtrCells.writeWord8ArrayAsStablePtr(words, 8, sp);
        check("pos-cells-wordlane", StablePtrCells.readWord8ArrayAsStablePtr(words, 0) == sp
            && StablePtrCells.readWord8ArrayAsStablePtr(words, 8) == sp, "cells store/load identical carrier");
        StablePtrOps.free(Addr.pure(id));
        refuses("pos-wordlane-free-stale", () -> StablePtrOps.deRef(sp));
      } finally {
        if (beforeFfi == null) System.clearProperty("ghcjvm.allowUserFfi");
        else System.setProperty("ghcjvm.allowUserFfi", beforeFfi);
      }
      check("pos-ffi-profile-restored", beforeFfi == null
          ? System.getProperty("ghcjvm.allowUserFfi") == null
          : beforeFfi.equals(System.getProperty("ghcjvm.allowUserFfi")), "allowUserFfi restored in finally");
    } finally {
      if (prevProfile == null) System.clearProperty("ghcjvm.allowUserFfi");
      else System.setProperty("ghcjvm.allowUserFfi", prevProfile);
    }
    System.out.println(fails == 0 ? "W277_UNLIFTED_OK" : "FAILURES=" + fails);
    if (fails > 0) System.exit(1);
  }
}
"""


def find_tool(name: str) -> str:
    cands: list[str] = []
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        cands.append(os.path.join(java_home, "bin", name))
    cands += sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}"))
    cands.append(shutil.which(name) or "")
    return next((c for c in cands if c and Path(c).is_file()), "")


def run(cmd: list[str], cwd: Path) -> subprocess.CompletedProcess[str]:
    if sys.platform == "darwin" and Path(cmd[0]).name == "java":
        policy = ("(version 1)(allow default)(deny network*)(deny file-write*)"
                  f'(allow file-write* (subpath "{cwd.resolve()}") (literal "/dev/null"))'
                  '(deny file-read* (subpath "/Users"))')
        cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd),
                          timeout=TIMEOUT)


class RtsUnliftedWeakStableTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java = find_tool("java")
        cls.javac = find_tool("javac")
        assert cls.java, "java (Temurin 25) not found"
        assert cls.javac, "javac (Temurin 25) not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="w277-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        probe_dir = cls.work / "src" / "ghcjvm" / "rts"
        probe_dir.mkdir(parents=True)
        probe = probe_dir / "W277UnliftedProbe.java"
        probe.write_text(PROBE, encoding="utf-8")
        cls.classes = cls.work / "classes"
        cls.classes.mkdir()
        proc = run([cls.javac, "-d", str(cls.classes), "-sourcepath", str(SRC),
                    str(probe)], cls.work)
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
        cls.empty_cwd = cls.work / "empty-cwd"
        cls.empty_cwd.mkdir()
        assert not (cls.empty_cwd / "jvm").exists()
        cls.proc = run([cls.java, "--enable-native-access=ALL-UNNAMED",
                        "-XX:-UsePerfData", "-XX:ActiveProcessorCount=2", "-Xmx512m",
                        "-Xverify:all", "-cp", str(cls.classes),
                        "ghcjvm.rts.W277UnliftedProbe"], cls.empty_cwd)
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_regression_thunk_and_info_actions(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("reg-thunk-action-admitted", "reg-thunk-action-is-closure",
                      "reg-thunk-action-runs", "reg-info-action-key-admitted",
                      "reg-info-action-is-closure"):
            self.assertIn(f"PASS {label}", self.out)
        self.assertNotIn("FAIL ", self.out)

    def test_positive_keys_genuine_and_ffi_wordlane(self) -> None:
        for label in ("pos-mba-key-live", "pos-mba-key-dead", "pos-mutvar-key-live",
                      "pos-mba-via-mutvar-live", "pos-genuine-deref", "pos-genuine-eq",
                      "pos-genuine-cell", "pos-stableptr-key", "pos-wordlane-deref",
                      "pos-wordlane-eq", "pos-cells-wordlane",
                      "pos-wordlane-free-stale", "pos-ffi-profile-restored"):
            self.assertIn(f"PASS {label}", self.out)
        self.assertIn("W277_UNLIFTED_OK", self.out)

    def test_negative_pure_numeric_and_junk_refusals(self) -> None:
        for label in ("neg-pure-deref-addr", "neg-pure-deref-long", "neg-pure-eq-addr",
                      "neg-pure-eq-long", "neg-pure-free-addr", "neg-pure-free-long",
                      "neg-pure-carrier-live", "neg-pure-write-addr",
                      "neg-pure-write-long", "neg-pure-cell-intact",
                      "neg-wordlane-unknown-addr", "neg-wordlane-unknown-long",
                      "neg-cells-unknown-addr", "neg-con-action", "neg-junk-key",
                      "neg-raise-action"):
            self.assertIn(f"PASS {label}", self.out)


if __name__ == "__main__":
    unittest.main()
