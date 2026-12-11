#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w295-p02): lazy ForeignPtr finalizer spine chase.
Regression: SeqCode.step tested ``instanceof Thunk`` without unwrapping,
so a settled lazy spine (worker-body selector install) re-entered the
same thunk on every resume — an ENTER loop ending in fuel exhaustion
(the ffi/fptr pixel rc=3 shape); drainCase likewise faulted a chained
thunk cell. Fix: chase settled indirections (cycle-guarded) in both.
Positive: settled/unsettled/chained thunk tails and a settled thunk
head list drain to the canonical unit; a chained thunk cell drains.
Negative: cyclic settled spines and scalar-thunk tails fault
deterministically (no hang, no ENTER loop), cell already claimed."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"; SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
public final class W295Probe {
  static int failures;
  static void ck(String n, boolean ok) { System.out.println((ok?"ok ":"FAIL ")+n); if(!ok) failures++; }
  static final class PlainCode extends Code {
    public int run(int l, Fiber f) { return Abi.DONE; } public Info info(int l) { return null; } }
  static Thunk thunk(String n) { return Thunk.of0(Info.block(new PlainCode(),0,Abi.THUNK,n,0,0,0,0)); }
  static final Info NOFIN = Info.constructor("W295.NoFinalizers",4,new byte[0]);
  static final Info WBOX = Info.constructor("W295.Int",1,new byte[]{Abi.REP_WORD});
  static final Object NIL = new Con.C0(Info.constructor("W295.Nil",0,new byte[0]));
  static final Object UNIT = new Con.C0(Info.constructor("W295.Unit",0,new byte[0]));
  static Thunk.ThunkW1 settledW1(long v) {
    Thunk.ThunkW1[] h = new Thunk.ThunkW1[1];
    Code c = new Code() { public int run(int l,Fiber f){ h[0].updateW1(v); return Abi.DONE; }
      public Info info(int l){ return null; } };
    Thunk.ThunkW1 t = new Thunk.ThunkW1(Info.block(c,0,Abi.THUNK,"w295-w1",0,0,0,0), WBOX);
    h[0]=t; t.claimUnevaluated(new Fiber(Abi.DEFAULT_FUEL,4096,false)); c.run(0,new Fiber(Abi.DEFAULT_FUEL,4096,false)); return t; }
  static Fiber seqFiber(Object tail) {
    Fiber f = new Fiber(100000,1024,false);
    f.pushR(UNIT); f.pushR(NIL); f.pushR(tail); f.pushContinuation(ForeignPtrOps.SeqCode.SEQ_RESUME); return f; }
  static ForeignPtrOps.DrainEnv env(Object noFinStatic) { return new ForeignPtrOps.DrainEnv(
    Info.constructor("W295.Hask",3,new byte[]{Abi.REP_REF}), NOFIN,
    Info.constructor("W295.CFin",5,new byte[]{Abi.REP_REF}), NIL, UNIT, noFinStatic); }
  public static void main(String[] x) {
    Thunk st = thunk("settled-nil"); st.publish(NIL);
    Fiber f1 = seqFiber(st); int s1 = ForeignPtrOps.SeqCode.CODE.run(1,f1);
    ck("reg-settled-thunk-nil-tail", s1==Abi.RETURN && f1.r[0]==UNIT);
    Thunk ut = thunk("unsettled-nil"); Fiber f2 = seqFiber(ut);
    int s2 = ForeignPtrOps.SeqCode.CODE.run(1,f2); boolean wasEnter = s2==Abi.ENTER;
    ut.publish(NIL); int s2b = ForeignPtrOps.SeqCode.CODE.run(1,f2);
    ck("pos-unsettled-thunk-enter-then-nil", wasEnter && s2b==Abi.RETURN && f2.r[0]==UNIT);
    Thunk b = thunk("chain-b"); Thunk a = thunk("chain-a"); a.publish(b); b.publish(NIL);
    Fiber f3 = seqFiber(a); int s3 = ForeignPtrOps.SeqCode.CODE.run(1,f3);
    ck("pos-thunk-chain-nil-tail", s3==Abi.RETURN && f3.r[0]==UNIT);
    Thunk lt = thunk("head-list"); lt.publish(NIL);
    Fiber f4 = new Fiber(100000,1024,false); f4.pushR(UNIT); f4.pushR(NIL); f4.r[0]=lt;
    int s4 = ForeignPtrOps.SeqCode.CODE.run(0,f4);
    ck("pos-settled-thunk-head-list", s4==Abi.RETURN && f4.r[0]==UNIT);
    Object noFinStatic = new Con.C0(NOFIN);
    Thunk tb = thunk("drain-b"); Thunk ta = thunk("drain-a"); ta.publish(tb); tb.publish(noFinStatic);
    MutVar mv = new MutVar(ta); Fiber f5 = new Fiber(100000,1024,false); f5.r[0]=env(noFinStatic); f5.r[1]=mv;
    int s5 = ForeignPtrOps.DrainCode.CODE.run(0,f5);
    ck("reg-drain-thunk-chain-cell", s5==Abi.RETURN && f5.r[0]==UNIT && mv.read()==noFinStatic);
    Thunk ca = thunk("cycle-a"), cb = thunk("cycle-b"); ca.publish(cb); cb.publish(ca);
    Fiber f6 = seqFiber(ca); int s6 = ForeignPtrOps.SeqCode.CODE.run(1,f6);
    ck("neg-seq-thunk-cycle-faults", s6==Abi.FAULT);
    Fiber f7 = seqFiber(settledW1(7)); int s7 = ForeignPtrOps.SeqCode.CODE.run(1,f7);
    ck("neg-seq-scalar-thunk-tail-faults", s7==Abi.FAULT);
    Thunk cy = thunk("drain-cycle"); cy.publish(cy);
    MutVar mv2 = new MutVar(cy); Fiber f8 = new Fiber(100000,1024,false); f8.r[0]=env(noFinStatic); f8.r[1]=mv2;
    int s8 = ForeignPtrOps.DrainCode.CODE.run(0,f8);
    ck("neg-drain-cycle-cell-faults", s8==Abi.FAULT && mv2.read()==noFinStatic);
    System.out.println("failures="+failures); if(failures!=0) System.exit(1);
  }
}
"""
LEGS = ("reg-settled-thunk-nil-tail", "pos-unsettled-thunk-enter-then-nil", "pos-thunk-chain-nil-tail", "pos-settled-thunk-head-list", "reg-drain-thunk-chain-cell", "neg-seq-thunk-cycle-faults", "neg-seq-scalar-thunk-tail-faults", "neg-drain-cycle-cell-faults")
class W295FfiStablePtrPixelTriad(unittest.TestCase):
    def test_probe_legs(self):
        if not shutil.which("javac") or not RTS.is_dir(): raise unittest.SkipTest("needs javac and built rts")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with tempfile.TemporaryDirectory(prefix="w295-", dir="/tmp") as td:
            src = Path(td) / "W295Probe.java"; src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=[RTS])
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([shutil.which("java"), "--enable-native-access=ALL-UNNAMED", "-cp", f"{classes}:{RTS}", "ghcjvm.rts.W295Probe"], capture_output=True, text=True, timeout=120, env=env)
        self.assertEqual(out.returncode, 0, out.stdout[-1200:] + out.stderr[-400:])
        for leg in LEGS: self.assertIn(f"ok {leg}", out.stdout)
    def test_guards_present(self):
        fp = (SRC / "ForeignPtrOps.java").read_text(encoding="utf-8")
        for s in ("coldCyclicSpine", "cyclic finalizer spine", "Note [ForeignPtr lazy spine chase]"): self.assertIn(s, fp)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
