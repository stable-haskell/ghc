#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w275-s3b deterministic performGC finalizers.
Regression (fail pre-fix): Weak.performGc claimed deaths spawned finalizer
fibers that only ran if the driver stepped again (finRan=0 when the yielding
step returned), and Scheduler.shutdown marked queued finalizer fibers DONE
without running them. Positive: finalizer runs synchronously before the
performGC caller resumes, and at shutdown after a forced pass. Negative:
live key (on the Haskell stack) never finalizes, a BLOCKing finalizer neither
hangs nor blocks its caller, performGc(null) refuses.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
PROBE = r"""
package ghcjvm.rts;
public final class W275Probe {
  static int finRan=0, finAtReturn=-1, failures=0;
  static final Object UNIT = new Con.C0(Info.constructor("P.Unit",1,new byte[0]));
  static final Info BOX = Info.constructor("P.Box",1,new byte[]{Abi.REP_REF});
  static void check(String n, boolean c, String d){ System.out.println((c?"PASS ":"FAIL ")+n+" "+d); if(!c) failures++; }
  static final class Fin extends Code { final boolean block; Fin(boolean b){block=b;}
    public int run(int l,Fiber f){ finRan++; f.r[0]=UNIT; return block?Abi.BLOCK:Abi.RETURN; }
    public Info info(int l){return null;} }
  static final Info FINFO = Info.blockWithFormal(new Fin(false),0,Abi.FUNCTION,"p-fin",0,0,1,0,0);
  static final Info FINFO_B = Info.blockWithFormal(new Fin(true),0,Abi.FUNCTION,"p-finb",0,0,1,0,0);
  static final class After extends Code { public int run(int l,Fiber f){ finAtReturn=finRan; f.r[0]=UNIT; return Abi.DONE; } public Info info(int l){return null;} }
  static final Info AFTER = Info.block(new After(),0,Abi.RETURN_POINT,"p-after",0,0,0,0);
  static boolean liveKey=false, blockFin=false, noGc=false;
  static final class Setup extends Code { public int run(int l,Fiber f){
    Object key=new Con.R1(BOX,UNIT);
    Weak.mk(f,key,UNIT,Pap.ofFunction(blockFin?FINFO_B:FINFO));
    f.r[0]=null; if(liveKey) f.pushR(key);
    if(noGc){ f.r[0]=UNIT; return Abi.DONE; }
    f.next=AFTER; return Weak.performGc(f); } public Info info(int l){return null;} }
  static final Info SETUP = Info.block(new Setup(),0,Abi.FUNCTION,"p-setup",0,0,0,0);
  static Scheduler fresh() throws Exception { Weak.resetForTest(); Scheduler s=new Scheduler(1); s.attachProgram(new Linker(java.util.Map.of())); s.bindCarrier(0); return s; }
  static Fiber root(Scheduler s){ Fiber r=s.newFiber(0); r.next=SETUP; return r; }
  public static void main(String[] a) throws Exception {
    Scheduler s=fresh(); Fiber r=root(s); s.step();
    check("sync-drain-before-return", finRan==1, "finRan@step1="+finRan);
    s.runUntilIdle(); check("fin-before-caller-resume", finAtReturn==1 && r.state==FiberState.DONE, "atReturn="+finAtReturn);
    s.unbindCarrier(0);
    finRan=0; liveKey=true; s=fresh(); r=root(s); s.runUntilIdle();
    check("live-key-no-finalizer", finRan==0, "finRan="+finRan); s.unbindCarrier(0); liveKey=false;
    finRan=0; blockFin=true; s=fresh(); r=root(s); s.step(); s.runUntilIdle();
    check("blocking-finalizer-caller-resumes", finRan==1 && r.state==FiberState.DONE, "finRan="+finRan+" root="+r.state);
    s.shutdown(); check("blocking-finalizer-shutdown-nothrow", true, ""); blockFin=false;
    finRan=0; noGc=true; s=fresh(); r=root(s); s.runUntilIdle();
    check("pre-shutdown-not-run", finRan==0, "finRan="+finRan);
    s.shutdown(); check("shutdown-drains-finalizer", finRan==1, "finRan="+finRan); noGc=false;
    boolean npe=false; try{ Weak.performGc(null); }catch(NullPointerException e){ npe=true; }
    check("performgc-null-refused", npe, "");
    System.out.println(failures==0?"PROBE-OK":"PROBE-FAILURES="+failures);
    if(failures>0) System.exit(1);
  }
}
"""
def _run_probe() -> dict[str, str]:
    if not RTS_JAR.is_file(): raise unittest.SkipTest("missing RTS jar; run `make rts-build-fast`")
    java = shutil.which("java") or str(Path(os.environ.get("JAVA_HOME", "")) / "bin" / "java")
    if not Path(java).is_file(): raise unittest.SkipTest("no java on PATH")
    out: dict[str, str] = {}
    with tempfile.TemporaryDirectory(prefix="w275-probe-") as tmp:
        src = Path(tmp) / "W275Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([RTS_SRC / n for n in ("Weak.java", "WeakFamily.java", "Scheduler.java")] + [src], classpath=[RTS_JAR])
        env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("SECRET", "TOKEN", "PASSWORD"))}
        run = subprocess.run([java, "-Xverify:all", "-cp", f"{classes}:{RTS_JAR}", "ghcjvm.rts.W275Probe"], capture_output=True, text=True, timeout=300, check=False, env=env)
        for line in run.stdout.splitlines():
            if line.startswith(("PASS ", "FAIL ")): out[line.split(" ", 2)[1]] = line
            elif line.strip() == "PROBE-OK": out["PROBE-OK"] = "ok"
        out["_rc"] = str(run.returncode); out["_stderr"] = run.stderr[-600:]
    return out
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None: cls.out = _run_probe()
    def _pass(self, n: str) -> None: self.assertTrue(self.out.get(n, "").startswith("PASS"), self.out.get(n))
    def test_probe_ok(self) -> None:
        self.assertEqual(self.out.get("_rc"), "0", self.out.get("_stderr")); self.assertIn("PROBE-OK", self.out)
    def test_regression(self) -> None: self._pass("sync-drain-before-return")
    def test_positive(self) -> None:
        for n in ("fin-before-caller-resume", "pre-shutdown-not-run", "shutdown-drains-finalizer"): self._pass(n)
    def test_negative(self) -> None:
        for n in ("live-key-no-finalizer", "blocking-finalizer-caller-resumes", "blocking-finalizer-shutdown-nothrow", "performgc-null-refused"): self._pass(n)
    def test_family_registry(self) -> None:
        self.assertTrue((RTS_SRC / "WeakFamily.java").is_file())
if __name__ == "__main__": unittest.main()
