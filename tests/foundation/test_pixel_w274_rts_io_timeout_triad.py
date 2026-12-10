#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w274-s3c T5866/hTell002/hReady002/withFile001 RTS lanes.
Regression (failing-first): T5866 empty-read-set retry aborted at once, so
an armed System.Timeout could never fire first (fix: parkRetry parks a
watch-less StmRetryGroup when TimeoutOps has an armed entry for the fiber;
no timeout keeps the litmus-pinned ABORTED -> BlockedIndefinitelyOnSTM).
hReady002: /dev/null poll is POLLHUP-only and the C-literal rc>0 rule
claimed ready (then EOF threw); fix requires POLLIN|POLLERR (read) in the
tri-state lanes, pipe EOF (IN|HUP) stays ready. hTell002 removeFile leg:
unlinkPath returned -1 without DeviceErrno (stale cell read by
throwErrnoIfMinus1); fix publishes errno on every failure. Link leg:
withFile001/hTell002 exit 3 was Linker refusing the zero-width-refused
Text.lvl14/hGetContents'13; fix defers exactly that refusal family to a
synthesized fault entry (entered = loud fault, never entered = links).
Positive (+): open-missing ENOENT, tell 25 + utf8 diff 9 + lseek64,
pipe data ready unconsumed, unlink removes. Negative (-): unlink dir
EISDIR, lseek bad-fd EBADF, open huge flags REFUSED, idle retry aborts.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"; CLS = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.*; import java.nio.charset.StandardCharsets;
import java.nio.file.*; import java.util.concurrent.locks.LockSupport;
public final class W274Probe {
  static int fails;
  static void ck(String n, boolean c, String d){ System.out.println((c?"PASS ":"FAIL ")+n+" "+d); if(!c)fails++; }
  static Addr addrOf(byte[] raw, boolean nul){
    Addr p=MallocOps.malloc(raw.length+(nul?1L:0L)); MemorySegment m=((NativeSegment)p.owner).segment();
    for(int i=0;i<raw.length;i++) m.set(ValueLayout.JAVA_BYTE,p.token+i,raw[i]);
    if(nul) m.set(ValueLayout.JAVA_BYTE,p.token+raw.length,(byte)0); return p; }
  static Addr pathAddr(String s){ return addrOf(s.getBytes(StandardCharsets.UTF_8),true); }
  static boolean awaitReady(Scheduler sch,Fiber f,long ms){
    long end=System.nanoTime()+ms*1_000_000L;
    while(System.nanoTime()-end<0){ sch.caps.get(0).drainInbox();
      if(f.state==FiberState.READY||f.state==FiberState.DONE) return true;
      LockSupport.parkNanos(1_000_000L); }
    return f.state==FiberState.READY||f.state==FiberState.DONE; }
  public static void main(String[] a) throws Exception {
    NativeBootstrap.selectNativeCritical(); NativeBootstrap.selectNativeAuxiliary();
    Path dir=Files.createTempDirectory("w274"); var u=StandardCharsets.UTF_8;
    DeviceErrno.set(99);
    int bad=PosixFdOps.open(pathAddr(dir.resolve("nope.txt").toString()),PosixFdOps.oRdonly(),0);
    ck("open-missing-enoent",bad==-1&&DeviceErrno.get()==2,"rc="+bad+" errno="+DeviceErrno.get());
    try{ PosixFdOps.open(pathAddr("x"),1L<<40,0); ck("open-huge-flags-refused",false,"no throw"); }
    catch(IllegalStateException e){ ck("open-huge-flags-refused",e.getMessage().contains("REFUSED"),e.getMessage()); }
    Path f=dir.resolve("tst-seek");
    int fd=PosixFdOps.open(pathAddr(f.toString()),PosixFdOps.oWronly()|PosixFdOps.oCreat()|0x200,0x1a4);
    PosixFdOps.write(fd,addrOf("test string1".getBytes(u),false),12);
    PosixFdOps.lseek(fd,0,PosixFdOps.seekEnd());
    PosixFdOps.write(fd,addrOf("test string2".getBytes(u),false),12);
    PosixFdOps.lseek(fd,3,PosixFdOps.seekEnd());
    PosixFdOps.write(fd,addrOf("test string3".getBytes(u),false),12);
    PosixFdOps.lseek(fd,13,PosixFdOps.seekSet());
    PosixFdOps.write(fd,addrOf("test string4".getBytes(u),false),12);
    ck("tell-replay-25",PosixFdOps.lseek(fd,0,PosixFdOps.seekCur())==25,"25");
    PosixFdOps.lseek(fd,30,PosixFdOps.seekSet());
    long x1=PosixFdOps.lseek(fd,0,PosixFdOps.seekCur()); byte[] jp="人間虫".getBytes(u);
    PosixFdOps.write(fd,addrOf(jp,false),jp.length);
    long x2=PosixFdOps.lseek(fd,0,PosixFdOps.seekCur());
    ck("tell-utf8-9",x2-x1==9&&PosixFdOps.lseek64(fd,0,PosixFdOps.seekCur())==x2,"diff="+(x2-x1));
    DeviceErrno.set(99); long neg=PosixFdOps.lseek(9999,0,PosixFdOps.seekCur());
    ck("lseek-badfd-ebadf",neg==-1&&DeviceErrno.get()==9,"rc="+neg+" errno="+DeviceErrno.get());
    PosixFdOps.close(fd);
    DeviceErrno.set(99); int un=DirectoryAndProcessOps.unlinkPath(dir.resolve("missing.txt").toString());
    ck("unlink-missing-errno",un==-1&&DeviceErrno.get()==2,"rc="+un+" errno="+DeviceErrno.get());
    Path adir=Files.createDirectory(dir.resolve("adir")); DeviceErrno.set(99);
    int ud=DirectoryAndProcessOps.unlinkPath(adir.toString());
    ck("unlink-dir-eisdir",ud==-1&&DeviceErrno.get()==21,"rc="+ud+" errno="+DeviceErrno.get());
    ck("unlink-existing",DirectoryAndProcessOps.unlinkPath(f.toString())==0&&!Files.exists(f),"gone");
    int dn=PosixFdOps.open(pathAddr("/dev/null"),PosixFdOps.oRdonly(),0);
    ck("devnull-pollready-0",FdWaitOps.pollReady(dn,0,0)==0,"0");
    Scheduler sch=new Scheduler(1);
    Fiber rf=sch.newFiber(0); rf.next=ContinueResume.frame();
    int rrc=FdWaitOps.fdReadySafe(rf,dn,0,0);
    boolean rok=rrc==Abi.CONTINUE?rf.w[0]==0:awaitReady(sch,rf,3000)&&rf.w[0]==0;
    ck("devnull-fdready-0",rok,"rc="+rrc+" w0="+rf.w[0]);
    Addr parr=addrOf(new byte[8],false);
    if(PosixFdOps.pipe2(parr,0)!=0) throw new IllegalStateException("pipe2");
    MemorySegment pm=((NativeSegment)parr.owner).segment();
    int pr=pm.get(ValueLayout.JAVA_INT,parr.token), pw=pm.get(ValueLayout.JAVA_INT,parr.token+4);
    PosixFdOps.write(pw,addrOf(new byte[]{'x'},false),1);
    ck("pipe-data-ready",FdWaitOps.pollReady(pr,0,0)==1,"1");
    long nr=PosixFdOps.read(pr,addrOf(new byte[1],false),1);
    ck("pipe-data-not-consumed",nr==1,"n="+nr);
    PosixFdOps.close(pw);
    ck("pipe-eof-ready",FdWaitOps.pollReady(pr,0,0)==1,"1");
    PosixFdOps.close(pr); PosixFdOps.close(dn);
    Fiber ef=sch.newFiber(0); ef.next=ContinueResume.frame();
    StmTxn t0=StmTxn.acquire(ef,StmTxn.NO_TRACE); t0.requestRetry();
    ck("empty-retry-no-timeout-aborts",t0.finish(ef,true)==StmTxn.Outcome.ABORTED,"ABORTED");
    Fiber tf=sch.newFiber(0); Object nothing=new Object();
    var entry=TimeoutOps.arm(sch.timeoutQueue(),tf,1,new Object(),nothing);
    StmTxn t1=StmTxn.acquire(tf,StmTxn.NO_TRACE); t1.requestRetry();
    StmTxn.Outcome out=t1.finish(tf,true);
    ck("empty-retry-parks-under-timeout",out==StmTxn.Outcome.RETRY&&tf.blockedOn instanceof StmRetryGroup,"out="+out+" blockedOn="+tf.blockedOn);
    if(out==StmTxn.Outcome.RETRY){
      tf.state=FiberState.BLOCKED; Thread.sleep(5); TimeoutOps.fireDue(sch.timeoutQueue());
      ck("timeout-fires-into-retry",awaitReady(sch,tf,3000),"state="+tf.state);
      int crc=TimeoutOps.catchTimeout(tf,entry,entry);
      ck("timeout-catch-nothing",crc==Abi.RETURN&&tf.r[0]==nothing,"rc="+crc); }
    ck("linker-defers-zerowidth",Linker.isDeferredZeroWidthRefusal("use of refused binding X as a value: zero-width argument in an unknown/surplus application is not lowered (void arity, ADR pending)")&&!Linker.isDeferredZeroWidthRefusal("some other refusal"),"pred");
    sch.shutdown();
    if(fails>0){ System.out.println("PROBE-FAILURES="+fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
"""
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (CLS / "ghcjvm/rts/PosixFdOps.class").is_file():
            raise unittest.SkipTest("run make rts-build-fast first")
        cls._tmp=tempfile.TemporaryDirectory(); work=Path(cls._tmp.name)
        (work/"W274Probe.java").write_text(PROBE,encoding="utf-8")
        cls.dir=cached_javac([work/"W274Probe.java"],classpath=[CLS],cache_root=work/"cache")
    @classmethod
    def tearDownClass(cls): cls._tmp.cleanup()
    def _out(self):
        r=subprocess.run([shutil.which("java"),"--enable-native-access=ALL-UNNAMED","-cp",f"{self.dir}:{CLS}","ghcjvm.rts.W274Probe"],capture_output=True,text=True,timeout=120)
        self.assertEqual(r.returncode,0,r.stdout+r.stderr); return r.stdout
    def _need(self,*names):
        out=self._out()
        for n in names: self.assertIn(f"PASS {n}",out,n)
    def test_regression(self):
        self._need("empty-retry-parks-under-timeout","timeout-fires-into-retry","devnull-pollready-0","devnull-fdready-0","unlink-missing-errno")
    def test_positive(self):
        self._need("open-missing-enoent","tell-replay-25","tell-utf8-9","pipe-data-ready","pipe-data-not-consumed","pipe-eof-ready","unlink-existing","timeout-catch-nothing","linker-defers-zerowidth")
    def test_negative(self):
        self._need("open-huge-flags-refused","lseek-badfd-ebadf","unlink-dir-eisdir","empty-retry-no-timeout-aborts")
    def test_source_pins(self):
        self.assertIn("hasArmedFor",(RTS/"TimeoutOps.java").read_text(encoding="utf-8"))
        self.assertIn("DeviceErrno.set",(RTS/"DirectoryAndProcessOps.java").read_text(encoding="utf-8"))
        self.assertIn("isDeferredZeroWidthRefusal",(RTS/"Linker.java").read_text(encoding="utf-8"))
if __name__=="__main__": unittest.main()
