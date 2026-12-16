#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w300): RTS IO/process/env Pixel cluster.

Regression: fdReadySafe tri-state lane answered 0 on a closed fd
(w274 HUP/NVAL-only mask), where native C fdReady answers 1 (poll
res>0) and FdReadyColdCheck closed.ready-one pins 1;
hReady002-class shapes need EOF-vs-timeout done right: empty pipe
prompt 0, finite wait accurate, pipe EOF ready, /dev/null not-ready on Darwin.
Positive (+): bad-cwd spawn -1/ENOENT, bare-name PATH spawn with
UTF-8 argv bytes, explicit env replacement, guest setenv overlay
reaching children, mkdir EEXIST + strerror text. Negative (-):
unknown spawn flag, bad spawn fd, setenv '=' name.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*; import java.util.concurrent.locks.LockSupport;
public final class W300Probe {
  static int fails; static boolean darwin = System.getProperty("os.name","").toLowerCase().contains("mac");
  static void ck(String n, boolean ok, String d){ System.out.println((ok?"ok ":"FAIL ")+n+" :: "+d); if(!ok) fails++; }
  static Addr seg(long n){ return Addr.box(new NativeSegment(n),0L); }
  static Addr cstr(String s){ byte[] b=(s+"\0").getBytes(StandardCharsets.UTF_8);
    Addr a=seg(b.length); MemorySegment m=((NativeSegment)a.owner).segment();
    for(int i=0;i<b.length;i++) m.set(ValueLayout.JAVA_BYTE,i,b[i]); return a; }
  static Addr ptrArray(String... e){ Addr a=seg((e.length+1)*8L);
    for(int i=0;i<e.length;i++) NativePointerStoreOps.writeAddrOffAt(a,(long)i*8L,cstr(e[i]));
    NativePointerStoreOps.writeAddrOffAt(a,(long)e.length*8L,Addr.nullAddr()); return a; }
  static int segInt(Addr a){ return ((NativeSegment)a.owner).segment().get(ValueLayout.JAVA_INT,a.token); }
  static int[] pipe(){ Addr p=seg(8); if(PosixFdOps.pipe2(p,0)!=0) throw new IllegalStateException("pipe2");
    MemorySegment m=MallocOps.toNativeAddress(p);
    return new int[]{m.get(ValueLayout.JAVA_INT,p.token), m.get(ValueLayout.JAVA_INT,p.token+4)}; }
  static boolean awaitReady(Scheduler sch,Fiber f,long ms){
    long end=System.nanoTime()+ms*1_000_000L;
    while(System.nanoTime()-end<0){ sch.caps.get(0).drainInbox();
      if(f.state==FiberState.READY||f.state==FiberState.DONE) return true;
      LockSupport.parkNanos(1_000_000L); }
    return f.state==FiberState.READY||f.state==FiberState.DONE; }
  static int fdReady(Scheduler sch,int fd,long ms,long[] elapsed){
    Fiber f=sch.newFiber(0); f.next=ContinueResume.frame();
    long s=System.nanoTime(); int rc=FdWaitOps.fdReadySafe(f,fd,0,ms);
    if(rc!=Abi.CONTINUE && !awaitReady(sch,f,Math.max(ms,500L)+2000L)){ elapsed[0]=(System.nanoTime()-s)/1_000_000L; return -777; }
    elapsed[0]=(System.nanoTime()-s)/1_000_000L; return (int)f.w[0]; }
  static String drainBytes(int fd){ Addr buf=seg(4096); MemorySegment bm=((NativeSegment)buf.owner).segment();
    StringBuilder sb=new StringBuilder();
    while(true){ long n=PosixFdOps.read(fd,buf,4096L); if(n<=0) break;
      for(long i=0;i<n;i++) sb.append((char)(bm.get(ValueLayout.JAVA_BYTE,i)&0xff)); }
    return sb.toString(); }
  static int interact(String[] argv, Addr cwd, Addr env, String[] out){
    Addr in=seg(4),o=seg(4),e=seg(4),fail=seg(8);
    int h=PosixSpawnOps.runInteractiveProcess(ptrArray(argv),cwd,env,-1L,-1L,-1L,in,o,e,Addr.nullAddr(),Addr.nullAddr(),0L,fail);
    if(h<0) return h; PosixFdOps.close(segInt(in));
    out[0]=drainBytes(segInt(o)); PosixFdOps.close(segInt(o));
    int efd=segInt(e); if(efd>=3) PosixFdOps.close(efd);
    return DirectoryAndProcessOps.waitForProcess(h); }
  public static void main(String[] a) throws Throwable {
    NativeBootstrap.selectNativeCritical(); NativeBootstrap.selectNativeAuxiliary(); SignalTerminal.selectNativeProfile();
    Scheduler sch=new Scheduler(1); long[] el=new long[1];
    int dn=PosixFdOps.open(cstr("/dev/null"),PosixFdOps.oRdonly(),0);
    ck("pos-devnull", fdReady(sch,dn,0,el)==(darwin?0:1), "w0");
    int[] p=pipe();
    ck("pos-empty-pipe-zero", fdReady(sch,p[0],0,el)==0 && el[0]<400, "el="+el[0]);
    ck("pos-accurate-300", fdReady(sch,p[0],300,el)==0 && el[0]>=290, "el="+el[0]);
    PosixFdOps.write(p[1],cstr("x"),1L);
    ck("pos-data-ready", fdReady(sch,p[0],0,el)==1, "w0");
    PosixFdOps.read(p[0],cstr("y"),1L); PosixFdOps.close(p[1]);
    ck("pos-pipe-eof-ready", fdReady(sch,p[0],0,el)==1, "w0");
    int closed=p[0]; PosixFdOps.close(closed);
    ck("reg-closed-cLiteral", FdWaitOps.pollSingle(closed,false,0,true)==FdWaitOps.Probe.READY, "probe");
    DeviceErrno.set(77);
    ck("reg-closed-ready-one", fdReady(sch,closed,0,el)==1 && DeviceErrno.get()==77, "errno="+DeviceErrno.get());
    PosixFdOps.close(dn); sch.shutdown();
    String[] out=new String[1];
    DeviceErrno.set(99);
    int h=interact(new String[]{"/bin/true"},cstr("/no/such/dir"),Addr.nullAddr(),out);
    ck("reg-bad-cwd", h==-1 && DeviceErrno.get()==2, "errno="+DeviceErrno.get());
    int ec=interact(new String[]{"printf","%s","héllo-w300"},Addr.nullAddr(),Addr.nullAddr(),out);
    ck("pos-bare-printf-utf8", ec==0 && new String("héllo-w300".getBytes(StandardCharsets.UTF_8),StandardCharsets.ISO_8859_1).equals(out[0]), "out="+out[0]);
    ec=interact(new String[]{"sh","-c","printf %s $W300MARK"},Addr.nullAddr(),ptrArray("W300MARK=forty-two","PATH="+System.getenv("PATH")),out);
    ck("pos-explicit-env", ec==0 && "forty-two".equals(out[0]), "out="+out[0]);
    EnvOps.setenv(cstr("W300OVERLAY"),cstr("guest1"),1L);
    ec=interact(new String[]{"sh","-c","printf %s $W300OVERLAY"},Addr.nullAddr(),Addr.nullAddr(),out);
    ck("pos-overlay-env", ec==0 && "guest1".equals(out[0]), "out="+out[0]);
    Path tmp=Files.createTempDirectory("w300"); Path d=tmp.resolve("foo"); Files.createDirectory(d);
    ck("reg-mkdir-exists", PosixPathOps.mkdir(cstr(d.toString()),511L)==-1 && DeviceErrno.get()==17, "errno="+DeviceErrno.get());
    Addr sb=seg(256); StrerrorOps.strerror(17,sb,256L);
    MemorySegment sm=MallocOps.toNativeAddress(sb); StringBuilder st=new StringBuilder();
    for(int i=0;i<256;i++){ byte b=sm.get(ValueLayout.JAVA_BYTE,i); if(b==0)break; st.append((char)b); }
    ck("pos-strerror-eexist", "File exists".equals(st.toString()), st.toString());
    for (long[] cfg : new long[][]{{0x40L,-1L},{0L,-99L}}) {
      Addr fail=seg(8); int hh=PosixSpawnOps.runInteractiveProcess(ptrArray("/bin/true"),Addr.nullAddr(),Addr.nullAddr(),cfg[1],-1L,-1L,seg(4),seg(4),seg(4),Addr.nullAddr(),Addr.nullAddr(),cfg[0],fail);
      ck(cfg[0]==0x40L?"neg-unknown-flag":"neg-bad-fd", hh==-1, "h="+hh); }
    ck("neg-setenv-eq", EnvOps.setenv(cstr("A=B"),cstr("v"),1L)==-1, "rc");
    System.out.println("failures="+fails);
    if(fails!=0) System.exit(1);
    System.out.println("w300-probe PASS");
  }
}
"""
class W300RtsIoProcessTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "PosixSpawnOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W300Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W300Probe.java"], classpath=[RTS], cache_root=work / "cache")
    java = shutil.which("java")
    env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
    env.pop("JAVA_TOOL_OPTIONS", None)
    cls.out = subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
      "-cp", f"{cls.probe_dir}:{RTS}", "ghcjvm.rts.W300Probe"], cwd=str(ROOT),
      capture_output=True, text=True, timeout=180, env=env)
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def test_regression(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    for leg in ("reg-closed-cLiteral", "reg-closed-ready-one", "reg-bad-cwd", "reg-mkdir-exists"):
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_positive(self):
    for leg in ("pos-devnull", "pos-empty-pipe-zero", "pos-accurate-300", "pos-data-ready",
                "pos-pipe-eof-ready", "pos-bare-printf-utf8", "pos-explicit-env",
                "pos-overlay-env", "pos-strerror-eexist"):
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_negative(self):
    for leg in ("neg-unknown-flag", "neg-bad-fd", "neg-setenv-eq"):
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_source_pins(self):
    src = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "FdWaitOps.java").read_text(encoding="utf-8")
    self.assertIn("selectFallback(fd, write) == Probe.BAD_FD ? Probe.READY : Probe.WAIT", src)
    self.assertIn("selectFallback(fd, write != 0L) == Probe.BAD_FD", src)
if __name__ == "__main__": unittest.main()
