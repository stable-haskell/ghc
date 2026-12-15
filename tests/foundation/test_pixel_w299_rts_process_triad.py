# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w299-p07): RTS process/fd/exit cluster.
Regression: runInteractiveProcess refused every nonzero flags word and
every -2 NoStream close stream, so delegate_ctlc spawns (system/
rawSystem, flags 0x20), close_fds spawns (0x1) and NoStream children
all died exit 1; Linux SETSIGDEF/SETSIGMASK bits were 1/2 instead of
4/8; Linux O_SYNC/O_RSYNC were 0x801000/0x800000 not 0x101000/0x100000.
Positive (+): flags 0/0x1/0x2/0x8/0x20 spawns, pipe cat round-trip,
exit 3 and signal -9 decoding, NoStream fd closed in child, new
process group/session, open O_CREAT|O_TRUNC|O_EXCL. Negative (-):
unknown flag bit and bad fd refuse -1 fail-closed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
public final class W299Probe {
  static int failures;
  static void ck(String n, boolean ok) { System.out.println((ok?"ok ":"FAIL ")+n); if(!ok) failures++; }
  @SuppressWarnings("restricted") static Addr seg(long n) { return Addr.box(new NativeSegment(n), 0L); }
  @SuppressWarnings("restricted") static Addr cstr(String s) { byte[] b=(s+"\0").getBytes(StandardCharsets.UTF_8);
    Addr a=seg(b.length); MemorySegment m=MallocOps.toNativeAddress(a).reinterpret(b.length);
    for(int i=0;i<b.length;i++) m.set(ValueLayout.JAVA_BYTE,i,b[i]); return a; }
  static Addr ptrArray(String... elems) { Addr a=seg((elems.length+1)*8L);
    for(int i=0;i<elems.length;i++) NativePointerStoreOps.writeAddrOffAt(a,(long)i*8L,cstr(elems[i]));
    NativePointerStoreOps.writeAddrOffAt(a,(long)elems.length*8L,Addr.nullAddr()); return a; }
  static int segInt(Addr a){ return ((NativeSegment)a.owner).segment().get(ValueLayout.JAVA_INT,a.token); }
  @SuppressWarnings("restricted") static int interact(String script, long flags, long errFdMode, String[] expectOut, int[] exitOut) {
    Addr in=seg(4),out=seg(4),err=seg(4),fail=seg(8);
    long errFd = errFdMode==2 ? -2L : -1L;
    int h = PosixSpawnOps.runInteractiveProcess(ptrArray("/bin/sh","-c",script), Addr.nullAddr(), Addr.nullAddr(),
      -1L,-1L,errFd, in,out,err, Addr.nullAddr(),Addr.nullAddr(), flags, fail);
    if (h<0) { exitOut[0]=-99; return h; }
    int wfd=segInt(in), rfd=segInt(out);
    PosixFdOps.close(wfd);
    Addr buf=seg(4096); MemorySegment bm=MallocOps.toNativeAddress(buf).reinterpret(4096);
    StringBuilder sb=new StringBuilder();
    while(true){ long n=PosixFdOps.read(rfd,buf,4096L); if(n<=0) break;
      for(long i=0;i<n;i++) sb.append((char)bm.get(ValueLayout.JAVA_BYTE,i)); }
    PosixFdOps.close(rfd);
    int efd=segInt(err); if(errFdMode!=2 && efd>=3) PosixFdOps.close(efd);
    exitOut[0]=DirectoryAndProcessOps.waitForProcess(h);
    expectOut[0]=sb.toString(); return h;
  }
  public static void main(String[] a) throws Throwable {
    NativeBootstrap.selectNativeCritical(); NativeBootstrap.selectNativeAuxiliary(); SignalTerminal.selectNativeProfile();
    String[] out=new String[1]; int[] ec=new int[1];
    interact("printf hello299", 0L, -1, out, ec);
    ck("reg-flags0-echo", ec[0]==0 && "hello299".equals(out[0]));
    interact("printf hello299", 0x20L, -1, out, ec);
    ck("reg-reset-int-quit", ec[0]==0 && "hello299".equals(out[0]));
    interact("printf hello299", 0x1L, -1, out, ec);
    ck("reg-close-fds", ec[0]==0 && "hello299".equals(out[0]));
    interact("exit 3", 0x20L, -1, out, ec);
    ck("pos-exit3", ec[0]==3);
    interact("kill -9 $$", 0L, -1, out, ec);
    ck("pos-sigkill", ec[0]==-9);
    interact("printf out; printf err 1>&2 || printf errfailed; test -e /dev/fd/2 && printf fd2open || printf fd2closed", 0L, 2, out, ec);
    ck("pos-nostream-close", ec[0]==0 && out[0].contains("fd2closed"));
    { int h=interact("printf %s $(ps -o pgid= -p $$ | tr -d ' ')", 0x2L, -1, out, ec);
      long cpid = h>0 ? DirectoryAndProcessOps.getProcessPid(h) : -1;
      ck("pos-new-group", ec[0]==0 && out[0].trim().equals(Long.toString(cpid))); }
    { int h=interact("/usr/bin/python3 -c 'import os;print(os.getsid(0))'", 0x8L, -1, out, ec);
      long cpid = h>0 ? DirectoryAndProcessOps.getProcessPid(h) : -1;
      ck("pos-new-session", ec[0]==0 && out[0].trim().equals(Long.toString(cpid))); }
    { Addr fail=seg(8); int h=PosixSpawnOps.runInteractiveProcess(ptrArray("/bin/true"),Addr.nullAddr(),Addr.nullAddr(),-1L,-1L,-1L,seg(4),seg(4),seg(4),Addr.nullAddr(),Addr.nullAddr(),0x40L,fail);
      ck("neg-unknown-flag", h==-1); }
    { Addr fail=seg(8); int h=PosixSpawnOps.runInteractiveProcess(ptrArray("/bin/true"),Addr.nullAddr(),Addr.nullAddr(),-99L,-1L,-1L,seg(4),seg(4),seg(4),Addr.nullAddr(),Addr.nullAddr(),0L,fail);
      ck("neg-bad-fd", h==-1); }
    { Addr pair1=seg(8),pair2=seg(8); PosixFdOps.pipe2(pair1,(long)PosixOpenFlags.O_CLOEXEC); PosixFdOps.pipe2(pair2,(long)PosixOpenFlags.O_CLOEXEC);
      int ip0=((NativeSegment)pair1.owner).segment().get(ValueLayout.JAVA_INT,pair1.token);
      int ip1=((NativeSegment)pair1.owner).segment().get(ValueLayout.JAVA_INT,pair1.token+4);
      int op0=((NativeSegment)pair2.owner).segment().get(ValueLayout.JAVA_INT,pair2.token);
      int op1=((NativeSegment)pair2.owner).segment().get(ValueLayout.JAVA_INT,pair2.token+4);
      long h=DirectoryAndProcessOps.spawnProcessFd(new String[]{"cat"},null,ip0,op1,-1);
      PosixFdOps.write(ip1,cstr("pipe299\n"),8L); PosixFdOps.close(ip1); PosixFdOps.close(ip0); PosixFdOps.close(op1);
      Addr buf=seg(64); long n=PosixFdOps.read(op0,buf,64L); PosixFdOps.close(op0);
      boolean ok = h>0 && n==8 && DirectoryAndProcessOps.waitForProcess(h)==0;
      ck("pos-cat-pipe", ok); }
    { Path dir=Files.createTempDirectory("w299"); Path f=dir.resolve("of.txt");
      int fl=PosixOpenFlags.O_WRONLY|PosixOpenFlags.O_CREAT|PosixOpenFlags.O_TRUNC;
      int fd=PosixFdOps.open(cstr(f.toString()),(long)fl,384L);
      boolean ok=fd>=0&&Files.exists(f); if(fd>=0)PosixFdOps.close(fd);
      int fd2=PosixFdOps.open(cstr(f.toString()),(long)(fl|PosixOpenFlags.O_EXCL),384L);
      ck("pos-open-creat-excl", ok && fd2==-1); if(fd2>=0)PosixFdOps.close(fd2);
      int need=PosixOpenFlags.constantFor("Linux","__hscore_o_sync");
      int needR=PosixOpenFlags.constantFor("Linux","__hscore_o_rsync");
      ck("pos-linux-osync", need==0x101000 && needR==0x100000);
    }
    System.out.println("failures="+failures); if(failures!=0) System.exit(1);
    System.out.println("w299-probe PASS");
  }
}

"""
def _run(cp):
  java = shutil.which("java")
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
  env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
    "-cp", cp, "ghcjvm.rts.W299Probe"], cwd=str(ROOT), capture_output=True,
    text=True, timeout=180, env=env)
class W299RtsProcessTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS / "ghcjvm" / "rts" / "PosixSpawnOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W299Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W299Probe.java"], classpath=[RTS], cache_root=work / "cache")
    cls.out = _run(f"{cls.probe_dir}{os.pathsep}{RTS}")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def test_positive(self):
    self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
    self.assertIn("w299-probe PASS", self.out.stdout)
    for leg in ("reg-flags0-echo", "reg-reset-int-quit", "reg-close-fds", "pos-exit3",
                "pos-sigkill", "pos-nostream-close", "pos-new-group", "pos-new-session",
                "pos-cat-pipe", "pos-open-creat-excl", "pos-linux-osync"):
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_negative(self):
    for leg in ("neg-unknown-flag", "neg-bad-fd"):
      self.assertIn(f"ok {leg}", self.out.stdout)
  def test_regression_sources(self):
    for name, sigs in (("PosixSpawnOps.java", ("0x3f", "STDIO_CLOSE", "spawnProcessFdFlags")),
                       ("DirectoryAndProcessOps.java", ("STDIO_CLOSE", "SPAWN_SETPGROUP", "SPAWN_SETSID", "spawnProcessFdFlags")),
                       ("PosixOpenFlags.java", ("LINUX_O_SYNC = 0x101000", "LINUX_O_RSYNC = 0x100000"))):
      src = (SRC / name).read_text(encoding="utf-8")
      for sig in sigs: self.assertIn(sig, src, name)
if __name__ == "__main__": unittest.main()
