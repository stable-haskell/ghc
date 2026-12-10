#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w271-s3d): Numeric/Integer, CPUTime, Environment, Directory.

Regression (failed pre-fix): ``DirectoryAndProcessOps.symlinkPath``
refused verbatim-stored targets containing ``..`` (a legal relative
symlink target, never accessed by the leg) and ``unlinkPath`` refused
FIFOs (POSIX ``unlink`` removes any non-directory); no RTS process-CPU
leg existed for ``System.CPUTime.getCPUTime``.
Positive (+): Integer show/quotRem/divMod/Ratio-% against BigInteger,
encodeFloat/Double INT64_MIN boundary, EnvOps overlay semantics,
mkdir/opendir/symlink/unlink round trips, CPU time rising under load.
Negative (-): division by zero declines (never throws), ``=``/empty
env names refuse, traversal and directory-unlink refuse fail-closed.
"""
import subprocess, sys, tempfile, unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

BUILD = REPO / ".build" / "jvm"
CP = ":".join(str(BUILD / m) for m in ("rts", "compiler", "validator"))
RTS = REPO / "jvm/rts/src/ghcjvm/rts"

PROBE = r"""
import ghcjvm.rts.*; import java.math.*; import java.nio.charset.StandardCharsets;
import java.nio.file.*;
public class W271Probe {
  static Info mk(int t,String n){return new Info(null,0,0,n,1,0,0,0,t,new byte[0]);}
  static Info IS=mk(1,"IS"),IP=mk(2,"IP"),IN=mk(3,"IN");
  static void ck(boolean c,String n){ if(!c) throw new AssertionError(n); System.out.println("ok "+n); }
  static BigInteger bi(Object o){ Con c=(Con)o; if(c instanceof Con.W1 w) return BigInteger.valueOf(w.w0);
    BigInteger m=BigNatOps.toBigInteger((ByteArray)((Con.R1)c).r0); return c.info.tag==3?m.negate():m; }
  static Con pack(BigInteger v){return BigNatOps.packInteger(null,v,IS,IP,IN);}
  static Addr addr(String s){return Addr.staticBytes(s.getBytes(StandardCharsets.UTF_8));}
  public static void main(String[] a) throws Exception {
    Fiber f=new Fiber(10000000,1024,false);
    // + Integer/Numeric (lib/integer, base Numeric)
    BigInteger big=new BigInteger("-340282366920938463463374607431768211456");
    ck(new String(BigNatOps.integerToStringBytes(pack(big)),StandardCharsets.UTF_8).equals(big.toString()),"show-big-neg");
    ck(BigNatOps.integerShowLength(pack(BigInteger.valueOf(Long.MIN_VALUE)))==20,"show-len-min");
    var qr=BigNatOps.integerQuotRemDirect(f,pack(new BigInteger("-10")),pack(BigInteger.valueOf(3)));
    ck(qr!=null&&bi(qr.r0).equals(BigInteger.valueOf(-3))&&bi(qr.r1).equals(BigInteger.valueOf(-1)),"quotRem-trunc");
    var dm=BigNatOps.integerDivModDirect(f,pack(new BigInteger("-10")),pack(BigInteger.valueOf(3)));
    ck(dm!=null&&bi(dm.r0).equals(BigInteger.valueOf(-4))&&bi(dm.r1).equals(BigInteger.valueOf(2)),"divMod-floor");
    ck(RealFastOps.percentPairToScratch(f,pack(BigInteger.valueOf(6)),pack(BigInteger.valueOf(-4)),IS,IP,IN)
      &&bi(f.r[0]).equals(BigInteger.valueOf(-3))&&bi(f.r[1]).equals(BigInteger.valueOf(2)),"ratio-percent");
    ck(PrimFloatEncodeOps.intEncodeDouble(Long.MIN_VALUE,0)==9223372036854775808.0,"encodeDouble-min-boundary");
    ck(PrimFloatEncodeOps.intEncodeFloat(Long.MIN_VALUE,0)==9223372036854775808f,"encodeFloat-min-boundary");
    ck(PrimFloatEncodeOps.wordEncodeDouble(-1L,2000)==Double.POSITIVE_INFINITY,"encodeDouble-overflow-inf");
    // - division by zero declines, never throws
    ck(BigNatOps.integerQuotRemDirect(f,pack(BigInteger.ONE),pack(BigInteger.ZERO))==null,"quotRem-zero-declines");
    ck(!BigNatOps.integerQuot(f,pack(BigInteger.ONE),pack(BigInteger.ZERO),IS,IP,IN),"quot-zero-declines");
    // + Environment overlay (System.Environment)
    ck(EnvOps.unsetenv(addr("W271_X"))==0&&EnvOps.getenv(addr("W271_X"))==Addr.nullAddr(),"env-unset");
    ck(EnvOps.setenv(addr("W271_X"),addr("one"),1)==0&&CStringOps.decodeCString(EnvOps.getenv(addr("W271_X"))).equals("one"),"env-set");
    ck(EnvOps.setenv(addr("W271_X"),addr("two"),0)==0&&CStringOps.decodeCString(EnvOps.getenv(addr("W271_X"))).equals("one"),"env-no-overwrite");
    ck(EnvOps.setenv(addr("W271_X"),addr("two"),1)==0&&CStringOps.decodeCString(EnvOps.getenv(addr("W271_X"))).equals("two"),"env-overwrite");
    // - env names
    ck(EnvOps.setenv(addr("A=B"),addr("v"),1)==-1,"env-eq-refuses");
    ck(EnvOps.unsetenv(addr(""))==-1,"env-empty-refuses");
    // + Directory (System.Directory) incl. regression legs
    Path tmp=Files.createTempDirectory("w271");
    ck(DirectoryAndProcessOps.mkdir(tmp.resolve("d").toString())==0,"mkdir");
    long h=DirectoryAndProcessOps.opendir(tmp.toString());
    ck(h>0&&"d".equals(DirectoryAndProcessOps.readdir(h))&&DirectoryAndProcessOps.closedir(h)==0,"opendir-readdir");
    ck(DirectoryAndProcessOps.symlinkPath("../outside.txt",tmp.resolve("up").toString())==0,"symlink-dotdot-target");
    ck("../outside.txt".equals(DirectoryAndProcessOps.readlinkPath(tmp.resolve("up").toString())),"symlink-target-verbatim");
    ck(DirectoryAndProcessOps.mkfifoPath(tmp.resolve("fifo").toString(),420)==0,"mkfifo");
    ck(DirectoryAndProcessOps.unlinkPath(tmp.resolve("fifo").toString())==0,"unlink-fifo");
    // - directory refusals
    ck(DirectoryAndProcessOps.mkdir("../w271-evil")==-1,"mkdir-traversal-refuses");
    ck(DirectoryAndProcessOps.unlinkPath(tmp.resolve("d").toString())==-1,"unlink-directory-refuses");
    ck(DirectoryAndProcessOps.unlinkPath(tmp.resolve("missing").toString())==-1,"unlink-missing-refuses");
    ck(DirectoryAndProcessOps.symlinkPath("",tmp.resolve("bad").toString())==-1,"symlink-empty-target-refuses");
    // + CPUTime (System.CPUTime): rises under load, picos = nanos*1000
    long c0=CpuTimeOps.cpuTimeNanos(), m0=MonotonicClock.nowNanos();
    ck(c0>=0,"cputime-available");
    long sink=0; for(long i=0;i<50_000_000L;i++) sink+=i*i;
    ck(sink!=0,"busy-work");
    long c1=CpuTimeOps.cpuTimeNanos();
    ck(c1>=c0&&c1>c0,"cputime-rises-under-load");
    long picos=CpuTimeOps.cpuTimePicos();
    ck(picos%1000L==0&&picos/1000L>=c1&&picos/1000L<=CpuTimeOps.cpuTimeNanos(),"cputime-picos-unit");
    Thread.sleep(120);
    long c2=CpuTimeOps.cpuTimeNanos(), m2=MonotonicClock.nowNanos();
    ck(c2-c1<m2-m0,"cputime-idle-lags-wallclock");
    System.out.println("W271-PROBE-OK");
  }
}
"""


class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.mkdtemp(prefix="w271-tri-")
        src = Path(cls.tmp) / "W271Probe.java"
        src.write_text(PROBE)
        cls.classes = cached_javac([src], classpath=[BUILD / m for m in ("rts", "compiler", "validator")])

    def run_probe(self):
        return subprocess.run(["java", "-cp", f"{self.classes}:{CP}", "W271Probe"],
                              capture_output=True, text=True, timeout=300)

    def test_positive_and_regression_legs(self):
        r = self.run_probe()
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        for leg in ("show-big-neg", "divMod-floor", "ratio-percent", "encodeFloat-min-boundary",
                    "env-no-overwrite", "symlink-dotdot-target", "unlink-fifo", "cputime-rises-under-load"):
            self.assertIn(f"ok {leg}", r.stdout)

    def test_negative_legs(self):
        r = self.run_probe()
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        for leg in ("quotRem-zero-declines", "env-eq-refuses", "mkdir-traversal-refuses",
                    "unlink-directory-refuses", "symlink-empty-target-refuses"):
            self.assertIn(f"ok {leg}", r.stdout)

    def test_source_regression_pins(self):
        ops = (RTS / "DirectoryAndProcessOps.java").read_text()
        self.assertNotIn("hasTraversal(target)", ops)
        self.assertIn("NOFOLLOW_LINKS", ops)
        self.assertTrue((RTS / "CpuTimeOps.java").is_file())
        self.assertIn("ghcjvm/rts/CpuTimeOps", (RTS / "Loader.java").read_text())
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
