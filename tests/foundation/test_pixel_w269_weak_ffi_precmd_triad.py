#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w269-04 weak/withFile/pre_cmd parity.
Regression (fail pre-fix): Weak trigger FAULT on plain f.next at size 257
(weak001), HsHandle foreign-outer carrier clobber (hs_try_putmvar002),
isEof EIO on FIFO (withFileBlocking lane). Positive: weak mk/deRef/fin,
bracket wf-op, roundtrip, wrapper plain opts/-N2. Negative: empty-stack
trigger fault, hs-closed, write-only isEof EBADF, unterminated +RTS.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
sys.path.insert(0, str(ROOT / "scripts"))
from _jvm_test_cache import cached_javac  # noqa: E402
import ghc_testsuite_target_wrapper as wrapper  # noqa: E402
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
PROBE = r"""
package ghcjvm.rts;
import java.nio.file.*;
public final class W269Probe {
  static int failures = 0;
  static void check(String n, boolean c, String d) {
    System.out.println((c ? "PASS " : "FAIL ") + n + " " + d); if (!c) failures++;
  }
  static final Object UNIT = new Con.C0(Info.constructor("W269.Unit", 1, new byte[0]));
  static final class PlainCode extends Code {
    public int run(int label, Fiber f) { return Abi.DONE; }
    public Info info(int label) { return null; }
  }
  static HsHandle inner;
  static boolean carrierAfterInner;
  static final class InnerCode extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w269-inner", 0, 0, 0, 0);
    public int run(int label, Fiber f) { f.r[0] = UNIT; return Abi.DONE; }
    public Info info(int label) { return self; }
  }
  static final class OuterCode extends Code {
    final Info self = Info.block(this, 0, Abi.THUNK, "w269-outer", 0, 0, 0, 0);
    public int run(int label, Fiber f) {
      inner.invoke(); carrierAfterInner = RtsSwitchPoints.isSingleCarrierCapability();
      f.r[0] = UNIT; return Abi.DONE;
    }
    public Info info(int label) { return self; }
  }
  public static void main(String[] args) throws Exception {
    Path dir = Path.of(args[0]);
    Weak.resetForTest();
    Info boxInfo = Info.constructor("W269.Box", 1, new byte[] {Abi.REP_REF});
    Object key = new Con.R1(boxInfo, UNIT);
    Info plain = Info.block(new PlainCode(), 0, Abi.FUNCTION, "w269-plain", 0, 0, 0, 0);
    Fiber gf = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    gf.pushInfo(Stop.frame(0, 1));
    gf.next = plain;
    int st = Abi.RETURN;
    for (int i = 0; i < 300; i++) { st = Weak.mkNoFinalizer(gf, key, UNIT); if (st != Abi.RETURN) break; }
    check("weak-trigger-plain-next", st == Abi.YIELD && gf.next == gf.topInfo() && gf.next != plain, "st=" + st);
    Weak.resetForTest();
    Fiber gf2 = new Fiber(Abi.DEFAULT_FUEL, 64, false); gf2.next = plain;
    int st2 = Abi.RETURN;
    for (int i = 0; i < 300; i++) { st2 = Weak.mkNoFinalizer(gf2, key, UNIT); if (st2 != Abi.RETURN) break; }
    check("weak-trigger-empty-stack", st2 == Abi.FAULT, "st2=" + st2);
    Weak.resetForTest();
    Fiber wf2 = new Fiber(Abi.DEFAULT_FUEL, 64, false); wf2.pushInfo(Stop.frame(0, 1));
    Object act = Pap.ofFunction(Info.blockWithFormal(new PlainCode(), 0, Abi.FUNCTION, "w269-act", 0, 0, 1, 0, 0));
    check("weak-mk", Weak.mk(wf2, key, UNIT, act) == Abi.RETURN && wf2.r[0] instanceof Weak, "mk");
    Object weak = wf2.r[0]; check("weak-live", Weak.deRef(wf2, weak) == Abi.RETURN && wf2.w[0] == 1 && wf2.r[0] == UNIT, "live");
    check("weak-fin", Weak.finalizeExplicit(wf2, weak) == Abi.RETURN && wf2.w[0] == 1 && wf2.r[0] == act, "fin");
    Weak.resetForTest();
    InnerCode ic = new InnerCode();
    inner = HsHandle.export(Pap.ofN(Info.block(ic, 0, Abi.PAP, "w269-ipap", 0, 0, 0, 0), ic.self, new long[0], new Object[0], new byte[0], 1));
    OuterCode oc = new OuterCode();
    Scheduler outerSched = new Scheduler(1);
    outerSched.bindCarrier(0);
    boolean carrierBefore = RtsSwitchPoints.isSingleCarrierCapability();
    Fiber of = outerSched.newFiber(0);
    of.next = Info.block(new Code() {
      public int run(int label, Fiber f) { f.r[0] = Thunk.of0(oc.self); return Abi.ENTER; }
      public Info info(int label) { return null; } }, 0, Abi.FUNCTION, "w269-enter", 0, 0, 0, 0);
    outerSched.runUntilIdle();
    outerSched.unbindCarrier(0);
    check("hs-foreign-outer-carrier", carrierBefore && carrierAfterInner, "before=" + carrierBefore + " after=" + carrierAfterInner);
    inner.close(); inner.close();
    try { inner.invoke(); check("hs-closed", false, "no-throw"); } catch (IllegalStateException e) { check("hs-closed", true, "typed"); }
    Path fifo = dir.resolve("f2");
    new ProcessBuilder("mkfifo", fifo.toString()).start().waitFor();
    Thread w = new Thread(() -> { try { Files.write(fifo, "abc".getBytes()); } catch (Exception e) { } });
    w.start();
    var fh = WithFileIoOps.open(fifo.toString(), "ReadMode", true, false);
    boolean eofFirst = WithFileIoOps.isEof(fh);
    byte[] got = WithFileIoOps.readAll(fh);
    WithFileIoOps.close(fh); w.join(10000);
    check("fifo-iseof", !eofFirst && new String(got).equals("abc"), "eof=" + eofFirst + " got=<" + new String(got) + ">");
    Path wo = dir.resolve("wo.txt");
    var wh = WithFileIoOps.open(wo.toString(), "WriteMode", false, false);
    try { WithFileIoOps.isEof(wh); check("iseof-writeonly", false, "no-throw"); } catch (WithFileIoOps.IoError e) { check("iseof-writeonly", e.errno() == 9, "errno=" + e.errno()); }
    WithFileIoOps.close(wh);
    try { WithFileIoOps.withFile(dir.resolve("nope.txt").toString(), "ReadMode", h -> null); check("wf-op", false, "no-throw"); } catch (WithFileIoOps.IoError e) { check("wf-op", e.operation().equals("withFile") && e.errno() == 2, e.operation()); }
    Path txt = dir.resolve("t.txt");
    WithFileIoOps.withFile(txt.toString(), "WriteMode", h -> { WithFileIoOps.writeAllText(h, "hi\n"); return null; });
    String back = WithFileIoOps.<String>withFile(txt.toString(), "ReadMode", h -> WithFileIoOps.readAllText(h));
    check("roundtrip", back.equals("hi\n"), "roundtrip");
    check("handles-closed", WithFileIoOps.openHandleCountForTests() == 0, "open=0");
    System.out.println(failures == 0 ? "PROBE-OK" : "PROBE-FAILURES=" + failures);
    if (failures > 0) System.exit(1);
  }
}
"""
def _run_probe() -> dict[str, str]:
    if not RTS_JAR.is_file(): raise unittest.SkipTest("missing RTS jar; run `make jvm`")
    java = shutil.which("java") or str(Path(os.environ.get("JAVA_HOME", "")) / "bin" / "java")
    if not Path(java).is_file(): raise unittest.SkipTest("no java on PATH")
    out: dict[str, str] = {}
    with tempfile.TemporaryDirectory(prefix="w269-probe-") as tmp:
        src = Path(tmp) / "W269Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([RTS_SRC / n for n in ("WithFileIoOps.java", "Weak.java", "HsHandle.java")] + [src], classpath=[RTS_JAR])
        work = Path(tmp) / "work"; work.mkdir()
        env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("SECRET", "TOKEN", "PASSWORD"))}
        run = subprocess.run([java, "-Xverify:all", "-cp", f"{classes}:{RTS_JAR}", "ghcjvm.rts.W269Probe", str(work)], capture_output=True, text=True, timeout=300, check=False, env=env)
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
    def test_regression(self) -> None:
        for n in ("weak-trigger-plain-next", "hs-foreign-outer-carrier", "fifo-iseof"): self._pass(n)
    def test_positive(self) -> None:
        for n in ("weak-mk", "weak-live", "weak-fin", "wf-op", "roundtrip"): self._pass(n)
    def test_negative(self) -> None:
        for n in ("weak-trigger-empty-stack", "hs-closed", "iseof-writeonly", "handles-closed"): self._pass(n)
    def test_wrapper_run_opts(self) -> None:
        self.assertEqual(wrapper.translate_rts_args(["1", "8", "10000"]), ([], ["1", "8", "10000"]))
        self.assertEqual(wrapper.translate_rts_args(["+RTS", "-N2", "-RTS", "x"]), ([], ["x"]))
        with self.assertRaises(wrapper.Refused): wrapper.translate_rts_args(["+RTS", "-N2"])
        clean = wrapper.child_environment({"TEST_HC_OPTS": "-O0", wrapper.EMULATOR_ENV: "qemu-x", wrapper.TARGET_JVM_HEAP_ENV: "-Xmx1g", "JAVA_TOOL_OPTIONS": "-evil"})
        self.assertEqual(clean, {"TEST_HC_OPTS": "-O0"})
if __name__ == "__main__": unittest.main()
