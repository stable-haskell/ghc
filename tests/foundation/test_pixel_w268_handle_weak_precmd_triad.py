#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w268-04 handle/weak/pre_cmd parity.

Regression legs (fail pre-fix): bracket open failures annotate the
bracket op (withFile001/withFileBlocking001/withBinaryFile002-open:
``test.txt: withFile: does not exist``), readAll reads a FIFO to EOF
(size snapshot read ""), Weak.performGc preserves an installed
ResumePoint, wrapper child env drops
harness-only knobs. Positive: text
roundtrip, weak mk/deRef/finalize, inner
exception unannotated (withBinaryFile002 ``fail``), benign env kept.
Negative: closed-handle invoke, injection env stripped.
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
public final class W268Probe {
  static int failures = 0;
  static void check(String n, boolean c, String d) {
    System.out.println((c ? "PASS " : "FAIL ") + n + " " + d); if (!c) failures++;
  }
  static HsHandle handle;
  static final Object UNIT = new Con.C0(Info.constructor("W268.Unit", 1, new byte[0]));
  static final class NestCode extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w268-nest", 0, 0, 0, 0);
    public int run(int label, Fiber f) { return Abi.DONE; }
    public Info info(int label) { return self; }
  }
  static final class ResumeCode extends Code {
    public int run(int label, Fiber f) { return Abi.RETURN; }
    public Info info(int label) { return null; }
  }
  static String opOf(String kind, Path p) {
    try {
      if (kind.equals("wf")) WithFileIoOps.withFile(p.toString(), "ReadMode", h -> null);
      else if (kind.equals("wfb")) WithFileIoOps.withFileBlocking(p.toString(), "ReadMode", h -> null);
      else WithFileIoOps.withBinaryFile(p.toString(), "ReadMode", h -> null);
      return "no-throw";
    } catch (WithFileIoOps.IoError e) { return e.operation() + "/" + e.errno(); }
    catch (Exception e) { return "raw:" + e.getClass().getSimpleName(); }
  }
  public static void main(String[] args) throws Exception {
    Path dir = Path.of(args[0]); Path missing = dir.resolve("test.txt");
    check("wf-op", opOf("wf", missing).equals("withFile/2"), opOf("wf", missing));
    check("wfb-op", opOf("wfb", missing).equals("withFileBlocking/2"), opOf("wfb", missing));
    check("wbf-op", opOf("wbf", missing).equals("withBinaryFile/2"), opOf("wbf", missing));
    Path bin = dir.resolve("test.bin"); IllegalStateException boom = new IllegalStateException("test");
    try { WithFileIoOps.withBinaryFile(bin.toString(), "WriteMode", h -> { throw boom; });
      check("wbf-inner", false, "no-throw");
    } catch (IllegalStateException e) { check("wbf-inner", e == boom, "same-instance"); }
    check("wbf-closed", WithFileIoOps.openHandleCountForTests() == 0, "open=0");
    Path fifo = dir.resolve("f"); new ProcessBuilder("mkfifo", fifo.toString()).start().waitFor();
    Thread w = new Thread(() -> { try { Files.writeString(fifo, "abc"); } catch (Exception e) { } }); w.start();
    var fh = WithFileIoOps.open(fifo.toString(), "ReadMode", true, false);
    String got = new String(WithFileIoOps.readAll(fh)); WithFileIoOps.close(fh); w.join(10000);
    check("fifo-read", got.equals("abc"), "got=<" + got + ">");
    Path txt = dir.resolve("t.txt");
    WithFileIoOps.withFile(txt.toString(), "WriteMode", h -> { WithFileIoOps.writeAllText(h, "hi\n"); return null; });
    String back = WithFileIoOps.withFile(txt.toString(), "ReadMode", h -> WithFileIoOps.readAllText(h));
    check("roundtrip", back.equals("hi\n"), back.replace("\n", "<LF>"));
    Fiber gf = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Info resume = Info.block(new ResumeCode(), 0, Abi.RETURN_POINT, "w268-resume", 0, 1, 0, 0);
    gf.next = resume; gf.r[0] = UNIT;
    int st = Weak.performGc(gf);
    check("performgc-resume", st == Abi.YIELD && gf.next == resume && gf.r[0] == null, "next-kept");
    Fiber gf2 = new Fiber(Abi.DEFAULT_FUEL, 64, false); Weak.performGc(gf2);
    check("performgc-default", gf2.next == ContinueResume.frame(), "continue-installed");
    Info boxInfo = Info.constructor("W268.Box", 1, new byte[] {Abi.REP_REF});
    Object key = new Con.R1(boxInfo, UNIT);
    Fiber wf2 = new Fiber(Abi.DEFAULT_FUEL, 64, false); wf2.pushInfo(Stop.frame(0, 1));
    Object act = Pap.ofFunction(Info.blockWithFormal(new ResumeCode(), 0, Abi.FUNCTION, "w268-act", 0, 0, 1, 0, 0));
    check("weak-mk", Weak.mk(wf2, key, UNIT, act) == Abi.RETURN && wf2.r[0] instanceof Weak, "mk");
    Object weak = wf2.r[0];
    check("weak-live", Weak.deRef(wf2, weak) == Abi.RETURN && wf2.w[0] == 1 && wf2.r[0] == UNIT, "live");
    check("weak-finalize", Weak.finalizeExplicit(wf2, weak) == Abi.RETURN && wf2.w[0] == 1 && wf2.r[0] == act, "fin");
    NestCode nest = new NestCode();
    Pap pap = Pap.ofN(Info.block(nest, 0, Abi.PAP, "w268-pap", 0, 0, 0, 0), nest.self, new long[0], new Object[0], new byte[0], 1);
    handle = HsHandle.export(pap);
    Object out = handle.invoke();
    check("hs-invoke", handle.rootId() >= 1 && !handle.isClosed(), "root-open");
    handle.close(); handle.close();
    try { handle.invoke(); check("hs-closed", false, "no-throw"); }
    catch (IllegalStateException e) { check("hs-closed", true, "typed"); }
    check("handle-count", WithFileIoOps.openHandleCountForTests() == 0, "open=0");
    System.out.println(failures == 0 ? "PROBE-OK" : "PROBE-FAILURES=" + failures);
    if (failures > 0) System.exit(1);
  }
}
"""
def _run_probe() -> dict[str, str]:
    if not RTS_JAR.is_file(): raise unittest.SkipTest("missing RTS jar; run `make jvm`")
    java = shutil.which("java")
    if not java: raise unittest.SkipTest("no java on PATH")
    out: dict[str, str] = {}
    with tempfile.TemporaryDirectory(prefix="w268-probe-") as tmp:
        src = Path(tmp) / "W268Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([RTS_SRC / n for n in ("WithFileIoOps.java", "Weak.java", "HsHandle.java")] + [src], classpath=[RTS_JAR])
        work = Path(tmp) / "work"; work.mkdir()
        env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("SECRET", "TOKEN", "PASSWORD"))}
        run = subprocess.run([java, "-Xverify:all", "-cp", f"{classes}:{RTS_JAR}", "ghcjvm.rts.W268Probe", str(work)], capture_output=True, text=True, timeout=300, check=False, env=env)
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
        for n in ("wf-op", "wfb-op", "wbf-op", "fifo-read", "performgc-resume"): self._pass(n)
    def test_positive(self) -> None:
        for n in ("roundtrip", "weak-mk", "weak-live", "weak-finalize", "wbf-inner", "performgc-default", "hs-invoke"): self._pass(n)
    def test_negative(self) -> None:
        for n in ("hs-closed", "wbf-closed", "handle-count"): self._pass(n)
    def test_wrapper_env(self) -> None:
        env = {"BENIGN_KEEP": "kept", "TEST_HC_OPTS": "-O0", "GHCRTS": "-N2",
               wrapper.COMPILER_ENV: "/install/bin/j", "JAVA_TOOL_OPTIONS": "-evil",
               "LD_PRELOAD": "evil", "OPENAI_API_KEY": "s3cret",
               wrapper.PROFILE_ENV: "/p.sb", wrapper.VARIANT_ENV: "temurin-jar",
               wrapper.EMULATOR_ENV: "qemu-x", wrapper.TARGET_JVM_HEAP_ENV: "-Xmx1g"}
        clean = wrapper.child_environment(env)
        self.assertEqual(clean, {"BENIGN_KEEP": "kept", "TEST_HC_OPTS": "-O0", "GHCRTS": "-N2", wrapper.COMPILER_ENV: "/install/bin/j", wrapper.PROFILE_ENV: "/p.sb", wrapper.VARIANT_ENV: "temurin-jar"})
if __name__ == "__main__": unittest.main()
