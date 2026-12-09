#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: withFile/weak001 RTS blockers (w266-09).

Bound-lane repro: ``link refused: ...$wsetNonBlockingFD is refused:
foreign operation __hscore_f_getfl`` (exit 3), baked into the stale
Dec-6 boot archive (current Admission admits it, probed over 207 docs).
Owned-RTS defect: ``__hscore_fd_cloexec`` rides INT64 but
``PosixFdOps.fdCloexec()`` returns ``int``. Legs: regression = long
lane + ENOENT; (+) = withFile + Weak live path (-Xverify:all);
(-) = EBADF, DUMMY, null-action FAULT, pure-profile close refusal.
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
import java.nio.file.Path;
public final class W266Probe {
  static int failures = 0;
  static void check(String n, boolean c, String d) {
    System.out.println((c ? "PASS " : "FAIL ") + n + " " + d); if (!c) failures++;
  }
  static final class ActCode extends Code {
    public int run(int label, Fiber f) { return f.fault("entered"); }
    public Info info(int label) { return null; }
  }
  static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false); f.pushInfo(Stop.frame(0, 1)); return f;
  }
  public static void main(String[] args) throws Exception {
    var m = PosixFdOps.class.getMethod("fdCloexec");
    check("cloexec-lane", m.getReturnType() == long.class, "ret=" + m.getReturnType());
    check("cloexec-value", ((Number) m.invoke(null)).longValue() == 1L, "v=1");
    try {
      WithFileIoOps.open("/nonexistent-w266-dir/x.txt", "ReadMode", false, false);
      check("missing-structured", false, "no-throw");
    } catch (WithFileIoOps.IoError e) {
      check("missing-structured", e.errno() == 2, "errno=" + e.errno());
    } catch (Throwable t) {
      check("missing-structured", false, "raw=" + t.getClass().getName());
    }
    Path dir = Path.of(args[0]);
    Path p = dir.resolve("w.txt");
    WithFileIoOps.withFile(p.toString(), "WriteMode", h -> { WithFileIoOps.writeAllText(h, "hi\n"); return null; });
    String back = WithFileIoOps.withFile(p.toString(), "ReadMode", h -> WithFileIoOps.readAllText(h));
    check("withfile-roundtrip", back.equals("hi\n"), back.replace("\n", "<LF>"));
    Info boxInfo = Info.constructor("W266.Box", 1, new byte[] {Abi.REP_REF});
    Info unitInfo = Info.constructor("W266.Unit", 1, new byte[0]);
    Object key = new Con.R1(boxInfo, new Con.C0(unitInfo));
    Object val = new Con.C0(unitInfo);
    Object act = Pap.ofFunction(Info.blockWithFormal(new ActCode(), 0, Abi.FUNCTION, "w266-act", 0, 0, 1, 0, 0));
    Fiber fib = fresh();
    int st = Weak.mk(fib, key, val, act);
    check("weak-mk", st == Abi.RETURN && fib.r[0] instanceof Weak, "st=" + st);
    Object w = fib.r[0];
    st = Weak.deRef(fib, w);
    check("weak-deref-live", st == Abi.RETURN && fib.w[0] == 1 && fib.r[0] == val, "w=" + fib.w[0]);
    st = Weak.finalizeExplicit(fib, w);
    check("weak-finalize", st == Abi.RETURN && fib.w[0] == 1 && fib.r[0] == act, "w=" + fib.w[0]);
    st = Weak.deRef(fib, w);
    check("weak-deref-dead", st == Abi.RETURN && fib.w[0] == 0 && fib.r[0] == Weak.DUMMY, "w=" + fib.w[0]);
    st = Weak.finalizeExplicit(fib, w);
    check("weak-finalize-twice", st == Abi.RETURN && fib.w[0] == 0 && fib.r[0] == Weak.DUMMY, "w=" + fib.w[0]);
    st = Weak.mk(fresh(), key, val, null);
    check("weak-null-action", st == Abi.FAULT, "st=" + st);
    var h = WithFileIoOps.open(dir.resolve("c.txt").toString(), "WriteMode", true, false);
    WithFileIoOps.close(h);
    try {
      WithFileIoOps.flush(h);
      check("closed-flush", false, "no-throw");
    } catch (WithFileIoOps.IoError e) {
      check("closed-flush", e.errno() == 9, "errno=" + e.errno());
    }
    try {
      PosixFdOps.close(-1);
      check("pure-close-refuses", false, "no-throw");
    } catch (IllegalStateException e) {
      check("pure-close-refuses", e.getMessage().contains("REFUSED"), e.getMessage());
    } catch (Throwable t) {
      check("pure-close-refuses", false, "raw=" + t.getClass().getName());
    }
    check("handle-count", WithFileIoOps.openHandleCountForTests() == 0, "open=0");
    System.out.println(failures == 0 ? "PROBE-OK" : "PROBE-FAILURES=" + failures);
    if (failures > 0) System.exit(1);
  }
}
"""


def _run_probe() -> dict[str, str]:
    if not RTS_JAR.is_file():
        raise unittest.SkipTest("missing .build/jvm/ghc-jvm-rts.jar; run `make jvm`")
    java = shutil.which("java")
    if not java:
        raise unittest.SkipTest("no java on PATH")
    out: dict[str, str] = {}
    with tempfile.TemporaryDirectory(prefix="w266-probe-") as tmp:
        src = Path(tmp) / "W266Probe.java"
        src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac(
            [RTS_SRC / n for n in ("WithFileIoOps.java", "PosixFdOps.java", "Weak.java")] + [src],
            classpath=[RTS_JAR])
        work = Path(tmp) / "work"; work.mkdir()
        env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("SECRET", "TOKEN", "PASSWORD"))}
        run = subprocess.run([java, "-Xverify:all", "-cp", f"{classes}:{RTS_JAR}",
                              "ghcjvm.rts.W266Probe", str(work)],
                             capture_output=True, text=True, timeout=300, check=False, env=env)
        for line in run.stdout.splitlines():
            if line.startswith(("PASS ", "FAIL ")):
                out[line.split(" ", 2)[1]] = line
            elif line.strip() == "PROBE-OK":
                out["PROBE-OK"] = "ok"
        out["_rc"] = str(run.returncode); out["_stderr"] = run.stderr[-500:]
    return out


class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run_probe()
    def _pass(self, n: str) -> None:
        self.assertTrue(self.out.get(n, "").startswith("PASS"), self.out.get(n))

    def test_probe_ok(self) -> None:
        self.assertEqual(self.out.get("_rc"), "0", self.out.get("_stderr"))
        self.assertIn("PROBE-OK", self.out)

    def test_regression(self) -> None:
        self._pass("cloexec-lane"); self._pass("cloexec-value"); self._pass("missing-structured")

    def test_positive(self) -> None:
        for n in ("withfile-roundtrip", "weak-mk", "weak-deref-live", "weak-finalize"):
            self._pass(n)

    def test_negative(self) -> None:
        for n in ("weak-deref-dead", "weak-finalize-twice", "weak-null-action",
                  "closed-flush", "pure-close-refuses", "handle-count"):
            self._pass(n)


if __name__ == "__main__":
    unittest.main()
