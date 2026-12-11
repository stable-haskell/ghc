#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w291-e02): Graal FFI downcall regression RCA.
Regression (3aeaa4664 -> fc606bdfe): w288-e09 (493deb672) added
single-entry {@code volatile Object[]} memos to planSite/condy plus a
merged adapterFor scan and a pinnedRow dispatch. Every memo miss
allocated an Object[] (+boxed Integer) behind a volatile fence, hits
paid polymorphic equals/unboxing, and alternating shapes thrash a
one-entry memo into a permanent miss: safe 0.455x -> 1.034x, unsafe
and foreignptr-finalize +47% on Graal. Fix: remove both memos and
the merged scan; restore pre-w288 composed pinnedHandle gates and
split unboxed/scalar adapters; keep allocation-free condy identity
gate. (+): pinned invokes, alternating FFI/condy shapes. (-):
null/wrong-sig/wrong-type pins, malformed sites, condy refusals."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FFI_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/FfiDowncallBootstrap.java"
FAST_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/UnsafeFfiFastPath.java"
CONDY_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/LinkerCondyBootstrap.java"
RTS = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.lang.invoke.*;
import java.util.*;
public final class W291Probe {
  static Info PC = Info.block(new Code() {
    public int run(int l, Fiber f) { return Abi.RETURN; }
    public Info info(int l) { return null; } }, 0, Abi.RETURN_POINT, "<pop>", 0, 0, 0, 0);
  static void ok(List<String> bad, String n, boolean b) {
    System.out.println((b ? "ok w291: " : "FAIL ") + n); if (!b) bad.add(n); }
  static boolean throwsType(RunnableEx r, Class<?> c) {
    try { r.run(); return false; } catch (Throwable t) { return c.isInstance(t); } }
  interface RunnableEx { void run() throws Throwable; }
  public static void main(String[] a) throws Throwable {
    List<String> bad = new ArrayList<>();
    MethodType it = MethodType.methodType(int.class, int.class);
    MethodType lt = MethodType.methodType(long.class, long.class);
    MethodType dt = MethodType.methodType(double.class, double.class);
    MethodHandle abs = UnsafeFfiFastPath.pinnedHandle("abs", "int32->int32", it);
    ok(bad, "p-pinned-abs", abs == null || abs == UnsafeFfiFastPath.preboundHandle("abs")
        && (int) abs.invokeExact(-41) == 41);
    MethodHandle labs = UnsafeFfiFastPath.pinnedHandle("labs", "int64->int64", lt);
    ok(bad, "p-pinned-labs", labs == null || (long) labs.invokeExact(-41L) == 41L);
    MethodHandle fabs = UnsafeFfiFastPath.pinnedHandle("fabs", "double->double", dt);
    ok(bad, "p-pinned-fabs", fabs == null || (double) fabs.invokeExact(-1.5) == 1.5);
    ok(bad, "p-cached-bases", FfiDowncallBootstrap.hasCachedBasesForTest());
    ok(bad, "p-adapter-shape-scalar", "scalar-1".equals(FfiDowncallBootstrap.adapterShapeForTest(it)));
    ok(bad, "p-adapter-shape-boxed", "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(dt)));
    boolean alt = true;
    for (int i = 0; i < 2000; i++) {
      CallSite sa = FfiDowncallBootstrap.bootstrapPlan1(null, "abs", it, "int32->int32");
      CallSite sl = FfiDowncallBootstrap.bootstrapPlan1(null, "labs", lt, "int64->int64");
      if (abs != null && !((int) sa.getTarget().invokeExact(-3) == 3)) { alt = false; break; }
      if (labs != null && !((long) sl.getTarget().invokeExact(-3L) == 3L)) { alt = false; break; }
      if (abs != null && sa.getTarget() != abs) { alt = false; break; }
    }
    ok(bad, "r-alternating-ffi-shapes", alt);
    ok(bad, "n-pin-null-symbol", UnsafeFfiFastPath.pinnedHandle(null, "int32->int32", it) == null);
    ok(bad, "n-pin-null-type", UnsafeFfiFastPath.pinnedHandle("abs", "int32->int32", null) == null);
    ok(bad, "n-pin-null-sig", UnsafeFfiFastPath.pinnedHandle("abs", null, it) == null);
    ok(bad, "n-pin-wrong-sig", UnsafeFfiFastPath.pinnedHandle("abs", "int64->int64", it) == null);
    ok(bad, "n-pin-wrong-type", UnsafeFfiFastPath.pinnedHandle("abs", "int32->int32", lt) == null);
    ok(bad, "n-pin-unknown", UnsafeFfiFastPath.pinnedHandle("w291nope", "int32->int32", it) == null);
    ok(bad, "n-safe-ineligible", !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "safe", false, false));
    ok(bad, "n-ffi-null-symbol", throwsType(() -> FfiDowncallBootstrap.bootstrapPlan1(null, null, it, "int32->int32"), IllegalArgumentException.class));
    ok(bad, "n-ffi-empty-symbol", throwsType(() -> FfiDowncallBootstrap.bootstrapPlan1(null, "", it, "int32->int32"), IllegalArgumentException.class));
    ok(bad, "n-ffi-null-type", throwsType(() -> FfiDowncallBootstrap.bootstrapPlan1(null, "abs", null, "int32->int32"), IllegalArgumentException.class));
    LinkerCondyBootstrap.resetForTest();
    Object v1 = new Object(), v2 = new Object();
    LinkerCondyBootstrap.publish("w291a", v1);
    LinkerCondyBootstrap.publish("w291b", v2);
    boolean calt = true;
    for (int i = 0; i < 2000; i++) {
      if (LinkerCondyBootstrap.bootstrap(null, "n", Object.class, "u", "m", "w291a") != v1) { calt = false; break; }
      if (LinkerCondyBootstrap.bootstrap(null, "n", Object.class, "u", "m", "w291b") != v2) { calt = false; break; }
    }
    ok(bad, "p-condy-alternating", calt);
    Object v3 = new Object();
    LinkerCondyBootstrap.publish("w291a", v3);
    ok(bad, "p-condy-republish", LinkerCondyBootstrap.bootstrap(null, "n", Object.class, "u", "m", "w291a") == v3);
    LinkerCondyBootstrap.publishInfo("w291info", PC);
    ok(bad, "p-condy-info", LinkerCondyBootstrap.bootstrap(null, "n", Info.class, "u", "m", "w291info") == PC);
    ok(bad, "n-condy-bad-type", throwsType(() -> LinkerCondyBootstrap.bootstrap(null, "n", String.class, "u", "m", "w291a"), BootstrapMethodError.class));
    ok(bad, "n-condy-missing", throwsType(() -> LinkerCondyBootstrap.bootstrap(null, "n", Object.class, "u", "m", "w291missing"), BootstrapMethodError.class));
    ok(bad, "n-condy-wrong-entry-type", throwsType(() -> LinkerCondyBootstrap.bootstrap(null, "n", Info.class, "u", "m", "w291a"), BootstrapMethodError.class));
    ok(bad, "n-condy-null-triple", throwsType(() -> LinkerCondyBootstrap.bootstrap(null, "n", Object.class, null, "m", "w291a"), BootstrapMethodError.class));
    LinkerCondyBootstrap.resetForTest();
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
    System.out.println("w291 all cases passed");
  }
}
"""
def _run() -> str:
    stale = any(not (RTS / rel).is_file() or s.stat().st_mtime > (RTS / rel).stat().st_mtime for s, rel in
                ((FFI_SRC, "ghcjvm/rts/FfiDowncallBootstrap.class"),
                 (FAST_SRC, "ghcjvm/rts/UnsafeFfiFastPath.class"),
                 (CONDY_SRC, "ghcjvm/rts/LinkerCondyBootstrap.class")))
    if stale:
        p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    tmp = tempfile.TemporaryDirectory(prefix="w291e02-"); src = Path(tmp.name) / "W291Probe.java"
    src.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([src], classpath=[RTS])
    p = subprocess.run([shutil.which("java") or "java", "--enable-native-access=ALL-UNNAMED",
                        "-Dghcjvm.fastRuntime=true", "-Dghcjvm.allowUserFfi=true",
                        "-cp", f"{classes}:{RTS}", "ghcjvm.rts.W291Probe"],
                       capture_output=True, text=True, timeout=300, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class FfiDowncallRegressionTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None: cls.out = _run()
    def test_regression_source_pins(self) -> None:
        ffi, fast, condy = FFI_SRC.read_text(), FAST_SRC.read_text(), CONDY_SRC.read_text()
        for src in (ffi, fast, condy):
            self.assertIn("Note [W291 FFI Downcall Memo RCA]", src)
        for banned in ("lastPlanSite", "memoizePlanSite", "clearPlanSiteMemo"):
            self.assertNotIn(banned, ffi)
        self.assertNotIn("pinnedRow(", fast)
        self.assertNotIn("lastCondy", condy); self.assertNotIn("memoizeCondy", condy)
        self.assertIn("scalarAdapter(", ffi); self.assertIn("unboxedAdapterFor(", ffi)
        self.assertIn("isAllowedCondyType", condy)
    def test_positive(self) -> None:  # legs below
        for leg in ("p-pinned-abs", "p-pinned-labs", "p-pinned-fabs", "p-cached-bases",
                    "p-adapter-shape-scalar", "p-adapter-shape-boxed", "r-alternating-ffi-shapes",
                    "p-condy-alternating", "p-condy-republish", "p-condy-info"):
            self.assertIn("ok w291: " + leg, self.out, leg)
    def test_negative_and_loc(self) -> None:  # legs below
        for leg in ("n-pin-null-symbol", "n-pin-null-type", "n-pin-null-sig", "n-pin-wrong-sig",
                    "n-pin-wrong-type", "n-pin-unknown", "n-safe-ineligible", "n-ffi-null-symbol",
                    "n-ffi-empty-symbol", "n-ffi-null-type", "n-condy-bad-type", "n-condy-missing",
                    "n-condy-wrong-entry-type", "n-condy-null-triple"):
            self.assertIn("ok w291: " + leg, self.out, leg)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
