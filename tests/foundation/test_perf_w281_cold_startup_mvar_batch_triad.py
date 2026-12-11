#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w281-s4d: cold startup + uncontended MVar batch.
Pre-fix: JarMain argv clone, toFile() probes, double absolutize, bindJar
abs/normalize pair; CafRegistry AtomicInteger stage count + cellsForWrite
call on hot putIfAbsent; AotWarmupMain per-call getBytes charset encode
and reflective findStatic + double nativeLinker(); MVar single-carrier
contended-FULL reads took RtsLock. (+): MVar put/take/read ping-pong,
null payload, CAF register/stage/commit, JarMain stack-limit/entry/path
helpers. (-): full-put/empty-take miss intact, CAF null + double-begin +
no-stage-commit refuse, missing jar + malformed stack limit refuse,
bad entry record refused. Regression: pins fail pre-fix (missing lanes)."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
JM = ROOT / "jvm/rts/src/ghcjvm/rts/JarMain.java"
CR = ROOT / "jvm/rts/src/ghcjvm/rts/CafRegistry.java"
AW = ROOT / "jvm/rts/src/ghcjvm/rts/AotWarmupMain.java"
MV = ROOT / "jvm/rts/src/ghcjvm/rts/MVar.java"
RTS = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.nio.file.Path; import java.util.*;
public final class W281S4dCheck {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static boolean refuses(Runnable r, Class<?> ty) { try { r.run(); return false; } catch (Throwable t) { return ty.isInstance(t); } }
  public static void main(String[] a) {
    Fiber f = new Fiber(1000000L, 100000, false);
    MVar mv = new MVar();
    ck(mv.tryTakeSyncFast(f) == MVar.FAST_MISS && mv.tryReadSyncFast(f) == MVar.FAST_MISS && mv.isEmpty(), "empty-miss");
    for (int i = 0; i < 500; i++) {
      ck(mv.tryPutSyncFast(f, (long) i), "pp-put");
      ck((Long) mv.tryReadSyncFast(f) == (long) i, "pp-read");
      ck((Long) mv.tryTakeSyncFast(f) == (long) i, "pp-take");
    }
    ck(mv.tryPutSyncFast(f, "x") && !mv.tryPutSyncFast(f, "y") && "x".equals(mv.tryReadSyncFast(f)), "full-put");
    ck(mv.take(f) == Abi.CONTINUE && "x".equals(f.r[0]) && f.r[1] == null, "bank-take");
    f.r[1] = "bank2";
    ck(mv.put(f) == Abi.CONTINUE && mv.read(f) == Abi.CONTINUE && "bank2".equals(f.r[0]), "bank-put-read");
    ck(!mv.tryPutSyncFast(f, null), "null-full-refuse");
    ck("bank2".equals(mv.tryTakeSyncFast(f)) && mv.isEmpty(), "drain");
    MVar m2 = new MVar();
    ck(m2.tryPutSyncFast(f, null) && m2.tryReadSyncFast(f) == null && m2.tryTakeSyncFast(f) == null && m2.isEmpty(), "null-payload");
    Object cell = new Object(), other = new Object();
    CafRegistry.resetForTests();
    ck(CafRegistry.register("K", cell) == cell && CafRegistry.lookup("K") == cell, "caf-register");
    ck(CafRegistry.register("K", other) == cell && CafRegistry.RUNTIME.get("K") == cell, "caf-resident");
    ck(CafRegistry.RUNTIME.putIfAbsent("K2", other) == other && CafRegistry.RUNTIME.size() == 2, "caf-putIfAbsent");
    CafRegistry.beginLinkStage();
    ck(CafRegistry.stageCountForTest() == 1, "stage-count1");
    CafRegistry.register("S", other);
    ck(refuses(CafRegistry::beginLinkStage, IllegalStateException.class), "double-begin");
    CafRegistry.commitLinkStage();
    ck(CafRegistry.stageCountForTest() == 0 && CafRegistry.lookup("S") == other, "stage-commit");
    CafRegistry.beginLinkStage(); CafRegistry.register("T", other); CafRegistry.abortLinkStage();
    ck(CafRegistry.lookup("T") == null && CafRegistry.stageCountForTest() == 0, "stage-abort");
    ck(refuses(() -> CafRegistry.register(null, cell), IllegalArgumentException.class), "caf-null-key");
    ck(refuses(() -> CafRegistry.register("N", null), IllegalArgumentException.class), "caf-null-cell");
    ck(refuses(CafRegistry::commitLinkStage, IllegalStateException.class), "no-stage-commit");
    CafRegistry.RUNTIME.resetForTest();
    ck(CafRegistry.lookup("K") == null && CafRegistry.RUNTIME.size() == 0, "caf-reset");
    ck(JarMain.requireAppJar("test", a[0]).equals(Path.of(a[0])), "jar-existing");
    ck(refuses(() -> JarMain.requireAppJar("test", a[1]), IllegalStateException.class), "jar-missing");
    ck(JarMain.resolveStackLimit() == Abi.DEFAULT_STACK_LIMIT, "stack-default");
    System.setProperty("ghcjvm.rts.stackLimit", " 12 ");
    ck(JarMain.resolveStackLimit() == 12, "stack-trim12");
    System.setProperty("ghcjvm.rts.stackLimit", "x");
    ck(refuses(JarMain::resolveStackLimit, IllegalStateException.class), "stack-malformed");
    System.setProperty("ghcjvm.rts.stackLimit", "0");
    ck(refuses(JarMain::resolveStackLimit, IllegalStateException.class), "stack-zero");
    System.clearProperty("ghcjvm.rts.stackLimit");
    Map<String, Object> good = Map.of("schema", 1, "io", Boolean.TRUE, "declaring_module", "Main",
        "entry", Map.of("entity", "binding", "unit", "main", "module", ":Main", "name", "main", "ns", "v"));
    ck(JarMain.checkEntryRecord(new HashMap<>(good)) == null, "entry-good");
    ck(JarMain.checkEntryRecord(Map.of("schema", 2)) != null, "entry-bad");
    ck(AotWarmupMain.trainFfiDowncall(3) == 1 && AotWarmupMain.trainFfiDowncall(3) == 1, "ffi-twice-cached-echo");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES");
    if (bad != 0) System.exit(1);
  }
}
"""

class W281Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS / "ghcjvm/rts/MVar.class"
        stale = not cls_file.is_file() or any(
            s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in (JM, CR, AW, MV))
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w281-s4d-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W281S4dCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS])

    def test_regression_shape(self) -> None:
        jm, cr, aw, mv = JM.read_text(), CR.read_text(), AW.read_text(), MV.read_text()
        self.assertIn("Files.isRegularFile", jm)
        self.assertIn("bindJar == appJar", jm)
        self.assertIn("Arrays.asList(argv)", jm)
        self.assertNotIn("argv.clone()", jm)
        self.assertIn("volatile int stageCount", cr)
        self.assertNotIn("STAGE_COUNT", cr)
        self.assertIn("FfiEchoHolder", aw)
        self.assertNotIn('"ghc-jvm-ffi-training".getBytes', aw)
        self.assertIn("c.full ? decode(c.val)", mv)
        self.assertIn("cur instanceof Contended c && c.full", mv)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        existing = str(RTS / "ghcjvm/rts/MVar.class")
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS}", "ghcjvm.rts.W281S4dCheck", existing, existing + "-missing"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("ALL OK", p.stdout)

if __name__ == "__main__":
    unittest.main()
