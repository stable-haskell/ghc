#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w282-s5a: cold-boot lazy metadata on trivial lanes.
Pre-fix: CafRegistry allocated its staged ThreadLocal at class load;
JarMain.bindProgramAssets probed lazy.contains(INDEX) even on the classic
java -jar lane where appJar==selfJar makes the index irrelevant;
AotWarmupMain.trainBootArchive allocated its files HashMap before probing
whether any boot class is visible. (+): CAF register/stage/commit/abort,
JarMain jar/stack/entry helpers, AOT refused-arg + invisible-boot lanes.
(-): CAF nulls, double-begin, no-stage commit, commit conflict refuse;
missing jar/stack/entry refuse; --expect-boot invisible archive refuses."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
JM = ROOT / "jvm/rts/src/ghcjvm/rts/JarMain.java"
CR = ROOT / "jvm/rts/src/ghcjvm/rts/CafRegistry.java"
AW = ROOT / "jvm/rts/src/ghcjvm/rts/AotWarmupMain.java"
RTS = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.nio.file.Path; import java.util.*;
public final class W282S5aCheck {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static boolean refuses(Runnable r, Class<?> ty) { try { r.run(); return false; } catch (Throwable t) { return ty.isInstance(t); } }
  public static void main(String[] a) throws Exception {
    Object cell = new Object(), other = new Object();
    CafRegistry fresh = new CafRegistry();
    ck(fresh.get("none") == null && fresh.size() == 0 && CafRegistry.lookup("none") == null, "caf-cold-empty");
    CafRegistry.resetForTests();
    ck(CafRegistry.register("K", cell) == cell && CafRegistry.lookup("K") == cell, "caf-register");
    ck(CafRegistry.register("K", other) == cell, "caf-resident");
    CafRegistry.beginLinkStage();
    CafRegistry.register("S", other);
    ck(CafRegistry.stageCountForTest() == 1 && CafRegistry.lookup("S") == other, "caf-staged");
    ck(refuses(CafRegistry::beginLinkStage, IllegalStateException.class), "caf-double-begin");
    CafRegistry.commitLinkStage();
    ck(CafRegistry.stageCountForTest() == 0 && CafRegistry.lookup("S") == other, "caf-commit");
    CafRegistry.beginLinkStage(); CafRegistry.register("X", other);
    CafRegistry.commitLinkStage();
    Thread t = new Thread(() -> CafRegistry.register("C", other));
    CafRegistry.beginLinkStage(); CafRegistry.register("C", cell);
    t.start(); t.join();
    ck(refuses(CafRegistry::commitLinkStage, IllegalStateException.class), "caf-commit-conflict");
    ck(CafRegistry.stageCountForTest() == 0 && CafRegistry.lookup("C") == other, "caf-conflict-rollback");
    CafRegistry.beginLinkStage(); CafRegistry.register("T", other); CafRegistry.abortLinkStage();
    ck(CafRegistry.lookup("T") == null, "caf-abort");
    ck(refuses(() -> CafRegistry.register(null, cell), IllegalArgumentException.class), "caf-null-key");
    ck(refuses(() -> CafRegistry.register("N", null), IllegalArgumentException.class), "caf-null-cell");
    ck(refuses(CafRegistry::commitLinkStage, IllegalStateException.class), "caf-no-stage");
    CafRegistry.resetForTests();
    ck(CafRegistry.lookup("K") == null && CafRegistry.RUNTIME.size() == 0, "caf-reset");
    ck(JarMain.requireAppJar("test", a[0]).equals(Path.of(a[0])), "jar-existing");
    ck(refuses(() -> JarMain.requireAppJar("test", a[1]), IllegalStateException.class), "jar-missing");
    System.setProperty("ghcjvm.app.jar", a[0]);
    ck(JarMain.resolveAppJar(Path.of(a[1])).equals(Path.of(a[0])), "jar-explicit-wins");
    System.setProperty("ghcjvm.app.jar", a[1]);
    ck(refuses(() -> JarMain.resolveAppJar(Path.of(a[0])), IllegalStateException.class), "jar-explicit-missing");
    System.clearProperty("ghcjvm.app.jar");
    ck(JarMain.resolveStackLimit() == Abi.DEFAULT_STACK_LIMIT, "stack-default");
    System.setProperty("ghcjvm.rts.stackLimit", " 12 ");
    ck(JarMain.resolveStackLimit() == 12, "stack-trim12");
    System.setProperty("ghcjvm.rts.stackLimit", "0");
    ck(refuses(JarMain::resolveStackLimit, IllegalStateException.class), "stack-zero");
    System.setProperty("ghcjvm.rts.stackLimit", "x");
    ck(refuses(JarMain::resolveStackLimit, IllegalStateException.class), "stack-malformed");
    System.clearProperty("ghcjvm.rts.stackLimit");
    Map<String, Object> good = Map.of("schema", 1, "io", Boolean.TRUE, "declaring_module", "Main",
        "entry", Map.of("entity", "binding", "unit", "main", "module", ":Main", "name", "main", "ns", "v"));
    ck(JarMain.checkEntryRecord(new HashMap<>(good)) == null, "entry-good");
    ck(JarMain.checkEntryRecord(Map.of("schema", 2)) != null, "entry-bad");
    ck(AotWarmupMain.run(new String[] {"--bogus"}) == AotWarmupMain.EXIT_LOAD, "aot-bad-arg");
    ck(AotWarmupMain.trainBootArchive(false) == 0, "aot-boot-invisible");
    ck(refuses(() -> { try { AotWarmupMain.trainBootArchive(true); } catch (Exception e) { throw new RuntimeException(e); } }, RuntimeException.class), "aot-boot-expect-refused");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES");
    if (bad != 0) System.exit(1);
  }
}
"""

class W282Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS / "ghcjvm/rts/CafRegistry.class"
        stale = not cls_file.is_file() or any(
            s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in (JM, CR, AW))
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w282-s5a-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W282S5aCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS])

    def test_regression_shape(self) -> None:
        jm, cr, aw = JM.read_text(), CR.read_text(), AW.read_text()
        self.assertIn("class StagedHolder", cr)
        self.assertIn("StagedHolder.STAGED", cr)
        self.assertNotIn("private static final ThreadLocal<Map<String, Object>> staged", cr)
        self.assertIn("if (appJar.equals(selfJar))", jm)
        self.assertIn("Map<String, byte[]> files = null;", aw)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        existing = str(RTS / "ghcjvm/rts/CafRegistry.class")
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS}", "ghcjvm.rts.W282S5aCheck", existing, existing + "-missing"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("ALL OK", p.stdout)

if __name__ == "__main__":
    unittest.main()
