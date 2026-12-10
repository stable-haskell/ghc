#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w278-s4d: cold/AOT startup eager-cost deferral.

``CafRegistry`` allocated its map at class load (and per reset),
``JarMain`` paid a charset ``getBytes`` marker plus an eager inner-timer
env scan at class load and extra ``containsKey`` probes per launch, and
``AotWarmupMain`` eagerly encoded counted programs (initializing
``BigNatOps``) and built its FFI payload at class load. All are now
deferred (holders, literal bytes, lazy map, single-probe entry path)
with verdicts/messages byte-identical; INV-RTS-003 holds because lazy
CAF creation is retryable, never in ``<clinit>``. Regression: pre-fix
eager shapes fail structural legs. Positive (+): lazy CAF lifecycle,
valid entry, stack parse, marker bytes, BigNatOps round. Negative (-):
null CAF key/cell, bad link stage, malformed entry, non-positive stack
limit, zero warmup rounds refuse as before.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CAF = ROOT / "jvm/rts/src/ghcjvm/rts/CafRegistry.java"
JAR = ROOT / "jvm/rts/src/ghcjvm/rts/JarMain.java"
AOT = ROOT / "jvm/rts/src/ghcjvm/rts/AotWarmupMain.java"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.HashMap;
import java.util.Map;
public final class W278ColdStartupCheck {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  private static String refused(Runnable r) {
    try { r.run(); return "<none>"; } catch (RuntimeException e) { return e.getMessage(); }
  }
  private static Map<String, Object> entryId() {
    Map<String, Object> id = new HashMap<>();
    id.put("entity", "binding"); id.put("module", ":Main"); id.put("name", "main");
    id.put("ns", "v"); id.put("unit", "main");
    return id;
  }
  private static Map<String, Object> record() {
    Map<String, Object> r = new HashMap<>();
    r.put("schema", 1); r.put("io", Boolean.TRUE);
    r.put("declaring_module", "Main"); r.put("entry", entryId());
    return r;
  }
  public static void main(String[] a) {
    CafRegistry fresh = new CafRegistry();
    ok("w278.caf-empty", fresh.size() == 0 && fresh.get("x.y") == null
        && fresh.cellsSnapshot().isEmpty());
    Object cell = new Object();
    ok("w278.caf-put", fresh.putIfAbsent("x.y", cell) == cell
        && fresh.putIfAbsent("x.y", new Object()) == cell && fresh.size() == 1);
    CafRegistry.resetForTests();
    CafRegistry.beginLinkStage();
    CafRegistry.register("w278.Caf", cell);
    ok("w278.caf-staged", CafRegistry.lookup("w278.Caf") == cell);
    CafRegistry.commitLinkStage();
    ok("w278.caf-committed", CafRegistry.lookup("w278.Caf") == cell
        && CafRegistry.stageCountForTest() == 0);
    CafRegistry.resetForTests();
    ok("w278.caf-reset", CafRegistry.lookup("w278.Caf") == null
        && CafRegistry.RUNTIME.size() == 0);
    ok("w278.entry-valid", JarMain.checkEntryRecord(record()) == null);
    ok("w278.marker-bytes", Arrays.equals(JarMain.PRIM_BOUNDS_MARKER_BYTES,
        "check-prim-bounds\n".getBytes(StandardCharsets.UTF_8)));
    String prev = System.getProperty(JarMain.STACK_LIMIT_PROPERTY);
    System.clearProperty(JarMain.STACK_LIMIT_PROPERTY);
    boolean dflt = JarMain.resolveStackLimit() == Abi.DEFAULT_STACK_LIMIT;
    System.setProperty(JarMain.STACK_LIMIT_PROPERTY, " 42 ");
    boolean parsed = JarMain.resolveStackLimit() == 42;
    System.setProperty(JarMain.STACK_LIMIT_PROPERTY, "0");
    String negStack = refused(JarMain::resolveStackLimit);
    if (prev == null) System.clearProperty(JarMain.STACK_LIMIT_PROPERTY);
    else System.setProperty(JarMain.STACK_LIMIT_PROPERTY, prev);
    ok("w278.stack-limit", dflt && parsed);
    ok("w278.bignat-round", AotWarmupMain.trainBigNatOps(2) == 1);
    ok("w278.neg-caf-nullkey", "CAF key".equals(refused(() -> fresh.get(null))));
    ok("w278.neg-caf-nullcell", "CAF cell".equals(refused(() -> fresh.putIfAbsent("k", null))));
    ok("w278.neg-caf-nostage", "no CAF link stage active on this thread"
        .equals(refused(CafRegistry::commitLinkStage)));
    CafRegistry.beginLinkStage();
    String dbl = refused(CafRegistry::beginLinkStage);
    CafRegistry.abortLinkStage();
    ok("w278.neg-caf-doublebegin", "CAF link stage already active on this thread".equals(dbl));
    Map<String, Object> bad = record(); bad.remove("io");
    ok("w278.neg-entry-missing", JarMain.checkEntryRecord(bad) != null
        && JarMain.checkEntryRecord(bad).contains("top-level keys must be exactly"));
    Map<String, Object> bad2 = record(); bad2.put("schema", 2);
    ok("w278.neg-entry-schema", "schema must be 1".equals(JarMain.checkEntryRecord(bad2)));
    Map<String, Object> bad3 = record();
    @SuppressWarnings("unchecked") Map<String, Object> id3 = (Map<String, Object>) bad3.get("entry");
    id3.put("name", "other");
    ok("w278.neg-entry-identity", "entry must be the exact main/:Main.main identity"
        .equals(JarMain.checkEntryRecord(bad3)));
    ok("w278.neg-stack", negStack != null && negStack.contains("must be positive"));
    ok("w278.neg-rounds", refused(() -> AotWarmupMain.trainBigNatOps(0)) != null);
    System.out.println("w278 all cases passed");
  }
}
"""

class W278ColdStartupTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/CafRegistry.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w278s4d-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W278ColdStartupCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])

    def test_regression_eager_shapes_gone(self) -> None:
        caf, jar, aot = (p.read_text(encoding="utf-8") for p in (CAF, JAR, AOT))
        self.assertNotIn("ConcurrentHashMap<String, Object> cells = new ConcurrentHashMap", caf)
        self.assertIn("cellsForWrite", caf)
        self.assertNotIn("private static final boolean INNER_TIMER =", jar)
        self.assertNotIn('"check-prim-bounds\\n".getBytes', jar)
        self.assertIn("coldTopLevelKeysRefusal", jar)
        self.assertNotIn("private static final String WARMUP_COUNTED_PRE_PROG = BigNatOps.encodeCountedProg", aot)
        self.assertNotIn("private static final byte[] FFI_TRAINING_BYTES", aot)
        self.assertIn("CountedProgs", aot)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W278ColdStartupCheck"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w278.caf-empty", "ok w278.caf-put", "ok w278.caf-staged", "ok w278.caf-committed",
                  "ok w278.caf-reset", "ok w278.entry-valid", "ok w278.marker-bytes", "ok w278.stack-limit",
                  "ok w278.bignat-round", "ok w278.neg-caf-nullkey", "ok w278.neg-caf-nullcell",
                  "ok w278.neg-caf-nostage", "ok w278.neg-caf-doublebegin", "ok w278.neg-entry-missing",
                  "ok w278.neg-entry-schema", "ok w278.neg-entry-identity", "ok w278.neg-stack",
                  "ok w278.neg-rounds", "w278 all cases passed"):
            self.assertIn(m, p.stdout)

if __name__ == "__main__":
    unittest.main()
