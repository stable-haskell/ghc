#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w293-e10: cold-startup trim in StartupTimings,
StartupEvents, PrePruneValidate; no fail-closed check weakened.
Regression: untraced forks paid BY_LABEL HashMap+copy at Phase init,
ArrayDeque/EnumMap from the untraced singleton, label hashing before
the destination check, per-record safeVmFlags recompute, the
StartupEvents.class monitor, and two JarFile opens per validation.
Positive (+): untraced NOOP scopes, traced record (jar_read+rts_init,
exit 7), gate toggle, silent discard, valid entry, attest JSON escape.
Negative (-): null/bogus labels unrecorded, silent get(0) refuses,
missing/bad entry.json -> EXIT_LINK, truncated jar -> EXIT_LOAD.
"""
from __future__ import annotations
import json, os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
TIM = ROOT / "jvm/rts/src/ghcjvm/rts/StartupTimings.java"
EVT = ROOT / "jvm/rts/src/ghcjvm/rts/StartupEvents.java"
PPV = ROOT / "jvm/rts/src/ghcjvm/rts/PrePruneValidate.java"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.io.*;
import java.util.*;
import java.util.zip.*;
public final class W293ColdStartupCheck {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  private static byte[] jar(String entryBody) throws IOException {
    ByteArrayOutputStream bos = new ByteArrayOutputStream();
    ZipOutputStream z = new ZipOutputStream(bos);
    z.putNextEntry(new ZipEntry("META-INF/MANIFEST.MF"));
    z.write("Manifest-Version: 1.0\r\n\r\n".getBytes()); z.closeEntry();
    if (entryBody != null) {
      z.putNextEntry(new ZipEntry("META-INF/ghcjvm/entry.json"));
      z.write(entryBody.getBytes()); z.closeEntry();
    }
    z.close(); return bos.toByteArray();
  }
  public static void main(String[] a) throws Exception {
    if (a.length > 0 && a[0].equals("traced")) {
      StartupTimings.begin("jar_read").close();
      StartupTimings.begin("no_such_phase").close();
      StartupTimings.begin(null).close();
      StartupTimings.begin("rts_init").close();
      StartupTimings.finish(7);
      System.out.println("traced-done"); return;
    }
    System.clearProperty("ghcjvm.startup.trace");
    StartupTimings.begin("jar_read").close();
    StartupTimings.begin(null).close();
    StartupTimings.begin("bogus").close();
    ok("w293.timings-untraced-noop", true);
    boolean was = TraceSink.isEnabled();
    StartupEvents.initEventLogging(false);
    boolean off = !TraceSink.isEnabled();
    StartupEvents.initEventLogging(true);
    boolean on = TraceSink.isEnabled();
    StartupEvents.initEventLogging(false);
    StartupEvents.initEventLogging(was);
    ok("w293.event-gate", off && on && TraceSink.isEnabled() == was);
    java.util.List<String> silent = StartupEvents.SILENT;
    boolean idx = false;
    try { silent.get(0); } catch (IndexOutOfBoundsException e) { idx = true; }
    ok("w293.silent-discard", !silent.add("x") && silent.size() == 0 && idx);
    Map<String, Object> id = new HashMap<>();
    id.put("entity", "binding"); id.put("module", ":Main"); id.put("name", "main");
    id.put("ns", "v"); id.put("unit", "main");
    Map<String, Object> rec = new HashMap<>();
    rec.put("schema", 1); rec.put("io", Boolean.TRUE);
    rec.put("declaring_module", "Main"); rec.put("entry", id);
    ok("w293.entry-valid", JarMain.checkEntryRecord(rec) == null);
    ok("w293.missing-entry-link", PrePruneValidate.validate(jar(null)).rc() == Abi.EXIT_LINK);
    ok("w293.badjson-link", PrePruneValidate.validate(jar("not json")).rc() == Abi.EXIT_LINK);
    ok("w293.trunc-load", PrePruneValidate.validate(new byte[]{80, 75, 3, 4}).rc() == Abi.EXIT_LOAD);
    System.out.println(PrePruneValidate.attestJson("a\"b\\c" + (char) 1 + "d", "00ff"));
    System.out.println("w293 all cases passed");
  }
}
"""
class W293ColdStartupTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS_CP / "ghcjvm/rts/PrePruneValidate.class"
        stale = not cls_file.is_file() or any(
            s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in (TIM, EVT, PPV))
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w293e10-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W293ColdStartupCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_regression_eager_shapes_gone(self) -> None:
        tim, evt, ppv = (p.read_text(encoding="utf-8") for p in (TIM, EVT, PPV))
        self.assertNotIn("BY_LABEL", tim)
        self.assertIn('case "jar_read" -> JAR_READ;', tim)
        self.assertIn("Phase.ALL", tim)
        self.assertIn("cachedSafeVmFlags", tim)
        self.assertIn("if (INSTANCE.destination == null) return Scope.NOOP;", tim)
        self.assertIn("active == null", tim)
        self.assertIn("EVENT_GATE_LOCK", evt)
        self.assertNotIn("synchronized (StartupEvents.class)", evt)
        self.assertNotIn("new JarFile", ppv)
        self.assertIn("files.get(JarMain.ENTRY_RESOURCE)", ppv)
        self.assertEqual(ppv.count("Main.readJar("), 1)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        cp = f"{self.cp}{os.pathsep}{RTS_CP}"
        p = subprocess.run(["java", "-cp", cp, "ghcjvm.rts.W293ColdStartupCheck"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w293.timings-untraced-noop", "ok w293.event-gate", "ok w293.silent-discard",
                  "ok w293.entry-valid", "ok w293.missing-entry-link", "ok w293.badjson-link",
                  "ok w293.trunc-load", "w293 all cases passed"):
            self.assertIn(m, p.stdout)
        attest = next(l for l in p.stdout.splitlines() if l.startswith('{"validated"'))
        parsed = json.loads(attest)
        self.assertEqual(parsed["jar"], 'a"b\\c\x01d')
        self.assertEqual(parsed["sha256"], "00ff")
        trace = Path(self.tmp.name) / "trace.jsonl"
        t = subprocess.run(["java", f"-Dghcjvm.startup.trace={trace}", "-cp", cp,
                            "ghcjvm.rts.W293ColdStartupCheck", "traced"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(t.returncode, 0, t.stdout + t.stderr)
        self.assertIn("traced-done", t.stdout)
        rec = json.loads(trace.read_text(encoding="utf-8").strip().splitlines()[-1])
        self.assertEqual([ph["name"] for ph in rec["phases"]], ["jar_read", "rts_init"])
        self.assertEqual(rec["exit_status"], 7)
        self.assertEqual(rec["boundary"], "image_exit")
        self.assertIn("safe_vm_flags", rec)
if __name__ == "__main__":
    unittest.main()
