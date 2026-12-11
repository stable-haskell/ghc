#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w293-e03): driver throughput hot paths.
Regression: parallel boot intake (memoized read/hash/parse/opt merged in
sorted order), memo link-lane pre-read, single-read ref-lane seeding keep
first-refusal order and byte-identical jars across in-process compiles.
Positive: --boot-docs twice identical jars; --ref-doc jar equals plain jar;
parse/opt memo identity across spec spellings; gate flip misses, restore hits.
Negative: junk/duplicate boot docs refuse exit 3; junk never poisons memo."""
from __future__ import annotations
import json, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build" / "jvm"
SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
HARNESS = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.Doc; import ghcjvm.compiler.opt.OptCtx; import ghcjvm.rts.Json;
import java.io.*; import java.nio.charset.StandardCharsets; import java.nio.file.*; import java.util.*;
public final class W293Probe {
  static PrintStream realErr;
  static void ck(String n, boolean c, String d) { if (!c) throw new AssertionError(n + ": " + d); }
  static String runToErr(String[] argv, int[] code) {
    ByteArrayOutputStream buf = new ByteArrayOutputStream();
    System.setErr(new PrintStream(buf, true, StandardCharsets.UTF_8));
    try { code[0] = Main.run(argv); } finally { System.setErr(realErr); }
    return buf.toString(StandardCharsets.UTF_8); }
  static byte[] jar(String boot, String user, String out, String... extra) throws Exception {
    List<String> a = new ArrayList<>(List.of("--jar", out)); a.addAll(List.of(extra));
    if (boot != null) { a.add("--boot-docs"); a.add(boot); }
    a.add(user); int[] code = new int[1];
    String err = runToErr(a.toArray(new String[0]), code);
    ck("compile-exit", code[0] == 0, "exit=" + code[0] + " err=" + err);
    return Files.readAllBytes(Path.of(out)); }
  public static void main(String[] args) throws Exception {
    realErr = System.err; Path td = Path.of(args[1]);
    String user = td.resolve("User1.jstg.json").toString();
    switch (args[0]) {
      case "regression" -> {
        String boot = td.resolve("boot").toString();
        byte[] j1 = jar(boot, user, td.resolve("r1.jar").toString());
        byte[] j2 = jar(boot, user, td.resolve("r2.jar").toString());
        ck("jar-identical", Arrays.equals(j1, j2), "parallel boot merge not deterministic");
        ck("jar-nonempty", j1.length > 0, "empty jar"); }
      case "positive" -> {
        byte[] plain = jar(null, user, td.resolve("p1.jar").toString());
        byte[] withRef = jar(null, user, td.resolve("p2.jar").toString(), "--ref-doc", td.resolve("RefUnref.jstg.json").toString());
        ck("ref-jar-equal", Arrays.equals(plain, withRef), "ref lane changed entries");
        byte[] bytes = Files.readAllBytes(Path.of(user));
        Doc p1 = DocMemo.parse(bytes);
        ck("parse-identity", p1 == DocMemo.parse(bytes), "parse memo miss on repeat");
        String hash = DocMemo.hashOf(bytes);
        Doc o1 = DocMemo.optimize(p1, hash, "default", new OptCtx(true, 4));
        ck("spec-spelling-hit", o1 == DocMemo.optimize(p1, hash, " default ", new OptCtx(true, 4)), "canonical spec missed");
        java.lang.reflect.Field f = DocMemo.class.getDeclaredField("OPTIMIZED"); f.setAccessible(true);
        int before = ((Map<?, ?>) f.get(null)).size();
        System.setProperty("ghcjvm.codegen.demandProducerCloning", "true");
        try { DocMemo.optimize(p1, hash, "default", new OptCtx(true, 4));
          ck("gate-flip-miss", ((Map<?, ?>) f.get(null)).size() > before, "stale entry after gate flip"); }
        finally { System.setProperty("ghcjvm.codegen.demandProducerCloning", "false"); }
        ck("gate-restore-hit", DocMemo.optimize(p1, hash, "default", new OptCtx(true, 4)) == o1, "restore missed"); }
      case "negative" -> {
        int[] code = new int[1];
        String err = runToErr(new String[]{"--jar", td.resolve("n1.jar").toString(), "--boot-docs", td.resolve("junkboot").toString(), user}, code);
        ck("junk-boot-refused", code[0] == 3, "exit=" + code[0] + " err=" + err);
        err = runToErr(new String[]{"--jar", td.resolve("n2.jar").toString(), "--boot-docs", td.resolve("dupboot").toString(), user}, code);
        ck("dup-boot-refused", code[0] == 3 && err.contains("given twice"), "exit=" + code[0] + " err=" + err);
        byte[] junk = "not-a-jstg-doc".getBytes(StandardCharsets.UTF_8);
        for (int i = 0; i < 2; i++) {
          try { DocMemo.parse(junk); ck("junk-doc", false, "junk parsed"); }
          catch (Json.Refused expected) { /* fail-closed, uncached */ } }
        byte[] good = Files.readAllBytes(Path.of(user));
        ck("memo-unpoisoned", DocMemo.parse(good) == DocMemo.parse(good), "valid parse poisoned"); }
      default -> throw new AssertionError("unknown case " + args[0]); }
    System.out.println("CASE-OK " + args[0]); }
}
'''
def _doc(mod):
    sym = {"entity": "binding", "module": mod, "name": "k0", "ns": "d", "unit": "main"}
    arg = {"id": {"entity": "binding", "name": "x", "ns": "v", "ord": 2}, "reps": ["int32"]}
    rhs = {"args": [arg], "body": {"e": "lit", "lit": {"l": "number", "type": "int32", "value": "7"}},
           "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": ["int32"], "update": "updatable"}
    bind = {"binder": {"exported": True, "id": sym, "reps": ["lifted"]}, "rhs": rhs}
    return {"format": "jstg", "version": "2.2-draft", "opt": "-O1", "opt_flags": [], "constructors": [],
            "tycons": [], "requires": [], "externals": [], "module": {"name": mod, "unit": "main"},
            "interface": {"hash": "0" * 32, "imports": []}, "producer": {"frontend": "w293", "ghc": "9.14"},
            "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
                        "source_profile": "stable-ghc-9.14", "word_bits": 64},
            "bindings": [{"kind": "bind", "rec": False, "binds": [bind]}]}
def _write(path, doc):
    path.write_text(json.dumps(doc, sort_keys=True, separators=(",", ":")), encoding="utf-8")
class W293DriverThroughputTriad(unittest.TestCase):
    def run_case(self, case):
        if not all((BUILD / m).is_dir() for m in ("compiler", "rts")):
            self.skipTest("compiler/rts not built (make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp); boot = td / "boot"; boot.mkdir()
            for i in range(10):
                _write(boot / f"Boot{i:02d}.jstg.json", _doc(f"Boot{i:02d}"))
            _write(td / "User1.jstg.json", _doc("User1")); _write(td / "RefUnref.jstg.json", _doc("RefUnref"))
            junk = td / "junkboot"; junk.mkdir()
            (junk / "Aaa.jstg.json").write_text("not-a-jstg-doc", encoding="utf-8"); _write(junk / "Bbb.jstg.json", _doc("Bbb"))
            dup = td / "dupboot"; dup.mkdir()
            _write(dup / "A.jstg.json", _doc("DupMod")); _write(dup / "B.jstg.json", _doc("DupMod"))
            src = td / "W293Probe.java"; src.write_text(HARNESS, encoding="utf-8")
            prebuilt = [BUILD / "compiler", BUILD / "rts"]
            classes = cached_javac([SRC / "Main.java", SRC / "DocMemo.java", src], classpath=prebuilt, timeout_s=300)
            cp = ":".join([str(classes), *map(str, prebuilt)])
            r = subprocess.run(["java", "-cp", cp, "ghcjvm.compiler.W293Probe", case, str(td)],
                               cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(r.returncode, 0, r.stdout[-2000:] + r.stderr[-2000:])
            self.assertIn(f"CASE-OK {case}", r.stdout)
    def test_regression_parallel_boot_determinism(self):
        self.run_case("regression")
    def test_positive_ref_lane_and_memo_hits(self):
        self.run_case("positive")
    def test_negative_fail_closed(self):
        self.run_case("negative"); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
