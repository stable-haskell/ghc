# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: resident-worker per-request state isolation (w271).

Regression: one resident JVM leaked ambient state across sequential
compiles -- ``--pkg-cas-dir`` left ``ghcjvm.pkgCasDir`` set forever, the
in-process lane never received the cold child's ``-Dghcjvm.codegen.prof*``
flags, ``user.dir`` was never restored, and a prior compile's cross-JAR
index stayed active, diverging warm runs from cold (the -836 PASS drop).

Positive (+): flagged then flagless runs leave no residue; ``-prof`` arms
then clears codegen properties; sequential ``Main`` opt legs stay identical.
Negative (-): an unknown-flag refusal between good runs changes neither
the next exit code nor its diagnostics. Cold parity is checked per leg.
"""
import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac

REPO = Path(__file__).resolve().parents[2]
BUILD = Path(os.environ.get("BUILD_ROOT", str(REPO / ".build"))) / "jvm"
CP = [BUILD / n for n in ("compiler", "rts", "validator")]
CP.append(REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar")
DOC = REPO / "jvm/compiler/test/ghcjvm/compiler/fixtures/h0-string-addr/H0Pass.jstg.json"
PROBE = r'''
import ghcjvm.compiler.Main;
import ghcjvm.compiler.SourceDriver;
import java.nio.file.*;
import java.security.MessageDigest;
import java.util.HexFormat;
public class W271Probe {
  static String sha(Path p) throws Exception {
    return Files.exists(p) ? HexFormat.of().formatHex(
        MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(p))) : "-";
  }
  static String emitSha(Path d) throws Exception {
    try (var s = Files.list(d)) {
      return s.filter(p -> p.toString().endsWith(".opt.jstg.json")).findFirst()
          .map(p -> { try { return sha(p); } catch (Exception e) { return "?"; } }).orElse("-");
    }
  }
  static String prop(String k) { String v = System.getProperty(k); return v == null ? "<null>" : v; }
  public static void main(String[] a) throws Exception {
    Path tmp = Path.of(a[0]);
    Files.writeString(tmp.resolve("M.hs"), "module M where\nx = 1 :: Int\n");
    System.setProperty("user.dir", tmp.toString());
    int r1 = SourceDriver.run(new String[]{"--pkg-cas-dir", "/tmp/w271-cas", "M.hs"});
    int r2 = SourceDriver.run(new String[]{"M.hs"});
    System.out.println("pkgcas r=" + r1 + "," + r2 + " prop=" + prop("ghcjvm.pkgCasDir"));
    int r3 = SourceDriver.run(new String[]{"-prof", "M.hs"});
    System.out.println("prof r=" + r3 + " prof=" + prop("ghcjvm.codegen.prof")
        + " scope=" + prop("ghcjvm.codegen.profScope") + " cas=" + prop("ghcjvm.pkgCasDir"));
    int r4 = SourceDriver.run(new String[]{"--bogus", "M.hs"});
    int r5 = SourceDriver.run(new String[]{"M.hs"});
    System.out.println("neg r=" + r4 + "," + r5 + " cas=" + prop("ghcjvm.pkgCasDir"));
    Path doc = Path.of(a[1]);
    for (String d : new String[]{"D1", "D2", "D3"}) Files.createDirectories(tmp.resolve(d));
    int m1 = Main.run(new String[]{"--jar", tmp.resolve("1.jar").toString(),
        "--emit-opt-jstg=" + tmp.resolve("D1"), doc.toString()});
    int m2 = Main.run(new String[]{"--jar", tmp.resolve("2.jar").toString(),
        "--emit-opt-jstg=" + tmp.resolve("D2"), "--opt-jstg=none", doc.toString()});
    int m3 = Main.run(new String[]{"--jar", tmp.resolve("3.jar").toString(),
        "--emit-opt-jstg=" + tmp.resolve("D3"), doc.toString()});
    System.out.println("main r=" + m1 + "," + m2 + "," + m3
        + " e1=" + emitSha(tmp.resolve("D1")) + " e2=" + emitSha(tmp.resolve("D2"))
        + " e3=" + emitSha(tmp.resolve("D3")) + " j1=" + sha(tmp.resolve("1.jar"))
        + " j2=" + sha(tmp.resolve("2.jar")) + " j3=" + sha(tmp.resolve("3.jar")));
  }
}
'''


def _env() -> dict:
    return {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}


def _java(main, args, cwd=None, inp=None):
    return subprocess.run(["java", "-cp", os.pathsep.join(map(str, CP)), main, *args],
                          cwd=cwd, env=_env(), input=inp,
                          capture_output=True, text=True, timeout=300)


class ResidentIsolationTest(unittest.TestCase):
    def test_warm_sequence_matches_cold(self):
        if not all(p.exists() for p in CP) or not DOC.is_file():
            self.skipTest("built compiler classes or fixture missing")
        with tempfile.TemporaryDirectory(prefix="w271-") as td:
            tmp = Path(td)
            src = tmp / "W271Probe.java"
            src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=CP)
            run = subprocess.run(
                ["java", "-cp", os.pathsep.join([str(classes), *map(str, CP)]),
                 "W271Probe", str(tmp), str(DOC)],
                env=_env(), capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr[-3000:])
            out = run.stdout
            self.assertIn("pkgcas r=1,1 prop=<null>", out)
            self.assertIn("prof r=1 prof=<null> scope=<null> cas=<null>", out)
            self.assertIn("neg r=1,1 cas=<null>", out)
            self.assertIn("unrecognised flag: --bogus", run.stderr + out)
            line = next(ln for ln in out.splitlines() if ln.startswith("main "))
            kv = dict(t.split("=", 1) for t in line.split()[1:] if "=" in t)
            self.assertEqual((kv["e1"], kv["j1"]), (kv["e3"], kv["j3"]))
            self.assertNotEqual(kv["e1"], kv["e2"])
            self.assertNotEqual(kv["j1"], kv["j2"])
            (tmp / "M.hs").write_text("module M where\nx = 1 :: Int\n", encoding="utf-8")
            cold = _java("ghcjvm.compiler.SourceDriver",
                         ["--pkg-cas-dir", "/tmp/w271-cas", "M.hs"], cwd=str(tmp))
            self.assertEqual(cold.returncode, 1)
            self.assertIn("GHC_JVM_HOME is not set", cold.stderr)


class ResidentWorkerSequenceTest(unittest.TestCase):
    def test_worker_sequence_parity(self):
        if not all(p.exists() for p in CP):
            self.skipTest("built compiler classes missing")
        with tempfile.TemporaryDirectory(prefix="w271w-") as td:
            tmp = Path(td)
            (tmp / "M.hs").write_text("module M where\nx = 1 :: Int\n", encoding="utf-8")
            base = {"cwd": str(tmp), "timeout_ms": 60000}
            reqs = [{**base, "id": i, "argv": a} for i, a in (
                ("a", ["--pkg-cas-dir", "/tmp/w271-cas", "M.hs"]),
                ("b", ["M.hs"]), ("c", ["--bogus", "M.hs"]), ("d", ["M.hs"]))]
            proc = _java("ghcjvm.compiler.driver.ResidentSourceWorker", [],
                         inp="".join(json.dumps(r) + "\n" for r in reqs))
            self.assertEqual(proc.returncode, 0, proc.stderr[-3000:])
            resps = [json.loads(ln) for ln in proc.stdout.splitlines() if ln.strip()]
            self.assertEqual([r["id"] for r in resps], ["a", "b", "c", "d"])
            self.assertEqual([r["rc"] for r in resps], [1, 1, 1, 1])
            self.assertEqual(resps[0]["stderr"], resps[1]["stderr"])
            self.assertEqual(resps[1]["stderr"], resps[3]["stderr"])
            self.assertIn("unrecognised flag: --bogus", resps[2]["stderr"])


if __name__ == "__main__":
    unittest.main()
