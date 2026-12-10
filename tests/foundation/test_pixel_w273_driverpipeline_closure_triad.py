#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad w273-s1a: DriverPipeline consumes the extra closure.

``SourceDriver.resolveExtraClosure()`` already validates/caches the
``GHC_JVM_EXTRA_CLOSURE_DOCS_DIR`` + ``GHC_JVM_EXTRA_CLOSURE_JAR`` pair
and ``ResidentSourceWorker`` forwards it, but ``DriverPipeline`` built
``--ref-doc``/``--program`` argv only from boot docs/archive, so
closure-only bindings (``Control.Monad.unless``, ``System.Mem.performGC``,
tcrun021-shape ``Data.Map.Internal``) still refused ``not in the program``
on the Java/resident lane. The pipeline now appends closure docs as
``--ref-doc`` (both lanes) and the closure jar as a further ``--program``
(link lane), exactly as the bound boot archive rides.
* Regression: unset closure keeps tool argv byte-identical (legacy).
* Positive (+): valid pair appends sorted docs + jar in both tool argv
  shapes; a live resident-worker compile of the three shapes links.
* Negative (-): half/missing pair refuses naming the variable from the
  argv builders; unset after a set pair serves no stale closure.
"""
from __future__ import annotations

import json, os, subprocess, sys, tempfile, unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO = HERE.parents[1]
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(REPO / "scripts"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
BUILD = REPO / ".build" / "jvm"
DOCS_ENV, JAR_ENV = adapter.EXTRA_CLOSURE_DOCS_ENV, adapter.EXTRA_CLOSURE_JAR_ENV
CLOSURE = REPO / ".build" / "testsuite-closure" / "closure-archive.jar"
PROGS = {
    "unless": "module Main where\nimport Control.Monad (unless)\nmain = unless False (putStrLn \"unless-ok\")\n",
    "performGC": "module Main where\nimport System.Mem (performGC)\nmain = performGC >> putStrLn \"gc-ok\"\n",
    "mapInternal": "module Main where\nimport Data.Map.Internal (fromList)\nmain = print (fromList [(1, \"a\")])\n"}
HARNESS = """\
package ghcjvm.compiler.driver;
import ghcjvm.compiler.SourceDriver;
import java.nio.file.Path;
import java.util.List;
public class W273Probe {
  static Resources fakeRes(Path r) {
    Path b = r.resolve("x").toAbsolutePath();
    return new Resources(b, b, b, b, b, b, b, b, b, b, List.of(), b,
      List.of(new Resources.BootDoc(b.resolve("boot.jstg.json"), "a".repeat(64))), java.util.Map.of()); }
  static String trial(String docs, String jar, Path root) {
    if (docs == null) { System.clearProperty(SourceDriver.EXTRA_CLOSURE_DOCS_PROP); }
    else { System.setProperty(SourceDriver.EXTRA_CLOSURE_DOCS_PROP, docs); }
    if (jar == null) { System.clearProperty(SourceDriver.EXTRA_CLOSURE_JAR_PROP); }
    else { System.setProperty(SourceDriver.EXTRA_CLOSURE_JAR_PROP, jar); }
    try {
      var link = DriverPipeline.compileToolArgv(root.resolve("p.jar"),
          List.of(root.resolve("user.jstg.json")), List.of(root.resolve("boot.jstg.json")), true);
      var only = DriverPipeline.compileToolArgv(root.resolve("p.jar"),
          List.of(root.resolve("user.jstg.json")), List.of(root.resolve("boot.jstg.json")), false);
      var asm = DriverPipeline.assembleToolArgv(fakeRes(root), root.resolve("prog.jar"),
          root.resolve("out.jar"), List.of(root.resolve("boot-archive.jar")));
      return "LINK " + String.join(" ", link) + "\\nONLY " + String.join(" ", only)
          + "\\nASM " + String.join(" ", asm); }
    catch (IllegalStateException e) { return "REFUSE " + e.getMessage(); } }
  public static void main(String[] a) {
    Path root = Path.of(a[2]);
    System.out.println(trial(null, null, root));
    System.out.println(trial(a[0], a[1], root));
    System.out.println(trial(a[0], null, root));
    System.out.println(trial(null, null, root)); } }
"""


def _gate() -> bool:
    try: resolve_javac()
    except Exception: return False
    return all((BUILD / d).is_dir() for d in ("compiler", "rts", "validator"))


def _e2e_gate() -> bool:
    return _gate() and CLOSURE.is_file() and Path(os.environ.get("GHC_JVM_HOME", "")).is_dir()


class WiringStaticTest(unittest.TestCase):
    def test_pipeline_consumes_resolved_closure(self):
        pipe = (REPO / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java").read_text(encoding="utf-8")
        self.assertIn("SourceDriver.resolveExtraClosure()", pipe)
        self.assertNotIn("Remaining seam", (REPO / "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java").read_text(encoding="utf-8"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


@unittest.skipUnless(_gate(), "needs javac and .build/jvm/{compiler,rts,validator}")
class PipelineArgvTest(unittest.TestCase):
    def test_triad_argv_shapes(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); docs = root / "docs"; docs.mkdir()
            for n in ("containers_Data.Map.Internal.jstg.json", "base_System.Mem.jstg.json"): (docs / n).write_text("{}", encoding="utf-8")
            jar = root / "closure-archive.jar"; jar.write_bytes(b"jar")
            src = root / "W273Probe.java"; src.write_text(HARNESS, encoding="utf-8")
            classes = cached_javac([src, *sorted((REPO / "jvm/compiler/src").rglob("*.java"))],
                                   classpath=[BUILD / "rts", BUILD / "validator"], timeout_s=900)
            java = str(Path(resolve_javac()).with_name("java"))
            out = subprocess.run([java, "-cp", f"{classes}:{BUILD / 'rts'}:{BUILD / 'validator'}",
                                  "ghcjvm.compiler.driver.W273Probe", str(docs), str(jar), str(root)],
                                 capture_output=True, text=True, timeout=120)
            self.assertEqual(out.returncode, 0, out.stderr[-1000:])
            blocks = out.stdout.split("LINK ")[1:]
            self.assertEqual(len(blocks), 3, out.stdout)  # unset, set, unset-again; half = REFUSE
            unset, closure = blocks[0], blocks[1]
            self.assertNotIn("closure-archive", unset); self.assertNotIn("System.Mem", unset)
            self.assertEqual(blocks[2].split("ASM ")[0], unset.split("ASM ")[0])  # no stale docs
            for doc in ("containers_Data.Map.Internal.jstg.json", "base_System.Mem.jstg.json"):
                self.assertEqual(closure.count(f"--ref-doc {docs}/{doc}"), 2)  # link + compile-only
            self.assertLess(closure.index("base_System.Mem"), closure.index("containers_Data.Map"))  # sorted
            asm = closure.split("ASM ")[1]
            self.assertIn(f"--program {root}/boot-archive.jar --program {jar}", asm)
            self.assertIn("REFUSE", out.stdout); self.assertIn(JAR_ENV, out.stdout)


@unittest.skipUnless(_e2e_gate(), "needs GHC_JVM_HOME install and .build/testsuite-closure/closure-archive.jar")
class ResidentE2ETest(unittest.TestCase):
    def test_resident_worker_links_three_shapes(self):
        docs_dir = str(CLOSURE.parent); java = str(Path(resolve_javac()).with_name("java"))
        cp = ":".join(str(BUILD / d) for d in ("compiler", "rts", "validator"))
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            env = {k: v for k, v in os.environ.items() if k not in (DOCS_ENV, JAR_ENV)}
            proc = subprocess.Popen([java, "-cp", cp, adapter.RESIDENT_WORKER_MAIN],
                                    stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                    text=True, cwd=str(root), env=env)
            try:
                for i, (name, prog) in enumerate(PROGS.items(), 1):
                    (root / "Main.hs").write_text(prog, encoding="utf-8")
                    req = {"id": i, "argv": ["Main.hs", "-o", f"{name}.jar"], "cwd": str(root),
                           "env": {DOCS_ENV: docs_dir, JAR_ENV: str(CLOSURE)}}
                    proc.stdin.write(json.dumps(req) + "\n"); proc.stdin.flush()
                    resp = json.loads(proc.stdout.readline())
                    self.assertEqual(resp["rc"], 0, f"{name}: {resp.get('stderr', '')[-1000:]}")
                    run = subprocess.run([java, "-jar", str(root / f"{name}.jar")],
                                         capture_output=True, text=True, timeout=120)
                    self.assertEqual(run.returncode, 0, run.stderr[-1000:])
            finally:
                proc.stdin.close(); proc.wait(timeout=30); proc.stdout.close()


if __name__ == "__main__":
    unittest.main()
