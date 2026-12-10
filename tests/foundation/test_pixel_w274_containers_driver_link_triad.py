#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad w274-s2b: containers compiles still refuse post-w273.

Job-1792: ``GMapAssoc``/``GMapTop``/``tcrun021`` (all ``-package
containers``) still fail ``call of Data.Map.Internal.lookup /
Data.Set.Internal.fromList from unit containers-0.8, which is not in
the program`` although w273 made ``DriverPipeline`` consume the extra
closure. Root cause: the w271 "cold fallback" only bypassed the
resident worker; ``maybe_route_via_daemon`` ran first and, on a healthy
probe, left daemon keys in ``clean``, so the "cold" compile self-routed
to ghcd -- whose long-lived JVM resolves the closure from its SPAWN
env/properties, never this compile's env (per-request env exists only
for the resident worker, w272). The bootlib snapshot has no containers
modules, so Admission refuses exactly as quoted. Closure-backed
compiles must therefore also skip the daemon and take the genuinely
cold native CLI, which honours ``GHC_JVM_EXTRA_CLOSURE_*`` from its env.
DriverPipeline gains the symmetric seam: the binding ``run()`` resolves
fail-closed becomes the authoritative in-process ``activeClosure`` the
argv builders consume, so direct-entry lanes (ghcd/worker calling
``run`` without ``SourceDriver.compile`` publishing) cannot diverge.
* Regression: live-daemon probe + ``-package containers`` argv routes
  daemon-stripped (closure keys kept), never unchanged.
* Positive (+): non-backed and legacy 3-arg daemon calls stay
  identity; both ``-package`` spellings and the renaming shape strip;
  valid ambient pair still appends in the Java builders.
* Negative (-): pinned bad socket still refuses fail-closed before any
  strip; unparseable package word strips instead of raising (cold path
  refuses loudly); Java half pair with no active binding refuses
  naming the jar variable.
"""
from __future__ import annotations
import subprocess, sys, tempfile, unittest
from contextlib import redirect_stderr
from io import StringIO
from pathlib import Path
HERE = Path(__file__).resolve().parent; REPO = HERE.parents[1]
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(REPO / "scripts"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
BUILD = REPO / ".build" / "jvm"
DOCS, JAR = adapter.EXTRA_CLOSURE_DOCS_ENV, adapter.EXTRA_CLOSURE_JAR_ENV
TCRUN = ["tcrun021.hs", "-o", "tcrun021.jar", "-package", "containers"]
LIVE = "#!%s\nimport sys\nsys.exit(0 if '--daemon-status' in sys.argv[1:] else 1)\n" % sys.executable
HARNESS = """\
package ghcjvm.compiler.driver;
import ghcjvm.compiler.SourceDriver;
import java.nio.file.*; import java.util.List;
public class W274Probe {
  static Resources fakeRes(Path r) { Path b = r.resolve("x").toAbsolutePath();
    return new Resources(b,b,b,b,b,b,b,b,b,b,List.of(),b,
      List.of(new Resources.BootDoc(b.resolve("boot.jstg.json"), "a".repeat(64))), java.util.Map.of()); }
  static String trial(boolean active, String docs, String jar, Path root) {
    DriverPipeline.activeClosure = active ? new SourceDriver.ExtraClosure(
        List.of(root.resolve("docs/c.jstg.json")), root.resolve("docs"), root.resolve("closure.jar")) : null;
    System.setProperty(SourceDriver.EXTRA_CLOSURE_DOCS_PROP, docs == null ? "" : docs);
    System.setProperty(SourceDriver.EXTRA_CLOSURE_JAR_PROP, jar == null ? "" : jar);
    try {
      var link = DriverPipeline.compileToolArgv(root.resolve("p.jar"),
          List.of(root.resolve("u.jstg.json")), List.of(root.resolve("boot.jstg.json")), true);
      var asm = DriverPipeline.assembleToolArgv(fakeRes(root), root.resolve("prog.jar"),
          root.resolve("out.jar"), List.of(root.resolve("boot-archive.jar")));
      return "LINK " + String.join(" ", link) + "\\nASM " + String.join(" ", asm); }
    catch (IllegalStateException e) { return "REFUSE " + e.getMessage(); } }
  public static void main(String[] a) {
    Path root = Path.of(a[0]);
    System.out.println(trial(true, null, null, root));
    System.out.println(trial(false, a[1], a[2], root));
    System.out.println(trial(false, a[1], null, root)); } }
"""
def _target(root: Path) -> object:
    return adapter.InstalledTarget(compiler=root / "bin/j", prefix=root, java_home=root,
        ghc_version="9.14", compiler_sha256="0" * 64, index_sha256="0" * 64, java_version="25.0.1")
def _gate() -> bool:
    try: resolve_javac()
    except Exception: return False
    return all((BUILD / d).is_dir() for d in ("compiler", "rts", "validator"))

class DaemonRouteTest(unittest.TestCase):
    def _setup(self, tmp: str, **over: str):
        root = Path(tmp); probe = root / "live-probe"
        probe.write_text(LIVE, encoding="utf-8"); probe.chmod(0o755)
        clean = {"PATH": "/bin", "GHC_JVM_USE_GHCD": "1", "GHC_JVM_USE_DAEMON": "1",
                 "GHC_DAEMON_SOCKET": str(root / "d.sock"), "KEEP": "yes", DOCS: "/x/docs", JAR: "/x/closure.jar"}
        clean.update(over); return _target(root), [str(probe)], clean
    def test_regression_containers_never_take_daemon(self):
        with tempfile.TemporaryDirectory() as tmp:
            target, prefix, clean = self._setup(tmp); before = dict(clean)
            with redirect_stderr(StringIO()) as err:
                routed = adapter.maybe_route_via_daemon(clean, prefix, target, TCRUN)
            self.assertEqual(err.getvalue(), "")
            self.assertIsNot(routed, clean); self.assertEqual(clean, before)
            for key in ("GHC_JVM_USE_GHCD", "GHC_JVM_USE_DAEMON", "GHC_DAEMON_SOCKET"):
                self.assertNotIn(key, routed)
            self.assertEqual(routed[DOCS], "/x/docs"); self.assertEqual(routed[JAR], "/x/closure.jar")
    def test_positive_spellings_and_unchanged_routes(self):
        with tempfile.TemporaryDirectory() as tmp:
            target, prefix, clean = self._setup(tmp)
            for argv in (["Main.hs", "-package=containers"], ["Main.hs", "-package", "containers (Data.Map as Map)"]):
                routed = adapter.maybe_route_via_daemon(dict(clean), prefix, target, argv)
                self.assertNotIn("GHC_JVM_USE_GHCD", routed, argv)
            self.assertIs(adapter.maybe_route_via_daemon(clean, prefix, target, ["Main.hs", "-o", "Main.jar"]), clean)
            self.assertIs(adapter.maybe_route_via_daemon(clean, prefix, target), clean)
    def test_negative_bad_socket_and_unparseable_word(self):
        with tempfile.TemporaryDirectory() as tmp:
            target, prefix, clean = self._setup(tmp, GHC_DAEMON_SOCKET="rel.sock")
            with self.assertRaises(adapter.AdapterError):
                adapter.maybe_route_via_daemon(clean, prefix, target, TCRUN)
            target, prefix, clean = self._setup(tmp)
            routed = adapter.maybe_route_via_daemon(dict(clean), prefix, target, ["Main.hs", "-package", "containers-0.8"])
            self.assertNotIn("GHC_JVM_USE_GHCD", routed)  # cold refuses loudly, never daemon

@unittest.skipUnless(_gate(), "needs javac and .build/jvm/{compiler,rts,validator}")
class PipelineActiveClosureTest(unittest.TestCase):
    def test_triad_active_binding_wins(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); docs = root / "docs"; docs.mkdir()
            (docs / "c.jstg.json").write_text("{}", encoding="utf-8"); (root / "closure.jar").write_bytes(b"jar")
            src = root / "W274Probe.java"; src.write_text(HARNESS, encoding="utf-8")
            classes = cached_javac([src, *sorted((REPO / "jvm/compiler/src").rglob("*.java"))],
                                   classpath=[BUILD / "rts", BUILD / "validator"], timeout_s=900)
            java = str(Path(resolve_javac()).with_name("java"))
            out = subprocess.run([java, "-cp", f"{classes}:{BUILD / 'rts'}:{BUILD / 'validator'}",
                                  "ghcjvm.compiler.driver.W274Probe", str(root), str(docs),
                                  str(root / "closure.jar")], capture_output=True, text=True, timeout=120)
            self.assertEqual(out.returncode, 0, out.stderr[-1000:])
            lines = out.stdout.splitlines(); self.assertEqual(len(lines), 5, out.stdout)
            self.assertIn("--ref-doc %s" % (docs / "c.jstg.json"), lines[0])  # active, blank ambient
            self.assertIn("--program %s" % (root / "closure.jar"), lines[1])
            self.assertIn("--ref-doc %s" % (docs / "c.jstg.json"), lines[2])  # ambient pair
            self.assertIn("REFUSE", lines[4]); self.assertIn(JAR, lines[4])   # half pair
            self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

if __name__ == "__main__":
    unittest.main()
