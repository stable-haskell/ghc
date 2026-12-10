# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w273-s4d): MHU loop / ghcApi reexport parity.

Regression: ``multipleHomeUnits_loop`` names its targets (``Loop``,
``Loop1``) under ``-i./loop`` and compiles ``Loop.hs-boot`` beside
``Loop.hs``; the PureTH unit classifier resolved targets only under
the working/invocation dirs, so impure splices in ``loop/Loop1.hs``
and ``Loop.hs-boot`` passed ungated. Positive (+): pure loop units
resolve through ``-i`` (joined, split, ``=``) dirs, and ghcApi-style
renaming reexports (``-package ghc (Mod as Prelude)``,
``-reexported-module`` values) are never classified as targets.
Negative (-): impure splices behind every one of those shapes still
refuse, and the target wrapper refuses an empty run argument (the
unstaged-libdir ``""`` T9595 shape) instead of running it.
"""
import importlib.util
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).parent))
sys.path.insert(0, str(ROOT / "scripts"))
from _jvm_test_cache import cached_javac  # noqa: E402
_spec = importlib.util.spec_from_file_location(
    "ghc_testsuite_target_wrapper_w273",
    ROOT / "scripts" / "ghc_testsuite_target_wrapper.py")
wrapper = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = wrapper
_spec.loader.exec_module(wrapper)

HARNESS = r'''
package ghcjvm.compiler.driver;
import ghcjvm.compiler.SourceDriver;
import java.nio.file.Files; import java.nio.file.Path;
import java.time.Duration; import java.util.List;
public final class W273Check {
  private W273Check() {}
  static void ok(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static boolean refused(Path dir, List<String> unitArgs) {
    var req = new SourceDriver.Request("multipleHomeUnits_loop.hs",
        dir.toAbsolutePath(), dir.resolve("out.jar").toAbsolutePath(), "-O1",
        Duration.ofSeconds(60), false, false, false, false, false, false,
        unitArgs, List.of());
    var r = PureThPhaseHook.hooks().beforeFrontend(
        new DriverPhaseHooks.FrontendStageContext(req));
    return r.isPresent();
  }
  static final String BAD =
      "{-# LANGUAGE TemplateHaskell #-}\nmodule %s where\n"
      + "gen = $(do { runIO (print 1); return [] })\n";
  static final String GOOD = "module %s where\nx = 1\n";
  public static void main(String[] a) throws Exception {
    Path tmp = Path.of(a[0]);
    // Regression: Loop1 resolves only through the unit's -i./loop dir.
    Path d1 = tmp.resolve("loop"); Files.createDirectories(d1.resolve("loop"));
    Files.writeString(d1.resolve("loop/Loop.hs"), GOOD.formatted("Loop"));
    Files.writeString(d1.resolve("loop/Loop1.hs"), BAD.formatted("Loop1"));
    Files.writeString(d1.resolve("unitLoop"),
        "-i -i./loop Loop Loop1 -package-id a -this-unit-id loop\n");
    ok(refused(d1, List.of("-unit", "@unitLoop")),
        "regression: impure loop/Loop1.hs via -i./loop refused");
    // Regression: the .hs-boot sibling of a resolved target compiles too.
    Path d2 = tmp.resolve("boot"); Files.createDirectories(d2.resolve("loop"));
    Files.writeString(d2.resolve("loop/Loop.hs"), GOOD.formatted("Loop"));
    Files.writeString(d2.resolve("loop/Loop.hs-boot"), BAD.formatted("Loop"));
    Files.writeString(d2.resolve("unitLoop"), "-i./loop Loop -this-unit-id loop\n");
    ok(refused(d2, List.of("-unit=@unitLoop")),
        "regression: impure Loop.hs-boot refused");
    // Positive: pure loop + ghcApi renaming/reexport values never classify.
    Path d3 = tmp.resolve("good"); Files.createDirectories(d3.resolve("loop"));
    Files.writeString(d3.resolve("loop/Loop.hs"), GOOD.formatted("Loop"));
    Files.writeString(d3.resolve("loop/Loop1.hs"), GOOD.formatted("Loop1"));
    Files.writeString(d3.resolve("unitGhcApi"),
        "-i loop -package ghc (GHC.Utils.Outputable as Prelude) "
        + "-reexported-module Foo.Bar Loop Loop1 -this-unit-id loop\n");
    ok(!refused(d3, List.of("-unit", "@unitGhcApi")),
        "positive: pure loop units + renaming reexport admit");
    // Negative: split -i dir hides nothing; = form resolves too.
    Path d4 = tmp.resolve("split"); Files.createDirectories(d4.resolve("loop"));
    Files.writeString(d4.resolve("loop/Loop1.hs"), BAD.formatted("Loop1"));
    Files.writeString(d4.resolve("unitLoop"), "-i loop Loop1 -this-unit-id loop\n");
    ok(refused(d4, List.of("-unit", "@unitLoop")),
        "negative: impure target via split -i dir refused");
    Files.writeString(d4.resolve("unitEq"), "-i=loop Loop1 -this-unit-id loop\n");
    ok(refused(d4, List.of("-unit", "@unitEq")),
        "negative: impure target via -i=dir refused");
    System.out.println("W273 OK");
  }
}
'''
HOOK = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java"


class MhuGhcApiTriad(unittest.TestCase):
    def test_java_unit_classifier_legs(self):
        cp = [ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts",
              ROOT / ".build/jvm/validator"]
        if not all(p.is_dir() for p in cp):
            self.skipTest("compiler classes absent: run make compiler-build-fast")
        with tempfile.TemporaryDirectory(prefix="w273-") as td:
            src = Path(td) / "W273Check.java"
            src.write_text(HARNESS, encoding="utf-8")
            out = cached_javac([HOOK, src], classpath=cp)
            java = Path(shutil.which("javac")).parent / "java"
            run = subprocess.run(
                [str(java), "-cp", ":".join([str(out), *[str(p) for p in cp]]),
                 "ghcjvm.compiler.driver.W273Check", td],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:] + run.stdout)
            self.assertIn("W273 OK", run.stdout)

    def test_wrapper_run_arg_parity(self):
        wrapper.check_arguments(["/nix/lib/ghc-9.14.1"], {})
        opts, prog = wrapper.translate_rts_args(["/nix/lib/ghc-9.14.1"])
        self.assertEqual((opts, prog), ([], ["/nix/lib/ghc-9.14.1"]))
        for argv in ([""], ["ok", ""], ["", "ok"]):
            with self.subTest(argv=argv):
                with self.assertRaises(wrapper.Refused):
                    wrapper.check_arguments(list(argv), {})


if __name__ == "__main__":
    unittest.main()
