# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: w272 remaining ``[pre_cmd failed: 2]`` + stats fix.

``T2615``/``multipleHomeUnits_o-files``/``process007`` (``$MAKE``),
``T4198``/``process011`` (``{compiler}``) plus ``size_hello_obj``
``FileNotFoundError`` share one shape: a native-shaped invocation
(pure ``.c``/``.o`` helper, or compile-only ``-c`` whose ``.o`` stats
measures) the jar adapter refuses by design (no C lane; ``-c`` emits
``.class``, never ``.o``). Fix (runner only, thresholds untouched):
the recipe shim dispatches those shapes to the native companion beside
``ghc-pkg``/``--hc``, and the staged driver's single ``{compiler}``
choke point routes through the same shim (Note [Recipe compiler
dispatch for native-shaped pre_cmds]). Mixed ``.hs``+``.c`` compiles
keep the adapter refusal; link compiles unchanged. Regression: native
shapes route native, ``-c`` yields ``.o``, gated ``{compiler}`` uses
the shim. Positive (+): link/--info adapter; shim/passthrough intact.
Negative (-): bad companion fails closed; absent anchor/env inert."""
import importlib.util
import os
import shlex
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
spec = importlib.util.spec_from_file_location(
    "run_upstream_runtests", REPO / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec)
spec.loader.exec_module(runner)


def _stubs(root):
    adapter = root / "adapter_stub.py"
    adapter.write_text("import sys\nprint('ADAPTER', *sys.argv[1:])\n"
                       "sys.exit(2)\n", encoding="utf-8")
    native = root / "native_stub.sh"
    native.write_text("#!/bin/sh\necho NATIVE \"$@\"\nfor a in \"$@\"; do "
                      "case \"$a\" in *.hs) touch \"${a%.hs}.o\";; "
                      "esac; done\n", encoding="utf-8")
    native.chmod(0o755)
    return shlex.join([sys.executable, "-B", str(adapter)]), str(native)


class DispatchTest(unittest.TestCase):
    def _shim(self, root, native=True):
        cmd, nat = _stubs(root)
        return runner.test_hc_shim_for_make(cmd, nat if native else "")

    def _run(self, shim, cwd, *args):
        return subprocess.run([shim, *args], cwd=cwd, capture_output=True,
                              text=True, timeout=60, check=False)

    def test_regression_native_shapes_route_native(self):
        # Before: adapter (exit 2 on .c/-shared) => [pre_cmd failed: 2].
        shapes = [["-c", "p1/hello.c"],
                  ["-no-hs-main", "-o", "exitminus1", "exitminus1.c"],
                  ["-shared", "libfoo.o", "-o", "libfoo.so"],
                  ["-optc=-Wall", "-no-hs-main", "process007_fd.c",
                   "-o", "process007_fd"]]
        with tempfile.TemporaryDirectory() as tmp:
            shim = self._shim(Path(tmp))
            for args in shapes:
                proc = self._run(shim, tmp, *args)
                self.assertEqual(proc.returncode, 0, (args, proc.stdout))
                self.assertTrue(proc.stdout.startswith("NATIVE "), args)

    def test_regression_compile_only_hs_yields_object(self):
        # size_hello_obj.o: only a native -c emits the measured .o.
        with tempfile.TemporaryDirectory() as tmp:
            proc = self._run(self._shim(Path(tmp)), tmp,
                             "-c", "size_hello_obj.hs")
            self.assertEqual(proc.returncode, 0, proc.stdout)
            self.assertTrue((Path(tmp) / "size_hello_obj.o").is_file())

    def test_positive_link_and_mixed_stay_on_adapter(self):
        with tempfile.TemporaryDirectory() as tmp:
            shim = self._shim(Path(tmp))
            for args in (["Main.hs", "-o", "Main"],
                         ["Main.hs", "helper.c", "-o", "Main"],
                         ["--print-libdir"]):
                proc = self._run(shim, tmp, *args)
                self.assertEqual(proc.returncode, 2, args)
                self.assertTrue(proc.stdout.startswith("ADAPTER "), args)

    def test_positive_plain_shim_and_passthrough_unchanged(self):
        with tempfile.TemporaryDirectory() as tmp:
            body = Path(self._shim(Path(tmp), native=False)).read_text()
            self.assertTrue(body.startswith("#!/bin/sh\nexec "))
            self.assertTrue(body.endswith('"$@"\n'))
            self.assertNotIn("_jvm_native", body)
        self.assertEqual(runner.test_hc_shim_for_make("/usr/bin/ghc",
                                                      "/bin/true"),
                         "/usr/bin/ghc")

    def test_negative_bad_native_companion_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            cmd, _ = _stubs(Path(tmp))
            with self.assertRaises(SystemExit):
                runner.test_hc_shim_for_make(cmd, "/nonexistent/ghc-xyz")


class StagedGateTest(unittest.TestCase):
    def _top(self, root, text):
        top = root / "testsuite"
        (top / "driver").mkdir(parents=True)
        (top / "driver" / "testlib.py").write_text(text, encoding="utf-8")
        return top

    def _exec_gated(self, env):
        cfg = type("C", (), {})()
        cfg.__dict__["compiler"] = "ADAPTER_CMD"
        ns = {"config": cfg, "os": os}
        with mock.patch.dict(os.environ, env, clear=not env):
            exec("cmd = '{compiler} -c x.hs'\n"
                 + runner._RECIPE_COMPILER_GATED_ANCHOR, ns)
        return ns["cmd"]

    def test_regression_gate_rewrites_once_and_formats_shim(self):
        with tempfile.TemporaryDirectory() as tmp:
            top = self._top(Path(tmp), "cmd = cmd.format(**config."
                                       "__dict__)\n")
            gate = runner.apply_recipe_compiler_gate_to_staged_driver
            self.assertEqual(gate(str(top)), 1)
            self.assertEqual(gate(str(top)), 0)  # idempotent
            text = (top / "driver" / "testlib.py").read_text()
            self.assertIn(runner._RECIPE_COMPILER_GATED_ANCHOR, text)
            env = {runner.RECIPE_COMPILER_SHIM_ENV: "/shim"}
            self.assertEqual(self._exec_gated(env), "/shim -c x.hs")

    def test_negative_absent_anchor_and_unset_env_inert(self):
        with tempfile.TemporaryDirectory() as tmp:
            top = self._top(Path(tmp), "x = 1\n")
            gate = runner.apply_recipe_compiler_gate_to_staged_driver
            self.assertEqual(gate(str(top)), 0)
            self.assertEqual((top / "driver" / "testlib.py").read_text(),
                             "x = 1\n")
            self.assertEqual(self._exec_gated({}), "ADAPTER_CMD -c x.hs")


if __name__ == "__main__":
    unittest.main()
