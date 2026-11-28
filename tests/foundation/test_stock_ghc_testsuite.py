#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Phase 28 stock ``runtests.py`` loopback gates.

Covers ``scripts/ghc_testsuite_hc_wrapper.py`` (queries, flag filtering,
``+RTS ... -RTS`` stripping, stderr hook-line stripping, ``-c`` vs ``-o``
handling, generated program scripts, ``.o``/``.hi`` stubs), the warm-JVM
``UpstreamTestsuiteBatchDriver`` TCP ``--port 0`` and
``"compile_only": true`` protocol, ``StockTestsuiteLauncher`` argv handling,
and ``scripts/run_stock_ghc_testsuite.py --check`` without re-running the
1174 tests. JVM-backed cases skip loudly when the built toolchain is absent.
"""
from __future__ import annotations

import contextlib
import importlib.util
import io
import json
import os
import re
import socket
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from xml.etree import ElementTree as ET

ROOT = Path(__file__).resolve().parents[2]
WRAPPER_SRC = ROOT / "scripts" / "ghc_testsuite_hc_wrapper.py"
RUNNER_SRC = ROOT / "scripts" / "run_stock_ghc_testsuite.py"
FAST_CONFIG_SRC = ROOT / "tests" / "ghc-testsuite" / "jvm-fast-config.py"
DRIVER_JAVA = ROOT / "jvm/compiler/test/ghcjvm/compiler/UpstreamTestsuiteBatchDriver.java"
LAUNCHER_JAVA = ROOT / "jvm/compiler/test/ghcjvm/rts/StockTestsuiteLauncher.java"
ABI_JAVA = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Abi.java"
JSON_PATH = ROOT / "docs" / "reports" / "ghc-stock-runtests.json"
MD_PATH = ROOT / "docs" / "reports" / "GHC-STOCK-RUNTESTS.md"

PINNED_SOURCE = Path(
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")


def load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT", str(ROOT / ".build"))
    return Path(raw).resolve()


def toolchain_present() -> bool:
    build = build_root()
    candidates = [
        build / "jvm" / "rts",
        build / "jvm" / "compiler",
        build / "jvm" / "compiler-test",
        build / "boot-archive" / "boot-archive.jar",
        build / "boot-archive" / "frontend" / "bin" / "ghc-jvm-frontend",
        build / "boot-archive" / "native" / "native" / "darwin64"
        / "libposixsignal.dylib",
        build / "jvm" / "ghc-jvm-rts.jar",
        build / "deps" / "bcprov-jdk18on-1.83.jar",
    ]
    return all(p.exists() for p in candidates)


WRAPPER = load_module("phase28_hc_wrapper", WRAPPER_SRC)
RUNNER = load_module("phase28_stock_runner", RUNNER_SRC)


class WrapperQueriesTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.cfg_path = Path(self.tmp.name) / "cfg.json"
        self.cfg_path.write_text(json.dumps({
            "port": 1, "frontend": "/bin/echo",
            "rts_jar": "/rts.jar", "bc_jar": "/bc.jar",
            "compiler_test_cp": "/ccp", "posi_lib": "/posi",
            "java_bin": "/java", "ghc_version": "9.14"}), encoding="utf-8")
        self.old = os.environ.get(WRAPPER.CONFIG_ENV)
        os.environ[WRAPPER.CONFIG_ENV] = str(self.cfg_path)

    def tearDown(self) -> None:
        if self.old is None:
            os.environ.pop(WRAPPER.CONFIG_ENV, None)
        else:
            os.environ[WRAPPER.CONFIG_ENV] = self.old
        self.tmp.cleanup()

    def run_main(self, args: list[str]) -> tuple[int, str, str]:
        out, err = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
            rc = WRAPPER.main(args)
        return rc, out.getvalue(), err.getvalue()

    def test_numeric_version(self) -> None:
        rc, out, _ = self.run_main(["--numeric-version"])
        self.assertEqual((rc, out), (0, "9.14\n"))

    def test_version(self) -> None:
        rc, out, _ = self.run_main(["--version"])
        self.assertEqual(rc, 0)
        self.assertEqual(
            out, "The Glorious Glasgow Haskell Compilation System, "
                 "version 9.14 (GHC-JVM)\n")

    def test_info(self) -> None:
        rc, out, _ = self.run_main(["--info"])
        self.assertEqual(rc, 0)
        for key, value in (
                ("Project version", "9.14"),
                ("target word size in bits", "64"),
                ("Have native code generator", "NO"),
                ("Have interpreter", "NO"),
                ("target has RTS linker", "NO"),
                ("cross compiling", "YES")):
            self.assertIn(json.dumps(key), out)
            self.assertIn(json.dumps(value), out)

    def test_supported_extensions_delegates_to_frontend(self) -> None:
        rc, out, _ = self.run_main(["--supported-extensions"])
        self.assertEqual(rc, 0)
        self.assertIn("--supported-extensions", out)


class StripRtsTest(unittest.TestCase):
    def test_plain(self) -> None:
        self.assertEqual(WRAPPER.strip_rts_tokens(["-O0", "A.hs"]),
                         ["-O0", "A.hs"])

    def test_group(self) -> None:
        self.assertEqual(
            WRAPPER.strip_rts_tokens(
                ["-O2", "+RTS", "-kc128k", "-RTS", "A.hs"]),
            ["-O2", "A.hs"])

    def test_unterminated_runs_to_end(self) -> None:
        self.assertEqual(
            WRAPPER.strip_rts_tokens(["A.hs", "+RTS", "-V0"]),
            ["A.hs"])

    def test_double_dash_terminator(self) -> None:
        self.assertEqual(
            WRAPPER.strip_rts_tokens(["+RTS", "-K32m", "--RTS", "x"]),
            ["x"])


class ParseInvocationTest(unittest.TestCase):
    def parse(self, args: list[str]) -> WRAPPER.Invocation:
        return WRAPPER.parse_invocation(WRAPPER.strip_rts_tokens(args))

    def test_compile_only(self) -> None:
        inv = self.parse(["-O0", "-c", "Foo.hs"])
        self.assertTrue(inv.has_c)
        self.assertIsNone(inv.output)
        self.assertEqual(inv.forward, ["-O0", "Foo.hs"])
        self.assertEqual(inv.sources, ["Foo.hs"])

    def test_link_mode(self) -> None:
        inv = self.parse(["--make", "-o", "prog", "Main.hs"])
        self.assertTrue(inv.has_make)
        self.assertEqual(inv.output, "prog")
        self.assertEqual(inv.forward, ["Main.hs"])

    def test_object_files_omitted(self) -> None:
        inv = self.parse(["-c", "Extra.hs", "Extra.o", "Main.hs"])
        self.assertEqual(inv.sources, ["Extra.hs", "Main.hs"])
        self.assertNotIn("Extra.o", inv.forward)

    def test_output_dirs_consumed(self) -> None:
        inv = self.parse(["-odir", "od", "-hidir", "hd", "-ohi", "x.hi",
                          "-outputdir", "out", "A.hs"])
        self.assertEqual(inv.forward, ["A.hs"])

    def test_c_source_refused(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            self.parse(["-c", "helper.c", "Main.hs"])
        self.assertEqual(ctx.exception.code, 1)

    def test_cmm_source_refused(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            self.parse(["-no-hs-main", "prog.cmm"])
        self.assertEqual(ctx.exception.code, 1)

    def test_backpack_refused(self) -> None:
        # Subset-lane refusal uses the product driver's own usage
        # signal (exit 2 naming the flag), which the matrix
        # ``backpack_lane_refused`` classifier keys on.
        with self.assertRaises(SystemExit) as ctx:
            self.parse(["--backpack", "x.bkp"])
        self.assertEqual(ctx.exception.code, 2)

    def test_unit_refused(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            self.parse(["-unit", "@u", "A.hs"])
        self.assertEqual(ctx.exception.code, 2)

    def test_bare_dash_o_refused(self) -> None:
        with self.assertRaises(SystemExit):
            self.parse(["-o"])

    def test_rts_stats_flags_stripped(self) -> None:
        inv = self.parse(["-c", "A.hs", "+RTS", "-tfoo", "--machine-readable",
                          "-RTS"])
        self.assertTrue(inv.has_c)
        self.assertEqual(inv.forward, ["A.hs"])


class OptLevelLinkDefaultTest(unittest.TestCase):
    """INV-TEST-003: normal-way tests run with their exact flags.

    ``run_frontend`` must forward the caller's flags verbatim and never
    inject ``-O1`` (or any optimization level) for named link outputs.
    """

    def run_frontend_argv(self, forward: list[str],
                          link_output: str | None) -> list[str]:
        seen: dict[str, object] = {}
        real_run = WRAPPER.procgroup.run

        def fake_run(argv: list[str], **kwargs: object) -> object:
            seen["argv"] = list(argv)
            return type("Proc", (), {
                "stdout": "", "stderr": "", "returncode": 0})()

        cfg = {"frontend": "/fake/ghc-jvm-frontend"}
        with tempfile.TemporaryDirectory() as tmp:
            cwd = Path(tmp) / "case"
            cwd.mkdir()
            jstg_dir = Path(tmp) / "jstg"
            WRAPPER.procgroup.run = fake_run  # type: ignore[assignment]
            try:
                rc = WRAPPER.run_frontend(
                    cfg, cwd, jstg_dir, forward,
                    link_output=link_output, sources=["Main.hs"])
            finally:
                WRAPPER.procgroup.run = real_run  # type: ignore[assignment]
        self.assertEqual(rc, 0)
        argv = seen["argv"]
        assert isinstance(argv, list)
        return [str(a) for a in argv]

    def test_link_preserves_exact_normal_way_flags(self) -> None:
        for name in ("T5920", "CarryOverflow", "T8726",
                     "compareByteArrays", "AtomicPrimops"):
            with self.subTest(link=name):
                argv = self.run_frontend_argv(
                    ["-dno-debug-output", "Main.hs"], f"/out/{name}")
                self.assertNotIn("-O1", argv)
                self.assertNotIn("-O", argv)
                self.assertNotIn("-O0", argv)
                self.assertNotIn("-O2", argv)
                self.assertNotIn("-Wno-all", argv)

    def test_explicit_opt_flag_passes_through_verbatim(self) -> None:
        argv = self.run_frontend_argv(
            ["-dno-debug-output", "-O1", "Main.hs"], "/out/T5920")
        self.assertEqual(argv.count("-O1"), 1)

    def test_no_link_preserves_exact_flags(self) -> None:
        argv = self.run_frontend_argv(["-dno-debug-output", "A.hs"], None)
        self.assertNotIn("-O1", argv)


class HookStripTest(unittest.TestCase):
    def test_only_hook_line_stripped(self) -> None:
        stderr = ("ghc-jvm-frontend: wrote 3 documents: Main Foo Bar\n"
                  "Foo.hs:1:1: error: variable not in scope\n"
                  "ghc-jvm-frontend: wrote 12 documents: x\n")
        cleaned = WRAPPER._HOOK_LINE_RE.sub("", stderr)
        self.assertEqual(
            cleaned, "Foo.hs:1:1: error: variable not in scope\n")

    def test_lookalike_kept(self) -> None:
        stderr = "ghc-jvm-frontend: wrote documents eventually\n"
        self.assertEqual(WRAPPER._HOOK_LINE_RE.sub("", stderr), stderr)


class ProgArgsTest(unittest.TestCase):
    # Pinned ``rts/RtsFlags.c``: '--' is passed through to the program
    # (disabling further +RTS processing), so it stays visible to
    # ``getArgs`` exactly like the oracle (T13287 observes
    # ``["a1","--","a2","+RTS","-RTS","a3"]``).
    CASES = [
        (["+RTS", "-K32m", "-RTS", "arg1"], ["arg1"]),
        (["0"], ["0"]),
        (["--", "a", "b"], ["--", "a", "b"]),
        (["--"], ["--"]),
        ([], []),
        (["+RTS", "-V0"], []),
        (["a", "+RTS", "-x", "--", "b"], ["a", "--", "b"]),
        (["a1", "+RTS", "-RTS", "--", "a2", "+RTS", "-RTS", "a3"],
         ["a1", "--", "a2", "+RTS", "-RTS", "a3"]),
        (["+RTS", "-x", "--RTS", "y"], ["y"]),
        (["--", "--"], ["--", "--"]),
    ]

    def test_split_prog_args(self) -> None:
        for raw, want in self.CASES:
            with self.subTest(raw=raw):
                self.assertEqual(WRAPPER.split_prog_args(raw), want)


class GeneratedProgTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.cwd = Path(self.tmp.name) / "case.run"
        self.cwd.mkdir()
        self.cfg = {"java_bin": "/j/bin/java", "rts_jar": "/j/rts.jar",
                    "bc_jar": "/j/bc.jar", "compiler_test_cp": "/j/ccp",
                    "posi_lib": "/j/posi.dylib"}

    def tearDown(self) -> None:
        self.tmp.cleanup()

    def test_write_link_outputs(self) -> None:
        rc = WRAPPER.write_link_outputs(self.cfg, self.cwd, "prog",
                                        str(self.cwd / "prog.jar"))
        self.assertEqual(rc, 0)
        prog = self.cwd / "prog"
        self.assertTrue(prog.is_file())
        self.assertTrue(prog.stat().st_mode & 0o111)
        text = prog.read_text(encoding="utf-8")
        self.assertTrue(text.startswith(f"#!{sys.executable} -B\n"))
        for token in ("ghcjvm.rts.StockTestsuiteLauncher", "Main.main",
                      "sandbox-exec", "--enable-native-access=ALL-UNNAMED",
                      "StockTestsuiteLauncher"):
            self.assertIn(token, text)

    def test_generated_arg_split_matches_wrapper(self) -> None:
        WRAPPER.write_link_outputs(self.cfg, self.cwd, "prog",
                                   str(self.cwd / "prog.jar"))
        text = (self.cwd / "prog").read_text(encoding="utf-8")
        body = text.split("def main():")[0]
        namespace: dict = {}
        exec(compile(body, "prog", "exec"), namespace)
        for raw, want in ProgArgsTest.CASES:
            with self.subTest(raw=raw):
                self.assertEqual(namespace["_prog_args"](raw), want)

    def test_stub_outputs(self) -> None:
        (self.cwd / "Real.o").write_bytes(b"sentinel")
        WRAPPER.ensure_stub_outputs(self.cwd, ["Real.hs", "Missing.hs",
                                               "TopMod"])
        self.assertEqual((self.cwd / "Real.o").read_bytes(), b"sentinel")
        for stem in ("Real", "Missing", "TopMod"):
            for ext in (".o", ".hi"):
                witness = self.cwd / f"{stem}{ext}"
                self.assertTrue(witness.is_file(), witness)
        self.assertEqual((self.cwd / "Missing.o").read_bytes(), b"")


@unittest.skipUnless(toolchain_present(),
                     "built toolchain (.build) is absent")
class DaemonProtocolTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.driver = RUNNER.WarmDriver(ROOT)
        try:
            cls.info = cls.driver.start()
        except Exception as exc:
            raise unittest.SkipTest(f"warm driver failed to start: {exc}")

    @classmethod
    def tearDownClass(cls) -> None:
        cls.driver.stop()

    def roundtrip(self, payload: dict) -> dict:
        sock = socket.create_connection(
            ("127.0.0.1", int(self.info["port"])), timeout=30)
        try:
            sock.settimeout(120)
            sock.sendall((json.dumps(payload) + "\n").encode("utf-8"))
            chunks = []
            while True:
                data = sock.recv(65536)
                if not data:
                    break
                chunks.append(data)
                if b"\n" in data:
                    break
        finally:
            sock.close()
        return json.loads(b"".join(chunks).decode("utf-8").split("\n")[0])

    def test_ready_line(self) -> None:
        for key in ("port", "frontend", "rts_jar", "bc_jar",
                    "compiler_test_cp", "posi_lib", "java_bin"):
            self.assertTrue(self.info.get(key), key)
        self.assertGreater(int(self.info["port"]), 0)

    def test_missing_out_refused(self) -> None:
        res = self.roundtrip({"id": "t-missing", "jstg": []})
        self.assertEqual(res["id"], None)
        self.assertEqual(res["status"], "io-error")
        self.assertIn("request needs", res["message"])

    def test_compile_only_needs_no_out(self) -> None:
        res = self.roundtrip({"id": "t-conly",
                              "compile_only": True,
                              "jstg": ["/nonexistent/x.jstg.json"]})
        self.assertEqual(res["id"], "t-conly")
        self.assertEqual(res["status"], "io-error")
        self.assertTrue(res["message"].startswith("cannot read"),
                        res["message"])

    def test_compile_only_false_still_needs_out(self) -> None:
        res = self.roundtrip({"id": "t-cfalse", "compile_only": False,
                              "jstg": []})
        self.assertEqual(res["status"], "io-error")
        self.assertIn("request needs", res["message"])

    def test_native_hc_stock_cbits_launcher_and_jar(self) -> None:
        import zipfile
        native_hc = ROOT / ".build/native-cli/bin/jvm-unknown-java25-ghc"
        if not native_hc.is_file():
            self.skipTest("native jvm-unknown-java25-ghc not built")
        with tempfile.TemporaryDirectory() as raw:
            tmp = Path(raw)
            cfg_path = tmp / "stock-config.json"
            cfg_path.write_text(json.dumps({
                "port": self.info["port"],
                "frontend": self.info["frontend"],
                "rts_jar": self.info["rts_jar"],
                "bc_jar": self.info["bc_jar"],
                "compiler_test_cp": self.info["compiler_test_cp"],
                "posi_lib": self.info["posi_lib"],
                "java_bin": self.info["java_bin"],
                "ghc_version": "9.14",
            }), encoding="utf-8")
            (tmp / "helper.c").write_text(
                "int c_triple(int x) { return x * 3; }\n",
                encoding="utf-8")
            (tmp / "Main.hs").write_text(
                "{-# LANGUAGE ForeignFunctionInterface #-}\n"
                "foreign import ccall unsafe \"c_triple\" c_triple :: Int -> Int\n"
                "main :: IO ()\n"
                "main = print (c_triple 14)\n",
                encoding="utf-8")
            env = dict(os.environ)
            env["GHC_JVM_STOCK_CONFIG"] = str(cfg_path)
            proc = subprocess.run(
                [str(native_hc), "Main.hs", "helper.c", "-o", "Out"],
                cwd=tmp, env=env,
                text=True, capture_output=True, timeout=600)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            launcher = tmp / "Out"
            out_jar = tmp / "Out.jar"
            # Zero-Python launcher: a POSIX sh script, never a Python program.
            head = launcher.read_bytes().split(b"\n", 1)[0]
            self.assertEqual(head, b"#!/bin/sh")
            self.assertTrue(out_jar.is_file(), "expected Out.jar beside Out")
            with zipfile.ZipFile(out_jar, "r") as zf:
                native_entries = [
                    n for n in zf.namelist()
                    if n.startswith("META-INF/native/lib")]
                self.assertTrue(native_entries,
                                "expected META-INF/native/lib* in JAR")
            run_cp = subprocess.run(
                [str(launcher)], cwd=tmp,
                text=True, capture_output=True, timeout=300)
            self.assertEqual(run_cp.returncode, 0, run_cp.stderr)
            self.assertEqual(run_cp.stdout.strip(), "42")

    def test_z_quit_exits_zero(self) -> None:
        sock = socket.create_connection(
            ("127.0.0.1", int(self.info["port"])), timeout=30)
        with sock:
            sock.sendall(b'{"cmd":"quit"}\n')
        proc = self.driver.proc
        assert proc is not None
        self.assertEqual(proc.wait(timeout=120), 0)
        self.driver.proc = None


def java_bin() -> str:
    java_home = os.environ.get("JAVA_HOME", "")
    return f"{java_home}/bin/java" if java_home else "java"


@unittest.skipUnless(toolchain_present(),
                     "built toolchain (.build) is absent")
class LauncherArgvTest(unittest.TestCase):
    def run_launcher(self, args: list[str]) -> subprocess.CompletedProcess:
        build = build_root()
        cp = (f"{build}/jvm/rts:{build}/jvm/compiler-test")
        posi = (build / "boot-archive" / "native" / "native" / "darwin64"
                / "libposixsignal.dylib")
        return subprocess.run(
            [java_bin(), "--enable-native-access=ALL-UNNAMED",
             f"-Dghcjvm.posi.lib={posi}", "-cp", cp,
             "ghcjvm.rts.StockTestsuiteLauncher", *args],
            capture_output=True, text=True, timeout=120)

    def test_usage_needs_three_args(self) -> None:
        proc = self.run_launcher([])
        self.assertEqual(proc.returncode, 2)
        self.assertIn("usage", proc.stderr)

    def test_bad_entry_shape(self) -> None:
        proc = self.run_launcher(["prog.jar", "NoDotHere", "argv0"])
        self.assertEqual(proc.returncode, 2)
        self.assertIn("Module.name", proc.stderr)

    def test_missing_jar_is_load_failure(self) -> None:
        proc = self.run_launcher(["/nonexistent-prog.jar", "Main.main",
                                  "argv0"])
        self.assertEqual(proc.returncode, 5)
        self.assertIn("load failed", proc.stderr)


SUMMARY_FIXTURE = """
Unexpected results from:
TEST="b c"

SUMMARY for test run started at Tue Nov  3 18:00:00 2026
0:00:01 spent to go through
       2 total tests, which gave rise to
       3 test cases, of which
       1 were skipped
       0 had missing libraries

       1 expected passes
       0 expected failures

       0 caused framework failures
       0 caused framework warnings
       1 unexpected passes
       0 unexpected failures
       0 unexpected stat failures
       0 fragile tests

Unexpected passes:
   codeGen/should_run/b.run  b [unexpected] (normal)

"""

JUNIT_FIXTURE = """<?xml version="1.0" ?>
<testsuites><testsuite id="0" package="ghc" tests="2" failures="1"
errors="0" timestamp="2026-11-03T00:00:00">
<testcase classname="normal" name="b(normal)">
<failure type="unexpected pass" message="unexpected"></failure>
</testcase>
<testcase classname="normal" name="a(normal)"/>
</testsuite></testsuites>
"""


class ScratchSetupTest(unittest.TestCase):
    def test_shim_and_stubs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            scratch = Path(tmp) / "s"
            info = {"port": 1, "frontend": "/bin/echo",
                    "rts_jar": "/rts.jar", "bc_jar": "/bc.jar",
                    "compiler_test_cp": "/ccp", "posi_lib": "/posi",
                    "java_bin": "/java"}
            paths = RUNNER.prepare_scratch(scratch, info)
            shim = paths["test_hc_shim"]
            self.assertTrue(shim.is_file())
            self.assertTrue(os.access(shim, os.X_OK))
            self.assertIn("ghc_testsuite_hc_wrapper.py",
                          shim.read_text(encoding="utf-8"))
            for tool in ("ghc-pkg", "hsc2hs", "hp2ps", "hpc"):
                stub = paths["tool_stubs"][tool]
                self.assertTrue(stub.is_file(), tool)
                self.assertTrue(os.access(stub, os.X_OK), tool)
                proc = subprocess.run([str(stub)], capture_output=True,
                                      text=True, timeout=30)
                self.assertEqual(proc.returncode, 1)
                self.assertIn("not supported", proc.stderr)
            self.assertTrue(paths["ghc_config_mk"].is_file())

    def test_setup_shim_is_frontend_only(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            ok_sh = Path(tmp) / "ok.sh"
            ok_sh.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            ok_sh.chmod(0o755)
            scratch = Path(tmp) / "s"
            info = {"port": 1, "frontend": str(ok_sh),
                    "rts_jar": "/rts.jar", "bc_jar": "/bc.jar",
                    "compiler_test_cp": "/ccp", "posi_lib": "/posi",
                    "java_bin": "/java", "ghc_version": "9.14"}
            paths = RUNNER.prepare_scratch(scratch, info)
            shim = paths["test_hc_shim"]
            self.assertEqual(shim.name, "ghc-setup-hc")
            self.assertIn("setup_only_compile",
                          shim.read_text(encoding="utf-8"))
            env = dict(os.environ)
            env["GHC_JVM_STOCK_CONFIG"] = str(scratch / "stock-config.json")
            work = Path(tmp) / "work"
            work.mkdir()
            # GHC -c semantics: frontend exit passes through, no daemon.
            proc = subprocess.run(
                [str(shim), "-dcore-lint", "-c", "Foo.hs"],
                capture_output=True, text=True, timeout=60, env=env,
                cwd=str(work))
            self.assertEqual(proc.returncode, 0)
            # A refused setup input still fails, with a diagnostic.
            proc = subprocess.run(
                [str(shim), "-c", "helper.c"],
                capture_output=True, text=True, timeout=60, env=env,
                cwd=str(work))
            self.assertEqual(proc.returncode, 1)
            self.assertIn("unsupported", proc.stderr)


class SetupOnlyCompileTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.cfg_path = Path(self.tmp.name) / "cfg.json"
        self.old = os.environ.get(WRAPPER.CONFIG_ENV)
        self.work = Path(self.tmp.name) / "work"
        self.work.mkdir()
        self.ok_sh = Path(self.tmp.name) / "ok.sh"
        self.ok_sh.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        self.ok_sh.chmod(0o755)
        self.fail_sh = Path(self.tmp.name) / "fail.sh"
        self.fail_sh.write_text("#!/bin/sh\nexit 1\n", encoding="utf-8")
        self.fail_sh.chmod(0o755)
        self.old_cwd = os.getcwd()
        os.chdir(self.work)

    def tearDown(self) -> None:
        os.chdir(self.old_cwd)
        if self.old is None:
            os.environ.pop(WRAPPER.CONFIG_ENV, None)
        else:
            os.environ[WRAPPER.CONFIG_ENV] = self.old
        self.tmp.cleanup()

    def write_cfg(self, frontend: str) -> None:
        self.cfg_path.write_text(json.dumps({
            "port": 1, "frontend": frontend,
            "rts_jar": "/rts.jar", "bc_jar": "/bc.jar",
            "compiler_test_cp": "/ccp", "posi_lib": "/posi",
            "java_bin": "/java", "ghc_version": "9.14"}), encoding="utf-8")
        os.environ[WRAPPER.CONFIG_ENV] = str(self.cfg_path)

    def test_frontend_success_passes_through(self) -> None:
        self.write_cfg(str(self.ok_sh))
        self.assertEqual(
            WRAPPER.setup_only_compile(["-c", "Foo.hs", "+RTS", "-x",
                                        "-RTS"]), 0)

    def test_frontend_failure_fails(self) -> None:
        self.write_cfg(str(self.fail_sh))
        self.assertEqual(WRAPPER.setup_only_compile(["-c", "Foo.hs"]), 1)

    def test_refused_input_fails(self) -> None:
        self.write_cfg(str(self.ok_sh))
        with contextlib.redirect_stderr(io.StringIO()):
            self.assertEqual(
                WRAPPER.setup_only_compile(["-c", "helper.c"]), 1)


class RunnerParseTest(unittest.TestCase):
    def test_summary_totals_and_sections(self) -> None:
        parsed = RUNNER.parse_summary(SUMMARY_FIXTURE)
        self.assertEqual(parsed["totals"]["total_tests"], 2)
        self.assertEqual(parsed["totals"]["total_test_cases"], 3)
        self.assertEqual(parsed["totals"]["skipped"], 1)
        self.assertEqual(parsed["totals"]["expected_passes"], 1)
        self.assertEqual(parsed["totals"]["unexpected_passes"], 1)
        [entry] = parsed["sections"]["unexpected_passes"]
        self.assertEqual(
            (entry["directory"], entry["test"], entry["way"]),
            ("codeGen/should_run/b.run", "b", "normal"))

    def test_summary_entry_with_spaces_in_directory(self) -> None:
        text = SUMMARY_FIXTURE.replace("codeGen/should_run/b.run",
                                       "test   spaces/codeGen/should_run/b.run")
        parsed = RUNNER.parse_summary(text)
        [entry] = parsed["sections"]["unexpected_passes"]
        self.assertEqual(entry["directory"],
                         "test   spaces/codeGen/should_run/b.run")
        self.assertEqual(entry["test"], "b")

    def test_directory_suite(self) -> None:
        self.assertEqual(RUNNER.directory_suite("codeGen/should_run/x.run"),
                         "codeGen/should_run")
        self.assertEqual(RUNNER.directory_suite("codeGen/should_run"),
                         "codeGen/should_run")
        with self.assertRaises(ValueError):
            RUNNER.directory_suite("elsewhere/x.run")

    def test_junit_outcomes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "junit.xml"
            path.write_text(JUNIT_FIXTURE, encoding="utf-8")
            parsed = RUNNER.parse_junit(path)
        self.assertEqual(parsed["attrs"],
                         {"tests": "2", "failures": "1", "errors": "0"})
        by_test = {c["test"]: c for c in parsed["cases"]}
        self.assertEqual(by_test["a"]["outcome"], "expected_pass")
        self.assertEqual(by_test["b"]["outcome"], "unexpected_pass")

    def test_live_declarations_total_1174(self) -> None:
        live = RUNNER.live_declarations()
        self.assertEqual(set(live), set(RUNNER.SUITES))
        self.assertEqual(sum(live.values()), 1174)

    def test_helper_defined_names_indexed(self) -> None:
        text = (PINNED_SOURCE / "testsuite/tests/codeGen/should_fail/all.T"
                ).read_text(encoding="utf-8")
        names = RUNNER.suite_test_names(text)
        self.assertIn("T8131", names)
        self.assertIn("CheckBoundsWriteArray", names)

    def test_count_declarations_naive(self) -> None:
        self.assertEqual(RUNNER.count_declarations("test('a')\ntest('b')\n"),
                         2)


class FastConfigStaticTest(unittest.TestCase):
    def test_config_pins(self) -> None:
        text = FAST_CONFIG_SRC.read_text(encoding="utf-8")
        self.assertIn("ebcd7e709f6efe0cf149d7fd36fa8a99f4aa3763fd3b28a4015b391c6582ed08",
                      text)
        self.assertIn('config.target_wrapper = ""', text)
        self.assertIn("get_compiler_info", text)
        for flag in ("-O0", "-fno-dump-with-ways", "-no-user-package-db",
                     "-fshow-warning-groups", "-fdiagnostics-color=never",
                     "-fno-diagnostics-show-caret",
                     "-fprint-error-index-links=never", "-Werror=compat",
                     "-dno-debug-output"):
            self.assertIn(flag, text)
        self.assertIn("ghc_testsuite_hc_wrapper.py", text)

    def test_driver_source_capabilities(self) -> None:
        text = DRIVER_JAVA.read_text(encoding="utf-8")
        self.assertIn("compileOnly", text)
        self.assertIn("ServerSocket", text)
        self.assertIn("--port", text)

    def test_launcher_source_contract(self) -> None:
        text = LAUNCHER_JAVA.read_text(encoding="utf-8")
        self.assertIn("package ghcjvm.rts;", text)
        self.assertIn("ProgramArgv.capture", text)
        self.assertIn("linkUnion", text)
        self.assertIn("SIGNAL_TERMINAL_PENDING", text)


class RunnerCheckTest(unittest.TestCase):
    def test_check_passes_on_committed_reports(self) -> None:
        self.assertTrue(JSON_PATH.is_file(), f"missing {JSON_PATH}")
        self.assertTrue(MD_PATH.is_file(), f"missing {MD_PATH}")
        proc = subprocess.run(
            [sys.executable, "-B", str(RUNNER_SRC), "--check"],
            capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("--check: ok", proc.stdout)

    def test_report_shape(self) -> None:
        report = json.loads(JSON_PATH.read_text(encoding="utf-8"))
        self.assertEqual(report["schema"], 1)
        self.assertEqual(report["threads"], 8)
        self.assertEqual(report["total_declarations"], 1174)
        self.assertEqual(report["summary"]["framework_failures"], 0)
        self.assertEqual(
            [t for t in report["tests"]
             if t["outcome"] == "framework_failure"], [])
        for suite in RUNNER.SUITES:
            self.assertEqual(
                report["per_suite"][suite]["framework_failures"], [])
        self.assertEqual(set(report["per_suite"]), set(RUNNER.SUITES))
        pairs = [(t["suite"], t["test"]) for t in report["tests"]]
        self.assertEqual(pairs, sorted(pairs))
        md = MD_PATH.read_text(encoding="utf-8")
        self.assertIn(report["summary_txt"].rstrip("\n"), md)

    def test_native_hc_standalone_queries(self) -> None:
        native_hc = ROOT / ".build/native-cli/bin/jvm-unknown-java25-ghc"
        if not native_hc.is_file():
            self.skipTest("native jvm-unknown-java25-ghc not built")
        cp = subprocess.run(
            [str(native_hc), "--numeric-version"],
            text=True,
            capture_output=True,
            check=True,
        )
        self.assertEqual(cp.stdout.strip(), "9.14")
        cp_info = subprocess.run(
            [str(native_hc), "--info"],
            text=True,
            capture_output=True,
            check=True,
        )
        self.assertIn('"target platform string"', cp_info.stdout)


if __name__ == "__main__":
    unittest.main()
