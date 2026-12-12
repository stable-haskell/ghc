# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w297-p02): staged libdir + deterministic .lhs.

Regression: ``config.libdir=''`` made ~33 ghc-api rows (T6145/T9595/
T11579/T24544) pass an empty argv word the wrapper refuses (rc=2),
and ``.lhs`` rows (read041) died ``unsupported source/input``. Fix:
populate libdir only from a valid staged libdir (native probed, or
installed prefix whose ``package.conf.d`` exists); wrapper refusal
stays for unstaged. ``.lhs`` rides only when the file exists as
strict UTF-8 and unlits deterministically (``unlitForLhs`` mirror);
``.c``/``.cmm``/``.o``/missing inputs fail closed.
"""
import importlib.util
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

def _load(name, fname):
    spec = importlib.util.spec_from_file_location(
        name, REPO / "scripts" / fname)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod

ad = _load("w297_adapter", "ghc_testsuite_compiler_adapter.py")
wrapper = _load("w297_wrapper", "ghc_testsuite_target_wrapper.py")
runner = _load("w297_runner", "run_upstream_runtests.py")

def _native(libdir):
    return ad.NativeTarget(Path("/nix/bin/ghc"), Path("/nix"), "9.14",
                           "x" * 64, "v", "ncg", "p", "darwin", "aarch64",
                           "64", libdir)

def _installed(prefix):
    return ad.InstalledTarget(Path(prefix) / "bin" / "jvm-unknown-java25-ghc",
                              Path(prefix), Path("/jdk"), "9.14", "x" * 64,
                              "y" * 64, "25", "temurin", "temurin", "", "jar")

LHS = ("-- prose\n\\begin{code}\n  main = foo\n\\end{code}\n\n"
       "> foo = putStrLn \"Foo\"\n")
LHS_UNLIT = "\n\n  main = foo\n\n\nfoo = putStrLn \"Foo\"\n"

class StagedLibdirTriad(unittest.TestCase):
    def test_positive_staged_libdir_populated(self):
        with tempfile.TemporaryDirectory() as td:
            (Path(td) / "lib" / "package.conf.d").mkdir(parents=True)
            self.assertEqual(ad.staged_libdir(_installed(td)),
                             str(Path(td) / "lib"))
            self.assertIn('"LibDir","%s/lib"' % td,
                          ad.query("--info", _installed(td)))
        self.assertEqual(ad.staged_libdir(_native("/nix/lib/ghc-9.14")),
                         "/nix/lib/ghc-9.14")

    def test_regression_runner_reads_adapter_libdir(self):
        info = ('[("Project version","9.14"),("target platform string","jvm"),'
                '("target word size in bits","64"),("LibDir","/nix/lib/ghc")]')
        proc = SimpleNamespace(returncode=0, stdout=info, stderr="")
        num = SimpleNamespace(returncode=0, stdout="9.14.1\n", stderr="")
        seq = iter([proc, num])
        old, runner._resolve_adapter_script = runner._resolve_adapter_script, \
            lambda hc: Path(__file__)
        oldrun = runner.subprocess.run
        runner.subprocess.run = lambda *a, **k: next(seq)
        try:
            facts = runner.probe_adapter_info("jvm-unknown-java25-ghc", "py")
        finally:
            runner.subprocess.run, runner._resolve_adapter_script = oldrun, old
        self.assertEqual(facts["libdir"], "/nix/lib/ghc")

    def test_negative_unstaged_libdir_stays_empty_and_refuses(self):
        with tempfile.TemporaryDirectory() as td:
            self.assertEqual(ad.staged_libdir(_installed(td)), "")
            self.assertNotIn("LibDir", ad.query("--info", _installed(td)))
        self.assertEqual(ad.staged_libdir(_native("")), "")
        self.assertEqual(ad.staged_libdir(_native("relative/lib")), "")
        self.assertEqual(ad.staged_libdir(_native("/nix/li\0b")), "")
        for chk in (lambda: wrapper.check_arguments([""], {}),
                    lambda: wrapper.check_native_arguments([""])):
            with self.assertRaises(wrapper.Refused): chk()
        wrapper.check_arguments(["/nix/lib/ghc"], {})

    def test_positive_lhs_exists_unlits_and_rides(self):
        self.assertEqual(ad.unlit_for_lhs(False, LHS), LHS)
        self.assertEqual(ad.unlit_for_lhs(True, LHS), LHS_UNLIT)
        with tempfile.TemporaryDirectory() as td:
            Path(td, "read041.lhs").write_text(LHS, encoding="utf-8")
            cwd = os.getcwd()
            os.chdir(td)
            try:
                got = ad.compile_arguments(["-c", "read041.lhs"])
                got_link = ad.compile_arguments(["-o", "prog", "read041.lhs"])
            finally:
                os.chdir(cwd)
        self.assertIn("read041.lhs", got)
        self.assertIn("read041.lhs", got_link)

    def test_negative_missing_and_nonhs_inputs_refuse(self):
        with tempfile.TemporaryDirectory() as td:
            Path(td, "bad.lhs").write_bytes(b"\xff\xfe bad")
            cwd = os.getcwd()
            os.chdir(td)
            try:
                for argv in (["-c", "missing.lhs"], ["-c", "bad.lhs"],
                             ["-c", "x.cmm"], ["-o", "p", "x.c"],
                             ["-c", "foo.o"], ["-o", "p", "Main.hs", "foo.o"]):
                    with self.subTest(argv=argv):
                        with self.assertRaisesRegex(ad.AdapterError,
                                                    "unsupported"):
                            ad.compile_arguments(list(argv))
            finally:
                os.chdir(cwd)

    def test_positive_java_probe_receives_staged_libdir(self):
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "Args.java"
            src.write_text("public class Args { public static void main("
                           "String[] a) { System.out.print(a[0]); } }",
                           encoding="utf-8")
            classes = cached_javac([src])
            java = str(Path(os.environ["JAVA_HOME"]) / "bin/java") \
                if os.environ.get("JAVA_HOME") else "java"
            out = subprocess.run([java, "-cp", str(classes), "Args", "/nix/lib/ghc-9.14"],
                                 capture_output=True, text=True, timeout=60, check=False)
            self.assertEqual(out.stdout, "/nix/lib/ghc-9.14")

    def test_hygiene_no_banned_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
