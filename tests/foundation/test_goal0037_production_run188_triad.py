#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 run188 triad: real ``ghc --run`` via the boot-jar door.
Regression: upstream ``driver:RunMode`` (``{compiler} --run -iRunMode/
-ignore-dot-ghci RunMode.hs -- hello`` -> ``["hello"]``) fell through
dispatch to the usage refusal. Positive (+): installed ``bin/ghc``
compiles via the production boot-jar door into a private temp jar and
runs it under the validated ``JAVA_HOME`` java only (PATH java is
poisoned), honouring ``-i``/``-ignore-dot-ghci``, verbatim
post-``--`` argv, guest exit 3, and JVM target ``--info`` interpreter NO.
Regression: post-``--`` argv is opaque (response files expand only
before ``--``; JarMain's literal ``--RTS`` sentinel keeps ``+RTS``
tokens literal) and a poisoned host env (``GHC_JVM_APP_JAR`` hijack,
``GHCRTS``, ``JAVA_TOOL_OPTIONS``, arbitrary marker) never reaches
the guest -- the allowlist keeps only validated ``JAVA_HOME`` of the
probed names. Negative (-): native/interactive/output/backend/entry
modes, ``-rtsopts``/dump/output switches, ``-`` switches ending
``.hs``, unknown switches, missing sources, and an uncreatable temp
dir (clean refusal, no cwd fallback) refuse nonzero, no stdout, no
artifacts. Installed sandbox fixture; test-owned session so the
harness timeout reaps host + guest together. Temp writes only.
"""
from __future__ import annotations
import ast, hashlib, os, signal, subprocess, sys, unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

RUNMODE = "import Test\n\nmain :: IO ()\nmain = test\n"
TEST = "module Test (test) where\nimport System.Environment\ntest :: IO ()\ntest = do\n  print =<< getArgs\n"
ARGS = ("module Main where\nimport System.Environment (getArgs)\nimport System.Exit (ExitCode (..), exitWith)\n"
        "main :: IO ()\nmain = do\n  print =<< getArgs\n  exitWith (ExitFailure 3)\n")
OPAQUE = "module Main where\nimport System.Environment (getArgs)\nmain :: IO ()\nmain = print =<< getArgs\n"
ENVARGS = ("module Main where\nimport System.Environment (getArgs, lookupEnv)\nmain :: IO ()\nmain = do\n  print =<< getArgs\n"
           "  print =<< lookupEnv \"GHC_JVM_APP_JAR\"\n  print =<< lookupEnv \"GHCRTS\"\n"
           "  print =<< lookupEnv \"JAVA_TOOL_OPTIONS\"\n  print =<< lookupEnv \"CUSTOM_MARKER\"\n  print =<< lookupEnv \"JAVA_HOME\"\n")


class Run188TriadTest(InstalledCompilerFixture):
    def land(self, name, files):
        d = self.cwd / name; d.mkdir(parents=True, exist_ok=True)
        for rel, text in files.items():
            p = d / rel; p.parent.mkdir(parents=True, exist_ok=True); p.write_text(text, encoding="utf-8")
        return d

    def run_ghc(self, args, cwd, env=None):
        if self.hits.exists(): self.hits.unlink()
        cmd = [str(self.ghc), *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        # Test-owned session: on harness timeout the whole group (host
        # + guest java, which starts no group of its own) is reaped.
        proc = subprocess.Popen(cmd, cwd=cwd, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                start_new_session=True, env=self.child if env is None else env)
        try:
            out, err = proc.communicate(timeout=900)
        except subprocess.TimeoutExpired:
            try: os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError: pass
            proc.communicate(); raise
        res = subprocess.CompletedProcess(cmd, proc.returncode, out, err)
        self.assertFalse(self.hits.exists(), "poisoned tool used")
        return res

    def test_regression_runmode_hello(self):
        d = self.land("runmode", {"RunMode.hs": RUNMODE, "RunMode/Test.hs": TEST})
        r = self.run_ghc(["--run", "-iRunMode/", "-ignore-dot-ghci", "RunMode.hs", "--", "hello"], d)
        self.assertEqual((r.returncode, r.stdout), (0, b'["hello"]\n'), r.stderr[-1500:])

    def test_positive_multi_args_exit3_and_info(self):
        d = self.land("args", {"Args.hs": ARGS})
        r = self.run_ghc(["--run", "Args.hs", "--", "one", "two three"], d)
        self.assertEqual((r.returncode, r.stdout), (3, b'["one","two three"]\n'), r.stderr[-1500:])
        info = self.run_ghc(["--info"], d)
        self.assertEqual(info.returncode, 0, info.stderr[-1500:])
        # The host compiler's --info describes the pinned native frontend.
        # Only the target query describes JVM interpreter availability.
        host = dict(ast.literal_eval(info.stdout.decode()))
        self.assertIn("Unified driver", host)
        sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
        import ghc_testsuite_compiler_adapter as adapter
        def sha(p):
            return hashlib.sha256(p.read_bytes()).hexdigest()
        target = adapter.InstalledTarget(self.ghc, self.prefix, self.jdk.parent,
            host["Project version"], sha(self.ghc), sha(self.libexec / "boot.jar"), "25")
        self.assertEqual(dict(ast.literal_eval(adapter.query("--info", target)))["Have interpreter"], "NO")

    def test_regression_post_dash_argv_is_opaque(self):
        # @resp.txt exists (would inject INJECTED if expanded) and
        # @missing.txt must not fail; @opts.rsp proves compiler-only
        # response expansion still works.
        d = self.land("opaque", {"Opaque.hs": OPAQUE, "resp.txt": "INJECTED\n", "opts.rsp": "-ignore-dot-ghci\n"})
        r = self.run_ghc(["--run", "@opts.rsp", "Opaque.hs", "--", "@resp.txt", "@missing.txt",
                          "--target", "--version", "-fno-code", ""], d)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertEqual(r.stdout, b'["@resp.txt","@missing.txt","--target","--version","-fno-code",""]\n')

    def test_regression_sentinel_and_poisoned_env(self):
        # +RTS/-RTS/--RTS/-- guest tokens stay literal (sentinel);
        # APP_JAR/GHCRTS/JAVA_TOOL_OPTIONS/arbitrary marker are
        # dropped by the allowlist, validated JAVA_HOME survives.
        d = self.land("envargs", {"EnvArgs.hs": ENVARGS})
        env = dict(self.child, GHC_JVM_APP_JAR=str(self.cwd / "evil.jar"),
                   GHCRTS="-K999999999", JAVA_TOOL_OPTIONS="-Xbogus", CUSTOM_MARKER="leakme")
        r = self.run_ghc(["--run", "EnvArgs.hs", "--", "+RTS", "-N2", "-RTS", "--RTS", "+RTS", "--", ""], d, env=env)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        jh = self.child["JAVA_HOME"].encode()
        self.assertEqual(r.stdout, b'["+RTS","-N2","-RTS","--RTS","+RTS","--",""]\n'
                         b'Nothing\nNothing\nNothing\nNothing\nJust "' + jh + b'"\n')
        self.assertNotIn(b"JAVA_TOOL_OPTIONS", r.stderr); self.assertNotIn(b"evil", r.stderr)

    def test_negative_tempdir_failure_refuses_cleanly(self):
        # Missing TMPDIR: mkdtemp fails -> clean refusal, no stdout,
        # no cwd fallback, no jar (not an uncaught IOException).
        d = self.land("badtmp", {"Opaque.hs": OPAQUE})
        env = dict(self.child, TMPDIR=str(d / "no-such-dir"))
        r = self.run_ghc(["--run", "Opaque.hs", "--", "hello"], d, env=env)
        self.assertNotEqual(r.returncode, 0); self.assertEqual(r.stdout, b"")
        self.assertIn(b"--run", r.stderr); self.assertIn(b"temp", r.stderr)
        self.assertEqual(list(d.rglob("run.jar")), [])

    def test_negative_invalid_switches_refuse(self):
        d = self.land("bad", {"RunMode.hs": RUNMODE, "RunMode/Test.hs": TEST})
        before = {str(p.relative_to(d)) for p in d.rglob("*") if p.is_file()}
        cases = [
            ["--run"], ["--run", "--", "hello"], ["--run", "-fasm", "RunMode.hs"], ["--run", "-fno-code", "RunMode.hs"],
            ["--run", "--interactive", "RunMode.hs"], ["--run", "-e", "main", "RunMode.hs"],
            ["--run", "-o", "out.jar", "RunMode.hs"], ["--run", "--target=ncg", "RunMode.hs"],
            ["--run", "--boot-jar", "boot.jar", "RunMode.hs"], ["--run", "-main-is", "RunMode.main", "RunMode.hs"],
            ["--run", "--bogus", "RunMode.hs"], ["--run", "RunMode.hs", "-fplugin", "Evil"], ["--run", "notes.txt"],
            ["--run", "-"], ["--run", "-rtsopts", "RunMode.hs"], ["--run", "-rtsopts=all", "RunMode.hs"],
            ["--run", "-rtsopts=some", "RunMode.hs"], ["--run", "-ddump-splices", "RunMode.hs"],
            ["--run", "-ddump-tc", "RunMode.hs"], ["--run", "-odir", "out", "RunMode.hs"],
            ["--run", "-hidir", "out", "RunMode.hs"], ["--run", "-fno-code.hs"],
            ["--run", "-oout.hs", "RunMode.hs"], ["--run", "--target=jvm.hs", "RunMode.hs"],
        ]
        for args in cases:
            with self.subTest(args=args):
                r = self.run_ghc(args, d)
                self.assertNotEqual(r.returncode, 0); self.assertEqual(r.stdout, b"")
                self.assertIn(b"--run", r.stderr)
                self.assertEqual(before, {str(p.relative_to(d)) for p in d.rglob("*") if p.is_file()})

if __name__ == "__main__":
    unittest.main()
