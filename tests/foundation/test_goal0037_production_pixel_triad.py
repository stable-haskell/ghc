#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production Pixel triad (pxtest41): explicit JVM route.
Regression: adapter ``main`` forwarded validated args to the legacy
installed wrapper (resident-worker eligible, bridge ABI), never the
in-process ``exe:ghc`` production door. Positive (+):
``production_argv`` maps validated args to ``--make --target=jvm
--rts-abi=production --boot-jar PATH`` keeping ``-c`` (compile-only)
or adding one ``--entry main`` (link); ``main`` routes it via the
sandbox prefix to ``run_compiler_and_forward``, resident worker
never consulted; ``load_target`` accepts only the coherent explicit
env set (driver ``exe-ghc``, ``GHC_JVM_EXE`` == test compiler,
JDK25 ``JAVA_HOME``, existing boot jar, absolute libdir).
Negative (-): exe mismatch, non-25/absent ``JAVA_HOME``, missing
boot jar, relative libdir, conflicting flags, non-``main`` entries
fail closed before any final run. Behavioural, final run mocked."""
from __future__ import annotations
import hashlib, io, json, sys, tempfile, unittest
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter, unified_testsuite_argv as argv_mod  # noqa: E402
DRIVER, EXE_ENV, BOOT_ENV, LIBDIR_ENV = ("GHC_JVM_BACKEND_DRIVER", "GHC_JVM_EXE",
                                         "GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_GHC_LIBDIR")
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]

def _exe(path: Path) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(b"\xcf\xfa\xed\xfe" + b"\0" * 32); path.chmod(0o755); return path

def _jdk(path: Path, version: str) -> Path:
    _exe(path / "bin/java")
    (path / "release").write_text(f'JAVA_VERSION="{version}"\nIMPLEMENTOR="Eclipse Temurin"\n'); return path

class Fixture(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="pxtest41-"); self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.prefix = self.dir / "install"
        self.exe = _exe(self.prefix / "bin/jvm-unknown-java25-ghc")
        self.jdk = _jdk(self.dir / "jdk25", "25.0.3")
        self.jdk21 = _jdk(self.dir / "jdk21", "21.0.5")
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"\xca\xfe\xba\xbeboot")
        self.libdir = self.dir / "lib/ghc-9.14.2"; self.libdir.mkdir(parents=True)
        (self.libdir / "settings").write_text("[]")
        self.profile = self.dir / "compiler.sb"; self.profile.write_text("(version 1)\n")
        frontend = self.prefix / "libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"
        frontend.parent.mkdir(parents=True); frontend.write_bytes(b"frontend")
        idx = self.prefix / "share/ghc-jvm/bootlib.index.json"; idx.parent.mkdir(parents=True)
        idx.write_text(json.dumps({"schema": 1, "profile": {"ghc_version": "9.14",
            "jstg_abi": "jstg-2.2-draft", "ghc_src": str(adapter.PINNED_SOURCE),
            "frontend_sha256": hashlib.sha256(b"frontend").hexdigest()},
            "docs": [{"path": "GHC.Internal.Base.jstg.json", "sha256": "0" * 64}]}) + "\n")
        rec = self.prefix / "libexec/ghc-jvm/jdk-home.txt"
        rec.parent.mkdir(parents=True, exist_ok=True); rec.write_text(str(self.jdk) + "\n")
        (self.prefix / "lib/package.conf.d").mkdir(parents=True)
    def env(self, **kw):
        base = {adapter.COMPILER_ENV: str(self.exe), adapter.PROFILE_ENV: str(self.profile), DRIVER: "exe-ghc",
                EXE_ENV: str(self.exe), "JAVA_HOME": str(self.jdk), BOOT_ENV: str(self.boot), LIBDIR_ENV: str(self.libdir)}
        base.update(kw); return {k: v for k, v in base.items() if v is not None}
    def run_main_mocked(self, args, env):
        seen = {}
        def fake_run(argv, run_env):
            seen["argv"], seen["env"] = list(argv), dict(run_env); return 0
        resident = mock.Mock(side_effect=AssertionError("resident worker consulted"))
        err = io.StringIO()
        with mock.patch.object(adapter, "maybe_run_via_resident_worker", resident), \
             mock.patch.object(adapter, "run_compiler_and_forward", side_effect=fake_run):
            with redirect_stderr(err):
                code = adapter.main(args, env)
        return code, err.getvalue(), seen, resident

class ProductionArgvTest(Fixture):
    def test_positive_compile_only_keeps_c_no_entry(self):
        got = argv_mod.production_argv(["-O0", "-c", "Lib.hs", "-o", "Lib.o"], self.boot)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-O0", "-c", "Lib.hs", "-o", "Lib.o"])
        self.assertNotIn("--entry", got)
    def test_positive_link_adds_single_entry_main(self):
        got = argv_mod.production_argv(["-O0", "Main.hs", "-o", "app.jar"], self.boot)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual((got.count("--entry"), got[got.index("--entry") + 1]), (1, "main"))
        self.assertNotIn("-c", got)
        kept = argv_mod.production_argv(["-O0", "--entry", "main", "Main.hs"], self.boot)
        self.assertEqual(kept.count("--entry"), 1)
    def test_negative_conflicting_flags_and_bad_boot(self):
        cases = [["--boot-jar", "x.jar", "Main.hs"], ["--target=jvm", "Main.hs"],
                 ["--rts-abi=bridge", "Main.hs"], ["--boot-archive", "Main.hs"],
                 ["--entry", "Lib.main", "Main.hs"], ["-c", "--entry", "main", "Lib.hs"]]
        for fwd in cases:
            with self.subTest(fwd=fwd), self.assertRaises(ValueError):
                argv_mod.production_argv(fwd, self.boot)
        with self.assertRaises(ValueError):
            argv_mod.production_argv(["Main.hs"], self.dir / "missing.jar")

class LoadTargetExplicitTest(Fixture):
    def test_positive_explicit_exe_ghc_env_binds(self):
        target = adapter.load_target(self.env())
        self.assertEqual(Path(target.compiler).resolve(), self.exe.resolve())
    def test_negative_mismatch_and_incoherent_env(self):
        other = _exe(self.dir / "bin/jvm-unknown-java25-ghc")
        cases = [{EXE_ENV: str(other)}, {EXE_ENV: str(self.dir / "nope")},
                 {"JAVA_HOME": str(self.jdk21)}, {"JAVA_HOME": None},
                 {BOOT_ENV: str(self.dir / "missing.jar")}, {BOOT_ENV: None},
                 {LIBDIR_ENV: "relative/lib"}, {LIBDIR_ENV: None},
                 {DRIVER: "bogus"}]
        for kw in cases:
            with self.subTest(kw=kw), self.assertRaises(adapter.AdapterError):
                adapter.load_target(self.env(**kw))

class MainProductionRouteTest(Fixture):
    def test_positive_compile_only_via_sandbox_no_resident(self):
        env = self.env(**{adapter.RESIDENT_WORKER_ENV: "1"})
        code, err, seen, resident = self.run_main_mocked(["-c", "Lib.hs"], env)
        self.assertEqual((code, err), (0, "")); resident.assert_not_called()
        head = [adapter.SANDBOX, "-f", str(self.profile), str(self.exe), *PREFIX, str(self.boot)]
        self.assertEqual(seen["argv"][:len(head)], head)
        self.assertIn("-c", seen["argv"]); self.assertNotIn("--entry", seen["argv"])
        self.assertEqual(seen["env"]["JAVA_HOME"], str(self.jdk))
    def test_positive_link_via_sandbox_no_resident(self):
        code, err, seen, resident = self.run_main_mocked(["Main.hs", "-o", "app.jar"], self.env())
        self.assertEqual((code, err), (0, "")); resident.assert_not_called()
        self.assertEqual(seen["argv"][:4], [adapter.SANDBOX, "-f", str(self.profile), str(self.exe)])
        self.assertEqual(seen["argv"][4:9], [*PREFIX, str(self.boot)])
        self.assertEqual((seen["argv"].count("--entry"), seen["argv"].count("-c")), (1, 0))
        self.assertEqual(seen["env"].get(LIBDIR_ENV), str(self.libdir))
    def test_negative_conflicting_args_never_reach_final_run(self):
        for args in (["--boot-jar", "x.jar", "Main.hs"], ["--target=jvm", "Main.hs"],
                     ["-c", "--rts-abi=production", "Lib.hs"]):
            with self.subTest(args=args):
                code, _err, seen, _res = self.run_main_mocked(args, self.env())
                self.assertNotEqual(code, 0); self.assertNotIn("argv", seen)
    def test_regression_explicit_mismatch_fails_before_run(self):
        """Real load_target in main: exe mismatch refuses, nothing runs."""
        other = _exe(self.dir / "bin/jvm-unknown-java25-ghc")
        final = mock.Mock(return_value=0); err = io.StringIO()
        with mock.patch.object(adapter, "run_compiler_and_forward", final):
            with redirect_stderr(err):
                code = adapter.main(["Main.hs"], self.env(**{EXE_ENV: str(other)}))
        self.assertNotEqual(code, 0); final.assert_not_called()
        self.assertTrue(err.getvalue().strip())

if __name__ == "__main__":
    unittest.main()
