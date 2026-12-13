#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 wrap136 triad: checked-C env scrub in the target wrapper.

Regression: ambient ``GHC_JVM_CHECKED_C_BINDING`` (the compiler-only
binding the production adapter derives for one validated compile,
80373f509) leaked through ``child_environment`` into every guest --
production JAR, legacy JAR and emulated ELF alike -- so a hostile
ambient value could forge a binding the guest RTS would trust.
Positive (+): the validated exe-ghc production JAR guest still
receives ``GHC_JVM_TEST_C_INDEX`` (the Nix-provisioned companions
index its RTS reads only for an explicitly compiled checked ccall)
and benign per-test variables, with no new argv flag for either.
Negative (-): the binding is stripped on every route and in every
case spelling, the index never reaches legacy/native/emulator
guests, and native-cross variants refuse before any exec.
Behavioural through the real ``main``/``child_environment``; only
the final execve (and host sandbox/platform seams) are witnessed.
"""
from __future__ import annotations
import io, sys, tempfile, unittest, zipfile
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_target_wrapper as wrapper  # noqa: E402
BINDING, INDEX = wrapper.CHECKED_C_BINDING_ENV, wrapper.TEST_C_INDEX_ENV
INDEX_VAL = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-ghc-jvm-pixel-c-companions/manifest.json"
BINDING_VAL = "deadbeef:t_printf:int64,int32,int16,int8->void"
MANIFEST = ("Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n"
            "Enable-Native-Access: ALL-UNNAMED\r\n\r\n")

def _exe(path: Path, magic: bytes = b"\xcf\xfa\xed\xfe") -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(magic + b"\0" * 32); path.chmod(0o755); return path

def _jdk(path: Path) -> Path:
    _exe(path / "bin/java")
    (path / "release").write_text('JAVA_VERSION="25.0.3"\nIMPLEMENTOR="Eclipse Temurin"\n')
    return path

class ExecWitness(BaseException):
    pass

class CheckedCEnvTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="wrap136-"); self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.stage1 = _exe(self.dir / "goal0037/stage1/ghc")
        self.jdk = _jdk(self.dir / "jdk25")
        self.legacy = _exe(self.dir / "install/bin/jvm-unknown-java25-ghc")
        rec = self.legacy.parent.parent / "libexec/ghc-jvm/jdk-home.txt"
        rec.parent.mkdir(parents=True, exist_ok=True); rec.write_text(str(self.jdk) + "\n")
        self.profile = self.dir / "runtime.sb"; self.profile.write_text("(version 1)\n")
        self.sandbox = _exe(self.dir / "sandbox-exec")
        self.target = self.dir / "T1"
        with zipfile.ZipFile(self.target, "w") as jar:
            jar.writestr("META-INF/MANIFEST.MF", MANIFEST)
        self.elf = self.dir / "T2.elf"; self.elf.write_bytes(b"\x7fELF\x02\x01" + b"\0" * 32)
        self.emulator = _exe(self.dir / "qemu-fake")
    def prod_env(self, **kw):
        env = {wrapper.COMPILER_ENV: str(self.stage1),
               wrapper.BACKEND_DRIVER_ENV: "exe-ghc",
               wrapper.EXE_GHC_ENV: str(self.stage1), "JAVA_HOME": str(self.jdk),
               wrapper.PROFILE_ENV: str(self.profile),
               BINDING: BINDING_VAL, "ghc_jvm_checked_c_binding": "hostile-lower",
               INDEX: INDEX_VAL, "MY_TEST_VAR": "kept"}
        env.update(kw); return env
    def legacy_env(self, **kw):
        env = {wrapper.COMPILER_ENV: str(self.legacy), wrapper.PROFILE_ENV: str(self.profile),
               BINDING: BINDING_VAL, INDEX: INDEX_VAL, "MY_TEST_VAR": "kept"}
        env.update(kw); return env
    def run_main(self, target, env, args=()):
        execute = mock.patch.object(wrapper.os, "execve", side_effect=ExecWitness)
        err = io.StringIO()
        with mock.patch.object(wrapper, "SANDBOX_EXEC", str(self.sandbox)), \
             mock.patch.object(wrapper.sys, "platform", "darwin"), execute as ex, \
             redirect_stderr(err):
            try:
                code = wrapper.main([str(target), *args], env)
            except ExecWitness:
                code = "exec"
        return code, err.getvalue(), ex
    def clean(self, ex):
        return ex.call_args.args[2]
    def assert_no_binding(self, env):
        self.assertFalse([k for k in env if k.upper() == BINDING], env)
    def test_regression_production_jar_never_sees_binding_but_gets_index(self):
        code, err, ex = self.run_main(self.target, self.prod_env())
        self.assertEqual((code, err), ("exec", "")); ex.assert_called_once()
        _, argv, clean = ex.call_args.args
        self.assert_no_binding(clean)
        self.assertEqual(clean[INDEX], INDEX_VAL)
        self.assertEqual(clean["MY_TEST_VAR"], "kept")
        self.assertNotIn(BINDING_VAL, argv); self.assertNotIn(INDEX_VAL, argv)
        self.assertEqual(argv[argv.index("-jar") + 1], str(self.target))
    def test_positive_child_environment_production_opt_in(self):
        env = self.prod_env(**{wrapper.TARGET_JVM_HEAP_ENV: "-Xmx4g",
                               wrapper.EMULATOR_ENV: "/bin/q"})
        clean = wrapper.child_environment(env, production_jar=True)
        self.assert_no_binding(clean)
        self.assertEqual(clean[INDEX], INDEX_VAL); self.assertEqual(clean["MY_TEST_VAR"], "kept")
        self.assertNotIn(wrapper.TARGET_JVM_HEAP_ENV, clean)
        self.assertNotIn(wrapper.EMULATOR_ENV, clean)
    def test_negative_default_and_legacy_routes_strip_both(self):
        for label, clean in (
                ("direct", wrapper.child_environment(self.prod_env())),
                ("direct-prod-flag-off", wrapper.child_environment(
                    self.prod_env(), production_jar=False))):
            with self.subTest(route=label):
                self.assert_no_binding(clean)
                self.assertNotIn(INDEX, clean); self.assertEqual(clean["MY_TEST_VAR"], "kept")
        code, _err, ex = self.run_main(self.target, self.legacy_env())
        self.assertEqual(code, "exec"); clean = self.clean(ex)
        self.assert_no_binding(clean); self.assertNotIn(INDEX, clean)
        self.assertEqual(clean["MY_TEST_VAR"], "kept")
    def test_negative_emulator_guest_strips_both_even_under_exe_ghc(self):
        env = self.prod_env(**{wrapper.EMULATOR_ENV: str(self.emulator),
                               "ghc_jvm_test_c_index": INDEX_VAL})
        code, err, ex = self.run_main(self.elf, env, args=("arg1",))
        self.assertEqual((code, err), ("exec", "")); ex.assert_called_once()
        path, argv, clean = ex.call_args.args
        self.assertEqual(path, str(self.emulator))
        self.assertEqual(argv, [str(self.emulator), str(self.elf), "arg1"])
        self.assert_no_binding(clean)
        self.assertFalse([k for k in clean if k.upper() == INDEX], clean)
        self.assertEqual(clean["MY_TEST_VAR"], "kept")
    def test_negative_native_variant_refuses_before_exec(self):
        for variant in ("temurin-ncg", "ghc-ng-llvm"):
            with self.subTest(variant=variant):
                env = self.prod_env(**{wrapper.VARIANT_ENV: variant})
                code, err, ex = self.run_main(self.target, env)
                self.assertEqual(code, 2); self.assertIn("UNSUPPORTED", err)
                ex.assert_not_called()

if __name__ == "__main__":
    unittest.main()
