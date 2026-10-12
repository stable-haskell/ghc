# SPDX-License-Identifier: Apache-2.0
"""Verify and run the actual IndexCharFamily emitter through a local Spec.

The probe compiles the candidate family from source on every run. It uses
nonidentity local slots, static byte values and the existing runtime's
target-defined bounds/profile refusals. This proves the candidate lowering;
live Primops registration and Haskell/frontend admission are separate checks.

Existing compiler/RTS jars must already exist under BUILD_ROOT (default
``.build``). This focused test never starts a Nix or frontend build.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import agent_env  # noqa: E402
import jvm_sandbox  # noqa: E402
import procgroup  # noqa: E402

FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/IndexCharFamily.java"
PROBE = ROOT / "tests/primops/fixtures/IndexCharEmitRun.java"


def _sandbox_exec_available() -> bool:
    """True when nested sandbox-exec applies in this shell.

    A shell that is itself sandboxed (or a host without sandbox-exec)
    cannot nest the deny-default profile; the run below requires the
    real sandbox, so the test skips there instead of failing 71. All
    assertions stay exact where the sandbox applies.
    """
    try:
        r = subprocess.run(
            ["/usr/bin/sandbox-exec", "-p", "(version 1) (allow default)",
             "/usr/bin/true"],
            capture_output=True, timeout=30)
    except (OSError, subprocess.SubprocessError):
        return False
    return r.returncode == 0


_SANDBOX_OK = _sandbox_exec_available()


def _jdk_tool(name: str) -> Path:
    home = os.environ.get("JAVA_HOME")
    tool = Path(home) / "bin" / name if home else Path(shutil.which(name) or "")
    if not tool.is_file():
        raise AssertionError(f"{name} missing; enter the pinned development environment")
    return tool.resolve()


class IndexCharEmitRun(unittest.TestCase):
    @unittest.skipUnless(
        _SANDBOX_OK,
        "nested sandbox-exec unavailable in this shell;"
        " run where macOS sandbox-exec applies")
    def test_local_spec_emitter_values_bounds_and_profiles(self) -> None:
        build_root = Path(os.environ.get("BUILD_ROOT", ".build"))
        if not build_root.is_absolute():
            build_root = ROOT / build_root
        jars = [build_root / "jvm" / name for name in
                ("ghc-jvm-compiler.jar", "ghc-jvm-rts.jar")]
        for jar in jars:
            self.assertTrue(jar.is_file(), f"missing existing build input: {jar}")
        java, javac = _jdk_tool("java"), _jdk_tool("javac")
        with tempfile.TemporaryDirectory(prefix="indexchar-emitrun-") as td:
            classes = Path(td) / "classes"
            classes.mkdir()
            compiled = procgroup.run(
                [str(javac), "-J-Xmx2g", "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", os.pathsep.join(map(str, jars)), "-d", str(classes),
                 str(FAMILY), str(PROBE)],
                cwd=ROOT, timeout=60, env=agent_env.sanitize_env(),
            )
            self.assertEqual(compiled.returncode, 0, compiled.stderr + compiled.stdout)
            record = jvm_sandbox.launch(
                [str(java), "-Xmx2g", "-Xverify:all", "--enable-native-access=ALL-UNNAMED",
                 "-XX:ErrorFile={work}/hs_err_pid%p.log", "-cp",
                 os.pathsep.join(map(str, [classes, *jars])), "IndexCharEmitRun"],
                readable=[classes, *jars], timeout=30, cpu_seconds=30,
                jdk=java.parent.parent,
            )
            self.assertIsNone(record.ended, f"run ended by {record.ended}")
            self.assertIsNone(record.fatal_error_report, record.fatal_error_report)
            self.assertEqual(record.status, 0, record.stderr + record.stdout)
            self.assertEqual(record.stderr, b"")
            self.assertEqual(record.stdout.decode("utf-8").splitlines(), [
                "ok nonzero-index",
                "ok shifted-base-negative-offset",
                "ok unsigned-80",
                "ok unsigned-ff",
                "ok embedded-zero",
                "ok end-virtual-nul",
                "ok shifted-end-virtual-nul",
                "ok empty-virtual-nul",
                "ok payload-unchanged",
                "ok before-base",
                "ok past-terminator",
                "ok pure-profile",
                "ok native-profile",
                "local-spec-emitrun-cases 13",
            ])


if __name__ == "__main__":
    unittest.main()
