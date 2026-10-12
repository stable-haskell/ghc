# SPDX-License-Identifier: Apache-2.0
"""Verify/run the actual contents family through a local ref-to-ref Spec.

The family and probe compile from source on every run. Existing compiler
and RTS jars must be present under BUILD_ROOT (default .build); the RTS
must contain the frozen, actual ByteArrayOps.mutableByteArrayContents
helper. A missing helper fails explicitly. This test starts no Nix or
frontend build and does not prove live registration/native conformance.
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

FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/MutableByteArrayContentsFamily.java"
PROBE = ROOT / "tests/primops/fixtures/MutableContentsEmitRun.java"


def _jdk_tool(name: str) -> Path:
    home = os.environ.get("JAVA_HOME")
    tool = Path(home) / "bin" / name if home else Path(shutil.which(name) or "")
    if not tool.is_file():
        raise AssertionError(f"{name} missing; enter the pinned development environment")
    return tool.resolve()


def _sandbox_exec_available() -> bool:
    try:
        record = procgroup.run(
            ["/usr/bin/sandbox-exec", "-p", "(version 1) (allow default)", "/usr/bin/true"],
            timeout=30, env=agent_env.sanitize_env(),
        )
    except (OSError, subprocess.TimeoutExpired):
        return False
    return record.returncode == 0


class MutableContentsEmitRun(unittest.TestCase):
    def test_local_spec_emitter_aliases_and_refusals(self) -> None:
        build_root = Path(os.environ.get("BUILD_ROOT", ".build"))
        if not build_root.is_absolute():
            build_root = ROOT / build_root
        jars = [build_root / "jvm" / name for name in
                ("ghc-jvm-compiler.jar", "ghc-jvm-rts.jar")]
        for jar in jars:
            self.assertTrue(jar.is_file(), f"missing existing build input: {jar}")
        java, javac = _jdk_tool("java"), _jdk_tool("javac")
        with tempfile.TemporaryDirectory(prefix="mutablecontents-emitrun-") as td:
            classes = Path(td) / "classes"
            classes.mkdir()
            compiled = procgroup.run(
                [str(javac), "-J-Xmx2g", "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", os.pathsep.join(map(str, jars)), "-d", str(classes),
                 str(FAMILY), str(PROBE)],
                cwd=ROOT, timeout=60, env=agent_env.sanitize_env(),
            )
            self.assertEqual(compiled.returncode, 0, compiled.stderr + compiled.stdout)
            if not _sandbox_exec_available():
                self.skipTest("nested sandbox-exec unavailable; actual emit/run remains unverified")
            record = jvm_sandbox.launch(
                [str(java), "-Xmx2g", "-Xverify:all", "--enable-native-access=ALL-UNNAMED",
                 "-XX:ErrorFile={work}/hs_err_pid%p.log", "-cp",
                 os.pathsep.join(map(str, [classes, *jars])), "MutableContentsEmitRun"],
                readable=[classes, *jars], timeout=30, cpu_seconds=30,
                jdk=java.parent.parent,
            )
            self.assertIsNone(record.ended, f"run ended by {record.ended}")
            self.assertIsNone(record.fatal_error_report, record.fatal_error_report)
            self.assertEqual(record.status, 0, record.stderr + record.stdout)
            self.assertEqual(record.stderr, b"")
            self.assertEqual(record.stdout.decode("utf-8").splitlines(), [
                "ok native-carrier",
                "ok array-to-address",
                "ok address-to-array",
                "ok repeat-owner",
                "ok repeat-alias",
                "ok shared-mutable-alias",
                "ok zero-length-owner",
                "ok zero-length-bounds",
                "ok invalid-type",
                "ok null-input",
                "ok frozen-pinned",
                "ok frozen-unpinned",
                "ok unpinned-input",
                "ok refusal-pin-state",
                "local-spec-emitrun-cases 14",
            ])


if __name__ == "__main__":
    unittest.main()
