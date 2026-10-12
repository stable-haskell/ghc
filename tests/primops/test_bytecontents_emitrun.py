# SPDX-License-Identifier: Apache-2.0
"""Verify/run the actual immutable contents family through a local Spec.

The family and probe compile from source on every run. Existing compiler
and RTS jars must be present under BUILD_ROOT (default .build), including
the actual committed ByteArrayOps contents helpers. A missing immutable
helper fails in the sandboxed run. This test starts no Nix/frontend build
and does not prove live registration or native/Haskell conformance.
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

FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ByteArrayContentsFamily.java"
PROBE = ROOT / "tests/primops/fixtures/ByteContentsEmitRun.java"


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


class ByteContentsEmitRun(unittest.TestCase):
    def test_local_spec_emitter_aliases_and_refusals(self) -> None:
        build_root = Path(os.environ.get("BUILD_ROOT", ".build"))
        if not build_root.is_absolute():
            build_root = ROOT / build_root
        jars = [build_root / "jvm" / name for name in
                ("ghc-jvm-compiler.jar", "ghc-jvm-rts.jar")]
        for jar in jars:
            self.assertTrue(jar.is_file(), f"missing existing build input: {jar}")
        java, javac = _jdk_tool("java"), _jdk_tool("javac")
        with tempfile.TemporaryDirectory(prefix="bytecontents-emitrun-") as td:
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
                 os.pathsep.join(map(str, [classes, *jars])), "ByteContentsEmitRun"],
                readable=[classes, *jars], timeout=30, cpu_seconds=30,
                jdk=java.parent.parent,
            )
            self.assertIsNone(record.ended, f"run ended by {record.ended}")
            self.assertIsNone(record.fatal_error_report, record.fatal_error_report)
            self.assertEqual(record.status, 0, record.stderr + record.stdout)
            self.assertEqual(record.stderr, b"")
            self.assertEqual(record.stdout.decode("utf-8").splitlines(), [
                "ok native-carrier-before",
                "ok freeze-before-bytes",
                "ok freeze-before-shared-owner",
                "ok array-write-alias",
                "ok pointer-write-alias",
                "ok repeat-frozen-owner",
                "ok freeze-after-shared-owner",
                "ok freeze-after-pointer-alias",
                "ok zero-length-owner",
                "ok zero-length-read",
                "ok zero-length-write",
                "ok invalid-type",
                "ok null-input",
                "ok mutable-pinned",
                "ok mutable-unpinned",
                "ok frozen-unpinned",
                "ok refusal-pin-state",
                "local-spec-emitrun-cases 17",
            ])


if __name__ == "__main__":
    unittest.main()
