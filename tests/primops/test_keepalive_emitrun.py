# SPDX-License-Identifier: Apache-2.0
"""Verify/run the actual keepAlive family handler with test-local registration.

The probe uses the existing Codegen CtxAdapter and return-block builder. It
does not establish live Spec/dispatch, full Admission, checked Loader, native
conformance, or lifetime behavior across scheduling/exception transitions.
Existing compiler/RTS jars are required; no Nix or frontend build starts here.
KEEPALIVE_RTS_CLASSES may name read-only classes from the real committed RTS
helper while integration is pending. A missing helper fails the actual run.
"""
from __future__ import annotations

import json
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

FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/KeepAliveFamily.java"
PROBE = ROOT / "tests/primops/fixtures/KeepAliveEmitRun.java"
CLAIM = ROOT / "primops/families/keepalive.json"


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


class KeepAliveEmitRun(unittest.TestCase):
    def test_local_handler_tail_non_tail_and_defenses(self) -> None:
        self.assertEqual(json.loads(CLAIM.read_text()), {
            "schema_version": 1, "family": "keepalive", "java_class": "KeepAliveFamily",
            "claims": {"KeepAliveOp": {
                "codegen_owned": True, "control_effect": True, "parks": True,
            }},
        })
        build_root = Path(os.environ.get("BUILD_ROOT", ".build"))
        if not build_root.is_absolute():
            build_root = ROOT / build_root
        jars = [Path(os.environ.get(env_name, str(build_root / "jvm" / jar_name))).resolve()
                for env_name, jar_name in (
                    ("KEEPALIVE_COMPILER_JAR", "ghc-jvm-compiler.jar"),
                    ("KEEPALIVE_RTS_JAR", "ghc-jvm-rts.jar"),
                )]
        for jar in jars:
            self.assertTrue(jar.is_file(), f"missing existing build input: {jar}")
        overlay = os.environ.get("KEEPALIVE_RTS_CLASSES")
        runtime_classes = [Path(overlay).resolve()] if overlay else []
        for classes in runtime_classes:
            self.assertTrue((classes / "ghcjvm/rts/KeepAlive.class").is_file(),
                            "actual committed KeepAlive helper missing from supplied classes")
        java, javac = _jdk_tool("java"), _jdk_tool("javac")
        with tempfile.TemporaryDirectory(prefix="keepalive-emitrun-") as td:
            classes = Path(td) / "classes"
            classes.mkdir()
            compiled = procgroup.run(
                [str(javac), "-J-Xmx1g", "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", os.pathsep.join(map(str, jars)), "-d", str(classes),
                 str(FAMILY), str(PROBE)],
                cwd=ROOT, timeout=60, env=agent_env.sanitize_env(),
            )
            self.assertEqual(compiled.returncode, 0, compiled.stderr + compiled.stdout)
            if not _sandbox_exec_available():
                self.skipTest("nested sandbox-exec unavailable; actual handler run remains unverified")
            inputs = [classes, *runtime_classes, *jars]
            record = jvm_sandbox.launch(
                [str(java), "-Xmx1g", "-Xverify:all",
                 "-XX:ErrorFile={work}/hs_err_pid%p.log", "-cp",
                 os.pathsep.join(map(str, inputs)), "ghcjvm.compiler.KeepAliveEmitRun"],
                readable=inputs, timeout=30, cpu_seconds=30, jdk=java.parent.parent,
            )
            self.assertIsNone(record.ended, f"run ended by {record.ended}")
            self.assertIsNone(record.fatal_error_report, record.fatal_error_report)
            self.assertEqual(record.status, 0, record.stderr + record.stdout)
            self.assertEqual(record.stderr, b"")
            self.assertEqual(record.stdout.decode("utf-8").splitlines(), [
                "ok local-spec-void-erasure",
                "ok local-handler-registration",
                "ok ordinary-emitter-refusal",
                "ok arity-two",
                "ok arity-four",
                "ok result-empty",
                "ok result-word",
                "ok result-void",
                "ok result-unlifted",
                "ok result-pair",
                "ok kept-word-lane",
                "ok action-word-lane",
                "ok tail-reference-identity",
                "ok tail-stack-clean",
                "ok non-tail-reference-and-outer",
                "ok non-tail-stack-clean",
                "local-handler-emitrun-cases 16",
            ])


if __name__ == "__main__":
    unittest.main()
