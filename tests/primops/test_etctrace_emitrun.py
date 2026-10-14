# SPDX-License-Identifier: Apache-2.0
"""Family-mode emit/run for the Etc trace trio (Goal 0024).

Compiles the new sink, the new family and the fixture probe against the
existing compiler/RTS jars, then runs the probe: the actual emitters lower
stub blocks that call the actual TraceSink entries, with no Spec
registration and no Loader. Live Spec/dispatch, full Admission and checked
Loader qualification are separate (the --registered leg of EtcTraceCheck,
coordinator-wired).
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

SINK = ROOT / "jvm/rts/src/ghcjvm/rts/TraceSink.java"
FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/EtcTraceFamily.java"
PROBE = ROOT / "tests/primops/fixtures/etctrace/EtcTraceEmitRun.java"
CLAIM = ROOT / "primops/families/etctrace.json"

EXPECTED = [
    "ok stub-event-verifies",
    "ok stub-binary-verifies",
    "ok stub-marker-verifies",
    "ok disabled-gate-quiet",
    "ok trio-bytes-equal-literals",
    "ok trio-kinds",
    "ok trio-caps",
    "ok trio-seqs-consecutive",
    "ok copy-on-emit",
    "ok oversize-rejects",
    "ok enabled-faults",
    "etctrace-emitrun-cases 11",
]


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


class EtcTraceEmitRun(unittest.TestCase):
    def test_family_emitrun(self) -> None:
        self.assertEqual(json.loads(CLAIM.read_text()), {
            "schema_version": 1, "family": "etctrace", "java_class": "EtcTraceFamily",
            "claims": {
                "TraceEventOp": {
                    "codegen_owned": False, "control_effect": False, "parks": False,
                },
                "TraceEventBinaryOp": {
                    "codegen_owned": False, "control_effect": False, "parks": False,
                },
                "TraceMarkerOp": {
                    "codegen_owned": False, "control_effect": False, "parks": False,
                },
            },
        })
        build_root = Path(os.environ.get("BUILD_ROOT", ".build"))
        if not build_root.is_absolute():
            build_root = ROOT / build_root
        jars = [Path(os.environ.get(env_name, str(build_root / "jvm" / jar_name))).resolve()
                for env_name, jar_name in (
                    ("ETCTRACE_COMPILER_JAR", "ghc-jvm-compiler.jar"),
                    ("ETCTRACE_RTS_JAR", "ghc-jvm-rts.jar"),
                )]
        for jar in jars:
            self.assertTrue(jar.is_file(), f"missing existing build input: {jar}")
        java, javac = _jdk_tool("java"), _jdk_tool("javac")
        with tempfile.TemporaryDirectory(prefix="etctrace-emitrun-") as td:
            classes = Path(td) / "classes"
            classes.mkdir()
            compiled = procgroup.run(
                [str(javac), "-J-Xmx1g", "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", os.pathsep.join(map(str, jars)), "-d", str(classes),
                 str(SINK), str(FAMILY), str(PROBE)],
                cwd=ROOT, timeout=120, env=agent_env.sanitize_env(),
            )
            self.assertEqual(compiled.returncode, 0, compiled.stderr + compiled.stdout)
            inputs = [classes, *jars]
            cp = os.pathsep.join(map(str, inputs))
            if _sandbox_exec_available():
                record = jvm_sandbox.launch(
                    [str(java), "-Xmx1g", "-Xverify:all",
                     "-XX:ErrorFile={work}/hs_err_pid%p.log", "-cp",
                     cp, "ghcjvm.compiler.EtcTraceEmitRun"],
                    readable=inputs, timeout=120, cpu_seconds=120, jdk=java.parent.parent,
                )
                self.assertIsNone(record.ended, f"run ended by {record.ended}")
                self.assertIsNone(record.fatal_error_report, record.fatal_error_report)
                self.assertEqual(record.status, 0, record.stderr + record.stdout)
                self.assertEqual(record.stderr, b"")
                self.assertEqual(record.stdout.decode("utf-8").splitlines(), EXPECTED)
            else:
                direct = procgroup.run(
                    [str(java), "-Xmx1g", "-Xverify:all", "-cp",
                     cp, "ghcjvm.compiler.EtcTraceEmitRun"],
                    cwd=ROOT, timeout=120, env=agent_env.sanitize_env(),
                )
                self.assertEqual(direct.returncode, 0, direct.stderr + direct.stdout)
                self.assertEqual(direct.stderr, "")
                self.assertEqual(direct.stdout.splitlines(), EXPECTED)


if __name__ == "__main__":
    unittest.main()
