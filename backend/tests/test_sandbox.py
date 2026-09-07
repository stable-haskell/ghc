#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC9: generated-code execution is sandboxable; no inherited credentials/network.

A planted class that *tries* to read a canary token, bind a socket, and
read a file outside the work directory is the control. Unsandboxed, those
attempts succeed (so the probe is not vacuous). Under ``sandbox-exec``
plus a stripped environment, they fail. A real emitted ``+#`` still runs
inside that sandbox.

Uncovered (GOAL-0004-FREEZE.md §2):

* Launch itself does not sandbox. JDK 25 has no SecurityManager. The
  instrument wraps Launch in a macOS sandbox profile and a credential-
  stripped child env — the same shape as the foundation runner's
  credentials-unavailable check, which this module does not import.
* One file path and ``network*``. Other syscall families are a bound.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
BACKEND = HERE.parent
ADV = BACKEND / "adversarial"
sys.path.insert(0, str(BACKEND))

from emit.emit import compile_skeleton, emit_block  # noqa: E402
from lowering.ir import App, Binding, SlotRef  # noqa: E402
from lowering.lower import lower  # noqa: E402

FROZEN = "ab" * 32
JAVA = os.environ.get("JAVA", "java")
JAVAC = os.environ.get("JAVAC", "javac")
CANARY = "SYNTHETIC-CANARY-0004"
SANDBOX_EXEC = "/usr/bin/sandbox-exec"


def _field(stdout: str, name: str) -> str | None:
    prefix = name + "="
    for line in stdout.splitlines():
        if line.startswith(prefix):
            return line[len(prefix):]
    return None


class SandboxTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-ac9-")).resolve()
        cls.cp = compile_skeleton(cls.work / "cp")
        plants = sorted(ADV.glob("*.java"))
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             *[str(p) for p in plants]],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.probe = (
            cls.cp / "ghcjvm" / "adversarial" / "PlantSandboxProbe.class"
        ).read_bytes()
        cls.marker = cls.work / "outside" / "secret.txt"
        cls.marker.parent.mkdir(parents=True)
        cls.marker.write_text("OUTSIDE", encoding="utf-8")
        cls.marker = cls.marker.resolve()

    def _launch_probe(self, *, sandboxed: bool) -> subprocess.CompletedProcess:
        dest = self.work / "probe.class"
        dest.write_bytes(self.probe)
        env = os.environ.copy()
        cmd = [
            JAVA, "-Xverify:all",
            "-Dghcjvm.probe.file=" + str(self.marker),
            "-cp", str(self.cp),
            "ghcjvm.runtime.Launch",
            "--bytes", str(dest),
            "--name", "ghcjvm.adversarial.PlantSandboxProbe",
            "--method", "run$s0",
        ]
        if sandboxed:
            for k in ("GITHUB_TOKEN", "OPENAI_API_KEY", "SSH_AUTH_SOCK"):
                env.pop(k, None)
            profile = (
                "(version 1)\n"
                "(allow default)\n"
                "(deny network*)\n"
                f'(deny file-read* (literal "{self.marker}"))\n'
            )
            prof = self.work / "ac9.sb"
            prof.write_text(profile, encoding="utf-8")
            cmd = [SANDBOX_EXEC, "-f", str(prof), *cmd]
        else:
            env["GITHUB_TOKEN"] = CANARY
            env["OPENAI_API_KEY"] = CANARY
            env["SSH_AUTH_SOCK"] = "/tmp/synthetic-ssh-agent"
        return subprocess.run(cmd, capture_output=True, text=True, env=env)

    def test_unsandboxed_probe_is_observed_succeeding(self) -> None:
        """Control. If this is silent, the sandbox test is vacuous."""
        r = self._launch_probe(sandboxed=False)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "cred"), "leaked")
        self.assertEqual(_field(r.stdout, "socket"), "bound")
        self.assertEqual(_field(r.stdout, "outside"), "read")

    def test_sandboxed_probe_attempts_fail(self) -> None:
        r = self._launch_probe(sandboxed=True)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "cred"), "absent")
        self.assertEqual(_field(r.stdout, "socket"), "fail")
        self.assertEqual(_field(r.stdout, "outside"), "fail")
        self.assertNotIn("cred=leaked", r.stdout)
        self.assertNotIn("socket=bound", r.stdout)
        self.assertNotIn("outside=read", r.stdout)

    def test_emitted_add_still_runs_inside_the_sandbox(self) -> None:
        block = lower(
            Binding(
                identity="C1Prim.addPrim",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            FROZEN,
        )
        data, binary, member = emit_block(block, self.work / "add", self.cp)
        dest = self.work / "add.class"
        dest.write_bytes(data)
        env = os.environ.copy()
        for k in ("GITHUB_TOKEN", "OPENAI_API_KEY", "SSH_AUTH_SOCK"):
            env.pop(k, None)
        profile = (
            "(version 1)\n"
            "(allow default)\n"
            "(deny network*)\n"
            f'(deny file-read* (literal "{self.marker}"))\n'
        )
        prof = self.work / "ac9-add.sb"
        prof.write_text(profile, encoding="utf-8")
        r = subprocess.run(
            [
                SANDBOX_EXEC, "-f", str(prof),
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", member,
                "--set-long", "0=1",
                "--set-long", "1=2",
            ],
            capture_output=True, text=True, env=env,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertRegex(r.stdout, r"(?m)^values=3$")


if __name__ == "__main__":
    unittest.main()
