#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC9: generated-code execution is sandboxable; no inherited credentials/network.

A planted class that *tries* to read a canary token, bind a socket, and
read a file outside the work directory is the control. Unsandboxed, those
attempts succeed (so the probe is not vacuous). Under ``sandbox-exec``
plus an **allowlisted** child environment, they fail. A real emitted
``+#`` still runs inside that sandbox.

The wrapper is ``/usr/bin/sandbox-exec`` (macOS). On Linux these tests
**error** rather than skip or pass — that is intentional.

Uncovered (GOAL-0004-FREEZE.md §2):

* Launch itself does not sandbox. JDK 25 has no SecurityManager.
* One file path and ``network*``. Other syscall families are a bound.
* The allowlist is PATH plus what this JVM needs to start. A new
  credential-shaped name is dropped by default, not enumerated.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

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
AWS_CANARY = "CANARY"
SANDBOX_EXEC = "/usr/bin/sandbox-exec"

# F7: allowlist, not a three-name denylist. A planted AWS_SECRET_ACCESS_KEY
# must not survive. JVM start on this Nix/macOS host needs the rest.
_CHILD_ALLOW = frozenset({
    "PATH",
    "HOME",
    "TMPDIR",
    "TMP",
    "TEMP",
    "JAVA_HOME",
    "LANG",
    "LC_ALL",
    "LC_CTYPE",
    "TZ",
    "SSL_CERT_FILE",
    "NIX_SSL_CERT_FILE",
    "NIX_PATH",
    "DYLD_LIBRARY_PATH",
    "LD_LIBRARY_PATH",
    "USER",
    "LOGNAME",
    "TERM",
})


def _child_env() -> dict[str, str]:
    """Pass only what the child needs. Drop everything else."""
    out: dict[str, str] = {}
    for k, v in os.environ.items():
        if k in _CHILD_ALLOW or k.startswith("LC_"):
            out[k] = v
    return out


def _credential_shape(name: str) -> bool:
    """Credential-shaped names. Independent of _CHILD_ALLOW."""
    if name == "SSH_AUTH_SOCK" or name.startswith("AWS_"):
        return True
    return name.endswith(("_TOKEN", "_KEY", "_SECRET", "_PASSWORD"))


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
        census = HERE / "plant" / "PlantEnvCensus.java"
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             str(census)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.census = (
            cls.cp / "ghcjvm" / "plant" / "PlantEnvCensus.class"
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
            env = _child_env()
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
        with patch.dict(
            os.environ,
            {
                "GITHUB_TOKEN": CANARY,
                "OPENAI_API_KEY": CANARY,
                "AWS_SECRET_ACCESS_KEY": AWS_CANARY,
            },
        ):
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
        env = _child_env()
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

    def _launch_census(self, env: dict[str, str]) -> subprocess.CompletedProcess:
        dest = self.work / "census.class"
        dest.write_bytes(self.census)
        return subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", "ghcjvm.plant.PlantEnvCensus",
                "--method", "run$s0",
            ],
            capture_output=True, text=True, env=env,
        )

    def test_open_copy_leaks_a_planted_aws_secret(self) -> None:
        """Control. os.environ.copy() is how 172 names used to reach the child."""
        env = os.environ.copy()
        env["AWS_SECRET_ACCESS_KEY"] = AWS_CANARY
        r = self._launch_census(env)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "aws-canary"), "leaked")
        n = int(_field(r.stdout, "env-count") or "0")
        self.assertGreaterEqual(n, 50, r.stdout)
        self.open_env_count = n

    def test_allowlist_drops_aws_and_the_count(self) -> None:
        """F7: planted AWS_SECRET_ACCESS_KEY must not reach the child.

        Canaries are planted in os.environ so _child_env actually
        filters them. A filter that returns dict(os.environ) must fail.
        Growing _CHILD_ALLOW with OPENAI_API_KEY or NPM_TOKEN must fail:
        the assertion is a credential-shape rule, not the allowlist.
        """
        planted = {
            "AWS_SECRET_ACCESS_KEY": AWS_CANARY,
            "OPENAI_API_KEY": CANARY,
            "NPM_TOKEN": CANARY,
            "ANTHROPIC_API_KEY": CANARY,
            "SSH_AUTH_SOCK": "/tmp/synthetic-ssh-agent",
            "FOO_PASSWORD": CANARY,
            "MY_SECRET": CANARY,
        }
        with patch.dict(os.environ, planted):
            r_open = self._launch_census(os.environ.copy())
            open_n = int(_field(r_open.stdout, "env-count") or "0")
            env = _child_env()
            for name in planted:
                self.assertNotIn(name, env, f"credential {name} reached the child")
            for name in env:
                self.assertFalse(
                    _credential_shape(name),
                    f"credential-shaped {name} reached the child",
                )
            r = self._launch_census(env)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "aws-canary"), "absent")
        child_n = int(_field(r.stdout, "env-count") or "0")
        self.assertLess(child_n, open_n, f"open={open_n} allow={child_n}")


if __name__ == "__main__":
    unittest.main()
