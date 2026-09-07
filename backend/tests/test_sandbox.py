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

The sandbox profile is allow-default, then:

* deny ``network*``;
* deny file-read of well-known credential locations under the real
  home (``.aws``, ``.ssh``, ``.netrc``, ``.config/gh``);
* deny file-read of any extra subpath the test names (planted fake
  HOME, the outside marker).

File reads inside the work directory stay allowed. ``HOME`` is not
passed to the child; a test that plants a fake HOME sets it on that
invocation only. Other syscall families are a bound.

Uncovered (GOAL-0004-FREEZE.md §2):

* Launch itself does not sandbox. JDK 25 has no SecurityManager.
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


# Substrings, not suffixes. A suffix list is an enumeration wearing the
# costume of a rule: it passed GITLAB_TOKEN and CIRCLECI_TOKEN but admitted
# VAULT_SECRET_ID, because _SECRET_ID does not end in _SECRET. The credential
# is named by the word appearing anywhere, not by where the word sits.
_CREDENTIAL_WORDS = (
    "TOKEN", "SECRET", "PASSWORD", "PASSWD", "CREDENTIAL",
    "APIKEY", "PRIVATE", "SESSION", "COOKIE", "AUTH",
)


def _credential_shape(name: str) -> bool:
    """Credential-shaped names. Independent of _CHILD_ALLOW.

    Deliberately over-broad: a false positive costs one allowlist entry
    argued for in review, a false negative ships a credential to
    generated code. KEY is matched as a word so LC_CTYPE and MONKEY do
    not trip it, while API_KEY and AWS_ACCESS_KEY_ID do.
    """
    up = name.upper()
    if up == "SSH_AUTH_SOCK" or up.startswith("AWS_"):
        return True
    if any(w in up for w in _CREDENTIAL_WORDS):
        return True
    return "KEY" in up.split("_")


def _sandbox_profile(
    deny_subpaths: tuple[Path, ...] = (),
    deny_literals: tuple[Path, ...] = (),
) -> str:
    """Allow-default profile: network denied; credential files denied.

    File reads inside the work directory are not denied. HOME is not
    an input; callers pass extra subpaths for a planted fake HOME.
    """
    home = Path.home().resolve()
    lines = [
        "(version 1)",
        "(allow default)",
        "(deny network*)",
        f'(deny file-read* (subpath "{home / ".aws"}"))',
        f'(deny file-read* (subpath "{home / ".ssh"}"))',
        f'(deny file-read* (literal "{home / ".netrc"}"))',
        f'(deny file-read* (subpath "{home / ".config" / "gh"}"))',
    ]
    for p in deny_subpaths:
        lines.append(f'(deny file-read* (subpath "{p.resolve()}"))')
    for p in deny_literals:
        lines.append(f'(deny file-read* (literal "{p.resolve()}"))')
    return "\n".join(lines) + "\n"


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
        extras = [
            HERE / "plant" / "PlantEnvCensus.java",
            HERE / "plant" / "PlantHomeCred.java",
        ]
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             *[str(p) for p in extras]],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)
        cls.census = (
            cls.cp / "ghcjvm" / "plant" / "PlantEnvCensus.class"
        ).read_bytes()
        cls.homecred = (
            cls.cp / "ghcjvm" / "plant" / "PlantHomeCred.class"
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
            profile = _sandbox_profile(deny_literals=(self.marker,))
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
        profile = _sandbox_profile(deny_literals=(self.marker,))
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

    def test_allowlist_has_no_credential_shaped_names(self) -> None:
        """MEDIUM-C: allowlist growth is caught even if the name is never planted."""
        for name in _CHILD_ALLOW:
            self.assertFalse(
                _credential_shape(name),
                f"allowlist admits credential-shaped {name}",
            )

    def test_credential_shape_matches_a_word_anywhere_not_a_suffix(self) -> None:
        """A suffix list admitted VAULT_SECRET_ID; a word rule does not.

        These four were each found by adding them to _CHILD_ALLOW and
        watching the suite stay green. Does NOT cover: a credential whose
        name contains none of _CREDENTIAL_WORDS (say PGPASSFILE), or a
        non-English naming convention.
        """
        for name in ("VAULT_SECRET_ID", "SECRET_ID_V2", "MY_PRIVATE_PEM",
                     "AWS_ACCESS_KEY_ID"):
            self.assertTrue(_credential_shape(name), name)
        for name in ("LC_CTYPE", "MONKEY", "JAVA_HOME", "TZ"):
            self.assertFalse(_credential_shape(name), name)

    def test_credential_shape_names_tokens_and_not_PATH(self) -> None:
        """Positive control: the predicate is a shape, not an enumeration of plants."""
        for name in (
            "GITLAB_TOKEN",
            "OPENAI_API_KEY",
            "NPM_TOKEN",
            "ANTHROPIC_API_KEY",
            "AWS_SECRET_ACCESS_KEY",
            "SSH_AUTH_SOCK",
            "FOO_PASSWORD",
            "MY_SECRET",
        ):
            self.assertTrue(_credential_shape(name), name)
        for name in ("PATH", "HOME", "LANG"):
            self.assertFalse(_credential_shape(name), name)

    def test_sandboxed_probe_cannot_read_home_credentials(self) -> None:
        """MEDIUM-D: a planted file under a fake HOME is denied; work-dir reads succeed."""
        fake_home = Path(tempfile.mkdtemp(prefix="jvm-ac9-home-")).resolve()
        secret = fake_home / ".aws" / "credentials"
        secret.parent.mkdir(parents=True)
        secret.write_text("aws_secret_access_key=PLANTED", encoding="utf-8")
        inside = self.work / "inside.txt"
        inside.write_text("INSIDE", encoding="utf-8")
        dest = self.work / "homecred.class"
        dest.write_bytes(self.homecred)
        cmd = [
            JAVA, "-Xverify:all",
            "-Dghcjvm.probe.workfile=" + str(inside),
            "-cp", str(self.cp),
            "ghcjvm.runtime.Launch",
            "--bytes", str(dest),
            "--name", "ghcjvm.plant.PlantHomeCred",
            "--method", "run$s0",
        ]
        open_env = os.environ.copy()
        open_env["HOME"] = str(fake_home)
        r_open = subprocess.run(cmd, capture_output=True, text=True, env=open_env)
        self.assertEqual(r_open.returncode, 0, r_open.stderr + r_open.stdout)
        self.assertEqual(_field(r_open.stdout, "home-cred"), "read")
        self.assertEqual(_field(r_open.stdout, "workfile"), "read")

        env = _child_env()
        env["HOME"] = str(fake_home)
        profile = _sandbox_profile(
            deny_subpaths=(fake_home,),
            deny_literals=(self.marker,),
        )
        prof = self.work / "ac9-home.sb"
        prof.write_text(profile, encoding="utf-8")
        r = subprocess.run(
            [SANDBOX_EXEC, "-f", str(prof), *cmd],
            capture_output=True, text=True, env=env,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "home-cred"), "fail")
        self.assertEqual(_field(r.stdout, "workfile"), "read")


if __name__ == "__main__":
    unittest.main()
