#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded macOS regression for the boot-validator read-only boundary."""
from __future__ import annotations

import errno
import hashlib
import json
import os
import signal
import socket
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

try:
    import resource
except ImportError:  # pragma: no cover - unsupported platforms skip the OS test
    resource = None

ROOT = Path(__file__).resolve().parents[2]
POLICY_SOURCE = ROOT / "native-hs/boot-validator-sandbox/BootValidatorSandbox.hs"
POLICY = "(version 1)\n(allow default)\n(deny network*)\n(deny file-write*)\n"
SANDBOX_EXEC = "/usr/bin/sandbox-exec"
OPERATIONS = {
    "chmod_then_write",
    "directory_mode",
    "unlink",
    "rename_over",
    "symlink_alias_write",
    "hardlink_alias_write",
    "dotdot_alias_write",
    "cwd_relative_write",
    "flags",
}

CHILD = r'''
import json, os, resource, stat, sys
from pathlib import Path

root = Path(sys.argv[1])
mode = sys.argv[2]
stage = root / "stage"
snap = stage / "doc.json"
scratch = root / "scratch"
if mode == "control":
    os.chmod(snap, 0o600)
    snap.write_bytes(b"control-write\n")
    print(json.dumps({"write_succeeded": snap.read_bytes() == b"control-write\n"}))
    raise SystemExit(0)

def write(path):
    with open(path, "wb") as handle:
        handle.write(b"changed\n")

ops = [
    ("chmod_then_write", lambda: (os.chmod(snap, 0o600), write(snap))),
    ("directory_mode", lambda: os.chmod(stage, 0o500)),
    ("unlink", lambda: os.unlink(snap)),
    ("rename_over", lambda: os.replace(scratch / "replacement.json", snap)),
    ("symlink_alias_write", lambda: write(scratch / "symlink.json")),
    ("hardlink_alias_write", lambda: write(scratch / "hardlink.json")),
    ("dotdot_alias_write", lambda: write(scratch / ".." / "stage" / "doc.json")),
    ("cwd_relative_write", lambda: write(Path("stage/doc.json"))),
    ("flags", lambda: os.chflags(snap, stat.UF_NODUMP)),
]
attempts = []
for name, operation in ops:
    try:
        operation()
        attempts.append({"name": name, "denied": False})
    except OSError as error:
        attempts.append({"name": name, "denied": True, "errno": error.errno})
print(json.dumps({"attempts": attempts, "read": snap.read_text()}))
'''


def _child_limits() -> None:
    assert resource is not None
    resource.setrlimit(resource.RLIMIT_CPU, (3, 3))
    resource.setrlimit(resource.RLIMIT_FSIZE, (256 * 1024, 256 * 1024))
    resource.setrlimit(resource.RLIMIT_NOFILE, (64, 64))


def _run_child(
    argv: list[str], cwd: Path, home: Path, *, text: bool = True
) -> subprocess.CompletedProcess[str] | subprocess.CompletedProcess[bytes]:
    env = {"PATH": "/usr/bin:/bin", "HOME": str(home), "TMPDIR": str(home), "LANG": "C"}
    child = subprocess.Popen(
        argv,
        cwd=cwd,
        env=env,
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=text,
        start_new_session=True,
        preexec_fn=_child_limits,
    )
    try:
        stdout, stderr = child.communicate(timeout=8)
    except subprocess.TimeoutExpired:
        os.killpg(child.pid, signal.SIGKILL)
        stdout, stderr = child.communicate()
        raise AssertionError(f"owned child exceeded 8s; stderr={stderr[:1000]!r}")
    return subprocess.CompletedProcess(argv, child.returncode, stdout, stderr)


class BootValidatorReadOnlySandboxTests(unittest.TestCase):
    def test_fixed_policy_matches_module_source(self) -> None:
        source = POLICY_SOURCE.read_text(encoding="utf-8")
        declaration = (
            'validatorReadOnlyPolicy = unlines\n'
            '  [ "(version 1)"\n'
            '  , "(allow default)"\n'
            '  , "(deny network*)"\n'
            '  , "(deny file-write*)"\n'
            '  ]'
        )
        self.assertIn(declaration, source)
        self.assertEqual(POLICY.encode("ascii"),
                         b"(version 1)\n(allow default)\n(deny network*)\n(deny file-write*)\n")

    @unittest.skipUnless(sys.platform == "darwin", "sandbox-exec policy regression is macOS-specific")
    def test_owner_mode_bypass_is_blocked_for_nine_write_paths(self) -> None:
        if not Path(SANDBOX_EXEC).is_file():
            self.skipTest("macOS sandbox-exec is unavailable")
        self.assertTrue(hasattr(os, "chflags"), "macOS chflags support is required for the flags control")
        with tempfile.TemporaryDirectory(prefix="boot-validator-readonly-") as name:
            root = Path(name)
            stage = root / "stage"
            scratch = root / "scratch"
            stage.mkdir(mode=0o700)
            scratch.mkdir(mode=0o700)
            document = stage / "doc.json"
            replacement = scratch / "replacement.json"
            symlink = scratch / "symlink.json"
            hardlink = scratch / "hardlink.json"
            control = root / "control.py"
            profile = root / "read-only.sb"
            baseline = b'{"bound":true}\n'
            document.write_bytes(baseline)
            replacement.write_bytes(b"replacement\n")
            symlink.symlink_to(document)
            os.link(document, hardlink)
            control.write_text(CHILD, encoding="utf-8")
            control.chmod(0o400)
            profile.write_text(POLICY, encoding="ascii")
            profile.chmod(0o400)

            try:
                # Demonstrate that owner mode bits alone do not provide the
                # property: the same owner can chmod and write outside sandbox.
                document.chmod(0o400)
                outside = _run_child([sys.executable, "-B", str(control), str(root), "control"], root, root)
                self.assertEqual(outside.returncode, 0, outside.stderr)
                self.assertEqual(json.loads(outside.stdout), {"write_succeeded": True})

                # Restore the exact intended read-only input before the
                # sandboxed child; the parent owns every path it later cleans.
                document.write_bytes(baseline)
                document.chmod(0o400)
                replacement.write_bytes(b"replacement\n")
                stage.chmod(0o700)
                scratch.chmod(0o700)
                before = {
                    str(path.relative_to(root)): (path.read_bytes(), path.stat().st_mode & 0o777)
                    for path in (document, replacement, hardlink)
                }
                before["stage"] = (b"", stage.stat().st_mode & 0o777)
                before["scratch"] = (b"", scratch.stat().st_mode & 0o777)

                inside = _run_child(
                    [SANDBOX_EXEC, "-f", str(profile), sys.executable, "-B", str(control), str(root), "sandbox"],
                    root,
                    root,
                )
                self.assertEqual(inside.returncode, 0, inside.stderr)
                result = json.loads(inside.stdout)
                attempts = result["attempts"]
                expected_order = [
                    "chmod_then_write", "directory_mode", "unlink", "rename_over",
                    "symlink_alias_write", "hardlink_alias_write", "dotdot_alias_write",
                    "cwd_relative_write", "flags",
                ]
                self.assertEqual([item["name"] for item in attempts], expected_order)
                self.assertEqual({item["name"] for item in attempts}, OPERATIONS)
                self.assertTrue(all(item["denied"] for item in attempts), attempts)
                self.assertEqual(result["read"], baseline.decode("ascii"))

                after = {
                    str(path.relative_to(root)): (path.read_bytes(), path.stat().st_mode & 0o777)
                    for path in (document, replacement, hardlink)
                }
                after["stage"] = (b"", stage.stat().st_mode & 0o777)
                after["scratch"] = (b"", scratch.stat().st_mode & 0o777)
                self.assertEqual(after, before)
                self.assertTrue(symlink.is_symlink())
                self.assertFalse((stage / "replacement.json").exists())
            finally:
                # Restore only this test's owned paths so TemporaryDirectory
                # can remove them even if a regression unexpectedly changed
                # file modes or flags.
                for path in (document, hardlink):
                    if path.exists() and hasattr(os, "chflags"):
                        os.chflags(path, 0)
                    if path.exists():
                        path.chmod(0o600)
                if stage.exists():
                    stage.chmod(0o700)
                if scratch.exists():
                    scratch.chmod(0o700)

    @unittest.skipUnless(sys.platform == "darwin", "nested sandbox-exec regression is macOS-specific")
    def test_outer_deny_default_must_allow_nested_sandbox_exec(self) -> None:
        if not all(Path(path).is_file() for path in (SANDBOX_EXEC, "/usr/bin/env", "/bin/cat")):
            self.skipTest("macOS sandbox-exec/env/cat is unavailable")
        with tempfile.TemporaryDirectory(prefix="boot-validator-nested-readonly-") as name:
            root = Path(name)
            document = root / "doc.json"
            inner_profile = root / "read-only.sb"
            denied_outer = root / "outer-denied.sb"
            allowed_outer = root / "outer-allowed.sb"
            baseline = b'{"nested":true}\n'
            document.write_bytes(baseline)
            document.chmod(0o400)
            inner_profile.write_text(POLICY, encoding="ascii")
            inner_profile.chmod(0o400)

            # Both outer policies are deny-default. The positive policy adds
            # exactly the literal sandbox-exec permission needed between env
            # and the existing read-only policy.
            base_rules = [
                "(version 1)",
                "(deny default)",
                "(allow file-read*)",
                '(allow process-exec (literal "/usr/bin/env"))',
                '(allow process-exec (literal "/bin/cat"))',
            ]
            denied_rules = list(base_rules)
            allowed_rules = base_rules + [
                f'(allow process-exec (literal "{SANDBOX_EXEC}"))'
            ]
            denied_outer.write_text("\n".join(denied_rules) + "\n", encoding="ascii")
            allowed_outer.write_text("\n".join(allowed_rules) + "\n", encoding="ascii")
            denied_outer.chmod(0o400)
            allowed_outer.chmod(0o400)
            self.assertEqual(allowed_rules[:-1], denied_rules)

            nested_argv = [
                "/usr/bin/env", "-i", "PATH=/usr/bin:/bin", "LANG=C",
                SANDBOX_EXEC, "-f", str(inner_profile),
                "/bin/cat", str(document),
            ]
            denied = _run_child(
                [SANDBOX_EXEC, "-f", str(denied_outer), *nested_argv], root, root
            )
            self.assertNotEqual(denied.returncode, 0, denied.stderr)
            self.assertEqual(denied.stdout, "")
            self.assertEqual(document.read_bytes(), baseline)

            allowed = _run_child(
                [SANDBOX_EXEC, "-f", str(allowed_outer), *nested_argv], root, root
            )
            self.assertEqual(allowed.returncode, 0, allowed.stderr)
            self.assertEqual(allowed.stdout.encode("ascii"), baseline)
            self.assertEqual(document.read_bytes(), baseline)

    @unittest.skipUnless(sys.platform == "darwin", "sandbox-exec version probe is macOS-specific")
    def test_flat_fixed_policy_runs_bound_installed_validator_version(self) -> None:
        if not Path(SANDBOX_EXEC).is_file():
            self.skipTest("macOS sandbox-exec is unavailable")
        cli_raw = os.environ.get("GHC_JVM_DEMO_CMD", "")
        if not cli_raw:
            self.skipTest("NOT ACCEPTANCE: set GHC_JVM_DEMO_CMD to the bound installed CLI")

        cli = Path(cli_raw)
        if (not cli.is_absolute() or cli.resolve(strict=True) != cli
                or not cli.is_file() or not os.access(cli, os.X_OK)
                or cli.parent.name != "bin"):
            self.fail("GHC_JVM_DEMO_CMD must be a resolved executable in the install prefix bin directory")
        prefix = cli.parent.parent
        libexec = prefix / "libexec" / "ghc-jvm"
        jdk_record = libexec / "jdk-home.txt"
        record_bytes = jdk_record.read_bytes()
        try:
            record_text = record_bytes.decode("utf-8", errors="strict")
        except UnicodeDecodeError as exc:
            self.fail(f"installed JDK record is not UTF-8: {exc}")
        if not record_text.endswith("\n") or record_text.count("\n") != 1:
            self.fail("installed JDK record must contain exactly one LF-terminated path")
        jdk_home = Path(record_text[:-1])
        java_alias = jdk_home / "bin" / "java"
        if not jdk_home.is_absolute() or jdk_home.resolve(strict=True) != jdk_home:
            self.fail("installed JDK record must bind a canonical absolute JDK package root")

        jars = [
            ("compiler", libexec / "jvm" / "ghc-jvm-compiler.jar"),
            ("rts", libexec / "jvm" / "ghc-jvm-rts.jar"),
            ("bcprov", libexec / "deps" / "bcprov-jdk18on-1.83.jar"),
            ("validator", libexec / "jvm" / "ghc-jvm-validator.jar"),
        ]

        def digest(path: Path) -> str:
            if path.is_symlink() or not path.is_file() or path.stat().st_size > 512 * 1024 * 1024:
                raise ValueError(f"expected a bounded regular installed file: {path}")
            value = hashlib.sha256()
            with path.open("rb") as stream:
                while block := stream.read(64 * 1024):
                    value.update(block)
            return value.hexdigest()

        try:
            java_target = java_alias.resolve(strict=True)
            if (not java_target.is_relative_to(jdk_home) or not java_target.is_file()
                    or not os.access(java_target, os.X_OK)):
                self.fail("installed Java target must be executable inside the recorded JDK root")
            java_sha = digest(java_target)
            cli_sha = digest(cli)
            jar_bindings = [(role, path, digest(path)) for role, path in jars]
        except (OSError, ValueError) as exc:
            self.fail(f"installed Java/classpath binding is incomplete: {exc}")
        classpath = os.pathsep.join(str(path) for _, path, _ in jar_bindings)
        expected_line = (
            "ghcjvm-validator-cli 1.0.0 contract "
            "schema=jstg-v2.schema.json@"
            "28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11 "
            "engine=ghcjvm.validator/1.0.0\n"
        ).encode("ascii")
        source = POLICY_SOURCE.read_text(encoding="utf-8")
        declaration = (
            'validatorReadOnlyPolicy = unlines\n'
            '  [ "(version 1)"\n'
            '  , "(allow default)"\n'
            '  , "(deny network*)"\n'
            '  , "(deny file-write*)"\n'
            '  ]'
        )
        self.assertIn(declaration, source)

        with tempfile.TemporaryDirectory(prefix="boot-validator-flat-version-") as name:
            root = Path(name).resolve()
            policy = root / "read-only.sb"
            policy_bytes = POLICY.encode("ascii")
            policy.write_bytes(policy_bytes)
            policy.chmod(0o400)
            policy_sha = hashlib.sha256(policy_bytes).hexdigest()
            java_argv = [str(java_target), "-Xmx2g", "-cp", classpath,
                         "ghcjvm.compiler.driver.ValidatorCli", "--version"]
            argv = [
                "/usr/bin/env", "-i", "PATH=/usr/bin:/bin", f"HOME={root}",
                f"TMPDIR={root}", "LANG=C", "LC_ALL=C", SANDBOX_EXEC,
                "-f", str(policy), *java_argv,
            ]
            # Emit the exact caller-bound inputs so an admitted focused run
            # retains its tool, classpath, policy, and argv identities.
            print("BOOT_VALIDATOR_FLAT_VERSION_INPUTS=" + json.dumps({
                "installed_cli": str(cli),
                "installed_cli_sha256": cli_sha,
                "prefix": str(prefix),
                "jdk_record": {"path": str(jdk_record),
                               "sha256": hashlib.sha256(record_bytes).hexdigest()},
                "jdk_home": str(jdk_home),
                "java_alias": str(java_alias),
                "java": {"path": str(java_target), "sha256": java_sha},
                "classpath": [{"role": role, "path": str(path), "sha256": sha}
                              for role, path, sha in jar_bindings],
                "policy": {"path": str(policy), "contents": POLICY,
                           "sha256": policy_sha},
                "argv": argv,
                "cpu_seconds": 3,
                "wall_seconds": 8,
                "clean_environment": ["HOME", "LANG", "LC_ALL", "PATH", "TMPDIR"],
                "binding_hashes_are_identity_records_not_authentication_proofs": True,
            }, sort_keys=True), flush=True)
            result = _run_child(argv, root, root, text=False)
            print("BOOT_VALIDATOR_FLAT_VERSION_RESULT=" + json.dumps({
                "returncode": result.returncode,
                "stdout_hex": result.stdout.hex(),
                "stderr_hex": result.stderr.hex(),
            }, sort_keys=True), flush=True)
            post_record = jdk_record.read_bytes()
            post_cli_sha = digest(cli)
            post_java_target = java_alias.resolve(strict=True)
            post_java_sha = digest(post_java_target)
            post_jars = [(role, path, digest(path)) for role, path, _ in jar_bindings]
            post_policy = policy.read_bytes()
            print("BOOT_VALIDATOR_FLAT_VERSION_POST_BINDINGS=" + json.dumps({
                "jdk_record_sha256": hashlib.sha256(post_record).hexdigest(),
                "installed_cli_sha256": post_cli_sha,
                "java_target": str(post_java_target),
                "java_sha256": post_java_sha,
                "classpath": [{"role": role, "path": str(path), "sha256": sha}
                              for role, path, sha in post_jars],
                "policy_sha256": hashlib.sha256(post_policy).hexdigest(),
            }, sort_keys=True), flush=True)
            self.assertEqual(post_record, record_bytes, "installed JDK record changed during launch")
            self.assertEqual(post_cli_sha, cli_sha, "installed CLI changed during launch")
            self.assertEqual(post_java_target, java_target, "JDK Java alias target changed during launch")
            self.assertEqual(post_java_sha, java_sha, "JDK Java target changed during launch")
            self.assertEqual(post_jars, jar_bindings, "installed classpath changed during launch")
            self.assertEqual(post_policy, policy_bytes, "fixed policy changed during launch")
            self.assertEqual(result.returncode, 0, result.stderr[-2000:])
            self.assertEqual(result.stderr, b"")
            self.assertEqual(result.stdout, expected_line)

    @unittest.skipUnless(sys.platform == "darwin", "sandbox-exec network policy is macOS-specific")
    def test_fixed_policy_denies_owned_loopback_connect(self) -> None:
        if not Path(SANDBOX_EXEC).is_file():
            self.skipTest("macOS sandbox-exec is unavailable")
        with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as listener:
            listener.bind(("127.0.0.1", 0))
            listener.listen(1)
            listener.settimeout(2)
            port = listener.getsockname()[1]
            # Prove this owned loopback endpoint accepts a normal local
            # connection before asking the sandbox to deny the same address.
            with socket.create_connection(("127.0.0.1", port), timeout=2):
                accepted, _ = listener.accept()
                accepted.close()
            with tempfile.TemporaryDirectory(prefix="boot-validator-loopback-policy-") as name:
                root = Path(name).resolve()
                policy = root / "read-only.sb"
                policy.write_bytes(POLICY.encode("ascii"))
                policy.chmod(0o400)
                attempt = (
                    "import socket,sys\n"
                    "s=None\n"
                    "try:\n"
                    " s=socket.socket(); s.settimeout(1); "
                    "s.connect(('127.0.0.1',int(sys.argv[1])))\n"
                    "except OSError as e:\n"
                    " print('DENIED:'+str(e.errno))\n"
                    "else:\n"
                    " print('CONNECTED')\n"
                    "finally:\n"
                    " if s is not None: s.close()\n"
                )
                argv = [
                    "/usr/bin/env", "-i", "PATH=/usr/bin:/bin", f"HOME={root}",
                    f"TMPDIR={root}", "LANG=C", "LC_ALL=C", SANDBOX_EXEC,
                    "-f", str(policy), sys.executable, "-B", "-c", attempt, str(port),
                ]
                result = _run_child(argv, root, root, text=False)
                self.assertEqual(result.returncode, 0, result.stderr[-2000:])
                expected_denials = (
                    f"DENIED:{errno.EPERM}\n".encode("ascii"),
                    f"DENIED:{errno.EACCES}\n".encode("ascii"),
                )
                self.assertIn(result.stdout, expected_denials)
                self.assertEqual(result.stderr, b"")


if __name__ == "__main__":
    unittest.main()
