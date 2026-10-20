#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded macOS regression for the boot-validator read-only boundary."""
from __future__ import annotations

import json
import os
import signal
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


def _run_child(argv: list[str], cwd: Path, home: Path) -> subprocess.CompletedProcess[str]:
    env = {"PATH": "/usr/bin:/bin", "HOME": str(home), "TMPDIR": str(home), "LANG": "C"}
    child = subprocess.Popen(
        argv,
        cwd=cwd,
        env=env,
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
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


if __name__ == "__main__":
    unittest.main()
