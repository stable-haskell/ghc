# SPDX-License-Identifier: Apache-2.0
"""Small macOS sandbox controls for the maintained no-Python fixture.

This diagnostic uses only trusted `/usr/bin/true` and `/usr/bin/sandbox-exec`
children. It does not compile Haskell or run the installed compiler. The
parent profile is the exact admitted profile from the earlier native-only
attempt; a single literal `true` allowance lets these controls isolate nested
profile application. It records every derived profile, command, hash and raw
child stream under an owned temporary directory in `/private/tmp`.

Observed on the pinned host: reapplying the exact same policy succeeds even
when its file has a different path. A child profile with one additional deny
fails in `sandbox_apply` with EPERM. This distinguishes a policy-content
constraint from a blanket ban on nested sandboxing; it is not a compiler or
no-Python qualification result.
"""
from __future__ import annotations

import hashlib
import json
import os
import signal
import subprocess
import tempfile
import time
import unittest
from pathlib import Path

PARENT_PROFILE = Path(
    "/private/tmp/jvm-ghc-0029-admitted/compiler-native-only-no-python-parent-v2.sb")
PARENT_SHA256 = "a0dd040420da7419c5e4a6f58bcf08239ed02723b4328c7b1525bee825c1f8d8"
SANDBOX_EXEC = Path("/usr/bin/sandbox-exec")
TRUE = Path("/usr/bin/true")
PYTHON_EXEC = "/nix/store/5pfmiyh5lgmrmpw97xvhkrayazl79l2z-python3-3.12.14/bin/python3.12"
PYTHON_ROOT = "/nix/store/5pfmiyh5lgmrmpw97xvhkrayazl79l2z-python3-3.12.14"
CPU_SECONDS = 5
WALL_SECONDS = 5
OUTPUT_LIMIT = 64 * 1024


def _sha(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _run(profile: Path, nested_profile: Path | None, label: str) -> dict:
    command = [str(SANDBOX_EXEC), "-f", str(profile)]
    if nested_profile is None:
        command.append(str(TRUE))
    else:
        command.extend([str(SANDBOX_EXEC), "-f", str(nested_profile), str(TRUE)])
    argv = ["/bin/sh", "-c", 'ulimit -t "$1" || exit 125; shift; exec "$@"',
            "nested-sandbox-cpu-limit", str(CPU_SECONDS), *command]
    start = time.monotonic()
    proc = subprocess.Popen(argv, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                            start_new_session=True)
    try:
        stdout, stderr = proc.communicate(timeout=WALL_SECONDS)
        status = proc.returncode
        timed_out = False
    except subprocess.TimeoutExpired:
        os.killpg(proc.pid, signal.SIGKILL)
        stdout, stderr = proc.communicate()
        status = 124
        timed_out = True
    elapsed = time.monotonic() - start
    try:
        os.killpg(proc.pid, 0)
        group_gone = False
    except ProcessLookupError:
        group_gone = True
    except PermissionError:
        group_gone = False
    if len(stdout) > OUTPUT_LIMIT or len(stderr) > OUTPUT_LIMIT:
        raise AssertionError(f"{label} exceeded {OUTPUT_LIMIT} bytes of captured output")
    return {
        "label": label,
        "argv": argv,
        "returncode": status,
        "timed_out": timed_out,
        "process_group_gone": group_gone,
        "wall_seconds": elapsed,
        "stdout": stdout,
        "stderr": stderr,
        "stdout_sha256": hashlib.sha256(stdout).hexdigest(),
        "stderr_sha256": hashlib.sha256(stderr).hexdigest(),
    }


class NativeNestedSandboxControls(unittest.TestCase):
    maxDiff = 4096

    def test_identical_nested_policy_passes_but_changed_policy_is_refused(self) -> None:
        if not PARENT_PROFILE.is_file():
            self.skipTest(f"pinned local parent profile is unavailable: {PARENT_PROFILE}")
        self.assertEqual(_sha(PARENT_PROFILE), PARENT_SHA256,
                         "local parent profile differs from the recorded no-Python trial")
        self.assertTrue(SANDBOX_EXEC.is_file() and os.access(SANDBOX_EXEC, os.X_OK))
        self.assertTrue(TRUE.is_file() and os.access(TRUE, os.X_OK))
        python_executable = Path(PYTHON_EXEC)
        self.assertTrue(python_executable.is_file(), "recorded Python executable is unavailable")

        root = Path(tempfile.mkdtemp(prefix="native-nested-sandbox-controls-",
                                     dir="/private/tmp"))
        root.chmod(0o700)
        base = PARENT_PROFILE.read_text(encoding="utf-8")
        parent = root / "parent.sb"
        parent.write_text(base + f'(allow process-exec (literal "{TRUE}"))\n',
                          encoding="utf-8")
        parent_copy = root / "same-policy-different-path.sb"
        parent_copy.write_bytes(parent.read_bytes())
        changed_child = root / "one-extra-deny.sb"
        changed_child.write_text(
            parent.read_text(encoding="utf-8")
            + '(deny process-exec (literal "/usr/bin/env"))\n', encoding="utf-8")
        no_python_parent = root / "python-denied-parent.sb"
        no_python_parent.write_text(
            parent.read_text(encoding="utf-8")
            + f'(deny process-exec (literal "{PYTHON_EXEC}"))\n'
            + f'(deny file-read* (subpath "{PYTHON_ROOT}"))\n', encoding="utf-8")
        child_stage = root / "python-denied-stage-like.sb"
        child_stage.write_text(
            '(version 1)\n(deny default)\n(deny network*)\n'
            '(allow sysctl-read)\n(allow mach*)\n(allow file-read-metadata)\n'
            '(allow file-read* (literal "/"))\n'
            '(allow file-read* (subpath "/usr/lib"))\n'
            '(allow file-read* (subpath "/System/Library"))\n'
            f'(deny process-exec (literal "{PYTHON_EXEC}"))\n'
            f'(deny file-read* (subpath "{PYTHON_ROOT}"))\n'
            f'(allow process-exec (literal "{TRUE}"))\n', encoding="utf-8")

        cases = (
            ("parent-direct", parent, None, 0),
            ("nested-same-path", parent, parent, 0),
            ("nested-same-bytes-different-path", parent, parent_copy, 0),
            ("nested-one-extra-deny", parent, changed_child, 71),
            ("python-denied-parent-same-policy", no_python_parent, no_python_parent, 0),
            ("python-denied-parent-stage-like-child", no_python_parent, child_stage, 71),
        )
        results = []
        for label, outer, inner, expected in cases:
            result = _run(outer, inner, label)
            result["outer_profile"] = str(outer)
            result["inner_profile"] = str(inner) if inner is not None else None
            result["expected_returncode"] = expected
            (root / f"{label}.stdout.bin").write_bytes(result.pop("stdout"))
            stderr = result.pop("stderr")
            (root / f"{label}.stderr.bin").write_bytes(stderr)
            result["stderr_text"] = stderr.decode("utf-8", errors="replace")
            results.append(result)

        profile_hashes = {path.name: _sha(path) for path in root.glob("*.sb")}
        bindings = {
            "source_parent": str(PARENT_PROFILE),
            "source_parent_sha256": PARENT_SHA256,
            "sandbox_exec": str(SANDBOX_EXEC),
            "sandbox_exec_sha256": _sha(SANDBOX_EXEC),
            "trusted_true": str(TRUE),
            "trusted_true_sha256": _sha(TRUE),
            "python_executable": str(python_executable),
            "python_executable_sha256": _sha(python_executable),
            "test_module": str(Path(__file__).resolve(strict=True)),
            "test_module_sha256": _sha(Path(__file__).resolve(strict=True)),
            "cpu_seconds_per_child": CPU_SECONDS,
            "wall_seconds_per_child": WALL_SECONDS,
            "capture_limit_bytes_per_stream": OUTPUT_LIMIT,
            "profiles": profile_hashes,
            "results": results,
        }
        (root / "bindings-and-results.json").write_text(
            json.dumps(bindings, indent=2, sort_keys=True) + "\n", encoding="utf-8")

        by_name = {result["label"]: result for result in results}
        for label in ("parent-direct", "nested-same-path",
                      "nested-same-bytes-different-path",
                      "python-denied-parent-same-policy"):
            self.assertEqual(by_name[label]["returncode"], 0, label)
            self.assertFalse(by_name[label]["timed_out"], label)
            self.assertTrue(by_name[label]["process_group_gone"], label)
            self.assertEqual(by_name[label]["stderr_text"], "", label)
        for label in ("nested-one-extra-deny", "python-denied-parent-stage-like-child"):
            self.assertEqual(by_name[label]["returncode"], 71, label)
            self.assertFalse(by_name[label]["timed_out"], label)
            self.assertTrue(by_name[label]["process_group_gone"], label)
            self.assertIn("sandbox_apply: Operation not permitted",
                          by_name[label]["stderr_text"], label)
        self.assertTrue(all(result["wall_seconds"] <= WALL_SECONDS for result in results))
        print(f"nested sandbox profile controls retained at {root}", flush=True)


if __name__ == "__main__":
    unittest.main()
