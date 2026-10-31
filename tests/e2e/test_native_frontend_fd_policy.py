# SPDX-License-Identifier: Apache-2.0
"""Maintained OS boundary probe for the frontend-only /dev/fd read grant.

The staged frontend profile grants exactly one rule,
`(allow file-read-data (regex #"^/dev/fd/[0-9]+$"))`, so the pinned
clang-wrapper's process substitution can be read. The regex is a numeric
descriptor filter: it does NOT prove the descriptor is a pipe, it permits
read-data through inherited numeric descriptors. This probe pins the
practical boundary with six legs under real `sandbox-exec` children:

1. unsandboxed `: < /dev/null` succeeds (the open discriminator works when
   the open is allowed; `read x </dev/null` is NOT used because its EOF
   rc=1 is ambiguous);
2. the old profile (no fd line) refuses the process-substitution read
   with Operation not permitted;
3. the new profile allows the process-substitution read;
4. the new profile still refuses `: < /dev/null` (no /dev wholesale);
5. the new profile still refuses an owned private sentinel outside the
   granted roots (no unrelated-path reads);
6. the new profile still refuses writes to /dev/fd/1 (read-data only).

No universal sandbox proof and no network framework: network/exec/root
boundaries stay asserted by the exact-bytes product checks.
"""
from __future__ import annotations

import importlib.util
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DEMO_SPEC = importlib.util.spec_from_file_location(
    "source_to_jar_demo_for_frontend_fd_policy",
    ROOT / "tests/e2e/test_source_to_jar_demo.py",
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

PIPE_POLICY_SOURCE = (
    ROOT / "native-hs/boot-validator-sandbox/CompilerFrontendPipePolicy.hs"
)
SANDBOX_EXEC = Path("/usr/bin/sandbox-exec")
BASH = "/bin/bash"
ECHO = "/bin/echo"
CHILD_TIMEOUT = 30
NOT_PERMITTED = b"Operation not permitted"

# Independent test-local literal: the production helper must not self-approve.
FD_RULE = '(allow file-read-data (regex #"^/dev/fd/[0-9]+$"))'

BASELINE = [
    "(version 1)",
    "(deny default)",
    "(deny network*)",
    "(allow sysctl-read)",
    '(deny sysctl-read (sysctl-name-prefix "kern.proc"))',
    "(allow mach*)",
    "(allow file-read-metadata)",
    '(allow file-read* (literal "/"))',
    '(allow file-read* (subpath "/System/Library/CoreServices"))',
    '(allow file-read* (subpath "/bin"))',
    '(allow file-read* (subpath "/usr/lib"))',
    '(allow file-read* (subpath "/usr/share"))',
    '(allow process-exec (literal "/bin/bash"))',
    '(allow process-exec (literal "/bin/echo"))',
    "(allow process-fork)",
]

SUBST_COMMAND = (
    "read line < <(/bin/echo hello-response); " 'printf "%s\\n" "$line"'
)
DEVNULL_OPEN = ": < /dev/null"
FD_WRITE = "echo hi > /dev/fd/1"
SENTINEL_BYTES = b"sentinel-outside-granted-roots\n"


def _env(home: Path, tmp: Path) -> dict[str, str]:
    return {
        "PATH": "/usr/bin:/bin",
        "HOME": str(home),
        "TMPDIR": str(tmp),
        "LANG": "C",
        "LC_ALL": "C",
    }


class NativeFrontendFdPolicy(unittest.TestCase):
    def test_fd_grant_boundaries(self) -> None:
        if sys.platform != "darwin" or not SANDBOX_EXEC.is_file():
            self.skipTest("the fixed sandbox-exec profile requires macOS")
        for tool in (BASH, ECHO):
            if not Path(tool).is_file():
                self.skipTest(f"missing fixed tool: {tool}")
        source = PIPE_POLICY_SOURCE.read_text(encoding="utf-8")
        # The .hs source carries the Haskell-escaped form; the profile
        # built below uses the raw rule verbatim.
        self.assertIn(FD_RULE.replace('"', '\\"'), source,
                      "product fd helper diverged")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "native-frontend-fd-policy-")
        home, tmp = work / "home", work / "tmp"
        for directory in (home, tmp):
            directory.mkdir(mode=0o700)
        env = _env(home, tmp)
        old_profile = work / "old.sb"
        old_profile.write_text("\n".join(BASELINE) + "\n", encoding="utf-8")
        new_profile = work / "new.sb"
        new_profile.write_text("\n".join(BASELINE + [FD_RULE]) + "\n", encoding="utf-8")
        for profile in (old_profile, new_profile):
            profile.chmod(0o400)
        sentinel = work / "sentinel.txt"
        sentinel.write_bytes(SENTINEL_BYTES)
        sentinel.chmod(0o400)

        def run(name: str, argv: list[str]) -> object:
            return demo.run_child(self, logdir, name, argv, work,
                                  CHILD_TIMEOUT, env)

        control = run("control-devnull-open", [BASH, "-c", DEVNULL_OPEN])
        self.assertEqual(control.returncode, 0, control.stderr[-2000:])
        self.assertEqual(control.stdout, b"",
                         "the open discriminator must stay silent")

        refused = run("old-profile-subst-refused",
                      [str(SANDBOX_EXEC), "-f", str(old_profile),
                       BASH, "-c", SUBST_COMMAND])
        self.assertIn(NOT_PERMITTED, refused.stderr,
                      "old profile must refuse the fd read loudly")
        self.assertNotEqual(refused.stdout, b"hello-response\n",
                            "old profile must not leak the fd bytes")

        allowed = run("new-profile-subst-allowed",
                      [str(SANDBOX_EXEC), "-f", str(new_profile),
                       BASH, "-c", SUBST_COMMAND])
        self.assertEqual(allowed.returncode, 0, allowed.stderr[-2000:])
        self.assertEqual(allowed.stdout, b"hello-response\n")

        devnull = run("new-profile-devnull-refused",
                      [str(SANDBOX_EXEC), "-f", str(new_profile),
                       BASH, "-c", DEVNULL_OPEN])
        self.assertNotEqual(devnull.returncode, 0,
                            "the fd grant must not open /dev wholesale")
        self.assertIn(NOT_PERMITTED, devnull.stderr)

        outside = run("new-profile-sentinel-refused",
                      [str(SANDBOX_EXEC), "-f", str(new_profile),
                       BASH, "-c", f"read x < {sentinel}"])
        self.assertNotEqual(outside.returncode, 0,
                            "unrelated outside-root reads stay denied")
        self.assertIn(NOT_PERMITTED, outside.stderr)
        self.assertEqual(outside.stdout, b"",
                         "the sentinel bytes must not leak")

        write = run("new-profile-fd-write-refused",
                    [str(SANDBOX_EXEC), "-f", str(new_profile),
                     BASH, "-c", FD_WRITE])
        self.assertNotEqual(write.returncode, 0,
                            "read-data must not grant fd writes")


if __name__ == "__main__":
    unittest.main()
