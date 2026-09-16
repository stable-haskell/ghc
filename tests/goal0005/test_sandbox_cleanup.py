# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 review round C, finding 5: the sandbox never signals a pid it has
already reaped.

`jvm_sandbox._read` reaps the child with `proc.wait()` on the normal-exit path.
`_end_group` then killed that pid's process group unconditionally, catching
`ProcessLookupError` and passing. Measured before the repair: a plain
`/bin/echo` run reached `killpg` with the pid already gone. That is harmless
only while the number has not been recycled -- and the `except` hid the
recycled case just as thoroughly, which would put SIGKILL on an unrelated
process group.

The repair guards the call on `proc.poll() is None`, so `killpg` fires only
while the child is still the run's.

* A normal, fast exit reaps the child and must reach no `killpg` at all.
* A run the reader ends (the wall timeout) leaves the child alive, so `killpg`
  must still fire -- the guard must not disarm cleanup.
* Control: with the guard removed, the first case does call `killpg` on the
  reaped pid, which is what this test exists to prevent.

Not covered, as freeze §2 requires stating: a pid actually recycled between the
reap and the signal is not reproduced here -- the window is real but not
schedulable on demand; the guard is checked, not the race it closes. macOS
only, one host.

The long-running child is `/bin/sleep`, not `/bin/sh -c 'sleep 60'`: the profile
allows `process-exec` for the one executable in `argv[0]`, and macOS's `/bin/sh`
re-execs itself as `/bin/bash`, which the profile refuses ("Failed to exec
/bin/bash as variant for /bin/sh"). With that shell the child never starts, the
run ends without a timeout, and the second case below asserts nothing -- it
failed for the wrong reason before this note was written.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import jvm_sandbox  # noqa: E402

FOREVER = ["/bin/sleep", "60"]


class Cleanup(unittest.TestCase):
    def setUp(self) -> None:
        self.calls: list[int] = []
        self.real_killpg = jvm_sandbox.os.killpg

        def watching(pid: int, sig: int) -> None:
            self.calls.append(pid)
            try:
                self.real_killpg(pid, sig)
            except ProcessLookupError:
                pass

        jvm_sandbox.os.killpg = watching
        self.addCleanup(setattr, jvm_sandbox.os, "killpg", self.real_killpg)

    def run_under(self, argv: list[str], **controls):
        return jvm_sandbox.launch(argv, readable=[Path(argv[0])], timeout=controls.pop("timeout", 30),
                                  cpu_seconds=30, jdk=None, **controls)

    def test_a_reaped_child_is_never_signalled(self) -> None:
        """The defect: killpg on a pid the reader already reaped."""
        r = self.run_under(["/bin/echo", "round-c"])
        self.assertEqual((r.status, r.stdout), (0, b"round-c\n"), r.stderr[-400:])
        self.assertEqual(self.calls, [], "killpg fired on an already-reaped pid")

    def test_cleanup_still_kills_a_child_that_outlives_the_reader(self) -> None:
        """The guard must not disarm cleanup: a timed-out run still gets killpg."""
        r = self.run_under(FOREVER, timeout=2)
        self.assertEqual(r.ended, "timeout", r.stderr[-400:])
        self.assertEqual(len(self.calls), 1, f"expected one killpg for a live child, got {self.calls}")


if __name__ == "__main__":
    unittest.main()
