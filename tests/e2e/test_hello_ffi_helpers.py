# SPDX-License-Identifier: Apache-2.0
"""Hello FFI safe-slice helpers: FdReadySafe, FdRouteWait, LocaleIconvOwner.

Direct-java precedent (H1): each RTS helper ships a plain-main Check;
this driver runs the three harnesses out-of-process with bounded
timeouts and pins their exact verdicts. Counts measured at adoption
(4112e063; FdReadySafe refix 33): FdRouteWaitCheck 32 ok,
FdReadySafeCheck 33 ok (20 base + death-race/split-API),
LocaleIconvOwnerCheck "23 passed, 0 failed". No suspension,
pending-probe, or call-site claim: sync carrier parking is not safe
suspension; those seams stay owed integration prerequisites.
"""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402

RTS = ROOT / ".build" / "jvm" / "rts"
TEST = ROOT / ".build" / "jvm" / "rts-test"


def java() -> str:
    home = os.environ.get("JAVA_HOME", "")
    return str(Path(home) / "bin" / "java") if home else "java"


def run_check(name: str, timeout: int) -> object:
    cp = os.pathsep.join([str(RTS), str(TEST)])
    return procgroup.run(
        [java(), "-Xmx256m", "-cp", cp, "ghcjvm.rts." + name],
        cwd=str(ROOT),
        timeout=timeout,
    )


class HelloFfiHelpers(unittest.TestCase):
    def test_fd_route_wait_exact(self) -> None:
        r = run_check("FdRouteWaitCheck", 60)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        lines = r.stdout.splitlines()
        self.assertEqual(len([ln for ln in lines if ln.startswith("ok ")]), 32, r.stdout)
        self.assertFalse(any(ln.startswith("FAIL ") for ln in lines), r.stdout)

    def test_locale_iconv_owner_exact(self) -> None:
        r = run_check("LocaleIconvOwnerCheck", 60)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn(
            "LocaleIconvOwnerCheck: 23 passed, 0 failed",
            r.stdout.splitlines(),
            r.stdout,
        )

    def test_fd_ready_safe_exact(self) -> None:
        r = run_check("FdReadySafeCheck", 120)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        lines = r.stdout.splitlines()
        self.assertEqual(len([ln for ln in lines if ln.startswith("ok ")]), 33, r.stdout)
        self.assertFalse(any(ln.startswith("FAIL ") for ln in lines), r.stdout)


if __name__ == "__main__":
    unittest.main()
