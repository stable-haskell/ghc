#!/usr/bin/env python3
"""Path regression for the host supervisor relocation (super80).

The frozen C supervisor moved unchanged from ``jvm/compiler/native/`` to
``tools/supervisor/native/`` so retiring the Java compiler cannot delete
it.  This guard fails closed if an active build or test path again
points at the old location.
"""

import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
NEW = REPO / "tools/supervisor/native"
OLD = REPO / "jvm/compiler/native"
TEST_SOURCES = [
    "clock_fail_refusal.c",
    "drain_eof_status.c",
    "exec_failure.c",
    "grandchild_containment.c",
    "kill_fail_refusal.c",
    "output_cap_refusal.c",
    "preready_kill.c",
    "reap_midclock.c",
    "reap_no_zombie.c",
    "setuid_refusal.c",
    "startup_timeout.c",
]


class SupervisorNativePathSuper80(unittest.TestCase):
    def test_regression_supervisor_lives_under_tools(self) -> None:
        self.assertTrue((NEW / "supervisor.c").is_file())
        self.assertTrue((NEW / "supervisor.h").is_file())
        self.assertFalse((OLD / "supervisor.c").exists())
        self.assertFalse((OLD / "supervisor.h").exists())

    def test_positive_full_test_tree_and_relative_includes(self) -> None:
        for name in TEST_SOURCES:
            path = NEW / "test" / name
            self.assertTrue(path.is_file(), name)
            text = path.read_text(encoding="utf-8")
            if '#include "../supervisor.h"' in text:
                self.assertTrue((NEW / "supervisor.h").is_file(), name)
        self.assertTrue((NEW / "test" / "proc_census.h").is_file())

    def test_positive_makefile_and_triad_use_new_path(self) -> None:
        makefile = (REPO / "Makefile").read_text(encoding="utf-8")
        self.assertIn("-I tools/supervisor/native", makefile)
        self.assertIn("tools/supervisor/native/supervisor.c", makefile)
        triad = (
            REPO / "tests/foundation/test_supervisor_posix_kill_group_triad.py"
        ).read_text(encoding="utf-8")
        self.assertIn('"tools/supervisor/native/supervisor.c"', triad)

    def test_negative_old_path_absent_from_active_code(self) -> None:
        makefile = (REPO / "Makefile").read_text(encoding="utf-8")
        self.assertNotIn("jvm/compiler/native", makefile)
        triad = (
            REPO / "tests/foundation/test_supervisor_posix_kill_group_triad.py"
        ).read_text(encoding="utf-8")
        self.assertNotIn("jvm/compiler/native", triad)


if __name__ == "__main__":
    unittest.main()
