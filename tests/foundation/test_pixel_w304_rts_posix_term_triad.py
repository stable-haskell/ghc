#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w304): PosixTerm/Termios/TTY/Rlimit/Priority/PathConfig parity.

Regression: getpriority/nice never cleared thread errno, so the FFM
capture (thread errno copied after the call) read a stale errno and a
legitimate -1 priority looked like an error; pathconf/fpathconf turned
the indeterminate -1 (errno 0) into a fabricated EINVAL; DeviceTty.isatty
answered EBADF for every fd > 2 (open /dev/null or pipe included).
Positive: isatty ENOTTY on open pipe//dev/null and EBADF on closed fds,
tcgetattr ENOTTY/EBADF, cfset/cfgetispeed baud round-trip (Darwin literal
rate, Linux encoded B9600), rlimit 16B cur@0/max@8 fills, live
priority/pathconf successes preserve errno.
Negative: bogus which/name/resource/baud fail closed with the kernel
errno; null/short spans refuse REFUSED before any downcall; no real
limit or priority is ever changed.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PosixTermW304Check.java"

LEGS = (
    "regression.isatty-devnull-enotty",
    "regression.priority-zero-thread-errno",
    "regression.pathconf-zero-thread-errno",
    "positive.isatty-pipe-enotty",
    "positive.tcgetattr-pipe-enotty",
    "positive.baud-roundtrip-b9600",
    "positive.getrlimit-fills-16b",
    "positive.getpriority-self",
    "positive.pathconf-dot",
    "negative.isatty-closed-ebadf",
    "negative.tcgetattr-closed-ebadf",
    "negative.getpriority-bad-which",
    "negative.setpriority-bad-which",
    "negative.pathconf-bogus-name",
    "negative.fpathconf-bad-fd",
    "negative.setrlimit-bad-resource-einval",
    "negative.getrlimit-null-refused",
    "negative.cfgetispeed-null-refused",
)


class W304PosixTermTriad(unittest.TestCase):
    def test_w304_check_legs(self):
        if not shutil.which("javac") or not RTS.is_dir():
            raise unittest.SkipTest("needs javac and built rts (make rts-build-fast)")
        classes = cached_javac([CHECK], classpath=[RTS])
        env = {
            k: v
            for k, v in os.environ.items()
            if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))
            and k != "GHCRTS"
        }
        out = subprocess.run(
            [
                shutil.which("java"),
                "--enable-native-access=ALL-UNNAMED",
                "-cp",
                f"{classes}:{RTS}",
                "ghcjvm.rts.PosixTermW304Check",
            ],
            capture_output=True,
            text=True,
            timeout=180,
            env=env,
        )
        self.assertEqual(out.returncode, 0, out.stdout[-1500:] + out.stderr[-500:])
        for leg in LEGS:
            self.assertIn(f"ok {leg}", out.stdout)
        self.assertNotIn("FAIL", out.stdout)

    def test_guards_present(self):
        prio = (SRC / "PosixPriorityOps.java").read_text(encoding="utf-8")
        conf = (SRC / "PosixPathConfigOps.java").read_text(encoding="utf-8")
        tty = (SRC / "DeviceTty.java").read_text(encoding="utf-8")
        for text in (prio, conf):
            self.assertIn("zeroThreadErrno", text)
            self.assertIn("__errno_location", text)
            self.assertIn("__error", text)
        # Priority: errno cleared before both ambiguous -1 legs.
        self.assertIn('zeroThreadErrno("getpriority")', prio)
        self.assertIn('zeroThreadErrno("nice")', prio)
        # PathConfig: cleared before both legs; no EINVAL placeholder.
        self.assertIn('zeroThreadErrno("pathconf")', conf)
        self.assertIn('zeroThreadErrno("fpathconf")', conf)
        self.assertNotIn("captured != 0 ? captured : DeviceErrno.EINVAL", conf)
        # DeviceTty: exact libc delegation when the native profile lives.
        self.assertIn("PosixFdOps.isNativeProfile()", tty)
        self.assertIn("PosixFdOps.isatty(fd)", tty)


if __name__ == "__main__":
    unittest.main()
