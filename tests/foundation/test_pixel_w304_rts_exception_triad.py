#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for W304 RTS exception unwind (AsyncUnwind/CatchRetry).

Regression: the capturing async walk silently absorbed a non-Thunk or
truncated UPDATE frame into the next outer thunk's ApStack (ThunkUpdate.run
and Dispatcher.unwindThunkUpdates fault on the same shape), and
CatchRetryFrame.unwind dereferenced a null outer transaction / treated any
corrupt phase word as phase-1 instead of faulting like CatchStmFrame.
HaskellRuntimeException also accepted an empty unstructured message.
(+): async delivery still suspends a claimed thunk as ApStack; valid
non-retry CatchRetry restores outer; RTS placeholder singletons distinct.
(-): ExceptionFamily decline leaves rsp/wsp/mask untouched.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "ExceptionUnwindW304Check.java"
def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "AsyncUnwind.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w304-") as td:
        classes = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES],
                               cache_root=Path(td) / "cache")
        env = dict(os.environ); env.pop("JAVA_TOOL_OPTIONS", None); env.pop("GHCRTS", None)
        proc = subprocess.run([shutil.which("java") or "java",
            "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
            "-cp", f"{classes}{os.pathsep}{RTS_CLASSES}",
            "ghcjvm.rts.ExceptionUnwindW304Check"],
            capture_output=True, text=True, timeout=180, cwd=str(ROOT), env=env)
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout
class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        out = _run(self)
        for leg in ("reg-async-non-thunk-updatee-faults",
                    "reg-async-truncated-update-faults",
                    "reg-catchretry-null-outer-faults",
                    "reg-catchretry-bad-phase-faults",
                    "reg-runtime-exn-empty-message-refused"):
            self.assertIn("ok " + leg, out)
        src = (RTS_SRC / "AsyncUnwind.java").read_text(encoding="utf-8")
        self.assertIn("UPDATE frame without a Thunk", src)
        src = (RTS_SRC / "CatchRetryFrame.java").read_text(encoding="utf-8")
        self.assertIn("catchRetry unwind without outer txn", src)
    def test_positive(self) -> None:
        out = _run(self)
        for leg in ("pos-async-suspends-apstack",
                    "pos-catchretry-nonretry-restores-outer",
                    "pos-rts-placeholders-distinct-singletons",
                    "pos-stm-retry-shared-carrier",
                    "pos-runtime-exn-carriers",
                    "exception-unwind-w304 12/12"):
            self.assertIn(leg, out)
    def test_negative_and_hygiene(self) -> None:
        self.assertIn("ok neg-exceptionfamily-decline-zero-mutation", _run(self))
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
if __name__ == "__main__": unittest.main()
