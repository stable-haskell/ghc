#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w302 slot08): cont_missing_prompt_err rc=4.

Regression: a compiled lazy-handler catch frame (COMPILED_LAZY_HANDLER
1W3R packed word, or COMPILED_LAZY_WIDE 3W5R) below an unmatched prompt
made the capture scan reject "malformed catch frame payload" (FAULT,
exit 4) instead of walking past the well-formed RETURN_POINT catch to
the STOP barrier and raising NoMatchingContinuationPrompt (exit 1,
exact two-line stderr). Only direct/compiled catch shapes were accepted.

Positive (+): lazy narrow and lazy wide catches below a foreign prompt
raise with the byte-exact TopHandler rendering and preserve the stack;
the raise unwinds through the lazy catch handler via Dispatcher; a
matching prompt above a lazy catch still captures (handler sees Pap).

Negative (-): a lazy narrow frame whose handler-entry slot is not an
Info still faults closed with the exact malformed-catch text, no raise.

Fixed in ContinuationCapture.catchPayloadOk (owned): all four catch
geometries accepted by exact Info identity; lazy shapes validate the
packed word low byte (saved mask) and the trailing handler-entry Info,
captured lanes may be null. Legacy and flat scan paths share it.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

CAPTURE = ROOT / "jvm/rts/src/ghcjvm/rts/ContinuationCapture.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/ContinuationW302Check.java"
BUILD = ROOT / ".build/jvm/rts"
MAIN = "ghcjvm.rts.ContinuationW302Check"


def _bin(name: str) -> str | None:
    home = os.environ.get("JAVA_HOME", "")
    cand = Path(home) / "bin" / name if home else None
    if cand and cand.is_file():
        return str(cand)
    return shutil.which(name)


class W302ContinuationTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.capture = CAPTURE.read_text(encoding="utf-8")
        cls.out = ""
        if not _bin("java") or not _bin("javac") or not BUILD.is_dir():
            raise unittest.SkipTest("no JDK/built rts here")
        cls.td = tempfile.TemporaryDirectory()
        fresh = cached_javac([CHECK], classpath=[BUILD], timeout_s=600)
        cp = os.pathsep.join([str(fresh), str(BUILD)])
        proc = subprocess.run(
            [_bin("java"), "--enable-native-access=ALL-UNNAMED", "-cp", cp, MAIN],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        cls.out = proc.stdout + proc.stderr

    @classmethod
    def tearDownClass(cls):
        cls.td.cleanup()

    def test_fix_predicate(self):
        # All four catch identities drive the shared payload predicate.
        for name in ("CatchFrame.frame()", "CatchFrame.compiledFrame()",
                     "CatchFrame.compiledLazyFrame()", "CatchFrame.compiledLazyWideFrame()"):
            self.assertIn(name, self.capture)
        self.assertIn("catchPayloadOk", self.capture)
        self.assertIn("word0 & 0xFFL", self.capture)

    def test_triad(self):
        self.assertIn("ContinuationW302Check PASS checks=12", self.out, self.out)
        self.assertNotIn("AssertionError", self.out, self.out)

    def test_no_banned_git_log_s(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
