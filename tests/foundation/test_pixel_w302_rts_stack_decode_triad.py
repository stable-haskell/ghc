#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (wave302 slot07): native fixed-offset stack decode.

Regression: Haskell ``GHC.Internal.Stack.Decode`` reads fixed-layout
frames at pinned DerivedConstants offsets (CATCH handler at word 1,
CATCH_STM code/handler at 1/2, ATOMICALLY code at 1) and the compiler
passes those offsets to ``StackDecodeFacade`` untranslated. The
words-then-refs virtual lane faulted the catch handler read ("word
lane requested as closure": the saved-mask word sits at virtual
offset 1) and returned the parent-transaction slot as STM code --
the decodeMyStack / stack_underflow / ann_frame failure cluster.
``StackDecodeLayout`` now maps those native slots to their physical
payload references; virtual reads (catch mask word, handler at
virtual offset 2) are unchanged. Also: ``DebugStackSnapshot.Ring``
reset its period accumulator to zero on capture, drifting cadence;
it now carries the remainder.

* regression: pre-fix the live check fails (observed:
  ``ATOMICALLY code at native offset 1`` assertion; catch reads fault).
* positive (+): live ``StackDecodeW302Check`` over a real multi-chunk
  ``StackClone`` capture -- ANN/UPDATE at native 1, CATCH direct and
  compiled handlers at native 1, CATCH_STM code/handler, ATOMICALLY
  code, virtual catch reads, chunk walk to the null bottom, and ring
  remainder carry (63+2 captures, +63 captures again).
* negative (-): header, wrong-lane, past-end and bad-carrier reads
  fault closed inside the check's ``expectFault`` legs with
  ``CloneFailedException``; source pins keep those refusal messages.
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
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StackDecodeW302Check.java"
MAIN = "ghcjvm.rts.StackDecodeW302Check"
JAVA_HOME = os.environ.get("JAVA_HOME", "")
BUILD_ROOT = Path(os.environ.get("BUILD_ROOT", str(ROOT / ".build")))
RTS_DIR = BUILD_ROOT / "jvm" / "rts"
BCPROV = BUILD_ROOT / "deps" / "bcprov-jdk18on-1.83.jar"


def _tool(name: str) -> str:
    if JAVA_HOME and (Path(JAVA_HOME) / "bin" / name).is_file():
        return str(Path(JAVA_HOME) / "bin" / name)
    found = shutil.which(name)
    if not found:
        raise unittest.SkipTest(f"{name} not found (set JAVA_HOME)")
    return found


class W302StackDecodeTriad(unittest.TestCase):
    def test_live_check_passes(self) -> None:
        if not (RTS_DIR / "ghcjvm" / "rts" / "StackDecodeLayout.class").is_file():
            raise unittest.SkipTest(f"RTS classes missing under {RTS_DIR}; run make rts-build-fast")
        out = cached_javac([CHECK_SRC], classpath=[RTS_DIR, BCPROV])
        cp = os.pathsep.join([str(out), str(RTS_DIR), str(BCPROV)])
        proc = subprocess.run(
            [_tool("java"), "-Xmx1g", "-cp", cp, MAIN],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT),
        )
        self.assertEqual(proc.returncode, 0, (proc.stdout, proc.stderr))
        self.assertIn("StackDecodeW302Check:", proc.stdout)
        self.assertIn("checks passed", proc.stdout)

    def test_native_offset_mapping_present(self) -> None:
        layout = (RTS_SRC / "StackDecodeLayout.java").read_text(encoding="utf-8")
        self.assertIn("nativeRefIndex", layout)
        self.assertIn("CatchFrame.isFrame(info)", layout)
        self.assertIn("CatchStmFrame.frame()", layout)
        self.assertIn("AtomicallyFrame.frame()", layout)
        self.assertIn("Note [Native fixed offsets for special frames]", layout)
        ring = (RTS_SRC / "DebugStackSnapshot.java").read_text(encoding="utf-8")
        self.assertIn("reductionsSinceCapture %= period", ring)

    def test_refusals_kept(self) -> None:
        layout = (RTS_SRC / "StackDecodeLayout.java").read_text(encoding="utf-8")
        self.assertIn("frame header is metadata, not a guest closure", layout)
        self.assertIn("word lane requested as closure", layout)
        self.assertIn("offset is outside reference payload", layout)
        self.assertIn("offset is outside word payload", layout)
        check = CHECK_SRC.read_text(encoding="utf-8")
        self.assertIn("expected CloneFailedException", check)
        self.assertLessEqual(
            len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)


if __name__ == "__main__":
    unittest.main()
