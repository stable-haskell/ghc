#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w303 slot-08): FFI malloc/CString/MemMove edges + SafeIo EINTR.

Regression: MemMoveOps let a PURE nullAddr source at length 0 slip through
AddrCopyOps' zero-length allowance (silent success where every nonzero
size refuses), and SafeIoOps completed read/write/kevent requests with
-1/EINTR instead of retrying on the UNINTERRUPTIBLE safe lane.
Positive: malloc(0)/calloc(0)/realloc edges, cgrun066 'ff' CStrings,
overlapping memmove, dynamic-sig spellings, EINTR retried to success.
Negative: pure/managed carriers at 0, unterminated/malloc(0) CStrings,
EAGAIN/negative-data never retried, malformed dynamic signatures.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
REPO = Path(__file__).resolve().parents[2]
BUILD = REPO / ".build" / "jvm"
CHECK = REPO / "jvm/rts/test/ghcjvm/rts/FfiCallbackW303Check.java"


class W303RtsFfiCallbackTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("needs javac and built rts classes (make rts-build-fast)")

    def test_triad(self):
        with tempfile.TemporaryDirectory(prefix="w303-", dir="/tmp") as td:
            classes = cached_javac([CHECK], classpath=[BUILD / "rts"])
            env = {k: v for k, v in os.environ.items()
                   if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            env.pop("GHCRTS", None)
            out = subprocess.run(
                [shutil.which("java"), "-Xmx1g", "--enable-native-access=ALL-UNNAMED",
                 "-cp", f"{classes}:{BUILD}/rts", "ghcjvm.rts.FfiCallbackW303Check"],
                capture_output=True, text=True, timeout=180, env=env, check=False)
        self.assertEqual(out.returncode, 0, (out.stdout + out.stderr)[-2000:])
        self.assertIn("ok FfiCallbackW303Check", out.stdout)

    def test_guards_present(self):
        mm = (REPO / "jvm/rts/src/ghcjvm/rts/MemMoveOps.java").read_text(encoding="utf-8")
        si = (REPO / "jvm/rts/src/ghcjvm/rts/SafeIoOps.java").read_text(encoding="utf-8")
        for m in ("refuseNonSpanCarrier", "W303 carrier refusal"):
            self.assertIn(m, mm)
        for m in ("retryOnEintr", "DeviceErrno.EINTR"):
            self.assertIn(m, si)
        self.assertEqual(si.count("retryOnEintr(()"), 3)


if __name__ == "__main__":
    unittest.main()
