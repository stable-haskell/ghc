#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w306 slot 10): FFI pointer/memory lanes.

Regression: ``MallocOps.readCStringArg`` silently returned a whole
unterminated NATIVE span as a C string; ``FfiNative.parseDynamicSig``
absorbed a second ``->`` into the result rep; ``memchrOffset`` answered
-1 for a null owner when ``len == 0``. All three failed before the fix
in ``FfiPtrMemW306Check``.
Positive: calloc zero-fill, refused realloc keeps the segment, scalar
fill, terminated native and virtual-NUL static C strings, both dynamic
spellings, empty memchr, and the ``abs`` unsafe row.
Negative: negative/overflowing malloc/calloc/realloc and fill sizes,
unterminated native C strings, double-arrow and arity-mismatched
dynamic sigs, null-owner memchr, safe/dynamic/wrong-sig/unknown unsafe
rows, null ForeignPtr install, bad drain label, null Addr store.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "FfiPtrMemW306Check.java"
LEGS = (
    "neg-malloc-refused", "neg-calloc-count", "neg-calloc-each",
    "overflow-calloc", "neg-realloc-refused", "pos-realloc-keeps-segment",
    "pos-calloc-zero-fill", "neg-fill-off-refused", "neg-fill-count-refused",
    "pos-fill-word8", "reg-native-cstring-no-nul-refused",
    "pos-native-cstring-nul", "pos-static-cstring-virtual-nul",
    "neg-cstringops-native-no-nul", "reg-dynamic-double-arrow",
    "pos-dynamic-legacy-spelling", "pos-dynamic-bare-spelling",
    "neg-dynamic-arity", "neg-dynamic-no-funptr-arg",
    "reg-memchr-null-owner-len0", "pos-memchr-empty",
    "pos-unsafe-abs-eligible", "neg-unsafe-safe-ineligible",
    "neg-unsafe-dynamic-ineligible", "neg-unsafe-wrong-sig",
    "neg-unsafe-unknown-symbol", "neg-fptr-null-install-fallback",
    "neg-fptr-drain-bad-label", "neg-writeaddr-null-value",
)


class W306RtsFfiMemTriad(unittest.TestCase):
    def test_check_legs(self):
        if not shutil.which("javac") or not RTS.is_dir():
            raise unittest.SkipTest("needs javac and built rts")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        classes = cached_javac([CHECK], classpath=[RTS])
        env = {
            k: v
            for k, v in os.environ.items()
            if not k.startswith("GHCRTS")
            and not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))
        }
        out = subprocess.run(
            [
                shutil.which("java"),
                "--enable-native-access=ALL-UNNAMED",
                "-cp",
                f"{classes}:{RTS}",
                "ghcjvm.rts.FfiPtrMemW306Check",
            ],
            capture_output=True,
            text=True,
            timeout=180,
            env=env,
        )
        self.assertEqual(
            out.returncode, 0, out.stdout[-1600:] + out.stderr[-400:]
        )
        for leg in LEGS:
            self.assertIn(f"ok {leg}", out.stdout)

    def test_guards_present(self):
        malloc = (SRC / "MallocOps.java").read_text(encoding="utf-8")
        ffi = (SRC / "FfiNative.java").read_text(encoding="utf-8")
        self.assertIn("CString NATIVE span has no in-span NUL", malloc)
        self.assertIn('sig.indexOf("->", arrow + 2)', ffi)
        # The null-owner refusal precedes the len==0 shortcut.
        body = malloc.split("public static long memchrOffset", 1)[1]
        self.assertLess(body.index("owner == null"), body.index("len == 0L"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
