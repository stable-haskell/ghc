#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w302-06): fptr02 timeout, heap_weak/heap_all exit 4,
conc031 exit 0-vs-1 weak/ForeignPtr finalizer shapes.

Regression (-): the pass trigger baseline reset to post-sweep live size,
so discarded-ForeignPtr churn (fptr02, 1M iterations) ran a full
stopped-world trace every ~256 allocations and timed out; a live Weak
exposed no pinned StgWeak layout for ghc-heap (heap_weak exit 4).
Positive (+): 200k discarded {@code mkNoFinalizer + addC(&free,null)}
weaks complete with logarithmically few passes and exact death
accounting; the live weak exposes [cfinalizers,key,value,finalizer,link]
and the claimed-dead weak reads cleared; a key held only by a blocked
fiber's stack survives (conc031 native BlockedIndefinitely inputs:
waiter still census-unretained) while an action-cycle-only key dies.
Negative (-): null weak heap-seam reads refuse; addC on a dead weak
reports 0 and attaches nothing.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "WeakFptrW302Check.java"


def _run(cp: str, cls: str) -> subprocess.CompletedProcess:
    java = shutil.which("java") or (
        "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
    )
    env = dict(os.environ)
    env.pop("JAVA_TOOL_OPTIONS", None)
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, cls],
        cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env,
    )


class W302WeakFptrTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS_CLASSES / "ghcjvm" / "rts" / "Weak.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.check_dir = cached_javac(
            [CHECK_SRC], classpath=[RTS_CLASSES],
            cache_root=Path(cls._tmp.name) / "cache",
        )
        cls.proc = _run(
            f"{cls.check_dir}{os.pathsep}{RTS_CLASSES}", "ghcjvm.rts.WeakFptrW302Check"
        )

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def test_check_passes(self):
        self.assertEqual(self.proc.returncode, 0, self.proc.stdout + self.proc.stderr)
        self.assertIn("weak-fptr-w302-cases ok", self.proc.stdout)

    def test_fptr02_churn_and_regression(self):
        for leg in ("fptr02.churn-completes", "fptr02.passes-log",
                    "fptr02.accounting", "fptr02.registry-bounded"):
            self.assertIn(f"ok {leg}", self.proc.stdout)

    def test_heap_weak_layout_and_negative(self):
        for leg in ("heapweak.live-layout", "heapweak.dead-cleared",
                    "heapweak.dead-deref", "heapweak.addc-dead",
                    "heapweak.null-refused"):
            self.assertIn(f"ok {leg}", self.proc.stdout)

    def test_conc031_blocked_stack_shapes(self):
        for leg in ("conc031.stack-key-survives", "conc031.cycle-key-dies",
                    "conc031.waiter-unretained"):
            self.assertIn(f"ok {leg}", self.proc.stdout)


if __name__ == "__main__":
    unittest.main()
