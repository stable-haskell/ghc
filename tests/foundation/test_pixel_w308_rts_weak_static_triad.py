#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w308 RTS weak/static/stableptr audit.

Regressions (fail pre-fix, see WeakStaticStableW308Check): a duplicate
hs_spt_insert bridged the second Con into the MallocOps table and
shadowed the first registration on the foreign lookup leg; WeakFamily
clear() left draining set so no later drain could begin; WeakResume
silently resumed labels other than CREATE/ATTACH as ATTACH.
Fixes: StablePtrOps.hsSptInsert duplicate short-circuit under the
runtime-table monitor, WeakFamily.clear() draining reset, WeakResume
fail-closed label discipline. (+): finalizeWeak# idempotence with
post-finalization deRefWeak# dead report, live deRef, stableptr
dereference/equality, SPT lookup hit/count/miss, snapshot take,
HostRef leaf. (-): stableptr double-free/freed deref/zero/OOB/null
handles, finalize/deRef on non-Weak, snapshot on null scheduler,
HostRef null target.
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
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "WeakStaticStableW308Check.java"
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"

LEGS = (
    "reg-spt-duplicate-bridge",
    "reg-weakfamily-clear-draining",
    "reg-weakresume-bad-label",
    "pos-finalize-idempotent",
    "pos-deref-after-finalize-dead",
    "neg-stable-double-free",
    "pos-spt-lookup-hit",
)


def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "WeakFamily.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w308-") as td:
        classes = cached_javac(
            [CHECK_SRC], classpath=[RTS_CLASSES], cache_root=Path(td) / "cache"
        )
        env = dict(os.environ)
        env.pop("JAVA_TOOL_OPTIONS", None)
        env.pop("GHCRTS", None)
        proc = subprocess.run(
            [
                shutil.which("java") or "java",
                "--enable-native-access=ALL-UNNAMED",
                "-Xmx512m",
                "-cp",
                f"{classes}{os.pathsep}{RTS_CLASSES}",
                "ghcjvm.rts.WeakStaticStableW308Check",
            ],
            capture_output=True,
            text=True,
            timeout=180,
            cwd=str(ROOT),
            env=env,
        )
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout


class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        out = _run(self)
        for leg in LEGS[:3]:
            self.assertIn("ok " + leg, out)
        src = (RTS_SRC / "StablePtrOps.java").read_text(encoding="utf-8")
        self.assertIn("W308: first registration wins across the union", src)
        fam = (RTS_SRC / "WeakFamily.java").read_text(encoding="utf-8")
        self.assertIn("draining = false;", fam)
        res = (RTS_SRC / "WeakResume.java").read_text(encoding="utf-8")
        self.assertIn("REFUSED: WeakResume label ", res)

    def test_positive(self) -> None:
        out = _run(self)
        for leg in ("pos-finalize-idempotent", "pos-weak-live-deref", "pos-spt-lookup-hit"):
            self.assertIn("ok " + leg, out)
        self.assertIn("w308-check PASS", out)

    def test_negative_and_hygiene(self) -> None:
        out = _run(self)
        for leg in ("neg-stable-double-free", "neg-stable-zero-handle",
                    "neg-stable-oob-handle", "neg-hostref-null", "neg-snapshot-null"):
            self.assertIn("ok " + leg, out)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)


if __name__ == "__main__":
    unittest.main()
