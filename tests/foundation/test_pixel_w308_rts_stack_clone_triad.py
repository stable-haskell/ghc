#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w308 RTS stack clone/capture/shadow (INV-STACK-002/003, INV-HEAP-002).

Defects fixed: (1) StackBankPool negative liveRhw clamped to 0 retained every
stale ref; (2) double-release aliased one bank pair into two checkouts and the
stash fast-cache published owner/cell as separate stores, so a paused
publisher could splice its identity onto a foreign cell; (3)
ShadowEvalContext served a stale memoized identity after publish;
(4) StackClone.Snapshot.segment leaked raw array bounds. Regression legs fail
pre-fix in StackCloneShadowW308Check. (+): bounded scrub kept, clone deep
independence, capture slice, shadow memo/discard, UnboxedRet lanes.
(-): full-pool decline untouched, clone budget/null typed refusals, no-prompt.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StackCloneShadowW308Check.java"
def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "StackBankPool.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w308-") as td:
        classes = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES], cache_root=Path(td) / "cache")
        env = dict(os.environ); env.pop("JAVA_TOOL_OPTIONS", None); env.pop("GHCRTS", None)
        proc = subprocess.run([shutil.which("java") or "java", "--enable-native-access=ALL-UNNAMED",
            "-Xmx512m", "-cp", f"{classes}{os.pathsep}{RTS_CLASSES}",
            "ghcjvm.rts.StackCloneShadowW308Check"],
            capture_output=True, text=True, timeout=180, cwd=str(ROOT), env=env)
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout
class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        out = _run(self)
        for leg in ("reg-neg-rhw-failclosed-scrub", "reg-pool-double-release-no-alias",
                    "reg-stash-publication-ownership",
                    "reg-shadow-no-stale-memo", "reg-clone-segment-bounds"):
            self.assertIn("ok " + leg, out)
        pool = (RTS_SRC / "StackBankPool.java").read_text(encoding="utf-8")
        self.assertIn("alreadyRetainedShared", pool)
        self.assertIn("liveRhw < 0 ? rs.length", pool)
        self.assertIn("private volatile StashEntry stashEntry;", pool)
        self.assertIn("record StashEntry(Thread owner, Stash cell)", pool)
        self.assertEqual(pool.count("stashEntry = new StashEntry"), 1)
        self.assertNotIn("stashOwner", pool); self.assertNotIn("stashFast", pool)
        shadow = (RTS_SRC / "ShadowEvalContext.java").read_text(encoding="utf-8")
        self.assertIn("t.payload()", shadow.split("resolveShadow")[1].split("peek")[0])
    def test_positive(self) -> None:
        out = _run(self)
        for leg in ("pos-pool-bounded-scrub-kept", "pos-stash-reseed-own-pair", "pos-clone-deep-independence",
                    "pos-capture-slice", "pos-shadow-uneval-memo", "pos-shadow-discard",
                    "pos-unboxedret-lanes"):
            self.assertIn("ok " + leg, out)
        self.assertIn("w308-check PASS", out)
    def test_negative_and_hygiene(self) -> None:
        out = _run(self)
        for leg in ("neg-capture-no-prompt", "neg-pool-full-untouched", "neg-stash-foreign-never-served",
                    "neg-clone-budget-and-null"):
            self.assertIn("ok " + leg, out)
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertLessEqual(len(text.splitlines()), 140)
if __name__ == "__main__": unittest.main()
