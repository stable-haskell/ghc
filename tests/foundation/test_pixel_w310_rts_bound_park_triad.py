#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w310 slot-08 RTS bound-park/lease cluster.

Defects (all reproduced pre-fix by BoundParkLeaseW310Check):
- BoundTaskPark.classify rooted a settled (AWAKE/CANCELLED) WaitEdge
  ALWAYS_LIVE: a completed wait kept a spurious semantic root.
- NativeOpLease fd()/buf()/count() served the unpinned span after release.
- OwnerActivity.markNormal had no closed/foreign-thread guard (close did).
- CafEntryOps guardedApply shape-checked Pap.fun (the lazy-import proxy's
  lanes) instead of pap.resolvedFun(), faulting valid CAF IO actions.
Fixes pin each refusal loudly; positives pin live park, live lease,
idempotent double release, normal owner cycles, and the resolved PAP.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = RTS_TEST / "BoundParkLeaseW310Check.java"

def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "Scheduler.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w310-") as td:
        classes = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES],
                               cache_root=Path(td) / "cache")
        env = dict(os.environ)
        env.pop("JAVA_TOOL_OPTIONS", None)
        env.pop("GHCRTS", None)
        proc = subprocess.run(
            [shutil.which("java") or "java", "--enable-native-access=ALL-UNNAMED",
             "-Xmx512m", "-cp", f"{classes}{os.pathsep}{RTS_CLASSES}",
             "ghcjvm.rts.BoundParkLeaseW310Check"],
            capture_output=True, text=True, timeout=180, cwd=str(ROOT), env=env)
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout

class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        out = _run(self)
        for leg in ("reg-park-awake-refused", "reg-lease-buf-after-release-refused",
                    "reg-lease-count-after-release-refused",
                    "reg-lease-fd-after-release-refused",
                    "reg-owner-mark-after-close-refused",
                    "reg-owner-foreign-mark-refused", "reg-caf-proxy-pap-accepted"):
            self.assertIn("ok " + leg, out)
        self.assertIn('edge.state() != WaitEdge.State.BLOCKED',
                      (RTS_SRC / "BoundTaskPark.java").read_text(encoding="utf-8"))
        self.assertIn("pap.resolvedFun()",
                      (RTS_SRC / "CafEntryOps.java").read_text(encoding="utf-8"))

    def test_positive(self) -> None:
        out = _run(self)
        for leg in ("pos-park-live", "pos-lease-live", "pos-lease-double-release-idempotent",
                    "pos-owner-normal-cycle", "pos-owner-second-cycle",
                    "pos-elig-bound-eligible", "pos-elig-search-found-readonly",
                    "pos-fiberstate-total", "pos-caf-pap-over-proxy-premat",
                    "pos-caf-proxy-resolved"):
            self.assertIn("ok " + leg, out)
        self.assertIn("w310-check PASS", out)

    def test_negative_and_hygiene(self) -> None:
        out = _run(self)
        for leg in ("neg-park-cancelled-refused", "neg-park-no-request",
                    "neg-lease-fd-on-span-refused", "neg-elig-helper-from-bound-carrier",
                    "neg-elig-not-ready", "neg-fiberstate-wild-ordinals",
                    "neg-caf-malformed-pap-faults"):
            self.assertIn("ok " + leg, out)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)

if __name__ == "__main__":
    unittest.main()
