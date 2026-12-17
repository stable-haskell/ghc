#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (Wave 305): RTS cost-centre stack, profiling frames,
-xc/backtrace formatting, and LibdwDisabled/event parity.

Regression: ProfileFrame.run/unwind popped unchecked (array-index throw on a
truncated frame) and had no unwind override; -xc treated a stamped EMPTY CCS
as unstamped and fell back to the post-unwind current CCS; writeProfReport
surfaced a null sample as an NPE from its sort comparator; CostCentreStack
had no clearCCS/currentCallStack carrier leg (upstream ccsToStrings order).

Positive (+): ProfCostCentreW305Check live legs (outermost-first
currentCallStack with MAIN.MAIN skipped, clearCcs restore on return+unwind,
stamped-empty -xc renders <no-ccs>, Libdw NULL contract, event validation).
Negative (-): truncated ProfileFrame faults cleanly, null prof sample is an
IAE creating no file, malformed Libdw Addr# values refused.
Regression: neighboring CcsProfAndXcCheck / LibdwDisabledCheck /
RtsMiscFramesAuditTriadCheck semantics stay green (same JVM legs in the
check class where applicable).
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

REPO = Path(__file__).resolve().parents[2]
SRC = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
TEST = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"


def _run_main(main: str, cp: list[str]) -> subprocess.CompletedProcess[str]:
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
    env.pop("GHCRTS", None)
    return subprocess.run(
        [shutil.which("java"), "-cp", os.pathsep.join(cp), main],
        capture_output=True, text=True, timeout=180, env=env, check=False)


class W305ProfEventsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not shutil.which("javac") or not (RTS_CLASSES / "ghcjvm" / "rts" / "Fiber.class").is_file():
            raise unittest.SkipTest("needs javac and built RTS classes (make rts-build-fast)")

    def test_live_check(self) -> None:
        classes = cached_javac([TEST / "ProfCostCentreW305Check.java"],
                               classpath=[RTS_CLASSES])
        proc = _run_main("ghcjvm.rts.ProfCostCentreW305Check",
                         [str(classes), str(RTS_CLASSES)])
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("prof-costcentre-w305 39 checks failures 0", proc.stdout)
        for leg in ("ok clearCcs unwind restores", "ok xc stamped-empty renders <no-ccs>",
                    "ok profile truncated unwind faults", "ok prof null sample IAE",
                    "ok libdw java-null session refused"):
            self.assertIn(leg, proc.stdout)

    def test_source_guards(self) -> None:
        profile = (SRC / "ProfileFrame.java").read_text(encoding="utf-8")
        self.assertIn("public int unwind(Fiber f)", profile)
        self.assertIn("PROFILE unwind truncated", profile)
        self.assertIn("PROFILE return truncated", profile)
        ccs = (SRC / "CostCentreStack.java").read_text(encoding="utf-8")
        for token in ("public List<String> currentCallStack()",
                      "public static List<String> currentCallStackOf(Fiber f)",
                      "public static boolean clearCcs(Fiber f)"):
            self.assertIn(token, ccs)
        prof = (SRC / "ProfReportEmitter.java").read_text(encoding="utf-8")
        self.assertIn("site != null ? site.ccsPath()", prof)
        # Null-sample refusal precedes the sort in writeProfReport.
        body = prof.split("public static boolean writeProfReport", 1)[1]
        self.assertLess(body.index("prof sample must not be null"),
                        body.index("sorted.sort"))
        libdw = (SRC / "LibdwDisabled.java").read_text(encoding="utf-8")
        self.assertIn("return Addr.nullAddr();", libdw)


if __name__ == "__main__":
    unittest.main()
