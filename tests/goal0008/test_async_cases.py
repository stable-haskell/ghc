# SPDX-License-Identifier: Apache-2.0
"""Goal 0008: async/mask/update state-machine cases (≥100) via AsyncCheck."""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402

RTS = ROOT / ".build" / "jvm" / "rts"
TEST = ROOT / ".build" / "jvm" / "rts-test"
MINIMUM = 100


def java() -> str:
    return os.environ.get("JAVA_HOME", "") and str(Path(os.environ["JAVA_HOME"]) / "bin" / "java") or "java"


class AsyncCases(unittest.TestCase):
    def test_at_least_one_hundred_async_cases(self) -> None:
        cp = os.pathsep.join([str(RTS), str(TEST)])
        r = procgroup.run(
            [java(), "-Xmx1g", "-cp", cp, "ghcjvm.rts.AsyncCheck"],
            cwd=str(ROOT),
            timeout=120,
        )
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        lines = [ln for ln in r.stdout.splitlines() if ln.startswith("ok ")]
        self.assertGreaterEqual(len(lines), MINIMUM, r.stdout)
        self.assertTrue(any(ln.startswith("async-cases ") for ln in r.stdout.splitlines()), r.stdout)


def scan_java(roots) -> list[str]:
    needles = (
        "Thread.interrupt(",
        ".interrupt()",
        "Thread.interrupted(",
        ".interrupted()",
        "Thread.stop(",
        ".stop(",
        "Thread.suspend(",
        ".suspend(",
        "Thread.resume(",
        ".resume(",
    )
    hits: list[str] = []
    for root in roots:
        for path in Path(root).rglob("*.java"):
            text = path.read_text(encoding="utf-8")
            for needle in needles:
                if needle in text:
                    hits.append(f"{path}:{needle}")
    return hits


class ForbiddenApi(unittest.TestCase):
    def test_rts_and_compiler_forbid_java_interrupt_delivery(self) -> None:
        hits = scan_java([ROOT / "jvm" / "rts" / "src", ROOT / "jvm" / "compiler" / "src"])
        self.assertEqual(hits, [], "forbidden Java interrupt API in production sources: " + "; ".join(hits))

    def test_scanner_sees_a_planted_hit(self) -> None:
        import tempfile

        with tempfile.TemporaryDirectory() as td:
            plant = Path(td) / "Plant.java"
            plant.write_text("class Plant { void m() { Thread.currentThread().interrupt(); } }\n", encoding="utf-8")
            hits = scan_java([td])
            self.assertTrue(any(".interrupt()" in h or "Thread.interrupt(" in h for h in hits), hits)



if __name__ == "__main__":
    unittest.main()
