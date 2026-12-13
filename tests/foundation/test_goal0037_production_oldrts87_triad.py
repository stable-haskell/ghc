#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: RTS-only wave targets carry no obsolete compiler deps.
Pre-fix ``rts-wave-perf-check``/``15``/``16``/``17``/``18``/``20-check``
required ``compiler-build-fast`` (18/20 also ``compiler-test-build-fast``)
although nearly every leg is ``ghcjvm.rts.*`` on an RTS-only classpath.
Genuine compiler-only legs: ``Wave10MVarFastPathCheck`` (reflectively
driving ``ghcjvm.compiler.*``), Wave18 ``...FrontendCoTuningAndMemchrCheck``,
and Wave20 ``ghcjvm.compiler.Wave20ThunkOptimisticAndUnwindCheck``.
Post-fix the six RTS targets need only ``rts-build-fast``/
``rts-test-build-fast``, with no ``jvm/compiler`` classpath segment and
no ``ghcjvm.compiler.*`` class; each extracted leg lives verbatim in a
named ``*-compiler-pending-retirement-check`` target with its original
prerequisites, pending deletion with ``jvm/compiler``. All 70 Java
invocations survive across the nine targets. Regression: re-adding a
compiler prerequisite/classpath (pre-fix shape) is flagged. Positive:
real Makefile has zero violations and exact counts. Negative: dropping
an invocation, moving a compiler leg back, or deleting a pending
target is flagged.
"""
from __future__ import annotations
import re, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
RTS = ["rts-wave-perf-check", "rts-wave15-check", "rts-wave16-check",
       "rts-wave17-check", "rts-wave18-check", "rts-wave20-check"]
PENDING = ["rts-wave-perf-compiler-pending-retirement-check",
           "rts-wave18-compiler-pending-retirement-check",
           "rts-wave20-compiler-pending-retirement-check"]
COUNTS = {"rts-wave-perf-check": 49, "rts-wave15-check": 3, "rts-wave16-check": 7,
          "rts-wave17-check": 3, "rts-wave18-check": 1, "rts-wave20-check": 3,
          PENDING[0]: 2, PENDING[1]: 1, PENDING[2]: 1}
PREREQS = ("compiler-build-fast", "compiler-test-build-fast")
MOVED = {("rts-wave-perf-check", PENDING[0], "ghcjvm.rts.Wave10MVarFastPathCheck"): 2,
         ("rts-wave18-check", PENDING[1], "ghcjvm.compiler.Wave18FrontendCoTuningAndMemchrCheck"): 1,
         ("rts-wave20-check", PENDING[2], "ghcjvm.compiler.Wave20ThunkOptimisticAndUnwindCheck"): 1}
def parse(text: str) -> dict[str, list[str]]:
    blocks: dict[str, list[str]] = {}
    current: str | None = None
    for line in text.splitlines():
        head = re.match(r"^([A-Za-z0-9_.-]+):", line)
        if head and not line.startswith("\t"):
            current = head.group(1); blocks[current] = [line]
        elif current is not None and line.startswith("\t"):
            blocks[current].append(line)
        elif line.strip():
            current = None
    return blocks
def java_count(block: list[str]) -> int:
    return sum("ghcjvm." in line for line in block[1:])
def violations(text: str) -> list[str]:
    bad: list[str] = []
    blocks = parse(text)
    for name in RTS + PENDING:
        if name not in blocks:
            bad.append(f"missing-target:{name}")
    for name in RTS:
        block = blocks.get(name)
        if block is None:
            continue
        for prereq in PREREQS:
            if prereq in block[0]:
                bad.append(f"compiler-prereq:{name}:{prereq}")
        for line in block[1:]:
            if "jvm/compiler" in line:
                bad.append(f"compiler-classpath:{name}")
            if "ghcjvm.compiler." in line:
                bad.append(f"compiler-class:{name}")
        if "rts-build-fast" not in block[0] or "rts-test-build-fast" not in block[0]:
            bad.append(f"missing-rts-prereq:{name}")
    for name in PENDING:
        block = blocks.get(name)
        if block is not None and "compiler-build-fast" not in block[0]:
            bad.append(f"pending-missing-compiler-prereq:{name}")
    for name, expected in COUNTS.items():
        block = blocks.get(name)
        if block is not None and java_count(block) != expected:
            bad.append(f"java-count:{name}:{java_count(block)}!={expected}")
    total = sum(java_count(blocks[name]) for name in COUNTS if name in blocks)
    if total != 70:
        bad.append(f"java-total:{total}!=70")
    for (src, dst, cls), count in MOVED.items():
        if src in blocks and any(cls in line for line in blocks[src][1:]):
            bad.append(f"moved-leg-still-in-rts:{src}:{cls}")
        if dst in blocks and sum(cls in line for line in blocks[dst][1:]) != count:
            bad.append(f"moved-leg-missing:{dst}:{cls}")
    wave18 = blocks.get("rts-wave18-check", [])
    if sum("test_wave18_native_hs_parity_and_warm_daemon" in ln for ln in wave18[1:]) != 1:
        bad.append("wave18-python-leg-lost")
    return bad
class TestOldRts87Triad(unittest.TestCase):
    def setUp(self) -> None:
        self.text = (ROOT / "Makefile").read_text(encoding="utf-8")
    def mutated(self, mutate) -> list[str]:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "Makefile"
            path.write_text(mutate(self.text), encoding="utf-8")
            return violations(path.read_text(encoding="utf-8"))
    def test_positive_real_makefile_is_rts_only(self) -> None:
        self.assertEqual(violations(self.text), [])
    def test_regression_compiler_prereq_and_classpath_flagged(self) -> None:
        def mutate(text: str) -> str:
            text = text.replace("rts-wave15-check: rts-build-fast rts-test-build-fast",
                "rts-wave15-check: rts-build-fast compiler-build-fast rts-test-build-fast", 1)
            return text.replace('-cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave9BigNatCheck',
                '-cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave9BigNatCheck', 1)
        bad = self.mutated(mutate)
        self.assertIn("compiler-prereq:rts-wave15-check:compiler-build-fast", bad)
        self.assertIn("compiler-classpath:rts-wave-perf-check", bad)
    def test_negative_dropped_invocation_flagged(self) -> None:
        def mutate(text: str) -> str:
            return "".join(ln for ln in text.splitlines(keepends=True) if "Wave16IntrusiveWeakCheck" not in ln)
        bad = self.mutated(mutate)
        self.assertIn("java-count:rts-wave16-check:6!=7", bad)
        self.assertIn("java-total:69!=70", bad)
    def test_negative_compiler_leg_back_in_rts_flagged(self) -> None:
        def mutate(text: str) -> str:
            leg = next(ln for ln in text.splitlines() if "ghcjvm.compiler.Wave20ThunkOptimisticAndUnwindCheck" in ln)
            return text.replace("ghcjvm.rts.Wave20ThunkOptimisticAndUnwindCheck </dev/null\n",
                "ghcjvm.rts.Wave20ThunkOptimisticAndUnwindCheck </dev/null\n" + leg + "\n", 1)
        bad = self.mutated(mutate)
        self.assertIn("compiler-classpath:rts-wave20-check", bad)
        self.assertIn("compiler-class:rts-wave20-check", bad)
    def test_negative_pending_target_missing_flagged(self) -> None:
        bad = self.mutated(lambda t: t.replace("rts-wave18-compiler-pending-retirement-check:", "rts-wave18-compiler-retired-check:", 1))
        self.assertIn("missing-target:" + PENDING[1], bad)
if __name__ == "__main__":
    unittest.main()
