#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (final topology): RTS wave targets are compiler-free.
Goal 0037 cutover: the six RTS targets need only rts/rts-test builds, carry
no ``jvm/compiler`` classpath and no ``ghcjvm.compiler.*`` class, and all
68 RTS Java invocations remain, including both ``Wave10MVarFastPathCheck``
legs reunited in ``rts-wave-perf-check`` on the rts:rts-test classpath only
(retained permanently; compiler reflection ported separately). The three
temporary ``*-compiler-pending-retirement-check`` targets and their
``.PHONY`` declarations are retired with ``jvm/compiler``. Regression:
re-adding a compiler prereq/classpath/class/retired target is flagged.
Positive: real Makefile has zero violations and the exact inventory.
Negative: dropping/replacing an invocation, losing a Wave10 leg, moving a
compiler leg back, or resurrecting a pending target is flagged.
"""
from __future__ import annotations
import re, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
RTS = ["rts-wave-perf-check", "rts-wave15-check", "rts-wave16-check",
       "rts-wave17-check", "rts-wave18-check", "rts-wave20-check"]
RETIRED = ["rts-wave-perf-compiler-pending-retirement-check",
           "rts-wave18-compiler-pending-retirement-check",
           "rts-wave20-compiler-pending-retirement-check"]
COUNTS = {"rts-wave-perf-check": 51, "rts-wave15-check": 3, "rts-wave16-check": 7,
          "rts-wave17-check": 3, "rts-wave18-check": 1, "rts-wave20-check": 3}
PREREQS = ("compiler-build-fast", "compiler-test-build-fast")
RTS_CP = '-cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test"'
WAVE10 = "ghcjvm.rts.Wave10MVarFastPathCheck"
EXPECTED = {
 "rts-wave-perf-check": ("BigNatBridgePerfCheck Wave4ByteArrayConcurrencyCheck Wave5RtsPerfCheck Wave5AddrCopyNofibCheck Wave6FfiThreadPerfCheck Wave6RtsCatchStmPerfCheck Wave7ByteArrayAddrPapPerfCheck Wave7StmMVarPerfCheck Wave7UnwindAndJarReadPerfCheck Wave8ThrowToCheck Wave8IntegerCheck Wave8ScalarMemoryCheck Wave8FfiPlanCheck Wave9BigNatCheck Wave9ListOpsCheck Wave9ApplyCheck Wave9ApplyCheck Wave9StackUpdateCheck Wave9StackUpdateCheck Wave9PackagedFastAndSchedDefectsCheck DefectsRtsIoLinkWaveCheck Wave10IngressCheck Wave10IngressCheck Wave10PapMetadataCheck Wave10PapMetadataCheck Wave10PapApplyCheck Wave10PapApplyCheck Wave10IntegerPathsCheck Wave10ForeignBoundaryCheck Wave10MVarFastPathCheck Wave10MVarFastPathCheck Wave11BigNatPerfCheck Wave11FfiCriticalCheck Wave11ContinuationSliceCheck Wave11FlatPapCheck Wave11FlatPapCheck Wave11CompactHeadersCheck Wave12JvmFlagsCheck Wave12FfiHeapCriticalCheck Wave12BigNatPowModCheck Wave12SlimConCheck Wave13SwitchPointsCheck Wave13ByteArrayLockFreeCheck Wave13SlimAddrCheck Wave14SlimThunkCheck Wave40ZeroCasSingleCapThunkCheck Wave40ZeroCasSingleCapThunkCheck Wave14CapabilityScratchCheck Wave15HiddenClassPapSpecCheck Wave15CowPromptStackCheck Wave15LeydenShardsValhallaTruffleCheck").split(),
 "rts-wave15-check": "Wave15HiddenClassPapSpecCheck Wave15CowPromptStackCheck Wave15LeydenShardsValhallaTruffleCheck".split(),
 "rts-wave16-check": "Wave16FfiLeafVerifierAndIndyCheck Wave16PapDirectAndCombinatorCloneCheck Wave16PapDirectAndCombinatorCloneCheck ByteArrayLockFreeLitmusCheck Wave16ByteArraySimdAndSlimCheck Wave16BigNatAndRatioCheck Wave16IntrusiveWeakCheck".split(),
 "rts-wave17-check": "Wave17CatchMVarStmCheck Wave20PapCoalesceAndCombinatorWidenCheck Wave20PapCoalesceAndCombinatorWidenCheck".split(),
 "rts-wave18-check": ["Wave18TrufflePeAndValhallaMultiReturnCheck"],
 "rts-wave20-check": "Wave20PapCoalesceAndCombinatorWidenCheck Wave20PapCoalesceAndCombinatorWidenCheck Wave20ThunkOptimisticAndUnwindCheck".split()}
def parse(text: str) -> dict[str, list[str]]:
    blocks: dict[str, list[str]] = {}; current: str | None = None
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
    bad: list[str] = []; blocks = parse(text)
    for name in RTS:
        if name not in blocks: bad.append(f"missing-target:{name}")
    for name in RETIRED:
        if name in blocks: bad.append(f"retired-target-present:{name}")
        if re.search(rf"(?m)^\.PHONY:.*\b{re.escape(name)}\b", text):
            bad.append(f"retired-phony-present:{name}")
    for name in RTS:
        block = blocks.get(name)
        if block is None: continue
        for prereq in PREREQS:
            if prereq in block[0]: bad.append(f"compiler-prereq:{name}:{prereq}")
        for line in block[1:]:
            if "jvm/compiler" in line: bad.append(f"compiler-classpath:{name}")
            if "ghcjvm.compiler." in line: bad.append(f"compiler-class:{name}")
            if "-cp " in line and RTS_CP not in line: bad.append(f"non-rts-classpath:{name}")
        if "rts-build-fast" not in block[0] or "rts-test-build-fast" not in block[0]:
            bad.append(f"missing-rts-prereq:{name}")
        actual = [m.group(1) for ln in block[1:] for m in re.finditer(r"ghcjvm\.rts\.([A-Za-z0-9_]+)", ln)]
        if actual != EXPECTED[name]: bad.append(f"rts-inventory:{name}")
        if java_count(block) != COUNTS[name]:
            bad.append(f"java-count:{name}:{java_count(block)}!={COUNTS[name]}")
    total = sum(java_count(blocks[name]) for name in RTS if name in blocks)
    if total != 68: bad.append(f"java-total:{total}!=68")
    wave10 = [ln for ln in blocks.get("rts-wave-perf-check", [])[1:] if WAVE10 in ln]
    if len(wave10) != 2: bad.append(f"wave10-count:{len(wave10)}!=2")
    for line in wave10:
        if RTS_CP not in line: bad.append("wave10-classpath:rts-wave-perf-check")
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
            return text.replace(RTS_CP + " ghcjvm.rts.Wave9BigNatCheck",
                '-cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.Wave9BigNatCheck', 1)
        bad = self.mutated(mutate)
        self.assertIn("compiler-prereq:rts-wave15-check:compiler-build-fast", bad)
        self.assertIn("compiler-classpath:rts-wave-perf-check", bad)
    def test_negative_dropped_invocation_flagged(self) -> None:
        bad = self.mutated(lambda t: "".join(ln for ln in t.splitlines(keepends=True) if "Wave16IntrusiveWeakCheck" not in ln))
        self.assertIn("java-count:rts-wave16-check:6!=7", bad)
        self.assertIn("java-total:67!=68", bad)
        self.assertIn("rts-inventory:rts-wave16-check", bad)
    def test_negative_compiler_leg_back_in_rts_flagged(self) -> None:
        leg = ('\t@ulimit -t 180 && timeout -k 10 300 java --enable-native-access=ALL-UNNAMED -Xverify:all -Xmx2g '
               '-XX:ActiveProcessorCount=4 -Djava.io.tmpdir="$(BUILD_ROOT)/tmp" '
               '-cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/compiler-test" '
               'ghcjvm.compiler.Wave20ThunkOptimisticAndUnwindCheck </dev/null\n')
        bad = self.mutated(lambda t: t.replace("ghcjvm.rts.Wave20ThunkOptimisticAndUnwindCheck </dev/null\n",
            "ghcjvm.rts.Wave20ThunkOptimisticAndUnwindCheck </dev/null\n" + leg, 1))
        self.assertIn("compiler-classpath:rts-wave20-check", bad)
        self.assertIn("compiler-class:rts-wave20-check", bad)
        self.assertIn("java-count:rts-wave20-check:4!=3", bad)
    def test_negative_retired_target_reappears_flagged(self) -> None:
        extra = ("\n.PHONY: " + RETIRED[1] + "\n" + RETIRED[1] +
            ": rts-build-fast compiler-build-fast rts-test-build-fast compiler-test-build-fast\n"
            '\t@ulimit -t 60 && timeout -k 5 120 java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler" ghcjvm.compiler.Wave18FrontendCoTuningAndMemchrCheck </dev/null\n')
        bad = self.mutated(lambda t: t + extra)
        self.assertIn("retired-target-present:" + RETIRED[1], bad)
        self.assertIn("retired-phony-present:" + RETIRED[1], bad)
    def test_negative_wave10_leg_lost_or_compiler_classpath_flagged(self) -> None:
        bad = self.mutated(lambda t: "".join(ln for ln in t.splitlines(keepends=True) if not (WAVE10 in ln and "fastRuntime" in ln)))
        self.assertIn("wave10-count:1!=2", bad)
        self.assertIn("java-count:rts-wave-perf-check:50!=51", bad)
        self.assertIn("rts-inventory:rts-wave-perf-check", bad)
        bad = self.mutated(lambda t: t.replace(RTS_CP + " " + WAVE10,
            '-cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/compiler:$(BUILD_ROOT)/jvm/rts-test" ' + WAVE10, 1))
        self.assertIn("compiler-classpath:rts-wave-perf-check", bad)
        self.assertIn("wave10-classpath:rts-wave-perf-check", bad)
if __name__ == "__main__":
    unittest.main()
