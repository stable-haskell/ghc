# SPDX-License-Identifier: Apache-2.0
"""Goal 0022: the runtime kernel's in-process checks (ADR 0011, ADR 0012).

`ghcjvm.rts.SelfCheck` runs from a plain main. Each of its checks pairs a
planted violation that must be detected with a control that must pass:
- a stale reference register and a stale stack slot fault the live-extent
  check; a clean fiber runs (AC10);
- a generated class that names a class outside its module, `ghcjvm.rts` and
  the `java.lang` allowlist, or that has a `<clinit>`, is rejected by the
  loader; an allowed class passes (AC9);
- the stack limit refuses a reservation past it and allows one up to it;
- the canonical JSON reader refuses each non-canonical form.
"""
from __future__ import annotations

import os
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
TEST_CLASSES = ROOT / ".build" / "jvm" / "rts-test"
# 274 batch-4 lines from SelfCheck: 194 base + 71 h2a-cstring + 8 x-statics
# (XS-3 flavor, XS-OD-2/SCC-D3 cycle, XS-4 edge + control, 4 XS-OD-3
# holder-identity) + 1 X-cycle SCC-D1 replacement negative.
# h2a-cstring: 68 carried (58 slice + 2 high-byte + 9 static-offset -
# 1 duplicate) + 2 fdwrite terminator-write positives
# [PLUSADDR PA-3/H2F-1] + 1 link net [Addr-reference flip to accepted +
# nativesegment-reference rejected; recuts' Loader-allowlist flip]. The 4
# eq *-refused -> *-false renames [NULLADDR-M2 G1] are count-neutral.
# The X-cycle inversion is count-neutral (1 check becomes 1); the
# arity-mismatch replacement negative adds the +1.
# VSF-4 union: + 20 S1 void checks (SelfCheck.voidApply). The b00df1b8
# verdict's 293 was measured against master pre-X-cycle; +1 here.
# keepAlive loader: + 3 (KeepAlive positive + Linker/Loader negatives).
# Measured, not carried.
# HELLO-FFI localeEncoding row: + 1 (LocaleIconvOwner allowlist positive).
# Pre-existing drift absorbed with attribution (all passing, none renamed):
# + 3 from 98baa195 v5 label rows (its message: SelfCheck 300),
# + 13 from 3f11daef H2a readCharOff cases (its message: grows 13).
# 297 + 3 + 13 + 1 = 314, measured.
# HELLO-FFI iconv open/close rows: + 1 (IconvOps allowlist positive).
# HELLO-FFI fd errno row: + 1 (DeviceErrno allowlist positive).
# HELLO-FFI fd strerror row: + 1 (StrerrorOps allowlist positive).
# Pre-existing drift reconciled to exact source checks (5 checks, 4 commits):
# b3a9b42a + 1 (SafeIoOps allowlist positive),
# 8caec067 + 1 (EventManagerStore allowlist positive),
# b4ef3517 + 1 (PosixTermOps allowlist positive),
# 99309a9f + 2 (Delay allowlist positive AND TimerService-rejected negative).
# 33e43700 SelfCheck repair is count-neutral; c716df51 clock slice adds none.
# 317 + 5 = 322, measured.
# perf/specialized-con: pre-existing drift 322 -> 499 absorbed with
# attribution (all passing, none renamed, no duplicate lines; measured on
# this branch before the wiring below), plus 49 wires of
# SpecializedConPerfCheck into SelfCheck (8 singletons + 4 delegation +
# 10 factory + 3 empties + 6 accessors + 18 trace).
# Master's 548 counted 499 + 49 but missed the 48 HeapByteArrayPerfCheck
# lines (47 ok + 1 bare heapba-throughput line, unconditional since
# 46f7a4195): the true master total is 499 + 48 + 49 = 596, and the bare
# line also broke the all-ok assertion. Fixed by ok-prefixing the
# throughput line (ffimh-perf precedent).
# WT-1B ffimh on top: + 41 (invokeForeign spreader/alloc-free fast path on
# real C plus htonl/static/dynamic/open/calloc/borrow/lease regressions),
# plus polish: + 6 (adjustor-zero-called, word16-nosign, word8-nosign,
# open-mode-fd, open-mode-close, open-mode-perms).
# 596 + 41 + 6 = 643, measured.
# perf/local-letrec-loops-and-ffi: + 17 (pre-resolved DowncallPlan checks:
# 16 plan checks for abs/1L/null-fallback/dynamic/intercept/adjustor/hscore-open
# sharing/malloc-borrow-lease/dup2-errno/correctness + 1 ok ffimh-plan-perf line).
# 643 + 17 = 660, measured.
# WT-PERF-LOCAL-LOOPS true zero-allocation mh1L/mh2L + boundaries: + 16
# (1 plans-nonnull + 6 word8/word16/word32 1L boundaries + 3 signed 1L
# negatives + 3 unsigned 2L boundaries + 3 signed 2L negatives).
# 660 + 16 = 676, measured.
# WT-PERF-LOCAL-LOOPS setNativeErrno zero-alloc + fast-path asserts: + 15
# (6 1L fast + 6 2L fast + 1 addr negative + 2 alloc-bytes).
# 676 + 15 = 691, measured.
EXPECTED_CHECKS = 691


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


class RuntimeSelfCheck(unittest.TestCase):
    def test_every_self_check_passes(self) -> None:
        self.assertTrue(RTS_CLASSES.is_dir() and TEST_CLASSES.is_dir(), "run `make jvm` first")
        r = procgroup.run([java(), "-Xmx1g", "-cp", os.pathsep.join([str(RTS_CLASSES), str(TEST_CLASSES)]), "ghcjvm.rts.SelfCheck"],
                           capture_output=True, text=True, timeout=300)
        lines = [line for line in r.stdout.splitlines() if line]
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual(len(lines), EXPECTED_CHECKS, "the number of checks changed; update EXPECTED_CHECKS deliberately")
        self.assertTrue(all(line.startswith("ok ") for line in lines), r.stdout)
        for needed in ("stale reference register is detected", "stale stack slot is detected",
                       "outside the allowlist is rejected", "<clinit> is rejected",
                       "outside the runtime allowlist is rejected",
                       "KeepAlive is on the runtime allowlist",
                       "Linker outside the runtime allowlist is rejected",
                       "Loader outside the runtime allowlist is rejected",
                       "every link check finishes before any class is instantiated",
                       "unknown representation is refused",
                       "deep module import chain does not overflow",
                       "module class outside unit/module namespace is refused",
                       "final java.lang.String superclass is rejected",
                       "absent own-namespace superclass is rejected",
                       "unknown representation exits 3",
                       "final String superclass exits 5",
                       "absent superclass exits 5",
                       "SafeIoOps is on the runtime allowlist",
                       "EventManagerStore is on the runtime allowlist",
                       "PosixTermOps is on the runtime allowlist",
                       "Delay is on the runtime allowlist",
                       "TimerService outside the runtime allowlist is rejected"):
            self.assertTrue(any(needed in line for line in lines), f"missing check: {needed}")


if __name__ == "__main__":
    unittest.main()
