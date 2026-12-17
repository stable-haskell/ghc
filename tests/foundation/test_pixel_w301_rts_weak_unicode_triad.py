#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w301 weak/unicode/addr-copy RTS lanes.

Regression: byte-lane AddrCopyOps spans (fpsCount/fpsMaximum/fpsMinimum/
sbsElemIndex over STATIC and NATIVE Addr#) refused the STATIC virtual
NUL terminator and the NATIVE envelope pad tail with -1/Long.MIN_VALUE,
although copyAddrToAddr# admits both readable spans and the scalar pad
doctrine reads pad bytes (and the terminator slot) as zero. Fix
(AddrCopyOps.resolveSpan): byte-lane explicit lengths admit
terminator/pad (byteAt reads zero there, never storage); the UTF-8 lane
keeps its pinned logical-only bound (Utf8Primitives49Check contract:
over-long C lengths refuse, never a guessed verdict) and strlen (toEnd)
stays logical-length; the fpsCount SWAR loop stays inside the payload
array and leaves the terminator slot to the scalar tail.
Positive: exact spans, multibyte UTF-8, SWAR-boundary spans, copy,
weak mk/pass/explicit-finalize, WeakFamily poll, aligned atomic exchange.
Negative: past-terminator/past-envelope lengths, negative lengths, bad
needles, null/pure carriers refuse closed; unaligned pointer-atomic
exchange stays pinned-refused. Weak lanes (heap_weak/fptr02 surface):
300 creations bounce YIELD never FAULT, a rooted key survives the pass,
a no-action explicit finalize sweeps the registry.
"""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/WeakAddrW301Check.java"
SRC = ROOT / "jvm/rts/src/ghcjvm/rts/AddrCopyOps.java"
_CACHE: dict[str, str] = {}


def _java() -> str:
    found = shutil.which("java")
    if not found:
        raise unittest.SkipTest("no java available")
    return found


def _run() -> str:
    if "out" in _CACHE:
        return _CACHE["out"]
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "JarMain.class").is_file():
        raise unittest.SkipTest("built RTS classes unavailable; run make rts-build-fast")
    classes = cached_javac([CHECK, SRC], classpath=[RTS_CLASSES])
    cp = f"{classes}:{RTS_CLASSES}"
    proc = subprocess.run(
        [_java(), "--enable-native-access=ALL-UNNAMED", "-cp", cp,
         "ghcjvm.rts.WeakAddrW301Check"],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
        timeout=180, check=False, cwd=str(ROOT))
    if proc.returncode != 0:
        raise AssertionError(f"w301 check rc={proc.returncode}:\n"
                               f"{(proc.stdout + proc.stderr)[-4000:]}")
    _CACHE["out"] = proc.stdout
    return proc.stdout


class W301TriadTests(unittest.TestCase):
    def _expect(self, *tokens: str) -> None:
        out = _run()
        for token in tokens:
            self.assertIn(f"ok w301: {token}", out)

    def test_regression(self) -> None:
        self._expect(
            "regression-fpscount-terminator",
            "regression-sbs-terminator",
            "regression-fpsmin-terminator",
            "regression-fpsmax-terminator",
            "regression-fpscount-swar-boundary",
            "regression-sbs-swar-boundary",
            "regression-fpscount-pad",
            "regression-sbs-pad",
            "regression-weak-trigger-yield-not-fault",
        )
        self.assertIn("W301_PROBE_PASS", _run())

    def test_positive(self) -> None:
        self._expect(
            "positive-utf8-exact",
            "positive-strlen-static",
            "positive-strlen-native-logical",
            "positive-utf8-multibyte",
            "positive-fpscount-exact",
            "positive-copy-exact",
            "positive-weak-mk",
            "positive-weak-registry-size",
            "positive-weak-pass-deaths",
            "positive-weak-pass-actions-frozen",
            "positive-weak-explicit-noaction",
            "positive-family-skips-blocked",
            "positive-family-forgets-done",
            "positive-atomic-aligned-null",
        )

    def test_negative(self) -> None:
        self._expect(
            "negative-utf8-terminator-pinned",
            "negative-utf8primitives-terminator-pinned",
            "negative-utf8-pad-pinned",
            "negative-utf8-past-terminator",
            "negative-fpscount-past-terminator",
            "negative-sbs-past-terminator",
            "negative-utf8-negative-len",
            "negative-fpscount-bad-needle",
            "negative-sbs-bad-needle",
            "negative-utf8-null",
            "negative-utf8-pure",
            "negative-utf8-past-envelope",
            "negative-fpscount-past-envelope",
            "negative-atomic-unaligned-pinned",
        )


if __name__ == "__main__":
    unittest.main()
