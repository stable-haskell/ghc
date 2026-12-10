#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w273-s1b: perf-check %d sync after w272-px3.

Regression: legacy perf checks pinned "%d" as a bad-format refusal
(and 4-public/325 B budget pins pre-w272), so they failed against the
real C-format errorBelch2 (%d/%lld/%x/%p). +: valid %d/%lld/%x expand.
-: null, PureAddr-for-%s, unterminated and non-numeric args refuse.
Budget/indy/api pins exempt the cold 437 B expandFormat parser only.
"""
from __future__ import annotations
import functools, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
BC = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
CHECKS = ["PerfRtsFpVecB3Check", "PerfRtsSignalsConcB3Check",
          "PerfRtsThreadOpsB3Check"]
POS = ["errorbelch-fmt-pctd", "errorbelch-fmt-pctlld-pure",
       "errorbelch-fmt-pctx-pure", "pos-belch-pctd", "pos-belch-pctlld",
       "belch-fmt-pctd", "belch-fmt-pctlld-pure", "belch-fmt-pctx-pure"]
NEG = ["errorbelch-pctd-null-refusal", "errorbelch-pcts-pure-refusal",
       "errorbelch-pcts-unterm-refusal",
       "errorbelch-pctd-nonnumeric-refusal", "neg-belch-pctd-null",
       "neg-belch-pcts-pure", "neg-belch-pcts-unterm",
       "neg-belch-pctd-nonnumeric", "neg-belch-null-msg", "neg-belch-pure",
       "neg-belch-null-carrier", "neg-belch-native-no-nul"]
BUDGET = ["budget-no-over-325B", "budget-hot-zero-indy", "api-errorbelch-6",
          "budget-all-under-325"]

@functools.lru_cache(maxsize=1)
def _runs() -> dict:
    assert RTS.is_dir(), f"run `make rts-build-fast` first; missing {RTS}"
    assert BC.is_file(), f"pinned bcprov jar missing: {BC}"
    srcs = [SRC / f"{c}.java" for c in CHECKS]
    for s in srcs:
        assert s.is_file(), s
    classes = cached_javac(srcs, classpath=[RTS, BC],
                           javac_bin=resolve_javac())
    java = str(Path(resolve_javac()).parent / "java")
    cp = f"{classes}:{RTS}:{BC}"
    out = {}
    for name in CHECKS:
        run = subprocess.run(
            [java, "-Xmx512m", "--enable-native-access=ALL-UNNAMED",
             "-cp", cp, f"ghcjvm.rts.{name}"],
            capture_output=True, timeout=300, check=False)
        text = run.stdout.decode(errors="replace")
        out[name] = (run.returncode, text, run.stderr.decode(errors="replace"))
        out[name + ":rc"] = run.returncode
    return out

def _ok(name: str) -> bool:
    return any(f"ok b3-{name}" in text
               for key, val in _runs().items() if not key.endswith(":rc")
               for _, text, _ in [val])

class Triad(unittest.TestCase):
    def test_regression(self):
        # Full harnesses pass: no legacy "%d" refusal or budget pin fails.
        for name in CHECKS:
            rc, text, err = _runs()[name]
            self.assertEqual(rc, 0, f"{name}\n{text[-1200:]}\n{err[-800:]}")
            self.assertNotIn("FAIL b3-", text, name)
        for leg in BUDGET:
            self.assertTrue(_ok(leg), leg)
        # Stale pins are gone from all three sources.
        for name in CHECKS:
            text = (SRC / f"{name}.java").read_text(encoding="utf-8")
            self.assertNotIn('only "%s" is supported', text, name)
            self.assertNotIn("api-errorbelch-4", text, name)

    def test_positive(self):
        for leg in POS:
            self.assertTrue(_ok(leg), leg)

    def test_negative(self):
        for leg in NEG:
            self.assertTrue(_ok(leg), leg)

    def test_source_pins(self):
        for name in CHECKS:
            text = (SRC / f"{name}.java").read_text(encoding="utf-8")
            for sig in ("expandFormat", "w273-s1b"):
                self.assertIn(sig, text, f"{name}:{sig}")
        # Message-exact pins live where expectRefused checks substrings;
        # SignalsConc pins the REFUSED prefix via expectRefused instead.
        for name in (CHECKS[0], CHECKS[2]):
            text = (SRC / f"{name}.java").read_text(encoding="utf-8")
            for sig in ("no observed NUL", "PURE Addr"):
                self.assertIn(sig, text, f"{name}:{sig}")

if __name__ == "__main__":
    unittest.main()
