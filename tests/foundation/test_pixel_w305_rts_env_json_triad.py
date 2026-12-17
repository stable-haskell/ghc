#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w305 slot 10): RTS Env/ErrorBelch/Json/global stores.

Regression: EnvOps overlay/tombstones grew without bound (brand-new names
past MAX_ENV_ENTRIES accepted; every unsetenv added a tombstone), Json.parse
NPEd on null input and accepted a negative depth bound, Json.render looped
forever on a cyclic value, and ErrorBelchOps refused a PURE-null %s instead
of the libc "(null)" rendering. All pinned failing-first in the durable
EnvBelchW305Check legs neg-env-tombstones-bounded, neg-env-brand-new-over-cap,
neg-json-null-input-refused, neg-json-negative-depth-refused,
neg-json-render-cycle-refused, pos-belch-null-s-libc.
Positive (+): empty-value setenv/putenv, overwrite-0 keep, unset-then-set,
NUL-truncated names, %s literal percent data, Json round-trip + depth bound,
HsVarsStore first-winner, untraced StartupTimings scopes.
Negative (-): '=' names, null Addrs, pure-nonzero/Java-null %s, multi/dangling
conversions, trailing Json input, non-stable HsVars carriers — all fail closed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/rts/src/ghcjvm/rts"; CLS = ROOT / ".build/jvm/rts"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/EnvBelchW305Check.java"
BC = ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"
POS = ("pos-env-empty-value-set", "pos-env-overwrite0-keeps", "pos-env-putenv-empty-value",
       "pos-env-nul-embedded-lookup", "pos-belch-null-s-libc", "pos-belch-msg-percent-literal",
       "pos-json-roundtrip", "pos-json-depth-bound", "pos-hsvars-first-winner",
       "pos-startup-scope-noop-double-close", "pos-env-fill-to-cap",
       "pos-env-replace-at-cap-ok", "pos-hsvars-close-clears")
NEG = ("neg-env-tombstones-bounded", "neg-env-brand-new-over-cap-refused",
       "neg-env-setenv-eq-name", "neg-env-unsetenv-eq-name", "neg-env-null-addrs-refused",
       "neg-belch-pure-nonzero-s-refused", "neg-belch-java-null-s-refused",
       "neg-belch-multi-conv-refused", "neg-json-null-input-refused",
       "neg-json-negative-depth-refused", "neg-json-render-cycle-refused",
       "neg-hsvars-nonstable-refused")
def _jdk() -> Path:
    home = os.environ.get("JAVA_HOME", "")
    if home and (Path(home) / "bin/java").is_file():
        return Path(home) / "bin/java"
    store = sorted(Path("/nix/store").glob("*temurin-bin-25*"))
    if store:
        return store[-1] / "bin/java"
    if shutil.which("java"):
        return Path(shutil.which("java"))
    raise unittest.SkipTest("no Temurin 25 JDK found")
class W305(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (CLS / "ghcjvm/rts/EnvOps.class").is_file():
            raise unittest.SkipTest("RTS classes absent; build RTS first (make rts-build-fast)")
        out = cached_javac([CHECK], classpath=[CLS], javac_bin=str(_jdk().parent / "javac"), timeout_s=300)
        cp = f"{out}:{CLS}:{BC}" if BC.is_file() else f"{out}:{CLS}"
        env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        p = subprocess.run([str(_jdk()), "--enable-native-access=ALL-UNNAMED", "-cp", cp,
                            "ghcjvm.rts.EnvBelchW305Check"],
                           capture_output=True, text=True, timeout=300, check=False, env=env)
        cls.stdout, cls.rc = p.stdout + p.stderr, p.returncode
    def test_regression_source_pins(self) -> None:
        pins = {"EnvOps.java": ["brandNew", "System.getenv(key) != null"],
                "ErrorBelchOps.java": ["stringArgBytes", '"(null)"'],
                "Json.java": ["null input", "negative depth bound", "MAX_RENDER_DEPTH", "coldTooDeep"],
                "ClosurePtrOps.java": ["(seq & 0xFFFFFFFFL) == 0L"],
                "StartupTimings.java": ["startImageLocked", "Latch before appending"]}
        for name, markers in pins.items():
            text = (SRC / name).read_text(encoding="utf-8")
            for m in markers:
                self.assertIn(m, text, f"{name}:{m}")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_legs(self) -> None:
        self.assertEqual(self.rc, 0, self.stdout[-1500:])
        self.assertIn("EnvBelchW305Check PASS", self.stdout)
        for leg in POS:
            self.assertIn(f"ok {leg}", self.stdout)
    def test_negative_fail_closed(self) -> None:
        self.assertNotIn("FAIL ", self.stdout)
        for leg in NEG:
            self.assertIn(f"ok {leg}", self.stdout)
if __name__ == "__main__":
    unittest.main()
