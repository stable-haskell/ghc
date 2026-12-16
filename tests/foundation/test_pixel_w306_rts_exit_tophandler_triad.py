# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w306-s07): RuntimeExit/TopHandler exit parity.

Regression: (1) TopHandlerOps.readMainThread resolved its LOCK snapshot
outside the lock, so a concurrent install/release churn surfaced
stale-root REFUSED (142 hits pre-fix) instead of retrying the current
root; install freed the old carrier before rooting the new one, so a
mid-swap failure stranded a freed root. (2) RtsErrorAndMonadOps.debugBelch
caught only IllegalFormatException: an argument whose toString throws
escaped and crashed the diagnostic path. (3) HsException.stampRaiseSite
used List.copyOf, which NPEs on a null frame name, crashing the raise
path. RuntimeExitOps refusal precedence (C-int range before fiber shape)
is the frozen byte-exact contract (PerfRtsRuntimeMiscB3Check) and is
pinned here as a positive, unchanged.

Positive (+): EXIT(42)/SIGNAL(15,fast) publish EXIT_REQUEST verbatim,
top-root install/read/release round-trips, placeholders are singletons,
stackOverflow renders the pinned uncaught line.
Negative (-): out-of-range code refused unpublished, null Request kind
refused, non-Weak install refused with root intact, replace-on-empty
refused, null debugBelch format refused closed.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
CLS = ROOT / ".build/jvm/rts"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RuntimeExitW306Check.java"


def _java() -> Path:
    home = os.environ.get("JAVA_HOME", "")
    if home and (Path(home) / "bin/java").is_file():
        return Path(home) / "bin/java"
    store = sorted(Path("/nix/store").glob("*temurin-bin-25*"))
    if store:
        return store[-1] / "bin/java"
    found = shutil.which("java")
    if found:
        return Path(found)
    raise unittest.SkipTest("no Temurin 25 JDK found")


class W306RtsExitTopHandlerTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (CLS / "ghcjvm/rts/RuntimeExitOps.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.out = cached_javac([CHECK], classpath=[CLS],
                               cache_root=Path(cls._tmp.name) / "cache",
                               javac_bin=str(_java().parent / "javac"), timeout_s=300)
        env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        cp = f"{cls.out}:{CLS}:{ROOT}/.build/deps/bcprov-jdk18on-1.83.jar"
        p = subprocess.run([str(_java()), "--enable-native-access=ALL-UNNAMED", "-cp", cp,
                            "ghcjvm.rts.RuntimeExitW306Check"],
                           capture_output=True, text=True, timeout=180, env=env, check=False)
        cls.stdout, cls.rc = p.stdout, p.returncode

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_regression_legs(self) -> None:
        self.assertEqual(self.rc, 0, self.stdout[-1500:])
        for leg in ("reg-top-read-race", "reg-belch-throwing-arg", "reg-stamp-null-frame"):
            self.assertIn(f"ok {leg}", self.stdout)

    def test_positive_legs(self) -> None:
        for leg in ("pos-exit-42", "pos-signal-15-fast", "pos-exit-range-first",
                    "pos-exit-nullsched", "pos-top-install-read",
                    "pos-stamp-frames", "pos-placeholders-identity",
                    "pos-top-report-stackoverflow"):
            self.assertIn(f"ok {leg}", self.stdout)

    def test_negative_legs(self) -> None:
        for leg in ("neg-exit-range-unpublished", "neg-request-null-kind",
                    "neg-top-nonweak", "neg-top-release-idem",
                    "neg-top-replace-empty", "neg-belch-null-fmt"):
            self.assertIn(f"ok {leg}", self.stdout)

    def test_source_pins(self) -> None:
        self.assertIn("Superseded", (SRC / "TopHandlerOps.java").read_text(encoding="utf-8"))
        self.assertIn("catch (RuntimeException malformed)",
                      (SRC / "RtsErrorAndMonadOps.java").read_text(encoding="utf-8"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
