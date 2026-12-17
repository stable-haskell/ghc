#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w308): RTS Posix sigset/shm signo and name guards.

Regression: SigsetOps narrowed the long signo lane with a bare
(int) cast, so 2^32+2 silently deleted/queried SIGINT, and Darwin
libc reads alias bits for signo 0/32 instead of EINVAL; ShmOps
compared signed Java bytes against 0x20, rejecting every name byte
>= 0x80 (UTF-8) as a control byte.
Positive (+): sigfillset/sigdelset/sigismember round-trip, plain
portable shm names open/unlink, killpg self-probe, getgroups(0)
sizing, ticker signal/stopTimer preserve errno.
Negative (-): signo 0, the nsig bound, neg-overflow and huge signos
refuse before any downcall (set and errno kept); malformed shm names
answer -1/EINVAL pre-downcall; shm mode outside word16, killpg/raise
lanes outside int32, and getgroups negative/short spans refuse.
"""
from __future__ import annotations
import functools, os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PosixSigShmW308Check.java"
REG = ("reg-sigdelset-trunc-refused", "reg-sigdelset-trunc-errno-kept",
       "reg-sigdelset-trunc-set-kept", "reg-sigismember-trunc-refused",
       "reg-portable-highbyte")
POS = ("pos-sigfillset", "pos-sigismember-filled", "pos-sigdelset",
       "pos-portable-plain", "pos-shm-open-highbyte", "pos-shm-unlink-highbyte",
       "pos-killpg-self-probe", "pos-getgroups-sizing", "pos-ticker-signal",
       "pos-ticker-stop")
NEG = ("neg-sigdelset-neg-overflow", "neg-sigismember-huge",
       "neg-sigismember-zero", "neg-sigdelset-bound", "neg-portable-slash",
       "neg-portable-control", "neg-portable-dotdot", "neg-portable-noslash",
       "pos-shm-unlink-malformed", "neg-shm-mode-range",
       "neg-killpg-pgid-overflow", "neg-raise-sig-overflow",
       "neg-getgroups-negative", "neg-getgroups-short-span")


@functools.lru_cache(maxsize=1)
def _probe() -> dict:
    out = {}
    javac = resolve_javac()
    classes = cached_javac([CHECK], classpath=[RTS], javac_bin=javac)
    java = str(Path(javac).parent / "java")
    env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
    env.pop("JAVA_TOOL_OPTIONS", None)
    run = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-cp",
         f"{classes}:{RTS}", "ghcjvm.rts.PosixSigShmW308Check"],
        cwd=str(ROOT), capture_output=True, timeout=180, env=env, check=False)
    text = run.stdout.decode(errors="replace") + run.stderr.decode(errors="replace")
    assert run.returncode == 0, text[-2000:]
    assert "W308-OK" in text, text[-2000:]
    for line in text.splitlines():
        if line.startswith(("PASS ", "FAIL ")):
            out[line.split()[1]] = line.startswith("PASS")
    return out


class W308RtsPosixSigShmTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS / "ghcjvm" / "rts" / "PosixShmOps.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")

    def need(self, *names):
        out = _probe()
        for n in names:
            self.assertTrue(out.get(n), n)

    def test_regression(self):
        self.need(*REG)

    def test_positive(self):
        self.need(*POS)

    def test_negative(self):
        self.need(*NEG)

    def test_source_pins(self):
        sig = (SRC / "PosixSigsetOps.java").read_text(encoding="utf-8")
        self.assertIn("static int checkedSigno(long signo)", sig)
        self.assertIn("SignalHandlerStore.nsig()", sig)
        self.assertNotIn("invokeSigdelset(state, buf, (int) signo)", sig)
        self.assertNotIn("invokeSigismember(state, buf, (int) signo)", sig)
        shm = (SRC / "PosixShmOps.java").read_text(encoding="utf-8")
        self.assertIn("(ch & 0xff) < 0x20", shm)
        self.assertNotIn("ch < 0x20 ||", shm)


if __name__ == "__main__":
    unittest.main()
