# SPDX-License-Identifier: Apache-2.0
"""daemon239: warm daemon epochs explicitly bind ghc-jvm-link/v3 (INV-COMP-008).

Regression: pre-fix liveDaemonEpochInputs carried no link-format version, so a
v2-era warm cache and a v3-era cache shared one epoch for the same pinned exe
SHA and handshook. Positive: the fresh v3 epoch is deterministic, well-formed,
and still traced to the live executable SHA. Negative: stale v2 fingerprints
never equal the fresh epoch, and malformed exe digests refuse (no placeholder).
The Haskell payload format is replicated from GHC/Driver/Daemon.hs source.
"""
import hashlib
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MAIN = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
DAEMON = (ROOT / "native-hs/ghcd/GHC/Driver/Daemon.hs").read_text()

EXE_A = "a" * 64
EXE_B = "b" * 64


def _literal_after(pattern, text):
    m = re.search(pattern, text)
    assert m, pattern
    return m.group(1)


def rts_abi_template():
    return _literal_after(r'deiRtsAbi = "([^"]*)" \+\+ exeHex', MAIN)


def epoch_header():
    raw = _literal_after(r'daemonEpochPayload i =\s*\n\s*"([^"]*)"', DAEMON)
    return raw.replace("\\n", "\n")


def opt_tier():
    return _literal_after(r"daemonOptTier = \"([^\"]*)\"", MAIN)


def payload(rts_abi, target="aarch64-apple-darwin"):
    fields = ["ghc-9.14.1", rts_abi, opt_tier(), target]
    return epoch_header() + "".join(f"{len(f)}:{f}\n" for f in fields)


def fingerprint(rts_abi, target="aarch64-apple-darwin"):
    return hashlib.sha256(payload(rts_abi, target).encode()).hexdigest()


def fresh(exe_hex=EXE_A, target="aarch64-apple-darwin"):
    return fingerprint(rts_abi_template() + exe_hex, target)


def stale_v2(exe_hex=EXE_A):
    # Pre-fix binding: no link version at all (and the v2-labelled variant).
    return fingerprint("jvm-rts/v1+exe-sha256:" + exe_hex)


def valid_fp(fp):
    return len(fp) == 64 and all(c in "0123456789abcdef" for c in fp)


def epoch_for_exe_hex(exe_hex):
    # Mirrors daemonEpochForExeHex: only a well-formed SHA-256 digest mints.
    return fresh(exe_hex) if valid_fp(exe_hex) else None


class Daemon239LinkV3Epoch(unittest.TestCase):
    def test_regression_stale_v2_never_handshakes_fresh_v3(self):
        self.assertIn("ghc-jvm-link/v3", rts_abi_template())
        self.assertNotIn("ghc-jvm-link/v2", rts_abi_template())
        self.assertNotEqual(stale_v2(), fresh())
        self.assertNotEqual(
            fingerprint("ghc-jvm-link/v2+jvm-rts/v1+exe-sha256:" + EXE_A), fresh())

    def test_positive_fresh_epoch_deterministic_and_sha_traced(self):
        self.assertEqual(fresh(), fresh())
        self.assertTrue(valid_fp(fresh()))
        self.assertEqual(opt_tier(), "-O1")
        # Live pinned SHA trace: a replaced binary changes the epoch.
        self.assertNotEqual(fresh(EXE_A), fresh(EXE_B))
        self.assertNotEqual(fresh(target="x86_64-pc-linux-gnu"), fresh())
        # The exe digest tail is preserved verbatim in the source binding.
        self.assertTrue(rts_abi_template().endswith("+exe-sha256:"))
        self.assertIn("toHexLower (sha256 bs)", MAIN)
        self.assertIn("getExecutablePath", MAIN)

    def test_negative_malformed_exe_digest_refuses_no_placeholder(self):
        for bad in ("unavailable", "", "A" * 64, "a" * 63, "g" * 64):
            self.assertIsNone(epoch_for_exe_hex(bad), bad)
        self.assertNotEqual(epoch_for_exe_hex(EXE_A), None)
        # Guard remains fail-closed in production source.
        self.assertIn("validDaemonEpochFingerprint exeHex", MAIN)
        self.assertIn("daemon epoch refused: unreadable executable", MAIN)


if __name__ == "__main__":
    unittest.main()
