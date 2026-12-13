# SPDX-License-Identifier: Apache-2.0
"""daemon239: daemon epochs bind ghc-jvm-link/v3 and the LOADED toolchain.

Regression: pre-fix the warm epoch carried no link version and hashed only
getExecutablePath per compile, so a replaced binary resealed the resident cache
under the new identity while running old code; the socket daemon keyed on path.
Positive: startup captures exe + discovered boot-jar/RTS/bcprov artifacts and
the combined content digest mints the epoch; the socket status carries that
identity. Negative: drift/unreadable artifacts refuse fail-closed (no reseal,
no placeholder), stale v2 fingerprints never handshake, and the socket client
verifies the serving daemon before compiling. Payload replicated from
GHC/Driver/Daemon.hs; toolchain fold mirrors daemonToolchainHex in GhcdMain.hs.
"""
import hashlib
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MAIN = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
DAEMON = (ROOT / "native-hs/ghcd/GHC/Driver/Daemon.hs").read_text()
PURE = (ROOT / "native-hs/codegen/PureCompilerDaemon.hs").read_text()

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


def toolchain_hex(artifacts):
    # Mirrors daemonToolchainHex: sha256 over length-prefixed label=digest folds.
    folded = "".join(f"{len(l)}:{l}={hashlib.sha256(d).hexdigest()}\n" for l, d in artifacts)
    return hashlib.sha256(folded.encode()).hexdigest()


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
        # The toolchain digest tail is preserved verbatim in the source binding.
        self.assertTrue(rts_abi_template().endswith("+toolchain-sha256:"))
        self.assertIn("toHexLower (sha256 bs)", MAIN)
        self.assertIn("getExecutablePath", MAIN)

    def test_negative_malformed_exe_digest_refuses_no_placeholder(self):
        for bad in ("unavailable", "", "A" * 64, "a" * 63, "g" * 64):
            self.assertIsNone(epoch_for_exe_hex(bad), bad)
        self.assertNotEqual(epoch_for_exe_hex(EXE_A), None)
        # Guard remains fail-closed in production source.
        self.assertIn("validDaemonEpochFingerprint exeHex", MAIN)
        self.assertIn("daemon epoch refused: unreadable executable", MAIN)

    def test_regression_startup_identity_never_reseals_on_drift(self):
        # Resident replacement: startup fingerprint retained, drift refuses,
        # and the compile path never reseals loaded code under a new path.
        self.assertIn("daemonToolchainArtifacts", MAIN)
        self.assertIn("liveFp /= startupFp", MAIN)
        self.assertIn("toolchain drift since startup; restart the daemon", MAIN)
        self.assertNotIn("rebindWarmCacheEpoch oldCache", MAIN)
        self.assertNotIn("rebindWarmCacheEpoch,", MAIN)
        self.assertNotIn("liveDaemonEpoch mtarget", MAIN)

    def test_positive_discovered_artifacts_bind_the_epoch(self):
        for env in ("GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_RTS_CLASSES",
                    "GHC_JVM_BCPROV_JAR", "ghcjvm/rts/JarMain.class"):
            self.assertIn(env, MAIN)
        base = [("exe", b"compiler-v1"), ("boot-jar", b"boot-v1"),
                ("rts", b"rts-v1"), ("bcprov", b"prov-v1")]
        base_fp = fresh(toolchain_hex(base))
        self.assertEqual(base_fp, fresh(toolchain_hex(base)))
        # Each discovered artifact alone moving changes the epoch.
        for i in range(1, 4):
            moved = list(base)
            moved[i] = (moved[i][0], moved[i][1] + b"-v2")
            self.assertNotEqual(base_fp, fresh(toolchain_hex(moved)))
        # Dropping a discovered artifact (env unset at capture) differs too.
        self.assertNotEqual(base_fp, fresh(toolchain_hex(base[:1])))

    def test_negative_socket_daemon_binds_content_and_verifies(self):
        # Socket daemon: content id (not path string), content cache keys,
        # identity in status, client verification, loud lock contention.
        self.assertIn("daemonLinkSchemaTag", PURE)
        self.assertIn("BS.readFile exePath", PURE)
        self.assertIn("companionJarCandidates exePath (takeDirectory exePath)", PURE)
        self.assertNotIn("getModificationTime path", PURE)
        self.assertIn(r'\"compiler_id\":\"', PURE)
        self.assertIn(r'\"link_schema\":3', PURE)
        self.assertIn("verifyDaemonToolchain", PURE)
        self.assertIn("daemon toolchain identity mismatch", PURE)
        self.assertIn("already served by another process", PURE)
        self.assertIn("unreadable toolchain artifact", MAIN)


if __name__ == "__main__":
    unittest.main()
