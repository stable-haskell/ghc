# SPDX-License-Identifier: Apache-2.0
"""daemon239: daemon epochs bind ghc-jvm-link/v3 and the LOADED toolchain.

Regression: pre-fix the warm epoch carried no link version, resealed per
compile from getExecutablePath, and startup pinned only JarMain.class of the
RTS tree, so drift in any other consumed artifact never refused. Positive:
startup captures exe + discoverJvmArtifacts(exe) (full RTS tree, boot jar,
bcprov, validator; role-prefixed unique, compiler excluded); the combined
digest mints the epoch. Negative: discovery/read failures refuse fail-closed
(no reseal, no placeholder) and stale v2 never handshakes.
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

def stale_v2(exe_hex=EXE_A):  # Pre-fix binding: no link version at all.
    return fingerprint("jvm-rts/v1+exe-sha256:" + exe_hex)

def valid_fp(fp):
    return len(fp) == 64 and all(c in "0123456789abcdef" for c in fp)

def epoch_for_exe_hex(exe_hex):  # Mirrors daemonEpochForExeHex gate.
    return fresh(exe_hex) if valid_fp(exe_hex) else None

def toolchain_hex(artifacts):  # Mirrors daemonToolchainHex fold.
    folded = "".join(f"{len(l)}:{l}={hashlib.sha256(d).hexdigest()}\n" for l, d in artifacts)
    return hashlib.sha256(folded.encode()).hexdigest()


class Daemon239LinkV3Epoch(unittest.TestCase):
    def test_regression_stale_v2_never_handshakes_fresh_v3(self):
        self.assertIn("ghc-jvm-link/v3", rts_abi_template())
        self.assertNotIn("ghc-jvm-link/v2", rts_abi_template())
        self.assertNotEqual(stale_v2(), fresh())
        self.assertNotEqual(fingerprint("ghc-jvm-link/v2+jvm-rts/v1+exe-sha256:" + EXE_A), fresh())

    def test_positive_fresh_epoch_deterministic_and_sha_traced(self):
        self.assertEqual(fresh(), fresh())
        self.assertTrue(valid_fp(fresh()))
        self.assertEqual(opt_tier(), "-O1")
        # Live pinned SHA trace: a replaced binary changes the epoch.
        self.assertNotEqual(fresh(EXE_A), fresh(EXE_B))
        self.assertNotEqual(fresh(target="x86_64-pc-linux-gnu"), fresh())
        self.assertTrue(rts_abi_template().endswith("+toolchain-sha256:"))
        self.assertIn("toHexLower (sha256 bs)", MAIN)
        self.assertIn("getExecutablePath", MAIN)

    def test_negative_malformed_exe_digest_refuses_no_placeholder(self):
        for bad in ("unavailable", "", "A" * 64, "a" * 63, "g" * 64):
            self.assertIsNone(epoch_for_exe_hex(bad), bad)
        self.assertNotEqual(epoch_for_exe_hex(EXE_A), None)
        self.assertIn("validDaemonEpochFingerprint exeHex", MAIN)
        self.assertIn("daemon epoch refused: unreadable executable", MAIN)

    def test_regression_startup_identity_never_reseals_on_drift(self):
        self.assertIn("daemonToolchainArtifacts", MAIN)
        self.assertIn("liveFp /= startupFp", MAIN)
        self.assertIn("toolchain drift since startup; restart the daemon", MAIN)
        self.assertNotIn("rebindWarmCacheEpoch oldCache", MAIN)
        self.assertNotIn("rebindWarmCacheEpoch,", MAIN)
        self.assertNotIn("liveDaemonEpoch mtarget", MAIN)

    def test_triad_full_discovered_tree_binds_the_epoch(self):
        # Source contract: full-tree discovery, compiler consed on, no
        # JarMain-only or env-optional pin remains in the capture.
        self.assertIn("import PkgCasWriter (discoverJvmArtifacts)", MAIN)
        self.assertIn("discoverJvmArtifacts exe", MAIN)
        self.assertIn('(("exe", exe) : extras)', MAIN)
        self.assertIn("Left e -> Left e", MAIN)
        self.assertNotIn("envArtifact", MAIN)
        self.assertNotIn('</> "ghcjvm/rts/JarMain.class"', MAIN)
        base = [("exe", b"compiler-v1"), ("rts:ghcjvm/rts/JarMain.class", b"JarMain-v1"),
                ("rts:ghcjvm/rts/Loader.class", b"Loader-v1"), ("rts:ghcjvm/rts/Linker.class", b"Linker-v1"),
                ("boot-jar", b"boot-v1"), ("bcprov", b"prov-v1"), ("validator", b"validator-v1")]
        base_fp = fresh(toolchain_hex(base))
        self.assertEqual(base_fp, fresh(toolchain_hex(list(base))))
        self.assertEqual(len({l for l, _ in base}), len(base))  # role-prefixed unique

        def epoch_for_discovered(discovered):
            # Mirrors daemonToolchainArtifacts: Left discovery refuses.
            return None if isinstance(discovered, str) else fresh(toolchain_hex([base[0]] + discovered))

        # Regression (exact): the pre-fix JarMain-only pin cannot see Loader
        # drift; the full-tree binding changes epoch when Loader alone moves.
        self.assertNotEqual(base_fp, fresh(toolchain_hex(
            [a if not a[0].endswith("Loader.class") else (a[0], b"Loader-v2") for a in base])))
        # Positive: every discovered artifact alone, an added tree file, and
        # a dropped artifact each change the epoch (startup pin refuses).
        for i in range(1, len(base)):
            moved = list(base)
            moved[i] = (moved[i][0], moved[i][1] + b"-v2")
            self.assertNotEqual(base_fp, fresh(toolchain_hex(moved)), base[i][0])
        self.assertNotEqual(base_fp, fresh(toolchain_hex(base + [("rts:x/New.class", b"n")])))
        self.assertNotEqual(base_fp, fresh(toolchain_hex(base[:-1])))
        self.assertNotEqual(base_fp, fresh(toolchain_hex(base[:1])))
        # Negative: discovery failure refuses (no epoch minted, no partial set).
        self.assertIsNone(epoch_for_discovered("unreadable toolchain artifact"))
        self.assertEqual(epoch_for_discovered(base[1:]), base_fp)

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
