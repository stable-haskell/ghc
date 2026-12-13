# SPDX-License-Identifier: Apache-2.0
"""pure245: PureCompilerDaemon trust identity is one full SHA-256.

Regression: pre-fix identity was a truncated 48-bit hash of exe plus
guessed companions only, so editing loose RTS/boot/bcprov artifacts
the daemon preloads left it unchanged and the resident daemon kept
serving. Positive: retained identity folds SHA-256 of the actual
loaded exe, boot, stored-links, bcprov and every loose RTS/native/
licenses file. Negative: unreadable refuses, drift refuses at the
compile boundary before cache lookup, identity never reseals.
"""
import hashlib
import re
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PURE = (ROOT / "native-hs/codegen/PureCompilerDaemon.hs").read_text()

FILES = [("boot-archive", ".build/boot-archive/boot-archive.jar"),
         ("boot-links-stored", ".build/boot-archive/boot-links-stored.jar"),
         ("bcprov", ".build/deps/bcprov-jdk18on-1.83.jar")]
DIRS = [("rts", ".build/jvm/rts"), ("native", ".build/boot-archive/native"),
        ("licenses", ".build/boot-archive/licenses")]
EXE = b"exe-v1"


def sha(data):
    return hashlib.sha256(data).hexdigest()


def old_identity(exe_bytes, companions=()):
    # Pre-fix replica: 48-bit truncated hash of tag+exe+companions.
    h = 14695981039346656037
    for b in b"ghc-jvm-link/3" + exe_bytes + b"".join(companions):
        h = ((h ^ b) * 1099511628211) % (1 << 64)
    return f"{h & 0xFFFFFFFFFFFF:012x}"


def identity(root, exe_bytes=EXE):
    rows = [("exe", sha(exe_bytes))]
    for label, rel in FILES:
        rows.append((label, sha((root / rel).read_bytes())))
    for label, rel in DIRS:
        base = root / rel
        rels = sorted(q.relative_to(base).as_posix()
                      for q in base.rglob("*") if q.is_file())
        rows += [(f"{label}/{r}", sha((base / r).read_bytes())) for r in rels]
    folded = "".join(f"{len(l)}:{l}={h}\n" for l, h in rows)
    return sha(folded.encode())


SAMPLES = [".build/jvm/rts/ghcjvm/rts/JarMain.class",
           ".build/jvm/rts/ghcjvm/rts/Loader.class",
           ".build/boot-archive/native/native.json",
           ".build/boot-archive/licenses/NOTICE"]


def make_tree(root):
    for rel in [r for _l, r in FILES] + SAMPLES:
        p = root / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_bytes(b"v1:" + rel.encode())
    return root


class Pure245Identity(unittest.TestCase):
    def test_regression_old_identity_ignored_real_drift(self):
        with tempfile.TemporaryDirectory() as td:
            root = make_tree(Path(td))
            before_old, before = old_identity(EXE), identity(root)
            # Drift every artifact the daemon actually preloads.
            for _label, rel in FILES:
                (root / rel).write_bytes(b"v2")
            (root / ".build/jvm/rts/ghcjvm/rts/Loader.class").write_bytes(b"v2")
            # Pre-fix identity never read those files: unchanged.
            self.assertEqual(before_old, old_identity(EXE))
            self.assertEqual(len(before_old), 12)
            # New identity is a full digest and moves.
            self.assertEqual(len(before), 64)
            self.assertNotEqual(before, identity(root))

    def test_positive_each_artifact_drift_changes_identity(self):
        targets = [r for _l, r in FILES] + SAMPLES
        with tempfile.TemporaryDirectory() as td:
            root = make_tree(Path(td))
            base = identity(root)
            self.assertEqual(base, identity(root))
            self.assertEqual(base, identity(root, EXE))
            self.assertNotEqual(base, identity(root, b"exe-v2"))
            for rel in targets:
                p = root / rel
                orig = p.read_bytes()
                p.write_bytes(orig + b"-v2")
                self.assertNotEqual(base, identity(root), rel)
                p.write_bytes(orig)
            self.assertEqual(base, identity(root))

    def test_positive_directory_membership_changes_identity(self):
        with tempfile.TemporaryDirectory() as td:
            root = make_tree(Path(td))
            base = identity(root)
            extra = root / ".build/jvm/rts/ghcjvm/rts/Extra.class"
            extra.write_bytes(b"extra")
            self.assertNotEqual(base, identity(root))
            extra.unlink()
            self.assertEqual(base, identity(root))
            (root / ".build/jvm/rts/ghcjvm/rts/Loader.class").unlink()
            self.assertNotEqual(base, identity(root))

    def test_negative_missing_artifact_refuses(self):
        with tempfile.TemporaryDirectory() as td:
            root = make_tree(Path(td))
            (root / ".build/deps/bcprov-jdk18on-1.83.jar").unlink()
            with self.assertRaises(FileNotFoundError):
                identity(root)
            self.assertIn("unreadable toolchain artifact", PURE)
            self.assertIn("daemon identity refused:", PURE)

    def test_negative_source_boundary_and_no_reseal(self):
        self.assertIn("import PkgCasHash (sha256, sha256Checked, toHexLower)", PURE)
        for gone in ("fnv1aHex12", "fingerprintFingerprints", "getFileHash", "FNV", "MD5"):
            self.assertNotIn(gone, PURE, gone)
        for label in ("exe", "boot-archive", "boot-links-stored", "bcprov",
                      "rts", "native", "licenses"):
            self.assertIn(f'"{label}"', PURE, label)
        for rel in [r for _l, r in FILES + DIRS]:
            self.assertIn(rel, PURE, rel)
        self.assertIn('label ++ "/" ++ rel', PURE)
        # Startup capture retained once; never rewritten (no reseal).
        self.assertIn("newIORef startupIdentity", PURE)
        self.assertNotIn("writeIORef identityRef", PURE)
        # Compile boundary rechecks BEFORE jar-cache lookup / runner.
        self.assertLess(PURE.index("retainedHex == liveHex"),
                        PURE.index("lookupJarCache jarCache key"))
        self.assertLess(PURE.index("live <- daemonArtifactIdentity repo"),
                        PURE.index("lookupJarCache jarCache key"))
        self.assertIn("daemon toolchain identity drift since startup", PURE)
        # Status carries the full retained identity; routing bounded.
        self.assertIn('either (const "unavailable") id retained', PURE)
        self.assertIn("verifyDaemonToolchain locateRepo cfg sockPath", PURE)
        self.assertIn("daemon toolchain identity mismatch", PURE)
        self.assertEqual(re.search(r"maxDaemonCompilerIdLen = (\d+)", PURE).group(1), "16")
        self.assertIn("BS.readFile exePath", PURE)


if __name__ == "__main__":
    unittest.main()
