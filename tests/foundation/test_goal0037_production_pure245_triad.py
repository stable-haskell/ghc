# SPDX-License-Identifier: Apache-2.0
"""pure245: PureCompilerDaemon trust identity is one full SHA-256.
Regression: pre-fix identity (48-bit exe+companions hash) ignored every
loose RTS/boot/bcprov artifact the daemon preloads; the repair also
mis-sequenced directory rows, used the frame payload out of scope,
omitted the non-Darwin SHA256 linker leg, and excluded the Stage-2
worker. Positive: identity folds exe, boot, stored-links, bcprov,
every loose file under rts/native/licenses and, when configured, the
stage2-worker binary. Negative: unreadable/configured-but-missing
refuses, drift refuses before cache lookup/worker dispatch and at
worker spawn, identity never reseals.
"""
import hashlib, re, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PURE = (ROOT / "native-hs/codegen/PureCompilerDaemon.hs").read_text()
MAKE = (ROOT / "Makefile").read_text()
FILES = [("boot-archive", ".build/boot-archive/boot-archive.jar"),
         ("boot-links-stored", ".build/boot-archive/boot-links-stored.jar"),
         ("bcprov", ".build/deps/bcprov-jdk18on-1.83.jar")]
DIRS = [("rts", ".build/jvm/rts"), ("native", ".build/boot-archive/native"),
        ("licenses", ".build/boot-archive/licenses")]
EXE = b"exe-v1"
SAMPLES = [".build/jvm/rts/ghcjvm/rts/JarMain.class", ".build/jvm/rts/ghcjvm/rts/Loader.class",
           ".build/boot-archive/native/native.json", ".build/boot-archive/licenses/NOTICE"]

def sha(data):
    return hashlib.sha256(data).hexdigest()

def old_identity(exe_bytes, companions=()):
    # Pre-fix replica: 48-bit truncated hash of tag+exe+companions.
    h = 14695981039346656037
    for b in b"ghc-jvm-link/3" + exe_bytes + b"".join(companions):
        h = ((h ^ b) * 1099511628211) % (1 << 64)
    return f"{h & 0xFFFFFFFFFFFF:012x}"

def identity(root, exe_bytes=EXE, worker_bytes=None):
    rows = [("exe", sha(exe_bytes))]
    rows += [(l, sha((root / r).read_bytes())) for l, r in FILES]
    for label, rel in DIRS:
        base = root / rel
        rels = sorted(q.relative_to(base).as_posix() for q in base.rglob("*") if q.is_file())
        rows += [(f"{label}/{r}", sha((base / r).read_bytes())) for r in rels]
    if worker_bytes is not None:
        rows.append(("stage2-worker", sha(worker_bytes)))
    return sha("".join(f"{len(l)}:{l}={h}\n" for l, h in rows).encode())

def make_tree(root):
    for rel in [r for _l, r in FILES] + SAMPLES:
        p = root / rel; p.parent.mkdir(parents=True, exist_ok=True); p.write_bytes(b"v1:" + rel.encode())
    return root

class Pure245Identity(unittest.TestCase):
    def test_regression_old_identity_ignored_real_drift(self):
        with tempfile.TemporaryDirectory() as td:
            root = make_tree(Path(td)); before_old, before = old_identity(EXE), identity(root)
            for _l, rel in FILES: (root / rel).write_bytes(b"v2")
            (root / ".build/jvm/rts/ghcjvm/rts/Loader.class").write_bytes(b"v2")
            self.assertEqual(before_old, old_identity(EXE)); self.assertEqual(len(before_old), 12)
            self.assertEqual(len(before), 64); self.assertNotEqual(before, identity(root))
            # Worker-blind fold ignores a replaced worker; pinning moves it.
            self.assertNotEqual(identity(root, EXE, b"worker-v1"), identity(root, EXE, b"worker-v2"))
            self.assertEqual(identity(root), identity(root, EXE, None))

    def test_positive_each_artifact_and_membership(self):
        targets = [r for _l, r in FILES] + SAMPLES
        with tempfile.TemporaryDirectory() as td:
            root = make_tree(Path(td)); base = identity(root)
            self.assertEqual(base, identity(root)); self.assertEqual(base, identity(root, EXE))
            self.assertNotEqual(base, identity(root, b"exe-v2"))
            self.assertEqual(identity(root, EXE, b"w1"), identity(root, EXE, b"w1"))
            self.assertNotEqual(base, identity(root, EXE, b"w1"))  # configured row folds last
            for rel in targets:
                p = root / rel; orig = p.read_bytes(); p.write_bytes(orig + b"-v2")
                self.assertNotEqual(base, identity(root), rel); p.write_bytes(orig)
            self.assertEqual(base, identity(root))
            extra = root / ".build/jvm/rts/ghcjvm/rts/Extra.class"; extra.write_bytes(b"x")
            self.assertNotEqual(base, identity(root)); extra.unlink()
            self.assertEqual(base, identity(root))
            (root / ".build/jvm/rts/ghcjvm/rts/Loader.class").unlink()
            self.assertNotEqual(base, identity(root))

    def test_negative_missing_artifact_refuses(self):
        with tempfile.TemporaryDirectory() as td:
            root = make_tree(Path(td)); (root / ".build/deps/bcprov-jdk18on-1.83.jar").unlink()
            with self.assertRaises(FileNotFoundError): identity(root)
            with self.assertRaises(FileNotFoundError): identity(root, EXE, (root / "no-worker").read_bytes())
            for s in ("unreadable toolchain artifact", "daemon identity refused:",
                      'readArtifactHex "stage2-worker" path'): self.assertIn(s, PURE)

    def test_negative_source_boundary_no_reseal_and_compile_fixes(self):
        # Failing-first compile fixes: sequenced rows, explicit payload, linker leg.
        self.assertIn("Right rels -> sequence <$> mapM readOne rels", PURE)
        self.assertNotIn("Right rels -> mapM readOne rels", PURE)
        self.assertIn("serveCompile payload retainedHex bootCache", PURE)
        self.assertIn("serveCompile :: BS.ByteString -> String -> PreloadedBootCache -> IO ()", PURE)
        seg = MAKE.split("native-classfile-writer-check-build:")[1].split("\nnative-classfile-writer-check:")[0]
        self.assertEqual(seg.count("$(CAS_CRYPTO_LD)"), 2)
        self.assertIn("CAS_CRYPTO_LD := $(if $(filter Darwin", MAKE)
        self.assertIn("import PkgCasHash (sha256, sha256Checked, toHexLower)", PURE)
        for gone in ("fnv1aHex12", "fingerprintFingerprints", "getFileHash", "FNV", "MD5"):
            self.assertNotIn(gone, PURE, gone)
        for label in ("exe", "boot-archive", "boot-links-stored", "bcprov", "rts", "native", "licenses", "stage2-worker"):
            self.assertIn(f'"{label}"', PURE, label)
        for rel in [r for _l, r in FILES + DIRS]: self.assertIn(rel, PURE, rel)
        for s in ('label ++ "/" ++ rel', "newIORef startupIdentity",
                  "daemon toolchain identity drift since startup", "wpContentPin = pin",
                  "stage2 worker executable drift since pool creation",
                  'either (const "unavailable") id retained',
                  "verifyDaemonToolchain locateRepo cfg sockPath",
                  "daemon toolchain identity mismatch", "BS.readFile exePath"):
            self.assertIn(s, PURE)
        self.assertNotIn("writeIORef identityRef", PURE)
        # Boundary recheck precedes cache lookup and worker dispatch; spawn pin precedes spawn.
        live = PURE.index("live <- daemonArtifactIdentity repo")
        self.assertLess(PURE.index("retainedHex == liveHex"), PURE.index("lookupJarCache jarCache key"))
        self.assertLess(live, PURE.index("lookupJarCache jarCache key"))
        self.assertLess(live, PURE.index("tryStage2Worker stage2Pool"))
        spawn = PURE.split("spawnWorker :: WorkerPool")[1].split("spawnWorkerUnchecked :: WorkerPool")[0]
        self.assertLess(spawn.index("livePin /= wpContentPin pool"), spawn.index("spawnWorkerUnchecked pool"))
        self.assertEqual(re.search(r"maxDaemonCompilerIdLen = (\d+)", PURE).group(1), "16")

if __name__ == "__main__":
    unittest.main()
