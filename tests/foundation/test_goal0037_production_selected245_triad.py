#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 selected245 triad: one shared production receipt validator.
Regression: a .build/boot-archive receipt whose token hashes its evidence,
source stamp/epoch/exe/jar all match live, but bytecode stamp is stale was
accepted before (rejected 60264a46a duplicated the check 3x, no installed
path). (+): boot-archive path via verify-receipt and direct --out sidecar
path (<jar>.producer-sha256, no producer-evidence.txt, shell-only) bind.
(-): tampered token, replaced exe/jar, stale stamps, bad epoch, and
malformed/drifted/symlinked sidecars refuse; sidecar binds preferentially.
"""
from __future__ import annotations
import hashlib, os, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import boot_archive_stamp as bs  # noqa: E402
def sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()
class Selected245Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.digests = bs.compute_digests(ROOT)
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="sel245-"); self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
    def boot_fixture(self, tag, bc=None, src=None):
        root = self.dir / tag
        ba = root / "boot-archive"; ba.mkdir(parents=True)
        jar = ba / "boot-archive.jar"; jar.write_bytes(b"selected-boot-jar\n")
        exe = root / "ghc"; exe.write_bytes(b"selected-exe\n"); exe.chmod(0o755)
        src = self.digests[bs.SOURCE_SHA_KEY] if src is None else src
        bcv = self.digests[bs.BYTECODE_SHA_KEY] if bc is None else bc
        lines = ["producer=production-boot-jar", f"exe_ghc={exe}",
                 f"exe_ghc_sha256: {sha(exe.read_bytes())}",
                 f"archive_sha256: {sha(jar.read_bytes())}",
                 f"output_bytes: {jar.stat().st_size}",
                 f"compiler_rts_source_sha256: {src}",
                 f"compiler_rts_bytecode_sha256: {bcv}"]
        ev = ba / "producer-evidence.txt"; ev.write_text("\n".join(lines) + "\n")
        (ba / "production-boot-producer-receipt.sha256").write_text(sha(ev.read_bytes()) + "\n")
        (ba / ".boot-epoch.sha256").write_text(src + "\n")
        (ba / "boot-archive.jar.sha256").write_text(sha(jar.read_bytes()) + "\n")
        return jar, exe, root, ba
    def sidecar_fixture(self, tag, body=None):
        root = self.dir / tag; root.mkdir(parents=True)
        jar = root / "boot.jar"; jar.write_bytes(b"direct-boot-jar\n")
        exe = root / "ghc"; exe.write_bytes(b"direct-exe\n"); exe.chmod(0o755)
        if body is None:
            body = (f"ghc-jvm-link=3\nexe_sha256={sha(exe.read_bytes())}\n"
                    f"jar_sha256={sha(jar.read_bytes())}\n").encode()
        (root / "boot.jar.producer-sha256").write_bytes(body)
        return jar, exe, root
    def check(self, jar, exe, build_root):
        env = dict(os.environ, ENTRYPOINT_BUILD_ROOT=str(build_root),
                   ENTRYPOINT_BOOT_SNAPSHOTS=str(self.dir / "no-snap"))
        script = 'source "$1"; REPO="$2"; entry_validate_production_boot_receipt "$3" "$4"'
        return subprocess.run(["bash", "-c", script, "_",
                               str(ROOT / "scripts/_entrypoint_common.sh"),
                               str(ROOT), str(jar), str(exe)],
                              cwd=str(ROOT), env=env, capture_output=True,
                              text=True, timeout=180)
    def assert_refused(self, res):
        self.assertNotEqual(res.returncode, 0, res.stderr)
        self.assertIn("stale production boot jar", res.stderr)
    def test_regression_stale_bytecode_stamp_refused(self):
        # Failing-first: token, source stamp, epoch, exe and jar hashes
        # all circulated correctly; only the bytecode stamp was stale.
        jar, exe, root, _ = self.boot_fixture("regr", bc="0" * 64)
        self.assert_refused(self.check(jar, exe, root))
    def test_positive_both_paths_bind(self):
        jar, exe, root, _ = self.boot_fixture("good")
        res = self.check(jar, exe, root)
        self.assertEqual(res.returncode, 0, res.stderr); self.assertIn("binds", res.stderr)
        jar, exe, root = self.sidecar_fixture("direct")
        res = self.check(jar, exe, root / "empty-build")
        self.assertEqual(res.returncode, 0, res.stderr); self.assertIn("sidecar", res.stderr)
    def test_negative_boot_receipt_refusals(self):
        def token(jar, exe, root, ba):
            (ba / "production-boot-producer-receipt.sha256").write_text("1" * 64 + "\n")
        def exe_swap(jar, exe, root, ba):
            exe.write_bytes(b"other-exe\n")
        def jar_swap(jar, exe, root, ba):
            jar.write_bytes(b"other-jar\n")
        def epoch(jar, exe, root, ba):
            (ba / ".boot-epoch.sha256").write_text("2" * 64 + "\n")
        for label, mutate in {"token": token, "exe": exe_swap, "jar": jar_swap, "epoch": epoch}.items():
            with self.subTest(label=label):
                jar, exe, root, ba = self.boot_fixture(label); mutate(jar, exe, root, ba)
                self.assert_refused(self.check(jar, exe, root))
        with self.subTest(label="stale-src"):
            jar, exe, root, _ = self.boot_fixture("stale-src", src="3" * 64)
            self.assert_refused(self.check(jar, exe, root))
        with self.subTest(label="missing-receipt"):
            jar = self.dir / "lonely.jar"; jar.write_bytes(b"lonely\n")
            exe = self.dir / "lonely-exe"; exe.write_bytes(b"exe\n")
            self.assert_refused(self.check(jar, exe, self.dir / "empty-build"))
    def test_negative_sidecar_refusals(self):
        def drift_exe(jar, exe, root):
            exe.write_bytes(b"drifted-exe\n")
        def drift_jar(jar, exe, root): jar.write_bytes(b"drifted-jar\n")
        for label, mutate in {"drift-exe": drift_exe, "drift-jar": drift_jar}.items():
            with self.subTest(label=label):
                jar, exe, root = self.sidecar_fixture(label); mutate(jar, exe, root)
                self.assert_refused(self.check(jar, exe, root / "empty-build"))
        bodies = {
            "crlf": b"ghc-jvm-link=3\r\nexe_sha256=" + b"a" * 64 + b"\r\njar_sha256=" + b"b" * 64 + b"\r\n",
            "extra-line": None, "no-final-lf": None, "upper": None, "link-v2": None}
        for label in bodies:
            with self.subTest(label=label):
                jar, exe, root = self.sidecar_fixture(label)
                good = (root / "boot.jar.producer-sha256").read_bytes()
                if label == "extra-line":
                    body = good + b"extra=1\n"
                elif label == "no-final-lf":
                    body = good.rstrip(b"\n")
                elif label == "upper":
                    body = good.replace(sha(exe.read_bytes()).encode(), b"A" * 64)
                else:
                    body = good.replace(b"ghc-jvm-link=3", b"ghc-jvm-link=2")
                (root / "boot.jar.producer-sha256").write_bytes(body)
                self.assert_refused(self.check(jar, exe, root / "empty-build"))
        with self.subTest(label="symlink"):
            jar, exe, root = self.sidecar_fixture("symlink")
            side = root / "boot.jar.producer-sha256"; target = root / "target.txt"
            target.write_bytes(side.read_bytes()); side.unlink(); side.symlink_to(target)
            self.assert_refused(self.check(jar, exe, root / "empty-build"))
        with self.subTest(label="sidecar-drift-no-fallback"):
            # A drifted sidecar binds preferentially: a valid
            # boot-archive receipt must not rescue it.
            jar, exe, root, ba = self.boot_fixture("pref")
            side = Path(str(jar) + ".producer-sha256")
            side.write_text("ghc-jvm-link=3\nexe_sha256=" + "4" * 64 +
                            "\njar_sha256=" + "5" * 64 + "\n")
            self.assert_refused(self.check(jar, exe, root))
    def test_wiring_single_shared_validator_before_work(self):
        common = (ROOT / "scripts/_entrypoint_common.sh").read_text()
        self.assertEqual(common.count("entry_validate_production_boot_receipt() {"), 1)
        self.assertIn("verify-receipt", common)
        for name, call in {"pixel.sh": 'entry_validate_production_boot_receipt "${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}" "${GHC_JVM_EXE_RESOLVED}"',
                           "nofib.sh": 'entry_validate_production_boot_receipt "${BOOT_JAR_RESOLVED}" "${EXE_GHC_BIN}"',
                           "perf-wave.sh": 'entry_validate_production_boot_receipt "${BOOT_JAR_RESOLVED}" "${EXE_GHC_BIN}"'}.items():
            text = (ROOT / "scripts" / name).read_text()
            self.assertEqual(text.count("entry_validate_production_boot_receipt"), 1, name)
            self.assertIn(call, text)
            self.assertNotIn("prod_boot_receipt_check", text)
            self.assertLess(text.index("entry_validate_installed_boot_jar"),
                            text.index(call), name)
if __name__ == "__main__":
    unittest.main()
