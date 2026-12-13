#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""bootepoch239 triad: INV-COMP-008 ghc-jvm-link 2->3 cache epoch.

Regression (fails before): a unified stamp recorded under the retired ghc-jvm-link v2 / unified-toolchain-v2 sentinel validated fresh, so a stale boot archive, validation receipt or warm copy could be reused. The v3 sentinel (carrying ghc-jvm-link/3) is folded into the existing compiler_rts_* stamp keys, and the manifest profile always binds ghc_jvm_link_schema=3 inside the existing boot-archive-manifest/2 keys.
Positive: v3 round-trip fresh; legacy digest historical; epoch bound when absent or already 3. Negative: v2 stamps stale; emit refuses any other epoch (and duplicates); refresh overrides a stale carried epoch.
239b: carried DEMO receipt (schema-1 JSON, no compiler_rts_* keys) is reuse-gated before cp; allowlisted .boot-epoch.sha256 written, guarded.
239c (issue 6): loose-or-jar fallback ignored shipped ghc-jvm-rts.jar drift whenever loose classes existed; both consumed forms are now bound, corrupt jars fail closed beside loose classes, split-compiler caches stay excluded in unified mode.
"""
from __future__ import annotations
import json, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import boot_archive_stamp as bs  # noqa: E402
import emit_boot_archive_manifest as em  # noqa: E402
import refresh_boot_archive as rb  # noqa: E402

UNI = b"module MstgToJvmClass where\n"; RTS = b"class Rts {}\n"
HEX = "a" * 64
V2_SENTINEL = ("unified-toolchain-v2:native-hs/*+jvm/rts/src+jvm/validator/src",
               b"unified-toolchain-v2\n")

def _w(root: Path, rel: str, data: bytes) -> None:
    p = root / rel; p.parent.mkdir(parents=True, exist_ok=True); p.write_bytes(data)

def _unified(root: Path) -> None:
    _w(root, "native-hs/mstg/MstgToJvmClass.hs", UNI)
    _w(root, "jvm/rts/src/ghcjvm/rts/Rts.java", RTS)

def _v2_source() -> str:
    return bs.digest_entries([V2_SENTINEL,
        ("native-hs/mstg/MstgToJvmClass.hs", UNI),
        ("jvm/rts/src/ghcjvm/rts/Rts.java", RTS)])

class BootEpoch239Triad(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(); self.addCleanup(self._tmp.cleanup)
        self.base = Path(self._tmp.name)
        self.root = self.base / "unified"; self.root.mkdir(); _unified(self.root)

    def _emit_argv(self, out: Path, extra: list[str]) -> list[str]:
        idx = self.base / "bootlib.index.json"
        idx.write_text(json.dumps({"docs": [{"path": "docs/Main.jstg.json", "sha256": HEX}]}), encoding="utf-8")
        arch = self.base / "boot-archive.jar"
        with zipfile.ZipFile(arch, "w") as z:
            z.writestr("META-INF/MANIFEST.MF", "Manifest-Version: 1.0\n"); z.writestr("Main.class", b"\xca\xfe\xba\xbe"); z.writestr("Main.link.json", b'{"version":3}')
        return ["--index-index-json", str(idx), "--archive", str(arch), "--archive-sha256", HEX,
            "--index-sha256", "b" * 64, "--frontend-sha256", "c" * 64, "--ghc-version", "9.14.1",
            "--jdk-profile", "temurin-25", "--writer-version", "test", "--producer", "native",
            "--producer-receipt-sha256", "d" * 64, "--feature-sha256", "e" * 64,
            "--producer-input", f"compiler.jar={'f' * 64}", "--producer-input", f"rts.jar={'1' * 64}",
            "--producer-input", f"bcprov.jar={'2' * 64}", "--profile-key", "jdk_profile=temurin-25", *extra, "--out", str(out)]

    def test_regression_v2_stamp_is_stale_not_fresh(self):
        v2 = _v2_source()
        self.assertNotEqual(bs.compute_digests(self.root)[bs.SOURCE_SHA_KEY], v2)
        ev = self.base / "ev.txt"
        ev.write_text(bs.stamp_evidence_text("producer x\n", {bs.SOURCE_SHA_KEY: v2, bs.BYTECODE_SHA_KEY: v2}),
            encoding="utf-8")
        self.assertEqual(bs.check(ev, self.root)["status"], bs.STATUS_STALE)

    def test_positive_v3_sentinel_digest_and_roundtrip_fresh(self):
        self.assertEqual(bs.LINK_SCHEMA_VERSION, 3)
        self.assertIn("ghc-jvm-link/3", bs.UNIFIED_SENTINEL[0])
        self.assertIn(b"ghc-jvm-link/3", bs.UNIFIED_SENTINEL[1])
        expected = bs.digest_entries([bs.UNIFIED_SENTINEL, ("native-hs/mstg/MstgToJvmClass.hs", UNI), ("jvm/rts/src/ghcjvm/rts/Rts.java", RTS)])
        self.assertEqual(bs.compute_digests(self.root)[bs.SOURCE_SHA_KEY], expected)
        ev = self.base / "ev.txt"; ev.write_text("producer x\n", encoding="utf-8")
        closure = self.base / "closure"; closure.mkdir()
        bs.stamp(ev, self.root, closure)
        self.assertEqual(bs.check(ev, self.root, closure)["status"], bs.STATUS_FRESH)

    def test_positive_legacy_digest_unchanged(self):
        root = self.base / "legacy"; root.mkdir()
        _w(root, "jvm/compiler/src/C.java", b"class C {}\n")
        _w(root, "jvm/rts/src/ghcjvm/rts/Rts.java", RTS)
        expected = bs.digest_entries([("jvm/compiler/src/C.java", b"class C {}\n"),
            ("jvm/rts/src/ghcjvm/rts/Rts.java", RTS)])
        self.assertEqual(bs.compute_digests(root)[bs.SOURCE_SHA_KEY], expected)

    def test_positive_emit_binds_epoch_absent_or_3_no_new_key(self):
        for label, extra in [("absent", []), ("three", ["--profile-key", "ghc_jvm_link_schema=3"])]:
            out = self.base / f"manifest-{label}.json"
            self.assertEqual(em.main(self._emit_argv(out, extra)), 0)
            doc = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(doc["manifest"], "boot-archive-manifest/2")
            self.assertEqual(list(doc), sorted(em.MANIFEST_KEYS))
            self.assertEqual(doc["profile"]["ghc_jvm_link_schema"], "3")

    def test_negative_emit_refuses_retired_or_bogus_epoch(self):
        for label, extra in [("v2", ["--profile-key", "ghc_jvm_link_schema=2"]),
                             ("v99", ["--profile-key", "ghc_jvm_link_schema=99"]),
                             ("dup", ["--profile-key", "ghc_jvm_link_schema=3",
                                      "--profile-key", "ghc_jvm_link_schema=3"])]:
            out = self.base / f"bad-{label}.json"
            with self.assertRaises(SystemExit) as cm:
                em.main(self._emit_argv(out, extra))
            self.assertEqual(cm.exception.code, 2, label)
            self.assertFalse(out.exists(), label)

    def test_negative_refresh_overrides_stale_carried_epoch(self):
        rows = rb.profile_entries(
            {"ghc_jvm_link_schema": "2", "jdk_profile": "temurin-25"}, None)
        self.assertEqual([v for k, v in rows if k == "ghc_jvm_link_schema"], ["3"])
        self.assertNotIn("frontend_flags", [k for k, _ in rows])

    def test_regression_jar_drift_binds_beside_loose_classes(self):
        # Regression (fails before): loose-or-jar `or` never read the shipped jar.
        _w(self.root, ".build/jvm/rts/Rts.class", b"loose-v1")
        jar = self.root / ".build/jvm/ghc-jvm-rts.jar"; jar.parent.mkdir(parents=True, exist_ok=True)
        def _jar(data: bytes) -> None:
            with zipfile.ZipFile(jar, "w") as z: z.writestr("ghcjvm/rts/Rts.class", data)
        _jar(b"jar-v1"); ev = self.base / "ev239c.txt"; ev.write_text("producer x\n", encoding="utf-8")
        bs.stamp(ev, self.root); self.assertEqual(bs.check(ev, self.root)["status"], bs.STATUS_FRESH)
        _jar(b"jar-v2"); self.assertEqual(bs.check(ev, self.root)["status"], bs.STATUS_STALE)
        bs.stamp(ev, self.root); _w(self.root, ".build/jvm/rts/Rts.class", b"loose-v2")
        self.assertEqual(bs.check(ev, self.root)["status"], bs.STATUS_STALE)
        bs.stamp(ev, self.root); jar.unlink()
        self.assertEqual(bs.check(ev, self.root)["status"], bs.STATUS_STALE)
        bs.stamp(ev, self.root)
        with zipfile.ZipFile(self.root / ".build/jvm/ghc-jvm-compiler.jar", "w") as z: z.writestr("Split.class", b"split-v1")
        self.assertEqual(bs.check(ev, self.root)["status"], bs.STATUS_FRESH)
        _jar(b"jar-v3"); jar.write_bytes(b"not-a-zip")
        with self.assertRaises(bs.StampError): bs.compute_digests(self.root)

    def test_regression_carried_receipt_gated_and_epoch_written(self):
        # Regression (fails before): receipt cp with no reuse gate; epoch allowlisted, never written.
        r = subprocess.run(["make", "-n", "--no-print-directory", "prepare-demo-stage",
            f"DEMO_SNAPSHOT_FROM={self.base / 'snap'}", f"BUILD_ROOT={self.base / 'build'}"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        out = r.stdout + r.stderr; self.assertEqual(r.returncode, 0, out)
        gate = out.find("demo_bootlib_index.py reuse"); cp = out.find('validation-receipt.json" "$SNAP')
        self.assertGreaterEqual(gate, 0); self.assertLess(gate, cp)
        self.assertIn("--frontend", out[gate:cp])
        mk = (ROOT / "Makefile").read_text(encoding="utf-8")
        stamp_at = mk.find('stamp --evidence "$$CAND/producer-evidence.txt"')
        self.assertTrue(0 <= stamp_at < mk.find('> "$$CAND/.boot-epoch.sha256"'))
        self.assertIn('compiler_rts_source_sha256:', mk); self.assertIn('!= "64"', mk)
        # (+): stamped evidence yields the source sha the epoch file carries.
        ev = self.base / "ev.txt"; ev.write_text("producer x\n", encoding="utf-8"); bs.stamp(ev, self.root)
        got = bs.parse_recorded_stamps(ev.read_text(encoding="utf-8"))
        self.assertEqual(got[bs.SOURCE_SHA_KEY], bs.compute_digests(self.root)[bs.SOURCE_SHA_KEY])
        # (-): short/missing stamp key parses None, so the shell 64-guard refuses.
        for bad in ("compiler_rts_source_sha256: abc\n", "other: " + "a" * 64 + "\n"):
            self.assertIsNone(bs.parse_recorded_stamps(bad)[bs.SOURCE_SHA_KEY])

if __name__ == "__main__":
    unittest.main()
