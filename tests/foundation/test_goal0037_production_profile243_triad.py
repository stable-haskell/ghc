#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""profile243 triad (astra241 finding 7): exact v3 manifest profile.

Regression (fails before): the real emitter unconditionally binds
ghc_jvm_link_schema=3, but InstalledResources.expectedProfile omitted
it, so BootArchiveReuse's exact profile equality refused every fresh
manifest. Positive: emitter output with the full expected profile
equals expectedProfile exactly (and cannedProfile carries it).
Negative: emitter refuses stale/bogus epochs; the consumer refuses
v2/absent on either side, including a self-consistent stale pair.
"""
from __future__ import annotations
import json, re, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import emit_boot_archive_manifest as em  # noqa: E402
KEY = "ghc_jvm_link_schema"
PAIR = re.compile(r'\("([^"]+)",\s*"([^"]+)"\)')
HEX = "a" * 64

def rows(path: Path, anchor: str) -> list[tuple[str, str]]:
    text = path.read_text(encoding="utf-8")
    seg = text.split(anchor, 1)[1].split("\n\n", 1)[0]
    return PAIR.findall(seg)

def expected_profile() -> list[tuple[str, str]]:
    return rows(ROOT / "native-hs/driver/InstalledResources.hs",
                "expectedProfile =\n")

def canned_profile() -> list[tuple[str, str]]:
    return rows(ROOT / "native-hs/driver/BootArchiveReuseCheck.hs",
                "cannedProfile =\n")

class Profile243Triad(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(); self.addCleanup(self._tmp.cleanup)
        self.base = Path(self._tmp.name)

    def _emit_argv(self, out: Path, profile: list[tuple[str, str]]) -> list[str]:
        idx = self.base / "bootlib.index.json"
        idx.write_text(json.dumps({"docs": [
            {"path": "docs/Main.jstg.json", "sha256": HEX}]}), encoding="utf-8")
        arch = self.base / "boot-archive.jar"
        with zipfile.ZipFile(arch, "w") as z:
            z.writestr("META-INF/MANIFEST.MF", "Manifest-Version: 1.0\n")
            z.writestr("Main.class", b"\xca\xfe\xba\xbe")
            z.writestr("Main.link.json", b'{"version":3}')
        argv = ["--index-index-json", str(idx), "--archive", str(arch),
            "--archive-sha256", HEX, "--index-sha256", "b" * 64,
            "--frontend-sha256", "c" * 64, "--ghc-version", "9.14",
            "--jdk-profile", "jdk-25", "--writer-version", "test",
            "--producer", "native", "--producer-receipt-sha256", "d" * 64,
            "--feature-sha256", "e" * 64,
            "--producer-input", f"compiler.jar={'f' * 64}",
            "--producer-input", f"rts.jar={'1' * 64}",
            "--producer-input", f"bcprov.jar={'2' * 64}"]
        for k, v in profile:
            argv += ["--profile-key", f"{k}={v}"]
        return argv + ["--out", str(out)]

    def test_regression_expected_profile_binds_exact_v3_once(self):
        prof = expected_profile()
        self.assertEqual([v for k, v in prof if k == KEY], ["3"])
        self.assertEqual(len(prof), len({k for k, _ in prof}))

    def test_positive_emitter_output_equals_consumer_expectation(self):
        prof = expected_profile()
        self.assertIn((KEY, "3"), prof)  # regression: absent before fix
        for label, keys in [("absent", [p for p in prof if p[0] != KEY]),
                            ("v3", prof)]:
            out = self.base / f"manifest-{label}.json"
            self.assertEqual(em.main(self._emit_argv(out, keys)), 0)
            doc = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(doc["profile"], dict(prof), label)

    def test_positive_native_fixture_carries_exact_v3(self):
        canned = canned_profile()
        self.assertEqual([v for k, v in canned if k == KEY], ["3"])
        for row in expected_profile():
            self.assertIn(row, canned)

    def test_negative_emitter_refuses_stale_or_bogus_epoch(self):
        for label, val in [("v2", "2"), ("v99", "99"), ("v30", "3.0")]:
            out = self.base / f"bad-{label}.json"
            argv = self._emit_argv(out, [("jdk_profile", "jdk-25"), (KEY, val)])
            with self.assertRaises(SystemExit) as cm:
                em.main(argv)
            self.assertEqual(cm.exception.code, 2, label)
            self.assertFalse(out.exists(), label)

    def test_negative_consumer_enforces_v3_on_both_sides(self):
        reuse = (ROOT / "native-hs/driver/BootArchiveReuse.hs").read_text(
            encoding="utf-8")
        self.assertIn('linkSchemaProfileKey = "ghc_jvm_link_schema"', reuse)
        self.assertIn('currentLinkSchema = "3"', reuse)
        seg = reuse.split("checkManifestBindings", 1)[1].split(
            "producerInputBindings", 1)[0]
        self.assertIn("lookup linkSchemaProfileKey (manifestProfile manifest)", seg)
        self.assertIn("lookup linkSchemaProfileKey (expectProfile expect)", seg)
        self.assertIn("Just currentLinkSchema", seg)
        # Real consumer wiring: SourceToJar binds expectProfile verbatim.
        jar = (ROOT / "native-hs/driver/SourceToJar.hs").read_text(encoding="utf-8")
        self.assertIn("expectProfile = expectedProfile", jar)

    def test_negative_native_legs_cover_stale_pairs(self):
        check = (ROOT / "native-hs/driver/BootArchiveReuseCheck.hs").read_text(
            encoding="utf-8")
        for label in ["bindings-link-v2", "bindings-link-absent",
                      "bindings-link-expect-v2", "bindings-link-both-v2"]:
            self.assertIn(f'"{label}"', check)

if __name__ == "__main__":
    unittest.main()
