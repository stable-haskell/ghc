#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 early241 triad: installed harness boot-jar schema-3 preflight.
Regression: a stale v2-era installed boot.jar passed pixel.sh existence/
freshness checks and was only refused (if at all) after expensive closure
generation; no strict validator existed. Positive (+): a genuine pinned
ghc-jvm-link schema 3 jar validates via API and ``--validate`` CLI.
Negative (-): v2, wrong types/ABI/format/keys, owner/binding mismatches,
duplicate modules, ``{}`` placeholders, malformed/non-zip/compressed/
unpaired inputs refuse fail-closed, while the legacy ``{}`` helper
contract of ``validate_link_manifests`` is unchanged. Shell wiring is
asserted at the entrypoints: validation before closure generation (after
pixel --dry-run exit; nofib non-dry block) + LinkMetadata.hs freshness.
"""
from __future__ import annotations
import copy, json, subprocess, sys, tempfile, unittest, warnings, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import production_boot_closure as comp  # noqa: E402
SCRIPT = ROOT / "scripts/production_boot_closure.py"
MAIN = "hs/main/Main"; BASE = "hs/base/GHC/Base"
def manifest(unit, module, owner, name):
    ident = {"entity": "binding", "unit": unit, "module": module, "name": name, "ns": "v"}
    return {"format": "ghc-jvm-link", "version": 3, "rts_abi": "ghc-jvm-rts-0.4-draft",
            "unit": unit, "module": module, "class": owner,
            "bindings": [{"id": ident}], "imports": [], "statics": [],
            "constructors": [], "static_defs": []}
def pair(stem, doc, ctype=zipfile.ZIP_STORED):
    body = doc if isinstance(doc, bytes) else json.dumps(doc).encode()
    return [(stem + ".class", b"class-bytes", ctype), (stem + ".link.json", body, ctype)]
def write_jar(path, entries):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        with zipfile.ZipFile(path, "w") as zf:
            for name, data, ctype in entries: zf.writestr(name, data, compress_type=ctype)
    return path
def mutated(**kw):
    doc = manifest("main", "Main", MAIN, "main"); doc.update(kw); return doc
class Early241Triad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="early241-"); self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name); self.good = manifest("main", "Main", MAIN, "main")
        self.good2 = manifest("base", "GHC.Base", BASE, "map")
        self.jar = write_jar(self.dir / "boot.jar", pair(MAIN, self.good) + pair(BASE, self.good2))
    def cli(self, *args):
        return subprocess.run([sys.executable, str(SCRIPT), *args], capture_output=True, text=True, timeout=60)
    def test_regression_v2_boot_jar_refused(self):
        # Failing-first: validate_installed_link_archive did not exist and
        # wrappers never validated the boot jar before closure generation.
        self.assertTrue(hasattr(comp, "validate_installed_link_archive"))
        v2 = write_jar(self.dir / "v2.jar", pair(MAIN, mutated(version=2)))
        with self.assertRaises(ValueError) as cm: comp.validate_installed_link_archive(v2)
        self.assertIn("ghc-jvm-link", str(cm.exception))
    def test_positive_schema3_api_and_cli(self):
        self.assertEqual(comp.validate_installed_link_archive(self.jar), {"Main", "GHC.Base"})
        res = self.cli("--validate", str(self.jar))
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertIn("ghc-jvm-link schema 3", res.stdout)
        self.assertNotEqual(self.cli("--validate", str(self.jar), "extra").returncode, 0)
    def test_negative_schema_and_shape_refusals(self):
        bad_bind = copy.deepcopy(self.good); bad_bind["bindings"][0]["id"]["unit"] = "other"
        missing = copy.deepcopy(self.good); del missing["imports"]
        cases = {"version-str": mutated(version="3"), "rts-abi": mutated(rts_abi="ghc-jvm-rts-0.3-draft"),
                 "format": mutated(format="other"), "extra-key": mutated(bogus=1),
                 "class-mismatch": mutated(**{"class": "hs/main/Other"}), "module-owner": mutated(module="Other"),
                 "binding-unit": bad_bind, "missing-key": missing, "placeholder": {},
                 "malformed": b"{nope", "non-object": b"[]", "bad-utf8": b"\xff\xfe{}"}
        for label, doc in cases.items():
            with self.subTest(label=label):
                bad = write_jar(self.dir / f"{label}.jar", pair(MAIN, doc))
                with self.assertRaises(ValueError): comp.validate_installed_link_archive(bad)
        dup = write_jar(self.dir / "dup.jar", pair(MAIN, self.good) + pair(
            "hs/main2/Main", manifest("main2", "Main", "hs/main2/Main", "x")))
        with self.assertRaises(ValueError): comp.validate_installed_link_archive(dup)
        with self.assertRaises(ValueError):  # no .link.json at all
            comp.validate_link_manifests({MAIN + ".class": b"c"}, "ctx", require_current_schema=True)
    def test_negative_archive_shape_refusals(self):
        text = self.dir / "text.jar"; text.write_bytes(b"prefix-boot-jar")
        empty = self.dir / "empty.jar"; empty.write_bytes(b"")
        deflated = write_jar(self.dir / "deflated.jar", pair(MAIN, self.good, zipfile.ZIP_DEFLATED))
        unpaired = write_jar(self.dir / "half.jar", pair(MAIN, self.good)[:1])
        for bad in (text, empty, deflated, unpaired, self.dir / "nope.jar"):
            with self.assertRaises(ValueError, msg=str(bad)): comp.validate_installed_link_archive(bad)
        res = self.cli("--validate", str(text))
        self.assertEqual(res.returncode, 1); self.assertIn("installed harness boot", res.stderr)
    def test_legacy_placeholder_contract_preserved(self):
        legacy = {MAIN + ".link.json": b"{}", MAIN + ".class": b"c"}
        self.assertEqual(comp.validate_link_manifests(legacy, "legacy"), {"Main"})
        with self.assertRaises(ValueError):
            comp.validate_link_manifests(legacy, "strict", require_current_schema=True)
    def test_shell_wiring_before_closure_generation(self):
        common = (ROOT / "scripts/_entrypoint_common.sh").read_text()
        pixel = (ROOT / "scripts/pixel.sh").read_text(); nofib = (ROOT / "scripts/nofib.sh").read_text()
        self.assertIn("entry_validate_installed_boot_jar()", common)
        self.assertIn('production_boot_closure.py"', common)
        self.assertIn('"${helper}" --validate "${jar}"', common)
        self.assertIn("native-hs/driver/LinkMetadata.hs", common)
        self.assertIn("entry_check_link_schema_fresh()", common)
        call = 'entry_validate_installed_boot_jar "${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}"'
        self.assertLess(pixel.index("=== pixel.sh dry-run"), pixel.index(call))
        self.assertLess(pixel.index(call), pixel.index('build_testsuite_closure.py" --backend-driver'))
        self.assertIn('entry_check_link_schema_fresh "${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}"', pixel)
        ncall = 'entry_validate_installed_boot_jar "${BOOT_JAR_RESOLVED}"'
        self.assertLess(nofib.index('if [[ "${DRY_RUN}" != "1" ]]'), nofib.index(ncall))
        self.assertLess(nofib.index('"production boot jar" "${REPO}/jvm/rts/src"'), nofib.index(ncall))
if __name__ == "__main__":
    unittest.main()
