#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 early241 triad: installed harness boot-jar schema-3 preflight.
Regression: a stale v2-era installed boot.jar passed pixel.sh existence/
freshness checks and was only refused after expensive closure generation;
no strict validator existed. Regression (unit245): ``b"class-bytes"`` fails
the strict complete-class walk. Positive (+): genuine schema 3 jar with
exact-owner paired classes validates via API/CLI. Negative (-): v2/wrong
shape/owner/duplicate/``{}``/malformed inputs refuse fail-closed; legacy
``{}`` helper contract unchanged. Shell wiring: validation before closure
generation at entrypoints. Receipts: only the selected receipt in the first
candidate root counts, binding both live digests over the exact artifact;
JSON receipts also rehash live docs/validator bytes; no substitution.
"""
from __future__ import annotations
import copy, hashlib, json, os, subprocess, sys, tempfile, time, unittest, warnings, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import boot_archive_stamp as bs  # noqa: E402
import production_boot_closure as comp  # noqa: E402
SCRIPT = ROOT / "scripts/production_boot_closure.py"
MAIN = "hs/main/Main"; BASE = "hs/base/GHC/Base"
def manifest(unit, module, owner, name):
    ident = {"entity": "binding", "unit": unit, "module": module, "name": name, "ns": "v"}
    return {"format": "ghc-jvm-link", "version": 3, "rts_abi": "ghc-jvm-rts-0.4-draft", "unit": unit, "module": module, "class": owner, "bindings": [{"id": ident}], "imports": [], "statics": [], "constructors": [], "static_defs": []}
def klass(stem):
    # Complete minimal class (pyepoch239 GOOD shape): pool Utf8 = exact owner stem, no attributes/GhcForwarders.
    name = stem.encode()
    return b"\xca\xfe\xba\xbe\x00\x00\x00\x41\x00\x03\x01" + len(name).to_bytes(2, "big") + name + b"\x07\x00\x01\x00\x21\x00\x02\x00\x00" + b"\x00" * 8
def pair(stem, doc, ctype=zipfile.ZIP_STORED):
    body = doc if isinstance(doc, bytes) else json.dumps(doc).encode()
    return [(stem + ".class", klass(stem), ctype), (stem + ".link.json", body, ctype)]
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
        self.dir = Path(tmp.name); self.good = manifest("main", "Main", MAIN, "main"); self.good2 = manifest("base", "GHC.Base", BASE, "map")
        self.jar = write_jar(self.dir / "boot.jar", pair(MAIN, self.good) + pair(BASE, self.good2)); self.dig = bs.compute_digests(ROOT)
    def cli(self, *args):
        return subprocess.run([sys.executable, str(SCRIPT), *args], capture_output=True, text=True, timeout=60)
    def test_regression_v2_boot_jar_refused(self):
        # Failing-first: validate_installed_link_archive did not exist; wrappers never validated before closure generation.
        self.assertTrue(hasattr(comp, "validate_installed_link_archive")); v2 = write_jar(self.dir / "v2.jar", pair(MAIN, mutated(version=2)))
        with self.assertRaises(ValueError) as cm: comp.validate_installed_link_archive(v2)
        self.assertIn("ghc-jvm-link", str(cm.exception))
    def test_positive_schema3_api_and_cli(self):
        self.assertEqual(comp.validate_installed_link_archive(self.jar), {"Main", "GHC.Base"})
        res = self.cli("--validate", str(self.jar)); self.assertEqual(res.returncode, 0, res.stderr)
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
        text = self.dir / "text.jar"; text.write_bytes(b"prefix-boot-jar"); empty = self.dir / "empty.jar"; empty.write_bytes(b"")
        deflated = write_jar(self.dir / "deflated.jar", pair(MAIN, self.good, zipfile.ZIP_DEFLATED)); unpaired = write_jar(self.dir / "half.jar", pair(MAIN, self.good)[:1])
        body = json.dumps(self.good).encode(); badclass = [write_jar(self.dir / n, [(MAIN + ".class", c, zipfile.ZIP_STORED), (MAIN + ".link.json", body, zipfile.ZIP_STORED)]) for n, c in (("gc.jar", b"class-bytes"), ("tc.jar", klass(MAIN)[:-1]))]
        for bad in (text, empty, deflated, unpaired, *badclass, self.dir / "nope.jar"):
            with self.assertRaises(ValueError, msg=str(bad)): comp.validate_installed_link_archive(bad)
        res = self.cli("--validate", str(text)); self.assertEqual(res.returncode, 1); self.assertIn("installed harness boot", res.stderr)
    def test_legacy_placeholder_contract_preserved(self):
        legacy = {MAIN + ".link.json": b"{}", MAIN + ".class": b"c"}; self.assertEqual(comp.validate_link_manifests(legacy, "legacy"), {"Main"})
        with self.assertRaises(ValueError):
            comp.validate_link_manifests(legacy, "strict", require_current_schema=True)
    def test_shell_wiring_before_closure_generation(self):
        common = (ROOT / "scripts/_entrypoint_common.sh").read_text(); pixel = (ROOT / "scripts/pixel.sh").read_text(); nofib = (ROOT / "scripts/nofib.sh").read_text()
        self.assertIn("entry_validate_installed_boot_jar()", common); self.assertIn('production_boot_closure.py"', common); self.assertIn('"${helper}" --validate "${jar}"', common); self.assertIn("native-hs/driver/LinkMetadata.hs", common); self.assertIn("entry_check_link_schema_fresh()", common)
        call = 'entry_validate_installed_boot_jar "${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}"'; self.assertLess(pixel.index("=== pixel.sh dry-run"), pixel.index(call)); self.assertLess(pixel.index(call), pixel.index('build_testsuite_closure.py" --backend-driver')); self.assertIn('entry_check_link_schema_fresh "${PIXEL_ORIGINAL_PRODUCTION_BOOT_JAR}"', pixel)
        ncall = 'entry_validate_installed_boot_jar "${BOOT_JAR_RESOLVED}"'; self.assertLess(nofib.index('if [[ "${DRY_RUN}" != "1" ]]'), nofib.index(ncall)); self.assertLess(nofib.index('"production boot jar" "${REPO}/jvm/rts/src"'), nofib.index(ncall))
    def _fresh_rc(self, build_root):
        env = dict(os.environ, ENTRYPOINT_BUILD_ROOT=str(build_root), ENTRYPOINT_BOOT_SNAPSHOTS=str(self.dir / "no-snap"))
        return subprocess.run(["bash", "-c", 'source "$1/_entrypoint_common.sh"; entry_check_jvm_build_fresh', "_", str(ROOT / "scripts")], cwd=str(ROOT), env=env, capture_output=True, text=True, timeout=180)
    def _receipt(self, rel, data):
        p = self.dir / rel; p.parent.mkdir(parents=True, exist_ok=True); p.write_bytes(data if isinstance(data, bytes) else data.encode()); t = time.time() + 60; os.utime(p, (t, t)); return p
    def _head(self):
        return subprocess.run(["git", "rev-parse", "HEAD"], cwd=str(ROOT), capture_output=True, text=True, timeout=30).stdout.strip()
    def _auth_dir(self, rel, kind):
        d = self.dir / rel / "boot-archive"; d.mkdir(parents=True, exist_ok=True)
        jar_bytes = self.jar.read_bytes(); (d / "boot-archive.jar").write_bytes(jar_bytes)
        arch = hashlib.sha256(jar_bytes).hexdigest()
        ev = bs.stamp_evidence_text(f"producer test\narchive_sha256: {arch}\noutput_bytes: {len(jar_bytes)}\n", self.dig)
        (d / "producer-evidence.txt").write_text(ev); rcpt = hashlib.sha256(ev.encode()).hexdigest()
        if kind in ("production", "legacy", "epoch"): (d / ".boot-epoch.sha256").write_text(self.dig[bs.SOURCE_SHA_KEY] + "\n")
        if kind == "production": (d / "production-boot-producer-receipt.sha256").write_text(rcpt + "\n")
        if kind == "legacy":
            (d / "boot-archive-producer-receipt.sha256").write_text(rcpt + "\n"); idx = d / "bootlib.index.json"; idx.write_text(json.dumps({"docs": [{"path": "Main.jstg.json", "sha256": "0" * 64}]}) + "\n")
            emit = [sys.executable, str(ROOT / "scripts/emit_boot_archive_manifest.py"), "--index-index-json", idx.name, "--archive", "boot-archive.jar", "--archive-sha256", arch, "--index-sha256", hashlib.sha256(idx.read_bytes()).hexdigest(), "--frontend-sha256", "1" * 64, "--ghc-version", "9.14.1", "--jdk-profile", "test", "--writer-version", "test", "--producer", "reference-java-bootstrap", "--producer-receipt-sha256", rcpt, "--feature-sha256", "2" * 64, "--producer-input", "compiler.jar=" + "3" * 64, "--producer-input", "rts.jar=" + "4" * 64, "--producer-input", "bcprov.jar=" + "5" * 64, "--profile-key", "k=v", "--out", str(d / "boot-archive-manifest.json")]
            r = subprocess.run(emit, cwd=str(d), capture_output=True, text=True, timeout=60); self.assertEqual(r.returncode, 0, r.stderr)
        (d / "docs").mkdir(exist_ok=True); docb = b'{"module": "GHC.Base"}\n'; (d / "docs/Main.jstg.json").write_bytes(docb); row = {"path": "docs/Main.jstg.json", "sha256": hashlib.sha256(docb).hexdigest()}
        if kind == "validation":
            prof = {"ghc_version": "9.14.1", "ghc_src": "/x", "frontend": "/f", "frontend_sha256": "6" * 64, "jstg_abi": "abi"}; idx = d / "bootlib.index.json"; idx.write_text(json.dumps({"schema": 1, "profile": prof, "docs": [row]}) + "\n")
            vfiles = {rel: hashlib.sha256((ROOT / rel).read_bytes()).hexdigest() for rel in sorted(bs.DEMO_VALIDATOR_FILES)}
            doc = {"schema": 1, "index_sha256": hashlib.sha256(idx.read_bytes()).hexdigest(), "profile": prof, "frontend": {"path": "/f", "sha256": "6" * 64}, "docs": [row], "validator": {"files": vfiles}, "interpreter": {"executable": "/py", "version": "3.12"}, "jsonschema": {"version": "1", "module": "/m", "closure": [], "uninstalled": []}}; (d / "validation-receipt.json").write_text(json.dumps(doc) + "\n")
        if kind == "native":
            idxb = json.dumps({"docs": [row]}).encode(); (d / "bootlib.index.json").write_bytes(idxb); isha = hashlib.sha256(idxb).hexdigest(); fsha = "6" * 64; stext = '{"$schema": "x"}'
            ndoc = {"manifest": "boot-native-receipt/1", "cap": 16777216, "validator": bs.BOOT_NATIVE_VALIDATOR_ID, "tool": "/java", "profile": "prof", "schema_sha256": hashlib.sha256(stext.encode()).hexdigest(), "index_sha256": isha, "frontend_sha256": fsha, "schema_text": stext, "dependencies": [fsha, isha, row["sha256"]], "docs": [row]}
            nb = json.dumps(ndoc).encode(); (d / "boot-native-receipt.json").write_bytes(nb); (d / "boot-native-receipt.json.sha256").write_text(hashlib.sha256(nb).hexdigest() + "\n")
        t = time.time() + 60; [os.utime(p, (t, t)) for p in d.iterdir()]
        return d
    def test_regression_permissive_receipt_hides_stale_epoch_refused(self):
        # Failing-first: any 64-hex producer receipt won discovery, hiding the stale epoch (mtime-only accepted any epoch).
        self._receipt("r1/boot-archive/boot-archive-producer-receipt.sha256", "0" * 64 + "\n"); self._receipt("r1/boot-archive/.boot-epoch.sha256", "0" * 64 + "\n"); r = self._fresh_rc(self.dir / "r1")
        self.assertNotEqual(r.returncode, 0, r.stderr); self.assertIn("stale/unverifiable", r.stderr)
    def test_regression_json_receipts_rehash_live_bytes(self):
        # Failing-first: validation silently accepted missing docs and shape-only validator hashes; native never opened docs.
        d = self._auth_dir("rj", "validation"); (d / "docs/Main.jstg.json").unlink(); self.assertNotEqual(self._fresh_rc(self.dir / "rj").returncode, 0)
        d = self._auth_dir("rj2", "native"); (d / "docs/Main.jstg.json").write_bytes(b"x"); self.assertNotEqual(self._fresh_rc(self.dir / "rj2").returncode, 0)
    def test_positive_authentic_receipts_preserved(self):
        for kind in ("production", "legacy", "epoch", "validation", "native"):
            with self.subTest(kind=kind): self._auth_dir(f"p-{kind}", kind); self.assertEqual(self._fresh_rc(self.dir / f"p-{kind}").returncode, 0)
    def test_negative_receipt_refusals(self):
        def tamper_jar(d): (d / "boot-archive.jar").write_bytes((d / "boot-archive.jar").read_bytes() + b"x")
        def drift_bytecode(d): ev = (d / "producer-evidence.txt").read_text().replace(self.dig[bs.BYTECODE_SHA_KEY], "0" * 64); (d / "producer-evidence.txt").write_text(ev); (d / "production-boot-producer-receipt.sha256").write_text(hashlib.sha256(ev.encode()).hexdigest() + "\n")
        def stale_epoch(d): (d / ".boot-epoch.sha256").write_text("0" * 64 + "\n")
        for name, mut in (("n3", tamper_jar), ("n4", drift_bytecode), ("n8", stale_epoch)): mut(self._auth_dir(name, "production"))
        def drift_validator(d): doc = json.loads((d / "validation-receipt.json").read_text()); doc["validator"]["files"]["jstg2/validate.py"] = "0" * 64; (d / "validation-receipt.json").write_text(json.dumps(doc))
        def escape_doc(d): doc = json.loads((d / "validation-receipt.json").read_text()); doc["docs"][0]["path"] = "/etc/passwd"; idx = json.loads((d / "bootlib.index.json").read_text()); idx["docs"] = doc["docs"]; (d / "bootlib.index.json").write_text(json.dumps(idx)); doc["index_sha256"] = hashlib.sha256((d / "bootlib.index.json").read_bytes()).hexdigest(); (d / "validation-receipt.json").write_text(json.dumps(doc))
        drift_validator(self._auth_dir("n11", "validation")); escape_doc(self._auth_dir("n12", "validation"))
        self._receipt("b1/.boot-epoch.sha256", "0" * 64 + "\n"); self._receipt("n1/.boot-epoch.sha256", "xyz\n"); self._receipt("n2/boot-archive/boot-archive-producer-receipt.sha256", "0" * 64 + "\n"); self._receipt("n7/boot-archive/.boot-epoch.sha256", "A" * 64 + "\n")
        self._receipt("n6a/boot-archive/validation-receipt.json", json.dumps({"commit": self._head()})); self._receipt("n6b/boot-archive/validation-receipt.json", "{nope"); self._receipt("nb/boot-archive/boot-archive-producer-receipt.sha256", "0" * 64 + "\n"); self._auth_dir("nb/fleet/golden-build", "production")
        for n in ("b1", "n1", "n2", "n3", "n4", "n6a", "n6b", "n7", "n8", "nb", "n11", "n12"):
            with self.subTest(case=n): self.assertNotEqual(self._fresh_rc(self.dir / n).returncode, 0)
    def test_perf_wave_schema3_and_receipt_wiring(self):
        common = (ROOT / "scripts/_entrypoint_common.sh").read_text(); perf = (ROOT / "scripts/perf-wave.sh").read_text()
        self.assertIn("entry_boot_receipt_legit()", common); self.assertIn("boot_archive_stamp.py", common); self.assertIn("entry_live_boot_epoch()", common); self.assertIn("stale/unverifiable snapshot receipt", common)
        self.assertLess(perf.index('if [[ "${DRY_RUN}" != "1" ]]'), perf.index('entry_check_link_schema_fresh "${BOOT_JAR_RESOLVED}"')); self.assertLess(perf.index('"production boot jar" "${REPO}/jvm/rts/src"'), perf.index('entry_validate_installed_boot_jar "${BOOT_JAR_RESOLVED}"')); self.assertLess(perf.index('entry_validate_installed_boot_jar "${BOOT_JAR_RESOLVED}"'), perf.index("run_wave_plan()"))
if __name__ == "__main__":
    unittest.main()
