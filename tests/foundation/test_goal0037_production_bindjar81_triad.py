#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""bindjar81: production digest binds actual artifact SHA-256 (exe lane).

Regression: the exe digest bound only the input fingerprint, so a
jar replaced by different bytes with intact zip CRCs still cache-hit
under the old digest. Positive (+): a published pair carries
``<input fingerprint> <artifact SHA-256>`` and reuses only on exact
bytes with the exact emitted class/link set. Negative (-): tampered
jar under preserved CRCs, legacy single-token digest, fingerprint
drift, unpaired/extra/non-hs entries, watched-refusal audit evidence
and a mismatched publish all refuse, leaving any prior pair intact.
Java lane and verify_loader keep their legacy behaviour. Temp dirs
only; no compiler, no subprocess.
"""
from __future__ import annotations
import tempfile, unittest, zipfile
from pathlib import Path
import sys
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as jar  # noqa: E402

GOOD = b"\xca\xfe\xba\xbe\x00\x00\x00\x41" + b"\x00" * 24
OTHER = b"\xca\xfe\xba\xbe\x00\x00\x00\x41" + b"\x01" * 24
MODULES = (("ghc-internal", "GHC.Internal.Base"), ("containers-0.8", "Data.Map"))


def write_jar(path, modules=MODULES, klass=GOOD, extra=(), skip_link=()):
    with zipfile.ZipFile(path, "w") as zf:
        for unit, module in modules:
            stem = f"hs/{unit}/" + module.replace(".", "/")
            zf.writestr(stem + ".class", klass)
            if (unit, module) not in skip_link:
                zf.writestr(stem + ".link.json", "{}")
        for name, data in extra:
            zf.writestr(name, data)
    return path


class BindJar81(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="bindjar81-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.jar = self.dir / "closure-archive.jar"
        self.digest = self.dir / "closure-archive.digest"
        self.audit = self.dir / "closure-archive.refusals.json"
        self.fp = "a" * 64
        self.expected = {m for _u, m in MODULES}
        self.docs = [Path(n + ".jstg.json") for n in sorted(self.expected)]

    def publish(self, klass=GOOD, modules=MODULES):
        tmp = self.dir / "staged.jar"
        write_jar(tmp, modules, klass)
        jar._publish_jar_and_digest(tmp, self.jar, self.digest, self.fp,
                                    artifact_sha256=jar._sha_file(tmp))

    def hit(self, fp=None, expected=None, audit=None):
        try:
            text = self.digest.read_text(encoding="utf-8")
        except OSError:
            text = ""
        return jar.production_cache_hit(
            text, fp or self.fp, self.jar,
            expected if expected is not None else self.expected,
            self.audit if audit is None else audit)

    def test_regression_tampered_jar_crc_intact_old_digest_misses(self):
        self.publish()
        self.assertTrue(self.hit())
        write_jar(self.jar, klass=OTHER)  # valid zip, valid headers, new CRCs
        self.assertTrue(zipfile.is_zipfile(self.jar))
        self.assertTrue(jar.verify_loader("java", (), self.jar))  # CRCs fine
        self.assertNotEqual(jar._sha_file(self.jar),
                            self.digest.read_text().split()[1])
        self.assertFalse(self.hit())  # exact bytes no longer match the bound sha

    def test_positive_bound_digest_and_exact_reuse(self):
        self.publish()
        tokens = self.digest.read_text(encoding="utf-8").split()
        self.assertEqual(tokens, [self.fp, jar._sha_file(self.jar)])
        self.assertTrue(self.hit())
        self.audit.write_text(jar.audit_json(jar.audit_refusals("", self.docs)),
                              encoding="utf-8")
        self.assertTrue(self.hit())  # zero-refusal evidence does not block

    def test_negative_legacy_digest_and_fingerprint_drift_miss(self):
        self.publish()
        self.digest.write_text(self.fp + "\n", encoding="utf-8")  # old digest
        self.assertFalse(self.hit())
        self.publish()
        self.assertFalse(self.hit(fp="b" * 64))
        self.assertFalse(self.hit(expected=self.expected | {"Data.Set"}))
        self.assertFalse(self.hit(expected=set()))

    def test_negative_emitted_set_not_exact_pairs(self):
        cases = {
            "unpaired": dict(skip_link={MODULES[0]}),
            "extra-entry": dict(extra=(("META-INF/MANIFEST.MF", "x"),)),
            "bad-class": dict(klass=b"not-a-class"),
        }
        for label, kw in cases.items():
            with self.subTest(label=label):
                write_jar(self.jar, **kw)
                self.assertFalse(jar.production_emitted_set_matches(
                    self.jar, self.expected))
        write_jar(self.jar, modules=MODULES + (("text-2.1", "Data.Text"),))
        self.assertFalse(jar.production_emitted_set_matches(
            self.jar, self.expected))  # full set, not a subset

    def test_negative_watched_refusal_audit_blocks_hit(self):
        self.publish()
        watched = jar.audit_refusals(
            "ghc-jvm-compiler: Data.Text: refused $fShow: unsupported x",
            [Path("text_Data.Text.jstg.json")])
        self.assertGreater(sum(watched["watched_refusals"].values()), 0)
        self.audit.write_text(jar.audit_json(watched), encoding="utf-8")
        self.assertFalse(self.hit())
        for bad in ({"text": 1, "base": -1}, {"time": False}, {"unix": "0"}):
            self.audit.write_text(jar.audit_json({"watched_refusals": bad}), encoding="utf-8")
            self.assertFalse(self.hit())
        self.audit.write_text("{malformed", encoding="utf-8")
        self.assertFalse(self.hit())

    def test_negative_publish_mismatch_keeps_prior_pair_no_partials(self):
        self.publish()
        prior_jar, prior_digest = self.jar.read_bytes(), self.digest.read_bytes()
        tmp = self.dir / "staged2.jar"
        write_jar(tmp, klass=OTHER)
        with self.assertRaises(ValueError):
            jar._publish_jar_and_digest(tmp, self.jar, self.digest, "b" * 64,
                                        artifact_sha256="0" * 64)
        self.assertEqual(self.jar.read_bytes(), prior_jar)
        self.assertEqual(self.digest.read_bytes(), prior_digest)
        self.assertFalse(tmp.exists())
        self.assertEqual(sorted(p.name for p in self.dir.glob("*.tmp")), [])

    def test_positive_jar_lane_legacy_digest_unchanged(self):
        tmp = self.dir / "staged.jar"
        write_jar(tmp)
        jar._publish_jar_and_digest(tmp, self.jar, self.digest, self.fp)
        self.assertEqual(self.digest.read_text(), self.fp + "\n")


if __name__ == "__main__":
    unittest.main()
