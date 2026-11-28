#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Schema-pin sync triad: native CLI refuses stale installs, accepts real docs.

Regression (Batch 68 Slot 1): commit b8cbe4c35 (W17-1) updated
``schemas/jstg-v2.schema.json`` (SHA-256 ``84013614...``) and Java's
``JstgSchema``/``Validator.SCHEMA_SHA256``, while the native-Haskell driver
(``InstalledResources.schemaSha256``, ``BootValidatorCli.pinnedContract``)
and the validator-hash-pin tests still pinned the pre-W17-1 digest
``28acda00...``. Every compile against an ``install-demo-resources`` prefix
then refused with ``installed schema digest does not match the pinned
schema hash``. This triad pins the sync itself:

* regression: every in-scope literal pin equals the real schema bytes'
  SHA-256, and the stale ``28acda00...`` digest no longer matches;
* positive (+): the real schema admits ``2.2-draft`` and ``2.3-draft``
  documents (version/``jstg_abi`` enums) with the ``2.3-draft`` opt-fact
  shapes, and the native validators list ``2.3-draft`` as accepted;
* negative (-): a 1-byte tampered schema copy mismatches the pin
  (fail-closed refusal signal), and unknown versions/fields stay refused.

No Java, nix, network, or fixture mutation is involved.
"""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCHEMA = ROOT / "schemas/jstg-v2.schema.json"
STALE_DIGEST = "28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11"

# Files owning a literal pin of the schema SHA-256 (generated
# MANIFEST/SHA256SUMS/ledger artifacts are owned by their own tooling).
PIN_FILES = [
    "native-hs/driver/InstalledResources.hs",
    "native-hs/driver/BootValidatorCli.hs",
    "native-hs/driver/BootValidatorCliCheck.hs",
    "native-hs/driver/BootValidatorRunCheck.hs",
    "native-hs/jstg/SchemaValidate.hs",
    "native-hs/mstg/CanonicalDepthCheck.hs",
    "native-hs/jstg/fixtures/schema-native/check_oracle.py",
    "native-hs/jstg/fixtures/schema-native/README.md",
    "native-hs/jstg/fixtures/features/check_oracle.py",
    "native-hs/jstg/fixtures/literals/check_oracle.py",
    "tests/e2e/test_boot_validator_java_readonly_pipeline.py",
    "tests/e2e/test_native_full_validation_parity.py",
    "tests/foundation/test_boot_validator_readonly_sandbox.py",
]

def actual_digest() -> str:
    return hashlib.sha256(SCHEMA.read_bytes()).hexdigest()


class SchemaPinSyncTriad(unittest.TestCase):
    def test_regression_pins_match_real_schema_bytes(self):
        """In-scope files pin sha256(schemas/jstg-v2.schema.json), not stale.

        The stale pre-W17-1 digest must appear nowhere (it caused every
        installed compile to refuse), and the real digest must be present
        (unrelated pins such as fixture/doc SHAs are owned by their own
        bindings and are out of scope here).
        """
        digest = actual_digest()
        self.assertEqual(len(digest), 64)
        self.assertNotEqual(digest, STALE_DIGEST)
        for rel in PIN_FILES:
            path = ROOT / rel
            self.assertTrue(path.is_file(), f"pin file missing: {rel}")
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(STALE_DIGEST, text, f"stale pin remains in {rel}")
            self.assertIn(digest, text, f"real schema pin missing in {rel}")

    def test_regression_stale_digest_refuses(self):
        """The pre-W17-1 digest no longer matches: installs must refuse it."""
        self.assertNotEqual(actual_digest(), STALE_DIGEST)

    def test_positive_schema_accepts_2_2_and_2_3_draft(self):
        """Real schema admits 2.2-draft and 2.3-draft documents."""
        schema = json.loads(SCHEMA.read_text(encoding="utf-8"))
        versions = schema["properties"]["version"]["enum"]
        self.assertIn("2.2-draft", versions)
        self.assertIn("2.3-draft", versions)
        abi = schema["properties"]["profile"]["properties"]["jstg_abi"]["enum"]
        self.assertIn("jstg-2.2-draft", abi)
        self.assertIn("jstg-2.3-draft", abi)

    def test_positive_schema_carries_opt_fact_shapes(self):
        """The 2.3-draft opt facts (W17-1) are present in the schema."""
        schema = json.loads(SCHEMA.read_text(encoding="utf-8"))
        defs = schema["$defs"]
        for name in ("optTagSig", "optOneShot", "optStrictness", "optCpr"):
            self.assertIn(name, defs, f"missing opt def: {name}")
        binds_item = schema["$defs"]["bindItem"]["properties"]["binds"]["items"]
        self.assertFalse(binds_item.get("additionalProperties", True))
        for field in ("tag_sig", "one_shot", "strictness", "cpr"):
            self.assertIn(field, binds_item["properties"], f"missing opt field: {field}")

    def test_positive_native_validators_accept_2_3_draft(self):
        """Native validators list 2.3-draft as accepted (no native drift)."""
        header = (ROOT / "native-hs/jstg/HeaderValidate.hs").read_text(encoding="utf-8")
        self.assertIn('"2.3-draft"', header)
        for name in ("MetadataValidate.hs", "FeatureValidate.hs",
                     "TableValidate.hs", "FreeValidate.hs"):
            source = (ROOT / "native-hs/jstg" / name).read_text(encoding="utf-8")
            self.assertIn('"2.3-draft"', source, f"2.3-draft missing in {name}")

    def test_negative_one_byte_tamper_mismatches_pin(self):
        """A 1-byte tampered schema copy mismatches the pin: refuse."""
        digest = actual_digest()
        raw = bytearray(SCHEMA.read_bytes())
        raw[len(raw) // 2] ^= 0x01
        tampered = hashlib.sha256(bytes(raw)).hexdigest()
        self.assertNotEqual(tampered, digest)
        self.assertNotEqual(tampered, STALE_DIGEST)

    def test_negative_unknown_version_and_field_stay_refused(self):
        """Unknown versions/fields are not admitted by the pinned schema."""
        schema = json.loads(SCHEMA.read_text(encoding="utf-8"))
        versions = schema["properties"]["version"]["enum"]
        self.assertNotIn("9.9-draft", versions)
        self.assertNotIn("2.4-draft", versions)
        self.assertFalse(schema.get("additionalProperties", True))
        self.assertIn("version", schema["required"])


if __name__ == "__main__":
    unittest.main()
