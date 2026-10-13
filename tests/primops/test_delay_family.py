# SPDX-License-Identifier: Apache-2.0
"""Goal 0024 D1 delay#: family-file contract, in isolation.

Proves, without any live Spec/Codegen/table wiring (green before and
after coordinator integration):

- ``primops/families/delay.json`` passes the spec_gen SG16-4/5 schema
  rules and claims exactly DelayOp {codegen_owned, !control_effect,
  parks} (the MVar PutMVarOp precedent);
- the DelayOp table row resolves (SG16-2/3) and derives the frozen
  Spec shape (2, 1, [INT, VOID], [VOID], no poly) the governor
  registers, with parks-implies-codegen_owned (Round 3 (b));
- the declared Java class exists (SG16-6 forward arm) and its static
  shape matches the claim (id "delay", handler + refusing emitter for
  "delay#", codegenOwned == handlers.keySet, empty controlEffects).
"""

from __future__ import annotations

import re
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import spec_gen  # noqa: E402

FAMILY_JSON = ROOT / "primops" / "families" / "delay.json"
FAMILY_JAVA = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "DelayFamily.java"

FROZEN_CLAIM = {"codegen_owned": True, "control_effect": False, "parks": True}


class DelayFamilyTest(unittest.TestCase):
    def test_schema_and_claim(self) -> None:
        fam = spec_gen.load_family_file(FAMILY_JSON)
        self.assertEqual(fam["family"], "delay")
        self.assertEqual(fam["java_class"], "DelayFamily")
        self.assertEqual(fam["schema_version"], 1)
        claims = fam["claims"]
        assert isinstance(claims, dict)
        self.assertEqual(claims, {"DelayOp": FROZEN_CLAIM})

    def test_derived_row_matches_frozen_spec(self) -> None:
        table = spec_gen.load_table()
        self.assertIn("DelayOp", table)
        rows = spec_gen.build_inventory(table, [spec_gen.load_family_file(FAMILY_JSON)])
        self.assertEqual(len(rows), 1)
        row = rows[0]
        self.assertEqual(row["name"], "delay#")
        self.assertEqual((row["arity"], row["results"]), (2, 1))
        self.assertEqual(row["arg_reps"], ["INT", "VOID"])
        self.assertEqual(row["result_reps"], ["VOID"])
        self.assertEqual(row["arg_poly"], [False, False])
        self.assertEqual(row["res_poly"], [False])
        self.assertEqual(
            (row["codegen_owned"], row["control_effect"], row["parks"]),
            (True, False, True),
        )

    def test_java_class_present(self) -> None:
        fam = spec_gen.load_family_file(FAMILY_JSON)
        with tempfile.TemporaryDirectory(prefix="delay-fam-") as td:
            # SG16-6 forward arm, delay-scoped: the declared class exists.
            # The full-tree reverse arm is the A1 gate's job post-integration.
            shutil.copy(FAMILY_JAVA, Path(td) / "DelayFamily.java")
            spec_gen.validate_java_classes([fam], Path(td))

    def test_java_static_shape(self) -> None:
        src = FAMILY_JAVA.read_text(encoding="utf-8")
        self.assertRegex(src, r'public String id\(\) \{\s*return "delay";')
        self.assertIn('out.put("delay#", DelayFamily::emitDelayBlocking)', src)
        self.assertIn('out.put("delay#", (cb, a, r) -> {', src)
        self.assertIn(
            "blocking delay primop must be emitted by Codegen", src)
        self.assertRegex(
            src, r"public Set<String> codegenOwned\(\) \{\s*return HANDLERS\.keySet\(\);")
        self.assertRegex(
            src, r"public Set<String> controlEffects\(\) \{\s*return Set\.of\(\);")


if __name__ == "__main__":
    unittest.main()
