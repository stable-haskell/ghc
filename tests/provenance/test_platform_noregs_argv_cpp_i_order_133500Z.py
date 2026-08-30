#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""133500Z: Platform NoRegs argv + CPP -I order characterization."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T133500Z-0020-rev49-platform-noregs-argv-cpp-i-order"
)


class PlatformNoRegsArgvCppIOrder133500ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.char = json.loads((EV / "characterization.json").read_text(encoding="utf-8"))
        cls.conclusion = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        cls.analysis = json.loads(
            (EV / "lbi/argv-analysis.json").read_text(encoding="utf-8")
        )
        cls.stages = json.loads(
            (EV / "optp-stages/optp-stages.json").read_text(encoding="utf-8")
        )
        cls.cpp = json.loads(
            (EV / "cpp-i-order/results.json").read_text(encoding="utf-8")
        )

    def test_positive_lbi_has_package_id_rts_headers_not_I(self) -> None:
        self.assertEqual(self.analysis["I_rts_headers_count"], 0)
        self.assertTrue(self.analysis["has_package_id_rts_headers"])
        self.assertFalse(self.conclusion["rts_headers_on_cmdline_I"])
        self.assertTrue(self.conclusion["rts_headers_via_package_id"])
        argv = (EV / "lbi/ghc.argv.txt").read_text(encoding="utf-8")
        self.assertIn("-package-id\nrts-headers-1.0.3", argv)
        self.assertNotIn("rts-headers-1.0.3/include", argv)

    def test_positive_optp_leaves_package_id_shadows_autogen(self) -> None:
        self.assertFalse(self.stages["pre_has_rts_headers_I"])
        self.assertFalse(self.stages["post_has_rts_headers_I"])
        self.assertTrue(self.stages["pre_package_id_rts_headers"])
        self.assertTrue(self.stages["post_package_id_rts_headers"])
        self.assertTrue(self.stages["autogen_post_shadowed"])
        self.assertEqual(self.stages["full_transform"], "ok")
        self.assertFalse(self.stages["full_post_has_rts_I"])

    def test_positive_cpp_cmdline_I_beats_package_include_dirs(self) -> None:
        self.assertTrue(self.conclusion["cpp_cmdline_I_beats_package_include_dirs"])
        ids = {e["id"] for e in self.cpp["experiments"]}
        self.assertIn("cmdline_I_beats_package_include_dirs", ids)
        user_plus = (EV / "cpp-i-order/show-iface-user-I-plus-package.txt").read_text(
            encoding="utf-8"
        )
        pkg_only = (EV / "cpp-i-order/show-iface-package-only.txt").read_text(
            encoding="utf-8"
        )
        self.assertIn("/user/stg/MachRegs.h", user_plus)
        self.assertNotIn("/pkg/stg/MachRegs.h", user_plus)
        self.assertIn("/pkg/stg/MachRegs.h", pkg_only)

    def test_negative_do_not_claim_materialize_predicate_alone_suffices(self) -> None:
        fact_ids = {f["id"] for f in self.char["facts"]}
        inf_ids = {i["id"] for i in self.char["inferences"]}
        self.assertIn("F1_lbi_no_rts_headers_I", fact_ids)
        self.assertIn("I1_extend_materialize_predicate_insufficient", inf_ids)
        locus = self.char["single_minimal_locus_for_review"]
        self.assertEqual(locus["id"], "L1_optp_inject_materialized_rts_headers_I")
        self.assertIn("inject", locus["statement"].lower())
        self.assertFalse(self.char["option_a_broadened"])
        self.assertFalse(self.char["fix_proposed"])
        self.assertFalse(self.char["heavy_build"])
        self.assertFalse(self.char["ac6"])

    def test_regression_rts_headers_conf_embeds_baseline_out(self) -> None:
        conf = (EV / "lbi/rts-headers-1.0.3.conf").read_text(encoding="utf-8")
        self.assertIn("include-dirs:", conf)
        self.assertIn("jnl0d7i6rdmvzg24b8gadwyvic9zj3q5", conf)
        self.assertIn("rts-headers-1.0.3/include", conf)
        first = self.analysis["first_absolute_rts_headers_appearance"]
        self.assertTrue(first["not_on_cabal_rendered_cmdline_I"])
        self.assertIn("jnl0d7i6", first["include_dirs_value"])


if __name__ == "__main__":
    unittest.main()
