# SPDX-License-Identifier: Apache-2.0

from __future__ import annotations

import html.parser
import unittest
from pathlib import Path


ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs" / "progress" / "index.html"


class ReportParser(html.parser.HTMLParser):
    def __init__(self) -> None:
        super().__init__()
        self.ids: set[str] = set()
        self.hrefs: list[str] = []
        self.title_parts: list[str] = []
        self._in_title = False

    def handle_starttag(
        self, tag: str, attrs: list[tuple[str, str | None]]
    ) -> None:
        values = dict(attrs)
        if values.get("id"):
            self.ids.add(values["id"] or "")
        if tag == "a" and values.get("href"):
            self.hrefs.append(values["href"] or "")
        if tag == "title":
            self._in_title = True

    def handle_endtag(self, tag: str) -> None:
        if tag == "title":
            self._in_title = False

    def handle_data(self, data: str) -> None:
        if self._in_title:
            self.title_parts.append(data)


class ProgressReportTests(unittest.TestCase):
    def setUp(self) -> None:
        self.source = REPORT.read_text(encoding="utf-8")
        self.parser = ReportParser()
        self.parser.feed(self.source)

    def test_required_sections_and_current_gate_are_present(self) -> None:
        self.assertIn("Goal 0020", "".join(self.parser.title_parts))
        self.assertEqual(
            {"overview", "journey", "learning", "challenges", "commits", "next"},
            {section for section in self.parser.ids if section in {
                "overview", "journey", "learning", "challenges", "commits", "next"
            }},
        )
        self.assertIn("stable-ghc-9.14", self.source)
        self.assertIn("044400Z", self.source)
        self.assertIn("060700Z", self.source)
        self.assertIn("063400Z", self.source)
        self.assertIn("070800Z", self.source)
        self.assertIn("073400Z", self.source)
        self.assertIn("081200Z", self.source)
        self.assertIn("082400Z", self.source)
        self.assertIn("092800Z", self.source)
        self.assertIn("090500Z", self.source)
        self.assertIn("094800Z", self.source)
        self.assertIn("095500Z", self.source)
        self.assertIn("102900Z", self.source)
        self.assertIn("113200Z", self.source)
        self.assertIn("120900Z", self.source)
        self.assertIn("122900Z", self.source)
        self.assertIn("085500Z", self.source)
        self.assertIn("090600Z", self.source)
        self.assertIn("101500Z", self.source)
        self.assertIn("103500Z", self.source)
        self.assertIn("101800Z", self.source)
        self.assertIn("114700Z", self.source)
        self.assertIn("review-296", self.source)
        self.assertIn("50be060", self.source)
        self.assertIn("Freeze lifted", self.source)
        self.assertIn("120500Z", self.source)
        self.assertIn("124800Z", self.source)
        self.assertIn("131500Z", self.source)
        self.assertIn("138000Z", self.source)
        self.assertIn("144500Z", self.source)
        self.assertIn("155200Z", self.source)
        self.assertIn("161600Z", self.source)
        self.assertIn("162700Z", self.source)
        self.assertIn("170000Z", self.source)
        self.assertIn("052700Z", self.source)
        self.assertIn("hi_fingerprint_hash_drift_with_equal_printed_core", self.source)
        self.assertIn("055000Z", self.source)
        self.assertIn("fingerprintDynFlags_cpp_path_strings", self.source)
        self.assertIn("061000Z", self.source)
        self.assertIn("evidence_gap_live_stage1_componentsgraph_argv", self.source)
        self.assertIn("062000Z", self.source)
        self.assertIn("wrapper_cannot_reconstruct_live_stage1_mutation", self.source)
        self.assertIn("063500Z", self.source)
        self.assertIn("e4-bootstrap-ghc", self.source)
        self.assertIn("--no-object-determinism", self.source)
        self.assertIn("065500Z", self.source)
        self.assertIn("125000Z", self.source)
        self.assertIn("130000Z", self.source)
        self.assertIn("cabal_e1_bootstrap_with_compiler_wrap", self.source)
        self.assertIn("host_stage1_componentsgraph_live_argv_absent", self.source)
        self.assertIn("132000Z", self.source)
        self.assertIn("132500Z", self.source)
        self.assertIn("3h1j8bps", self.source)
        self.assertIn("001200Z", self.source)
        self.assertIn("001500Z", self.source)
        self.assertIn("cross_realization_host_componentsgraph_live_argv_comparison", self.source)
        self.assertIn("e1be0f64", self.source)
        self.assertIn("020000Z", self.source)
        self.assertIn("cqdyhxrj", self.source)
        self.assertIn("030500Z", self.source)
        self.assertIn("yw2v17c", self.source)
        self.assertIn("same_drv_nondeterminism_outside_host_componentsgraph_d12_tokens", self.source)
        self.assertIn("033000Z", self.source)
        self.assertIn("034500Z", self.source)
        self.assertIn("stage1_interface_hash_only", self.source)
        self.assertIn("Distribution/Simple/Utils.hi", self.source)
        self.assertIn("114800Z", self.source)
        self.assertIn("opaque true roots", self.source)
        self.assertIn("Paths_happy_lib", self.source)
        self.assertIn("035000Z", self.source)
        self.assertIn("040000Z", self.source)
        self.assertIn("stage1_paths_cabal_out_store_hash_self_reference", self.source)
        self.assertIn("041000Z", self.source)
        self.assertIn("041200Z", self.source)
        self.assertIn("041500Z", self.source)
        self.assertIn("042000Z", self.source)
        self.assertIn("042500Z", self.source)
        self.assertIn("A_placeholder_out", self.source)
        self.assertIn("043000Z", self.source)
        self.assertIn("044000Z", self.source)
        self.assertIn("paths_out_placeholder", self.source)
        self.assertIn("174500Z", self.source)
        self.assertIn("174600Z", self.source)
        self.assertIn("175100Z", self.source)
        self.assertIn("102400Z", self.source)
        self.assertIn("i1dm2zny", self.source)
        self.assertIn("1jsdhs6s", self.source)
        self.assertIn("4wma2186", self.source)
        self.assertIn("response file shadow root not writable", self.source)
        self.assertIn("cbits/utils.c", self.source)
        self.assertIn("84af39af", self.source)
        self.assertIn("8bfec1bb", self.source)
        self.assertIn("020000Z", self.source)
        self.assertIn("021500Z", self.source)
        self.assertIn("FIX PERMITTED", self.source)
        self.assertIn("030000Z", self.source)
        self.assertIn("031500Z", self.source)
        self.assertIn("032000Z", self.source)
        self.assertIn("033500Z", self.source)
        self.assertIn("050000Z", self.source)
        self.assertIn("063000Z", self.source)
        self.assertIn("review-346", self.source)
        self.assertIn("d0919f64", self.source)
        self.assertIn("FIX ACCEPTED", self.source)
        self.assertIn("HsBaseConfig.h", self.source)
        self.assertIn("qr3aa9a41", self.source)
        self.assertIn("jcw89klg", self.source)
        self.assertIn("first realization", self.source)
        self.assertIn("234500Z", self.source)
        self.assertIn("231000Z", self.source)
        self.assertIn("112500Z", self.source)
        self.assertIn("220000Z", self.source)
        self.assertIn("vpfkzw57", self.source)
        self.assertIn("c6627d61", self.source)
        self.assertIn("095gbjnd", self.source)
        self.assertIn("13556", self.source)
        self.assertIn("cause unknown", self.source)
        self.assertIn("fix_permitted</code> false", self.source)
        self.assertIn("no wire20 yet", self.source)
        self.assertIn("1ppavbj5", self.source)
        self.assertIn("d48ea772", self.source)
        self.assertIn("3e0badf", self.source)
        self.assertIn("e754d22", self.source)
        self.assertIn("Historical class", self.source)
        self.assertIn("7790", self.source)
        self.assertIn("3577", self.source)
        self.assertIn("-outputdir", self.source)
        self.assertIn("production-falsified", self.source)
        self.assertIn("14c75b4d", self.source)
        self.assertIn("8e49b028", self.source)
        self.assertIn("ef2a80fb", self.source)
        self.assertIn("2ac2acc0", self.source)
        self.assertIn("a8dcd96f", self.source)
        self.assertIn("103000Z", self.source)
        self.assertIn("2208328d", self.source)
        self.assertIn("77d5aae8", self.source)
        self.assertIn("100800Z", self.source)
        self.assertIn("stage2", self.source)
        self.assertIn("rel_has_store_hash", self.source)
        self.assertIn("FileExistsError", self.source)
        self.assertIn("77d5aae8", self.source)
        self.assertIn("11071dc8", self.source)
        self.assertIn("b8c58f6f", self.source)
        self.assertIn("e7282a3d", self.source)
        self.assertIn("2c780da1", self.source)
        self.assertIn("9bf3ccec", self.source)
        self.assertIn("594d9b63", self.source)
        self.assertIn("230500Z", self.source)
        self.assertIn("stage1_ncg_local_unique_label_spelling_nondet", self.source)
        self.assertIn("stage1_data_reloc_stable_target_pair_swap", self.source)
        self.assertIn("single_causal_lever_proven", self.source)
        self.assertIn("Message.o", self.source)
        self.assertIn("231000Z", self.source)
        self.assertIn("stage1_macho_symtab_reloc_metadata_nondet", self.source)
        self.assertIn("003000Z", self.source)
        self.assertIn("004000Z", self.source)
        self.assertIn("bootstrap_ghc_9_8_4_unique_nondeterminism_in_stage1_codegen", self.source)
        self.assertIn("nonDetCmpUnique", self.source)
        self.assertIn("showUnique", self.source)

    def test_local_links_resolve(self) -> None:
        for href in self.parser.hrefs:
            if href.startswith(("#", "http://", "https://", "mailto:")):
                continue
            target = (REPORT.parent / href.split("#", 1)[0]).resolve()
            self.assertTrue(target.exists(), f"missing report link target: {href}")

    def test_document_is_self_contained_and_accessible(self) -> None:
        self.assertNotIn("<script", self.source.lower())
        self.assertNotIn("http://", self.source.lower())
        self.assertNotIn("https://", self.source.lower())
        self.assertIn('<main id="main-content">', self.source)
        self.assertIn('href="#main-content"', self.source)


if __name__ == "__main__":
    unittest.main()
