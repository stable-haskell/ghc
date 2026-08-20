#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of the 183116Z --rebuild mismatch and 192200Z forensics.

No compiler build. Does not edit nix/native-ghc.nix. Does not claim AC6.
"""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NIX = ROOT / "nix/native-ghc.nix"
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
REBUILD = ROOT / "oracle/0001/evidence/2026-08-20T183116Z-0020-native-ghc-rebuild"
FORENSICS = ROOT / "oracle/0001/evidence/2026-08-20T192200Z-0020-rebuild-forensics"
INVARIANTS = ROOT / "docs/architecture/INVARIANTS.md"

ORIG_BIN = "7152296feff9fa4d522cfed8032b3b39b8e3c1a83d1dc9a28a7e4391b773b8af"
NEW_BIN = "6487a8b282b06689b57eff27a939bf0e7049f35056b86addd5712155c5c615d1"
NIX_SHA = "00d6631afeaba4f35aad47492fc8a67a5ef3c1c87620c4a0ad6e90f86f787223"


class RebuildNondeterminismTests(unittest.TestCase):
    def test_rebuild_log_records_nondeterministic_output(self) -> None:
        log = (REBUILD / "nix-build.log").read_text(encoding="utf-8", errors="replace")
        self.assertIn("may not be deterministic", log)
        self.assertIn("zj7chm3v062qinhl3k6zm4arvff4a6l5-ghc-jvm-native-oracle-9.14.drv", log)
        self.assertIn("fwm0rr1nqbyaykayyba3pmv3cfqpl3c4-ghc-jvm-native-oracle-9.14", log)
        cmp_ = json.loads((REBUILD / "comparison.json").read_text(encoding="utf-8"))
        self.assertFalse(cmp_["ac6_second_build_reproduces"])
        self.assertEqual(cmp_["original"]["binary_sha256"], ORIG_BIN)
        self.assertEqual(cmp_["rebuild"]["binary_sha256"], NEW_BIN)
        self.assertNotEqual(ORIG_BIN, NEW_BIN)

    def test_ac6_and_i063_text_not_weakened(self) -> None:
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn(
            "A second clean build (or Nix substitution from the same\n"
            "      derivation identity) reproduces the binary SHA-256 or the Nix\n"
            "      output hash.",
            goal,
        )
        self.assertIn("- [ ] A second clean build", goal)
        inv = INVARIANTS.read_text(encoding="utf-8")
        self.assertIn("I-063", inv)
        self.assertIn("Detached rebuild and hash comparison", inv)

    def test_recipe_still_has_parallel_threads_and_no_prefix_map(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        hist = json.loads((FORENSICS / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(hist["recipe_sha256_native_ghc_nix"], NIX_SHA)
        self.assertIn("enableParallelBuilding = true;", text)
        self.assertIn("THREADS=$NIX_BUILD_CORES", text)
        self.assertNotIn("debug-prefix-map", text)
        self.assertNotIn("ffile-prefix-map", text)
        self.assertNotIn("SOURCE_DATE_EPOCH", text)
        self.assertIn(
            'tarfile.open("_build/packages/hackage.haskell.org/01-index.tar.gz", "w:gz").close()',
            text,
        )

    def test_forensics_records_sandbox_paths_and_hi_class(self) -> None:
        emb = json.loads((FORENSICS / "embedded-paths.json").read_text(encoding="utf-8"))
        self.assertEqual(emb["occurrences_in_bin_ghc"], 303)
        self.assertEqual(len(emb["relative_suffixes"]), 7)
        suffixes = {row["suffix"] for row in emb["relative_suffixes"]}
        self.assertIn(
            "source/_build/stage2/build/host/aarch64-apple-darwin/ghc-9.14/build/GHC/Cmm/Parser.hs",
            suffixes,
        )
        self.assertEqual(emb["hi_with_prefix_count"], 2)
        self.assertEqual(emb["hi_total"], 2215)
        self.assertFalse(emb["recipe_has_debug_prefix_map"])
        hi = json.loads((FORENSICS / "hi-header.json").read_text(encoding="utf-8"))
        self.assertEqual(hi["changed_hi"], 2215)
        self.assertEqual(hi["identical_hi"], 0)
        inv = json.loads((FORENSICS / "inventory.json").read_text(encoding="utf-8"))
        self.assertEqual(inv["content_changed"], 2244)
        self.assertEqual(inv["mtime_differ"], 0)
        self.assertEqual(inv["identical_package_conf_files"], 54)
        self.assertFalse(inv["rebuild_check_valid_in_nix_db"])

    def test_proposal_is_not_executed_and_has_falsifiers(self) -> None:
        proposal = (FORENSICS / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("not executed", proposal.lower())
        self.assertIn("P-DET-PREFIX", proposal)
        self.assertIn("P-DET-PATHS", proposal)
        self.assertIn("P-DET-IFACE", proposal)
        self.assertIn("Falsifier:", proposal)
        self.assertIn("does **not** edit `nix/native-ghc.nix`", proposal)
        self.assertIn("post-build", proposal.lower())
        self.assertNotIn("weaken AC6", proposal.lower())
        nix = NIX.read_text(encoding="utf-8")
        self.assertNotIn("P-DET-PREFIX", nix)

    def test_macho_uuid_and_info_path_keys(self) -> None:
        macho = json.loads((FORENSICS / "mach-o.json").read_text(encoding="utf-8"))
        self.assertEqual(macho["byte_delta"], 1296)
        self.assertNotEqual(macho["original"]["lc_uuid"], macho["rebuild"]["lc_uuid"])
        info = json.loads((FORENSICS / "ghc-info.json").read_text(encoding="utf-8"))
        self.assertEqual(info["project_git_commit_id_both"], "GIT_COMMIT_ID")
        self.assertEqual(
            set(info["differing_keys"]),
            {"Global Package DB", "LibDir", "unlit command"},
        )


if __name__ == "__main__":
    unittest.main()
