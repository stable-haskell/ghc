#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 194000Z --show-iface forensics.

No compiler build. Does not edit nix/native-ghc.nix. Does not claim AC6.
Supersedes 192200Z P-DET-PREFIX as a GHC -fdebug-prefix-map experiment.
"""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

def _goal_0001_status() -> str:
    """Goal 0001's lifecycle status, read from machine-readable truth."""
    state = json.loads(
        (ROOT / "state/goal-state.json").read_text(encoding="utf-8")
    )
    return next(g["status"] for g in state["goals"] if g["id"] == "0001")

NIX = ROOT / "nix/native-ghc.nix"
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
INVARIANTS = ROOT / "docs/architecture/INVARIANTS.md"
EV = ROOT / "oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism"
SRC = EV / "sources"
NON_PATHS = (
    "lib_aarch64-apple-darwin_ghc-prim-0.13.1_Dummy.hi.txt",
    "lib_aarch64-apple-darwin_Cabal-3.17.0.1_Distribution_Backpack_Id.hi.txt",
    "lib_aarch64-apple-darwin_Cabal-3.17.0.1_Distribution_Backpack_ComponentsGraph.hi.txt",
    "lib_aarch64-apple-darwin_base-4.22.0.0_Prelude.hi.txt",
    "lib_aarch64-apple-darwin_ghc-9.14_GHC_Cmm_Parser.hi.txt",
)
PATHS = (
    "lib_aarch64-apple-darwin_Cabal-3.17.0.1_Paths_Cabal.hi.txt",
    "lib_aarch64-apple-darwin_haddock-api-2.33.0_Paths_haddock_api.hi.txt",
)


def _summary() -> dict:
    return json.loads((EV / "show-iface/summary.json").read_text(encoding="utf-8"))


def _record(name: str) -> dict:
    for rec in _summary()["records"]:
        if rec["file"] == name:
            return rec
    raise AssertionError(name)


class IfaceDeterminismTests(unittest.TestCase):
    def test_store_prefix_norm_only_two_known_outputs(self) -> None:
        summary = _summary()
        self.assertEqual(
            summary["normalized_prefixes_only"],
            [
                "/nix/store/fwm0rr1nqbyaykayyba3pmv3cfqpl3c4-ghc-jvm-native-oracle-9.14",
                "/nix/store/vpsl64q976hs7qbjzfqr7kg5sq3c65s0-ghc-jvm-native-oracle-9.14",
            ],
        )
        self.assertEqual(summary["placeholder"], "$GHC_ORACLE_OUT")
        self.assertTrue(summary["not_an_oracle"])
        for rec in summary["records"]:
            self.assertFalse(rec["norm_equal"])
            self.assertFalse(rec["contains_output_store_after_norm"])
            self.assertNotEqual(rec["orig_sha256"], rec["rebuild_sha256"])
            self.assertNotEqual(rec["norm_orig_sha256"], rec["norm_rebuild_sha256"])
            self.assertEqual(len(rec["diff_sha256"]), 64)

    def test_dummy_and_id_only_iface_and_flags_after_store_norm(self) -> None:
        for name in NON_PATHS:
            rec = _record(name)
            self.assertTrue(rec["hash_keys_equal"]["ABI hash"], name)
            self.assertTrue(rec["hash_keys_equal"]["src hash"], name)
            self.assertTrue(rec["hash_keys_equal"]["opt hash"], name)
            self.assertTrue(rec["hash_keys_equal"]["hpc hash"], name)
            self.assertTrue(rec["hash_keys_equal"]["plugin hash"], name)
            self.assertTrue(rec["hash_keys_equal"]["orphan hash"], name)
            self.assertFalse(rec["hash_keys_equal"]["interface hash"], name)
            self.assertFalse(rec["hash_keys_equal"]["flags fingerprint"], name)
            self.assertFalse(rec["still_contains_nix_var_builds_after_store_norm"], name)
            dump = (EV / "show-iface/norm-orig" / name).read_text(encoding="utf-8")
            self.assertNotIn("/nix/var/nix/builds", dump)
            self.assertNotIn("/nix/store/fwm0rr1n", dump)
            self.assertNotIn("/nix/store/vpsl64q9", dump)
        dummy = _record("lib_aarch64-apple-darwin_ghc-prim-0.13.1_Dummy.hi.txt")
        self.assertEqual(dummy["diff_bytes"], 997)
        self.assertEqual(
            dummy["diff_sha256"],
            "0dce4fb46fff64a98c921c85af950fefde22f1915510e5bee1351198c246da73",
        )
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        stats = {row["file"]: row for row in meas["show_iface_diff_stats"]}
        self.assertEqual(stats["lib_aarch64-apple-darwin_ghc-prim-0.13.1_Dummy.hi.txt"]["plus_lines"], 2)
        self.assertEqual(stats["lib_aarch64-apple-darwin_ghc-prim-0.13.1_Dummy.hi.txt"]["minus_lines"], 2)
        self.assertEqual(
            stats["lib_aarch64-apple-darwin_Cabal-3.17.0.1_Distribution_Backpack_Id.hi.txt"]["plus_lines"],
            2,
        )

    def test_paths_still_have_nix_var_builds_and_abi_src_differ(self) -> None:
        for name in PATHS:
            rec = _record(name)
            self.assertFalse(rec["hash_keys_equal"]["ABI hash"], name)
            self.assertFalse(rec["hash_keys_equal"]["src hash"], name)
            self.assertFalse(rec["hash_keys_equal"]["interface hash"], name)
            self.assertFalse(rec["hash_keys_equal"]["flags fingerprint"], name)
            self.assertTrue(rec["still_contains_nix_var_builds_after_store_norm"], name)
            orig = (EV / "show-iface/norm-orig" / name).read_text(encoding="utf-8")
            rebuild = (EV / "show-iface/norm-rebuild" / name).read_text(encoding="utf-8")
            self.assertIn("/nix/var/nix/builds/nix-40913-764422641/", orig)
            self.assertIn("/nix/var/nix/builds/nix-41031-19990418/", rebuild)
            self.assertIn("source/_build/stage2/store/host/aarch64-apple-darwin/bin", orig)
            self.assertNotIn("$GHC_ORACLE_OUT", orig)
        cabal = _record("lib_aarch64-apple-darwin_Cabal-3.17.0.1_Paths_Cabal.hi.txt")
        self.assertEqual(cabal["orig_bytes"] - cabal["rebuild_bytes"], 6)

    def test_raw_offsets_12_32_are_relbin_and_iface_hash(self) -> None:
        layout = json.loads((EV / "iface-header-layout.json").read_text(encoding="utf-8"))
        fields = {row["bytes"]: row["field"] for row in layout["layout"]}
        self.assertIn("RelBinPtr to mi_ext_fields", fields["10-13"])
        self.assertIn("mi_iface_hash", fields["31-32+"])
        self.assertEqual(layout["layout"][0]["value_64bit"], "0x01face64")
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        by_label = {row["label"]: row for row in meas["raw_hi"]}
        self.assertEqual(by_label["Id.hi"]["first_diff_offset"], 31)
        self.assertEqual(by_label["Id.hi"]["orig_bytes"], by_label["Id.hi"]["rebuild_bytes"])
        self.assertEqual(by_label["Dummy.hi"]["first_diff_offset"], 13)
        self.assertEqual(by_label["Dummy.hi"]["orig_bytes"], 822)
        self.assertEqual(by_label["Dummy.hi"]["rebuild_bytes"], 824)
        self.assertTrue(by_label["Id.hi"]["orig_head_hex"].startswith("01face640439313430"))
        src = (SRC / "GHC.Iface.Binary.writeBinIface.hs").read_text(encoding="utf-8")
        self.assertIn("0x1face64", src)
        self.assertIn("put_ bh (show hiVersion)", src)
        mod = (SRC / "GHC.Unit.Module.ModIface.Binary.hs").read_text(encoding="utf-8")
        self.assertIn("put_ bh iface_hash", mod)

    def test_fingerprint_dynflags_hashes_include_paths_not_ghcversion_file(self) -> None:
        fp = (SRC / "GHC.Iface.Recomp.Flags.fingerprintDynFlags.hs").read_text(encoding="utf-8")
        self.assertIn("ifaceCppIncludes = map normalise $ flattenIncludes includePathsMinusImplicit", fp)
        self.assertNotIn("ghcVersionFile", fp)
        iface = (SRC / "GHC.Iface.Flags.IfaceDynFlags.hs").read_text(encoding="utf-8")
        self.assertIn("ifaceCppOptions", iface)
        self.assertNotIn("ghcVersionFile", iface)

    def test_no_debug_prefix_map_in_recipe_or_excerpts(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertNotIn("debug-prefix-map", text)
        self.assertNotIn("SOURCE_DATE_EPOCH", text)
        self.assertNotIn("no_uuid", text)
        flags = json.loads((EV / "flags-inventory.json").read_text(encoding="utf-8"))
        by_name = {row["name"]: row for row in flags["controls"]}
        self.assertFalse(by_name["-fdebug-prefix-map (Haskell)"]["exists_in_ghc_9_14"])
        self.assertTrue(by_name["-fobject-determinism"]["exists_in_ghc_9_14"])
        self.assertFalse(by_name["-fobject-determinism"]["defaultFlags_contains_Opt_ObjectDeterminism"])
        self.assertEqual(by_name["-fobject-determinism"]["ci_makefile"], "absent")
        self.assertFalse(by_name["SOURCE_DATE_EPOCH"]["in_ghc_src"])
        already = " ".join(flags["stable_haskell_ci_already_uses"])
        unused = " ".join(flags["stable_haskell_ci_does_not_use"])
        self.assertIn("-fhide-source-paths -j", already)
        self.assertNotIn("-fobject-determinism", already)
        self.assertIn("-fobject-determinism", unused)
        default_flags = (SRC / "GHC.Driver.DynFlags.defaultFlags.hs").read_text(encoding="utf-8")
        self.assertNotIn("Opt_ObjectDeterminism", default_flags)
        codegen = (SRC / "GHC.Driver.Flags.codeGenFlags.hs").read_text(encoding="utf-8")
        self.assertIn("Opt_ObjectDeterminism", codegen)

    def test_makefile_ghcversion_file_is_curdir_hadrian_is_relative(self) -> None:
        mk = (SRC / "Makefile.cabal-build-argv").read_text(encoding="utf-8")
        self.assertIn("--store-dir $(call NORMALIZE_FP,$(CURDIR)/$(STORE_DIR))", mk)
        self.assertIn(
            '--ghc-options "-ghcversion-file=$(call NORMALIZE_FP,$(CURDIR)/rts/include/ghcversion.h)"',
            mk,
        )
        hadrian = (SRC / "hadrian.Ghc.ghcversion-file.hs").read_text(encoding="utf-8")
        self.assertIn('arg "-ghcversion-file=rts/include/ghcversion.h"', hadrian)
        common = (SRC / "cabal.project.common.program-options").read_text(encoding="utf-8")
        self.assertIn("ghc-options: -fhide-source-paths -j", common)
        self.assertNotIn("object-determinism", common)
        hide = (SRC / "GHC.Unit.Module.Graph.hide-source-paths.hs").read_text(encoding="utf-8")
        self.assertIn("Opt_HideSourcePaths", hide)
        ci = (SRC / "ci.yml.build").read_text(encoding="utf-8")
        self.assertIn("make QUIET=1 DYNAMIC=", ci)
        self.assertIn("USE_SYSTEM_CABAL=1", ci)

    def test_paths_absolute_because_haslibs_and_store_pkgroot(self) -> None:
        paths = (SRC / "Cabal.PathsModule.generatePathsModule.hs").read_text(encoding="utf-8")
        self.assertIn("hasLibs pkg_descr -- we can only make progs relocatable", paths)
        self.assertIn("absoluteInstallCommandDirs pkg_descr lbi cid NoCopyDest", paths)
        inst = (SRC / "Cabal.ProjectPlanning.computeInstallDirs.hs").read_text(encoding="utf-8")
        self.assertIn("simplePackageInstallDirs pkgroot (elabUnitId elab)", inst)
        self.assertIn("pkgroot = takeDirectory (storePackageDBPath storeDirLayout", inst)
        store = (SRC / "Cabal.DistDirLayout.storeDirectory.hs").read_text(encoding="utf-8")
        self.assertIn("storeRoot </> prettyShow stage </> betterPlatform toolchain", store)

    def test_ordered_plan_has_independent_falsifiers_and_rejects_debug_prefix_map(self) -> None:
        proposal = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("not executed", proposal.lower())
        self.assertIn("withdrawn", proposal.lower())
        self.assertIn("does **not** edit `nix/native-ghc.nix`", proposal)
        self.assertIn("E1 P-DET-STOREDIR", proposal)
        self.assertIn("E2 P-DET-BUILDDIR", proposal)
        self.assertIn("E3 P-DET-C-FILEMAP", proposal)
        self.assertIn("E4 P-DET-OBJECT-DETERMINISM", proposal)
        self.assertIn("E5 P-DET-THREADS", proposal)
        self.assertIn("E7 P-DET-UUID", proposal)
        self.assertIn("**Falsifier:**", proposal)
        self.assertIn("GHC `-fdebug-prefix-map` (does not exist in 9.14)", proposal)
        self.assertIn("-optc-ffile-prefix-map", proposal)
        self.assertNotIn("weaken AC6", proposal.lower())

    def test_ac6_and_recipe_still_unchecked(self) -> None:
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
        expected = ROOT / "oracle/expected/0001"
        # 2026-09-04: was an unconditional absence assertion, reached via the
        # EXPECTED module variable rather than a literal path -- which is why a
        # grep for "expected/0001" missed it in the first census. Same
        # generalisation as the literal-path sites: Goal 0020 was forbidden
        # from capturing Goal 0001's oracle corpus, that constraint expired
        # when 0020 completed, and capturing the corpus is Goal 0001
        # implementation step 3. A premature capture still fails here.
        if _goal_0001_status() not in ("active", "complete"):
            self.assertFalse(expected.exists())

    def test_hide_source_paths_is_progress_only(self) -> None:
        hide = (SRC / "GHC.Unit.Module.Graph.hide-source-paths.hs").read_text(encoding="utf-8")
        self.assertIn("then text mod_str", hide)
        self.assertIn("moduleNodeInfoSource", hide)
        unique = (SRC / "GHC.Cmm.UniqueRenamer.note.hs").read_text(encoding="utf-8")
        self.assertIn("guarded by -fobject-determinism", unique)


if __name__ == "__main__":
    unittest.main()
