#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""E4 P-DET-HOST-GHC-FARM live wiring under review 282137c.

Wrap dir + sibling farm, no --with-hc-pkg, realpath onto
$out/cabal-store/stage1. Preserve 9852f9b/7d7a5a1 and failed drvs
7kfih24k/wbjzpip6. No compiler build in this module.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import tempfile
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
LIVE_WRAPPER = ROOT / "nix/cabal-e1-storedir-wrapper.py"
MAKEFILE = ROOT / "Makefile"
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
EVIDENCE = (
    ROOT / "oracle/0001/evidence/2026-08-21T025500Z-0020-e4-host-ghc-farm"
)
PROPOSAL = EVIDENCE / "proposal.md"
PROPOSED = EVIDENCE / "cabal-e4-host-ghc-farm.py"
MEAS = EVIDENCE / "measurements.json"
REJECTED_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T024500Z-0020-e4-host-ghc-wrap-review"
    / "README.md"
)
FARM_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T031000Z-0020-e4-host-ghc-farm-review"
    / "README.md"
)
E4_ALLBUILD = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T011900Z-0020-e4-object-determinism-build"
    / "measurements.json"
)
E4_GHC14 = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T013900Z-0020-e4-ghc14-compiler-build"
    / "measurements.json"
)
FARM_BUILD = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T032700Z-0020-e4-host-ghc-farm-build"
    / "measurements.json"
)
FARM_REBUILD = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T041600Z-0020-e4-host-ghc-farm-rebuild"
    / "comparison.json"
)
FARM_AC6_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T050000Z-0020-e4-host-ghc-farm-ac6-review"
    / "README.md"
)
PRE_FARM_NIX_SHA = "196dc54e6be2a3154d7816c1f24766e643035906e20a0632a31be4ac004c68f1"
PRE_FARM_WRAP_SHA = "5f5e83a2c17acecdb3bbe568efafb47b362fe72fc2f9b3e21e5435f0e7d412d2"

OUT = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-ghc-jvm-native-oracle-9.14"
NIX_BUILD_TOP = "/nix/var/nix/builds/nix-41031-19990418"
STAGE1_GHC14_GIVEN = (
    f"{NIX_BUILD_TOP}/source/_build/stage1/store/host/"
    "aarch64-apple-darwin/bin/ghc"
)
BOOTSTRAP_GHC984 = (
    "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"
)
FILEMAP = f"-optc-ffile-prefix-map={NIX_BUILD_TOP}=/build"
OBJDET = "-fobject-determinism"
WRAP_GHC = f"{OUT}/e4-host-ghc/bin/ghc"


def load_mod(path: Path, name: str):
    spec = importlib.util.spec_from_file_location(name, path)
    if spec is None or spec.loader is None:
        raise AssertionError(f"missing {path}")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def stage2_argv(compiler: str, *, equals: bool = False) -> list[str]:
    argv = [
        "--remote-repo-cache",
        "/tmp/packages",
        "--store-dir",
        f"{NIX_BUILD_TOP}/source/_build/stage2/store",
        "build",
        "--project-file",
        "cabal.project.stage2.static",
        "--builddir",
        f"{NIX_BUILD_TOP}/source/_build/stage2",
    ]
    if equals:
        argv.append(f"--with-compiler={compiler}")
    else:
        argv.extend(["--with-compiler", compiler])
    argv.extend(
        [
            "--with-build-compiler",
            BOOTSTRAP_GHC984,
            "--ghc-options",
            "-ghcversion-file=/tmp/ghcversion.h",
            "--ghc-options",
            FILEMAP,
            "--ghc-options",
            OBJDET,
        ]
    )
    return argv


class E4HostGhcFarmProposalTests(unittest.TestCase):
    def test_rejected_parent_wrap_stays_rejected(self) -> None:
        review = REJECTED_REVIEW.read_text(encoding="utf-8")
        self.assertIn("MUST NOT implement P-DET-HOST-GHC-WRAP", review)
        self.assertIn("buildHcPkg", review)
        self.assertNotEqual(
            hashlib.sha256(NIX.read_bytes()).hexdigest(), PRE_FARM_NIX_SHA
        )
        self.assertNotEqual(
            hashlib.sha256(LIVE_WRAPPER.read_bytes()).hexdigest(), PRE_FARM_WRAP_SHA
        )
        nix = NIX.read_text(encoding="utf-8")
        self.assertNotIn("--with-hc-pkg", nix)

    def test_live_wrapper_wires_farm_not_ghc_options(self) -> None:
        live = load_mod(LIVE_WRAPPER, "live_e4_farm_wrapper")
        self.assertTrue(hasattr(live, "apply_host_farm"))
        self.assertTrue(hasattr(live, "materialize_host_farm"))
        self.assertFalse(hasattr(live, "inject_object_determinism"))
        text = LIVE_WRAPPER.read_text(encoding="utf-8")
        self.assertIn("P-DET-HOST-GHC-FARM", text)
        self.assertIn("apply_host_farm", text)
        self.assertNotIn("inject_object_determinism", text)
        self.assertIn("Do NOT pass --with-hc-pkg", text)
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out"
            stable = (
                out
                / "cabal-store"
                / "stage1"
                / "host"
                / "aarch64-apple-darwin"
                / "bin"
            )
            stable.mkdir(parents=True)
            (stable / "ghc").write_text("real-ghc\n", encoding="utf-8")
            (stable / "ghc-pkg").write_text("real-pkg\n", encoding="utf-8")
            (stable / "hsc2hs").write_text("real-hsc\n", encoding="utf-8")
            nonce_root = (
                Path(tmp) / "nix" / "var" / "nix" / "builds" / "nix-95305-2043590137"
            )
            given_store = nonce_root / "source" / "_build" / "stage1" / "store"
            given_store.parent.mkdir(parents=True)
            os.symlink(out / "cabal-store" / "stage1", given_store)
            given = given_store / "host" / "aarch64-apple-darwin" / "bin" / "ghc"
            argv = stage2_argv(str(given))
            new = live.apply_host_farm(argv, str(out))
            wrap = str(out / "e4-host-ghc" / "bin" / "ghc")
            self.assertEqual(live.with_compiler_value(new), wrap)
            self.assertEqual(live.with_build_compiler_value(new), BOOTSTRAP_GHC984)
            self.assertIsNone(live.with_hc_pkg_value(new))
            ghc_opts = [
                new[i + 1]
                for i, arg in enumerate(new)
                if arg == "--ghc-options" and i + 1 < len(new)
            ]
            self.assertIn(FILEMAP, ghc_opts)
            self.assertNotIn(OBJDET, ghc_opts)
            script = Path(wrap).read_text(encoding="utf-8")
            self.assertIn(os.path.realpath(stable / "ghc"), script)
            self.assertNotIn("nix-95305-2043590137", script)
            self.assertNotIn("-fwrite-if-self-recomp-flags", script)
            self.assertIn("optp_out_stable.py", script)
            self.assertIn("--real-ghc", script)
            self.assertTrue((Path(wrap).parent / "optp_out_stable.py").is_file())
            self.assertTrue((Path(wrap).parent / "ghc-pkg").is_symlink())
            hits = live.scan_nonce(str(Path(wrap).parent), extra_needles=("nix-95305-2043590137",))
            self.assertEqual(hits, [])
            already = [
                "build",
                "--with-compiler",
                wrap,
                "--with-build-compiler",
                BOOTSTRAP_GHC984,
                "--ghc-options",
                FILEMAP,
                "--ghc-options",
                OBJDET,
            ]
            redone = live.apply_host_farm(already, str(out))
            self.assertEqual(live.with_compiler_value(redone), wrap)
            self.assertNotIn(OBJDET, redone)
            self.assertEqual(redone.count("--with-compiler"), 1)
            self.assertIsNone(live.with_hc_pkg_value(redone))
            dangling = (
                out
                / "stage1"
                / "store"
                / "host"
                / "aarch64-apple-darwin"
                / "bin"
            )
            dangling.mkdir(parents=True)
            (dangling / "ghc").write_text("not-cabal-store\n", encoding="utf-8")
            with self.assertRaises(ValueError):
                live.apply_host_farm(stage2_argv(str(dangling / "ghc")), str(out))
        bootstrap = live.apply_host_farm(stage2_argv(BOOTSTRAP_GHC984), str(OUT))
        self.assertNotIn("e4-host-ghc", " ".join(bootstrap))
        nix = NIX.read_text(encoding="utf-8")
        self.assertIn("P-DET-HOST-GHC-FARM", nix)
        self.assertIn("e4-host-ghc", nix)
        self.assertNotIn("--with-hc-pkg", nix)

    def test_proposal_is_farm_not_with_hc_pkg_and_not_executed(self) -> None:
        text = PROPOSAL.read_text(encoding="utf-8")
        self.assertIn("P-DET-HOST-GHC-FARM", text)
        self.assertIn("not executed", text.lower())
        self.assertIn("realpath", text)
        self.assertIn("cabal-store/stage1", text)
        self.assertIn("Do **NOT** add `--with-hc-pkg`", text)
        self.assertIn("7d7a5a1", text)
        meas = json.loads(MEAS.read_text(encoding="utf-8"))
        self.assertTrue(meas["live_recipe_unchanged"])
        self.assertFalse(meas["facts"]["e5_started"])
        self.assertFalse(meas["facts"]["second_compiler_build"])
        self.assertFalse(meas["facts"]["adds_with_hc_pkg"])
        self.assertEqual(meas["facts"]["oracle_expected_0001"], "absent")

    def test_plan_rewrites_compiler_strips_flag_never_adds_hc_pkg(self) -> None:
        mod = load_mod(PROPOSED, "proposed_e4_host_farm")
        new = mod.plan_host_farm(stage2_argv(STAGE1_GHC14_GIVEN), OUT)
        self.assertEqual(mod.with_compiler_value(new), WRAP_GHC)
        self.assertEqual(mod.with_build_compiler_value(new), BOOTSTRAP_GHC984)
        self.assertIsNone(mod.with_hc_pkg_value(new))
        self.assertIsNone(mod.with_build_hc_pkg_value(new))
        ghc_opts = [
            new[i + 1]
            for i, arg in enumerate(new)
            if arg == "--ghc-options" and i + 1 < len(new)
        ]
        self.assertIn(FILEMAP, ghc_opts)
        self.assertNotIn(OBJDET, ghc_opts)
        eq_form = mod.plan_host_farm(
            stage2_argv(STAGE1_GHC14_GIVEN, equals=True), OUT
        )
        self.assertEqual(mod.with_compiler_value(eq_form), WRAP_GHC)
        self.assertIsNone(mod.with_hc_pkg_value(eq_form))

    def test_plan_does_not_wrap_bootstrap_malformed_or_recursively(self) -> None:
        mod = load_mod(PROPOSED, "proposed_e4_host_farm")
        cases = [
            stage2_argv(BOOTSTRAP_GHC984),
            ["build"],
            ["build", "--with-compiler"],
            ["build", "--with-compiler="],
            ["build", "--with-compiler", "--offline"],
            ["build", "--with-compiler", ""],
            ["build", "--with-compiler", "/usr/bin/ghc"],
            ["build", "--with-compiler", f"{OUT}/stage2/store/host/bin/ghc"],
            ["build", "--with-compiler", STAGE1_GHC14_GIVEN + "-pkg"],
            ["--version"],
            ["build", "--with-build-compiler", STAGE1_GHC14_GIVEN],
        ]
        for argv in cases:
            new = mod.plan_host_farm(argv, OUT)
            self.assertNotIn("e4-host-ghc", " ".join(new), msg=repr(argv))
        already = ["build", "--with-compiler", WRAP_GHC, "--ghc-options", OBJDET]
        redone = mod.plan_host_farm(already, OUT)
        self.assertEqual(mod.with_compiler_value(redone), WRAP_GHC)
        self.assertNotIn(OBJDET, redone)
        self.assertEqual(redone.count("--with-compiler"), 1)

    def test_realpath_rejects_nonce_and_accepts_cabal_store_stage1(self) -> None:
        mod = load_mod(PROPOSED, "proposed_e4_host_farm")
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out"
            stable = (
                out
                / "cabal-store"
                / "stage1"
                / "host"
                / "aarch64-apple-darwin"
                / "bin"
            )
            stable.mkdir(parents=True)
            real_ghc = stable / "ghc"
            real_pkg = stable / "ghc-pkg"
            real_hsc = stable / "hsc2hs"
            real_ghc.write_text("real-ghc\n", encoding="utf-8")
            real_pkg.write_text("real-pkg\n", encoding="utf-8")
            real_hsc.write_text("real-hsc\n", encoding="utf-8")
            nonce_root = (
                Path(tmp) / "nix" / "var" / "nix" / "builds" / "nix-95305-2043590137"
            )
            given_store = nonce_root / "source" / "_build" / "stage1" / "store"
            given_store.parent.mkdir(parents=True)
            os.symlink(out / "cabal-store" / "stage1", given_store)
            given = (
                given_store
                / "host"
                / "aarch64-apple-darwin"
                / "bin"
                / "ghc"
            )
            self.assertTrue(mod.contains_sandbox_nonce(str(given)))
            resolved = mod.resolve_stage1_realpath(str(given), str(out))
            self.assertEqual(os.path.realpath(resolved), os.path.realpath(real_ghc))
            self.assertFalse(mod.contains_sandbox_nonce(resolved))
            wrap = out / "e4-host-ghc" / "bin"
            result = mod.materialize_host_farm(str(given), str(wrap), str(out))
            script = (wrap / "ghc").read_text(encoding="utf-8")
            self.assertIn(os.path.realpath(real_ghc), script)
            self.assertNotIn("nix-95305-2043590137", script)
            self.assertTrue((wrap / "ghc-pkg").is_symlink())
            self.assertEqual(
                os.path.realpath(wrap / "ghc-pkg"), os.path.realpath(real_pkg)
            )
            hits = mod.scan_nonce(
                str(wrap), extra_needles=("nix-95305-2043590137",)
            )
            self.assertEqual(hits, [])
            self.assertIn("ghc-pkg", result["siblings"])
            self.assertIn("hsc2hs", result["siblings"])

    def test_materialize_fails_closed_when_realpath_not_stage1(self) -> None:
        mod = load_mod(PROPOSED, "proposed_e4_host_farm")
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out"
            (out / "cabal-store" / "stage1").mkdir(parents=True)
            other = Path(tmp) / "other" / "bin"
            other.mkdir(parents=True)
            ghc = other / "ghc"
            ghc.write_text("x\n", encoding="utf-8")
            with self.assertRaises(ValueError):
                mod.materialize_host_farm(str(ghc), str(out / "e4-host-ghc" / "bin"), str(out))

    def test_cabal_guessed_and_stage1_sibling_sets(self) -> None:
        mod = load_mod(PROPOSED, "proposed_e4_host_farm")
        self.assertEqual(mod.CABAL_REQUIRED_FROM_GHC, ("ghc-pkg",))
        self.assertEqual(
            mod.CABAL_GUESSED_FROM_GHC,
            ("ghc-pkg", "hsc2hs", "haddock", "hpc", "runghc"),
        )
        self.assertIn("ghc-pkg", mod.STAGE1_BIN_SIBLINGS)
        self.assertIn("hsc2hs", mod.STAGE1_BIN_SIBLINGS)
        self.assertIn("unlit", mod.STAGE1_BIN_SIBLINGS)
        self.assertNotIn("haddock", mod.STAGE1_BIN_SIBLINGS)
        self.assertNotIn("runghc", mod.STAGE1_BIN_SIBLINGS)
        src = PROPOSED.read_text(encoding="utf-8")
        self.assertNotIn("THREADS=1", src)
        self.assertNotIn("no_uuid", src)
        self.assertIn("Do NOT pass --with-hc-pkg", src)

    def test_prior_failures_preserved_and_makefile_lists_farm_test(self) -> None:
        old = json.loads(E4_ALLBUILD.read_text(encoding="utf-8"))
        self.assertEqual(old["facts"]["drv"].split("/")[-1][:8], "7kfih24k")
        remap = json.loads(E4_GHC14.read_text(encoding="utf-8"))
        self.assertEqual(remap["facts"]["drv"].split("/")[-1][:8], "wbjzpip6")
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn("- [ ] A second clean build", goal)
        # 2026-09-04: was an unconditional absence assertion. That pinned a
        # historical fact about Goal 0020 -- which was forbidden from capturing
        # Goal 0001's oracle corpus -- as a live invariant. Goal 0020 is
        # complete; capturing that corpus is Goal 0001 implementation step 3
        # and the prerequisite for its E2/E4 experiments, so the unconditional
        # form blocked the work it was never meant to block. Generalised to the
        # invariant: the corpus may exist only once Goal 0001 has started. A
        # premature capture (0001 ready or blocked) still fails here.
        if _goal_0001_status() not in ("active", "complete"):
            self.assertFalse((ROOT / "oracle/expected/0001").exists())
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("tests.provenance.test_e4_host_ghc_wrapper", makefile)
        self.assertIn("tests.provenance.test_e4_host_ghc_farm", makefile)

    def test_isolated_review_may_proceed_farm_not_e5(self) -> None:
        review = FARM_REVIEW.read_text(encoding="utf-8")
        self.assertIn("MAY proceed after this review", review)
        self.assertIn("materialize", review)
        self.assertIn("E5 **MUST NOT**", review)
        self.assertIn("wbjzpip6", review)
        self.assertIn("7kfih24k", review)
        report = json.loads((FARM_REVIEW.parent / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(
            report["verdict"],
            "P-DET-HOST-GHC-FARM MAY proceed after this review",
        )
        self.assertTrue(report["p_det_host_ghc_farm_may_proceed_after_this_review"])
        self.assertFalse(report["e5_may_proceed"])
        self.assertTrue(report["live_recipe_unchanged"])
        self.assertEqual(report["ac6_of_wbjzpip6"], "not-run")
        self.assertIn("treat stage2 failure as AC6", report["must_not"])
        self.assertIn(
            "MUST wire materialize",
            " ".join(report["review_points"]),
        )

    def test_synthetic_distinct_identities_and_nonce_clean(self) -> None:
        meas = json.loads(MEAS.read_text(encoding="utf-8"))
        syn = meas["synthetic"]
        self.assertTrue(syn["host_is_ghc14"])
        self.assertTrue(syn["build_is_ghc984"])
        self.assertTrue(syn["flag_on_host_argv"])
        self.assertFalse(syn["flag_on_build_running_lines"])
        self.assertTrue(syn["host_ghc_pkg_is_wrap_adjacent"])
        self.assertTrue(syn["build_ghc_pkg_is_ghc984"])
        self.assertTrue(syn["compile_build_setuplib_completed"])
        self.assertTrue(syn["compile_host_setuplib_unrecognised"])
        self.assertEqual(syn["nonce_hits"], [])
        self.assertFalse(syn["added_with_hc_pkg"])
        self.assertIn("ghc-pkg", syn["farm_siblings"])
        self.assertIn("hsc2hs", syn["farm_siblings"])

    def test_farm_first_realization_succeeds_and_ac6_fails(self) -> None:
        first = json.loads(FARM_BUILD.read_text(encoding="utf-8"))
        self.assertEqual(first["facts"]["drv"].split("/")[-1][:8], "r92vgm4a")
        self.assertEqual(first["command"]["exit_status"], 0)
        self.assertTrue(first["facts"]["e4_first_realization_succeeded"])
        self.assertTrue(first["facts"]["e4_stage2_succeeded"])
        self.assertEqual(first["facts"]["e4_stage2_toolchains_host"], "ghc-9.14")
        self.assertEqual(first["facts"]["e4_stage2_toolchains_build"], "ghc-9.8.4")
        self.assertFalse(first["facts"]["e4_log_with_hc_pkg_override"])
        self.assertFalse(first["facts"]["e4_unrecognised_flag_in_log"])
        self.assertEqual(first["facts"]["e4_wrap_nonce_hits"], [])
        self.assertTrue(first["facts"]["e4_wrap_script_has_object_determinism"])
        self.assertEqual(first["facts"]["paths_cabal_hi"]["nonce_count"], 0)
        self.assertEqual(first["facts"]["e4_bin_ghc_nonce_count"], 0)
        self.assertFalse(first["facts"]["e5_started"])
        cmp_ = json.loads(FARM_REBUILD.read_text(encoding="utf-8"))
        self.assertFalse(cmp_["ac6_second_build_reproduces"])
        self.assertTrue(cmp_["same_derivation"])
        self.assertTrue(cmp_["wrap_scripts_equal"])
        self.assertFalse(cmp_["binaries_equal"])
        self.assertFalse(cmp_["paths_hi_equal"])
        self.assertEqual(cmp_["paths_hi_first_diff_offset"], 13)
        self.assertTrue(cmp_["neither_embeds_sandbox_nonce"])
        self.assertEqual(cmp_["original"]["wrap_nonce_hits"], [])
        self.assertEqual(cmp_["rebuild"]["wrap_nonce_hits"], [])
        self.assertFalse(cmp_["e5_started"])
        self.assertIn("may not be deterministic", cmp_["nix_error"])
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn("- [ ] A second clean build", goal)
        # 2026-09-04: was an unconditional absence assertion. That pinned a
        # historical fact about Goal 0020 -- which was forbidden from capturing
        # Goal 0001's oracle corpus -- as a live invariant. Goal 0020 is
        # complete; capturing that corpus is Goal 0001 implementation step 3
        # and the prerequisite for its E2/E4 experiments, so the unconditional
        # form blocked the work it was never meant to block. Generalised to the
        # invariant: the corpus may exist only once Goal 0001 has started. A
        # premature capture (0001 ready or blocked) still fails here.
        if _goal_0001_status() not in ("active", "complete"):
            self.assertFalse((ROOT / "oracle/expected/0001").exists())

    def test_isolated_ac6_review_must_not_complete_e5_may(self) -> None:
        review = FARM_AC6_REVIEW.read_text(encoding="utf-8")
        self.assertIn("AC6 of drv `r92vgm4a` FAILED", review)
        self.assertIn("E5 `P-DET-THREADS` MAY proceed after this review", review)
        self.assertIn("THREADS=1", review)
        self.assertIn("enableParallelBuilding = false", review)
        self.assertIn("MUST NOT complete 0020", review)
        report = json.loads((FARM_AC6_REVIEW.parent / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(report["p_det_host_ghc_farm_ac6_of_r92vgm4a"], "failed")
        self.assertTrue(report["e5_may_proceed"])
        self.assertIn("complete 0020", report["must_not"])
        self.assertIn("treat first-realization or wrap identity as AC6", report["must_not"])
        self.assertIn("batch E5-E7", report["must_not"])
        self.assertEqual(report["base_commit"], "c8dcff7f9705e0a3eb1e0e6e310e0a25a929bd99")
