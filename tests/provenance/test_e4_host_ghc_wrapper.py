#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""E4 P-DET-HOST-GHC-WRAP rejected mapping contract.

Positive/negative/boundary tests of the rejected argv transformation
at 9852f9b / 7d7a5a1. Live recipe after review 282137c is
P-DET-HOST-GHC-FARM (no --with-hc-pkg). Preserve 7kfih24k and wbjzpip6.
No compiler build in this module.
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
    ROOT
    / "oracle/0001/evidence/2026-08-21T023200Z-0020-e4-host-ghc-wrapper"
)
PROPOSAL = EVIDENCE / "proposal.md"
PROPOSED = EVIDENCE / "cabal-e4-host-ghc-wrapper.py"
MEAS = EVIDENCE / "measurements.json"
REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T024500Z-0020-e4-host-ghc-wrap-review"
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
PRE_FARM_NIX_SHA = "196dc54e6be2a3154d7816c1f24766e643035906e20a0632a31be4ac004c68f1"
PRE_FARM_WRAP_SHA = "5f5e83a2c17acecdb3bbe568efafb47b362fe72fc2f9b3e21e5435f0e7d412d2"

OUT = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-ghc-jvm-native-oracle-9.14"
NIX_BUILD_TOP = "/nix/var/nix/builds/nix-41031-19990418"
STAGE1_GHC14 = (
    f"{NIX_BUILD_TOP}/source/_build/stage1/store/host/"
    "aarch64-apple-darwin/bin/ghc"
)
BOOTSTRAP_GHC984 = (
    "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"
)
FILEMAP = f"-optc-ffile-prefix-map={NIX_BUILD_TOP}=/build"
OBJDET = "-fobject-determinism"
WRAP_GHC = f"{OUT}/e4-host-ghc/bin/ghc"
WRAP_PKG = f"{OUT}/e4-host-ghc/bin/ghc-pkg"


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


class E4HostGhcWrapProposalTests(unittest.TestCase):
    def test_proposal_is_not_executed_and_forbids_e5(self) -> None:
        text = PROPOSAL.read_text(encoding="utf-8")
        self.assertIn("P-DET-HOST-GHC-WRAP", text)
        self.assertIn("not executed", text.lower())
        self.assertIn("does **not** change `nix/native-ghc.nix`", text)
        self.assertIn("--with-hc-pkg", text)
        self.assertIn("e4-host-ghc", text)
        self.assertIn("## Forbidden", text)
        self.assertIn("E5", text)
        meas = json.loads(MEAS.read_text(encoding="utf-8"))
        self.assertTrue(meas["live_recipe_unchanged"])
        self.assertFalse(meas["facts"]["e5_started"])
        self.assertFalse(meas["facts"]["second_compiler_build"])
        self.assertEqual(meas["facts"]["oracle_expected_0001"], "absent")
        self.assertTrue(meas["facts"]["cli_ghc_options_go_to_local_packages_both_stages"])
        self.assertTrue(
            meas["facts"]["host_binary_wrapper_does_not_inject_into_build_compiler"]
        )
        self.assertTrue(meas["facts"]["wrap_dir_without_ghc_pkg_fails_cabal_7620"])
        self.assertTrue(meas["facts"]["with_hc_pkg_overrides_sibling_lookup"])

    def test_live_recipe_is_farm_not_rejected_wrap(self) -> None:
        self.assertNotEqual(
            hashlib.sha256(NIX.read_bytes()).hexdigest(), PRE_FARM_NIX_SHA
        )
        self.assertNotEqual(
            hashlib.sha256(LIVE_WRAPPER.read_bytes()).hexdigest(), PRE_FARM_WRAP_SHA
        )
        live = load_mod(LIVE_WRAPPER, "live_e4_wrapper")
        self.assertTrue(hasattr(live, "apply_host_farm"))
        self.assertTrue(hasattr(live, "materialize_host_farm"))
        self.assertFalse(hasattr(live, "inject_object_determinism"))
        self.assertFalse(hasattr(live, "plan_host_wrap"))
        text = LIVE_WRAPPER.read_text(encoding="utf-8")
        self.assertIn("P-DET-HOST-GHC-FARM", text)
        self.assertIn("Do NOT pass --with-hc-pkg", text)
        self.assertNotIn("inject_object_determinism", text)
        nix = NIX.read_text(encoding="utf-8")
        self.assertIn("e4-host-ghc", nix)
        self.assertIn("P-DET-HOST-GHC-FARM", nix)
        self.assertNotIn("--with-hc-pkg", nix)
        self.assertNotIn("no_uuid", nix)

    def test_proposed_wraps_stage1_ghc14_and_strips_leaked_flag(self) -> None:
        mod = load_mod(PROPOSED, "proposed_e4_host_wrap")
        new = mod.plan_host_wrap(stage2_argv(STAGE1_GHC14), OUT)
        self.assertEqual(mod.with_compiler_value(new), WRAP_GHC)
        self.assertEqual(mod.with_hc_pkg_value(new), WRAP_PKG)
        self.assertEqual(mod.with_build_compiler_value(new), BOOTSTRAP_GHC984)
        ghc_opts = [
            new[i + 1]
            for i, arg in enumerate(new)
            if arg == "--ghc-options" and i + 1 < len(new)
        ]
        self.assertIn(FILEMAP, ghc_opts)
        self.assertIn("-ghcversion-file=/tmp/ghcversion.h", ghc_opts)
        self.assertNotIn(OBJDET, ghc_opts)
        self.assertNotIn("THREADS=1", " ".join(new))
        self.assertNotIn("no_uuid", " ".join(new))
        eq_form = mod.plan_host_wrap(
            stage2_argv(STAGE1_GHC14, equals=True), OUT
        )
        self.assertTrue(
            any(a == f"--with-compiler={WRAP_GHC}" or a == WRAP_GHC for a in eq_form)
        )
        self.assertEqual(mod.with_build_compiler_value(eq_form), BOOTSTRAP_GHC984)

    def test_proposed_does_not_wrap_bootstrap_or_malformed(self) -> None:
        mod = load_mod(PROPOSED, "proposed_e4_host_wrap")
        cases = [
            stage2_argv(BOOTSTRAP_GHC984),
            ["build"],
            ["build", "--with-compiler"],
            ["build", "--with-compiler="],
            ["build", "--with-compiler", "--offline"],
            ["build", "--with-compiler", ""],
            ["build", "--with-compiler", "/usr/bin/ghc"],
            ["build", "--with-compiler", f"{OUT}/stage2/store/host/bin/ghc"],
            ["build", "--with-compiler", STAGE1_GHC14 + "-pkg"],
            ["--version"],
            ["build", "--with-build-compiler", STAGE1_GHC14],
        ]
        for argv in cases:
            new = mod.plan_host_wrap(argv, OUT)
            self.assertNotIn("e4-host-ghc", " ".join(new), msg=repr(argv))
            if OBJDET not in argv:
                self.assertNotIn(OBJDET, new, msg=repr(argv))
        already = ["build", "--with-compiler", WRAP_GHC]
        self.assertEqual(mod.plan_host_wrap(already, OUT), already)

    def test_proposed_keeps_existing_with_hc_pkg(self) -> None:
        mod = load_mod(PROPOSED, "proposed_e4_host_wrap")
        argv = [
            "build",
            "--with-compiler",
            STAGE1_GHC14,
            "--with-hc-pkg",
            "/already/ghc-pkg",
            "--with-build-compiler",
            BOOTSTRAP_GHC984,
        ]
        new = mod.plan_host_wrap(argv, OUT)
        self.assertEqual(mod.with_compiler_value(new), WRAP_GHC)
        self.assertEqual(mod.with_hc_pkg_value(new), "/already/ghc-pkg")
        self.assertEqual(new.count("--with-hc-pkg"), 1)

    def test_materialize_writes_script_and_ghc_pkg_symlink(self) -> None:
        mod = load_mod(PROPOSED, "proposed_e4_host_wrap")
        with tempfile.TemporaryDirectory() as tmp:
            real_dir = Path(tmp) / "stage1" / "store" / "host" / "bin"
            real_dir.mkdir(parents=True)
            real_ghc = real_dir / "ghc"
            real_pkg = real_dir / "ghc-pkg"
            real_hsc = real_dir / "hsc2hs"
            real_ghc.write_text("real-ghc\n", encoding="utf-8")
            real_pkg.write_text("real-pkg\n", encoding="utf-8")
            real_hsc.write_text("real-hsc\n", encoding="utf-8")
            wrap = Path(tmp) / "e4-host-ghc" / "bin"
            mod.materialize_host_wrap(str(real_ghc), str(wrap))
            script = (wrap / "ghc").read_text(encoding="utf-8")
            self.assertIn(f'exec "{real_ghc}" {OBJDET} "$@"', script)
            self.assertTrue((wrap / "ghc-pkg").is_symlink())
            self.assertEqual(os.path.realpath(wrap / "ghc-pkg"), os.path.realpath(real_pkg))
            self.assertTrue((wrap / "hsc2hs").is_symlink())
            self.assertFalse((wrap / "ghc").is_symlink())

    def test_prior_failures_and_ac6_unchecked(self) -> None:
        old = json.loads(E4_ALLBUILD.read_text(encoding="utf-8"))
        self.assertEqual(old["facts"]["drv"].split("/")[-1][:8], "7kfih24k")
        remap = json.loads(E4_GHC14.read_text(encoding="utf-8"))
        self.assertEqual(remap["facts"]["drv"].split("/")[-1][:8], "wbjzpip6")
        self.assertEqual(remap["facts"]["e4_failed_stage"], "stage2")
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
        self.assertIn("tests.provenance.test_e4_object_determinism", makefile)
        self.assertIn("tests.provenance.test_e4_host_ghc_wrapper", makefile)

    def test_isolated_review_must_not_implement(self) -> None:
        review = REVIEW.read_text(encoding="utf-8")
        self.assertIn("MUST NOT implement P-DET-HOST-GHC-WRAP", review)
        self.assertIn("wbjzpip6", review)
        self.assertIn("7kfih24k", review)
        self.assertIn("buildHcPkg", review)
        self.assertIn("MUST NOT** proceed after this review", review)
        report = json.loads((REVIEW.parent / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(
            report["verdict"],
            "MUST NOT implement P-DET-HOST-GHC-WRAP after this review",
        )
        self.assertFalse(report["p_det_host_ghc_wrap_may_proceed_after_this_review"])
        self.assertFalse(report["e5_may_proceed"])
        self.assertTrue(report["live_recipe_unchanged"])
        self.assertEqual(report["ac6_of_wbjzpip6"], "not-run")
        self.assertIn("treat stage2 failure as AC6", report["must_not"])
        self.assertIn("VersionMismatchGHC", " ".join(report["known_defects"]))

    def test_proposed_source_forbids_later_knobs(self) -> None:
        text = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("P-DET-HOST-GHC-WRAP", text)
        self.assertIn("NOT wired", text)
        self.assertNotIn("THREADS=1", text)
        self.assertNotIn("no_uuid", text)
        self.assertNotIn("SOURCE_DATE_EPOCH", text)
        self.assertNotIn("enableParallelBuilding = false", text)


if __name__ == "__main__":
    unittest.main()
