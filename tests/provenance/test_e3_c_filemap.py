#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""E3 P-DET-C-FILEMAP: GHC -optc-ffile-prefix-map only.

Reviewed mapping (9ea6f83 + proposal.md E3): pass
-optc-ffile-prefix-map=${NIX_BUILD_TOP}=/build on Cabal build
invocations. C compiler only. Not a Haskell flag. Do not add E4-E7.
Do not post-process.

Failing-first contract. No compiler build in this module.
Preserve E1/E2 falsification evidence and the frozen E1 wrapper fixture.
Post-build falsifier of this new drv: AutoApply.cmm.h or other C
suffixes in bin/ghc still contain nix-PID-NONCE.
"""
from __future__ import annotations

import json
import hashlib
import importlib.util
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
WRAPPER = ROOT / "nix/cabal-e1-storedir-wrapper.py"
E1_FIXTURE = (
    ROOT / "tests/provenance/fixtures/e1-storedir/cabal-e1-storedir-wrapper.py"
)
MAKEFILE = ROOT / "Makefile"
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
INVARIANTS = ROOT / "docs/architecture/INVARIANTS.md"
PROPOSAL = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/proposal.md"
)
E2_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T232300Z-0020-e2-builddir-review/README.md"
)
E3_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T010600Z-0020-e3-c-filemap-review/README.md"
)
E1_EVIDENCE = ROOT / "oracle/0001/evidence/2026-08-20T202510Z-0020-e1-storedir-build"
E2_EVIDENCE = ROOT / "oracle/0001/evidence/2026-08-20T220200Z-0020-e2-builddir-build"
E1_WRAPPER_SHA = "e303a4a850c8cf504143f989d60a4e4cf46359757424281ce14db1f142816cb1"
E2_NIX_SHA = "2a316c394ea8cdf5b6a529cbcf740d8a2b703260612b57b60b4627c778645b7d"
PRE_E1_NIX_SHA = "00d6631afeaba4f35aad47492fc8a67a5ef3c1c87620c4a0ad6e90f86f787223"

NONCE_STAGE2_STORE = (
    "/nix/var/nix/builds/nix-41031-19990418/source/_build/stage2/store"
)
NONCE_BUILDDIR2 = (
    "/nix/var/nix/builds/nix-41031-19990418/source/_build/stage2"
)
NIX_BUILD_TOP = "/nix/var/nix/builds/nix-41031-19990418"
OUT = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-ghc-jvm-native-oracle-9.14"
FILEMAP = f"-optc-ffile-prefix-map={NIX_BUILD_TOP}=/build"


def load_wrapper():
    spec = importlib.util.spec_from_file_location("cabal_e3_c_filemap_wrapper", WRAPPER)
    if spec is None or spec.loader is None:
        raise AssertionError(f"missing wrapper {WRAPPER}")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class E3CFilemapTests(unittest.TestCase):
    def test_review_permits_e3_c_filemap_only(self) -> None:
        review = E2_REVIEW.read_text(encoding="utf-8")
        self.assertIn("E3 **MAY** proceed", review)
        self.assertIn("`-optc-ffile-prefix-map`", review)
        self.assertIn("MUST NOT batch E3 with E4–E7", review)
        proposal = PROPOSAL.read_text(encoding="utf-8")
        self.assertIn("-optc-ffile-prefix-map=${NIX_BUILD_TOP}=/build", proposal)
        self.assertIn("AutoApply.cmm.h", proposal)
        self.assertIn("Not a Haskell flag", proposal)

    def test_wrapper_injects_optc_filemap_on_build_only(self) -> None:
        mod = load_wrapper()
        argv = [
            "--remote-repo-cache",
            "/tmp/packages",
            "--store-dir",
            NONCE_STAGE2_STORE,
            "--logs-dir",
            "/tmp/logs",
            "build",
            "--project-file",
            "cabal.project.stage2.static",
            "--builddir",
            NONCE_BUILDDIR2,
            "--ghc-options",
            "-ghcversion-file=/nix/var/nix/builds/nix-41031-19990418/source/rts/include/ghcversion.h",
        ]
        rewritten = mod.rewrite_argv(argv, OUT)
        new = mod.inject_c_filemap(rewritten, NIX_BUILD_TOP)
        self.assertEqual(new[new.index("--store-dir") + 1], f"{OUT}/cabal-store/stage2")
        self.assertEqual(new[new.index("--builddir") + 1], f"{OUT}/stage2")
        self.assertEqual(
            new[new.index("--ghc-options") + 1],
            "-ghcversion-file=/nix/var/nix/builds/nix-41031-19990418/source/rts/include/ghcversion.h",
        )
        ghc_opts = [
            new[i + 1]
            for i, arg in enumerate(new)
            if arg == "--ghc-options" and i + 1 < len(new)
        ]
        self.assertIn(FILEMAP, ghc_opts)
        self.assertEqual(new[new.index(FILEMAP) - 1], "--ghc-options")
        self.assertTrue(FILEMAP.startswith("-optc-ffile-prefix-map="))
        self.assertTrue(FILEMAP.endswith("=/build"))
        self.assertNotIn("-optP-ffile-prefix-map", " ".join(new))
        self.assertNotIn("-optcmm", " ".join(new))
        self.assertNotIn("fobject-determinism", " ".join(new))
        self.assertNotIn("no_uuid", " ".join(new))
        self.assertNotIn("debug-prefix-map", " ".join(new))
        self.assertNotIn(NONCE_STAGE2_STORE, new)
        self.assertNotIn(NONCE_BUILDDIR2, new)
        version = mod.inject_c_filemap(["--version"], NIX_BUILD_TOP)
        self.assertEqual(version, ["--version"])
        self.assertNotIn(FILEMAP, version)

    def test_wrapper_source_is_optc_filemap_not_later_knobs(self) -> None:
        text = WRAPPER.read_text(encoding="utf-8")
        self.assertIn("P-DET-C-FILEMAP", text)
        self.assertIn("-optc-ffile-prefix-map", text)
        self.assertIn("inject_c_filemap", text)
        self.assertIn("NIX_BUILD_TOP", text)
        self.assertNotIn("THREADS=1", text)
        self.assertNotIn("no_uuid", text)
        self.assertNotIn("SOURCE_DATE_EPOCH", text)
        self.assertNotIn("debug-prefix-map", text)
        self.assertNotIn("-optP-ffile-prefix-map", text)

    def test_native_ghc_nix_keeps_e1_e2_and_forbids_e4_e7(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertIn("P-DET-C-FILEMAP", text)
        self.assertIn("-optc-ffile-prefix-map", text)
        self.assertIn("cabal-e1-storedir-wrapper.py", text)
        self.assertIn("$out/cabal-store/stage1", text)
        self.assertIn("$out/stage1", text)
        self.assertIn("Do not patch the GHC Makefile", text)
        self.assertNotIn("no_uuid", text)
        self.assertNotIn("SOURCE_DATE_EPOCH", text)
        self.assertNotIn("debug-prefix-map", text)
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", text)
        digest = hashlib.sha256(text.encode("utf-8")).hexdigest()
        self.assertNotEqual(digest, PRE_E1_NIX_SHA)
        self.assertNotEqual(digest, E2_NIX_SHA)

    def test_frozen_e1_fixture_has_no_filemap(self) -> None:
        digest = hashlib.sha256(E1_FIXTURE.read_bytes()).hexdigest()
        self.assertEqual(digest, E1_WRAPPER_SHA)
        text = E1_FIXTURE.read_text(encoding="utf-8")
        self.assertNotIn("ffile-prefix-map", text)
        self.assertNotIn("inject_c_filemap", text)
        self.assertIn("Do not rewrite --builddir", text)

    def test_e1_and_e2_evidence_still_present(self) -> None:
        import json

        e1 = json.loads((E1_EVIDENCE / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(e1["facts"]["e1_primary_falsifier_hit"])
        self.assertEqual(e1["facts"]["e1_paths_cabal_hi_nonce_count"], 6)
        e2 = json.loads((E2_EVIDENCE / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(e2["facts"]["e2_plan_falsifier_hit"])
        self.assertEqual(e2["facts"]["e2_bin_ghc_nonce_count"], 0)
        self.assertEqual(
            e2["facts"]["e2_bin_ghc_suffixes"][
                "store/host/aarch64-apple-darwin/lib/rts-1.0.3/include/rts/AutoApply.cmm.h"
            ],
            83,
        )
        cmp_ = json.loads(
            (
                ROOT
                / "oracle/0001/evidence/2026-08-20T223800Z-0020-e2-builddir-rebuild/comparison.json"
            ).read_text(encoding="utf-8")
        )
        self.assertFalse(cmp_["ac6_second_build_reproduces"])

    def test_ac6_still_unchecked_and_expected_0001_absent(self) -> None:
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn("- [ ] A second clean build", goal)
        inv = INVARIANTS.read_text(encoding="utf-8")
        self.assertIn("Detached rebuild and hash comparison", inv)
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
        self.assertIn("tests.provenance.test_e1_storedir", makefile)
        self.assertIn("tests.provenance.test_e2_builddir", makefile)
        self.assertIn("tests.provenance.test_e3_c_filemap", makefile)

    def test_e3_first_realization_plan_falsifier_not_hit(self) -> None:
        import json

        ev = (
            ROOT
            / "oracle/0001/evidence/2026-08-20T233800Z-0020-e3-c-filemap-build"
        )
        meas = json.loads((ev / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(meas["facts"]["drv"].split("/")[-1][:8], "rr05gxqd")
        self.assertEqual(meas["command"]["exit_status"], 0)
        self.assertFalse(meas["facts"]["e3_plan_falsifier_hit"])
        self.assertEqual(meas["facts"]["e3_bin_ghc_nonce_count"], 0)
        self.assertEqual(meas["facts"]["e3_bin_ghc_build_source_count"], 0)
        self.assertFalse(meas["facts"]["e3_autoapply_cmm_h_contains_nonce"])
        self.assertEqual(
            meas["facts"]["e3_bin_ghc_suffixes"][
                "store/host/aarch64-apple-darwin/lib/rts-1.0.3/include/rts/AutoApply.cmm.h"
            ],
            83,
        )
        dump = (ev / "show-iface-Paths_Cabal.txt").read_text(encoding="utf-8")
        self.assertIn(
            "/nix/store/xikqjf9zw2swy9schmfsspgc5fnzqxm7-ghc-jvm-native-oracle-9.14/stage2/store/",
            dump,
        )
        self.assertNotIn("/nix/var/nix/builds", dump)
        self.assertNotIn("cabal-store", dump)
        scan = json.loads((ev / "object-scan.json").read_text(encoding="utf-8"))
        self.assertEqual(scan["nonce_in_o_a_hi_or_bin_ghc"], 0)
        self.assertEqual(
            scan["libHSrts"]["threaded-debug"]["build_source"], 125
        )
        self.assertEqual(
            scan["published_out_bin_ghc"]["build_source"], 0
        )

    def test_e3_rebuild_ac6_fails_without_c_nonce(self) -> None:
        import json

        cmp_ = json.loads(
            (
                ROOT
                / "oracle/0001/evidence/2026-08-21T002200Z-0020-e3-c-filemap-rebuild/comparison.json"
            ).read_text(encoding="utf-8")
        )
        self.assertFalse(cmp_["ac6_second_build_reproduces"])
        self.assertFalse(cmp_["e3_plan_falsifier_hit"])
        self.assertTrue(cmp_["pretty_printed_paths_install_dirs_equal"])
        self.assertTrue(cmp_["neither_embeds_sandbox_nonce"])
        self.assertTrue(cmp_["both_embed_registered_out_xikqjf9z"])
        self.assertNotEqual(
            cmp_["original"]["binary_sha256"],
            cmp_["rebuild"]["binary_sha256"],
        )
        self.assertNotEqual(
            cmp_["original"]["paths_cabal_hi_sha256"],
            cmp_["rebuild"]["paths_cabal_hi_sha256"],
        )
        self.assertEqual(cmp_["original"]["paths_cabal_hi_nonce_count"], 0)
        self.assertEqual(cmp_["rebuild"]["paths_cabal_hi_nonce_count"], 0)
        self.assertEqual(cmp_["paths_hi_first_diff_offset"], 13)
        self.assertEqual(cmp_["dummy_hi_first_diff_offset"], 31)
        self.assertTrue(cmp_["dummy_abi_src_equal"])
        self.assertTrue(cmp_["dummy_iface_flags_differ"])
        log = (
            ROOT
            / "oracle/0001/evidence/2026-08-21T002200Z-0020-e3-c-filemap-rebuild/nix-build.log"
        ).read_text(encoding="utf-8", errors="replace")
        self.assertIn("may not be deterministic", log)
        self.assertIn(
            "rr05gxqd1cwmpyv6yrkvw5v85nyj9zf3-ghc-jvm-native-oracle-9.14.drv",
            log,
        )

    def test_e3_isolated_review_must_not_complete(self) -> None:
        import json

        review = E3_REVIEW.read_text(encoding="utf-8")
        self.assertIn("MUST NOT complete Goal 0020", review)
        self.assertIn("NOT HIT", review)
        self.assertIn("ebf89374", review)
        self.assertIn("714d4ef0", review)
        self.assertIn("E4 **MAY** proceed", review)
        self.assertIn("MUST NOT batch E4 with E5–E7", review)
        self.assertIn("MUST NOT post-build normalizer", review)
        report = json.loads(
            (E3_REVIEW.parent / "report.json").read_text(encoding="utf-8")
        )
        self.assertEqual(report["verdict"], "MUST NOT complete Goal 0020")
        self.assertFalse(report["e3_plan_falsifier_hit"])
        self.assertEqual(report["ac6_of_rr05gxqd"], "fails")
        self.assertTrue(report["e4_may_proceed"])
        self.assertIn("complete 0020", report["must_not"])
        self.assertIn("unblock 0001", report["must_not"])
        self.assertIn("write expected/0001", report["must_not"])


if __name__ == "__main__":
    unittest.main()
