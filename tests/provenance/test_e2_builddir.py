#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""E2 P-DET-BUILDDIR: rewrite Cabal --builddir only as the new knob.

Reviewed mapping (34b21a1 + proposal.md E2): rewrite --builddir to
nonce-free $out/stageN in the cabal wrapper. Keep E1 --store-dir.
Do not add E3-E7. Do not post-process.

Failing-first contract. No compiler build in this module.
Preserve E1 falsification evidence (Paths_Cabal.hi nonce on drv 392yiy2v).
Post-build falsifiers of this new drv: Paths_Cabal.hi still has a
build-private nonce, and Parser.hs suffixes in bin/ghc still contain
nix-PID-NONCE.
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
MAKEFILE = ROOT / "Makefile"
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
INVARIANTS = ROOT / "docs/architecture/INVARIANTS.md"
PROPOSAL = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/proposal.md"
)
E1_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T214500Z-0020-e1-storedir-review/README.md"
)
E1_EVIDENCE = ROOT / "oracle/0001/evidence/2026-08-20T202510Z-0020-e1-storedir-build"
E1_NIX_SHA = "04f342df45a591ea47edc512472df119982491b10afd87472106b7bdafc06829"
PRE_E1_NIX_SHA = "00d6631afeaba4f35aad47492fc8a67a5ef3c1c87620c4a0ad6e90f86f787223"

NONCE_STAGE1_STORE = (
    "/nix/var/nix/builds/nix-41031-19990418/source/_build/stage1/store"
)
NONCE_STAGE2_STORE = (
    "/nix/var/nix/builds/nix-41031-19990418/source/_build/stage2/store"
)
NONCE_BUILDDIR1 = (
    "/nix/var/nix/builds/nix-41031-19990418/source/_build/stage1"
)
NONCE_BUILDDIR2 = (
    "/nix/var/nix/builds/nix-41031-19990418/source/_build/stage2"
)
OUT = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-ghc-jvm-native-oracle-9.14"


def load_wrapper():
    spec = importlib.util.spec_from_file_location("cabal_e1_storedir_wrapper", WRAPPER)
    if spec is None or spec.loader is None:
        raise AssertionError(f"missing wrapper {WRAPPER}")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class E2BuilddirTests(unittest.TestCase):
    def test_review_permits_e2_builddir_only(self) -> None:
        review = E1_REVIEW.read_text(encoding="utf-8")
        self.assertIn("E2 **MAY** proceed", review)
        self.assertIn("`--builddir` only", review)
        self.assertIn("MUST NOT batch E2 with E3–E7", review)
        proposal = PROPOSAL.read_text(encoding="utf-8")
        self.assertIn("Rewrite cabal `--builddir` to a nonce-free path (`$out/stageN`", proposal)
        self.assertIn("Parser.hs", proposal)

    def test_wrapper_rewrites_builddir_and_keeps_store_dir(self) -> None:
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
        new = mod.rewrite_argv(argv, OUT)
        self.assertEqual(new[new.index("--store-dir") + 1], f"{OUT}/cabal-store/stage2")
        self.assertEqual(new[new.index("--builddir") + 1], f"{OUT}/stage2")
        self.assertEqual(new[new.index("--logs-dir") + 1], "/tmp/logs")
        self.assertIn(
            "-ghcversion-file=/nix/var/nix/builds/nix-41031-19990418/source/rts/include/ghcversion.h",
            new,
        )
        self.assertNotIn(NONCE_STAGE2_STORE, new)
        self.assertNotIn(NONCE_BUILDDIR2, new)
        stage1 = mod.rewrite_argv(
            ["--store-dir", NONCE_STAGE1_STORE, "--builddir", NONCE_BUILDDIR1],
            OUT,
        )
        self.assertEqual(
            stage1,
            [
                "--store-dir",
                f"{OUT}/cabal-store/stage1",
                "--builddir",
                f"{OUT}/stage1",
            ],
        )
        eq_form = mod.rewrite_argv([f"--builddir={NONCE_BUILDDIR2}"], OUT)
        self.assertEqual(eq_form, [f"--builddir={OUT}/stage2"])

    def test_wrapper_source_rewrites_builddir_not_later_knobs(self) -> None:
        text = WRAPPER.read_text(encoding="utf-8")
        self.assertIn('== "--builddir"', text)
        self.assertIn("P-DET-BUILDDIR", text)
        self.assertNotIn("Do not rewrite --builddir", text)
        self.assertNotIn("THREADS=1", text)
        self.assertNotIn("no_uuid", text)
        self.assertNotIn("SOURCE_DATE_EPOCH", text)

    def test_native_ghc_nix_mkdir_stage_and_keeps_e1_store(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertIn("P-DET-BUILDDIR", text)
        self.assertIn("$out/stage1", text)
        self.assertIn("$out/stage2", text)
        self.assertIn("$out/cabal-store/stage1", text)
        self.assertIn("$out/cabal-store/stage2", text)
        self.assertIn('_build/stage1/store', text)
        self.assertIn('_build/stage2/store', text)
        self.assertIn("cabal-e1-storedir-wrapper.py", text)
        self.assertIn("Do not patch the GHC Makefile", text)
        self.assertNotIn("no_uuid", text)
        self.assertNotIn("SOURCE_DATE_EPOCH", text)
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", text)
        digest = hashlib.sha256(text.encode("utf-8")).hexdigest()
        self.assertNotEqual(digest, PRE_E1_NIX_SHA)
        self.assertNotEqual(digest, E1_NIX_SHA)

    def test_e1_falsifier_evidence_still_present(self) -> None:
        import json

        meas = json.loads((E1_EVIDENCE / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(meas["facts"]["e1_primary_falsifier_hit"])
        self.assertEqual(meas["facts"]["e1_paths_cabal_hi_nonce_count"], 6)
        self.assertEqual(meas["facts"]["e1_paths_cabal_hi_cabal_store_count"], 0)
        dump = (E1_EVIDENCE / "show-iface-Paths_Cabal.txt").read_text(encoding="utf-8")
        self.assertIn("/nix/var/nix/builds/nix-39331-3375353739/source/_build/stage2/store/", dump)
        self.assertNotIn("cabal-store", dump)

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

    def test_e2_first_realization_has_no_sandbox_nonce(self) -> None:
        import json

        ev = ROOT / "oracle/0001/evidence/2026-08-20T220200Z-0020-e2-builddir-build"
        meas = json.loads((ev / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(meas["facts"]["drv"].split("/")[-1][:8], "wl2yh41p")
        self.assertEqual(meas["command"]["exit_status"], 0)
        self.assertFalse(meas["facts"]["e2_plan_falsifier_hit"])
        self.assertFalse(meas["facts"]["e2_paths_falsifier_hit"])
        self.assertEqual(meas["facts"]["e2_paths_cabal_hi_nonce_count"], 0)
        self.assertEqual(meas["facts"]["e2_bin_ghc_nonce_count"], 0)
        self.assertEqual(meas["facts"]["e2_paths_cabal_hi_out_stage2_store_count"], 6)
        dump = (ev / "show-iface-Paths_Cabal.txt").read_text(encoding="utf-8")
        self.assertIn(
            "/nix/store/ah8vybajbffhkyc4snlx9ksqsayvkf3l-ghc-jvm-native-oracle-9.14/stage2/store/",
            dump,
        )
        self.assertNotIn("/nix/var/nix/builds", dump)
        self.assertNotIn("cabal-store", dump)

    def test_e2_rebuild_ac6_fails_without_path_nonce(self) -> None:
        import json

        cmp_ = json.loads(
            (
                ROOT
                / "oracle/0001/evidence/2026-08-20T223800Z-0020-e2-builddir-rebuild/comparison.json"
            ).read_text(encoding="utf-8")
        )
        self.assertFalse(cmp_["ac6_second_build_reproduces"])
        self.assertFalse(cmp_["e2_plan_falsifier_hit"])
        self.assertFalse(cmp_["e2_paths_falsifier_hit"])
        self.assertTrue(cmp_["pretty_printed_paths_install_dirs_equal"])
        self.assertTrue(cmp_["neither_embeds_sandbox_nonce"])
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
        log = (
            ROOT
            / "oracle/0001/evidence/2026-08-20T223800Z-0020-e2-builddir-rebuild/nix-build.log"
        ).read_text(encoding="utf-8", errors="replace")
        self.assertIn("may not be deterministic", log)
        self.assertIn(
            "wl2yh41paiwz1whx568jcyan7dzyv24q-ghc-jvm-native-oracle-9.14.drv",
            log,
        )


if __name__ == "__main__":
    unittest.main()
