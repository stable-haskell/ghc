#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""E1 P-DET-STOREDIR: historical store-dir-only wrapper and two-build facts.

Historical wrapper assertions load the frozen dbbac97 snapshot under
tests/provenance/fixtures/e1-storedir/, not the live wrapper. Live
--builddir rewrite is contracted in test_e2_builddir.

Primary falsifier after the E1 builds is Paths_Cabal.hi nonce on drv
392yiy2v, not Dummy flags. Those two-build facts are immutable. No
compiler build in this module.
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
# Frozen E1 wrapper (dbbac97). Do not point this at the live wrapper.
WRAPPER = (
    ROOT / "tests/provenance/fixtures/e1-storedir/cabal-e1-storedir-wrapper.py"
)
E1_WRAPPER_SHA = "e303a4a850c8cf504143f989d60a4e4cf46359757424281ce14db1f142816cb1"
E1_NIX_SHA = "04f342df45a591ea47edc512472df119982491b10afd87472106b7bdafc06829"
MAKEFILE = ROOT / "Makefile"
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
INVARIANTS = ROOT / "docs/architecture/INVARIANTS.md"
FORENSICS = ROOT / "oracle/0001/evidence/2026-08-20T192200Z-0020-rebuild-forensics"
PRE_E1_NIX_SHA = "00d6631afeaba4f35aad47492fc8a67a5ef3c1c87620c4a0ad6e90f86f787223"

NONCE_STAGE1 = (
    "/nix/var/nix/builds/nix-41031-19990418/source/_build/stage1/store"
)
NONCE_STAGE2 = (
    "/nix/var/nix/builds/nix-41031-19990418/source/_build/stage2/store"
)
NONCE_BUILDDIR = (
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


class E1StoredirTests(unittest.TestCase):
    def test_frozen_e1_wrapper_digest_matches_dbbac97(self) -> None:
        digest = hashlib.sha256(WRAPPER.read_bytes()).hexdigest()
        self.assertEqual(digest, E1_WRAPPER_SHA)

    def test_wrapper_rewrites_store_dir_only(self) -> None:
        mod = load_wrapper()
        argv = [
            "--remote-repo-cache",
            "/tmp/packages",
            "--store-dir",
            NONCE_STAGE2,
            "--logs-dir",
            "/tmp/logs",
            "build",
            "--project-file",
            "cabal.project.stage2.static",
            "--builddir",
            NONCE_BUILDDIR,
            "--ghc-options",
            "-ghcversion-file=/nix/var/nix/builds/nix-41031-19990418/source/rts/include/ghcversion.h",
        ]
        new = mod.rewrite_argv(argv, OUT)
        self.assertEqual(
            new[new.index("--store-dir") + 1],
            f"{OUT}/cabal-store/stage2",
        )
        self.assertEqual(new[new.index("--builddir") + 1], NONCE_BUILDDIR)
        self.assertEqual(new[new.index("--logs-dir") + 1], "/tmp/logs")
        self.assertIn("-ghcversion-file=/nix/var/nix/builds/nix-41031-19990418/source/rts/include/ghcversion.h", new)
        self.assertNotIn(NONCE_STAGE2, new)
        self.assertIn(NONCE_BUILDDIR, new)
        stage1 = mod.rewrite_argv(["--store-dir", NONCE_STAGE1], OUT)
        self.assertEqual(stage1, ["--store-dir", f"{OUT}/cabal-store/stage1"])

    def test_wrapper_does_not_rewrite_builddir_flag(self) -> None:
        text = WRAPPER.read_text(encoding="utf-8")
        self.assertIn("rewrite Cabal --store-dir only", text)
        self.assertIn("Do not rewrite --builddir", text)
        self.assertNotIn('== "--builddir"', text)
        self.assertNotIn("startswith(\"--builddir", text)
        mod = load_wrapper()
        src = Path(mod.__file__).read_text(encoding="utf-8")
        self.assertNotIn("THREADS=1", src)
        self.assertNotIn("fobject-determinism", src)
        self.assertNotIn("ffile-prefix-map", src)
        self.assertNotIn("no_uuid", src)

    def test_native_ghc_nix_wires_wrapper_and_store_symlinks_only(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertIn("cabal-e1-storedir-wrapper.py", text)
        self.assertIn("$out/cabal-store/stage1", text)
        self.assertIn("$out/cabal-store/stage2", text)
        self.assertIn('_build/stage1/store', text)
        self.assertIn('_build/stage2/store', text)
        self.assertIn("ln -sfn", text)
        self.assertIn("P-DET-STOREDIR", text)
        self.assertNotIn('== "--builddir"', text)
        self.assertNotIn("no_uuid", text)
        self.assertNotIn("SOURCE_DATE_EPOCH", text)
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", text)
        digest = hashlib.sha256(text.encode("utf-8")).hexdigest()
        self.assertNotEqual(digest, PRE_E1_NIX_SHA)
        self.assertNotEqual(digest, E1_NIX_SHA)

    def test_does_not_patch_ghc_makefile(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertIn("Do not patch the GHC Makefile", text)
        self.assertNotIn("STAGE1_CABAL_BUILD", text)
        super_make = MAKEFILE.read_text(encoding="utf-8")
        self.assertNotIn("cabal-e1-storedir-wrapper", super_make)

    def test_pre_e1_recipe_digest_stays_in_forensics_record(self) -> None:
        import json

        hist = json.loads((FORENSICS / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(hist["recipe_sha256_native_ghc_nix"], PRE_E1_NIX_SHA)
        live = hashlib.sha256(NIX.read_bytes()).hexdigest()
        self.assertNotEqual(live, PRE_E1_NIX_SHA)

    def test_e1_recipe_digest_locked_in_first_realization_record(self) -> None:
        import json

        ev = ROOT / "oracle/0001/evidence/2026-08-20T202510Z-0020-e1-storedir-build"
        meas = json.loads((ev / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(meas["facts"]["recipe_sha256_native_ghc_nix"], E1_NIX_SHA)
        live = hashlib.sha256(NIX.read_bytes()).hexdigest()
        self.assertNotEqual(live, E1_NIX_SHA)

    def test_e1_first_realization_paths_cabal_still_has_nonce(self) -> None:
        import json

        ev = ROOT / "oracle/0001/evidence/2026-08-20T202510Z-0020-e1-storedir-build"
        meas = json.loads((ev / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(meas["facts"]["e1_primary_falsifier_hit"])
        self.assertEqual(meas["facts"]["e1_paths_cabal_hi_nonce_count"], 6)
        self.assertEqual(meas["facts"]["e1_paths_cabal_hi_cabal_store_count"], 0)
        dump = (ev / "show-iface-Paths_Cabal.txt").read_text(encoding="utf-8")
        self.assertIn("/nix/var/nix/builds/nix-39331-3375353739/source/_build/stage2/store/", dump)
        self.assertNotIn("cabal-store", dump)
        cmp_ = json.loads(
            (
                ROOT
                / "oracle/0001/evidence/2026-08-20T205800Z-0020-e1-storedir-rebuild/comparison.json"
            ).read_text(encoding="utf-8")
        )
        self.assertFalse(cmp_["ac6_second_build_reproduces"])
        self.assertTrue(cmp_["e1_primary_falsifier_hit"])
        self.assertNotEqual(
            cmp_["original"]["binary_sha256"],
            cmp_["rebuild"]["binary_sha256"],
        )
        self.assertNotEqual(
            cmp_["original"]["paths_cabal_hi_nonce"],
            cmp_["rebuild"]["paths_cabal_hi_nonce"],
        )
        log = (ev.parent / "2026-08-20T205800Z-0020-e1-storedir-rebuild" / "nix-build.log").read_text(
            encoding="utf-8", errors="replace"
        )
        self.assertIn("may not be deterministic", log)
        self.assertIn("392yiy2v8ji83a41i41wk7np6v9nkc6h-ghc-jvm-native-oracle-9.14.drv", log)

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
        self.assertIn("tests.provenance.test_e1_storedir", MAKEFILE.read_text(encoding="utf-8"))


if __name__ == "__main__":
    unittest.main()
