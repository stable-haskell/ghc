#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""E4 P-DET-OBJECT-DETERMINISM: GHC -fobject-determinism, GHC 9.14 only.

Reviewed remapping (4d1ef9c): inject -fobject-determinism only on
Cabal build invocations whose --with-compiler is the stage1-built
GHC 9.14. Stage1 bootstrap GHC 9.8.4 must not receive it. Keep E1-E3.
Do not add E5-E7. Do not post-process.

Failing-first contract. No compiler build in this module.
Preserve failed 7kfih24k evidence and the frozen E1 wrapper fixture.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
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
E3_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T010600Z-0020-e3-c-filemap-review/README.md"
)
E4_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T012600Z-0020-e4-object-determinism-review/README.md"
)
E4_GHC14_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T020800Z-0020-e4-ghc14-compiler-review/README.md"
)
E1_EVIDENCE = ROOT / "oracle/0001/evidence/2026-08-20T202510Z-0020-e1-storedir-build"
E2_EVIDENCE = ROOT / "oracle/0001/evidence/2026-08-20T220200Z-0020-e2-builddir-build"
E3_EVIDENCE = ROOT / "oracle/0001/evidence/2026-08-20T233800Z-0020-e3-c-filemap-build"
E1_WRAPPER_SHA = "e303a4a850c8cf504143f989d60a4e4cf46359757424281ce14db1f142816cb1"
E3_NIX_SHA = "4eacfa111816dd821e8b2fd314abad4b027d6d2e452985a8eb6284cbb5ffd585"
E3_WRAPPER_SHA = "2e3a6f70c368719f30ccbfdc2a6e8d34abdd3145914040d1da91087b048d55ff"
E4_ALLBUILD_NIX_SHA = "2de2319441a0aaf1781d87a1f4d6038a2642909639fcd399d768dd16d061146f"
E4_ALLBUILD_WRAPPER_SHA = (
    "a0af4ec072e30ced219bbf5b633a17a3987c1813bb58ca3bdb0c72e8c7900dd5"
)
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
OBJDET = "-fobject-determinism"
BOOTSTRAP_GHC984 = (
    "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"
)
STAGE1_GHC14 = (
    f"{NIX_BUILD_TOP}/source/_build/stage1/store/host/"
    "aarch64-apple-darwin/bin/ghc"
)
STAGE1_GHC14_OUT_STORE = (
    f"{OUT}/stage1/store/host/aarch64-apple-darwin/bin/ghc"
)
STAGE1_GHC14_CABAL_STORE = (
    f"{OUT}/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"
)


def load_wrapper():
    spec = importlib.util.spec_from_file_location(
        "cabal_e4_object_determinism_wrapper", WRAPPER
    )
    if spec is None or spec.loader is None:
        raise AssertionError(f"missing wrapper {WRAPPER}")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class E4ObjectDeterminismTests(unittest.TestCase):
    def test_review_permits_e4_object_determinism_only(self) -> None:
        review = E3_REVIEW.read_text(encoding="utf-8")
        self.assertIn("E4 **MAY** proceed", review)
        self.assertIn("`-fobject-determinism`", review)
        self.assertIn("MUST NOT batch E4 with E5–E7", review)
        proposal = PROPOSAL.read_text(encoding="utf-8")
        self.assertIn("E4 P-DET-OBJECT-DETERMINISM", proposal)
        self.assertIn("-fobject-determinism", proposal)
        self.assertIn("Cabal `program-options` / ghc-options", proposal)
        self.assertIn("HS*.o", proposal)

    def test_review_permits_ghc14_with_compiler_remap(self) -> None:
        review = E4_REVIEW.read_text(encoding="utf-8")
        self.assertIn("GHC 9.14-scoped", review)
        self.assertIn("`--with-compiler`", review)
        self.assertIn("MAY** proceed after this review", review)
        self.assertIn("E5 **MUST", review)
        report = json.loads(
            (E4_REVIEW.parent / "report.json").read_text(encoding="utf-8")
        )
        self.assertTrue(report["stage2_only_remap_may_proceed_after_this_review"])
        self.assertFalse(report["e5_may_proceed"])

    def _stage2_argv(self, compiler: str, *, equals: bool = False) -> list[str]:
        with_c = f"--with-compiler={compiler}" if equals else "--with-compiler"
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
        ]
        if equals:
            argv.append(with_c)
        else:
            argv.extend(["--with-compiler", compiler])
        argv.extend(
            [
                "--with-build-compiler",
                BOOTSTRAP_GHC984,
                "--ghc-options",
                "-ghcversion-file=/nix/var/nix/builds/nix-41031-19990418/source/rts/include/ghcversion.h",
            ]
        )
        return argv

    def test_wrapper_injects_object_determinism_for_stage1_ghc14(self) -> None:
        mod = load_wrapper()
        for compiler in (
            STAGE1_GHC14,
            STAGE1_GHC14_OUT_STORE,
            STAGE1_GHC14_CABAL_STORE,
        ):
            rewritten = mod.rewrite_argv(self._stage2_argv(compiler), OUT)
            with_map = mod.inject_c_filemap(rewritten, NIX_BUILD_TOP)
            new = mod.inject_object_determinism(with_map)
            ghc_opts = [
                new[i + 1]
                for i, arg in enumerate(new)
                if arg == "--ghc-options" and i + 1 < len(new)
            ]
            self.assertIn(FILEMAP, ghc_opts)
            self.assertIn(OBJDET, ghc_opts)
            self.assertEqual(new[new.index(OBJDET) - 1], "--ghc-options")
            self.assertNotIn("THREADS=1", " ".join(new))
            self.assertNotIn("no_uuid", " ".join(new))
            self.assertNotIn(NONCE_STAGE2_STORE, new)
        eq_form = mod.inject_object_determinism(
            self._stage2_argv(STAGE1_GHC14, equals=True)
        )
        self.assertIn(OBJDET, eq_form)
        already = mod.inject_object_determinism(
            [
                "build",
                "--with-compiler",
                STAGE1_GHC14,
                "--ghc-options",
                OBJDET,
            ]
        )
        self.assertEqual(already.count(OBJDET), 1)

    def test_wrapper_does_not_inject_for_bootstrap_ghc984(self) -> None:
        mod = load_wrapper()
        argv = [
            "--store-dir",
            "/nix/var/nix/builds/nix-41031-19990418/source/_build/stage1/store",
            "build",
            "--project-file",
            "cabal.project.stage1",
            "--builddir",
            "/nix/var/nix/builds/nix-41031-19990418/source/_build/stage1",
            "--with-compiler",
            BOOTSTRAP_GHC984,
            "--with-build-compiler",
            BOOTSTRAP_GHC984,
        ]
        new = mod.inject_object_determinism(mod.rewrite_argv(argv, OUT))
        self.assertNotIn(OBJDET, new)
        eq_form = mod.inject_object_determinism(
            ["build", f"--with-compiler={BOOTSTRAP_GHC984}"]
        )
        self.assertNotIn(OBJDET, eq_form)
        with_map = mod.inject_c_filemap(argv, NIX_BUILD_TOP)
        self.assertIn(FILEMAP, with_map)

    def test_wrapper_does_not_inject_when_with_compiler_missing_or_malformed(
        self,
    ) -> None:
        mod = load_wrapper()
        cases = [
            ["build"],
            ["build", "--with-compiler"],
            ["build", "--with-compiler="],
            ["build", "--with-compiler", "--offline"],
            ["build", "--with-compiler", ""],
            ["build", "--with-compiler", "/usr/bin/ghc"],
            ["build", "--with-compiler", f"{OUT}/stage2/store/host/bin/ghc"],
            ["build", "--with-compiler", STAGE1_GHC14 + "-pkg"],
            ["--version"],
            [
                "build",
                "--with-build-compiler",
                STAGE1_GHC14,
            ],
        ]
        for argv in cases:
            new = mod.inject_object_determinism(argv)
            self.assertNotIn(OBJDET, new, msg=repr(argv))

    def test_wrapper_source_is_object_determinism_not_later_knobs(self) -> None:
        text = WRAPPER.read_text(encoding="utf-8")
        self.assertIn("P-DET-OBJECT-DETERMINISM", text)
        self.assertIn("-fobject-determinism", text)
        self.assertIn("inject_object_determinism", text)
        self.assertIn("inject_c_filemap", text)
        self.assertIn("P-DET-C-FILEMAP", text)
        self.assertIn("is_stage1_ghc14_compiler", text)
        self.assertIn("with_compiler_value", text)
        self.assertIn("ghc-9.8.4", text)
        self.assertNotIn("THREADS=1", text)
        self.assertNotIn("no_uuid", text)
        self.assertNotIn("SOURCE_DATE_EPOCH", text)
        self.assertNotIn("debug-prefix-map", text)
        self.assertNotIn("enableParallelBuilding = false", text)

    def test_native_ghc_nix_keeps_e1_e3_and_forbids_e5_e7(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertIn("P-DET-OBJECT-DETERMINISM", text)
        self.assertIn("-fobject-determinism", text)
        self.assertIn("P-DET-C-FILEMAP", text)
        self.assertIn("-optc-ffile-prefix-map", text)
        self.assertIn("cabal-e1-storedir-wrapper.py", text)
        self.assertIn("$out/cabal-store/stage1", text)
        self.assertIn("$out/stage1", text)
        self.assertIn("Do not patch the GHC Makefile", text)
        self.assertNotIn("no_uuid", text)
        self.assertNotIn("SOURCE_DATE_EPOCH", text)
        self.assertNotIn("debug-prefix-map", text)
        self.assertIn("enableParallelBuilding = true;", text)
        self.assertIn("THREADS=$NIX_BUILD_CORES", text)
        self.assertNotIn("THREADS=1", text)
        self.assertNotIn("enableParallelBuilding = false;", text)
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", text)
        digest = hashlib.sha256(text.encode("utf-8")).hexdigest()
        self.assertNotEqual(digest, PRE_E1_NIX_SHA)
        self.assertNotEqual(digest, E3_NIX_SHA)
        self.assertNotEqual(digest, E4_ALLBUILD_NIX_SHA)
        wrap = hashlib.sha256(WRAPPER.read_bytes()).hexdigest()
        self.assertNotEqual(wrap, E3_WRAPPER_SHA)
        self.assertNotEqual(wrap, E4_ALLBUILD_WRAPPER_SHA)

    def test_frozen_e1_fixture_has_no_object_determinism(self) -> None:
        digest = hashlib.sha256(E1_FIXTURE.read_bytes()).hexdigest()
        self.assertEqual(digest, E1_WRAPPER_SHA)
        text = E1_FIXTURE.read_text(encoding="utf-8")
        self.assertNotIn("fobject-determinism", text)
        self.assertNotIn("inject_object_determinism", text)
        self.assertNotIn("ffile-prefix-map", text)

    def test_e1_e2_e3_evidence_still_present(self) -> None:
        e1 = json.loads((E1_EVIDENCE / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(e1["facts"]["e1_primary_falsifier_hit"])
        self.assertEqual(e1["facts"]["e1_paths_cabal_hi_nonce_count"], 6)
        e2 = json.loads((E2_EVIDENCE / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(e2["facts"]["e2_plan_falsifier_hit"])
        self.assertEqual(e2["facts"]["e2_bin_ghc_nonce_count"], 0)
        e3 = json.loads((E3_EVIDENCE / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(e3["facts"]["e3_plan_falsifier_hit"])
        self.assertEqual(e3["facts"]["e3_bin_ghc_nonce_count"], 0)
        cmp_ = json.loads(
            (
                ROOT
                / "oracle/0001/evidence/2026-08-21T002200Z-0020-e3-c-filemap-rebuild/comparison.json"
            ).read_text(encoding="utf-8")
        )
        self.assertFalse(cmp_["ac6_second_build_reproduces"])

    def test_e4_first_realization_bootstrap_ghc984_rejects_flag(self) -> None:
        ev = (
            ROOT
            / "oracle/0001/evidence/2026-08-21T011900Z-0020-e4-object-determinism-build"
        )
        meas = json.loads((ev / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(meas["facts"]["drv"].split("/")[-1][:8], "7kfih24k")
        self.assertEqual(meas["command"]["exit_status"], 1)
        self.assertFalse(meas["facts"]["e4_first_realization_succeeded"])
        self.assertTrue(meas["facts"]["e4_bootstrap_ghc984_rejects_flag"])
        self.assertEqual(meas["facts"]["e4_failed_stage"], "stage1")
        self.assertFalse(meas["facts"]["e4_plan_object_falsifier_evaluated"])
        self.assertIsNone(meas["facts"]["ac6_second_build_reproduces"])
        log = (ev / "nix-build.log").read_text(encoding="utf-8", errors="replace")
        self.assertIn("ghc-9.8.4: unrecognised flag: -fobject-determinism", log)
        self.assertIn(
            "7kfih24kagrz9bkyhqb20s1qzllcd914-ghc-jvm-native-oracle-9.14.drv",
            log,
        )
        self.assertIn("make: *** [Makefile:601: stage1] Error 1", log)

    def test_e4_ghc14_remap_fails_stage2_build_compiler_ghc984(self) -> None:
        ev = (
            ROOT
            / "oracle/0001/evidence/2026-08-21T013900Z-0020-e4-ghc14-compiler-build"
        )
        meas = json.loads((ev / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(meas["facts"]["drv"].split("/")[-1][:8], "wbjzpip6")
        self.assertEqual(meas["command"]["exit_status"], 1)
        self.assertFalse(meas["facts"]["e4_first_realization_succeeded"])
        self.assertTrue(meas["facts"]["e4_stage1_succeeded"])
        self.assertEqual(meas["facts"]["e4_failed_stage"], "stage2")
        self.assertTrue(meas["facts"]["e4_with_compiler_is_stage1_ghc14"])
        self.assertTrue(meas["facts"]["e4_with_build_compiler_is_ghc984"])
        self.assertFalse(meas["facts"]["e4_plan_object_falsifier_evaluated"])
        self.assertIsNone(meas["facts"]["ac6_second_build_reproduces"])
        self.assertEqual(
            meas["facts"]["preserved_failed_allbuild_drv"],
            "7kfih24kagrz9bkyhqb20s1qzllcd914",
        )
        log = (ev / "nix-build.log").read_text(encoding="utf-8", errors="replace")
        self.assertIn("ghc-9.8.4: unrecognised flag: -fobject-determinism", log)
        self.assertIn("Failed to build build:Cabal-syntax-3.17.0.0", log)
        self.assertIn("make: *** [Makefile:728: stage2] Error 1", log)
        self.assertIn(
            "wbjzpip6hgalky8lcviv2hfx20mmb5fn-ghc-jvm-native-oracle-9.14.drv",
            log,
        )
        failed = (
            ROOT
            / "oracle/0001/evidence/2026-08-21T011900Z-0020-e4-object-determinism-build"
            / "measurements.json"
        )
        old = json.loads(failed.read_text(encoding="utf-8"))
        self.assertEqual(old["facts"]["drv"].split("/")[-1][:8], "7kfih24k")

    def test_e4_isolated_review_must_not_complete(self) -> None:
        review = E4_REVIEW.read_text(encoding="utf-8")
        self.assertIn("MUST NOT complete Goal 0020", review)
        self.assertIn("unrecognised flag: -fobject-determinism", review)
        self.assertIn("E5 **MUST", review)
        self.assertIn("MUST NOT treat this", review)
        report = json.loads(
            (E4_REVIEW.parent / "report.json").read_text(encoding="utf-8")
        )
        self.assertEqual(report["verdict"], "MUST NOT complete Goal 0020")
        self.assertFalse(report["e4_first_realization_succeeded"])
        self.assertTrue(report["e4_bootstrap_ghc984_rejects_flag"])
        self.assertEqual(report["ac6_of_7kfih24k"], "not-run")
        self.assertTrue(report["stage2_only_remap_may_proceed_after_this_review"])
        self.assertFalse(report["e5_may_proceed"])
        self.assertIn("treat stage1 failure as AC6", report["must_not"])

    def test_e4_ghc14_remap_review_must_not_complete(self) -> None:
        review = E4_GHC14_REVIEW.read_text(encoding="utf-8")
        self.assertIn("MUST NOT complete Goal 0020", review)
        self.assertIn("wbjzpip6", review)
        self.assertIn("build:Cabal-syntax", review)
        self.assertIn("MUST NOT** proceed after this review", review)
        report = json.loads(
            (E4_GHC14_REVIEW.parent / "report.json").read_text(encoding="utf-8")
        )
        self.assertEqual(report["verdict"], "MUST NOT complete Goal 0020")
        self.assertFalse(report["e4_first_realization_succeeded"])
        self.assertTrue(report["e4_stage1_succeeded"])
        self.assertEqual(report["e4_failed_stage"], "stage2")
        self.assertEqual(report["ac6_of_wbjzpip6"], "not-run")
        self.assertFalse(report["with_build_compiler_gate_may_proceed_after_this_review"])
        self.assertFalse(report["e5_may_proceed"])
        self.assertIn("treat stage2 failure as AC6", report["must_not"])

    def test_ac6_still_unchecked_and_expected_0001_absent(self) -> None:
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn("- [ ] A second clean build", goal)
        inv = INVARIANTS.read_text(encoding="utf-8")
        self.assertIn("Detached rebuild and hash comparison", inv)
        self.assertFalse((ROOT / "oracle/expected/0001").exists())
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("tests.provenance.test_e1_storedir", makefile)
        self.assertIn("tests.provenance.test_e2_builddir", makefile)
        self.assertIn("tests.provenance.test_e3_c_filemap", makefile)
        self.assertIn("tests.provenance.test_e4_object_determinism", makefile)


if __name__ == "__main__":
    unittest.main()
