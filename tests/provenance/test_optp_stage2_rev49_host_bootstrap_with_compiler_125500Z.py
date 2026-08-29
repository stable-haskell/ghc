#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""125500Z: host Cabal must enter e4-bootstrap via bootstrap --with-compiler.

Boundary map 125000Z: realized host setup-config embeds raw fddf91 while
build embeds e4-bootstrap. Rev48 rewrote only --with-build-compiler.
This suite seals the dual-GHC0 plan/apply contract and optional realized
setup-config asymmetry. No daemon attribution; no heavy build.
"""

from __future__ import annotations

import importlib.util
import json
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WRAPPER = ROOT / "nix/cabal-e1-storedir-wrapper.py"
BOUNDARY = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-29T125000Z-0020-rev49-host-bootstrap-compiler-boundary-map"
)
DESIGN = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-29T125500Z-0020-rev49-host-bootstrap-with-compiler-wrap-design"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-29T130000Z-0020-rev49-host-bootstrap-with-compiler-wrap-adversarial-review"
)
GHC984 = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"
REALIZED = Path(
    "/nix/store/2qr8q28vd0gjccmlj2iwkmic5zns9z2w-ghc-jvm-native-oracle-9.14"
)


def _load_wrap():
    spec = importlib.util.spec_from_file_location("rev49_host_boot_wrap", WRAPPER)
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _unique_bin_ghc(setup_config: Path) -> set[str]:
    raw = setup_config.read_bytes()
    return {
        m.group(0).decode("utf-8", "replace")
        for m in re.finditer(
            rb"/nix/store/[^\x00]{10,200}/bin/ghc(?:-\d[\d.]*)?",
            raw,
        )
        if m.group(0).endswith(b"/bin/ghc")
    }


class Rev49HostBootstrapWithCompilerTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.wrap = _load_wrap()
        cls.out = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-ghc-jvm-native-oracle-9.14"
        cls.wrap_ghc = f"{cls.out}/e4-bootstrap-ghc/bin/ghc"

    def test_evidence_boundary_design_review_present(self) -> None:
        b = json.loads((BOUNDARY / "boundary.json").read_text(encoding="utf-8"))
        self.assertEqual(
            b["smallest_existing_invocation_boundary"]["id"],
            "cabal_e1_bootstrap_with_compiler_wrap",
        )
        d = json.loads((DESIGN / "design.json").read_text(encoding="utf-8"))
        self.assertIn("--with-compiler", d["exact_design"]["boundary"])
        r = json.loads((REVIEW / "review.json").read_text(encoding="utf-8"))
        self.assertEqual(r["verdict"], "ACCEPT")
        self.assertFalse(r["launch_permitted_now"])
        self.assertTrue(r["fix_permitted"])

    def test_dual_ghc0_plan_rewrites_both_compiler_flags(self) -> None:
        argv = [
            "build",
            "--project-file",
            "cabal.project.stage1",
            "--with-compiler",
            GHC984,
            "--with-build-compiler",
            GHC984,
        ]
        new = self.wrap.plan_bootstrap_farm(argv, self.out)
        self.assertEqual(self.wrap.with_compiler_value(new), self.wrap_ghc)
        self.assertEqual(self.wrap.with_build_compiler_value(new), self.wrap_ghc)

    def test_plan_rewrites_compiler_when_build_already_wrapped(self) -> None:
        """P1: no early-return that skips --with-compiler."""
        argv = [
            "build",
            "--with-compiler",
            GHC984,
            "--with-build-compiler",
            self.wrap_ghc,
        ]
        new = self.wrap.plan_bootstrap_farm(argv, self.out)
        self.assertEqual(self.wrap.with_compiler_value(new), self.wrap_ghc)
        self.assertEqual(self.wrap.with_build_compiler_value(new), self.wrap_ghc)

    def test_plan_leaves_stage1_host_compiler_untouched(self) -> None:
        stage1 = f"{self.out}/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"
        argv = [
            "build",
            "--with-compiler",
            stage1,
            "--with-build-compiler",
            GHC984,
        ]
        new = self.wrap.plan_bootstrap_farm(argv, self.out)
        self.assertEqual(self.wrap.with_compiler_value(new), stage1)
        self.assertEqual(self.wrap.with_build_compiler_value(new), self.wrap_ghc)

    def test_materialize_trigger_sees_compiler_only_bootstrap(self) -> None:
        argv = [
            "build",
            "--with-compiler",
            GHC984,
            "--with-build-compiler",
            self.wrap_ghc,
        ]
        real = self.wrap._bootstrap_raw_ghc_for_materialize(argv, self.out)
        self.assertEqual(real, GHC984)

    def test_realized_setup_config_host_bypassed_build_wrapped(self) -> None:
        if not REALIZED.is_dir():
            self.skipTest(f"realized out absent: {REALIZED}")
        host_sc = (
            REALIZED
            / "stage1/build/host/aarch64-apple-darwin/Cabal-3.17.0.1/setup-config"
        )
        build_sc = (
            REALIZED
            / "stage1/build/build/aarch64-apple-darwin/Cabal-3.17.0.1/setup-config"
        )
        self.assertTrue(host_sc.is_file())
        self.assertTrue(build_sc.is_file())
        host_ghc = _unique_bin_ghc(host_sc)
        build_ghc = _unique_bin_ghc(build_sc)
        self.assertEqual(host_ghc, {GHC984})
        self.assertEqual(
            build_ghc,
            {f"{REALIZED}/e4-bootstrap-ghc/bin/ghc"},
        )
        host_text = host_sc.read_bytes()
        self.assertNotIn(b"e4-bootstrap-ghc", host_text)
        self.assertIn(b"e4-bootstrap-ghc", build_sc.read_bytes())


if __name__ == "__main__":
    unittest.main()
