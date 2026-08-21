#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""DX1 P-DIAG-STAGE2-FWRITE proposal contract.

Diagnosis, not AC6. Not E6/E7. Live recipe is still E5.
Failing-first: test_contract_live_wrapper_script_prepends_fwrite is
red until isolated review authorizes wiring.
No compiler build in this module. A live GHC 9.8.4 -c probe is a
flag-reject check only (not native-ghc).
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NIX = ROOT / "nix/native-ghc.nix"
WRAPPER = ROOT / "nix/cabal-e1-storedir-wrapper.py"
MAKEFILE = ROOT / "Makefile"
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
EXPECTED = ROOT / "oracle/expected"
FLAKE_LOCK = ROOT / "flake.lock"
EV = ROOT / "oracle/0001/evidence/2026-08-21T102500Z-0020-dx1-stage2-fwrite"
PROPOSED = EV / "proposed_wrapper_script.py"
LIVE_NIX_SHA = "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67"
PRE_DX1_WRAP_SHA = (
    "c56eb455a930f394f0abc8075c9535bddf2cb1c16560110ecc36ea57cb0c0131"
)
LIVE_WRAP_SHA = "13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8"
PIN_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
FWRITE = "-fwrite-if-self-recomp-flags"
OBJDET = "-fobject-determinism"
OUT = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-ghc-jvm-native-oracle-9.14"
BOOTSTRAP_GHC984 = (
    "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"
)
STAGE1_GHC14 = f"{OUT}/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def load_mod(path: Path, name: str):
    spec = importlib.util.spec_from_file_location(name, path)
    if spec is None or spec.loader is None:
        raise AssertionError(f"missing {path}")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class Dx1Stage2FwriteTests(unittest.TestCase):
    def test_proposal_is_diagnosis_not_ac6_or_e6_e7(self) -> None:
        proposal = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("DX1 P-DIAG-STAGE2-FWRITE", proposal)
        self.assertIn("not** an AC6 fix", proposal)
        self.assertIn("not** E6", proposal)
        self.assertIn("wrapper_script", proposal)
        self.assertIn(
            "Do **not** pass `--ghc-options -fwrite-if-self-recomp-flags`",
            proposal,
        )
        self.assertIn("14400", proposal)
        self.assertIn("--rebuild", proposal)
        self.assertIn("ifaceCppOptions", proposal)
        self.assertIn("AUTHORIZED", proposal)
        self.assertNotIn("P-DET-GHCVERSION", proposal)
        self.assertIn("E7 (`-no_uuid`) stay forbidden", proposal)
        hyp = json.loads((EV / "hypothesis.json").read_text(encoding="utf-8"))
        self.assertEqual(hyp["experiment"], "DX1 P-DIAG-STAGE2-FWRITE")
        self.assertFalse(hyp["executed"])
        self.assertFalse(hyp["authorized"])
        self.assertTrue(hyp["not_e6"])
        self.assertTrue(hyp["diagnosis_not_ac6_fix"])
        self.assertEqual(hyp["timeout_hard_cap_seconds"], 14400)
        self.assertEqual(hyp["no_output_hard_cap_seconds"], 1200)

    def test_live_recipe_e5_wrap_only_fwrite(self) -> None:
        self.assertEqual(_sha256(NIX), LIVE_NIX_SHA)
        self.assertNotEqual(_sha256(WRAPPER), PRE_DX1_WRAP_SHA)
        self.assertEqual(_sha256(WRAPPER), LIVE_WRAP_SHA)
        nix = NIX.read_text(encoding="utf-8")
        wrap = WRAPPER.read_text(encoding="utf-8")
        self.assertIn("P-DET-THREADS E5", nix)
        self.assertIn("Do not add E6-E7", nix)
        self.assertIn("THREADS=1", nix)
        self.assertIn("enableParallelBuilding = false;", nix)
        self.assertNotIn("fwrite-if-self-recomp-flags", nix)
        self.assertIn("fwrite-if-self-recomp-flags", wrap)
        self.assertIn("Do not add E6-E7 knobs", wrap)
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", nix)
        self.assertNotIn("no_uuid", nix)
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(meas["facts"]["dx1_executed"])
        self.assertEqual(meas["facts"]["stable_ghc_9_14_sha"], PIN_REV)

    def test_guard_ghc984_rejects_fwrite_and_live_farm_does_not_pass_it(
        self,
    ) -> None:
        err = (EV / "ghc984-fwrite.stderr.txt").read_text(encoding="utf-8")
        self.assertIn("unrecognised flag: -fwrite-if-self-recomp-flags", err)
        self.assertIn("ghc-9.8.4", err)
        compile_err = (EV / "probes/ghc984-compile.stderr.txt").read_text(
            encoding="utf-8"
        )
        self.assertIn("unrecognised flag: -fwrite-if-self-recomp-flags", compile_err)
        probe = json.loads(
            (EV / "probes/ghc984-compile.json").read_text(encoding="utf-8")
        )
        self.assertEqual(probe["rc"], 1)
        self.assertIn("-c", probe["argv"])
        self.assertIn(FWRITE, probe["argv"])
        listed = (EV / "ghc914-fwrite.options.txt").read_text(encoding="utf-8")
        self.assertIn("-fwrite-if-self-recomp-flags", listed)
        live = load_mod(WRAPPER, "dx1_live_wrap")
        self.assertFalse(live.is_stage1_ghc14_given(BOOTSTRAP_GHC984))
        self.assertTrue(live.is_stage1_ghc14_given(STAGE1_GHC14))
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
        new = live.apply_host_farm(live.rewrite_argv(argv, OUT), OUT)
        self.assertNotIn(FWRITE, new)
        self.assertNotIn("e4-host-ghc", " ".join(new))
        leaked = [
            "build",
            "--with-compiler",
            BOOTSTRAP_GHC984,
            "--ghc-options",
            FWRITE,
        ]
        leaked_out = live.apply_host_farm(leaked, OUT)
        # Live does not strip fwrite (must never inject CLI fwrite;
        # a leak must remain visible to 9.8.4).
        self.assertIn(FWRITE, leaked_out)
        flags = (EV / "sources/GHC.Driver.Flags.codeGenFlags.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("Opt_ObjectDeterminism", flags)
        self.assertNotIn("Opt_WriteSelfRecompFlags", flags)
        iface = (EV / "sources/GHC.Iface.Flags.IfaceDynFlags.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("ifaceCppOptions", iface)
        self.assertIn("ifaceCodeGen", iface)

    def test_live_ghc984_compile_rejects_fwrite(self) -> None:
        ghc = Path(BOOTSTRAP_GHC984)
        self.assertTrue(ghc.is_file(), f"missing bootstrap ghc {ghc}")
        with tempfile.TemporaryDirectory(prefix="dx1-ghc984-") as tmp:
            src = Path(tmp) / "Dummy.hs"
            src.write_text("module Dummy where\n", encoding="utf-8")
            proc = subprocess.run(
                [
                    str(ghc),
                    "-c",
                    str(src),
                    "-outputdir",
                    tmp,
                    FWRITE,
                ],
                cwd=tmp,
                capture_output=True,
                text=True,
                timeout=30,
            )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("unrecognised flag: -fwrite-if-self-recomp-flags", proc.stderr)
        self.assertIn("ghc-9.8.4", proc.stderr)
        listed = subprocess.run(
            [str(ghc), "--show-options"],
            capture_output=True,
            text=True,
            timeout=30,
        )
        self.assertEqual(listed.returncode, 0)
        self.assertNotIn(FWRITE, listed.stdout.split())

    def test_proposed_wrap_injects_fwrite_after_objdet_never_cli(self) -> None:
        prop = load_mod(PROPOSED, "dx1_proposed_wrap")
        script = prop.wrapper_script(STAGE1_GHC14)
        self.assertIn(OBJDET, script)
        self.assertIn(FWRITE, script)
        self.assertLess(script.find(OBJDET), script.find(FWRITE))
        self.assertIn(STAGE1_GHC14, script)
        self.assertNotIn("--ghc-options", script)
        self.assertFalse(hasattr(prop, "strip_fwrite_ghc_options"))
        with self.assertRaises(ValueError):
            prop.wrapper_script(
                "/nix/var/nix/builds/nix-1/source/cabal-store/stage1/bin/ghc"
            )
        wiring = (EV / "proposed_live_wiring.diff").read_text(encoding="utf-8")
        self.assertIn("{OBJDET} {FWRITE}", wiring)
        self.assertNotIn("--ghc-options", wiring)

    def test_contract_live_wrapper_script_prepends_fwrite(self) -> None:
        """Failing-first: live wrap must prepend fwrite after review wiring."""
        live = load_mod(WRAPPER, "dx1_live_wrap_contract")
        script = live.wrapper_script(STAGE1_GHC14)
        self.assertIn(FWRITE, script)
        self.assertLess(script.find(OBJDET), script.find(FWRITE))

    def test_supervise_refuses_without_authorized(self) -> None:
        first_src = (EV / "supervise_nix_build.py").read_text(encoding="utf-8")
        self.assertIn("if not GATE.is_file()", first_src)
        self.assertIn("--out-link", first_src)
        self.assertNotIn('"--rebuild"', first_src)
        reb = (EV / "supervise_nix_rebuild.py").read_text(encoding="utf-8")
        self.assertIn('"--rebuild"', reb)
        self.assertIn("14400", first_src)
        self.assertIn("1200", first_src)
        if (EV / "AUTHORIZED").exists():
            return
        first = subprocess.run(
            [sys.executable, str(EV / "supervise_nix_build.py")],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
            timeout=15,
        )
        self.assertEqual(first.returncode, 2)
        self.assertIn("no AUTHORIZED", first.stderr)
        second = subprocess.run(
            [sys.executable, str(EV / "supervise_nix_rebuild.py")],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
            timeout=15,
        )
        self.assertEqual(second.returncode, 2)
        self.assertIn("no AUTHORIZED", second.stderr)

    def test_goal_blocked_expected_absent_makefile_pin(self) -> None:
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn(
            "- [ ] A second clean build (or Nix substitution from the same",
            goal,
        )
        self.assertFalse((EXPECTED / "0001").exists())
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("tests.provenance.test_dx1_stage2_fwrite", makefile)
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", NIX.read_text())
        self.assertNotIn("no_uuid", NIX.read_text())
        lock = json.loads(FLAKE_LOCK.read_text(encoding="utf-8"))
        locked = lock["nodes"]["ghc-src"]["locked"]
        self.assertEqual(locked["rev"], PIN_REV)
        self.assertEqual(locked["repo"], "ghc")
        self.assertEqual(locked["owner"], "stable-haskell")


if __name__ == "__main__":
    unittest.main()
