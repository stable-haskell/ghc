#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""DX1 P-DIAG-STAGE2-FWRITE proposal and run contract.

Diagnosis, not AC6. Not E6/E7. Wrap-only fwrite after review MAY.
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
EXPECTED = ROOT / "oracle/expected"
FLAKE_LOCK = ROOT / "flake.lock"
EV = ROOT / "oracle/0001/evidence/2026-08-21T102500Z-0020-dx1-stage2-fwrite"
RUN = ROOT / "oracle/0001/evidence/2026-08-21T133000Z-0020-dx1-stage2-fwrite-run"
PROPOSED = EV / "proposed_wrapper_script.py"
PRE_PDET_NIX_SHA = "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67"
PRE_DX1_WRAP_SHA = (
    "c56eb455a930f394f0abc8075c9535bddf2cb1c16560110ecc36ea57cb0c0131"
)
DX1_WRAP_SHA = "13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8"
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

    def test_live_recipe_e5_keeps_threads_fwrite_separated_after_pdet(self) -> None:
        self.assertNotEqual(_sha256(NIX), PRE_PDET_NIX_SHA)
        self.assertNotEqual(_sha256(WRAPPER), PRE_DX1_WRAP_SHA)
        self.assertNotEqual(_sha256(WRAPPER), DX1_WRAP_SHA)
        nix = NIX.read_text(encoding="utf-8")
        wrap = WRAPPER.read_text(encoding="utf-8")
        self.assertIn("P-DET-THREADS E5", nix)
        self.assertIn("Do not add E6-E7", nix)
        self.assertIn("THREADS=1", nix)
        self.assertIn("enableParallelBuilding = false;", nix)
        self.assertNotIn("fwrite-if-self-recomp-flags", nix)
        self.assertNotIn('exec "{real_ghc}" {OBJDET} {FWRITE}', wrap)
        self.assertIn("P-DET-OPTP-OUT-STABLE", wrap)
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

    def test_contract_live_wrapper_script_has_no_fwrite(self) -> None:
        """DX1 fwrite is separated; P-DET wrap execs the optP helper."""
        live = load_mod(WRAPPER, "dx1_live_wrap_contract")
        script = live.wrapper_script(
            STAGE1_GHC14,
            "/out/e4-host-ghc/bin/optp_out_stable.py",
            OUT,
            "/usr/bin/python3",
        )
        self.assertNotIn(FWRITE, script)
        self.assertIn("optp_out_stable.py", script)
        self.assertIn("--real-ghc", script)
        self.assertNotIn("--ghc-options", script)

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
        # 2026-09-04: was an unconditional absence assertion, reached via the
        # EXPECTED module variable rather than a literal path -- which is why a
        # grep for "expected/0001" missed it in the first census. Same
        # generalisation as the literal-path sites: Goal 0020 was forbidden
        # from capturing Goal 0001's oracle corpus, that constraint expired
        # when 0020 completed, and capturing the corpus is Goal 0001
        # implementation step 3. A premature capture still fails here.
        if _goal_0001_status() not in ("active", "complete"):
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

    def test_dx1_run_names_cpp_signature_member(self) -> None:
        conc = json.loads((RUN / "conclusion.json").read_text(encoding="utf-8"))
        self.assertEqual(conc["named_differing_member"], "cpp-options.signature")
        self.assertEqual(conc["named_constructor_field"], "ifaceCppSig")
        self.assertEqual(conc["named_ghc_value"], "opt_P_signature")
        self.assertTrue(conc["dummy_abi_equal"])
        self.assertTrue(conc["includes_equal"])
        self.assertFalse(conc["goal_0020_may_complete"])
        self.assertFalse(conc["e6_may_proceed"])
        self.assertFalse(conc["check_bin_ghc_executed"])
        dummy_f = (RUN / "dumps/first/Dummy_bignum.hi.iface.txt").read_text(
            encoding="utf-8"
        )
        dummy_c = (RUN / "dumps/check/Dummy_bignum.hi.iface.txt").read_text(
            encoding="utf-8"
        )
        self.assertNotIn("no detailed info", dummy_f)
        self.assertNotIn("no detailed info", dummy_c)
        self.assertIn("flags: fingerprint: ffd21fb7d0feb98704f96f3aead73a32", dummy_f)
        self.assertIn("flags: fingerprint: bbeda5f6399e10cd0814595439e4846a", dummy_c)
        self.assertIn("ABI hash: 4d4d9e96409a14fcfb94bb3a3c876f7b", dummy_f)
        self.assertIn("ABI hash: 4d4d9e96409a14fcfb94bb3a3c876f7b", dummy_c)
        self.assertIn("src hash: a0ab9e4268aa5e2cdb9ebff5488d04c5", dummy_f)
        self.assertIn("src hash: a0ab9e4268aa5e2cdb9ebff5488d04c5", dummy_c)
        self.assertIn("(9711c37daff6e712ea20f13bdb59235e) []", dummy_f)
        self.assertIn("(b0625122fab652163853820b259a17cb) []", dummy_c)
        maybe_f = (RUN / "dumps/first/Data.Maybe.hi.iface.txt").read_text(
            encoding="utf-8"
        )
        maybe_c = (RUN / "dumps/check/Data.Maybe.hi.iface.txt").read_text(
            encoding="utf-8"
        )
        self.assertIn("ABI hash: 1f13b3b08e4194d192bc82f99f71e7d6", maybe_f)
        self.assertIn("ABI hash: 1f13b3b08e4194d192bc82f99f71e7d6", maybe_c)
        self.assertIn("(fd40a0f41c66d81ab23e8d55264d6397) []", maybe_f)
        self.assertIn("(9814f0d8f310841a06c9d647a12ca70e) []", maybe_c)
        err = (RUN / "nix-rebuild-error.txt").read_text(encoding="utf-8")
        self.assertIn("may not be deterministic", err)
        self.assertIn("1wax7zhy0bbvwms2jmgflb9n4yf7hriq", err)
        wrap = (RUN / "wrap-first.txt").read_text(encoding="utf-8")
        self.assertIn(FWRITE, wrap)
        self.assertIn(OBJDET, wrap)
        self.assertLess(wrap.find(OBJDET), wrap.find(FWRITE))
        self.assertEqual(
            wrap, (RUN / "wrap-check.txt").read_text(encoding="utf-8")
        )


if __name__ == "__main__":
    unittest.main()
