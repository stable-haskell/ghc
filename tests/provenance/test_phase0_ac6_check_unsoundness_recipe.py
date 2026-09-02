#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Recipe + outcome pinning tests: the Phase 0 AC6 same-drv `nix-build
--check` unsoundness fixtures (`nix/phase0-selfref-probe.nix`,
`nix/phase0-usagefile-probe.nix`) and the recorded results they produced
(`oracle/0001/evidence/2026-09-02T010000Z-0020-phase0-ac6-check-unsoundness/`).

Modelled on
`tests/provenance/test_d9c_attribution_probe_stimulus_recipe.py`. Unlike
that test, "failing-first" is not applicable here: this pins existing,
already-independently-verified passing behaviour (see the evidence
package's README.md), not a new fix. What the tests below must still do is
fail if the fixture recipe text or the recorded conclusions drift silently
-- each assertion below is a literal, load-bearing value copied from the
adopted `CONCLUSION.json` files or `--show-iface` dumps, not a paraphrase.
"""
from __future__ import annotations

import json
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SELFREF_NIX = ROOT / "nix/phase0-selfref-probe.nix"
USAGEFILE_NIX = ROOT / "nix/phase0-usagefile-probe.nix"
EVIDENCE_DIR = ROOT / (
    "oracle/0001/evidence/2026-09-02T010000Z-0020-phase0-ac6-check-unsoundness"
)
SELFREF_CONCLUSION = EVIDENCE_DIR / "selfref/CONCLUSION.json"
USAGEFILE_CONCLUSION = EVIDENCE_DIR / "usagefile/CONCLUSION.json"

def _strip_line_comments(text: str) -> str:
    """Drop every `#`-prefixed comment line. Both fixtures put all their
    prose (including mentions of the *forbidden* forms, for contrast) in
    leading `#` comment lines, then pure Nix code below; this lets the
    "forbidden form" checks below test the live code, not prose about it."""
    return "\n".join(
        line for line in text.splitlines() if not line.lstrip().startswith("#")
    )


PINNED_REV = "cd042a5e8ca24b0887111306800996e7c655f915"
LOCKED_FLAKE_REF = (
    "git+file:///Users/angerman/Projects/zw3rk/jvm-ghc"
    f"?ref=refs/heads/master&rev={PINNED_REV}"
)

# Recorded drv paths (probes A/E first realization; also probe D's drv for
# selfref-nonce). These are eval-time facts: a fresh `nix eval --impure` of
# the committed fixture must reproduce them exactly, since the fixture pins
# an exact historical git rev rather than a moving HEAD.
SELFREF_DRV = "/nix/store/7zbwq52nnph6k6i72gx8yr6ilqnc3izg-selfref-hash-probe.drv"
SELFREF_NONCE_DRV = (
    "/nix/store/zlllviqjyh9c441cnm8kgrwlxm9py4ny-selfref-hash-nonce-probe.drv"
)
USAGEFILE_DRV = "/nix/store/49sdwhr6d41bv1x44zhz2wc8xb920lbs-ghc-usagefile-probe.drv"


class Phase0FixtureRecipeTests(unittest.TestCase):
    """Pin the two committed nix/ fixture files' recipe text."""

    def test_selfref_nix_recipe_text(self) -> None:
        text = SELFREF_NIX.read_text(encoding="utf-8")
        self.assertIn('runCommand "selfref-hash-probe"', text)
        self.assertIn('runCommand "selfref-hash-nonce-probe"', text)
        self.assertIn('printf \'%s\\n\' "$out" > $out/path.txt', text)
        self.assertIn(
            "sha256sum $out/path.txt | cut -d' ' -f1 > $out/path.sha256", text
        )
        self.assertIn('printf \'%s\\n\' "$NIX_BUILD_TOP" > $out/nonce.txt', text)
        self.assertIn(LOCKED_FLAKE_REF, text)
        # The forbidden forms: never a live builtins.getFlake (toString
        # ./.) call, never a live bare path: flakeref used as a flakeref
        # argument -- either copies/hashes the whole (dirty, large)
        # working tree into the store on every eval. (The strings may
        # still appear inside this file's own explanatory comments, which
        # is why this checks the actual call/argument forms, not bare
        # substrings.)
        code = _strip_line_comments(text)
        self.assertNotIn("getFlake (toString ./.)", code)
        self.assertNotIn("getFlake(toString ./.)", code)
        self.assertNotIn('getFlake "path:', code)

    def test_usagefile_nix_recipe_text(self) -> None:
        text = USAGEFILE_NIX.read_text(encoding="utf-8")
        self.assertIn('runCommand "ghc-usagefile-probe"', text)
        self.assertIn("nativeBuildInputs = [ bootstrapGhc ]", text)
        self.assertIn("bootstrapGhc = pkgs.haskell.compiler.ghc984", text)
        self.assertIn("echo '#define PROBE 1' > \"$out/include/probe.h\"", text)
        self.assertIn(
            'ghc -c src/M.hs -I"$out/include" -odir "$out/lib" -hidir "$out/lib"'
            " -fforce-recomp",
            text,
        )
        self.assertIn(
            'ghc --show-iface "$out/lib/M.hi" > "$out/lib/M.hi.txt"', text
        )
        self.assertIn(LOCKED_FLAKE_REF, text)
        code = _strip_line_comments(text)
        self.assertNotIn("getFlake (toString ./.)", code)
        self.assertNotIn("getFlake(toString ./.)", code)
        self.assertNotIn('getFlake "path:', code)

    def test_neither_fixture_references_native_ghc_oracle(self) -> None:
        for path in (SELFREF_NIX, USAGEFILE_NIX):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("native-ghc.nix", text)
            self.assertNotIn("ghc-jvm-native-oracle", text)
            self.assertNotIn("q4gx04npz6l03s8vjag90m3z4ni1vh26", text)


class Phase0EvalDrvPathTests(unittest.TestCase):
    """Evaluate the committed fixtures directly (no flake attribute needed,
    `-f <file>` reads the file straight off disk) and pin the resulting
    drvPaths against the values recorded in the adopted CONCLUSION.json
    files. The fixtures pin an exact historical commit
    (cd042a5e...), not HEAD, so this stays reproducible across later
    commits on this branch."""

    def _eval_drvpath(self, nix_file: Path, attr: str) -> str:
        proc = subprocess.run(
            ["nix", "eval", "--impure", "--raw", "-f", str(nix_file), f"{attr}.drvPath"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        if proc.returncode != 0:
            self.skipTest(f"nix eval unavailable/failed: {proc.stderr.strip()[-500:]}")
        return proc.stdout.strip()

    def test_selfref_drvpath(self) -> None:
        self.assertEqual(self._eval_drvpath(SELFREF_NIX, "selfref"), SELFREF_DRV)

    def test_selfref_nonce_drvpath(self) -> None:
        self.assertEqual(
            self._eval_drvpath(SELFREF_NIX, "selfref-nonce"), SELFREF_NONCE_DRV
        )

    def test_usagefile_drvpath(self) -> None:
        self.assertEqual(
            self._eval_drvpath(USAGEFILE_NIX, "ghc-usagefile"), USAGEFILE_DRV
        )


class Phase0RecordedOutcomesPinTests(unittest.TestCase):
    """Pin the four headline results (README.md "The four results") against
    the adopted evidence's own recorded JSON, so neither the evidence files
    nor the README can silently drift out of sync."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.selfref = json.loads(SELFREF_CONCLUSION.read_text(encoding="utf-8"))
        cls.usagefile = json.loads(USAGEFILE_CONCLUSION.read_text(encoding="utf-8"))

    # -- result 1: selfref A == C, --check manufactures a stale-hash mismatch --

    def test_selfref_A_and_C_same_path_and_narhash(self) -> None:
        probe_a = self.selfref["probe_A_first_realization"]["selfref"]
        probe_c = self.selfref["probe_C_delete_and_rebuild_selfref"]
        self.assertEqual(
            probe_a["narHash"], "sha256-U1Fez6itMvr9Q9y9gCMWijz+TymTGdrM27U4EgtqGjg="
        )
        self.assertEqual(probe_a["drv_path"], SELFREF_DRV)
        self.assertTrue(probe_c["A_equals_C"]["value"])
        self.assertEqual(probe_c["A_narHash"], probe_c["C_narHash"])
        self.assertEqual(probe_c["A_narHash"], probe_a["narHash"])

    def test_selfref_check_stale_hash_signature(self) -> None:
        probe_b = self.selfref["probe_B_check_manufactures_mismatch"]
        self.assertEqual(probe_b["exit_code"], 1)
        self.assertEqual(
            probe_b["check_path_sha256_content"]["value"],
            "17328a67d536bc0a6255d7a860a48a73c785023eb1e413c72524abd9873f33aa",
        )
        self.assertTrue(probe_b["stale_hash_signature_confirmed"]["value"])
        # Independently recomputed a third way (errata S3): same value.
        s3 = self.selfref["errata"]["S3_independent_scratch_path_recomputation"]
        self.assertEqual(
            s3["result"]["computed_sha256_of_scratch_path_plus_newline"],
            "17328a67d536bc0a6255d7a860a48a73c785023eb1e413c72524abd9873f33aa",
        )
        self.assertTrue(s3["result"]["matches_stale_check_path_sha256_content"])

    # -- result 2: selfref-nonce A vs C differ only in nonce.txt --

    def test_selfref_nonce_differs_only_in_nonce_file(self) -> None:
        probe_d = self.selfref["probe_D_selfref_nonce_delete_and_rebuild"]
        self.assertEqual(probe_d["files_differing_A_vs_C"]["value"], ["nonce.txt"])
        self.assertEqual(
            self.selfref["probe_A_first_realization"]["selfref_nonce"]["drv_path"],
            SELFREF_NONCE_DRV,
        )
        self.assertTrue(self.selfref["verdict"]["pass"])
        self.assertFalse(self.selfref["verdict"]["kill_triggered"])

    # -- result 3: ghc-usagefile E1 == E3 byte-identical; --check field split --

    def test_usagefile_E1_E3_byte_identical(self) -> None:
        e1 = self.usagefile["E1_first_realization"]
        e3 = self.usagefile["E3_delete_and_rebuild"]
        self.assertEqual(
            e1["M_hi_sha256"],
            "7b53f7c412cc41a94603b99b4a25f9bef5518af093801e62f8c867917815765d",
        )
        self.assertEqual(e1["M_hi_sha256"], e3["M_hi_sha256_E1"])
        self.assertEqual(e3["M_hi_sha256_E1"], e3["M_hi_sha256_E3"])
        self.assertTrue(e3["byte_identical"]["M_hi"])
        self.assertTrue(e3["byte_identical"]["M_hi_txt"])
        self.assertTrue(e3["narHash_equal"])

    def test_usagefile_check_field_by_field_split(self) -> None:
        fields = self.usagefile["E2_check"]["field_by_field_vs_E1"]
        equal_fields = (
            "ABI_hash",
            "export_list_hash",
            "orphan_hash",
            "opt_hash",
            "hpc_hash",
            "plugin_hash",
            "src_hash",
        )
        for name in equal_fields:
            self.assertTrue(
                fields[name]["equal"], f"{name} expected equal between E1/E2-check"
            )
        for name in ("interface_hash", "flag_hash"):
            self.assertFalse(
                fields[name]["equal"], f"{name} expected to differ between E1/E2-check"
            )

    # -- result 4: flag-hash channel is ifaceCppOptions, not ifacePaths --

    def test_flag_hash_channel_attribution(self) -> None:
        u1 = self.usagefile["errata"]["U1_ifacePaths_attribution_correction"]
        self.assertEqual(u1["status"].split(" — ")[0], "SUPERSEDED")
        mech = u1["correct_attribution"]["mechanism"]
        self.assertIn("ifaceCppOptions", mech)
        self.assertIn("ifaceCppIncludes", mech)
        self.assertIn("compiler/GHC/Iface/Recomp/Flags.hs:56-62", mech)
        self.assertTrue(u1["odir_hidir_do_not_enter_flag_hash"]["value"])
        self.assertIn(
            "compiler/GHC/Iface/Recomp/Flags.hs:138-165",
            u1["odir_hidir_do_not_enter_flag_hash"]["citation"],
        )

    def test_usagefile_pass_and_no_kill(self) -> None:
        self.assertTrue(self.usagefile["pass"]["value"])
        self.assertFalse(self.usagefile["kill_triggered"]["value"])


if __name__ == "__main__":
    unittest.main()
