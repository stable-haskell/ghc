#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0026: fast static tests for the ghc-internal artefact derivation.

No nix build runs here (the heavy two-build gate is two_build_gate.py in
this directory, run separately with its evidence quoted). Run directly:

    python3 -m unittest discover -s tests/nix-artefact -v
"""
from __future__ import annotations

import re
import stat
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
DERIVATION = ROOT / "nix" / "ghc-internal-artefact.nix"
GATE = HERE / "two_build_gate.py"
README = HERE / "README.md"

# Identifiers that would let the derivation reach the network or float
# off the lock. The shell must contain none of them.
BANNED_FETCHERS = (
    "fetchurl",
    "fetchgit",
    "fetchTarball",
    "fetchFromGitHub",
    "fetchzip",
    "fetchpatch",
    "builtins.fetch",
    "requireFile",
    "http://",
    "https://",
)


class DerivationShellTests(unittest.TestCase):
    def test_derivation_exists_with_spdx(self) -> None:
        self.assertTrue(DERIVATION.is_file(), f"missing {DERIVATION}")
        first = DERIVATION.read_text().splitlines()[0]
        self.assertIn("SPDX-License-Identifier: Apache-2.0", first)

    def test_no_network_fetchers(self) -> None:
        text = DERIVATION.read_text()
        for token in BANNED_FETCHERS:
            self.assertNotIn(token, text, f"offline violation: {token!r} in derivation")

    def test_ghcpin_is_asserted_40_hex(self) -> None:
        text = DERIVATION.read_text()
        self.assertIn("ghcPin", text)
        self.assertIn("[0-9a-f]{40}", text)

    def test_real_packaging_markers(self) -> None:
        # NX-5 core: a real build, not the pre-X0 shell. ABI hashes stay
        # null until the M4 schema revision (out of scope for NX-5 core).
        text = DERIVATION.read_text()
        self.assertIn('"shell": false', text)
        self.assertNotIn('"shell": true', text)
        self.assertIn('"jstg_abi": null', text)
        self.assertIn('"rts_abi": null', text)
        self.assertIn('"jstg_unit": "ghc-internal"', text)

    def test_pinned_inputs_bound(self) -> None:
        # NX-5 core: pinned GHC source + frontend + oracle as derivation
        # inputs (no fetchers; see test_no_network_fetchers).
        text = DERIVATION.read_text()
        head = "\n".join(text.splitlines()[:60])
        self.assertIn("ghcSrc", head)
        self.assertIn("frontend", head)
        self.assertIn("oracle", head)
        self.assertIn("ghc-jvm-frontend", text)

    def test_xu3_flags_present(self) -> None:
        # Traced XU-3 flag set (LINK-NOTE section 4) plus the .cabal.in
        # default-language/default-extensions fidelity flags.
        text = DERIVATION.read_text()
        for flag in (
            "-O1",
            "-this-unit-id ghc-internal",
            "-DBIGNUM_NATIVE",
            "-Wcompat",
            "-Wnoncanonical-monad-instances",
            "-XHaskell2010",
            "-XNoImplicitPrelude",
        ):
            self.assertIn(flag, text, f"missing XU-3/fidelity flag: {flag}")

    def test_budget_line_measured(self) -> None:
        # Filled by the Goal 0026 step-3 commit from real gate numbers.
        text = DERIVATION.read_text()
        self.assertRegex(text, r"wall=[0-9.]+s")
        self.assertRegex(text, r"peak_rss_child_bytes=\d+")
        self.assertRegex(text, r"output_bytes=\d+")
        self.assertRegex(text, r"nar=sha256-[A-Za-z0-9+/=]+")


class GateWiringTests(unittest.TestCase):
    def test_gate_script_present_and_executable(self) -> None:
        self.assertTrue(GATE.is_file(), f"missing {GATE}")
        mode = GATE.stat().st_mode
        self.assertTrue(mode & stat.S_IXUSR, "two_build_gate.py must be executable")
        head = "\n".join(GATE.read_text().splitlines()[:2])
        self.assertIn("SPDX-License-Identifier: Apache-2.0", head)

    def test_gate_is_offline_and_rebuilding(self) -> None:
        text = GATE.read_text()
        self.assertIn('"--offline"', text)
        self.assertIn('"--rebuild"', text)
        self.assertIn("--self-test", text)
        self.assertNotIn("shell=True", text)

    def test_gate_binds_real_inputs(self) -> None:
        # NX-5 core: the gate expression binds the pinned source,
        # frontend, and oracle, not just the pin.
        text = GATE.read_text()
        self.assertIn("ghc-jvm-frontend", text)
        self.assertIn("ghc-src", text)
        self.assertIn("storePath", text)

    def test_readme_present(self) -> None:
        self.assertTrue(README.is_file(), f"missing {README}")
        self.assertIn("governor", README.read_text().lower())


if __name__ == "__main__":
    unittest.main()
