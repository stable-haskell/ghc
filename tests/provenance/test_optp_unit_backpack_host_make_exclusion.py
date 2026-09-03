#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pins the `-unit`/`--backpack` exclusion decision in
`nix/optp_out_stable.py::is_host_make_invocation` (and its sibling
`is_host_make_link_invocation`, which excludes on the identical
`mode_token_set() - {"--make"}` set).

BACKGROUND (adversarial review): both predicates exclude an argv from
host-make classification if it carries ANY token in
`mode_token_set() - {"--make"}`, which includes `-unit` and `--backpack`.
GHC's own `GHC/Driver/Session/Mode.hs` (pinned rev 2c2ebfa8) shows both
really do drive an upsweep:

  - `--backpack` calls `setMode doBackpackMode` (`GhcMode`'s `DoBackpack`
    constructor), and `Main.hs:221` classifies `DoBackpack` as
    `CompManager` -- the same compilation-manager path `--make` uses.
  - `-unit`'s own handler is `SepArg (\\s -> addUnit s "-unit")` -- it
    calls `addUnit`, never `setMode`. An argv with `-unit` tokens and NO
    other primary-mode flag still defaults to `doMakeMode`
    (`parseModeFlags`: `Nothing -> doMakeMode`). So `-unit` is not
    actually a GHC "primary mode selector" at all; it is listed in
    `mode_flags` (mirrored here by `mode_token_set()`) purely so the
    command-line parser knows `-unit` consumes a following `@file`
    argument, not because it changes GHC's mode.

So excluding `-unit`/`--backpack` from host-make classification is, in
principle, over-broad: an argv using either for an actual `--make`-style
build would wrongly escape `-j1` coercion.

VERIFIED: NO EXPOSURE TODAY (`nix/optp_out_stable.py::is_host_make_invocation`
docstring carries the same evidence; this file is the test half of that
decision, not a duplicate of it):

  - `-unit` is a `ghcOptUnitFiles` value in the pinned Cabal source
    (`github:stable-haskell/cabal@01d053ac98e93b24f2f93234f0dbf185c63f1a88`),
    and every cabal-install site that sets `ghcOptUnitFiles` ALSO sets
    `ghcOptMode = Flag GhcModeInteractive` in the same record
    (`Distribution.Client.CmdRepl`, multi-repl only) -- which
    `Distribution.Simple.Program.GHC.renderGhcOptions` renders as the
    literal `--interactive` token. `--interactive` is a genuine
    `setMode`-driven GHC primary mode and is (correctly) already in
    `mode_token_set()`, so any argv Cabal emits carrying `-unit` is
    excluded from host-make classification by `--interactive` alone,
    regardless of whether `-unit` is also in the exclusion set.
  - `--backpack` can never be emitted by Cabal's GHC-invocation renderer
    at all: `Distribution.Simple.Program.GHC.GhcMode` is a closed
    5-constructor sum type (`GhcModeCompile | GhcModeLink | GhcModeMake |
    GhcModeInteractive | GhcModeAbiHash`) with a total `renderGhcOptions`
    match over exactly those five (lines ~756-764) -- there is no
    Backpack constructor, so no code path through Cabal's own renderer
    can ever produce a `--backpack` token.

DECISION: DOCUMENT, not remove (see
`nix/optp_out_stable.py::is_host_make_invocation`'s docstring for the
same conclusion, stated where the predicate lives). `-unit`/`--backpack`
stay in the exclusion set; this file pins that as a conscious choice.

This file has two halves:

  - `ExclusionBehaviorPinTests` (hermetic, always runs, no filesystem/nix
    dependency): pins TODAY's classification decision for both
    predicates. This is what "trips" on an unreviewed behavior change --
    if a future edit removes `-unit`/`--backpack` from the exclusion (or
    otherwise changes is_host_make_invocation/is_host_make_link_invocation's
    treatment of them) without updating this file, these tests fail.
  - `PinnedCabalSourceEvidenceTests` (real pinned Cabal source, skips
    cleanly only if that store path is absent -- same convention as
    `RealFixtureTests` in
    agent-scratch/2026-09-02-harvest-proof/test_harvest_proof.py, a
    bonus pinning check, never the primary coverage): re-verifies the
    "no exposure today" structural facts above against the ACTUAL pinned
    Cabal source tree every time it runs. A future Cabal bump that
    starts setting `ghcOptUnitFiles` for a build (not just
    `Distribution.Client.CmdRepl`), that drops the `GhcModeInteractive`
    co-occurrence, or that adds a Backpack `GhcMode` constructor, trips
    these tests -- forcing a conscious re-review of the DOCUMENT decision
    above, rather than silently continuing to trust it.
"""
from __future__ import annotations

import importlib.util
import re
import subprocess
import unittest
from pathlib import Path
from typing import Optional

ROOT = Path(__file__).resolve().parents[2]
OPTP = ROOT / "nix" / "optp_out_stable.py"


def load_optp():
    spec = importlib.util.spec_from_file_location("optp_out_stable_gap2", OPTP)
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class ExclusionBehaviorPinTests(unittest.TestCase):
    """Direct unit tests, no filesystem/nix. These are the tests that
    actually enforce the DOCUMENT decision going forward: they fail the
    instant `-unit`/`--backpack` stop being excluded, or start being
    excluded for a different reason than today's `mode_token_set()`
    membership.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.optp = load_optp()

    def test_unit_and_backpack_are_in_mode_token_set(self) -> None:
        """Precondition for every other test here: if a future edit ever
        removes these tokens from OTHER_MODE_TOKENS/mode_token_set()
        entirely (as opposed to scoping the host-make predicates'
        exclusion differently), that is itself the kind of change this
        file exists to force a conscious look at.
        """
        modes = self.optp.mode_token_set()
        self.assertIn("-unit", modes)
        self.assertIn("--backpack", modes)

    # -- is_host_make_invocation ------------------------------------

    def test_unit_alone_excluded_from_host_make(self) -> None:
        m = self.optp
        self.assertFalse(
            m.is_host_make_invocation(["-unit", "@u1.conf", "-j", "A.hs"])
        )

    def test_unit_with_explicit_make_still_excluded(self) -> None:
        """Even paired with an explicit --make token, -unit still
        excludes today (mode_token_set() - {"--make"} still contains
        "-unit"). Pinning this combination separately from the bare
        case above because it is the shape closest to a real
        multi-home-unit --make build, the exact shape a future exposure
        would take.
        """
        m = self.optp
        self.assertFalse(
            m.is_host_make_invocation(
                ["--make", "-unit", "@u1.conf", "-j", "A.hs"]
            )
        )

    def test_backpack_alone_excluded_from_host_make(self) -> None:
        m = self.optp
        self.assertFalse(m.is_host_make_invocation(["--backpack", "foo.bkp"]))

    def test_plain_make_without_unit_or_backpack_is_host_make(self) -> None:
        """Negative control: removing -unit/--backpack from an otherwise
        identical argv flips the result. Proves the exclusion above is
        actually caused by -unit/--backpack, not some other token.
        """
        m = self.optp
        self.assertTrue(m.is_host_make_invocation(["--make", "-j", "A.hs"]))

    def test_mode_less_without_unit_or_backpack_is_host_make(self) -> None:
        """No primary-mode flag at all defaults to make-mode (GHC
        Mode.hs parseModeFlags: Nothing -> doMakeMode) -- sanity check
        that is_host_make_invocation's mode-less default agrees with
        is_host_make_link_invocation's documented same rule.
        """
        m = self.optp
        self.assertTrue(m.is_host_make_invocation(["-j", "A.hs"]))

    # -- is_host_make_link_invocation --------------------------------
    # Same mode_token_set() - {"--make"} exclusion set; pinned here too
    # since a fix to one predicate without the other would be exactly
    # the kind of inconsistent, unreviewed change this file exists to
    # catch.

    def test_unit_alone_excluded_from_host_make_link(self) -> None:
        m = self.optp
        self.assertFalse(
            m.is_host_make_link_invocation(
                ["-unit", "@u1.conf", "-j", "-o", "Main", "A.hs"]
            )
        )

    def test_backpack_alone_excluded_from_host_make_link(self) -> None:
        m = self.optp
        self.assertFalse(
            m.is_host_make_link_invocation(["--backpack", "-o", "Main", "foo.bkp"])
        )

    def test_plain_make_link_without_unit_or_backpack_is_host_make_link(self) -> None:
        m = self.optp
        self.assertTrue(
            m.is_host_make_link_invocation(["--make", "-j", "-o", "Main", "A.hs"])
        )


def _resolve_pinned_cabal_src() -> Optional[Path]:
    """Resolve the store path Nix realized for the `cabal-src` flake
    input pinned in flake.lock, via `nix flake archive --json --dry-run`
    (read-only: reports already-fetched/cached input paths, does not
    build or write to the store). Returns None if `nix` is unavailable,
    the command fails, or the resolved path does not exist on disk (a
    machine without that input fetched, or one where it was later
    GC'd) -- callers skip in that case, same convention as
    RealFixtureTests in the harvest-proof test suite.
    """
    try:
        proc = subprocess.run(
            ["nix", "flake", "archive", str(ROOT), "--json", "--dry-run"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    import json

    try:
        data = json.loads(proc.stdout)
        path = Path(data["inputs"]["cabal-src"]["path"])
    except (KeyError, ValueError, TypeError):
        return None
    return path if path.is_dir() else None


class PinnedCabalSourceEvidenceTests(unittest.TestCase):
    """Re-verifies the "no exposure today" structural facts directly
    against the pinned Cabal source tree (github:stable-haskell/cabal@
    01d053ac98e93b24f2f93234f0dbf185c63f1a88, per flake.lock). Bonus
    pinning check, same convention as RealFixtureTests in
    agent-scratch/2026-09-02-harvest-proof/test_harvest_proof.py: skips
    cleanly if the resolved store path is absent (a machine without this
    flake input fetched, or a later GC), and must never be the reason a
    no-store-access run fails. The primary, always-on coverage is
    ExclusionBehaviorPinTests above.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.src = _resolve_pinned_cabal_src()

    def _require_src(self) -> Path:
        if self.src is None:
            self.skipTest(
                "pinned cabal-src flake input not resolvable/present "
                "(no nix, or the store path was GC'd) -- bonus check only"
            )
        return self.src

    def test_ghc_options_hs_exists(self) -> None:
        src = self._require_src()
        ghc_hs = src / "Cabal" / "src" / "Distribution" / "Simple" / "Program" / "GHC.hs"
        self.assertTrue(ghc_hs.is_file(), f"missing {ghc_hs}")

    def test_unit_emission_site_is_exactly_cmdrepl(self) -> None:
        """ghcOptUnitFiles (the field renderGhcOptions turns into "-unit
        @<file>" tokens) is set in exactly one place across the whole
        pinned source tree: cabal-install's `repl` command. If a future
        Cabal starts setting it elsewhere (e.g. a real project-build
        multi-home-unit path), this test fails -- the DOCUMENT decision
        above needs a fresh look, not a silent continue.
        """
        src = self._require_src()
        sites = []
        for hs_file in src.rglob("*.hs"):
            try:
                text = hs_file.read_text(encoding="utf-8", errors="replace")
            except OSError:
                continue
            if re.search(r"ghcOptUnitFiles\s*=", text):
                sites.append(hs_file.relative_to(src).as_posix())
        self.assertEqual(
            sorted(sites),
            ["cabal-install/src/Distribution/Client/CmdRepl.hs"],
            "ghcOptUnitFiles assignment site(s) changed from the verified "
            "single CmdRepl.hs site -- re-review the -unit exposure "
            "decision in nix/optp_out_stable.py::is_host_make_invocation",
        )

    def test_unit_emission_co_occurs_with_interactive_mode(self) -> None:
        """Within CmdRepl.hs, the record literal that sets
        ghcOptUnitFiles must also set ghcOptMode = Flag
        GhcModeInteractive -- the co-occurrence the "no exposure today"
        argument for -unit depends on.
        """
        src = self._require_src()
        cmdrepl = src / "cabal-install" / "src" / "Distribution" / "Client" / "CmdRepl.hs"
        text = cmdrepl.read_text(encoding="utf-8", errors="replace")
        m = re.search(
            r"let ghc_opts =\n(?P<block>.*?)\n\s*\}", text, re.DOTALL
        )
        self.assertIsNotNone(m, "could not locate 'let ghc_opts = ...}' record literal in CmdRepl.hs")
        block = m.group("block")
        self.assertIn("ghcOptUnitFiles", block)
        self.assertIn("ghcOptMode = Flag GhcModeInteractive", block)

    def test_ghcmode_has_exactly_five_known_constructors_no_backpack(self) -> None:
        """Distribution.Simple.Program.GHC.GhcMode is a closed sum type.
        If a future Cabal adds a Backpack (or any other) constructor,
        renderGhcOptions gains a new case to handle and this test fails
        -- --backpack may then be reachable through Cabal, and the
        DOCUMENT decision needs re-review.
        """
        src = self._require_src()
        ghc_hs = src / "Cabal" / "src" / "Distribution" / "Simple" / "Program" / "GHC.hs"
        text = ghc_hs.read_text(encoding="utf-8", errors="replace")
        m = re.search(r"data GhcMode\b.*?deriving", text, re.DOTALL)
        self.assertIsNotNone(m, "could not locate 'data GhcMode ... deriving' block")
        block = m.group(0)
        # Strip Haskell line comments before scanning for constructor
        # identifiers, so a comment mentioning a retired/hypothetical
        # constructor (this file has one: "-- | GhcModeDepAnalysis") is
        # not counted as a real constructor.
        no_comments = "\n".join(line.split("--", 1)[0] for line in block.splitlines())
        constructors = sorted(set(re.findall(r"\bGhcMode[A-Za-z]+\b", no_comments)))
        self.assertEqual(
            constructors,
            sorted(
                [
                    "GhcModeCompile",
                    "GhcModeLink",
                    "GhcModeMake",
                    "GhcModeInteractive",
                    "GhcModeAbiHash",
                ]
            ),
        )
        self.assertNotIn("GhcModeBackpack", constructors)

    def test_render_ghc_options_never_mentions_backpack_outside_import(self) -> None:
        """No code path in Program/GHC.hs can emit the literal
        "--backpack" token: the only place the word "Backpack" appears
        at all is the `import Distribution.Backpack` line (types used
        elsewhere in the file, not a --backpack code path).
        """
        src = self._require_src()
        ghc_hs = src / "Cabal" / "src" / "Distribution" / "Simple" / "Program" / "GHC.hs"
        text = ghc_hs.read_text(encoding="utf-8", errors="replace")
        hits = [
            line.strip()
            for line in text.splitlines()
            if "backpack" in line.lower() and "import Distribution.Backpack" not in line
        ]
        self.assertEqual(
            hits,
            [],
            "unexpected Backpack-related code in Program/GHC.hs beyond the "
            "type import -- --backpack may now be reachable through Cabal's "
            "renderer, re-review the DOCUMENT decision:" + "\n  " + "\n  ".join(hits),
        )


if __name__ == "__main__":
    unittest.main()
