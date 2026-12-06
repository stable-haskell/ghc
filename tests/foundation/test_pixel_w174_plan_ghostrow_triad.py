# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Pixel ``w174``
optimizer-minted ``GhostRow`` wave.

Defect: the d3-pixel-temurin-opt-1460 run refused 61 tests with
``automatic worker selection refused: BadRecord (GhostRow ...)`` for rows
the JSTG optimizer mints after the entry document is emitted:
``<base>_hot_licm<N>`` (PeepholeLicmPass), ``<base>$cs<why>``
(ConstructorSpecializePass), ``<owner>_sat`` anchors under ``$lifted``
(ModuleEnvelopeMain), the anchorless ``cbs_*`` / ``sff_*`` families
(CharBuilderSinkPass / StreamFoldFusionPass), and ``$hofspec`` over a
nested base.

Fix: ``NativePlanAuto.isDerivedGhcWorkerRow`` admits exactly those shapes
while the lane is inert (Note [Compiler-derived inert worker rows]).

Scope: the decider contract, via the real check binaries plus a Python
mirror of the exact name grammar. Full end-to-end pixel acceptance and the
plain ``go$lifted1`` rows whose base the entry document does not bind stay
with the pixel campaign.
"""

from __future__ import annotations

import os
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PLAN_AUTO_HS = ROOT / "native-hs" / "plan" / "NativePlanAuto.hs"
PLAN_AUTO_CHECK_HS = ROOT / "native-hs" / "plan" / "NativePlanAutoCheck.hs"
BINS = [ROOT / ".build" / "native-cli" / "bin" / n
        for n in ("plan-auto-check", "plan-auto-ast-check")]

FAMILIES_NUMBERED = ["cbs_rev", "cbs_sink", "cbs_elem", "cbs_intercalate",
                     "cbs_replacePrefix", "cbs_eqTakePrefixR",
                     "cbs_eqTakePrefix", "cbs_spanStrict", "cbs_dropWhile",
                     "cbs_ch"]
FAMILIES_BARE = ["sff_jloop", "sff_jtile", "sff_sieve", "sff_show_loop",
                 "sff_show_tile", "sff_pack_loop"]


def nat(t: str) -> bool:
    return bool(t) and t.isascii() and t.isdigit() and (t == "0" or t[0] != "0")


def split_last(tag: str, name: str):
    i = name.rfind(tag)
    return None if i < 0 else (name[:i], name[i + len(tag):])


def hot_licm(name: str):
    s = split_last("_hot_licm", name)
    return s[0] if s and s[0] and nat(s[1]) else None


def cs_let(name: str):
    s = split_last("$cs", name)
    if not s or not s[0]:
        return None
    rest = s[1]
    why = rest.rstrip("0123456789")
    digits = rest[len(why):]
    ok = why.isascii() and why.isalpha() and (not digits or nat(digits))
    return s[0] if ok else None


def sat(name: str):
    s = split_last("_sat", name)
    return s[0] if s and s[0] and s[1] == "" else None


def synthetic(name: str) -> bool:
    for f in FAMILIES_NUMBERED + FAMILIES_BARE:
        if name == f:
            return f in FAMILIES_BARE
        if name.startswith(f + "_") and nat(name[len(f) + 1:]):
            return True
    return False


def derived(name: str, bound: set[str]) -> bool:
    """Mirror of the new layers over a bound (top-level or nested) pool."""
    if synthetic(name):
        return True
    for _ in range(8):
        base = hot_licm(name) or cs_let(name) or sat(name)
        if base is None:
            return False
        if base in bound:
            return True
        name = base
    return False


LIVE = ["$wgo$cslet", "$wgo1_hot_licm102", "$wgo_hot_licm57", "$wgo_hot_licm58",
        "go1_hot_licm0", "go_hot_licm0", "sff_jloop", "cbs_rev_0", "cbs_rev_7",
        "cbs_rev_58", "cbs_sink_1", "cbs_sink_2", "cbs_sink_7", "cbs_sink_15",
        "cbs_sink_81", "cbs_sink_83"]
FORGED = ["evil_hot_licm0", "go_hot_licm01", "go_hot_licm", "evil$cslet",
          "go$cs", "go$cs_x", "evil_sat", "_sat", "cbs_evil_1", "cbs_sink_01",
          "cbs_sink", "sff_jloopx", "sff_jloop_01"]
BOUND = {"go", "go1", "$wgo", "$wgo1"}


class PositiveTests(unittest.TestCase):
    def test_check_binaries_pass(self) -> None:
        for b in BINS:
            if not (b.is_file() and os.access(b, os.X_OK)):
                self.skipTest(f"check binary not built here ({b.name})")
            r = subprocess.run([str(b)], stdout=subprocess.PIPE,
                               stderr=subprocess.STDOUT, text=True, cwd=str(ROOT),
                               stdin=subprocess.DEVNULL, timeout=600)
            self.assertEqual(r.returncode, 0, r.stdout)
            self.assertIn("checks passed", r.stdout)

    def test_live_names_admitted(self) -> None:
        for n in LIVE:
            self.assertTrue(derived(n, BOUND), f"live row {n} not admitted")

    def test_haskell_legs_present(self) -> None:
        text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("hot licm hoist scopes out", "constructor specialization let scopes out",
                    "static argument clone scopes out", "char builder sink family scopes out",
                    "stream fold join loop scopes out"):
            self.assertIn(leg, text)


class NegativeTests(unittest.TestCase):
    def test_forged_names_refused(self) -> None:
        for n in FORGED:
            self.assertFalse(derived(n, BOUND), f"forged row {n} admitted")

    def test_unbound_bases_refused(self) -> None:
        for n in ("zzz_hot_licm0", "zzz$cslet", "zzz_sat"):
            self.assertFalse(derived(n, BOUND))

    def test_haskell_refusal_legs_present(self) -> None:
        text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("forged hot licm base still ghost-refuses",
                    "unlisted synthetic family still ghost-refuses",
                    "selectable hot licm clone still ghost-refuses",
                    "selectable synthetic family still ghost-refuses"):
            self.assertIn(leg, text)


class RegressionTests(unittest.TestCase):
    def test_prefix_contract_refused_live_rows(self) -> None:
        # Pre-fix the grammar above did not exist in NativePlanAuto: pinned below.
        src = PLAN_AUTO_HS.read_text(encoding="utf-8")
        for marker in ("hotLicmBase", "csLetBase", "satBase", "syntheticTopWorker",
                       "Note [Compiler-derived inert worker rows]"):
            self.assertIn(marker, src)
        self.assertIn("derivedInert", src)
        self.assertIn("Left (BadRecord (GhostRow (workerOf ident)))", src)


if __name__ == "__main__":
    unittest.main()
