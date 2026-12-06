# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the ``temurin-jar``
``opt`` ``ModuleEnvelope`` cluster: ``source-to-jar refused: envelope
failed: ProcExit 1`` / ``collection needs at least one entry method``.

Defect: a library module that owns no code binding (re-exports, data,
instances, ``default`` declarations; e.g. ``DefaultImport0x`` helper
``ExportMonoid*``) was CLAIMED by the Haskell helper producer with an
empty method list. The Java consumer
(``ModuleCodeWriter.joinCollection``) refuses an empty collection, and
since that refusal comes after the claim it failed the whole link
instead of falling back to the legacy path.

Fix (``native-hs/plan/ModuleEnvelope.hs``, ``helperCollectionEnvelope``):
a helper with zero classified code bindings declines as
``UnsupportedShape`` (exit 1 = decline), decided on document content,
never on a module name. See Note [W179 code-less helper decline].

Structural legs are in-process source checks (milliseconds).
"""

from __future__ import annotations

import re
import subprocess
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
ENVELOPE = REPO / "native-hs" / "plan" / "ModuleEnvelope.hs"
JAVA_WRITER = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
               / "finished" / "ModuleCodeWriter.java")
NOTE = "W179 code-less helper decline"
# Commit this slice was cut from (pre-change oracle, loaded via git show).
PRE_CHANGE = "f703f6044"


def _fn_body(src: str, name: str) -> str:
    start = src.index(f"\n{name} docHash srcHash raw doc = do")
    end = src.index("\n  where", start)
    return src[start:end]


class CodelessHelperTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.src = ENVELOPE.read_text()
        cls.helper = _fn_body(cls.src, "helperCollectionEnvelope")

    # -- regression ------------------------------------------------------
    def test_regression_pre_change_had_no_codeless_gate(self) -> None:
        try:
            old = subprocess.run(
                ["git", "show",
                 f"{PRE_CHANGE}:native-hs/plan/ModuleEnvelope.hs"],
                cwd=REPO, capture_output=True, text=True, check=True).stdout
        except (subprocess.CalledProcessError, FileNotFoundError):
            self.skipTest("pre-change revision unavailable")
        self.assertNotIn(NOTE, old)
        self.assertNotIn("codelessHelperMessage", old)

    def test_regression_gate_precedes_placement(self) -> None:
        gate = self.helper.index("null codeBindings")
        self.assertLess(gate, self.helper.index("placements <-"))
        self.assertIn("UnsupportedShape codelessHelperMessage", self.helper)

    # -- positive (+) ----------------------------------------------------
    def test_plus_decline_is_unsupported_not_invalid(self) -> None:
        self.assertNotIn("InvalidDocument codelessHelperMessage", self.src)
        self.assertIn("code-less library module", self.src)

    def test_plus_note_defined_once_and_referenced(self) -> None:
        self.assertEqual(len(re.findall(rf"^-- Note \[{re.escape(NOTE)}\]$",
                                        self.src, re.M)), 1)
        self.assertIn(f"See Note [{NOTE}]", self.src)

    def test_plus_consumer_contract_still_requires_a_method(self) -> None:
        # The decline exists because the consumer contract is unchanged.
        self.assertIn("collection needs at least one entry method",
                      JAVA_WRITER.read_text())

    # -- negative (-) ----------------------------------------------------
    def test_minus_gate_keys_on_content_not_names(self) -> None:
        gate_line = next(l for l in self.helper.splitlines()
                         if "null codeBindings" in l)
        for bad in ("ExportMonoid", "DefaultImport", "astModule"):
            self.assertNotIn(bad, gate_line)

    def test_minus_entry_route_untouched(self) -> None:
        entry = self.src[self.src.index("\ncollectionEnvelope"):
                         self.src.index("\ncodelessHelperMessage ::")]
        self.assertNotIn("codelessHelperMessage", entry)


if __name__ == "__main__":
    unittest.main()
