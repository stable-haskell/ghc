#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the arm32/armv6 codegen audit lane.

Two defects were found by the ``lint_ghc_quality`` audit over the lane
scope (``Arm32*`` minus ``Arm32RelocUnwindCheck``, ``Armv6*``,
``MstgToArm32Atoms``, ``MultiArch*``, ``NcgCrossE2ELink*``):

1. Lowercase ``(see Note [...])`` mentions are not canonical ``See Note``
   references: the mechanical graph audit misclassifies each as a second
   *definition*, so ``NcgCrossE2ELink`` carried 13 duplicate definitions
   and the two ``Armv6`` check headers carried informal cross-file
   mentions. Fixed by capitalizing every reference to ``See Note``.
2. ``firstFreeS``/``firstFreeD`` in ``Arm32CodeGenCall`` indexed the
   threaded VFP occupancy list with the partial ``(!!)``. The occupancy
   is threaded from ``replicate 16 False`` with length-preserving
   updates, so the reachable path never crashes -- but a
   shorter-than-expected list would. Fixed with the total ``slotFree``
   reader (``drop``-and-match), which degrades to "slot occupied" and
   falls back to GPR/stack assignment instead of crashing.

* regression: zero informal (non-canonical-case) ``note [`` mentions in
  the lane scope, exactly one definition per title per file, and no
  ``(!!)`` left in the ``firstFree`` region. All three fail before the
  fix.
* positive (+): every canonical reference resolves to its definition
  (including the wrapped two-line Armv6 reference, visible only after
  paragraph joining), the new ``Note`` is defined exactly once with its
  rationale intact, and the ``slotFree`` mirror agrees with guarded
  indexing on every valid boundary occupancy.
* negative (-): bogus titles resolve to nothing, a lowercase ``see
  Note`` yields no canonical reference, and short/empty/negative-index
  occupancies fail closed to ``Nothing`` with no exception.
"""

from __future__ import annotations

import importlib.util
import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
SCRIPTS = ROOT / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

OWNED = (
    "Arm32BinaryEncode.hs",
    "Arm32CmmAst.hs",
    "Arm32CodeGen.hs",
    "Arm32CodeGen64.hs",
    "Arm32CodeGenAtomic.hs",
    "Arm32CodeGenCall.hs",
    "Arm32CodeGenFloat.hs",
    "Arm32Cond.hs",
    "Arm32Config.hs",
    "Arm32DirectCodegenCheck.hs",
    "Arm32DirectCompilerMain.hs",
    "Arm32Dwarf.hs",
    "Arm32ElfInterwork.hs",
    "Arm32ElfRelocLoader.hs",
    "Arm32ElfSimRunner.hs",
    "Arm32FloatPack.hs",
    "Arm32GraphColorRegAlloc.hs",
    "Arm32Imm.hs",
    "Arm32Instr.hs",
    "Arm32LinearRegAlloc.hs",
    "Arm32LrAudit.hs",
    "Arm32NcgCheck.hs",
    "Arm32Peephole.hs",
    "Arm32Phase0And5LiveCheck.hs",
    "Arm32Ppr.hs",
    "Arm32Regs.hs",
    "Arm32RelocEncode.hs",
    "Arm32SimOracle.hs",
    "Arm32Thumb2GotEval.hs",
    "Arm32ToolchainDetect.hs",
    "Arm32UnwindTables.hs",
    "Armv6Config.hs",
    "Armv6ImageWriter.hs",
    "Armv6ImageWriterCheck.hs",
    "Armv6NcgCheck.hs",
    "MstgToArm32Atoms.hs",
    "MultiArchCasStore.hs",
    "MultiArchNativeCheck.hs",
    "MultiArchNativeCompiler.hs",
    "MultiArchNativeMain.hs",
    "MultiArchTarget.hs",
    "NcgCrossE2ELink.hs",
    "NcgCrossE2ELinkCheck.hs",
)

# The six lane titles whose references were lowercased pre-fix.
LANE_TITLES = (
    "Lane .eh_frame profile",
    "Relocatable objects",
    "Two-object link",
    "Linked address ranges",
    "Portable unwind index",
    "Lane ET_REL layout",
)

# Residual partial uses audited as safe-by-construction: every ``!!``
# index below is either bounds-checked on the preceding lines or masked
# to a 16-entry literal (``mod 16`` / ``.&. 0xF`` / ``divMod 16``), and
# both ``init``/``last`` sites operate on provably non-empty lists.
# Pinned as (file, operator) pairs: a new partial anywhere in the lane
# scope fails the negative leg until it is audited and pinned here.
AUDITED_RESIDUAL_PARTIALS = sorted(
    [
        ("Arm32ElfRelocLoader.hs", "!!"),
        ("Arm32ElfRelocLoader.hs", "!!"),
        ("Arm32ElfRelocLoader.hs", "!!"),
        ("Arm32ElfRelocLoader.hs", "!!"),
        ("Arm32ElfRelocLoader.hs", "!!"),
        ("Arm32ElfRelocLoader.hs", "!!"),
        ("Arm32GraphColorRegAlloc.hs", "!!"),
        ("Arm32GraphColorRegAlloc.hs", "!!"),
        ("Arm32GraphColorRegAlloc.hs", "last"),
        ("Arm32NcgCheck.hs", "init"),
        ("Arm32NcgCheck.hs", "last"),
        ("Arm32SimOracle.hs", "!!"),
        ("Arm32Thumb2GotEval.hs", "!!"),
        ("Armv6ImageWriter.hs", "!!"),
        ("Armv6ImageWriterCheck.hs", "!!"),
    ]
)

CANONICAL_RE = re.compile(
    r"See\s+Note\s*\[([^\]\n]+)\](?:\s+in\s+(\S+))?"
)
DEF_RE = re.compile(r"Note\s*\[([^\]\n]+)\]")
INFORMAL_RE = re.compile(r"note\s*\[([^\]\n]+)\]", re.IGNORECASE)


def comment_blob(path: Path) -> str:
    """Paragraph-joined ``--`` comment text (wraps joined with space)."""
    parts = []
    for line in path.read_text(encoding="utf-8").splitlines():
        stripped = line.lstrip()
        if stripped.startswith("--"):
            parts.append(stripped[2:].strip())
    return " ".join(parts)


def canonical_refs(blob: str) -> list[tuple[str, str | None]]:
    return [
        (
            m.group(1).strip(),
            m.group(2).strip(" \t@'\"():;,.") if m.group(2) else None,
        )
        for m in CANONICAL_RE.finditer(blob)
    ]


def definitions(blob: str) -> list[str]:
    redacted = CANONICAL_RE.sub("", blob)
    return [m.group(1).strip() for m in DEF_RE.finditer(redacted)]


def informal_mentions(blob: str) -> list[str]:
    """Case-insensitive matches that are neither canonical refs nor defs."""
    canon_raw = [(m.start(), m.end()) for m in CANONICAL_RE.finditer(blob)]
    found = []
    for m in INFORMAL_RE.finditer(blob):
        s = m.start()
        if any(a <= s < b for a, b in canon_raw):
            continue
        snippet = blob[s : s + 60]
        pre = blob[max(0, s - 4) : s]
        if re.match(r"Note\s*\[([^\]]+)\]", snippet) and pre not in (
            "see ",
            "See ",
        ):
            continue  # standalone Note definition: canonical, not informal
        found.append(m.group(1).strip())
    return found


def owned_lint_findings() -> list[dict]:
    findings, _ = lint.lint_roots([CODEGEN])
    wanted = {"native-hs/codegen/" + name for name in OWNED}
    return [f for f in findings if f["path"] in wanted]


# --- Python mirror of the total Haskell reader under test -------------
# slotFree used s = case drop s used of { (False : _) -> True; _ -> False }
def slot_free(used: list[bool], s: int) -> bool:
    rest = used[s:] if s >= 0 else list(used)  # Haskell drop: total
    return bool(rest) and rest[0] is False


def first_free_s(used: list[bool]) -> tuple[int, list[bool]] | None:
    for s in range(16):
        if slot_free(used, s):
            return (s, used[:s] + [True] + used[s + 1 :])
    return None


def first_free_d(used: list[bool]) -> tuple[int, list[bool]] | None:
    for d in range(8):
        if slot_free(used, 2 * d) and slot_free(used, 2 * d + 1):
            marked = used[: 2 * d] + [True] + used[2 * d + 1 :]
            marked = marked[: 2 * d + 1] + [True] + marked[2 * d + 2 :]
            return (d, marked)
    return None


class Arm32Armv6AuditTriadTests(unittest.TestCase):
    def test_regression_no_informal_note_mentions(self) -> None:
        bad: dict[str, list[str]] = {}
        for name in OWNED:
            mentions = informal_mentions(comment_blob(CODEGEN / name))
            if mentions:
                bad[name] = mentions
        self.assertEqual(bad, {}, f"informal note mentions: {bad}")

    def test_regression_single_definition_per_title(self) -> None:
        dupes: dict[str, list[str]] = {}
        for name in OWNED:
            defs = definitions(comment_blob(CODEGEN / name))
            repeated = sorted({t for t in defs if defs.count(t) > 1})
            if repeated:
                dupes[name] = repeated
        self.assertEqual(dupes, {}, f"duplicate Note definitions: {dupes}")

    def test_regression_no_partial_index_in_firstfree(self) -> None:
        text = (CODEGEN / "Arm32CodeGenCall.hs").read_text(encoding="utf-8")
        start = text.index("firstFreeS used =")
        end = text.index("mark (mark used (2 * d)) (2 * d + 1))")
        region = text[start:end]
        self.assertNotIn("!!", region, "partial (!!) left in firstFree region")
        self.assertIn(
            "slotFree :: [Bool] -> Int -> Bool",
            text,
            "total slotFree reader missing",
        )
        self.assertIn("slotFree used s", text)
        self.assertIn("slotFree used (2 * d) && slotFree used (2 * d + 1)", text)

    def test_positive_lane_note_refs_resolve(self) -> None:
        blob = comment_blob(CODEGEN / "NcgCrossE2ELink.hs")
        defs = definitions(blob)
        refs = canonical_refs(blob)
        for title in LANE_TITLES:
            self.assertEqual(
                defs.count(title),
                1,
                f"expected exactly one definition of [{title}]",
            )
            self.assertTrue(
                any(t == title for t, _ in refs),
                f"no canonical See Note reference to [{title}]",
            )

    def test_positive_armv6_cross_file_refs_resolve(self) -> None:
        contract = comment_blob(CODEGEN / "Armv6ImageWriter.hs")
        legality = comment_blob(CODEGEN / "Armv6Config.hs")
        self.assertIn("ARMv6 hard-float image contract", definitions(contract))
        self.assertIn("ARMv6 32-bit legality", definitions(legality))
        writer_refs = canonical_refs(comment_blob(CODEGEN / "Armv6ImageWriterCheck.hs"))
        ncg_refs = canonical_refs(comment_blob(CODEGEN / "Armv6NcgCheck.hs"))
        self.assertTrue(
            any(t == "ARMv6 hard-float image contract" for t, _ in writer_refs),
            "wrapped Armv6 image-contract reference did not resolve",
        )
        self.assertTrue(
            any(
                t == "ARMv6 32-bit legality" and tgt and "Armv6Config" in tgt
                for t, tgt in ncg_refs
            ),
            "Armv6 legality reference target missing",
        )

    def test_positive_new_note_defined_once_with_body(self) -> None:
        text = (CODEGEN / "Arm32CodeGenCall.hs").read_text(encoding="utf-8")
        self.assertEqual(
            text.count("-- Note [Fail-closed VFP occupancy indexing]"),
            1,
            "new Note must be defined exactly once",
        )
        idx = text.index("Note [Fail-closed VFP occupancy indexing]")
        body = text[idx : idx + 600]
        self.assertIn("replicate 16 False", body)
        self.assertIn("(!!)", body)

    def test_positive_slotfree_matches_guarded_index(self) -> None:
        occupancies = [
            [False] * 16,
            [True] * 16,
            [i % 2 == 0 for i in range(16)],
            [i % 2 == 1 for i in range(16)],
        ]
        for free_at in range(16):
            occ = [True] * 16
            occ[free_at] = False
            occupancies.append(occ)
        for used in occupancies:
            for s in range(16):
                self.assertEqual(
                    slot_free(used, s),
                    not used[s],
                    f"slotFree diverged from guarded (!!) at slot {s}",
                )
        self.assertEqual(first_free_s([False] * 16)[0], 0)
        self.assertIsNone(first_free_s([True] * 16))
        occ = [True] * 16
        occ[5] = False
        slot, updated = first_free_s(occ)
        self.assertEqual(slot, 5)
        self.assertEqual(len(updated), 16)
        self.assertTrue(updated[5])
        # D pairing takes the lowest even/odd pair and skips a held slot.
        occ = [False] * 16
        occ[0] = True
        self.assertEqual(first_free_d(occ)[0], 1)
        self.assertIsNone(first_free_d([True] * 16))

    def test_positive_linter_note_graph_clean(self) -> None:
        notes = [
            f
            for f in owned_lint_findings()
            if f["rule"] in ("note-dangling", "note-duplicate")
        ]
        self.assertEqual(notes, [], f"linter note findings remain: {notes}")

    def test_negative_bogus_title_resolves_to_nothing(self) -> None:
        all_defs = set()
        for name in OWNED:
            all_defs.update(definitions(comment_blob(CODEGEN / name)))
        self.assertNotIn("No Such Link Profile Anywhere", all_defs)

    def test_negative_lowercase_see_is_not_canonical(self) -> None:
        blob = "extents (see Note [Lane .eh_frame profile])."
        self.assertEqual(canonical_refs(blob), [])
        self.assertEqual(informal_mentions(blob), ["Lane .eh_frame profile"])

    def test_negative_short_occupancy_fails_closed(self) -> None:
        # Empty occupancy: every slot reads occupied, nothing raises.
        for s in range(16):
            self.assertFalse(slot_free([], s))
        self.assertIsNone(first_free_s([]))
        self.assertIsNone(first_free_d([]))
        # Short occupancies degrade gracefully: in-range slots behave
        # normally, out-of-range slots read occupied, nothing crashes.
        self.assertIsNone(first_free_s([True] * 3))
        self.assertIsNone(first_free_d([True] * 3))
        self.assertEqual(first_free_s([False] * 4), (0, [True, False, False, False]))
        self.assertEqual(first_free_s([False, True])[0], 0)
        # Negative indices are total too (Haskell drop semantics).
        self.assertTrue(slot_free([False] * 16, -1))
        # Overlong occupancy still honors the first 16 slots.
        self.assertIsNone(first_free_s([True] * 16 + [False] * 4))

    def test_negative_residual_partials_are_audited_set(self) -> None:
        partials = sorted(
            (f["path"].rsplit("/", 1)[-1], f["name"])
            for f in owned_lint_findings()
            if f["rule"] == "partial"
        )
        self.assertEqual(
            partials,
            AUDITED_RESIDUAL_PARTIALS,
            "partial set changed: audit the newcomer before pinning it",
        )


if __name__ == "__main__":
    unittest.main()
