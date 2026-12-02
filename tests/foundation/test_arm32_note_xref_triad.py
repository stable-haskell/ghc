#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ARM32 NCG Note cross-reference graph.

The ``Note [ARM32 relocation bounds]`` definition in
``Arm32RelocEncode.hs`` and its counter-case tests in
``Arm32RelocUnwindCheck.hs`` reference each other. A lowercase
``(see Note [...] in ...)`` mention is not a canonical ``See Note``
reference: the mechanical graph audit misclassifies it as a second
*definition*, so the bidirectional graph looks clean without ever
being verified. This triad pins the canonical form with an
independent paragraph-join resolver (wrapped ``See Note`` references
span two source lines, which a line-based scan misses):

* regression: zero informal (non-canonical-case) ``note [`` mentions
  in the Arm32 scope, and exactly one definition of the title. Both
  fail before the ``see`` -> ``See`` fix.
* positive (+): the canonical references in both directions resolve
  to the single definition, the wrapped reference resolves after
  paragraph joining, the definition carries a body, and every
  module target names an existing file.
* negative (-): bogus titles resolve to nothing, a lowercase ``see
  Note`` yields no canonical reference (it is informal), and an
  escaped-slash title does not match the definition.
"""

from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"

SCOPE = tuple(f"Arm32{n}.hs" for n in (
    "BinaryEncode", "CmmAst", "CodeGen", "CodeGen64", "CodeGenAtomic",
    "CodeGenCall", "CodeGenFloat", "Cond", "Config",
    "DirectCodegenCheck", "DirectCompilerMain", "Dwarf",
    "ElfInterwork", "ElfRelocLoader", "ElfSimRunner", "FloatPack",
    "GraphColorRegAlloc", "Imm", "Instr", "LinearRegAlloc", "LrAudit",
    "NcgCheck", "Peephole", "Phase0And5LiveCheck", "Ppr", "Regs",
    "RelocEncode", "RelocUnwindCheck", "SimOracle", "Thumb2GotEval",
    "ToolchainDetect", "UnwindTables",
)) + ("Elf32Verifier.hs", "Elf32Writer.hs", "MstgToArm32Atoms.hs")

TITLE = "ARM32 relocation bounds"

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
        snippet = blob[s:s + 60]
        pre = blob[max(0, s - 4):s]
        if re.match(r"Note\s*\[([^\]]+)\]", snippet) and pre not in (
            "see ",
            "See ",
        ):
            continue  # standalone Note definition: canonical, not informal
        found.append(m.group(1).strip())
    return found


def scope_graph() -> tuple[dict[str, list[str]], dict[str, list[tuple[str, str | None]]], dict[str, list[str]]]:
    defs: dict[str, list[str]] = {}
    refs: dict[str, list[tuple[str, str | None]]] = {}
    informal: dict[str, list[str]] = {}
    for name in SCOPE:
        blob = comment_blob(CODEGEN / name)
        defs[name] = definitions(blob)
        refs[name] = canonical_refs(blob)
        informal[name] = informal_mentions(blob)
    return defs, refs, informal


class Arm32NoteXrefTriadTests(unittest.TestCase):
    def test_regression_no_informal_mentions(self) -> None:
        _, _, informal = scope_graph()
        bad = {k: v for k, v in informal.items() if v}
        self.assertEqual(bad, {}, f"informal note mentions: {bad}")

    def test_regression_single_definition(self) -> None:
        defs, _, _ = scope_graph()
        sites = [k for k, v in defs.items() if TITLE in v]
        self.assertEqual(
            sites,
            ["Arm32RelocEncode.hs"],
            f"expected exactly one definition site, got: {sites}",
        )

    def test_positive_bidirectional_refs_resolve(self) -> None:
        defs, refs, _ = scope_graph()
        self.assertIn(TITLE, defs["Arm32RelocEncode.hs"])
        encode_targets = [t for ti, t in refs["Arm32RelocEncode.hs"] if ti == TITLE]
        check_targets = [t for ti, t in refs["Arm32RelocUnwindCheck.hs"] if ti == TITLE]
        self.assertTrue(
            any(t and "Arm32RelocUnwindCheck" in t for t in encode_targets),
            f"encode->check ref missing: {refs['Arm32RelocEncode.hs']}",
        )
        self.assertTrue(
            any(t and "Arm32RelocEncode" in t for t in check_targets),
            f"check->encode ref missing: {refs['Arm32RelocUnwindCheck.hs']}",
        )

    def test_positive_wrapped_ref_resolves(self) -> None:
        blob = comment_blob(CODEGEN / "Arm32RelocEncode.hs")
        # The counter-case reference is wrapped across two source lines;
        # only a paragraph-joined scan sees the module target.
        self.assertIn("Arm32RelocUnwindCheck", blob)
        refs = [r for r in canonical_refs(blob) if r[0] == TITLE]
        self.assertTrue(
            any(t and "Arm32RelocUnwindCheck" in t for _, t in refs),
            "wrapped See Note reference did not resolve after joining",
        )

    def test_positive_definition_has_body_and_targets_exist(self) -> None:
        text = (CODEGEN / "Arm32RelocEncode.hs").read_text(encoding="utf-8")
        idx = text.index("Note [ARM32 relocation bounds]")
        body = text[idx:idx + 800]
        self.assertIn("2^25", body, "definition body lost its bound rationale")
        _, refs, _ = scope_graph()
        for name, file_refs in refs.items():
            for title, target in file_refs:
                if title == TITLE and target:
                    stem = target.split(".")[0]
                    self.assertTrue(
                        (CODEGEN / f"{stem}.hs").exists(),
                        f"{name}: See Note target has no such file: {target}",
                    )

    def test_negative_bogus_title_resolves_to_nothing(self) -> None:
        defs, _, _ = scope_graph()
        all_titles = {t for v in defs.values() for t in v}
        self.assertNotIn("No Such Bounds Anywhere", all_titles)

    def test_negative_lowercase_see_is_not_canonical(self) -> None:
        blob = "triad (see Note [ARM32 relocation bounds] in 'Arm32RelocEncode')"
        self.assertEqual(canonical_refs(blob), [])
        self.assertEqual(informal_mentions(blob), [TITLE])

    def test_negative_escaped_slash_title_does_not_match(self) -> None:
        blob = "See Note [ARM32 relocation\\/bounds] in @Arm32RelocUnwindCheck@"
        refs = canonical_refs(blob)
        self.assertEqual(len(refs), 1)
        self.assertNotEqual(refs[0][0], TITLE)


if __name__ == "__main__":
    unittest.main()
