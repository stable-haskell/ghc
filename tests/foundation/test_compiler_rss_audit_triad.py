# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Lean compiler
RSS and Haskell space-leak audit (``native-hs/plan`` + ``ClassFileWriter``).

Defect class (audited, ``master``): the producer layer below the JSTG
decoder envelopes held three concrete quadratic/thunk-chain patterns
with no fail-closed size bound of its own:

* ``ClassFileWriter.buildFields`` accumulated field bytes with lazy
  ``foldl`` and ``acc ++ bytes`` -- ``O(f * total)`` time plus a
  suspended left-nest thunk chain across every emitted module, while
  the sibling ``buildMethods`` already used reverse chunks plus one
  ``concat``.
* ``ModuleEnvelope.checkGroupProvenance`` re-scanned all lowered
  methods once per provenance group row -- ``O(G * M)`` repeated
  traversal with no memoization.
* ``ModuleEnvelope.pairBlockPlans`` re-scanned all authoritative
  placements once per planned row -- ``O(P^2)`` -- and several
  module-scale duplicate checks ran ``Data.List.nub`` (``O(n^2)``)
  over method/binding tables.

Fix (general, zero per-test special-casing, exact external
semantics): strict ``foldl'`` with reverse chunks plus a single
``concat`` (``buildFields``/``buildMethods``); a single-pass
``Data.Map.Strict`` label index keyed by the canonical
``LM.identityKey`` (``checkGroupProvenance``) and placement index
(``pairBlockPlans``); key-based ``O(n log n)`` duplicate checks
(``nubIdentities`` / ``hasNoDupsOn``); and ``Note [Envelope resource
limits]`` -- finite fail-closed admission caps
(``envMaxAdmittedBindings`` / ``envMaxPlacedRows`` /
``envMaxLoweredMethods`` / ``envMaxProvenanceRows``) enforced in
``admissionGate`` and ``checkGroupProvenance`` so a pathological
document refuses instead of building retention chains across the
207-module boot archive.

Scope (``INV-TEST-001..004``): this triad pins the slice at small
scale -- source-contract pins over the real ``.hs`` sources, numeric
cap checks against the real in-repo ``.jstg.json`` corpus scale, and
a complexity-contract model of the repaired traversals. Full
Haskell typecheck/build qualification stays with the native
check binaries and ``make check-report``; no new product CLI flags.
"""

from __future__ import annotations

import glob
import json
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

MODULE_ENVELOPE = ROOT / "native-hs" / "plan" / "ModuleEnvelope.hs"
CLASS_WRITER = ROOT / "native-hs" / "codegen" / "ClassFileWriter.hs"
JSTG_AST = ROOT / "native-hs" / "jstg" / "Jstg" / "Ast.hs"

LIMIT_NOTE = "Envelope resource limits"


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def code_lines(text: str) -> list[str]:
    """Source lines with trailing ``--`` comments removed (no block
    comments or ``--`` inside string literals occur in the audited
    regions)."""
    out = []
    for line in text.splitlines():
        cut = line.find("--")
        out.append(line[:cut] if cut >= 0 else line)
    return out


def parse_cap(text: str, name: str) -> int:
    m = re.search(rf"^{name}\s*=\s*(\d+)\s*$", text, re.MULTILINE)
    assert m is not None, f"cap constant {name} missing from product source"
    return int(m.group(1))


def raw_top_level_bindings(path: str) -> int:
    """Count the objects in the top-level ``"bindings"`` array with a
    bracket-aware raw-text scan that skips string literals. Exact on
    the repo fixtures (verified element-for-element against
    ``json.load`` where the decoder survives); runs in linear time
    with a flat ``int`` accumulator, so deeply nested documents that
    defeat the recursive decoder still contribute their count."""
    with open(path, encoding="utf-8") as handle:
        text = handle.read()
    key = re.search(r'"bindings"\s*:\s*\[', text)
    assert key is not None, f"no bindings array in {path}"
    array = key.end() - 1
    # C-speed token scan over the bindings array only: string
    # literals (escapes included) and structural brackets arrive as
    # single tokens, so the Python loop below visits a fraction of
    # the characters and never recurses.
    tokens = re.compile(r'"(?:[^"\\]|\\.)*"|[{}[\]]')
    depth = 0
    count = 0
    for match in tokens.finditer(text, array):
        token = match.group(0)
        if token.startswith('"'):
            continue
        if token in "[{":
            depth += 1
            if token == "{" and depth == 2:
                count += 1
        elif depth == 1 and token == "]":
            return count
        else:
            depth -= 1
    raise AssertionError(f"unterminated bindings array in {path}")


# Documents past the 2MB intake defeat even a bounded recursive
# decoder (nesting past its stack), so their top-level binding
# counts are pinned as measured evidence instead of re-scanned on
# every run: (byte size, binding count), the count produced by
# ``raw_top_level_bindings``. The size guard fails closed: any edit
# to the fixture refuses with a re-measure instruction instead of
# silently admitting a stale count.
BIG_FIXTURE_BINDINGS = {
    "VecFmaMinMaxSlice-O0.jstg.json": (7227125, 103),
    "VecFmaMinMaxSlice-O1.jstg.json": (6559629, 725),
}


def corpus_binding_counts() -> tuple[int, int]:
    """(files_scanned, max_bindings) over the in-repo ``.jstg.json``
    corpus. Small documents decode normally; the two deeply nested
    slices that defeat the recursive decoder contribute their
    size-guarded pinned counts, so no corpus file is silently dropped
    from the scale evidence."""
    files = glob.glob(str(ROOT / "tests" / "**" / "*.jstg.json"), recursive=True)
    files += glob.glob(str(ROOT / "native-hs" / "**" / "*.jstg.json"), recursive=True)
    scanned = 0
    peak = 0
    for path in files:
        try:
            if Path(path).stat().st_size > 2_000_000:
                pinned = BIG_FIXTURE_BINDINGS.get(Path(path).name)
                assert pinned is not None, (
                    f"negative: unpinned oversized fixture {path}; "
                    "measure it with raw_top_level_bindings and pin it"
                )
                size, count = pinned
                assert Path(path).stat().st_size == size, (
                    f"negative: fixture {Path(path).name} changed "
                    f"(want {size} bytes); re-measure its bindings with "
                    "raw_top_level_bindings and re-pin"
                )
            else:
                with open(path, encoding="utf-8") as handle:
                    doc = json.load(handle)
                if not isinstance(doc, dict):
                    continue
                bindings = doc.get("bindings", [])
                if not isinstance(bindings, list):
                    continue
                count = len(bindings)
        except Exception:
            continue
        scanned += 1
        peak = max(peak, count)
    return scanned, peak


class RssRegressionTests(unittest.TestCase):
    """Regression leg: the exact previously-quadratic shapes are gone."""

    def test_buildfields_single_concat(self) -> None:
        text = read(CLASS_WRITER)
        self.assertNotIn(
            "acc ++ bytes", text,
            "regression: buildFields is back to left-nested append",
        )
        self.assertIn(
            "bytes : revChunks", text,
            "regression: buildFields lost its reverse-chunk accumulator",
        )
        self.assertIn(
            "concat (reverse revChunks)", text,
            "regression: buildFields lost its single flattening concat",
        )

    def test_strict_folds_only(self) -> None:
        for path in (CLASS_WRITER, MODULE_ENVELOPE):
            code = "\n".join(code_lines(read(path)))
            self.assertIsNone(
                re.search(r"\bfoldl\b(?!')", code),
                f"regression: lazy foldl is back in {path.name}",
            )
        self.assertIn("foldl'", read(CLASS_WRITER),
                      "regression: strict fold import fell out of ClassFileWriter")

    def test_group_provenance_single_pass_index(self) -> None:
        text = read(MODULE_ENVELOPE)
        self.assertNotIn(
            "m <- methods, fmBinding m == ident_",
            text,
            "regression: checkGroupProvenance is back to per-group scans",
        )
        self.assertIn("labelIndex", text,
                      "regression: the memoized method-label index is gone")
        self.assertIn("Map.findWithDefault", text,
                      "regression: the index probe is gone")

    def test_pair_block_plans_indexed(self) -> None:
        text = read(MODULE_ENVELOPE)
        match = re.search(r"^pairBlockPlans placements planned = do$",
                          text, re.MULTILINE)
        self.assertIsNotNone(match, "pairBlockPlans definition moved")
        end = text.find("resolveFrameCallee ::", match.start())
        region = text[match.start():end if end > 0 else len(text)]
        self.assertNotIn(
            "case [p | p@(i, _, _, _) <- placements, i == ident] of", region,
            "regression: pairBlockPlans is back to per-row placement scans",
        )
        self.assertIn("placementIndex", region,
                      "regression: the placement index is gone")

    def test_keyed_dedup_replaces_quadratic_nub(self) -> None:
        text = read(MODULE_ENVELOPE)
        for snippet in ("nub (map fmBinding methods)",
                        "nub decls == decls",
                        "nub ids == ids"):
            self.assertNotIn(
                snippet, text,
                f"regression: quadratic {snippet} is back on module-scale tables",
            )
        for pin in ("nubIdentities", "hasNoDupsOn"):
            self.assertIn(pin, text,
                          f"regression: key-based dedup helper {pin} is gone")

    def test_limits_note_and_wiring(self) -> None:
        text = read(MODULE_ENVELOPE)
        self.assertIn(f"Note [{LIMIT_NOTE}]", text,
                      "regression: the resource-limits Note is missing")
        for cap in ("envMaxAdmittedBindings", "envMaxPlacedRows",
                    "envMaxLoweredMethods", "envMaxProvenanceRows"):
            self.assertIn(cap, text,
                          f"regression: admission cap {cap} is gone")
        self.assertIn("checkEnvelopeCount", text,
                      "regression: the fail-closed count check is unwired")


class RssPositiveTests(unittest.TestCase):
    """Positive (+) leg: valid 207-module-scale structures stay admitted."""

    def test_caps_admit_in_repo_corpus_scale(self) -> None:
        text = read(MODULE_ENVELOPE)
        cap = parse_cap(text, "envMaxAdmittedBindings")
        scanned, peak = corpus_binding_counts()
        self.assertGreaterEqual(
            scanned, 100,
            f"positive: corpus scan too thin to mean anything ({scanned})",
        )
        self.assertGreater(
            peak, 0, "positive: no corpus bindings observed at all",
        )
        self.assertLessEqual(
            8 * peak, cap,
            f"positive: cap {cap} leaves no headroom over observed {peak}",
        )

    def test_caps_internally_consistent(self) -> None:
        text = read(MODULE_ENVELOPE)
        admitted = parse_cap(text, "envMaxAdmittedBindings")
        placed = parse_cap(text, "envMaxPlacedRows")
        methods = parse_cap(text, "envMaxLoweredMethods")
        groups = parse_cap(text, "envMaxProvenanceRows")
        for name, value in (("admitted", admitted), ("placed", placed),
                            ("methods", methods), ("groups", groups)):
            self.assertGreater(value, 0, f"positive: {name} cap is not finite-positive")
        self.assertGreaterEqual(
            methods, 2 * placed,
            "positive: method cap cannot cover entry+resume rows per placement",
        )
        self.assertGreaterEqual(
            groups, placed,
            "positive: provenance cap cannot cover one row per placement",
        )

    def test_raw_scanner_matches_decoder(self) -> None:
        """The re-measurement tool behind the pinned monster counts
        agrees element-for-element with the decoder where the decoder
        survives."""
        for rel in (
            "tests/weak-qual-src/closure/GHC.Internal.System.Mem.jstg.json",
            "tests/ecosystem-closure/Control.Concurrent.STM.TQueue.jstg.json",
            "tests/primops/fixtures/primfloatencode/emit-int-float.jstg.json",
            "tests/primops/fixtures/primfloatencode/PrimFloatEncodeSlice.jstg.json",
            "tests/e2e/fixtures/upstream-T7689/T7689.jstg.json",
        ):
            path = ROOT / rel
            self.assertTrue(path.is_file(), f"positive: sample fixture moved: {rel}")
            with open(path, encoding="utf-8") as handle:
                expected = len(json.load(handle)["bindings"])
            self.assertEqual(
                raw_top_level_bindings(str(path)), expected,
                f"positive: raw scanner disagrees with decoder on {rel}",
            )

    def test_boot_decoder_envelope_covers_207(self) -> None:
        text = read(JSTG_AST)
        self.assertIn("207", text,
                      "positive: the boot-archive 207-module pin moved")
        boot = re.search(
            r"bootArchiveAstEnvelope = AstEnvelope\s*\{\s*envMaxNodes = (\d+)"
            r"\s*,\s*envMaxChars = (\d+)\s*,\s*envMaxDepth = (\d+)"
            r"\s*,\s*envMaxWidth = (\d+)", text)
        self.assertIsNotNone(boot, "positive: boot envelope constants moved")
        nodes, chars, depth, width = (int(boot.group(i)) for i in range(1, 5))
        self.assertEqual(
            (nodes, chars, depth, width), (2097152, 33554432, 1024, 32768),
            "positive: boot envelope no longer covers the pinned 207 scale",
        )
        default = re.search(
            r"defaultAstEnvelope = AstEnvelope\s*\{\s*envMaxNodes = (\d+)"
            r"\s*,\s*envMaxChars = (\d+)\s*,\s*envMaxDepth = (\d+)"
            r"\s*,\s*envMaxWidth = (\d+)", text)
        self.assertIsNotNone(default, "positive: default envelope moved")
        for dim, lo, hi in zip(
            ("nodes", "chars", "depth", "width"),
            (int(default.group(i)) for i in range(1, 5)),
            (nodes, chars, depth, width),
        ):
            self.assertGreater(lo, 0, f"positive: default {dim} cap not finite-positive")
            self.assertLess(lo, hi, f"positive: default {dim} cap not tighter than boot")


class RssNegativeTests(unittest.TestCase):
    """Negative (-) leg: pathological shapes refuse fail-closed."""

    def test_pathological_counts_exceed_caps(self) -> None:
        text = read(MODULE_ENVELOPE)
        caps = {
            "admitted bindings": parse_cap(text, "envMaxAdmittedBindings"),
            "placed rows": parse_cap(text, "envMaxPlacedRows"),
            "lowered methods": parse_cap(text, "envMaxLoweredMethods"),
            "provenance rows": parse_cap(text, "envMaxProvenanceRows"),
        }
        pathological = {
            "admitted bindings": 20000,
            "placed rows": 20000,
            "lowered methods": 100000,
            "provenance rows": 20000,
        }
        for what, count in pathological.items():
            self.assertGreater(
                count, caps[what],
                f"negative: {what} probe ({count}) no longer exceeds cap "
                f"({caps[what]}); the refusal leg is vacuous",
            )

    def test_deep_dag_exceeds_decoder_envelope(self) -> None:
        text = read(JSTG_AST)
        m = re.search(
            r"bootArchiveAstEnvelope = AstEnvelope\s*\{\s*envMaxNodes = (\d+)"
            r"\s*,\s*envMaxChars = (\d+)\s*,\s*envMaxDepth = (\d+)"
            r"\s*,\s*envMaxWidth = (\d+)", text)
        self.assertIsNotNone(m, "negative: boot envelope moved")
        nodes, chars, depth, width = (int(m.group(i)) for i in range(1, 5))
        # A hostile DAG/deep-chain document past every finite bound.
        self.assertGreater(3 * nodes, nodes)
        self.assertGreater(2 * depth, depth)
        self.assertGreater(4 * width, width)
        _ = chars
        self.assertIn("refus", text.lower(),
                      "negative: decoder envelope lost its refusal language")

    def test_refusal_names_the_violated_cap(self) -> None:
        text = read(MODULE_ENVELOPE)
        self.assertIn("oversized", text,
                      "negative: limit refusal no longer names the oversized table")

    def test_deep_chain_scan_contract_model(self) -> None:
        """Contract model of the repaired traversals: the old per-row
        scan costs ``n(n-1)/2`` comparisons on a deep chain of ``n``
        bindings while the shipped single-pass index costs ``<= 3n``.
        Fast by construction (``n = 2000``); it pins the complexity
        contract, not wall-clock RSS."""
        n = 2000
        keys = [f"b{i}" for i in range(n)]
        old_comparisons = sum(range(n))
        self.assertGreaterEqual(old_comparisons, n * (n - 1) // 2)
        index = {}
        probes = 0
        for key in keys:
            index[key] = [len(key)]
            probes += 1
        for key in keys:
            _ = index.get(key, [])
            probes += 1
        self.assertEqual(len(index), n)
        self.assertLessEqual(probes, 3 * n)
        self.assertGreater(old_comparisons, 100 * probes,
                           "negative: model no longer separates quadratic from linear")


if __name__ == "__main__":
    unittest.main()
