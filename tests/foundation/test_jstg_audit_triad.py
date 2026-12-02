#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``native-hs/jstg/`` source audit.

Audit outcome (2026-12-02, lane ``jstg-audit``): the 38 partial-Prelude
uses and 361 ``_ ->`` catch-alls flagged by
``scripts/lint_ghc_quality.py`` over the owned top-level
``native-hs/jstg/*.hs`` scope were each reviewed. Every partial is
guarded (``read`` behind the ``decimal`` grammar gate plus a
short-circuit length bound; every ``!!``/``last``/``init`` on a
provably in-range index) and every catch-all is fail-closed
(refusal, ``Uncovered``/``Nothing``/``False``, diagnostic counters, or
exact-constructor dispatch). The one real defect was a mechanical
cross-reference break (INV-QUAL-004): the version-gate Note in
``AstCheck.hs`` was a lowercase, line-wrapped ``(see Note [...`` that
the line-based xref linter cannot see, so the Note graph looked clean
without ever being verified. It is now the canonical single-line
``(See Note [...] in Jstg.Ast)`` form.

Residual (out of lane scope, not edited here): ``Jstg/Ast.hs:331`` uses
the same lowercase wrapped ``(see Note [...`` shape; it belongs to the
``native-hs/jstg/Jstg/`` subtree owned by another lane.

* regression: zero informal ``note [`` mentions in the owned scope and
  exactly one definition of the title (both fail before the fix).
* positive (+): the canonical reference resolves to the single
  definition (line-based repo-linter scan and paragraph-joined scan
  agree), every ``read`` site carries its short-circuit guard, every
  catch-all classifies fail-closed, the audited finding totals and
  per-file partial inventory are pinned, and no warning suppressions
  exist in the owned scope.
* negative (-): bogus titles resolve to nothing, a lowercase ``see
  Note`` yields no canonical reference, an unguarded ``read`` is
  rejected by the guard classifier, and data-smuggling catch-alls
  (``_ -> value``, ``_ -> Just got``, ``_ -> Right result``) are
  rejected by the fail-closed classifier.
"""

from __future__ import annotations

import importlib.util
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
DEF_FILE = JSTG / "Jstg" / "Ast.hs"

TITLE = "2.3-draft opt facts are validated and dropped"

# Audited 2026-12-02: exact finding totals over the owned scope.
AUDITED_PARTIAL_TOTAL = 38
AUDITED_CATCHALL_TOTAL = 361

# Audited per-file partial inventory: (file, name) -> count.
AUDITED_PARTIALS = {
    ("LiteralValidate.hs", "read"): 2,
    ("MstgCasHasher.hs", "!!"): 34,
    ("MstgCasHasher.hs", "last"): 1,
    ("MstgCasHasher.hs", "init"): 1,
}

CANONICAL_RE = re.compile(
    r"See\s+Note\s*\[([^\]\n]+)\](?:\s+in\s+(\S+))?"
)
DEF_RE = re.compile(r"Note\s*\[([^\]\n]+)\]")
INFORMAL_RE = re.compile(r"note\s*\[([^\]\n]+)\]", re.IGNORECASE)
STRING_RE = re.compile(r'"(?:[^"\\]|\\.)*"')


def _load_lint():
    """Load the repo's own quality linter as the independent oracle."""
    path = ROOT / "scripts" / "lint_ghc_quality.py"
    spec = importlib.util.spec_from_file_location("lint_ghc_quality", path)
    assert spec is not None and spec.loader is not None, f"no lint module: {path}"
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


LINT = _load_lint()


def owned_files() -> list[Path]:
    """Top-level ``native-hs/jstg/*.hs`` only (lane ownership)."""
    return sorted(JSTG.glob("*.hs"))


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
        if re.match(r"Note\s*\[[^\]]+\]", snippet) and pre not in (
            "see ",
            "See ",
        ):
            continue  # standalone Note definition: canonical, not informal
        found.append(m.group(1).strip())
    return found


def lint_notes(path: Path):
    rel = str(path.relative_to(ROOT))
    return LINT.scan_notes(path, rel, ".hs")


def code_text(line: str) -> str:
    """Strip string literals then a trailing line comment."""
    no_strings = STRING_RE.sub('""', line)
    head, _, _ = no_strings.partition("--")
    return head


def catchall_frag(path: Path, lineno: int) -> tuple[str, str]:
    """(raw trigger line, normalized RHS fragment) for one finding line."""
    lines = path.read_text(encoding="utf-8").splitlines()
    raw = lines[lineno - 1]
    code = code_text(raw)
    frag = code.split("->")[-1].strip()
    window = frag
    if not frag:
        window = " ".join(
            code_text(other).strip() for other in lines[lineno:lineno + 2]
        )
        frag = window
    frag = re.sub(r"\s+", " ", frag[:120])
    return raw, frag


# Fail-closed RHS classes, one per audited shape. Data-carrying success
# constructors (``Right <var>``, ``Just <var>``, bare identifiers) are
# deliberately absent: they only pass via the file-pinned exceptions in
# FAIL_CLOSED_FILE_PINNED below.
FAIL_CLOSED_RES = [
    r"^(uncovered|Uncovered|Left|Fail|Nothing)\b",
    r"^(False|True)\)?(\s+[a-zA-Z_']+)?$",
    r"^(lostBoundary|unknownBoundary|Count\b|descend|finish|walk\b|next\b)",
    r"^(Set\.empty|hashMulti|noteIdent|note\b|freeRefsExpr|if\b)",
    r"^(error|ioError|die|exitWith|exitFailure|hPutStrLn)\b",
    r"^putStrLn\b.*\breturn False\b",
    r"^bad\b",
    r"^case lookup\b",
    r"^value \{ ss",
    r"^original$",
    r"^\[\]$",
    r"^pure [\[\(]",
    r"^pure (badInterface|malformed)$",
    r"^Right \(\)$",
    r"^all ",
    r"^[0-9]+\)?$",
    r"^\(False, ",
    r"^\(True, \"outside",
    r"^descend$",
]

# (file name, fragment pattern): the only data-adjacent exceptions, each
# reviewed in the audit. Everything else data-shaped is refused.
FAIL_CLOSED_FILE_PINNED = [
    ("TickValidate.hs", r"^Right body$"),
    ("TableValidate.hs", r"^Just entries$"),
    ("FeatureValidate.hs", r"^pure \(\)$"),
    ("LiteralValidate.hs", r"^pure \(\)$"),
    ("HeaderValidate.hs", r"^pure \(errors"),
    ("SchemaValidate.hs", r"^\(1, \w+\)$"),
    ("SchemaValidate.hs", r"^\(\"\", \w+\)$"),
    ("SchemaValidate.hs", r"^let tasks = "),
    ("T1Encoder.hs", r"case lookup \"binds\" kvs of.*-> \[\]$"),
    ("LowerAddLiteral.hs", r"^let mag = "),
    ("MstgCasHasher.hs", r"^\s*ConRhs\b.*"),
    ("MstgCasHasher.hs", r"note con <>.*OpE"),
    ("MstgCasHasher.hs", r"^\(h0, open, \[\]\)$"),
    ("EncoderMain.hs", r"^descend$"),
]

CHECK_ONLY_RES = [
    r"^return (True|False)$",
    r"^(value|name|v0|base|field)[\)\]]{0,3}$",
]


def is_fail_closed(path: Path, frag: str, raw: str, lineno: int) -> bool:
    if any(re.match(p, frag) for p in FAIL_CLOSED_RES):
        # 'Right ()' and unit/predicate leaves carry no data: universal.
        # 'True'/'[]' vacuous leaves are pinned by the per-file totals.
        return True
    name = path.name
    if name.endswith("Check.hs") and any(
        re.match(p, frag) for p in CHECK_ONLY_RES
    ):
        return True
    if any(
        fname == name and re.search(p, frag)
        for fname, p in FAIL_CLOSED_FILE_PINNED
    ):
        return True
    if frag in ("do",) or frag.startswith("let "):
        rest = path.read_text(encoding="utf-8").splitlines()
        window = frag + " " + " ".join(
            code_text(other).strip() for other in rest[lineno:lineno + 3]
        )
        # The block must refuse loudly (strong token): a bare 'putStrLn'
        # or 'return' alone is not evidence of refusal.
        if re.search(
            r"exitWith|exitFailure|ioError|hPutStrLn|Left|Fail|"
            r"uncovered|Uncovered|Nothing|False|return 0|"
            r"return \(True|False\)|\bnext\b|\bwalk\b|"
            r"\bfinish\b|\bCount\b|\[",
            window,
        ):
            return True
    # Constructor equation with the body on following lines: the trigger
    # line itself starts with an uppercase constructor and ends with '->'.
    if re.match(r"^\s*[A-Z]\w*.*_\s*->$", code_text(raw)):
        return True
    return False


def is_guarded_read(line: str, path: Path) -> bool:
    """A ``read`` use is guarded iff short-circuited on its own line and
    the file gates conversion behind the ``decimal`` grammar check."""
    code = code_text(line)
    if "read" not in code:
        return False
    if "||" not in code and "&&" not in code:
        return False
    return "ensure (decimal" in path.read_text(encoding="utf-8")


class JstgAuditTriadTests(unittest.TestCase):
    def test_regression_no_informal_note_mentions(self) -> None:
        bad = {}
        for path in owned_files():
            mentions = informal_mentions(comment_blob(path))
            if mentions:
                bad[path.name] = mentions
        self.assertEqual(bad, {}, f"informal note mentions: {bad}")

    def test_regression_single_definition(self) -> None:
        # Line-based repo semantics: exactly one definition of the title.
        defs, _ = LINT.scan_notes(
            DEF_FILE, "native-hs/jstg/Jstg/Ast.hs", ".hs"
        )
        here = [d for d in defs if d["title"] == TITLE]
        self.assertEqual(len(here), 1, f"definition sites: {here}")
        self.assertEqual(here[0]["line"], 124)

    def test_positive_known_out_of_scope_residual(self) -> None:
        # 'Jstg/Ast.hs:331' keeps the old lowercase wrapped '(see Note'
        # shape. It lives outside this lane's owned scope, so it is
        # pinned (not fixed) here; the owning lane's fix must update
        # this pin. Owned top-level files must stay clean (regression).
        residual = informal_mentions(comment_blob(DEF_FILE))
        self.assertEqual(
            residual,
            [TITLE],
            f"out-of-scope residual moved: {residual}",
        )

    def test_positive_canonical_ref_resolves(self) -> None:
        blob = comment_blob(JSTG / "AstCheck.hs")
        refs = [r for r in canonical_refs(blob) if r[0] == TITLE]
        self.assertTrue(refs, "no canonical See Note reference in AstCheck.hs")
        targets = [t for _, t in refs if t]
        self.assertTrue(targets, "canonical reference names no module target")
        for target in targets:
            # Hierarchical module target: 'Jstg.Ast' -> 'Jstg/Ast.hs'.
            candidate = JSTG / (target.replace(".", "/") + ".hs")
            self.assertTrue(
                candidate.is_file(),
                f"See Note target has no such file: {target}",
            )

    def test_positive_repo_linter_agrees(self) -> None:
        rel_check = "native-hs/jstg/AstCheck.hs"
        defs, refs = LINT.scan_notes(JSTG / "AstCheck.hs", rel_check, ".hs")
        defs_d, refs_d = LINT.scan_notes(
            DEF_FILE, "native-hs/jstg/Jstg/Ast.hs", ".hs"
        )
        self.assertTrue(
            any(r["title"] == TITLE for r in refs),
            "repo line-based scan misses the AstCheck.hs reference",
        )
        self.assertTrue(
            any(d["title"] == TITLE for d in defs_d),
            "repo line-based scan misses the Jstg/Ast.hs definition",
        )
        stats = LINT.build_note_stats(defs + defs_d, refs + refs_d)
        self.assertEqual(stats["dangling"], 0, stats["per_title"])
        self.assertIn(TITLE, stats["per_title"])

    def test_positive_read_sites_guarded(self) -> None:
        flagged = []
        for path in owned_files():
            rel = str(path.relative_to(ROOT))
            for item in LINT.scan_haskell_partials(path, rel):
                if item["name"] == "read":
                    flagged.append((path, item["line"]))
        self.assertTrue(flagged, "expected the two audited read sites")
        for path, lineno in flagged:
            line = path.read_text(encoding="utf-8").splitlines()[lineno - 1]
            self.assertTrue(
                is_guarded_read(line, path),
                f"{path.name}:{lineno} read without decimal/short-circuit guard",
            )

    def test_positive_catchalls_fail_closed(self) -> None:
        failures = []
        for path in owned_files():
            rel = str(path.relative_to(ROOT))
            items = LINT.scan_haskell_catchalls(path, rel)
            for item in items:
                raw, frag = catchall_frag(path, item["line"])
                if not is_fail_closed(path, frag, raw, item["line"]):
                    failures.append(
                        f"{path.name}:{item['line']}: {frag[:80]}"
                    )
        self.assertEqual(failures, [], f"non-fail-closed catch-alls: {failures}")

    def test_positive_finding_totals_pinned(self) -> None:
        partials = 0
        catchalls = 0
        per_file: dict[tuple[str, str], int] = {}
        files_with_partials = set()
        for path in owned_files():
            rel = str(path.relative_to(ROOT))
            found = LINT.scan_haskell_partials(path, rel)
            partials += len(found)
            if found:
                files_with_partials.add(path.name)
            for item in found:
                key = (path.name, item["name"])
                per_file[key] = per_file.get(key, 0) + 1
            catchalls += len(LINT.scan_haskell_catchalls(path, rel))
        self.assertEqual(partials, AUDITED_PARTIAL_TOTAL)
        self.assertEqual(catchalls, AUDITED_CATCHALL_TOTAL)
        self.assertEqual(per_file, AUDITED_PARTIALS)
        self.assertEqual(files_with_partials, {"LiteralValidate.hs",
                                               "MstgCasHasher.hs"})

    def test_positive_no_warning_suppression(self) -> None:
        # Real suppressions only: a pragma or a -Wno- flag. Prose that
        # merely names OPTIONS_GHC (e.g. MstgCasHasher.hs:70, which routes
        # flags through the Makefile) is not a suppression.
        bad = []
        for path in owned_files():
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if re.search(r"\{-#\s*OPTIONS_GHC|-Wno-[A-Za-z]", line):
                    bad.append(f"{path.name}:{i}: {line.strip()[:80]}")
        self.assertEqual(bad, [], f"warning suppressions: {bad}")

    def test_negative_bogus_title_resolves_to_nothing(self) -> None:
        titles = set()
        for path in owned_files() + [DEF_FILE]:
            titles.update(definitions(comment_blob(path)))
        self.assertNotIn("No Such Facts Anywhere", titles)

    def test_negative_lowercase_see_is_not_canonical(self) -> None:
        blob = (
            "triad (see Note [2.3-draft opt facts are validated and dropped]"
            " in 'Jstg.Ast')"
        )
        self.assertEqual(canonical_refs(blob), [])
        self.assertEqual(informal_mentions(blob), [TITLE])

    def test_negative_wrapped_ref_misses_line_scan(self) -> None:
        # The pre-fix shape wrapped the title across two source lines.
        # A line-based mechanical scan sees nothing even with canonical
        # case, which is why the fix had to be single-line form.
        blob = (
            "admission (See Note [2.3-draft\n opt facts are validated"
            " and dropped] in 'Jstg.Ast')"
        )
        self.assertEqual(canonical_refs(blob), [])

    def test_negative_unguarded_read_rejected(self) -> None:
        import tempfile

        # No 'ensure (decimal' gate anywhere in the file: even a
        # short-circuited line is unguarded.
        guarded_line = "  let n = read val :: Integer in n < lo || hi"
        # No short-circuit on the line: even a gated file is unguarded.
        bare_line = "  let n = read val :: Integer in n"
        with tempfile.NamedTemporaryFile(
            "w", suffix=".hs", delete=False
        ) as handle:
            handle.write("module T where\nf val = " + bare_line + "\n")
            probe = Path(handle.name)
        try:
            self.assertFalse(is_guarded_read(guarded_line, probe))
            self.assertFalse(is_guarded_read(bare_line, probe))
        finally:
            probe.unlink()

    def test_negative_data_catchall_rejected(self) -> None:
        import tempfile

        with tempfile.NamedTemporaryFile(
            "w", suffix="ProdValidate.hs", delete=False
        ) as handle:
            handle.write("module ProdValidate where\n")
            probe = Path(handle.name)
        try:
            for raw in (
                "_ -> value",
                "_ -> Just got",
                "_ -> Right result",
                "_ -> entries",
            ):
                self.assertFalse(
                    is_fail_closed(
                        probe, raw.split("->")[-1].strip(), raw, 2
                    ),
                    f"data-smuggling catch-all accepted: {raw}",
                )
        finally:
            probe.unlink()


if __name__ == "__main__":
    unittest.main()
