#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC1: every normative rule must cite an exercising artifact, and
every form the corpus applies must be specified.

This is the guard against the failure ADR 0009 exists to prevent: a normative
rule that no artifact can falsify. It is checked mechanically rather than by
reading, because eight rounds of Goal 0002 review showed prose claims drift
from the tree.
"""
from __future__ import annotations

import re
import subprocess
import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
ROOT = HERE.parents[2]
SPEC = ROOT / "docs/spec/JSTG-V1.md"
for _p in ("patches/ghc/adapter", "patches/ghc/identity", "patches/ghc/sentinel"):
    sys.path.insert(0, str(ROOT / _p))

RULE = re.compile(r"^\*\*(R\d+\.\d+)\*\*", re.M)
#: Citation parenthetical: italic *( ... ).  Period may sit inside or
#: after the closing paren (`*(AC9.)*` vs *(`foo`.)*).
PAREN = re.compile(r"\*\((.*?)\)\.?\*", re.S)
PATH_SHAPE = re.compile(
    r"^(?:[A-Za-z0-9_.-]+/)*[A-Za-z0-9_.-]+\.(?:py|txt|md|hs|java)(?::\d+)?$"
)
IDENT_SHAPE = re.compile(
    r"^[A-Za-z_][A-Za-z0-9_]*(?:\.[A-Za-z_][A-Za-z0-9_]*)?$"
)
SPEC_REL = "docs/spec/JSTG-V1.md"
#: This file names unresolvable tokens in firing controls; those strings
#: must not count as identifier occurrences.
SELF_REL = "patches/ghc/jstg/test_spec_coverage.py"
#: Well below the 23 rules in the spec, well above an empty extract.
MIN_RULES = 20


def _ws(text: str) -> str:
    return re.sub(r"\s+", " ", text)


def _git_ls_files() -> list[str]:
    proc = subprocess.run(
        ["git", "ls-files", "-z"],
        cwd=ROOT,
        capture_output=True,
        check=True,
    )
    return [p.decode("utf-8") for p in proc.stdout.split(b"\0") if p]


def citation_tokens(span: str) -> list[str]:
    """Backticked citations from `*(...).` parentheticals.

    A parenthetical with no backticks is a citation only when the whole
    contents are a path or an identifier. Prose in italics is not a
    citation -- treating it as one made R5.1a's recording note a
    spurious unresolved token.
    """
    tokens: list[str] = []
    for content in PAREN.findall(span):
        ticks = re.findall(r"`([^`]+)`", content)
        if ticks:
            tokens.extend(ticks)
            continue
        bare = content.strip().rstrip(".")
        if PATH_SHAPE.match(bare) or IDENT_SHAPE.match(bare):
            tokens.append(bare)
    return tokens


class CorpusIndex:
    """Tracked sources + pinned corpus dumps, from git ls-files."""

    def __init__(self) -> None:
        self.tracked = _git_ls_files()
        if len(self.tracked) < 100:
            raise AssertionError(
                f"git ls-files returned {len(self.tracked)} paths; "
                "this index would pass having measured nothing"
            )
        self.sources: dict[str, str] = {}
        dumps: list[str] = []
        for rel in self.tracked:
            path = ROOT / rel
            if rel.endswith((".py", ".hs", ".java")) and rel not in {
                SPEC_REL,
                SELF_REL,
            }:
                self.sources[rel] = path.read_text(
                    encoding="utf-8", errors="replace"
                )
            if rel.startswith("patches/ghc/corpus/observed/"):
                dumps.append(path.read_text(encoding="utf-8", errors="replace"))
        self.dump_hay = _ws("\n".join(dumps))
        if not self.dump_hay.strip():
            raise AssertionError(
                "no pinned corpus dumps; fragment citations would "
                "all fail (or all pass) having searched nothing"
            )

    def path_resolves(self, ref: str) -> bool:
        m = re.match(
            r"^(.+\.(?:py|txt|md|hs|java)):(\d+)$", ref
        )
        if m:
            path, line = m.group(1), int(m.group(2))
        else:
            path, line = ref, None
        matches = [
            p for p in self.tracked if p == path or p.endswith("/" + path)
        ]
        if not matches:
            return False
        if line is None:
            return True
        if line < 1:
            return False
        n = len(
            (ROOT / matches[0]).read_text(
                encoding="utf-8", errors="replace"
            ).splitlines()
        )
        return line <= n

    def ident_resolves(self, name: str) -> bool:
        if "." in name:
            mod, attr = name.split(".", 1)
            for rel, text in self.sources.items():
                if name in text:
                    return True
            want = {f"{mod}.py", f"test_{mod}.py"}
            pat = re.compile(
                rf"^\s*(?:def |class )?{re.escape(attr)}\b"
                rf"|^\s*{re.escape(attr)}\s*=",
                re.M,
            )
            for rel, text in self.sources.items():
                if Path(rel).name in want and pat.search(text):
                    return True
            return False
        pat = re.compile(
            rf"^\s*(?:def |class )?{re.escape(name)}\b"
            rf"|^\s*{re.escape(name)}\s*=",
            re.M,
        )
        quoted = f'"{name}"'
        quoted_s = f"'{name}'"
        for text in self.sources.values():
            if pat.search(text) or quoted in text or quoted_s in text:
                return True
        return False

    def fragment_resolves(self, token: str) -> bool:
        return _ws(token) in self.dump_hay

    def resolve(self, token: str) -> bool:
        """A file path must exist; an identifier must occur in tracked
        source; a literal fragment must occur in the pinned corpus
        bundle or a committed dump. Try every kind the token could be.
        """
        if PATH_SHAPE.match(token) and self.path_resolves(token):
            return True
        if IDENT_SHAPE.match(token) and self.ident_resolves(token):
            return True
        if self.fragment_resolves(token):
            return True
        return False


_INDEX: CorpusIndex | None = None


def _index() -> CorpusIndex:
    global _INDEX
    if _INDEX is None:
        _INDEX = CorpusIndex()
    return _INDEX


def unresolved_citations(span: str) -> list[str]:
    """Tokens that do not resolve, or ['<nothing>'] if none were extracted.

    Empty-list-means-fine is the defect: a citation the resolver cannot
    parse used to produce no tokens, and the rule passed.
    """
    tokens = citation_tokens(span)
    if not tokens:
        return ["<nothing>"]
    idx = _index()
    return [t for t in tokens if not idx.resolve(t)]


class SpecCoverageTests(unittest.TestCase):
    def setUp(self) -> None:
        self.text = SPEC.read_text(encoding="utf-8")

    def test_every_rule_cites_an_artifact(self) -> None:
        """A rule with no citation is a rule nothing exercises.

        AC10 round 4 MEDIUM 2, then measured larger: the old resolver's
        path regex produced an empty list for 18 of 23 rules (anything
        that was not a backticked file path ending .py/.txt/.md/.hs),
        and an empty list was treated as fine. A citation it cannot
        resolve is now a failure naming the rule.
        """
        # The span of a rule is up to the NEXT rule or section heading, not a
        # fixed window: a table legitimately separates a rule from its
        # citation, and a fixed window called R4.1 uncited when it is not.
        body = self.text.split("\n")
        starts = [i for i, l in enumerate(body) if RULE.match(l)]
        self.assertGreaterEqual(
            len(starts),
            MIN_RULES,
            f"extracted {len(starts)} rules; floor is {MIN_RULES}. "
            "An extract that matches nothing would pass having "
            "checked nothing",
        )
        uncited = []
        for n, i in enumerate(starts):
            end = starts[n + 1] if n + 1 < len(starts) else len(body)
            span = "\n".join(body[i:end])
            rid = RULE.match(body[i]).group(1)
            bad = unresolved_citations(span)
            if bad:
                uncited.append(f"{rid} (cannot resolve {bad})")
        self.assertEqual(uncited, [], f"rules with no exercising artifact: {uncited}")

    def test_every_applied_corpus_form_is_specified(self) -> None:
        """R4.1 must list exactly what the corpus applies -- no more, no less.

        More would be a rule no artifact exercises; less would leave an
        applied form unspecified while claiming corpus coverage.
        """
        import observe
        import refuse
        dumps = ROOT / "patches/ghc/corpus/observed"
        applied = set()
        for mod in refuse.ACCEPT_MODULES + ("C7Reject",):
            applied |= set(refuse.forms_in_dump(
                observe.load_text(refuse.dump_path(dumps, mod))))
        # Scoped to R4.1's table, not the whole document. Checking the whole
        # text passed when word2Int# was deleted from the normative list,
        # because R4.3 mentions it in prose -- a test green for the wrong
        # reason, the third of this session.
        start = self.text.index("**R4.1**")
        end = self.text.index("**R4.2**")
        table = self.text[start:end]
        import re as _re
        listed = set(_re.findall(r"^\| `([^`]+)` \|", table, _re.M))
        self.assertEqual(
            listed, applied,
            "R4.1 must equal the measured corpus BOTH ways; the docstring "
            "said 'no more, no less' while only one direction was looped — "
            "a spurious table entry would have passed (AC10 review, "
            "finding 9)")

    def test_reserved_features_match_the_policy(self) -> None:
        """A reserved feature name must be refused, not silently accepted."""
        import features
        reserved = re.findall(r"^\| `([a-z-]+)` \|", self.text, re.M)
        # AC10 round 4 L3. `>= 6` over 7 rows meant deleting a row SURVIVED --
        # a reserved feature could quietly stop being reserved. The set is
        # pinned; adding one is a deliberate edit here, which is the point.
        self.assertEqual(
            set(reserved),
            {"safepoints", "casts", "ffi", "concurrency", "unboxed-shapes",
             "sized-numerics", "hierarchical-modules"},
            reserved)
        for feat in reserved:
            self.assertNotIn(feat, features.SUPPORTED_FEATURES,
                             f"{feat} is reserved-unspecified but supported")

    def test_allowlist_matches_R4_1_in_both_directions(self) -> None:
        """AC10 round 4, HIGH 4 — the direction nothing checked.

        test_every_applied_corpus_form_is_specified compares R4.1's table to
        the forms the CORPUS applies. It never reads refuse.ALLOW_FORMS, so
        eight allowlist entries with no R4.1 row were invisible to it and the
        classifier ACCEPTed forms R4.1 says MUST be refused. Comparing the two
        sets directly is the missing check; a table-versus-corpus test cannot
        substitute for it, because the corpus is a third thing.
        """
        import refuse
        table = self.text[self.text.index("**R4.1**"):
                          self.text.index("**R4.2**")]
        listed = set(re.findall(r"^\| `([^`]+)` \|", table, re.M))
        # Control: a regex that matched nothing would make both set
        # differences empty and the test green having compared two empty sets.
        self.assertGreaterEqual(len(listed), 8, listed)
        allow, deny = set(refuse.ALLOW_FORMS), set(refuse.DENY_FORMS)
        self.assertTrue(allow, "ALLOW_FORMS is empty")
        self.assertEqual(
            sorted(allow - listed), [],
            "the classifier ADMITS forms R4.1 does not list; R4.1 says a "
            "document applying any other form MUST be refused")
        self.assertEqual(
            sorted(listed - allow - deny), [],
            "R4.1 lists forms the classifier neither allows nor denies")

    def test_no_rule_promises_a_path(self) -> None:
        """R3.5 forbids paths in records; the spec must not itself show one
        as permitted."""
        self.assertIn("A path — absolute OR relative", self.text)


class CitationResolverControls(unittest.TestCase):
    """Firing controls for the class, not the live spec."""

    def test_empty_token_list_is_unresolved(self) -> None:
        """The defect: no extractable citation used to pass."""
        span = "**R9.9** A rule. *(AC9 is a criterion, not an artifact.)*"
        self.assertEqual(unresolved_citations(span), ["<nothing>"])

    def test_unresolvable_path_is_unresolved(self) -> None:
        span = "**R9.9** prose. *(`this-file-does-not-exist-zzq.py`.)*"
        self.assertEqual(
            unresolved_citations(span), ["this-file-does-not-exist-zzq.py"]
        )

    def test_unresolvable_identifier_is_unresolved(self) -> None:
        span = "**R9.9** prose. *(`definitely_not_a_real_symbol_zzq`.)*"
        self.assertEqual(
            unresolved_citations(span), ["definitely_not_a_real_symbol_zzq"]
        )

    def test_equals_in_a_citation_is_not_silently_dropped(self) -> None:
        """`source=C5Unar.hs:0` was outside the old character class, so
        findall returned [] and the rule passed. Whatever this token is,
        it must not vanish."""
        span = "**R9.9** prose. *(`source=no-such-module.hs:0`.)*"
        bad = unresolved_citations(span)
        self.assertEqual(bad, ["source=no-such-module.hs:0"])

    def test_known_path_resolves(self) -> None:
        span = "**R9.9** prose. *(`patches/ghc/jstg/canonical.py`.)*"
        self.assertEqual(unresolved_citations(span), [])

    def test_known_identifier_resolves(self) -> None:
        span = "**R9.9** prose. *(`features.check`.)*"
        self.assertEqual(unresolved_citations(span), [])

    def test_known_fragment_resolves(self) -> None:
        span = "**R9.9** prose. *(`scheme=module.occ`.)*"
        self.assertEqual(unresolved_citations(span), [])


if __name__ == "__main__":
    unittest.main()
