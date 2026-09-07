#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Link-manifest checks: missing, duplicate, profile — both directions.

Freeze §4: a check is not trusted until a control has been observed
FAILING. Each of the three assertions has a planted input that the
checker refuses, and a restored input that it accepts. The commands
that observed those failures are in the slice report, not implied.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))

from naming.manifest import (  # noqa: E402
    LinkEntry,
    Manifest,
    build_manifest,
    check,
    parse_manifest,
    write_manifest,
)
from naming.names import Refusal, name_entity  # noqa: E402

FROZEN = "ab" * 32
OTHER = "cd" * 32
BUNDLE = (
    "C1Prim.addPrim",
    "C2Data.size",
    "C2Data.Cons",
    "C5Unar.swapTup",
)


def _rules(result) -> tuple[str, ...]:
    return tuple(e.rule for e in result.errors)


class ManifestBuildTests(unittest.TestCase):
    def test_build_is_independent_of_presentation_order(self) -> None:
        a = write_manifest(build_manifest(BUNDLE, FROZEN))
        b = write_manifest(build_manifest(tuple(reversed(BUNDLE)), FROZEN))
        c = write_manifest(build_manifest(BUNDLE[2:] + BUNDLE[:2], FROZEN))
        self.assertEqual(a, b)
        self.assertEqual(a, c)

    def test_write_parse_is_byte_identical(self) -> None:
        text = write_manifest(build_manifest(BUNDLE, FROZEN))
        self.assertEqual(write_manifest(parse_manifest(text)), text)

    def test_a_duplicate_bundle_identity_is_refused_at_build(self) -> None:
        with self.assertRaises(Refusal):
            build_manifest(("C1Prim.addPrim", "C1Prim.addPrim"), FROZEN)

    def test_entries_name_the_haskell_identity(self) -> None:
        m = build_manifest(BUNDLE, FROZEN)
        text = write_manifest(m)
        for e in m.entries:
            self.assertIn(e.identity, text)
            recovered = name_entity(e.identity, e.profile, e.shard)
            self.assertEqual(e.name, recovered.qualified)


class MissingSymbolTests(unittest.TestCase):
    """every identity appears exactly once — BOTH directions."""

    def test_a_good_manifest_has_no_missing_symbol(self) -> None:
        m = build_manifest(BUNDLE, FROZEN)
        r = check(BUNDLE, m, FROZEN)
        self.assertEqual(r.errors, [], [e.message for e in r.errors])

    def test_bundle_identity_absent_from_manifest_is_missing(self) -> None:
        """Control: drop C2Data.size. Observed failing, then restored."""
        m = build_manifest(BUNDLE, FROZEN)
        dropped = Manifest(
            profile=m.profile,
            entries=tuple(e for e in m.entries if e.identity != "C2Data.size"),
        )
        r = check(BUNDLE, dropped, FROZEN)
        self.assertIn("missing", _rules(r))
        self.assertTrue(
            any("C2Data.size" in e.message and "not in the manifest" in e.message
                for e in r.errors),
            [e.message for e in r.errors],
        )
        restored = check(BUNDLE, m, FROZEN)
        self.assertEqual(restored.errors, [])

    def test_manifest_identity_absent_from_bundle_is_missing(self) -> None:
        """The other direction: manifest ⊈ bundle."""
        m = build_manifest(BUNDLE + ("C6Xmod.usePrim",), FROZEN)
        r = check(BUNDLE, m, FROZEN)
        self.assertIn("missing", _rules(r))
        self.assertTrue(
            any("C6Xmod.usePrim" in e.message and "not in the bundle" in e.message
                for e in r.errors),
            [e.message for e in r.errors],
        )

    def test_identity_appearing_twice_in_the_manifest_is_missing(self) -> None:
        m = build_manifest(BUNDLE, FROZEN)
        extra = m.entries[0]
        doubled = Manifest(profile=m.profile, entries=m.entries + (extra,))
        r = check(BUNDLE, doubled, FROZEN)
        self.assertIn("missing", _rules(r))
        self.assertTrue(any("appears 2 times" in e.message for e in r.errors))


class DuplicateSymbolTests(unittest.TestCase):
    """every generated name appears exactly once — BOTH directions."""

    def test_two_entries_sharing_a_name_are_duplicate(self) -> None:
        """Control: copy C1Prim.addPrim's name onto C2Data.size."""
        m = build_manifest(BUNDLE, FROZEN)
        stolen = m.entries[0].name
        planted = []
        for e in m.entries:
            if e.identity == "C2Data.size":
                planted.append(LinkEntry(e.identity, stolen, e.shard, e.profile))
            else:
                planted.append(e)
        r = check(BUNDLE, Manifest(m.profile, tuple(planted)), FROZEN)
        self.assertIn("duplicate", _rules(r))
        self.assertTrue(
            any(stolen in e.message for e in r.errors),
            [e.message for e in r.errors],
        )
        self.assertEqual(check(BUNDLE, m, FROZEN).errors, [])

    def test_xml_xml_class_names_are_a_duplicate(self) -> None:
        """HIGH-1: Xml.render and XML.render share an inode on APFS/NTFS."""
        pair = ("Xml.render", "XML.render")
        with self.assertRaises(Refusal) as ctx:
            build_manifest(pair, FROZEN)
        msg = str(ctx.exception)
        self.assertIn("Xml.render", msg)
        self.assertIn("XML.render", msg)
        planted = Manifest(
            FROZEN,
            build_manifest(("Xml.render",), FROZEN).entries
            + build_manifest(("XML.render",), FROZEN).entries,
        )
        r = check(pair, planted, FROZEN)
        self.assertIn("duplicate", _rules(r))
        self.assertTrue(
            any("Xml.render" in e.message and "XML.render" in e.message
                for e in r.errors),
            [e.message for e in r.errors],
        )

    def test_same_case_modules_are_not_refused_as_casefold_duplicates(self) -> None:
        """The check must not refuse every pair; Xml.render and Xml.size share a class."""
        pair = ("Xml.render", "Xml.size")
        m = build_manifest(pair, FROZEN)
        self.assertEqual(check(pair, m, FROZEN).errors, [])
        self.assertEqual(
            {name_entity(i, FROZEN).class_name for i in pair},
            {name_entity("Xml.render", FROZEN).class_name},
        )

    def test_a_swapped_pairing_is_not_a_bijection(self) -> None:
        """Identity → name is a function; crossing two names is a defect."""
        m = build_manifest(("C1Prim.addPrim", "C2Data.size"), FROZEN)
        a, b = m.entries
        crossed = Manifest(m.profile, (
            LinkEntry(a.identity, b.name, a.shard, a.profile),
            LinkEntry(b.identity, a.name, b.shard, b.profile),
        ))
        r = check(("C1Prim.addPrim", "C2Data.size"), crossed, FROZEN)
        self.assertTrue(r.errors, "crossed pairing was accepted")
        self.assertEqual(
            check(("C1Prim.addPrim", "C2Data.size"), m, FROZEN).errors, [],
        )


class ProfileMismatchTests(unittest.TestCase):
    """every entry's digest equals the frozen profile — BOTH directions."""

    def test_entry_digest_not_equal_to_frozen_is_profile(self) -> None:
        """Control: rewrite one entry's profile field, keep the name."""
        m = build_manifest(BUNDLE, FROZEN)
        planted = []
        for e in m.entries:
            if e.identity == "C1Prim.addPrim":
                planted.append(LinkEntry(e.identity, e.name, e.shard, OTHER))
            else:
                planted.append(e)
        r = check(BUNDLE, Manifest(m.profile, tuple(planted)), FROZEN)
        self.assertIn("profile", _rules(r))
        self.assertTrue(
            any("C1Prim.addPrim" in e.message for e in r.errors),
            [e.message for e in r.errors],
        )
        self.assertEqual(check(BUNDLE, m, FROZEN).errors, [])

    def test_name_minted_under_another_profile_is_profile(self) -> None:
        """The other direction: the field matches, the name does not."""
        m = build_manifest(BUNDLE, FROZEN)
        foreign = name_entity("C1Prim.addPrim", OTHER, 0).qualified
        planted = []
        for e in m.entries:
            if e.identity == "C1Prim.addPrim":
                planted.append(LinkEntry(e.identity, foreign, e.shard, FROZEN))
            else:
                planted.append(e)
        r = check(BUNDLE, Manifest(m.profile, tuple(planted)), FROZEN)
        self.assertIn("profile", _rules(r))
        self.assertTrue(
            any("C1Prim.addPrim" in e.message and "frozen profile" in e.message
                for e in r.errors),
            [e.message for e in r.errors],
        )

    def test_header_digest_not_equal_to_frozen_is_profile(self) -> None:
        m = build_manifest(BUNDLE, FROZEN)
        r = check(BUNDLE, Manifest(OTHER, m.entries), FROZEN)
        self.assertIn("profile", _rules(r))
        self.assertTrue(any("header profile" in e.message for e in r.errors))


class ManifestSurfaceTests(unittest.TestCase):
    def test_diagnostics_name_the_haskell_identity(self) -> None:
        m = build_manifest(BUNDLE, FROZEN)
        dropped = Manifest(
            profile=m.profile,
            entries=tuple(e for e in m.entries if e.identity != "C2Data.size"),
        )
        r = check(BUNDLE, dropped, FROZEN)
        self.assertTrue(r.errors)
        for e in r.errors:
            self.assertNotIn("/", e.message)
            self.assertNotIn("\\", e.message)

    def test_leaky_token_in_a_manifest_line_is_refused(self) -> None:
        text = write_manifest(build_manifest(BUNDLE, FROZEN))
        planted = text.replace("C2Data.size", "C2Data.size\t/tmp/leak", 1)
        with self.assertRaises(Refusal):
            parse_manifest(planted)


if __name__ == "__main__":
    unittest.main()
