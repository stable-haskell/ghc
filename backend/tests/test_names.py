#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""The mapping is total, injective and reversible on admitted identities."""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))

from naming.names import Refusal, name_entity, parse_qualified  # noqa: E402

FROZEN = "ab" * 32
OTHER = "cd" * 32

#: Corpus-shaped, plus the occ characters the encoding must not collapse.
SAMPLE = (
    "C1Prim.addPrim",
    "C2Data.size",
    "C2Data.Cons",
    "C5Unar.swapTup",
    "C1Prim.foldr'",
    "C1Prim.$tc",
    "C1Prim.$tc'One1",
    "C1Prim.$d",
    "C1Prim.$p",
    "C1Prim.$s",
    "C1Prim.a$b'c",
)


class NameMappingTests(unittest.TestCase):
    def test_every_admitted_identity_maps(self) -> None:
        for ident in SAMPLE:
            with self.subTest(ident=ident):
                named = name_entity(ident, FROZEN, 0)
                self.assertEqual(named.identity, ident)
                self.assertTrue(named.qualified.startswith("ghcjvm.p" + FROZEN))

    def test_a_non_identity_is_refused_not_hashed(self) -> None:
        """Total on the admitted set; no 'unnameable' fallback."""
        for ident in ("", "no-dot", "Data.List.head", "1Bad.x", "C1Prim.123"):
            with self.subTest(ident=ident):
                with self.assertRaises(Refusal):
                    name_entity(ident, FROZEN)

    def test_a_non_digest_profile_is_refused(self) -> None:
        with self.assertRaises(Refusal):
            name_entity("C1Prim.addPrim", "not-a-digest")
        with self.assertRaises(Refusal):
            name_entity("C1Prim.addPrim", "AB" * 32)  # uppercase

    def test_roundtrip_recovers_identity_profile_and_shard(self) -> None:
        for ident in SAMPLE:
            for shard in (0, 1, 10):
                with self.subTest(ident=ident, shard=shard):
                    named = name_entity(ident, FROZEN, shard)
                    back = parse_qualified(named.qualified)
                    self.assertEqual(back.identity, ident)
                    self.assertEqual(back.profile, FROZEN)
                    self.assertEqual(back.shard, shard)

    def test_distinct_identities_never_share_a_name(self) -> None:
        names = [name_entity(i, FROZEN).qualified for i in SAMPLE]
        self.assertEqual(len(names), len(set(names)), names)

    def test_the_profile_is_part_of_the_name(self) -> None:
        a = name_entity("C1Prim.addPrim", FROZEN).qualified
        b = name_entity("C1Prim.addPrim", OTHER).qualified
        self.assertNotEqual(a, b)
        self.assertEqual(parse_qualified(a).profile, FROZEN)
        self.assertEqual(parse_qualified(b).profile, OTHER)

    def test_presentation_order_is_not_an_input(self) -> None:
        """AC2: the same identities name the same, whatever the call order."""
        forward = tuple(name_entity(i, FROZEN).qualified for i in SAMPLE)
        reverse = tuple(name_entity(i, FROZEN).qualified for i in SAMPLE[::-1])
        self.assertEqual(sorted(forward), sorted(reverse))
        self.assertEqual(forward, tuple(name_entity(i, FROZEN).qualified for i in SAMPLE))

    def test_names_carry_none_of_LEAKYs_six_arms(self) -> None:
        named = name_entity("C1Prim.addPrim", FROZEN)
        text = named.qualified
        self.assertNotIn("/", text)
        self.assertNotIn("\\", text)
        self.assertNotIn("pid=", text)
        self.assertNotIn("pid:", text)
        self.assertNotIn("hostname=", text)
        self.assertNotRegex(text, r"\d{4}-\d{2}-\d{2}T")

    def test_there_is_no_hash_on_collision_path(self) -> None:
        """A collision is a bug. hashlib is not part of this mapping."""
        import naming.names as names_mod
        src = Path(names_mod.__file__).read_text(encoding="utf-8")
        self.assertNotIn("import hashlib", src)
        self.assertNotIn("sha256", src)
        self.assertIn("no hash-on-collision fallback", src)

    def test_a_negative_shard_is_refused(self) -> None:
        with self.assertRaises(Refusal):
            name_entity("C1Prim.addPrim", FROZEN, -1)

    def test_leading_zero_shard_in_a_name_is_refused(self) -> None:
        good = name_entity("C1Prim.addPrim", FROZEN, 0)
        planted = good.qualified.replace("$s0", "$s00")
        with self.assertRaises(Refusal):
            parse_qualified(planted)

    def test_unicode_shard_digits_are_refused(self) -> None:
        """R17: Arabic-Indic / fullwidth / superscript are not canonical shards."""
        good = name_entity("C1Prim.addPrim", FROZEN, 0)
        for spelling in ("٠", "０", "²", "٠٠"):
            planted = good.qualified[:-1] + spelling
            with self.subTest(spelling=spelling):
                with self.assertRaises(Refusal):
                    parse_qualified(planted)


if __name__ == "__main__":
    unittest.main()
