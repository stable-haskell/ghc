#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 linkfix245: ghc-jvm-link fixture migration triad.

Regression: the three positive fixtures in
native-hs/driver/fixtures-link-metadata/ still carried envelope
"version":2 while production LinkMetadata.linkVersion is 3 and
decodeManifest rejects any other version, so the LinkMetadataCheck
file legs refused every fixture. The embedded copies in
LinkMetadataCheck.hs were already migrated to v3, proving these are
mechanical local inputs, not a frozen oracle (no checksum/manifest
pin references them in-tree).

Positive (+): all three fixtures parse canonically, carry the
production format/version/RTS ABI read live from LinkMetadata.hs,
round-trip byte-exactly under canonical re-encoding, keep their
identity shapes (Main root id module=:Main name=main, Ord ord=0,
Parent parent=Const),
and Main byte-equals the embedded fixtureBytes copy.
Negative (-): the exact pre-fix v2 bytes, a future v4, wrong format,
wrong RTS ABI, truncated and non-canonical mutants are refused by
the same envelope+canonical gate decodeManifest applies.
"""
from __future__ import annotations

import json
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIX = ROOT / "native-hs/driver/fixtures-link-metadata"
PROD = ROOT / "native-hs/driver/LinkMetadata.hs"
CHECK = ROOT / "native-hs/driver/LinkMetadataCheck.hs"
NAMES = ("Main.link.json", "Ord.link.json", "Parent.link.json")


def prod_const(name):
    body = PROD.read_text(encoding="utf-8")
    hit = re.search(rf"{name}(?: :: [^\n]*)?\n{name} = (?P<v>[^\n]+)", body)
    assert hit, name
    return hit.group("v").strip().strip('"')


def canonical(doc):
    return json.dumps(doc, sort_keys=True, separators=(",", ":"),
                      ensure_ascii=False).encode("utf-8")


def refused(raw):
    """Mirror decodeManifest's envelope gate plus canonical framing."""
    try:
        doc = json.loads(raw.decode("utf-8"))
    except Exception:
        return True
    if canonical(doc) != raw:
        return True
    return not (doc.get("format") == prod_const("linkFormat")
                and doc.get("version") == int(prod_const("linkVersion"))
                and doc.get("rts_abi") == prod_const("rtsAbi"))


def embedded_main():
    body = CHECK.read_text(encoding="utf-8")
    block = re.search(r"fixtureBytes.*?=\n(.*?)\n\n", body, re.S).group(1)
    parts = re.findall(r'"((?:[^"\\]|\\.)*)"', block)
    return "".join(p.replace('\\"', '"').replace("\\\\", "\\")
                   for p in parts).encode("utf-8")


class LinkFix245TriadTest(unittest.TestCase):
    def raw(self, name):
        return (FIX / name).read_bytes()

    def test_regression_fixtures_carry_production_version(self):
        version = int(prod_const("linkVersion"))
        self.assertEqual(version, 3)
        for name in NAMES:
            doc = json.loads(self.raw(name))
            self.assertEqual(doc["version"], version, name)
            self.assertEqual(doc["format"], prod_const("linkFormat"), name)
            self.assertEqual(doc["rts_abi"], prod_const("rtsAbi"), name)

    def test_positive_canonical_roundtrip_and_shapes(self):
        for name in NAMES:
            raw = self.raw(name)
            self.assertFalse(refused(raw), name)
            self.assertEqual(canonical(json.loads(raw)), raw, name)
        main = json.loads(self.raw("Main.link.json"))
        ids = [b["id"] for b in main["bindings"]]
        # Root-main identity: ":Main" is id.module and "main" is id.name
        # of the first binding; the top-level module is bare "Main" and
        # no id.name (main/leaf/static/dead) is ever ":Main".
        self.assertEqual(ids[0], {"entity": "binding", "module": ":Main",
                                  "name": "main", "ns": "v", "unit": "main"})
        self.assertEqual([i["name"] for i in ids],
                         ["main", "leaf", "static", "dead"])
        self.assertNotIn(":Main", [i["name"] for i in ids])
        self.assertEqual([i["module"] for i in ids],
                         [":Main", "Main", "Main", "Main"])
        self.assertEqual(main["module"], "Main")
        ord_doc = json.loads(self.raw("Ord.link.json"))
        self.assertEqual(ord_doc["bindings"][0]["id"]["ord"], 0)
        self.assertEqual(ord_doc["bindings"][0]["id"]["name"], "lvl12")
        parent = json.loads(self.raw("Parent.link.json"))
        pid = parent["bindings"][0]["id"]
        self.assertEqual(pid["parent"], "Const")
        self.assertEqual(pid["name"], "getConst")
        self.assertEqual(parent["bindings"][0]["refs"][0]["parent"], "Const")

    def test_positive_main_matches_embedded_copy(self):
        self.assertEqual(self.raw("Main.link.json"), embedded_main())

    def test_negative_adversarial_mutants_refused(self):
        raw = self.raw("Main.link.json")
        stale = raw.replace(b'"version":3', b'"version":2')
        self.assertNotEqual(stale, raw)
        mutants = [
            stale,                                            # exact pre-fix v2
            raw.replace(b'"version":3', b'"version":4'),      # future version
            raw.replace(b'"ghc-jvm-link"', b'"ghc-jvm-linkx"'),
            raw.replace(b'"ghc-jvm-rts-0.4-draft"', b'"ghc-jvm-rts-0.0"'),
            raw[:-1],                                         # truncated
            b" " + raw,                                       # non-canonical
            raw.replace(b'"version":3', b'"version":"3"'),    # wrong type
        ]
        for mutant in mutants:
            self.assertTrue(refused(mutant), mutant[:60])
        for name in NAMES:  # v2 form of every fixture is refused too
            self.assertTrue(refused(
                self.raw(name).replace(b'"version":3', b'"version":2')), name)

    def test_provenance_records_migration(self):
        text = (FIX / "PROVENANCE.txt").read_text(encoding="utf-8")
        self.assertIn("migrated 2 -> 3", text)


if __name__ == "__main__":
    unittest.main()
