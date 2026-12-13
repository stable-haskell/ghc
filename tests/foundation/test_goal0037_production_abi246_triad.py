#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 abi246: Fiber fault/popR/pushR in productionRtsMembers.

Regression: charge220 (cold223chg.out) emitted canonical refs
  ('ghcjvm/rts/Fiber','fault','(Ljava/lang/String;)I'),
  ('ghcjvm/rts/Fiber','popR','()Ljava/lang/Object;'),
  ('ghcjvm/rts/Fiber','pushR','(Ljava/lang/Object;)V')
outside productionRtsMembers, so the closed member verifier refused them.
Positive (+): each triple is re-derived from both the Java RTS signature
(Fiber.java) and the production Lower emission and matches the table.
Negative (-): wrong owners and mutated descriptors for these names are
absent from the closed allowlist, and the member verifier stays closed.
Source-only: no compiler, JVM, or guest execution.
"""
from __future__ import annotations
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ABI = ROOT / "native-hs/mstg/JvmRtsAbi.hs"
LOWER = ROOT / "native-hs/mstg/JvmProductionLower.hs"
FIBER_JAVA = ROOT / "jvm/rts/src/ghcjvm/rts/Fiber.java"
OWNER = "ghcjvm/rts/Fiber"
# Exact triples named by the charge220 regression (cold223chg.out).
EXPECTED = {
    (OWNER, "fault", "(Ljava/lang/String;)I"),
    (OWNER, "popR", "()Ljava/lang/Object;"),
    (OWNER, "pushR", "(Ljava/lang/Object;)V"),
}
JAVA_TYPE = {
    "void": "V", "int": "I", "long": "J", "boolean": "Z",
    "String": "Ljava/lang/String;", "Object": "Ljava/lang/Object;",
}


def abi_members() -> list[tuple[str, str, str]]:
    src = ABI.read_text(encoding="utf-8")
    body = src.split("productionRtsMembers ::", 1)[1]
    body = body.split("productionMemberMap ::", 1)[0]
    return re.findall(r'\("([^"]+)",\s*"([^"]+)",\s*"([^"]+)"\)', body)


def java_descriptor(name: str) -> str:
    """Descriptor derived from the public Fiber.java signature of name."""
    src = FIBER_JAVA.read_text(encoding="utf-8")
    m = re.search(rf"public (\w+) {name}\(([^)]*)\)", src)
    assert m is not None, f"Fiber.java: no public signature for {name}"
    ret, params = m.group(1), m.group(2).strip()
    args = ""
    if params:
        for p in params.split(","):
            typ, var = p.strip().split()
            assert var, name
            args += JAVA_TYPE[typ]
    return f"({args}){JAVA_TYPE[ret]}"


def lower_descriptors(name: str) -> set[str]:
    src = LOWER.read_text(encoding="utf-8")
    found = set(re.findall(
        rf'CInvokeVirtual "ghcjvm/rts/Fiber" "{name}"\s*"([^"]+)"', src))
    found |= set(re.findall(
        rf'methodRef \w+ "ghcjvm/rts/Fiber" "{name}"\s*\n\s*"([^"]+)"', src))
    return found


class Abi246TriadTest(unittest.TestCase):
    def test_regression_fiber_refs_in_production_members(self):
        rows = abi_members()
        self.assertTrue(EXPECTED <= set(rows),
                        f"productionRtsMembers lacks {sorted(EXPECTED - set(rows))}")
        for triple in EXPECTED:
            self.assertEqual(rows.count(triple), 1, triple)

    def test_positive_triples_match_java_and_lower(self):
        members = set(abi_members())
        for owner, name, desc in sorted(EXPECTED):
            with self.subTest(name=name):
                self.assertEqual(owner, OWNER)
                self.assertEqual(java_descriptor(name), desc, name)
                self.assertIn(desc, lower_descriptors(name), name)
                self.assertIn((owner, name, desc), members)
        # Neighbouring Fiber rows are preserved (table not truncated).
        for kept in (
            (OWNER, "takeR", "(I)Ljava/lang/Object;"),
            (OWNER, "reserve", "(II)Z"),
            (OWNER, "pushContinuation", "(Lghcjvm/rts/Info;)V"),
        ):
            self.assertIn(kept, members)
        rows = abi_members()
        self.assertEqual(len(rows), len(set(rows)), "duplicate member rows")

    def test_negative_wrong_owner_and_descriptor_refused(self):
        members = set(abi_members())
        wrong_owner = {
            ("ghcjvm/rts/Thunk", "fault", "(Ljava/lang/String;)I"),
            ("ghcjvm/rts/Dispatcher", "popR", "()Ljava/lang/Object;"),
            ("ghcjvm/rts/Code", "pushR", "(Ljava/lang/Object;)V"),
            ("bridge/rt/Fiber", "pushR", "(Ljava/lang/Object;)V"),
        }
        wrong_desc = {
            (OWNER, "fault", "(Ljava/lang/String;)V"),
            (OWNER, "fault", "()I"),
            (OWNER, "popR", "()V"),
            (OWNER, "popR", "(I)Ljava/lang/Object;"),
            (OWNER, "pushR", "()V"),
            (OWNER, "pushR", "(Ljava/lang/String;)V"),
            (OWNER, "pushR", "(Ljava/lang/Object;)I"),
        }
        self.assertFalse(wrong_owner & members, sorted(wrong_owner & members))
        self.assertFalse(wrong_desc & members, sorted(wrong_desc & members))
        # Each name is owned by exactly the canonical Fiber owner, once.
        for name in ("fault", "popR", "pushR"):
            owners = [o for (o, n, _d) in abi_members() if n == name]
            self.assertEqual(owners, [OWNER], name)
        # Closed verifier preserved: canonical refs must match a table
        # triple exactly (one invokeDirect prefix exemption only).
        src = ABI.read_text(encoding="utf-8")
        self.assertIn("(o, n, d) `notElem` productionRtsMembers", src)
        self.assertIn("Set.member o productionOwnerSet", src)
        self.assertIn('not (hasPrefix "invokeDirect" n)', src)


if __name__ == "__main__":
    unittest.main()
