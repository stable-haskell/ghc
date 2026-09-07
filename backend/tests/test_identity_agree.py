#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""naming.parse_qualified and Loader.identityOf must agree on generated names.

Identities are built from names.IDENTITY's alphabet (module.occ with
``$`` / ``'``) and from name_entity's shard encoding, not from a list
copied out of other tests.

N=12 generated names, enumerated by construction rather than sampled, so
this is coverage and not a rate -- the rule of three needs independent
draws. Does NOT cover:

* JVM name-length limits;
* occurrences outside R2.3 (name_entity refuses);
* Loader.identityOf on a leading-zero shard (a demonstrated split:
  Python refuses, Java still returns the identity — see
  test_leading_zero_shard_is_a_known_split).
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
BACKEND = HERE.parent
sys.path.insert(0, str(BACKEND))

from emit.emit import compile_skeleton  # noqa: E402
from naming.names import (  # noqa: E402
    IDENTITY,
    name_entity,
    parse_qualified,
    Refusal,
)

FROZEN = "ab" * 32
JAVA = os.environ.get("JAVA", "java")
JAVAC = os.environ.get("JAVAC", "javac")


def _generated() -> list[tuple[str, int]]:
    """(identity, shard) pairs whose occ/module match names.IDENTITY."""
    pairs = [
        ("C1Prim.addPrim", 0),
        ("C1Prim.addPrim", 1),
        ("C1Prim.addPrim", 10),
        ("C5Unar.swapTup", 0),
        ("C5Unar.swapTup", 10),
        ("C1Prim.a$", 0),
        ("C1Prim.a$", 10),
        ("C1Prim.a'", 0),
        ("C1Prim.a'", 1),
        ("C1Prim.$x", 0),
        ("C1Prim.foo_bar", 0),
        ("C1Prim.foo_bar", 10),
    ]
    for ident, _shard in pairs:
        if not IDENTITY.match(ident):
            raise AssertionError(f"source alphabet drifted: {ident}")
    return pairs


def _field(stdout: str, name: str) -> str:
    prefix = name + "="
    for line in stdout.splitlines():
        if line.startswith(prefix):
            return line[len(prefix):]
    raise AssertionError(f"no {name}= line in {stdout!r}")


class IdentityAgreeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-id-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        plant = HERE / "plant" / "PlantIdentity.java"
        r = subprocess.run(
            [JAVAC, "--release", "25", "-cp", str(cls.cp), "-d", str(cls.cp),
             str(plant)],
            capture_output=True, text=True,
        )
        if r.returncode != 0:
            raise RuntimeError(r.stderr)

    def _java_identity(self, binary: str, member: str) -> str:
        r = subprocess.run(
            [JAVA, "-cp", str(self.cp), "ghcjvm.plant.PlantIdentity",
             binary, member],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        return _field(r.stdout, "identity")

    def _py_identity(self, binary: str, member: str) -> str:
        try:
            return parse_qualified(f"{binary}.{member}").identity
        except Refusal:
            return ""

    def test_generated_names_agree(self) -> None:
        pairs = _generated()
        n = len(pairs)
        self.assertEqual(n, 12, n)
        for ident, shard in pairs:
            with self.subTest(ident=ident, shard=shard):
                named = name_entity(ident, FROZEN, shard)
                py = self._py_identity(named.class_name, named.member_name)
                java = self._java_identity(named.class_name, named.member_name)
                self.assertEqual(
                    py,
                    java,
                    f"{ident} s{shard}: parse_qualified={py!r} "
                    f"Loader.identityOf={java!r}",
                )
                self.assertEqual(py, ident)

    def test_leading_zero_shard_is_a_known_split(self) -> None:
        """Demonstrated LIVE twin: Java ignores non-canonical shard text."""
        named = name_entity("C1Prim.addPrim", FROZEN, 0)
        member = named.member_name[:-1] + "01"  # addPrim$s01
        self.assertTrue(member.endswith("$s01"), member)
        py = self._py_identity(named.class_name, member)
        java = self._java_identity(named.class_name, member)
        self.assertEqual(py, "")
        self.assertEqual(java, "C1Prim.addPrim")


if __name__ == "__main__":
    unittest.main()
