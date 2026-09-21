#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Every Java test class under jvm/*/test is named by some Makefile gate.

I3-5 repeated I2-1: `make jvm` compiles `jvm/*/test`, and a class with
`main` or `@Test` that no gate names stays green forever. A class counts as
named when its simple name appears in the Makefile or in a file under a
directory a Makefile `unittest discover -s` recipe scans, or in a module a
Makefile `unittest` recipe names.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MAKEFILE = ROOT / "Makefile"
DISCOVER = re.compile(r"unittest discover -s (\S+)")
MODULE = re.compile(r"unittest ((?:tests\.\S+\s*)+)")
ENTRY = re.compile(r"public static void main\s*\(|@Test\b")


def gated_text(makefile: str) -> str:
    parts = [makefile]
    for rel in DISCOVER.findall(makefile):
        base = ROOT / rel
        if not base.is_dir():
            continue
        for p in sorted(base.rglob("*")):
            if p.is_file() and p.suffix in {".py", ".java", ".hs"}:
                parts.append(p.read_text(encoding="utf-8", errors="replace"))
    for blob in MODULE.findall(makefile):
        for mod in blob.split():
            rel = Path(*mod.split(".")).with_suffix(".py")
            path = ROOT / rel
            if path.is_file():
                parts.append(path.read_text(encoding="utf-8", errors="replace"))
    return "\n".join(parts)


class JavaTestClassesAreGated(unittest.TestCase):
    def test_every_jvm_test_entry_is_named_by_a_makefile_target(self) -> None:
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("discover -s tests/goal0000", makefile)
        text = gated_text(makefile)
        missing = []
        roots = sorted(p for p in (ROOT / "jvm").glob("*/test") if p.is_dir())
        self.assertTrue(roots, "jvm/*/test disappeared; this check would pass having scanned nothing")
        seen = 0
        for root in roots:
            for java in sorted(root.rglob("*.java")):
                src = java.read_text(encoding="utf-8", errors="replace")
                if not ENTRY.search(src):
                    continue
                seen += 1
                name = java.stem
                if name not in text and name not in makefile:
                    missing.append(str(java.relative_to(ROOT)))
        self.assertGreater(seen, 0, "no Java test entries found")
        self.assertEqual(missing, [], "compiled test classes no gate runs:\n" + "\n".join(missing))


if __name__ == "__main__":
    unittest.main()
