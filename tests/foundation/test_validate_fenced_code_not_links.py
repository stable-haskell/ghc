#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fenced code must not count as markdown handoff links.

Gate tip 242b8f08: validate failed on a W0.6 delta REVIEW because a Python
regex sample inside a fenced block matched the link scanner as target
``[^'\\"]+``.
"""
from __future__ import annotations

import ast
import re
import types
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
VALIDATE = ROOT / "scripts" / "validate_handoff.py"
LINK_RE = re.compile(r"\[[^\]]*\]\(([^)]+)\)")


def _load_without_fenced_code():
    tree = ast.parse(VALIDATE.read_text(encoding="utf-8"))
    fn = next(
        n
        for n in tree.body
        if isinstance(n, ast.FunctionDef) and n.name == "_without_fenced_code"
    )
    mod = types.ModuleType("vh")
    exec(compile(ast.Module(body=[fn], type_ignores=[]), "vh", "exec"), mod.__dict__)
    return mod._without_fenced_code


class FencedCodeNotALinkTests(unittest.TestCase):
    def test_regex_sample_inside_fence_is_ignored(self) -> None:
        strip = _load_without_fenced_code()
        # Same shape as the W0.6 delta REVIEW sample that tripped validate.
        sample = (
            "TEST_NAME_RE = re.compile(r\"\"\"test\\s*\\(\\s*['\\\"]([^'\\\"]+)['\\\"]\"\"\")\n"
        )
        text = (
            "# Sample\n\n"
            "See [goal](goals/0001-x.md).\n\n"
            "```python\n"
            + sample
            + "```\n"
        )
        cleaned = strip(text)
        targets = LINK_RE.findall(cleaned)
        self.assertNotIn("[^'\"]+", targets)
        self.assertEqual(targets, ["goals/0001-x.md"])

    def test_link_outside_fence_still_scanned(self) -> None:
        strip = _load_without_fenced_code()
        text = "See [missing](no-such-file.md).\n"
        self.assertEqual(LINK_RE.findall(strip(text)), ["no-such-file.md"])


if __name__ == "__main__":
    unittest.main()
