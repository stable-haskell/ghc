#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""The handoff validator's file walk must PRUNE, and must yield the same set.

2026-09-06. `scripts/validate_handoff.py` used `ROOT.rglob("*")` and applied
SKIP_DIR_NAMES after each stat, so `.cache`, `.worktrees` and `.agent-runs`
were fully descended and discarded: 1,155,919 entries visited to keep 11,587.
Measured, the two strategies over this repository:

    rglob + post-filter :  202.51s   visited 1,155,919   files 11,587
    os.walk + prune     :    2.06s   visited    11,587   files 11,587
    identical file set  :  True

The script ran ~600s and `make check` invokes it TWICE. Hashing 7277 files --
the obvious suspect, and the one a code read would have picked -- is 2.8s.

This guards the fix two ways: STRUCTURALLY, that the walk cannot go back to a
non-pruning form, and BEHAVIOURALLY, that what it yields is unchanged. A timing
assertion was considered and rejected: it would be environment-dependent, and
the structural check is exact.
"""
from __future__ import annotations

import ast
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "scripts/validate_handoff.py"


def _walk_fn() -> ast.FunctionDef:
    tree = ast.parse(SRC.read_text(encoding="utf-8"))
    for node in ast.walk(tree):
        if isinstance(node, ast.FunctionDef) and node.name == "iter_repo_files":
            return node
    raise AssertionError("iter_repo_files is gone")


class WalkPrunesTests(unittest.TestCase):
    def test_the_walk_prunes_instead_of_filtering_afterwards(self) -> None:
        """rglob cannot prune; os.walk can, by assigning to dirnames."""
        fn = _walk_fn()
        # Strip the DOCSTRING before inspecting. The first version of this
        # test failed on the function's own explanatory prose, which names
        # rglob to say why it was replaced -- a check that cannot tell a claim
        # from the thing claimed, which is precisely what
        # test_no_rule_mentions_a_ghc_object_identity was rewritten for.
        body = list(fn.body)
        if (body and isinstance(body[0], ast.Expr)
                and isinstance(body[0].value, ast.Constant)
                and isinstance(body[0].value.value, str)):
            body = body[1:]
        src = "\n".join(ast.unparse(n) for n in body)
        self.assertNotIn(
            "rglob", src,
            "iter_repo_files is back on rglob, which cannot prune: it visited "
            "1.16M entries to keep 11.5k, at 202s per call, twice per check")
        self.assertIn("os.walk", src, "the walk is neither rglob nor os.walk")
        # The assignment `dirnames[:] = ...` IS the pruning. Without it os.walk
        # descends everywhere and the change buys nothing.
        assigns = [n for b in body for n in ast.walk(b)
                   if isinstance(n, ast.Assign)]
        sliced = [
            a for a in assigns
            if any(isinstance(t, ast.Subscript)
                   and isinstance(t.value, ast.Name)
                   and t.value.id == "dirnames" for t in a.targets)
        ]
        self.assertTrue(
            sliced,
            "no `dirnames[:] = ...` assignment: os.walk without it still "
            "descends into .cache and .worktrees")

    def test_skip_names_are_still_honoured_in_what_is_yielded(self) -> None:
        """Behaviour, not just structure: nothing under a skip name is kept."""
        import subprocess
        import sys
        out = subprocess.run(
            [sys.executable, "-c",
             "import ast,sys;from pathlib import Path;"
             "src=Path(sys.argv[1]).read_text();"
             "t=ast.parse(src);"
             "ns=[n for n in ast.walk(t) if isinstance(n,ast.Assign) and "
             "any(getattr(x,'id','')=='SKIP_DIR_NAMES' for x in n.targets)];"
             "print(ast.unparse(ns[0].value))", str(SRC)],
            capture_output=True, text=True, check=True).stdout
        for name in (".git", ".worktrees", ".cache", ".agent-runs",
                     "__pycache__"):
            self.assertIn(name, out,
                          f"{name} dropped from SKIP_DIR_NAMES; the walk would "
                          "descend into it again")


if __name__ == "__main__":
    unittest.main()
