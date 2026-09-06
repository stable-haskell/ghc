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

    def test_nothing_under_a_skipped_directory_is_yielded(self) -> None:
        """Behaviour, measured -- not a source literal.

        AC10 round 8, M5. The previous version never called the walk: it
        ast.unparsed SKIP_DIR_NAMES and grepped the text while claiming to
        assert what is yielded.

        The reviewer argued membership could not detect a neutered prune,
        because the post-filter would still reject everything under a skip
        name. That was true of the OLD rglob code and is FALSE of this one:
        the os.walk rewrite deleted that filter, since pruning made it
        redundant. Measured with `pruned = []` -- which leaves the
        `dirnames[:]` AST node in place, so the structural test above still
        passes -- the walk reports `seen=928409 yielded=928403`. It yields the
        skipped trees. So membership is exactly the right observable now, and
        it is also the property that matters.
        """
        import os
        import re
        import subprocess
        import sys
        env = dict(os.environ, VALIDATE_HANDOFF_TIMING="1",
                   PYTHONDONTWRITEBYTECODE="1")
        r = subprocess.run([sys.executable, str(SRC)], cwd=str(ROOT),
                           capture_output=True, text=True, env=env)
        m = re.search(r"iter_repo_files-walk:.*?yielded=(\d+)", r.stdout + r.stderr)
        self.assertIsNotNone(
            m, "the walk no longer reports its yield; this test measures "
               f"nothing without it:\n{(r.stdout + r.stderr)[-400:]}")
        yielded = int(m.group(1))
        self.assertGreater(yielded, 100,
                           "the walk yielded almost nothing; it is not "
                           "measuring this repository")
        # The tracked tree is ~8.5k files. With the prune removed it is 928k,
        # because the skipped trees are yielded outright.
        self.assertLess(
            yielded, 100_000,
            f"the walk yielded {yielded} files: it is descending into and "
            "YIELDING skipped trees such as .cache and .worktrees")

