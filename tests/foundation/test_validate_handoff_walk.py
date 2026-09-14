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
        """Membership, on a SYNTHETIC tree, so the result is the same anywhere.

        AC10 round 9, H2. My previous version asserted `100 < yielded <
        100_000` against THIS repository, and that band only separates pruned
        from unpruned because this working tree happens to carry .cache and
        .worktrees with a million entries. Measured by the reviewer on a clean
        clone, removing the prune entirely moves the yield from 7311 to 7317 --
        six files -- so the guard could not fire there at all, and a PARTIAL
        prune (three skip names still descended) passed even here. The
        docstring even cited `seen=928409` as justification: a machine-local
        number offered as evidence for a general claim. Third recurrence of
        "reports a property it did not measure", in the test written to fix
        exactly that.

        The walk honours VALIDATE_HANDOFF_ROOT, so this builds a tree whose
        answer is known by construction: three files to keep, sixty-five under
        skip names. Pruned yields exactly three. Unpruned, or partially
        pruned, yields more -- on any machine, including a bare clone.
        """
        import os
        import re
        import subprocess
        import sys
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            (root / "keep").mkdir()
            for i in range(3):
                (root / "keep" / f"f{i}.txt").write_text("x\n")
            for skip, n in ((".cache/deep", 40), (".worktrees/w1", 25)):
                d = root / skip
                d.mkdir(parents=True)
                for i in range(n):
                    (d / f"s{i}.txt").write_text("y\n")
            env = dict(os.environ, VALIDATE_HANDOFF_TIMING="1",
                       VALIDATE_HANDOFF_ROOT=str(root),
                       PYTHONDONTWRITEBYTECODE="1")
            r = subprocess.run([sys.executable, str(SRC)], cwd=str(ROOT),
                               capture_output=True, text=True, env=env)
            m = re.search(r"iter_repo_files-walk:.*?yielded=(\d+)",
                          r.stdout + r.stderr)
            self.assertIsNotNone(
                m, "the walk no longer reports its yield; this test measures "
                   f"nothing without it:\n{(r.stdout + r.stderr)[-400:]}")
            self.assertEqual(
                int(m.group(1)), 3,
                f"the walk yielded {m.group(1)} of 68 files in a tree with 3 "
                "outside skip names: it is descending into .cache or "
                ".worktrees")

    def test_an_agent_tool_worktree_is_not_walked(self) -> None:
        """Regression, 2026-09-14, periodic review at c6d5c74d. An isolated
        agent's worktree lives at `.claude/worktrees/<id>/`, inside the
        repository directory and ignored by git. `make validate` walked it and
        failed on that agent's deliberately invalid negative fixture
        (`jstg2/fixtures/V1.1.neg.byte-order-mark.json`), so the gate depended
        on another session's untracked files. Same synthetic-tree method as
        the test above.
        """
        import os
        import re
        import subprocess
        import sys
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            (root / "keep").mkdir()
            for i in range(3):
                (root / "keep" / f"f{i}.txt").write_text("x\n")
            agent = root / ".claude" / "worktrees" / "agent-x" / "fixtures"
            agent.mkdir(parents=True)
            for i in range(7):
                (agent / f"neg{i}.json").write_bytes(b"\xef\xbb\xbf{}")
            env = dict(os.environ, VALIDATE_HANDOFF_TIMING="1",
                       VALIDATE_HANDOFF_ROOT=str(root),
                       PYTHONDONTWRITEBYTECODE="1")
            r = subprocess.run([sys.executable, str(SRC)], cwd=str(ROOT),
                               capture_output=True, text=True, env=env)
            m = re.search(r"iter_repo_files-walk:.*?yielded=(\d+)",
                          r.stdout + r.stderr)
            self.assertIsNotNone(
                m, f"the walk no longer reports its yield:\n{(r.stdout + r.stderr)[-400:]}")
            self.assertEqual(
                int(m.group(1)), 3,
                f"the walk yielded {m.group(1)} of 10 files in a tree with 3 "
                "outside .claude: it is descending into an agent worktree")


class HandoffPathSetTests(unittest.TestCase):
    """Periodic review 928, M6. The two branches of iter_handoff_paths
    must agree on tracked files. The walk tests above only compare rglob
    to os.walk inside iter_repo_files; they never look at the git branch.
    """

    def test_the_fallback_does_not_report_tracked_files_as_absent(self) -> None:
        """`GIT_DIR` pointing nowhere forces the filesystem branch.

        That is the `git archive` case: the files are on disk, git is
        not. Before the repair this failed with six 'absent' agent-scratch
        paths that were sitting in the tree.
        """
        import os
        import subprocess
        import sys
        env = dict(os.environ)
        env["GIT_DIR"] = "/no-such-git"
        env["PYTHONDONTWRITEBYTECODE"] = "1"
        env.pop("VALIDATE_HANDOFF_ROOT", None)
        r = subprocess.run(
            [sys.executable, str(SRC)], cwd=str(ROOT),
            capture_output=True, text=True, env=env)
        err = r.stderr + r.stdout
        absent = [ln for ln in err.splitlines()
                  if "absent file agent-scratch/" in ln]
        self.assertEqual(
            absent, [],
            "the fallback still treats tracked agent-scratch files as "
            f"absent:\n" + "\n".join(absent))
        # Bound: a dirty tree with untracked files outside skip dirs
        # (H8's sentinel/build, for example) can still fail the fallback
        # with "manifest missing file". A git-archive extraction has no
        # such files; this test does not require rc=0.
