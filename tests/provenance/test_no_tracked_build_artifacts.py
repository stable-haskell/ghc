#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""No build-artifact class may be tracked in the git index.

AGENTS.md's protected-paths rule: "Never commit secrets, auth caches, model
session state, raw private data, uncontrolled logs, build products, native
signing materials, or worktrees." (AGENTS.md, "Protected paths and hazards"
section). Python bytecode, editor swap files, `.DS_Store`, and Nix
`result`/`result-*` output symlinks are all build products under that rule.

213 `tests/provenance/__pycache__/*.pyc` files were committed by
`git add tests/provenance/` on 2026-09-02 (commit 28bef78) because
`.gitignore` carried no `__pycache__`/`*.pyc` rule; 18 had leaked in
earlier by the same route. `make check` and `make ready` both passed with
them tracked -- nothing inspected the git INDEX for artifact classes, only
`.gitignore` keeps a wildcard `git add -A`/`git add .` from picking new ones
up, and it does nothing at all against an explicit
`git add path/to/build/artifact`. The commit was found only by adversarial
review; commit 3810db9 swept the files out of the index (left on disk) and
added the `.gitignore` rule, but added no gate, so the next artifact class
committed the same way would pass every existing check silently.

This test is that gate. It reads `git ls-files` directly (the index, not
the working tree, and not `.gitignore`), so it fires regardless of how a
future artifact class got tracked -- a stale `.gitignore`, an explicit
`git add`, or a `git add -f`.

Legitimate exception: `oracle/0001/evidence/` packages preserve some
`*.hi`/`*.o` compiler-probe fixtures on purpose (compared byte-for-byte
across runs as evidence, not incidental build residue), so the `.hi`/`.o`
rule excludes that subtree only.
"""
from __future__ import annotations

import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

EVIDENCE_PREFIX = "oracle/0001/evidence/"

# git ls-files -s mode for a tracked symlink.
SYMLINK_MODE = "120000"


def _tracked_entries() -> list[tuple[str, str]]:
    """[(git mode, repo-relative path)] for every tracked file, incl. symlinks."""
    proc = subprocess.run(
        ["git", "ls-files", "-s"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        check=True,
    )
    entries: list[tuple[str, str]] = []
    for line in proc.stdout.splitlines():
        if not line:
            continue
        meta, _, path = line.partition("\t")
        mode = meta.split(" ", 1)[0]
        entries.append((mode, path))
    return entries


def _paths(entries: list[tuple[str, str]]) -> list[str]:
    return [path for _mode, path in entries]


def _basename(rel: str) -> str:
    return rel.rsplit("/", 1)[-1]


def _parts(rel: str) -> list[str]:
    return rel.split("/")


def _format(offenders: list[str]) -> str:
    return "\n  " + "\n  ".join(offenders)


class NoTrackedBuildArtifactsTests(unittest.TestCase):
    """Each test classifies one artifact family and fails with the full
    list of offending paths (not a bare count) per AGENTS.md rule 2 (git
    hygiene) and the "build products" clause of the protected-paths rule.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.entries = _tracked_entries()
        cls.paths = _paths(cls.entries)
        if len(cls.paths) <= 100:
            raise AssertionError(
                "suspiciously few tracked files "
                f"({len(cls.paths)}); git ls-files broken?"
            )

    def test_no_python_bytecode(self) -> None:
        offenders = sorted(
            p for p in self.paths if p.endswith(".pyc") or p.endswith(".pyo")
        )
        self.assertEqual(
            offenders,
            [],
            "Tracked Python bytecode (*.pyc/*.pyo) -- a build product of "
            "whichever interpreter last ran, per AGENTS.md's 'Never commit "
            "... build products' rule:" + _format(offenders),
        )

    def test_no_pycache_directories(self) -> None:
        offenders = sorted(p for p in self.paths if "__pycache__" in _parts(p))
        self.assertEqual(
            offenders,
            [],
            "Tracked __pycache__/ contents -- the exact class of 213 files "
            "swept out in commit 3810db9; see .gitignore's __pycache__ rule "
            "and AGENTS.md's 'Never commit ... build products' rule:"
            + _format(offenders),
        )

    def test_no_ds_store(self) -> None:
        offenders = sorted(p for p in self.paths if _basename(p) == ".DS_Store")
        self.assertEqual(
            offenders,
            [],
            "Tracked .DS_Store (macOS Finder metadata, not source) per "
            "AGENTS.md's 'Never commit ... build products' rule:"
            + _format(offenders),
        )

    def test_no_object_or_interface_files_outside_evidence(self) -> None:
        offenders = sorted(
            p
            for p in self.paths
            if (p.endswith(".o") or p.endswith(".hi"))
            and not p.startswith(EVIDENCE_PREFIX)
        )
        self.assertEqual(
            offenders,
            [],
            "Tracked *.o/*.hi compiler build products outside "
            f"{EVIDENCE_PREFIX} (evidence packages legitimately preserve "
            "some as byte-for-byte probe fixtures; everywhere else these "
            "are ordinary build residue) per AGENTS.md's 'Never commit ... "
            "build products' rule:" + _format(offenders),
        )

    def test_no_editor_swap_files(self) -> None:
        offenders = sorted(
            p
            for p in self.paths
            if _basename(p).endswith((".swp", ".swo", ".swn"))
            or (_basename(p).endswith("~") and not _basename(p).endswith(".hi~"))
        )
        self.assertEqual(
            offenders,
            [],
            "Tracked editor swap/backup files (vim *.swp/*.swo/*.swn, "
            "emacs/generic *~) per AGENTS.md's 'Never commit ... build "
            "products' rule:" + _format(offenders),
        )

    def test_no_nix_result_symlinks(self) -> None:
        """Nix build/`nix build --out-link` writes exactly `result` or
        `result-<output>` at the invocation cwd. Flag any tracked path
        with that basename; a tracked symlink is the confirmed defect,
        but a tracked *regular file* with that name is equally not source
        and equally not supposed to be in the index, so both are flagged
        (the failure message says which).
        """
        offenders = []
        for mode, path in self.entries:
            base = _basename(path)
            if base == "result" or base.startswith("result-"):
                kind = "symlink" if mode == SYMLINK_MODE else f"mode {mode}"
                offenders.append(f"{path} ({kind})")
        offenders.sort()
        self.assertEqual(
            offenders,
            [],
            "Tracked Nix build output link(s) named result/result-* per "
            "AGENTS.md's 'Never commit ... build products' rule:"
            + _format(offenders),
        )


if __name__ == "__main__":
    unittest.main()
