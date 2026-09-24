#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W0.3 / D10: worktree-bootstrap copies gate inputs; never creates a .cache symlink."""
from __future__ import annotations

import importlib.util
import os
import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "worktree_bootstrap.py"
PY = os.environ.get("PYTHON", "python3")
THIS_FILE = Path(__file__).resolve()


def _load_gate_inputs() -> tuple[tuple[str, str], ...]:
    """Read GATE_INPUTS from the script so test constants cannot lockstep-diverge."""
    spec = importlib.util.spec_from_file_location("worktree_bootstrap_under_test", SCRIPT)
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return tuple(mod.GATE_INPUTS)


GATE_INPUTS = _load_gate_inputs()
ALL_FILES = [rel for kind, rel in GATE_INPUTS if kind == "file"]
ALL_DIRS = [rel for kind, rel in GATE_INPUTS if kind == "dir"]
SENTINEL = [rel for rel in ALL_FILES if "sentinel" in rel]
HUB = [rel for rel in ALL_FILES if rel.endswith("/Hub.o")]
FORENSICS_GHC = next(rel for rel in ALL_FILES if "9zx9g6p3" in rel)
FORENSICS_DIR = next(rel for rel in ALL_DIRS if "rev49-104500Z" in rel)


def _consumer_corpus_text() -> str:
    """Text of consumer sources that must name GATE_INPUTS paths (B3T-1).

    Excludes this module so lockstep edits here alone cannot satisfy the check.
    Includes tests/, patches/ test modules, and characterization.json files that
    provenance consumers load for .cache/forensics paths.
    """
    chunks: list[str] = []
    for base in (ROOT / "tests", ROOT / "patches"):
        if not base.is_dir():
            continue
        for path in base.rglob("*.py"):
            if path.resolve() == THIS_FILE:
                continue
            chunks.append(path.read_text(encoding="utf-8", errors="replace"))
    oracle = ROOT / "oracle"
    if oracle.is_dir():
        for path in oracle.rglob("characterization.json"):
            chunks.append(path.read_text(encoding="utf-8", errors="replace"))
    return "\n".join(chunks)


def _gate_input_needles(rel: str) -> list[str]:
    """Search needles for a GATE_INPUTS relpath (full path, then distinctive parts)."""
    needles = [rel]
    for part in reversed(Path(rel).parts):
        # Skip trivial leaves (Hub.o, ghc) that appear in many places.
        if len(part) >= 12:
            needles.append(part)
            break
    return needles


def _run(args: list[str], *, cwd: Path | None = None) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [PY, str(SCRIPT), *args],
        cwd=str(cwd or ROOT),
        capture_output=True,
        text=True,
    )


def _populate_donor(donor: Path, *, omit: str | None = None) -> None:
    for rel in ALL_FILES:
        if omit and rel == omit:
            continue
        p = donor / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_bytes(b"product-" + rel.encode())
    for rel in ALL_DIRS:
        if omit and rel == omit:
            continue
        d = donor / rel
        d.mkdir(parents=True, exist_ok=True)
        (d / "marker").write_text("ok\n", encoding="utf-8")


class WorktreeBootstrapTests(unittest.TestCase):
    def test_script_is_executable_entry(self) -> None:
        self.assertTrue(SCRIPT.is_file(), "scripts/worktree_bootstrap.py must exist")

    def test_gate_inputs_list_matches_makefile_comment(self) -> None:
        r = _run(["--list-inputs"])
        self.assertEqual(r.returncode, 0, r.stderr)
        lines = [ln for ln in r.stdout.splitlines() if ln.strip()]
        kinds = {ln.split("\t", 1)[1]: ln.split("\t", 1)[0] for ln in lines}
        for rel in ALL_FILES:
            self.assertEqual(kinds.get(rel), "file", rel)
        for rel in ALL_DIRS:
            self.assertEqual(kinds.get(rel), "dir", rel)
        mk = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6", mk)
        self.assertIn("rev49-104500Z", mk)
        for rel in HUB:
            self.assertIn(rel, mk, "Makefile GATE_INPUTS comment must name Hub.o paths")

    def test_every_oracle_or_patches_gate_input_has_tracked_ancestor(self) -> None:
        """B3T-1: in-tree GATE_INPUTS must resolve to an existing ancestor.

        Hub.o / Sentinel.* may be untracked build products; the evidence or
        package directory that owns them must still exist so a rename to a
        non-existent path fails closed. For oracle paths the required ancestor
        is the evidence leaf (oracle/<goal>/evidence/<leaf>/), not a higher
        shared directory that would still exist after a typo rename.
        """
        for _kind, rel in GATE_INPUTS:
            parts = Path(rel).parts
            if len(parts) >= 4 and parts[0] == "oracle" and parts[2] == "evidence":
                required = ROOT / Path(*parts[:4])
            elif parts and parts[0] == "patches":
                # patches/ghc/sentinel/build/Sentinel.o → patches/ghc/sentinel
                if "sentinel" in parts:
                    required = ROOT / "patches" / "ghc" / "sentinel"
                else:
                    required = ROOT / Path(*parts[: min(3, len(parts))])
            else:
                continue
            self.assertTrue(
                required.exists(),
                f"GATE_INPUTS {rel!r} required ancestor missing: {required}",
            )

    def test_every_gate_input_is_named_by_a_consumer_test(self) -> None:
        """B3T-1: every GATE_INPUTS path must appear in a consumer outside this file.

        Greps tests/ and patches/ (and characterization.json for forensics
        consumers). Excludes this module so lockstep constant edits cannot
        paper over a rename away from the real consumer path.
        """
        corpus = _consumer_corpus_text()
        self.assertTrue(corpus, "consumer corpus must be non-empty")
        for _kind, rel in GATE_INPUTS:
            needles = _gate_input_needles(rel)
            self.assertTrue(
                any(n in corpus for n in needles),
                f"GATE_INPUTS {rel!r} is not named by any consumer test/evidence "
                f"(needles={needles!r})",
            )

    def test_copies_sentinel_hub_and_forensics_from_donor(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w0.3-bootstrap-") as td:
            donor = Path(td) / "donor"
            dest = Path(td) / "dest"
            donor.mkdir()
            dest.mkdir()
            _populate_donor(donor)
            r = _run(["--donor", str(donor), "--dest", str(dest)])
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            for rel in ALL_FILES:
                got = dest / rel
                self.assertTrue(got.is_file(), rel)
                self.assertFalse(got.is_symlink(), f"must copy, not link: {rel}")
                self.assertEqual(got.read_bytes(), (donor / rel).read_bytes())
            for rel in ALL_DIRS:
                got = dest / rel
                self.assertTrue(got.is_dir(), rel)
                self.assertFalse(got.is_symlink(), f"must copy tree, not link: {rel}")
                self.assertTrue((got / "marker").is_file())
                self.assertFalse((got / "marker").is_symlink())
            self.assertFalse((dest / ".cache").is_symlink())
            # B3R-2: directory path prefers APFS clone.
            self.assertTrue(
                "(clone)" in r.stdout or "(copy)" in r.stdout,
                r.stdout,
            )

    def test_dir_copy_invokes_cp_rc(self) -> None:
        """B3R-2: forensics dir uses ``cp -Rc`` (APFS clone)."""
        src = SCRIPT.read_text(encoding="utf-8")
        self.assertIn('["cp", "-Rc"', src)
        self.assertIn("FREE_SPACE_FLOOR_BYTES", src)
        self.assertIn("20 * 1024 * 1024 * 1024", src)

    def test_refuses_low_free_space(self) -> None:
        """Negative (B3R-2): below 20 GiB soft floor → refuse before copy."""
        import importlib.util

        spec = importlib.util.spec_from_file_location("wtb", SCRIPT)
        assert spec is not None and spec.loader is not None
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        with tempfile.TemporaryDirectory(prefix="w0.3-bootstrap-floor-") as td:
            donor = Path(td) / "donor"
            dest = Path(td) / "dest"
            donor.mkdir()
            dest.mkdir()
            _populate_donor(donor)
            with mock.patch.object(mod, "free_bytes", return_value=1):
                with mock.patch.object(mod, "is_main_working_tree", return_value=False):
                    rc = mod.main(["--donor", str(donor), "--dest", str(dest)])
            self.assertEqual(rc, 2)
            self.assertFalse((dest / FORENSICS_DIR).exists())

    def test_refuses_existing_without_force(self) -> None:
        """Negative (B3R-9): existing dest inputs refuse without --force."""
        with tempfile.TemporaryDirectory(prefix="w0.3-bootstrap-exist-") as td:
            donor = Path(td) / "donor"
            dest = Path(td) / "dest"
            donor.mkdir()
            dest.mkdir()
            _populate_donor(donor)
            # Seed one dest path.
            seeded = dest / SENTINEL[0]
            seeded.parent.mkdir(parents=True, exist_ok=True)
            seeded.write_bytes(b"old")
            r = _run(["--donor", str(donor), "--dest", str(dest)])
            self.assertEqual(r.returncode, 2, r.stdout + r.stderr)
            self.assertIn("REFUSE", r.stderr)
            self.assertEqual(seeded.read_bytes(), b"old")

    def test_force_lists_then_replaces(self) -> None:
        """(+) B3R-9: --force prints dry-run listing then replaces."""
        with tempfile.TemporaryDirectory(prefix="w0.3-bootstrap-force-") as td:
            donor = Path(td) / "donor"
            dest = Path(td) / "dest"
            donor.mkdir()
            dest.mkdir()
            _populate_donor(donor)
            seeded = dest / SENTINEL[0]
            seeded.parent.mkdir(parents=True, exist_ok=True)
            seeded.write_bytes(b"old")
            r = _run(["--donor", str(donor), "--dest", str(dest), "--force"])
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("dry-run listing", r.stdout)
            self.assertIn("replace", r.stdout)
            self.assertEqual(seeded.read_bytes(), (donor / SENTINEL[0]).read_bytes())

    def test_dry_run_writes_nothing(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w0.3-bootstrap-dry-") as td:
            donor = Path(td) / "donor"
            dest = Path(td) / "dest"
            donor.mkdir()
            dest.mkdir()
            _populate_donor(donor)
            r = _run(["--donor", str(donor), "--dest", str(dest), "--dry-run"])
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("dry-run listing", r.stdout)
            self.assertFalse((dest / SENTINEL[0]).exists())

    def test_refuses_main_working_tree(self) -> None:
        """Negative (B3R-9): dest equal to a main working tree is refused."""
        import importlib.util

        spec = importlib.util.spec_from_file_location("wtb2", SCRIPT)
        assert spec is not None and spec.loader is not None
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        with tempfile.TemporaryDirectory(prefix="w0.3-bootstrap-main-") as td:
            donor = Path(td) / "donor"
            dest = Path(td) / "dest"
            donor.mkdir()
            dest.mkdir()
            _populate_donor(donor)
            with mock.patch.object(mod, "is_main_working_tree", return_value=True):
                rc = mod.main(["--donor", str(donor), "--dest", str(dest)])
            self.assertEqual(rc, 2)
            self.assertFalse(any((dest / rel).exists() for rel in ALL_FILES))

    def test_refuses_to_create_cache_symlink(self) -> None:
        """Negative: even if asked, .cache must not become a symlink."""
        with tempfile.TemporaryDirectory(prefix="w0.3-bootstrap-neg-") as td:
            donor = Path(td) / "donor"
            dest = Path(td) / "dest"
            donor.mkdir()
            dest.mkdir()
            _populate_donor(donor)
            r = _run(
                ["--donor", str(donor), "--dest", str(dest), "--also-cache"],
            )
            self.assertNotEqual(r.returncode, 0, "must refuse --also-cache")
            self.assertIn(".cache", (r.stdout + r.stderr).lower())
            self.assertFalse((dest / ".cache").is_symlink())

    def test_omit_forensics_file_fails_closed(self) -> None:
        """Negative (B3-3): omitting the preserved ghc binary fails bootstrap."""
        with tempfile.TemporaryDirectory(prefix="w0.3-bootstrap-omit-f-") as td:
            donor = Path(td) / "donor"
            dest = Path(td) / "dest"
            donor.mkdir()
            dest.mkdir()
            _populate_donor(donor, omit=FORENSICS_GHC)
            r = _run(["--donor", str(donor), "--dest", str(dest)])
            self.assertNotEqual(r.returncode, 0)
            self.assertIn("9zx9g6p3", r.stdout + r.stderr)

    def test_omit_forensics_dir_fails_closed(self) -> None:
        """Negative (B3-3): omitting the rev49 forensics dir fails bootstrap."""
        with tempfile.TemporaryDirectory(prefix="w0.3-bootstrap-omit-d-") as td:
            donor = Path(td) / "donor"
            dest = Path(td) / "dest"
            donor.mkdir()
            dest.mkdir()
            _populate_donor(donor, omit=FORENSICS_DIR)
            r = _run(["--donor", str(donor), "--dest", str(dest)])
            self.assertNotEqual(r.returncode, 0)
            self.assertIn("rev49-104500Z", r.stdout + r.stderr)

    def test_missing_hub_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w0.3-bootstrap-miss-") as td:
            donor = Path(td) / "donor"
            dest = Path(td) / "dest"
            donor.mkdir()
            dest.mkdir()
            _populate_donor(donor, omit=HUB[0])
            r = _run(["--donor", str(donor), "--dest", str(dest)])
            self.assertNotEqual(r.returncode, 0)
            self.assertTrue(
                any("Hub.o" in line for line in (r.stdout + r.stderr).splitlines())
            )

    def test_sets_core_hooks_path_on_git_dest(self) -> None:
        """IWFU W1.GOV-trailer-check: bootstrap sets core.hooksPath=.githooks."""
        import importlib.util

        spec = importlib.util.spec_from_file_location("wtb_hooks", SCRIPT)
        assert spec is not None and spec.loader is not None
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        with tempfile.TemporaryDirectory(prefix="w0.3-bootstrap-hooks-") as td:
            donor = Path(td) / "donor"
            dest = Path(td) / "dest"
            donor.mkdir()
            dest.mkdir()
            _populate_donor(donor)
            subprocess.run(["git", "init"], cwd=str(dest), check=True, capture_output=True)
            hooks = dest / ".githooks"
            hooks.mkdir()
            (hooks / "commit-msg").write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            with mock.patch.object(mod, "is_main_working_tree", return_value=False):
                rc = mod.main(["--donor", str(donor), "--dest", str(dest)])
            self.assertEqual(rc, 0)
            cfg = subprocess.run(
                ["git", "config", "--get", "core.hooksPath"],
                cwd=str(dest),
                capture_output=True,
                text=True,
                check=True,
            ).stdout.strip()
            self.assertEqual(cfg, ".githooks")


if __name__ == "__main__":
    unittest.main()
