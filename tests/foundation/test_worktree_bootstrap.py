#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W0.3 / D10: worktree-bootstrap copies gate inputs; never creates a .cache symlink."""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "worktree_bootstrap.py"
PY = os.environ.get("PYTHON", "python3")

SENTINEL = [
    "patches/ghc/sentinel/build/Sentinel.o",
    "patches/ghc/sentinel/build/Sentinel.hi",
]
HUB = [
    "oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-supply-surface/runs/nondet-pair/a/Hub.o",
    "oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-supply-surface/runs/nondet-pair/b/Hub.o",
]
FORENSICS_GHC = (
    ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14/"
    "cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"
)
FORENSICS_DIR = (
    ".cache/forensics/rev49-104500Z/0jjr0d6jky965iiivsh20fz94v7j20aj-ghc-jvm-native-oracle-9.14"
)

ALL_FILES = SENTINEL + HUB + [FORENSICS_GHC]
ALL_DIRS = [FORENSICS_DIR]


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


if __name__ == "__main__":
    unittest.main()
