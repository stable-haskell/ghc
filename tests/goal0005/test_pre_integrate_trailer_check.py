# SPDX-License-Identifier: Apache-2.0
"""Controls for scripts/pre_integrate_trailer_check.py."""
from __future__ import annotations

import importlib.util
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "pre_integrate_trailer_check.py"
PY = os.environ.get("PYTHON", "python3")


def _load():
    spec = importlib.util.spec_from_file_location("pre_integrate_trailer_check", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


class PreIntegrateTrailerCheck(unittest.TestCase):
    def test_range_with_missing_trailer_fails(self) -> None:
        mod = _load()
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td)
            subprocess.run(["git", "init"], cwd=repo, check=True, capture_output=True)
            subprocess.run(
                ["git", "config", "user.email", "t@example.com"], cwd=repo, check=True
            )
            subprocess.run(
                ["git", "config", "user.name", "t"], cwd=repo, check=True
            )
            (repo / "README").write_text("a\n", encoding="utf-8")
            subprocess.run(["git", "add", "README"], cwd=repo, check=True)
            subprocess.run(
                ["git", "commit", "-m", "base"], cwd=repo, check=True, capture_output=True
            )
            base = subprocess.run(
                ["git", "rev-parse", "HEAD"], cwd=repo, capture_output=True, text=True, check=True
            ).stdout.strip()
            jvm = repo / "jvm" / "rts" / "src" / "X.java"
            jvm.parent.mkdir(parents=True)
            jvm.write_text("x\n", encoding="utf-8")
            subprocess.run(["git", "add", "jvm"], cwd=repo, check=True)
            # Bypass hooks: commit-tree style via -n if hook exists; use --no-verify
            subprocess.run(
                ["git", "commit", "--no-verify", "-m", "touch jvm without trailer"],
                cwd=repo,
                check=True,
                capture_output=True,
            )
            tip = subprocess.run(
                ["git", "rev-parse", "HEAD"], cwd=repo, capture_output=True, text=True, check=True
            ).stdout.strip()
            rc = mod.main(["--repo", str(repo), "--base", base, "--tip", tip])
            self.assertEqual(rc, 1)

    def test_range_with_trailer_ok(self) -> None:
        mod = _load()
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td)
            subprocess.run(["git", "init"], cwd=repo, check=True, capture_output=True)
            subprocess.run(
                ["git", "config", "user.email", "t@example.com"], cwd=repo, check=True
            )
            subprocess.run(
                ["git", "config", "user.name", "t"], cwd=repo, check=True
            )
            (repo / "README").write_text("a\n", encoding="utf-8")
            subprocess.run(["git", "add", "README"], cwd=repo, check=True)
            subprocess.run(
                ["git", "commit", "-m", "base"], cwd=repo, check=True, capture_output=True
            )
            base = subprocess.run(
                ["git", "rev-parse", "HEAD"], cwd=repo, capture_output=True, text=True, check=True
            ).stdout.strip()
            jvm = repo / "jvm" / "rts" / "src" / "X.java"
            jvm.parent.mkdir(parents=True)
            jvm.write_text("x\n", encoding="utf-8")
            subprocess.run(["git", "add", "jvm"], cwd=repo, check=True)
            subprocess.run(
                [
                    "git",
                    "commit",
                    "--no-verify",
                    "-m",
                    "touch jvm\n\nGoal-0005-Category: none\n",
                ],
                cwd=repo,
                check=True,
                capture_output=True,
            )
            tip = subprocess.run(
                ["git", "rev-parse", "HEAD"], cwd=repo, capture_output=True, text=True, check=True
            ).stdout.strip()
            rc = mod.main(["--repo", str(repo), "--base", base, "--tip", tip])
            self.assertEqual(rc, 0)

    def test_range_with_non_id_trailer_fails(self) -> None:
        """FR-4: trailer must be a P/N id or none (test_order rule)."""
        mod = _load()
        with tempfile.TemporaryDirectory() as td:
            repo = Path(td)
            subprocess.run(["git", "init"], cwd=repo, check=True, capture_output=True)
            subprocess.run(
                ["git", "config", "user.email", "t@example.com"], cwd=repo, check=True
            )
            subprocess.run(
                ["git", "config", "user.name", "t"], cwd=repo, check=True
            )
            (repo / "README").write_text("a\n", encoding="utf-8")
            subprocess.run(["git", "add", "README"], cwd=repo, check=True)
            subprocess.run(
                ["git", "commit", "-m", "base"], cwd=repo, check=True, capture_output=True
            )
            base = subprocess.run(
                ["git", "rev-parse", "HEAD"], cwd=repo, capture_output=True, text=True, check=True
            ).stdout.strip()
            jvm = repo / "jvm" / "rts" / "src" / "X.java"
            jvm.parent.mkdir(parents=True)
            jvm.write_text("x\n", encoding="utf-8")
            subprocess.run(["git", "add", "jvm"], cwd=repo, check=True)
            subprocess.run(
                [
                    "git",
                    "commit",
                    "--no-verify",
                    "-m",
                    "touch jvm\n\nGoal-0005-Category: architecture\n",
                ],
                cwd=repo,
                check=True,
                capture_output=True,
            )
            tip = subprocess.run(
                ["git", "rev-parse", "HEAD"], cwd=repo, capture_output=True, text=True, check=True
            ).stdout.strip()
            rc = mod.main(["--repo", str(repo), "--base", base, "--tip", tip])
            self.assertEqual(rc, 1)


if __name__ == "__main__":
    unittest.main()
