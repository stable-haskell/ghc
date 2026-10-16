# SPDX-License-Identifier: Apache-2.0
"""Focused installation regression: the prune helper ships with the install.

The install once omitted scripts/prune_executable_metadata.py from the
libexec copy list (the opt-in prune path then refused at prune time).
These legs pin the exact installed-scripts set in the maintained
install-demo recipe (no second list to drift), prove every entry
exists in-repo, and prove the driver's beside-itself resolution
assumption. No install is executed here; pure text + path checks.
"""
from __future__ import annotations

import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_jvm  # noqa: E402

# The exact set install-demo must ship (one line, one truth).
REQUIRED_SCRIPTS = (
    "ghc_jvm.py",
    "procgroup.py",
    "agent_env.py",
    "demo_bootlib_index.py",
    "prune_executable_metadata.py",
)


def install_recipe() -> str:
    text = (ROOT / "Makefile").read_text(encoding="utf-8")
    start = text.index("install-demo:")
    end = text.index("install-demo: installed to", start)
    return text[start:end]


class InstallScripts(unittest.TestCase):
    def test_recipe_ships_exact_script_set(self) -> None:
        recipe = install_recipe()
        copies = [ln for ln in recipe.splitlines()
                  if ln.strip().startswith("cp scripts/")]
        self.assertEqual(len(copies), 1, copies)
        for name in REQUIRED_SCRIPTS:
            self.assertIn(f"scripts/{name}", copies[0], name)
        shipped = re.findall(r"scripts/([A-Za-z0-9_.]+\.py)", copies[0])
        self.assertEqual(sorted(shipped), sorted(REQUIRED_SCRIPTS))

    def test_every_shipped_script_exists_in_repo(self) -> None:
        for name in REQUIRED_SCRIPTS:
            self.assertTrue((ROOT / "scripts" / name).is_file(), name)

    def test_driver_resolves_helper_beside_itself(self) -> None:
        helper = Path(ghc_jvm.__file__).resolve().parent / "prune_executable_metadata.py"
        self.assertTrue(helper.is_file())


if __name__ == "__main__":
    unittest.main()
