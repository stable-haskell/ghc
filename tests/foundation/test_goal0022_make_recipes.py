#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0022's Nix recipes must not reach the network or build a GHC.

Periodic review at c6d5c74d, finding L7 (second part). `make oracle-gcroot`
roots the Goal 0020 oracle with `nix-store --add-root ... --realise`. For a
store path that is present that is a no-op, but for a missing one nix-store
consults substituters, a network fetch the goal's offline rule does not allow.
The recipe must disable substitution, so a missing oracle fails instead.
`make frontend` already builds offline, with one job and a wall-clock cap;
this test keeps it so.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MAKEFILE = ROOT / "Makefile"


def recipe(target: str, text: str | None = None) -> str:
    """The recipe lines of `target`, joined (continuations included)."""
    lines = (MAKEFILE.read_text(encoding="utf-8") if text is None else text).splitlines()
    for i, line in enumerate(lines):
        if re.match(rf"^{re.escape(target)}:", line):
            body = []
            for rest in lines[i + 1:]:
                if not rest.startswith("\t") and not (body and body[-1].endswith("\\")):
                    break
                body.append(rest.strip())
            return " ".join(body)
    raise AssertionError(f"no target {target}")


def offline_nix_store(body: str) -> bool:
    return "nix-store" in body and bool(re.search(r"--option\s+substitute\s+false", body))


class Goal0022RecipesStayOffline(unittest.TestCase):
    def test_oracle_gcroot_disables_substitution(self) -> None:
        self.assertTrue(offline_nix_store(recipe("oracle-gcroot")), recipe("oracle-gcroot"))

    def test_the_predicate_sees_a_recipe_that_may_substitute(self) -> None:
        """Control: the recipe as it was before the repair is refused."""
        before = ("oracle-gcroot: ## root\n"
                  "\t@o=$$(cat path); \\\n"
                  "\t  mkdir -p .gcroots && nix-store --add-root .gcroots/native-ghc-oracle --indirect --realise \"$$o\"\n")
        self.assertFalse(offline_nix_store(recipe("oracle-gcroot", before)))

    def test_frontend_builds_offline_with_one_job_and_a_cap(self) -> None:
        body = recipe("frontend")
        for needed in ("--offline", "--max-jobs 1", "timeout "):
            self.assertIn(needed, body)


if __name__ == "__main__":
    unittest.main()
