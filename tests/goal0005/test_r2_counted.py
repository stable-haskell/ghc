# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 review round A, finding 13: freeze §7.2 row P12 requires at least one
counted program that builds and matches a constructor from another module at
both levels (Goal 0022 R2). This checks it in make check.

The frontend exports P12R2Pick at -O0 and -O1, and a pragma-free reference module
at each level. The classifier's verdict for P12R2Pick has `r2_at_both_levels`
and P12 at both levels. Control: P12CrossCall, a two-module program that builds
no constructor across modules, does not meet R2.

Not covered: which P12 program is the first to meet R2. That choice is made in
`scripts/goal0005_determinism.py` and recorded in its evidence.

Run through `make goal0005-tests`, inside `nix develop`, after `make frontend`.
"""
from __future__ import annotations

import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group
from agent_env import sanitize_env  # noqa: E402  -- no credential reaches a frontend build

FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
CORPUS = ROOT / "oracle" / "0005" / "corpus"
TIMEOUT = 900
REF_SOURCE = ("-- SPDX-License-Identifier: Apache-2.0\n{-# LANGUAGE MagicHash, NoImplicitPrelude #-}\n"
              "module Ref (entry) where\nimport GHC.Exts\nentry :: Int# -> Int#\nentry n = n +# 1#\n")


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / "scripts" / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


classify = _load("goal0005_classify")


def export(sources: list[Path], level: str, work: Path) -> list[dict]:
    (work / "src").mkdir(parents=True)
    for s in sources:
        (work / "src" / s.name).write_bytes(s.read_bytes())
    r = procgroup.run([str(FRONTEND), "--jstg-out", str(work / "jstg"), level, "-no-link", "-outputdir", str(work / "ghc"),
                       *[s.name for s in sources]], cwd=work / "src", timeout=TIMEOUT, env=sanitize_env())
    if r.returncode != 0:
        raise AssertionError(f"{work.name}: {r.stderr[-3000:]}")
    return [json.loads(p.read_bytes()) for p in sorted((work / "jstg").glob("*.jstg.json"))]


class R2Counted(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory()
        base = Path(cls.tmp.name)
        ref = base / "Ref.hs"
        ref.write_text(REF_SOURCE, encoding="utf-8")
        cls.reference = {lv: export([ref], lv, base / f"ref{lv}")[0]["opt_flags"] for lv in classify.LEVELS}
        cls.base = base

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def verdict(self, program: str) -> dict:
        mods = sorted(p for p in (CORPUS / program).glob("*.hs") if p.name != "Main.hs")
        docs = {lv: export(mods, lv, self.base / f"{program}{lv}") for lv in classify.LEVELS}
        return classify.classify(f"{program}.entry", docs, self.reference)

    def test_the_r2_program_meets_r2_at_both_levels(self) -> None:
        v = self.verdict("P12R2Pick")
        self.assertTrue(v["r2_at_both_levels"], json.dumps(v["levels"])[:2000])
        self.assertIn("P12", v["categories_at_both_levels"])

    def test_a_cross_module_call_without_constructors_does_not_meet_r2(self) -> None:
        """Control."""
        self.assertFalse(self.verdict("P12CrossCall")["r2_at_both_levels"])


if __name__ == "__main__":
    unittest.main()
