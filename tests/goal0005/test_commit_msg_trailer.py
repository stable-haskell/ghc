# SPDX-License-Identifier: Apache-2.0
"""Controls for scripts/check_commit_msg_trailer.py (operator 2026-09-24)."""
from __future__ import annotations

import importlib.util
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "check_commit_msg_trailer.py"


def _load():
    spec = importlib.util.spec_from_file_location("check_commit_msg_trailer", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


class CommitMsgTrailerCheck(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()

    def test_no_lowering_paths_ok_without_trailer(self) -> None:
        self.assertIsNone(self.mod.check("plain message\n", ["docs/README.md"]))

    def test_lowering_without_trailer_refused(self) -> None:
        err = self.mod.check("lower something\n", ["jvm/rts/src/ghcjvm/rts/Fiber.java"])
        self.assertIsNotNone(err)
        self.assertIn("without a line-start Goal-0005-Category", err)

    def test_line_start_trailer_accepted(self) -> None:
        msg = "lower P03\n\nGoal-0005-Category: none\n"
        self.assertIsNone(self.mod.check(msg, ["jvm/compiler/src/ghcjvm/compiler/Primops.java"]))

    def test_architecture_trailer_refused(self) -> None:
        msg = "docs\n\nGoal-0005-Category: architecture\n"
        err = self.mod.check(msg, ["jvm/rts/src/ghcjvm/rts/Fiber.java"])
        self.assertIsNotNone(err)
        self.assertIn("names no id and is not 'none'", err)

    def test_pn_id_trailer_accepted(self) -> None:
        msg = "lower\n\nGoal-0005-Category: P03\n"
        self.assertIsNone(self.mod.check(msg, ["jvm/rts/src/ghcjvm/rts/Fiber.java"]))

    def test_mid_line_trailer_refused(self) -> None:
        msg = "inventory. Goal-0005-Category: none\n"
        err = self.mod.check(msg, ["jvm/compiler/src/ghcjvm/compiler/Primops.java"])
        self.assertIsNotNone(err)

    def test_frontend_and_jstg2_are_lowering(self) -> None:
        for path in ("frontend/x.hs", "jstg2/Y.hs", "scripts/ghc_jvm.py"):
            err = self.mod.check("no trailer\n", [path])
            self.assertIsNotNone(err, path)

    def test_cli_refuses_and_accepts(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            bad = Path(td) / "bad.txt"
            good = Path(td) / "good.txt"
            bad.write_text("x\n", encoding="utf-8")
            good.write_text("x\n\nGoal-0005-Category: none\n", encoding="utf-8")
            self.assertEqual(
                self.mod.main(
                    ["--message-file", str(bad), "--paths", "jvm/rts/src/A.java"]
                ),
                1,
            )
            self.assertEqual(
                self.mod.main(
                    ["--message-file", str(good), "--paths", "jvm/rts/src/A.java"]
                ),
                0,
            )


if __name__ == "__main__":
    unittest.main()
