#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Drive shipped bundle.build_text / assert_membership / assert_no_leak."""
from __future__ import annotations

import io
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import bundle  # noqa: E402
import refuse  # noqa: E402
import identity  # noqa: E402

ROOT = HERE.parents[2]
DUMPS = ROOT / "patches/ghc/corpus/observed"
CORPUS = ROOT / "oracle/0002/corpus"


class BundleTests(unittest.TestCase):
    def test_membership_rejects_empty(self) -> None:
        self.assertIn("EMPTY_BUNDLE", bundle.assert_membership(""))
        self.assertIn("EMPTY_BUNDLE", bundle.assert_membership("   \n"))

    def test_membership_rejects_missing_module(self) -> None:
        text = (
            "GHC-JVM-ADAPTER-BUNDLE-v0\n"
            "modules=C1Prim,C2Data,C3Clos,C4Rec,C5Unar,C6Xmod,C7Reject\n"
            "export\tC1Prim.addPrim\n"
            "status\tC1Prim\tACCEPT\n"
        )
        reasons = bundle.assert_membership(text)
        self.assertTrue(any("C7Reject" in r for r in reasons))

    def test_leak_detects_checkout_path(self) -> None:
        text = "GHC-JVM-ADAPTER-BUNDLE-v0\npath=/Users/angerman/Projects/x\n"
        leaks = bundle.assert_no_leak(text)
        self.assertTrue(leaks)
        self.assertTrue(any("LEAK" in x for x in leaks))

    def test_build_from_real_dumps(self) -> None:
        if not (DUMPS / "C7Reject-stg.txt").is_file():
            self.fail("dumps missing")
        text = bundle.build_text(CORPUS, DUMPS)
        self.assertTrue(text.startswith(bundle.MAGIC))
        self.assertIn("not=jstg-v1", text)
        self.assertEqual(bundle.assert_membership(text), [])
        self.assertEqual(bundle.assert_no_leak(text), [])
        self.assertNotIn("/Users/", text)
        self.assertNotIn("/nix/store/", text)
        for mod in identity.MODULES:
            self.assertIn(f"status\t{mod}\t", text)
        self.assertIn("status\tC7Reject\tREFUSE", text)
        self.assertIn("form=unpackClosure#", text)
        for mod in refuse.ACCEPT_MODULES:
            self.assertIn(f"status\t{mod}\tACCEPT", text)

    def test_cli_membership_printed_before_hash(self) -> None:
        """Freeze AC4: membership/non-empty MUST run before hashing."""
        buf = io.StringIO()
        err = io.StringIO()
        with redirect_stdout(buf), redirect_stderr(err):
            code = bundle.main(
                ["build", "--corpus", str(CORPUS), "--dumps", str(DUMPS)]
            )
        self.assertEqual(code, 0)
        out = buf.getvalue()
        self.assertIn("MEMBERSHIP_OK", out)
        self.assertIn("sha256=", out)
        self.assertLess(out.index("MEMBERSHIP_OK"), out.index("sha256="))
        self.assertEqual(err.getvalue(), "")

    def test_disabled_cli_writes_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "bundle.txt"
            out.write_text("stale\n", encoding="utf-8")
            buf = io.StringIO()
            err = io.StringIO()
            with redirect_stdout(buf), redirect_stderr(err):
                code = bundle.main(
                    [
                        "build",
                        "--corpus",
                        str(CORPUS),
                        "--dumps",
                        str(DUMPS),
                        "--out",
                        str(out),
                        "--disabled",
                    ]
                )
            self.assertEqual(code, 0)
            self.assertFalse(out.exists())
            self.assertIn("DISABLED: no bundle written", buf.getvalue())
            self.assertEqual(err.getvalue(), "")


if __name__ == "__main__":
    unittest.main()
