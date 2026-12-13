# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 + / - / regression triad for closure vs boot-index deduplication.

Defect (job-1607 / job-1608): On clean remote builders using ``bootlib.index.json``
without a materialized ``.build/boot-archive/docs/`` tree, ``ensure_testsuite_closure``
did not discover ``GHC.Internal.CString.jstg.json`` / ``GHC.Internal.Types.jstg.json``
as boot modules, leaving them in ``.build/testsuite-closure/`` and causing
``ghcjvm.compiler.Main`` in ``build_testsuite_closure_jar.py`` to refuse with
``module GHC.Internal.CString given twice``.
"""

from __future__ import annotations

import json
import sys
import tempfile
import unittest
from unittest.mock import patch
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as btc  # noqa: E402
import build_testsuite_closure_jar as btcj  # noqa: E402


class ClosureBootDedupTriadTests(unittest.TestCase):
    def test_regression_index_only_unlinks_stale_cstring_types(self) -> None:
        """Regression (job-1607/1608): with no boot-archive/docs directory and
        only bootlib.index.json present, stale GHC.Internal.CString / Types
        docs in testsuite-closure are unlinked."""
        with tempfile.TemporaryDirectory() as td:
            bdir = Path(td)
            (bdir / "boot-archive").mkdir(parents=True)
            (bdir / "boot-archive" / "bootlib.index.json").write_text(
                json.dumps({
                    "docs": [
                        {"path": "docs/GHC.Internal.CString.jstg.json", "sha256": "0" * 64},
                        {"path": "docs/GHC.Internal.Types.jstg.json", "sha256": "0" * 64},
                    ]
                }),
                encoding="utf-8",
            )
            cdir = bdir / "testsuite-closure"
            cdir.mkdir(parents=True)
            (cdir / "GHC.Internal.CString.jstg.json").write_text("{}", encoding="utf-8")
            (cdir / "GHC.Internal.Types.jstg.json").write_text("{}", encoding="utf-8")
            (cdir / "Data.Extra.NonBoot.jstg.json").write_text('{"module":"Data.Extra.NonBoot"}', encoding="utf-8")

            # This index-only fixture has no package source or compiler.
            # Use just the two boot rows to avoid building unrelated packages.
            boot = ("GHC.Internal.CString", "GHC.Internal.Types")
            rows = [(name + ".jstg.json", "ghc-internal", "", name) for name in boot]
            with patch.object(btc, "CLOSURE_SPECS", rows), patch.object(btc, "OOT_REQUIRED_CONTENT", {}):
                btc.ensure_testsuite_closure(bdir)

            self.assertFalse((cdir / "GHC.Internal.CString.jstg.json").exists())
            self.assertFalse((cdir / "GHC.Internal.Types.jstg.json").exists())
            self.assertTrue((cdir / "Data.Extra.NonBoot.jstg.json").exists())

    def test_positive_jar_builder_excludes_boot_overlap(self) -> None:
        """Positive (+): build_testsuite_closure_jar.py filters out any doc
        whose filename overlaps boot_docs before invoking ghcjvm.compiler.Main."""
        src = (ROOT / "scripts" / "build_testsuite_closure_jar.py").read_text(encoding="utf-8")
        self.assertIn("boot_names = {p.name for p in boot_docs}", src)
        self.assertIn("if p.name not in boot_names", src)

    def test_negative_malformed_index_fails_closed(self) -> None:
        """Negative (-): malformed bootlib.index.json in prefix still exits 1
        without fabricating closure docs."""
        with tempfile.TemporaryDirectory() as td:
            prefix = Path(td)
            share = prefix / "share" / "ghc-jvm"
            share.mkdir(parents=True)
            (share / "bootlib.index.json").write_text("{corrupt", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                btcj._boot_doc_paths(prefix)
            self.assertEqual(ctx.exception.code, 1)


if __name__ == "__main__":
    unittest.main()
