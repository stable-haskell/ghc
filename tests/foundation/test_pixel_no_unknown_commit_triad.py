"""INV-QUAL-007 triad: pixel-matrix ingest never emits UNKNOWN commits.

Regression: ``testsuite_pixel_matrix.py ingest --from-runtests`` previously
defaulted ``--commit`` to ``"UNKNOWN"``, leaking literal ``UNKNOWN`` labels
into ``testsuite-pixel-normal.json`` and ``testsuite-pixel-normal.html``.
Positive (+): omitting ``--commit`` auto-resolves git HEAD, and explicit valid
commit SHAs/release tags pass through verbatim; the live store holds zero
``UNKNOWN`` commits.
Negative (-): explicit ``--commit UNKNOWN`` (any case) is refused fail-closed.
"""

from __future__ import annotations

import json
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import testsuite_pixel_matrix as tpm  # noqa: E402


class PixelNoUnknownCommitTriadTest(unittest.TestCase):
    def test_regression_no_unknown_commits_in_live_store(self) -> None:
        store = json.loads(
            (REPO / "docs" / "reports" / "testsuite-pixel-normal.json")
            .read_text(encoding="utf-8")
        )
        unknown = [
            r.get("run_id")
            for r in store.get("runs", [])
            if str(r.get("commit", "")).strip().upper() == "UNKNOWN"
        ]
        self.assertEqual(unknown, [], f"UNKNOWN commits found: {unknown}")

    def test_positive_auto_resolves_head_and_preserves_explicit(self) -> None:
        auto = tpm._resolve_ingest_commit(None, target="temurin-jar")
        self.assertTrue(auto and auto.upper() != "UNKNOWN")
        self.assertEqual(
            tpm._resolve_ingest_commit("abc123456", target="temurin-jar"),
            "abc123456",
        )
        self.assertEqual(
            tpm._resolve_ingest_commit("stock-ghc-9.14.1", target="stock"),
            "stock-ghc-9.14.1",
        )

    def test_negative_refuses_literal_unknown_commit(self) -> None:
        for bad in ("UNKNOWN", "unknown", " Unknown "):
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):
                    tpm._resolve_ingest_commit(bad, target="temurin-jar")


if __name__ == "__main__":
    unittest.main()
