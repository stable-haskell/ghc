#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""F20-INDEX-NULL: truthful not-used index and hashed empty 01-index stamp.

No compiler build. Does not treat the empty stamp as a CI Hackage index.
"""
from __future__ import annotations

import hashlib
import io
import json
import tarfile
import unittest
from gzip import GzipFile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SOURCES = ROOT / "sources/manifest.json"
NIX = ROOT / "nix/native-ghc.nix"
STAGE1 = ROOT / "tests/provenance/fixtures/ghc-src/cabal.project.stage1"
STAGE2 = ROOT / "tests/provenance/fixtures/ghc-src/cabal.project.stage2.common"
ARTIFACT = ROOT / "artifacts/native-ghc/manifest.json"
SCHEMA = ROOT / "schemas/source-manifest.schema.json"

EMPTY_TAR_SHA256 = "84ff92691f909a05b224e1c56abb4864f01b4f8e3c854e4bb4c7baf1d3f6d652"
EMPTY_TAR_BYTES = 10240


def empty_01_index_tar() -> bytes:
    buf = io.BytesIO()
    with tarfile.open(fileobj=buf, mode="w") as tar:
        pass
    return buf.getvalue()


class IndexNotUsedTests(unittest.TestCase):
    def test_stage2_uses_no_repository(self) -> None:
        stage2 = STAGE2.read_text(encoding="utf-8")
        self.assertIn("active-repositories: :none", stage2)
        stage1 = STAGE1.read_text(encoding="utf-8")
        self.assertNotIn("active-repositories: :none", stage1)

    def test_stage1_empty_stamp_is_makefile_prereq_not_index(self) -> None:
        nix = NIX.read_text(encoding="utf-8")
        self.assertIn(
            'tarfile.open("_build/packages/hackage.haskell.org/01-index.tar.gz", "w:gz").close()',
            nix,
        )
        self.assertIn("without cabal update", nix)
        self.assertIn("stamp", nix.lower())

    def test_actual_empty_archive_hash_matches_manifest(self) -> None:
        payload = empty_01_index_tar()
        self.assertEqual(len(payload), EMPTY_TAR_BYTES)
        self.assertEqual(payload, b"\0" * EMPTY_TAR_BYTES)
        digest = hashlib.sha256(payload).hexdigest()
        self.assertEqual(digest, EMPTY_TAR_SHA256)
        with tarfile.open(fileobj=io.BytesIO(payload), mode="r") as tar:
            self.assertEqual(tar.getnames(), [])
        sources = json.loads(SOURCES.read_text(encoding="utf-8"))
        stamp = next(s for s in sources["sources"] if s["id"] == "empty-01-index-stamp")
        self.assertEqual(stamp["sha256"], digest)
        self.assertEqual(stamp["kind"], "empty-archive-stamp")
        self.assertEqual(stamp["classification"], "makefile-stamp")
        self.assertIsNone(stamp["nar_hash"])
        self.assertIn("not a hackage index", stamp["notes"].lower())
        self.assertIn("mtime", stamp["notes"].lower())

    def test_recipe_gzip_has_zero_members_and_unpinned_mtime(self) -> None:
        payload = empty_01_index_tar()
        out = io.BytesIO()
        with GzipFile(filename="01-index.tar", fileobj=out, mode="wb", mtime=0) as gz:
            gz.write(payload)
        pinned = out.getvalue()
        live = io.BytesIO()
        with GzipFile(filename="01-index.tar", fileobj=live, mode="wb") as gz:
            gz.write(payload)
        live_bytes = live.getvalue()
        self.assertNotEqual(hashlib.sha256(live_bytes).hexdigest(), hashlib.sha256(pinned).hexdigest())
        with tarfile.open(fileobj=io.BytesIO(pinned), mode="r:gz") as tar:
            self.assertEqual(tar.getnames(), [])
        sources = json.loads(SOURCES.read_text(encoding="utf-8"))
        stamp = next(s for s in sources["sources"] if s["id"] == "empty-01-index-stamp")
        self.assertNotEqual(stamp["sha256"], hashlib.sha256(pinned).hexdigest())
        self.assertEqual(stamp["sha256"], hashlib.sha256(payload).hexdigest())

    def test_cabal_index_state_is_not_the_ci_hackage_index(self) -> None:
        sources = json.loads(SOURCES.read_text(encoding="utf-8"))
        idx = next(s for s in sources["sources"] if s["id"] == "cabal-index-state")
        self.assertEqual(idx["classification"], "not-used")
        self.assertEqual(idx["kind"], "cabal-index-state")
        self.assertIsNone(idx["sha256"])
        self.assertIsNone(idx["nar_hash"])
        self.assertEqual(idx["version"], "2025-10-26T19:17:08Z")
        notes = idx["notes"].lower()
        self.assertIn("not-used", idx["role"])
        self.assertIn("does not consume", notes)
        self.assertIn("active-repositories: :none", idx["notes"])
        self.assertNotEqual(idx["role"], "cabal-hackage-index")

    def test_artifact_manifest_records_not_used_and_empty_stamp(self) -> None:
        artifact = json.loads(ARTIFACT.read_text(encoding="utf-8"))
        by_id = {item["id"]: item for item in artifact["inputs"]}
        self.assertEqual(by_id["cabal-index-state"]["kind"], "not-used")
        self.assertIn("not-used", by_id["cabal-index-state"]["identity"])
        self.assertIn(":none", by_id["cabal-index-state"]["identity"])
        self.assertEqual(by_id["empty-01-index-stamp"]["kind"], "makefile-stamp")
        self.assertIn(EMPTY_TAR_SHA256, by_id["empty-01-index-stamp"]["identity"])
        self.assertIn("not a drv input", by_id["empty-01-index-stamp"]["identity"])

    def test_schema_allows_not_used_and_empty_archive_stamp(self) -> None:
        schema = json.loads(SCHEMA.read_text(encoding="utf-8"))
        kinds = schema["properties"]["sources"]["items"]["properties"]["kind"]["enum"]
        self.assertIn("cabal-index-state", kinds)
        self.assertIn("empty-archive-stamp", kinds)
        self.assertIn("not-used", kinds)
        classification = schema["properties"]["sources"]["items"]["properties"]["classification"]
        self.assertEqual(set(classification["enum"]), {"not-used", "makefile-stamp"})


if __name__ == "__main__":
    unittest.main()
