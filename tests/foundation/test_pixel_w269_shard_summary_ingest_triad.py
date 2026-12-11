# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: shard JUnit ingest never reuses stale summary.txt."""

import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import pixel_auto_ingest  # noqa: E402

CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

SHARD1_XML = """<?xml version="1.0" encoding="utf-8"?>
<testsuite tests="1" failures="0" errors="0" skipped="0">
  <testcase classname="normal" name="arith001(normal)" />
</testsuite>
"""
SHARD2_XML = """<?xml version="1.0" encoding="utf-8"?>
<testsuite tests="1" failures="0" errors="0" skipped="0">
  <testcase classname="normal" name="arith002(normal)" />
</testsuite>
"""

def _summary(ts, dur, total, cases, exp_pass):
    return (
        f"\nSUMMARY for test run started at {ts} \n"
        f"{dur} spent to go through\n"
        f"   {total} total tests, which gave rise to\n"
        f"   {cases} test cases, of which\n"
        f"       0 were skipped\n"
        f"       0 had missing libraries\n\n"
        f"   {exp_pass} expected passes\n"
        f"       0 expected failures\n\n"
        f"       0 caused framework failures\n"
        f"       0 caused framework warnings\n"
        f"       0 unexpected passes\n"
        f"       0 unexpected failures\n"
        f"       0 unexpected stat failures\n"
        f"       0 fragile tests\n"
    )


class ShardSummaryIngestTriadTests(unittest.TestCase):
    def _run_ingest(self, td: Path, s1_sum=None, s2_sum=None) -> dict:
        s1, s2 = td / "s1" / "junit.xml", td / "s2" / "junit.xml"
        s1.parent.mkdir(parents=True)
        s2.parent.mkdir(parents=True)
        s1.write_text(SHARD1_XML, encoding="utf-8")
        s2.write_text(SHARD2_XML, encoding="utf-8")
        if s1_sum:
            (s1.parent / "summary.txt").write_text(s1_sum, encoding="utf-8")
        if s2_sum:
            (s2.parent / "summary.txt").write_text(s2_sum, encoding="utf-8")
        local_dir = td / "out"
        local_dir.mkdir()
        (local_dir / "summary.txt").write_text(
            _summary("Tue Dec  8 23:36:19 2026", "4:40:11.0", 9999, 9999, 6421),
            encoding="utf-8",
        )
        store = td / "store.json"
        import os
        sv, cv = pixel_auto_ingest.STORE_ENV_VAR, pixel_auto_ingest.CATALOG_ENV_VAR
        old_env = {k: os.environ.get(k) for k in (sv, cv)}
        os.environ[sv] = str(store)
        os.environ[cv] = str(CATALOG)
        try:
            rc = pixel_auto_ingest.main([
                "--host", "local", "--shard-xml", str(s1), "--shard-xml", str(s2),
                "--variant", "temurin-jar", "--way", "normal",
                "--commit", "abc123456", "--local-dir", str(local_dir),
                "--skip-dashboard-refresh",
            ])
        finally:
            for k, v in old_env.items():
                if v is None:
                    os.environ.pop(k, None)
                else:
                    os.environ[k] = v
        self.assertEqual(rc, 0)
        return json.loads(store.read_text(encoding="utf-8"))

    def test_regression_shard_ingest_drops_stale_sibling_summary(self):
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp)
            data = self._run_ingest(td)
            self.assertFalse((td / "out" / "summary.txt").exists())
            run = data["runs"][0]
            self.assertNotIn("6421 expected passes", run.get("summary_text", ""))

    def test_positive_shard_ingest_sums_shard_summaries(self):
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp)
            data = self._run_ingest(
                td,
                _summary("Wed Dec  9 17:00:00 2026", "0:10:00", 5, 6, 4),
                _summary("Wed Dec  9 17:00:02 2026", "0:12:00", 7, 8, 6),
            )
            stxt = data["runs"][0].get("summary_text", "")
            self.assertIn("merged 2 shards", stxt)
            self.assertIn("10 expected passes", stxt)
            self.assertNotIn("6421 expected passes", stxt)

    def test_positive_flat_dir_stem_summaries_merge(self):
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp)
            s1, s2 = td / "shard-1.xml", td / "shard-2.xml"
            s1.write_text(SHARD1_XML, encoding="utf-8")
            s2.write_text(SHARD2_XML, encoding="utf-8")
            (td / "shard-1.summary.txt").write_text(
                _summary("Fri Dec 11 11:45:41 2026", "1:14:51", 5, 6, 4),
                encoding="utf-8",
            )
            (td / "shard-2.summary.txt").write_text(
                _summary("Fri Dec 11 12:10:17 2026", "1:18:26", 7, 8, 6),
                encoding="utf-8",
            )
            local_dir = td / "out"
            local_dir.mkdir()
            store = td / "store.json"
            import os
            sv, cv = pixel_auto_ingest.STORE_ENV_VAR, pixel_auto_ingest.CATALOG_ENV_VAR
            old_env = {k: os.environ.get(k) for k in (sv, cv)}
            os.environ[sv] = str(store)
            os.environ[cv] = str(CATALOG)
            try:
                rc = pixel_auto_ingest.main([
                    "--host", "local", "--shard-xml", str(s1), "--shard-xml", str(s2),
                    "--variant", "temurin-jar", "--way", "normal",
                    "--commit", "def789012", "--local-dir", str(local_dir),
                    "--skip-dashboard-refresh",
                ])
            finally:
                for k, v in old_env.items():
                    if v is None:
                        os.environ.pop(k, None)
                    else:
                        os.environ[k] = v
            self.assertEqual(rc, 0)
            data = json.loads(store.read_text(encoding="utf-8"))
            stxt = data["runs"][0].get("summary_text", "")
            self.assertIn("merged 2 shards", stxt)
            self.assertIn("10 expected passes", stxt)

    def test_negative_conflicting_summary_flags_refuse(self):
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp)
            j = td / "j.xml"
            j.write_text(SHARD1_XML, encoding="utf-8")
            s = td / "s.txt"
            s.write_text("empty", encoding="utf-8")
            p = subprocess.run([
                sys.executable, str(REPO / "scripts" / "testsuite_pixel_matrix.py"),
                "ingest", "--catalog", str(CATALOG), "--from-runtests", str(j),
                "--runtests-summary", str(s), "--no-runtests-summary",
                "--target", "temurin-jar", "--way", "normal",
                "--out", str(td / "out.json"),
            ], capture_output=True, text=True, timeout=30)
            self.assertNotEqual(p.returncode, 0)
            self.assertIn("conflicts", p.stderr)


if __name__ == "__main__":
    unittest.main()
