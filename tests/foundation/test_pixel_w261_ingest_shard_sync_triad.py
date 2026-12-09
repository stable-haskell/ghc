# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W261 pixel ingest paper-cuts in
``scripts/pixel_auto_ingest.py`` (and the downstream cluster analyzer in
``scripts/analyze_pixel_clusters.py``):

1. ``shutil.SameFileError`` when ``--host local`` and ``--remote-junit``
   already points at ``--local-dir/junit.xml`` (regression), including
   path-alias spellings and the sibling ``summary.txt`` fetch.
2. ``--source-way normal`` auto-mapping when ``--way O2``/``O1``/``opt``
   is given without an explicit override, applied cleanly up front
   (tally filter, ingest argv, and dry-run all agree).
3. ``--shard-xml`` multi-shard merge ingestion: repeatable shard
   JUnits merge deterministically (FAIL-wins dedupe) into one document
   that ingests as a single run and tallies identically in the cluster
   analyzer's multi-shard path.

Positive (+): same-file skip preserves content; distinct files still
copy; auto-map for O2/O1/opt (and no remap for ``normal``); explicit
``--source-way`` always wins; shard union/dedupe tallies match between
``pixel_auto_ingest.summarize_junit`` and
``analyze_pixel_clusters.parse_junit_tallies_multi``.

Negative (-): missing local junit/summary inputs fail closed or stay
best-effort exactly as before; unknown ``--way``/``--source-way`` and
empty ``--shard-xml`` values refuse; malformed, nameless, empty, and
missing shards raise ``ValueError`` (ingestor) / ``StoreError``
(analyzer) with no partial merged output.
"""

from __future__ import annotations

import contextlib
import importlib.util
import io
import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


pai = _load("pixel_auto_ingest")
apc = _load("analyze_pixel_clusters")

SHARD_A = """<?xml version="1.0"?>
<testsuite tests="3">
  <testcase classname="normal" name="a1(normal)"/>
  <testcase classname="normal" name="dup(normal)"/>
  <testcase classname="normal" name="a2(normal)"><skipped/></testcase>
</testsuite>
"""
SHARD_B = """<?xml version="1.0"?>
<testsuite tests="3">
  <testcase classname="normal" name="dup(normal)"><failure type="Unexpected failure">bad</failure></testcase>
  <testcase classname="normal" name="b1(normal)"><failure type="Unexpected pass">yay</failure></testcase>
  <testcase classname="normal" name="b2(normal)"><failure type="Expected fail">known</failure></testcase>
</testsuite>
"""
# Union of A+B with FAIL-wins on dup: a1 PASS, dup FAIL, a2 skipped,
# b1 unexpected_pass, b2 expected.
MERGED_TALLY = {"testcases": 5, "passed": 1, "failed": 1,
                "unexpected_pass": 1, "skipped": 1, "expected": 1}


def _ok_run(argv=None, stdout=""):
    del argv
    return subprocess.CompletedProcess(args=[], returncode=0,
                                       stdout=stdout, stderr="")


class IngestSyncBase(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="w261-ingest-"))
        self.addCleanup(self._rmtree)
        self.local_dir = self.tmp / "local"
        self.local_dir.mkdir(parents=True)
        self.catalog = self.tmp / "catalog.json"
        self.catalog.write_text('{"tests": []}\n', encoding="utf-8")
        self.store = self.tmp / "store.json"
        patch = mock.patch.dict(os.environ, {
            pai.STORE_ENV_VAR: str(self.store),
            pai.CATALOG_ENV_VAR: str(self.catalog)})
        patch.start()
        self.addCleanup(patch.stop)

    def _rmtree(self):
        for child in sorted(self.tmp.rglob("*"), reverse=True):
            try:
                if child.is_symlink() or child.is_file():
                    child.unlink()
                elif child.is_dir():
                    child.rmdir()
            except OSError:
                pass
        try:
            self.tmp.rmdir()
        except OSError:
            pass

    def run_main(self, argv, side_effect=None):
        out, err = io.StringIO(), io.StringIO()
        seen = []

        def fake(argv_, **kw):
            seen.append(list(argv_))
            return _ok_run()

        with mock.patch.object(pai.subprocess, "run",
                               side_effect=side_effect or fake):
            with contextlib.redirect_stdout(out), \
                    contextlib.redirect_stderr(err):
                code = pai.main(argv)
        return code, out.getvalue(), err.getvalue(), seen

    def base_argv(self, **kw):
        argv = ["--host", "local",
                "--remote-junit", kw.get("remote", str(self.local_dir / "junit.xml")),
                "--variant", "temurin-jar",
                "--way", kw.get("way", "normal"),
                "--local-dir", str(self.local_dir),
                "--skip-dashboard-refresh"]
        if kw.get("source_way") is not None:
            argv += ["--source-way", kw["source_way"]]
        for shard in kw.get("shards", ()):
            argv += ["--shard-xml", str(shard)]
        return argv


class SameFileTriad(IngestSyncBase):
    def test_regression_same_file_fetch_junit_no_samefileerror(self):
        dest = self.local_dir / "junit.xml"
        dest.write_text(SHARD_A, encoding="utf-8")
        pai.fetch_junit("local", str(dest), dest)
        self.assertEqual(dest.read_text(encoding="utf-8"), SHARD_A)
        # Path-alias spelling of the same file also skips the copy.
        alias = self.local_dir / ".." / "local" / "junit.xml"
        pai.fetch_junit("local", str(alias), dest)
        self.assertEqual(dest.read_text(encoding="utf-8"), SHARD_A)
        # Symlink alias resolves to the same file too.
        link = self.tmp / "link-junit.xml"
        link.symlink_to(dest)
        pai.fetch_junit("local", str(link), dest)
        self.assertEqual(dest.read_text(encoding="utf-8"), SHARD_A)

    def test_regression_same_file_summary_fetch_preserves_source(self):
        src = self.local_dir / "summary.txt"
        src.write_text("SUMMARY ok\n", encoding="utf-8")
        self.assertTrue(pai.fetch_summary_optional(
            "local", str(self.local_dir / "junit.xml"), src))
        self.assertEqual(src.read_text(encoding="utf-8"), "SUMMARY ok\n")

    def test_regression_main_local_same_file_ingests(self):
        dest = self.local_dir / "junit.xml"
        dest.write_text(SHARD_A, encoding="utf-8")
        code, out, _err, seen = self.run_main(self.base_argv())
        self.assertEqual(code, 0)
        result = json.loads(out.strip().splitlines()[-1])
        self.assertEqual(result["testcases"], 3)
        self.assertTrue(any("ingest" in c for c in seen))

    def test_positive_distinct_local_file_still_copies(self):
        src = self.tmp / "elsewhere.xml"
        src.write_text(SHARD_B, encoding="utf-8")
        dest = self.local_dir / "junit.xml"
        pai.fetch_junit("local", str(src), dest)
        self.assertEqual(dest.read_text(encoding="utf-8"), SHARD_B)

    def test_negative_missing_local_junit_fails_closed(self):
        with self.assertRaises(SystemExit):
            pai.fetch_junit("local", str(self.tmp / "nope.xml"),
                            self.local_dir / "junit.xml")

    def test_negative_missing_local_summary_stays_best_effort(self):
        self.assertFalse(pai.fetch_summary_optional(
            "local", str(self.tmp / "nope" / "junit.xml"),
            self.local_dir / "summary.txt"))


class SourceWayTriad(IngestSyncBase):
    def test_positive_resolve_source_way_auto_maps(self):
        self.assertEqual(pai.resolve_source_way("O2", None), "normal")
        self.assertEqual(pai.resolve_source_way("O1", None), "normal")
        self.assertEqual(pai.resolve_source_way("opt", None), "normal")
        self.assertEqual(pai.resolve_source_way("-O", None), "normal")
        self.assertEqual(pai.resolve_source_way("-O1", None), "normal")
        self.assertEqual(pai.resolve_source_way("normal", None), "normal")
        self.assertEqual(pai.resolve_source_way("optasm", None), "optasm")
        self.assertEqual(pai.resolve_source_way("threaded2_O2", None),
                         "threaded2")

    def test_positive_explicit_source_way_overrides_auto_map(self):
        self.assertEqual(pai.resolve_source_way("O2", "O2"), "O2")
        self.assertEqual(pai.resolve_source_way("opt", "opt"), "opt")
        self.assertEqual(pai.resolve_source_way("O2", "threaded2"),
                         "threaded2")
        self.assertEqual(pai.resolve_source_way("normal", "O1"), "opt")

    def test_regression_main_o2_dry_run_shows_source_way_normal_once(self):
        for way, facet in (("O2", "O2"), ("O1", "opt"), ("opt", "opt")):
            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                code = pai.main(self.base_argv(way=way) + ["--dry-run"])
            self.assertEqual(code, 0)
            text = out.getvalue()
            self.assertIn("WAY=%s" % facet, text)
            self.assertIn("SOURCE_WAY=normal", text)
            self.assertEqual(text.count("--source-way normal"), 1)

    def test_regression_main_o2_ingest_argv_carries_source_way(self):
        dest = self.local_dir / "junit.xml"
        dest.write_text(SHARD_A, encoding="utf-8")
        code, out, _err, seen = self.run_main(self.base_argv(way="O2"))
        self.assertEqual(code, 0)
        result = json.loads(out.strip().splitlines()[-1])
        self.assertEqual(result["way"], "O2")
        ingest_cmd = next(c for c in seen if "ingest" in c)
        self.assertEqual(ingest_cmd.count("--source-way"), 1)
        idx = ingest_cmd.index("--source-way")
        self.assertEqual(ingest_cmd[idx + 1], "normal")

    def test_positive_opt_labeled_evidence_falls_back_to_facet_way(self):
        # Evidence genuinely labeled ``opt`` (no normal entries): the
        # auto-map must not refuse a valid opt run; ingest argv drops
        # the auto-mapped --source-way instead of filtering stalely.
        dest = self.local_dir / "junit.xml"
        dest.write_text("""<?xml version="1.0"?>
<testsuite><testcase classname="opt" name="x(opt)"/></testsuite>
""", encoding="utf-8")
        code, out, _err, seen = self.run_main(self.base_argv(way="opt"))
        self.assertEqual(code, 0)
        result = json.loads(out.strip().splitlines()[-1])
        self.assertEqual(result["source_way"], "opt")
        ingest_cmd = next(c for c in seen if "ingest" in c)
        self.assertNotIn("--source-way", ingest_cmd)

    def test_positive_explicit_source_way_not_remapped_in_main(self):
        dest = self.local_dir / "junit.xml"
        dest.write_text("""<?xml version="1.0"?>
<testsuite><testcase classname="O2" name="x(O2)"/></testsuite>
""", encoding="utf-8")
        code, _out, _err, seen = self.run_main(
            self.base_argv(way="O2", source_way="O2"))
        self.assertEqual(code, 0)
        ingest_cmd = next(c for c in seen if "ingest" in c)
        self.assertNotIn("--source-way", ingest_cmd)

    def test_negative_unknown_ways_fail_closed(self):
        dest = self.local_dir / "junit.xml"
        dest.write_text(SHARD_A, encoding="utf-8")
        with contextlib.redirect_stdout(io.StringIO()):
            with self.assertRaises(SystemExit):
                pai.main(self.base_argv(way="bogus"))
            with self.assertRaises(SystemExit):
                pai.main(self.base_argv(source_way="bogus"))


class ShardMergeTriad(IngestSyncBase):
    def _write_shards(self):
        a = self.tmp / "shard-a.xml"
        a.write_text(SHARD_A, encoding="utf-8")
        b = self.tmp / "shard-b.xml"
        b.write_text(SHARD_B, encoding="utf-8")
        return a, b

    def test_positive_merge_shard_junits_union_fail_wins(self):
        a, b = self._write_shards()
        merged = self.tmp / "merged.xml"
        pai.merge_shard_junits([b, a], merged)
        self.assertEqual(pai.summarize_junit(merged, "normal"),
                         MERGED_TALLY)
        self.assertEqual(apc.parse_junit_tallies(merged), MERGED_TALLY)
        self.assertEqual(apc.parse_junit_tallies_multi([b, a]),
                         MERGED_TALLY)
        # Byte-stable re-merge (deterministic sorted winners).
        again = self.tmp / "merged2.xml"
        pai.merge_shard_junits([a, b], again)
        self.assertEqual(merged.read_bytes(), again.read_bytes())

    def test_regression_merge_onto_input_path_does_not_truncate(self):
        a, b = self._write_shards()
        pai.merge_shard_junits([a, b], a)
        self.assertEqual(pai.summarize_junit(a, "normal"), MERGED_TALLY)

    def test_regression_main_shard_xml_merges_and_ingests(self):
        a, b = self._write_shards()
        argv = ["--host", "local", "--variant", "temurin-jar",
                "--way", "O2", "--local-dir", str(self.local_dir),
                "--skip-dashboard-refresh",
                "--shard-xml", str(a), "--shard-xml", str(b)]
        code, out, _err, seen = self.run_main(argv)
        self.assertEqual(code, 0)
        result = json.loads(out.strip().splitlines()[-1])
        self.assertEqual(result["testcases"], MERGED_TALLY["testcases"])
        self.assertEqual(result["passed"], MERGED_TALLY["passed"])
        self.assertEqual(result["failed"], MERGED_TALLY["failed"])
        self.assertEqual(len(result["shard_xml"]), 2)
        self.assertEqual(result["source_way"], "normal")
        merged = self.local_dir / "junit.xml"
        self.assertEqual(apc.parse_junit_tallies_multi([a, b]),
                         pai.summarize_junit(merged, "normal"))
        ingest_cmd = next(c for c in seen if "ingest" in c)
        idx = ingest_cmd.index("--source-way")
        self.assertEqual(ingest_cmd[idx + 1], "normal")

    def test_positive_remote_junit_optional_with_shards_dry_run(self):
        a, b = self._write_shards()
        out = io.StringIO()
        argv = ["--host", "local", "--variant", "temurin-jar",
                "--way", "O2", "--local-dir", str(self.local_dir),
                "--shard-xml", str(a), "--shard-xml", str(b), "--dry-run"]
        with contextlib.redirect_stdout(out):
            self.assertEqual(pai.main(argv), 0)
        text = out.getvalue()
        self.assertIn("MERGE", text)
        self.assertIn("SOURCE_WAY=normal", text)

    def test_negative_merge_fail_closed_no_partial_output(self):
        a, _b = self._write_shards()
        cases = {
            "empty-list": [],
            "missing": [str(self.tmp / "missing.xml")],
            "malformed": None,
            "nameless": None,
            "zero": None,
        }
        malformed = self.tmp / "malformed.xml"
        malformed.write_text("<testsuite><testcase name=\"x\">",
                             encoding="utf-8")
        cases["malformed"] = [str(malformed)]
        nameless = self.tmp / "nameless.xml"
        nameless.write_text("<testsuite><testcase name=\" \"/></testsuite>",
                            encoding="utf-8")
        cases["nameless"] = [str(nameless)]
        zero = self.tmp / "zero.xml"
        zero.write_text("<testsuite></testsuite>", encoding="utf-8")
        cases["zero"] = [str(zero)]
        cases["mixed-good-bad"] = [str(a), str(malformed)]
        for label, paths in cases.items():
            with self.subTest(label=label):
                merged = self.tmp / ("merged-" + label + ".xml")
                with self.assertRaises(ValueError):
                    pai.merge_shard_junits(paths, merged)
                self.assertFalse(merged.exists())
                with self.assertRaises(apc.StoreError):
                    apc.parse_junit_tallies_multi(paths)

    def test_negative_parser_refuses_empty_shard_value(self):
        with contextlib.redirect_stdout(io.StringIO()):
            with self.assertRaises(SystemExit):
                pai.main(self.base_argv(shards=[""]))


if __name__ == "__main__":
    unittest.main()
