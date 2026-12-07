#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Pixel ``w180``
auto-ingest ``P0 #1`` slice: canonical ways/variants and fail-closed
malformed JUnit handling in ``scripts/pixel_auto_ingest.py``.

Defects (all in the pre-ingest validation/normalization seam, found by
comparing ``pixel_auto_ingest.py`` against its two contracts --
``scripts/testsuite_pixel_matrix.py`` (ingest + storage) and
``scripts/run_upstream_runtests.py`` (``normalize_way``)):

1. Raw ``--way -O``/``-O1``/``O1`` spellings were passed verbatim into
   ``--way``, the tally filter, the stored facet, and the report, while
   the runner normalizes all three to the repo-level optimized way
   ``opt`` and the matrix stores the facet verbatim.  Each raw spelling
   forked a second facet next to ``opt`` (zero deltas, split columns).
2. ``summarize_junit`` parsed with a strict ``ET.parse`` while the
   ingestor strips XML-1.0-illegal control bytes first (Note [JUnit
   control-byte sanitization]): a run whose compiler output carried ANSI
   escapes (e.g. a per-test ``-fdiagnostics-color=always``) was refused
   here that the ingestor itself accepts.
3. The tally counted *every* testcase regardless of way while the
   ingestor filters to one facet way, so a mixed-way file tallied a
   different population than the stored facet (and its deltas).
4. ``facet_counts`` compared the legacy ``stock-ghc-oracle`` label
   verbatim while the ingestor stores it canonicalized as ``stock``,
   so deltas against the previous ``stock`` run read zero.
5. Whitespace-only testcase names and namespaced
   (``{ns}testcase``/``{ns}testsuite``) producers were miscounted or
   misrefused instead of failing/validating closed on local names.

Fix: ``normalize_way``/``canonical_variant`` plus a way-filtered,
sanitized, namespace-aware ``summarize_junit`` (see Note [W180 way
normalization] in ``scripts/pixel_auto_ingest.py``).

Scope: the auto-ingest seam only, via hermetic ``--host local`` runs
with a mocked ``subprocess.run`` (no live SSH, no real ingest).  Diff
against the checked-in w179 triad pins the shared shapes unchanged.
"""

from __future__ import annotations

import io
import json
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
sys.path.insert(0, str(SCRIPTS))

import pixel_auto_ingest as ingest

SAMPLE_JUNIT = """<?xml version="1.0" encoding="UTF-8"?>
<testsuite name="ghc-tests" tests="4">
  <testcase classname="normal" name="t1(normal)" time="0.1"/>
  <testcase classname="opt" name="t2(opt)" time="0.2"><failure type="unexpected failure" message="x">boom</failure></testcase>
  <testcase classname="opt" name="t3(opt)" time="0.1"><failure type="Unexpected pass" message="x">yay</failure></testcase>
  <testcase classname="normal" name="t4(normal)" time="0.0"><skipped/></testcase>
</testsuite>
"""

SAMPLE_OPT_JUNIT = """<?xml version="1.0" encoding="UTF-8"?>
<testsuite name="ghc-tests" tests="2">
  <testcase classname="normal" name="t1(normal)" time="0.1"/>
  <testcase classname="normal" name="t2(normal)" time="0.2"><failure type="unexpected failure" message="x">boom</failure></testcase>
</testsuite>
"""


class W180Base(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w180-plan-"))
        (cls.tmp / "junit").mkdir(exist_ok=True)

    def write(self, name: str, text: str) -> Path:
        path = self.tmp / "junit" / name
        path.write_bytes(text.encode("utf-8"))
        return path

    @staticmethod
    def ok_run(argv=None, stdout=""):
        del argv
        return subprocess.CompletedProcess(
            args=[], returncode=0, stdout=stdout, stderr="")

    def run_main(self, argv, env_extra=None, run_side_effect=None):
        import os
        env = dict(os.environ)
        env.update(env_extra or {})
        with mock.patch.object(
                ingest.subprocess, "run",
                side_effect=run_side_effect) as run_mock, \
                mock.patch.dict(os.environ, env, clear=False):
            out, err = io.StringIO(), io.StringIO()
            with redirect_stdout(out), redirect_stderr(err):
                code = ingest.main(argv)
        return code, out.getvalue(), err.getvalue(), run_mock


class RegressionTests(W180Base):
    """The exact pre-fix failure modes, pinned so they cannot return."""

    def test_way_alias_ingest_carries_canonical_opt(self) -> None:
        # Pre-fix `--way -O1` flowed verbatim into the INGEST argv, the
        # stored facet, and the report (a forked `-O1` facet next to
        # `opt`).  Now every alias spell lands on the canonical key.
        for raw in ("-O", "-O1", "O1"):
            # NB: `-O` spellings need the `--way=` form: argparse reads
            # a bare `-O` next token as an option flag.
            code, out, _err, _mock = self.run_main(
                ["--host", "local", "--remote-junit", "/x/j.xml",
                 "--variant", "temurin-jar", "--way=%s" % raw,
                 "--local-dir",
                 str(self.tmp / ("dry-" + raw.replace("-", "m"))),
                 "--dry-run"])
            self.assertEqual(code, 0, raw)
            ingest_line = next(
                line for line in out.splitlines()
                if line.startswith("INGEST:"))
            self.assertIn("--way opt", ingest_line, raw)
            self.assertNotIn("--way %s" % raw, ingest_line, raw)
            way_line = next(
                line for line in out.splitlines()
                if line.startswith("WAY="))
            self.assertEqual(way_line, "WAY=opt", raw)

    def test_control_bytes_validate_like_the_ingestor(self) -> None:
        # Pre-fix a strict ET.parse refused JUnit carrying raw ANSI
        # escapes that the ingestor (control-byte sanitization) accepts.
        dirty = self.write(
            "ansi.xml",
            '<?xml version="1.0" encoding="UTF-8"?>\n'
            '<testsuite name="g">\n'
            '  <testcase classname="normal" name="T24172(normal)">'
            '<failure type="unexpected failure" message="x">'
            '\x1b[;1mred\x1b[0m</failure></testcase>\n'
            '</testsuite>\n')
        tallies = ingest.summarize_junit(dirty, "normal")
        self.assertEqual(tallies["testcases"], 1)
        self.assertEqual(tallies["failed"], 1)

    def test_way_filter_matches_the_stored_facet(self) -> None:
        # Pre-fix the tally counted every way while the ingestor stores
        # one facet: a mixed-way file tallied 4 here but ingested 2.
        path = self.write("mixed.xml", SAMPLE_JUNIT)
        self.assertEqual(ingest.summarize_junit(path)["testcases"], 4)
        normal = ingest.summarize_junit(path, "normal")
        self.assertEqual(
            normal, {"testcases": 2, "passed": 1, "failed": 0,
                     "unexpected_pass": 0, "skipped": 1, "expected": 0})
        opt = ingest.summarize_junit(path, "opt")
        self.assertEqual(
            opt, {"testcases": 2, "passed": 0, "failed": 1,
                  "unexpected_pass": 1, "skipped": 0, "expected": 0})

    def test_legacy_oracle_deltas_hit_the_stock_run(self) -> None:
        # Pre-fix `facet_counts` compared `stock-ghc-oracle` verbatim
        # while the ingestor stores it as `stock`: deltas read zero.
        store = self.tmp / "store.json"
        store.write_text(json.dumps({
            "schema": 1,
            "runs": [{"run_id": "r1", "commit": "old",
                      "timestamp": "2026-01-01T00:00:00+00:00",
                      "target": "stock", "way": "normal",
                      "outcomes": {"a": "PASS"}}]}), encoding="utf-8")
        self.assertEqual(
            ingest.facet_counts(store, "stock-ghc-oracle", "normal"),
            {"passed": 1, "failed": 0, "unexpected_pass": 0})

    def test_namespaced_producer_validates_on_local_names(self) -> None:
        # Pre-fix a `{ns}testsuite` root misrefused as a wrong root and
        # `{ns}testcase` entries tallied zero.
        path = self.write(
            "ns.xml",
            '<?xml version="1.0" encoding="UTF-8"?>\n'
            '<testsuite xmlns="http://example.invalid/junit" name="g">\n'
            '  <testcase classname="normal" name="t1(normal)"/>\n'
            '</testsuite>\n')
        # ElementTree reports the resolved `{ns}testsuite` tag; the
        # local-name comparison must still accept the document.
        self.assertEqual(
            ingest.summarize_junit(path, "normal")["testcases"], 1)


class PositiveTests(W180Base):
    """Valid canonical traffic keeps working end to end."""

    def test_aliases_canonicalize_without_changing_known_ways(self) -> None:
        self.assertEqual(ingest.normalize_way("-O"), "opt")
        self.assertEqual(ingest.normalize_way("-O1"), "opt")
        self.assertEqual(ingest.normalize_way("O1"), "opt")
        self.assertEqual(ingest.normalize_way("opt"), "opt")
        for known in ("normal", "optasm", "optllvm", "O2", "prof",
                      "profasm", "profthreaded", "threaded1",
                      "threaded2", "threaded2_O2", "ghci", "ghci-opt"):
            self.assertEqual(ingest.normalize_way(known), known, known)

    def test_canonical_variant_passes_through(self) -> None:
        self.assertEqual(ingest.canonical_variant("stock-ghc-oracle"),
                         "stock")
        for key in ("stock", "temurin-jar", "graal-jar", "jvm",
                    "jvm-temurin", "jvm-graal"):
            self.assertEqual(ingest.canonical_variant(key), key, key)

    def test_local_opt_ingest_reports_canonical_facet(self) -> None:
        junit = self.write(
            "opt.xml",
            '<?xml version="1.0" encoding="UTF-8"?>\n'
            '<testsuite name="ghc-tests" tests="2">\n'
            '  <testcase classname="opt" name="t1(opt)" time="0.1"/>\n'
            '  <testcase classname="opt" name="t2(opt)" time="0.2">'
            '<failure type="unexpected failure" message="x">boom</failure>'
            '</testcase>\n'
            '</testsuite>\n')
        local_dir = self.tmp / "local-opt"
        store = self.tmp / "w180-store.json"

        def fake_run(argv, **kwargs):
            return self.ok_run()

        code, out, err, seen = self.run_main(
            ["--host", "local", "--remote-junit", str(junit),
             "--variant", "temurin-jar", "--way=-O1",
             "--commit", "abc123def456",
             "--local-dir", str(local_dir)],
            env_extra={ingest.STORE_ENV_VAR: str(store)},
            run_side_effect=fake_run)
        self.assertEqual(code, 0, err)
        result = json.loads(out.strip().splitlines()[0])
        self.assertEqual(result["way"], "opt")
        self.assertEqual(result["passed"], 1)
        self.assertEqual(result["failed"], 1)
        self.assertEqual(result["testcases"], 2)
        self.assertTrue(result["ingested"])
        lines = err.strip().splitlines()
        self.assertEqual(len(lines), 3, err)
        self.assertIn("temurin-jar/opt", lines[0])
        kinds = [" ".join(a) for a in
                 [c.args[0] for c in seen.call_args_list]]
        ingest_argv = next(
            k for k in kinds if "testsuite_pixel_matrix.py" in k)
        self.assertIn("--way opt", ingest_argv)
        self.assertNotIn("--way -O1", ingest_argv)

    def test_opt_translates_normal_junit_with_source_way(self) -> None:
        # Upstream runtests.py emits normal-tagged JUnit when driven with -O1.
        junit = self.write("real_opt.xml", SAMPLE_OPT_JUNIT)
        local_dir = self.tmp / "local-real-opt"
        store = self.tmp / "w180-real-opt-store.json"

        def fake_run(argv, **kwargs):
            return self.ok_run()

        code, out, err, seen = self.run_main(
            ["--host", "local", "--remote-junit", str(junit),
             "--variant", "temurin-jar", "--way", "opt",
             "--commit", "abc123def456",
             "--local-dir", str(local_dir)],
            env_extra={ingest.STORE_ENV_VAR: str(store)},
            run_side_effect=fake_run)
        self.assertEqual(code, 0, err)
        result = json.loads(out.strip().splitlines()[0])
        self.assertEqual(result["way"], "opt")
        self.assertEqual(result["passed"], 1)
        self.assertEqual(result["failed"], 1)
        kinds = [" ".join(a) for a in
                 [c.args[0] for c in seen.call_args_list]]
        ingest_argv = next(
            k for k in kinds if "testsuite_pixel_matrix.py" in k)
        self.assertIn("--way opt", ingest_argv)
        self.assertIn("--source-way normal", ingest_argv)

    def test_unfiltered_tally_shape_unchanged(self) -> None:
        # The w179-pinned unfiltered contract still holds exactly.
        path = self.write("mixed.xml", SAMPLE_JUNIT)
        self.assertEqual(
            ingest.summarize_junit(path),
            {"testcases": 4, "passed": 1, "failed": 1,
             "unexpected_pass": 1, "skipped": 1, "expected": 0})


class NegativeTests(W180Base):
    """Malformed or misaddressed inputs fail closed deterministically."""

    def test_unknown_way_still_refused(self) -> None:
        junit = self.write("opt.xml", SAMPLE_OPT_JUNIT)
        with self.assertRaises(SystemExit) as ctx:
            ingest.main(["--host", "local", "--remote-junit", str(junit),
                         "--variant", "temurin-jar", "--way", "bogus",
                         "--local-dir", str(self.tmp / "neg-unknown")])
        self.assertIn("unknown --way", str(ctx.exception))

    def test_unknown_source_way_refused(self) -> None:
        junit = self.write("opt.xml", SAMPLE_OPT_JUNIT)
        with self.assertRaises(SystemExit) as ctx:
            ingest.main(["--host", "local", "--remote-junit", str(junit),
                         "--variant", "temurin-jar", "--way", "opt",
                         "--source-way", "bogus",
                         "--local-dir", str(self.tmp / "neg-src-way")])
        self.assertIn("unknown --source-way", str(ctx.exception))

    def test_opt_mismatched_threaded_junit_refused(self) -> None:
        junit = self.write(
            "threaded_only.xml",
            '<?xml version="1.0"?><testsuite name="g">'
            '<testcase classname="threaded1" name="t1(threaded1)"/>'
            '</testsuite>')
        with self.assertRaises(SystemExit) as ctx:
            ingest.main(["--host", "local", "--remote-junit", str(junit),
                         "--variant", "temurin-jar", "--way", "opt",
                         "--local-dir", str(self.tmp / "neg-opt-mismatch")])
        self.assertIn("no runtests entries for way", str(ctx.exception))

    def test_whitespace_only_name_refused(self) -> None:
        path = self.write(
            "blank.xml",
            '<?xml version="1.0"?><testsuite name="g">'
            '<testcase classname="normal" name="   "/></testsuite>')
        with self.assertRaises(ValueError) as ctx:
            ingest.summarize_junit(path)
        self.assertIn("without", str(ctx.exception))

    def test_wrong_way_reports_seen_ways(self) -> None:
        path = self.write("mixed.xml", SAMPLE_JUNIT)
        with self.assertRaises(ValueError) as ctx:
            ingest.summarize_junit(path, "threaded1")
        message = str(ctx.exception)
        self.assertIn("no runtests entries for way", message)
        self.assertIn("normal", message)
        self.assertIn("opt", message)

    def test_main_refuses_wrong_way_for_evidence(self) -> None:
        junit = self.write("mixed.xml", SAMPLE_JUNIT)
        with self.assertRaises(SystemExit) as ctx:
            ingest.main(["--host", "local", "--remote-junit", str(junit),
                         "--variant", "temurin-jar", "--way", "threaded1",
                         "--local-dir", str(self.tmp / "neg-way")])
        self.assertIn("no runtests entries for way", str(ctx.exception))

    def test_truncated_xml_refused(self) -> None:
        path = self.write("cut.xml", "<testsuite><testcase")
        with self.assertRaises(ValueError) as ctx:
            ingest.summarize_junit(path)
        self.assertIn("malformed", str(ctx.exception))

    def test_wrong_root_refused(self) -> None:
        path = self.write("wrong.xml", '<?xml version="1.0"?><html/>')
        with self.assertRaises(ValueError) as ctx:
            ingest.summarize_junit(path)
        self.assertIn("root", str(ctx.exception))

    def test_empty_file_refused(self) -> None:
        path = self.write("empty.xml", "")
        with self.assertRaises(ValueError) as ctx:
            ingest.summarize_junit(path)
        self.assertIn("malformed", str(ctx.exception))

    def test_zero_testcases_refused(self) -> None:
        path = self.write(
            "zero.xml", '<?xml version="1.0"?><testsuite name="x"/>')
        with self.assertRaises(ValueError) as ctx:
            ingest.summarize_junit(path)
        self.assertIn("zero testcases", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
