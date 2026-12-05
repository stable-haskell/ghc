# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel-matrix ingest guard rails.

Regression cover for two production defects hit during Testsuite Pixel
ingestion:

* ``--matrix-run`` silently accepted an already-built run-store JSON
  (``{"schema": ..., "runs": [...]}``) as a matrix shard and emitted a
  corrupt zero-outcome ``matrix:UNKNOWN:jvm:normal`` row, which
  ``render-html`` then refused downstream (``refusing to render
  clusters: run 'matrix:UNKNOWN:jvm:normal': no outcomes (empty
  shard)``).  Shard ingestion now fails closed: run stores must travel
  via ``--merge-store``, and shards/groups without matched catalog
  outcomes raise ``ValueError`` instead of emitting an empty row.
* ``--from-runtests`` failed closed on the JUnit entry ``rts_so``: a
  test commented out in the pinned catalog source
  (``testsuite/tests/perf/size/all.T``) that valid upstream
  ``runtests.py`` runs from other GHC revisions still emit as live
  evidence.  Its verdict is now preserved in the run's ``unmatched`` /
  ``unmatched_outcomes`` record while ``outcomes`` stays catalog-pure.

Positive (+) leg: ``--merge-store`` merges validated stores
(idempotent ``run_id`` deduplication) and the merged store renders.
Negative (-) leg: malformed merge stores fail closed deterministically.

Tests touching ``/tmp`` soak fixtures (copies only, originals never
modified) skip gracefully when the fixtures are absent; no test
requires ``git`` (commit subjects degrade to ``""`` without it).
"""

import importlib.util
import io
import json
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")

D3_INGEST = Path("/tmp/d3-pixel-ingest")
D3_JUNIT = Path("/tmp/d3-p0-pixel-stock914-prewarmed/junit.xml")

# Exact catalog revision pair behind the d3 pixel-ingest soak stores.
# The stores were ingested from ``dcffde411f05`` (10801 columns) while
# the live catalog is ``d0d616d814ba`` (10820 columns).  The delta is
# strictly additive -- 19 whole-file ``libraries/array`` +
# ``libraries/stm`` records -- so ``reconcile-catalog`` re-stamps the
# stores with zero verdict edits, while merging the stale stores
# directly keeps failing closed (see ``MergeStoreFailClosedTest``).
D3_OLD_SHA = ("dcffde411f0550e33f2c6460feecbf3870b9384c0556cf3ad533f4c"
              "5f864d3fa")
D3_NEW_SHA12 = "d0d616d814ba"
D3_NAMES = ("stock-optasm-runs.json",
            "stock-threaded1-runs.json",
            "stable-optasm-runs.json")
# The 19 records added by the revision: the whole-file array/stm
# suites (positions pinned by test_pixel_stock_catalog_ids_triad).
D3_ADDED_IDS = frozenset([
    "libraries/array/tests:T2120",
    "libraries/array/tests:T229",
    "libraries/array/tests:T9220",
    "libraries/array/tests:array001",
    "libraries/array/tests:largeArray",
    "libraries/stm/tests:T15136",
    "libraries/stm/tests:T16707",
    "libraries/stm/tests:T2411",
    "libraries/stm/tests:cloneTChan001",
    "libraries/stm/tests:stm046",
    "libraries/stm/tests:stm047",
    "libraries/stm/tests:stm048",
    "libraries/stm/tests:stm050",
    "libraries/stm/tests:stm054",
    "libraries/stm/tests:stm055",
    "libraries/stm/tests:stm056",
    "libraries/stm/tests:stm061",
    "libraries/stm/tests:stm064",
    "libraries/stm/tests:stm065",
])


def _synthetic_catalog():
    """Three-column catalog: one runner kind per pixel under test."""
    return {
        "schema": 1,
        "bands": [{"order": 1, "id": "triad"}],
        "tests": [
            {"id": "layout:layout001", "b": 1, "s": "layout",
             "f": "testsuite/tests/layout/all.T", "l": 1, "n": "layout001",
             "r": "makefile_test", "col": 0},
            {"id": "codeGen/should_run:cgrun003", "b": 1,
             "s": "codeGen/should_run",
             "f": "testsuite/tests/codeGen/should_run/all.T", "l": 2,
             "n": "cgrun003", "r": "compile_and_run", "col": 1},
            {"id": "parser/should_fail:ListTuplePunsFail1", "b": 1,
             "s": "parser/should_fail",
             "f": "testsuite/tests/parser/should_fail/all.T", "l": 225,
             "n": "ListTuplePunsFail1", "r": "ghci_script", "col": 2},
        ],
    }


def _shard(commit="c9", target="jvm", way="normal", outcomes=None):
    return {
        "commit": commit,
        "timestamp": "2026-01-03T00:00:00Z",
        "target": target,
        "way": way,
        "ghc_rev": "synthetic",
        "outcomes": outcomes if outcomes is not None else {
            "layout:layout001": "PASS",
            "codeGen/should_run:cgrun003": "FAIL",
        },
    }


def _write(tmp, name, doc):
    p = Path(tmp) / name
    p.write_text(json.dumps(doc), encoding="utf-8")
    return p


def _d3_old_catalog_bytes():
    """Byte-identical ``dcffde411f05`` catalog rebuilt from the live one.

    Drops the 19 added records and shifts later columns back down, the
    exact inverse of the additive revision.  Callers must check the
    digest against the stores' stamp: a mismatch proves the revision
    was not strictly additive and refuses the re-stamp baseline.
    """
    catalog = json.loads(
        (REPO / "docs" / "testing" / "testsuite-catalog.json")
        .read_text(encoding="utf-8"))
    added_cols = sorted(t["col"] for t in catalog["tests"]
                        if t["id"] in D3_ADDED_IDS)
    assert len(added_cols) == len(D3_ADDED_IDS)
    old_tests = []
    for t in catalog["tests"]:
        if t["id"] in D3_ADDED_IDS:
            continue
        t = dict(t)
        t["col"] = t["col"] - sum(1 for c in added_cols
                                  if c < t["col"])
        old_tests.append(t)
    old = dict(catalog)
    old["tests"] = old_tests
    return json.dumps(old, separators=(",", ":")).encode("utf-8")


def _stage_d3_copies(tmp, catalog_p):
    """Copy the d3 soak stores and re-stamp them onto the live catalog.

    Returns ``(stale, reconciled, old_p)``: the stale temp copies, the
    reconciled copies, and the rebuilt old-catalog file.  The soak
    originals are never modified.  Raises ``AssertionError`` unless the
    rebuilt old catalog is byte-identical to the revision the stores
    were ingested from, so a non-additive revision can never slip
    through as a re-stamp baseline.
    """
    old_p = Path(tmp) / "old-catalog.json"
    old_p.write_bytes(_d3_old_catalog_bytes())
    if tpm._file_sha256(str(old_p)) != D3_OLD_SHA:
        raise AssertionError(
            "rebuilt old catalog does not match the stores' revision; "
            "refusing to reconcile across an unproven baseline")
    stale, reconciled = [], []
    for name in D3_NAMES:
        src = Path(tmp) / name
        src.write_bytes((D3_INGEST / name).read_bytes())
        store = json.loads(src.read_text(encoding="utf-8"))
        if store.get("catalog_sha256") != D3_OLD_SHA:
            raise AssertionError(
                "%s stamps %r, want stale revision %s"
                % (name, store.get("catalog_sha256"), D3_OLD_SHA[:12]))
        stale.append(src)
        dst = Path(tmp) / ("reconciled-" + name)
        with redirect_stdout(io.StringIO()):
            tpm.main(["reconcile-catalog", "--runs", str(src),
                      "--catalog", str(catalog_p),
                      "--old-catalog", str(old_p), "--out", str(dst)])
        reconciled.append(dst)
    return stale, reconciled, old_p


class MatrixRunFailClosedRegressionTest(unittest.TestCase):
    """Regression: run stores and empty shards never become matrix rows."""

    def _by_id(self):
        catalog = _synthetic_catalog()
        return {t["id"]: t for t in catalog["tests"]}

    def test_run_store_via_matrix_run_refused_loudly(self):
        by_id = self._by_id()
        with tempfile.TemporaryDirectory() as tmp:
            catalog_p = _write(tmp, "catalog.json", _synthetic_catalog())
            sha = tpm._file_sha256(str(catalog_p))
            store = {"schema": tpm.SCHEMA, "catalog_sha256": sha,
                     "runs": [{"run_id": "runtests:jvm:normal:abc",
                               "commit": "abc",
                               "timestamp": "2026-01-01T00:00:00Z",
                               "target": "jvm", "way": "normal",
                               "outcomes": {"layout:layout001": "PASS"}}]}
            store_p = _write(tmp, "store.json", store)
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_matrix_runs([str(store_p)], by_id)
            self.assertIn("looks like a run store", str(ctx.exception))
            self.assertIn("--merge-store", str(ctx.exception))
            # CLI surfaces the same refusal and writes no output store.
            out_p = Path(tmp) / "out.json"
            with self.assertRaises(SystemExit) as cli:
                tpm.main(["ingest", "--catalog", str(catalog_p),
                          "--matrix-run", str(store_p),
                          "--out", str(out_p)])
            self.assertIn("looks like a run store", str(cli.exception))
            self.assertFalse(out_p.exists())

    def test_empty_and_unmatched_shards_refused(self):
        by_id = self._by_id()
        with tempfile.TemporaryDirectory() as tmp:
            empty_p = _write(tmp, "empty.json",
                             {"commit": "abc123", "target": "jvm",
                              "way": "normal", "outcomes": {}})
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_matrix_runs([str(empty_p)], by_id)
            self.assertIn("no shard outcomes", str(ctx.exception))
            missing_p = _write(tmp, "missing.json",
                               {"commit": "abc123", "target": "jvm",
                                "way": "normal"})
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_matrix_runs([str(missing_p)], by_id)
            self.assertIn("no shard outcomes", str(ctx.exception))
            # A shard whose every outcome misses the catalog must not
            # become a zero-outcome matrix row either.
            ghost_p = _write(tmp, "ghost.json",
                             {"commit": "abc123", "target": "jvm",
                              "way": "normal",
                              "outcomes": {"NoSuchSuite:NoSuchTest": "PASS"}})
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_matrix_runs([str(ghost_p)], by_id)
            self.assertIn("matched no catalog outcomes", str(ctx.exception))

    def test_valid_shard_still_ingests(self):
        by_id = self._by_id()
        with tempfile.TemporaryDirectory() as tmp:
            shard_p = _write(tmp, "shard.json", _shard())
            runs = tpm.ingest_matrix_runs([str(shard_p)], by_id)
            self.assertEqual(len(runs), 1)
            self.assertEqual(runs[0]["run_id"], "matrix:c9:jvm:normal")
            self.assertEqual(runs[0]["outcomes"]["layout:layout001"], "PASS")


class RtsSoIngestRegressionTest(unittest.TestCase):
    """Regression: the upstream-commented ``rts_so`` evidence ingests.

    ``rts_so`` is commented out in the pinned
    ``testsuite/tests/perf/size/all.T`` (post-rts-split) yet emitted as
    live ``rts_so(normal)`` PASS evidence by valid upstream runs.  The
    ingest must accept it with zero warnings, preserve the verdict, and
    keep ``outcomes`` catalog-pure; genuinely unknown IDs still fail.
    """

    def _junit(self, tmp, names):
        cases = "".join(
            '<testcase classname="normal" name="%s(normal)"/>' % n
            for n in names)
        p = Path(tmp) / "junit.xml"
        p.write_text(
            "<testsuites><testsuite id=\"0\">%s</testsuite></testsuites>"
            % cases, encoding="utf-8")
        return p

    def test_rts_so_preserved_outside_outcomes(self):
        catalog = _synthetic_catalog()
        by_id = {t["id"]: t for t in catalog["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            junit = self._junit(tmp, ["layout001", "cgrun003", "rts_so"])
            runs = tpm.ingest_runtests(str(junit), by_id, target="jvm",
                                       way="normal", commit="abc123")
            run = runs[0]
            self.assertEqual(run["outcomes"],
                             {"layout:layout001": "PASS",
                              "codeGen/should_run:cgrun003": "PASS"})
            self.assertEqual(run["unmatched"], ["perf/size:rts_so"])
            self.assertEqual(run["unmatched_outcomes"],
                             {"perf/size:rts_so": "PASS"})
            self.assertEqual(run["attempts"], 3)

    def test_genuinely_unknown_ids_still_fail_closed(self):
        catalog = _synthetic_catalog()
        by_id = {t["id"]: t for t in catalog["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            junit = self._junit(tmp, ["layout001", "NoSuchTest"])
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id, target="jvm",
                                    way="normal", commit="abc123")
            self.assertIn("unknown runtests test IDs", str(ctx.exception))
            self.assertIn("NoSuchTest", str(ctx.exception))

    @unittest.skipUnless(D3_JUNIT.is_file(),
                         "d3 prewarmed junit.xml absent (soak fixture)")
    def test_d3_prewarm_junit_ingests_all_tests_cleanly(self):
        catalog = json.loads(
            (REPO / "docs" / "testing" / "testsuite-catalog.json")
            .read_text(encoding="utf-8"))
        by_id = {t["id"]: t for t in catalog["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            out_p = Path(tmp) / "runs.json"
            err, out = io.StringIO(), io.StringIO()
            with redirect_stderr(err), redirect_stdout(out):
                tpm.main(["ingest", "--catalog",
                          str(REPO / "docs" / "testing"
                              / "testsuite-catalog.json"),
                          "--from-runtests", str(D3_JUNIT),
                          "--target", "stock", "--way", "normal",
                          "--commit", "b0bc1ef75",
                          "--out", str(out_p)])
            # Zero warnings: nothing on stderr, no unknown-ID refusal.
            self.assertEqual(err.getvalue(), "")
            self.assertIn("runs=1", out.getvalue())
            store = json.loads(out_p.read_text(encoding="utf-8"))
            run = store["runs"][0]
            self.assertEqual(run["unmatched"], ["perf/size:rts_so"])
            self.assertEqual(run["unmatched_outcomes"],
                             {"perf/size:rts_so": "PASS"})
            # Zero dropped results: every JUnit testcase is accounted
            # for in outcomes or the pinned commented record.
            import xml.etree.ElementTree as ET
            total = sum(1 for _ in ET.parse(
                str(D3_JUNIT)).getroot().iter("testcase"))
            self.assertEqual(len(run["outcomes"]) + len(run["unmatched"]),
                             total)
            for tid in run["outcomes"]:
                self.assertIn(tid, by_id)


class MergeStorePositiveTest(unittest.TestCase):
    """Positive (+): validated stores merge idempotently and render."""

    def _stores(self, tmp):
        catalog = _synthetic_catalog()
        catalog_p = _write(tmp, "catalog.json", catalog)
        store_a = {"schema": tpm.SCHEMA,
                   "catalog_sha256": tpm._file_sha256(str(catalog_p)),
                   "runs": [{"run_id": "matrix:aaa:jvm:normal",
                             "commit": "aaa",
                             "timestamp": "2026-01-01T00:00:00Z",
                             "target": "jvm", "way": "normal",
                             "outcomes": {"layout:layout001": "PASS"}}]}
        store_b = {"schema": tpm.SCHEMA,
                   "catalog_sha256": tpm._file_sha256(str(catalog_p)),
                   "runs": [{"run_id": "matrix:bbb:stock:normal",
                             "commit": "bbb",
                             "timestamp": "2026-01-02T00:00:00Z",
                             "target": "stock", "way": "normal",
                             "outcomes": {
                                 "layout:layout001": "PASS",
                                 "codeGen/should_run:cgrun003": "PASS"}}]}
        return catalog_p, _write(tmp, "a.json", store_a), \
            _write(tmp, "b.json", store_b)

    def test_merge_dedups_by_run_id_and_renders(self):
        with tempfile.TemporaryDirectory() as tmp:
            catalog_p, a_p, b_p = self._stores(tmp)
            out_p = Path(tmp) / "merged.json"
            with redirect_stdout(io.StringIO()):
                tpm.main(["ingest", "--catalog", str(catalog_p),
                          "--merge-store", str(a_p),
                          "--merge-store", str(b_p),
                          "--out", str(out_p)])
            store = json.loads(out_p.read_text(encoding="utf-8"))
            self.assertEqual(store["schema"], tpm.SCHEMA)
            self.assertEqual(sorted(r["run_id"] for r in store["runs"]),
                             ["matrix:aaa:jvm:normal",
                              "matrix:bbb:stock:normal"])
            # Re-merging is idempotent: byte-identical output.
            again_p = Path(tmp) / "again.json"
            with redirect_stdout(io.StringIO()):
                tpm.main(["ingest", "--catalog", str(catalog_p),
                          "--merge-store", str(out_p),
                          "--out", str(again_p)])
            self.assertEqual(again_p.read_bytes(), out_p.read_bytes())
            # The merged cross-facet store renders without error.
            html_p = Path(tmp) / "merged.html"
            with redirect_stdout(io.StringIO()):
                tpm.main(["render-html", "--catalog", str(catalog_p),
                          "--runs", str(out_p), "--out", str(html_p)])
            html = html_p.read_text(encoding="utf-8")
            self.assertIn("matrix:aaa:jvm:normal", html)
            self.assertIn("matrix:bbb:stock:normal", html)

    def test_later_file_wins_same_run_id(self):
        with tempfile.TemporaryDirectory() as tmp:
            catalog_p, a_p, _b_p = self._stores(tmp)
            sha = tpm._file_sha256(str(catalog_p))
            a2 = {"schema": tpm.SCHEMA, "catalog_sha256": sha,
                  "runs": [{"run_id": "matrix:aaa:jvm:normal",
                            "commit": "aaa",
                            "timestamp": "2026-01-03T00:00:00Z",
                            "target": "jvm", "way": "normal",
                            "outcomes": {"layout:layout001": "FAIL"}}]}
            a2_p = _write(tmp, "a2.json", a2)
            out_p = Path(tmp) / "merged.json"
            with redirect_stdout(io.StringIO()):
                tpm.main(["ingest", "--catalog", str(catalog_p),
                          "--merge-store", str(a_p),
                          "--merge-store", str(a2_p),
                          "--out", str(out_p)])
            store = json.loads(out_p.read_text(encoding="utf-8"))
            self.assertEqual(len(store["runs"]), 1)
            self.assertEqual(store["runs"][0]["outcomes"],
                             {"layout:layout001": "FAIL"})

    @unittest.skipUnless(all((D3_INGEST / n).is_file() for n in
                             D3_NAMES),
                         "d3 pixel-ingest fixtures absent (soak fixture)")
    def test_d3_fixture_stores_merge_and_render(self):
        catalog_p = (REPO / "docs" / "testing" / "testsuite-catalog.json")
        with tempfile.TemporaryDirectory() as tmp:
            # Copies only: the soak originals are never modified.  The
            # copies still carry the stale ``dcffde411f05`` stamp, so
            # re-stamp them onto the live catalog before merging.
            _stale, local, _old_p = _stage_d3_copies(tmp, catalog_p)
            out_p = Path(tmp) / "merged.json"
            with redirect_stdout(io.StringIO()):
                tpm.main(["ingest", "--catalog", str(catalog_p),
                          "--merge-store", str(local[0]),
                          "--merge-store", str(local[1]),
                          "--merge-store", str(local[2]),
                          "--out", str(out_p)])
            store = json.loads(out_p.read_text(encoding="utf-8"))
            self.assertEqual(len(store["runs"]), 3)
            self.assertEqual(len({r["run_id"] for r in store["runs"]}), 3)
            html_p = Path(tmp) / "merged.html"
            with redirect_stdout(io.StringIO()):
                tpm.main(["render-html", "--catalog", str(catalog_p),
                          "--runs", str(out_p), "--out", str(html_p)])
            html = html_p.read_text(encoding="utf-8")
            for run in store["runs"]:
                self.assertIn(run["run_id"], html)


class D3ReconcilePairTest(unittest.TestCase):
    """INV-QUAL-007 triad: ``dcffde411f05 -> d0d616d814ba`` re-stamp.

    Regression: the d3 soak stores still carry the stale
    ``dcffde411f05`` stamp while the live catalog is ``d0d616d814ba``,
    so merging them directly fails closed with ``different catalog
    revision`` (the exact ``SystemExit`` observed on master).
    Positive (+): ``reconcile-catalog`` re-stamps every temp copy onto
    the live revision with verdicts preserved verbatim.  Negative (-):
    the stale merge keeps failing closed and writes no output store.
    """

    @unittest.skipUnless(all((D3_INGEST / n).is_file() for n in D3_NAMES),
                         "d3 pixel-ingest fixtures absent (soak fixture)")
    def test_dcffde_to_d0d616_reconciles_verbatim(self):
        catalog_p = (REPO / "docs" / "testing" / "testsuite-catalog.json")
        self.assertEqual(tpm._file_sha256(str(catalog_p))[:12],
                         D3_NEW_SHA12)
        with tempfile.TemporaryDirectory() as tmp:
            old_p = Path(tmp) / "old-catalog.json"
            old_p.write_bytes(_d3_old_catalog_bytes())
            # Regression: the rebuilt baseline is byte-identical to the
            # revision the stores were ingested from.
            self.assertEqual(tpm._file_sha256(str(old_p)), D3_OLD_SHA)
            stale, before = [], {}
            for name in D3_NAMES:
                dst = Path(tmp) / name
                dst.write_bytes((D3_INGEST / name).read_bytes())
                stale.append(dst)
                store = json.loads(dst.read_text(encoding="utf-8"))
                # Regression: every soak store still carries the stale stamp.
                self.assertEqual(store.get("catalog_sha256"), D3_OLD_SHA)
                before[name] = store
            # Negative (-): the stale stores keep failing closed on
            # merge, writing no output store.
            out_p = Path(tmp) / "stale-merge.json"
            with self.assertRaises(SystemExit) as ctx:
                with redirect_stdout(io.StringIO()):
                    tpm.main(["ingest", "--catalog", str(catalog_p),
                              "--merge-store", str(stale[0]),
                              "--merge-store", str(stale[1]),
                              "--merge-store", str(stale[2]),
                              "--out", str(out_p)])
            self.assertIn("different catalog revision", str(ctx.exception))
            self.assertFalse(out_p.exists())
            # Positive (+): reconcile re-stamps every copy verbatim.
            for src in stale:
                dst = Path(tmp) / ("reconciled-" + src.name)
                with redirect_stdout(io.StringIO()):
                    tpm.main(["reconcile-catalog", "--runs", str(src),
                              "--catalog", str(catalog_p),
                              "--old-catalog", str(old_p),
                              "--out", str(dst)])
                after = json.loads(dst.read_text(encoding="utf-8"))
                self.assertEqual(after["catalog_sha256"],
                                 tpm._file_sha256(str(catalog_p)))
                self.assertEqual(after["runs"], before[src.name]["runs"])


class MergeStoreFailClosedTest(unittest.TestCase):
    """Negative (-): malformed merge stores fail closed deterministically."""

    def _cli(self, tmp, store_doc, raw=None):
        catalog_p = _write(tmp, "catalog.json", _synthetic_catalog())
        bad_p = Path(tmp) / "bad.json"
        bad_p.write_text(raw if raw is not None else json.dumps(store_doc),
                         encoding="utf-8")
        with self.assertRaises(SystemExit) as ctx:
            tpm.main(["ingest", "--catalog", str(catalog_p),
                      "--merge-store", str(bad_p),
                      "--out", str(Path(tmp) / "out.json")])
        return str(ctx.exception)

    def test_wrong_schema_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            msg = self._cli(tmp, {"schema": 999, "catalog_sha256": "x",
                                  "runs": []})
            self.assertIn("schema", msg)

    def test_wrong_catalog_sha_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            catalog_p = _write(tmp, "catalog.json", _synthetic_catalog())
            store = {"schema": tpm.SCHEMA, "catalog_sha256": "0" * 64,
                     "runs": []}
            bad_p = Path(tmp) / "bad.json"
            bad_p.write_text(json.dumps(store), encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(["ingest", "--catalog", str(catalog_p),
                          "--merge-store", str(bad_p),
                          "--out", str(Path(tmp) / "out.json")])
            self.assertIn("different catalog revision", str(ctx.exception))

    def test_empty_outcomes_run_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            catalog_p = _write(tmp, "catalog.json", _synthetic_catalog())
            sha = tpm._file_sha256(str(catalog_p))
            store = {"schema": tpm.SCHEMA, "catalog_sha256": sha,
                     "runs": [{"run_id": "matrix:empty:jvm:normal",
                               "commit": "empty",
                               "timestamp": "2026-01-01T00:00:00Z",
                               "target": "jvm", "way": "normal",
                               "outcomes": {}}]}
            bad_p = Path(tmp) / "bad.json"
            bad_p.write_text(json.dumps(store), encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(["ingest", "--catalog", str(catalog_p),
                          "--merge-store", str(bad_p),
                          "--out", str(Path(tmp) / "out.json")])
            self.assertIn("no outcomes", str(ctx.exception))

    def test_duplicate_run_id_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            catalog_p = _write(tmp, "catalog.json", _synthetic_catalog())
            sha = tpm._file_sha256(str(catalog_p))
            run = {"run_id": "matrix:dup:jvm:normal", "commit": "dup",
                   "timestamp": "2026-01-01T00:00:00Z",
                   "target": "jvm", "way": "normal",
                   "outcomes": {"layout:layout001": "PASS"}}
            store = {"schema": tpm.SCHEMA, "catalog_sha256": sha,
                     "runs": [run, dict(run)]}
            bad_p = Path(tmp) / "bad.json"
            bad_p.write_text(json.dumps(store), encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(["ingest", "--catalog", str(catalog_p),
                          "--merge-store", str(bad_p),
                          "--out", str(Path(tmp) / "out.json")])
            self.assertIn("duplicate run_id", str(ctx.exception))

    def test_corrupt_and_non_store_inputs_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            self.assertIn("cannot load",
                          self._cli(tmp, None, raw="{not json"))
            self.assertIn("run-store object",
                          self._cli(tmp, [1, 2, 3]))


if __name__ == "__main__":
    unittest.main()
