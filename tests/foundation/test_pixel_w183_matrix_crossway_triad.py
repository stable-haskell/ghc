# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for W183 cross-way ingest.

``opt`` vs ``O2`` vs ``normal`` are three distinct optimization lanes
that must never conflate, while alternative ``-O1`` spellings (``O1``,
``-O``, ``-O1``) name the same repo-level ``opt`` lane and must never
fork a parallel facet.  Three production defects:

* regression A: ``ingest --way O1`` stored the facet way verbatim
  (``runtests:jvm:O1:<sha>``), forking a second ``O1`` facet next to
  the ``opt`` facet measuring the same lane (the auto-ingestor folds
  ``O1`` -> ``opt``, the pixel matrix itself did not);
* regression B: re-ingesting a partial/sharded JUnit under the same
  ``(commit, target, way)`` run_id silently replaced the stored run,
  wiping prior green columns with exit 0;
* regression C: a testcase named ``b()`` (empty way suffix) fell
  through to the bare-basename path and failed as a confusing
  ``unknown runtests test IDs: b()`` instead of a precise malformed
  way-suffix refusal.

Positive (``+``): ``opt``/``O2``/``normal`` ingest to three distinct
facets end to end, idempotent full re-ingest stays flat, a grown
superset replaces cleanly, and ``diff-facets`` renders the cross-way
comparison.  Negative (``-``): unknown/empty/case-variant ways,
malformed JUnit, and self-comparison fail closed deterministically.

Hermetic: synthetic catalog plus synthetic JUnit only (``tempfile``);
no ``/tmp`` soak fixtures, no network, no git.
"""

import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")


def _catalog_doc():
    tests = [
        {"id": "s:a", "b": 1, "s": "s", "f": "s/all.T",
         "l": 1, "n": "a", "r": "compile", "col": 0},
        {"id": "s:b", "b": 1, "s": "s", "f": "s/all.T",
         "l": 2, "n": "b", "r": "compile", "col": 1},
        {"id": "s:c", "b": 1, "s": "s", "f": "s/all.T",
         "l": 3, "n": "c", "r": "compile", "col": 2},
    ]
    return {"bands": [], "tests": tests}


def _by_id(catalog):
    return {t["id"]: t for t in catalog["tests"]}


def _junit(cases):
    """Render ``[(test, way, failed)]`` as upstream JUnit XML."""
    parts = ['<testsuites><testsuite id="0">']
    for test, way, failed in cases:
        if failed:
            parts.append(
                '<testcase classname="%s" name="%s(%s)">'
                '<failure type="unexpected failure" message="boom">out'
                "</failure></testcase>" % (way, test, way))
        else:
            parts.append(
                '<testcase classname="%s" name="%s(%s)"/>'
                % (way, test, way))
    parts.append("</testsuite></testsuites>")
    return "".join(parts)


def _write_tree(root, catalog=None, junit_text=None):
    catalog = catalog if catalog is not None else _catalog_doc()
    catalog_path = root / "catalog.json"
    catalog_path.write_text(json.dumps(catalog), encoding="utf-8")
    junit = root / "junit.xml"
    junit.write_text(junit_text or _junit([("a", "normal", False)]),
                     encoding="utf-8")
    return catalog_path, junit


class CrosswayRegressionTest(unittest.TestCase):
    """Failing-first reproducers (each failed before the W183 fix)."""

    def test_regression_o1_evidence_lands_on_opt_facet(self):
        # Pre-fix ``--way O1`` stored facet way ``"O1"``
        # (``runtests:jvm:O1:<sha>``): a parallel facet measuring the
        # same -O1 lane as ``opt``.  Post-fix the facet stores ``opt``.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit = _write_tree(
                root, junit_text=_junit([("a", "O1", False),
                                         ("b", "O1", True)]))
            _, by_id = tpm.load_catalog(str(catalog_path))
            runs = tpm.ingest_runtests(str(junit), by_id, target="jvm",
                                       way="O1", commit="abc123")
            self.assertEqual(runs[0]["way"], "opt")
            self.assertEqual(runs[0]["run_id"], "runtests:jvm:opt:abc123")
            self.assertNotIn("source_way", runs[0])
            fruns = tpm.facet_runs(runs, "jvm", "opt")
            self.assertEqual(len(fruns), 1)
            self.assertEqual(tpm.facet_runs(runs, "jvm", "O1"), [])

    def test_regression_partial_reingest_refuses_column_loss(self):
        # Pre-fix the partial re-ingest replaced the stored run with
        # exit 0, silently dropping the ``s:b`` green column.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit = _write_tree(
                root, junit_text=_junit([("a", "normal", False),
                                         ("b", "normal", False)]))
            out = str(root / "runs.json")
            tpm.main(["ingest", "--catalog", str(catalog_path),
                      "--from-runtests", str(junit),
                      "--target", "jvm", "--way", "normal",
                      "--commit", "abc123", "--out", out])
            before = json.loads(Path(out).read_text(encoding="utf-8"))
            self.assertEqual(set(before["runs"][0]["outcomes"]),
                             {"s:a", "s:b"})
            junit.write_text(_junit([("a", "normal", False)]),
                             encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(["ingest", "--catalog", str(catalog_path),
                          "--from-runtests", str(junit),
                          "--target", "jvm", "--way", "normal",
                          "--commit", "abc123", "--out", out])
            self.assertIn("refusing to replace", str(ctx.exception))
            self.assertIn("s:b", str(ctx.exception))
            kept = json.loads(Path(out).read_text(encoding="utf-8"))
            self.assertEqual(set(kept["runs"][0]["outcomes"]),
                             {"s:a", "s:b"})

    def test_regression_empty_way_suffix_refused_precisely(self):
        # Pre-fix ``b()`` missed the ``<test>(<way>)`` split, fell into
        # the bare-basename path, and failed downstream as a confusing
        # ``unknown runtests test IDs: b()``.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit = _write_tree(
                root, junit_text=(
                    '<testsuites><testsuite id="0">'
                    '<testcase classname="normal" name="a(normal)"/>'
                    '<testcase classname="normal" name="b()"/>'
                    "</testsuite></testsuites>"))
            _, by_id = tpm.load_catalog(str(catalog_path))
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id, target="jvm",
                                    way="normal", commit="abc123")
            self.assertIn("malformed way suffix", str(ctx.exception))


class CrosswayPositiveTest(unittest.TestCase):
    """``+``: three lanes stay distinct; honest merges still work."""

    def _three_lane_store(self, root):
        catalog_path = root / "catalog.json"
        catalog_path.write_text(json.dumps(_catalog_doc()),
                                encoding="utf-8")
        out = str(root / "runs.json")
        lanes = [("normal", "normal", None),
                 ("opt", "normal", "normal"),
                 ("O2", "normal", "normal")]
        for way, evidence_way, source_way in lanes:
            junit = root / ("junit_%s.xml" % way)
            junit.write_text(_junit([("a", evidence_way, False),
                                     ("b", evidence_way, way == "O2")]),
                             encoding="utf-8")
            argv = ["ingest", "--catalog", str(catalog_path),
                    "--from-runtests", str(junit),
                    "--target", "jvm", "--way", way,
                    "--commit", "abc123", "--out", out]
            if source_way is not None:
                argv += ["--source-way", source_way]
            tpm.main(argv)
        return catalog_path, out

    def test_positive_opt_o2_normal_stay_distinct_facets(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, out = self._three_lane_store(root)
            catalog = json.loads(catalog_path.read_text(encoding="utf-8"))
            runs_data = json.loads(Path(out).read_text(encoding="utf-8"))
            facets = {(r["target"], r["way"]) for r in runs_data["runs"]}
            self.assertEqual(facets, {("jvm", "normal"), ("jvm", "opt"),
                                      ("jvm", "O2")})
            for _target, way in sorted(facets):
                fruns = tpm.facet_runs(runs_data["runs"], "jvm", way)
                self.assertEqual(len(fruns), 1)
                matrix = tpm.facet_matrix(catalog, fruns)
                self.assertEqual(len(matrix[0]), 3)
            # Way-group alignment keeps the -O1 spellings together while
            # the three lanes stay apart.
            self.assertEqual(tpm.way_group_key("opt"), "opt")
            self.assertEqual(tpm.way_group_key("optasm"), "opt")
            self.assertEqual(tpm.way_group_key("O1"), "opt")
            self.assertEqual(tpm.way_group_key("O2"), "O2")
            self.assertEqual(tpm.way_group_key("normal"), "normal")
            # Cross-way diff: newest opt row (P/P/N) vs O2 row (P/F/N).
            png = root / "diff.png"
            tpm.main(["diff-facets", "--catalog", str(catalog_path),
                      "--runs", out, "--target-a", "jvm", "--way-a", "opt",
                      "--target-b", "jvm", "--way-b", "O2",
                      "--out", str(png)])
            blob = png.read_bytes()
            self.assertTrue(blob.startswith(b"\x89PNG"))
            _w, h, rows = tpm.decode_png_rgb(blob)
            self.assertEqual(h, 1)
            self.assertEqual(rows[0][1], tpm.DIFF_RGB["regression"])

    def test_positive_idempotent_and_superset_reingest(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit = _write_tree(
                root, junit_text=_junit([("a", "normal", False),
                                         ("b", "normal", False)]))
            out = str(root / "runs.json")
            base = ["ingest", "--catalog", str(catalog_path),
                    "--from-runtests", str(junit),
                    "--target", "jvm", "--way", "normal",
                    "--commit", "abc123", "--out", out]
            tpm.main(base)
            # Identical evidence re-ingests idempotently: one run, same
            # outcomes.
            tpm.main(base)
            runs_data = json.loads(Path(out).read_text(encoding="utf-8"))
            self.assertEqual(len(runs_data["runs"]), 1)
            self.assertEqual(set(runs_data["runs"][0]["outcomes"]),
                             {"s:a", "s:b"})
            # Grown evidence (a superset, no column dropped) replaces.
            junit.write_text(_junit([("a", "normal", False),
                                     ("b", "normal", False),
                                     ("c", "normal", False)]),
                             encoding="utf-8")
            tpm.main(base)
            grown = json.loads(Path(out).read_text(encoding="utf-8"))
            self.assertEqual(len(grown["runs"]), 1)
            self.assertEqual(set(grown["runs"][0]["outcomes"]),
                             {"s:a", "s:b", "s:c"})


class CrosswayNegativeTest(unittest.TestCase):
    """``-``: malformed ways and JUnit fail closed deterministically."""

    def test_negative_unknown_ways_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit = _write_tree(root)
            _, by_id = tpm.load_catalog(str(catalog_path))
            # Pinned evidence-driven contract: an unknown ingest way
            # matches no evidence and fails closed naming the way; a
            # falsy way hits the requires check; a whitespace/foreign/
            # NUL way inherited by the defaulted evidence filter hits
            # the legacy ``bad --source-way`` guard.  (The upstream
            # runner refuses unknown ways before evidence is produced.)
            for bad in ("o2", "OPT", "bogus"):
                with self.subTest(way=bad):
                    with self.assertRaises(ValueError) as ctx:
                        tpm.ingest_runtests(str(junit), by_id, target="jvm",
                                            way=bad, commit="abc123")
                    self.assertIn("no runtests entries for way",
                                  str(ctx.exception))
            for bad in ("   ", 42, "no\0way"):
                with self.subTest(way=bad):
                    with self.assertRaises(ValueError) as ctx:
                        tpm.ingest_runtests(str(junit), by_id, target="jvm",
                                            way=bad, commit="abc123")
                    self.assertIn("bad --source-way", str(ctx.exception))
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id, target="jvm",
                                    way="", commit="abc123")
            self.assertIn("requires --target and --way",
                          str(ctx.exception))
            for bad in ("o2", "bogus", "", "   "):
                with self.subTest(source_way=bad):
                    with self.assertRaises(ValueError) as ctx:
                        tpm.ingest_runtests(str(junit), by_id, target="jvm",
                                            way="opt", source_way=bad)
                    self.assertIn("bad --source-way", str(ctx.exception))
            # A well-formed but absent evidence way still names the
            # filter, not the facet.
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id, target="jvm",
                                    way="O2", source_way="prof")
            self.assertIn("no runtests entries for way 'prof'",
                          str(ctx.exception))

    def test_negative_malformed_junit_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, _junit = _write_tree(root)
            _, by_id = tpm.load_catalog(str(catalog_path))
            bad_docs = {
                "truncated": "<testsuites><testsuite>",
                "wrong-root": "<foo/>",
                "nameless": ('<testsuites><testsuite id="0">'
                             '<testcase classname="normal"/>'
                             "</testsuite></testsuites>"),
                "nested-parens": ('<testsuites><testsuite id="0">'
                                  '<testcase classname="normal" '
                                  'name="a(b(c))"/>'
                                  "</testsuite></testsuites>"),
                "empty-way": ('<testsuites><testsuite id="0">'
                              '<testcase classname="normal" name="a()"/>'
                              "</testsuite></testsuites>"),
            }
            for label, doc in bad_docs.items():
                with self.subTest(doc=label):
                    p = root / ("%s.xml" % label)
                    p.write_text(doc, encoding="utf-8")
                    with self.assertRaises(ValueError):
                        tpm.ingest_runtests(str(p), by_id, target="jvm",
                                            way="normal", commit="abc123")

    def test_negative_diff_facets_self_and_unknown_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit = _write_tree(
                root, junit_text=_junit([("a", "normal", False)]))
            out = str(root / "runs.json")
            tpm.main(["ingest", "--catalog", str(catalog_path),
                      "--from-runtests", str(junit),
                      "--target", "jvm", "--way", "normal",
                      "--commit", "abc123", "--out", out])
            base = ["diff-facets", "--catalog", str(catalog_path),
                    "--runs", out, "--target-a", "jvm", "--target-b", "jvm",
                    "--out", str(root / "d.png")]
            # Same lane twice (including across alias spellings) is a
            # vacuous all-same PNG: refuse instead of rendering it.
            for way_a, way_b in (("normal", "normal"), ("opt", "O1")):
                with self.subTest(ways=(way_a, way_b)):
                    with self.assertRaises(SystemExit) as ctx:
                        tpm.main(base + ["--way-a", way_a,
                                         "--way-b", way_b])
                    self.assertIn("identical facets", str(ctx.exception))
            # Unknown ways fail closed instead of reporting an empty
            # facet diff.
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(base + ["--way-a", "normal",
                                 "--way-b", "bogus"])
            self.assertIn("bad --way-b", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
