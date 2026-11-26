# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the TypeData ns bucket.

Defect: the JVM frontend emitted ``type data`` constructors (``TypeData``)
with ``ns: "t"`` -- GHC files those 'DataCon' 'Name's in the type namespace
because they elaborate to types -- while every JSTG consumer keys
constructor identities in ``"d"`` (the ``constructorIdentity`` schema
``const``, validator V3.1/V9.1, ``Admission.conKeyOfWorker``, and the
wired-in ``Codegen`` matches) and tycon identities in ``"t"``. The
``jstg2`` validator therefore refused every document containing a
``type data`` declaration (exit 3 ``V3.1: .../ns: 'd' was expected``),
so the driver exited 3 and ten JVM-only pixel rows failed while stock
``ghc`` passed them:

* ``type-data/should_compile`` x7 (``T22948b``, ``TDDataConstructor``,
  ``TDExistential``, ``TDGADT``, ``TDGoodConsConstraints``, ``TDVector``,
  ``TD_TH_splice``),
* ``indexed-types/should_compile:T25657``,
* ``pmcheck/should_compile:T22964``,
* ``typecheck/should_compile:T22141g``.

Triage over ``docs/reports/testsuite-pixel-normal.json`` (``stock-ghc-oracle``
PASS vs ``jvm-temurin`` FAIL in both ways, replayed through the current
``extract_frontend_passthrough`` + ``extract_opt_level`` + unknown-token
classification so the ``-w`` / ``-v0`` / ``-package-db`` / ``-with-rtsopts`` /
``-fno-code`` / ``-Wunrecognised-warning-flags`` / ``-I`` / C-unit / ``+RTS``
shapes stay excluded, and with ``compile_fail`` runners excluded as
intentional): the rows that fail in both ways with an empty ``hc`` line or
in the ``type-data`` suite are exactly this ten plus ``th:T23309``, which
is excluded for a different root cause (compile-time FFI via ``runIO``,
not a validator refusal). Ground truth was reproduced live: the pinned
oracle compiles each module with exit 0, the pre-fix frontend emitted
``ns: "t"`` constructor ids (validator exit 3), and the fixed frontend
emits ``ns: "d"`` (validator exit 0) with byte-identical output for
ordinary modules. No oracle, normalizer, or golden is touched.

The fix derives the JSTG ``ns`` from the emitted entity in
``frontend/src/GhcJvm/Frontend/Export.hs`` (``entityNsFields``: constructor
``"d"``, tycon ``"t"``, bindings keep the ``OccName`` mapping) -- one
general producer rule, zero test-name special-casing. See
``Note [Constructor namespaces are entity-keyed]`` there.

Regression leg: the exact failing-first repro -- the cluster is exactly
the ten pixel ids, the entity-keyed mapping is pinned in source, and a
minimal ``type data`` module (the general ``T22948b`` shape, not the test
file) is replayed live: every constructor id carries ``ns "d"`` and
``jstg2`` exits 0 (pre-fix: ``ns "t"``, exit 3 with the V3.1 finding).

Positive (+) leg: valid boundary and real-corpus inputs behave exactly --
an ordinary data declaration still emits ``ns "d"`` constructors under an
``ns "t"`` tycon, record-field bindings keep the ``OccName`` ``"f"``
namespace (no over-normalization), and the fixed documents validate.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- flipping a constructor ``ns`` back to ``"t"`` (or a
tycon ``ns`` to ``"d"``) is refused by ``jstg2`` with exit 3, so the fix
repairs the producer without weakening the validator gate; and the fix
carries no per-test carve-out.
"""

import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
EXPORT = REPO / "frontend" / "src" / "GhcJvm" / "Frontend" / "Export.hs"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

CRASH_MARKERS = ("Uncaught exception", "HasCallStack",
                 "failed: frontend exited", "--- stderr ---")

# The exact TypeData cluster: every stock-PASS / jvm-both-ways-FAIL row
# with an empty ``hc`` line or in the type-data suite, minus ``th:T23309``
# (compile-time FFI, a different root cause that stays open).
TYPEDATA_CLUSTER = frozenset({
    "indexed-types/should_compile:T25657",
    "pmcheck/should_compile:T22964",
    "type-data/should_compile:T22948b",
    "type-data/should_compile:TDDataConstructor",
    "type-data/should_compile:TDExistential",
    "type-data/should_compile:TDGADT",
    "type-data/should_compile:TDGoodConsConstraints",
    "type-data/should_compile:TDVector",
    "type-data/should_compile:TD_TH_splice",
    "typecheck/should_compile:T22141g",
})

EXCLUDED_OTHER_CAUSE = "th:T23309"

# Minimal general ``type data`` shape (mirrors the T22948b class, not the
# test file): a type-level-only declaration whose constructors elaborate
# to types.
TYPEDATA_MODULE = (
    "{-# LANGUAGE TypeData, EmptyCase #-}\n"
    "module TypeDataNs where\n"
    "\n"
    "type data T a where\n"
    "  A :: T Int\n"
    "\n"
    "f :: T a -> ()\n"
    "f x = case x of {}\n"
)

ORDINARY_MODULE = (
    "module OrdinaryNs where\n"
    "data D = C Int\n"
    "get :: D -> Int\n"
    "get (C n) = n\n"
)

RECORD_MODULE = (
    "module RecSelNs where\n"
    "data R = MkR { fld :: Int }\n"
    "get :: R -> Int\n"
    "get = fld\n"
)


def _frontend():
    """The frontend binary under test (``GHC_JVM_FRONTEND`` override)."""
    return Path(os.environ.get("GHC_JVM_FRONTEND", str(FRONTEND)))


def _frontend_available():
    fe = _frontend()
    return fe.is_file() and os.access(fe, os.X_OK)


def _write(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    return p


def _ghc_libdir_args():
    """``--ghc-libdir`` prefix for development-build frontends.

    Installed frontends bake their libdir in via ``Paths``; a freshly
    compiled binary needs the explicit flag, supplied through
    ``GHC_JVM_GHC_LIBDIR``. Empty by default, so the argv stays
    byte-identical to the installed-frontend shape.
    """
    libdir = os.environ.get("GHC_JVM_GHC_LIBDIR", "")
    if libdir:
        return ["--ghc-libdir", libdir]
    return []


def _run_frontend(tmp, name="M.hs", text=ORDINARY_MODULE):
    src = _write(Path(tmp) / name, text)
    jstg = Path(tmp) / "jstg"
    feout = Path(tmp) / "fe"
    argv = [str(_frontend()), *_ghc_libdir_args(),
            "--jstg-out", str(jstg), "-O0",
            "-no-link", "-v0", "-outputdir", str(feout), str(src)]
    proc = subprocess.run(argv, cwd=tmp, capture_output=True,
                          text=True, timeout=300)
    docs = sorted(jstg.glob("*.jstg.json")) if jstg.is_dir() else []
    return proc, docs


def _validate(docs):
    """Run the repo ``jstg2`` validator over documents; return the proc."""
    return subprocess.run(
        [sys.executable, "-B", "-m", "jstg2",
         *(str(d) for d in docs)],
        cwd=str(REPO), capture_output=True, text=True, timeout=300)


def _assert_no_crash(test, proc):
    blob = proc.stdout + proc.stderr
    for marker in CRASH_MARKERS:
        test.assertNotIn(marker, blob, marker)


def _pixel_runs():
    return {r["target"] + ":" + r["way"]: r["outcomes"] for r in json.loads(
        (REPO / "docs/reports/testsuite-pixel-normal.json").read_text(
            encoding="utf-8"))["runs"]}


def _catalog():
    return {t["id"]: t for t in json.loads(
        (REPO / "docs/testing/testsuite-catalog.json").read_text(
            encoding="utf-8"))["tests"]}


def _prior_fixed(toks):
    return ("-w" in toks or "-v0" in toks or "-package-db" in toks
            or "-with-rtsopts" in toks or "-fno-code" in toks
            or "-Wunrecognised-warning-flags" in toks
            or toks == ["-I"]
            or any(Path(x).suffix in (".c", ".s", ".S", ".cmm", ".o", ".a")
                   for x in toks)
            or "+RTS" in toks)


def _identities(doc):
    """Every ``(entity, name, ns)`` identity triple in a JSTG document."""
    out = []

    def walk(node):
        if isinstance(node, dict):
            if {"entity", "name", "ns"} <= set(node):
                out.append((node["entity"], node["name"], node["ns"]))
            for value in node.values():
                walk(value)
        elif isinstance(node, list):
            for value in node:
                walk(value)

    walk(doc)
    return out


class TypeDataNsRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first TypeData repro."""

    def test_cluster_is_exactly_the_typedata_rows(self):
        # Corpus-scale regression (repro): across every stock-PASS /
        # jvm-both-ways-FAIL row, the ones with an empty ``hc`` line or
        # in the type-data suite are exactly the cluster plus the
        # excluded other-cause row -- the prior-fixed slices stay
        # excluded and nothing else moves. Pre-fix every cluster row
        # died in the validator (V3.1 ``ns`` refusal, driver exit 3)
        # where the oracle compiles quietly.
        byid = _catalog()
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        jvm_n = runs["jvm-temurin:normal"]
        jvm_o = runs["jvm-temurin:optasm"]
        found = set()
        for key, verdict in stock.items():
            if verdict != "PASS":
                continue
            if (jvm_n.get(key) not in ("FAIL", "FAIL:COMPILE")
                    or jvm_o.get(key) not in ("FAIL", "FAIL:COMPILE")):
                continue
            test = byid.get(key, {})
            if test.get("r") not in ("compile", "multimod_compile"):
                continue
            hc = test.get("hc") if isinstance(test.get("hc"), str) else ""
            if _prior_fixed(hc.split()):
                continue
            if hc == "" or test.get("s") == "type-data/should_compile":
                found.add(key)
        self.assertEqual(found, set(TYPEDATA_CLUSTER)
                         | {EXCLUDED_OTHER_CAUSE})

    def test_cluster_rows_fail_in_pixel_report(self):
        # Failing-first symptom, read straight from the pixel report:
        # every cluster row FAILs on jvm-temurin (both ways) while
        # stock-ghc-oracle normal passes it.
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        for way in ("normal", "optasm"):
            jvm = runs["jvm-temurin:" + way]
            for key in sorted(TYPEDATA_CLUSTER):
                with self.subTest(key=key, way=way):
                    self.assertEqual(stock.get(key), "PASS")
                    self.assertIn(jvm.get(key), ("FAIL", "FAIL:COMPILE"))

    def test_entity_ns_mapping_pinned_in_source(self):
        # Regression: the producer fix stays entity-keyed -- constructor
        # ``"d"``, tycon ``"t"``, bindings keep the OccName mapping.
        # Reverting to the OccName-derived mapping reopens the V3.1
        # refusal on the whole cluster.
        text = EXPORT.read_text(encoding="utf-8")
        for marker in ("entityNsFields \"constructor\" _ = [(\"ns\", JStr \"d\")]",
                       "entityNsFields \"tycon\" _ = [(\"ns\", JStr \"t\")]",
                       "entityNsFields _ occ = nsFields occ",
                       "Note [Constructor namespaces are entity-keyed]",
                       "See Note [Constructor namespaces are entity-keyed]"):
            self.assertIn(marker, text, marker)

    def test_no_test_name_special_casing(self):
        # Regression: the fix is one general producer rule, never a
        # per-test carve-out -- no cluster test id may appear beside it.
        text = EXPORT.read_text(encoding="utf-8")
        for test_id in sorted(TYPEDATA_CLUSTER):
            self.assertNotIn(test_id, text, test_id)
            self.assertNotIn(test_id.split(":")[-1], text, test_id)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_regression_typedata_constructor_ns_is_d(self):
        # Regression: the failing-first repro -- a minimal ``type data``
        # module emits constructor ids with ``ns "d"`` (pre-fix: ``"t"``)
        # and the document validates (pre-fix: exit 3 with the V3.1
        # ``'d' was expected`` finding).
        with tempfile.TemporaryDirectory() as tmp:
            proc, docs = _run_frontend(
                tmp, name="TypeDataNs.hs", text=TYPEDATA_MODULE)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(len(docs), 1)
            _assert_no_crash(self, proc)
            doc = json.loads(docs[0].read_text(encoding="utf-8"))
            triples = _identities(doc)
            ctors = [(name, ns) for ent, name, ns in triples
                     if ent == "constructor" and name == "A"]
            self.assertTrue(ctors, triples)
            for _, ns in ctors:
                self.assertEqual(ns, "d")
            val = _validate(docs)
            self.assertEqual(val.returncode, 0, val.stdout)
            self.assertNotIn("V3.1", val.stdout)


class TypeDataNsPositiveTest(unittest.TestCase):
    """Positive (+) leg: valid boundary and real-corpus inputs."""

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_ordinary_datacon_stays_d(self):
        # Positive (+): the valid boundary -- an ordinary data
        # declaration still emits ``ns "d"`` constructors under an
        # ``ns "t"`` tycon, and the document validates.
        with tempfile.TemporaryDirectory() as tmp:
            proc, docs = _run_frontend(
                tmp, name="OrdinaryNs.hs", text=ORDINARY_MODULE)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(len(docs), 1)
            doc = json.loads(docs[0].read_text(encoding="utf-8"))
            triples = _identities(doc)
            self.assertIn(("constructor", "C", "d"), triples)
            self.assertIn(("tycon", "D", "t"), triples)
            val = _validate(docs)
            self.assertEqual(val.returncode, 0, val.stdout)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_bindings_keep_occname_ns(self):
        # Positive (+): the no-over-normalization boundary -- binding
        # identities keep the OccName-derived namespace (term ``"v"``,
        # record-field ``"f"``), so the entity-keyed rule cannot leak
        # into locals or selectors.
        with tempfile.TemporaryDirectory() as tmp:
            proc, docs = _run_frontend(
                tmp, name="RecSelNs.hs", text=RECORD_MODULE)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(len(docs), 1)
            doc = json.loads(docs[0].read_text(encoding="utf-8"))
            triples = _identities(doc)
            self.assertIn(("constructor", "MkR", "d"), triples)
            self.assertIn(("tycon", "R", "t"), triples)
            self.assertIn(("binding", "get", "v"), triples)
            self.assertTrue(any(ent == "binding" and ns == "f"
                                for ent, _, ns in triples), triples)
            val = _validate(docs)
            self.assertEqual(val.returncode, 0, val.stdout)


class TypeDataNsNegativeTest(unittest.TestCase):
    """Negative (-) leg: corrupt inputs fail closed, gate intact."""

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_mutated_constructor_ns_still_refused(self):
        # Negative (-): the corrupt boundary -- a constructor id with
        # the pre-fix ``ns "t"`` is still refused (exit 3, V3.1), so
        # the fix repairs the producer without weakening the validator.
        with tempfile.TemporaryDirectory() as tmp:
            proc, docs = _run_frontend(
                tmp, name="TypeDataNs.hs", text=TYPEDATA_MODULE)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            doc = json.loads(docs[0].read_text(encoding="utf-8"))
            mutated = 0
            for entry in doc.get("constructors", []):
                ident = entry.get("id", {})
                if (ident.get("entity") == "constructor"
                        and ident.get("ns") == "d"):
                    ident["ns"] = "t"
                    mutated += 1
            self.assertTrue(mutated, doc)
            bad = _write(Path(tmp) / "bad.jstg.json",
                         json.dumps(doc, sort_keys=True,
                                    separators=(",", ":")))
            val = _validate([bad])
            self.assertEqual(val.returncode, 3, val.stdout)
            self.assertIn("V3.1", val.stdout)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_mutated_tycon_ns_still_refused(self):
        # Negative (-): the corrupt boundary -- a tycon id with a
        # constructor ``ns "d"`` is still refused (exit 3), pinning the
        # other half of the entity-keyed invariant.
        with tempfile.TemporaryDirectory() as tmp:
            proc, docs = _run_frontend(
                tmp, name="OrdinaryNs.hs", text=ORDINARY_MODULE)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            doc = json.loads(docs[0].read_text(encoding="utf-8"))
            mutated = 0
            for entry in doc.get("tycons", []):
                ident = entry.get("id", {})
                if (ident.get("entity") == "tycon"
                        and ident.get("ns") == "t"):
                    ident["ns"] = "d"
                    mutated += 1
            self.assertTrue(mutated, doc)
            bad = _write(Path(tmp) / "bad.jstg.json",
                         json.dumps(doc, sort_keys=True,
                                    separators=(",", ":")))
            val = _validate([bad])
            self.assertEqual(val.returncode, 3, val.stdout)


if __name__ == "__main__":
    unittest.main()
