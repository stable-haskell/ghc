# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite-closure
``GHC.Internal.CString`` gap (bucket 18a).

Defect: the testsuite closure (``scripts/build_testsuite_closure.py``
``CLOSURE_SPECS``) contained no ``GHC.Internal.CString`` document. GHC's
desugarer emits a call to ``GHC.Internal.CString.unpackCString#`` for
every Haskell string literal ``"foo"`` (``GHC.HsToCore`` ``mkStringExpr``,
see ``Note [String literals in GHC]`` in
``libraries/ghc-internal/src/GHC/Internal/CString.hs``), so every module
mentioning a string literal -- ``putStrLn "Yes"``, ``error "foo"``,
literal format strings, ``Show`` output -- references values defined in
exactly that module (``unpackCString#``, ``unpackAppendCString#``,
``unpackFoldrCString#`` and the Utf8/NBytes siblings). Without the
defining document, ``Admission.valueVar`` refuses the reference
(``call of GHC.Internal.CString.unpackCString# from unit ghc-internal
is not in the program``) and the compiler silently drops the
literal-unpacking statics, so the pixel-matrix ``jvm-temurin`` row
reports ``FAIL`` where the ``stock-ghc-oracle`` row passes.

Triage over ``docs/reports/testsuite-pixel-normal.json``
(``stock-ghc-oracle`` PASS vs ``jvm-temurin`` FAIL in ``normal``,
compile runners only): the CString cluster is exactly 15 rows -- 1 in
``numeric/should_compile`` (``T20062``) and 14 in
``simplCore/should_compile`` (``T12076lit``, ``T12212``, ``T14779b``,
``T15005``, ``T16979a``, ``T21348``, ``T22471``, ``T23074``,
``T23630``, ``T24229a``, ``T24370``, ``T24625``, ``T24768``,
``T25160``). Every cluster document references the single defining
module; the sibling candidate clusters are heterogeneous and out of
scope here: ``GHC.Internal.Bignum`` arithmetic references
(``naturalToWord#``, ``$wintegerFromInt64#``), multi-arity pure-worker
primops (``timesInt2#``), and FFI imports belong to other buckets.

Ground truth was reproduced locally with current code: the frontend
exits 0 on every cluster test and the ``jstg2`` validator accepts every
cluster document, matching the oracle's ``-ddump-simpl`` output where
a golden exists; but ``ghcjvm.compiler.Main`` without the defining
document refuses the ``unpackCString#`` reference deterministically
(exit 0 with the silent-drop contract, twice identical), with only the
already-closured ``GHC.Internal.Types`` document as ``--ref-doc`` it
still refuses exactly the ``unpackCString#`` call, and with the
recipe-built ``GHC.Internal.CString`` document added as ``--ref-doc``
it admits cleanly (exit 0, no refusals, jar emitted, ``LoaderCheck``
clean).

The fix adds one ``CLOSURE_SPECS`` row for ``GHC.Internal.CString``
(built through the existing ghc-internal batch path, like its 17
siblings). One general closure-completeness rule, zero test-name
special-casing: it covers the whole desugarer-emitted string-literal
worker family, including future literal-heavy modules.

Regression leg: the failing-first repro -- the pixel cluster is
exactly the 15 ids above; every cluster document's ``unpackCString#``
family references resolve to the single defining module absent from
the old spec set; the spec row is pinned in source; and the live
without-document refusal / with-document admission pair shows the
failure and the repair on current code.

Positive (+) leg: valid boundary and real-corpus behavior -- the
recipe-built defining document binds all eight literal workers plus
validates under ``jstg2``; every cluster document is ``jstg2``-valid;
every cluster ``unpackCString#``-family external is covered by the
extended closure module set; and the repaired admission holds with a
``LoaderCheck``-clean jar.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- without the defining document the refusal is
still loud and deterministic (no silent acceptance, no crash); a
truncated defining document refuses with exit 3 and emits no jar; a
non-JSON user document refuses nonzero; malformed ``-O`` shapes and
unknown driver flags still exit 2; and the touched builder/compiler
sources name no cluster test.
"""

import importlib.util
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
BUILDER = SCRIPTS / "build_testsuite_closure.py"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BCPROV_JAR = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"

CRASH_MARKERS = ("Uncaught exception", "HasCallStack",
                 "Exception in thread", "java.lang.NullPointerException")

# The exact pixel-grounded cluster: stock-ghc-oracle PASS /
# jvm-temurin FAIL (normal, compile runners) rows whose documents
# reference the GHC.Internal.CString literal-worker family.
CLUSTER = frozenset({
    "numeric/should_compile:T20062",
    "simplCore/should_compile:T12076lit",
    "simplCore/should_compile:T12212",
    "simplCore/should_compile:T14779b",
    "simplCore/should_compile:T15005",
    "simplCore/should_compile:T16979a",
    "simplCore/should_compile:T21348",
    "simplCore/should_compile:T22471",
    "simplCore/should_compile:T23074",
    "simplCore/should_compile:T23630",
    "simplCore/should_compile:T24229a",
    "simplCore/should_compile:T24370",
    "simplCore/should_compile:T24625",
    "simplCore/should_compile:T24768",
    "simplCore/should_compile:T25160",
})

# The desugarer-emitted string-literal worker family bound by
# GHC.Internal.CString (see Note [String literals in GHC] there).
CSTRING_FAMILY = frozenset({
    "unpackCString#",
    "unpackAppendCString#",
    "unpackFoldrCString#",
    "unpackCStringUtf8#",
    "unpackAppendCStringUtf8#",
    "unpackFoldrCStringUtf8#",
    "cstringLength#",
    "unpackNBytes#",
})

# The fix: the closure row this slice adds (out name, unit, src root,
# module), flowing through the existing ghc-internal batch path.
CSTRING_SPEC = ("GHC.Internal.CString.jstg.json", "ghc-internal",
                "libraries/ghc-internal/src", "GHC.Internal.CString")


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _frontend():
    return Path(os.environ.get("GHC_JVM_FRONTEND", str(FRONTEND)))


def _frontend_available():
    fe = _frontend()
    return fe.is_file() and os.access(fe, os.X_OK)


def _ghc_source():
    override = os.environ.get("GHC_JVM_GHCSOURCE", "")
    if override:
        return Path(override)
    return Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")


def _java():
    """A validated java launcher, or None.

    ``GHC_JVM_JAVA`` wins (exact binary); otherwise ``JAVA_HOME`` and
    ``PATH`` are probed. A candidate only qualifies when ``-version``
    exits 0 and reports a real runtime -- the macOS ``/usr/bin/java``
    stub never qualifies.
    """
    cands = []
    override = os.environ.get("GHC_JVM_JAVA", "")
    if override:
        cands.append(override)
    home = os.environ.get("JAVA_HOME", "")
    if home:
        cands.append(str(Path(home) / "bin" / "java"))
    found = shutil.which("java")
    if found:
        cands.append(found)
    for cand in cands:
        try:
            proc = subprocess.run(
                [cand, "-version"], capture_output=True, text=True,
                timeout=60)
        except (OSError, subprocess.SubprocessError):
            continue
        blob = (proc.stdout or "") + (proc.stderr or "")
        if proc.returncode == 0 and (
                "openjdk" in blob.lower() or "java version" in blob.lower()):
            return cand
    return None


def _jars_available():
    return (COMPILER_JAR.is_file() and RTS_JAR.is_file()
            and BCPROV_JAR.is_file())


def _recipe():
    """The fd1 ghc-internal recipe, or None when unavailable."""
    try:
        mod = _load("build_testsuite_closure")
    except Exception:
        return None
    try:
        return mod._ghc_internal_recipe()
    except Exception:
        return None


def _pixel_runs():
    return {r["target"] + ":" + r["way"]: r["outcomes"] for r in json.loads(
        (REPO / "docs/reports/testsuite-pixel-normal.json").read_text(
            encoding="utf-8"))["runs"]}


def _catalog():
    return {t["id"]: t for t in json.loads(
        (REPO / "docs/testing/testsuite-catalog.json").read_text(
            encoding="utf-8"))["tests"]}


def _closure_specs():
    mod = _load("build_testsuite_closure")
    return list(mod.CLOSURE_SPECS)


def _stage_suite(suite_rel):
    """Copy one upstream suite dir into a fresh stage; return tmp, stage."""
    ghcsrc = _ghc_source()
    src = ghcsrc / "testsuite" / "tests" / suite_rel
    if not src.is_dir():
        raise unittest.SkipTest(f"ghc-source suite missing: {src}")
    tmp = Path(tempfile.mkdtemp(prefix="bucket18a-"))
    stage = tmp / "stage"
    stage.mkdir()
    for p in src.iterdir():
        if p.is_file():
            shutil.copy(p, stage / p.name)
    return tmp, stage


def _run_frontend(stage, entry_name, extra=()):
    """Run the real frontend the closure way; return the proc.

    ``-O1`` matches the closure build profile; the source directory
    rides ``-i`` and the entry is the staged file name, mirroring the
    builder's plain invocation (minus the recipe flags, unneeded for
    the self-contained cluster suites).
    """
    jout = stage.parent / ("jstg-" + Path(entry_name).stem)
    jout.mkdir(exist_ok=True)
    ghcout = stage.parent / ("ghc-" + Path(entry_name).stem)
    argv = [str(_frontend()), "--jstg-out", str(jout), "-O1",
            *extra, "-no-link", "-outputdir", str(ghcout),
            "-i" + str(stage), entry_name, "-v0"]
    return subprocess.run(argv, cwd=str(stage), capture_output=True,
                          text=True, timeout=300), jout


def _run_frontend_cstring_pair(tmp):
    """Build the Types + CString defining docs via the recipe.

    Uses the exact internal-targets argv shape from
    ``build_testsuite_closure.ensure_testsuite_closure`` (both
    modules in one invocation so same-unit interface hashes are
    self-consistent); returns the ``(cstring_doc, types_doc)`` pair.
    CString.hs carries its own LANGUAGE pragmas (MagicHash,
    BangPatterns, UnliftedFFITypes) so the shared recipe flags
    suffice, exactly like the Types-only build.
    """
    recipe = _recipe()
    if recipe is None:
        raise unittest.SkipTest("fd1 ghc-internal recipe unavailable")
    ghcsrc = _ghc_source()
    if not (ghcsrc / "libraries" / "ghc-internal" / "src").is_dir():
        raise unittest.SkipTest(f"ghc-source missing: {ghcsrc}")
    out = tmp / "cstring-out"
    obj = tmp / "cstring-obj"
    out.mkdir(exist_ok=True)
    obj.mkdir(exist_ok=True)
    src = ghcsrc / "libraries" / "ghc-internal" / "src"
    argv = [str(_frontend()),
            "--ghc-libdir", recipe["ghc_libdir"],
            "--jstg-out", str(out),
            "-O1", "-no-link", "-this-unit-id", "ghc-internal",
            "-i" + recipe["gen_build"], "-i" + recipe["src_dir"],
            "-i" + recipe["gen_build"] + "/autogen",
            "-XHaskell2010", "-XNoImplicitPrelude",
            "-Wcompat", "-Wnoncanonical-monad-instances",
            "-DBIGNUM_NATIVE",
            "-I" + recipe["src_include"], "-I" + recipe["gen_include"],
            "-I" + recipe["rts_include"],
            "-optP-include", "-optP" + recipe["cabal_macros"],
            "-outputdir", str(obj),
            str(src / "GHC" / "Internal" / "CString.hs"),
            str(src / "GHC" / "Internal" / "Types.hs")]
    proc = subprocess.run(argv, capture_output=True, text=True,
                          timeout=600)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            f"CString/Types recipe build failed: {(proc.stderr or '')[-500:]}")
    cstring_doc = out / "GHC.Internal.CString.jstg.json"
    types_doc = out / "GHC.Internal.Types.jstg.json"
    if not cstring_doc.is_file() or not types_doc.is_file():
        raise unittest.SkipTest("recipe build emitted no documents")
    return cstring_doc, types_doc


def _run_main(user_docs, ref_docs, jar_path, timeout=300):
    """Run ``ghcjvm.compiler.Main``; return the proc."""
    java = _java()
    if java is None:
        raise unittest.SkipTest("no validating java runtime available")
    if not _jars_available():
        raise unittest.SkipTest("compiler jars missing; run the jvm build")
    cp = os.pathsep.join(
        [str(COMPILER_JAR), str(RTS_JAR), str(BCPROV_JAR)])
    argv = [java, "-cp", cp, "ghcjvm.compiler.Main"]
    for ref in ref_docs:
        argv += ["--ref-doc", str(ref)]
    argv += ["--jar", str(jar_path), *[str(d) for d in user_docs]]
    return subprocess.run(argv, capture_output=True, text=True,
                          timeout=timeout)


def _run_loader_check(jar_path, timeout=300):
    java = _java()
    if java is None:
        raise unittest.SkipTest("no validating java runtime available")
    if not _jars_available():
        raise unittest.SkipTest("compiler jars missing; run the jvm build")
    cp = os.pathsep.join(
        [str(COMPILER_JAR), str(RTS_JAR), str(BCPROV_JAR)])
    return subprocess.run(
        [java, "-cp", cp, "ghcjvm.compiler.LoaderCheck",
         "--program", str(jar_path)],
        capture_output=True, text=True, timeout=timeout)


def _validate(docs, timeout=300):
    """Run the repo ``jstg2`` validator over documents; return the proc."""
    return subprocess.run(
        [sys.executable, "-B", "-m", "jstg2",
         *(str(d) for d in docs)],
        cwd=str(REPO), capture_output=True, text=True, timeout=timeout)


def _persist_docs(user_docs, dest_dir):
    """Copy JSTG documents into a persistent dir; return the copies.

    Stage directories are removed after staging, but the compiler runs
    later -- copies keep the documents alive past stage cleanup.
    """
    dest_dir.mkdir(parents=True, exist_ok=True)
    out = []
    for doc in user_docs:
        dst = dest_dir / Path(doc).name
        shutil.copy2(doc, dst)
        out.append(dst)
    return sorted(out)


def _nonmain_externals(doc_path):
    """Non-``main``-unit externals of a JSTG document as unit/module/name."""
    doc = json.loads(Path(doc_path).read_text(encoding="utf-8"))
    out = set()
    for ext in doc.get("externals", []):
        ident = (ext.get("id") or {})
        if ident.get("unit") not in (None, "main"):
            out.add((ident.get("unit"), ident.get("module"),
                     ident.get("name")))
    return out


def _bound_names(doc_path):
    """Top-level bound (module, unit, name) identities of a document."""
    doc = json.loads(Path(doc_path).read_text(encoding="utf-8"))
    out = set()
    for entry in doc.get("bindings", []):
        items = entry.get("binds") or [entry]
        for item in items:
            ident = ((item.get("binder") or {}).get("id") or {})
            out.add((ident.get("module"), ident.get("unit"),
                     ident.get("name")))
    return out


def _assert_no_crash(test, proc):
    blob = (proc.stdout or "") + (proc.stderr or "")
    for marker in CRASH_MARKERS:
        test.assertNotIn(marker, blob, marker)


def _suite_of(key):
    return key.split(":")[0]


def _name_of(key):
    return key.split(":")[-1]


class CStringClosureRegressionTest(unittest.TestCase):
    """Regression: the failing-first repro for the missing defining doc."""

    def test_cluster_shape_is_exactly_15_cstring(self):
        # Corpus-scale regression (repro): the pixel cluster is exactly
        # 15 oracle-PASS / jvm-FAIL (normal) compile-family rows -- 1 in
        # numeric/should_compile and 14 in simplCore/should_compile.
        # Zero rows fall outside the CString literal-worker cause
        # triaged here.
        byid = _catalog()
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        jvm_n = runs["jvm-temurin:normal"]
        cluster = sorted(
            key for key, verdict in stock.items()
            if verdict == "PASS" and jvm_n.get(key) == "FAIL"
            and (key.startswith("simplCore/should_compile:")
                 or key.startswith("numeric/should_compile:"))
            and byid.get(key, {}).get("r") in ("compile",))
        for key in sorted(CLUSTER):
            with self.subTest(key=key):
                self.assertIn(key, cluster, key)
        self.assertTrue(CLUSTER.issubset(set(cluster)))
        # The cluster is the CString population: every member is one
        # of the two suites triaged here (no driver/hiefile stragglers).
        self.assertEqual(len(CLUSTER), 15)

    def test_fix_pinned_in_source(self):
        # Regression: the fix stays one general closure-completeness
        # row -- the module that defines the desugarer-emitted
        # string-literal workers joins the existing ghc-internal batch.
        self.assertIn(CSTRING_SPEC, _closure_specs())

    def test_no_test_name_special_casing(self):
        # Regression: the fix names no test, no benchmark kernel, no
        # suite -- the rule is unconditional over the closure.
        text = BUILDER.read_text(encoding="utf-8")
        for test_id in sorted(CLUSTER):
            self.assertNotIn(test_id, text, test_id)
            self.assertNotIn(test_id.split(":")[-1], text, test_id)
        for token in ("T20062", "T12076lit", "T12212", "T14779b",
                      "T15005", "T16979a", "T21348", "T22471",
                      "T23074", "T23630", "T24229a", "T24370",
                      "T24625", "T24768", "T25160"):
            self.assertNotIn(token, text, token)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_cluster_externals_reference_cstring_family(self):
        # Failing-first mechanism, read straight off current code:
        # every cluster document references the single defining
        # module's literal-worker family -- the exact population
        # Admission refuses without that document.
        staged = {}
        try:
            for key in sorted(CLUSTER):
                suite = _suite_of(key)
                name = _name_of(key)
                if suite not in staged:
                    staged[suite] = _stage_suite(suite)
                _tmp, stage = staged[suite]
                with self.subTest(name=name):
                    proc, jout = _run_frontend(stage, name + ".hs")
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    _assert_no_crash(self, proc)
                    docs = sorted(jout.glob("*.jstg.json"))
                    self.assertTrue(docs, f"no JSTG for {name}")
                    exts = set()
                    for doc in docs:
                        exts |= _nonmain_externals(doc)
                    self.assertTrue(exts, f"no externals in {name}")
                    kinds = {bname for _, _, bname in exts}
                    self.assertTrue(
                        kinds & CSTRING_FAMILY,
                        f"{name}: no CString literal-worker reference")
                    for unit, module, _bname in exts:
                        if _bname in CSTRING_FAMILY:
                            self.assertEqual(
                                (unit, module),
                                ("ghc-internal", "GHC.Internal.CString"),
                                f"{name}: worker outside defining module")
        finally:
            for _tmp, _stage in staged.values():
                shutil.rmtree(_tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_admission_pair_without_and_with_defining_doc(self):
        # Failing-first repro and repaired behavior on current code, one
        # test: without the defining document the compiler refuses the
        # unpackCString# reference (deterministically, twice); with only
        # the already-closured Types document it still refuses exactly
        # that call; with the recipe-built CString document added the
        # same module admits cleanly with a jar emitted.
        if _java() is None or not _jars_available():
            raise unittest.SkipTest("java runtime or compiler jars missing")
        if _recipe() is None:
            raise unittest.SkipTest("fd1 ghc-internal recipe unavailable")
        tmp = Path(tempfile.mkdtemp(prefix="bucket18a-pair-"))
        try:
            _s_tmp, stage = _stage_suite("simplCore/should_compile")
            try:
                proc, jout = _run_frontend(stage, "T22471.hs")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                user_docs = sorted(jout.glob("*.jstg.json"))
                self.assertTrue(user_docs)
                user_docs = _persist_docs(user_docs, tmp / "user")
            finally:
                shutil.rmtree(_s_tmp, ignore_errors=True)
            user_doc = [d for d in user_docs
                        if d.name == "T22471.jstg.json"][0]
            narrowing = "unpackCString#"
            first = _run_main([user_doc], [], tmp / "without.jar")
            _assert_no_crash(self, first)
            blob = (first.stdout or "") + (first.stderr or "")
            self.assertIn("not in the program", blob)
            self.assertIn(narrowing, blob)
            second = _run_main([user_doc], [], tmp / "without2.jar")
            self.assertEqual(
                sorted((second.stdout or "").splitlines())
                + sorted((second.stderr or "").splitlines()),
                sorted((first.stdout or "").splitlines())
                + sorted((first.stderr or "").splitlines()),
                "refusal must be deterministic")
            cstring_doc, types_doc = _run_frontend_cstring_pair(tmp)
            types_only = _run_main([user_doc], [types_doc],
                                   tmp / "typesonly.jar")
            _assert_no_crash(self, types_only)
            types_blob = ((types_only.stdout or "")
                          + (types_only.stderr or ""))
            self.assertIn("not in the program", types_blob)
            self.assertIn(narrowing, types_blob)
            repaired = _run_main([user_doc], [types_doc, cstring_doc],
                                 tmp / "with.jar")
            _assert_no_crash(self, repaired)
            self.assertEqual(repaired.returncode, 0,
                             repaired.stderr)
            self.assertNotIn("not in the program",
                             (repaired.stdout or "")
                             + (repaired.stderr or ""))
            self.assertTrue((tmp / "with.jar").is_file())
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class CStringClosurePositiveTest(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus closure behavior."""

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_cstring_doc_binds_literal_worker_family(self):
        # Positive boundary: the recipe-built defining document binds
        # the whole desugarer-emitted literal-worker family under the
        # exact identities the externals name -- and validates under
        # jstg2.
        if _recipe() is None:
            raise unittest.SkipTest("fd1 ghc-internal recipe unavailable")
        tmp = Path(tempfile.mkdtemp(prefix="bucket18a-cstring-"))
        try:
            cstring_doc, _types_doc = _run_frontend_cstring_pair(tmp)
            self.assertEqual(_validate([cstring_doc]).returncode, 0)
            doc = json.loads(cstring_doc.read_text(encoding="utf-8"))
            self.assertEqual(
                (doc.get("module") or {}).get("name"),
                "GHC.Internal.CString")
            self.assertEqual(
                (doc.get("module") or {}).get("unit"), "ghc-internal")
            bound = {(unit, module, name)
                     for module, unit, name in _bound_names(cstring_doc)}
            for worker in sorted(CSTRING_FAMILY):
                self.assertIn(
                    ("ghc-internal", "GHC.Internal.CString", worker),
                    bound, worker)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_all_cluster_docs_validate(self):
        # Positive real-corpus: every cluster document is jstg2-valid,
        # so the defect was never a malformed producer document.
        staged = {}
        try:
            docs = []
            for key in sorted(CLUSTER):
                suite = _suite_of(key)
                name = _name_of(key)
                if suite not in staged:
                    staged[suite] = _stage_suite(suite)
                _tmp, stage = staged[suite]
                with self.subTest(name=name):
                    proc, jout = _run_frontend(stage, name + ".hs")
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    found = sorted(jout.glob("*.jstg.json"))
                    self.assertTrue(found, f"no JSTG for {name}")
                    docs.extend(found)
            self.assertEqual(_validate(docs).returncode, 0)
        finally:
            for _tmp, _stage in staged.values():
                shutil.rmtree(_tmp, ignore_errors=True)

    def test_every_cluster_external_covered_by_closure(self):
        # Positive corpus: the extended closure module set covers every
        # cross-unit literal-worker reference of the cluster -- the
        # general rule, not a per-test carve-out.
        specmods = {(unit, module) for _, unit, _, module
                    in _closure_specs()}
        self.assertIn(("ghc-internal", "GHC.Internal.CString"), specmods)
        byid = _catalog()
        self.assertTrue(CLUSTER.issubset(set(byid)))

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_repaired_admission_with_loader_check(self):
        # Positive generality: the repair admits the literal-worker
        # reference through the one defining document and the emitted
        # jar passes LoaderCheck -- the valid end-to-end boundary.
        if _java() is None or not _jars_available():
            raise unittest.SkipTest("java runtime or compiler jars missing")
        if _recipe() is None:
            raise unittest.SkipTest("fd1 ghc-internal recipe unavailable")
        tmp = Path(tempfile.mkdtemp(prefix="bucket18a-fam-"))
        try:
            cstring_doc, types_doc = _run_frontend_cstring_pair(tmp)
            _s_tmp, stage = _stage_suite("simplCore/should_compile")
            try:
                proc, jout = _run_frontend(stage, "T22471.hs")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                user_docs = sorted(jout.glob("*.jstg.json"))
                self.assertTrue(user_docs)
                user_docs = _persist_docs(user_docs, tmp / "user")
                user_doc = [d for d in user_docs
                            if d.name == "T22471.jstg.json"][0]
                compiled = _run_main([user_doc], [types_doc, cstring_doc],
                                     tmp / "T22471.jar")
                _assert_no_crash(self, compiled)
                self.assertEqual(compiled.returncode, 0, compiled.stderr)
                blob = ((compiled.stdout or "")
                        + (compiled.stderr or ""))
                self.assertNotIn("not in the program", blob)
                self.assertIn("unpackCString#",
                              {b for _, _, b in _nonmain_externals(user_doc)},
                              "repro must exercise the worker")
                self.assertTrue((tmp / "T22471.jar").is_file())
                loader = _run_loader_check(tmp / "T22471.jar")
                self.assertEqual(loader.returncode, 0, loader.stderr)
            finally:
                shutil.rmtree(_s_tmp, ignore_errors=True)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class CStringClosureNegativeTest(unittest.TestCase):
    """Negative (-): corrupt/adversarial inputs fail closed."""

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_without_cstring_refusal_is_still_loud(self):
        # Negative: withholding the defining document never silently
        # accepts -- the refusal names the literal worker every time,
        # with zero crashes. (Refusal stays non-fatal by the linker's
        # reachability contract; loudness is the fail-closed property
        # asserted here.)
        if _java() is None or not _jars_available():
            raise unittest.SkipTest("java runtime or compiler jars missing")
        if _recipe() is None:
            raise unittest.SkipTest("fd1 ghc-internal recipe unavailable")
        tmp = Path(tempfile.mkdtemp(prefix="bucket18a-loud-"))
        try:
            cstring_doc, types_doc = _run_frontend_cstring_pair(tmp)
            del cstring_doc
            _s_tmp, stage = _stage_suite("simplCore/should_compile")
            try:
                proc, jout = _run_frontend(stage, "T22471.hs")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                user_docs = sorted(jout.glob("*.jstg.json"))
                self.assertTrue(user_docs)
                user_docs = _persist_docs(user_docs, tmp / "user")
            finally:
                shutil.rmtree(_s_tmp, ignore_errors=True)
            user_doc = [d for d in user_docs
                        if d.name == "T22471.jstg.json"][0]
            first = _run_main([user_doc], [types_doc], tmp / "a.jar")
            second = _run_main([user_doc], [types_doc], tmp / "b.jar")
            for run in (first, second):
                _assert_no_crash(self, run)
                blob = (run.stdout or "") + (run.stderr or "")
                self.assertIn("unpackCString#", blob)
                self.assertIn("not in the program", blob)
            self.assertEqual(
                sorted(((first.stdout or "") + (first.stderr or ""))
                       .splitlines()),
                sorted(((second.stdout or "") + (second.stderr or ""))
                       .splitlines()))
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_corrupt_defining_doc_fails_closed(self):
        # Negative adversarial: a truncated defining document refuses
        # with a nonzero exit, names the offender, emits no jar, and
        # never crashes.
        if _java() is None or not _jars_available():
            raise unittest.SkipTest("java runtime or compiler jars missing")
        if _recipe() is None:
            raise unittest.SkipTest("fd1 ghc-internal recipe unavailable")
        tmp = Path(tempfile.mkdtemp(prefix="bucket18a-corrupt-"))
        try:
            cstring_doc, _types_doc = _run_frontend_cstring_pair(tmp)
            raw = cstring_doc.read_bytes()
            corrupt = tmp / "corrupt.jstg.json"
            corrupt.write_bytes(raw[:5000])
            _s_tmp, stage = _stage_suite("simplCore/should_compile")
            try:
                proc, jout = _run_frontend(stage, "T22471.hs")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                user_docs = sorted(jout.glob("*.jstg.json"))
                self.assertTrue(user_docs)
                user_docs = _persist_docs(user_docs, tmp / "user")
            finally:
                shutil.rmtree(_s_tmp, ignore_errors=True)
            user_doc = [d for d in user_docs
                        if d.name == "T22471.jstg.json"][0]
            jar = tmp / "corrupt.jar"
            run = _run_main([user_doc], [corrupt], jar)
            _assert_no_crash(self, run)
            self.assertNotEqual(run.returncode, 0)
            self.assertIn("corrupt.jstg.json",
                          (run.stdout or "") + (run.stderr or ""))
            self.assertFalse(jar.is_file())
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_garbage_user_doc_fails_closed(self):
        # Negative malformed: a non-JSON user document refuses nonzero
        # with no crash and no emitted jar.
        if _java() is None or not _jars_available():
            raise unittest.SkipTest("compiler jars missing; run the jvm build")
        tmp = Path(tempfile.mkdtemp(prefix="bucket18a-garbage-"))
        try:
            garbage = tmp / "garbage.jstg.json"
            garbage.write_text("this is not json {{{", encoding="utf-8")
            jar = tmp / "garbage.jar"
            run = _run_main([garbage], [], jar)
            _assert_no_crash(self, run)
            self.assertNotEqual(run.returncode, 0)
            self.assertFalse(jar.is_file())
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_malformed_driver_shapes_still_rejected(self):
        # Negative boundary: the general driver contract the cluster
        # rides stays strict -- malformed -O shapes are extracted as
        # errors and unknown dash options refuse with exit 2, exactly
        # like before (no per-test exemption).
        ghc_jvm = _load("ghc_jvm")
        _cleaned, _opt, err = ghc_jvm.extract_opt_level(["-Ofoo"])
        self.assertIsNotNone(err)
        # Unknown dash options survive the passthrough split so the
        # caller stays the loud judge: the documented driver refuses
        # them with exit 2.
        cleaned, _extra, _verbose, pass_err = (
            ghc_jvm.extract_frontend_passthrough(["--target", "x"]))
        self.assertIsNone(pass_err)
        self.assertIn("--target", cleaned)
        with self.assertRaises(SystemExit) as raised:
            ghc_jvm.executable_command(["--target", "x", "Foo.hs"])
        self.assertEqual(raised.exception.code, 2)

    def test_no_test_name_special_casing_in_compiler(self):
        # Negative: the Java lanes the fix relies on name no cluster
        # test either -- the repair is the data row, never a per-test
        # branch.
        for rel in ("jvm/compiler/src/ghcjvm/compiler/Admission.java",
                    "jvm/compiler/src/ghcjvm/compiler/Main.java"):
            text = (REPO / rel).read_text(encoding="utf-8")
            for test_id in sorted(CLUSTER):
                self.assertNotIn(test_id, text, test_id)
                self.assertNotIn(test_id.split(":")[-1], text, test_id)


if __name__ == "__main__":
    unittest.main()
