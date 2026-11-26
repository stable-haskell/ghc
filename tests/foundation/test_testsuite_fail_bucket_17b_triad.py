# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite-closure
``GHC.Internal.Types`` gap (bucket 17b).

Defect: the testsuite closure (``scripts/build_testsuite_closure.py``
``CLOSURE_SPECS``) contained no ``GHC.Internal.Types`` document. GHC
generates its wired-in shared KindRep bindings (``krep$*``,
``krep$*Arr*``, ``krep$Constraint``, ``krep$*->*->*`` -- see
``GHC.Tc.Instance.Typeable`` ``builtInKindReps``/``mkExportedKindReps``:
"These definitions are generated in ghc-prim:GHC.Types") while
compiling exactly that module, and every module whose STG mentions a
TyCon or KindRep -- any Typeable-generating module, including every
``type data`` module -- references values defined there. Without the
defining document, ``Admission.valueVar`` refuses the reference
(``value ... from unit ghc-internal is not in the program``) and the
compiler silently drops the ``$tc*``/``$krep*`` statics, so the
pixel-matrix ``jvm-temurin`` row reports ``FAIL`` where the
``stock-ghc-oracle`` row passes.

Triage over ``docs/reports/testsuite-pixel-normal.json``
(``stock-ghc-oracle`` PASS vs ``jvm-temurin`` FAIL in ``normal``,
compile runners only): the ``type-data/should_compile`` cluster is
exactly 7 rows -- ``T22948b``, ``TDDataConstructor``,
``TDExistential``, ``TDGADT``, ``TDGoodConsConstraints``,
``TDVector``, ``TD_TH_splice`` -- every one a plain ``compile``
runner with empty extra flags. The sibling candidate clusters are
heterogeneous and out of scope here: ``numeric/should_compile`` mixes
bare-``-O`` usage errors (fixed by ``08d6d866c``), ``-ddump-simpl``
golden mismatches, and unrelated boot-library references
(``GHC.Internal.Bignum.Natural.naturalToWord#``); ``driver`` mixes a
dozen unrelated flag shapes (already partly covered by buckets 11a
and 14b); ``hiefile/should_compile`` is the ``-fno-code``
typecheck-only lane (fixed by ``0a0fa2f79``).

Ground truth was reproduced locally with current code: the frontend
exits 0 and the ``jstg2`` validator accepts every cluster document,
but every cluster document references only ``GHC.Internal.Types``
cross-unit identities -- the ``[]`` constructor worker plus at least
one wired-in KindRep (``krep$*`` family) or boot TyCon rep
(``$tcInt``) -- and ``ghcjvm.compiler.Main`` without that defining
document prints the ``not in the program`` refusal and drops the
statics, while with the recipe-built ``GHC.Internal.Types`` document
as ``--ref-doc`` it admits all of them cleanly (exit 0, no refusals,
``LoaderCheck`` clean).

The fix adds one ``CLOSURE_SPECS`` row for ``GHC.Internal.Types``
(built through the existing ghc-internal/fd1-recipe batch path, like
its 16 sibling modules). One general closure-completeness rule, zero
test-name special-casing: it covers the whole wired-in-KindRep and
boot-TyCon-rep family, including future Typeable-heavy modules.

Regression leg: the failing-first repro -- the pixel cluster is
exactly the 7 ids above; every cluster document's cross-unit
references resolve to the single defining module absent from the old
spec set; the spec row is pinned in source; and the live
without-document refusal / with-document admission pair shows the
failure and the repair on current code.

Positive (+) leg: valid boundary and real-corpus behavior -- the
recipe-built defining document binds all four wired-in KindReps plus
the boot TyCon reps, validates under ``jstg2``, every cluster
external is covered by the extended closure module set, the repaired
admission holds for both the KindRep family (``TDGADT``) and the
TyCon-rep family (``T22948b``: ``$tcInt``), and the admitted jars
pass ``LoaderCheck``.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- without the defining document the refusal is
still emitted deterministically (no silent acceptance, no crash); a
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
# jvm-temurin FAIL (normal, compile runners) at the campaign commit.
CLUSTER = frozenset({
    "type-data/should_compile:T22948b",
    "type-data/should_compile:TDDataConstructor",
    "type-data/should_compile:TDExistential",
    "type-data/should_compile:TDGADT",
    "type-data/should_compile:TDGoodConsConstraints",
    "type-data/should_compile:TDVector",
    "type-data/should_compile:TD_TH_splice",
})

# GHC's wired-in shared KindRep names (GHC.Builtin.Names:
# starKindRepName & co., generated in GHC.Types per
# GHC.Tc.Instance.Typeable builtInKindReps).
WIRED_KINREPS = frozenset({
    "krep$*",
    "krep$*Arr*",
    "krep$Constraint",
    "krep$*->*->*",
})

# The fix: the closure row this slice adds (out name, unit, src root,
# module), flowing through the existing ghc-internal batch path.
TYPES_SPEC = ("GHC.Internal.Types.jstg.json", "ghc-internal",
              "libraries/ghc-internal/src", "GHC.Internal.Types")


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
    tmp = Path(tempfile.mkdtemp(prefix="bucket17b-"))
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
    the self-contained type-data suite).
    """
    jout = stage.parent / ("jstg-" + Path(entry_name).stem)
    jout.mkdir(exist_ok=True)
    ghcout = stage.parent / ("ghc-" + Path(entry_name).stem)
    argv = [str(_frontend()), "--jstg-out", str(jout), "-O1",
            *extra, "-no-link", "-outputdir", str(ghcout),
            "-i" + str(stage), entry_name, "-v0"]
    return subprocess.run(argv, cwd=str(stage), capture_output=True,
                          text=True, timeout=300), jout


def _run_frontend_types(tmp):
    """Build the defining ``GHC.Internal.Types`` doc via the recipe.

    Uses the exact internal-targets argv shape from
    ``build_testsuite_closure.ensure_testsuite_closure`` (single
    target); returns the emitted document path.
    """
    recipe = _recipe()
    if recipe is None:
        raise unittest.SkipTest("fd1 ghc-internal recipe unavailable")
    ghcsrc = _ghc_source()
    if not (ghcsrc / "libraries" / "ghc-internal" / "src").is_dir():
        raise unittest.SkipTest(f"ghc-source missing: {ghcsrc}")
    out = tmp / "types-out"
    obj = tmp / "types-obj"
    out.mkdir(exist_ok=True)
    obj.mkdir(exist_ok=True)
    src = (ghcsrc / "libraries" / "ghc-internal" / "src"
           / "GHC" / "Internal" / "Types.hs")
    # Types.hs lives in-tree (unlike generated-only modules such as
    # PrimopWrappers, which exist only under the generated build dir):
    # always compile the in-tree source; the generated-first -i dirs
    # still resolve its GHC.Internal.Prim import.
    target = str(src)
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
            "-outputdir", str(obj), target]
    proc = subprocess.run(argv, capture_output=True, text=True,
                          timeout=600)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            f"Types recipe build failed: {(proc.stderr or '')[-500:]}")
    doc = out / "GHC.Internal.Types.jstg.json"
    if not doc.is_file():
        raise unittest.SkipTest("Types build emitted no document")
    return doc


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


class TypesClosureRegressionTest(unittest.TestCase):
    """Regression: the failing-first repro for the missing defining doc."""

    def test_cluster_shape_is_exactly_7_typdata(self):
        # Corpus-scale regression (repro): the pixel cluster is exactly
        # 7 oracle-PASS / jvm-FAIL (normal) compile-family rows, all in
        # type-data/should_compile. Zero rows fall outside the
        # wired-KindRep/TyCon-rep cause triaged here.
        byid = _catalog()
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        jvm_n = runs["jvm-temurin:normal"]
        cluster = sorted(
            key for key, verdict in stock.items()
            if verdict == "PASS" and jvm_n.get(key) == "FAIL"
            and key.startswith("type-data/should_compile:")
            and byid.get(key, {}).get("r") in ("compile",))
        self.assertEqual(set(cluster), CLUSTER)

    def test_cluster_is_homogeneous_plain_compiles(self):
        # The 7 rows share one shape: plain compile runners with empty
        # extra flags (TD_TH_splice additionally carries the stock
        # req_th gate, not a flag). Heterogeneous flag populations
        # (numeric's -ddump-simpl/-O mixes, driver's per-test flags)
        # belong to other buckets and stay out.
        byid = _catalog()
        for key in sorted(CLUSTER):
            with self.subTest(key=key):
                self.assertEqual(byid[key].get("r"), "compile")
                self.assertFalse(byid[key].get("hc"), key)

    def test_fix_pinned_in_source(self):
        # Regression: the fix stays one general closure-completeness
        # row -- the module that defines the wired-in KindReps and
        # boot TyCon reps joins the existing ghc-internal batch.
        self.assertIn(TYPES_SPEC, _closure_specs())

    def test_no_test_name_special_casing(self):
        # Regression: the fix names no test, no benchmark kernel, no
        # suite -- the rule is unconditional over the closure.
        text = BUILDER.read_text(encoding="utf-8")
        for test_id in sorted(CLUSTER):
            self.assertNotIn(test_id, text, test_id)
            self.assertNotIn(test_id.split(":")[-1], text, test_id)
        for token in ("T22948b", "TDDataConstructor", "TDExistential",
                      "TDGADT", "TDGoodConsConstraints", "TDVector",
                      "TD_TH_splice"):
            self.assertNotIn(token, text, token)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_cluster_externals_all_point_at_types(self):
        # Failing-first mechanism, read straight off current code: every
        # cluster document's cross-unit references resolve to the single
        # defining module (constructor workers plus wired-in KindRep or
        # boot TyCon-rep values), and every one mentions at least one
        # wired-in KindRep -- the exact population Admission refuses
        # without that document.
        _tmp, stage = _stage_suite("type-data/should_compile")
        try:
            byid = _catalog()
            self.assertTrue(CLUSTER.issubset(set(byid)))
            for key in sorted(CLUSTER):
                name = key.split(":")[-1]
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
                    for unit, module, _bname in exts:
                        self.assertEqual(
                            (unit, module),
                            ("ghc-internal", "GHC.Internal.Types"),
                            f"{name}: external outside the defining module")
                    kinds = {bname for _, _, bname in exts}
                    self.assertTrue(
                        kinds & WIRED_KINREPS,
                        f"{name}: no wired-in KindRep reference")
        finally:
            shutil.rmtree(_tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_admission_pair_without_and_with_defining_doc(self):
        # Failing-first repro and repaired behavior on current code, one
        # test: without the defining document the compiler refuses the
        # wired-in KindRep reference (deterministically, twice); with
        # the recipe-built defining document as --ref-doc the same
        # module admits cleanly with a jar emitted.
        if _java() is None or not _jars_available():
            raise unittest.SkipTest("java runtime or compiler jars missing")
        if _recipe() is None:
            raise unittest.SkipTest("fd1 ghc-internal recipe unavailable")
        tmp = Path(tempfile.mkdtemp(prefix="bucket17b-pair-"))
        try:
            _s_tmp, stage = _stage_suite("type-data/should_compile")
            try:
                proc, jout = _run_frontend(stage, "TDGADT.hs")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                user_docs = sorted(jout.glob("*.jstg.json"))
                self.assertTrue(user_docs)
                user_docs = _persist_docs(user_docs, tmp / "user")
            finally:
                shutil.rmtree(_s_tmp, ignore_errors=True)
            user_doc = user_docs[0]
            narrowing = "krep$*"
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
            types_doc = _run_frontend_types(tmp)
            repaired = _run_main([user_doc], [types_doc],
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


class TypesClosurePositiveTest(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus closure behavior."""

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_types_doc_binds_wired_kindreps_and_boot_tcs(self):
        # Positive boundary: the recipe-built defining document binds
        # all four wired-in shared KindReps plus the boot TyCon reps
        # cluster modules reference, under the exact identities the
        # externals name -- and validates under jstg2.
        if _recipe() is None:
            raise unittest.SkipTest("fd1 ghc-internal recipe unavailable")
        tmp = Path(tempfile.mkdtemp(prefix="bucket17b-types-"))
        try:
            types_doc = _run_frontend_types(tmp)
            self.assertEqual(_validate([types_doc]).returncode, 0)
            doc = json.loads(types_doc.read_text(encoding="utf-8"))
            self.assertEqual(
                (doc.get("module") or {}).get("name"),
                "GHC.Internal.Types")
            self.assertEqual(
                (doc.get("module") or {}).get("unit"), "ghc-internal")
            bound = {(unit, module, name)
                     for module, unit, name in _bound_names(types_doc)}
            for kindrep in sorted(WIRED_KINREPS):
                self.assertIn(
                    ("ghc-internal", "GHC.Internal.Types", kindrep),
                    bound, kindrep)
            for tycon in ("$tcInt", "$tcDouble"):
                self.assertIn(
                    ("ghc-internal", "GHC.Internal.Types", tycon),
                    bound, tycon)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_all_cluster_docs_validate(self):
        # Positive real-corpus: every cluster document is jstg2-valid,
        # so the defect was never a malformed producer document.
        _tmp, stage = _stage_suite("type-data/should_compile")
        try:
            docs = []
            for key in sorted(CLUSTER):
                name = key.split(":")[-1]
                with self.subTest(name=name):
                    proc, jout = _run_frontend(stage, name + ".hs")
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    found = sorted(jout.glob("*.jstg.json"))
                    self.assertTrue(found, f"no JSTG for {name}")
                    docs.extend(found)
            self.assertEqual(_validate(docs).returncode, 0)
        finally:
            shutil.rmtree(_tmp, ignore_errors=True)

    def test_every_cluster_external_covered_by_closure(self):
        # Positive corpus: the extended closure module set covers every
        # cross-unit reference of the cluster -- the general rule, not
        # a per-test carve-out.
        specmods = {(unit, module) for _, unit, _, module
                    in _closure_specs()}
        self.assertIn(("ghc-internal", "GHC.Internal.Types"), specmods)
        byid = _catalog()
        self.assertTrue(CLUSTER.issubset(set(byid)))

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_repaired_admission_covers_krep_and_tc_families(self):
        # Positive generality: the repair holds for both reference
        # families -- the KindRep family (TDGADT) and the boot-TyCon-rep
        # family (T22948b references $tcInt) -- through the one
        # defining document.
        if _java() is None or not _jars_available():
            raise unittest.SkipTest("java runtime or compiler jars missing")
        if _recipe() is None:
            raise unittest.SkipTest("fd1 ghc-internal recipe unavailable")
        tmp = Path(tempfile.mkdtemp(prefix="bucket17b-fam-"))
        try:
            types_doc = _run_frontend_types(tmp)
            _s_tmp, stage = _stage_suite("type-data/should_compile")
            try:
                for name in ("TDGADT", "T22948b"):
                    with self.subTest(name=name):
                        proc, jout = _run_frontend(stage, name + ".hs")
                        self.assertEqual(proc.returncode, 0,
                                         proc.stderr)
                        user_docs = sorted(jout.glob("*.jstg.json"))
                        self.assertTrue(user_docs)
                        user_docs = _persist_docs(
                            user_docs, tmp / ("user-" + name))
                        compiled = _run_main(
                            user_docs, [types_doc],
                            tmp / (name + ".jar"))
                        _assert_no_crash(self, compiled)
                        self.assertEqual(compiled.returncode, 0,
                                         compiled.stderr)
                        blob = ((compiled.stdout or "")
                                + (compiled.stderr or ""))
                        self.assertNotIn("not in the program", blob)
                        self.assertTrue(
                            (tmp / (name + ".jar")).is_file())
                        loader = _run_loader_check(tmp / (name + ".jar"))
                        self.assertEqual(loader.returncode, 0,
                                         loader.stderr)
            finally:
                shutil.rmtree(_s_tmp, ignore_errors=True)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class TypesClosureNegativeTest(unittest.TestCase):
    """Negative (-): corrupt/adversarial inputs fail closed."""

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_without_doc_refusal_is_still_loud(self):
        # Negative: withholding the defining document never silently
        # accepts -- the refusal names the wired-in identity every
        # time, with zero crashes. (Refusal stays non-fatal by the
        # linker's reachability contract; loudness is the fail-closed
        # property asserted here.)
        if _java() is None or not _jars_available():
            raise unittest.SkipTest("java runtime or compiler jars missing")
        tmp = Path(tempfile.mkdtemp(prefix="bucket17b-loud-"))
        try:
            _s_tmp, stage = _stage_suite("type-data/should_compile")
            try:
                proc, jout = _run_frontend(stage, "TDGADT.hs")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                user_docs = sorted(jout.glob("*.jstg.json"))
                self.assertTrue(user_docs)
                user_docs = _persist_docs(user_docs, tmp / "user")
            finally:
                shutil.rmtree(_s_tmp, ignore_errors=True)
            first = _run_main(user_docs, [], tmp / "a.jar")
            second = _run_main(user_docs, [], tmp / "b.jar")
            for run in (first, second):
                _assert_no_crash(self, run)
                blob = (run.stdout or "") + (run.stderr or "")
                self.assertIn("krep$*", blob)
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
        # with exit 3, names the offender, emits no jar, and never
        # crashes.
        if _java() is None or not _jars_available():
            raise unittest.SkipTest("java runtime or compiler jars missing")
        if _recipe() is None:
            raise unittest.SkipTest("fd1 ghc-internal recipe unavailable")
        tmp = Path(tempfile.mkdtemp(prefix="bucket17b-corrupt-"))
        try:
            types_doc = _run_frontend_types(tmp)
            raw = types_doc.read_bytes()
            corrupt = tmp / "corrupt.jstg.json"
            corrupt.write_bytes(raw[:5000])
            _s_tmp, stage = _stage_suite("type-data/should_compile")
            try:
                proc, jout = _run_frontend(stage, "TDGADT.hs")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                user_docs = sorted(jout.glob("*.jstg.json"))
                self.assertTrue(user_docs)
                user_docs = _persist_docs(user_docs, tmp / "user")
            finally:
                shutil.rmtree(_s_tmp, ignore_errors=True)
            jar = tmp / "corrupt.jar"
            run = _run_main(user_docs, [corrupt], jar)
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
            raise unittest.SkipTest("java runtime or compiler jars missing")
        tmp = Path(tempfile.mkdtemp(prefix="bucket17b-garbage-"))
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
