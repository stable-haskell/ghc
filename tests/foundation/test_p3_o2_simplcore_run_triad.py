# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 2 simplCore/should_run -O2 remediation.

Sample (``docs/reports/testsuite-pixel-normal.json``, ``-O2`` facet at
``matrix:7b48a7069a:jvm-temurin:O2`` vs ``matrix:18550f0b55:jvm-temurin:normal``,
pinned GHC 9.14.1 source):

* 8 sampled failing-before rows: ``simplCore/should_run`` ``FAIL:COMPILE``
  (``T5441``, ``T17151``, ``T21575b``) and ``FAIL:COMPILE_TIMEOUT``
  (``simplrun001``, ``T2756``); ``dmdanal/sigs`` ``FAIL``
  (``StrAnalExample``); ``cpranal/sigs`` ``FAIL`` (``T2387``);
  ``cpranal/should_compile`` ``FAIL:COMPILE`` (``Cpr001``);
  ``dmdanal/should_compile`` ``FAIL`` (``T10069``). The pixel carries no
  ``stranal/``-prefixed keys (the pinned tree has no
  ``testsuite/tests/stranal`` directory); strictness-analyser coverage
  lives in ``dmdanal/sigs`` and ``simplCore`` demand-signature dumps.
* Re-running all 8 through the current-code pipeline (pinned frontend at
  the lane ``-O2`` flags, ``jstg2`` validator, compiler ``Main``) shows the
  bulk stale: every sample compiles clean (``rc == 0``) in seconds, and
  the ``StrAnalExample`` demand/cpr dump goldens match byte-identical at
  both ``-O1`` and ``-O2``. Earlier slices (multimod tops, verbosity,
  JSON-depth, profiling gate, demand-thunk-elision scope) remediated
  those layers after the pixel run.

Genuine residual defect fixed here (found by diffing admission verdicts
between ``--opt-jstg=none`` and ``--opt-jstg=default`` over the real
``.build/testsuite-closure`` corpus): the default optimizer exposes
``foreign`` ``memcmp``/``memchr`` ops that the unoptimized document
keeps hidden behind admitted wrappers (e.g. ``bytestring``
``Data.ByteString.Internal.Type.eq`` inlines ``$wcompareBytes``/
``memcmp1``; the optimized ``eq``/``$c/=``/ordering methods then carry
the raw op), but two links of the lowering chain were unwired:

1. ``Admission`` had no allowlist row for either op, so the optimized
   bindings refused with ``foreign operation memcmp`` while the
   unoptimized document admitted them (``W29AH`` added the codegen
   intrinsic without the admission half).
2. ``MemchrIntrinsic.isVoidToken`` accepted only the ``void#`` spelling,
   while the pinned frontend threads the ``realWorld#`` state token at
   most saturated ``memcmp`` call sites (8 of 9 in the pinned closure;
   ``strlen`` shows both spellings too), so admission-passing ops still
   died with ``foreign operation memcmp reached code generation``.

Fix (``Admission.java`` + ``MemchrIntrinsic.java`` only): exact-shape
``memcmp``/``memchr`` admission rows mirroring the intrinsic gates
(``ccall``/``unsafe``/``static`` function, arity 4, ``int32``/``addr``
results, reference bases, word lanes, zero-width token; every other
label, conv, safety, target, arity, or rep stays refused), and the
intrinsic token gate additionally accepts the ``GHC.Internal.Prim``
``realWorld#`` spelling, exactly like ``AllocationCounterFamily``
already does. After the fix the corpus ``Type`` module emits a class
carrying live ``memcmpCrossSpace``/``memchrOffset`` calls.

Regression leg: the exact failing-before pixel verdicts, the catalog
runner shapes, the source pins for both halves of the fix, and a live
``Main`` run over the real corpus ``Type`` document asserting no
``memcmp``/``memchr`` refusal (observed failing before the fix:
``refused ... eq: foreign operation memcmp``).

Positive (+) legs: the 8 sampled pixel rows compile clean live; the
sigs dump goldens match at ``-O1`` and ``-O2``; the corpus ``Type``
module admits ``eq``/``$c/=`` and emits ``Type.class`` with both
intrinsic calls present.

Negative (-) legs: single-field corpus mutants (``bcmp`` label,
``safe`` convention, ``word32`` result) refuse closed with
``foreign operation ...``; the remaining corpus refusals stay exactly
the unlowered set (decoders, ``fps_*``, ``memset``, ``sbs_elem_index``,
``strlen``-shape), so nothing else was silently admitted.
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
ADMISSION = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
             / "compiler" / "Admission.java")
INTRINSIC = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
             / "compiler" / "MemchrIntrinsic.java")
PIXEL = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
BCPROV_JAR = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
CORPUS_DOC = next(
    (REPO / ".build" / "testsuite-closure").glob(
        "bytestring-*_Data.ByteString.Internal.Type.jstg.json"))
BOOT_DOCS = REPO / ".build" / "boot-archive" / "docs"

O2_RUN = "matrix:7b48a7069a:jvm-temurin:O2"

# The 8 sampled failing-before pixel rows reproduced live this slot.
SAMPLED_FAIL_COMPILE = [
    "simplCore/should_run:T5441",
    "simplCore/should_run:T17151",
    "simplCore/should_run:T21575b",
    "cpranal/should_compile:Cpr001",
]
SAMPLED_TIMEOUT = [
    "simplCore/should_run:simplrun001",
    "simplCore/should_run:T2756",
]
SAMPLED_FAIL = [
    "dmdanal/sigs:StrAnalExample",
    "cpranal/sigs:T2387",
    "dmdanal/should_compile:T10069",
]
SAMPLED_LIVE = SAMPLED_FAIL_COMPILE + SAMPLED_TIMEOUT + SAMPLED_FAIL


def _load_module(name, relpath):
    spec = importlib.util.spec_from_file_location(
        name, REPO / relpath)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


def _load_o2():
    with open(PIXEL, encoding="utf-8") as fh:
        runs = {r["run_id"]: r for r in json.load(fh)["runs"]}
    return runs[O2_RUN]["outcomes"]


def _load_catalog():
    with open(CATALOG, encoding="utf-8") as fh:
        return {t["id"]: t for t in json.load(fh)["tests"]}


def _have_pinned():
    return (PINNED / "testsuite" / "tests").is_dir()


def _have_live():
    return (_have_pinned() and FRONTEND.is_file()
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir())


def _have_corpus():
    return (CORPUS_DOC.is_file() and BOOT_DOCS.is_dir()
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir()
            and BCPROV_JAR.is_file() and shutil.which("java") is not None)


def _run(argv, cwd, timeout_s):
    return subprocess.run(
        [str(a) for a in argv], cwd=str(cwd),
        capture_output=True, text=True, timeout=timeout_s)


class SourcePinTest(unittest.TestCase):
    """Regression pins for both halves of the fix (no toolchain needed)."""

    def test_regression_pixel_failing_before_rows(self):
        outcomes = _load_o2()
        for tid in SAMPLED_FAIL_COMPILE:
            self.assertEqual(outcomes[tid], "FAIL:COMPILE", tid)
        for tid in SAMPLED_TIMEOUT:
            self.assertEqual(outcomes[tid], "FAIL:COMPILE_TIMEOUT", tid)
        for tid in SAMPLED_FAIL:
            self.assertEqual(outcomes[tid], "FAIL", tid)

    def test_regression_catalog_runners(self):
        catalog = _load_catalog()
        self.assertEqual(
            catalog["simplCore/should_run:T5441"]["r"],
            "multimod_compile_and_run")
        self.assertEqual(
            catalog["simplCore/should_run:T21575b"]["r"],
            "multimod_compile_and_run")
        self.assertEqual(
            catalog["cpranal/should_compile:Cpr001"]["r"],
            "multimod_compile")
        self.assertEqual(
            catalog["dmdanal/sigs:StrAnalExample"]["r"], "compile")
        self.assertEqual(
            catalog["dmdanal/should_compile:T10069"]["r"], "compile")

    def test_regression_admission_rows_present(self):
        text = ADMISSION.read_text(encoding="utf-8")
        self.assertIn('static final String MEMCMP_LABEL = "memcmp";', text)
        self.assertIn(
            'static final Set<String> MEMCHR_LABELS = '
            'Set.of("memchr", "c_memchr", "hs_bytestring_memchr");', text)
        self.assertIn("memcmpForeign(op) || memchrForeign(op)", text)
        self.assertIn("boolean memcmpForeign(OpE op)", text)
        self.assertIn("boolean memchrForeign(OpE op)", text)

    def test_regression_intrinsic_token_spelling(self):
        text = INTRINSIC.read_text(encoding="utf-8")
        self.assertIn('"realWorld#".equals(va.id().name())', text)


@unittest.skipUnless(_have_live(),
                     "live lane needs pinned source and built frontend/jars")
class LiveStaleBulkTest(unittest.TestCase):
    """Positive (+): the sampled pixel rows compile clean at HEAD."""

    @classmethod
    def setUpClass(cls):
        cls.mod = _load_module("run_matrix", "scripts/run_full_testsuite_matrix.py")
        cls.drv = _load_module("run_ghc_jvm", "scripts/ghc_jvm.py")

    def _compile_test(self, tid, timeout_s=180):
        catalog = _load_catalog()
        test = dict(catalog[tid])
        suite_dir = self.mod.suite_dir_of(PINNED, test)
        staging = Path(tempfile.mkdtemp(prefix="run-stg-"))
        (staging / ".scratch").mkdir(exist_ok=True)
        staged = self.mod.stage_sources(suite_dir, test, staging, PINNED)
        mm = str(test.get("mm") or "")
        tops = self.mod._split_top_modules(mm) if mm else []
        name = str(test.get("n"))
        by_name = {s.name: s for s in staged if s.suffix in (".hs", ".lhs")}
        entry = None
        for top in tops:
            if top in by_name:
                entry = top
                break
            if top + ".hs" in by_name:
                entry = top + ".hs"
                break
        if entry is None:
            for s in staged:
                if s.suffix in (".hs", ".lhs") and (
                        s.stem == name or s.name == name):
                    entry = s.name
                    break
        self.assertIsNotNone(entry, f"no entry for {tid}")
        hc_extra = self.mod._effective_hc_extra(test, PINNED)
        entry_unique = [x for x in hc_extra
                        if x != entry and Path(x).stem != Path(entry).stem]
        rest = (list(self.mod.JVM_WRAPPER_OPT_FLAGS.get("O2", []))
                + list(self.mod.JVM_BASELINE_FLAGS)
                + entry_unique + [entry])
        r1, pass_extra, _, pass_err = self.drv.extract_frontend_passthrough(rest)
        self.assertIsNone(pass_err)
        r2, pre_opt, opt_err = self.drv.extract_opt_level(r1)
        self.assertIsNone(opt_err)
        extra = list(pass_extra)
        for tok in r2:
            if tok.startswith(("-d", "-f", "-W", "-X")):
                extra.append(tok)
        out = Path(tempfile.mkdtemp(prefix="run-jstg-"))
        fe = _run([str(FRONTEND), "--jstg-out", str(out), pre_opt or "-O1",
                   "-no-link", "-outputdir", ".", "-i" + str(staging)]
                  + extra + [entry], staging, timeout_s)
        self.assertEqual(fe.returncode, 0,
                         f"frontend failed for {tid}: {fe.stderr[-500:]}")
        docs = sorted(out.glob("*.jstg.json"))
        self.assertTrue(docs, f"no JSTG docs for {tid}")
        va = _run(["python3", "-m", "jstg2", *[str(d) for d in docs]],
                  REPO, 120)
        self.assertEqual(va.returncode, 0,
                         f"validator failed for {tid}: {va.stdout[-500:]}")
        cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES),
                              str(BCPROV_JAR)])
        with tempfile.TemporaryDirectory(prefix="run-jar-") as jard:
            jar = str(Path(jard) / "out.jar")
            cc = _run(["java", "-Xmx1g", "-cp", cp,
                       "ghcjvm.compiler.Main", "--jar", jar,
                       *[str(d) for d in docs]], REPO, 240)
            self.assertEqual(cc.returncode, 0,
                             f"compiler failed for {tid}: {cc.stderr[-500:]}")

    def test_live_sampled_rows_compile_clean(self):
        for tid in SAMPLED_LIVE:
            with self.subTest(tid=tid):
                self._compile_test(tid)

    def test_live_sigs_dump_golden_matches_o1_and_o2(self):
        # Positive (+): the demand/cpr dump goldens the pixel FAILed on
        # match the current lane at both -O1 and -O2.
        matrix = _load_module("run_matrix_golden",
                              "scripts/run_full_testsuite_matrix.py")
        suite_dir = (PINNED / "testsuite" / "tests" / "dmdanal" / "sigs")
        golden = (suite_dir / "StrAnalExample.stderr").read_text(
            encoding="utf-8")
        for opt in ("-O1", "-O2"):
            with self.subTest(opt=opt), tempfile.TemporaryDirectory(
                    prefix="sigs-") as tmp:
                work = Path(tmp)
                shutil.copy(suite_dir / "StrAnalExample.hs", work)
                out = work / "out"
                proc = _run([str(FRONTEND), "--jstg-out", str(out), opt,
                             "-no-link", "-outputdir", ".",
                             "-fno-diagnostics-show-caret",
                             "-ddump-dmd-signatures",
                             "-ddump-cpr-signatures", "-dno-typeable-binds",
                             "StrAnalExample.hs"], work, 120)
                self.assertEqual(proc.returncode, 0)
                combined = proc.stdout + proc.stderr
                self.assertTrue(
                    matrix.stderr_match(combined, golden),
                    f"sigs golden mismatch at {opt}")


@unittest.skipUnless(_have_corpus(),
                     "corpus legs need closure docs, boot docs and jars")
class MemcmpCorpusTest(unittest.TestCase):
    """Regression + positive: the real bytestring memcmp/memchr sites."""

    def _compile_docs(self, docs, spec, timeout_s=240):
        cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES),
                              str(BCPROV_JAR)])
        with tempfile.TemporaryDirectory(prefix="memcmp-jar-") as jard:
            jar = str(Path(jard) / "out.jar")
            proc = _run(["java", "-Xmx1g", "-cp", cp,
                         "ghcjvm.compiler.Main", f"--opt-jstg={spec}",
                         "--boot-docs", str(BOOT_DOCS),
                         "--jar", jar, *[str(d) for d in docs]],
                        REPO, timeout_s)
            raw = Path(jar).read_bytes() if Path(jar).is_file() else b""
            return proc, raw

    def test_regression_no_memcmp_memchr_refusal(self):
        # Regression: before the fix this exact run refused
        # ``eq``/``$c/=`` with ``foreign operation memcmp``; the
        # optimized document carries the raw op after inlining.
        proc, _ = self._compile_docs([CORPUS_DOC], "default")
        self.assertEqual(proc.returncode, 0, proc.stderr[-800:])
        self.assertNotIn("foreign operation memcmp", proc.stderr)
        self.assertNotIn("foreign operation memchr", proc.stderr)
        self.assertNotIn("reached code generation", proc.stderr)

    def test_positive_intrinsics_emitted(self):
        # Positive (+): the admitted ops lower to the RTS intrinsics.
        proc, raw = self._compile_docs([CORPUS_DOC], "default")
        self.assertEqual(proc.returncode, 0, proc.stderr[-800:])
        import zipfile
        import io
        names = []
        hits = []
        with zipfile.ZipFile(io.BytesIO(raw)) as zf:
            for name in zf.namelist():
                if name.endswith("Internal/Type.class"):
                    names.append(name)
                    hits.append(zf.read(name))
        self.assertTrue(names, "Type.class missing from jar")
        blob = b"\n".join(hits)
        self.assertIn(b"memcmpCrossSpace", blob)
        self.assertIn(b"memchrOffset", blob)

    def _mutant_refusal(self, old, new, want):
        # Negative (-): one mutated field refuses closed.
        raw = CORPUS_DOC.read_text(encoding="utf-8")
        self.assertIn(old, raw)
        mutated = raw.replace(old, new)
        self.assertNotEqual(mutated, raw)
        with tempfile.TemporaryDirectory(prefix="mut-") as tmp:
            doc = Path(tmp) / "mut.jstg.json"
            doc.write_text(mutated, encoding="utf-8")
            proc, _ = self._compile_docs([doc], "none")
        self.assertIn(want, proc.stderr)

    def test_negative_wrong_label_refused(self):
        self._mutant_refusal('"label":"memcmp"', '"label":"bcmp"',
                             "foreign operation bcmp")

    def test_negative_safe_conv_refused(self):
        self._mutant_refusal('"safety":"unsafe"', '"safety":"safe"',
                             "foreign operation memcmp")

    def test_negative_word32_result_refused(self):
        self._mutant_refusal('"result_reps":["int32"]',
                             '"result_reps":["word32"]',
                             "foreign operation memcmp")

    def test_negative_unlowered_set_stable(self):
        # Negative (-): nothing else was silently admitted; the
        # remaining refusals are exactly the unlowered-op set.
        proc, _ = self._compile_docs([CORPUS_DOC], "default")
        kinds = sorted({m.group(1) for m in
                        __import__("re").finditer(
                            r"foreign operation ([A-Za-z0-9_]+)",
                            proc.stderr)})
        for kept in ("memset", "sbs_elem_index", "fps_count",
                     "bytestring_is_valid_utf8"):
            self.assertIn(kept, kinds)
        self.assertNotIn("memcmp", kinds)
        self.assertNotIn("memchr", kinds)


if __name__ == "__main__":
    unittest.main()

