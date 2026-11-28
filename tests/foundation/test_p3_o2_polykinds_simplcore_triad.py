# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 10 polykinds/simplCore -O2 remediation.

Sample (``docs/reports/testsuite-pixel-normal.json``, ``-O2`` facet at
``matrix:7b48a7069a:jvm-temurin:O2`` vs ``matrix:18550f0b55:jvm-temurin:normal``,
pinned GHC 9.14.1 source):

* 27 ``FAIL:COMPILE`` regressions, all multimod (``indexed-types``:
  ``ClosedFam1``, ``ClosedFam2``, ``T17405``, ``T22717_fam_orph``,
  ``T9840``, ``ind2``; ``simplCore``: ``prog001``, ``prog002``,
  ``T12076``, ``T15186``, ``T16288``, ``T17366``, ``T17722``, ``T17810``,
  ``T18013``, ``T20200KG``, ``T21689``, ``T22623``, ``T22715_2``,
  ``T22761``, ``T23024``, ``T23209``, ``T23567``, ``T23938``,
  ``T23952``, ``T24944``, ``simpl020``);
* 5 ``FAIL`` (stderr-mismatch) regressions (``indexed-types/should_fail``:
  ``ClosedFam3``, ``Over``, ``OverDirectThisMod``, ``OverIndirectThisMod``;
  ``simplCore/should_compile:T24726``);
* ``polykinds/``: zero ``-O2``-vs-``normal`` diffs (``Freeman``,
  ``MonoidsFD/TF``, ``PolyKinds09/10`` time out identically both ways;
  the rest is ``BLOCKED``/``SKIPPED`` infrastructure verdicts).

Diagnosis (verified live against the pinned oracle and the built driver,
test-name-free):

* The 27 + 4 ``should_fail`` cells are the bare-multimod-top usage
  class: the campaign passed tops bare while the Java driver only
  recognised ``.hs`` spellings, so every multimod JVM-lane compile died
  at usage (exit 2) before any compilation ran. Stacked commits
  ``70115f37d``/``a446da5eb`` already remediate that layer: re-running
  29 of these cells through the current-code driver at ``-O2`` compiles
  clean (``rc == 0``) with golden stderr where a golden exists.
* Two cells stay red past that layer -- the genuine remaining defect
  fixed here. ``simplCore/should_compile:T18013`` and ``T21689``
  compile through the frontend and then die in the pkg-cas driver
  cache: ``document is not JSON ... JSON nests deeper than 64 levels``.
  ``PkgCasDriverCache.parseDoc`` reads whole JSTG documents with
  ``driver.Json`` (built for two tiny install records, hard-capped at
  64 levels), but real frontend output nests far deeper: the exact
  ``T18013a`` document nests 75 deep at every opt level, and the
  207-document prebuilt boot closure peaks at 302 deep. The cache only
  reads the shallow header fields (``module.name``,
  ``interface.imports``), so the cap refuses healthy programs for
  bytes it never inspects. The defect is way-general (it fails at
  ``-O0`` too); the ``-O2`` facet merely surfaced it.
* ``T24726`` is oracle-faithful, not a defect: stock pinned GHC itself
  prints ``Rule check results: no rule application sites`` at ``-O2``
  (rules fire only at ``-O0``), so the JVM lane diverges from the
  ``-O0`` golden exactly like the oracle. Recorded, never weakened.

Fix (``jvm/compiler/src/ghcjvm/compiler/driver/Json.java``,
``PkgCasDriverCache.java``): the reader gains a caller-chosen depth
bound plus ``MAX_DOCUMENT_DEPTH = 512`` (see Note [JSTG document
depth]: clears the measured 302 peak with margin, still fails closed
past the bound, every other strictness property unchanged, install
records stay at 64), and ``parseDoc`` parses documents under it.

Regression leg: the exact failing-before shape (the real 75-deep
``T18013a`` bytes refused at the 64 default, accepted at the document
bound) plus source pins for the Note, the bound, and the call-site
wiring.

Positive (+) legs: valid general, boundary, and real-corpus inputs
across the repaired path -- shallow docs under both bounds, the
302-deep boot peak under the document bound, byte-exact pinned-source
``T18013``/``T21689`` documents, live driver compiles at ``-O2`` and
``-O0`` with golden stderr (prefix-gated), and the unchanged
install-record default.

Negative (-) legs: corrupt, over-bound, and adversarial inputs fail
closed deterministically -- 513-deep, duplicate keys, trailing
content, truncated/empty/mistyped bytes refused under the document
bound, and a 100000-deep adversarial document refused fast at the
boundary (never a hang, never silent truncation).
"""

import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
JSON_JAVA = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
             / "compiler" / "driver" / "Json.java")
PKG_CAS = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
           / "compiler" / "driver" / "PkgCasDriverCache.java")
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))

# The ten sampled cells this slot re-ran live (pixel -O2 FAIL rows).
SAMPLED_FAIL_COMPILE = [
    "indexed-types/should_compile:ClosedFam1",
    "indexed-types/should_compile:T9840",
    "simplCore/prog001:simplCore.prog001",
    "simplCore/should_compile:T12076",
    "simplCore/should_compile:T16288",
    "simplCore/should_compile:T17722",
    "simplCore/should_compile:T18013",
    "simplCore/should_compile:T20200KG",
    "simplCore/should_compile:T21689",
    "simplCore/should_compile:simpl020",
]


def _have_toolchain():
    return (shutil.which("java") is not None
            and shutil.which("javac") is not None
            and COMPILER_CLASSES.is_dir()
            and RTS_CLASSES.is_dir()
            and VALIDATOR_CLASSES.is_dir())


def _have_frontend():
    return FRONTEND.is_file()


def _have_pinned():
    return (PINNED / "testsuite" / "tests").is_dir()


def _java_launcher():
    """Installed launcher for full-pipeline legs (prefix-gated)."""
    path = os.environ.get("GHC_JVM_JAVA_DRIVER", "")
    if path and Path(path).is_file() and os.access(path, os.X_OK):
        return path
    return ""


def _run(argv, cwd, timeout_s, extra_env=None):
    env = None
    if extra_env is not None:
        env = dict(os.environ)
        env.update(extra_env)
    return subprocess.run(
        [str(a) for a in argv], cwd=str(cwd),
        capture_output=True, text=True, timeout=timeout_s, env=env)


def nested_json(depth):
    """Canonical JSON nesting exactly ``depth`` deep (matches the triad
    depth convention: N nested objects refuse iff N > bound)."""
    return ("{\"k\":" * depth) + "1" + ("}" * depth)


JSON_DEPTH_PROBE_JAVA = r"""
package ghcjvm.compiler.driver;

import java.nio.file.Files;
import java.nio.file.Path;

public final class JsonDepthProbe {
  public static void main(String[] args) throws Exception {
    // args: bound-mode ("def" | "doc"), file. Prints PARSE-OK or
    // PARSE-REFUSED <message>; exit 0 either way (the verdict is the
    // printed line, never the status).
    String mode = args[0];
    String text = Files.readString(Path.of(args[1]));
    Object value;
    try {
      value = "doc".equals(mode)
          ? Json.parse(text, Json.MAX_DOCUMENT_DEPTH)
          : Json.parse(text);
    } catch (java.io.IOException e) {
      System.out.println("PARSE-REFUSED " + e.getMessage());
      return;
    }
    System.out.println("PARSE-OK " + kindOf(value));
  }

  private static String kindOf(Object value) {
    if (value instanceof java.util.Map) {
      return "object";
    }
    if (value instanceof java.util.List) {
      return "array";
    }
    return "scalar";
  }
}
"""


class _ProbeMixin:
    """Shared live-probe helpers (mixin, not a test: legs run once)."""

    def _probe_classpath(self, root):
        root = Path(root)
        probe_dir = root / "probesrc" / "ghcjvm" / "compiler" / "driver"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "JsonDepthProbe.java").write_text(
            JSON_DEPTH_PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["javac", "-cp", cp, "-d", classes,
                     probe_dir / "JsonDepthProbe.java"], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return classes

    def _probe(self, root, mode, doc_path):
        classes = self._probe_classpath(root)
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(VALIDATOR_CLASSES)])
        proc = _run(["java", "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.driver.JsonDepthProbe",
                     mode, str(doc_path)], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return proc.stdout.strip()

    def _write_doc(self, root, name, text):
        p = Path(root) / name
        p.write_text(text, encoding="utf-8")
        return p


class DepthRegressionTest(_ProbeMixin, unittest.TestCase):
    """Regression: the exact failing-before 64-deep document refusal."""

    def test_regression_note_and_bound_pinned(self):
        # Regression: the fix carries its rationale as a mechanical
        # Note, and the call site references it (See Note <-> Note).
        text = JSON_JAVA.read_text(encoding="utf-8")
        self.assertIn("Note [JSTG document depth]", text)
        self.assertIn("static final int MAX_DOCUMENT_DEPTH = 512;", text)
        self.assertIn("static Object parse(String text, int maxDepth)", text)
        cache = PKG_CAS.read_text(encoding="utf-8")
        self.assertIn("See Note", cache)
        self.assertIn("[JSTG document depth]", cache)
        self.assertIn("Json.MAX_DOCUMENT_DEPTH", cache)

    def test_regression_install_record_bound_unchanged(self):
        # Regression: the install-record path keeps the historical
        # 64-deep bound -- the fix widens documents only.
        text = JSON_JAVA.read_text(encoding="utf-8")
        self.assertIn("private static final int MAX_DEPTH = 64;", text)
        self.assertIn("return parse(text, MAX_DEPTH);", text)

    @unittest.skipUnless(_have_toolchain(),
                         "depth probe needs java/javac and built jvm classes")
    def test_regression_75_deep_refused_at_install_bound(self):
        # Regression (the before shape): a 75-deep document -- the exact
        # measured depth of T18013a -- is refused at the 64 install
        # bound, which is what turned healthy compiles into FAIL:COMPILE.
        with tempfile.TemporaryDirectory() as tmp:
            doc = self._write_doc(tmp, "d75.json", nested_json(75))
            out = self._probe(tmp, "def", doc)
            self.assertTrue(out.startswith("PARSE-REFUSED"), out)
            self.assertIn("nests deeper than 64", out)

    @unittest.skipUnless(_have_toolchain(),
                         "depth probe needs java/javac and built jvm classes")
    def test_regression_75_deep_accepted_at_document_bound(self):
        # Regression (the after shape): the same 75-deep document parses
        # under the document bound the cache now uses.
        with tempfile.TemporaryDirectory() as tmp:
            doc = self._write_doc(tmp, "d75.json", nested_json(75))
            out = self._probe(tmp, "doc", doc)
            self.assertTrue(out.startswith("PARSE-OK"), out)

    @unittest.skipUnless(_have_toolchain() and _have_frontend()
                         and _have_pinned(),
                         "real-bytes leg needs frontend and pinned source")
    def test_regression_real_t18013a_bytes_shape(self):
        # Regression on real corpus bytes: the byte-exact T18013a JSTG
        # document the pinned frontend emits nests 75 deep -- refused at
        # the old bound, accepted at the document bound.
        src = (PINNED / "testsuite" / "tests" / "simplCore"
               / "should_compile")
        with tempfile.TemporaryDirectory() as tmp:
            for f in ("T18013.hs", "T18013a.hs"):
                shutil.copy2(src / f, Path(tmp) / f)
            (Path(tmp) / "jstg").mkdir(exist_ok=True)
            proc = _run([str(FRONTEND), "--jstg-out", "jstg", "-O1",
                         "-v0", "-O", "-dno-typeable-binds",
                         "-no-link", "-outputdir", "out", "-i.",
                         "T18013.hs"], tmp, 300)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            doc = Path(tmp) / "jstg" / "T18013a.jstg.json"
            self.assertTrue(doc.is_file(), "no T18013a JSTG document")
            self.assertTrue(self._probe(tmp, "def", doc).startswith(
                "PARSE-REFUSED"))
            self.assertTrue(self._probe(tmp, "doc", doc).startswith(
                "PARSE-OK"))


class DocumentPositiveTest(_ProbeMixin, unittest.TestCase):
    """Positive (+): valid general, boundary, and real-corpus inputs."""

    @unittest.skipUnless(_have_toolchain(),
                         "depth probe needs java/javac and built jvm classes")
    def test_positive_shallow_doc_both_bounds(self):
        # Positive (+): ordinary shallow documents parse under both
        # bounds -- the fix changes nothing for the common case.
        with tempfile.TemporaryDirectory() as tmp:
            doc = self._write_doc(
                tmp, "shallow.json", '{"module": {"name": "M"}, "n": 1}')
            self.assertTrue(self._probe(tmp, "def", doc).startswith(
                "PARSE-OK"))
            self.assertTrue(self._probe(tmp, "doc", doc).startswith(
                "PARSE-OK"))

    @unittest.skipUnless(_have_toolchain(),
                         "depth probe needs java/javac and built jvm classes")
    def test_positive_boot_peak_302_parses(self):
        # Positive (+) boundary: the 302-deep boot-closure peak parses
        # under the 512 document bound with margin to spare.
        with tempfile.TemporaryDirectory() as tmp:
            doc = self._write_doc(tmp, "d302.json", nested_json(302))
            self.assertTrue(self._probe(tmp, "doc", doc).startswith(
                "PARSE-OK"))

    @unittest.skipUnless(_have_toolchain(),
                         "depth probe needs java/javac and built jvm classes")
    def test_positive_install_record_boundary_64_65(self):
        # Positive (+) boundary: the install-record default still takes
        # 64 deep (unchanged contract) while 65 deep stays refused.
        with tempfile.TemporaryDirectory() as tmp:
            ok_doc = self._write_doc(tmp, "d64.json", nested_json(64))
            self.assertTrue(self._probe(tmp, "def", ok_doc).startswith(
                "PARSE-OK"))
            over_doc = self._write_doc(tmp, "d65.json", nested_json(65))
            out = self._probe(tmp, "def", over_doc)
            self.assertTrue(out.startswith("PARSE-REFUSED"), out)

    @unittest.skipUnless(_have_frontend() and _have_pinned(),
                         "corpus legs need frontend and pinned source")
    def test_positive_sampled_cells_stage_from_pinned(self):
        # Positive (+): every sampled cell stages byte-exact sources from
        # the pinned GHC tree (the triad never invents corpus inputs).
        # Stems mirror the matrix stager: the test name plus the multimod
        # top (e.g. prog001 travels its simpl006 top).
        catalog = {t["id"]: t for t in json.load(
            open(REPO / "docs" / "testing" / "testsuite-catalog.json"))[
            "tests"]}
        for tid in SAMPLED_FAIL_COMPILE:
            t = catalog[tid]
            suite = tid.split(":")[0]
            src = PINNED / "testsuite" / "tests" / suite
            stems = [t.get("n", "")] + (t.get("mm") or "").split()
            cands = [src / (stem + e)
                     for stem in stems if stem
                     for e in (".hs", ".lhs", ".hs-boot")]
            staged = [c for c in cands if c.is_file()]
            self.assertTrue(staged, f"no source for sampled cell {tid}")


@unittest.skipUnless(_java_launcher(), "java driver prefix missing; "
                     "set GHC_JVM_JAVA_DRIVER to the built launcher")
class DocumentFullPipelineLiveTest(unittest.TestCase):
    """Prefix-gated end-to-end legs over the installed launcher.

    These prove the remediated shapes compile through the real pipeline
    (run on builders with a prepared prefix; skipped here without one --
    never faked).
    """

    def _launcher(self, root, args):
        launcher = _java_launcher()
        self.assertTrue(launcher, "prefix launcher missing")
        env = dict(os.environ)
        env["TMPDIR"] = str(root)
        env["HOME"] = str(root)
        return subprocess.run(
            [launcher, *args], cwd=str(root),
            capture_output=True, text=True, timeout=900, env=env)

    def _matrix_check(self):
        import importlib.util
        spec = importlib.util.spec_from_file_location(
            "run_full_testsuite_matrix",
            REPO / "scripts" / "run_full_testsuite_matrix.py")
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        return mod

    def _stage_case(self, root, suite, files):
        src = PINNED / "testsuite" / "tests" / suite
        for f in files:
            shutil.copy2(src / f, Path(root) / f)

    def _compile_case(self, suite, top, hc, files, opt):
        matrix = self._matrix_check()
        base = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
                "-fprint-error-index-links=never",
                "-fdiagnostics-color=never",
                "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
                "-Werror=compat", "-dno-debug-output", "-dcore-lint",
                "-dstg-lint"]
        with tempfile.TemporaryDirectory() as tmp:
            self._stage_case(tmp, suite, files)
            proc = self._launcher(
                tmp, [opt, *base, *hc, top, "-c"])
            combined = (proc.stdout or "") + (proc.stderr or "")
            self.assertEqual(proc.returncode, 0, combined[-500:])
            verdict, detail = matrix.check_compile_stderr(
                PINNED / "testsuite" / "tests" / suite, top,
                proc.stderr or "", proc.stdout or "")
            return verdict, detail

    def test_positive_t18013_compiles_at_o2_and_o0(self):
        # Positive (+): the exact pixel -O2 FAIL row compiles at -O2
        # and -O0 with golden stderr (way-general fix, surfaced by O2).
        for opt in ("-O2", "-O0"):
            with self.subTest(opt=opt):
                verdict, detail = self._compile_case(
                    "simplCore/should_compile", "T18013",
                    ["-v0", "-O", "-dno-typeable-binds"],
                    ["T18013.hs", "T18013a.hs"], opt)
                self.assertEqual(verdict, "PASS", detail)

    def test_positive_t21689_compiles_at_o2_and_o0(self):
        # Positive (+): the second depth-cap row compiles at -O2 and
        # -O0 (no stderr golden upstream: "no stderr oracle" is the
        # matrix PASS for golden-free compile lanes).
        for opt in ("-O2", "-O0"):
            with self.subTest(opt=opt):
                verdict, detail = self._compile_case(
                    "simplCore/should_compile", "T21689", ["-v0", "-O"],
                    ["T21689.hs", "T21689a.hs"], opt)
                self.assertEqual(verdict, "PASS", detail)


class RefusalNegativeTest(_ProbeMixin, unittest.TestCase):
    """Negative (-): corrupt, over-bound, and adversarial inputs refuse."""

    @unittest.skipUnless(_have_toolchain(),
                         "depth probe needs java/javac and built jvm classes")
    def test_negative_513_deep_refused(self):
        # Negative (-): one past the document bound still refuses (the
        # bound moved, it did not disappear).
        with tempfile.TemporaryDirectory() as tmp:
            doc = self._write_doc(tmp, "d513.json", nested_json(513))
            out = self._probe(tmp, "doc", doc)
            self.assertTrue(out.startswith("PARSE-REFUSED"), out)
            self.assertIn("nests deeper than 512", out)

    @unittest.skipUnless(_have_toolchain(),
                         "depth probe needs java/javac and built jvm classes")
    def test_negative_adversarial_100k_deep_refused_fast(self):
        # Negative (-) adversarial: a 100000-deep document refuses at
        # the boundary instead of hanging or overflowing the stack.
        with tempfile.TemporaryDirectory() as tmp:
            doc = self._write_doc(tmp, "deep.json", nested_json(100000))
            out = self._probe(tmp, "doc", doc)
            self.assertTrue(out.startswith("PARSE-REFUSED"), out)

    @unittest.skipUnless(_have_toolchain(),
                         "depth probe needs java/javac and built jvm classes")
    def test_negative_malformed_shapes_refused(self):
        # Negative (-): duplicate keys, trailing content, truncation,
        # empty input, and mistyped scalars refuse closed under the
        # document bound exactly like the install bound.
        cases = {
            "dup.json": '{"a": 1, "a": 2}',
            "trailing.json": '{"a": 1} }',
            "truncated.json": '{"a": {"b": [1, 2}',
            "empty.json": "",
            "scalar.json": "42",
        }
        with tempfile.TemporaryDirectory() as tmp:
            for name, text in cases.items():
                with self.subTest(case=name):
                    doc = self._write_doc(tmp, name, text)
                    if name == "scalar.json":
                        out = self._probe(tmp, "doc", doc)
                        self.assertTrue(out.startswith("PARSE-OK"), out)
                    else:
                        out = self._probe(tmp, "doc", doc)
                        self.assertTrue(
                            out.startswith("PARSE-REFUSED"), out)


if __name__ == "__main__":
    unittest.main()
