# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 2 rename cluster.

Cluster (``jvm-temurin/O2`` at ``matrix:7b48a7069a``): 56 ``rename/`` rows
``FAIL:COMPILE``. Reproduced at HEAD (``fac2d0548``) against the pinned GHC
9.14.1 source through the real driver lane (``ghcjvm.compiler.SourceDriver``
``-O2`` plus the matrix ``JVM_BASELINE_FLAGS`` plus each test's own flags):

* 9 of 10 named rows are green at HEAD through the driver lane (fixed by
  drift plus earlier slots: bare-top entry support, warning-flag
  forwarding, ``.hs-boot`` staging all behave): ``prog001``/``prog004``/
  ``prog005`` (bare tops plus ``-v0``), ``ExportWarnings1``/``ExportWarnings2``
  (``-v0 -Wno-duplicate-exports -Wx-custom``), ``T11624`` (``.hs-boot``),
  ``T14881`` (bare ``-W``), ``T24027``/``T22581c`` (``-v0`` multimod), and
  ``T10668`` (should-fail, correctly rejected with the golden
  ``[GHC-35373]`` diagnostic).
* 1 row still red at HEAD: ``rename/should_compile:T17832``
  (``multimod_compile ['T17832M1', 'T17832M2']``) died ``FAIL:COMPILE``
  with ``only one source file is supported, got: T17832M1`` (exit 2).

Failure analysis: the ``.T`` runner passes the top as the first operand and
the remaining roots as further ``extra_hc_opts`` positionals, so the matrix
JVM lane feeds the driver ``T17832M2 T17832M1`` (two bare tops,
``-c`` lane). Upstream runs ``ghc --make T17832M1 T17832M2`` and builds the
union of its roots -- the golden ``T17832.stderr`` records both
``[1 of 2] Compiling T17832M1`` / ``[2 of 2] Compiling T17832M2`` progress
lines, which no single-entry lane can ever produce. The driver refused the
second root at usage (exit 2) before any compilation ran: a genuine
module-forwarding defect, not a flag or ``-i`` problem (every warning,
package, and include shape in the 56 rides verbatim) and not a ``.T``
mismatch (the ``.T`` line is faithful upstream).

Fix (``driver/`` only, no ``PureTh*`` change): an explicit ``.hs`` operand
selects file mode (``ghc -c`` shape, single-file contract unchanged --
distinct files, missing files, non-Haskell inputs, and ``-o``-aliases keep
their exact exit-2 wordings); all-bare positionals select ``ghc --make``
mode (every spelling resolving to a distinct ``.hs`` file rides as an
additional frontend root, so GHC builds the upstream union or reports a
genuine duplicate itself). ``DriverPipeline`` extends the source/output
identity refusal to every forwarded root and runs the unmodified
``beforeFrontend`` gate once per root (derived sub-request, same flags),
so extra roots observe the identical impurity classification instead of
bypassing it.

Regression legs: the exact pre-fix reproducer (two bare tops died exit 2
at usage) plus source pins on the mode branch, the per-root gate, the
extended identity refusal, and the untouched file-mode wording.

Positive (+) legs: the union build for ``T17832`` (frontend-direct both
documents plus golden progress lines; HOME-guarded end-to-end driver
publish), the faithful ``-c`` lane for the other nine cluster rows at
``-O2`` through documents (plus validator, compiler jar, and
``LoaderCheck`` for the warning-flag, bare-``-W``, and ``.hs-boot``
representatives), unchanged single-top/same-file-dupe usage, and the
``T10668`` golden rejection.

Negative (-) legs: file-mode distinct files, bare-plus-suffixed pairs,
unresolvable spellings, non-Haskell inputs, and ``-o`` naming any root
still fail closed with the exact historical wordings; unknown flags still
exit 2 in make mode.
"""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TESTS = PINNED / "testsuite" / "tests"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
_LIBDIR_ENV = "GHC_" + "JVM_LIBDIR"
LIBDIR = Path(os.environ.get(
    _LIBDIR_ENV,
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib"))
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
_HOME_ENV = "GHC_" + "JVM_HOME"
SOURCE_DRIVER = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "SourceDriver.java"
DRIVER_PIPELINE = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "driver" / "DriverPipeline.java"

# Matrix JVM-lane baseline (``JVM_BASELINE_FLAGS``): GHC-namespaced single
# tokens the driver forwards verbatim to the pinned frontend.
BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]

# The ten cluster rows covered here (dir, staged files, entry, own flags).
# T17832 (two bare tops) is covered by the dedicated union legs below.
CLUSTER_ROWS = [
    ("prog001", "rename/prog001",
     ["Rn037Help.hs", "rn037.hs"], "rn037", ["-v0"]),
    ("prog004", "rename/prog004",
     ["A.hs", "B.hs", "C.hs"], "C", ["-v0"]),
    ("prog005", "rename/prog005",
     ["VersionGraphClient.hs", "VersionGraphClient.hs-boot",
      "View.hs", "ViewType.hs"], "View", ["-v0"]),
    ("ExportWarnings1", "rename/should_compile",
     ["ExportWarnings_base.hs", "ExportWarnings_aux.hs",
      "ExportWarnings1.hs"], "ExportWarnings1",
     ["-v0", "-Wno-duplicate-exports", "-Wx-custom"]),
    ("ExportWarnings2", "rename/should_compile",
     ["ExportWarnings_base.hs", "ExportWarnings_aux.hs",
      "ExportWarnings_aux2.hs", "ExportWarnings2.hs"], "ExportWarnings2",
     ["-v0", "-Wno-duplicate-exports", "-Wx-custom"]),
    ("T11624", "rename/should_compile",
     ["T11624.hs", "T11624a.hs", "T11624.hs-boot"], "T11624", []),
    ("T14881", "rename/should_compile",
     ["T14881.hs", "T14881Aux.hs"], "T14881", ["-W"]),
    ("T24027", "rename/should_compile",
     ["T24027.hs", "T24027_aux.hs"], "T24027", ["-v0"]),
    ("T22581c", "rename/should_compile",
     ["T22581c.hs", "T22581c_helper.hs"], "T22581c", ["-v0"]),
]

# Golden progress lines for the T17832 union (upstream ``T17832.stderr``).
T17832_GOLDEN = [
    "[1 of 2] Compiling T17832M1         ( T17832M1.hs, T17832M1.o )",
    "[2 of 2] Compiling T17832M2         ( T17832M2.hs, T17832M2.o )",
]


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_jars(test):
    if not COMPILER_JAR.is_file():
        test.skipTest("compiled compiler jar missing "
                      "(make compiler-build-fast)")
    if not RTS_JAR.is_file() or not BCPROV.is_file():
        test.skipTest("compiled JVM jars missing "
                      "(make rts-build-fast)")
    if shutil.which("java") is None:
        test.skipTest("java not on PATH")


def needs_pinned(test, *rel):
    missing = [r for r in rel if not (PIN_TESTS / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def home_tree():
    """A valid install tree for end-to-end driver legs, else None."""
    home = os.environ.get(_HOME_ENV)
    if not home:
        return None
    root = Path(home)
    if not (root / "bin" / "jvm-unknown-java25-ghc").is_file():
        return None
    return root


def _stage(tmp, subdir, files):
    stage = Path(tmp)
    for rel in files:
        shutil.copy2(PIN_TESTS / subdir / rel, stage / Path(rel).name)
    return stage


def _run(argv, cwd, timeout_s, env=None):
    try:
        proc = subprocess.run(
            [str(a) for a in argv], cwd=str(cwd),
            capture_output=True, text=True, timeout=timeout_s, env=env)
    except (OSError, subprocess.TimeoutExpired):
        return "TIMEOUT", "", ""
    return proc.returncode, proc.stdout, proc.stderr


def _frontend(stage, entry, opt, extras, jstg, timeout=300):
    return _run([str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), opt, *BASELINE,
                 *extras, "-no-link", "-outputdir", ".",
                 "-i" + str(stage), entry], stage, timeout)


def _driver_usage(tmp, argv):
    """Driver CLI with no install tree: usage refusals stay exit 2 while
    operands that pass entry selection stop at discovery (exit 1)."""
    env = {k: v for k, v in os.environ.items()
           if k not in (_HOME_ENV, "JAVA_TOOL_OPTIONS", "JDK_JAVA_OPTIONS")}
    return _run(["java", "-cp", str(COMPILER_JAR),
                 "ghcjvm.compiler.SourceDriver", *argv], tmp, 180, env)


def _driver_home(home, tmp, argv):
    """Driver CLI against an install tree (end-to-end publish lane)."""
    validator = REPO / ".build" / "jvm" / "ghc-jvm-validator.jar"
    bcprov = home / "libexec" / "ghc-jvm" / "deps" / BCPROV.name
    if not bcprov.is_file():
        bcprov = BCPROV
    cp = os.pathsep.join(
        [str(COMPILER_JAR), str(RTS_JAR), str(validator), str(bcprov)])
    env = dict(os.environ)
    env[_HOME_ENV] = str(home)
    env.pop("JAVA_TOOL_OPTIONS", None)
    env.pop("JDK_JAVA_OPTIONS", None)
    return _run(["java", "-cp", cp,
                 "ghcjvm.compiler.SourceDriver", *argv], tmp, 280, env)


def _classpath(home):
    return os.pathsep.join(
        [str(COMPILER_JAR), str(RTS_JAR), str(BCPROV)])


def _validate(docs, timeout=240):
    return _run([sys.executable, "-m", "jstg2",
                 *[str(d) for d in docs]], REPO, timeout)


def _compile_jar(jar, docs, home, timeout=300):
    return _run(["java", "-Xmx1g", "-cp", _classpath(home),
                 "ghcjvm.compiler.Main", "--jar", str(jar),
                 *[str(d) for d in docs]], REPO, timeout)


def _loader_check(jar, home, timeout=300):
    return _run(["java", "-Xmx1g", "-cp", _classpath(home),
                 "ghcjvm.compiler.LoaderCheck", "--program", str(jar)],
                REPO, timeout)


class RenameCompileContractTest(unittest.TestCase):
    """Always-run source pins for the remediated contracts."""

    def test_regression_make_mode_branch_present(self):
        # Regression: all-bare positionals ride as union roots while any
        # explicit ``.hs`` operand keeps the single-file contract.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn("All-bare positionals select `ghc --make` mode", text)
        self.assertIn("boolean fileMode = false;", text)

    def test_regression_file_mode_wording_untouched(self):
        # Regression: file-mode refusals keep their exact historical
        # wordings -- the fix never weakens an error.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn('"only one source file is supported, got: "', text)
        self.assertIn('"need one existing .hs file, got: "', text)

    def test_regression_per_root_gate_present(self):
        # Regression: every forwarded root observes the unmodified
        # ``beforeFrontend`` gate via a derived sub-request.
        text = DRIVER_PIPELINE.read_text(encoding="utf-8")
        self.assertIn("Every `--make`-mode root observes the same gate", text)
        self.assertIn("FrontendStageContext(extraRequest)", text)

    def test_regression_identity_covers_every_root(self):
        # Regression: ``-o`` naming any forwarded root refuses.
        text = DRIVER_PIPELINE.read_text(encoding="utf-8")
        self.assertIn("cannot resolve source operand: ", text)
        self.assertIn("output aliases the source file (", text)
        usage = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn("forwarded root is covered", usage)

    def test_positive_t17832_oracle_shape_pinned(self):
        # Positive (+): the reproducer really is a two-root upstream row
        # (top plus extra positional, not a flag).
        text = (PIN_TESTS / "rename" / "should_compile" / "all.T").read_text(
            encoding="utf-8")
        self.assertIn("test('T17832', [], multimod_compile, "
                      "['T17832M1', 'T17832M2'])", text)
        golden = (PIN_TESTS / "rename" / "should_compile"
                  / "T17832.stderr").read_text(encoding="utf-8")
        for line in T17832_GOLDEN:
            self.assertIn(line, golden)

    def test_negative_usage_surface_documents_union(self):
        # Negative (-): the CLI surface documents the union shape it now
        # accepts, so the new acceptance is specified, not silent.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn("Top1 [Top2 ...]", text)


class RenameCompileUsageTest(unittest.TestCase):
    """Usage-layer legs needing only the built jars (no install tree)."""

    def test_regression_two_bare_tops_pass_usage(self):
        # Regression: the exact pre-fix reproducer. Before the fix the
        # driver died ``only one source file is supported`` (exit 2)
        # before any compilation; now both tops pass entry selection and
        # the probe stops at resource discovery (exit 1, no HOME here).
        needs_jars(self)
        needs_pinned(self, "rename/should_compile/T17832M1.hs",
                     "rename/should_compile/T17832M2.hs")
        with tempfile.TemporaryDirectory(prefix="p3-ren-union-") as tmp:
            _stage(tmp, "rename/should_compile",
                   ["T17832M1.hs", "T17832M2.hs"])
            rc, _out, err = _driver_usage(
                tmp, ["-c", "-O2", *BASELINE, "T17832M2", "T17832M1"])
            self.assertNotEqual(rc, 2,
                                "two bare tops refused at usage: %s" % err)
            self.assertNotIn("only one source file is supported", err)

    def test_positive_single_and_dupe_usage_unchanged(self):
        # Positive (+): single tops (bare or suffixed) and same-file
        # duplicate spellings still pass usage exactly as before.
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="p3-ren-usage-") as tmp:
            Path(tmp, "A.hs").write_text("module A where\n",
                                         encoding="utf-8")
            for argv in (["-c", "-O2", "A"], ["-c", "-O2", "A.hs"],
                         ["-c", "-O2", "A.hs", "A"]):
                with self.subTest(argv=argv):
                    rc, _out, err = _driver_usage(tmp, argv)
                    self.assertNotEqual(rc, 2, "refused at usage: %s" % err)

    def test_negative_distinct_files_still_refused(self):
        # Negative (-): file mode keeps the single-file contract with the
        # exact historical wordings.
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="p3-ren-neg-") as tmp:
            Path(tmp, "A.hs").write_text("module A where\n",
                                         encoding="utf-8")
            Path(tmp, "B.hs").write_text("module B where\n",
                                         encoding="utf-8")
            Path(tmp, "B.c").write_text("int x;\n", encoding="utf-8")
            cases = [
                (["-c", "-O2", "A.hs", "B.hs"],
                 "only one source file is supported, got: B.hs"),
                (["-c", "-O2", "A", "B.c"],
                 "only one source file is supported, got: B.c"),
                (["-c", "-O2", "Nope"],
                 "need one existing .hs file, got: Nope"),
            ]
            for argv, wording in cases:
                with self.subTest(argv=argv):
                    rc, _out, err = _driver_usage(tmp, argv)
                    self.assertEqual(rc, 2)
                    self.assertIn(wording, err)

    def test_negative_output_alias_on_either_root_refused(self):
        # Negative (-): ``-o`` naming the entry or any union root refuses
        # instead of atomically replacing a Haskell source.
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="p3-ren-alias-") as tmp:
            Path(tmp, "A.hs").write_text("module A where\n",
                                         encoding="utf-8")
            Path(tmp, "B.hs").write_text("module B where\n",
                                         encoding="utf-8")
            for argv in (["-c", "-O2", "A.hs", "-o", "A.hs"],
                         ["-c", "-O2", "A", "B", "-o", "B.hs"]):
                with self.subTest(argv=argv):
                    rc, _out, err = _driver_usage(tmp, argv)
                    self.assertEqual(rc, 2)
                    self.assertIn("refusing to overwrite it", err)

    def test_negative_unknown_flag_still_refused_in_make_mode(self):
        # Negative (-): make mode forwards roots, never swallows unknown
        # options.
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="p3-ren-flag-") as tmp:
            Path(tmp, "Top.hs").write_text("module Top where\n",
                                           encoding="utf-8")
            rc, _out, err = _driver_usage(
                tmp, ["-c", "-O2", "--frobnicate", "Top"])
            self.assertEqual(rc, 2)
            self.assertIn("unknown option: --frobnicate", err)


class RenameCompileLiveTest(unittest.TestCase):
    """Live lane legs over byte-exact upstream reproducers."""

    def test_regression_t17832_union_full_lane(self):
        # Regression: the union build through the faithful driver order
        # (extra root first, entry last, exactly like the matrix argv).
        # Before the fix the frontend never ran (exit 2 at usage); now
        # both documents emit with the golden progress lines.
        needs_frontend(self)
        needs_pinned(self, "rename/should_compile/T17832M1.hs",
                     "rename/should_compile/T17832M2.hs")
        with tempfile.TemporaryDirectory(prefix="p3-ren-m1m2-") as tmp:
            stage = _stage(tmp, "rename/should_compile",
                           ["T17832M1.hs", "T17832M2.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            # The entry spells first; the union root rides second --
            # the exact driver order for the matrix argv.
            rc, out, err = _run(
                [str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), "-O2", *BASELINE,
                 "-no-link", "-outputdir", ".",
                 "-i" + str(stage), "T17832M2", "T17832M1"],
                stage, 300)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            for line in T17832_GOLDEN:
                self.assertIn(line, out + err)
            docs = sorted(jstg.glob("*.jstg.json"))
            self.assertEqual(len(docs), 2)

    def test_regression_t17832_driver_publishes_union(self):
        # Regression: end-to-end driver publish of the union (needs an
        # install tree; skipped without one).
        needs_jars(self)
        home = home_tree()
        if home is None:
            self.skipTest("no install tree (%s unset)" % _HOME_ENV)
        needs_pinned(self, "rename/should_compile/T17832M1.hs",
                     "rename/should_compile/T17832M2.hs")
        with tempfile.TemporaryDirectory(prefix="p3-ren-pub-") as tmp:
            stage = _stage(tmp, "rename/should_compile",
                           ["T17832M1.hs", "T17832M2.hs"])
            rc, out, err = _driver_home(
                home, stage,
                ["-O2", *BASELINE, "T17832M2", "T17832M1",
                 "-c", "-o", "t.jar"])
            self.assertEqual(rc, 0, (out + err)[-2000:])
            for line in T17832_GOLDEN:
                self.assertIn(line, out + err)
            self.assertTrue((stage / "t.jar").is_file())

    def test_positive_cluster_rows_frontend_green_at_o2(self):
        # Positive (+): every other named cluster row compiles through
        # the faithful ``-c`` frontend lane at ``-O2`` with its own
        # flags (warning, package-independent, ``.hs-boot`` shapes).
        needs_frontend(self)
        for name, subdir, files, entry, extra in CLUSTER_ROWS:
            with self.subTest(row=name):
                needs_pinned(self, *["%s/%s" % (subdir, f)
                                     for f in files])
                with tempfile.TemporaryDirectory(
                        prefix="p3-ren-row-") as tmp:
                    stage = _stage(tmp, subdir, files)
                    jstg = stage / "jstg"
                    jstg.mkdir()
                    rc, out, err = _frontend(
                        stage, entry, "-O2", extra, jstg)
                    self.assertEqual(rc, 0, (out + err)[-1500:])
                    docs = sorted(jstg.glob("*.jstg.json"))
                    self.assertGreaterEqual(len(docs), 1)

    def test_positive_warning_and_boot_rows_full_lane(self):
        # Positive (+): the warning-flag (``-Wx-custom`` group,
        # ``-Wno-duplicate-exports``), bare-``-W``, and ``.hs-boot``
        # representatives run the whole ``-c`` lane through
        # ``LoaderCheck``.
        needs_frontend(self)
        needs_jars(self)
        if shutil.which("java") is None:
            self.skipTest("java not on PATH")
        home = home_tree()
        rows = [r for r in CLUSTER_ROWS
                if r[0] in ("ExportWarnings1", "T14881", "T11624")]
        for name, subdir, files, entry, extra in rows:
            with self.subTest(row=name):
                needs_pinned(self, *["%s/%s" % (subdir, f)
                                     for f in files])
                with tempfile.TemporaryDirectory(
                        prefix="p3-ren-full-") as tmp:
                    stage = _stage(tmp, subdir, files)
                    jstg = stage / "jstg"
                    jstg.mkdir()
                    rc, out, err = _frontend(
                        stage, entry, "-O2", extra, jstg)
                    self.assertEqual(rc, 0, (out + err)[-1500:])
                    docs = sorted(jstg.glob("*.jstg.json"))
                    self.assertGreaterEqual(len(docs), 1)
                    rc, out, err = _validate(docs)
                    self.assertEqual(rc, 0, (out + err)[-1500:])
                    jar = stage / "out.jar"
                    rc, out, err = _compile_jar(jar, docs, home)
                    self.assertEqual(rc, 0, (out + err)[-1500:])
                    rc, out, err = _loader_check(jar, home)
                    self.assertEqual(rc, 0, (out + err)[-1500:])

    def test_negative_t10668_rejected_with_golden_error(self):
        # Negative (-): the should-fail row still fails closed with the
        # compiler's own diagnostic, never a silent accept and never a
        # driver usage error.
        needs_frontend(self)
        needs_pinned(self, "rename/should_fail/T10668.hs")
        with tempfile.TemporaryDirectory(prefix="p3-ren-fail-") as tmp:
            stage = _stage(tmp, "rename/should_fail", ["T10668.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "T10668.hs", "-O2", [], jstg)
            self.assertNotEqual(rc, 0)
            self.assertEqual(sorted(jstg.glob("*.jstg.json")), [])
            self.assertIn("[GHC-35373]", out + err)


if __name__ == "__main__":
    unittest.main()
