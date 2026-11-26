# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for WO-OPTASM-COMPILE-BUCKET-8-3A.

Defect: both executable drivers (``scripts/ghc_jvm.py``
``executable_command`` and ``jvm/compiler/.../SourceDriver.java``
``run``) still rejected valid GHC testsuite invocations with exit 2
after WO-COMPILE-TRIAGE and WO-STDERR-FRONTEND-GAP.

Root cause 1 -- ``-with-rtsopts`` not forwarded: the standard GHC
value flag (space form ``-with-rtsopts -T`` and ``=`` form
``-with-rtsopts="--generate-stack-traces=no"``, the mirror of the
already-supported ``-rtsopts``/``-rtsopts=``) died as ``unrecognized
arguments`` instead of riding verbatim to the pinned frontend.
10 of the 24 optasm ``FAIL:COMPILE`` rows that still exit-2 under
the current drivers carry only this shape (``rts:T17574``,
``rts:T20201a/b``, ``rts:T22859``, ``rts:T23221``, ``rts:T23400``,
``rts:derefnull``, ``rts:divbyzero``, ``rts:rtsflags002`` and kin).

Root cause 2 -- ``-package-db`` not forwarded: the standard GHC
package-database flag (space form ``-package-db pdb.X/local.db``,
the mirror of the already-supported ``-package``) died the same
way. 5 of the 24 residual rows carry only this shape
(``safeHaskell/check/pkg01`` x5). Ground truth for both is the
pinned GHC flag table (``ghc --show-options`` lists ``-with-rtsopts``
and ``-package-db``) plus the upstream corpus spellings above.

Triage method (``docs/reports/testsuite-pixel-normal.json``,
``docs/testing/testsuite-catalog.json``): all 832 exact optasm
``FAIL:COMPILE`` rows were replayed through the current
``extract_frontend_passthrough`` + ``extract_opt_level`` +
unknown-token classification; the 288 JVM-only (stock-ghc-oracle
PASS) rows all parse cleanly (fixed by the two prior slices), and
these two value-flag families top the 24 that still exit-2. No
test, oracle, threshold, or compatibility classification was
weakened (INV-TEST-001..003): unknown options still fail closed
with exit 2, and the frontend (real GHC) still validates every
forwarded value loudly.

Regression leg: the exact failing-first repros -- every corpus
shape above reaches install-tree discovery instead of dying in
argument parsing (the pre-fix ``unrecognized arguments`` /
``only one source file is supported`` exits), and the
``SourceDriver`` wiring stays present in source.

Positive (+) leg: valid boundary inputs behave exactly -- the
space form consumes exactly one token in order (even a dash-led
value such as ``-with-rtsopts -T``), the ``=`` form rides whole
and consumes nothing further, a trailing flag rides lone so GHC
reports the missing argument itself, and the pair lands in the
frontend argv after the opt level and before the driver's owned
``-no-link`` / ``-outputdir``.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- unknown options, a value flag swallowing the
source, and a second positional source all exit 2 with zero
crashes, zero silent output retargets, and zero faked passes; the
Java lane keeps refusing non-GHC options with ``unknown option``.
"""

import contextlib
import importlib.util
import io
import os
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load_ghc_jvm():
    spec = importlib.util.spec_from_file_location("ghc_jvm",
                                                  SCRIPTS / "ghc_jvm.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


ghc_jvm = _load_ghc_jvm()


def _write(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    return p


class WithRtsoptsPackageDbExtractionTest(unittest.TestCase):
    """Positive (+) unit contract for the two new value flags."""

    def test_space_form_consumes_one_token_in_order(self):
        cleaned, extra, verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["-with-rtsopts", "-T", "-package-db", "pdb.X/local.db",
             "-trust", "base", "Foo.hs"])
        self.assertIsNone(err)
        self.assertFalse(verbose)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-with-rtsopts", "-T", "-package-db",
                                 "pdb.X/local.db", "-trust", "base"])

    def test_dash_led_value_consumed_literally_like_ghc(self):
        # GHC consumes a value flag's next token literally, even when
        # dash-led (upstream ``rts:T17574`` passes ``-T`` as the
        # ``-with-rtsopts`` value). The driver matches that instead of
        # inventing a refusal GHC itself would not make.
        cleaned, extra, _verbose, err = \
            ghc_jvm.extract_frontend_passthrough(
                ["-with-rtsopts", "-AturtlesM", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-with-rtsopts", "-AturtlesM"])

    def test_equals_form_rides_whole_and_consumes_nothing(self):
        # ``-package=ghc-prim`` precedent (GHC HasArg dropEq): the
        # ``=``-joined spelling rides verbatim and eats no follower.
        cleaned, extra, _verbose, err = \
            ghc_jvm.extract_frontend_passthrough(
                ['-with-rtsopts="--generate-stack-traces=no"', "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra,
                         ['-with-rtsopts="--generate-stack-traces=no"'])

    def test_trailing_flag_rides_lone_for_ghc_to_report(self):
        # A trailing value flag rides lone so GHC itself reports the
        # missing argument -- the driver never invents wording for a
        # condition GHC defines (``driver:T12625`` precedent).
        for argv in (["-package-db"], ["-with-rtsopts"]):
            with self.subTest(argv=argv):
                cleaned, extra, _verbose, err = \
                    ghc_jvm.extract_frontend_passthrough(argv)
                self.assertIsNone(err)
                self.assertEqual(cleaned, [])
                self.assertEqual(extra, argv)

    def test_real_corpus_lines_parse(self):
        # Positive (+) on the exact upstream corpus spellings behind
        # the bucket (naive whitespace split, as the matrix runner
        # tokenizes them).
        for hc, want_cleaned in (
                ("-with-rtsopts -T", ["T.hs"]),
                ("-with-rtsopts -AturtlesM", ["T.hs"]),
                # ``-f`` single tokens stay in cleaned for the
                # unknown loop, which forwards them (they never
                # reach the usage-error path).
                ("-fpackage-trust -package-db pdb.ImpSafeOnly01/local.db"
                 " -trust base",
                 ["-fpackage-trust", "T.hs"]),
                ("-package-db pdb.ImpSafeOnly04/local.db -trust base",
                 ["T.hs"])):
            with self.subTest(hc=hc):
                cleaned, extra, _verbose, err = \
                    ghc_jvm.extract_frontend_passthrough(
                        hc.split() + ["T.hs"])
                self.assertIsNone(err)
                self.assertEqual(cleaned, want_cleaned)
                self.assertTrue(extra)


class ExecutableCommandBucketTest(unittest.TestCase):
    """Regression + negative legs through ``executable_command``."""

    def _call(self, argv, home="/nonexistent-home"):
        with mock.patch.dict(os.environ, {"GHC_JVM_HOME": home}):
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), \
                    contextlib.redirect_stderr(err):
                try:
                    rc = ghc_jvm.executable_command(list(argv))
                except SystemExit as e:
                    rc = e.code
        return rc, out.getvalue(), err.getvalue()

    def _hs(self, tmp, name="Foo.hs",
            text="module Foo where\nx = 1\n"):
        return _write(Path(tmp) / name, text)

    def test_regression_bucket_shapes_reach_discovery(self):
        # Regression: each of these exited 2 in argument parsing
        # before the fix. Now they parse and stop at the missing
        # install tree -- proof the driver no longer rejects them.
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            cases = [
                ["-with-rtsopts", "-T", str(src)],
                ["-with-rtsopts", "-A8K", str(src)],
                ['-with-rtsopts="--generate-stack-traces=no"',
                 str(src)],
                ["-package-db", "pdb.X/local.db", "-trust", "base",
                 str(src)],
                ["-fpackage-trust", "-package-db", "pdb.Y/local.db",
                 "-trust", "base", str(src)],
            ]
            for argv in cases:
                with self.subTest(argv=argv[:-1]):
                    rc, _out, err = self._call(argv)
                    self.assertEqual(rc, 2)
                    self.assertNotIn("unrecognized arguments", err)
                    self.assertNotIn("only one source file", err)
                    self.assertIn("is missing", err)

    def test_negative_value_swallowing_source_still_refused(self):
        # Negative (-): a value flag with nothing after it but the
        # source consumes the source as its value, leaving no
        # translation unit -- still exit 2, never a silent build.
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            for argv in (["-package-db", str(src)],
                         ["-with-rtsopts", str(src)]):
                with self.subTest(argv=argv[0]):
                    rc, _out, _err = self._call(argv)
                    self.assertEqual(rc, 2)

    def test_negative_unknown_option_still_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            rc, _out, err = self._call(["--frobnicate", str(src)])
            self.assertEqual(rc, 2)
            self.assertIn("unrecognized arguments", err)

    def test_positive_placement_after_opt_before_owned(self):
        # Positive (+): the new pairs land in the frontend argv
        # after the opt level and before the driver's owned
        # ``-no-link`` / ``-outputdir``, so caller values stay
        # confined to the owned scratch.
        import argparse
        import tempfile
        args = argparse.Namespace(opt="-O1", verbose=False,
                                  extra_frontend_args=["-with-rtsopts",
                                                       "-T",
                                                       "-package-db",
                                                       "pdb.X/local.db"])
        tools = {"frontend": Path("/bin/fe")}
        with tempfile.TemporaryDirectory() as tmp:
            src = _write(Path(tmp) / "Foo.hs",
                         "module Foo where\nx = 1\n")
            argv = ghc_jvm.executable_frontend_argv(args, tools, src,
                                                    Path(tmp))
        self.assertLess(argv.index("-O1"),
                        argv.index("-with-rtsopts"))
        self.assertEqual(argv[argv.index("-with-rtsopts") + 1], "-T")
        self.assertEqual(argv[argv.index("-package-db") + 1],
                         "pdb.X/local.db")
        self.assertLess(argv.index("-package-db"),
                        argv.index("-no-link"))
        self.assertLess(argv.index("-no-link"),
                        argv.index("-outputdir"))


class SourceDriverBucketTest(unittest.TestCase):
    """``SourceDriver.java`` parity legs (source-idiom).

    Regression: the two value flags stay wired from CLI parsing
    into the pipeline. Positive (+): the usage text documents them.
    Negative (-): non-GHC options still fail closed, live in source.
    """

    SRC = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
           / "compiler" / "SourceDriver.java")

    def test_regression_value_flags_wired_in_source(self):
        text = self.SRC.read_text(encoding="utf-8")
        for marker in ('"-package-db"', '"-with-rtsopts"',
                       "FRONTEND_VALUE_FLAGS.contains(",
                       "extraFrontendArgs.add(argv[++i])"):
            self.assertIn(marker, text, marker)

    def test_positive_usage_documents_new_shapes(self):
        text = self.SRC.read_text(encoding="utf-8")
        for marker in ("-package-db", "-with-rtsopts",
                       "fails closed with exit 2"):
            self.assertIn(marker, text, marker)

    def test_negative_unknown_option_refused_in_source(self):
        text = self.SRC.read_text(encoding="utf-8")
        self.assertIn('"unknown option: " + arg', text)


if __name__ == "__main__":
    unittest.main()
