# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the JVM driver defects.

Historical regression (repro of the darwin-3 campaign bug):
``run_full_testsuite_matrix.py`` passed bogus ``--target``/``--way``
flags (plus GHC batch flags) to the ``jvm-unknown-java25-ghc`` demo
driver, which rejects them with exit 2, so every ``jvm-temurin`` test
went red; and ``testsuite_pixel_matrix.py`` crashed with
``KeyError: 'FAIL:COMPILE'`` on the fine-grained verdicts that runner
writes.  Current triad (compile-only ``-c`` / quiet-by-default /
``SourceError`` fix): the regression leg pins ``ghc_compile_argv``
emitting ``-c`` (never ``--make``/``--target``/``--way``) for
compile-only ``jvm-temurin`` tests and verbatim frontend diagnostics
passing ``compile_fail`` goldens; the positive (+) leg pins valid
multi-status stores rendering exactly to PNG/HTML, both oracle/wrapper
argv shapes staying valid across ways, and ``-o``-only link argv; the
negative (-) leg pins malformed, invalid, adversarial and corrupt
inputs (``BOGUS_STATUS``, bad shards, missing compilers, framed
wrapper chatter) rejected / failing closed deterministically -- never
a crash, never a faked PASS.
"""

import importlib.util
import stat
import tempfile
import types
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
runner = _load("run_full_testsuite_matrix")


def _mini_catalog(names, suite="s", band=1, rtype="compile"):
    tests = []
    for i, name in enumerate(names):
        tests.append({"id": "%s:%s" % (suite, name), "b": band, "s": suite,
                      "f": "%s/all.T" % suite, "l": i + 1, "n": name,
                      "r": rtype, "col": i})
    return {"bands": [{"id": "band-%d" % band, "order": band}], "tests": tests}


def _write(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    return p


def _executable(path, text):
    p = _write(path, text)
    p.chmod(p.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return p


def _ghcsource_with(tmp, suite, names):
    src = Path(tmp) / "ghcsource" / "testsuite" / "tests" / suite
    src.mkdir(parents=True, exist_ok=True)
    (src / "all.T").write_text("", encoding="utf-8")
    for name in names:
        (src / ("%s.hs" % name)).write_text("main = return ()\n",
                                            encoding="utf-8")
    return Path(tmp) / "ghcsource"


def _args(tmp, compiler, way="normal", target="jvm-temurin", ghcsource=None):
    return types.SimpleNamespace(
        way=way, target=target,
        ghcsource=str(ghcsource or (Path(tmp) / "ghcsource")),
        compiler=str(compiler), test_timeout=30)


def _out_dir(tmp):
    out = Path(tmp) / "out"
    (out / ".scratch").mkdir(parents=True, exist_ok=True)
    return out


def _strict_wrapper(path, log_path):
    """Fake ``jvm-unknown-java25-ghc``: accepts ONLY the documented subset.

    Mirrors the real driver's argparse refusal: ``--target``/``--way``
    and the GHC batch flag ``--make`` exit 2 with ``unrecognized
    arguments``; ``source``/``-c``/``-o``/``-O0``/``-O1`` succeed
    (``-c`` is the compile-only lane: no Main-pruner, no fat-JAR).
    Every argv is appended to ``log_path`` so tests can assert the
    exact shape.
    """
    return _executable(
        path,
        "#!/bin/sh\n"
        "log='%s'\n" % log_path +
        "for a in \"$@\"; do printf '%s\\n' \"$a\" >> \"$log\"; done\n"
        "for a in \"$@\"; do\n"
        "  case \"$a\" in --target|--way|--make)\n"
        "    echo \"jvm-unknown-java25-ghc: error: unrecognized arguments: $a\" >&2\n"
        "    exit 2;;\n"
        "  esac\n"
        "done\n"
        "out=\"\"; prev=\"\"\n"
        "for a in \"$@\"; do\n"
        "  if [ \"$prev\" = \"-o\" ]; then out=\"$a\"; fi\n"
        "  prev=\"$a\"\n"
        "done\n"
        "if [ -n \"$out\" ]; then printf '#!/bin/sh\\nexit 0\\n' > \"$out\"; chmod +x \"$out\"; fi\n"
        "exit 0\n")


def _failing_wrapper(path, log_path, stdout_text="", stderr_text="",
                      exit_code=1):
    """Fake ``jvm-unknown-java25-ghc`` whose frontend step fails.

    Emits exactly ``stdout_text`` on stdout and ``stderr_text`` on
    stderr, then exits ``exit_code`` -- the harness for the verbatim
    (regression) vs framed (negative) ``compile_fail`` golden tests.
    Like the fixed driver it accepts ``-c`` and refuses
    ``--target``/``--way``/``--make`` with exit 2.  Texts are baked
    into the script (the matrix runs with a fixed child env).
    """
    import shlex

    script = "#!/bin/sh\n"
    script += "log=%s\n" % shlex.quote(log_path)
    script += "for a in \"$@\"; do printf '%s\\n' \"$a\" >> \"$log\"; done\n"
    script += ("for a in \"$@\"; do\n"
               "  case \"$a\" in --target|--way|--make)\n"
               "    echo \"jvm-unknown-java25-ghc: error: unrecognized arguments: $a\" >&2\n"
               "    exit 2;;\n"
               "  esac\n"
               "done\n")
    script += "printf '%s' %s >&1\n" % ("%s", shlex.quote(stdout_text))
    script += "printf '%s' %s >&2\n" % ("%s", shlex.quote(stderr_text))
    script += "exit %d\n" % exit_code
    return _executable(path, script)


def _argv_entries(log_path):
    return [ln for ln in Path(log_path).read_text(encoding="utf-8").splitlines()
            if ln]


class JvmArgvRegressionTest(unittest.TestCase):
    """Regression leg: the darwin-3 ``unrecognized arguments`` reproducer
    plus the compile-only ``-c`` contract.

    Before the first fix, every ``jvm-temurin`` compile carried
    ``--target`` and ``--way``; the strict wrapper below (like the real
    driver) rejects those with exit 2, so ``run_one`` reported
    ``FAIL:COMPILE``.  Before the ``-c`` fix, compile-only tests ran the
    Main-pruner/fat-JAR lane and failed ``module Foo`` tests with ``no
    program entry root``; now ``ghc_compile_argv`` passes ``-c`` (never
    ``--make``) for compile-only ``jvm-temurin`` tests, and the same
    campaign reports PASS.
    """

    def _run(self, tmp, way, rtype="compile", wrapper=None):
        src = _ghcsource_with(tmp, "s", ["A"])
        log = str(Path(tmp) / "argv.log")
        factory = wrapper if wrapper is not None else _strict_wrapper
        comp = factory(Path(tmp) / "wrapper", log)
        catalog = _mini_catalog(["A"], rtype=rtype)
        rec = runner.run_one(catalog["tests"][0],
                             _args(tmp, comp, way=way, ghcsource=src),
                             _out_dir(tmp))
        return rec, _argv_entries(log)

    def test_jvm_temurin_argv_has_no_bogus_flags_normal(self):
        with tempfile.TemporaryDirectory() as tmp:
            rec, argv = self._run(tmp, "normal")
            self.assertEqual(rec["status"], "PASS", rec)
            for bogus in ("--target", "--way", "--make",
                          "jvm-temurin", "normal"):
                self.assertNotIn(bogus, argv, argv)
            # Compile-only tests carry -c (the fixed driver's compile
            # lane), proving they never reach the Main-pruner/fat-JAR.
            self.assertIn("-c", argv)
            self.assertNotIn("-o", argv)
            self.assertIn("A.hs", argv)
            self.assertIn("-O0", argv)

    def test_jvm_temurin_argv_has_no_bogus_flags_opt_ways(self):
        for way, opt in (("optasm", "-O1"), ("O2", "-O1")):
            with self.subTest(way=way):
                with tempfile.TemporaryDirectory() as tmp:
                    rec, argv = self._run(tmp, way)
                    self.assertEqual(rec["status"], "PASS", rec)
                    for bogus in ("--target", "--way", "--make"):
                        self.assertNotIn(bogus, argv, argv)
                    self.assertIn("-c", argv)
                    self.assertNotIn("-o", argv)
                    self.assertIn(opt, argv)
                    self.assertIn("A.hs", argv)

    def test_jvm_temurin_link_argv_names_program_with_o(self):
        # Run runners link with ``-o <prog>`` (the only multi-token
        # shape the driver accepts); the emitted program then runs.
        # Link argv carries no ``-c``: ``-c`` is compile-only.
        with tempfile.TemporaryDirectory() as tmp:
            rec, argv = self._run(tmp, "normal", rtype="compile_and_run")
            self.assertEqual(rec["status"], "PASS", rec)
            self.assertIn("-o", argv)
            self.assertIn("A", argv)
            self.assertNotIn("-c", argv)
            self.assertNotIn("--target", argv)
            self.assertNotIn("--way", argv)

    def test_compile_fail_verbatim_diagnostic_matches_golden(self):
        # Regression leg for quiet-by-default: a frontend failure
        # forwarded verbatim (exact stdout/stderr, zero wrapper
        # framing) matches the .stderr golden, so a genuinely rejected
        # program reports PASS ("correctly rejected").  The argv still
        # carries -c: compile_fail tests use the compile-only lane.
        diag = "A.hs:1:16: error: parse error on input ',,'\n"
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            (src / "testsuite" / "tests" / "s" / "A.stderr").write_text(diag)
            log = str(Path(tmp) / "argv.log")
            comp = _failing_wrapper(Path(tmp) / "wrapper", log,
                                    stdout_text="", stderr_text=diag,
                                    exit_code=1)
            catalog = _mini_catalog(["A"], rtype="compile_fail")
            rec = runner.run_one(catalog["tests"][0],
                                 _args(tmp, comp, ghcsource=src),
                                 _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS", rec)
            self.assertIn("correctly rejected", rec["detail"])
            self.assertIn("-c", _argv_entries(log))

    def test_compile_fail_framed_chatter_mismatches_golden(self):
        # Negative (-) leg: the old wrapper framing ("Compiling ...",
        # "failed: frontend exited 1", "--- stderr ---") can never match
        # a .stderr golden, so framed chatter reports
        # FAIL:STDERR_MISMATCH -- progress framing is observable as
        # breakage, never silently absorbed into a PASS.
        diag = "A.hs:1:16: error: parse error on input ',,'\n"
        framed_out = "Compiling A.hs\n"
        framed_err = ("failed: frontend exited 1\n--- stderr ---\n" + diag)
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            (src / "testsuite" / "tests" / "s" / "A.stderr").write_text(diag)
            log = str(Path(tmp) / "argv.log")
            comp = _failing_wrapper(Path(tmp) / "wrapper", log,
                                    stdout_text=framed_out,
                                    stderr_text=framed_err,
                                    exit_code=1)
            catalog = _mini_catalog(["A"], rtype="compile_fail")
            rec = runner.run_one(catalog["tests"][0],
                                 _args(tmp, comp, ghcsource=src),
                                 _out_dir(tmp))
            self.assertEqual(rec["status"], "FAIL", rec)
            self.assertIn("STDERR_MISMATCH", rec["detail"], rec)

    def test_darwin3_render_crash_repro_succeeds(self):
        # The exact darwin-3 store shape: FAIL:COMPILE plus
        # FAIL:COMPILE_TIMEOUT crashed render_facet_png with KeyError.
        catalog = _mini_catalog(["A", "B"])
        runs = [{"run_id": "matrix:abc:jvm-temurin:normal", "source": "matrix",
                 "commit": "abc", "timestamp": "2026-01-01T00:00:00Z",
                 "target": "jvm-temurin", "way": "normal", "ghc_rev": "x",
                 "outcomes": {"s:A": "FAIL:COMPILE",
                              "s:B": "FAIL:COMPILE_TIMEOUT"}}]
        blob = tpm.render_facet_png(catalog, runs)
        w, h, rows = tpm.decode_png_rgb(blob)
        self.assertEqual((w, h), (2, 1))
        self.assertEqual(rows, [[tpm.RGB["FAIL"], tpm.RGB["FAIL"]]])
        doc = tpm.render_html(catalog, {"runs": runs, "schema": 1})
        self.assertIn("window.PIXEL_MATRIX", doc)


class ValidRenderingPositiveTest(unittest.TestCase):
    """Positive (+) leg: valid and boundary multi-status stores render.

    Every refinable sub-status buckets to its coarse color, the coarse
    legend is untouched, and PNG/HTML/scoreboard counts agree exactly.
    """

    def _runs(self):
        return [{"run_id": "matrix:abc:jvm:o", "source": "matrix",
                 "commit": "abc", "timestamp": "2026-01-01T00:00:00Z",
                 "target": "jvm", "way": "normal", "ghc_rev": "x",
                 "outcomes": {"s:A": "PASS", "s:B": "FAIL",
                              "s:C": "FAIL:COMPILE",
                              "s:D": "FAIL:COMPILE_TIMEOUT",
                              "s:E": "EXPECTED_BROKEN",
                              "s:F": "UNEXPECTED_PASS",
                              "s:G": "BLOCKED",
                              "s:H": "SKIPPED"}}]

    def test_multi_status_png_and_counts_are_exact(self):
        catalog = _mini_catalog(list("ABCDEFGH"))
        runs = self._runs()
        blob = tpm.render_facet_png(catalog, runs)
        w, h, rows = tpm.decode_png_rgb(blob)
        self.assertEqual((w, h), (8, 1))
        self.assertEqual(rows[0], [tpm.RGB["PASS"], tpm.RGB["FAIL"],
                                   tpm.RGB["FAIL"], tpm.RGB["FAIL"],
                                   tpm.RGB["EXPECTED_BROKEN"],
                                   tpm.RGB["UNEXPECTED_PASS"],
                                   tpm.RGB["BLOCKED"], tpm.RGB["SKIPPED"]])
        counts = tpm.scoreboard(tpm.facet_matrix(catalog, runs))
        self.assertEqual(counts, {"PASS": 1, "FAIL": 3, "EXPECTED_BROKEN": 1,
                                 "UNEXPECTED_PASS": 1, "BLOCKED": 1,
                                 "SKIPPED": 1, "NOT_RUN": 0})

    def test_blocked_and_skipped_substatuses_bucket(self):
        catalog = _mini_catalog(["A", "B", "C"])
        runs = [{"run_id": "r", "source": "matrix", "commit": "c",
                 "timestamp": "", "target": "jvm", "way": "normal",
                 "outcomes": {"s:A": "BLOCKED:SPAWN_FAILED",
                              "s:B": "SKIPPED:WAY_NA"}}]
        matrix = tpm.facet_matrix(catalog, runs)
        # Unobserved columns stay NOT_RUN; sub-statuses bucket coarsely.
        self.assertEqual(matrix, [["BLOCKED", "SKIPPED", "NOT_RUN"]])
        payload = tpm.viewer_payload(catalog, {"runs": runs, "schema": 1})
        self.assertEqual(payload["runs"][0]["outcomes"],
                         {"0": "B", "1": "S"})
        doc = tpm.render_html(catalog, {"runs": runs, "schema": 1})
        self.assertIn("window.PIXEL_MATRIX", doc)

    def test_diff_treats_fail_substatus_as_fail(self):
        self.assertEqual(tpm.diff_matrices([["PASS"]], [["FAIL:COMPILE"]]),
                         [[tpm.DIFF_RGB["regression"]]])
        self.assertEqual(tpm.diff_matrices([["FAIL:COMPILE"]], [["PASS"]]),
                         [[tpm.DIFF_RGB["fix"]]])

    def test_stock_oracle_argv_keeps_ghc_batch_flags(self):
        # Valid oracle boundary: native GHC keeps -c/TEST_HC baseline
        # plus the way flag, and never sees matrix --target/--way.
        for way, flag in (("normal", None), ("optasm", "-O"),
                          ("O2", "-O2")):
            with self.subTest(way=way):
                with tempfile.TemporaryDirectory() as tmp:
                    src = _ghcsource_with(tmp, "s", ["A"])
                    log = str(Path(tmp) / "argv.log")
                    comp = _executable(
                        Path(tmp) / "ghc",
                        "#!/bin/sh\nlog='%s'\n"
                        "for a in \"$@\"; do printf '%%s\\n' \"$a\" >> \"$log\"; done\n"
                        "exit 0\n" % log)
                    catalog = _mini_catalog(["A"])
                    rec = runner.run_one(
                        catalog["tests"][0],
                        _args(tmp, comp, way=way, target="stock-ghc-oracle",
                              ghcsource=src),
                        _out_dir(tmp))
                    self.assertEqual(rec["status"], "PASS", rec)
                    argv = _argv_entries(log)
                    self.assertIn("-c", argv)
                    self.assertIn("A.hs", argv)
                    self.assertIn("-no-user-package-db", argv)
                    if flag is None:
                        self.assertNotIn("-O", argv)
                    else:
                        self.assertIn(flag, argv)
                    self.assertNotIn("--target", argv)
                    self.assertNotIn("--way", argv)


class MalformedInputNegativeTest(unittest.TestCase):
    """Negative (-) leg: corrupt, invalid and adversarial inputs fail closed.

    A genuinely unknown or malformed status raises a clear ValueError
    (never a raw KeyError, never a silently wrong pixel); invalid
    shards and missing compilers are refused without crashing.
    """

    def _catalog(self):
        return _mini_catalog(["A"])

    def _runs_with(self, status):
        return [{"run_id": "r", "source": "matrix", "commit": "c",
                 "timestamp": "", "target": "jvm", "way": "normal",
                 "outcomes": {"s:A": status}}]

    def test_bogus_status_rejected_everywhere(self):
        catalog = self._catalog()
        for status in ("BOGUS_STATUS", "", "FAIL:", ":COMPILE",
                       "PASS:EXTRA", "fail:compile", "NOT_A_STATUS:1"):
            with self.subTest(status=status):
                runs = self._runs_with(status)
                with self.assertRaises(ValueError):
                    tpm.render_facet_png(catalog, runs)
                with self.assertRaises(ValueError):
                    tpm.scoreboard([[status]])
                with self.assertRaises(ValueError):
                    tpm.diff_matrices([[status]], [["PASS"]])
                with self.assertRaises(ValueError):
                    tpm.viewer_payload(catalog, {"runs": runs})

    def test_non_string_status_rejected(self):
        catalog = self._catalog()
        for status in (None, 123, ["FAIL"], {"s": "FAIL:COMPILE"}):
            with self.subTest(status=status):
                with self.assertRaises(ValueError):
                    tpm.canonical_status(status)

    def test_invalid_shard_zero_rejected(self):
        tests = [{"id": "s:t%02d" % i} for i in range(4)]
        with self.assertRaises(ValueError):
            runner.apply_shard(tests, "0/4")

    def test_missing_compiler_is_blocked_never_pass(self):
        # An invalid/missing compiler must fail closed as BLOCKED, not
        # crash the harness and never report PASS.
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            catalog = _mini_catalog(["A"])
            rec = runner.run_one(
                catalog["tests"][0],
                _args(tmp, Path(tmp) / "no-such-compiler", ghcsource=src),
                _out_dir(tmp))
            self.assertEqual(rec["status"], "BLOCKED")
            self.assertIn("SPAWN_FAILED", rec["detail"])


class JvmBaselineFlagsTriadTest(unittest.TestCase):
    """INV-QUAL-007 ``+`` / ``-`` / regression triad for the JVM
    ``TEST_HC_OPTS`` baseline (WO-PIXEL-STDERR-FLAGS).

    Regression: every ``jvm-temurin`` compile carries the 10 upstream
    diagnostic/lint flags. Before the fix the JVM branch passed no
    baseline at all, so GHC >= 9.8 emitted source carets,
    ``(in -Wdefault)`` group suffixes and error-index footers that
    upstream ``.stderr`` goldens omit (the darwin-3
    ``FAIL:STDERR_MISMATCH`` shape).

    Positive (+): the baseline composes with way opt flags, catalog
    ``hc`` extras, and the link lane. Negative (-): the baseline
    itself is fail-closed -- single-token GHC-namespaced flags only,
    never driver-rejected shapes -- and the strict wrapper proves no
    ``--target``/``--way``/``--make`` leaks back in.
    """

    BASELINE = [
        "-fshow-warning-groups",
        "-fno-diagnostics-show-caret",
        "-fprint-error-index-links=never",
        "-fdiagnostics-color=never",
        "-fno-warn-missed-specialisations",
        "-fno-dump-with-ways",
        "-Werror=compat",
        "-dno-debug-output",
        "-dcore-lint",
        "-dstg-lint",
    ]

    def _run(self, tmp, way="normal", rtype="compile", hc=""):
        src = _ghcsource_with(tmp, "s", ["A"])
        log = str(Path(tmp) / "argv.log")
        comp = _strict_wrapper(Path(tmp) / "wrapper", log)
        catalog = _mini_catalog(["A"], rtype=rtype)
        if hc:
            catalog["tests"][0]["hc"] = hc
        rec = runner.run_one(catalog["tests"][0],
                             _args(tmp, comp, way=way, ghcsource=src),
                             _out_dir(tmp))
        return rec, _argv_entries(log)

    def test_regression_jvm_argv_carries_full_baseline(self):
        # Regression: the exact WO-PIXEL-STDERR-FLAGS repro -- the
        # JVM row omitted every upstream diagnostic flag. Now all 10
        # ride along with the way opt flag, and the compile still
        # passes the strict (documented-subset-only) wrapper.
        with tempfile.TemporaryDirectory() as tmp:
            rec, argv = self._run(tmp, "normal")
            self.assertEqual(rec["status"], "PASS", rec)
            self.assertEqual(runner.JVM_BASELINE_FLAGS, self.BASELINE)
            for flag in self.BASELINE:
                self.assertIn(flag, argv, argv)
            self.assertIn("-c", argv)
            self.assertIn("-O0", argv)
            self.assertIn("A.hs", argv)

    def test_positive_baseline_composes_with_ways_hc_and_link(self):
        # Positive (+): valid combinations keep the baseline and stay
        # green -- optimized ways, extra per-test -X/-W flags, and the
        # link lane (baseline plus -o, never -c).
        for way, opt in (("optasm", "-O1"), ("O2", "-O1"),
                         ("threaded1", "-O0")):
            with self.subTest(way=way):
                with tempfile.TemporaryDirectory() as tmp:
                    rec, argv = self._run(tmp, way)
                    self.assertEqual(rec["status"], "PASS", rec)
                    for flag in self.BASELINE:
                        self.assertIn(flag, argv, argv)
                    self.assertIn(opt, argv)
        with tempfile.TemporaryDirectory() as tmp:
            rec, argv = self._run(tmp, "normal", hc="-XBlockArguments -Wunused-binds")
            self.assertEqual(rec["status"], "PASS", rec)
            for flag in self.BASELINE + ["-XBlockArguments", "-Wunused-binds"]:
                self.assertIn(flag, argv, argv)
        with tempfile.TemporaryDirectory() as tmp:
            rec, argv = self._run(tmp, "normal", rtype="compile_and_run")
            self.assertEqual(rec["status"], "PASS", rec)
            for flag in self.BASELINE:
                self.assertIn(flag, argv, argv)
            self.assertIn("-o", argv)
            self.assertNotIn("-c", argv)

    def test_negative_baseline_is_fail_closed_shape(self):
        # Negative (-): the baseline itself cannot smuggle a rejected
        # shape into the driver -- every entry is a single
        # GHC-namespaced token (-f/-W/-d), never a --long flag, never
        # a driver-rejected or native-only flag. (-v0 and -dcmm-lint
        # stay out: the wrapper driver has no -v0 spelling and -O0
        # comes from the way opt flag.)
        for flag in runner.JVM_BASELINE_FLAGS:
            self.assertTrue(flag.startswith(("-f", "-W", "-d", "-X")),
                            flag)
            self.assertNotIn(" ", flag)
            self.assertFalse(flag.startswith("--"), flag)
        for rejected in ("--target", "--way", "--make", "-no-user-package-db",
                         "-rtsopts", "-v0", "-dcmm-lint", "--prune-metadata"):
            self.assertNotIn(rejected, runner.JVM_BASELINE_FLAGS)
        # And the strict wrapper proves the composed argv still
        # carries none of the bogus matrix/batch flags.
        with tempfile.TemporaryDirectory() as tmp:
            rec, argv = self._run(tmp, "normal")
            self.assertEqual(rec["status"], "PASS", rec)
            for bogus in ("--target", "--way", "--make",
                          "jvm-temurin", "normal"):
                self.assertNotIn(bogus, argv, argv)


if __name__ == "__main__":
    unittest.main()
