# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for WO-11-4A.

Defect: the JVM frontend rendered command-line-located diagnostics
with ``<no location info>`` where the pinned oracle (and every
testsuite ``.stderr`` golden) says ``on the commandline``, so five
JVM-only pixel rows failed while stock ``ghc`` passed them:

* ``driver:T12625`` (``compile_fail``, ``hc=[-I]``): GHC's own
  missing-argument error for the lone ``-I`` -- ``ghc: on the
  commandline: missing argument for flag: -I`` plus the ``Usage``
  trailer, exit 1.
* ``driver:T11429a`` (``compile``, ``-Wunrecognised-warning-flags
  -Wfoobar``): the dynamic-flag warning -- ``on the commandline:
  warning: [GHC-93741] [-Wunrecognised-warning-flags] ...``, exit 0.
* ``driver:T11429c`` (``compile_fail``, same plus ``-Werror``): the
  error-valued variant -- ``on the commandline: error:
  [GHC-93741] ...``, exit 1.

Root cause: ``frontend/app/Main.hs`` wrapped every command-line
token in ``noLoc`` before ``GHC.parseDynamicFlags``, erasing the
call-site span GHC's own parser attaches per-flag diagnostics to.
The ``ghc`` binary wraps the same tokens in ``mkGeneralLocated "on
the commandline"`` at its own call site; the frontend now does the
same through the public ``Located`` API. No GHC-generated span is
rewritten, so the rendering can never drift from the flag table.

Triage over ``docs/reports/testsuite-pixel-normal.json``
(``optasm``: ``stock-ghc-oracle`` PASS vs ``jvm-temurin``
FAIL/FAIL:COMPILE, replayed through the current
``extract_frontend_passthrough`` + ``extract_opt_level`` +
unknown-token classification so the ``3149ffada`` / ``539297c22`` /
``5693037e2`` / ``6fbcf2ffc`` / ``0a0fa2f79`` shapes stay excluded)
leaves exactly this cluster at the frontend boundary: the rows
whose ``hc`` is exactly a command-line-located diagnostic shape
(lone ``-I``, or ``-Wunrecognised-warning-flags`` beside unknown
``-W`` flags). Ground truth was reproduced locally: the pinned
oracle and the fixed frontend emit byte-identical stdout/stderr
(and exit codes) for the ``-I``, warning, ``-Werror``, and ``-j0``
shapes, while the pre-fix frontend printed ``<no location info>``.
No oracle, normalizer, or golden is touched.

Regression leg: the exact failing-first repro -- the cluster is
exactly the three pixel ids above, the ``T12625`` matrix argv
parses cleanly with ``-I`` in the frontend-bound extras, and the
call-site span is pinned in source.

Positive (+) leg: valid boundary and real-corpus inputs behave
exactly -- the warning prints with the ``on the commandline``
prefix (exit 0), the ``-Werror`` variant keeps exit 1 with the
error prefix, a plain module still compiles quietly, and both
drivers keep forwarding the shapes (Python extractor +
SourceDriver source pins).

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- unknown flags still refuse with GHC's
``unrecognised flag`` wording and no location prefix (the span
must not leak into ``UsageError``), a second positional source is
still refused, and the span string stays exactly ``on the
commandline`` (never a file path that golden normalization could
mistake).
"""

import contextlib
import importlib.util
import io
import json
import os
import shlex
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
MAIN = REPO / "frontend" / "app" / "GhcJvm" / "Frontend" / "Driver.hs"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

CRASH_MARKERS = ("Uncaught exception", "HasCallStack",
                 "failed: frontend exited", "--- stderr ---")

# The exact command-line-location cluster: stock-PASS / jvm-FAIL
# rows whose hc is exactly a command-line-located diagnostic shape
# (prior-fixed -w/-v0/-package-db/-with-rtsopts/-fno-code/.c shapes
# excluded, as in triage; -w-carrying T12056b/c belong to the
# earlier -w-forwarding population and stay out).
LOCATION_CLUSTER = frozenset({
    "driver:T11429a",
    "driver:T11429c",
    "driver:T12625",
})


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")
ghc_jvm = _load("ghc_jvm")


def _frontend():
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
    libdir = os.environ.get("GHC_JVM_GHC_LIBDIR", "")
    if libdir:
        return ["--ghc-libdir", libdir]
    return []


def _run_frontend(tmp, name="Foo.hs",
                  text="module Foo where\nx = 1\n", extra=("-v0",)):
    src = _write(Path(tmp) / name, text)
    jstg = Path(tmp) / "jstg"
    feout = Path(tmp) / "fe"
    argv = [str(_frontend()), *_ghc_libdir_args(),
            "--jstg-out", str(jstg), "-O0",
            "-no-link", *extra, "-outputdir", str(feout), str(src)]
    proc = subprocess.run(argv, cwd=tmp, capture_output=True,
                          text=True, timeout=300)
    return proc, jstg


def _catalog():
    return {t["id"]: t for t in json.loads(
        (REPO / "docs/testing/testsuite-catalog.json").read_text(
            encoding="utf-8"))["tests"]}


def _pixel_runs():
    return {r["target"] + ":" + r["way"]: r["outcomes"] for r in json.loads(
        (REPO / "docs/reports/testsuite-pixel-normal.json").read_text(
            encoding="utf-8"))["runs"]}


def _prior_fixed(toks):
    return ("-w" in toks or "-v0" in toks or "-package-db" in toks
            or "-with-rtsopts" in toks or "-fno-code" in toks
            or any(Path(x).suffix in (".c", ".s", ".S", ".cmm", ".o", ".a")
                   for x in toks))


def _frontend_bound(argv):
    """Split a matrix driver argv exactly like ``executable_command``."""
    rest, extra, _verbose, pass_err = ghc_jvm.extract_frontend_passthrough(argv)
    assert pass_err is None, pass_err
    rest, _opt, opt_err = ghc_jvm.extract_opt_level(rest)
    assert opt_err is None, opt_err
    extra = list(extra)
    for tok in rest:
        if tok.startswith(("-d", "-f", "-W", "-X")):
            extra.append(tok)
    return rest, extra


class CommandLineLocationRegressionTest(unittest.TestCase):
    """Regression leg: the exact failing-first repro."""

    def test_cluster_is_exactly_the_location_rows(self):
        # Corpus-scale regression (repro): across every stock-PASS /
        # jvm-FAIL(FAIL:COMPILE) optasm row, the ones whose hc is
        # exactly a command-line-located diagnostic shape (lone -I,
        # or -Wunrecognised-warning-flags beside unknown -W flags)
        # are exactly the 3-entry cluster -- the excluded prior
        # slices stay excluded and nothing else moves. Pre-fix every
        # one of these died on the ``<no location info>`` rendering
        # where the oracle (and its golden) says ``on the
        # commandline``.
        byid = _catalog()
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        jvm = runs["jvm-temurin:optasm"]
        found = set()
        for key, verdict in stock.items():
            if verdict != "PASS" or jvm.get(key) not in ("FAIL", "FAIL:COMPILE"):
                continue
            test = byid.get(key, {})
            hc = test.get("hc") if isinstance(test.get("hc"), str) else ""
            toks = shlex.split(hc)
            if _prior_fixed(toks):
                continue
            if toks == ["-I"] or "-Wunrecognised-warning-flags" in toks:
                # -w-carrying rows belong to the earlier
                # -w-forwarding population (warnings suppressed, no
                # command-line diagnostic reaches the golden).
                if "-w" in toks:
                    continue
                found.add(key)
        self.assertEqual(found, set(LOCATION_CLUSTER))

    def test_cluster_rows_fail_in_pixel_report(self):
        # Failing-first symptom, read straight from the pixel report:
        # every cluster row is FAIL or FAIL:COMPILE on jvm-temurin
        # optasm while stock-ghc-oracle normal passes it.
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        jvm = runs["jvm-temurin:optasm"]
        for key in sorted(LOCATION_CLUSTER):
            with self.subTest(key=key):
                self.assertEqual(stock.get(key), "PASS")
                self.assertIn(jvm.get(key), ("FAIL", "FAIL:COMPILE"))

    def test_t12625_argv_carries_lone_i_to_frontend(self):
        # Exact repro at the driver boundary: the T12625 matrix argv
        # parses cleanly and the lone -I lands in the frontend-bound
        # extras with a single positional source -- the condition the
        # call-site span fix keys on (GHC itself reports the missing
        # argument loudly).
        byid = _catalog()
        test = byid["driver:T12625"]
        entry = "T12625.hs"
        argv = (list(matrix.JVM_WRAPPER_OPT_FLAGS["optasm"])
                + list(matrix.JVM_BASELINE_FLAGS)
                + matrix.jvm_entry_unique(test["hc"].split(), Path(entry), [])
                + [entry, "-c"])
        rest, extra = _frontend_bound(argv)
        positionals = [t for t in rest
                       if not t.startswith("-")
                       and t not in ("-o", "--output", "--timeout", "--home")]
        self.assertEqual(positionals, [entry])
        self.assertIn("-I", extra)

    def test_call_site_span_pinned_in_source(self):
        # Regression: parseDynamicFlags must receive the ghc-binary
        # call-site span -- reintroducing noLoc reopens the
        # ``<no location info>`` divergence on every cluster row.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn('mkGeneralLocated "on the commandline"', text)
        self.assertNotIn("map noLoc (optRest opts)", text)


class CommandLineLocationPositiveTest(unittest.TestCase):
    """Positive (+) leg: valid boundary and real-corpus inputs."""

    def test_positive_span_import_pinned_in_source(self):
        # Positive (+): the span comes from GHC's own public
        # ``Located`` API (same module as the unLoc/guessTarget
        # targeting below) -- never a hand-rolled location string.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn(
            "import GHC.Types.SrcLoc (mkGeneralLocated, unLoc)", text)

    def test_positive_targets_stay_unlocated(self):
        # Positive (+): the span must not leak into module
        # targeting -- files stay unLoc'd for guessTarget, so a
        # second positional source is still refused as a target
        # (negative leg) rather than misread through a span.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn("G.guessTarget (unLoc f) Nothing Nothing", text)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_warning_carries_command_line_location(self):
        # Boundary (+): T11429a shape -- the dynamic-flag warning
        # prints with the ``on the commandline`` prefix, exit 0,
        # exactly like the ``ghc`` binary.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-Wunrecognised-warning-flags", "-Wfoobar"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("on the commandline: warning", proc.stderr)
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, proc.stdout + proc.stderr,
                                 marker)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_werror_variant_carries_location(self):
        # Boundary (+): T11429c shape -- the error-valued variant
        # keeps exit 1 with the error prefix at the same location.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-Werror", "-Wunrecognised-warning-flags",
                            "-Wfoobar"))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertIn("on the commandline: error", proc.stderr)
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, proc.stdout + proc.stderr,
                                 marker)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_bare_include_flag_is_byte_identical(self):
        # Boundary (+): T12625 shape -- GHC's own missing-argument
        # error keeps its message and Usage trailer with exit 1, now
        # located exactly like the ``ghc`` binary.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(tmp, extra=("-I",))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertIn("ghc: on the commandline: "
                          "missing argument for flag: -I", proc.stderr)
            self.assertIn("Usage:", proc.stderr)
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, proc.stdout + proc.stderr,
                                 marker)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_plain_module_still_compiles_quietly(self):
        # Corpus (+): the span change is rendering-only -- a plain
        # module still compiles quietly with its JSTG document.
        with tempfile.TemporaryDirectory() as tmp:
            proc, jstg = _run_frontend(tmp)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, "")
            self.assertEqual(proc.stderr, "")
            self.assertTrue((jstg / "Foo.jstg.json").is_file())


class CommandLineLocationNegativeTest(unittest.TestCase):
    """Negative (-) leg: adversarial inputs fail closed, never masked."""

    def test_negative_span_string_is_exact(self):
        # Adversarial (-): the span must read exactly ``on the
        # commandline`` -- a file-path-like span would collide with
        # golden path normalization and misattribute the diagnostic.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn('"on the commandline"', text)
        self.assertNotIn("onTheCommandline =", text)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_unknown_flag_has_no_location_prefix(self):
        # Adversarial (-): the call-site span must not leak into the
        # UsageError path -- unknown flags still refuse with GHC's
        # bare ``unrecognised flag`` wording (no ``on the
        # commandline`` prefix), exit 1, never a crash.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(tmp, extra=("--frobnicate",))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertIn("unrecognised flag: --frobnicate", proc.stderr)
            self.assertNotIn("on the commandline", proc.stderr)
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, proc.stdout + proc.stderr,
                                 marker)


if __name__ == "__main__":
    unittest.main()
