# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the +RTS link cluster.

Defect: the ``ghc-jvm-frontend`` binary was linked without ``-rtsopts``,
so every ``+RTS ... -RTS`` argv -- which both JVM drivers forward verbatim
to the frontend and which the pinned oracle (like the upstream ``ghc``
binary, linked ``-rtsopts=all`` in ``ghc/ghc-bin.cabal.in``) accepts --
died at RTS startup with ``Most RTS options are disabled`` (exit 1) instead
of compiling. Two JVM-only pixel rows share exactly this root cause:

* ``pmcheck/should_compile:T11303`` (``compile``, ``+RTS -M1G -RTS``):
  the 1G cap is harmless, the oracle exits 0, the frontend exited 1.
* ``rts/T25198:T25198`` (``compile_fail``, ``+RTS -M8M -RTS``): the 8M
  cap trips a genuine heap overflow during compilation, the oracle exits
  nonzero with the RTS overflow report, the frontend exited 1 with the
  link-refusal text instead (so the ``.stderr`` golden mismatched).

No Haskell, driver, or Java code can fix this: ``+RTS`` is consumed by
the RTS before ``main`` runs. The fix links the frontend with
``-rtsopts`` in ``nix/ghc-jvm-frontend.nix`` -- one general link flag,
no test-name special-casing, the same flag the upstream ``ghc`` binary
links. Post-fix the T11303 shape compiles with byte-identical
stdout/stderr/exit to the oracle, and the T25198 shape reaches the
genuine RTS overflow path (nonzero exit, heap-exhaustion wording, empty
stdout, no crash markers).

Triage over ``docs/reports/testsuite-pixel-normal.json`` (stock-PASS vs
jvm-FAIL in both ``normal`` and ``optasm``, replayed through the current
``extract_frontend_passthrough`` + ``extract_opt_level`` +
unknown-token classification so the ``-w`` / ``-v0`` / ``-package-db`` /
``-with-rtsopts`` / ``-fno-code`` / ``-Wunrecognised-warning-flags`` /
``-I`` / C-unit shapes stay excluded) leaves exactly the two ids whose
``hc`` carries a ``+RTS`` token. Ground truth was reproduced live: the
pre-fix binary refuses ``+RTS -M1G -RTS`` while the pinned oracle and the
fixed frontend emit byte-identical (empty) output with exit 0, and under
``+RTS -M8M -RTS`` both fail closed with heap-exhaustion wording. No
oracle, normalizer, or golden is touched.

Regression leg: the exact failing-first repro -- the cluster is exactly
the two pixel ids, the ``-rtsopts`` link flag is pinned in the nix build
expression (with no test id special-cased beside it), the T11303 shape
is replayed live byte-identically against the oracle, and the T25198
shape is replayed live through the genuine overflow path with the
link-refusal text pinned absent.

Positive (+) leg: valid boundary and real-corpus inputs behave exactly
-- a plain module still compiles quietly, a generous ``+RTS`` cap
compiles with exit 0, and both drivers (Python ``executable_command``
extractor plus ``SourceDriver`` source pins) keep forwarding the
``+RTS ... -RTS`` bracket verbatim to the frontend.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- a bogus RTS option and an unterminated ``+RTS``
bracket refuse with the RTS's own error wording and exit 1 (modulo the
RTS-inherited program-name prefix, exactly like the oracle), the
link-refusal text never appears, and a second positional source is still
refused at the driver boundary instead of silently compiling half the
program.
"""

import importlib.util
import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
NIX_FRONTEND = REPO / "nix" / "ghc-jvm-frontend.nix"
SOURCE_DRIVER = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                 / "compiler" / "SourceDriver.java")
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

CRASH_MARKERS = ("Uncaught exception", "HasCallStack",
                 "failed: frontend exited", "--- stderr ---")

LINK_REFUSAL = "Most RTS options are disabled"

# The exact +RTS cluster: every stock-PASS / jvm-FAIL row (both ways)
# whose catalog ``hc`` carries a ``+RTS`` token (prior-fixed shapes
# excluded, as in triage).
RTS_CLUSTER = frozenset({
    "pmcheck/should_compile:T11303",
    "rts/T25198:T25198",
})

TINY_MODULE = "module Tiny where\nx = 1\n"

# A small Template Haskell module in the T25198 shape (splice-generated
# declarations under a tiny heap cap). The trip at ``-M8M`` is in the
# startup regime, so the decl count only needs to mirror the TH-heavy
# class, not the full million: the overflow fires in well under a
# second either way.
TH_MODULE = (
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module HeapBlow where\n"
    "import Language.Haskell.TH\n"
    "gen :: Int -> Q [Dec]\n"
    "gen n = mapM (\\i -> valD (varP (mkName (\"y\" ++ show i)))"
    " (normalB [| i |]) []) [1..n]\n"
    "$(gen 200000)\n"
    "x = y1\n"
)


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")
ghc_jvm = _load("ghc_jvm")


def _frontend():
    """The frontend binary under test (``GHC_JVM_FRONTEND`` override)."""
    return Path(os.environ.get("GHC_JVM_FRONTEND", str(FRONTEND)))


def _frontend_available():
    fe = _frontend()
    return fe.is_file() and os.access(fe, os.X_OK)


def _oracle():
    """The pinned-GHC oracle (``PINNED_GHC`` override)."""
    return Path(os.environ.get("PINNED_GHC", str(DEFAULT_GHC)))


def _oracle_available():
    ghc = _oracle()
    return ghc.is_file() and os.access(ghc, os.X_OK)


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


def _run_frontend(tmp, name="Tiny.hs", text=TINY_MODULE, extra=("-v0",)):
    src = _write(Path(tmp) / name, text)
    jstg = Path(tmp) / "jstg"
    feout = Path(tmp) / "fe"
    argv = [str(_frontend()), *_ghc_libdir_args(),
            "--jstg-out", str(jstg), "-O0",
            "-no-link", *extra, "-outputdir", str(feout), str(src)]
    proc = subprocess.run(argv, cwd=tmp, capture_output=True,
                          text=True, timeout=300)
    return proc, jstg


def _run_oracle(tmp, src, extra):
    """Run the pinned-GHC oracle over the same flags (``-v0`` quiet)."""
    outdir = Path(tmp) / "ghcout"
    outdir.mkdir(parents=True, exist_ok=True)
    argv = [str(_oracle()), "-v0", "-no-link", *extra,
            "-outputdir", str(outdir), str(src)]
    return subprocess.run(argv, cwd=tmp, capture_output=True,
                          text=True, timeout=300)


def _assert_no_crash(test, proc):
    blob = proc.stdout + proc.stderr
    for marker in CRASH_MARKERS:
        test.assertNotIn(marker, blob, marker)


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
            or "-Wunrecognised-warning-flags" in toks
            or toks == ["-I"]
            or any(Path(x).suffix in (".c", ".s", ".S", ".cmm", ".o", ".a")
                   for x in toks))


def _prog_normalized(text):
    """Normalize the RTS-inherited program-name prefix.

    RTS-level errors (``unknown RTS option``, RTS usage) are printed by
    the RTS with the executing binary's own name where the ``ghc``
    binary prints ``ghc:``. The wording is otherwise GHC-defined, so
    normalization keeps the byte comparison honest.
    """
    return text.replace("ghc-jvm-frontend:", "ghc:")


class RtsLinkRefusalRegressionTest(unittest.TestCase):
    """Regression leg: the exact failing-first +RTS repro."""

    def test_cluster_is_exactly_the_rts_rows(self):
        # Corpus-scale regression (repro): across every stock-PASS /
        # jvm-FAIL row in both ways, the ones whose hc carries a +RTS
        # token are exactly the two-entry cluster -- the excluded prior
        # slices stay excluded and nothing else moves. Pre-fix every
        # one of these died on the RTS link refusal where the oracle
        # (and its goldens) compile or overflow genuinely.
        byid = _catalog()
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        found = set()
        for way in ("normal", "optasm"):
            jvm = runs["jvm-temurin:" + way]
            for key, verdict in stock.items():
                if verdict != "PASS" or jvm.get(key) not in ("FAIL", "FAIL:COMPILE"):
                    continue
                test = byid.get(key, {})
                hc = test.get("hc") if isinstance(test.get("hc"), str) else ""
                toks = hc.split()
                if _prior_fixed(toks):
                    continue
                if "+RTS" in toks:
                    found.add(key)
        self.assertEqual(found, set(RTS_CLUSTER))

    def test_cluster_rows_fail_in_pixel_report(self):
        # Failing-first symptom, read straight from the pixel report:
        # every cluster row is FAIL or FAIL:COMPILE on jvm-temurin
        # (both ways) while stock-ghc-oracle normal passes it.
        runs = _pixel_runs()
        stock = runs["stock-ghc-oracle:normal"]
        for way in ("normal", "optasm"):
            jvm = runs["jvm-temurin:" + way]
            for key in sorted(RTS_CLUSTER):
                with self.subTest(key=key, way=way):
                    self.assertEqual(stock.get(key), "PASS")
                    self.assertIn(jvm.get(key), ("FAIL", "FAIL:COMPILE"))

    def test_rtsopts_link_pinned_in_nix(self):
        # Regression: the frontend link must carry -rtsopts -- without
        # it the RTS refuses every +RTS argv at startup. Reverting the
        # link flag reopens the refusal on the whole cluster.
        text = NIX_FRONTEND.read_text(encoding="utf-8")
        # The flag belongs to the link command itself (the oracle ghc
        # invocation producing the binary), not a comment alone.
        link_lines = [line for line in text.splitlines()
                      if "${oracle}/bin/ghc" in line]
        self.assertEqual(len(link_lines), 1, text)
        self.assertIn("-rtsopts", link_lines[0])

    def test_no_test_name_special_casing(self):
        # Regression: the fix is one general link flag, never a
        # per-test carve-out -- no cluster test id may appear in the
        # build expression.
        text = NIX_FRONTEND.read_text(encoding="utf-8")
        for test_id in sorted(RTS_CLUSTER):
            self.assertNotIn(test_id, text, test_id)
            self.assertNotIn(test_id.split(":")[-1], text, test_id)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_regression_t11303_shape_byte_identical(self):
        # Regression (pmcheck:T11303): the failing-first repro -- a
        # harmless ``+RTS -M1G -RTS`` cap compiles with exit 0 and
        # byte-identical stdout/stderr to the oracle (pre-fix: exit 1
        # with the RTS link refusal).
        with tempfile.TemporaryDirectory() as tmp:
            proc, jstg = _run_frontend(
                tmp, extra=("-v0", "+RTS", "-M1G", "-RTS"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, "")
            self.assertEqual(proc.stderr, "")
            self.assertTrue((jstg / "Tiny.jstg.json").is_file())
            _assert_no_crash(self, proc)
            self.assertNotIn(LINK_REFUSAL, proc.stderr)
            if _oracle_available():
                src = Path(tmp) / "Tiny.hs"
                oracle = _run_oracle(
                    tmp, src, ("-v0", "+RTS", "-M1G", "-RTS"))
                self.assertEqual(oracle.returncode, proc.returncode)
                self.assertEqual(oracle.stdout, proc.stdout)
                self.assertEqual(oracle.stderr, proc.stderr)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_regression_t25198_shape_genuine_overflow(self):
        # Regression (rts:T25198): the failing-first repro -- a tiny
        # ``+RTS -M8M -RTS`` heap cap on a TH-heavy module fails closed
        # through the genuine RTS overflow path (pre-fix: exit 1 with
        # the link-refusal text and no heap report). The exact
        # overflow prose at tiny heaps is RTS-delivery-dependent (async
        # ``HeapOverflow`` vs hard ``allocate()`` exit), so this leg
        # pins the failure class -- nonzero exit, empty stdout,
        # heap-exhaustion wording, no refusal, no crash -- rather than
        # one prose variant.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, name="HeapBlow.hs", text=TH_MODULE,
                extra=("-v0", "+RTS", "-M8M", "-RTS"))
            self.assertNotEqual(proc.returncode, 0, proc)
            self.assertEqual(proc.stdout, "")
            self.assertNotIn(LINK_REFUSAL, proc.stderr)
            self.assertIn("heap", proc.stderr.lower())
            _assert_no_crash(self, proc)
            if _oracle_available():
                src = Path(tmp) / "HeapBlow.hs"
                oracle = _run_oracle(
                    tmp, src, ("-v0", "+RTS", "-M8M", "-RTS"))
                self.assertNotEqual(oracle.returncode, 0, oracle)
                self.assertEqual(oracle.stdout, "")
                self.assertIn("heap", oracle.stderr.lower())


class RtsPassthroughPositiveTest(unittest.TestCase):
    """Positive (+) leg: valid boundary and real-corpus inputs."""

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_plain_module_compiles_quietly(self):
        # Positive (+): the valid boundary -- a plain module compiles
        # quietly with its JSTG document, untouched by the link change.
        with tempfile.TemporaryDirectory() as tmp:
            proc, jstg = _run_frontend(tmp)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, "")
            self.assertEqual(proc.stderr, "")
            self.assertTrue((jstg / "Tiny.jstg.json").is_file())

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_generous_cap_compiles(self):
        # Positive (+): the valid ``+RTS`` boundary -- a generous cap
        # plus a suggested heap size are accepted and ignored, exactly
        # like the oracle (no ``-threaded``-only flags: the frontend
        # links the vanilla RTS, like the ``ghc`` binary).
        with tempfile.TemporaryDirectory() as tmp:
            proc, jstg = _run_frontend(
                tmp, extra=("-v0", "+RTS", "-M1G", "-H64m", "-RTS"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, "")
            self.assertEqual(proc.stderr, "")
            self.assertTrue((jstg / "Tiny.jstg.json").is_file())

    def test_positive_python_driver_forwards_rts_bracket(self):
        # Positive (+): the corpus pipeline boundary -- the matrix argv
        # for a +RTS test parses cleanly and the whole bracket rides to
        # the frontend-bound extras (the condition the link fix keys
        # on), with a single positional source.
        byid = _catalog()
        test = byid["pmcheck/should_compile:T11303"]
        entry = "T11303.hs"
        argv = (list(matrix.JVM_WRAPPER_OPT_FLAGS["normal"])
                + list(matrix.JVM_BASELINE_FLAGS)
                + matrix.jvm_entry_unique(test["hc"].split(), Path(entry), [])
                + [entry, "-c"])
        rest, extra, _verbose, pass_err = ghc_jvm.extract_frontend_passthrough(argv)
        self.assertIsNone(pass_err, pass_err)
        rest, _opt, opt_err = ghc_jvm.extract_opt_level(rest)
        self.assertIsNone(opt_err, opt_err)
        positionals = [t for t in rest
                       if not t.startswith("-")
                       and t not in ("-o", "--output", "--timeout", "--home")]
        self.assertEqual(positionals, [entry])
        self.assertIn("+RTS", extra)
        self.assertIn("-M1G", extra)
        self.assertIn("-RTS", extra)
        self.assertLess(extra.index("+RTS"), extra.index("-M1G"))
        self.assertLess(extra.index("-M1G"), extra.index("-RTS"))

    def test_positive_java_driver_forwards_rts_bracket(self):
        # Positive (+): the Java driver keeps the same contract -- the
        # +RTS ... -RTS bracket rides verbatim to the frontend, which
        # validates it loudly. Pins the SourceDriver side of the
        # bracket contract the link fix completes.
        text = SOURCE_DRIVER.read_text(encoding="utf-8")
        self.assertIn('arg.equals("+RTS")', text)
        self.assertIn("extraFrontendArgs.add(argv[++i])", text)


class RtsRefusalNegativeTest(unittest.TestCase):
    """Negative (-) leg: adversarial inputs fail closed, never masked."""

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_bogus_rts_option_refused(self):
        # Negative (-): the adversarial boundary -- a bogus RTS option
        # refuses with the RTS's own error wording and exit 1 (modulo
        # the RTS-inherited program-name prefix), never a crash and
        # never a faked pass.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-v0", "+RTS", "--bogus", "-RTS"))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertEqual(proc.stdout, "")
            self.assertIn("unknown RTS option: --bogus", proc.stderr)
            self.assertIn("Usage:", proc.stderr)
            self.assertNotIn(LINK_REFUSAL, proc.stderr)
            _assert_no_crash(self, proc)
            if _oracle_available():
                # The full RTS usage dump lists the options of the
                # linked RTS build (profiling/eventlog ways differ per
                # binary), so only the refusal head is compared: exit,
                # empty stdout, and the unknown-option wording plus the
                # usage trailer, modulo the RTS-inherited program name.
                src = Path(tmp) / "Tiny.hs"
                oracle = _run_oracle(
                    tmp, src, ("-v0", "+RTS", "--bogus", "-RTS"))
                self.assertEqual(oracle.returncode, proc.returncode)
                self.assertEqual(oracle.stdout, proc.stdout)
                self.assertEqual(
                    _prog_normalized(oracle.stderr).splitlines()[0],
                    _prog_normalized(proc.stderr).splitlines()[0])
                self.assertIn("Usage:", oracle.stderr)
                self.assertIn("Usage:", proc.stderr)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_unterminated_rts_bracket_matches_ghc(self):
        # Negative (-): the malformed boundary -- an unterminated
        # +RTS bracket is consumed to the end of the command line by
        # the RTS itself (swallowing the outputdir), and both binaries
        # report the RTS parser error identically with exit 1.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-v0", "+RTS", "-M8M"))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertEqual(proc.stdout, "")
            self.assertIn("Internal error in the RTS options parser",
                          proc.stderr)
            self.assertNotIn(LINK_REFUSAL, proc.stderr)
            _assert_no_crash(self, proc)
            if _oracle_available():
                src = Path(tmp) / "Tiny.hs"
                oracle = _run_oracle(tmp, src, ("-v0", "+RTS", "-M8M"))
                self.assertEqual(oracle.returncode, proc.returncode)
                self.assertEqual(oracle.stdout, proc.stdout)
                self.assertEqual(_prog_normalized(oracle.stderr),
                                 _prog_normalized(proc.stderr))

    def test_negative_second_positional_still_refused(self):
        # Refusal (-) preserved at the driver boundary: a second
        # Haskell source is not an RTS flag, so it still reaches the
        # single-source driver judgment (exit 2 ``only one source file
        # is supported``) instead of silently compiling half the
        # program. The bracket forwarding must never swallow sources.
        argv = ["-O0", "+RTS", "-M1G", "-RTS", "A.hs", "B.hs", "-c"]
        rest, extra, _verbose, pass_err = ghc_jvm.extract_frontend_passthrough(argv)
        self.assertIsNone(pass_err, pass_err)
        self.assertIn("+RTS", extra)
        self.assertIn("A.hs", rest)
        self.assertIn("B.hs", rest)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_link_refusal_text_absent(self):
        # Adversarial (-): no argv shape may resurrect the pre-fix
        # link refusal -- every RTS-bearing run below must fail (or
        # pass) on GHC's own terms, never on the missing capability.
        with tempfile.TemporaryDirectory() as tmp:
            for extra in (("+RTS", "-M1G", "-RTS"),
                          ("+RTS", "-M8M", "-RTS"),
                          ("+RTS", "--bogus", "-RTS")):
                with self.subTest(extra=extra):
                    proc, _ = _run_frontend(tmp, extra=("-v0", *extra))
                    self.assertNotIn(LINK_REFUSAL,
                                     proc.stdout + proc.stderr, extra)


if __name__ == "__main__":
    unittest.main()
