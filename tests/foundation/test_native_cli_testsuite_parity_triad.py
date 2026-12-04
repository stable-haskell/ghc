#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: native CLI testsuite flag and ``-c``/``--make`` parity.

Three harness/CLI blockers invalidated almost all upstream testsuite
verdicts on the ``temurin-jar`` lane:

* ``bin/jvm-unknown-java25-ghc`` (``native-hs/native-cli/JarMain.hs``)
  rejected valid upstream flags (``-c``, ``--make``, ``-fno-dump-with-ways``,
  ``-Werror=compat``, ``-Wall``, ``-X...``, ``-package template-haskell``,
  multi-source ``-no-hs-main`` lanes, ...) with
  ``unknown or incomplete flag``, failing ~7,300 tests before any
  compilation;
* ``scripts/run_upstream_runtests.py`` overwrote the 10,505-test
  ``junit.xml`` with the 560B harness-error fallback because upstream
  ``junit.py`` serializes raw compiler ANSI/control bytes
  (``T20263`` bidi/binary stderr) that ``ET.fromstring`` rejects;
* the native CLI broke every ``should_compile`` golden at once:
  upstream ``simple_build`` merges compiler stdout+stderr into
  ``comp.stderr`` (``stderr=subprocess.STDOUT``), but the CLI
  announced ``Compiling <File>.hs`` per source on stdout even for
  clean ``-c`` (``ghc -c`` is silent) and printed ``Java alias
  resolves to ...`` plus ``boot archive reuse declined ...`` to
  stderr unconditionally (``GADT1.hs``: ``+Compiling GADT1.hs`` on
  the empty-``/dev/null`` golden, job-0052).

This triad pins the repair end to end:

* regression: the exact failing-first reproducers -- the adapter's
  forwarded flag families must clear the CLI parser (no
  ``unknown or incomplete flag`` on the way to install discovery),
  control-character ``junit.xml`` must keep its verdicts instead
  of collapsing to the one-error fallback, and a clean ``-c``
  (``GADT1.hs``) plus a clean link must each emit zero bytes on
  stderr (``-v3`` stays the only debug-chatter lane);
* positive (+): valid boundary corpus -- every adapter-forwarded
  family is accepted and forwarded, ``-c`` compiles fixtures to
  ``.hi``/``.o`` (exit 0), ``--make -o`` links a JAR (exit 0),
  explicit ``-v1``/``-v3`` verbosity still compiles ``-c`` cleanly,
  ``--print-libdir``/``--info``/``--numeric-version`` adapter
  contracts stay green, and sanitized JUnit keeps tab/LF/CR plus
  legal ``\\x85`` while dropping only illegal code points;
* negative (-): corrupt, adversarial, and misrouted inputs fail
  closed -- genuinely bogus flags (``-O3``, ``-Wfoo``, ``-Xss``,
  ``-v2``, bare ``-i``, ``-package foo``, ``-ignore-dot-ghci``,
  ...) still
  refuse with exit 2, missing sources refuse, truncated/empty/
  structurally-invalid JUnit still falls back with a nonzero exit,
  and undecodable bytes are never rewritten.
"""

from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path
from types import SimpleNamespace

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter

_runner_module = None


def _load_runner():
    global _runner_module
    if _runner_module is None:
        import run_upstream_runtests as mod
        _runner_module = mod
    return _runner_module


def _cli_binary() -> Path | None:
    """The built native CLI, or None when it was never built."""
    override = os.environ.get("NATIVE_JAR_BIN")
    if override:
        candidate = Path(override)
        if candidate.is_file() and os.access(candidate, os.X_OK):
            return candidate
        return None
    candidate = (ROOT / ".build" / "native-cli" / "bin"
                 / "jvm-unknown-java25-ghc-native")
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    return None


def _install_home() -> Path | None:
    """An installed prefix with a working frontend, or None."""
    raw = os.environ.get("GHC_JVM_HOME")
    if not raw:
        return None
    home = Path(raw)
    frontend = home / "libexec" / "ghc-jvm" / "frontend" / "bin" / "ghc-jvm-frontend"
    if frontend.is_file() and os.access(frontend, os.X_OK):
        return home
    return None


# Every flag family ``compile_arguments`` forwards (mirrors the exact
# adapter tables, so the demand side of the parity contract stays
# pinned even as the CLI evolves).
DEMANDED_SINGLETONS = (
    "-O", "-O0", "-O1", "-O2", "-v0", "-v1",
    "-cpp", "-haddock", "-no-hs-main", "-rtsopts", "-w",
    "-fno-code", "-fwrite-ide-info", "-fvalidate-ide-info", "-ddump-hie",
    "-dcore-lint", "-dstg-lint", "-dcmm-lint", "-dlinear-core-lint", "-dlint",
    "-fwrite-interface",
    "-fcheck-prim-bounds", "-funoptimized-core-for-interpreter", "-fobject-code",
    "-dno-debug-output",
    "-W", "-Wall", "-Werror", "-Werror=compat",
)
DEMANDED_GRAMMAR = (
    "-XScopedTypeVariables", "-XNoImplicitPrelude",
    "-Wunused-imports", "-Wno-unused-imports",
    "-Wcpp-undef", "-Wno-tabs",
    "-fwarn-unused-imports", "-fno-warn-tabs",
    "-fno-dump-with-ways",
    "-fdiagnostics-color=never", "-fno-diagnostics-show-caret",
    "-fprint-error-index-links=never", "-fshow-warning-groups",
    "-fhide-source-paths",
    "-dno-typeable-binds", "-dsuppress-uniques", "-ddump-simpl",
    "-ddump-types", "-ddump-deriv",
    "-fdefer-type-errors", "-fprint-explicit-kinds",
    "-iT17045", "-isub",
    "-with-rtsopts=-T",
)


def _adapter_forwarded(extra: list[str], sources: list[str],
                       output: str | None = "t-out") -> list[str]:
    """Run the adapter over one synthetic upstream invocation."""
    argv: list[str] = []
    if "-c" in extra:
        argv.append("-c")
    if "--make" in extra:
        argv.append("--make")
    argv.extend(a for a in extra if a not in ("-c", "--make"))
    if output is not None:
        argv.extend(["-o", output])
    argv.extend(sources)
    return adapter.compile_arguments(argv)


def _write_fixture(directory: Path, name: str, text: str) -> Path:
    path = directory / name
    path.write_text(text, encoding="utf-8")
    return path


HELLO_MAIN = "module Main where\nmain :: IO ()\nmain = putStrLn \"hi\"\n"
HELLO_LIB = "module Hello where\nhello :: String\nhello = \"hi\"\n"
BROKEN_LIB = ("module Broken where\nbroken :: Int\nbroken = \"not an int\"\n")
GADT1_LIB = ("{-# LANGUAGE GADTs #-}\nmodule GADT1 where\n"
             "data T a where\n  MkT :: T Int\n")


class AdapterDemandRegressionTest(unittest.TestCase):
    """Regression: the exact adapter flag set the CLI used to refuse.

    Every family below rode ``compile_arguments`` straight into
    ``os.execve(bin/jvm-unknown-java25-ghc, forwarded, ...)`` while the
    CLI answered ``unknown or incomplete flag``.  These tests pin the
    demand side: the adapter MUST keep forwarding each family verbatim
    (a failure here is an adapter regression, not a CLI one).
    """

    def test_regression_every_singleton_family_still_forwarded(self):
        forwarded = _adapter_forwarded(list(DEMANDED_SINGLETONS), ["T1.hs"])
        for flag in DEMANDED_SINGLETONS:
            with self.subTest(flag=flag):
                self.assertIn(flag, forwarded)

    def test_regression_every_grammar_family_still_forwarded(self):
        forwarded = _adapter_forwarded(list(DEMANDED_GRAMMAR), ["T1.hs"])
        for flag in DEMANDED_GRAMMAR:
            with self.subTest(flag=flag):
                self.assertIn(flag, forwarded)

    def test_regression_value_pairs_still_forwarded(self):
        forwarded = _adapter_forwarded(
            ["-package", "template-haskell", "-unit", "main",
             "-main-is", "Main.main", "-with-rtsopts", "-T",
             "-haddock", "-cpp"],
            ["T1.hs"])
        for token in ("-package", "template-haskell", "-unit", "main",
                      "-main-is", "Main.main", "-with-rtsopts", "-T"):
            with self.subTest(token=token):
                self.assertIn(token, forwarded)

    def test_regression_compile_only_and_make_profiles(self):
        # should_compile (-c, no -o required) and multimod no-link
        # (--make, no -o) lanes must keep working at the demand side.
        only_c = adapter.compile_arguments(["-c", "A.hs", "-fno-dump-with-ways"])
        self.assertIn("-c", only_c)
        self.assertIn("A.hs", only_c)
        multi_c = adapter.compile_arguments(["-c", "A.hs", "B.hs"])
        self.assertEqual(multi_c.count("-c"), 1)
        self.assertIn("A.hs", multi_c)
        self.assertIn("B.hs", multi_c)
        make_no_link = adapter.compile_arguments(["--make", "-iT17045", "Test"])
        self.assertIn("-iT17045", make_no_link)
        self.assertIn("Test", make_no_link)


class AdapterNegativeTest(unittest.TestCase):
    """Negative (-): the adapter's fail-closed surface is unchanged.

    This slice touches no adapter code; these pins prove it.  Every
    refusal below must stay an ``AdapterError`` (exit 2 at ``main``),
    never a silent drop or a forward.
    """

    def test_negative_bogus_flags_still_refused(self):
        for argv in (["-O3", "T1.hs", "-o", "o"], ["-Wfoo", "T1.hs", "-o", "o"],
                     ["-Wbar", "T1.hs", "-o", "o"], ["-Xss", "T1.hs", "-o", "o"],
                     ["-funknown-toggle", "T1.hs", "-o", "o"],
                     ["-dunknown-flag", "T1.hs", "-o", "o"],
                     ["-package", "foo", "T1.hs", "-o", "o"],
                     ["-package-db", "db", "T1.hs", "-o", "o"],
                     ["-ignore-dot-ghci", "T1.hs", "-o", "o"],
                     ["-M", "T1.hs", "-o", "o"],
                     ["--backpack", "T1.hs", "-o", "o"],
                     ["T1.hs", "-o", "o", "-Werror=x-dangerous"],
                     ["T1.hs", "-o", "o", "-dppr-cols=200"],
                     ["T1.hs", "-i"], ["-v2", "T1.hs", "-o", "o"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))

    def test_negative_missing_source_and_bad_output_refused(self):
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["-c"])
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["--make"])
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["-o", "o"])
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["T1.hs"])  # link needs -o
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["--make", "--make", "T1.hs"])


def _run_cli(binary: Path, args: list[str], cwd: Path,
             extra_env: dict | None = None) -> subprocess.CompletedProcess:
    env = {"PATH": "/usr/bin:/bin", "HOME": str(cwd)}
    if extra_env:
        env.update(extra_env)
    return subprocess.run([str(binary), *args], cwd=cwd, capture_output=True,
                          text=True, timeout=120, env=env)


@unittest.skipUnless(_cli_binary() is not None, "needs the built native CLI")
class CliParseRegressionTest(unittest.TestCase):
    """Regression: the CLI accepts the adapter's forwarded flag set.

    Failing-first shape: pre-fix every argv below died with
    ``unknown or incomplete flag`` (exit 2) before any install
    discovery.  Post-fix each argv clears the parser -- without an
    install the run proceeds to install discovery, which refuses with
    ``install undiscoverable`` (still exit 2, but a *different*,
    post-parse refusal).  The tests assert the parse-level refusal is
    gone, never that an install exists.
    """

    @classmethod
    def setUpClass(cls):
        cls.binary = _cli_binary()
        assert cls.binary is not None

    def _parse_cleared(self, args: list[str], source: str = "T1.hs") -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, source, HELLO_LIB)
            proc = _run_cli(self.binary, [*args, source], work)
            self.assertEqual(proc.returncode, 2, proc.stderr)
            self.assertNotIn("unknown or incomplete flag", proc.stderr)
            self.assertNotIn("unsupported source/input", proc.stderr)
            self.assertIn("install undiscoverable", proc.stderr)

    def test_regression_compile_only_flag_family(self):
        self._parse_cleared(["-c", "-fno-dump-with-ways", "-Wall",
                             "-Werror=compat", "-dno-debug-output",
                             "-fdiagnostics-color=never",
                             "-fno-diagnostics-show-caret"])

    def test_regression_make_and_multisource_family(self):
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, "A.hs", HELLO_LIB)
            _write_fixture(work, "B.hs", HELLO_LIB)
            # Plain multi-file (the stripped --make shape: several
            # sources without --make/-c) rides the same whole-source
            # load: with -o it links, without -o it compiles without
            # linking (see the cc-flags triad).
            cases = [["--make", "-O0", "-o", "prog", "A.hs"],
                     ["--make", "-O0", "-o", "prog", "A.hs", "B.hs"],
                     ["-c", "A.hs", "B.hs"],
                     ["-c", "-fno-dump-with-ways", "A.hs"],
                     ["-O0", "-o", "prog", "A.hs", "B.hs"],
                     ["-O0", "A.hs", "B.hs"]]
            for args in cases:
                with self.subTest(args=args):
                    proc = _run_cli(self.binary, args, work)
                    self.assertEqual(proc.returncode, 2, proc.stderr)
                    self.assertNotIn("unknown or incomplete flag", proc.stderr)
                    self.assertIn("install undiscoverable", proc.stderr)

    def test_regression_language_and_warning_families(self):
        self._parse_cleared(["-c", "-XScopedTypeVariables", "-XNoImplicitPrelude",
                             "-Wunused-imports", "-Wno-unused-imports",
                             "-Wcpp-undef", "-fwarn-unused-imports",
                             "-fno-warn-tabs", "-W", "-Wall", "-Werror"])

    def test_regression_dump_and_render_families(self):
        self._parse_cleared(["-c", "-dsuppress-uniques", "-ddump-simpl",
                             "-ddump-types", "-ddump-deriv", "-ddump-splices",
                             "-fdefer-type-errors", "-fprint-explicit-kinds",
                             "-dcore-lint", "-dstg-lint", "-dcmm-lint",
                             "-dlinear-core-lint", "-dlint",
                             "-fhide-source-paths", "-fshow-warning-groups",
                             "-fno-diagnostics-show-caret", "-fno-code",
                             "-fwrite-ide-info", "-fvalidate-ide-info",
                             "-ddump-hie"])

    def test_regression_package_unit_entry_rts_families(self):
        self._parse_cleared(["-c", "-package", "template-haskell",
                             "-cpp", "-haddock", "-no-hs-main", "-rtsopts",
                             "-with-rtsopts", "-T",
                             "-with-rtsopts=-T"])

    def test_regression_opt_alias_and_verbosity(self):
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, "T1.hs", HELLO_LIB)
            for args in (["-c", "-O", "T1.hs"], ["-c", "-v1", "T1.hs"],
                         ["-c", "-O2", "-v1", "T1.hs"]):
                with self.subTest(args=args):
                    proc = _run_cli(self.binary, args, work)
                    self.assertEqual(proc.returncode, 2, proc.stderr)
                    self.assertNotIn("unknown or incomplete flag", proc.stderr)

    def test_regression_debug_verbosity_admitted(self):
        # Regression: -v3 (debug: GHC -v3 plus the Java-alias and
        # boot-reuse debug lines on stderr) clears the parser exactly
        # like -v1. Failing-first shape: pre-fix -v3 died with
        # "unknown or incomplete flag: -v3" before any install
        # discovery; post-fix it reaches "install undiscoverable".
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, "T1.hs", HELLO_LIB)
            for args in (["-c", "-v3", "T1.hs"],
                         ["--make", "-v3", "-o", "prog", "T1.hs"]):
                with self.subTest(args=args):
                    proc = _run_cli(self.binary, args, work)
                    self.assertEqual(proc.returncode, 2, proc.stderr)
                    self.assertNotIn("unknown or incomplete flag", proc.stderr)
                    self.assertIn("install undiscoverable", proc.stderr)

    def test_regression_include_dir_and_module_positional(self):
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            sub = work / "T17045"
            sub.mkdir()
            _write_fixture(sub, "Test.hs", HELLO_LIB)
            proc = _run_cli(self.binary, ["--make", "-iT17045", "Test"], work)
            self.assertEqual(proc.returncode, 2, proc.stderr)
            self.assertNotIn("unknown or incomplete flag", proc.stderr)
            self.assertIn("install undiscoverable", proc.stderr)

    def test_regression_outputdir_family_accepted(self):
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, "T1.hs", HELLO_LIB)
            outdir = work / "obj"
            outdir.mkdir()
            proc = _run_cli(self.binary,
                            ["-c", "T1.hs", "-odir", str(outdir),
                             "-hidir", str(outdir)], work)
            self.assertEqual(proc.returncode, 2, proc.stderr)
            self.assertNotIn("unknown or incomplete flag", proc.stderr)


@unittest.skipUnless(_cli_binary() is not None, "needs the built native CLI")
class CliParseNegativeTest(unittest.TestCase):
    """Negative (-): genuinely bogus flags still fail closed (exit 2).

    Runs without any install: every refusal below fires at parse
    time, before discovery, staging, or any child.
    """

    @classmethod
    def setUpClass(cls):
        cls.binary = _cli_binary()
        assert cls.binary is not None

    def _refused(self, args: list[str], hint: str) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, "T1.hs", HELLO_LIB)
            proc = _run_cli(self.binary, args, work)
            self.assertEqual(proc.returncode, 2, proc.stderr)
            self.assertIn(hint, proc.stderr)

    def test_negative_bogus_flags_refused(self):
        cases = [
            (["-O3", "T1.hs"], "unknown or incomplete flag: -O3"),
            (["-O", "T1.hs", "-O3"], "unknown or incomplete flag: -O3"),
            (["-v2", "T1.hs"], "unknown or incomplete flag: -v2"),
            (["-Wfoo", "T1.hs"], "unknown or incomplete flag: -Wfoo"),
            (["-Werror=x-dangerous", "T1.hs"],
             "unknown or incomplete flag: -Werror=x-dangerous"),
            (["-Xss", "T1.hs"], "unknown or incomplete flag: -Xss"),
            (["-X", "T1.hs"], "unknown or incomplete flag: -X"),
            (["-funknown-toggle", "T1.hs"],
             "unknown or incomplete flag: -funknown-toggle"),
            (["-dunknown", "T1.hs"],
             "unknown or incomplete flag: -dunknown"),
            (["-package", "foo", "T1.hs"], "unsupported -package value"),
            (["-ignore-dot-ghci", "T1.hs"], "no interpreter lane"),
            (["--ghc-arg", "T1.hs"], "unknown or incomplete flag: --ghc-arg"),
            (["-i", "T1.hs"], "unknown or incomplete flag: -i"),
            (["-c", "T1.hs", "--native-plan-pair"],
             "--native-plan-pair needs a link"),
            (["--make", "T1.hs", "Other.hs", "--native-plan-pair"],
             "--native-plan-pair needs a link"),
            (["-c", "T1.hs", "-o", "x", "T1.hs"],
             "-o names the single object file"),
        ]
        for args, hint in cases:
            with self.subTest(args=args):
                self._refused(list(args), hint)

    def test_negative_missing_source_and_value_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            proc = _run_cli(self.binary, ["-c"], work)
            self.assertEqual(proc.returncode, 2)
            self.assertIn("missing source file", proc.stderr)
            proc = _run_cli(self.binary, ["-c", "T1.hs", "-o"], work)
            self.assertEqual(proc.returncode, 2)
            self.assertIn("missing value for -o", proc.stderr)
            proc = _run_cli(self.binary,
                            ["-c", "T1.hs", "-package"], work)
            self.assertEqual(proc.returncode, 2)
            self.assertIn("missing value for -package", proc.stderr)
            # Unresolvable module names refuse post-parse (exit 2),
            # never as an unknown flag.  Without an install, install
            # discovery (which precedes resolution) fires first; with
            # an install the precise resolution refusal fires.  Both
            # prove the module positional cleared the parser.
            proc = _run_cli(self.binary, ["--make", "-iNope", "Nope"], work)
            self.assertEqual(proc.returncode, 2)
            self.assertTrue("cannot resolve module" in proc.stderr
                            or "install undiscoverable" in proc.stderr,
                            proc.stderr)
            self.assertNotIn("unknown or incomplete flag", proc.stderr)


def _needs_live(test):
    return unittest.skipUnless(
        _cli_binary() is not None and _install_home() is not None,
        "needs the built native CLI and GHC_JVM_HOME with a frontend")(test)


@_needs_live
class CliLiveCompileOnlyTest(unittest.TestCase):
    """Positive (+): live ``-c`` / ``--make`` runs against an install.

    Upstream shapes: ``should_compile`` (``-c`` with the default
    TEST_HC_OPTS line), ``should_fail`` (real GHC diagnostics on
    stderr, exit 1), and ``should_run`` (``--make -o`` links a JAR).
    """

    @classmethod
    def setUpClass(cls):
        cls.binary = _cli_binary()
        cls.home = _install_home()
        assert cls.binary is not None and cls.home is not None

    def _live(self, args: list[str], cwd: Path) -> subprocess.CompletedProcess:
        return _run_cli(self.binary, ["--home", str(self.home), *args], cwd,
                        extra_env={"GHC_JVM_HOME": str(self.home)})

    def test_positive_should_compile_c_writes_objects(self):
        # The job-0020 shape: -c with the full default flag line.
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, "T1.hs", HELLO_LIB)
            proc = self._live(["-c", "-fno-dump-with-ways", "-Wall",
                               "-Werror=compat", "-dno-debug-output",
                               "-fdiagnostics-color=never",
                               "-fno-diagnostics-show-caret", "T1.hs"], work)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue((work / "T1.hi").is_file())
            self.assertTrue((work / "T1.o").is_file())

    def test_positive_c_with_o_names_object(self):
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, "T1.hs", HELLO_LIB)
            proc = self._live(["-c", "T1.hs", "-o", "t1obj.o"], work)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue((work / "t1obj.o").is_file())

    def test_positive_c_multisource(self):
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, "A.hs",
                           "module A where\na :: String\na = \"hi\"\n")
            _write_fixture(work, "B.hs",
                           "module B where\nimport A\nb :: String\nb = a\n")
            proc = self._live(["-c", "A.hs", "B.hs",
                               "-fno-dump-with-ways"], work)
            self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_positive_should_fail_c_reports_ghc_diagnostic(self):
        # should_fail needs the REAL GHC diagnostic (a [GHC-...] code
        # on stderr) with exit 1 -- never CLI usage text. The
        # "source-to-jar refused: frontend failed: ProcExit 1"
        # wrapper is pinned by test_native_cli_frontend_checks.py
        # (exact-bytes golden), so it stays: should_fail golden
        # comparison must normalize the wrapper harness-side.
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, "Broken.hs", BROKEN_LIB)
            proc = self._live(["-c", "-fno-dump-with-ways", "Broken.hs"],
                              work)
            self.assertEqual(proc.returncode, 1, proc.stderr)
            self.assertIn("GHC-", proc.stderr)
            self.assertNotIn("unknown or incomplete flag", proc.stderr)
            self.assertNotIn("usage:", proc.stderr)

    def test_positive_should_run_make_links_jar(self):
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, "Main.hs", HELLO_MAIN)
            proc = self._live(["--make", "-O0", "-o", "hello.jar",
                               "Main.hs"], work)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue((work / "hello.jar").is_file())

    def test_regression_stderr_silent_on_clean_c(self):
        # Regression for job-0052 (temurin-jar/normal should_compile):
        # upstream simple_build merges compiler stdout+stderr into
        # comp.stderr and compares against empty, so a clean -c must
        # emit zero bytes on stderr -- no Compiling lines, no
        # Java-alias notice. Pre-fix the Java-alias line (installs
        # whose java is a symlink) and the per-source Compiling
        # announcement polluted stderr and failed the golden.
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, "GADT1.hs", GADT1_LIB)
            proc = self._live(["-c", "-fno-dump-with-ways", "-Wall",
                               "-Werror=compat", "-dno-debug-output",
                               "-fdiagnostics-color=never",
                               "-fno-diagnostics-show-caret", "GADT1.hs"],
                              work)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stderr, "")

    def test_regression_stderr_silent_on_clean_link(self):
        # Regression: the link lane's success path must also stay
        # byte-silent on stderr -- pre-fix the Java-alias notice and
        # the boot-archive-reuse-declined line printed unconditionally.
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            _write_fixture(work, "Main.hs", HELLO_MAIN)
            proc = self._live(["--make", "-O0", "-o", "hello.jar",
                               "Main.hs"], work)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stderr, "")

    def test_positive_verbose_c_still_compiles(self):
        # Positive (+): explicit verbosity keeps working -- -v1/-v3
        # re-enable the per-source Compiling announcement and still
        # compile cleanly.
        for extra in (["-v1"], ["-v3"]):
            with self.subTest(extra=extra):
                with tempfile.TemporaryDirectory() as tmp:
                    work = Path(tmp)
                    _write_fixture(work, "T1.hs", HELLO_LIB)
                    proc = self._live(["-c", *extra, "T1.hs"], work)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    self.assertTrue((work / "T1.o").is_file())


class AdapterQueryPinTest(unittest.TestCase):
    """Positive (+): ``--print-libdir`` / ``--info`` / ``--numeric-version``.

    The testsuite and cabal helpers probe these queries; the adapter's
    contracts here are unchanged by this slice (the JVM lane keeps
    refusing ``--print-libdir`` with no host package database).
    """

    def _fake_prefix(self, parent: Path) -> dict:
        import hashlib
        import json
        prefix = parent / "prefix"
        compiler = prefix / "bin" / adapter.COMPILER_NAME
        compiler.parent.mkdir(parents=True)
        compiler.write_bytes(b"\xcf\xfa\xed\xfe" + b"fake-native-compiler")
        compiler.chmod(0o755)
        frontend = (prefix / "libexec" / "ghc-jvm" / "frontend" / "bin"
                    / "ghc-jvm-frontend")
        frontend.parent.mkdir(parents=True, exist_ok=True)
        frontend_bytes = b"fake-frontend-bytes"
        frontend.write_bytes(frontend_bytes)
        index = prefix / "share" / "ghc-jvm" / "bootlib.index.json"
        index.parent.mkdir(parents=True, exist_ok=True)
        index.write_bytes(json.dumps({
            "schema": 1,
            "profile": {"ghc_version": "9.14", "jstg_abi": "jstg-2.2-draft",
                        "ghc_src": str(adapter.PINNED_SOURCE),
                        "frontend_sha256": hashlib.sha256(
                            frontend_bytes).hexdigest()},
            "docs": [{"path": "docs/Prelude.jstg.json",
                      "sha256": "a" * 64}],
        }).encode())
        jdk = parent / "jdk25"
        (jdk / "bin").mkdir(parents=True)
        java = jdk / "bin" / "java"
        java.write_bytes(b"#!/bin/sh\nexit 0\n")
        java.chmod(0o755)
        (jdk / "release").write_text(
            'JAVA_VERSION="25.0.2"\nIMPLEMENTOR="Eclipse Adoptium"\n'
            'IMPLEMENTOR_VERSION="Temurin-25.0.2+10"\n')
        record = prefix / "libexec" / "ghc-jvm" / "jdk-home.txt"
        record.write_text(str(jdk) + "\n")
        return {"prefix": prefix, "compiler": compiler}

    def test_positive_info_and_numeric_version_answer(self):
        import ast
        with tempfile.TemporaryDirectory() as tmp:
            paths = self._fake_prefix(Path(tmp))
            env = {adapter.COMPILER_ENV: str(paths["compiler"]),
                   adapter.VARIANT_ENV: "temurin-jar"}
            target = adapter.load_target(env)
            fields = dict(ast.literal_eval(adapter.query("--info", target)))
            self.assertEqual(fields["Harness variant"], "temurin-jar")
            self.assertEqual(adapter.query("--numeric-version", target), "9.14\n")

    def test_positive_print_libdir_refused_on_jvm_lane(self):
        with tempfile.TemporaryDirectory() as tmp:
            paths = self._fake_prefix(Path(tmp))
            env = {adapter.COMPILER_ENV: str(paths["compiler"]),
                   adapter.VARIANT_ENV: "temurin-jar"}
            target = adapter.load_target(env)
            with self.assertRaises(adapter.AdapterError):
                adapter.query("--print-libdir", target)


class JUnitSanitizationTriadTest(unittest.TestCase):
    """INV-QUAL-007 triad for the ``junit.xml`` control-char repair."""

    def _args(self, tmp: str) -> SimpleNamespace:
        return SimpleNamespace(junit=str(Path(tmp) / "junit.xml"),
                               summary_file=str(Path(tmp) / "summary.txt"))

    def _doc(self, err_text: str) -> bytes:
        return (b'<?xml version="1.0" encoding="UTF-8"?>\n'
                b'<testsuite name="t" tests="1" failures="0" errors="0">\n'
                b'  <testcase classname="c" name="T20263(normal)">'
                b"<system-err>" + err_text.encode("utf-8") + b"</system-err>"
                b"</testcase>\n</testsuite>\n")

    def test_regression_control_chars_keep_verdicts(self):
        # Failing-first reproducer for job-0020: upstream junit.py
        # serializes raw ANSI/control bytes (T20263 bidi/binary
        # stderr); pre-fix the whole file collapsed to the 1-error
        # fallback, losing all 10,505 verdicts.
        mod = _load_runner()
        with tempfile.TemporaryDirectory() as tmp:
            args = self._args(tmp)
            raw = self._doc("esc\x1b[31mred\x00nul\x07bel\x0bbidi\x0c"
                            "ff\x0eSO\x1fUS\x7fDEL\x85NEL\x9fAPC")
            Path(args.junit).write_bytes(raw)
            Path(args.summary_file).write_text("All passed\n")
            with self.assertRaises(ET.ParseError):
                ET.fromstring(raw)
            rc = mod.ensure_driver_outputs(args, 0)
            self.assertEqual(rc, 0)
            root = ET.fromstring(Path(args.junit).read_bytes())
            self.assertEqual(root.tag, "testsuite")
            cases = list(root.iter("testcase"))
            self.assertEqual(len(cases), 1)
            text = cases[0].findtext("system-err")
            assert text is not None
            # Only the illegal XML 1.0 code points are gone; the
            # legal NEL (U+0085) and all verdict bytes survive.
            for bad in ("\x1b", "\x00", "\x07", "\x0b", "\x0c",
                        "\x0e", "\x1f", "\x7f", "\x9f"):
                self.assertNotIn(bad, text)
            self.assertIn("\x85", text)
            self.assertIn("red", text)

    def test_positive_valid_xml_passes_through_untouched(self):
        mod = _load_runner()
        with tempfile.TemporaryDirectory() as tmp:
            args = self._args(tmp)
            good = (b'<?xml version="1.0" encoding="UTF-8"?>\n'
                    b'<testsuite name="t" tests="1" failures="0" errors="0">\n'
                    b'  <testcase classname="normal" name="T1(normal)"/>\n'
                    b'</testsuite>\n')
            Path(args.junit).write_bytes(good)
            Path(args.summary_file).write_text("All passed\n")
            self.assertEqual(mod.ensure_driver_outputs(args, 0), 0)
            self.assertEqual(Path(args.junit).read_bytes(), good)

    def test_negative_truncated_xml_still_falls_back(self):
        # Genuine malformed XML behavior is preserved: truncated and
        # structurally invalid documents still collapse to the honest
        # harness-error fallback with a nonzero exit.
        mod = _load_runner()
        with tempfile.TemporaryDirectory() as tmp:
            for raw in (b"<testsuite><oops", b"",
                        b'<testsuites name="x"></testsuite>',
                        b"<testsuite```not xml```"):
                with self.subTest(raw=raw):
                    args = self._args(tmp)
                    Path(args.junit).write_bytes(raw)
                    Path(args.summary_file).write_text("x\n")
                    before = Path(args.junit).read_bytes()
                    rc = mod.ensure_driver_outputs(args, 2)
                    self.assertEqual(rc, 1)
                    root = ET.fromstring(Path(args.junit).read_bytes())
                    self.assertEqual(root.tag, "testsuite")
                    if raw.strip():
                        self.assertNotEqual(Path(args.junit).read_bytes(),
                                            before)

    def test_negative_undecodable_bytes_never_rewritten(self):
        # Bytes that are not even UTF-8 are genuine corruption: the
        # file must fall back, never be byte-mangled in place.
        mod = _load_runner()
        with tempfile.TemporaryDirectory() as tmp:
            args = self._args(tmp)
            raw = b"\xff\xfe<\x00t\x00"
            Path(args.junit).write_bytes(raw)
            Path(args.summary_file).write_text("x\n")
            rc = mod.ensure_driver_outputs(args, 2)
            self.assertEqual(rc, 1)
            root = ET.fromstring(Path(args.junit).read_bytes())
            self.assertEqual(root.tag, "testsuite")


if __name__ == "__main__":
    unittest.main()
