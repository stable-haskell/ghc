# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel/temurin CLI flags P0 (JarMain adapter parity).

Failing-first shape (live ``job-1127``,
``d4-p0-pixel-temurin-jar-9b96-full``): ``ghc_testsuite_compiler_adapter``
already forwarded validated GHC testsuite flags to
``bin/jvm-unknown-java25-ghc``, but ``native-hs/native-cli/JarMain.hs``
rejected them at the ``unknown or incomplete flag`` refusal -- notably
``-fno-worker-wrapper`` (~124 failures, e.g. ``arityanal:T21755``) and its
sibling optimizer/dump/rendering spellings, plus the ``-this-unit-id`` and
``-dppr-cols`` value lanes the adapter forwards.

* regression: every adapter-forwarded spelling clears the CLI parser
  (no ``unknown or incomplete flag`` on the way to install
  discovery); the adapter demand side keeps forwarding each family;
* positive (+): valid boundary corpus -- the full optimizer toggle
  set, the residual dump/rendering/debug/check spellings,
  ``-no-keep-hi-files`` / ``-no-link`` / ``-fno-version-macros``,
  both ``-this-unit-id`` forms, both ``-dppr-cols`` forms, and
  ``--help`` / ``--version`` stability;
* negative (-): corrupt, adversarial, and out-of-contract inputs fail
  closed on BOTH sides -- unlisted ``-f`` / ``-d`` toggles
  (``-funbox-strict-fields``, ``-fno-unbox-strict-fields``,
  ``-finfo-table-map``, ``-fno-info-table-map``, ``-fhpc``),
  C-toolchain companions (``-optc-...``), package-database surface
  (``-hide-all-packages``, any ``-package`` value but the blessed
  ``template-haskell``), malformed value payloads, and NUL/newline
  injection still refuse, never forward.
"""

from __future__ import annotations

import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter

JARMAIN = ROOT / "native-hs" / "native-cli" / "JarMain.hs"

# Every adapter exact-spelling table the CLI must mirror. The HIE
# cluster is hardcoded in ``compile_arguments`` (no named tuple), so
# it is listed explicitly; the three lint spellings owned by the
# CLI's ``coFrontendChecks`` are asserted as parser clauses instead
# of forward-list members.
ADAPTER_SINGLETON_TABLES = (
    "_OUTPUT_NORMALIZATION_FLAGS",
    "_ORACLE_DUMP_FLAGS",
    "_DIAGNOSTIC_TOGGLES",
    "_PRINT_TOGGLES",
    "_INTERFACE_SPELLINGS",
    "_CODEGEN_TOGGLES",
    "_OPTIMIZER_TOGGLES",
    "_DUMP_CONTROL_FLAGS",
    "_UNBOUNDED_DUMP_FLAGS",
    "_NO_HS_MAIN_FLAGS",
    "_PACKAGE_DB_SUPPRESSION_FLAGS",
    "_RTS_LINK_FLAGS",
    "_RENDERING_FLAGS",
    "_WARNING_ERROR_FLAGS",
    "_DEBUG_OUTPUT_FLAGS",
    "_CHECK_OUTPUT_FLAGS",
    "_NO_LINK_FLAGS",
    "_VERSION_MACRO_FLAGS",
    "_CPP_FLAGS",
    "_HADDOCK_FLAGS",
    "_SOURCE_PATH_FLAGS",
    "_WARNING_GROUPS",
    "_LINT_FLAGS",
)
ADAPTER_HIE_SINGLETONS = (
    "-fno-code", "-fwrite-ide-info", "-fvalidate-ide-info", "-ddump-hie",
)
LINT_CLAUSE_SPELLINGS = ("-dcore-lint", "-dstg-lint", "-dcmm-lint")

# The P0 drain: spellings the adapter forwarded while JarMain refused
# (the job-1127 ``unknown or incomplete flag`` residual).
P0_DRAIN_SINGLETONS = (
    "-flate-dmd-anal", "-fno-call-arity",
    "-fpolymorphic-specialisation", "-fspecialise-aggressively",
    "-fexpose-all-unfoldings", "-fno-omit-interface-pragmas",
    "-fno-ignore-interface-pragmas", "-fomit-interface-pragmas",
    "-fno-full-laziness",
    "-fspec-constr", "-fworker-wrapper-cbv", "-fno-worker-wrapper",
    "-dsuppress-unfoldings", "-dkeep-comments",
    "-fprint-explicit-coercions", "-fprint-equality-relations",
    "-fno-print-explicit-kinds",
    "-fdefer-out-of-scope-variables", "-fdefer-diagnostics",
    "-fno-defer-typed-holes", "-fsort-by-subsumption-hole-fits",
    "-no-keep-hi-files",
    "-ddump-parsed", "-ddump-prep", "-ddump-stg-final", "-ddump-ds",
    "-ddump-rn", "-ddump-rn-ast", "-ddump-tc-ast",
    "-ddump-rule-rewrites", "-ddump-cmm-from-stg",
    "-ddump-exitify", "-ddump-dmdanal",
    "-fdiagnostics-as-json", "-ferror-spans",
    "-fdiagnostics-color=always", "-fprint-error-index-links=always",
    "-ddebug-output",
    "-drule-check", "-dinline-check",
    "-no-link",
    "-fno-version-macros",
)
P0_DRAIN_GRAMMAR = (
    "-this-unit-id", "main",
    "-this-unit-id=main",
    "-dppr-cols=200", "-dppr-cols200",
)

# Out-of-contract spellings: refused by the adapter, so the CLI must
# refuse them too (no generic -f/-d/-opt escape, no package surface).
REFUSED_SINGLETONS = (
    "-funbox-strict-fields", "-fno-unbox-strict-fields",
    "-finfo-table-map", "-fno-info-table-map",
    "-fhpc",
    "-optc-O2", "-optc-march=native",
    "-hide-all-packages", "-hide-package", "-package-db", "-trust",
    "-fexternal-interpreter",
    "-fstrictness", "-fworker-wrapper",
    "-O3", "-v2", "-Wfoo", "-Xss",
    "-dppr-cols", "-dppr-cols=abc", "-dppr-cols=0x10", "-dppr-cols=",
    "-this-unit-id=",
)


def _adapter_singletons() -> set[str]:
    demanded: set[str] = set(ADAPTER_HIE_SINGLETONS)
    for table in ADAPTER_SINGLETON_TABLES:
        demanded.update(getattr(adapter, table))
    return demanded


def _cli_forward_set() -> set[str]:
    """The dash-led literals inside JarMain's ``testsuiteForwardFlags``."""
    src = JARMAIN.read_text(encoding="utf-8")
    start = src.index("testsuiteForwardFlags =\n")
    end = src.index("\n  ]", start)
    return set(re.findall(r'"(-[^"]+)"', src[start:end]))


def _cli_source() -> str:
    return JARMAIN.read_text(encoding="utf-8")


def _cli_warning_names() -> set[str]:
    """The pinned names inside JarMain's ``warningNames`` list."""
    src = _cli_source()
    start = src.index("warningNames =\n")
    end = src.index("\n  ]", start)
    return set(re.findall(r'"([a-z][a-z0-9-]*)"', src[start:end]))


def _adapter_forwarded(extra: list[str], sources: list[str],
                       output: str | None = "t-out") -> list[str]:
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


HELLO_LIB = "module Hello where\nhello :: String\nhello = \"hi\"\n"


class AdapterDemandRegressionTest(unittest.TestCase):
    """Regression (demand side): the adapter forwards every P0 spelling.

    Failing-first shape: in job-1127 these spellings already rode
    ``compile_arguments`` into the CLI, which refused them. These legs
    pin the demand side so a future adapter narrowing (a silent
    coverage loss) fails here, not as a mysterious Wave-1 residual.
    """

    def test_regression_p0_singletons_still_forwarded(self):
        forwarded = _adapter_forwarded(list(P0_DRAIN_SINGLETONS), ["T1.hs"])
        for flag in P0_DRAIN_SINGLETONS:
            with self.subTest(flag=flag):
                self.assertIn(flag, forwarded)

    def test_regression_p0_headline_flag_forwarded(self):
        # The headline: -fno-worker-wrapper (~124 failures, T21755).
        forwarded = _adapter_forwarded(["-fno-worker-wrapper"], ["T1.hs"])
        self.assertIn("-fno-worker-wrapper", forwarded)

    def test_regression_value_lanes_still_forwarded(self):
        forwarded = _adapter_forwarded(
            ["-c", "-this-unit-id", "main", "-dppr-cols=200",
             "-dppr-cols200"],
            ["T1.hs"], output=None)
        for token in ("-this-unit-id", "main",
                      "-dppr-cols=200", "-dppr-cols200"):
            with self.subTest(token=token):
                self.assertIn(token, forwarded)
        eq_form = _adapter_forwarded(
            ["-c", "-this-unit-id=main"], ["T1.hs"], output=None)
        self.assertIn("-this-unit-id=main", eq_form)


class CliSupplyParityTest(unittest.TestCase):
    """Positive (+) supply side: JarMain mirrors the adapter tables.

    Runs without any build: every exact spelling the adapter
    forwards must clear the CLI supply surface (the forward list, or
    the owned lint/parser clauses), and every refused spelling must
    stay out of the forward list.
    """

    def test_positive_every_adapter_singleton_rides(self):
        forward = _cli_forward_set()
        for flag in sorted(_adapter_singletons()):
            with self.subTest(flag=flag):
                if flag in LINT_CLAUSE_SPELLINGS:
                    self.assertIn('"%s"' % flag, _cli_source(),
                                  "lint spelling needs a parser clause")
                else:
                    self.assertIn(flag, forward)

    def test_positive_lint_clauses_owned_by_frontend_checks(self):
        src = _cli_source()
        for flag in LINT_CLAUSE_SPELLINGS:
            with self.subTest(flag=flag):
                self.assertIn('("%s"' % flag, src)

    def test_positive_grammar_handlers_present(self):
        src = _cli_source()
        for handler in ("isLanguageToggle", "isWarningFlag",
                        "isWarningErrorPayload", "isWarningControl",
                        "isIncludeDir",
                        "isWithRtsoptsEq", "isUnitValue", "isMainIsValue",
                        "dpprColsPayload", "blessedPackage"):
            with self.subTest(handler=handler):
                self.assertIn(handler, src)

    def test_positive_werror_payload_vocabulary_matches_adapter(self):
        # The CLI payload grammar rides on the same pinned vocabulary
        # as the adapter: warningNames must equal _WARNING_NAMES
        # exactly (sorted compare), so -Werror=<name> /
        # -Wno-error=<name> agree on both sides with no drift.
        cli_names = _cli_warning_names()
        self.assertEqual(sorted(cli_names), sorted(adapter._WARNING_NAMES))

    def test_positive_werror_payload_parity_samples(self):
        # Adapter forwards <=> CLI would accept (name pinned on both
        # sides); bogus/group/empty payloads refuse on both sides.
        cli_names = _cli_warning_names()
        for name in ("missing-methods", "unrecognised-warning-flags",
                     "cpp-undef", "incomplete-patterns",
                     "overlapping-patterns"):
            with self.subTest(name=name):
                for flag in ("-Werror=" + name, "-Wno-error=" + name):
                    forwarded = adapter.compile_arguments(
                        ["-c", "T1.hs", flag])
                    self.assertIn(flag, forwarded)
                    self.assertIn(name, cli_names)
        for name in ("bogus-xyz", "x-dangerous", "extra",
                     "compat-unqualified-imports", ""):
            with self.subTest(name=name):
                for flag in ("-Werror=" + name, "-Wno-error=" + name):
                    with self.assertRaises(adapter.AdapterError):
                        adapter.compile_arguments(["-c", "T1.hs", flag])
                    self.assertNotIn(name, cli_names)
        # "-Werror=compat" is the legacy exact default-line spelling:
        # it rides the singleton table on both sides, never the
        # payload grammar.
        self.assertIn("-Werror=compat", _adapter_singletons())
        self.assertIn("-Werror=compat", _cli_forward_set())

    def test_negative_wwarn_payload_absent_both_sides(self):
        # -Wwarn= has no lane: the adapter refuses it and the CLI
        # grammar has no handler for it (warningNames membership
        # alone never matches the prefix).
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["-c", "T1.hs", "-Wwarn=missing-methods"])
        forward = _cli_forward_set()
        self.assertNotIn("-Wwarn=missing-methods", forward)

    def test_positive_no_ghcjvm_flag_sprawl(self):
        # INV-QUAL-006: no new -Dghcjvm.* flags ride with this slice.
        self.assertNotIn("-Dghcjvm", _cli_source())

    def test_negative_refused_spellings_absent_from_forward_list(self):
        forward = _cli_forward_set()
        for flag in REFUSED_SINGLETONS:
            with self.subTest(flag=flag):
                self.assertNotIn(flag, forward)

    def test_negative_only_blessed_package_rides(self):
        # Only template-haskell exists as an admitted boot package on
        # this lane (mirrors the adapter's _BLESSED_PACKAGE); genuinely
        # absent packages (containers, base, ...) fail closed.
        src = _cli_source()
        self.assertIn('blessedPackage = "template-haskell"', src)
        forward = _cli_forward_set()
        self.assertNotIn("-hide-all-packages", forward)


class AdapterRefusalParityTest(unittest.TestCase):
    """Negative (-) demand side: the adapter refuses the same surface."""

    def test_negative_adapter_refuses_out_of_contract_spellings(self):
        for flag in ("-funbox-strict-fields", "-fno-unbox-strict-fields",
                     "-finfo-table-map", "-fno-info-table-map",
                     "-fhpc", "-optc-O2", "-hide-all-packages",
                     "-fexternal-interpreter", "-fstrictness",
                     "-fworker-wrapper"):
            with self.subTest(flag=flag):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(["--make", "-o", "o",
                                               "T1.hs", flag])

    def test_negative_adapter_refuses_absent_packages(self):
        for pkg in ("containers", "base", "foo"):
            with self.subTest(pkg=pkg):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(
                        ["--make", "-o", "o", "T1.hs", "-package", pkg])

    def test_negative_adapter_refuses_malformed_values(self):
        for argv in (["-c", "T1.hs", "-dppr-cols"],
                     ["-c", "T1.hs", "-dppr-cols=abc"],
                     ["-c", "T1.hs", "-dppr-cols=0x10"],
                     ["-c", "T1.hs", "-this-unit-id="],
                     ["-c", "T1.hs", "-this-unit-id", "-foo"],
                     ["-c", "T1.hs", "-with-rtsopts", "a\nb"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))


def _cli_binary() -> Path | None:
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


def _run_cli(binary: Path, args: list[str], cwd: Path) -> subprocess.CompletedProcess:
    env = {"PATH": "/usr/bin:/bin", "HOME": str(cwd)}
    return subprocess.run([str(binary), *args], cwd=cwd, capture_output=True,
                          text=True, timeout=120, env=env)


def _write_fixture(directory: Path, name: str, text: str) -> Path:
    path = directory / name
    path.write_text(text, encoding="utf-8")
    return path


@unittest.skipUnless(_cli_binary() is not None, "needs the built native CLI")
class CliParseRegressionTest(unittest.TestCase):
    """Regression (behavioral): the P0 flags clear the CLI parser.

    Failing-first shape: pre-fix every argv below died with
    ``unknown or incomplete flag`` (exit 2) before install
    discovery. Post-fix each clears the parser -- without an install
    the run proceeds to install discovery (``install
    undiscoverable``, still exit 2 but post-parse).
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
            self.assertIn("install undiscoverable", proc.stderr)

    def test_regression_headline_worker_wrapper_family(self):
        # arityanal:T21755 and its four sibling rows.
        self._parse_cleared(["-c", "-fno-worker-wrapper"])
        self._parse_cleared(["-c", "-fspec-constr",
                             "-fworker-wrapper-cbv"])
        self._parse_cleared(["-c", "-flate-dmd-anal", "-fno-call-arity",
                             "-fpolymorphic-specialisation",
                             "-fspecialise-aggressively"])

    def test_regression_interface_pragma_and_laziness_family(self):
        self._parse_cleared(["-c", "-fexpose-all-unfoldings",
                             "-fno-omit-interface-pragmas",
                             "-fno-ignore-interface-pragmas",
                             "-fomit-interface-pragmas",
                             "-fno-full-laziness"])

    def test_regression_residual_dump_and_render_families(self):
        self._parse_cleared(["-c", "-ddump-parsed", "-ddump-prep",
                             "-ddump-stg-final", "-ddump-ds",
                             "-ddump-rn", "-ddump-rn-ast",
                             "-ddump-tc-ast", "-ddump-rule-rewrites",
                             "-ddump-cmm-from-stg", "-ddump-exitify",
                             "-ddump-dmdanal"])
        self._parse_cleared(["-c", "-dsuppress-unfoldings",
                             "-dkeep-comments",
                             "-fprint-explicit-coercions",
                             "-fprint-equality-relations",
                             "-fno-print-explicit-kinds",
                             "-fdefer-out-of-scope-variables",
                             "-fdefer-diagnostics",
                             "-fno-defer-typed-holes",
                             "-fsort-by-subsumption-hole-fits"])
        self._parse_cleared(["-c", "-fdiagnostics-as-json",
                             "-ferror-spans",
                             "-fdiagnostics-color=always",
                             "-fprint-error-index-links=always",
                             "-ddebug-output", "-drule-check",
                             "-dinline-check", "-no-keep-hi-files",
                             "-no-link", "-fno-version-macros"])

    def test_regression_value_lanes(self):
        self._parse_cleared(["-c", "-this-unit-id", "main"])
        self._parse_cleared(["-c", "-this-unit-id=main"])
        self._parse_cleared(["-c", "-dppr-cols=200"])
        self._parse_cleared(["-c", "-dppr-cols200"])

    def test_regression_werror_payload_family(self):
        # The werror-payload drain: pinned -Werror=/-Wno-error=
        # payloads and their -W counterparts clear the parser.
        self._parse_cleared(["-c", "-Werror=missing-methods"])
        self._parse_cleared(["-c", "-Wno-error=missing-methods"])
        self._parse_cleared(["-c", "-Wmissing-methods"])
        self._parse_cleared(["-c", "-Werror=unrecognised-warning-flags"])

    def test_positive_help_and_version_stable(self):
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            proc = _run_cli(self.binary, ["--help"], work)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("usage:", proc.stdout)
            self.assertIn("GHC-FLAGS", proc.stdout)
            proc = _run_cli(self.binary, ["--version"], work)
            self.assertEqual(proc.returncode, 0, proc.stderr)


@unittest.skipUnless(_cli_binary() is not None, "needs the built native CLI")
class CliParseNegativeTest(unittest.TestCase):
    """Negative (-) behavioral: bogus/malicious flags still fail closed.

    Runs without any install: every refusal below fires at parse
    time, before discovery, staging, or any child. NUL/newline
    smuggling can never become a forwarded GHC argument.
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

    def test_negative_unlisted_toggles_still_refused(self):
        for flag in ("-funbox-strict-fields", "-fno-unbox-strict-fields",
                     "-finfo-table-map", "-fno-info-table-map",
                     "-fhpc", "-optc-O2", "-hide-all-packages",
                     "-fexternal-interpreter", "-fstrictness",
                     "-fworker-wrapper"):
            with self.subTest(flag=flag):
                self._refused(["-c", flag, "T1.hs"],
                              "unknown or incomplete flag: " + flag)

    def test_negative_bogus_werror_payloads_refused(self):
        for flag in ("-Wfoo", "-Werror=bogus-xyz",
                     "-Werror=not-a-real-warning-flag",
                     "-Wno-error=extra", "-Werror=",
                     "-Wwarn=missing-methods"):
            with self.subTest(flag=flag):
                self._refused(["-c", flag, "T1.hs"],
                              "unknown or incomplete flag")

    def test_negative_absent_packages_fail_closed(self):
        for pkg in ("containers", "base", "foo"):
            with self.subTest(pkg=pkg):
                self._refused(["-c", "-package", pkg, "T1.hs"],
                              "unsupported -package value")

    def test_negative_malformed_values_refused(self):
        cases = [
            (["-c", "T1.hs", "-dppr-cols"],
             "unsupported -dppr-cols spelling"),
            (["-c", "T1.hs", "-dppr-cols=abc"],
             "unsupported -dppr-cols spelling"),
            (["-c", "T1.hs", "-dppr-cols=0x10"],
             "unsupported -dppr-cols spelling"),
            (["-c", "T1.hs", "-this-unit-id="],
             "-this-unit-id= needs a nonempty unit-id payload"),
            (["-c", "T1.hs", "-this-unit-id"],
             "missing value for -this-unit-id"),
            (["-c", "-this-unit-id", "-foo", "T1.hs"],
             "-this-unit-id needs one nonempty value"),
            (["-c", "-with-rtsopts", "a\nb", "T1.hs"],
             "-with-rtsopts needs one nonempty value"),
            (["-c", "-with-rtsopts", "a\rb", "T1.hs"],
             "-with-rtsopts needs one nonempty value"),
        ]
        for args, hint in cases:
            with self.subTest(args=args):
                self._refused(list(args), hint)


if __name__ == "__main__":
    unittest.main()
