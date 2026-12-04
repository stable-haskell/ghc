# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel/temurin C-warning flags + multimod forward.

Failing-first shape (live ``temurin-jar@64daecef3`` ``opt``
``job-1147`` on ``darwin-4``):

* 24 ``ffi/should_compile`` rows (``cc001``, ``cc005``, ``cc007``,
  ...) die in ``scripts/ghc_testsuite_compiler_adapter.py`` with
  ``unsupported compiler flag '-optc-Wno-implicit'``: the
  ``ffi/should_compile`` file-wide ``extra_hc_opts`` carry the
  glued C-compiler warning suppression, and the adapter has no
  ``-optc`` lane at all.
* multimod rows with several tops (``driver/T20030/test1`` with
  ``I.hs K.hs``, ``test3`` with ``O.hs N.hs``, ...) die at the
  installed CLI parsing with ``at most one source file``: the
  adapter strips ``--make`` by design (the CLI always performs the
  whole-source load), so multi-top argv arrives at the CLI
  "without ``--make``" and the plain lane's single-source gate
  fires.

* regression: the adapter forwards every safe ``-optc`` warning
  spelling (glued, ``=``-joined, and bare-with-value) and keeps
  stripping ``--make`` while forwarding every top, so the CLI's
  whole-source load sees the full module set; genuine unsafe flags
  (``-fllvm``, ``--backpack``, ``-package`` beyond the blessed
  value) still refuse;
* positive (+): valid boundary corpus -- the full warning grammar
  (``-w`` / ``-W`` / ``-W<name>`` / ``-Wno-<name>``) in all three
  spellings, single- and multi-top argv (stripped-``--make``,
  plain multi-file, and direct ``--make``), and the adapter/CLI
  supply parity (every adapter-forwarded spelling clears the CLI
  parser surface);
* negative (-): non-warning ``-optc`` payloads (``-O2``,
  ``-march=native``, ``-I`` / ``-D`` shapes, ``=`` payloads),
  other ``-opt<phase>`` families, C sources, and the unsafe trio
  fail closed on BOTH sides; a bare ``-optc`` never eats a
  following source positional; no test-name special-casing
  (INV-QUAL-006) anywhere on the lane.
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

# The Wave-1 demand: safe C warning controls in every GHC HasArg shape.
P0_DEMAND_WARNINGS = (
    "-optc-Wno-implicit",
    "-optc-Wall",
    "-optc-Wextra",
    "-optc-w",
    "-optc-W",
    "-optc-Wno-unused-parameter",
    "-optc=-Wno-implicit",
    "-optc=-Wall",
)

# Out-of-contract spellings: refused by the adapter, so the CLI must
# refuse them too (no generic -opt escape, no C/linker lane, no new
# backend/codegen surface).
REFUSED_SINGLETONS = (
    "-optc-O2",
    "-optc-march=native",
    "-optc-Iinclude",
    "-optc-DDEBUG",
    "-optc-std=c11",
    "-optc=",
    "-optc-Werror=foo",
    "-optP-Wno-implicit",
    "-optl-Wno-implicit",
    "-opta-Wno-implicit",
    "-fllvm",
    "--backpack",
)


def _cli_source() -> str:
    return JARMAIN.read_text(encoding="utf-8")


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
    """Regression (demand side): the adapter forwards the Wave-1 rows."""

    def test_regression_optc_warning_glued_forwarded(self):
        forwarded = _adapter_forwarded(
            ["-XForeignFunctionInterface", "-optc-Wno-implicit"],
            ["cc001.hs"])
        self.assertIn("-optc-Wno-implicit", forwarded)

    def test_regression_optc_warning_shapes_forwarded(self):
        forwarded = _adapter_forwarded(
            ["-c", "-optc-Wall", "-optc-w", "-optc=-Wno-implicit",
             "-optc", "-Wno-unused-parameter"],
            ["cc001.hs"], output=None)
        for token in ("-optc-Wall", "-optc-w", "-optc=-Wno-implicit",
                      "-optc", "-Wno-unused-parameter"):
            with self.subTest(token=token):
                self.assertIn(token, forwarded)

    def test_regression_make_stripped_but_tops_forwarded(self):
        # driver/T20030 multi-top rows: '--make' denotes the
        # installed CLI's own whole-source load and stays stripped
        # (never forwarded); every top rides verbatim so the CLI's
        # whole-source load sees the full module set.
        for tops in (["I.hs", "K.hs"], ["O.hs", "N.hs"],
                     ["UOL1_2.hs", "UOL1.hs", "UOL2.hs"]):
            with self.subTest(tops=tops):
                forwarded = _adapter_forwarded(
                    ["--make", "-v1"], list(tops))
                self.assertNotIn("--make", forwarded)
                for top in tops:
                    self.assertIn(top, forwarded)

    def test_regression_single_top_make_unchanged(self):
        forwarded = _adapter_forwarded(["--make"], ["T1.hs"])
        self.assertNotIn("--make", forwarded)
        self.assertIn("T1.hs", forwarded)

    def test_negative_plain_input_stays_single_source(self):
        # Direct plain input (no --make, no -c) keeps the
        # exactly-one-source link profile: multimod tops always
        # enter with --make, so a bare multi-source link has no
        # live shape and fails closed here.
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["A.hs", "B.hs", "-o", "t-out"])

    def test_regression_unsafe_trio_still_refused(self):
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["--make", "-o", "o", "T1.hs", "-fllvm"])
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["--backpack", "T1.hs"])
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["--make", "-o", "o", "T1.hs", "-package", "ghc"])


class AdapterPositiveTest(unittest.TestCase):
    """Positive (+): the full warning grammar rides verbatim."""

    def test_positive_every_demand_warning_forwarded(self):
        c_flags = [f for f in P0_DEMAND_WARNINGS if f != "-optc"]
        forwarded = _adapter_forwarded(["-c", *c_flags], ["T1.hs"],
                                       output=None)
        for flag in c_flags:
            with self.subTest(flag=flag):
                self.assertIn(flag, forwarded)

    def test_positive_warning_names_are_grammar_not_list(self):
        # Sibling C warnings ride the same character class, never a
        # per-test value list.
        for flag in ("-optc-Wimplicit",
                     "-optc-Wno-implicit-function-declaration",
                     "-optc-Wno-unused"):
            with self.subTest(flag=flag):
                forwarded = _adapter_forwarded(
                    ["-c", flag], ["T1.hs"], output=None)
                self.assertIn(flag, forwarded)

    def test_positive_bare_optc_consumes_only_warning(self):
        forwarded = _adapter_forwarded(
            ["-c", "-optc", "-w"], ["T1.hs"], output=None)
        self.assertEqual(
            forwarded[-3:], ["-optc", "-w", "T1.hs"])


class AdapterNegativeTest(unittest.TestCase):
    """Negative (-): non-warning payloads and unsafe flags refuse."""

    def test_negative_non_warning_optc_payloads_refused(self):
        for flag in ("-optc-O2", "-optc-march=native",
                     "-optc-Iinclude", "-optc-DDEBUG",
                     "-optc-std=c11", "-optc=",
                     "-optc-Werror=foo", "-optc-Wno-",
                     "-optP-Wno-implicit", "-optl-Wno-implicit"):
            with self.subTest(flag=flag):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(
                        ["-c", flag, "T1.hs"])

    def test_negative_bare_optc_never_eats_source(self):
        # A following source positional is never consumed as the
        # option value (the ``cc017`` glued-flag repair precedent):
        # the invocation fails closed instead of compiling the
        # wrong file set.
        for argv in (["-c", "-optc", "T1.hs"],
                     ["-c", "-optc", "-O2", "T1.hs"],
                     ["-c", "-optc"],
                     ["-c", "-optc", "-Wfoo=bar", "T1.hs"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))
        # ... and a bare -optc before the source keeps the source:
        # the refusal names the lane, not the file.
        try:
            adapter.compile_arguments(["-c", "-optc", "T1.hs"])
        except adapter.AdapterError as error:
            self.assertIn("-optc", str(error))
        else:
            self.fail("bare -optc before a source must refuse")

    def test_negative_c_sources_still_refused(self):
        # No C lane on this target: .c companions fail closed
        # instead of riding into the JVM pipeline.
        for argv in (["-c", "-optc-Wno-implicit", "cc001.hs",
                      "cc001.c"],
                     ["-c", "cc001.c"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))

    def test_negative_unsafe_trio_refused(self):
        for argv in (["-c", "-fllvm", "T1.hs"],
                     ["--backpack", "T1.hs"],
                     ["--make", "-o", "o", "T1.hs",
                      "-package", "ghc"],
                     ["--make", "--make", "T1.hs"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))


class CliSupplyParityTest(unittest.TestCase):
    """Positive (+) supply side: JarMain mirrors the adapter lane.

    Runs without any build: every adapter-forwarded ``-optc``
    spelling clears the CLI supply surface (the ``isOptcWarning``
    grammar plus the ``-optc`` value case), and ``--make`` keeps
    its multimod parse lane so forwarded multi-top argv parses.
    """

    def test_positive_optc_handlers_present(self):
        src = _cli_source()
        for handler in ("isOptcWarningValue", "isOptcWarning",
                        '"-optc" : v : rest',
                        'missing value for -optc'):
            with self.subTest(handler=handler):
                self.assertIn(handler, src)

    def test_positive_optc_grammar_mirrors_adapter(self):
        src = _cli_source()
        # Glued and =-joined acceptance plus the warning character
        # class, mirroring _is_optc_warning/_is_optc_warning_value.
        self.assertIn('"-optc=" `isPrefixOf` arg', src)
        self.assertIn('"-optc" `isPrefixOf` arg', src)
        self.assertIn("isWarningChar", src)

    def test_positive_make_lane_still_admits_extras(self):
        # Direct --make keeps its multimod lane (extras ride with
        # -c/--make exactly as before); the plain lane now matches
        # it via whole-source load (see plain-lane legs below).
        src = _cli_source()
        self.assertIn("| otherwise = go rest", src)
        self.assertIn("coExtraSources opts ++ [arg]", src)

    def test_positive_plain_lane_admits_extras(self):
        # The T20030 repair: the plain lane performs the same
        # whole-source load (stripped multimod tops arrive here
        # without the token), so extras ride without -c/--make.
        src = _cli_source()
        self.assertNotIn("at most one source file", src)

    def test_positive_multisource_without_o_is_compile_only(self):
        # Stripped multimod no-link rows carry no -o: several
        # sources without -o select compile-only, so no spurious
        # link is attempted; an explicit -o still links.
        src = _cli_source()
        self.assertIn("not (null (coExtraSources opts))", src)
        self.assertIn("coJarOut opts == Nothing", src)

    def test_positive_no_ghcjvm_flag_sprawl(self):
        # INV-QUAL-006: no new -Dghcjvm.* flags ride with this slice.
        self.assertNotIn("-Dghcjvm", _cli_source())

    def test_negative_refused_spellings_absent_from_forward_list(self):
        src = _cli_source()
        start = src.index("testsuiteForwardFlags =\n")
        end = src.index("\n  ]", start)
        forward = set(re.findall(r'"(-[^"]+)"', src[start:end]))
        for flag in REFUSED_SINGLETONS:
            if flag.startswith("-opt"):
                with self.subTest(flag=flag):
                    self.assertNotIn(flag, forward)

    def test_negative_no_test_name_special_casing(self):
        # INV-QUAL-006: the lane is unconditional -- no conditional
        # logic keys off benchmark/test names. Docstrings and
        # comments may cite rows as grounding evidence, so both are
        # blanked before matching.
        code = _code_without_docs_or_comments(_cli_source())
        for stem in ("cc001", "cc005", "cc007", "cc017", "T20030"):
            with self.subTest(stem=stem):
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(stem), code),
                    "JarMain.hs names test %s outside prose" % stem)
        adapter_code = _code_without_docs_or_comments(
            (SCRIPTS / "ghc_testsuite_compiler_adapter.py"
             ).read_text(encoding="utf-8"))
        for stem in ("cc001", "cc005", "cc007", "cc017", "T20030"):
            with self.subTest(stem=stem):
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(stem), adapter_code),
                    "adapter names test %s outside prose" % stem)


def _code_without_docs_or_comments(source: str) -> str:
    """Blank Haddock/docstrings and ``--`` comments before matching."""
    lines = []
    for line in source.splitlines(keepends=True):
        stripped = line.lstrip()
        if stripped.startswith("--"):
            lines.append("\n" if line.endswith("\n") else "")
            continue
        lines.append(line)
    text = "".join(lines)
    # Blank Python docstrings in the adapter the same way.
    text = re.sub(r'"""[\s\S]*?"""', '""', text)
    return text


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


def _run_cli(binary: Path, args: list[str], cwd: Path):
    env = {"PATH": "/usr/bin:/bin", "HOME": str(cwd)}
    return subprocess.run([str(binary), *args], cwd=cwd, capture_output=True,
                          text=True, timeout=120, env=env)


def _write_fixture(directory: Path, name: str, text: str) -> Path:
    path = directory / name
    path.write_text(text, encoding="utf-8")
    return path


@unittest.skipUnless(_cli_binary() is not None, "needs the built native CLI")
class CliParseRegressionTest(unittest.TestCase):
    """Regression (behavioral): the Wave-1 argv clears the CLI parser.

    Failing-first shape: pre-fix ``-optc-Wno-implicit`` died with
    ``unknown or incomplete flag`` and stripped multi-top argv
    (``I.hs K.hs ...``, no ``--make``/``-c``) died with ``at most
    one source file`` (exit 2 both). Post-fix each clears the
    parser -- without an install the run proceeds to install
    discovery (``install undiscoverable``, still exit 2 but
    post-parse).
    """

    @classmethod
    def setUpClass(cls):
        cls.binary = _cli_binary()
        assert cls.binary is not None

    def _parse_cleared(self, args: list[str], *sources: str) -> None:
        resolved = sources or ("T1.hs",)
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            for source in resolved:
                _write_fixture(work, source, HELLO_LIB)
            proc = _run_cli(self.binary, [*args, *resolved], work)
            self.assertEqual(proc.returncode, 2, proc.stderr)
            self.assertNotIn("unknown or incomplete flag", proc.stderr)
            self.assertNotIn("at most one source file", proc.stderr)
            self.assertIn("install undiscoverable", proc.stderr)

    def test_regression_optc_warning_family(self):
        self._parse_cleared(["-c", "-optc-Wno-implicit"])
        self._parse_cleared(["-c", "-optc-Wall", "-optc-w"])
        self._parse_cleared(["-c", "-optc=-Wno-implicit"])
        self._parse_cleared(["-c", "-optc", "-Wno-implicit"])

    def test_regression_multitop_make_family(self):
        # driver/T20030 shapes as the adapter forwards them
        # (--make stripped, tops verbatim): with -o they link,
        # without -o they compile without linking.
        self._parse_cleared(
            ["-v1", "-o", "prog"], "I.hs", "K.hs")
        self._parse_cleared(
            ["-v1", "-o", "prog"], "O.hs", "N.hs")
        self._parse_cleared(
            ["-v1"], "I.hs", "K.hs")
        self._parse_cleared(["-o", "prog"], "T1.hs")
        # Direct --make keeps its own lane too.
        self._parse_cleared(
            ["--make", "-v1", "-o", "prog"], "I.hs", "K.hs")


@unittest.skipUnless(_cli_binary() is not None, "needs the built native CLI")
class CliParseNegativeTest(unittest.TestCase):
    """Negative (-) behavioral: bogus ``-optc`` still fails closed."""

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

    def test_negative_non_warning_optc_refused(self):
        for flag in ("-optc-O2", "-optc-march=native", "-optc="):
            with self.subTest(flag=flag):
                self._refused(["-c", flag, "T1.hs"],
                              "unknown or incomplete flag: " + flag)
        self._refused(["-c", "-optc", "T1.hs"],
                      "-optc needs one warning-shaped value")
        self._refused(["-c", "-optc", "-O2", "T1.hs"],
                      "-optc needs one warning-shaped value")
        self._refused(["-c", "T1.hs", "-optc"],
                      "missing value for -optc")


if __name__ == "__main__":
    unittest.main()
