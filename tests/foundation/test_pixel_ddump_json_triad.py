#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: exact ``-ddump-json`` forwarding.

Regression: ``driver:json2`` (``compile``,
``-ddump-types -ddump-json -Wno-unsupported-llvm-version``) and
``driver:json_dump`` (``compile_fail``, ``-ddump-json``) died at
both Python doors with ``unsupported compiler flag
'-ddump-json'`` and never reached the compiler.

The pinned GHC still registers ``-ddump-json`` via
``make_dep_flag`` (``Opt_D_dump_json``) in ``Session.hs``; its
deprecation warning is the first line of both upstream goldens
(``json2.stderr``, ``json_dump.stderr``), emitted as a genuine
GHC diagnostic in the legacy JSON stream.  Forwarding must be
verbatim: translating to ``-fdiagnostics-as-json`` would change
the schema and drop that deprecation line, so no translation,
fabrication, or normalization happens here -- the pinned
frontend emits and validates everything itself.

Positive (+): the exact token rides verbatim, repeated and
ordered, on the adapter, the production ``-c``/link/``-fno-code``
lanes, and GhcdMain ``frontendFlag``.
Negative (-): glued, payload, and near-miss spellings
(``-ddump-json=1``, ``-ddump-jsonx``, ``-fno-ddump-json``, ...)
refuse fail-closed at both Python doors.

Regression (capture): ``MstgCapture.runCaptureWith`` bound the
third component of ``G.parseDynamicFlags`` as ``_warns`` and
discarded it, so the initial deprecation diagnostic (the first
line of both upstream goldens, GHC-53692) never printed while
every later JSON dump did.  The fix mirrors pinned
``ghc/Main.hs``: call pinned ``printOrThrowDiagnostics`` with a
logger carrying the parsed flags (``setLogFlags`` +
``initLogFlags df1``), ``initDiagOpts df1`` and
``initPrintConfig df1`` on ``GhcDriverMessage <$> dynWarns`` --
never synthesized, never printed twice.  ``-Werror`` is handled
by that pinned function itself: a fatal warning throws a
``SourceError`` which the existing ``runCaptureWith``
``handleSourceError`` reporter prints exactly once (the session
is first set to the parsed flags, so the reporter sees the
parsed logger/dflags).  Suppression (``-Wno-deprecated-flags``)
rides the pinned ``warnsToMessages`` filtering inside
``parseDynamicFlagsFull``, so a suppressed warning is absent
rather than fabricated.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as ad  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)

FLAG = "-ddump-json"
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]


class DdumpJsonTriad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="ddumpjson-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd()
        self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text(
            "module Main where\nmain :: IO ()\nmain = pure ()\n")

    def test_regression_json2_and_json_dump_shapes(self):
        # driver:json2 (compile): sibling flags already ride.
        got = ad.compile_arguments(
            ["-c", "json2.hs", "-ddump-types", FLAG,
             "-Wno-unsupported-llvm-version"])
        self.assertIn(FLAG, got)
        self.assertLess(got.index("-ddump-types"), got.index(FLAG))
        # driver:json_dump (compile_fail): lone -ddump-json.
        got = ad.compile_arguments(["-c", "json_dump.hs", FLAG])
        self.assertIn(FLAG, got)
        # Both shapes reach the production door verbatim.
        got = argv_mod.production_argv(
            ["-c", "Main.hs", "-ddump-types", FLAG,
             "-Wno-unsupported-llvm-version"], self.boot)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-c", "Main.hs", "-ddump-types",
                                   FLAG, "-Wno-unsupported-llvm-version"])
        got = argv_mod.production_argv(["-c", "Main.hs", FLAG], self.boot)
        self.assertEqual(got[5:], ["-c", "Main.hs", FLAG])

    def test_positive_verbatim_repeated_ordered_all_lanes(self):
        self.assertEqual(
            argv_mod.production_argv(
                ["-c", FLAG, "Main.hs", FLAG], self.boot)[5:],
            ["-c", FLAG, "Main.hs", FLAG])
        self.assertEqual(
            argv_mod.production_argv(
                [FLAG, "Main.hs", "-o", "app.jar"], self.boot)[5:],
            ["--entry", "main", FLAG, "Main.hs", "-o", "app.jar"])
        self.assertEqual(
            argv_mod.production_argv(
                ["-fno-code", FLAG, "Main.hs"], self.boot)[5:],
            ["-c", "-fno-code", FLAG, "Main.hs"])
        got = ad.compile_arguments(["-c", "M.hs", FLAG, FLAG])
        self.assertEqual(got.count(FLAG), 2)
        # Never translated: no substitute spelling is inserted.
        self.assertNotIn("-fdiagnostics-as-json", got)

    def test_positive_all_doors_mirror_exact_token(self):
        self.assertIn(FLAG, argv_mod._FRONTEND_F)
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        door = ghcd[ghcd.index("frontendFlag a ="):]
        self.assertIn(f'"{FLAG}"', door.split("#else")[0])

    def test_positive_pinned_session_registers_flag(self):
        session = (ad.PINNED_SOURCE
                   / "compiler/GHC/Driver/Session.hs")
        if not session.is_file():
            self.skipTest("pinned source not present")
        text = session.read_text(encoding="utf-8")
        self.assertIn('make_dep_flag defGhcFlag "ddump-json"', text)
        self.assertIn("(setDumpFlag Opt_D_dump_json)", text)

    def test_negative_payloads_near_misses_refuse_both_doors(self):
        for tok in (FLAG + "=1", FLAG + "=true", FLAG + "x",
                    "-ddump-jso", "-ddump-jsons", "-fno-ddump-json",
                    "-ddump_json"):
            with self.subTest(tok=tok):
                with self.assertRaises(ad.AdapterError):
                    ad.compile_arguments(["-c", "M.hs", tok])
                with self.assertRaises(ValueError):
                    argv_mod.production_argv(
                        ["-c", "Main.hs", tok], self.boot)


CAPTURE = ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs"
PINNED_GOLDENS = (Path(os.environ.get("GHC_SRC", str(ad.PINNED_SOURCE)))
                  / "testsuite/tests/driver")
FIRST_LINE = (
    '{"span":null,"doc":"-ddump-json is deprecated: Use '
    '`-fdiagnostics-as-json` instead","messageClass":'
    '"MCDiagnostic SevWarning WarningWithFlags '
    'Opt_WarnDeprecatedFlags :| [] Just GHC-53692"}')


def _golden_first(name):
    path = PINNED_GOLDENS / name
    if not path.is_file():
        raise unittest.SkipTest(f"pinned golden not present: {path}")
    lines = [line for line in path.read_text().splitlines() if line.strip()]
    if not lines:
        raise AssertionError(f"pinned golden empty: {path}")
    return lines[0]


def _json_lines(data):
    text = data.decode("utf-8", "replace")
    return [line for line in text.splitlines() if line.startswith("{")]


class DdumpJsonCaptureWarnsSourcePin(unittest.TestCase):
    """Source pins for the dynamic-flag-warnings print (no compiler)."""

    def setUp(self):
        self.cap = CAPTURE.read_text()

    def test_regression_dynamic_warnings_not_discarded(self):
        # Before the fix the third parse component was bound as
        # _warns and dropped; the pinned Main.hs print must run
        # before dependency analysis or compilation.
        self.assertNotIn("_warns", self.cap)
        self.assertIn("G.parseDynamicFlags", self.cap)
        self.assertIn("printOrThrowDiagnostics", self.cap)
        region = self.cap[self.cap.index("G.parseDynamicFlags"):]
        self.assertLess(region.index("G.parseDynamicFlags"),
                        region.index("printOrThrowDiagnostics"))
        self.assertLess(region.index("printOrThrowDiagnostics"),
                        region.index("G.depanalE"))

    def test_positive_pinned_call_shape_once_with_parsed_flags(self):
        # Exactly one call site besides the import, built from the
        # parsed flags exactly as pinned ghc/Main.hs builds it.
        self.assertEqual(
            self.cap.count("liftIO $ printOrThrowDiagnostics"), 1)
        call = self.cap[self.cap.index("printOrThrowDiagnostics"):]
        self.assertIn("setLogFlags (hsc_logger env0) (initLogFlags df1)",
                      call)
        self.assertIn("initPrintConfig df1", call)
        self.assertIn("initDiagOpts df1", call)
        self.assertIn("GhcDriverMessage <$> dynWarns", call)
        # Session set to parsed flags first, so the existing
        # handleSourceError reporter (printException) also sees
        # parsed logger/dflags on the -Werror throw path.
        self.assertLess(self.cap.index("G.parseDynamicFlags"),
                        self.cap.index("G.setSessionDynFlags"))
        region = self.cap[self.cap.index("G.parseDynamicFlags"):]
        self.assertLess(region.index("G.setSessionDynFlags"),
                        region.index("printOrThrowDiagnostics"))

    def test_negative_no_synthesized_or_duplicate_warning(self):
        # The warning text/code is never fabricated in Haskell and
        # no second printer is added beside the pinned call: the
        # -Werror SourceError goes through the existing reporter.
        self.assertNotIn("53692", self.cap)
        self.assertNotIn("printMessages", self.cap)
        self.assertIn("G.handleSourceError reportSourceError", self.cap)
        self.assertIn("G.printException err", self.cap)

    def test_positive_pinned_goldens_share_first_line(self):
        # Both upstream goldens open with the exact deprecation
        # JSON line (skips when the pinned tree is absent).
        self.assertEqual(_golden_first("json2.stderr"), FIRST_LINE)
        self.assertEqual(_golden_first("json_dump.stderr"), FIRST_LINE)


class DdumpJsonCaptureWarnsInstalled(InstalledCompilerFixture):
    """Installed lane: dynamic flag warnings print once, first."""

    def _run(self, land, args):
        if self.hits.exists():
            self.hits.unlink()
        res = subprocess.run([str(self.ghc), *args], cwd=land,
                             env=self.child, timeout=900,
                             capture_output=True)
        self.assertFalse(self.hits.exists())
        return res

    def _argv(self, tail):
        return ["--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar")] + list(tail)

    def _count_53692(self, res):
        both = res.stdout + res.stderr
        return both.count(b"GHC-53692"), both

    def test_regression_deprecated_flag_command_line_span(self):
        # driver/T12056c. The diagnostic must come from the command
        # line, even when an OPTIONS_GHC pragma issues the same warning.
        land = self.workdir("flag-commandline")
        res = self._run(land, ["--make", *self._argv([
            "-v0", "-c", "Hello.hs", "-w", "-Wdeprecated-flags",
            "-XOverlappingInstances"])])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(res.stderr.count(b"GHC-53692"), 1, res.stderr)
        self.assertIn(b"on the commandline: warning: [GHC-53692]", res.stderr)
        self.assertNotIn(b"<no location info>", res.stderr)

    def test_positive_pragma_retains_its_own_span(self):
        land = self.workdir("flag-pragma")
        (land / "Hello.hs").write_text(
            "{-# LANGUAGE OverlappingInstances #-}\nmodule Hello where\n")
        res = self._run(land, ["--make", *self._argv([
            "-v0", "-c", "Hello.hs", "-Wdeprecated-flags"])])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertRegex(res.stderr, rb"Hello[.]hs:1:[0-9]+: warning: \[GHC-53692\]")
        self.assertNotIn(b"on the commandline", res.stderr)

    def test_negative_command_line_flag_werror(self):
        land = self.workdir("flag-fatal")
        res = self._run(land, ["--make", *self._argv([
            "-v0", "-c", "Hello.hs", "-Werror=deprecated-flags",
            "-XOverlappingInstances"])])
        self.assertNotEqual(res.returncode, 0)
        self.assertEqual(res.stderr.count(b"GHC-53692"), 1, res.stderr)
        self.assertIn(b"on the commandline: error: [GHC-53692]", res.stderr)
        self.assertEqual(list(land.glob("*.jar")), [])

    def test_regression_installed_json2_first_line_is_53692(self):
        land = self.workdir("json71json2")
        res = self._run(land, self._argv(
            ["-c", "Hello.hs", "-ddump-types", FLAG,
             "-Wno-unsupported-llvm-version"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        # The testsuite combines both streams in its stderr golden.
        # Pinned GHC writes the legacy JSON to stdout.
        self.assertEqual(res.stderr, b"")
        out_json = _json_lines(res.stdout)
        self.assertTrue(out_json, res.stdout[-1000:])
        self.assertEqual(out_json[0], _golden_first("json2.stderr"))
        self.assertEqual(out_json[0], FIRST_LINE)
        count, both = self._count_53692(res)
        self.assertEqual(count, 1, both[-1000:])
        self.assertIn(b"TYPE SIGNATURES", both)

    def test_regression_installed_json_dump_first_line_is_53692(self):
        land = self.workdir("json71dump")
        (land / "Hello.hs").write_text(
            "module Main where\nx :: a -> a\nx = 5\n")
        res = self._run(land, self._argv(["-c", "Hello.hs", FLAG]))
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        # The testsuite combines both streams in its stderr golden.
        # Pinned GHC writes the legacy JSON to stdout.
        self.assertEqual(res.stderr, b"")
        out_json = _json_lines(res.stdout)
        self.assertTrue(out_json, res.stdout[-1000:])
        self.assertEqual(out_json[0], _golden_first("json_dump.stderr"))
        self.assertEqual(out_json[0], FIRST_LINE)
        count, both = self._count_53692(res)
        self.assertEqual(count, 1, both[-1000:])
        self.assertIn(b"No instance", both)
        self.assertEqual(list(land.rglob("*.jar")), [])

    def test_positive_installed_suppression_drops_53692(self):
        # -Wno-deprecated-flags: pinned filtering drops the
        # warning; remaining JSON dumps still print, rc stays 0.
        land = self.workdir("json71suppress")
        res = self._run(land, self._argv(
            ["-c", "Hello.hs", "-ddump-types", FLAG,
             "-Wno-deprecated-flags"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        count, both = self._count_53692(res)
        self.assertEqual(count, 0, both[-1000:])
        self.assertIn(b"TYPE SIGNATURES", both)

    def test_negative_installed_werror_makes_53692_fatal_once(self):
        # -Werror: the pinned printer throws, the runGhc source
        # reporter prints the fatal warning exactly once, no jar.
        land = self.workdir("json71werror")
        res = self._run(land, self._argv(
            ["-c", "Hello.hs", FLAG, "-Werror"]))
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        count, both = self._count_53692(res)
        self.assertEqual(count, 1, both[-1000:])
        self.assertEqual(list(land.rglob("*.jar")), [])

    def test_negative_installed_malformed_flag_never_prints_53692(self):
        # -ddump-json=1 is malformed: flag parsing fails before
        # any dynamic warnings exist, so no 53692 line appears.
        land = self.workdir("json71malformed")
        res = self._run(land, self._argv(
            ["-c", "Hello.hs", FLAG + "=1"]))
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        count, both = self._count_53692(res)
        self.assertEqual(count, 0, both[-1000:])
        self.assertEqual(list(land.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
