#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Native driver core audit triad (INV-QUAL-007).

Covers the ``native-hs/driver/`` audit slice (``NofibScalingRunner.hs``
excluded): a fail-closed ``size`` parse in ``StackageSnapshotModel`` plus
the mechanical ``Note`` cross-reference graph.

* regression: the exact corrupt ``size`` lexemes (``1.5``, ``-``) that the
  hand lexer admits into ``JNum`` crashed ``parseEntry`` via partial
  ``read`` (``Prelude.read: no parse``, nonzero exit) before the fix;
  they must now refuse deterministically with ``Left "entry.size"``.
* positive (+): valid boundary and real-corpus inputs across the repaired
  path -- present / null / absent sizes, ``0``, ``2^31 - 1``, a
  beyond-64-bit integer, multi-package canonical emission (sorted by
  ``(name, version)``), and emit/parse/emit round-trip stability.
* negative (-): malformed inputs fail closed deterministically -- a
  fraction, a dangling minus, a truncated document, non-JSON input, and
  a structurally valid but wrong-typed ``size`` never crash and never
  emit a partial record.
* audit: the lint oracle reports zero ``note-duplicate`` findings in
  scope, no lowercase ``see Note`` cross-references remain, and every
  targetless ``See Note`` resolves to a same-file definition (the one
  known cross-module reference is allowlisted with its definition
  site); the repaired module carries no partial ``read`` (the one
  surviving ``!!`` is the audited-total hex indexer) and rebuilds
  warning-clean under the strict flag set.
"""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
LINT = ROOT / "scripts" / "lint_ghc_quality.py"
BUILD_ROOT = ROOT / ".build" / "driver-core-audit-pytest"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# Titles whose definition provably lives outside the scanned roots are
# not dangling: the full-tree run resolves them (see the lane report).
KNOWN_CROSS_MODULE_NOTES = {
    "Canonical Worker Disambiguation": "native-hs/mstg/StgMultiTargetPipeline.hs",
}

PROBE_SRC = """-- Probe for test_driver_core_audit_triad.py (generated into .build,
-- never committed): strict -Wall -Werror parse/round-trip harness
-- over StackageSnapshotModel.
module Main (main) where

import StackageSnapshotModel (emitSnapshotJson, parseSnapshotJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["parse", path] -> do
      doc <- readFile path
      case parseSnapshotJson doc of
        Left why -> putStrLn ("REFUSE:" ++ why)
        Right snap -> putStrLn ("ACCEPT:" ++ emitSnapshotJson snap)
    ["roundtrip", path] -> do
      doc <- readFile path
      case parseSnapshotJson doc of
        Left why -> putStrLn ("REFUSE:" ++ why)
        Right snap ->
          let once = emitSnapshotJson snap
          in case parseSnapshotJson once of
            Left why2 -> putStrLn ("ROUNDTRIP-REPARSE-REFUSED:" ++ why2)
            Right snap2 ->
              let twice = emitSnapshotJson snap2
              in if twice == once
                then putStrLn ("ROUNDTRIP-OK:" ++ once)
                else putStrLn ("ROUNDTRIP-MISMATCH:" ++ once ++ " <> " ++ twice)
    _ -> do
      hPutStrLn stderr "usage: probe parse|roundtrip <path>"
      exitFailure
"""


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def macos_sdkroot() -> str | None:
    # Hosts without a default `xcrun` SDK (plain CLT installs) cannot link
    # `-liconv` unless clang gets an explicit sysroot; Linux runners need
    # nothing. Resolve once so the strict build stays portable.
    try:
        proc = subprocess.run(
            ["xcrun", "--show-sdk-path"],
            capture_output=True,
            text=True,
            timeout=30,
        )
    except OSError:
        proc = None
    if proc is not None and proc.returncode == 0 and proc.stdout.strip():
        return proc.stdout.strip()
    for candidate in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(candidate).is_dir():
            return candidate
    return None


def build_probe() -> Path:
    srcdir = BUILD_ROOT / "src"
    objdir = BUILD_ROOT / "obj"
    srcdir.mkdir(parents=True, exist_ok=True)
    objdir.mkdir(parents=True, exist_ok=True)
    main_hs = srcdir / "ProbeMain.hs"
    main_hs.write_text(PROBE_SRC, encoding="utf-8")
    binary = BUILD_ROOT / "driver-core-audit-probe"
    cmd = [
        ghc_binary(),
        "--make",
        *STRICT_FLAGS,
        "-i" + str(DRIVER),
        "-outputdir",
        str(objdir),
        "-o",
        str(binary),
        str(main_hs),
    ]
    sdk = macos_sdkroot()
    if sdk is not None:
        cmd.extend(["-optl-isysroot", "-optl" + sdk])
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=240)
    if proc.returncode != 0:
        raise AssertionError(
            "strict probe build failed (this doubles as the -Wall -Werror "
            "gate for the repaired module):\n" + proc.stderr[-4000:]
        )
    return binary


def entry(name, version, size_json, hashkind="none", source="snapshot-nightly"):
    return (
        '{"name":"'
        + name
        + '","version":"'
        + version
        + '","hashKind":"'
        + hashkind
        + '","hash":"h","size":'
        + size_json
        + ',"source":"'
        + source
        + '","url":null}'
    )


def snapshot_doc(packages):
    return (
        '{"name":"s","upstream":"u","compiler":"ghc-9.14","packages":['
        + ",".join(entry(n, v, s) for (n, v, s) in packages)
        + "]}"
    )


def snapshot_emit(packages):
    ordered = sorted(packages, key=lambda p: (p[0], p[1]))
    return (
        '{"name":"s","upstream":"u","compiler":"ghc-9.14","packageCount":'
        + str(len(packages))
        + ',"packages":['
        + ",".join(entry(n, v, s) for (n, v, s) in ordered)
        + "]}"
    )


class DriverCoreAuditTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.probe = build_probe()
        cls.cases = BUILD_ROOT / "cases"
        cls.cases.mkdir(parents=True, exist_ok=True)

    def run_probe(self, mode, doc):
        case = self.cases / ("case-%06d.json" % (self._case_no(),))
        case.write_text(doc, encoding="utf-8")
        proc = subprocess.run(
            [str(self.probe), mode, str(case)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        return proc

    _counter = 0

    @classmethod
    def _case_no(cls):
        cls._counter += 1
        return cls._counter

    def assert_fail_closed(self, proc, refusal):
        self.assertEqual(
            proc.returncode,
            0,
            "probe crashed instead of refusing: " + proc.stderr[-2000:],
        )
        self.assertTrue(
            proc.stdout.startswith("REFUSE:" + refusal),
            "expected REFUSE:%s, got: %s%s"
            % (refusal, proc.stdout[:200], proc.stderr[-500:]),
        )
        self.assertNotIn("Prelude.read", proc.stderr)
        self.assertNotIn("no parse", proc.stderr)

    # -- regression: exact pre-fix crash inputs -------------------------

    def test_regression_fractional_size_refuses(self):
        proc = self.run_probe("parse", snapshot_doc([("p", "1", "1.5")]))
        self.assert_fail_closed(proc, "entry.size")

    def test_regression_dangling_minus_size_refuses(self):
        proc = self.run_probe("parse", snapshot_doc([("p", "1", "-")]))
        self.assert_fail_closed(proc, "entry.size")

    # -- positive: valid boundary and corpus inputs ----------------------

    def test_positive_size_variants_roundtrip(self):
        packages = [
            ("p-zero", "1", "0"),
            ("p-small", "1", "123"),
            ("p-max31", "1", "2147483647"),
            ("p-huge", "1", "123456789012345678901234567890"),
            ("p-null", "1", "null"),
        ]
        proc = self.run_probe("roundtrip", snapshot_doc(packages))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertTrue(
            proc.stdout.startswith("ROUNDTRIP-OK:"),
            "round trip failed: " + proc.stdout[:300],
        )
        self.assertEqual(
            proc.stdout[len("ROUNDTRIP-OK:"):].strip(),
            snapshot_emit(packages),
        )

    def test_positive_absent_size_and_canonical_order(self):
        doc = (
            '{"name":"s","upstream":"u","compiler":"ghc-9.14","packages":['
            + entry("b", "2.0", "7")
            + ","
            + '{"name":"a","version":"1.0","hashKind":"none","hash":"h",'
            + '"source":"snapshot-nightly","url":null}'
            + "]}"
        )
        proc = self.run_probe("roundtrip", doc)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertTrue(
            proc.stdout.startswith("ROUNDTRIP-OK:"),
            "round trip failed: " + proc.stdout[:300],
        )
        emitted = proc.stdout[len("ROUNDTRIP-OK:"):].strip()
        self.assertEqual(
            emitted,
            '{"name":"s","upstream":"u","compiler":"ghc-9.14",'
            '"packageCount":2,"packages":['
            + entry("a", "1.0", "null")
            + ","
            + entry("b", "2.0", "7")
            + "]}",
        )

    # -- negative: corrupt inputs fail closed ----------------------------

    def test_negative_truncated_document_refuses(self):
        proc = self.run_probe("parse", '{"name":"s","upstream"')
        self.assert_fail_closed(proc, "invalid JSON")

    def test_negative_non_json_refuses(self):
        proc = self.run_probe("parse", "not json at all")
        self.assert_fail_closed(proc, "invalid JSON")

    def test_negative_fractional_size_roundtrip_path_refuses(self):
        proc = self.run_probe("roundtrip", snapshot_doc([("p", "1", "1.5")]))
        self.assert_fail_closed(proc, "entry.size")

    def test_negative_wrong_typed_size_is_deterministic(self):
        # A present-but-wrong-typed size keeps the pre-existing lenient
        # contract (absent size); what matters is determinism: exit 0,
        # no exception, canonical null emission.
        proc = self.run_probe(
            "roundtrip", snapshot_doc([("p", "1", '""')])
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertTrue(
            proc.stdout.startswith("ROUNDTRIP-OK:"),
            "wrong-typed size broke determinism: " + proc.stdout[:300],
        )
        self.assertIn('"size":null', proc.stdout)
        self.assertNotIn("Prelude.read", proc.stderr)

    # -- audit: lint oracle and xref graph --------------------------------

    def lint_findings(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "lint.json"
            proc = subprocess.run(
                [sys.executable, str(LINT), "--json", str(out), str(DRIVER)],
                capture_output=True,
                text=True,
                timeout=120,
            )
            payload = json.loads(out.read_text(encoding="utf-8"))
        return payload["findings"]

    def test_audit_no_duplicate_notes(self):
        dups = [
            f
            for f in self.lint_findings()
            if f["rule"] == "note-duplicate"
        ]
        self.assertEqual(dups, [])

    def test_audit_no_lowercase_see_notes(self):
        offenders = []
        for path in sorted(DRIVER.glob("*.hs")):
            if path.name == "NofibScalingRunner.hs":
                continue
            for lineno, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if re.search(r"see\s+'?Note\s*\[", line) and not re.search(
                    r"See\s+Note\s*\[", line
                ):
                    offenders.append("%s:%d" % (path.name, lineno))
        self.assertEqual(offenders, [])

    def test_audit_targetless_refs_resolve_in_file(self):
        violations = []
        for path in sorted(DRIVER.glob("*.hs")):
            if path.name == "NofibScalingRunner.hs":
                continue
            lines = path.read_text(encoding="utf-8").splitlines()
            # Cross-references stay machine-readable on exactly one line:
            # a wrapped `in <target>` would not count as a target here.
            for lineno, line in enumerate(lines, 1):
                for match in re.finditer(
                    r"See\s+Note\s*\[([^\]\n]+)\](\s+in\s+(\S+))?", line
                ):
                    if match.group(3) is not None:
                        continue
                    title = match.group(1).strip()
                    if title in KNOWN_CROSS_MODULE_NOTES:
                        continue
                    defined = any(
                        ("Note [" + title + "]") in other
                        and "See Note [" not in other
                        for other in lines
                    )
                    if not defined:
                        violations.append(
                            "%s:%d: See Note [%s]" % (path.name, lineno, title)
                        )
        self.assertEqual(violations, [])

    def test_audit_repaired_module_has_no_crashable_read(self):
        # The defect class is gone: no partial `read` remains in the
        # repaired module. The single surviving `!!` is the audited-total
        # hex-digit indexer (`h !! (n mod 16)` over a 16-char literal),
        # which the triad pins so any new partial forces re-audit.
        partials = [
            (f["name"], f["line"])
            for f in self.lint_findings()
            if f["rule"] == "partial"
            and f["path"].endswith("StackageSnapshotModel.hs")
        ]
        self.assertEqual([name for (name, _) in partials], ["!!"])


if __name__ == "__main__":
    unittest.main()


