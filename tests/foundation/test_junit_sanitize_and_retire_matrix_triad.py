#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: JUnit ANSI control-byte sanitization + matrix retirement.

Covers Batch 76 Slot 1 (``testsuite-pixel`` P1): upstream
``testsuite/driver/runtests.py`` running ``temurin-jar --way normal``
embeds captured compiler output verbatim in ``junit.xml``, and a
color-exercising test (``T24172``) leaves raw ANSI CSI bytes
(``ESC 0x1b``, e.g. the degenerate ``\\x1b[;1m``) in ``<failure>``
text.  Those bytes are illegal in XML 1.0, so a strict parse fails
with ``not well-formed (invalid token)`` and the whole ingest is lost.

* regression: the exact ``T24172`` ``\\x1b[;1m`` snippet fails a
  strict ``ET.parse`` (the pre-fix behavior) yet parses via
  ``parse_runtests_junit_with_details``; the retired
  ``run_full_testsuite_matrix.py`` CLI (``--help`` and campaign argv)
  refuses with exit 2 pointing at ``run_upstream_runtests.py``.
* positive (``+``): a multi-outcome JUnit file with ANSI color codes
  (plus NUL/VT/FF/BEL bytes) ingests cleanly into a ``temurin-jar`` /
  ``normal`` run with correct verdicts and ESC-free details.
* negative (``-``): truncated XML, mismatched closing tags, and a
  wrong root still fail closed with ``ValueError`` (sanitization never
  invents structure).
"""

import importlib.util
import io
import subprocess
import sys
import tempfile
import unittest
import xml.etree.ElementTree as ET
from contextlib import redirect_stderr
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


pixel = _load("testsuite_pixel_matrix")
runner = _load("run_full_testsuite_matrix")

# Exact incident shape: degenerate CSI ``ESC [ ; 1 m`` plus a normal
# ``ESC [ 0 m`` reset inside a ``<failure>`` body, as captured from
# ``T24172.hs`` compiler output in the 3.8 MB ``temurin-jar`` junit.
T24172_FAILURE_BODY = (
    b"T24172.hs:1:1: error:\n"
    b"    \x1b[;1mCould not find module \x1b[0mFoo\n"
)


def _junit_bytes(cases):
    """Assemble a ``<testsuites>`` document from ``(name, body)`` cases.

    ``body`` is ``None`` for a bare PASS testcase, ``"skipped"`` for a
    skipped one, ``(ftype, text_bytes)`` for a failure/error child, or
    raw bytes spliced verbatim (for malformed-document cases).
    """
    parts = [b'<?xml version="1.0" encoding="UTF-8"?>\n<testsuites>\n'
             b'<testsuite name="incident">']
    for name, body in cases:
        parts.append(b'<testcase classname="normal" name="%s(normal)">' % name)
        if body == "skipped":
            parts.append(b"<skipped/>")
        elif isinstance(body, tuple):
            ftype, text = body
            parts.append(b'<failure type="%s" message="oracle mismatch">'
                         % ftype)
            parts.append(text)
            parts.append(b"</failure>")
        parts.append(b"</testcase>")
    parts.append(b"</testsuite>\n</testsuites>\n")
    return b"".join(parts)


def _write(path, data):
    Path(path).write_bytes(data)
    return str(path)


def _catalog(*names, broken=()):
    by_id = {}
    for name in names:
        tid = "misc:%s" % name
        by_id[tid] = {"id": tid, "n": name, "s": "misc",
                      "r": "compile",
                      "g": ["expect_broken"] if name in broken else []}
    return by_id


class RegressionTest(unittest.TestCase):
    """Regression: the incident bytes failed pre-fix, parse post-fix."""

    def test_t24172_ansi_snippet_fails_strict_parse(self):
        # Anchor: the fixture is genuinely poisonous -- a strict parse
        # fails exactly as the incident reported (invalid token), so a
        # green ingest below proves the sanitizer did the work.
        with tempfile.TemporaryDirectory() as tmp:
            path = _write(Path(tmp) / "junit.xml",
                          _junit_bytes([(b"T24172", (b"FAIL", T24172_FAILURE_BODY))]))
            with self.assertRaises(ET.ParseError) as ctx:
                ET.parse(path)
            self.assertIn("invalid token", str(ctx.exception))

    def test_t24172_ansi_snippet_parses_with_sanitizer(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = _write(Path(tmp) / "junit.xml",
                          _junit_bytes([(b"T24172", (b"FAIL", T24172_FAILURE_BODY))]))
            entries = pixel.parse_runtests_junit_with_details(path)
            self.assertEqual([(t, w, r) for (_, t, w, r, _) in entries],
                             [("T24172", "normal", "FAIL")])
            detail = entries[0][4]
            self.assertIn("T24172.hs", detail)
            self.assertNotIn("\x1b", detail)

    def test_retired_runner_help_refuses_with_redirect(self):
        proc = subprocess.run(
            [sys.executable, "-B",
             str(SCRIPTS / "run_full_testsuite_matrix.py"), "--help"],
            capture_output=True, text=True, timeout=120, cwd=tempfile.gettempdir(),
            check=False)
        self.assertEqual(proc.returncode, 2)
        self.assertIn("retired", proc.stderr)
        self.assertIn("run_upstream_runtests.py", proc.stderr)

    def test_retired_runner_campaign_argv_refuses_without_side_effects(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out"
            buf = io.StringIO()
            with redirect_stderr(buf):
                rc = runner.main(["--catalog", str(Path(tmp) / "c.json"),
                                  "--target", "temurin-jar",
                                  "--compiler", "compiler",
                                  "--out-dir", str(out)])
            err = buf.getvalue()
            self.assertEqual(rc, 2)
            self.assertIn("retired", err)
            self.assertIn("run_upstream_runtests.py", err)
            self.assertIn("target_wrapper", err)
            self.assertFalse(out.exists(),
                             "retired CLI must not create an out dir")


class PositiveTest(unittest.TestCase):
    """Positive (+): dirty multi-outcome JUnit ingests into a run."""

    def test_multi_outcome_ansi_junit_ingests_cleanly(self):
        # PASS + FAIL(ANSI) + SKIPPED + expected-fail, with extra
        # control bytes (NUL/VT/FF/BEL) beyond bare ESC.
        dirty = (b"line1\x00\x07\x0b\x0c end\n"
                 b"\x1b[;1mred\x1b[0m tail")
        cases = [(b"T0001", None),
                 (b"T24172", (b"FAIL", T24172_FAILURE_BODY)),
                 (b"T0002", "skipped"),
                 (b"T0003", (b"Expected fail", dirty))]
        with tempfile.TemporaryDirectory() as tmp:
            junit = _write(Path(tmp) / "junit.xml", _junit_bytes(cases))
            by_id = _catalog("T0001", "T24172", "T0002", "T0003",
                             broken=("T0003",))
            runs = pixel.ingest_runtests(junit, by_id, summary_path=None,
                                         target="temurin-jar", way="normal",
                                         commit="abc123def456",
                                         timestamp="2026-11-29T00:00:00Z")
            self.assertEqual(len(runs), 1)
            run = runs[0]
            self.assertEqual(run["target"], "temurin-jar")
            self.assertEqual(run["way"], "normal")
            self.assertEqual(run["outcomes"],
                             {"misc:T0001": "PASS",
                              "misc:T24172": "FAIL",
                              "misc:T0002": "SKIPPED",
                              "misc:T0003": "EXPECTED_BROKEN"})
            for note in run["details"].values():
                for char in note:
                    self.assertTrue(char in "\t\n\r" or ord(char) >= 0x20,
                                    "control byte leaked: %r" % (char,))


class NegativeTest(unittest.TestCase):
    """Negative (-): genuinely malformed XML still fails closed."""

    def _refused(self, data):
        with tempfile.TemporaryDirectory() as tmp:
            path = _write(Path(tmp) / "junit.xml", data)
            with self.assertRaises(ValueError):
                pixel.parse_runtests_junit_with_details(path)

    def test_truncated_xml_fails_closed(self):
        self._refused(b'<testsuites><testsuite>'
                      b'<testcase classname="normal" name="T1(normal)"')

    def test_mismatched_closing_tag_fails_closed(self):
        self._refused(b'<?xml version="1.0"?>\n<testsuites>\n'
                      b'<testsuite>\n</testsuites>\n')

    def test_wrong_root_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = _write(Path(tmp) / "junit.xml", b"<html></html>")
            with self.assertRaises(ValueError) as ctx:
                pixel.parse_runtests_junit_with_details(path)
            self.assertIn("<html>", str(ctx.exception))

    def test_unknown_test_ids_still_fail_closed(self):
        # Sanitization must not swallow attribution errors: an
        # otherwise well-formed file with no catalog match refuses.
        with tempfile.TemporaryDirectory() as tmp:
            junit = _write(Path(tmp) / "junit.xml",
                           _junit_bytes([(b"NoSuchTest", None)]))
            with self.assertRaises(ValueError) as ctx:
                pixel.ingest_runtests(junit, _catalog("T0001"),
                                      summary_path=None, target="temurin-jar",
                                      way="normal", commit="abc123def456")
            self.assertIn("unknown runtests test IDs", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
