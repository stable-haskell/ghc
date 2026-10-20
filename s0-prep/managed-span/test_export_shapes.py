#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pure route controls only: no compiler, export fixture or child process."""

import contextlib
import importlib.util
import io
import json
import sys
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

SPEC = importlib.util.spec_from_file_location(
    "s0_export_shapes", Path(__file__).with_name("check_export_shapes.py"))
checker = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(checker)


class ProducerRouteChecks(unittest.TestCase):
    def test_two_exact_producers(self):
        checker.check_producer(
            {"ghc": "9.14", "frontend": "ghc-jvm-frontend 0.1"}, "ordinary")
        checker.check_producer(
            {"ghc": "9.14", "frontend": "ghc-jvm-frontend 0.1 (conservative-jstg-only)"},
            "conservative-jstg-only")

    def test_routes_cannot_substitute_for_each_other(self):
        for route, wrong in (
                ("ordinary", "ghc-jvm-frontend 0.1 (conservative-jstg-only)"),
                ("conservative-jstg-only", "ghc-jvm-frontend 0.1")):
            with self.subTest(route=route), self.assertRaises(checker.Mismatch):
                checker.check_producer({"ghc": "9.14", "frontend": wrong}, route)

    def test_unknown_version_and_extra_fields_refuse(self):
        for value in (
                {"ghc": "9.15", "frontend": "ghc-jvm-frontend 0.1"},
                {"ghc": "9.14", "frontend": "arbitrary producer"},
                {"ghc": "9.14", "frontend": "ghc-jvm-frontend 0.1", "extra": True}):
            with self.subTest(value=value), self.assertRaises(checker.Mismatch):
                checker.check_producer(value, "ordinary")

    def test_missing_or_unknown_route_refuses_before_document_access(self):
        files = ["--unit", "main", "--o0", "/O0", "--o1", "/O1", "--o2", "/O2"]
        for selection in ([], ["--route", "automatic"]):
            with self.subTest(selection=selection), \
                    mock.patch.object(sys, "argv", ["check", *selection, *files]), \
                    mock.patch.object(Path, "resolve") as resolve, \
                    mock.patch.object(Path, "open") as opened, \
                    contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit) as refused:
                checker.main()
            self.assertEqual(refused.exception.code, 2)
            resolve.assert_not_called()
            opened.assert_not_called()

    def test_route_mismatch_is_fail_exit_not_unsupported(self):
        # Deliberately partial document: only the header is exercised. No
        # claim about full shape validity or the reachability checks follows.
        doc = {"format": "jstg", "version": "2.2-draft", "profile": checker.PROFILE,
               "producer": {"ghc": "9.14", "frontend": "ghc-jvm-frontend 0.1 (conservative-jstg-only)"}}
        argv = ["check", "--route", "ordinary", "--unit", "main",
                "--o0", "/O0", "--o1", "/O1", "--o2", "/O2"]
        error = io.StringIO()
        with mock.patch.object(sys, "argv", argv), \
                mock.patch.object(Path, "resolve", autospec=True, side_effect=lambda path, **_kw: path), \
                mock.patch.object(Path, "stat", return_value=SimpleNamespace(st_dev=1, st_ino=1)), \
                mock.patch.object(Path, "open", mock.mock_open(read_data=json.dumps(doc).encode())), \
                contextlib.redirect_stderr(error):
            self.assertEqual(checker.main(), 1)
        self.assertIn("FAIL export shape", error.getvalue())
        self.assertIn("producer/version or route mismatch", error.getvalue())


if __name__ == "__main__":
    unittest.main()
