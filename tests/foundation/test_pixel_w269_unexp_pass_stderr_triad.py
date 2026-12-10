# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w269-01): unexpected-pass + stderr parity.

Merged temurin-jar audit: the 368 ``unexpected`` rows are the
pre-w265 ``req_th``/``have_interp`` misclassification (stale shards;
the gate itself is pinned by the w265 triad) -- but on a writable
top the runner staged nothing, so the gate never landed and
``config.have_th=True`` stayed inert. Fix: jar lanes force staging.

``stderr mismatch`` clusters fixed here: ``--make`` progress for an
executable (``Main``) root counts the link step in stock and names
the root object after its source file, while the installed CLI
prints module-count totals and ``Main.o``; a clean link lane also
prints ``Linking``. The adapter seam aligns exactly that shape.
``-fforce-recomp`` already rides in the pinned CLI but the adapter
refused it, replacing a real frontend diagnostic with its refusal.
"""
from __future__ import annotations
import importlib.util as _ilu
import inspect
import io
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]


def _load(name, rel):
    key = "w269_" + name
    spec = _ilu.spec_from_file_location(key, str(ROOT / rel))
    mod = _ilu.module_from_spec(spec); sys.modules[key] = mod
    spec.loader.exec_module(mod); return mod


adapter = _load("adapter", "scripts/ghc_testsuite_compiler_adapter.py")
runner = _load("runner", "scripts/run_upstream_runtests.py")
DIAG = b"Root.hs:5:8: error: [GHC-39999]\n    ambiguous\n"
MAIN_PROG = (b"[1 of 2] Compiling Dep          ( Dep.hs, Dep.o )\n"
             b"[2 of 2] Compiling Main         ( Root.hs, Main.o )\n")
NONMAIN_PROG = (b"[1 of 2] Compiling Dep          ( Dep.hs, Dep.o )\n"
                b"[2 of 2] Compiling Root       ( Root.hs, Root.o )\n")


def _fake(tmp, *, out=b"", err=b"", rc=0):
    fake = Path(tmp) / "hc"
    q = lambda b: b.decode().replace("'", "'\\''")  # noqa: E731
    fake.write_text("#!/bin/sh\nprintf '%s' '" + q(out) + "'\n"
                    "printf '%s' '" + q(err) + "' >&2\nexit "
                    + str(rc) + "\n", encoding="utf-8")
    fake.chmod(0o755)
    return str(fake)


def _forward(fake, argv):
    out, err = io.BytesIO(), io.BytesIO()
    with mock.patch.object(sys, "stdout", SimpleNamespace(buffer=out)):
        with mock.patch.object(sys, "stderr", SimpleNamespace(buffer=err)):
            rc = adapter.run_compiler_and_forward([fake, *argv], {})
    return rc, out.getvalue(), err.getvalue()


class Regression(unittest.TestCase):
    def test_main_root_progress_counts_link_and_source_stem(self):
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err = _forward(_fake(tmp, out=MAIN_PROG, err=DIAG, rc=1),
                                    ["--make", "Root"])
        self.assertEqual(rc, 1)
        self.assertEqual(out, MAIN_PROG.replace(b"of 2", b"of 3")
                         .replace(b"Main.o", b"Root.o"))
        self.assertEqual(err, DIAG)  # diagnostic bytes untouched

    def test_clean_main_link_appends_linking_after_diagnostics(self):
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err = _forward(
                _fake(tmp, out=MAIN_PROG, err=b"Root.hs:1:1: warning: w\n"),
                ["--make", "Root"])
        self.assertEqual(rc, 0)
        self.assertTrue(out.endswith(b"[2 of 3] Compiling Main"
                                     b"         ( Root.hs, Root.o )\n"))
        self.assertTrue(err.endswith(b"warning: w\n\n[3 of 3] Linking Root\n"))

    def test_force_recomp_rides(self):
        argv = adapter.compile_arguments(["-c", "M.hs", "-fforce-recomp"])
        self.assertIn("-fforce-recomp", argv)

    def test_jar_staging_forced_on_writable_top(self):
        self.assertIn("force", inspect.signature(
            runner.stage_writable_top).parameters)
        with tempfile.TemporaryDirectory() as tmp:
            top = Path(tmp) / "testsuite"; top.mkdir()
            (top / "x.txt").write_text("x")
            staged = runner.stage_writable_top(tmp, str(top), None,
                                               force=True)
        self.assertIsNotNone(staged)
        self.assertTrue((Path(staged) / "x.txt").is_file())


class Positive(unittest.TestCase):
    def test_non_main_root_progress_byte_identical(self):
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err = _forward(
                _fake(tmp, out=NONMAIN_PROG, err=DIAG, rc=1),
                ["--make", "Root"])
        self.assertEqual((rc, out, err), (1, NONMAIN_PROG, DIAG))

    def test_verbose_without_make_unchanged_no_linking(self):
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err = _forward(_fake(tmp, out=MAIN_PROG, rc=0),
                                    ["-v1", "Root.hs"])
        self.assertEqual((rc, out), (0, MAIN_PROG))

    def test_valid_main_is_still_rides(self):
        argv = adapter.compile_arguments(
            ["-o", "p", "Main.hs", "-main-is", "Main.main"])
        self.assertIn("Main.main", argv)


class Negative(unittest.TestCase):
    def test_compile_only_lane_never_aligns_or_links(self):
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err = _forward(_fake(tmp, out=MAIN_PROG, rc=0),
                                    ["--make", "-c", "Root"])
        self.assertEqual((rc, out), (0, MAIN_PROG))

    def test_unanchored_progress_mention_untouched(self):
        diag = b"saw [2 of 2] Compiling Main ( Root.hs, Main.o ) here\n"
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err = _forward(_fake(tmp, out=MAIN_PROG, err=diag, rc=1),
                                    ["--make", "Root"])
        self.assertEqual(err, diag)

    def test_force_staging_missing_tree_still_none(self):
        with tempfile.TemporaryDirectory() as tmp:
            self.assertIsNone(runner.stage_writable_top(
                tmp, str(Path(tmp) / "ghost"), None, force=True))


if __name__ == "__main__":
    unittest.main()
