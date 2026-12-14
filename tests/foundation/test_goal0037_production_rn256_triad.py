#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 rn256 triad: adapter-generated ``--make`` progress bytes.

Regression: the capture lane's hidden temporary object
(``/private/tmp/.../obj/Main.o``) leaked into the emitted
``Compiling Main`` progress line, and the synthesised ``Linking``
line added a blank line on top of the warning's own trailing blank
(tem250 ``rn039``: one blank expected around the diagnostic, two
emitted after it).  Root cause is the progress generator in
``_align_make_progress``: its stem rewrite declined
directory-carrying objects, and it unconditionally prefixed the
``Linking`` line with ``\\n``.
Positive (+): only seam-generated objects rewrite -- the capture
lane's ``.../ghc-capture-<random>/obj/<module>.o`` to the
source-derived object (suffix swap in place, directory kept:
``src-exe/Main.hs`` -> ``src-exe/Main.o``), and bare basename
objects by the pre-existing stem rule; clean links emit
``Linking`` directly after progress (``T5243`` shape), and a
diagnostic keeps its exact bytes -- its trailing blank already
separates the link step, as in the stock ``ffi012`` /
``T23829_tardy`` goldens.
Negative (-): failed compiles synthesise no ``Linking`` line and
append nothing to the diagnostic; ``.o-boot`` objects,
non-``.hs``/non-``.o`` pairs, and every non-capture
directory-carrying object (genuine ``-outputdir`` paths and
lookalikes alike) pass through byte-identical; ``-v0`` strips
progress and synthesises nothing.  Residual: genuine
directory-carrying progress from non-capture lanes is not
relabelled.  Behavioural via ``run_compiler_and_forward`` only;
no warning byte is normalised."""
from __future__ import annotations
import io, subprocess, sys, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402

WARN = (b"rn039.hs:6:20: warning: [GHC-63397] [-Wname-shadowing (in -Wall)]\n"
        b"    This binding for \xe2\x80\x98-\xe2\x80\x99 shadows the existing binding\n"
        b"      imported from \xe2\x80\x98Prelude\xe2\x80\x99 at rn039.hs:2:8-11\n"
        b"      (and originally defined in \xe2\x80\x98GHC.Internal.Num\xe2\x80\x99)\n"
        b"\n")
TEMP_MAIN = (b"[1 of 1] Compiling Main             "
             b"( rn039.hs, /private/tmp/ghc-capture-x/obj/Main.o )\n")
ARGV = ["ghc", "--make", "--target=jvm", "rn039.hs", "-o", "rn039"]


class Cap:
    def __init__(self): self.buffer = io.BytesIO()


class Rn256Test(unittest.TestCase):
    def forward(self, out, err, rc=0, argv=None):
        proc = subprocess.CompletedProcess(list(argv or ARGV), rc,
                                           stdout=out, stderr=err)
        co, ce = Cap(), Cap()
        with mock.patch.object(adapter.subprocess, "run", return_value=proc), \
                mock.patch.object(sys, "stdout", co), \
                mock.patch.object(sys, "stderr", ce):
            got = adapter.run_compiler_and_forward(list(argv or ARGV), {})
        return got, co.buffer.getvalue(), ce.buffer.getvalue()

    def test_regression_temp_object_and_linking_newline_exact(self):
        rc, out, err = self.forward(TEMP_MAIN, WARN)
        self.assertEqual(rc, 0)
        self.assertEqual(out, b"[1 of 2] Compiling Main             "
                              b"( rn039.hs, rn039.o )\n")
        self.assertEqual(err, WARN + b"[2 of 2] Linking rn039\n")

    def test_positive_subdir_source_object_and_clean_link(self):
        dirty = (b"[1 of 1] Compiling Main ( src-exe/Main.hs, "
                 b"/private/tmp/g37-p250/tmp/ghc-capture-AbC123/obj/Main.o )\n")
        _, out, err = self.forward(dirty, b"")
        self.assertEqual(out, b"[1 of 2] Compiling Main "
                              b"( src-exe/Main.hs, src-exe/Main.o )\n"
                              b"[2 of 2] Linking Main\n")
        self.assertEqual(err, b"")

    def test_positive_multimodule_temp_objects_all_rewritten(self):
        out_in = (b"[1 of 2] Compiling Dep ( Dep.hs, /tmp/ghc-capture-a1/obj/Dep.o )\n"
                  b"[2 of 2] Compiling Main ( Main.hs, /tmp/ghc-capture-b2/obj/Main.o )\n")
        warn = b"Main.hs:1:1: warning: [GHC-00000] [-Wx]\n    body\n\n"
        _, out, err = self.forward(out_in, warn)
        self.assertEqual(out, b"[1 of 3] Compiling Dep ( Dep.hs, Dep.o )\n"
                              b"[2 of 3] Compiling Main ( Main.hs, Main.o )\n")
        self.assertEqual(err, warn + b"[3 of 3] Linking Main\n")

    def test_positive_depanal_diag_first_linking_after_progress(self):
        err_in = (b"<no location info>: warning: [GHC-42258] [-Wunused-packages]\n"
                  b"    -package foo\n\n")
        _, out, err = self.forward(TEMP_MAIN, err_in)
        self.assertEqual(err, err_in)
        self.assertEqual(out, b"[1 of 2] Compiling Main             "
                              b"( rn039.hs, rn039.o )\n[2 of 2] Linking rn039\n")

    def test_negative_failure_synthesises_no_linking_appends_nothing(self):
        rc, out, err = self.forward(TEMP_MAIN, WARN, rc=1)
        self.assertEqual(rc, 1)
        self.assertEqual(err, WARN)
        self.assertNotIn(b"Linking", out + err)
        self.assertEqual(out, b"[1 of 2] Compiling Main             "
                              b"( rn039.hs, rn039.o )\n")

    def test_negative_boot_and_non_object_pairs_pass_through(self):
        for line in (b"[1 of 1] Compiling Main ( Boot.hs, Boot.o-boot )\n",
                     b"[1 of 1] Compiling Main ( X.lhs, nothing )\n"):
            with self.subTest(line=line):
                _, out, err = self.forward(line, b"")
                self.assertIn(line.replace(b"[1 of 1]", b"[1 of 2]"), out)
                self.assertEqual(err, b"")

    def test_positive_old_basename_object_stem_rule(self):
        line = b"[1 of 1] Compiling Main ( DefaultImportFail01.hs, Main.o )\n"
        _, out, err = self.forward(line, WARN)
        self.assertEqual(out, b"[1 of 2] Compiling Main "
                              b"( DefaultImportFail01.hs, DefaultImportFail01.o )\n")
        self.assertEqual(err, WARN + b"[2 of 2] Linking DefaultImportFail01\n")

    def test_negative_non_capture_directory_objects_pass_through(self):
        objs = (b"/tmp/c/obj/Main.o", b"src-exe/Main.o",
                b"/private/tmp/ghc-capture-x/other/Main.o",
                b"/private/tmp/ghc-capture-/obj/Main.o",
                b"/private/tmp/ghc-capture-x/obj/sub/Main.o",
                b"/private/tmp/notghc-capture-x/obj/Main.o")
        for obj in objs:
            with self.subTest(obj=obj):
                line = b"[1 of 1] Compiling Main ( rn039.hs, " + obj + b" )\n"
                _, out, err = self.forward(line, WARN)
                self.assertEqual(out, line.replace(b"[1 of 1]", b"[1 of 2]"))
                self.assertEqual(err, WARN + b"[2 of 2] Linking rn039\n")

    def test_negative_v0_strips_progress_preserves_warning(self):
        _, out, err = self.forward(TEMP_MAIN, WARN, argv=[*ARGV, "-v0"])
        self.assertEqual(out, b"")
        self.assertEqual(err, WARN)


if __name__ == "__main__":
    unittest.main()
