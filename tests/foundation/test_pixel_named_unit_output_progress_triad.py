#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Named-unit explicit-output hidden progress triad.

Regression: a named-unit ``--make`` link under ``-fhide-source-paths``
(``multipleHomeUnits_single3``/``single4`` shapes: ``c/C.hs -o ./c/C
-this-unit-id c``) emits the paren-less ``[1 of 1] Compiling Main``
line.  ``_align_make_progress`` recognised only the parenthesised
``Compiling Main ( src.hs, obj.o )`` line and derived the link name
from the object stem, so the explicit output was lost and no link
step was counted, giving ``[1 of 1]`` where upstream pins
``[1 of 2] Compiling Main`` then ``[2 of 2] Linking ./c/C``.

Positive (+): the paren-less lane bridges only on success with the
exact explicit ``-o`` value really published as a file under the
current directory (both ``-o <v>``/``-this-unit-id <u>`` and joined
``-o<v>``/``-this-unit-id=<u>`` spellings), counting the link step
and naming that exact output.

Negative (-): failure, success without a published file, a
published directory, ``-c``/``-no-link``, ``-working-dir``, two
``-o`` words, an unnamed unit, a missing ``-fhide-source-paths``, the
implicit auto-link shape, and hidden ``Main.Sub`` all stay
byte-identical with no ``Linking`` line.  Behavioural via
``run_compiler_and_forward`` only; the old parenthesised lane is
covered by the rn256/argv303 triads and is untouched here."""
from __future__ import annotations
import io, os, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402

HIDDEN = b"[1 of 1] Compiling Main\n"
ARGV = ["ghc", "--make", "--target=jvm", "--rts-abi=production",
        "--entry", "main", "-O0", "-fhide-source-paths", "c/C.hs",
        "-o", "./c/C", "-this-unit-id", "c"]


class Cap:
    def __init__(self): self.buffer = io.BytesIO()


class NamedUnitProgressTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self._cwd = os.getcwd()
        self.addCleanup(os.chdir, self._cwd)
        os.chdir(self._tmp.name)

    def forward(self, out=HIDDEN, err=b"", rc=0, argv=None, publish=None,
                publish_dir=None):
        def fake_run(_argv, **_kw):
            if publish:
                p = Path(publish); p.parent.mkdir(parents=True, exist_ok=True)
                p.write_bytes(b"published\n")
            if publish_dir:
                Path(publish_dir).mkdir(parents=True, exist_ok=True)
            return subprocess.CompletedProcess(list(argv or ARGV), rc,
                                               stdout=out, stderr=err)
        co, ce = Cap(), Cap()
        with mock.patch.object(adapter.subprocess, "run", side_effect=fake_run), \
                mock.patch.object(sys, "stdout", co), \
                mock.patch.object(sys, "stderr", ce):
            got = adapter.run_compiler_and_forward(list(argv or ARGV), {})
        return got, co.buffer.getvalue(), ce.buffer.getvalue()

    def test_regression_named_unit_hidden_progress_bumps_and_links_exact(self):
        rc, out, err = self.forward(publish="./c/C")
        self.assertEqual(rc, 0)
        self.assertEqual(out, b"[1 of 2] Compiling Main\n"
                              b"[2 of 2] Linking ./c/C\n")
        self.assertEqual(err, b"")

    def test_positive_joined_output_and_unit_spellings(self):
        argv = ["ghc", "--make", "-fhide-source-paths", "d/C.hs",
                "-o./d/D", "-this-unit-id=d"]
        rc, out, err = self.forward(argv=argv, publish="./d/D")
        self.assertEqual(rc, 0)
        self.assertEqual(out, b"[1 of 2] Compiling Main\n"
                              b"[2 of 2] Linking ./d/D\n")
        self.assertEqual(err, b"")

    def test_positive_multimodule_hidden_progress_counts_link_last(self):
        dirty = b"[1 of 2] Compiling Dep\n[2 of 2] Compiling Main\n"
        _, out, err = self.forward(out=dirty, publish="./c/C")
        self.assertEqual(out, b"[1 of 3] Compiling Dep\n"
                              b"[2 of 3] Compiling Main\n"
                              b"[3 of 3] Linking ./c/C\n")
        self.assertEqual(err, b"")

    def test_negative_failure_emits_no_link_step(self):
        rc, out, err = self.forward(rc=1, publish="./c/C")
        self.assertEqual(rc, 1)
        self.assertEqual((out, err), (HIDDEN, b""))

    def test_negative_success_without_publication_is_identity(self):
        rc, out, err = self.forward(publish=None)
        self.assertEqual(rc, 0)
        self.assertEqual((out, err), (HIDDEN, b""))

    def test_negative_published_directory_is_not_a_link(self):
        rc, out, err = self.forward(publish_dir="./c/C")
        self.assertEqual((out, err), (HIDDEN, b""))

    def test_negative_compile_only_and_no_link_shapes_identity(self):
        # -c strips progress before alignment (W299); -no-link keeps
        # the line but must not count or emit a link step.
        for extra, want in ((["-c"], b""), (["-no-link"], HIDDEN)):
            with self.subTest(extra=extra):
                rc, out, err = self.forward(argv=[*ARGV, *extra],
                                            publish="./c/C")
                self.assertEqual((out, err), (want, b""))

    def test_negative_unrelated_shapes_identity(self):
        cases = {
            "working_dir": [*ARGV, "-working-dir", "sub"],
            "two_outputs": [*ARGV, "-o", "./c/Other"],
            "unnamed": [t for i, t in enumerate(ARGV) if t not in
                        ("-this-unit-id", "c")],
            "paths_shown": [t for t in ARGV if t != "-fhide-source-paths"],
            "implicit_entry_only": ["ghc", "--make", "--entry", "main",
                                    "-fhide-source-paths", "c/C.hs",
                                    "-this-unit-id", "c"],
            "auto_link": [*ARGV, "--testsuite-auto-link"],
        }
        for name, argv in cases.items():
            with self.subTest(shape=name):
                _, out, err = self.forward(argv=argv, publish="./c/C")
                self.assertEqual((out, err), (HIDDEN, b""))

    def test_regression_unit_pair_operands_are_not_outputs(self):
        # -optc/-outputdir operands are claimed by pinned GHC exactly
        # as _production_flag_positions hides them: an operand spelled
        # -o... must neither duplicate a real -o (losing the bridge)
        # nor supply a fabricated one (inventing a Linking line).
        argv = [*ARGV, "-optc", "-o./c/Other"]
        _, out, err = self.forward(argv=argv, publish="./c/C")
        self.assertEqual(out, b"[1 of 2] Compiling Main\n"
                              b"[2 of 2] Linking ./c/C\n")
        self.assertEqual(err, b"")

    def test_positive_benign_unit_pair_operand_keeps_bridge(self):
        argv = [*ARGV, "-optc", "-O2"]
        _, out, err = self.forward(argv=argv, publish="./c/C")
        self.assertEqual(out, b"[1 of 2] Compiling Main\n"
                              b"[2 of 2] Linking ./c/C\n")
        self.assertEqual(err, b"")

    def test_negative_operand_spoofed_outputs_identity(self):
        cases = {
            "optc_joined_operand": ["ghc", "--make",
                                    "-fhide-source-paths", "c/C.hs",
                                    "-this-unit-id", "c",
                                    "-optc", "-o./c/C"],
            "outputdir_operand_dash_o": ["ghc", "--make",
                                          "-fhide-source-paths", "c/C.hs",
                                          "-this-unit-id", "c",
                                          "-outputdir", "-o", "./c/C"],
            "trailing_unit_id_no_operand": ["ghc", "--make",
                                             "-fhide-source-paths", "c/C.hs",
                                             "-o", "./c/C",
                                             "-this-unit-id"],
        }
        for name, argv in cases.items():
            with self.subTest(shape=name):
                _, out, err = self.forward(argv=argv, publish="./c/C")
                self.assertEqual((out, err), (HIDDEN, b""))

    def test_negative_hidden_main_sub_is_not_main(self):
        line = b"[1 of 1] Compiling Main.Sub\n"
        _, out, err = self.forward(out=line, publish="./c/C")
        self.assertEqual((out, err), (line, b""))


if __name__ == "__main__":
    unittest.main()
