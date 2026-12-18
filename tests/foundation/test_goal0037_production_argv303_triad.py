#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""argv303 superseded: plain explicit --make takes the auto-link lane.

Regression: bare explicit ``--make`` with no ``-o`` used to synthesize
``-c`` (argv303, with a synthesized ``-v1``), so a ``Main`` graph
never linked and an entry-less graph silently took the wrong lane.
Positive (+): plain ``--make`` now emits ``--entry main`` plus the
private ``--testsuite-auto-link`` trigger -- no synthesized ``-c``
or ``-v1``, no ``--testsuite-implicit-output`` -- preserving root
order and every user verbosity level, including ``-v0`` last.
Retained lanes keep their old translation: explicit ``-c``,
``-fno-code``, ``-o``, ``--entry``, ``-main-is`` (still link, still
implicit-output), ``-no-hs-main``, ``-this-unit-id``,
``-odir``/``--out-dir``, and a bare root with no ``--make``.
Negative (-): explicit ``-v0`` stays quiet, glued ``-v`` and
duplicate ``--make`` refuse, hand-supplied ``--testsuite-auto-link``
/ ``--testsuite-implicit-output`` markers refuse, explicit
``--make -no-link`` retains graph progress without creating a link, and the adapter's W269
alignment never fabricates a link step on the auto lane.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
AUTO = "--testsuite-auto-link"
IMPLICIT = "--testsuite-implicit-output"

class ProductionArgv303Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="argv303-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old = Path.cwd()
        self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        for name in ("Check07", "SafeLang12", "SafeLang12_A",
                     "overloadedrecfldsfail10", "Main"):
            (self.dir / f"{name}.hs").write_text(f"module {name} where\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def tail(self, args):
        got = self.translate(args)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        return got[5:]

    def single_shot_tail(self, args):
        got = self.translate(args)
        self.assertEqual(got[:4], PREFIX[1:] + [str(self.boot)])
        return got[4:]

    def test_regression_plain_make_takes_auto_link(self):
        # Post-adapter multimod shape: --make, no -c, no -o, no -v.
        flags = ["-O0", "-dcore-lint", "-fdiagnostics-color=never",
                 "-Werror=compat"]
        got = self.tail(["--make", *flags, "Check07"])
        self.assertEqual(got, ["--entry", "main", *flags, "Check07.hs", AUTO])
        self.assertEqual(got.count("--entry"), 1)
        self.assertEqual(got.count(AUTO), 1)
        self.assertNotIn("-c", got)
        self.assertNotIn("-v1", got)
        self.assertNotIn(IMPLICIT, got)
        stem = self.tail(["--make", "overloadedrecfldsfail10"])
        self.assertEqual(stem, ["--entry", "main",
                                "overloadedrecfldsfail10.hs", AUTO])
        safe = self.tail(["--make", "SafeLang12", "SafeLang12_A.hs"])
        self.assertEqual(safe, ["--entry", "main", "SafeLang12.hs",
                                "SafeLang12_A.hs", AUTO])

    def test_positive_user_level_link_and_entry_preserved(self):
        # A user level rides verbatim, never duplicated or synthesized.
        self.assertEqual(self.tail(["--make", "Main.hs", "-v1"]),
                         ["--entry", "main", "Main.hs", "-v1", AUTO])
        self.assertEqual(self.tail(["--make", "-v", "Main.hs"]),
                         ["--entry", "main", "-v", "Main.hs", AUTO])
        self.assertEqual(self.tail(["--make", "-v2", "-v2", "Main.hs"]),
                         ["--entry", "main", "-v2", "-v2", "Main.hs", AUTO])
        self.assertEqual(self.tail(["--make", "-c", "Main.hs"]),
                         ["-c", "Main.hs"])
        self.assertEqual(self.tail(["--make", "-o", "app.jar", "Main.hs"]),
                         ["--entry", "main", "-o", "app.jar", "Main.hs"])
        kept = self.tail(["--entry", "main", "Main.hs"])
        self.assertEqual(kept, ["--entry", "main", "Main.hs", IMPLICIT])
        self.assertNotIn(AUTO, kept)
        implicit = self.tail(["Main.hs", "-main-is", "Main.main"])
        self.assertEqual(implicit, ["--entry", "main", "Main.hs",
                                    "-main-is", "Main.main", IMPLICIT])
        self.assertNotIn(AUTO, implicit)
        self.assertNotIn("-v1", implicit)

    def test_positive_retained_compile_only_exclusions(self):
        # -no-hs-main / -this-unit-id / -odir / --out-dir keep the
        # old synthesized -c lane (with its one -v1), no auto marker.
        self.assertEqual(self.tail(["--make", "-no-hs-main", "Main.hs"]),
                         ["-c", "-v1", "-no-hs-main", "Main.hs"])
        self.assertEqual(
            self.tail(["--make", "-this-unit-id", "main", "Main.hs"]),
            ["-c", "-v1", "-this-unit-id", "main", "Main.hs"])
        self.assertEqual(self.tail(["--make", "-odir", "out", "Main.hs"]),
                         ["-c", "-v1", "-odir", "out", "Main.hs"])
        self.assertEqual(self.tail(["--make", "--out-dir", "out", "Main.hs"]),
                         ["-c", "-v1", "--out-dir", "out", "Main.hs"])
        self.assertEqual(self.tail(["--make", "-fno-code", "Main.hs"]),
                         ["-c", "-fno-code", "Main.hs"])
        self.assertEqual(self.tail(["Main.hs"]), ["-c", "Main.hs"])

    def test_negative_quiet_lanes_and_refusals(self):
        # -v0 rides verbatim on the auto lane; no synthesized -v1.
        self.assertEqual(self.tail(["--make", "-v0", "Main.hs"]),
                         ["--entry", "main", "-v0", "Main.hs", AUTO])
        # A later user -v0 stays last; only the user's -v1 is present.
        quiet = self.tail(["--make", "-v1", "-v0", "Check07"])
        self.assertEqual(quiet, ["--entry", "main", "-v1", "-v0",
                                 "Check07.hs", AUTO])
        self.assertEqual(quiet.count("-v1"), 1)
        # Bare -c is the plain one-shot lane; quiet user levels ride.
        self.assertEqual(self.single_shot_tail(["-c", "Main.hs"]),
                         ["-c", "Main.hs"])
        for args in (["--make", "-v01", "Main.hs"],
                     ["--make", "-v=1", "Main.hs"],
                     ["--make", "--make", "Main.hs"],
                     ["--make", IMPLICIT, "Main.hs"],
                     ["-c", "Main.hs", IMPLICIT + "=out"],
                     ["--make", AUTO, "Main.hs"],
                     ["--make", AUTO + "=x", "Main.hs"],
                     ["-c", "Main.hs", AUTO],
                     ["-no-link", "Main.hs"],
                     ["--make", "-no-link", "--entry", "main", "Main.hs"],
                     ["--make", "-no-link", "-main-is", "Main", "Main.hs"],
                     ["--make", "-no-link=true", "Main.hs"],
                     ["--make", "-no-link", "-o", "a.jar", "Main.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

    def test_regression_no_link_guard_from_harness_invocation(self):
        # Upstream T21866 declares Main. A successful graph load must
        # print the normal progress line and leave no executable.
        (self.dir / "T21866.hs").write_text("module Main where\nmain = print ()\n")
        raw = ["--make", "T21866", "-no-link"]
        forwarded = adapter.restore_no_link_make(raw, adapter.compile_arguments(raw))
        self.assertEqual(self.tail(forwarded), ["-c", "-v1", "-O0", "T21866.hs"])
        restored = adapter.restore_no_link_make(
            ["--make", "-no-link", "Main.hs"], ["-no-link", "Main.hs"])
        self.assertEqual(restored, ["--make", "-no-link", "Main.hs"])
        self.assertEqual(self.tail(restored), ["-c", "-v1", "Main.hs"])
        self.assertEqual(self.tail([*restored, "-v0"]), ["-c", "Main.hs", "-v0"])
        self.assertEqual(self.tail(["--make", "-c", "Main.hs", "-no-link"]),
                         ["-c", "Main.hs"])
        plain = adapter.restore_no_link_make(
            ["--make", "Main.hs"], ["Main.hs"])
        got = self.tail(plain)
        self.assertEqual(got, ["--entry", "main", "Main.hs", AUTO])

    def test_negative_w269_never_fabricates_linking_on_auto(self):
        progress = b"[1 of 1] Compiling Main ( Main.hs, Main.o )\n"
        for succeeded in (True, False):
            out, err = adapter._align_make_progress(
                progress, b"", ["exe", "--make", "--entry", "main", AUTO],
                succeeded)
            self.assertEqual((out, err), (progress, b""))
        # The legacy link lane keeps its W269 alignment unchanged.
        out, _ = adapter._align_make_progress(
            progress, b"", ["exe", "--make"], True)
        self.assertEqual(out, b"[1 of 2] Compiling Main ( Main.hs, Main.o )\n"
                              b"[2 of 2] Linking Main\n")

if __name__ == "__main__":
    unittest.main()
