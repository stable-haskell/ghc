#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk ptd. ltd.
"""Triad: baked ``-with-rtsopts`` on the production link lane.

Regression: production_argv refused every ``-with-rtsopts`` spelling
(generic unsupported flag), so link invocations died at the Python
door instead of baking their RTS defaults (GHCRTS1 wire).
Positive: link shapes (``-o`` and plain ``--make`` auto-link) ride
both spellings, emitted ``=``-joined, in argv order beside the
``-rtsopts`` policy spellings; tabs/spaces and an empty policy-only
payload preserve. Negative: direct ``-c``/synthesized compile-only
and ``-fno-code`` refuse, as do blank/oversize/non-ASCII/control
payloads, a missing pair value, ``-rtsopts=all``, and the backpack
door. Outer-adapter compile-only stripping is unchanged.
"""
import os, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import ghc_testsuite_compiler_adapter as ad  # noqa: E402
import unified_testsuite_argv as ua  # noqa: E402

class BakedRtsopts94(unittest.TestCase):
    def setUp(self):
        self.td = tempfile.TemporaryDirectory(); self.addCleanup(self.td.cleanup)
        self.root = Path(self.td.name); self.boot = self.root / "boot.jar"
        self.boot.write_bytes(b"x")
        (self.root / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
        self._cwd = os.getcwd(); os.chdir(self.root); self.addCleanup(os.chdir, self._cwd)
    def prod(self, argv):
        return ua.production_argv(list(argv), self.boot)

    def test_regression_link_spellings_and_make_ride(self):
        out = self.prod(["-o", "Prog", "Main.hs", "-with-rtsopts=-T"])
        self.assertIn("-with-rtsopts=-T", out); self.assertIn("--entry", out)
        self.assertGreater(out.index("-with-rtsopts=-T"), out.index("Main.hs"))
        out = self.prod(["-o", "Prog", "Main.hs", "-with-rtsopts", "-T -A16m"])
        self.assertIn("-with-rtsopts=-T -A16m", out)
        self.assertNotIn("-with-rtsopts", out); self.assertNotIn("-T -A16m", out)
        out = self.prod(["--make", "Main.hs", "-with-rtsopts=-T"])
        self.assertIn("-with-rtsopts=-T", out)
        self.assertIn("--testsuite-auto-link", out)
        # Adapter end-to-end: pair forwards, strip keeps on link, door joins.
        fwd = ad.compile_arguments(["-o", "Prog", "Main.hs", "-with-rtsopts", "-T"],
                                   production_lane=True)
        self.assertIn("-with-rtsopts=-T", self.prod(ad._production_strip_inert(fwd)))

    def test_positive_order_policy_and_payload_fidelity(self):
        out = self.prod(["-o", "Prog", "Main.hs", "-rtsopts=ignoreAll",
                         "-with-rtsopts=-A8m", "-with-rtsopts=-T", "-rtsopts"])
        seq = [t for t in out if t.startswith("-rtsopts") or t.startswith("-with-rtsopts")]
        self.assertEqual(seq, ["-rtsopts=ignoreAll", "-with-rtsopts=-A8m",
                               "-with-rtsopts=-T", "-rtsopts"])
        # Malformed joined policy keeps riding to the pinned diagnostic.
        self.assertIn("-rtsopts=somw", self.prod(
            ["-o", "Prog", "Main.hs", "-rtsopts=somw", "-with-rtsopts=-T"]))
        # Tab/space payload and empty policy-only payload preserve.
        self.assertIn("-with-rtsopts=-B\t-B", self.prod(
            ["-o", "Prog", "Main.hs", "-with-rtsopts=-B\t-B"]))
        self.assertIn("-with-rtsopts=", self.prod(
            ["-o", "Prog", "Main.hs", "-with-rtsopts="]))
        # Inside +RTS the word is bracket payload, never claimed here.
        out = self.prod(["-o", "Prog", "Main.hs", "+RTS", "-with-rtsopts=-T", "-RTS"])
        self.assertEqual(out[out.index("+RTS"):out.index("-RTS") + 1],
                         ["+RTS", "-with-rtsopts=-T", "-RTS"])
        # Strip alignment: --make link keeps, compile-only/plain drops.
        self.assertIn("-with-rtsopts=-T", ad._production_strip_inert(
            ["--make", "Main.hs", "-with-rtsopts=-T"]))
        self.assertNotIn("-with-rtsopts=-T", ad._production_strip_inert(
            ["-c", "Main.hs", "-with-rtsopts=-T"]))
        self.assertNotIn("-with-rtsopts=-T", ad._production_strip_inert(
            ["Main.hs", "-with-rtsopts=-T"]))

    def test_regression_joined_hidden_bracket_and_nested_shapes(self):
        # Joined -ofoo is a real link trigger for production_argv:
        # the payload must ride, never silently drop in the stripper.
        stripped = ad._production_strip_inert(
            ["-ofoo", "Main.hs", "-with-rtsopts=-G3"])
        self.assertIn("-with-rtsopts=-G3", stripped)
        out = self.prod(stripped)
        self.assertIn("-with-rtsopts=-G3", out); self.assertIn("--entry", out)
        # Joined -odirX mirrors -odir=X/-odir: the --make odir lane
        # is not the executable link lane, so the stripper drops the
        # payload and production_argv accepts the remainder instead
        # of refusing a payload the stripper waved through.
        for odir in (["-odirX"], ["-odir=X"], ["-odir", "X"],
                     ["--out-dir=X"], ["--odir=X"]):
            with self.subTest(odir=odir):
                stripped = ad._production_strip_inert(
                    ["--make", *odir, "Main.hs", "-with-rtsopts=-G3"])
                self.assertNotIn("-with-rtsopts=-G3", stripped)
                out = self.prod(stripped)
                self.assertNotIn("-with-rtsopts=-G3", out)
        # Hidden paired operands are never flag positions: an -i
        # operand spelled like -odir=/-c/-o claims nothing, so the
        # --make auto-link lane (or the plain lane) keeps its shape.
        self.assertIn("-with-rtsopts=-G3", self.prod(ad._production_strip_inert(
            ["--make", "-i", "-odir=X", "Main.hs", "-with-rtsopts=-G3"])))
        self.assertIn("-with-rtsopts=-G3", self.prod(ad._production_strip_inert(
            ["--make", "-i", "-c", "Main.hs", "-with-rtsopts=-G3"])))
        stripped = ad._production_strip_inert(
            ["-i", "-o", "Main.hs", "-with-rtsopts=-G3"])
        self.assertNotIn("-with-rtsopts=-G3", stripped)
        self.prod(stripped)
        # +RTS bracket payload is never a link trigger, and a
        # -with-rtsopts pair payload is never an -o trigger.
        stripped = ad._production_strip_inert(
            ["Main.hs", "-with-rtsopts=-G3", "+RTS", "-o", "-RTS"])
        self.assertNotIn("-with-rtsopts=-G3", stripped)
        self.assertEqual(stripped[stripped.index("+RTS"):],
                         ["+RTS", "-o", "-RTS"])
        self.prod(stripped)
        stripped = ad._production_strip_inert(
            ["Main.hs", "-with-rtsopts", "-o"])
        self.assertEqual(stripped, ["Main.hs"])
        # Adapter end-to-end: joined -o rides compile_arguments, and
        # a nested response file carrying -ofoo classifies by its
        # expanded tokens (restore_no_link_make adds no --make).
        fwd = ad.compile_arguments(
            ["-ofoo", "Main.hs", "-with-rtsopts=-G3"], production_lane=True)
        self.assertIn("-with-rtsopts=-G3",
                      self.prod(ad._production_strip_inert(fwd)))
        self.assertNotIn("--make", ad.restore_no_link_make(
            ["--make", "-ofoo", "Main.hs"], fwd))
        (self.root / "inner.rsp").write_text("-ofoo")
        (self.root / "outer.rsp").write_text("@inner.rsp -with-rtsopts=-G3")
        fwd = ad.compile_arguments(["Main.hs", "@outer.rsp"],
                                   production_lane=True)
        self.assertIn("-ofoo", fwd)
        self.assertIn("-with-rtsopts=-G3",
                      self.prod(ad._production_strip_inert(fwd)))
        # Unsupported joined spellings refuse, never silently drop.
        for argv in (["-o=foo", "Main.hs", "-with-rtsopts=-G3"],
                     ["-o-foo", "Main.hs", "-with-rtsopts=-G3"]):
            with self.subTest(argv=argv), self.assertRaises(ValueError):
                self.prod(ad._production_strip_inert(argv))
        # -no-link rides verbatim through the stripper and the door
        # keeps its pre-existing refusal (never stripped to link).
        stripped = ad._production_strip_inert(
            ["-ofoo", "Main.hs", "-no-link", "-with-rtsopts=-G3"])
        self.assertIn("-no-link", stripped)
        with self.assertRaises(ValueError):
            self.prod(stripped)
        for argv in (["-o=foo", "Main.hs"], ["-o-foo", "Main.hs"],
                     ["-ofoo", "-o", "bar", "Main.hs"],
                     ["-o", "bar", "-ofoo", "Main.hs"]):
            with self.subTest(argv=argv), self.assertRaises(ad.AdapterError):
                ad.compile_arguments(list(argv), production_lane=True)

    def test_negative_compile_only_and_bad_payloads_refuse(self):
        for argv in (["-c", "Main.hs", "-with-rtsopts=-G3"],
                     ["-c", "Main.hs", "-with-rtsopts", "-T"],
                     ["Main.hs", "-fno-code", "-with-rtsopts=-T"],
                     ["Main.hs", "-with-rtsopts=-T"],
                     ["-o", "Prog", "Main.hs", "-with-rtsopts"],
                     ["-o", "Prog", "Main.hs", "-with-rtsopts=   "],
                     ["-o", "Prog", "Main.hs", "-with-rtsopts", " \t"],
                     ["-o", "Prog", "Main.hs", "-with-rtsopts=" + "x" * 16385],
                     ["-o", "Prog", "Main.hs", "-with-rtsopts=-Té"],
                     ["-o", "Prog", "Main.hs", "-with-rtsopts=a\x7fb"],
                     ["-o", "Prog", "Main.hs", "-with-rtsopts=a\nb"],
                     ["-o", "Prog", "Main.hs", "-rtsopts=all", "-with-rtsopts=-T"],
                     ["-o", "Prog", "Main.hs", "-with-rtsopts-T"],
                     ["--backpack", "m.bkp", "-outputdir", "m.out",
                      "-with-rtsopts=-T"]):
            with self.subTest(argv=argv), self.assertRaises(ValueError):
                self.prod(argv)

if __name__ == "__main__":
    unittest.main()
