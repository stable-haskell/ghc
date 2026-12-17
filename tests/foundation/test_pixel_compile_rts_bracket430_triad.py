#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad: compile-time ``+RTS -K<size> -RTS`` brackets and the warm pool.

Regression: a testsuite compile carrying an exact ``+RTS -K64m -RTS``
bracket was forwarded verbatim by ``production_argv`` (correct for a
cold process, whose RTS consumes it before ``main``) but also admitted
to the resident pixel worker, whose RTS started long before the
request.  The worker's make parser then saw ``+RTS`` as a positional
and refused the payload: ``unknown make flag: -K64m``.

Positive: bracket-free production argv stays warm-eligible unchanged;
the bracket rides ``production_argv`` verbatim (never dropped, never
baked into the guest as ``-with-rtsopts``), and the *runtime* bracket
still maps ``-K64m`` onto the guest stack limit.  Negative: malformed
or duplicate ``-K`` payloads and stray/glued markers are never
warm-accepted -- they take the cold route, where the executable's own
RTS either honours a valid ``-K`` as the compiler stack limit or
refuses it, exactly as stock ``ghc`` does (bare ``-rtsopts`` already
maps to ``RtsOptsAll`` in pinned ``Session.hs``, so no linkage change
is needed).  Behavioural via the public doors; no Haskell build here.
"""
import importlib.util
import os
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import ghc_testsuite_target_wrapper as tw  # noqa: E402
import unified_testsuite_argv as ua  # noqa: E402

_spec = importlib.util.spec_from_file_location(
    "pixel_daemon", REPO / "scripts" / "pixel_daemon.py")
assert _spec is not None and _spec.loader is not None
pixel_mod = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = pixel_mod
_spec.loader.exec_module(pixel_mod)


class CompileRtsBracket430(unittest.TestCase):
    def setUp(self):
        self.td = tempfile.TemporaryDirectory(); self.addCleanup(self.td.cleanup)
        self.root = Path(self.td.name); self.boot = self.root / "boot.jar"
        self.boot.write_bytes(b"x")
        (self.root / "Main.hs").write_text(
            "module Main where\nmain :: IO ()\nmain = pure ()\n")
        self._cwd = os.getcwd(); os.chdir(self.root)
        self.addCleanup(os.chdir, self._cwd)
        self.prefix = [pixel_mod.SANDBOX, "-f", str(self.root / "prof.sb"),
                       str(self.root / "bin" / "ghc"), "--make",
                       "--target=jvm", "--rts-abi=production",
                       "--boot-jar", str(self.boot)]

    def eligible(self, tail):
        return pixel_mod._eligible_argv(self.prefix + list(tail))

    def test_regression_bracket_never_reaches_warm_worker(self):
        for size in ("-K64m", "-K512k", "-K8M", "-K1g", "-K33554432"):
            tail = ["Main.hs", "+RTS", size, "-RTS"]
            self.assertIsNone(self.eligible(tail), size)
            self.assertIsNone(
                pixel_mod.run_pixel_request(self.prefix + tail, {}, False),
                size)
        # Any compiler-process bracket is per-process RTS state, safe
        # payloads included; a stray closer likewise cannot be
        # re-consumed by the resident worker.
        self.assertIsNone(self.eligible(["Main.hs", "+RTS", "-M9600m", "-RTS"]))
        self.assertIsNone(self.eligible(["Main.hs", "-RTS"]))
        self.assertIsNone(self.eligible(["Main.hs", "+RTS"]))

    def test_positive_cold_and_runtime_semantics_preserved(self):
        # Bracket-free argv keeps the historical warm tail byte-exact.
        self.assertEqual(
            self.eligible(["Main.hs", "-O0"]),
            ["--make", "--target=jvm", "--rts-abi=production",
             "--boot-jar", str(self.boot), "Main.hs", "-O0"])
        # Cold route: production_argv forwards the compiler bracket
        # verbatim, in order -- not dropped, not baked as guest
        # rtsopts (compile-time and runtime options stay distinct).
        out = ua.production_argv(
            ["Main.hs", "+RTS", "-K64m", "-RTS", "-o", "Prog"], self.boot)
        self.assertEqual(out[out.index("Main.hs") + 1:out.index("-o")],
                         ["+RTS", "-K64m", "-RTS"])
        self.assertFalse(any(t.startswith("-with-rtsopts") for t in out))
        self.assertFalse(any("stackLimit" in t for t in out))
        # Runtime route is unchanged: the guest bracket alone maps
        # onto the packaged stack limit (64 MiB / 8-byte words).
        opts, prog = tw.translate_rts_args(["+RTS", "-K64m", "-RTS"])
        self.assertEqual(opts, ["-Dghcjvm.rts.stackLimit=8388608"])
        self.assertEqual(prog, [])

    def test_negative_malformed_brackets_fail_closed_cold(self):
        for payload in (["-Kfoo"], ["-K0"], ["-K-1"],
                        ["-K64m", "-K8m"], ["-K64x"]):
            tail = ["Main.hs", "+RTS", *payload, "-RTS"]
            self.assertIsNone(self.eligible(tail), payload)
            # production_argv still forwards verbatim; refusal is the
            # cold executable RTS's, never a silent warm acceptance.
            out = ua.production_argv([*tail, "-o", "Prog"], self.boot)
            self.assertEqual(
                out[out.index("+RTS"):out.index("-o")],
                ["+RTS", *payload, "-RTS"])
            # Even with an enabled endpoint present, a malformed -K
            # never reaches the daemon: eligibility refuses before
            # any connect (the absent socket would raise if dialled).
            env = {pixel_mod.PIXEL_ENDPOINT_ENV: str(self.root / "absent.sock"),
                   pixel_mod.CLIENT_EPOCH_ENV: "0" * 64}
            self.assertIsNone(
                pixel_mod.run_pixel_request(self.prefix + tail, env, False),
                payload)
        # Glued spellings are not brackets and refuse at the door.
        with self.assertRaises(Exception):
            ua.production_argv(["Main.hs", "+RTS-K64m", "-o", "Prog"],
                               self.boot)

    def test_regression_ioref001_invocation_cold_byte_for_byte(self):
        # Real ioref001 (libraries/base/tests/all.T): compile_and_run
        # with compile opts '+RTS -K64m -RTS' ("so that GHCi gets it
        # too").  The compiler invocation must ride production_argv
        # byte-for-byte and never go warm; bare -rtsopts already maps
        # to RtsOptsAll (pinned Session.hs), so the cold RTS honours
        # -K64m with no linkage change.
        (self.root / "ioref001.hs").write_text(
            "module Main where\nimport Data.IORef\n"
            "main :: IO ()\nmain = pure ()\n")
        out = ua.production_argv(
            ["ioref001.hs", "+RTS", "-K64m", "-RTS", "-o", "ioref001"],
            self.boot)
        self.assertEqual(
            out[out.index("ioref001.hs"):out.index("-o")],
            ["ioref001.hs", "+RTS", "-K64m", "-RTS"])
        tail = ["ioref001.hs", "+RTS", "-K64m", "-RTS"]
        self.assertIsNone(self.eligible(tail))
        env = {pixel_mod.PIXEL_ENDPOINT_ENV: str(self.root / "absent.sock"),
               pixel_mod.CLIENT_EPOCH_ENV: "0" * 64}
        self.assertIsNone(
            pixel_mod.run_pixel_request(self.prefix + tail, env, False))


if __name__ == "__main__":
    unittest.main()
