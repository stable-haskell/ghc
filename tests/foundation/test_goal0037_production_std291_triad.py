#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""std291: pinned GHC -optc-std=gnu99 on the pure .hs production route.

Regression: ffi/should_run T2469 is a Haskell wrapper/dynamic callback
with no C file; pinned all.T passes -optc-std=gnu99 and the adapter
refused that option. Positive (+): known C99 dialects in the three
-optc spellings are inert on the pure route (same argv, no cc).
Negative (-): shell and other cc payloads, legacy -optc refusals,
explicit .c companions, and C-requesting commands fail closed. The
dialect is not dropped when the command requests C. A validated
T23034_c.c with the dialect before or after the .c refuses and leaves
checked_c_out empty (GHC_JVM_TEST_C_INDEX; no fabricated index).
"""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from contextlib import chdir
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import checked_c_companion as cc  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as door  # noqa: E402

UPSTREAM = Path(os.environ.get(
    "GHC_JVM_TEST_C_UPSTREAM",
    "/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src"
    "/testsuite/tests/codeGen/should_run"))
REAL_INDEX = os.environ.get(cc.INDEX_ENV, "")

PURE = ["-o", "T2469", "T2469.hs"]
DIALECTS = (
    ["-optc-std=gnu99"],
    ["-optc=-std=gnu99"],
    ["-optc", "-std=gnu99"],
    ["-optc-std=c99"],
    ["-optc=-std=c99"],
    ["-optc", "-std=c99"],
)
SHELL = (
    "-optc-std=gnu99;id", "-optc-std=$(id)", "-optc-std=`id`",
    "-optc-std=gnu99|true", "-optc-std=gnu99&&true",
    "-optc=-std=gnu99;id", "-optc-std=c++11", "-optc-std=",
    "-optc-std=GNU99", "-optc-std=gnu999", "-optc-std=c11",
    "-optcxx=-std=gnu99", "-optc-DFOO", "-optc=-DC", "-std=gnu99",
)


class ProductionStd291Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="std291-")
        self.addCleanup(tmp.cleanup)
        self.boot = Path(tmp.name) / "boot.jar"
        self.boot.write_bytes(b"jar")

    def route(self, argv):
        forwarded = adapter.compile_arguments(list(argv))
        return door.production_argv(forwarded, self.boot)

    def test_regression_t2469_pure_hs_gnu99(self):
        raw = [*PURE, "-optc-std=gnu99"]
        self.assertEqual(adapter.compile_arguments(raw),
                         adapter.compile_arguments(PURE))
        got = self.route(raw)
        self.assertEqual(got, self.route(PURE))
        self.assertIn("T2469.hs", got)
        self.assertFalse(any(
            "optc" in token or "-std=" in token or token == "cc"
            or token.endswith(".c") for token in got))

    def test_positive_known_dialects_are_inert(self):
        plain = adapter.compile_arguments(PURE)
        for extra in DIALECTS:
            with self.subTest(extra=extra):
                self.assertEqual(
                    adapter.compile_arguments([*PURE, *extra]), plain)
                self.assertEqual(
                    self.route([*extra, *PURE, *extra]), self.route(PURE))
        self.assertEqual(
            adapter.compile_arguments(["-c", "M.hs", "-optc-std=gnu99"]),
            ["-O0", "-c", "M.hs"])
        mixed = ["-o", "p", "M.hs", "-optc-Wno-implicit", "-dcore-lint",
                 "-optc=-std=gnu99"]
        self.assertEqual(
            adapter.compile_arguments(mixed),
            ["-O0", "-o", "p", "M.hs", "-optc-Wno-implicit", "-dcore-lint"])

    def test_negative_payloads_and_legacy_optc_refuse(self):
        for bad in SHELL:
            with self.subTest(bad=bad):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments([*PURE, bad])
        for argv in ([*PURE, "-optc", "-std=gnu99;id"],
                     [*PURE, "-optc", "-DFOO"],
                     [*PURE, "-optc"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(argv)
        # The door still refuses a raw tool option. It does not drop it.
        for argv in ([*PURE, "-optc-std=gnu99"],
                     ["-c", "M.hs", "-optc-Wall"],
                     ["-c", "M.hs", "-no-hs-main", "-optc-std=gnu99"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        ValueError, "tool option cannot name an output"):
                    door.production_argv(argv, self.boot)

    def test_negative_c_request_does_not_drop_dialect(self):
        for argv in (["-o", "p", "M.hs", "helper.c", "-optc-std=gnu99"],
                     ["-optc", "-std=gnu99", "-o", "p", "M.hs", "helper.c"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        adapter.AdapterError, "unsupported C companion"):
                    adapter.compile_arguments(list(argv))
        requested = ["-c", "M.hs", "-no-hs-main", "-optc-std=gnu99"]
        with self.assertRaisesRegex(adapter.AdapterError, "not dropped"):
            adapter.compile_arguments(requested)
        kept = adapter.compile_arguments(["-c", "M.hs", "-no-hs-main"])
        self.assertEqual(kept, ["-O0", "-c", "M.hs", "-no-hs-main"])
        self.assertIn("-no-hs-main", door.production_argv(kept, self.boot))


@unittest.skipUnless(
    REAL_INDEX and Path(REAL_INDEX).is_file()
    and (UPSTREAM / "T23034_c.c").is_file()
    and (UPSTREAM / "T23034.h").is_file()
    and (UPSTREAM / "T23034.hs").is_file(),
    "requires GHC_JVM_TEST_C_INDEX and the T23034 fixture")
class ProductionStd291CheckedCTest(unittest.TestCase):
    def test_negative_validated_t23034_dialect_before_and_after_c(self):
        # Real index and unmodified T23034 bytes. Dialect on either
        # side of the companion must refuse before checked_c_out is
        # written. No manifest is synthesized here.
        with tempfile.TemporaryDirectory(prefix="std291-c-") as td:
            root = Path(td)
            for name in ("T23034_c.c", "T23034.h", "T23034.hs"):
                (root / name).write_bytes((UPSTREAM / name).read_bytes())
            recipes = (
                ["--make", "-O2", "-o", "T23034", "-optc-std=gnu99",
                 "T23034.hs", "T23034_c.c"],
                ["--make", "-O2", "-o", "T23034", "T23034.hs",
                 "T23034_c.c", "-optc-std=gnu99"],
            )
            env = {cc.INDEX_ENV: REAL_INDEX}
            with chdir(root):
                for argv in recipes:
                    out: dict = {}
                    with self.subTest(argv=argv):
                        with self.assertRaisesRegex(
                                adapter.AdapterError, "not dropped"):
                            adapter.compile_arguments(
                                list(argv),
                                checked_c_environ=dict(env),
                                checked_c_out=out)
                        self.assertEqual(out, {})
                        self.assertEqual(env, {cc.INDEX_ENV: REAL_INDEX})


if __name__ == "__main__":
    unittest.main()
