#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Back214: production --backpack progress rides bytes exactly like --make."""
from __future__ import annotations
import io, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
ALWAYS = ["-dcore-lint", "-dstg-lint", "-dcmm-lint", "-fno-dump-with-ways", "-no-user-package-db", "-rtsopts", "-fno-warn-missed-specialisations", "-fshow-warning-groups", "-fdiagnostics-color=never", "-fno-diagnostics-show-caret", "-fprint-error-index-links=never", "-Werror=compat", "-dno-debug-output"]
GOLDEN = Path("/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src/testsuite/tests/backpack/reexport/bkpreex02.stderr")
EXE, PROF = "/opt/ghc/bin/ghc", "/tmp/trial.sb"
SYN = b"[1 of 2] Processing p\n  [1 of 1] Compiling T ( p/T.hs, nothing )\n[2 of 2] Compiling H ( p/H.hs, nothing )\n"
STRIPPED = b"  [1 of 1] Compiling T ( p/T.hs, nothing )\n"
class Cap:
    def __init__(self): self.buffer = io.BytesIO()
    def write(self, _s): pass
    def flush(self): pass
class Back214Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="back214-"); self.addCleanup(tmp.cleanup)
        self.boot = Path(tmp.name) / "archive with spaces.jar"; self.boot.write_bytes(b"jar")
        shape = ["--backpack", "bkpreex02.bkp"] + ALWAYS + ["-fno-code", "-fwrite-interface", "-outputdir", "bkpreex02.out"]
        forwarded = adapter.compile_arguments(shape, backpack_typecheck_lane=True)
        self.translated = argv_mod.production_argv(forwarded, self.boot)
        # Exact argv main hands run_compiler_and_forward on this lane:
        # sandbox prefix + compiler + translated production argv.
        self.full = [adapter.SANDBOX, "-f", PROF, EXE, *self.translated]
    def cold(self, argv, out=SYN, err=SYN):
        proc = subprocess.CompletedProcess(list(argv), 0, stdout=out, stderr=err)
        co, ce = Cap(), Cap()
        with mock.patch.object(adapter.subprocess, "run", return_value=proc), \
                mock.patch.object(sys, "stdout", co), mock.patch.object(sys, "stderr", ce):
            rc = adapter.run_compiler_and_forward(list(argv), {})
        return rc, co.buffer.getvalue(), ce.buffer.getvalue()
    def warm(self, argv, out=SYN, err=SYN):
        co, ce = Cap(), Cap()
        with mock.patch.object(sys, "stdout", co), mock.patch.object(sys, "stderr", ce):
            rc = adapter.forward_worker_result((0, out.decode(), err.decode()), list(argv))
        return rc, co.buffer.getvalue(), ce.buffer.getvalue()
    def test_regression_bkpreex02_golden_exact_both_streams(self):
        # Failing-first: translated argv heads --backpack (no --make/-v),
        # so forwarding stripped every [N of M] Processing line.
        self.assertEqual(self.translated[:9],
                         ["--backpack", "--target=jvm", "--rts-abi=production",
                          "--boot-jar", str(self.boot), "bkpreex02.bkp",
                          "-outputdir", "bkpreex02.out", "-fno-code"])
        if not GOLDEN.is_file(): self.skipTest("upstream bkpreex02.stderr unavailable")
        golden = GOLDEN.read_bytes()
        self.assertEqual(self.cold(self.full, golden, golden), (0, golden, golden))
        # Warm route sees the translated argv unprefixed; same fidelity.
        self.assertEqual(self.warm(self.translated, golden, golden), (0, golden, golden))
    def test_positive_ordinary_and_make_unchanged(self):
        self.assertEqual(self.cold([EXE, "--make", "Main.hs"]), (0, SYN, SYN))
        self.assertEqual(self.cold([EXE, "-c", "Main.hs"]), (0, STRIPPED, STRIPPED))
        self.assertEqual(self.cold([EXE, "-v1", "-c", "Main.hs"]), (0, SYN, SYN))
        self.assertEqual(self.warm([EXE, "--make", "Main.hs"]), (0, SYN, SYN))
    def test_positive_backpack_v0_and_last_wins(self):
        self.assertEqual(self.cold([*self.full, "-v0"]), (0, STRIPPED, STRIPPED))
        self.assertEqual(self.warm([*self.translated, "-v0"]), (0, STRIPPED, STRIPPED))
        self.assertTrue(adapter._keep_make_progress([*self.full, "-v0", "-v1"]))
        self.assertTrue(adapter._keep_make_progress([*self.full, "-v0", "-v"]))
        self.assertFalse(adapter._keep_make_progress([*self.full, "-v1", "-v0"]))
        self.assertFalse(adapter._keep_make_progress([EXE, "--make", "Main.hs", "-v0"]))
    def test_negative_invalid_shapes_strip(self):
        no_fno = [t for t in self.translated if t != "-fno-code"]
        bad_out = ["other.out" if t == "bkpreex02.out" else t for t in self.translated]
        cases = [
            [adapter.SANDBOX, "-f", PROF, EXE, "-O0", "--backpack", "bkpreex02.bkp", "-fno-code", "-outputdir", "bkpreex02.out"],
            [EXE, "-O0", *self.translated],
            [adapter.SANDBOX, "-f", PROF, EXE, *no_fno],
            [adapter.SANDBOX, "-f", PROF, EXE, *bad_out],
            [*self.full, "--backpack", "bkpreex02.bkp"],
            [EXE, "--backpack", "bkpreex02.bkp", "-fno-code", "-outputdir", "bkpreex02.out"],
            [*self.full, "extra.bkp"],
        ]
        for argv in cases:
            with self.subTest(argv=argv):
                self.assertEqual(self.cold(argv), (0, STRIPPED, STRIPPED))
        native = ["-O0", "--backpack", "bkpreex02.bkp", "-fno-code", "-outputdir", "bkpreex02.out"]
        self.assertEqual(self.warm(native), (0, STRIPPED, STRIPPED))
if __name__ == "__main__":
    unittest.main()
