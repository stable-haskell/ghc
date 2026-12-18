#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Production quiet ``-c`` dump cold route: joined streams keep order.

A frontend dump (``-ddump-*``) rides stdout while a warning rides
stderr, emitted before the dump. ``testlib`` goldens pin that one
merged order. Capturing separate pipes and writing stdout first
inverts it (dump before warning). The cold unified production
shape (sandbox prefix + ``--make --target=jvm
--rts-abi=production --boot-jar <boot> ... -c <src> -ddump-tc``,
and since ``185384c86`` the bare one-shot shape without the
synthesized ``--make`` for a single ``.hs``/``.lhs`` root)
therefore joins the existing merged-stream forwarding branch when
the caller's own stdout/stderr are already joined, with quiet-mode
progress stripped from the merged bytes. No diagnostic heuristic
reorders anything; separate destinations and every non-cold /
non-quiet / dump-free shape keep the legacy route byte-identical.

Regression: joined cold production quiet ``-c`` dump preserves
warning-then-dump on success and failure, and signal death;
joined bare one-shot ``-c`` (``.hs`` and ``.lhs``) likewise.
Positive (+): joined regular file; another supported dump flag;
bare ``-v0``; bare dump-adjacent flags (``-dsuppress-uniques``,
``-fprint-typechecker-elaboration``); bare ``-package`` operand.
Negative (-): distinct pipes; no dump flag; ``-v1``; head (non-cold)
shape; unsupported dump flag; bare multi-input, bare file-redirect,
bare extra-flag and bare head shapes -- all keep legacy bytes.
Refinement: the real T8958 bare argv (``-v0 -ddump-tc
-dsuppress-uniques -fprint-typechecker-elaboration``) and a bare
``-package-id`` operand join merged; an ``-i`` operand is not a
root, extra junk positionals, a dump/display flag claimed as a
``-package`` operand, and a ``--make`` argv below the old minimum
length 12 all keep legacy bytes.
"""
import os
import signal
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

PROGRESS = b"[1 of 1] Compiling Sample ( Sample.hs, Sample.o )\n"
WARN = b"Sample.hs:2:31: warning: [GHC-53692] [-Wdeprecated-flags (in -Wdefault)]\n"
DUMP = b"TYPE CONSTRUCTORS\nDUMP-LINE\n"
ORDERED = WARN + DUMP
# Legacy separate route: progress strip (quiet) or keep (verbose),
# then stdout blob before stderr blob.
LEGACY_QUIET = DUMP + WARN
LEGACY_VERBOSE = PROGRESS + DUMP + WARN

FAKE = r'''
import os, signal, sys
mode = os.environ.get("FAKE_STREAM_MODE", "ok")
def w(stream, data):
    stream.buffer.write(data); stream.buffer.flush()
w(sys.stdout, b"[1 of 1] Compiling Sample ( Sample.hs, Sample.o )\n")
w(sys.stderr, b"Sample.hs:2:31: warning: [GHC-53692] [-Wdeprecated-flags (in -Wdefault)]\n")
w(sys.stdout, b"TYPE CONSTRUCTORS\nDUMP-LINE\n")
if mode == "signal":
    os.kill(os.getpid(), signal.SIGTERM)
sys.exit(1 if mode in ("fail", "signal") else 0)
'''

SANDBOX = r'''
import os, sys
rest = sys.argv[3:]
os.execv(rest[0], rest)
'''

DRIVER = r'''
import os, sys
sys.path.insert(0, sys.argv[1])
import ghc_testsuite_compiler_adapter as adapter
fake_mode, shape, dump = sys.argv[2], sys.argv[3], sys.argv[4]
sandbox_fake, fake = sys.argv[5], sys.argv[6]
env = dict(os.environ, FAKE_STREAM_MODE=fake_mode)
prod = ["--make", "--target=jvm", "--rts-abi=production",
        "--boot-jar", "boot.jar"]
if shape.startswith("bare"):
    prod = prod[1:]
src = "Sample.lhs" if shape == "barelhs" else "Sample.hs"
tail = [src, "-O0"]
if shape == "baremulti":
    tail.append("Other.hs")
if shape != "noc":
    tail = ["-c"] + tail
if shape in ("verbose", "bareverbose"):
    tail.append("-v1")
if shape == "barev0":
    tail.append("-v0")
if shape == "barefile":
    tail.append("-ddump-to-file")
if shape == "bareflag":
    tail.append("-odir=out")
if shape == "baredumpflags":
    tail.extend(["-dsuppress-uniques",
                 "-fprint-typechecker-elaboration"])
if shape == "barepkg":
    tail.extend(["-package", "base"])
if shape == "barepkgid":
    tail.extend(["-package-id", "base"])
if shape == "barejunk":
    tail.append("junk.txt")
if shape == "barepkgdumpop":
    tail.extend(["-package", "-ddump-tc", "base"])
if shape == "barepkgdispop":
    tail.extend(["-package", "-dsuppress-uniques", "base"])
if shape == "bareis":
    tail = ["-c", "-i", "Sample.hs", "-O0"]
if shape == "makeshort":
    tail = ["-c"]
if shape == "bare8958":
    tail = ["-c", src, "-v0", "-ddump-tc",
            "-dsuppress-uniques", "-fprint-typechecker-elaboration"]
if dump != "-":
    tail.append(dump)
cold = [sandbox_fake, "-f", "profile.sb", fake, *prod, *tail]
head = [fake, *prod, *tail]
argv = head if shape in ("head", "barehead") else cold
sys.exit(adapter.run_compiler_and_forward(argv, env))
'''


class ProductionQuietCDumpJoined(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="quiet-c-dump-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.fake = self.dir / "fake_compiler.py"
        self.fake.write_text("#!%s\n%s" % (sys.executable, FAKE))
        self.fake.chmod(0o755)
        self.sandbox = self.dir / "fake_sandbox.py"
        self.sandbox.write_text("#!%s\n%s" % (sys.executable, SANDBOX))
        self.sandbox.chmod(0o755)
        self.driver = self.dir / "driver.py"
        self.driver.write_text(DRIVER)

    def run_driver(self, mode="ok", shape="cold", dump="-ddump-tc",
                   joined=True, joined_file=False):
        argv = [sys.executable, str(self.driver), str(ROOT / "scripts"),
                mode, shape, dump, str(self.sandbox), str(self.fake)]
        kw = dict(timeout=30, cwd=self.dir)
        if joined_file:
            target = self.dir / "joined.log"
            with open(target, "wb") as fh:
                r = subprocess.run(argv, stdout=fh,
                                   stderr=subprocess.STDOUT, **kw)
            return r, target.read_bytes()
        if joined:
            return subprocess.run(argv, stdout=subprocess.PIPE,
                                  stderr=subprocess.STDOUT, **kw), None
        return subprocess.run(argv, capture_output=True, **kw), None

    def test_regression_joined_cold_quiet_c_dump_preserves_order(self):
        r, _ = self.run_driver()
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, ORDERED)

    def test_regression_joined_failure_preserves_order_and_rc(self):
        r, _ = self.run_driver(mode="fail")
        self.assertEqual(r.returncode, 1)
        self.assertEqual(r.stdout, ORDERED)

    def test_positive_joined_regular_file_preserves_order(self):
        r, data = self.run_driver(joined_file=True)
        self.assertEqual(r.returncode, 0)
        self.assertEqual(data, ORDERED)

    def test_positive_other_supported_dump_flag_preserves_order(self):
        r, _ = self.run_driver(dump="-ddump-simpl")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, ORDERED)

    def test_positive_signal_death_preserved_on_joined_route(self):
        r, _ = self.run_driver(mode="signal")
        self.assertEqual(r.returncode, -signal.SIGTERM)
        self.assertEqual(r.stdout, ORDERED)

    def test_negative_distinct_pipes_keep_separate_streams(self):
        r, _ = self.run_driver(joined=False)
        self.assertEqual(r.returncode, 0, r.stderr[-800:])
        self.assertEqual(r.stdout, DUMP)
        self.assertEqual(r.stderr, WARN)

    def test_negative_no_dump_flag_joined_keeps_legacy_route(self):
        r, _ = self.run_driver(dump="-")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_negative_verbose_joined_keeps_legacy_route(self):
        r, _ = self.run_driver(shape="verbose")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_VERBOSE)

    def test_negative_head_shape_joined_keeps_legacy_route(self):
        r, _ = self.run_driver(shape="head")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_negative_unsupported_dump_joined_keeps_legacy_route(self):
        r, _ = self.run_driver(dump="-ddump-worker-wrapper")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_negative_no_c_joined_keeps_legacy_route(self):
        r, _ = self.run_driver(shape="noc")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_VERBOSE)

    def test_regression_bare_joined_quiet_c_dump_preserves_order(self):
        r, _ = self.run_driver(shape="bare")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, ORDERED)

    def test_regression_bare_failure_preserves_order_and_rc(self):
        r, _ = self.run_driver(mode="fail", shape="bare")
        self.assertEqual(r.returncode, 1)
        self.assertEqual(r.stdout, ORDERED)

    def test_positive_bare_lhs_preserves_order(self):
        r, _ = self.run_driver(shape="barelhs")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, ORDERED)

    def test_positive_bare_v0_preserves_order(self):
        r, _ = self.run_driver(shape="barev0")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, ORDERED)

    def test_positive_bare_dump_adjacent_flags_preserve_order(self):
        r, _ = self.run_driver(shape="baredumpflags")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, ORDERED)

    def test_positive_bare_package_operand_preserves_order(self):
        r, _ = self.run_driver(shape="barepkg")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, ORDERED)

    def test_positive_bare8958_real_argv_preserves_order(self):
        r, _ = self.run_driver(shape="bare8958", dump="-")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, ORDERED)

    def test_positive_bare_package_id_operand_preserves_order(self):
        r, _ = self.run_driver(shape="barepkgid")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, ORDERED)

    def test_negative_bare_distinct_pipes_keep_separate_streams(self):
        r, _ = self.run_driver(shape="bare", joined=False)
        self.assertEqual(r.returncode, 0, r.stderr[-800:])
        self.assertEqual(r.stdout, DUMP)
        self.assertEqual(r.stderr, WARN)

    def test_negative_bare_no_dump_joined_keeps_legacy_route(self):
        r, _ = self.run_driver(shape="bare", dump="-")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_negative_bare_verbose_joined_keeps_legacy_route(self):
        r, _ = self.run_driver(shape="bareverbose")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_VERBOSE)

    def test_negative_bare_head_joined_keeps_legacy_route(self):
        r, _ = self.run_driver(shape="barehead")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_negative_bare_unsupported_dump_keeps_legacy_route(self):
        r, _ = self.run_driver(shape="bare",
                               dump="-ddump-worker-wrapper")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_negative_bare_multi_input_keeps_legacy_route(self):
        r, _ = self.run_driver(shape="baremulti")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_negative_bare_file_redirect_keeps_legacy_route(self):
        r, _ = self.run_driver(shape="barefile")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_negative_bare_extra_flag_keeps_legacy_route(self):
        r, _ = self.run_driver(shape="bareflag")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_regression_bare_i_operand_is_not_a_root(self):
        r, _ = self.run_driver(shape="bareis")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_negative_bare_extra_junk_input_keeps_legacy_route(self):
        r, _ = self.run_driver(shape="barejunk")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_negative_bare_dump_in_package_operand(self):
        r, _ = self.run_driver(shape="barepkgdumpop")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_negative_bare_display_in_package_operand(self):
        r, _ = self.run_driver(shape="barepkgdispop")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)

    def test_regression_make_short_of_min_len_12(self):
        r, _ = self.run_driver(shape="makeshort")
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_QUIET)


if __name__ == "__main__":
    unittest.main()
