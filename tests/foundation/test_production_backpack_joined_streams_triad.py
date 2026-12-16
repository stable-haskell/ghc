#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Production Backpack cold route: joined stdout/stderr keep byte order.

Upstream ``testlib`` merges the compiler's streams for the tests
whose goldens pin one ordered stream (``stderr=STDOUT``): GHC
progress rides stdout and diagnostics ride stderr, so a diagnostic
emitted between two progress lines must compare in emission order.
The production ``--backpack`` typecheck/concrete cold route used to
capture separate pipes and write all of stdout, then all of stderr,
moving every diagnostic after every progress line (the
Backpack diagnostic-order defect class). The production route never
consults the resident worker (``main`` returns through
``run_compiler_and_forward`` first), so this lane is fixed there,
like the auto-link lane, by forwarding one merged pipe verbatim
when this process's own streams are already joined.

Regression: with a genuinely joined destination the fake compiler's
alternating stdout/stderr writes arrive byte-for-byte in emission
order on the exact cold production shape (sandbox prefix +
``--backpack --target=jvm --rts-abi=production --boot-jar <boot>
<stem>.bkp -outputdir <stem>.out``), on success and on failure
(diagnostic present, exit code preserved), and a signal death still
kills the adapter process by that signal.
Positive (+): the concrete production shape (``-o`` pair, no
``-fno-code``) over a joined regular file keeps the same order.
Negative (-): distinct pipes keep the legacy separate-stream bytes
exactly; a misplaced/non-production ``--backpack`` shape over a
joined destination keeps the legacy route byte-identical (quiet
progress strip, stdout-then-stderr concatenation).

Every case drives genuine subprocess redirections: an outer driver
process calls ``run_compiler_and_forward`` on a fake compiler (via
a fake sandbox prefix) that flushes alternating writes. No byte
rewriting, alignment heuristics, or test-name logic is used.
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

OUT1 = b"[1 of 3] Processing recipe\n"
ERR1 = b"B.hs:3:1: warning: [-Wunused-top-binds] defined but not used\n"
OUT2 = b"[2 of 3] Compiling B ( B.hs, B.o )\n"
ERR2 = b"B.hs:5:1: error: typeclass constraint not satisfied\n"
OUT3 = b"[3 of 3] Compiling Main ( Main.hs, Main.o )\n"
ORDERED = OUT1 + ERR1 + OUT2 + ERR2 + OUT3
ORDERED_FAIL = OUT1 + ERR1 + OUT2 + ERR2
SEPARATE_OUT = OUT1 + OUT2 + OUT3
SEPARATE_ERR = ERR1 + ERR2
# Legacy quiet route over a joined destination for a non-production
# --backpack shape: progress strips from both streams, then the
# (now progress-free) stderr blob is written to the merged pipe.
LEGACY_MISPLACED_JOINED = ERR1 + ERR2

FAKE = r'''
import os, signal, sys
mode = os.environ.get("FAKE_STREAM_MODE", "ok")
def w(stream, data):
    stream.buffer.write(data); stream.buffer.flush()
w(sys.stdout, b"[1 of 3] Processing recipe\n")
w(sys.stderr, b"B.hs:3:1: warning: [-Wunused-top-binds] defined but not used\n")
w(sys.stdout, b"[2 of 3] Compiling B ( B.hs, B.o )\n")
w(sys.stderr, b"B.hs:5:1: error: typeclass constraint not satisfied\n")
if mode == "signal":
    os.kill(os.getpid(), signal.SIGTERM)
if mode != "fail":
    w(sys.stdout, b"[3 of 3] Compiling Main ( Main.hs, Main.o )\n")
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
fake_mode, shape = sys.argv[2], sys.argv[3]
sandbox_fake, fake = sys.argv[4], sys.argv[5]
env = dict(os.environ, FAKE_STREAM_MODE=fake_mode)
prod = ["--backpack", "--target=jvm", "--rts-abi=production",
        "--boot-jar", "boot.jar", "recipe.bkp",
        "-outputdir", "recipe.out"]
if shape == "typecheck":
    argv = [sandbox_fake, "-f", "profile.sb", fake, *prod, "-fno-code"]
elif shape == "concrete":
    argv = [sandbox_fake, "-f", "profile.sb", fake, *prod, "-o", "app"]
elif shape == "misplaced":
    argv = [fake, "--backpack", "recipe.bkp", "-fno-code",
            "-outputdir", "recipe.out"]
else:
    raise SystemExit("unknown shape %r" % (shape,))
sys.exit(adapter.run_compiler_and_forward(argv, env))
'''


class ProductionBackpackJoinedStreams(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="backpack-streams-")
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

    def run_driver(self, mode="ok", shape="typecheck", joined=True,
                   joined_file=False):
        argv = [sys.executable, str(self.driver), str(ROOT / "scripts"),
                mode, shape, str(self.sandbox), str(self.fake)]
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

    def test_regression_joined_typecheck_success_preserves_order(self):
        r, _ = self.run_driver(joined=True)
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, ORDERED)

    def test_regression_joined_typecheck_failure_preserves_order_and_rc(self):
        r, _ = self.run_driver(mode="fail", joined=True)
        self.assertEqual(r.returncode, 1)
        self.assertEqual(r.stdout, ORDERED_FAIL)

    def test_positive_concrete_joined_regular_file_preserves_order(self):
        r, data = self.run_driver(shape="concrete", joined_file=True)
        self.assertEqual(r.returncode, 0)
        self.assertEqual(data, ORDERED)

    def test_positive_signal_death_preserved_on_joined_route(self):
        r, _ = self.run_driver(mode="signal", joined=True)
        self.assertEqual(r.returncode, -signal.SIGTERM)
        self.assertEqual(r.stdout, ORDERED_FAIL)

    def test_negative_distinct_pipes_keep_separate_streams(self):
        r, _ = self.run_driver(joined=False)
        self.assertEqual(r.returncode, 0, r.stderr[-800:])
        self.assertEqual(r.stdout, SEPARATE_OUT)
        self.assertEqual(r.stderr, SEPARATE_ERR)

    def test_negative_misplaced_backpack_joined_keeps_legacy_route(self):
        r, _ = self.run_driver(shape="misplaced", joined=True)
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_MISPLACED_JOINED)


if __name__ == "__main__":
    unittest.main()
