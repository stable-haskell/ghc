#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Auto-link production cold route: joined stdout/stderr keep byte order.

Upstream ``testlib`` runs the adapter with ``stderr=STDOUT``
(testlib.py:2238 in the pinned 9.14.1 tree) for the tests whose
goldens merge GHC progress (stdout) and diagnostics (stderr) into
one ordered stream. The production ``--testsuite-auto-link`` cold
route used to capture the two streams through separate pipes and
concatenate them, inverting alternating progress/diagnostic writes
(DefaultImport07/08, SafeLang12, overloadedrecfldsfail06 shapes).

Regression: with a genuinely joined destination (outer
``stderr=subprocess.STDOUT`` pipe, or both FDs dup'ed onto one
regular file) the fake compiler's alternating stdout/stderr writes
must arrive byte-for-byte in emission order, on success and on a
failed link (diagnostic present, no fabricated Linking line), and
a signal death must still kill the adapter process by that signal.
Positive (+): joined regular-file route; the joined-detector sees
one shared regular file as joined and two distinct files as not.
Negative (-): distinct pipes keep the legacy separate-stream
behaviour; a non-auto-link argv keeps the legacy concatenation
order even when joined; stream objects without a usable ``fileno``
fall back to the separate route without crashing; two FDs on
/dev/null are unrelated destinations, never treated as joined.

Every case drives genuine subprocess redirections: an outer driver
process calls ``run_compiler_and_forward`` on a fake compiler that
flushes alternating stdout/stderr writes. No byte rewriting, no
fake alignment, no test-name logic is asserted or implied.
"""
import io
import os
import signal
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

OUT1 = b"[1 of 3] Compiling Lib ( Lib.hs, Lib.o )\n"
ERR1 = b"Lib.hs:3:1: warning: [-Wunused-binds] defined but not used\n"
OUT2 = b"[2 of 3] Compiling Main ( Main.hs, Main.o )\n"
ERR2 = b"Main.hs:4:1: error: ambiguous type variable arising from a use of 'mempty'\n"
OUT3 = b"[3 of 3] Linking app\n"
ORDERED = OUT1 + ERR1 + OUT2 + ERR2 + OUT3
ORDERED_FAIL = OUT1 + ERR1 + OUT2 + ERR2
LEGACY_CONCAT = (OUT1 + OUT2 + OUT3) + (ERR1 + ERR2)

FAKE = r'''
import os, signal, sys
mode = os.environ.get("FAKE_STREAM_MODE", "ok")
def w(stream, data):
    stream.buffer.write(data); stream.buffer.flush()
w(sys.stdout, b"[1 of 3] Compiling Lib ( Lib.hs, Lib.o )\n")
w(sys.stderr, b"Lib.hs:3:1: warning: [-Wunused-binds] defined but not used\n")
w(sys.stdout, b"[2 of 3] Compiling Main ( Main.hs, Main.o )\n")
w(sys.stderr, b"Main.hs:4:1: error: ambiguous type variable arising from a use of 'mempty'\n")
if mode == "signal":
    os.kill(os.getpid(), signal.SIGTERM)
if mode != "fail":
    w(sys.stdout, b"[3 of 3] Linking app\n")
sys.exit(1 if mode == "fail" else 0)
'''

DRIVER = r'''
import io, os, sys
sys.path.insert(0, sys.argv[1])
import ghc_testsuite_compiler_adapter as adapter
fake_mode, auto, driver_mode = sys.argv[2], sys.argv[3] == "1", sys.argv[4]
extra = sys.argv[5:]
env = dict(os.environ, FAKE_STREAM_MODE=fake_mode)
argv = [sys.executable, extra[0], "--make", "Main.hs"]
if auto:
    argv.insert(2, "--testsuite-auto-link")
if driver_mode == "devnull":
    fd = os.open("/dev/null", os.O_WRONLY)
    os.dup2(fd, 1); os.dup2(fd, 2)
    with open(extra[2], "w") as fh:
        fh.write("1" if adapter._stdout_stderr_joined() else "0")
    sys.exit(0)
if driver_mode == "samefile":
    fh = open(extra[1], "ab", buffering=0)
    os.dup2(fh.fileno(), 1); os.dup2(fh.fileno(), 2)
    verdict = adapter._stdout_stderr_joined()
    fh.close()
    with open(extra[2], "w") as out:
        out.write("1" if verdict else "0")
    sys.exit(0)
if driver_mode == "nofileno":
    class NoFileno:
        def __init__(self): self.buffer = io.BytesIO()
        def fileno(self): raise OSError("no fileno")
        def write(self, _s): pass
        def flush(self): pass
    co, ce = NoFileno(), NoFileno()
    sys.stdout, sys.stderr = co, ce
    rc = adapter.run_compiler_and_forward(argv, env)
    open(extra[1], "wb").write(co.buffer.getvalue())
    open(extra[2], "wb").write(ce.buffer.getvalue())
    sys.exit(rc if rc >= 0 else 128 - rc)
sys.exit(adapter.run_compiler_and_forward(argv, env))
'''


class AutoLinkStreams(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="automake-streams-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.fake = self.dir / "fake_compiler.py"
        self.fake.write_text(FAKE)
        self.driver = self.dir / "driver.py"
        self.driver.write_text(DRIVER)

    def run_driver(self, mode="ok", auto=True, driver_mode="normal",
                   joined=False, extra=()):
        argv = [sys.executable, str(self.driver), str(ROOT / "scripts"),
                mode, "1" if auto else "0", driver_mode, str(self.fake),
                *[str(e) for e in extra]]
        kw = dict(timeout=30, cwd=self.dir)
        if joined:
            return subprocess.run(argv, stdout=subprocess.PIPE,
                                  stderr=subprocess.STDOUT, **kw)
        return subprocess.run(argv, capture_output=True, **kw)

    def test_regression_joined_pipe_preserves_order_on_success(self):
        r = self.run_driver(joined=True)
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, ORDERED)

    def test_regression_joined_pipe_failed_link_keeps_order_and_rc(self):
        r = self.run_driver(mode="fail", joined=True)
        self.assertEqual(r.returncode, 1)
        self.assertEqual(r.stdout, ORDERED_FAIL)
        self.assertNotIn(b"Linking", r.stdout)

    def test_positive_joined_regular_file_preserves_order(self):
        target = self.dir / "joined.log"
        with open(target, "wb") as fh:
            argv = [sys.executable, str(self.driver),
                    str(ROOT / "scripts"), "ok", "1", "normal",
                    str(self.fake)]
            r = subprocess.run(argv, stdout=fh, stderr=subprocess.STDOUT,
                               timeout=30, cwd=self.dir)
        self.assertEqual(r.returncode, 0)
        self.assertEqual(target.read_bytes(), ORDERED)

    def test_positive_signal_death_preserved_on_joined_route(self):
        r = self.run_driver(mode="signal", joined=True)
        self.assertEqual(r.returncode, -signal.SIGTERM)
        self.assertEqual(r.stdout, ORDERED_FAIL)

    def test_positive_detector_distinguishes_same_and_distinct_files(self):
        verdict = self.dir / "verdict.txt"
        log = self.dir / "shared.log"
        r = self.run_driver(driver_mode="samefile", joined=False,
                            extra=(log, verdict))
        self.assertEqual(r.returncode, 0, r.stderr[-800:])
        self.assertEqual(verdict.read_text(), "1")

    def test_negative_distinct_pipes_keep_separate_streams(self):
        r = self.run_driver()
        self.assertEqual(r.returncode, 0, r.stderr[-800:])
        self.assertEqual(r.stdout, OUT1 + OUT2 + OUT3)
        self.assertEqual(r.stderr, ERR1 + ERR2)

    def test_negative_non_auto_link_joined_keeps_legacy_order(self):
        r = self.run_driver(auto=False, joined=True)
        self.assertEqual(r.returncode, 0, r.stdout[-800:])
        self.assertEqual(r.stdout, LEGACY_CONCAT)

    def test_negative_no_fileno_streams_fall_back_separate(self):
        out_file, err_file = self.dir / "out.bin", self.dir / "err.bin"
        r = self.run_driver(driver_mode="nofileno",
                            extra=(out_file, err_file))
        self.assertEqual(r.returncode, 0, r.stderr[-800:])
        self.assertEqual(out_file.read_bytes(), OUT1 + OUT2 + OUT3)
        self.assertEqual(err_file.read_bytes(), ERR1 + ERR2)

    def test_negative_devnull_pair_is_not_joined(self):
        verdict = self.dir / "verdict.txt"
        r = self.run_driver(driver_mode="devnull", extra=(self.dir / "x", verdict))
        self.assertEqual(r.returncode, 0)
        self.assertEqual(verdict.read_text(), "0")


if __name__ == "__main__":
    unittest.main()
