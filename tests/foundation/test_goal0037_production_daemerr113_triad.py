# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Warm --daemon capture failure isolation: a flagged invalid request
must reply one error line, keep the daemon alive, and retain the
sealed warm cache (restoring the valid source is then cached, not
recompiled). Before the fix the warm load inherited the CLI
exitFailure callback and the resident daemon died on the request.
"""
import os
import select
import subprocess
import time

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

# The daemon links the picked entry with no baked arguments, so the
# entry must be arity 0 returning Int; I# 1# is the bridge-supported
# boxed-once unlifted kernel shape (cf. StgMultiTargetCheck).
VALID = ("{-# LANGUAGE MagicHash #-}\nmodule WarmSafe where\n"
         "import GHC.Exts (Int(I#))\n"
         "{-# NOINLINE entry #-}\n"
         "entry :: Int\nentry = I# 1#\n")
CHANGED = VALID.replace("I# 1#", "I# 2#")
# SafeFlags13.hs pragma lines (GHC 9.14.1 testsuite), module renamed.
FLAGGED = ("{-# LANGUAGE Trustworthy #-}\n{-# LANGUAGE Unsafe #-}\n"
           "-- | Basic test to see if Safe flags compiles\n"
           "module WarmSafe where\n\nf :: Int\nf = 1\n")
FLAGGED_REV = ("{-# LANGUAGE Unsafe #-}\n{-# LANGUAGE Trustworthy #-}\n"
               "module WarmSafe where\n\nf :: Int\nf = 1\n")


class WarmDaemonIsolation(InstalledCompilerFixture):
    def spawn(self, land, **env):
        err = open(land / "daemon.stderr", "wb")
        proc = subprocess.Popen([str(self.ghc), "--daemon"], cwd=land,
                                env={**self.child, **env}, stdin=subprocess.PIPE,
                                stdout=subprocess.PIPE, stderr=err)
        self.addCleanup(err.close)
        self.addCleanup(self.stop, proc)
        return proc

    @staticmethod
    def stop(proc):
        proc.stdin.close()
        try:
            proc.wait(timeout=15)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait(timeout=15)
        finally:
            proc.stdout.close()

    def ask(self, proc, line, want, timeout=600):
        proc.stdin.write((line + "\n").encode())
        proc.stdin.flush()
        buf = getattr(proc, "_buf", b"")
        fd = proc.stdout.fileno()
        deadline = time.monotonic() + timeout
        while buf.count(b"\n") < want:
            ready, _, _ = select.select([fd], [], [], max(0, deadline - time.monotonic()))
            self.assertTrue(ready, f"daemon silent after {line!r}; buf={buf!r}")
            chunk = os.read(fd, 4096)
            self.assertTrue(chunk, f"daemon EOF after {line!r}; buf={buf!r}")
            buf += chunk
            if buf.startswith(b"error:") and b"\n" in buf:
                break
        lines = buf.split(b"\n")
        proc._buf = b"\n".join(lines[want:])
        return [ln.decode() for ln in lines[:want]]

    def compile(self, proc):
        return self.ask(proc, "compile WarmSafe.hs", 2)

    def flagged_sequence(self, stem, invalid):
        land = self.workdir(stem)
        src = land / "WarmSafe.hs"
        src.write_text(VALID)
        proc = self.spawn(land)
        self.assertEqual(self.compile(proc),
                         ["compiled: WarmSafe", "cached: -"])
        src.write_text(invalid)
        bad = self.ask(proc, "compile WarmSafe.hs", 1)
        self.assertTrue(bad[0].startswith("error: compile failed: "), bad)
        self.assertIsNone(proc.poll(), "daemon died on invalid flagged request")
        self.assertEqual(self.ask(proc, "ping", 1), ["pong"])
        src.write_text(VALID)
        # Cache preserved across the failure: restored source is
        # cached against the pre-failure seal, not recompiled.
        self.assertEqual(self.compile(proc),
                         ["compiled: -", "cached: WarmSafe"])
        self.assertIsNone(proc.poll())

    def test_regression_flagged_request_then_recovery(self):
        self.flagged_sequence("warmregr", FLAGGED)

    def test_positive_valid_warm_cache_advances(self):
        land = self.workdir("warmpos")
        (land / "WarmSafe.hs").write_text(VALID)
        proc = self.spawn(land)
        self.assertEqual(self.compile(proc),
                         ["compiled: WarmSafe", "cached: -"])
        self.assertEqual(self.compile(proc),
                         ["compiled: -", "cached: WarmSafe"])
        self.assertEqual(self.ask(proc, "ping", 1), ["pong"])
        self.assertIsNone(proc.poll())

    def test_negative_reversed_safe_modes_isolated(self):
        self.flagged_sequence("warmneg", FLAGGED_REV)

    def test_negative_type_error_does_not_exit_daemon(self):
        self.flagged_sequence("warmtype", "module WarmSafe where\nx :: Bool\nx = (1 :: Int)\n")

    def test_regression_scratch_failure_recovery_and_cache(self):
        land = self.workdir("warmio")
        src = land / "WarmSafe.hs"
        src.write_text(VALID)
        scratch = land / "tmp"
        scratch.mkdir()
        proc = self.spawn(land, TMPDIR=str(scratch))
        self.assertEqual(self.compile(proc), ["compiled: WarmSafe", "cached: -"])
        scratch.rename(land / "oldtmp")
        scratch.write_text("not a directory")
        src.write_text(CHANGED)
        self.assertEqual(self.ask(proc, "compile WarmSafe.hs", 1),
                         ["error: compile failed: compiler I/O error"])
        self.assertEqual(self.ask(proc, "ping", 1), ["pong"])
        self.assertEqual(scratch.read_text(), "not a directory")
        scratch.unlink()
        scratch.mkdir()
        src.write_text(VALID)
        self.assertEqual(self.compile(proc), ["compiled: -", "cached: WarmSafe"])
        src.write_text(CHANGED)
        self.assertEqual(self.compile(proc), ["compiled: WarmSafe", "cached: -"])
