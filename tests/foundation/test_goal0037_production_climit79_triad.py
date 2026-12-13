#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 climit79: bounded production closure compile, no partials.
Regression: exe lane was unbounded (1800 s wall only, no CPU limit,
no RTS heap cap); a failed publish could leave jar without digest.
Positive (+): exe argv carries +RTS -M9600m -RTS exactly once,
run_exe_compile is a single subprocess.run with wall min(existing,
1290) and the CPU-limit preexec, stricter inherited limits are
retained, and publish is atomic.
Negative (-): non-positive timeouts refuse, failed jar replace
keeps the prior pair, failed digest replace withdraws
both, and a failed atomic write leaves no partial file or temps.
Behavioural only: public APIs, mocked subprocess, temp dirs only.
"""
from __future__ import annotations
import subprocess, tempfile, unittest
from pathlib import Path
from unittest import mock
import sys
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as jar  # noqa: E402

INF = jar.resource.RLIM_INFINITY if jar.resource else -1
class Climit79Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="climit79-"); self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.exe = self.dir / "ghc"; self.exe.write_bytes(b"fake-exe")
        self.boot = self.dir / "GHC.Internal.Base.jstg.json"
        self.boot.write_text('{"format":"jstg","version":"2.3-draft"}')
        self.closure = self.dir / "Data.Extra.jstg.json"
        self.closure.write_text('{"format":"jstg","version":"2.3-draft"}')
        self.th = self.dir / "GHC.Internal.TH.Syntax.jstg.json"
        self.th.write_text('{"format":"jstg","version":"2.3-draft"}')
        self.out = self.dir / "closure-archive.jar"
        self.digest = self.dir / "closure-archive.digest"

    def argv(self):
        return jar.exe_closure_argv(self.exe, self.out, [self.boot],
                                     [self.closure], [self.th])

    def test_regression_argv_bounded_exactly_once(self):
        argv = self.argv()
        self.assertEqual(argv[:5], [str(self.exe), "+RTS", "-M9600m", "-RTS", "--target=jvm"])
        self.assertEqual(argv.count("-M9600m"), 1)
        self.assertEqual(argv.count("+RTS"), 1)
        self.assertEqual(argv.count(str(self.exe)), 1)
        self.assertEqual((jar.EXE_CPU_LIMIT_SECS, jar.EXE_WALL_LIMIT_SECS), (1260, 1290))
        self.assertEqual(jar.BUILD_TIMEOUT_SECS, 1800)  # legacy lane unchanged

    def test_positive_wall_retains_stricter_existing(self):
        self.assertEqual(jar.effective_exe_wall_timeout_secs(), 1290)
        self.assertEqual(jar.effective_exe_wall_timeout_secs(1800), 1290)
        self.assertEqual(jar.effective_exe_wall_timeout_secs(1290), 1290)
        self.assertEqual(jar.effective_exe_wall_timeout_secs(600), 600)
        self.assertEqual(jar.effective_exe_wall_timeout_secs(1), 1)

    def test_positive_cpu_retains_stricter_inherited(self):
        self.assertEqual(jar._effective_cpu_limit(INF, INF), (1260, 1260))
        self.assertEqual(jar._effective_cpu_limit(2000, 3000), (1260, 1260))
        self.assertEqual(jar._effective_cpu_limit(100, INF), (100, 100))
        self.assertEqual(jar._effective_cpu_limit(INF, 500), (500, 500))
        self.assertEqual(jar._effective_cpu_limit(100, 50), (50, 50))

    def test_positive_single_bounded_invocation_mocked(self):
        done = subprocess.CompletedProcess(self.argv(), 0, stdout="", stderr="")
        with mock.patch.object(jar.subprocess, "run", return_value=done) as run:
            proc = jar.run_exe_compile(self.argv())
        self.assertIs(proc, done)
        run.assert_called_once()
        args, kw = run.call_args
        self.assertEqual(args[0][:4], [str(self.exe), "+RTS", "-M9600m", "-RTS"])
        self.assertEqual(kw["timeout"], 1290)
        self.assertEqual(kw["capture_output"], True)
        self.assertEqual(kw["text"], True)
        self.assertIs(kw["preexec_fn"], jar._apply_exe_cpu_limit)
        with mock.patch.object(jar.subprocess, "run", return_value=done) as run2:
            jar.run_exe_compile(self.argv(), wall_timeout_secs=600)
        self.assertEqual(run2.call_args.kwargs["timeout"], 600)

    def test_positive_fingerprint_binds_limits(self):
        base = jar._exe_fingerprint(self.exe, [self.boot], [self.closure])
        self.assertEqual(base, jar._exe_fingerprint(self.exe, [self.boot], [self.closure]))
        with mock.patch.object(jar, "EXE_RTS_HEAP_LIMIT", "-M1024m"):
            self.assertNotEqual(base, jar._exe_fingerprint(self.exe, [self.boot], [self.closure]))

    def test_positive_publish_pair_and_atomic_write(self):
        tmp_jar = self.dir / "tmp.jar"; tmp_jar.write_bytes(b"jar-bytes")
        jar._publish_jar_and_digest(tmp_jar, self.out, self.digest, "abc123")
        self.assertEqual(self.out.read_bytes(), b"jar-bytes")
        self.assertEqual(self.digest.read_text(), "abc123\n")
        self.assertFalse(tmp_jar.exists())
        jar._write_text_atomic(self.dir / "audit.json", "{}\n")
        self.assertEqual((self.dir / "audit.json").read_text(), "{}\n")
        self.assertEqual(sorted(p.name for p in self.dir.glob("*.tmp")), [])

    def test_negative_nonpositive_wall_refused(self):
        for bad in (0, -1, -1290):
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):
                    jar.effective_exe_wall_timeout_secs(bad)
        with mock.patch.object(jar.subprocess, "run") as run:
            with self.assertRaises(ValueError):
                jar.run_exe_compile(self.argv(), wall_timeout_secs=0)
        run.assert_not_called()

    def test_negative_failed_jar_replace_keeps_prior_pair(self):
        self.out.write_bytes(b"old-jar"); self.digest.write_text("old\n")
        tmp_jar = self.dir / "tmp.jar"; tmp_jar.write_bytes(b"new-jar")
        real_replace = jar.os.replace
        def flaky(src, dst, *a, **kw):
            if Path(dst) == self.out:
                raise OSError("jar replace failed")
            return real_replace(src, dst, *a, **kw)
        with mock.patch.object(jar.os, "replace", flaky):
            with self.assertRaises(OSError):
                jar._publish_jar_and_digest(tmp_jar, self.out, self.digest, "new")
        self.assertEqual(self.out.read_bytes(), b"old-jar")
        self.assertEqual(self.digest.read_text(), "old\n")
        self.assertFalse(tmp_jar.exists())
        self.assertEqual(sorted(p.name for p in self.dir.glob("*.tmp")), [])

    def test_negative_failed_digest_replace_withdraws_both(self):
        tmp_jar = self.dir / "tmp.jar"; tmp_jar.write_bytes(b"new-jar")
        real_replace = jar.os.replace
        def flaky(src, dst, *a, **kw):
            if Path(dst) == self.digest:
                raise OSError("digest replace failed")
            return real_replace(src, dst, *a, **kw)
        with mock.patch.object(jar.os, "replace", flaky):
            with self.assertRaises(OSError):
                jar._publish_jar_and_digest(tmp_jar, self.out, self.digest, "new")
        self.assertFalse(self.out.exists())
        self.assertFalse(self.digest.exists())
        self.assertFalse(tmp_jar.exists())
        self.assertEqual(sorted(p.name for p in self.dir.glob("*.tmp")), [])

    def test_negative_atomic_write_failure_leaves_nothing(self):
        target = self.dir / "sub" / "audit.json"
        target.parent.mkdir()
        with mock.patch.object(jar.os, "replace", side_effect=OSError("boom")):
            with self.assertRaises(OSError):
                jar._write_text_atomic(target, "partial")
        self.assertFalse(target.exists())
        self.assertEqual(sorted(p.name for p in target.parent.glob("*.tmp")), [])

if __name__ == "__main__":
    unittest.main()
