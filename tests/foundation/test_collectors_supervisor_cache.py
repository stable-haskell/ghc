# SPDX-License-Identifier: Apache-2.0
"""Supervisor-dir threading triad: per-output candidate, no retained global.

Sandbox may forbid the shared SUPERVISOR_CACHE, so a campaign selects a
private candidate via ensure_supervisor_binary(out) and threads
supervisor_dir=out through the runner (cold fork, warm cell) to every
run_supervised call. Selection is per output path only: there is no
mutable retained-supervisor state, so one campaign's private binary must
never leak into a later call that names a different (or no) root. The
Python fallback must report wall_ns in nanoseconds, and an explicit
supervisor that cannot launch must fail loudly, not silently fall back.
"""

from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
for _p in (ROOT / "scripts", ROOT / "benchmarks" / "harness"):
    if str(_p) not in sys.path:
        sys.path.insert(0, str(_p))

import collectors  # noqa: E402
import run_native_vs_jvm_bench as bench  # noqa: E402

FAKE_SUPERVISOR = '''#!/usr/bin/env python3
import json, subprocess, sys, time
from pathlib import Path
def main():
    argv = sys.argv[1:]; out = None; timeout_ms = 30000; cmd = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a == "--out": out = argv[i+1]; i += 2
        elif a in ("--stdout-limit", "--stderr-limit"): i += 2
        elif a == "--timeout-ms": timeout_ms = int(argv[i+1]); i += 2
        elif a == "--": cmd = argv[i+1:]; break
        else: i += 1
    try: Path(sys.argv[0] + ".used").write_text("used")
    except OSError: pass
    outdir = Path(out); outdir.mkdir(parents=True, exist_ok=True)
    t0 = time.monotonic_ns(); kind = "exit"; code = 0
    with open(outdir / "stdout.bin", "wb") as so, open(outdir / "stderr.bin", "wb") as se:
        try:
            proc = subprocess.run(cmd, stdout=so, stderr=se,
                                  timeout=timeout_ms / 1000.0)
            code = proc.returncode
            if code < 0: kind = "signal"
        except subprocess.TimeoutExpired:
            kind = "timeout"
    print(json.dumps({"wall_ns": time.monotonic_ns() - t0, "user_cpu_ns": 0,
                      "system_cpu_ns": 0, "peak_rss_bytes": None,
                      "exit_kind": kind, "exit_code": code, "signal": None,
                      "stdout_truncated": False, "stderr_truncated": False}))
main()
'''

WARM_PROGRAM = '''#!/usr/bin/env python3
import sys, time
from pathlib import Path
args = dict(a[2:].split("=", 1) for a in sys.argv[1:] if a.startswith("--") and "=" in a)
time.sleep(0.05)
path = Path(args["metrics-out"])
path.parent.mkdir(parents=True, exist_ok=True)
n = int(args.get("iterations", "1"))
path.write_text("".join(f"sample wall_ns=1000 result=1 seed=1\\n" for _ in range(n)))
print("ok")
'''

SLEEP_OK = [sys.executable, "-c", "import time; time.sleep(0.05); print('ok')"]


class CollectorSupervisorCacheTests(unittest.TestCase):
    def setUp(self) -> None:
        self._tmp = tempfile.TemporaryDirectory(prefix="collector12-")
        self.addCleanup(self._tmp.cleanup)
        self.root = Path(self._tmp.name)
        blocked_parent = self.root / "blocked"
        blocked_parent.write_text("not a dir")
        cache_patch = mock.patch.object(
            collectors, "SUPERVISOR_CACHE", blocked_parent / "bench_supervisor"
        )
        cache_patch.start()
        self.addCleanup(cache_patch.stop)

    def _make_fake_supervisor(self, root: Path) -> Path:
        root.mkdir(parents=True, exist_ok=True)
        fake = root / "bench_supervisor"
        fake.write_text(FAKE_SUPERVISOR)
        fake.chmod(0o755)
        src_mtime = collectors.SUPERVISOR_SRC.stat().st_mtime
        os.utime(fake, (src_mtime, src_mtime))
        return fake

    def _used(self, fake: Path) -> bool:
        return Path(str(fake) + ".used").is_file()

    def _cold_fork(self, **kw) -> dict:
        return bench.run_cold_fork(
            {"variant": "native"}, runtime="native", base_argv=SLEEP_OK,
            fork=0, seed=1, extra_args=[], timeout_s=10.0, **kw,
        )

    def test_regression_cold_fork_selects_candidate_per_output_root(self):
        root_a, root_b = self.root / "a", self.root / "b"
        fake_a = self._make_fake_supervisor(root_a)
        fake_b = self._make_fake_supervisor(root_b)
        # Campaign pre-selection exactly as main() does it.
        self.assertEqual(collectors.ensure_supervisor_binary(root_a), fake_a)
        rec_a = self._cold_fork(supervisor_dir=root_a)
        self.assertTrue(self._used(fake_a), "root A candidate not used")
        self.assertFalse(self._used(fake_b))
        self.assertIsInstance(rec_a["wall_ns"], int)
        self.assertGreaterEqual(rec_a["wall_ns"], 20_000_000)
        self.assertEqual(rec_a["stdout"].strip(), b"ok")
        rec_b = self._cold_fork(supervisor_dir=root_b)
        self.assertTrue(self._used(fake_b), "root B candidate not used")
        self.assertGreaterEqual(rec_b["wall_ns"], 20_000_000)
        self.assertEqual(rec_b["stdout"].strip(), b"ok")

    def test_regression_warm_cell_threads_supervisor_dir(self):
        root_a = self.root / "a"
        fake_a = self._make_fake_supervisor(root_a)
        program = self.root / "warm_prog"
        program.write_text(WARM_PROGRAM)
        program.chmod(0o755)
        records, diagnostics = bench.run_warm_cell(
            {"variant": "native"}, runtime="native", program=program,
            java="unused", warmup=0, iterations=2, seed_base=1,
            timeout_s=10.0, out_dir=root_a, cell_label="cell",
            supervisor_dir=root_a,
        )
        self.assertTrue(self._used(fake_a), "warm cell ignored supervisor_dir")
        self.assertTrue(diagnostics["metrics_ok"])
        self.assertEqual(len(records), 2)

    def test_negative_no_supervisor_dir_never_leaks_previous_root(self):
        root_a = self.root / "a"
        fake_a = self._make_fake_supervisor(root_a)
        self.assertEqual(collectors.ensure_supervisor_binary(root_a), fake_a)
        # A later call naming no root must fall back, never reuse root A.
        result = collectors.run_supervised(SLEEP_OK, timeout_s=10.0)
        self.assertFalse(self._used(fake_a), "private binary leaked across calls")
        self.assertEqual(result.stdout.strip(), b"ok")
        rec = self._cold_fork()
        self.assertFalse(self._used(fake_a), "cold fork leaked previous root")
        self.assertEqual(rec["stdout"].strip(), b"ok")
        self.assertFalse(hasattr(collectors, "_RETAINED_SUPERVISOR"))

    def test_positive_fallback_wall_ns_is_nanoseconds(self):
        result = collectors.run_supervised(SLEEP_OK, timeout_s=10.0)
        self.assertIsInstance(result.wall_ns, int)
        self.assertGreaterEqual(result.wall_ns, 20_000_000)
        self.assertLess(result.wall_ns, 5_000_000_000)
        self.assertEqual(result.exit_kind, "exit")
        self.assertEqual(result.stdout.strip(), b"ok")

    def test_positive_explicit_supervisor_still_wins(self):
        fake = self._make_fake_supervisor(self.root / "a")
        result = collectors.run_supervised(
            SLEEP_OK, timeout_s=10.0, supervisor=fake
        )
        self.assertTrue(self._used(fake))
        self.assertIsInstance(result.wall_ns, int)
        self.assertGreaterEqual(result.wall_ns, 20_000_000)

    def test_negative_explicit_supervisor_launch_failure_propagates(self):
        missing = self.root / "no-such-supervisor"
        with self.assertRaises(OSError):
            collectors.run_supervised(
                SLEEP_OK, timeout_s=10.0, supervisor=missing
            )

    def test_negative_stale_candidate_falls_back(self):
        fake = self._make_fake_supervisor(self.root / "a")
        self.assertEqual(
            collectors.ensure_supervisor_binary(self.root / "a"), fake
        )
        stale = collectors.SUPERVISOR_SRC.stat().st_mtime - 10.0
        os.utime(fake, (stale, stale))
        result = collectors.run_supervised(SLEEP_OK, timeout_s=10.0)
        self.assertFalse(self._used(fake))
        self.assertIsInstance(result.wall_ns, int)
        self.assertGreaterEqual(result.wall_ns, 20_000_000)
        self.assertEqual(result.stdout.strip(), b"ok")

    def test_negative_missing_candidate_falls_back(self):
        fake = self._make_fake_supervisor(self.root / "a")
        self.assertEqual(
            collectors.ensure_supervisor_binary(self.root / "a"), fake
        )
        fake.unlink()
        result = collectors.run_supervised(SLEEP_OK, timeout_s=10.0)
        self.assertIsInstance(result.wall_ns, int)
        self.assertGreaterEqual(result.wall_ns, 20_000_000)
        self.assertEqual(result.stdout.strip(), b"ok")

    def test_negative_fallback_timeout_wall_ns_is_nanoseconds(self):
        argv = [sys.executable, "-c", "import time; time.sleep(5)"]
        result = collectors.run_supervised(argv, timeout_s=0.2)
        self.assertEqual(result.exit_kind, "timeout")
        self.assertTrue(result.censored)
        self.assertIsInstance(result.wall_ns, int)
        self.assertGreaterEqual(result.wall_ns, 100_000_000)
        self.assertLess(result.wall_ns, 5_000_000_000)


if __name__ == "__main__":
    unittest.main()
