#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""R04, Goal 0021: the advertised wall cap must bound a SILENT child.

`scripts/build_native_ghc.sh` supervises the bootstrap with an embedded Python
loop. That loop called `proc.stdout.readline()`, which BLOCKS, and only checked
the deadline afterwards -- so a child producing no output was never measured
against the cap at all, and `make native-ghc` did not enforce the bound it
advertises. The catalogued probe measured a two-second silent child returning
success after ~2.06s under a one-second cap.

This runs the wrapper's REAL embedded loop, extracted from the shipped script,
against a bounded substitute child. It does not build GHC and does not need Nix.

TWO FIXES IN THIS FILE'S SUBJECT HAVE NO CONTROL, and say so rather than
carrying a test that merely looks like one:

* **The drain before break (M1a).** It runs only when a write and an exit land
  strictly between a select timeout and the following `poll()` -- microseconds,
  not schedulable. A test with a child writing 1.2s in stays green with the
  drain deleted, because the NEXT select reads it.
* **The EOF-while-running guard (M1b).** Reaching it needs every copy of the
  pipe's write end closed while the process runs, and `make` holds one for the
  whole build, so it cannot be reached through this wrapper at all. A test
  asserting a `1>&-` recipe was written, measured with CPU rather than wall
  time, and DELETED when mutation showed it green either way.

Both are cheap, correct and defensive. Neither is claimed as verified.
"""
from __future__ import annotations

import os
import re
import resource
import subprocess
import sys
import tempfile
import textwrap
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/build_native_ghc.sh"


def embedded_python() -> str:
    """The `python3 - <<'PY' ... PY` block, exactly as shipped."""
    text = SCRIPT.read_text(encoding="utf-8")
    m = re.search(r"python3 - <<'PY'\n(.*?)\nPY\n", text, re.S)
    assert m, "the embedded supervision block is no longer where this test looks"
    return m.group(1)


class WallCapBoundsASilentChild(unittest.TestCase):
    def _run(self, recipe: str, cap: int) -> tuple[int, float]:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            src.mkdir()
            (src / "Makefile").write_text(
                f"all:\n\t@{recipe}\n", encoding="utf-8"
            )
            env = os.environ.copy()
            env.update({
                "SRC": str(src),
                "LOG": str(Path(tmp) / "build.log"),
                "TIMEOUT_SECS": str(cap),
                "JOBS": "1",
                "GHC0": "true",
                "CABAL0": "true",
            })
            began = time.monotonic()
            proc = subprocess.run(
                [sys.executable, "-c", embedded_python()],
                env=env, capture_output=True, text=True, timeout=cap + 30,
            )
            return proc.returncode, time.monotonic() - began

    def test_a_silent_child_is_killed_at_the_cap(self) -> None:
        """Negative control. The child prints nothing and outlives the cap."""
        cap = 2
        rc, elapsed = self._run("sleep 30", cap)
        self.assertNotEqual(rc, 0, "a child that outlived the cap must not succeed")
        self.assertLess(
            elapsed, cap + 15,
            f"the cap is {cap}s but supervision took {elapsed:.1f}s; a silent "
            "child is not being measured against the deadline",
        )

    def test_a_partial_line_without_a_newline_is_not_lost(self) -> None:
        """The catalogued follow-up names this case explicitly.

        readline() would block on a trailing fragment; raw reads must still
        deliver it rather than dropping it at EOF.
        """
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            src.mkdir()
            (src / "Makefile").write_text(
                "all:\n\t@printf 'no-newline-here'\n", encoding="utf-8"
            )
            logp = Path(tmp) / "build.log"
            env = os.environ.copy()
            env.update({
                "SRC": str(src), "LOG": str(logp), "TIMEOUT_SECS": "30",
                "JOBS": "1", "GHC0": "true", "CABAL0": "true",
            })
            proc = subprocess.run(
                [sys.executable, "-c", embedded_python()],
                env=env, capture_output=True, text=True, timeout=60,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("no-newline-here", logp.read_text(encoding="utf-8"))

    def test_a_late_final_line_is_not_lost_when_the_child_exits(self) -> None:
        """M1a: the drain-before-break case.

        The loop reached its exit branch through a `select` TIMEOUT and broke
        without reading the pipe, so anything the child wrote between that
        timeout and the `poll()` was dropped -- and what a build writes last is
        its error text. Here the child is silent past the first select cycle,
        then writes and exits at once.

        **This is a regression test for late output, NOT a control for the
        race.** Verified by mutation: deleting the drain loop leaves this test
        green, because a child that writes 1.2s in is read by the NEXT select
        rather than by the drain. The drain only runs when a write and an exit
        land strictly between a select timeout and the following `poll()`, a
        window of microseconds that cannot be scheduled deterministically. The
        drain is therefore a **defensive fix with no control**, and that is
        declared rather than implied.
        """
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            src.mkdir()
            (src / "Makefile").write_text(
                "all:\n\t@sleep 1.2; printf 'make: *** [all] Error 2\\n'\n",
                encoding="utf-8",
            )
            logp = Path(tmp) / "build.log"
            env = os.environ.copy()
            env.update({
                "SRC": str(src), "LOG": str(logp), "TIMEOUT_SECS": "30",
                "JOBS": "1", "GHC0": "true", "CABAL0": "true",
            })
            proc = subprocess.run(
                [sys.executable, "-c", embedded_python()],
                env=env, capture_output=True, text=True, timeout=60,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("Error 2", logp.read_text(encoding="utf-8"))

    def test_the_drain_recovers_output_written_after_a_select_timeout(self) -> None:
        """M1a, now a REAL control (M-C, review round 2).

        I withdrew this as untestable. It is testable: fault-inject the select
        so it reports a timeout while the child writes and exits, which is the
        window the drain exists for. Verified by mutation -- deleting the drain
        loop turns this red.
        """
        src = embedded_python().replace(
            "if sel.select(timeout=max(0.0, min(1.0, remaining))):",
            "if _FAULT(sel, max(0.0, min(1.0, remaining))):",
            1,
        )
        harness = (
            "import time\n"
            "_first = [True]\n"
            "def _FAULT(sel, t):\n"
            "    r = sel.select(timeout=t)\n"
            "    if _first[0] and r:\n"
            "        _first[0] = False\n"
            "        time.sleep(0.3)\n"
            "        return []\n"
            "    return r\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            s = Path(tmp) / "src"
            s.mkdir()
            (s / "Makefile").write_text(
                "all:\n\t@printf 'make: *** [all] Error 2\\n'\n", encoding="utf-8"
            )
            logp = Path(tmp) / "build.log"
            env = os.environ.copy()
            env.update({
                "SRC": str(s), "LOG": str(logp), "TIMEOUT_SECS": "30",
                "JOBS": "1", "GHC0": "true", "CABAL0": "true",
            })
            proc = subprocess.run(
                [sys.executable, "-c", harness + src],
                env=env, capture_output=True, text=True, timeout=60,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn(
                "Error 2", logp.read_text(encoding="utf-8"),
                "the child wrote and exited across a select timeout and the "
                "output was dropped; a build's last line is its error text",
            )

    def test_eof_while_the_child_still_runs_does_not_spin(self) -> None:
        """M1b, now a REAL control (M-C, review round 2).

        I claimed this was unreachable because `make` holds the pipe's write
        end. But argv[0] is `make` resolved from PATH, so a PATH-shadowed `make`
        that closes both descriptors and sleeps reaches it. Measured by CPU,
        not wall time -- a spin costs a core, not a clock.
        """
        with tempfile.TemporaryDirectory() as tmp:
            fake_bin = Path(tmp) / "bin"
            fake_bin.mkdir()
            fake_make = fake_bin / "make"
            fake_make.write_text("#!/bin/sh\nexec 1>&- 2>&-\nsleep 3\n", encoding="utf-8")
            fake_make.chmod(0o755)
            s = Path(tmp) / "src"
            s.mkdir()
            env = os.environ.copy()
            env.update({
                "SRC": str(s), "LOG": str(Path(tmp) / "build.log"),
                "TIMEOUT_SECS": "10", "JOBS": "1", "GHC0": "true", "CABAL0": "true",
                "PATH": f"{fake_bin}:{env.get('PATH', '')}",
            })
            before = resource.getrusage(resource.RUSAGE_CHILDREN)
            subprocess.run(
                [sys.executable, "-c", embedded_python()],
                env=env, capture_output=True, text=True, timeout=60,
            )
            after = resource.getrusage(resource.RUSAGE_CHILDREN)
            cpu = (after.ru_utime - before.ru_utime) + (after.ru_stime - before.ru_stime)
            self.assertLess(
                cpu, 1.0,
                f"supervision burned {cpu:.2f}s of CPU while the child slept; a "
                "closed pipe is being selected on after EOF",
            )

    def test_a_talkative_child_still_streams_and_succeeds(self) -> None:
        """Positive control. Passes in both directions, so the repair cannot be
        'always kill' or 'never read output'."""
        rc, _ = self._run("echo hello; echo world", 30)
        self.assertEqual(rc, 0)


if __name__ == "__main__":
    unittest.main()
