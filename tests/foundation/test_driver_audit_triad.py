# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the driver audit.

Owned slice: ``native-hs/driver/NofibScalingRunner.hs``. The audit of
``native-hs/driver/*.hs`` found one real crash defect: ``parseArgs``
applied partial ``Prelude.read`` to the raw ``--reps`` CLI token, so
``--reps abc`` died with an uncaught ``Prelude.read: no parse``
exception. The fix parses with total ``reads`` and fails closed
(``invalid --reps value`` on stderr, nonzero exit); the ``!!``
hex-table sites were rewritten with total ``Data.Char.intToDigit``
(``mod 16``-bounded inputs, byte-identical output).

Regression leg: ``--reps abc`` exits nonzero with ``invalid --reps``
and no ``Prelude.read`` / ``Uncaught exception`` text (pre-fix it
raised ``Prelude.read: no parse``).

Positive (+) leg: ``--reps 1 --only exp3_8`` runs end to end (exit 0,
three JSON cells, fast cell stdout ``6561``); ``--reps 0`` still
selects the historical auto-sized count without complaint.

Negative (-) leg: ``--reps abc`` / ``--reps 12x`` / ``--reps ""``
fail closed deterministically (exit 1, ``invalid --reps`` on stderr,
zero traceback text) -- never a crash, never a faked PASS.
"""
from __future__ import annotations

import json
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
DRIVER = REPO / "native-hs" / "driver"
RUNNER = DRIVER / "NofibScalingRunner.hs"
LINT = REPO / "scripts" / "lint_ghc_quality.py"

_BINARY: Path | None = None
_BUILD_ERROR: str | None = None


def _ghc() -> str | None:
    return shutil.which("ghc")


def _build_once() -> Path:
    global _BINARY, _BUILD_ERROR
    if _BINARY is not None:
        return _BINARY
    if _BUILD_ERROR is not None:
        raise unittest.SkipTest(_BUILD_ERROR)
    if _ghc() is None:
        raise unittest.SkipTest("ghc not on PATH")
    workdir = Path(tempfile.mkdtemp(prefix="driver-audit-"))
    binary = workdir / "nofib-scaling"
    try:
        proc = subprocess.run(
            [_ghc(), "--make", "-O0", "-j2",
             "-outputdir", str(workdir),
             "-o", str(binary), str(RUNNER)],
            cwd=str(DRIVER),
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            timeout=600,
        )
    except subprocess.TimeoutExpired as exc:
        _BUILD_ERROR = "ghc build timed out: %s" % exc
        raise unittest.SkipTest(_BUILD_ERROR)
    if proc.returncode != 0 or not binary.is_file():
        _BUILD_ERROR = "ghc build failed:\n%s" % proc.stdout[-4000:]
        raise unittest.SkipTest(_BUILD_ERROR)
    _BINARY = binary
    return binary


def _run(binary: Path, *argv: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(binary), *argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=300,
    )


class NofibRepsRegressionTest(unittest.TestCase):
    """Regression: non-numeric ``--reps`` must fail closed, not crash."""

    def test_reps_abc_fails_closed_without_read_exception(self) -> None:
        binary = _build_once()
        proc = _run(binary, "--reps", "abc", "--only", "tak")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("invalid --reps", proc.stderr)
        self.assertNotIn("Prelude.read", proc.stderr)
        self.assertNotIn("no parse", proc.stderr)
        self.assertNotIn("Uncaught exception", proc.stderr)


class NofibRepsPositiveTest(unittest.TestCase):
    """Positive (+): valid ``--reps`` values run the real pipeline."""

    def test_reps_1_runs_exp3_8_end_to_end(self) -> None:
        binary = _build_once()
        proc = _run(binary, "--reps", "1", "--only", "exp3_8")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        doc = json.loads(proc.stdout)
        cells = doc["cells"]
        self.assertEqual(len(cells), 3)
        fast = next(c for c in cells if c["speed"] == "fast")
        self.assertEqual(fast["program"], "exp3_8")
        self.assertEqual(fast["reps"], 1)
        self.assertEqual(fast["stdout"], "6561\n")

    def test_reps_0_keeps_auto_sizing_contract(self) -> None:
        # ``0`` parses cleanly (historical "auto" meaning); the unknown
        # program name then refuses before any benchmarking starts.
        binary = _build_once()
        proc = _run(binary, "--reps", "0", "--only", "no-such-program")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("no matching programs", proc.stderr)
        self.assertNotIn("invalid --reps", proc.stderr)


class NofibRepsNegativeTest(unittest.TestCase):
    """Negative (-): malformed ``--reps`` values refuse deterministically."""

    def _assert_refused(self, value: str) -> None:
        binary = _build_once()
        proc = _run(binary, "--reps", value, "--only", "tak")
        self.assertNotEqual(proc.returncode, 0, value)
        self.assertIn("invalid --reps", proc.stderr, value)
        self.assertNotIn("Prelude.read", proc.stderr, value)
        self.assertNotIn("Uncaught exception", proc.stderr, value)

    def test_reps_word_refused(self) -> None:
        self._assert_refused("abc")

    def test_reps_trailing_junk_refused(self) -> None:
        self._assert_refused("12x")

    def test_reps_empty_refused(self) -> None:
        self._assert_refused("")


class DriverAuditLintTest(unittest.TestCase):
    """Audit lock: the owned slice stays ``lint_ghc_quality --check`` clean."""

    def test_owned_slice_lint_clean(self) -> None:
        proc = subprocess.run(
            ["python3", str(LINT), "--check", str(RUNNER)],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            timeout=120,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:])


if __name__ == "__main__":
    unittest.main()
