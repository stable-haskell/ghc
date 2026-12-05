# SPDX-License-Identifier: Apache-2.0
"""Module gate for W0.10 bench baseline (no Makefile target).

Runs tests/bench with the phases flag proven off by default. Intended to avoid
Makefile conflicts with concurrent W0.3 build-layout work.
"""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def main() -> int:
    # Force a clean default-off environment for the gate process itself.
    os.environ.pop("GHCJVM_BENCH_PHASES", None)
    # Mirror foundation-tests: discover under the suite dir; put the repo root
    # on sys.path so `import bench` resolves (single cached lookup).
    root = str(ROOT)
    if root not in sys.path:
        sys.path.insert(0, root)
    loader = unittest.TestLoader()
    suite = loader.discover(
        start_dir=str(ROOT / "tests" / "bench"),
        pattern="test_*.py",
    )
    result = unittest.TextTestRunner(verbosity=2).run(suite)
    return 0 if result.wasSuccessful() else 1


if __name__ == "__main__":
    raise SystemExit(main())
