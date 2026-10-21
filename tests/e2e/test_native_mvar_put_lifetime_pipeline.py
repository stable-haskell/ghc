# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""D-041 put-lifetime acceptance using the maintained differential pipeline.

Requires the shared _Case interface delivered in 68a6ccca6eccba99d76093da92939cad582fe0c6.
That dependency is not copied here. The shared body preserves native O0/O1
byte agreement, ordinary installed compilation, two copied-JAR launches,
source/tool/profile bindings, admission refusals, limits and owned cleanup.

The fixture prints seven fixed success lines. Its two park-setup guards
print only on failure. All compilation and execution remain UNRUN.
"""
from __future__ import annotations

import importlib.util
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


base = _load("async_stm_thunk_pipeline_for_mvar_put",
             ROOT / "tests/e2e/test_native_async_stm_thunk_pipeline.py")


class _MVarPutCase(base._Case):
    definition_file = Path(__file__)
    label = "mvar-put-lifetime"
    fixture = ROOT / "tests/e2e/fixtures/mvar_put_lifetime/Main.hs"
    fixture_sha256 = "d331f6409c5f69e03981873c314732397c05ff2445216f06531843477901fff7"
    expected_exact = (
        b"ok failed tryPut preserves value\n"
        b"ok put and tryPut return with exact values\n"
        b"ok ordinary cancellation caught\n"
        b"ok cancel does not commit pending value\n"
        b"ok reforce conserves both payloads\n"
        b"ok prefix and suffix run once\n"
        b"ok shared result never repeats put\n"
    )
    required_markers = (
        "putMVar box 22",
        "ThreadBlocked BlockedOnMVar",
        "parked <- awaitPutPark worker 100000",
        "throwTo worker ThreadKilled",
        "reparked <- awaitPutPark resumer 100000",
        "startsAfter == 1 && endsAfter == 1",
        "again <- evaluate shared",
        "leftover == Nothing",
    )
    jar_stem = "MVarPutLifetime"
    expected_lines = 7
    lines_noun = "seven"


class NativeMVarPutLifetimePipeline(unittest.TestCase):
    """One test, with no inherited discoverable pipeline methods."""

    CASE = _MVarPutCase

    def test_put_lifetime(self) -> None:
        base.NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk(self)


if __name__ == "__main__":
    unittest.main()
