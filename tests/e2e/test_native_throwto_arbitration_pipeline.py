# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Native differential and installed-JAR coverage for throwTo cancellation.

This wrapper supplies a maintained GHC fixture to the existing bounded
source-to-JAR pipeline. It exercises public throwTo behavior with observed
MVar and throwTo waits; it does not claim to reproduce the internal lock race.
Native compilation, target compilation, and JVM execution remain UNRUN pending
the normal admitted pipeline.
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


base = _load(
    "async_stm_thunk_pipeline_case_base",
    ROOT / "tests/e2e/test_native_async_stm_thunk_pipeline.py",
)


class _ThrowToArbitrationCase(base._Case):
    definition_file = Path(__file__)
    label = "throwto-arbitration"
    fixture = ROOT / "tests/e2e/fixtures/throwto_arbitration/Main.hs"
    fixture_sha256 = "60cfc58075da0d1a022199f1c621a4919ed3e1b2d9e045936e41207ef9c233bd"
    expected_exact = (
        b"ok interruptible blocked target reaches the observed MVar wait\n"
        b"ok synchronous E1 delivery returns after target receives it\n"
        b"ok target catches the exact E1 request\n"
        b"ok positive-control target exits\n"
        b"ok target reaches MVar wait before the first request\n"
        b"ok sender blocks in throwTo(E1) while target is masked\n"
        b"ok target stays parked while E1 is pending\n"
        b"ok synchronous E2 delivery returns after interrupting S\n"
        b"ok S catches the exact E2 while waiting to deliver E1\n"
        b"ok S exits after handling E2\n"
        b"ok E1 cancellation does not unlink T's independent MVar wait\n"
        b"ok T leaves the wait normally; canceled E1 is not delivered\n"
        b"ok T exits after the gate is released\n"
    )
    required_markers = (
        "BlockedOnException",
        "target reaches MVar wait before the first request",
        "sender reaches throwTo wait",
        "E1 cancellation does not unlink T's independent MVar wait",
        "T leaves the wait normally; canceled E1 is not delivered",
        "target catches the exact E1 request",
    )
    jar_stem = "ThrowToArbitration"
    expected_lines = 13
    lines_noun = "thirteen"


class NativeThrowToArbitrationPipeline(unittest.TestCase):
    CASE = _ThrowToArbitrationCase

    def test_throwto_cancellation(self) -> None:
        base.NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk(self)


if __name__ == "__main__":
    unittest.main()
