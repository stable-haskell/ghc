# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native differential and copied-JAR acceptance for pinned overlap copy.

The fixture materializes a pinned array through mutableByteArrayContents#,
then checks forward/backward same-array overlap, whole self-copy, and an empty
copy at the valid end offset. The shared pipeline runs fresh pinned native GHC
at -O0 and -O1, then an ordinary installed source compile and two copied-JAR
launches. It requires exact output and native/JVM agreement.

Selector (requires the normal admitted controller and installed compiler; a
missing prerequisite is a failure, never acceptance):
  python3 -B -m unittest \
    test_native_pinned_bytearray_overlap_pipeline.NativePinnedByteArrayOverlapPipeline.test_pinned_overlap -v

Actual GHC, native executable, installed compile, and JVM execution remain
UNRUN until Root grants the normal resource admission.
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


base = _load("async_stm_thunk_pipeline_case_base",
             ROOT / "tests/e2e/test_native_async_stm_thunk_pipeline.py")


class _PinnedOverlapCase(base._Case):
    definition_file = Path(__file__)
    label = "pinned-bytearray-overlap"
    fixture = ROOT / "tests/e2e/fixtures/pinned_bytearray_overlap/Main.hs"
    fixture_sha256 = "c1be7bff41a4d8cf7832d3904fd43e290ba0cb8e09565758da05f95a282c015e"
    expected_exact = (
        b"ok pinned forward overlap uses memmove semantics\n"
        b"ok pinned backward overlap uses memmove semantics\n"
        b"ok pinned whole self-copy preserves bytes\n"
        b"ok pinned zero-length end copy preserves bytes\n"
    )
    required_markers = (
        "newPinnedByteArray#",
        "mutableByteArrayContents#",
        "copyMutableByteArray#",
        "modelCopy",
        "pinned forward overlap uses memmove semantics",
        "pinned backward overlap uses memmove semantics",
        "pinned whole self-copy preserves bytes",
        "pinned zero-length end copy preserves bytes",
    )
    jar_stem = "PinnedByteArrayOverlap"
    expected_lines = 4
    lines_noun = "four"


class NativePinnedByteArrayOverlapPipeline(unittest.TestCase):
    """One discoverable selector over the maintained shared pipeline."""

    CASE = _PinnedOverlapCase

    def test_pinned_overlap(self) -> None:
        base.NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk(self)


if __name__ == "__main__":
    unittest.main()
