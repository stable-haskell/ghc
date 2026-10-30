# SPDX-License-Identifier: Apache-2.0
"""Scheduling native-oracle tool setup: thin reuse of the qualified binding.

The scheduling E2E's native GHC oracle must compile under the exact
pinned toolchain (frontend ``clang``/tools PATH prepend, pinned
``otool`` selection, pinned-GHC ``libiconv`` ``NIX_LDFLAGS``). That
binding is already qualified in
``tests/e2e/test_native_pinned_lifecycle_pipeline.py::_native_env_with_tools``
(Root-passing; earlier real native compiles failed without it:
libiconv missing, host otool denied). This module reuses that verified
logic verbatim by delegate import -- it never reimplements the probe,
never hardcodes otool/iconv bytes (actual bytes are recorded at
runtime via the shared ``_file_binding``), and never touches the
qualified lifecycle file.

This is setup support, not a result: the caller still freshly
compiles the original fixture, asserts the exact 48B stdout, and
still runs the installed/JAR legs. The native-only outcome is a
REFERENCE qualification, never a JVM/Haskell backend PASS.
"""
from __future__ import annotations

import importlib.util
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

LIFECYCLE_QUALIFIED_FILE = (
    ROOT / "tests" / "e2e" / "test_native_pinned_lifecycle_pipeline.py"
)
_LIFECYCLE_MODULE_NAME = "qualified_native_lifecycle_for_scheduling_oracle"


def _lifecycle():
    spec = importlib.util.spec_from_file_location(
        _LIFECYCLE_MODULE_NAME, LIFECYCLE_QUALIFIED_FILE
    )
    assert spec is not None and spec.loader is not None
    existing = sys.modules.get(_LIFECYCLE_MODULE_NAME)
    if existing is not None:
        return existing
    module = importlib.util.module_from_spec(spec)
    sys.modules[_LIFECYCLE_MODULE_NAME] = module
    spec.loader.exec_module(module)
    return module


def sealed_native_env_with_tools(
    test: unittest.TestCase, cli: Path, tmpdir: Path, homedir: Path
) -> tuple[dict[str, str], dict]:
    """Sealed native env reusing the qualified lifecycle tool binding.

    ``cli`` is the admitted installed native command; its prefix owns
    ``libexec/ghc-jvm/frontend-tools-path.txt``. Delegates verbatim to
    the qualified ``_native_env_with_tools``: BIND-recorded frontend
    tools PATH prepend (fail if wrong), pinned otool selection, and
    actual pinned-GHC libiconv ``NIX_LDFLAGS``. Falls back to the
    generated sandbox/notools record only when the record file itself
    is absent; never guesses a toolchain.
    """
    lifecycle = _lifecycle()
    return lifecycle._native_env_with_tools(test, cli, tmpdir, homedir)
