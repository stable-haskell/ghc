#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Read-only capability-query discriminator for the pinned upstream harness.

Zero-gap context: every query/probe option the pinned upstream testsuite
issues (PINNED_SOURCE 2c2ebfa8a18a017f023d3681efc98e6731281abd) is already
answered by scripts/ghc_testsuite_compiler_adapter.py -- either supported
(query '--numeric-version'/'--version'/'--info') or truthfully refused
(package/libdir queries, '-c', profiling/dynamic/threaded/RTS flags, live
compile probes) with static harness configuration instead. There is no
testsuite/config/compiler.py in the pinned source; the real probe surface is
testsuite/config/ghc get_compiler_info(), testsuite/driver (*--info*
reference, ghc-pkg field/dump) and testsuite/mk/test.mk -e static flow.

This helper adds no new SUPPORTED compiler behavior. It centralizes the
supported/refused decision so callers never guess, never proxy the host
ghc/ghc-pkg, and never silently discard a flag: supported options delegate
byte-for-byte to the adapter's query(); everything else raises
AdapterError before any exec. Package queries (ghc-pkg field/dump and
package-db spellings the harness uses) are always refused: the installed
target record carries no package database or libdir, and inventing one
would spoof frontend capabilities as target support.

No executable is run here: classification and answers only read the
caller-supplied InstalledTarget record (GHC 9.14, JSTG 2.2-draft profile,
recorded Java 25, native 64-bit compiler). The record carries no RTS
version field, so no RTS version is claimed.
"""
from __future__ import annotations

import importlib.util
import sys
from pathlib import Path
from typing import NoReturn, Sequence

_SPEC = importlib.util.spec_from_file_location(
    'ghc_testsuite_compiler_adapter_owned',
    Path(__file__).resolve().parent / 'ghc_testsuite_compiler_adapter.py')
assert _SPEC is not None and _SPEC.loader is not None
_adapter = importlib.util.module_from_spec(_SPEC)
sys.modules[_SPEC.name] = _adapter
_SPEC.loader.exec_module(_adapter)

AdapterError = _adapter.AdapterError
InstalledTarget = _adapter.InstalledTarget

# Exact option strings this helper answers. Anything else is refused,
# including case/shifted variants, --print-*, --supported-* and package-db
# spellings. Keep in sync with adapter.query(); the focused checks pin it.
SUPPORTED_QUERIES: tuple[str, ...] = ('--numeric-version', '--version', '--info')

# ghc-pkg actions/flags the official harness issues (testlib.py
# collect_size_ghc_pkg 'field', runtests.py windows 'dump') plus the
# package-db spellings that must never fall back to a host database.
PACKAGE_QUERY_MARKERS = frozenset({
    'field', 'dump', 'list', 'describe', 'dot',
    '--global-package-db', '--user-package-db', '--package-db',
    '-global-package-db', '-user-package-db', '-package-db',
    '--no-global-package-db', '--no-user-package-db',
})


def classify_query(option: str) -> str:
    """Return 'supported' only for exact SUPPORTED_QUERIES members."""
    if not isinstance(option, str):
        raise AdapterError(f'unsupported target query {option!r}; no host package/libdir fallback')
    if option in SUPPORTED_QUERIES:
        return 'supported'
    return 'refused'


def answer(option: str, target: InstalledTarget) -> str:
    """Answer a supported query from the installed target record.

    Raises AdapterError for anything else; never execs, never proxies.
    """
    if classify_query(option) != 'supported':
        raise AdapterError(f'unsupported target query {option!r}; no host package/libdir fallback')
    return str(_adapter.query(option, target))


def refuse_package_query(argv: Sequence[str]) -> NoReturn:
    """Refuse any ghc-pkg-style package/database query without executing it.

    Takes the would-be argument vector for evidence; always raises.
    """
    raise AdapterError(f'unsupported package query {list(argv)!r}; '
                       'no target package database, no host ghc-pkg fallback')


def classify_package_query(argv: Sequence[str]) -> str:
    """Return 'refused' when argv names a package query; else 'not-a-package-query'."""
    try:
        words = [str(item) for item in argv]
    except Exception:
        raise AdapterError(f'unsupported package query {argv!r}; '
                           'no target package database, no host ghc-pkg fallback')
    if not words:
        raise AdapterError('unsupported package query []; '
                           'no target package database, no host ghc-pkg fallback')
    head = Path(words[0]).name
    if head == 'ghc-pkg' or head.startswith('ghc-pkg-'):
        return 'refused'
    if any(word in PACKAGE_QUERY_MARKERS or word.startswith(('-package-db=', '--package-db=')) for word in words):
        return 'refused'
    return 'not-a-package-query'
