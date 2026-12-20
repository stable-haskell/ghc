#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Standalone upstream ``testsuite/driver/runtests.py`` runner (zero Hadrian).

Invokes the UNMODIFIED upstream GHC testsuite driver completely independently
of Hadrian/Cabal: the compiler under test comes from ``TEST_HC`` (``--hc``),
its package tool from ``GHC_PKG`` (``--ghc-pkg``), the testsuite tree from
``TOP``/``--top``, and results land in ``--junit`` XML plus a
``--summary-file`` summary.  Typical use::

    TEST_HC=$HC GHC_PKG=$PKG TOP=$GHC_SRC/testsuite \\
      python3 scripts/run_upstream_runtests.py --ghc-src $GHC_SRC \\
        --only T10582 --dry-run

``--dry-run`` prints the exact driver argv without executing anything.
``--ingest-into <runs.json>`` converts the produced JUnit XML (+ summary)
into a pixel-matrix run store via
``testsuite_pixel_matrix.py ingest --from-runtests``.  Standard library only.

Note [Zero-Hadrian plumbing]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Hadrian (``hadrian/src/Settings/Builders/RunTest.hs``) and the classic
``testsuite/mk/test.mk`` pass the driver a long tail of ``-e``/``--config``
settings (``--config-file testsuite/config/ghc``, platform facts, tool
paths, ``config.in_tree_compiler=False``, ``config.timeout_prog``, ...).
This runner reproduces that tail by probing the compiler under test
(``<hc> --info``) instead of a build system, so ``runtests.py`` runs
cleanly out-of-the-box with no Hadrian/Cabal/make involvement:

* paths (compiler, ghc-pkg, haddock, hp2ps, hpc, timeout) travel via
  ``--config`` (plain ``setattr``), never ``-e``: ``-e`` is ``exec``'d
  Python, so a bare ``config.compiler=/nix/store/...`` is a SyntaxError;
* platform facts (``config.platform/os/arch/wordsize``, ``windows``,
  ``darwin``, ``config.libdir``/``stage``/...) come from ``--info``;
* ``timeout`` resolves to upstream's own wrapper (built inplace binary
  or a stable cached ``timeout.py`` shim): the driver ``exec``s
  ``config.timeout_prog`` with ``(secs, shell_command)`` for EVERY test,
  so GNU ``timeout`` (no ``sh -c``) or an empty value would break the
  whole run instead of degrading gracefully.
"""

from __future__ import annotations

import argparse
import contextlib
import hashlib
import json
import os
import platform
import re
import select
import shlex
import shutil
import signal
import socket
import stat
import subprocess
import sys
import tempfile
import threading
import time
import xml.etree.ElementTree as ET
from pathlib import Path
from xml.sax.saxutils import escape as _xml_escape

HERE = Path(__file__).resolve().parent
REPO = HERE.parent
DEFAULT_CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

# Canonical 8-variant keys (single source: scripts/compiler_variants.py).
# The guarded import keeps this standalone runner working when executed
# from any cwd (script dir is sys.path[0]) or exec_module'd by tests after
# testsuite_pixel_matrix (which puts scripts/ on sys.path); the literal
# fallback is byte-identical to the registry and pinned by the variants
# triad (runner keys == pixel-matrix keys == registry keys).
try:
    from compiler_variants import VARIANT_BY_KEY as _VARIANT_BY_KEY
except ImportError:  # pragma: no cover - registry always ships beside us
    try:
        from scripts.compiler_variants import (  # type: ignore[no-redef]
            VARIANT_BY_KEY as _VARIANT_BY_KEY)
    except ImportError:
        _VARIANT_BY_KEY = {}
CANONICAL_VARIANT_KEYS = (
    frozenset(_VARIANT_BY_KEY)
    or frozenset({"stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
                  "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar"}))

# Shared strict exe-ghc layout validator (scripts/unified_testsuite_argv.py,
# sibling file loaded by path so exec_module'd copies keep working).
# ``None`` only when the sibling is absent: the historical stage1
# route then stands alone and any installed ``bin/ghc`` refuses.
_unified_argv_mod = None
try:
    from unified_testsuite_argv import (
        validated_exe_ghc as _shared_validated_exe_ghc)
    _unified_argv_mod = sys.modules.get("unified_testsuite_argv")
except ImportError:
    try:
        import importlib.util as _ilu
        _spec = _ilu.spec_from_file_location(
            "_g37_unified_testsuite_argv",
            HERE / "unified_testsuite_argv.py")
        if _spec is not None and _spec.loader is not None:
            _unified_argv_mod = _ilu.module_from_spec(_spec)
            _spec.loader.exec_module(_unified_argv_mod)
            _shared_validated_exe_ghc = _unified_argv_mod.validated_exe_ghc
    except Exception:  # pragma: no cover - stage1-only fallback
        _unified_argv_mod = None
if _unified_argv_mod is None:
    _shared_validated_exe_ghc = None  # type: ignore[assignment]
# Assets from the one validation in validate_exe_ghc_route, keyed by
# resolved exe, so dispatch env derivation never re-hashes the prefix.
_EXE_GHC_INSTALLED_CACHE: dict = {}

# Profiling ways (CCS Slice 7+1): accepted by ``--way`` and passed
# straight through to the upstream driver, which owns their
# ``-prof``/``-fprof-auto`` compile flags and ``+RTS -p`` run lane.
# Mirrored by ``PROF_WAYS`` in ``run_ccs_prof_ways_probe.py``.
PROF_WAYS = frozenset({"prof", "profasm", "profthreaded"})

# Optimization-level spellings accepted by ``--way`` and canonicalized by
# :func:`normalize_way` before validation: ``-O``/``-O1`` (the raw GHC
# optimization flags) and ``O1`` all mean the repo-level optimized way
# ``opt`` (``-O1``).  ``normal`` is ``-O0``, ``O2`` is ``-O2``.  The
# upstream ``optasm`` gate key is native-NCG-only: on managed targets
# (see :func:`is_managed_target`) it fails closed with guidance to use
# ``opt``, so a JVM run never silently inherits a native-assembly way.
WAY_ALIASES = {
    "-O": "opt",
    "-O1": "opt",
    "O1": "opt",
    "opt": "opt",
}

# Targets whose backend is managed/JVM-like or otherwise non-NCG: the
# upstream ``optasm`` way name would falsely imply emitted native
# assembly there (mirrors ``MANAGED_TARGET_PREFIXES`` in
# ``testsuite_pixel_matrix.py``).
MANAGED_TARGET_PREFIXES = ("jvm", "clr", "wasm", "llvm")

# Set ``JVM_GHC_ISOLATED_TOOLS=1`` to resolve optional driver tools
# (``haddock``/``hp2ps``/``hpc``/``gs``) from the compiler under test only
# (beside ``--hc``/``--ghc-pkg`` or the oracle's own stage2 outputs) and
# never from ``PATH``: a host ``PATH`` binary (e.g. nix develop's GHC
# 9.8.4 ``haddock``) is version-skewed against the 9.14 compiler under
# test and must not leak into the driver config or child env.
ISOLATED_TOOLS_ENV = "JVM_GHC_ISOLATED_TOOLS"


def _isolated_tools():
    return os.environ.get(ISOLATED_TOOLS_ENV, "") == "1"


# Canonical jar-backend variant keys: the ``temurin-jar``/``graal-jar``
# test executables are JVM bytecode and cannot run directly, so they are
# managed even though no ``MANAGED_TARGET_PREFIXES`` prefix matches them
# (native ``temurin-ncg``/``temurin-llvm`` stay unmanaged: their test
# executables run directly on the host).
JAR_BACKEND_VARIANT_KEYS = frozenset({"temurin-jar", "graal-jar"})

# Note [Pixel P0 ng ways: LLVM-backend variant keys]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``ghc-ng-llvm``/``temurin-llvm`` are native LLVM-backend variants
# (``backend="llvm"`` in ``scripts/compiler_variants.py``): their test
# executables run directly on the host (unmanaged, like the NCG
# variants), but the honest LLVM capability (upstream
# ``testsuite/config/ghc`` gates its ``optllvm`` way on
# ``not config.unregisterised and config.have_llvm``) must be reported
# per target.  The standalone ``build_argv`` below therefore derives
# ``config.have_llvm`` from this set instead of hardcoding ``False``
# (which silently disabled ``optllvm`` on exactly the lanes that exist
# to exercise LLVM); every other target keeps the historical ``False``.
LLVM_BACKEND_VARIANT_KEYS = frozenset({"ghc-ng-llvm", "temurin-llvm"})

# Matrix target labels with committed test/viewer coverage that predate
# the canonical 8-variant scheme (kept accepted so stock-oracle and
# earlier JVM-lane runs keep ingesting verbatim; new runs should use a
# canonical variant key).  Mirrored by ``FROM_RUNTTESTS_ACTIVE_TARGETS``
# in ``testsuite_pixel_matrix.py``; the variants triad pins both sets.
FROM_RUNTTESTS_ACTIVE_TARGETS = frozenset(
    {"stock-ghc-oracle", "jvm", "jvm-temurin", "jvm-graal"})


def is_managed_target(target) -> bool:
    """True for non-NCG targets where ``optasm`` must not imply asm."""
    text = str(target or "")
    return (text.startswith(MANAGED_TARGET_PREFIXES)
            or text in JAR_BACKEND_VARIANT_KEYS)


def have_llvm_for_target(target) -> bool:
    """True when the target backend is LLVM (upstream ``optllvm`` gate).

    Canonical LLVM-backend variants (see Note [Pixel P0 ng ways:
    LLVM-backend variant keys]) report ``config.have_llvm=True`` so the
    upstream driver enables its ``optllvm`` way; every other target --
    including an absent/unrecognized one -- keeps the historical
    ``False`` (fail-closed default: never claim an LLVM toolchain the
    variant does not own).
    """
    return str(target or "") in LLVM_BACKEND_VARIANT_KEYS


def normalize_way(way):
    """Canonicalize ``--way`` optimization spellings (no validation).

    ``-O``/``-O1``/``O1``/``opt`` all become ``opt``; every other token
    passes through unchanged for :func:`validate_way` to accept or
    refuse.  Non-string tokens pass through untouched (validation fails
    them closed).
    """
    if isinstance(way, str) and way in WAY_ALIASES:
        return WAY_ALIASES[way]
    return way

# Ways the standalone runner accepts, the pixel matrix ingests, and the
# viewer labels (see ``way_display_label``/``GHCI_WAYS`` in
# ``testsuite_pixel_matrix.py``): the batch ways
# ``normal``/``optasm``/``optllvm``/``O2``, the profiling ways, the
# threaded lanes, and the ghci lanes.  ``opt`` (and its ``O1``/``-O``/``-O1``
# spellings via :func:`normalize_way`), ``O2``, and ``threaded2_O2`` are
# repo-level optimized ways with no upstream gate key: they are translated
# to honest upstream invocations by :func:`resolve_driver_way` (never
# forwarded verbatim; see Note [Pixel P0 ng-ncg b2: repo-level optimized
# ways need translation]).  The rest mirror upstream ``config/ghc``
# ``way_flags`` keys (``optllvm`` is the upstream LLVM optimized way,
# auto-enabled exactly when ``config.have_llvm`` is honest per target).
# Anything else fails closed here: the upstream driver only prints
# ``WARNING: Unknown WAY ...`` and degrades to the default way set,
# which would ingest as mislabeled evidence and silently poison the
# pixel matrix.
KNOWN_WAYS = frozenset({
    "normal", "optasm", "optllvm", "O1", "opt", "O2",
    "prof", "profasm", "profthreaded",
    "threaded1", "threaded2", "threaded2_O2",
    "ghci", "ghci-opt",
})


# Note [Pixel P0 ng-ncg b2: repo-level optimized ways need translation]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``opt``/``O2``/``threaded2_O2`` name no upstream way: upstream
# ``all_ways`` (``run_ways`` + ``compile_ways`` + ``other_ways`` in
# ``testsuite/driver/runtests.py``) knows neither ``opt``/``O1``/``O2``
# nor ``threaded2_O2``.  Forwarded verbatim, the driver prints
# ``WARNING: Unknown WAY ...``, leaves ``config.cmdline_ways`` empty
# (no filtering), and at the default ``speed > 0`` each test degrades
# to its first default way (``normal``) at default flags -- so a
# ``--way O2`` run silently re-runs ``normal`` with zero ``-O2``
# anywhere (reproduced on ``ghc-ng-ncg``: the warning plus
# ``ds001(normal)`` in the JUnit).  With ``--ingest-into`` the
# ``--source-way`` inference then labels that unoptimized evidence
# ``normal``, duplicating the normal facet instead of measuring the
# optimized lane: one shared driver/config bug becomes a whole bogus
# optimized column on every target (the highest-count cluster shape
# for ``ghc-ng-ncg``/``temurin-ncg`` after the ``optllvm`` refusal).
# :func:`resolve_driver_way` therefore translates before
# :func:`build_argv`: the driver runs an upstream-known way while the
# optimization level travels via ``ghc_compiler_always_flags``
# (``-O1``/``-O2`` take effect after the way flags in the testlib
# compile command, so they win), exactly what the ``--source-way``
# ingest contract and the viewer labels already assume.  The mapping
# is backend-neutral by construction: ``normal``/``threaded2`` exist
# on every target and ``-O1``/``-O2`` are universal GHC spellings the
# jar-route adapter also forwards, so no per-target or per-test
# branching is needed (``check_way_for_target`` above keeps owning
# the backend-mismatch refusals).
REPO_LEVEL_DRIVER_WAY_TRANSLATION = {
    "opt": ("normal", "-O1"),
    "O2": ("normal", "-O2"),
    "threaded2_O2": ("threaded2", "-O2"),
}


def resolve_driver_way(way):
    """Translate a repo-level ``--way`` into its honest driver invocation.

    Returns ``(driver_way, opt_flag)``: the upstream-known way token
    for the driver ``--way`` channel and the optimization flag
    (``""`` when none) appended to ``ghc_compiler_always_flags``.
    Upstream-known ways map to themselves with no flag; the
    repo-level rows in :data:`REPO_LEVEL_DRIVER_WAY_TRANSLATION`
    map to their documented emulation.  Non-string (hence unhashable)
    tokens pass through untouched (validation fails them closed
    elsewhere).
    """
    try:
        translated = REPO_LEVEL_DRIVER_WAY_TRANSLATION.get(way)
    except TypeError:
        return way, ""
    if translated is not None:
        return translated
    return way, ""


def validate_way(way):
    """Fail closed on unknown ``--way`` tokens (no warn-and-run-nothing).

    Raises ``SystemExit`` with the offending token and the accepted
    vocabulary; returns the way unchanged when known.
    """
    if way not in KNOWN_WAYS:
        raise SystemExit(
            "unknown --way %r: expected one of %s"
            % (way, ", ".join(sorted(KNOWN_WAYS))))
    return way


# Note [Pixel P0 ng ways: backend/way consistency]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The backend-specific optimized ways are only honest on the backend
# that owns them: ``optasm`` presumes emitted native assembly (NCG),
# ``optllvm`` presumes an LLVM backend (upstream
# ``testsuite/config/ghc`` enables its ``optllvm`` way exactly under
# ``not config.unregisterised and config.have_llvm``, which the
# standalone ``build_argv`` derives per target in
# :func:`have_llvm_for_target`; see Note [Pixel P0 ng ways:
# LLVM-backend variant keys]).  Forwarding ``--way optllvm`` for a
# non-LLVM variant emits ``--way optllvm`` next to
# ``-e config.have_llvm=False``: the upstream driver then compiles the
# whole way with LLVM way-flags on a compiler whose matrix identity
# has no LLVM backend, so one shared driver/config bug becomes an
# entire way of unexpected failures (the highest-count cluster shape
# for ``ghc-ng-ncg``).  :func:`check_way_for_target` therefore refuses
# ``optllvm`` off the LLVM-backend variants with the honest
# per-target correction (``optasm`` on native NCG, ``opt`` on
# managed/jar), exactly mirroring the existing ``optasm`` refusal.
# (``optasm`` on the LLVM-backend variants stays accepted: the
# variants triad pins that contract, and narrowing it belongs to the
# lane that owns it.)
def check_way_for_target(way, target):
    """Fail closed on backend-mismatched optimized ways.

    See Note [Pixel P0 ng ways: backend/way consistency]: the
    upstream ``optasm`` gate key presumes a native code generator, so
    on managed targets (``jvm*``/``clr*``/``wasm*``/``llvm*``) the
    honest optimized way is ``opt`` (``-O1``); symmetrically the
    upstream ``optllvm`` gate key presumes an LLVM backend, so off
    the LLVM-backend variants (see :func:`have_llvm_for_target`) the
    honest optimized way is ``optasm`` (``-O1`` NCG) on native NCG
    targets and ``opt`` (``-O1``) on managed/jar targets.  Raises
    ``SystemExit`` with the correction; returns the way unchanged
    otherwise.
    """
    if way == "optasm" and is_managed_target(target):
        raise SystemExit(
            "stale --way optasm for managed target %r: use --way opt "
            "(-O1) instead (optasm implies emitted native assembly)"
            % (target,))
    if way == "optllvm" and not have_llvm_for_target(target):
        if is_managed_target(target):
            raise SystemExit(
                "stale --way optllvm for managed target %r: use --way opt "
                "(-O1) instead (optllvm requires an LLVM backend)"
                % (target,))
        raise SystemExit(
            "stale --way optllvm for NCG target %r: use --way optasm "
            "(-O1 NCG) instead (optllvm requires an LLVM backend)"
            % (target,))
    return way


# Note [Pixel P0 w183 multimod: shared always-flags must not carry per-invocation isolation flags]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``multimod_compile`` compiles several modules in one driver
# invocation under its own ``-i`` search paths, ``multiunit_compile``
# schedules several home units under its own unit-identity flags, and
# each test's artifacts land in that test's directory (``-outputdir`` /
# ``-odir`` / ``-hidir`` chosen per test by the testlib).  The runner's
# shared ``ghc_compiler_always_flags`` channel (``--always-flags`` plus
# ``$EXTRA_HC_OPTS`` plus the repo-level opt flag) is prepended to EVERY
# test compile, so a per-invocation token there corrupts the whole lane:
# a global ``-i`` rewrites module resolution for every multimod test, a
# global ``-j`` oversubscribes (and reorders) the unit schedule the
# driver already parallelises via ``--threads``, a global unit-identity
# token re-identifies every multiunit build, and a global output-dir
# token funnels every parallel test's artifacts into one shared
# directory.  The corruption surfaces as the ``multimod_compile`` /
# ``multiunit_compile`` failure shape on the ``jvm`` / ``temurin-jar`` /
# ``graal-jar`` lanes, where the adapter cannot recover a misdirected
# artifact or a re-identified unit.
# :func:`validate_always_flags_for_multimod` therefore refuses those
# families fail-closed with the lane named; everything else rides
# verbatim (never silently rewritten or dropped).  ``-I`` (C includes)
# stays out of scope: it never selects Haskell modules or units.
_MULTIMOD_OUTPUT_DIR_FLAGS = (
    "-odir", "-hidir", "-outputdir", "-stubdir", "-dumpdir",
    "-dynodir", "-dynohi", "-ohi", "-o",
)
_MULTIMOD_UNIT_FLAGS = (
    "-unit-id", "-this-unit-id", "-unit", "-instantiated-with",
    "--unit", "--unit-id",
    # W294: the W274 MHU unit-file identity flags name the home unit
    # / its reexported modules per unit file
    # (``driver/multipleHomeUnits`` ``pi-roots`` / ``reexport`` /
    # ``unit-cycles`` lanes); in the shared channel they would
    # re-identify every multiunit compile exactly like
    # ``-this-unit-id`` above, so they refuse here too (bare and
    # ``flag=value`` spellings, per-test invocations unaffected).
    "-this-package-name", "-reexported-module",
)

# Note [Pixel P0 w255 backpack lane: shared always-flags must not elaborate Backpack]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The same shared-channel corruption as Note [Pixel P0 w183 multimod]
# above, one lane over: upstream ``backpack_compile`` elaborates
# exactly one ``.bkp`` recipe per test invocation (the 135-test
# Backpack cluster that reads ``FAIL`` on the ``temurin-jar`` /
# ``graal-jar`` lanes because Backpack elaboration has no JVM target
# lane).  A ``--backpack`` token (or a stray ``.bkp`` recipe
# positional) in the shared ``ghc_compiler_always_flags`` channel
# would prepend Backpack elaboration to EVERY test compile on the
# lane: each ``backpack_compile`` row then elaborates the wrong
# recipe (or twice), and every non-Backpack row inherits a lane
# refusal that is not its own verdict.  Per-test ``--backpack``
# invocations issued by the driver itself travel verbatim to TEST_HC
# (this guard never sees them; the compiler seam owns that verdict).
# Only the shared channel is guarded here, fail-closed with the
# ``backpack_compile`` lane named.  ``--backpack`` takes its recipe
# as the next argv word (never ``=``) on the GHC CLI the upstream
# runner issues, but the ``=`` spelling is refused identically so no
# spelling smuggles elaboration into the shared channel.
_MULTIMOD_BACKPACK_FLAGS = (
    "--backpack",
)


def validate_always_flags_for_multimod(always_flags):
    """Fail closed when shared always-flags corrupt multimod/multiunit isolation.

    Refuses (``SystemExit`` naming the ``multimod_compile`` /
    ``multiunit_compile`` lane) any ``-i`` search-path spelling
    (bare ``-i``, ``-i<dir>``, ``-i <dir>``), any ``-j`` parallelism
    spelling (bare ``-j``, ``-j<N>``), any unit-identity token
    (:data:`_MULTIMOD_UNIT_FLAGS`, bare or ``flag=value``), and any
    output-dir token (:data:`_MULTIMOD_OUTPUT_DIR_FLAGS`, bare,
    ``flag=value``, or glued ``-o<file>`` outside the ``-opt*``
    phase-option family).  Refuses (``SystemExit`` naming the
    ``backpack_compile`` lane) any Backpack lane token
    (:data:`_MULTIMOD_BACKPACK_FLAGS`, bare or ``flag=value``) and
    any stray ``.bkp`` recipe positional: a shared ``--backpack``
    would re-identify every test compile as Backpack elaboration
    (see Note [Pixel P0 w255 backpack lane: shared always-flags
    must not elaborate Backpack]).  Unparseable quoting fails
    closed too.  Returns the input unchanged otherwise.
    """
    if always_flags is None:
        # Unset (``parse_args`` default; :func:`main` composes the real
        # channel later): nothing to validate, preserved verbatim.
        return always_flags
    if not isinstance(always_flags, str):
        raise SystemExit(
            "bad ghc_compiler_always_flags %r: want a flag string "
            "(multimod_compile/multiunit_compile isolation)" % (always_flags,))
    try:
        tokens = shlex.split(always_flags)
    except ValueError as exc:
        raise SystemExit(
            "bad ghc_compiler_always_flags %r: cannot tokenize (%s); "
            "multimod_compile/multiunit_compile need one flag per token"
            % (always_flags, exc))
    for token in tokens:
        # Case-sensitive: ``-I`` (C includes) never matches ``-i``.
        if token.startswith("-i"):
            raise SystemExit(
                "refusing shared search path %r in "
                "ghc_compiler_always_flags: multimod_compile chooses its "
                "own -i paths per test" % (token,))
        if token == "-j" or (token.startswith("-j") and len(token) > 2
                             and token[2:].isdigit()):
            raise SystemExit(
                "refusing shared parallelism %r in "
                "ghc_compiler_always_flags: the driver already schedules "
                "multiunit_compile via --threads" % (token,))
        for flag in _MULTIMOD_UNIT_FLAGS:
            if token == flag or token.startswith(flag + "="):
                raise SystemExit(
                    "refusing shared unit identity %r in "
                    "ghc_compiler_always_flags: multiunit_compile assigns "
                    "unit flags per test" % (token,))
        # See Note [Pixel P0 w255 backpack lane: shared always-flags
        # must not elaborate Backpack]: a shared --backpack (any
        # spelling) or .bkp recipe would elaborate Backpack for EVERY
        # test compile, the backpack-shaped whole-lane corruption.
        for flag in _MULTIMOD_BACKPACK_FLAGS:
            if token == flag or token.startswith(flag + "="):
                raise SystemExit(
                    "refusing shared Backpack lane %r in "
                    "ghc_compiler_always_flags: backpack_compile "
                    "elaborates one .bkp recipe per test" % (token,))
        if token.endswith(".bkp"):
            raise SystemExit(
                "refusing shared Backpack recipe %r in "
                "ghc_compiler_always_flags: backpack_compile names "
                "its recipe per test" % (token,))
        for flag in _MULTIMOD_OUTPUT_DIR_FLAGS:
            if token == flag or token.startswith(flag + "="):
                raise SystemExit(
                    "refusing shared output dir %r in "
                    "ghc_compiler_always_flags: multimod_compile directs "
                    "artifacts per test (-outputdir/-odir/-hidir)" % (token,))
        if (token.startswith("-o") and len(token) > 2
                and not token.startswith("-opt")):
            raise SystemExit(
                "refusing shared output %r in ghc_compiler_always_flags: "
                "multimod_compile directs artifacts per test "
                "(-outputdir/-odir/-hidir)" % (token,))
    return always_flags


def validate_variant_target(target):
    """Fail closed on legacy/unknown ``--target`` keys.

    Accepted: the 8 canonical compiler-variant keys
    (``scripts/compiler_variants.py``) plus the active pre-canonical
    matrix labels in :data:`FROM_RUNTTESTS_ACTIVE_TARGETS` (stock-oracle
    and earlier JVM-lane runs keep ingesting verbatim).  Anything else
    -- stale matrix labels (``jvm-temurin25``), bare host/backend words
    (``temurin``), or typos -- raises ``SystemExit`` naming the accepted
    vocabulary, so a variant run can never ingest under a
    non-comparable label.  Returns the target unchanged.
    """
    if target in CANONICAL_VARIANT_KEYS or target in FROM_RUNTTESTS_ACTIVE_TARGETS:
        return target
    raise SystemExit(
        "unknown --target %r: want a canonical variant key (%s) or an "
        "active matrix label (%s); see scripts/compiler_variants.py"
        % (target, ", ".join(sorted(CANONICAL_VARIANT_KEYS)),
           ", ".join(sorted(FROM_RUNTTESTS_ACTIVE_TARGETS))))


def needs_target_wrapper(target) -> bool:
    """True when test executables need the JVM launcher wrapper.

    Managed/cross targets (canonical jar backends ``temurin-jar`` /
    ``graal-jar`` plus legacy ``jvm*``/``clr*``/``wasm*``/``llvm*``
    labels) cannot execute test binaries directly; native targets run
    them unmodified (no ``-o <exe>`` launcher hacks on any target).
    """
    return is_managed_target(target)


# Driver-side launcher for managed/cross targets (owned by Slot 9; this
# runner only references its path, never modifies it).
TARGET_WRAPPER_FILENAME = "ghc_testsuite_target_wrapper.py"


def resolve_target_wrapper(target, explicit, python, facts=None, env=None):
    """Shell command launching managed/cross-target test executables (or ``""``).

    Returns ``shlex.join([python, "-B", wrapper])`` for targets needing
    the wrapper (:func:`needs_target_wrapper`, or a probed cross compiler
    whose executables need emulation per :func:`cross_emulator_for_facts`),
    ``""`` for directly runnable native targets (clean direct execution).
    ``explicit`` (``--target-wrapper``) overrides the repo-sibling
    default; a needed-but-missing wrapper file raises ``SystemExit``
    (fail closed: executing JVM bytecode or a foreign-arch binary
    directly would fail every test opaquely).

    Note [Why both wrapper channels]
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    Upstream ``testsuite/driver/runtests.py`` applies ``--config`` via
    ``setattr`` but then unconditionally assigns
    ``config.target_wrapper = args.target_wrapper`` (the flag defaults
    to ``None``), so a bare ``--config target_wrapper=...`` is wiped
    before any test runs.  The runner therefore forwards the identical
    command through BOTH the ``--target-wrapper`` flag (the effective
    channel, same as ``scripts/ghc_testsuite_run.py``) and the
    ``--config target_wrapper=`` declaration (the config-channel record):
    ``--dry-run`` shows both, and the executed driver honors the flag.
    """
    if not needs_target_wrapper(target):
        emulator = cross_emulator_for_facts(facts or {}, env)
        if not emulator:
            return ""
        wrapper = Path(explicit) if explicit else HERE / TARGET_WRAPPER_FILENAME
        if not wrapper.is_file():
            raise SystemExit(
                "cross target %r (emulator %s) needs the target wrapper "
                "at %s (pass --target-wrapper or restore %s)"
                % (target, emulator, wrapper, TARGET_WRAPPER_FILENAME))
        return shlex.join([python, "-B", str(wrapper)])
    wrapper = Path(explicit) if explicit else HERE / TARGET_WRAPPER_FILENAME
    if not wrapper.is_file():
        raise SystemExit(
            "managed target %r needs the target wrapper at %s "
            "(pass --target-wrapper or restore %s)"
            % (target, wrapper, TARGET_WRAPPER_FILENAME))
    return shlex.join([python, "-B", str(wrapper)])


# Cross-native target emulation, inferred from the probed compiler --
# no new CLI flags (see Note below).  The wrapper script dispatches on
# the produced target's file magic, so the runner only decides
# wrapper-vs-direct here.
#
# Note [Cross inference without new flags]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# A cross compiler (``<hc> --info`` reporting e.g. the
# ``armv6-linux-gnueabihf`` triple on an ``aarch64-darwin`` host)
# produces test executables the host cannot run directly.  The runner
# therefore emits the same target-wrapper script already used for
# managed targets; the wrapper selects ``qemu-<arch>``/``wine`` from
# the ELF/PE image itself.  ``GHC_TARGET_EMULATOR`` (an absolute path
# or a ``PATH`` name) overrides the inferred emulator when the default
# is absent or a site wrapper is preferred; it is read from the
# environment only, never added as a driver flag, so the audit keeps
# exactly one registered knob for this route.
TARGET_EMULATOR_ENV = "GHC_TARGET_EMULATOR"

# Default emulator per normalized target arch (see
# :func:`_normalize_target_arch`); mirrors the ELF ``e_machine`` table
# in ``ghc_testsuite_target_wrapper.py`` (machine detail is the
# wrapper's job -- this table only decides wrapper-vs-direct).
QEMU_BY_ARCH = {
    "arm": "qemu-arm",
    "aarch64": "qemu-aarch64",
    "riscv64": "qemu-riscv64",
    "s390x": "qemu-s390x",
    "x86_64": "qemu-x86_64",
    "i386": "qemu-i386",
}

# ``target os string`` values (plus platform-substring fallbacks in
# :func:`cross_emulator_for_facts`) that denote a Windows/PE target.
WINDOWS_OS_NAMES = frozenset({"mingw32", "cygwin32", "windows", "mingw"})


def _normalize_target_arch(arch) -> str:
    """Normalize a ``--info``/``uname`` arch string to a QEMU arch key.

    Returns ``""`` for unrecognized architectures (the caller fails
    closed with guidance instead of inventing an emulator mapping).
    """
    text = str(arch or "").strip().lower().replace("_", "-")
    if text.startswith(("aarch64", "arm64")):
        return "aarch64"
    if text.startswith("arm"):
        return "arm"
    if text.startswith("riscv64"):
        return "riscv64"
    if text == "s390x":
        return "s390x"
    if text in ("x86-64", "x86-64-v1", "amd64"):
        return "x86_64"
    if text in ("i386", "i486", "i586", "i686", "x86"):
        return "i386"
    return ""


def _host_os_arch():
    """Host ``(os, arch)`` pair in ``--info`` vocabulary.

    The OS follows ``target os string`` spelling (``darwin`` /
    ``linux`` / ``windows``); the arch reuses
    :func:`_normalize_target_arch` over ``platform.machine()``.
    """
    plat = sys.platform
    if plat == "darwin":
        os_name = "darwin"
    elif plat.startswith("linux"):
        os_name = "linux"
    elif plat in ("win32", "cygwin"):
        os_name = "windows"
    else:
        os_name = plat
    try:
        machine = platform.machine()
    except (OSError, AttributeError):  # pragma: no cover - uname rarely fails
        machine = ""
    return os_name, _normalize_target_arch(machine)


def cross_emulator_for_facts(facts, env=None) -> str:
    """Emulator binary name for probed compiler facts, or ``""`` if direct.

    ``facts`` is the :func:`probe_compiler` dict (``os``/``arch``/
    ``wordsize`` in ``--info`` vocabulary).  An explicit non-empty
    ``GHC_TARGET_EMULATOR`` wins verbatim (the wrapper resolves it and
    fails closed when it is missing); otherwise Windows/PE targets map
    to ``wine64``/``wine``, and ELF targets whose ``(os, arch)`` differ
    from the host map to ``qemu-<arch>``.  Matching host triples run
    directly (``""``).  Unknown architectures and NUL-carrying
    overrides raise ``SystemExit`` (fail closed: never guess how to
    execute a foreign binary).
    """
    env = os.environ if env is None else env
    override = env.get(TARGET_EMULATOR_ENV, "")
    if "\0" in override:
        raise SystemExit(
            "refusing NUL in $%s: set an absolute emulator path or a "
            "PATH name" % TARGET_EMULATOR_ENV)
    if override:
        return override
    if not facts:
        return ""
    target_os = str(facts.get("os") or "").strip().lower()
    target_platform = str(facts.get("platform") or "").lower()
    target_arch = _normalize_target_arch(facts.get("arch"))
    host_os, host_arch = _host_os_arch()
    is_windows = (target_os in WINDOWS_OS_NAMES
                  or "mingw" in target_os or "cygwin" in target_os
                  or "mingw" in target_platform or "windows" in target_platform)
    if is_windows:
        if host_os == "windows":
            return ""
        wordsize = str(facts.get("wordsize") or "64").strip()
        return "wine64" if wordsize == "64" else "wine"
    if not target_arch:
        raise SystemExit(
            "cross target arch %r (platform %r) needs an explicit "
            "$%s emulator: no default mapping exists"
            % (facts.get("arch"), facts.get("platform"),
               TARGET_EMULATOR_ENV))
    if target_os == host_os and target_arch == host_arch:
        return ""
    name = QEMU_BY_ARCH.get(target_arch)
    if name is None:  # pragma: no cover - table covers every normalized key
        raise SystemExit(
            "cross target arch %r has no emulator mapping: set $%s"
            % (facts.get("arch"), TARGET_EMULATOR_ENV))
    return name


def validate_only_names(names):
    """Fail closed on path-traversal ``--only`` selections.

    ``--only`` tokens travel into the driver argv and the ingest merge;
    entries carrying ``..``, absolute paths, backslashes, or NUL bytes
    are refused before anything executes.  Plain test names (``T10582``)
    and relative suite directories (``rename/should_compile``) pass.
    """
    for name in names or []:
        if (not isinstance(name, str) or not name or ".." in name
                or name.startswith(("/", "\\"))
                or "\\" in name or "\0" in name):
            raise SystemExit(
                "refusing path-traversal --only %r: pass a plain test "
                "name (T10582) or a relative suite directory" % (name,))
    return list(names or [])


def parse_shard(spec):
    """Parse a ``K/N`` shard selector into ``(k, n)`` (1-based).

    Raises ``ValueError`` on malformed specs, ``N < 1``, or ``K``
    outside ``1..N`` (``0/M`` is rejected: shards are 1-based).
    """
    match = re.fullmatch(r"\s*(\d+)\s*/\s*(\d+)\s*", spec or "")
    if not match:
        raise ValueError("bad --shard %r: want K/N (1-based)" % (spec,))
    k, n = int(match.group(1)), int(match.group(2))
    if n < 1 or k < 1 or k > n:
        raise ValueError("bad --shard %r: want 1 <= K <= N" % (spec,))
    return k, n


def apply_shard(items, spec):
    """Deterministically slice a sorted selection to shard ``K`` of ``N``.

    Items sort first so every resumer computes the same slice; shard
    ``K`` keeps indices ``i % N == K - 1``.  Raises ``ValueError`` on a
    malformed spec or when the slice is empty (resuming an empty shard
    would ingest a zero-entry run).
    """
    k, n = parse_shard(spec)
    ordered = sorted(items)
    picked = [item for i, item in enumerate(ordered) if i % n == (k - 1)]
    if not picked:
        raise ValueError("empty --shard %s over %d item(s): nothing to run"
                         % (spec, len(ordered)))
    return picked


# Note [Shard discovery without --only (w254-03)]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``--shard K/N`` without ``--only`` shards the DISCOVERED full test list
# instead of refusing: every ``*.T`` file under the run's rootdirs is
# scanned for top-level ``test('NAME', ...)`` declarations, the sorted
# unique names are sliced by :func:`apply_shard`, and the slice travels
# as ``--only`` names to the driver (staging later only rewrites
# rootdir paths, never test names, so pre-staging discovery stays
# exact).  Comment lines (``# test(...``) never match the anchored
# pattern; path-like declarations fail closed at ingest validation.
# An empty discovery (missing tree, no ``*.T`` files) raises
# ``ValueError`` so the run fails closed instead of running the whole
# suite on every shard.
_TEST_DECL_RE = re.compile(r"^\s*test\(\s*['\"]([^'\"]+)['\"]",
                           re.MULTILINE)


def discover_full_test_list(ghc_src, rootdirs=None):
    """Sorted unique ``test('NAME')`` names under the run's rootdirs.

    ``rootdirs`` defaults to :func:`discover_default_rootdirs`
    (*ghc_src*).  Unreadable files, non-directories, and path-like
    declarations are skipped fail-closed (never invent a test name).
    Raises ``ValueError`` when nothing is discovered.
    """
    roots = (list(rootdirs) if rootdirs
             else discover_default_rootdirs(ghc_src))
    names: set[str] = set()
    for root in roots:
        try:
            base = Path(root)
        except (TypeError, ValueError):
            continue
        try:
            is_dir = base.is_dir()
        except OSError:
            continue
        if not is_dir:
            continue
        try:
            t_files = sorted(base.rglob("*.T"))
        except OSError:
            continue
        for t_file in t_files:
            try:
                text = t_file.read_text(encoding="utf-8")
            except (OSError, ValueError, UnicodeDecodeError):
                continue
            for match in _TEST_DECL_RE.finditer(text):
                name = match.group(1).strip()
                if (name and ".." not in name and "/" not in name
                        and "\\" not in name and "\0" not in name):
                    names.add(name)
    ordered = sorted(names)
    if not ordered:
        raise ValueError(
            "--shard without --only discovered no tests under %s "
            "(missing tree or no *.T test declarations? pass --only or "
            "check --ghc-src/--rootdir)" % (roots,))
    return ordered


def resolve_shard_selection(args):
    """Resolve ``--shard K/N`` to the concrete ``--only`` selection.

    With ``--only`` the selection slices as before; without it the
    full discovered test list (see Note [Shard discovery without
    --only (w254-03)]) is sliced instead, so ``--shard`` no longer
    requires ``--only``.  Prints the discovery counts on the
    discovered path.  Raises ``ValueError`` on a malformed spec, an
    empty discovery, or an empty slice.
    """
    if getattr(args, "only", None):
        return apply_shard(args.only, args.shard)
    wanted = (list(args.rootdir) if getattr(args, "rootdir", None)
              else discover_default_rootdirs(args.ghc_src))
    full = validate_only_names(
        discover_full_test_list(args.ghc_src, wanted))
    picked = apply_shard(full, args.shard)
    print("shard %s: discovered %d tests, selected %d"
          % (args.shard, len(full), len(picked)))
    return picked

# ``TEST_HC_OPTS`` from upstream ``testsuite/mk/test.mk`` (minus
# ``$(EXTRA_HC_OPTS)``): lint everything, keep output byte-stable and
# caret/link-free.  ``$EXTRA_HC_OPTS`` content is appended when set.
DEFAULT_COMPILER_ALWAYS_FLAGS = (
    "-dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways "
    "-no-user-package-db -rtsopts "
    "-fno-warn-missed-specialisations -fshow-warning-groups "
    "-fdiagnostics-color=never -fno-diagnostics-show-caret "
    "-fprint-error-index-links=never -Werror=compat -dno-debug-output"
)

# Note [test.mk parity]
# ~~~~~~~~~~~~~~~~~~~~~
# ``stable-ghc-9.14``'s ``nix-ci.yml`` runs the standalone testsuite via
# ``testsuite/mk/test.mk`` (``make -C testsuite/tests test``) with
# ``TEST_HC``/``GHC_PKG``/``HP2PS_ABS``/``HPC``/``RUNGHC``/``TEST_CC`` from
# the dist bindir, the ``TEST_HC_OPTS`` below (``test.mk`` lines 40-61),
# and ``SKIP_PERF_TESTS=YES``.  ``--use-test-mk`` reproduces exactly that
# recipe: the canonical flags (same multiset as
# ``DEFAULT_COMPILER_ALWAYS_FLAGS``, in ``nix-ci.yml`` order),
# ``--skip-perf-tests`` on, ``config.local=True`` (``test.mk`` defaults
# ``LOCAL`` to in-tree runs), full ``--ghc-src`` validation (the tree
# must carry ``utils/`` for ``extra_files`` such as
# ``utils/check-exact/ExactPrint.hs``), and the ``TEST_CC`` /
# ``SKIP_PERF_TESTS`` child-env exports.  Without the flag every
# default is unchanged, so existing matrix lanes keep their behavior.
TEST_MK_CANONICAL_FLAGS = (
    "-dcore-lint -dstg-lint -dcmm-lint -no-user-package-db "
    "-fno-dump-with-ways -fprint-error-index-links=never -rtsopts "
    "-fno-warn-missed-specialisations -fshow-warning-groups "
    "-fdiagnostics-color=never -fno-diagnostics-show-caret "
    "-Werror=compat -dno-debug-output"
)


# Note [B3 upstream single-pass info pairs]: the ``ghc --info``
# pair pattern was recompiled on every ``probe_compiler`` call;
# hoisting it keeps the parsed dict byte-identical.
_GHC_INFO_PAIR_RE = re.compile(
    r'\(\"([^\"]+)\"\s*,\s*\"([^\"]*)\"\)'
)


def _parse_info(text):
    """Parse ``ghc --info`` ``(key, value)`` pairs into a dict."""
    return dict(_GHC_INFO_PAIR_RE.findall(text))


def probe_compiler(hc):
    """Derive driver platform facts from ``<hc> --info``.

    Returns the ``-e``/``--config`` tail values; raises ``SystemExit``
    with a actionable message when the compiler cannot be probed.
    The facts additionally carry the compiler version identity used by
    :func:`verify_testsuite_tree_matches_compiler` (``ghc_numeric_version``
    from ``<hc> --numeric-version``, probed after ``--info`` so a
    direct ``--info`` failure keeps its exact historical error;
    ``project_version`` / ``project_commit`` from ``<hc> --info``,
    empty when the compiler does not report them).
    """
    try:
        proc = subprocess.run([hc, "--info"], capture_output=True, text=True,
                              timeout=120, check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise SystemExit("cannot probe compiler %s: %s" % (hc, exc))
    if proc.returncode != 0:
        raise SystemExit("cannot probe compiler %s: %s%s"
                         % (hc, proc.stdout, proc.stderr))
    info = _parse_info(proc.stdout)
    if "Target platform" not in info:
        raise SystemExit("cannot parse `ghc --info` output of %s" % hc)

    def yes(key):
        return info.get(key, "NO").strip().upper() == "YES"

    rts_ways = info.get("RTS ways", "").split()
    os_name = info.get("target os string", "")
    # Note [Wordsize is in bits]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~
    # The driver consumes ``config.wordsize`` in bits: ``testlib.wordsize``
    # compares against ``32``/``64`` (see ``wordsize(64)`` guards in
    # ``all.T`` files) and ``find_expected_file`` builds ``-ws-<wordsize>``
    # suffixes (``*.stdout-ws-64``).  Upstream ``testsuite/mk/test.mk``
    # passes ``config.wordsize="$(WORDSIZE)"`` with the same bits
    # convention, so probe ``target word size in bits`` and only fall back
    # to bytes (``target word size``) scaled by 8.  Passing bytes (``8``)
    # silently disables every ``-ws-64`` expectation and ``wordsize(64)``
    # guard (e.g. ``tcrun002`` fails on 64-bit with its 32-bit default).
    wordsize = info.get("target word size in bits", "").strip()
    if not wordsize.isdigit():
        wordsize = ""
    if not wordsize:
        try:
            wordsize = str(int(info.get("target word size", "").strip()) * 8)
        except ValueError:
            wordsize = ""
    if not wordsize:
        raise SystemExit("cannot determine word size from `ghc --info` "
                         "output of %s" % hc)
    try:
        numeric = subprocess.run([hc, "--numeric-version"],
                                 capture_output=True, text=True,
                                 timeout=60, check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise SystemExit("cannot probe compiler %s: %s" % (hc, exc))
    if numeric.returncode != 0:
        raise SystemExit("cannot probe compiler %s: `<hc> --numeric-version` "
                         "failed%s%s" % (hc, numeric.stdout, numeric.stderr))
    numeric_version = (numeric.stdout or "").strip()
    if _parse_ghc_version(numeric_version) is None:
        raise SystemExit("cannot probe compiler %s: `<hc> --numeric-version` "
                         "reported unparseable %r" % (hc, numeric_version))
    facts = {
        "platform": info.get("Target platform", ""),
        "os": os_name,
        "arch": info.get("target arch string", ""),
        "wordsize": wordsize,
        "windows": os_name in ("mingw32", "cygwin32"),
        "darwin": os_name == "darwin",
        "have_ncg": yes("Have native code generator"),
        "have_interp": yes("Have interpreter"),
        "unregisterised": yes("Unregisterised"),
        "have_rts_linker": yes("target has RTS linker"),
        "ghc_dynamic": yes("GHC Dynamic"),
        "compiler_profiled": yes("GHC Profiled"),
        "compiler_debugged": yes("Debug on"),
        "debug_rts": "debug" in rts_ways,
        "threaded_rts": "thr" in rts_ways,
        "dynamic_rts": "dyn" in rts_ways,
        "target_has_smp": yes("Support SMP"),
        "tables_next_to_code": yes("Tables next to code"),
        "leading_underscore": yes("Leading underscore"),
        "libdir": info.get("LibDir", ""),
        "stage": info.get("Stage", "2") or "2",
        # Compiler version identity for the foreign-testsuite guard
        # (see verify_testsuite_tree_matches_compiler): the exact
        # release from --numeric-version plus the optional --info
        # project fields (empty when the compiler omits them).
        "ghc_numeric_version": numeric_version,
        "project_version": info.get("Project version", ""),
        "project_commit": info.get("Project Git commit id", ""),
    }
    if not facts["libdir"]:
        try:
            lib = subprocess.run(
                [hc, "--print-libdir"], capture_output=True, text=True,
                timeout=60, check=False)
            if lib.returncode == 0 and lib.stdout.strip():
                facts["libdir"] = lib.stdout.strip()
        except (OSError, subprocess.SubprocessError):
            pass
    if not facts["libdir"]:
        raise SystemExit("compiler %s reports no LibDir" % hc)
    return facts


# Basename of the JVM compiler binary served by the Slot-9-owned
# compiler adapter (``COMPILER_NAME`` there; repeated here so this
# runner never imports Slot-9-owned modules).
JVM_COMPILER_BASENAME = "jvm-unknown-java25-ghc"

# Slot-9-owned compiler adapter script (referenced, never modified).
COMPILER_ADAPTER_FILENAME = "ghc_testsuite_compiler_adapter.py"

# Env key the adapter reads for its installed compiler
# (``COMPILER_ENV`` there); set only when absent.
COMPILER_ADAPTER_ENV = "GHC_JVM_TEST_COMPILER"

# Note [exe-ghc backend driver route for jar lanes]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``GHC_JVM_BACKEND_DRIVER=exe-ghc`` on a ``temurin-jar``/``graal-jar``
# lane selects the unified stage1 ``exe:ghc`` (in-process backend)
# instead of the legacy installed-prefix Java compiler. The route is
# explicit-only: the driver reruns through the compiler adapter
# (``--hc path/to/ghc_testsuite_compiler_adapter.py``) with
# ``GHC_JVM_TEST_COMPILER`` naming the unified binary
# (``<root>/stage1/ghc``); ``GHC_JVM_EXE`` must name that same binary
# and ``GHC_JVM_PRODUCTION_BOOT_JAR`` the production boot archive the
# unified compiler links against. Any missing or mismatched piece
# refuses fail-closed before probing (never a silent legacy
# fallback). Without the env choice every lane keeps its historical
# route byte-identical, and the legacy resident daemon/worker are
# disabled on this route (the unified exe serves compiles
# in-process; a pinned legacy socket would dial the retired Java
# compiler). Package/libdir resolution stays the standard genuine
# chain (``resolve_ghc_pkg``/``resolve_tool``/``staged_libdir_for_hc``);
# this route invents no package database and no libdir, and the
# adapter's sandbox/compiler-environment dispatch is untouched.
BACKEND_DRIVER_ENV = "GHC_JVM_BACKEND_DRIVER"
BACKEND_DRIVER_EXE_GHC = "exe-ghc"
EXE_GHC_ENV = "GHC_JVM_EXE"
PRODUCTION_BOOT_JAR_ENV = "GHC_JVM_PRODUCTION_BOOT_JAR"

# Unified warm-daemon Pixel opt-in (see Note [Unified Pixel warm pool
# lifecycle] at ``_managed_pixel_pool``): only the exact value ``1``
# arms the managed pool, and only on the validated managed exe-ghc
# production jar lanes outside ``--dry-run``. The endpoint key is
# internal to the pool/driver pair (pinned fresh by the pool, never
# inherited stale); the timing key names a private absolute harness
# log and is the only pixel key a caller value may ride along.
PIXEL_DAEMON_ENV = "GHC_JVM_PIXEL_DAEMON"
PIXEL_ENDPOINT_ENV = "GHC_JVM_PIXEL_ENDPOINT"
PIXEL_TIMING_ENV = "GHC_JVM_PIXEL_TIMING"
PIXEL_ENV_PREFIX = "GHC_JVM_PIXEL_"


def exe_ghc_route_requested(env=None) -> bool:
    """True when the env explicitly selects the unified ``exe:ghc``."""
    env = os.environ if env is None else env
    raw = env.get(BACKEND_DRIVER_ENV, "")
    return isinstance(raw, str) and raw.strip() == BACKEND_DRIVER_EXE_GHC


def _exe_ghc_route_applies(hc, target, env=None) -> bool:
    """Route shape only (env word, jar target, adapter ``--hc``).

    Carries no filesystem checks: probing a malformed route must fail
    with the validator's guidance, and the resident lifecycle seams
    must recognise (and disable) the route even before/without that
    validation having run.
    """
    return bool(exe_ghc_route_requested(env)
                and str(target or "") in JAR_BACKEND_VARIANT_KEYS
                and Path(str(hc or "")).name == COMPILER_ADAPTER_FILENAME)


def _exe_ghc_installed_env(exe_ghc):
    """Installed-prefix asset env for a validated exe, else ``{}``.

    Stage1 exes keep the historical env dispatch byte-identical.
    Reuses the assets validated once by ``validate_exe_ghc_route``
    (keyed by resolved exe); a standalone call validates exactly once
    through the shared helper with an empty env (no companion match).
    """
    if not exe_ghc:
        return {}
    resolved = Path(str(exe_ghc)).resolve()
    if resolved.parent.name != "bin":
        return {}
    assets = _EXE_GHC_INSTALLED_CACHE.get(str(resolved))
    if assets is None:
        if _shared_validated_exe_ghc is None:
            return {}
        _kind, assets = _shared_validated_exe_ghc(resolved, "installed", {})
        _EXE_GHC_INSTALLED_CACHE[str(resolved)] = assets
    return {key: str(value) for key, value in assets.items()}


def exe_ghc_boot_jar_word(installed_env, env):
    """Boot-jar word for the exe-ghc dry-run and real dispatch.

    Precondition (both call sites): ``env`` has just passed
    ``validate_exe_ghc_route`` in this run, whose shared validator
    accepts only the installed prefix boot jar or a merged archive
    derived exactly from it.  A caller-set word therefore wins over
    the prefix asset in ``installed_env`` -- pinning the prefix jar
    over it would silently drop the merged closure modules.  An
    unset or whitespace-only word fills from the prefix asset (the
    historical installed-route default).  The result is absolute
    whenever a word exists (``Path.absolute()``; spelling preserved,
    never resolved).  ``""`` only when neither source sets a word,
    which post-validation dispatch cannot reach (installed routes
    always derive a prefix boot; stage1 validation requires the
    caller word).
    """
    raw = env.get(PRODUCTION_BOOT_JAR_ENV, "") if env else ""
    if isinstance(raw, str) and raw.strip():
        return str(Path(raw.strip()).absolute())
    prefix_boot = (installed_env.get(PRODUCTION_BOOT_JAR_ENV, "")
                   if installed_env else "")
    if isinstance(prefix_boot, str) and prefix_boot.strip():
        return str(Path(prefix_boot.strip()).absolute())
    return ""


def validate_exe_ghc_route(hc, target, env=None):
    """Validate the explicit ``exe-ghc`` route; return the exe path.

    Returns ``None`` when the route is not selected (no
    ``GHC_JVM_BACKEND_DRIVER=exe-ghc``) or when the lane is not a
    jar-backend target -- native/legacy lanes keep their historical
    route untouched even if a campaign exports the driver word
    everywhere (``pixel.sh`` does).  On a jar lane with the word
    selected, every required piece must hold or the run refuses
    fail-closed (``SystemExit``): ``--hc`` names the compiler
    adapter, ``GHC_JVM_TEST_COMPILER`` is an executable
    ``<root>/stage1/ghc`` or a complete installed
    ``PREFIX/bin/ghc`` (shared strict validator in
    ``unified_testsuite_argv.py``), ``GHC_JVM_EXE`` names that same
    binary (compared after resolution), and on the stage1 route
    ``GHC_JVM_PRODUCTION_BOOT_JAR`` names an existing non-empty
    boot archive; on the installed route the boot/RTS/native/lib
    companions are derived from the validated prefix and any set
    companion env must match it (the unified exe re-validates
    manifests/digests at compile time).
    """
    env = os.environ if env is None else env
    if not exe_ghc_route_requested(env):
        return None
    if str(target or "") not in JAR_BACKEND_VARIANT_KEYS:
        return None
    if Path(str(hc or "")).name != COMPILER_ADAPTER_FILENAME:
        raise SystemExit(
            "backend-driver=exe-ghc needs --hc path/to/%s (got %r); "
            "the unified exe:ghc route serves jar lanes through the "
            "compiler adapter, never a bare stage1/installed binary"
            % (COMPILER_ADAPTER_FILENAME, hc))
    if not Path(hc).is_file():
        raise SystemExit(
            "backend-driver=exe-ghc but the compiler adapter --hc "
            "%r is not an existing file (restore %s)"
            % (hc, COMPILER_ADAPTER_FILENAME))
    raw_compiler = env.get(COMPILER_ADAPTER_ENV, "")
    if not isinstance(raw_compiler, str) or not raw_compiler.strip() \
            or any(c in raw_compiler for c in "\0\r\n") \
            or not Path(raw_compiler).is_absolute() \
            or Path(raw_compiler).name != "ghc" \
            or Path(raw_compiler).parent.name not in ("stage1", "bin"):
        raise SystemExit(
            "backend-driver=exe-ghc needs %s=<absolute stage1/ghc or "
            "installed PREFIX/bin/ghc> (got %r); set it to the unified "
            "exe:ghc binary, e.g. <repo>/.build/goal0037/stage1/ghc or "
            "<prefix>/bin/ghc with a complete libexec/ghc-jvm layout"
            % (COMPILER_ADAPTER_ENV, raw_compiler))
    compiler = Path(raw_compiler)
    lexical_kind = "stage1" if compiler.parent.name == "stage1" else "installed"
    if not _executable(str(compiler)):
        raise SystemExit(
            "backend-driver=exe-ghc but the unified exe %s is "
            "missing or not executable (build stage1 exe:ghc first, or "
            "install it under a complete PREFIX/bin/ghc layout)"
            % (compiler,))
    raw_exe = env.get(EXE_GHC_ENV, "")
    if not isinstance(raw_exe, str) or not raw_exe.strip() \
            or any(c in raw_exe for c in "\0\r\n") \
            or not Path(raw_exe).is_absolute():
        raise SystemExit(
            "backend-driver=exe-ghc needs %s set to the same "
            "absolute stage1/ghc (or installed PREFIX/bin/ghc) as %s "
            "(got %r)" % (EXE_GHC_ENV, COMPILER_ADAPTER_ENV, raw_exe))
    compiler_resolved = compiler.resolve()
    if Path(raw_exe).resolve() != compiler_resolved:
        raise SystemExit(
            "backend-driver=exe-ghc needs %s to match %s: %r != %r "
            "(point both at the one unified stage1/ghc binary, or the "
            "one installed PREFIX/bin/ghc)"
            % (EXE_GHC_ENV, COMPILER_ADAPTER_ENV, raw_exe, raw_compiler))
    # Shared strict validation (one helper, one layout hash): a
    # bin/ghc is accepted only as a complete installed prefix, the
    # resolved location must agree with the lexical spelling, and any
    # set companion env must match the validated prefix.  Without the
    # shared module only a stage1 spelling resolving to stage1 stands;
    # an installed spelling always refuses (never a missing-module
    # allowance).
    if _shared_validated_exe_ghc is None:
        if lexical_kind != "stage1" or compiler_resolved.parent.name != "stage1":
            raise SystemExit(
                "backend-driver=exe-ghc: installed PREFIX/bin/ghc "
                "needs the shared layout validator "
                "(unified_testsuite_argv.py beside the runner); "
                "refusing unverified %s" % (compiler,))
        installed_assets = None
    else:
        try:
            _resolved_kind, installed_assets = _shared_validated_exe_ghc(
                compiler_resolved, lexical_kind, env)
        except ValueError as exc:
            raise SystemExit("backend-driver=exe-ghc: %s" % (exc,)) from exc
        if installed_assets is not None:
            _EXE_GHC_INSTALLED_CACHE[str(compiler_resolved)] = installed_assets
    raw_boot = env.get(PRODUCTION_BOOT_JAR_ENV, "")
    if installed_assets is not None:
        # Installed route: companions are derived from the validated
        # prefix by _exe_ghc_installed_env; unset companions fill from
        # the prefix, set ones were matched by the shared helper.
        pass
    else:
        if not isinstance(raw_boot, str) or not raw_boot.strip() \
                or any(c in raw_boot for c in "\0\r\n"):
            raise SystemExit(
                "backend-driver=exe-ghc needs %s set to the production "
                "boot archive (got %r); refusing without a boot companion"
                % (PRODUCTION_BOOT_JAR_ENV, raw_boot))
        boot = Path(raw_boot.strip()).absolute()
        try:
            boot_ok = boot.is_file() and boot.stat().st_size > 0
        except OSError:
            boot_ok = False
        if not boot_ok:
            raise SystemExit(
                "backend-driver=exe-ghc but the production boot jar %s "
                "is missing or empty (build the production boot archive "
                "first)" % (boot,))
    return str(compiler_resolved)


def is_jar_target(target) -> bool:
    """True for jar-backend runs needing the adapter/TEST_HC delegation.

    Canonical jar backends (``temurin-jar``/``graal-jar``) plus legacy
    ``jvm*`` matrix labels (``jvm``/``jvm-temurin``/``jvm-graal``):
    their test executables are JVM bytecode and their prefix
    ``jvm-unknown-java25-ghc`` binary carries no ``--info`` of its own.
    """
    text = str(target or "")
    return text in JAR_BACKEND_VARIANT_KEYS or text.startswith("jvm")


def is_jar_compiler(hc) -> bool:
    """True when ``--hc`` names a jar-route compiler (prefix or adapter).

    Either the installed prefix ``bin/jvm-unknown-java25-ghc`` binary
    (no ``--info`` of its own) or the Slot-9-owned compiler adapter
    script itself (which answers ``--info`` when its env key points at
    an installed prefix compiler).
    """
    return Path(hc).name in (JVM_COMPILER_BASENAME,
                             COMPILER_ADAPTER_FILENAME)


def _resolve_adapter_script(hc):
    """Filesystem path of the compiler adapter for ``hc``.

    When ``--hc`` already names the adapter script itself, that path
    wins (the caller-bound adapter); otherwise the repo-sibling
    Slot-9-owned script.  Callers treat a missing sibling as fail-closed
    in :func:`probe_adapter_info`.
    """
    if (Path(hc).name == COMPILER_ADAPTER_FILENAME
            and Path(hc).is_file()):
        return Path(hc)
    return HERE / COMPILER_ADAPTER_FILENAME


def resolve_test_hc(hc, target, python):
    """Effective ``TEST_HC``/``--config compiler`` for the driver.

    Jar-backend runs with a jar-route ``--hc`` (prefix binary or the
    adapter itself) drive the harness through the compiler adapter
    (``python -B <adapter>``); every other combination uses ``hc``
    verbatim so native/unknown targets keep their exact compiler.
    """
    if is_jar_target(target) and is_jar_compiler(hc):
        return shlex.join([python, "-B", str(_resolve_adapter_script(hc))])
    return hc


# Note [Jar-lane make recipes need a single-token TEST_HC]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Jar-backend runs drive the driver compiler channel through the
# compiler adapter as a multi-token command (``python -B <adapter>``;
# see :func:`resolve_test_hc`).  The driver itself never splits that
# string and stays green, but every ``pre_cmd``/``makefile_test``
# recipe re-enters make, and upstream ``testsuite/mk/boilerplate.mk``
# canonicalises ``TEST_HC`` with ``override TEST_HC := $(shell which
# '$(TEST_HC)')``: a spaced command is not a program name, ``which``
# returns empty, and the next stanza (``$(error Cannot find ghc: )``)
# kills EVERY make invocation with exit 2 -- observed as the 16-test
# ``[pre_cmd failed: 2]`` framework-failure cluster on the
# temurin-jar lanes (``exec_signals``, ``ffi002``, ``ffi023``,
# ``hs_try_putmvar002``, ``IOManager``,
# ``multipleHomeUnits_o-files``, ``process007``, ``rts_clearMemory``,
# ``size_hello_artifact_gzip``, ``size_hello_unicode_gzip``,
# ``T2615``, ``T5402``, ``T5594``, ``T6006`` via ``$MAKE`` plus
# ``process011``/``T4198`` via ``{compiler}``; darwin-3
# ``d3-pixel-temurin-opt`` and darwin-4 ``d4-pixel-temurin-normal``).
# Native lanes never hit this: their ``TEST_HC`` is already a single
# absolute path.  :func:`test_hc_shim_for_make` therefore exports a
# stable, single-token, executable ``sh`` shim (same hash-keyed
# tempdir pattern as :func:`ghc_pkg_wrapper`/:func:`_timeout_shim`)
# that ``exec``s the adapter command verbatim for make recipes only;
# the driver channel (``--config compiler=``, the ``--dry-run``
# bundle, ghc-config pre-warm naming) keeps the multi-token form
# byte-identical (see :func:`main`).  The shim forwards argv and exit
# status unchanged, so recipes execute the real adapter instead of
# dying at parse; adapter-jurisdiction refusals (``.c`` companions,
# link profile without ``-o`` -- Slot-9-owned, deliberate, exit 2)
# still surface as the adapter's own verdict, never as a harness
# parse error.  A fresh staged top additionally needs its on-demand
# ``ghc-config`` binary + config ``mk`` pre-seeded: the adapter
# cannot produce a runnable native binary (``+RTS --info`` has no JVM
# lane), so :func:`prewarm_ghc_config` accepts a native-companion
# ``build_hc`` for jar lanes (see :func:`native_companion_ghc`) while
# native lanes keep the historical single-compiler behavior
# byte-identical.
def test_hc_shim_for_make(test_hc, native_hc=""):
    """Single-token executable ``TEST_HC`` for make recipes (or passthrough).

    Single-token values (every native lane) return unchanged, so
    native recipe behavior is byte-identical.  Multi-token values (the
    jar-lane ``python -B <adapter>`` command) return a stable cached
    ``sh`` shim (``exec``-ing the tokens verbatim) whose absolute path
    satisfies boilerplate's ``which``/``test -x`` gates.  The input
    is a shell-quoted command string (as produced by
    :func:`resolve_test_hc` via ``shlex.join``); tokens are taken
    verbatim, never re-guessed.  Refuses fail-closed (``SystemExit``)
    on NUL bytes, unparseable quoting, or a non-executable first
    token (a shim that could not exec would trade the loud parse
    error for a later opaque failure).

    On legacy lanes with ``native_hc`` (the lane's native companion ``ghc`` beside
    ``ghc-pkg``/``--hc``, see :func:`native_companion_ghc`) the shim
    additionally dispatches the native-shaped invocations the adapter
    deliberately refuses -- a ``.c``/``.o``/``.a``/``.so``-only argv
    (``pre_cmd`` C helpers: ``process007_fd``, ``exitminus1``,
    ``process011_c``, ``p1/hello.c``, ``libfoo_T2615``) and
    compile-only ``-c`` Haskell argv (the ``size_hello_obj.o``
    stats shape: only a native ``-c`` emits the ``.o`` the stats
    phase measures) -- to that companion, while every other argv
    (including a mixed ``.hs``+``.c`` FFI compile, which the adapter
    still refuses by design: no C companion can link a JAR) rides
    the adapter verbatim.  See Note [Recipe compiler dispatch for
    native-shaped pre_cmds].  A non-executable ``native_hc`` refuses
    fail-closed; ``""`` keeps the historical plain shim byte-identical.
    On the exe-ghc route only the pure-C/object dispatch survives
    (see Note [w299 recipe shim: pure-C dispatch survives the
    exe-ghc route] in the body).
    """
    text = str(test_hc or "")
    if "\0" in text:
        raise SystemExit(
            "refusing NUL in TEST_HC for make recipes: set --hc to a "
            "plain compiler path")
    try:
        parts = shlex.split(text)
    except ValueError as exc:
        raise SystemExit(
            "cannot shim multi-token TEST_HC %r for make recipes: %s "
            "(pass a single-token compiler path)" % (text, exc))
    if len(parts) < 2:
        return text
    prog = parts[0]
    if not (_executable(prog) or shutil.which(prog)):
        raise SystemExit(
            "cannot shim multi-token TEST_HC %r for make recipes: %r "
            "is not executable nor on PATH (pass a working compiler "
            "command)" % (text, prog))
    # Note [w299 recipe shim: pure-C dispatch survives the exe-ghc route]
    # (see also Note [Production test compiler identity]):
    # on the exe-ghc route a Haskell compile must never be served by
    # the native companion (compile-only ``-c`` evidence would measure
    # the wrong compiler), so the Haskell ``-c`` dispatch branch below
    # is dropped there; pure C/object shapes (``.c``/``.cc``/``.o``/
    # ``.a``/``-shared`` with no Haskell source: ``T2615`` helpers,
    # ``process007_fd``, ``exitminus1``, ``p1/hello.c``) are not
    # compiler evidence at all and keep routing to the native
    # companion exactly as on legacy lanes -- dropping them made
    # ``$MAKE``/``{compiler}`` pre_cmds die with the adapter's exit 2
    # (``[pre_cmd failed: 2]``).  Keyed into the shim cache so legacy
    # and exe bodies can never collide.
    exe_route = exe_ghc_route_requested()
    native = str(native_hc or "")
    if native and not _executable(native):
        raise SystemExit(
            "cannot shim TEST_HC with native companion %r for make "
            "recipes: not executable (pass a working native ghc or none)"
            % (native,))
    # Note [w30 native C companion iconv link flags]: a pure-C
    # *link* dispatched to the native companion emits ``-liconv``
    # (ghc-internal extra-libraries) while the oracle settings name
    # bare ``clang`` and the sanitized lane env carries no
    # ``NIX_LDFLAGS`` -- the same gap ``_prewarm_iconv_flags``
    # already bridges for the ghc-config prewarm build (see
    # :func:`prewarm_ghc_config`).  Reuse that resolver verbatim on
    # the actual native companion and add its ``-L`` only to native
    # link commands below: Haskell argv (evidence ``-c``, legacy
    # ``-c`` and exe-route setup ``-c``) and pure-C compile-only
    # ``-c`` keep their argv byte-identical, mixed ``.hs``+``.c``
    # argv keeps riding the refusing adapter, and an unresolved
    # iconv yields no flag at all (today's loud ld error) -- never
    # a guessed/system ``-L`` and never a global env edit.  The
    # flags are keyed into the shim cache digest so a stale cached
    # body rendered without them can never be reused.
    iconv_flags = _prewarm_iconv_flags(native) if native else []
    digest = hashlib.sha256(
        (text + "\0" + native + "\0" + ("exe" if exe_route else "")
         + "\0" + " ".join(iconv_flags)
         ).encode("utf-8")).hexdigest()[:16]
    cached = (Path(tempfile.gettempdir())
              / ("jvm-ghc-runtests-test-hc-" + digest))
    adapter_cmd = " ".join(shlex.quote(part) for part in parts)
    if native:
        # See Note [Recipe compiler dispatch for native-shaped
        # pre_cmds] and Note [w299 recipe shim: pure-C dispatch
        # survives the exe-ghc route]: pure C/object argv goes to
        # the native companion on every lane; compile-only Haskell
        # argv goes there only off the exe-ghc route (production
        # identity); everything else (incl. mixed .hs+.c FFI
        # compiles the adapter refuses by design) rides the
        # adapter verbatim.
        # Note [w300 -no-hs-main C harness links]: bare-C RTS harness
        # links (``c_src`` compile_and_run, e.g. ``T3236``/``atomicinc``/
        # ``testblockalloc``, and multimod ``TestProddableBlockSet.c
        # -no-hs-main``) reach this shim as pure-C argv, but uppercase
        # ``.C`` sources never set the native bit (shell ``case`` is
        # case-sensitive), so they fell through to the adapter and
        # died ``ld: library not found for -liconv`` downstream.
        # Link mode flags do not prove a native input. In particular,
        # --make may name an extensionless Haskell root, and the operand
        # of -o may look like an object file. Require an actual native
        # input and keep Haskell and Cmm sources on the adapter. The
        # iconv ``-L`` prepend below already applies to every native
        # link (``_jvm_link`` = 1), ``-no-hs-main`` links included.
        body = ("#!/bin/sh\n"
                "_jvm_link=1\n_jvm_native=0\n_jvm_output=0\n_jvm_cflag=0\n_jvm_hs=0\n_jvm_hs_count=0\n_jvm_hs_file=\n"
                "for _jvm_a in \"$@\"; do\n"
                "  if [ \"$_jvm_output\" = 1 ]; then _jvm_output=0; continue; fi\n"
                "  case \"$_jvm_a\" in\n"
                "    *.lhs|*.hs-boot|*.lhs-boot|*.hsc|*.hsig|*.cmm) _jvm_hs_count=$((_jvm_hs_count+1)) ;;\n"
                "    *.hs) _jvm_hs=1; _jvm_hs_count=$((_jvm_hs_count+1)); _jvm_hs_file=\"$_jvm_a\" ;;\n"
                "    *.c|*.C|*.cc|*.cpp|*.o|*.a) _jvm_native=1 ;;\n"
                "    -o) _jvm_output=1 ;;\n"
                "    -c) _jvm_cflag=1; _jvm_link=0 ;;\n"
                "    -E|-S|-M|-no-link|-fno-code) _jvm_link=0 ;;\n"
                "  esac\n"
                "done\n"
                "if [ \"$_jvm_hs_count\" = 0 ] && [ \"$_jvm_native\" = 1 ]; then\n")
        if iconv_flags:
            # Only the link step needs the oracle's library search path.
            body += ('  if [ "$_jvm_link" = 1 ]; then set -- %s "$@"; fi\n'
                     % shlex.join(iconv_flags))
        body += '  exec %s "$@"\nfi\n' % shlex.quote(native)
        if not exe_route:
            body += ("if [ \"$_jvm_cflag\" = 1 ] && [ \"$_jvm_hs\" = 1 ] "
                     "&& [ \"$_jvm_native\" = 0 ]; then\n"
                     "  exec %s \"$@\"\n"
                     "fi\n" % shlex.quote(native))
        else:
            # See Note [w299 pre_cmd setup marker (staged gate + recipe
            # shim)]: under the staged pre_cmd marker only, a setup
            # compile-only Haskell argv (stub generation) rides the
            # native companion; every evidence compile keeps the
            # adapter (production identity). The marker alone is not
            # sufficient: native setup is permitted only for exactly
            # one .hs source with an explicit C dependency -- a cwd
            # companion C source including that module's matching
            # "<module>_stub.h" (all 10 pinned stub setups). The cwd
            # scan runs only inside this setup branch; every other
            # argv keeps production identity without filesystem scans.
            _setup = (
                "if [ \"$_jvm_cflag\" = 1 ] && [ \"$_jvm_hs\" = 1 ] "
                "&& [ \"$_jvm_native\" = 0 ] && [ \"$_jvm_hs_count\" = 1 ] "
                "&& [ \"${__MARKER__:-}\" = 1 ]; then\n"
                "  _jvm_stub_prefix=${_jvm_hs_file##*/}; _jvm_stub_prefix=${_jvm_stub_prefix%.hs}_stub\n"
                "  _jvm_found=0\n"
                "  for _jvm_cfile in ./*.c; do\n"
                "    [ -f \"$_jvm_cfile\" ] || continue\n"
                "    if sed -n 's/^[[:space:]]*#[[:space:]]*include[[:space:]]*//p' \"$_jvm_cfile\" |\n"
                "       grep -Fqx -e '\"'\"$_jvm_stub_prefix\"'.h\"' -e \"<${_jvm_stub_prefix}.h>\"; then\n"
                "      _jvm_found=1\n"
                "      break\n"
                "    fi\n"
                "  done\n"
                "  if [ \"$_jvm_found\" = 1 ]; then\n"
                "    exec __NATIVE__ \"$@\"\n"
                "  fi\n"
                "fi\n")
            body += _setup.replace("__MARKER__", PRE_CMD_SETUP_ENV).replace(
                "__NATIVE__", shlex.quote(native))
        body += "exec %s \"$@\"\n" % adapter_cmd
    else:
        body = "#!/bin/sh\nexec %s \"$@\"\n" % adapter_cmd
    if not cached.is_file() or cached.read_text() != body:
        cached.write_text(body)
        try:
            cached.chmod(0o755)
        except OSError as exc:
            raise SystemExit(
                "cannot make TEST_HC shim executable: %s" % exc)
    return str(cached)


def native_companion_ghc(hc, ghc_pkg):
    """Absolute native ``ghc`` beside the lane companions, or ``""``.

    Jar lanes need a real native GHC to seed the on-demand
    ``ghc-config`` binary + config ``mk`` in a fresh staged top (see
    Note [Jar-lane make recipes need a single-token TEST_HC]): the
    shimmed adapter command cannot produce a runnable native binary.
    The split oracle's e4-host-ghc/bin/ghc is a Cabal staging
    wrapper. Its package manager belongs to the native compiler
    at the oracle root. Keep the standard sibling lookup for
    ordinary bindists and in-tree compilers.
    """
    if ghc_pkg:
        host = Path(ghc_pkg).parent
        if host.name == "bin" and host.parent.name == "e4-host-ghc":
            root = host.parent.parent
            native = root / "bin" / "ghc"
            if not (_executable(str(native)) and (root / "lib/settings").is_file()
                    and (root / "lib/package.conf.d").is_dir()):
                return ""
            # Do not re-enter the host wrapper through a symlink.
            try:
                with native.open("rb") as handle:
                    magic = handle.read(4)
            except OSError:
                return ""
            if magic not in (b"\x7fELF", b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf",
                             b"\xca\xfe\xba\xbe", b"\xca\xfe\xba\xbf"):
                return ""
            return str(native)
    for base in (ghc_pkg, hc):
        if not base:
            continue
        cand = str(Path(base).parent / "ghc")
        if _executable(cand):
            return cand
    return ""


def _adapter_yes(info, key) -> bool:
    """True when an adapter ``--info`` field reads ``YES``."""
    return info.get(key, "NO").strip().upper() == "YES"


def staged_libdir_for_hc(hc, libdir):
    """Validate or derive the staged driver ``config.libdir`` word.

    Note [W297 staged libdir (runner channel)]
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    Mirrors the adapter's ``staged_libdir`` (see Note [W297 staged
    libdir, only when validly staged] there): a probed ``libdir`` rides
    only when absolute and free of NUL/CR/LF/quote (malformed words
    fail closed here, never forwarded as an empty/relative run
    argument); an empty word derives ``<prefix>/lib`` from a
    ``<prefix>/bin/<compiler>`` ``--hc`` (or the env-bound prefix
    compiler when ``--hc`` names the adapter itself). Underivable
    layouts keep ``""`` -- the target wrapper's refusal then stays
    the honest fail-closed outcome for genuinely unstaged setups.
    """
    if libdir:
        if not Path(libdir).is_absolute() \
                or any(c in libdir for c in "\0\r\n\""):
            raise SystemExit(
                "compiler %s reports invalid LibDir %r; refusing "
                "unstaged run setup" % (hc, libdir))
        return libdir
    cand = os.environ.get(COMPILER_ADAPTER_ENV, "") \
        if Path(str(hc)).name == COMPILER_ADAPTER_FILENAME else str(hc)
    path = Path(cand) if cand else Path()
    if path.is_absolute() and path.parent.name == "bin" \
            and not any(c in str(path) for c in "\0\r\n\""):
        return str(path.parent.parent / "lib")
    return ""


def probe_adapter_info(hc, python):
    """Derive driver facts from the compiler adapter's ``--info``.

    For a ``jvm-unknown-java25-ghc`` binary without its own
    ``--info`` (the installed prefix wrapper, whose direct probe
    fails with ``unrecognized arguments: --info``), run the
    Slot-9-owned compiler adapter ``--info`` with
    ``GHC_JVM_TEST_COMPILER`` defaulting to *hc*.  When ``--hc``
    already names the adapter script itself, the caller-bound adapter
    path answers and the env key must already point at the installed
    prefix compiler (never defaulted to the adapter path).  Returns
    the same facts dict as :func:`probe_compiler` (booleans read
    from the adapter fields; a probed ``LibDir`` field rides when
    the adapter answers one -- native-cross route -- validated by
    :func:`staged_libdir_for_hc`, while the JVM ``--info`` keeps
    omitting it so ``libdir`` stays ``""`` there exactly as
    ``configure_harness`` stages it via the adapter's own
    ``staged_libdir``; ``stage`` stays ``"0"``).  Raises
    ``SystemExit`` with
    actionable guidance (adapter path, env key, underlying failure)
    when the adapter cannot answer either.
    """
    adapter = _resolve_adapter_script(hc)
    if not adapter.is_file():
        raise SystemExit(
            "cannot probe compiler %s: `<hc> --info` failed and the "
            "fallback adapter is missing at %s (restore %s or pass a "
            "compiler with working --info)"
            % (hc, adapter, COMPILER_ADAPTER_FILENAME))
    env = dict(os.environ)
    if Path(hc).name == COMPILER_ADAPTER_FILENAME:
        if not env.get(COMPILER_ADAPTER_ENV):
            raise SystemExit(
                "cannot probe compiler %s: --hc names the compiler "
                "adapter itself but %s is unset (set %s to the installed "
                "prefix bin/%s)"
                % (hc, COMPILER_ADAPTER_ENV, COMPILER_ADAPTER_ENV,
                   JVM_COMPILER_BASENAME))
    else:
        env.setdefault(COMPILER_ADAPTER_ENV, hc)
    try:
        proc = subprocess.run(
            [python, "-B", str(adapter), "--info"],
            capture_output=True, text=True, timeout=120, env=env,
            check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise SystemExit(
            "cannot probe compiler %s via %s --info (%s=%s): %s"
            % (hc, adapter, COMPILER_ADAPTER_ENV,
               env.get(COMPILER_ADAPTER_ENV), exc))
    if proc.returncode != 0:
        raise SystemExit(
            "cannot probe compiler %s via %s --info (%s=%s): %s%s "
            "(is %s an installed compiler prefix binary? see %s --info)"
            % (hc, adapter, COMPILER_ADAPTER_ENV,
               env.get(COMPILER_ADAPTER_ENV),
               proc.stdout, proc.stderr, hc, adapter))
    info = _parse_info(proc.stdout)
    if "target platform string" not in info:
        raise SystemExit(
            "cannot parse %s --info output for compiler %s "
            "(%s=%s)" % (adapter, hc, COMPILER_ADAPTER_ENV,
                         env.get(COMPILER_ADAPTER_ENV)))
    try:
        numeric = subprocess.run(
            [python, "-B", str(adapter), "--numeric-version"],
            capture_output=True, text=True, timeout=60, env=env,
            check=False)
    except (OSError, subprocess.SubprocessError):
        numeric = None
    numeric_version = ((numeric.stdout if numeric is not None
                        and numeric.returncode == 0 else "")
                       or "").strip()
    if _parse_ghc_version(numeric_version) is None:
        # The adapter always answers --numeric-version with its pinned
        # frontend release; fall back to the --info project field
        # (same value by construction) before failing closed.
        numeric_version = info.get("Project version", "").strip()
    if _parse_ghc_version(numeric_version) is None:
        raise SystemExit(
            "cannot determine compiler version for %s via %s "
            "(%s=%s)" % (hc, adapter, COMPILER_ADAPTER_ENV,
                         env.get(COMPILER_ADAPTER_ENV)))
    wordsize = info.get("target word size in bits", "").strip() or "64"
    if not wordsize.isdigit():
        raise SystemExit(
            "cannot determine word size from %s --info output for "
            "compiler %s" % (adapter, hc))
    return {
        "platform": (info.get("target platform string", "").strip()
                     or "jvm-unknown-java25"),
        "os": info.get("target os string", "").strip() or "java",
        "arch": info.get("target arch string", "").strip() or "jvm",
        "wordsize": wordsize,
        "windows": False,
        "darwin": False,
        "have_ncg": _adapter_yes(info, "Have native code generator"),
        "have_interp": _adapter_yes(info, "Have interpreter"),
        "unregisterised": False,
        "have_rts_linker": _adapter_yes(info, "target has RTS linker"),
        "ghc_dynamic": _adapter_yes(info, "GHC Dynamic"),
        "compiler_profiled": _adapter_yes(info, "GHC Profiled"),
        "compiler_debugged": _adapter_yes(info, "Debug on"),
        "debug_rts": False,
        "threaded_rts": False,
        "dynamic_rts": False,
        "target_has_smp": False,
        "tables_next_to_code": _adapter_yes(info, "Tables next to code"),
        "leading_underscore": _adapter_yes(info, "Leading underscore"),
        # W297: ride a probed LibDir (native-cross adapter route)
        # through the same validator; absent (JVM --info) stays ""
        # here -- build_argv derives the staged word for the driver.
        "libdir": (staged_libdir_for_hc(hc, info["LibDir"].strip())
                   if info.get("LibDir", "").strip() else ""),
        "stage": "0",
        # Pinned-frontend version identity (the adapter has no
        # package-db commit of its own: project_commit stays "").
        "ghc_numeric_version": numeric_version,
        "project_version": info.get("Project version", ""),
        "project_commit": "",
    }


def probe_compiler_for_target(hc, target, python):
    """Probe ``<hc> --info``, with adapter fallback for jar targets.

    Direct ``<hc> --info`` wins whenever it answers.  When it fails
    for a jar-backend ``--target`` (``temurin-jar``/``graal-jar`` or
    a legacy ``jvm*`` label) whose compiler is a jar-route ``--hc``
    (installed prefix ``bin/jvm-unknown-java25-ghc`` or the compiler
    adapter itself), fall back to :func:`probe_adapter_info`; the
    combined failure names both the direct probe error (typically
    ``unrecognized arguments: --info`` on the ``--info``-less prefix
    wrapper) and the adapter guidance.  Every other target (or any
    other compiler basename) re-raises the direct probe error
    unchanged, so native/unknown targets keep their exact ``--info``
    failure.  The explicit ``exe-ghc`` route (see
    :func:`validate_exe_ghc_route`) skips the direct probe of the
    adapter script itself and answers through
    :func:`probe_adapter_info` directly, whose genuine package/libdir
    derivation is unchanged.
    """
    if _exe_ghc_route_applies(hc, target):
        validate_exe_ghc_route(hc, target)
        return probe_adapter_info(hc, python)
    try:
        return probe_compiler(hc)
    except SystemExit as direct:
        if not (is_jar_target(target) and is_jar_compiler(hc)):
            raise
        try:
            return probe_adapter_info(hc, python)
        except SystemExit as via_adapter:
            raise SystemExit("%s; direct `<hc> --info` also failed: %s"
                             % (via_adapter, direct))


def _sibling(hc, name):
    cand = Path(hc).parent / name
    if cand.is_file() and os.access(cand, os.X_OK):
        return str(cand)
    return ""


def _oracle_host_bindir(hc):
    """Bindir of the oracle's host toolchain (``e4-host-ghc/bin``).

    The relocatable oracle splits the test compiler (``<root>/bin/ghc``)
    from its package tool (``<root>/e4-host-ghc/bin/ghc-pkg``);
    ``""`` for standard layouts where the tool sits beside the compiler.
    """
    root = Path(hc).parent
    if root.name == "bin":
        root = root.parent
    bindir = root / "e4-host-ghc" / "bin"
    if bindir.is_dir():
        return str(bindir)
    return ""


def _executable(path):
    return bool(path) and Path(path).is_file() and os.access(path, os.X_OK)


def _warn(message):
    """Emit a deterministic ``stderr`` resolution warning (not a failure).

    Used when a stale selection (e.g. a ``$GHC_PKG`` pointing at an
    oracle bindist that ships no ``ghc-pkg``) is ignored in favor of a
    good fallback: the run continues, but the warning names the exact
    ignored value so the misconfiguration stays visible.
    """
    print("run_upstream_runtests: warning: %s" % message, file=sys.stderr)


# Pinned GHC major for the Nix companion-tool fallback: the stock /
# stable-ghc compilers under test are 9.14, so a Nix ``ghc-pkg`` from
# another major (e.g. nix develop's GHC 9.8.4) would read the wrong
# package database and must be skipped, never trusted.
PINNED_GHC_PKG_MAJOR = "9.14"


def _ghc_pkg_version(candidate):
    """``--version`` output of a ``ghc-pkg`` candidate, or ``""``."""
    try:
        proc = subprocess.run(
            [candidate, "--version"], capture_output=True, text=True,
            timeout=120, check=False)
    except (OSError, subprocess.SubprocessError):
        return ""
    if proc.returncode != 0:
        return ""
    return (proc.stdout or "").strip()


def _pinned_nix_ghc_pkg():
    """First version-compatible pinned-Nix ``ghc-pkg``, or ``""``.

    Candidates are ``PATH``'s ``ghc-pkg`` plus each
    :data:`_NIX_TOOL_DIRS` entry's ``ghc-pkg`` (direct probes, never a
    store-wide scan).  A candidate must be executable *and* report a
    ``9.14`` ``--version``; skewed majors are warned about and skipped
    so a wrong-database tool can never leak into the driver config or
    child ``PATH``.
    """
    candidates = []
    which = shutil.which("ghc-pkg") or ""
    if which:
        candidates.append(which)
    # Note [B3 upstream single-pass candidate probe]: ``candidates``
    # was scanned linearly per Nix tool dir; the set mirrors the list
    # so dedup probes O(1) while probe order (hence warnings) is
    # unchanged.
    candidate_set = set(candidates)
    for directory in _NIX_TOOL_DIRS:
        cand = os.path.join(directory, "ghc-pkg")
        if cand not in candidate_set:
            candidate_set.add(cand)
            candidates.append(cand)
    seen = set()
    for cand in candidates:
        if cand in seen or not _executable(cand):
            continue
        seen.add(cand)
        version = _ghc_pkg_version(cand)
        if PINNED_GHC_PKG_MAJOR in version:
            return cand
        _warn("skipping incompatible ghc-pkg %r (version %r): want a "
              "GHC %s companion" % (cand, version or "unknown",
                                    PINNED_GHC_PKG_MAJOR))
    return ""


def _oracle_host_tool(hc, name):
    """Same-version tool from the oracle's own host bindir, or ``""``.

    The relocatable oracle splits the test compiler
    (``<root>/bin/ghc``) from its package-tool companion set
    (``<root>/e4-host-ghc/bin/``); ``""`` for standard layouts where
    the tool sits beside the compiler.  Derived from ``hc`` itself,
    so it can never misroute to another toolchain's binaries.
    """
    host = _oracle_host_bindir(hc)
    if host and _executable(str(Path(host) / name)):
        return str(Path(host) / name)
    return ""


def resolve_ghc_pkg(hc, explicit, target=None, libdir=""):
    """Resolve ghc-pkg for the compiler under test (fail closed).

    Precedence is the explicit ``--ghc-pkg`` flag, then the sibling
    beside ``--hc``, then ``$GHC_PKG``, then the oracle host bindir
    from :func:`_oracle_host_bindir`, then a version-compatible
    pinned-Nix ``ghc-pkg`` from :func:`_pinned_nix_ghc_pkg`.

    The ``--ghc-pkg`` default is ``$GHC_PKG``, so the flag and the env
    arrive merged in ``explicit``: a value differing from the live
    ``$GHC_PKG`` came from the flag (a deliberate selection, trusted
    verbatim and refused when invalid); a value equal to ``$GHC_PKG``
    -- or no value at all -- takes the auto-resolution chain (the
    flag merely repeating ``$GHC_PKG`` is moot, so it is treated as
    env).

    Rationale (RCA ``docs/reports/STOCK-GHC-TESTSUITE-RCA.md``
    section 4.4): a stale ``$GHC_PKG`` pointing at the
    ``ghc-jvm-native-oracle-9.14`` bindist (whose ``bin/`` ships only
    ``ghc`` -- no ``ghc-pkg``) must neither be trusted verbatim
    (driver exit 127 on ``ghc-pkg field ...``) nor override a good
    ``--hc`` sibling.  So only the explicit flag is trusted
    verbatim and refused when invalid; a set-but-missing ``$GHC_PKG``
    warns and falls back instead of failing closed, and the sibling
    wins over a divergent ``$GHC_PKG`` with a deterministic warning.

    Jar-backend adapter runs (``libdir == ""`` from
    :func:`probe_adapter_info`) carry no GHC package database at all
    (the Slot-9 adapter refuses ``--print-libdir``/package queries
    rather than inventing one), so the target's own ``libdir`` stays
    ``""`` and no ``--global-package-db`` pinning is ever applied for
    the target (see :func:`main`: the ``have_fast_bignum`` probe stays
    off for jar runs without a libdir, and the only
    :func:`ghc_pkg_wrapper` pin there is the exact immutable
    split-oracle tool pinned to the oracle's own db — never a target
    libdir).  The driver itself still shells out to ``ghc-pkg field
    <pkg> library-dirs`` for packages under test, so the *tool* must
    resolve to a real version-compatible companion (sibling, env,
    oracle host, or pinned Nix) exactly like a native run: resolving
    to ``""`` makes every such query die as ``Command ' field ...
    library-dirs' ... exit status 127`` (job-0074 ``s2/3``), which is
    strictly worse than the fail-closed guidance below.  A barren
    environment (no fallback anywhere) therefore fails closed with
    the actionable error instead of returning ``""``.
    """
    env = os.environ.get("GHC_PKG") or ""
    if explicit and explicit != env:
        if not _executable(explicit):
            raise SystemExit(
                "no ghc-pkg: explicit --ghc-pkg %r is missing or not "
                "executable (pass an installed ghc-pkg, or omit "
                "--ghc-pkg for sibling/Nix auto-resolution)"
                % (explicit,))
        return explicit
    sibling = _sibling(hc, "ghc-pkg")
    if sibling:
        if env and env != sibling:
            _warn("ignoring $GHC_PKG=%r: using the --hc sibling %r"
                  % (env, sibling))
        return sibling
    stale = ""
    if env:
        if _executable(env):
            return env
        stale = env
        _warn("ignoring invalid $GHC_PKG=%r: missing or not executable"
              % (env,))
    host_tool = _oracle_host_tool(hc, "ghc-pkg")
    if host_tool:
        return host_tool
    nix_tool = _pinned_nix_ghc_pkg()
    if nix_tool:
        return nix_tool
    if stale:
        raise SystemExit(
            "no ghc-pkg: $GHC_PKG=%r is missing or not executable and "
            "no sibling, oracle, or pinned-Nix (GHC %s) ghc-pkg was "
            "found (pass --ghc-pkg or unset $GHC_PKG for "
            "auto-resolution)" % (stale, PINNED_GHC_PKG_MAJOR))
    raise SystemExit(
        "no ghc-pkg: pass --ghc-pkg or set $GHC_PKG (wanted beside "
        "%r, in the oracle host bindir, or as a pinned-Nix GHC %s "
        "companion)" % (hc, PINNED_GHC_PKG_MAJOR))


def ghc_pkg_wrapper(ghc_pkg, libdir):
    """Stable cached ``sh`` shim pinning the global package db.

    Upstream's inplace ``ghc-pkg`` answers bare ``field`` queries from the
    build tree db: ``testsuite/mk/test.mk`` shells out to
    ``"$(GHC_PKG)" field ghc-bignum ...`` at parse time (its stderr is
    compared against makefile-test expectations) and ``testlib`` issues
    bare ``field`` calls for stats/``.so`` paths.  The relocatable
    oracle's ``e4-host-ghc`` package tool instead defaults to a db
    without the test compiler's packages, so bare ``field`` spews
    ``cannot find package ...`` to stderr.  The shim pins
    ``--global-package-db <libdir>/package.conf.d`` (probed from the
    compiler under test) and passes everything else through, restoring
    the upstream-effective default db for both the driver
    (``--config ghc_pkg=``) and make recipes (``$GHC_PKG``).  Explicit
    ``--ghc-pkg``/``$GHC_PKG`` selections of ordinary tools are trusted
    as-is and never wrapped; a selection that *is* the oracle host
    tool is pinned regardless of provenance (see
    :func:`is_oracle_host_ghc_pkg`: the host tool's default db is the
    wrong one however it arrived — flag, env, or auto-resolution — so
    wrapping it is always a correction, never an override).  Duplicate
    ``--global-package-db`` flags from callers that already pass one
    explicitly are tolerated by ``ghc-pkg``.
    """
    db = Path(libdir) / "package.conf.d"
    # Quote both words: the shim is a shell string, so a tool/libdir
    # path carrying spaces or metacharacters must stay one literal
    # word (the digest below keys the cached shim on this exact body,
    # so a changed quoting never reuses a stale shim).
    body = "#!/bin/sh\nexec %s --global-package-db %s \"$@\"\n" % (
        shlex.quote(str(ghc_pkg)), shlex.quote(str(db)))
    digest = hashlib.sha256(body.encode("utf-8")).hexdigest()[:16]
    cached = Path(tempfile.gettempdir()) / ("jvm-ghc-runtests-ghc-pkg-"
                                            + digest)
    if not cached.is_file() or cached.read_text() != body:
        cached.write_text(body)
        try:
            cached.chmod(0o755)
        except OSError as exc:
            raise SystemExit("cannot make ghc-pkg shim executable: %s" % exc)
    return str(cached)


def oracle_ghc_pkg_libdir(ghc_pkg):
    """Oracle's own libdir for its split host ``ghc-pkg``, or ``""``.

    Only the exact immutable host tool qualifies: ``ghc_pkg`` must
    fullmatch :data:`_HPC_ORACLE_GHC_PKG_RE`
    (``/nix/store/<32-char hash>-<name>/e4-host-ghc/bin/ghc-pkg`` —
    no shell-unsafe characters, so the derived words can never
    alter a shell string beyond naming the tool/db), and
    :func:`native_companion_ghc` must validate the oracle root it
    belongs to (real native ``<root>/bin/ghc`` binary plus matching
    ``<root>/lib/settings`` and ``<root>/lib/package.conf.d``).
    The returned libdir pins only that tool's shim (see
    :func:`ghc_pkg_wrapper`, :func:`ghc_pkg_pin_libdir`); it is
    never assigned to the target compiler's libdir, so no native
    libs are advertised as the JVM target, no fast-bignum claim is
    made, and no compilation is routed to the companion — whatever
    ``facts["libdir"]`` the installed route probed.  Anything else
    — user paths, sibling Nix layouts, metacharacter-bearing
    strings, script-wrapper roots — returns ``""``.
    """
    if not ghc_pkg or not _HPC_ORACLE_GHC_PKG_RE.fullmatch(ghc_pkg):
        return ""
    native = native_companion_ghc("", ghc_pkg)
    if not native:
        return ""
    libdir = Path(native).parent.parent / "lib"
    if not (libdir / "settings").is_file() \
            or not (libdir / "package.conf.d").is_dir():
        return ""
    return str(libdir)


def ghc_pkg_pin_libdir(ghc_pkg, libdir):
    """Libdir whose ``package.conf.d`` a pinned shim must use.

    The exact validated split-oracle tool (see
    :func:`oracle_ghc_pkg_libdir`) always pins to *its own*
    verified libdir — the matching db for that tool — never to an
    arbitrary or merely-probed ``libdir`` that happens to be at
    hand.  Every other tool keeps the historical probed ``libdir``
    (the provenance-pin case in :func:`should_pin_ghc_pkg_db`).
    This only selects the shim's ``--global-package-db`` word; it
    never rewrites ``facts["libdir"]`` or any target fact.
    """
    return oracle_ghc_pkg_libdir(ghc_pkg) or libdir


def should_pin_ghc_pkg_db(explicit, hc, ghc_pkg, libdir):
    """True when the resolved package tool needs the global-db pin.

    Pins exactly when the test compiler carries a package database
    (``<libdir>/package.conf.d`` exists) *and* the resolved tool is
    either the oracle's own host package tool (content rule: its
    default db is the host one however the selection arrived — see
    :func:`is_oracle_host_ghc_pkg`) or a non-sibling auto-resolution
    with no explicit flag and no ``$GHC_PKG`` (provenance rule: the
    historical direct-runner case).  Explicit selections of ordinary
    tools and standard sibling layouts stay untouched.

    The exact immutable split-oracle host tool pins by content on
    ``ghc_pkg`` itself via :func:`oracle_ghc_pkg_libdir`, whatever
    ``libdir`` was probed: on the exe-ghc jar lane ``--hc`` is the
    adapter/prefix, never the oracle's ``bin/ghc``, so
    :func:`is_oracle_host_ghc_pkg` misses it, and the installed
    route probes a NONEMPTY ``facts["libdir"]`` (the driver
    ``config.libdir``), so an empty-libdir-only content rule never
    fires there either; the explicit pixel ``--ghc-pkg`` selection
    likewise defeats the provenance rule below.  Left unwrapped,
    the tool's default db makes ``testsuite/mk/test.mk``'s
    parse-time ``"$(GHC_PKG)" field ghc-bignum exposed-modules``
    spew ``ghc-pkg: cannot find package ghc-bignum`` onto recipe
    stderr (T2182).  The pin db is then the oracle's own verified
    libdir (see :func:`ghc_pkg_pin_libdir`), never a target or
    arbitrary ``libdir``.
    """
    if not ghc_pkg:
        return False
    if oracle_ghc_pkg_libdir(ghc_pkg):
        return True
    if not libdir:
        return False
    if not (Path(libdir) / "package.conf.d").is_dir():
        return False
    if is_oracle_host_ghc_pkg(hc, ghc_pkg):
        return True
    return (explicit is None and not os.environ.get("GHC_PKG")
            and ghc_pkg != _sibling(hc, "ghc-pkg"))


def is_oracle_host_ghc_pkg(hc, ghc_pkg):
    """True when ``ghc_pkg`` is the oracle's own host package tool.

    Content-based, provenance-free: the relocatable oracle splits the
    test compiler (``<root>/bin/ghc``) from its package tool
    (``<root>/e4-host-ghc/bin/ghc-pkg``), whose default database is
    the host one, not the test compiler's.  Any selection resolving
    to exactly that path — explicit ``--ghc-pkg``, ``$GHC_PKG``, or
    auto-resolution (``scripts/pixel.sh`` always passes its validated
    auto-resolution via ``--ghc-pkg``, so provenance alone cannot
    tell an explicit choice from an automatic one) — needs the
    :func:`ghc_pkg_wrapper` pin; anything else keeps the historical
    trusted-as-is behavior.  ``""`` for standard layouts (no oracle
    host bindir) or when the paths do not match.
    """
    if not ghc_pkg:
        return False
    host_tool = _oracle_host_tool(hc, "ghc-pkg")
    if not host_tool:
        return False
    return (os.path.normpath(ghc_pkg) == os.path.normpath(host_tool))


# Inline reset run by the timeout shim before exec'ing ``timeout.py``
# (single-quoted for the ``sh`` shim; no output on either stream by
# design -- see the :func:`_timeout_shim` docstring).
_TIMEOUT_SHIM_RESET_CODE = (
    "import os,signal,sys\n"
    "try:\n"
    " s=getattr(signal,'SIGHUP',None)\n"
    " if s is not None: signal.signal(s,signal.SIG_DFL)\n"
    "except Exception: pass\n"
    "os.execv(sys.executable,[sys.executable]+sys.argv[1:])"
)


def _timeout_shim(python, timeout_py):
    """Stable cached ``sh`` shim exec'ing upstream ``timeout.py``.

    The driver ``exec``s ``config.timeout_prog`` directly with
    ``(secs, shell_command)`` args and no shell of its own, so only
    upstream's wrapper understands the protocol: GNU ``timeout`` (which
    execs argv without ``sh -c``) breaks EVERY test opaquely and is
    therefore never auto-selected.  ``timeout.py`` itself is neither
    executable nor on a ``python`` shebang everywhere, so an ``sh``
    shim bridges it.  The shim lives under the temp dir keyed by
    the hash of ``(python, timeout.py bytes)`` so re-runs and
    ``--dry-run`` output stay stable without mutating the GHC tree.

    Before exec'ing the wrapper the shim restores ``SIGHUP`` to
    ``SIG_DFL`` (best-effort, silent): the timeout child is the
    ancestor of EVERY test process tree, so an inherited-ignored
    ``SIGHUP`` (queue runners launching under ``nohup``, or any
    driver spawn that bypassed the :func:`_driver_preexec_fn` reset)
    would otherwise reach the tests no matter how the driver itself
    was spawned.  Upstream ``process009`` expects standard delivery
    (death by ``SIGHUP``, observed as ``ExitFailure (-1)``) and
    reports ``ExitSuccess`` when the ignored ``SIGHUP`` leaks through.
    The reset is silent by necessity -- both shim streams are
    captured as the test's own stdout/stderr and any extra byte would
    break byte-exact goldens -- and a no-op when the disposition is
    already standard, so the shim then behaves exactly as upstream's
    own wrapper.  See Note [Driver SIGHUP disposition under nohup].
    """
    digest = hashlib.sha256()
    digest.update(python.encode("utf-8"))
    digest.update(b"\0")
    digest.update(timeout_py.read_bytes())
    cached = (Path(tempfile.gettempdir())
              / ("jvm-ghc-runtests-timeout-" + digest.hexdigest()[:16]))
    shim = cached / "timeout"
    body = ("#!/bin/sh\nexec %s -c %s %s \"$@\"\n"
            % (shlex.quote(python),
               shlex.quote(_TIMEOUT_SHIM_RESET_CODE),
               shlex.quote(str(timeout_py))))
    if not shim.is_file() or shim.read_text() != body:
        cached.mkdir(parents=True, exist_ok=True)
        shim.write_text(body)
        try:
            shim.chmod(0o755)
        except OSError as exc:
            raise SystemExit("cannot make timeout shim executable: %s" % exc)
    return str(shim)


def resolve_timeout_prog(explicit, ghc_src, top, python):
    """Resolve the timeout wrapper (fail closed: the driver needs it).

    Explicit ``--timeout-prog``/``$TIMEOUT_PROG`` wins (trusted as-is);
    otherwise prefer the built inplace binary
    (``<top>/timeout/install-inplace/bin/timeout``), else generate the
    stable ``timeout.py`` shim.  ``PATH`` is deliberately NOT consulted:
    a GNU ``timeout`` there would exec the driver's shell strings
    without ``sh -c`` and fail every test.
    """
    cand = explicit or os.environ.get("TIMEOUT_PROG") or ""
    if cand:
        return cand
    inplace = (Path(top) / "timeout" / "install-inplace" / "bin" / "timeout")
    if inplace.is_file() and os.access(inplace, os.X_OK):
        return str(inplace)
    timeout_py = ghc_src / "testsuite" / "timeout" / "timeout.py"
    if timeout_py.is_file():
        return _timeout_shim(python, timeout_py)
    raise SystemExit("no timeout program: pass --timeout-prog, set "
                     "$TIMEOUT_PROG, or build it via `make -C %s/timeout "
                     "all` (the driver execs config.timeout_prog for "
                     "every test)" % top)


def _oracle_stage2_tool(hc, name):
    """Same-version tool from the oracle's own stage2 build outputs.

    The relocatable oracle keeps compiler-adjacent ``bin/`` minimal (just
    ``ghc``); same-version ``hp2ps``/``hpc``/``haddock`` live under
    ``<root>/stage2/build/host/*/<pkg>-*/build/``.  Prefer those over an
    unrelated ``PATH`` binary (a bootstrap-major-version ``hp2ps`` would
    skew 9.14 artifacts); ``""`` when the tree carries no such tool.
    """
    root = Path(hc).parent
    if root.name == "bin":
        root = root.parent
    stage2 = root / "stage2" / "build" / "host"
    if not stage2.is_dir():
        return ""
    for cand in sorted(
            stage2.glob("*/%s-*/build/%s/%s" % (name, name, name))):
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return ""


# Note [hptool254: oracle adjuncts derive from the ghc-pkg anchor]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# On the exe-ghc lane ``--hc`` is a staged shim outside the oracle
# root, so :func:`_oracle_stage2_tool` (which derives its root from
# ``--hc``) misses hp2ps/hpc/haddock and the driver dies at
# ``boilerplate.mk`` (``Cannot find hp2ps``) or, unisolated, falls
# back to a version-skewed ``PATH`` tool.  The one verified anchor
# left is ``--ghc-pkg``: the pinned oracle's
# ``<root>/e4-host-ghc/bin/ghc-pkg`` is a symlink naming exactly one
# stage1 triple, and the matching adjuncts are the *same root +
# same triple* files under ``cabal-store/stage2/host/<triple>/bin/``.
# :func:`_oracle_cabal_store_stage2_tool` derives only that exact
# path and rejects every skew: non-symlink or wrong-shape ghc-pkg,
# a target naming another root/triple/tool, an intermediate symlink
# escaping the root, or a symlinked/non-executable candidate.
# No globbing, no other-triple fallback, no ``PATH`` use.
_ORACLE_ADJUNCT_TOOLS = frozenset({"hp2ps", "hpc", "haddock"})
_ORACLE_STAGE1_LINK_RE = re.compile(
    r"\.\./\.\./cabal-store/stage1/host/"
    r"([A-Za-z0-9._+\-]+)/bin/ghc-pkg")


def _oracle_cabal_store_stage2_tool(ghc_pkg, name):
    """Verified same-root/same-triple oracle adjunct, or ``""``.

    ``ghc_pkg`` must be an absolute ``<root>/e4-host-ghc/bin/ghc-pkg``
    symlink whose target is exactly
    ``../../cabal-store/stage1/host/<triple>/bin/ghc-pkg``; the
    fully resolved target must stay at that exact relative path
    under the resolved root and be an executable file.  The
    candidate ``<root>/cabal-store/stage2/host/<triple>/bin/<name>``
    (``hp2ps``/``hpc``/``haddock`` only) must be a non-symlink
    executable file resolving to that exact relative path.  Any
    other shape -- wrong root, wrong triple, symlink skew,
    ambiguity (no glob to fall back on), missing or non-executable
    candidate -- returns ``""``.
    """
    if name not in _ORACLE_ADJUNCT_TOOLS or not ghc_pkg:
        return ""
    pkg = Path(ghc_pkg)
    if not pkg.is_absolute() or pkg.name != "ghc-pkg" \
            or pkg.parent.name != "bin" \
            or pkg.parent.parent.name != "e4-host-ghc" \
            or not pkg.is_symlink():
        return ""
    try:
        match = _ORACLE_STAGE1_LINK_RE.fullmatch(os.readlink(pkg))
    except OSError:
        return ""
    if match is None:
        return ""
    triple = match.group(1)
    if triple in (".", ".."):
        return ""
    root = pkg.parents[2]
    try:
        resolved_root = root.resolve()
        rel = pkg.resolve().relative_to(resolved_root)
    except (OSError, ValueError):
        return ""
    if rel.parts != ("cabal-store", "stage1", "host", triple, "bin",
                     "ghc-pkg") \
            or not pkg.is_file() or not os.access(pkg, os.X_OK):
        return ""
    cand = root / "cabal-store" / "stage2" / "host" / triple / "bin" / name
    if cand.is_symlink() or not cand.is_file() \
            or not os.access(cand, os.X_OK):
        return ""
    try:
        rel = cand.resolve().relative_to(resolved_root)
    except (OSError, ValueError):
        return ""
    if rel.parts != ("cabal-store", "stage2", "host", triple, "bin",
                     name):
        return ""
    return str(cand)


def resolve_tool(name, hc, ghc_pkg, explicit):
    """Resolve an optional driver tool; ``""`` when honestly absent.

    Precedence is explicit > compiler sibling > ghc-pkg sibling >
    oracle host bindir > oracle stage2 > oracle cabal-store stage2
    (from the ``ghc-pkg`` anchor; see Note [hptool254]) > ``PATH``
    (the sibling steps
    cover ``unlit``/``hp2ps``/``hsc2hs`` beside ``--hc``: GHC's own
    ``$topdir/../bin/unlit`` wiring means the sibling is always the
    right one when present; the version-gated pinned-Nix fallback
    lives in :func:`_pinned_nix_ghc_pkg` for ``ghc-pkg`` only, so an
    unmockable direct probe can never smuggle a skewed ``PATH`` tool
    past the ``which`` seam the refusal tests pin).  With
    ``JVM_GHC_ISOLATED_TOOLS=1`` the ``PATH`` fallback is skipped, so
    a version-skewed host binary (e.g. nix develop's GHC 9.8.4
    ``haddock``) never leaks in when the compiler under test carries
    no matching tool.
    """
    if explicit is not None:
        return explicit
    for cand in (_sibling(hc, name), _sibling(ghc_pkg, name),
                 _oracle_host_tool(hc, name),
                 _oracle_stage2_tool(hc, name),
                 _oracle_cabal_store_stage2_tool(ghc_pkg, name)):
        if cand:
            return cand
    if _isolated_tools():
        return ""
    return shutil.which(name) or ""


# Binaries under the macOS system directories run SIP-gated: the kernel
# strips ``DYLD_LIBRARY_PATH`` (and friends) from every child they
# spawn, so makefile tests driven by Apple ``/usr/bin/make`` (or any
# recipe under ``/bin/sh``) silently lose the injected loader path and
# fail ``plugins``/``ghcilink`` tests.  ``MAKE``/``SHELL`` therefore
# resolve to non-SIP Nix binaries only.
_SIP_SYSTEM_DIRS = ("/usr/bin/", "/bin/", "/sbin/", "/usr/sbin/")
_SIP_GATED_PATHS = frozenset({"/usr/bin/make", "/bin/sh"})


def _is_sip_gated(path):
    """True when ``path`` is SIP-gated for ``DYLD_*`` propagation (macOS).

    Only meaningful on ``darwin`` (elsewhere the system ``make``/``sh``
    propagate the environment honestly); there, the two Apple paths —
    and anything else under a system directory — are gated.
    """
    if sys.platform != "darwin" or not path:
        return False
    if str(path) in _SIP_GATED_PATHS:
        return True
    return str(path).startswith(_SIP_SYSTEM_DIRS)


# Nix-managed tool locations consulted after ``PATH`` (direct probes —
# never a store-wide scan).
_NIX_TOOL_DIRS = (
    str(Path.home() / ".nix-profile" / "bin"),
    "/nix/var/nix/profiles/default/bin",
    "/run/current-system/sw/bin",
)


def _which_non_sip(names):
    """First non-SIP executable for ``names`` (in order), else ``""``.

    Searches ``PATH`` in order, then the Nix profile/system dirs, so a
    Nix ``gmake``/``bash`` wins over Apple ``/usr/bin/make``/``/bin/sh``
    even when the system directories precede Nix on ``PATH``.
    """
    search = os.environ.get("PATH", "").split(os.pathsep)
    # Note [B3 upstream single-pass PATH probe]: the PATH list was
    # scanned linearly per Nix tool dir; the set mirrors the list so
    # membership probes O(1) while directory order (hence tool choice)
    # is unchanged.
    search_set = set(search)
    for extra in _NIX_TOOL_DIRS:
        if extra not in search_set:
            search_set.add(extra)
            search.append(extra)
    for name in names:
        for directory in search:
            if not directory:
                continue
            cand = os.path.join(directory, name)
            if _executable(cand) and not _is_sip_gated(cand):
                return cand
    return ""


def resolve_make():
    """Resolve ``make`` for the driver's makefile/run_command tests.

    Upstream ``testsuite/mk/test.mk`` runs the driver with ``export MAKE``
    (``# export the value of $MAKE for invocation in tests/driver/``);
    without ``$MAKE`` in the child environment every ``$MAKE -s ...``
    recipe fails with exit code 127.  Explicit ``$MAKE`` wins unless it
    is SIP-gated (fail closed on macOS: it would strip
    ``DYLD_LIBRARY_PATH`` and break ``plugins``/``ghcilink``); else the
    first non-SIP ``gmake``/``make`` on ``PATH``/Nix dirs; ``""`` when
    none exists (makefile tests then fail exactly as before — loudly,
    never silently).
    """
    env_make = os.environ.get("MAKE", "")
    if env_make:
        if _is_sip_gated(env_make):
            raise SystemExit(
                "refusing SIP-gated MAKE=%r: Apple /usr/bin/make strips "
                "DYLD_LIBRARY_PATH on macOS and breaks plugins/ghcilink; "
                "point MAKE at a Nix gmake or unset it for "
                "auto-resolution" % (env_make,))
        return env_make
    return _which_non_sip(("gmake", "make"))


def maybe_warn_make_gap(make_prog):
    """Warn (fail-open) when no MAKE resolved for makefile tests.

    Upstream ``testsuite/mk/test.mk`` runs the driver with ``export
    MAKE``; without ``$MAKE`` in the driver child environment every
    ``$MAKE -s ...`` recipe (``annth_compunits``, ``recomp*``,
    ``driver/*``, ``T23142``'s recipe, ...) fails with exit code 127
    instead of running.  Like :func:`maybe_warn_unlit_gap` this only
    warns: the run continues and the recipes fail loudly, never
    skipped or normalized away.  Returns ``True`` when the gap is
    open (nothing resolved), ``False`` otherwise.
    """
    if make_prog:
        return False
    _warn("no make resolved ($MAKE unset and no non-SIP gmake/make "
          "on PATH or the Nix dirs): every makefile test will fail "
          "with exit code 127 (export MAKE=make, or install a Nix "
          "gmake; explicit SIP-gated absolute paths stay refused)")
    return True


def resolve_shell():
    """Resolve the recipe shell for the driver's makefile tests.

    Mirrors :func:`resolve_make`: an explicit non-SIP ``$SHELL`` wins;
    a SIP-gated ``$SHELL`` (the usual macOS login shell, ambient state
    rather than a tool choice) falls through to the first non-SIP
    ``bash`` (else ``sh``) on ``PATH``/Nix dirs.  ``""`` leaves
    ``$SHELL`` unset for the child (the historical ``/bin/sh``
    default, loudly unchanged when no Nix shell exists).
    """
    env_shell = os.environ.get("SHELL", "")
    if env_shell and not _is_sip_gated(env_shell):
        return env_shell
    return _which_non_sip(("bash", "sh"))


def resolve_hsc2hs(hc, ghc_pkg, explicit):
    """Best-effort hsc2hs for PATH (``""`` when absent; GHC may use its own).

    Precedence is the explicit ``--hsc2hs`` flag, then the siblings
    beside ``--hc``/``ghc-pkg``, then ``$HSC2HS``, then the shared
    oracle/``PATH`` tail from :func:`resolve_tool`.  The sibling wins over a
    divergent ``$HSC2HS`` with a deterministic warning (same stale-env
    misrouting class as ``$GHC_PKG`` in :func:`resolve_ghc_pkg`); a
    set-but-missing ``$HSC2HS`` warns and falls back instead of
    shadowing the good sibling with a path the driver cannot exec.
    """
    if explicit:
        return explicit
    sib = _sibling(hc, "hsc2hs") or _sibling(ghc_pkg, "hsc2hs")
    env = os.environ.get("HSC2HS", "")
    if sib:
        if env and env != sib:
            _warn("ignoring $HSC2HS=%r: using the sibling %r"
                  % (env, sib))
        return sib
    if env:
        if _executable(env):
            return env
        _warn("ignoring invalid $HSC2HS=%r: missing or not executable"
              % (env,))
    # Sibling/oracle/Nix/PATH tail shared with every other optional
    # tool (sibling hits above already returned, so this only adds
    # the oracle, stage2, and PATH/Nix fallbacks).
    return resolve_tool("hsc2hs", hc, ghc_pkg, None)


def settings_unlit_path(libdir):
    """Settings-baked ``unlit`` path GHC itself will exec (or ``""``).

    Pinned GHC 9.14 reads ``("unlit command", "$topdir/../bin/unlit")``
    from its installed ``settings`` file
    (``compiler/GHC/Settings/IO.hs`` ``getToolSetting "unlit command"``,
    expanded against the libdir).  That baked default is overridable
    per invocation with ``-pgmL`` (verified: ``compiler/GHC/Driver/
    Session.hs`` ``pgmL`` flag writes ``toolSettings_pgm_L``,
    ``GHC.SysTools.Tasks.runUnlit`` execs ``pgm_L``,
    ``docs/users_guide/phases.rst`` documents ``-pgmL`` as the
    literate pre-processor switch): see :func:`unlit_pgm_flag`.
    There is no env override and no ``PATH`` fallback for GHC's own
    phase, so without ``-pgmL`` a relocatable bindist whose ``bin/``
    ships no ``unlit`` fails every ``.lhs`` test with
    ``could not execute: .../bin/unlit`` no matter what the runner
    resolves for ``PATH``-based consumers.
    """
    if not libdir:
        return ""
    return os.path.normpath(os.path.join(libdir, "..", "bin", "unlit"))


def unlit_pgm_flag(libdir, resolved_unlit, *, exe_ghc=None):
    """``-pgmL`` override closing the settings-baked ``unlit`` gap (or ``""``).

    Returns the attached-form flag (``-pgmL<path>``) when GHC's
    settings-baked ``../bin/unlit`` (see :func:`settings_unlit_path`)
    is missing AND a companion ``unlit`` was resolved (sibling, oracle
    host bindir, stage2, or ``PATH`` via :func:`resolve_tool`) AND the
    path carries no whitespace (both the driver ``-e`` channel, split
    by ``testsuite/config/ghc``, and make ``TEST_HC_OPTS`` words would
    split a spaced path).  ``""`` otherwise: no gap (nothing to do),
    no companion (fail open: :func:`maybe_warn_unlit_gap` already
    reports it), or an untransportable path (fail open with a warning
    rather than emitting a flag that splits mid-path).
    """
    # The unified compiler resolves its own pinned companion. Its
    # adapter must keep refusing arbitrary preprocessor commands.
    if exe_ghc or not libdir or not resolved_unlit:
        return ""
    if _executable(settings_unlit_path(libdir)):
        return ""
    if any(ch.isspace() for ch in resolved_unlit):
        _warn("not overriding -pgmL with whitespace-carrying unlit path "
              "%r (the baked %s stays missing: .lhs tests will fail)"
              % (resolved_unlit, settings_unlit_path(libdir)))
        return ""
    return "-pgmL" + resolved_unlit


def maybe_warn_unlit_gap(hc, libdir, resolved_unlit):
    """Warn (fail-open) when GHC's settings-baked ``unlit`` is missing.

    Returns ``True`` when the baked path is absent (the ``.lhs`` tests
    would then fail loudly in the driver -- never skipped, never
    normalized away -- unless :func:`unlit_pgm_flag` closes the gap
    with a ``-pgmL`` override in the same run); ``False`` when the
    compiler carries its own ``unlit`` or carries no libdir at all
    (jar-backend adapter runs).  A resolved ``unlit`` elsewhere is
    still exported on ``PATH`` for ``PATH``-based consumers and, via
    ``-pgmL``, now also satisfies GHC's own literate pre-processor
    phase; only when no companion resolves does the gap stay open
    (repair the compiler bindist by shipping ``../bin/unlit``
    beside ``ghc``).
    """
    baked = settings_unlit_path(libdir)
    if not baked or _executable(baked):
        return False
    if resolved_unlit:
        _warn("compiler %s has no settings-baked unlit at %s (GHC defaults "
              "to its settings file); resolved %s is on PATH for "
              "PATH-based consumers and closes GHC's own phase via "
              "-pgmL (see unlit_pgm_flag)"
              % (hc, baked, resolved_unlit))
    else:
        _warn("compiler %s has no settings-baked unlit at %s and no "
              "unlit was resolved beside --hc/--ghc-pkg or on PATH: "
              ".lhs tests will fail (ship ../bin/unlit with the compiler)"
              % (hc, baked))
    return True


def resolve_runghc(hc, ghc_pkg, explicit):
    """Best-effort runghc for makefile recipes (``""`` when absent).

    Precedence is the explicit ``--runghc`` flag, then the siblings
    beside ``--hc``/``ghc-pkg``, then ``$RUNGHC``, then the shared
    oracle/``PATH`` tail from :func:`resolve_tool`.  The sibling wins
    over a divergent ``$RUNGHC`` with a deterministic warning (same
    stale-env misrouting class as ``$HSC2HS`` in
    :func:`resolve_hsc2hs`); a set-but-missing ``$RUNGHC`` warns and
    falls back instead of shadowing the good sibling with a path the
    recipes cannot exec.  Upstream ``testsuite/mk/boilerplate.mk``
    derives ``RUNGHC`` from ``TEST_HC``'s bindir when the env is empty
    (``RUNGHC := $(BIN_ROOT)/runghc``), so an honestly-absent tool
    keeps the exact historical failure (``.../bin/runghc: No such
    file``) instead of running scripts under a version-skewed
    interpreter, and ``JVM_GHC_ISOLATED_TOOLS=1`` keeps a skewed
    ``PATH`` interpreter out exactly like every other optional tool.
    """
    if explicit:
        return explicit
    sib = _sibling(hc, "runghc") or _sibling(ghc_pkg, "runghc")
    env = os.environ.get("RUNGHC", "")
    if sib:
        if env and env != sib:
            _warn("ignoring $RUNGHC=%r: using the sibling %r"
                  % (env, sib))
        return sib
    if env:
        if _executable(env):
            return env
        _warn("ignoring invalid $RUNGHC=%r: missing or not executable"
              % (env,))
    # Sibling/oracle/stage2/PATH tail shared with every other optional
    # tool (sibling hits above already returned, so this only adds
    # the oracle, stage2, and PATH/Nix fallbacks).
    return resolve_tool("runghc", hc, ghc_pkg, None)


def discover_default_rootdirs(ghc_src):
    """Default ``--rootdir`` selection: testsuite plus library suites.

    Upstream runs the testsuite tree (``testsuite/tests``) and every
    ``libraries/*/tests`` suite carrying tests (base, ghc-compact,
    ghc-heap, ghc-internal, ghc-experimental, template-haskell, ...):
    restricting the default to ``testsuite/tests`` silently drops the
    whole ``libraries/<pkg>/...`` catalog population (base alone holds
    ~250 tests).  Returns ``testsuite/tests`` first (always, even when
    missing -- the driver then fails closed on it itself) followed by
    the sorted ``libraries/*/tests`` directories present under
    *ghc_src*.  An explicit ``--rootdir`` selection bypasses this
    entirely.
    """
    roots = [str(Path(ghc_src) / "testsuite" / "tests")]
    libs = Path(ghc_src) / "libraries"
    try:
        names = sorted(p.name for p in libs.iterdir())
    except OSError:
        return roots
    for name in names:
        tests = libs / name / "tests"
        try:
            if tests.is_dir():
                roots.append(str(tests))
        except OSError:
            continue
    return roots


def _redirect_rootdirs_into_staged(rootdir, ghc_src, src_top, staged):
    """Point ``--rootdir`` selections inside a staged-away top at the copy.

    :func:`stage_writable_top` redirects ``--top`` at a writable copy
    when the source tree is read-only, but the upstream driver creates
    each test's ``*.run`` directory under ``--rootdir`` (default
    :func:`discover_default_rootdirs`: ``testsuite/tests`` plus every
    ``libraries/*/tests`` suite): leaving the default in the store
    framework-fails EVERY test with ``PermissionError`` even though the
    top staged cleanly.  Selections inside the staged testsuite top
    (default or explicit) are rewritten to the same relative path
    under the staged copy; other in-tree selections (the
    ``libraries/*/tests`` suites, staged beside the copy by
    :func:`mirror_library_tests_into_staged`) are rewritten against
    the staged root; selections outside the tree pass through
    untouched (a missing tree still fails closed in the driver
    itself).
    """
    wanted = (list(rootdir) if rootdir
              else discover_default_rootdirs(ghc_src))
    try:
        top_real = Path(os.path.realpath(src_top))
    except (OSError, ValueError):
        return wanted
    try:
        src_real = Path(os.path.realpath(ghc_src))
    except (OSError, ValueError):
        src_real = None
    staged_root = str(Path(staged).parent)
    out = []
    for entry in wanted:
        try:
            entry_real = Path(os.path.realpath(entry))
        except (OSError, ValueError):
            out.append(entry)
            continue
        try:
            rel = entry_real.relative_to(top_real)
        except ValueError:
            pass
        else:
            out.append(os.path.normpath(os.path.join(staged, str(rel))))
            continue
        if src_real is not None:
            try:
                rel = entry_real.relative_to(src_real)
            except ValueError:
                pass
            else:
                out.append(os.path.normpath(
                    os.path.join(staged_root, str(rel))))
                continue
        out.append(entry)
    return out


# Checkout siblings the staged testsuite copy needs beside it (see
# :func:`stage_writable_top`).  The ``uniques`` linter test resolves
# them tree-root-relatively (``../../compiler``, ``../../linters``);
# a bare ``testsuite/`` copy leaves those dangling.
STAGED_CHECKOUT_SIBLINGS = ("compiler", "linters")


def _link_checkout_siblings_into_staged(ghc_src, dest_root):
    """Symlink ``compiler/``/``linters/`` beside a staged top copy.

    ``ghc_src`` is the ``--ghc-src`` checkout root, ``dest_root`` the
    fresh staging root whose ``testsuite/`` child receives the
    writable copy.  Each sibling present as a directory in
    ``ghc_src`` becomes a read-only symlink in ``dest_root``
    (pointing at the store original: never copied, never
    chmod'ed).  Siblings absent from ``--ghc-src`` (a
    testsuite-only checkout) are skipped silently; a pre-existing
    ``dest_root`` entry is never overwritten.
    """
    for name in STAGED_CHECKOUT_SIBLINGS:
        src = Path(ghc_src) / name
        if not src.is_dir():
            continue
        link = Path(dest_root) / name
        if os.path.lexists(str(link)):
            continue
        os.symlink(str(src), str(link), target_is_directory=True)


# Note [Staged-tree mtime clamping against make clock skew]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``shutil.copytree`` preserves source mtimes, so a staged copy can
# carry files newer than the run host's clock (store trees checked
# out or packed under a skewed/ahead clock, future-dated fixtures):
# GNU make then prints ``Clock skew detected`` and treats targets as
# perpetually out of date, which flips makefile tests with tight
# stdout/stderr goldens (``driver/fat-iface`` ``fat005``/``fat006``/
# ``fat006a``) from PASS to ``bad stdout``/``bad stderr``.  Clamping
# every staged mtime ``> now`` back to ``now`` restores a consistent
# past for the whole staged tree (relative order among past files is
# untouched, so ``ghc-config`` freshness checks keep working) with no
# semantic effect: only the recorded timestamps change, never file
# contents.  Symlinks are never followed or retargeted (their store
# targets keep Nix timestamps); per-path ``OSError``s warn fail-open
# so one sticky file cannot break staging.
def clamp_staged_mtimes(root):
    """Clamp future mtimes under *root* to now; return ``(clamped, errors)``.

    Skips symlinks (never followed) and warns fail-open on ``OSError``
    (a read-only ``/nix/store`` timestamp that refuses ``utime``
    keeps its mtime and the run proceeds as before).
    """
    now = time.time()
    clamped, errors = 0, 0
    for dirpath, dirnames, filenames in os.walk(root):
        for name in dirnames + filenames:
            path = os.path.join(dirpath, name)
            if os.path.islink(path):
                continue
            try:
                if os.stat(path).st_mtime > now:
                    os.utime(path, (now, now))
                    clamped += 1
            except OSError:
                errors += 1
    if errors:
        _warn("mtime clamp: %d path(s) under %s kept their timestamps "
              "(%d clamped to now)" % (errors, root, clamped))
    return clamped, errors


# Note [Staging when only the library suites are read-only]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The staging trigger used to look only at the testsuite top, but
# the upstream driver creates per-test ``*.run`` directories (plus
# make/compiler outputs) under EVERY ``--rootdir``: the default
# selection is ``testsuite/tests`` plus each ``libraries/*/tests``
# suite (see :func:`discover_default_rootdirs`).  With an explicit
# writable ``--top`` (or ``$TOP``) beside a read-only ``--ghc-src``,
# the top staged nothing while the default ``libraries/*/tests``
# suites stayed in the store, so every such test framework-failed
# with ``PermissionError`` on ``makedirs`` (Wave-1 cluster [179]:
# ``libraries/array/tests``-shaped suites; ``perf/size``-shaped
# makefile tests fail the same way through in-tree artifact
# outputs).  The trigger therefore also covers the wanted rootdirs:
# when any existing wanted rootdir under ``--ghc-src`` is
# non-writable, the whole input set stages anyway -- the writable
# top is copied too -- so every test output lands under one
# writable, disposable, hermetic root while the store originals and
# goldens are never mutated (copies gain owner-write via
# :func:`_make_staged_tree_writable`; symlinks are never followed).
# Out-of-tree ``--rootdir`` selections keep passing through
# untouched (the caller's explicit responsibility, as before), and a
# missing top still stages nothing: the driver fails closed on that
# itself.
def wanted_rootdirs_need_staging(ghc_src, wanted):
    """True when any existing wanted rootdir under *ghc_src* is read-only.

    Only entries resolving inside *ghc_src* count (see Note [Staging
    when only the library suites are read-only]); missing entries,
    files, out-of-tree selections, and an unreadable *ghc_src* never
    trigger staging -- and never raise.
    """
    try:
        src_real = Path(os.path.realpath(ghc_src))
    except (OSError, ValueError):
        return False
    for entry in wanted or []:
        try:
            entry_real = Path(os.path.realpath(entry))
        except (OSError, ValueError):
            continue
        try:
            entry_real.relative_to(src_real)
        except ValueError:
            continue
        try:
            if entry_real.is_dir() and not os.access(
                    str(entry_real), os.W_OK):
                return True
        except OSError:
            continue
    return False


def stage_writable_top(ghc_src, top, wanted=None, force=False):
    """Stage a writable temp copy of a read-only testsuite top (or None).

    When the effective ``<ghc-src>/testsuite`` top is not writable
    (e.g. ``--ghc-src`` points into a read-only ``/nix/store`` tree)
    the upstream driver would crash creating its per-test ``*.run``
    outputs under it.  Stage a writable ``copytree`` (symlinks
    preserved; owner-write restored since store modes are ``0555``)
    under a fresh ``mkdtemp`` dir and return its ``testsuite`` path;
    the caller points ``--top`` at it (and redirects relative outputs
    there when the cwd is read-only too).  ``compiler/`` and
    ``linters/`` from ``--ghc-src`` are symlinked (read-only, never
    copied) beside the staged copy so tree-root-relative tests keep
    working: the ``uniques`` linter test expects them at
    ``../../compiler``/``../../linters`` and otherwise fails with
    ``check-uniques: run from wrong directory?``.  Links are created
    only when the source directory exists (a testsuite-only checkout
    stages without them).  Returns ``None`` when the effective top is
    already writable or missing (a missing tree fails closed in the
    driver itself) -- unless *wanted* carries an existing
    non-writable rootdir under ``--ghc-src`` (see Note [Staging when
    only the library suites are read-only]), in which case the whole
    input set stages anyway.  The staged dir persists — it may hold
    redirected outputs — and :func:`main` prints its path.

    ``force=True`` stages even a writable top: jar lanes pass it so
    the staged-driver ``have_th`` gate (see Note [Jar-lane have_th
    gate (staged driver rewrite)]) always lands -- on a writable
    top nothing staged the driver, ``config.have_th=True`` stayed
    inert on the pristine ``req_th``, and genuinely passing TH
    rows resurfaced as unexpected passes. A missing tree still
    returns ``None`` (fails closed in the driver itself).
    """
    src = Path(top) if top else Path(ghc_src) / "testsuite"
    if not src.is_dir():
        return None
    # See Note [Staging when only the library suites are read-only]:
    # a writable top alone must not skip staging while a wanted
    # library suite stays read-only in the store.
    if (not force and os.access(str(src), os.W_OK)
            and not wanted_rootdirs_need_staging(ghc_src, wanted)):
        return None
    dest_root = Path(tempfile.mkdtemp(prefix="jvm-ghc-runtests-top-"))
    dest = dest_root / "testsuite"
    _link_checkout_siblings_into_staged(Path(ghc_src), dest_root)
    shutil.copytree(src, dest, symlinks=True)
    _make_staged_tree_writable(dest)
    # See Note [Staged-tree mtime clamping against make clock skew]:
    # a future-dated store copy trips ``Clock skew detected`` under
    # GNU make (``fat005``/``fat006``/``fat006a``); clamp it away.
    clamp_staged_mtimes(dest)
    return str(dest)


def _make_staged_tree_writable(dest):
    """Restore owner-write across a staged ``copytree`` (never symlinks).

    Store modes are ``0555``; without owner-write the driver cannot
    create per-test ``*.run`` outputs.  Symlinks are never chmod'ed
    (they point at the read-only store originals).  The top directory
    itself is chmod'ed first: ``os.walk`` only visits its children, so
    without this the mirrored root (e.g. ``libraries/<pkg>/tests``,
    directly holding every ``*.run`` dir) stays read-only and every
    test under it framework-fails with ``PermissionError`` on
    ``makedirs`` (stock job-1196: 178 libraries tests).
    """
    if not os.path.islink(dest):
        os.chmod(dest, os.stat(dest).st_mode | stat.S_IRWXU)
    for root, dirs, files in os.walk(dest):
        for name in dirs:
            p = os.path.join(root, name)
            if not os.path.islink(p):
                os.chmod(p, os.stat(p).st_mode | stat.S_IRWXU)
        for name in files:
            p = os.path.join(root, name)
            if not os.path.islink(p):
                mode = os.stat(p).st_mode
                if mode & 0o111:
                    mode |= 0o100
                os.chmod(p, mode | 0o200)


def mirror_library_tests_into_staged(ghc_src, staged, wanted):
    """Mirror wanted ``libraries/*/tests`` dirs beside a staged top.

    When ``--ghc-src`` is read-only, :func:`stage_writable_top` stages
    only the ``testsuite/`` top, but the default ``--rootdir``
    selection (:func:`discover_default_rootdirs`) also runs the
    ``libraries/*/tests`` suites -- leaving them in the store
    framework-fails every such test with ``PermissionError`` on its
    ``*.run`` directory.  Each *wanted* entry living under
    ``<ghc-src>/libraries`` is therefore copied (symlinks preserved)
    to the same tree-relative path beside the staged copy
    (``<staged-root>/libraries/<pkg>/tests``), made owner-writable,
    and mtime-clamped like the top itself (see Note [Staged-tree
    mtime clamping against make clock skew]).  Entries outside
    ``libraries/``, missing entries, and already-mirrored targets are
    skipped silently; a copy failure warns fail-open (the driver then
    fails closed on that rootdir itself, exactly as before).
    Returns the list of mirrored destination paths.
    """
    try:
        src_real = Path(os.path.realpath(ghc_src))
    except (OSError, ValueError):
        return []
    staged_root = Path(staged).parent
    mirrored = []
    for entry in wanted or []:
        try:
            entry_real = Path(os.path.realpath(entry))
            rel = entry_real.relative_to(src_real)
        except (OSError, ValueError):
            continue
        if not rel.parts or rel.parts[0] != "libraries":
            continue
        dest = staged_root / str(rel)
        if os.path.lexists(str(dest)):
            continue
        try:
            if not entry_real.is_dir():
                continue
            dest.parent.mkdir(parents=True, exist_ok=True)
            shutil.copytree(entry_real, dest, symlinks=True)
            _make_staged_tree_writable(dest)
            clamp_staged_mtimes(dest)
        except OSError as exc:
            _warn("library staging: cannot mirror %s -> %s: %s "
                  "(that rootdir stays in the read-only tree)"
                  % (entry_real, dest, exc))
            continue
        mirrored.append(str(dest))
    return mirrored


# Note [stock-stable-ghc Cabal path-prefix normalisation]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The ``stock-stable-ghc`` oracle is built with Cabal, not Hadrian,
# so its installed ``ghc-internal`` embeds the Cabal package-root
# source layout: ``HasCallStack`` backtraces name
# ``src/GHC/Internal/...``.  The testsuite ``.stderr``/``.stdout``
# goldens were rendered with an in-tree Hadrian compiler and name the
# tree-root layout ``libraries/ghc-internal/src/GHC/Internal/...``
# instead, so every backtrace-carrying test fails with a pure path
# diff (the job-1005 ``normal`` shape: ~25 of 46 fails) even though
# the program behaved identically.  Upstream's own Cabal-built CI
# (``nix-ci.yml``/``test.mk``) runs the same tree and absorbs the
# same layout skew, never by editing goldens per build system.
# :func:`normalize_stock_stable_ghc_expectations` therefore rewrites
# exactly that one path prefix -- and nothing else: no symbol, line,
# column, module, or package-name byte changes, and real failures
# still fail -- inside the *staged* expectation copies, strictly for
# ``--target stock-stable-ghc``.  Every other target (including
# ``stock`` 9.14.1, whose bindist matches the Hadrian layout) is a
# strict no-op, and read-only source trees are never mutated (without
# a staged copy the rewrite is skipped with a loud warning and the
# tests fail exactly as before).
STABLE_GHC_PATH_NORMALIZE_TARGET = "stock-stable-ghc"
STABLE_GHC_HADRIAN_PREFIX = b"libraries/ghc-internal/src/GHC/Internal/"
STABLE_GHC_CABAL_PREFIX = b"src/GHC/Internal/"
_STABLE_GHC_GOLDEN_SUFFIXES = (".stderr", ".stdout")


def normalize_stock_stable_ghc_expectations(staged, target):
    """Rewrite the Hadrian source prefix to the Cabal one (or no-op).

    Applies only when *target* is ``stock-stable-ghc`` (see Note
    [stock-stable-ghc Cabal path-prefix normalisation]); every other
    target returns ``(0, 0)`` untouched.  Walks the whole staging
    root (the staged ``testsuite/`` copy plus any mirrored
    ``libraries/*/tests``) and, in ``*.stderr``/``*.stdout`` regular
    files only (symlinks never followed), replaces the exact byte
    prefix ``libraries/ghc-internal/src/GHC/Internal/`` with
    ``src/GHC/Internal/``.  Returns ``(files_rewritten,
    replacements)``; per-file ``OSError``s warn fail-open (that
    file's tests then fail exactly as before).
    """
    if target != STABLE_GHC_PATH_NORMALIZE_TARGET:
        return (0, 0)
    try:
        roots = [Path(staged).parent]
    except (OSError, ValueError):
        return (0, 0)
    files_rewritten, replacements = 0, 0
    for root in roots:
        for dirpath, dirnames, filenames in os.walk(root):
            for name in filenames:
                if not name.endswith(_STABLE_GHC_GOLDEN_SUFFIXES):
                    continue
                path = os.path.join(dirpath, name)
                if os.path.islink(path):
                    continue
                try:
                    with open(path, "rb") as handle:
                        data = handle.read()
                    if STABLE_GHC_HADRIAN_PREFIX not in data:
                        continue
                    updated = data.replace(STABLE_GHC_HADRIAN_PREFIX,
                                           STABLE_GHC_CABAL_PREFIX)
                    with open(path, "wb") as handle:
                        handle.write(updated)
                except OSError as exc:
                    _warn("stable-ghc normalise: cannot rewrite %s: %s "
                          "(that test fails as before)" % (path, exc))
                    continue
                files_rewritten += 1
                replacements += data.count(STABLE_GHC_HADRIAN_PREFIX)
    return (files_rewritten, replacements)


# Note [Jar-lane have_th gate (staged driver rewrite)]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The jar frontend evaluates TH splices/annotations itself (PureTH)
# while truthfully reporting no GHCi interpreter (adapter ``--info``
# ``Have interpreter=NO``). Upstream 9.14.1 ``req_th`` funnels into
# ``req_interp``, so ``config.have_interp=False`` forces
# ``expect='fail'`` on every req_th test: genuinely passing TH tests
# surface as UNEXPECTED_PASS (473 live temurin-jar rows: ann01,
# annfail01..13, th/ dir-wide via ``setTestOpts(req_th)``) and failing
# ones are masked as expected failures. This mirrors the w255
# upstreamable patch (``patches/ghc-9.14/0001-...have_th...``) in
# miniature, applied only to the *staged* driver copy: ``req_th``
# consults ``config.have_th`` (unset -> ``config.have_interp``,
# exactly the historical behaviour, JS carve-out untouched), while
# ``req_interp``/``expect_broken`` are never touched. A driver that
# is already gated (upstream patch applied) or whose pristine anchor
# is absent is left byte-identical (warned, fail-open like the
# stock-stable-ghc normalisation above); a writable in-place tree is
# never mutated. ``build_argv`` emits ``config.have_th=True`` only
# for jar targets, where it is inert on a pristine driver.
_HAVE_TH_PRISTINE_ANCHOR = (
    "    if js_arch():\n        return normal;\n\n"
    "    req_interp(name, opts);\n")
_HAVE_TH_GATED_ANCHOR = (
    "    if js_arch():\n        return normal;\n\n"
    "    _have_th = getattr(config, 'have_th', None)\n"
    "    if _have_th is None:\n"
    "        _have_th = config.have_interp\n"
    "    if not _have_th:\n"
    "        opts.expect = 'fail'\n")


def apply_have_th_gate_to_staged_driver(staged_top):
    """Gate staged ``req_th`` on ``config.have_th`` (see Note above).

    Returns 1 when the staged ``driver/testlib.py`` was rewritten, 0
    when left byte-identical (already gated/patched, missing, or the
    pristine anchor is absent/duplicated -- warned, never guessed).
    """
    path = Path(staged_top) / "driver" / "testlib.py"
    if not path.is_file():
        _warn("have-th gate: no staged driver at %s; req_th keeps "
              "the historical have_interp classification" % path)
        return 0
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError as exc:
        _warn("have-th gate: cannot read %s: %s" % (path, exc))
        return 0
    if _HAVE_TH_GATED_ANCHOR in text or "def have_th(" in text:
        return 0
    if text.count(_HAVE_TH_PRISTINE_ANCHOR) != 1:
        _warn("have-th gate: pristine req_th anchor not found exactly "
              "once in %s; leaving the staged driver unchanged" % path)
        return 0
    if path.is_symlink():
        path.unlink()
    try:
        path.chmod(path.stat().st_mode | stat.S_IWUSR)
        path.write_text(text.replace(_HAVE_TH_PRISTINE_ANCHOR,
                                     _HAVE_TH_GATED_ANCHOR, 1),
                        encoding="utf-8")
    except OSError as exc:
        _warn("have-th gate: cannot rewrite %s: %s" % (path, exc))
        return 0
    return 1


# Note [Production test compiler identity]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream simple_build also formats {compiler} through runCmd. A
# compile-only test and a setup command can both say "-c Foo.hs".
# Dispatching on the suffix or -c therefore counts native GHC results
# as JVM conformance. Even apparently C-only argv may contain a bare
# module or response file. In exe-ghc mode every test invocation goes
# to the adapter, including refusals. The separate native tool that
# builds ghc-config below is never a compiler for tests.
#
# Note [Recipe compiler dispatch for native-shaped pre_cmds]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# On legacy lanes the ``[pre_cmd failed: 2]`` cluster (``T2615``,
# ``multipleHomeUnits_o-files``, ``process007`` via ``$MAKE`` recipes;
# ``T4198``, ``process011`` via ``{compiler}`` -- seven rows) plus
# ``size_hello_obj``'s stats ``FileNotFoundError`` shares one shape:
# the invocation is *native-shaped* (a pure ``.c``/``.o`` helper
# compile+link, or compile-only ``-c`` whose ``.o`` the stats phase
# measures), so the jar adapter refuses it by design (no C toolchain
# lane; compile-only emits ``.class``, never the ``.o`` collect_size
# opens) and make/the shell surface the adapter's exit 2 / the
# missing artifact as a framework failure.  ``$MAKE`` recipes already
# execute through the single-token recipe shim
# (:func:`test_hc_shim_for_make`); ``{compiler}`` pre_cmds and driver
# compiles format ``config.compiler`` (the multi-token adapter
# command) inside the driver's one ``runCmd`` choke point
# (``cmd.format(**config.__dict__)``).  This gate therefore rewrites
# that single anchor in the *staged* driver copy only (same
# discipline as the have_th gate above: pristine tree untouched,
# already-patched/absent anchor left byte-identical with a warning)
# to substitute the recipe dispatch shim from
# ``$JVM_GHC_TEST_COMPILER_SHIM`` when set.  The shim routes only
# the native shapes above to the lane's native companion ``ghc``
# (beside ``ghc-pkg``/``--hc``); a mixed ``.hs``+``.c`` FFI compile
# still reaches the adapter and keeps its deliberate refusal, and
# link-profile Haskell compiles are byte-identical through the
# adapter.  The driver argv channel (``--config compiler=``), the
# ``--dry-run`` bundle, and every upstream expectation stay
# byte-identical; no threshold moves (the ``size_hello_obj.o`` the
# stats phase opens is the real native object, measured as-is).
RECIPE_COMPILER_SHIM_ENV = "JVM_GHC_TEST_COMPILER_SHIM"
_RECIPE_COMPILER_PRISTINE_ANCHOR = "cmd = cmd.format(**config.__dict__)"
_RECIPE_COMPILER_GATED_ANCHOR = (
    "cmd = cmd.format(**{**config.__dict__, **("
    "{'compiler': os.environ['JVM_GHC_TEST_COMPILER_SHIM']}"
    " if os.environ.get('JVM_GHC_TEST_COMPILER_SHIM') else {})})")


def apply_recipe_compiler_gate_to_staged_driver(staged_top):
    """Route staged ``{compiler}`` formatting through the recipe shim.

    Returns 1 when the staged ``driver/testlib.py`` was rewritten, 0
    when left byte-identical (already gated, missing, or the
    pristine anchor is absent/duplicated -- warned, never guessed).
    See Note [Recipe compiler dispatch for native-shaped pre_cmds].
    """
    path = Path(staged_top) / "driver" / "testlib.py"
    if not path.is_file():
        _warn("recipe-compiler gate: no staged driver at %s; "
              "{compiler} keeps the multi-token adapter command" % path)
        return 0
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError as exc:
        _warn("recipe-compiler gate: cannot read %s: %s" % (path, exc))
        return 0
    if _RECIPE_COMPILER_GATED_ANCHOR in text:
        return 0
    if text.count(_RECIPE_COMPILER_PRISTINE_ANCHOR) != 1:
        _warn("recipe-compiler gate: pristine runCmd anchor not found "
              "exactly once in %s; leaving the staged driver unchanged"
              % path)
        return 0
    if path.is_symlink():
        path.unlink()
    try:
        path.chmod(path.stat().st_mode | stat.S_IWUSR)
        path.write_text(text.replace(_RECIPE_COMPILER_PRISTINE_ANCHOR,
                                     _RECIPE_COMPILER_GATED_ANCHOR, 1),
                        encoding="utf-8")
    except OSError as exc:
        _warn("recipe-compiler gate: cannot rewrite %s: %s" % (path, exc))
        return 0
    return 1


# Note [Checked-C .c/.h copies into .run (staged driver rewrite)]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream staging (``do_test`` in ``testlib.py``) links each fixture
# file from its (here writable staged) source directory into the
# per-test ``.run`` directory via ``link_or_copy_file(src, dst,
# force_copy)`` with ``force_copy = opts.copy_files or
# arch("wasm32")``, so by default the ``.run`` entries are symlinks
# whose targets sit outside the ``.run`` cwd.  The checked-C adapter
# correctly rejects such outward symlinks, so an approved ``.c``
# companion (and the ``.h`` its ``.hs`` declaration includes, staged
# by upstream's prefix collection) can never reach the compiler.
# On the validated exe-ghc JAR route with ``GHC_JVM_TEST_C_INDEX``
# set (:func:`checked_c_copy_gate_applies`), this gate rewrites that
# single ``force_copy`` anchor in the *staged* driver copy only (same
# discipline as the gates above: already-gated/absent/duplicated
# anchor leaves the staged driver byte-identical, warned -- anchor
# drift fails closed to the historical symlink behaviour, which the
# adapter then refuses rather than silently accepting) to also force
# copies for plain ``.c``/``.h`` regular input files.  Upstream
# ``opts.copy_files`` and the ``wasm32`` arm are retained verbatim as
# the leading terms, the index env is rechecked at staging time in
# the driver, and every other source keeps the default symlink
# behaviour; no fixture name is special-cased.
TEST_C_INDEX_ENV = "GHC_JVM_TEST_C_INDEX"
_CHECKED_C_COPY_PRISTINE_ANCHOR = (
    '        force_copy = opts.copy_files or arch("wasm32")\n')
_CHECKED_C_COPY_GATED_ANCHOR = (
    '        force_copy = opts.copy_files or arch("wasm32") or '
    '(bool(os.environ.get("GHC_JVM_TEST_C_INDEX")) and src.is_file() '
    'and os.path.splitext(str(extra_file))[1] in (".c", ".h"))\n')


def checked_c_copy_gate_applies(exe_ghc_value, env=None) -> bool:
    """True only on the validated exe-ghc JAR route with a C index set.

    ``exe_ghc_value`` is the non-empty validated route word from
    :func:`validate_exe_ghc_route` (``""``/``None`` on every other
    lane, including legacy jar lanes); the index env must carry a
    non-blank word.  Any other shape keeps upstream staging untouched.
    """
    env = os.environ if env is None else env
    raw = env.get(TEST_C_INDEX_ENV, "")
    return bool(exe_ghc_value and isinstance(raw, str) and raw.strip())


def apply_checked_c_copy_gate_to_staged_driver(staged_top):
    """Force-copy ``.c``/``.h`` inputs in the staged driver (see Note).

    Returns 1 when the staged ``driver/testlib.py`` was rewritten, 0
    when left byte-identical (already gated, missing, or the pristine
    anchor is absent/duplicated -- warned, never guessed).
    """
    path = Path(staged_top) / "driver" / "testlib.py"
    if not path.is_file():
        _warn("checked-c-copy gate: no staged driver at %s; .c/.h "
              "inputs keep the historical symlink staging" % path)
        return 0
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError as exc:
        _warn("checked-c-copy gate: cannot read %s: %s" % (path, exc))
        return 0
    if _CHECKED_C_COPY_GATED_ANCHOR in text:
        return 0
    if text.count(_CHECKED_C_COPY_PRISTINE_ANCHOR) != 1:
        _warn("checked-c-copy gate: pristine force_copy anchor not "
              "found exactly once in %s; leaving the staged driver "
              "unchanged (fail closed)" % path)
        return 0
    if path.is_symlink():
        path.unlink()
    try:
        path.chmod(path.stat().st_mode | stat.S_IWUSR)
        path.write_text(text.replace(_CHECKED_C_COPY_PRISTINE_ANCHOR,
                                     _CHECKED_C_COPY_GATED_ANCHOR, 1),
                        encoding="utf-8")
    except OSError as exc:
        _warn("checked-c-copy gate: cannot rewrite %s: %s" % (path, exc))
        return 0
    return 1


# Note [Sandbox-copy gate for directory inputs (staged driver rewrite)]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream staging (``do_test`` in ``testlib.py``) handles a
# directory ``extra_files`` entry by ``mkdir`` in the per-test
# ``.run`` directory plus ``testutil.lndir``, which by default
# *symlinks* every nested regular input to the staged source tree
# outside ``.run``.  A unit file naming that tree with
# ``-working-dir=<dir>`` makes the unified compiler resolve its
# module root under the working directory and refuse it: the real
# path escapes the invocation directory (symlink escape through
# -working-dir).  Versus the pinned ``lndir``: its
# ``src.is_file()`` follows symlinks, so propagating ``force_copy``
# into it (the previous approach, with a ``testutil.py`` rewrite)
# would *copy* a nested symlink's outside target into ``.run``,
# and its ``else`` branch recurses into symlinked directories.
# This gate instead makes the one narrow staged replacement at
# the ``do_test`` call site -- ``lndir(src, dst, force_copy)``
# becomes a root-symlink rejection plus
# ``shutil.copytree(..., symlinks=True, copy_function=shutil.copy2,
# dirs_exist_ok=True)`` for a true directory: regular files are
# copied with times/mode preserved (``copy2``), nested symlinks
# are recreated verbatim and never followed or copied through
# (a symlinked directory, cycle included, is a link, not a
# recursion), and a symlinked directory root is rejected via
# ``framework_fail`` before ``copytree`` could follow it (the
# empty ``dst`` upstream just made is left in place).  No rewrite
# of ``testutil.py``; top-level files keep upstream symlink
# staging; the checked-C ``force_copy`` anchor is an independent
# rewrite and composes in either order.  Structural only: no test
# name is consulted.  Anchor drift fails closed (staged driver
# left byte-identical, warned), leaving the adapter's refusal.
_SANDBOX_COPY_PRISTINE_CALL = '            lndir(src, dst, force_copy)\n'
_SANDBOX_COPY_GATED_CALL = (
    '            if src.is_symlink():\n'
    '                framework_fail(name, way,\n'
    '                               "sandbox-copy gate: refusing symlinked '
    'directory extra_file: " + extra_file)\n'
    '            else:\n'
    '                shutil.copytree(str(src), str(dst), symlinks=True,\n'
    '                                copy_function=shutil.copy2, '
    'dirs_exist_ok=True)\n'
    # copytree also copies read-only Nix directory modes. Upstream
    # mkdir supplies writable output directories. Never follow links.
    '                for staged_dir, _, _ in os.walk(dst, followlinks=False):\n'
    '                    os.chmod(staged_dir, 0o700)\n')


def _rewrite_staged_text(path, pairs, label):
    """Replace exactly one anchor pair in a staged file, or warn/0."""
    if not path.is_file():
        _warn("%s: no staged file at %s; leaving it unchanged" % (label, path))
        return 0
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError as exc:
        _warn("%s: cannot read %s: %s" % (label, path, exc))
        return 0
    for pristine, gated in pairs:
        if gated in text:
            return 0
        if text.count(pristine) == 1:
            if path.is_symlink():
                path.unlink()
            try:
                path.chmod(path.stat().st_mode | stat.S_IWUSR)
                path.write_text(text.replace(pristine, gated, 1), encoding="utf-8")
            except OSError as exc:
                _warn("%s: cannot rewrite %s: %s" % (label, path, exc))
                return 0
            return 1
    _warn("%s: pristine anchor not found exactly once in %s; leaving "
          "it unchanged (fail closed)" % (label, path))
    return 0


def apply_sandbox_copy_gate_to_staged_driver(staged_top):
    """Copy directory ``extra_files`` trees in the staged driver.

    Returns 1 when the staged ``driver/testlib.py`` was rewritten
    (the single ``lndir`` call site; ``testutil.py`` untouched),
    0 when already gated or left byte-identical (warned).
    """
    return _rewrite_staged_text(
        Path(staged_top) / "driver" / "testlib.py",
        ((_SANDBOX_COPY_PRISTINE_CALL, _SANDBOX_COPY_GATED_CALL),),
        "sandbox-copy gate")


# Note [w299 dynamic checked-C companion provisioning]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The pinned Nix companion index (``nix/pixel-c-companions.nix``,
# consumed via ``GHC_JVM_TEST_C_INDEX``) carries only the fixtures
# hand-provisioned there (``T23034``/``T22012``), so every other real
# upstream FFI companion (``ffi002``-class ``*_c.c`` helpers,
# ``PrimFFIInt*``, ``cloneMyStack``'s ``cloneStackLib.c``, ...) died
# in the adapter with ``checked-C supplied .c is not a
# manifest-declared companion`` -- the copy gate above faithfully
# staged the .c/.h into ``.run``, but no manifest ever declared them.
# This runner-side provisioner closes that registration gap without
# touching the adapter, the pinned index derivation, or
# ``testsuite/``: on the validated exe-ghc JAR route it scans the
# effective (staged) testsuite ``tests/`` tree for plain ``.c``
# companions, compiles each schema-fitting candidate with the
# resolved host C compiler (``TEST_CC``) into a per-run shared image,
# derives its single binding signature from the C prototype, merges
# any already-pinned libraries (images copied hash-verified), emits
# the canonical compact manifest, and installs the whole directory
# as a root-owned read-only Nix store path named
# ``ghc-jvm-pixel-c-companions`` via ``nix store add`` -- exactly the
# store shape ``checked_c_companion.load_index`` demands (the daemon
# owns the result; the runner never forges store metadata).  The
# resulting manifest path replaces ``GHC_JVM_TEST_C_INDEX`` in this
# process env, so the copy gate above fires and the driver child
# inherits the dynamic index.
#
# Fail-closed classification (a candidate is silently excluded, the
# adapter keeps its refusal for its test -- never a false PASS):
# exactly one exported user symbol (``main``-driver C files such as
# ``ffi002_c.c`` export ``main`` plus helpers and refuse), a
# ``void``-returning prototype whose 0..8 parameters all map to the
# signed integral schema (``char``/``short``/``int``/``long`` only;
# pointers, unsigned, floats and non-void returns refuse), plain
# ``.c``/locally-included ``.h`` basenames only (path includes,
# missing headers, ``.cmm``, duplicate basenames with differing
# content, symlinked sources and compile failures all refuse), and
# a basename already declared by the pinned index (pinned wins).
# Any provisioning failure (no ``nix``, no ``cc``, unavailable
# ``nm``, store-add error, self-validation against the real
# ``checked_c_companion.load_index``) warns and leaves the
# historical pinned index untouched (fail-open to the old lane,
# never to acceptance).
_CHECKED_C_PROVISION_ENV = "GHC_JVM_TEST_C_PROVISION"
_CHECKED_C_STORE_DIR_RE = re.compile(
    r"/nix/store/[0-9a-z]{32}-ghc-jvm-pixel-c-companions")
_CHECKED_C_PLAIN_RE = re.compile(r"[A-Za-z0-9_][A-Za-z0-9_.-]*")
_CHECKED_C_INCLUDE_RE = re.compile(r'#\s*include\s*"([^"]+)"')
_CHECKED_C_C_TYPES = {
    "char": "int8", "signed char": "int8",
    "short": "int16", "short int": "int16",
    "signed short": "int16", "signed short int": "int16",
    "int": "int32", "signed int": "int32", "signed": "int32",
    "long": "int64", "long int": "int64",
    "signed long": "int64", "signed long int": "int64",
}
_CHECKED_C_RUNTIME_SYMBOLS = frozenset({
    "__bss_start", "_edata", "_end", "__data_start", "__dso_handle",
    "__cxa_finalize", "__cxa_atexit", "_init", "_fini",
    "_GLOBAL_OFFSET_TABLE_", "__init_array_start", "__init_array_end",
    "__fini_array_start", "__fini_array_end", "__preinit_array_start",
    "__preinit_array_end",
})
_CHECKED_C_PROVISION_CACHE = {}


def checked_c_signature_for_c_source(text, symbol):
    """Schema signature for ``void symbol(...)`` in C text, or ``None``.

    Only a single-line prototype/definition whose return type is
    exactly ``void`` and whose parameters are each one plain signed
    integral type spelling qualifies (see the w299 note above);
    the sole zero-parameter spelling is ``void->void``.  The one
    value-result derivation is the exact nullary shape: a plain
    signed 64-bit return spelling (``long`` family, ``long long``
    family, ``HsInt64`` or ``int64_t``) over ``(void)``/``()``
    derives ``void->int64``; any parameter refuses there.
    """
    if not isinstance(text, str) or not symbol:
        return None
    pat = re.compile(
        r"(?m)^[ \t]*(?:extern[ \t]+)?(void)[ \t]+"
        + re.escape(symbol) + r"[ \t]*\(([^)]*)\)[ \t]*(?:;|\{)")
    match = pat.search(text)
    if match is None:
        ret64 = re.compile(
            r"(?m)^[ \t]*(?:extern[ \t]+)?"
            r"(signed long long int|signed long long|long long int|"
            r"long long|signed long int|signed long|long int|long|"
            r"HsInt64|int64_t)[ \t]+"
            + re.escape(symbol) + r"[ \t]*\(([^)]*)\)[ \t]*(?:;|\{)")
        match64 = ret64.search(text)
        if match64 is not None \
                and match64.group(2).strip() in ("", "void"):
            return "void->int64"
        return None
    params = match.group(2).strip()
    if params in ("", "void"):
        return "void->void"
    parts = [re.sub(r"\s+", " ", p.strip()) for p in params.split(",")]
    if not 1 <= len(parts) <= 8:
        return None
    # Strip a trailing parameter name (``int a`` -> ``int``); any
    # pointer/array declarator refuses outright (``int *``, ``int a[]``).
    cleaned = []
    for part in parts:
        if any(c in part for c in "*[]"):
            return None
        words = part.split(" ")
        if len(words) > 1 and words[-2] in _CHECKED_C_C_TYPES \
                and words[-1] not in _CHECKED_C_C_TYPES \
                and words[-1] != "unsigned":
            words = words[:-1]
        cleaned.append(" ".join(words))
    mapped = [_CHECKED_C_C_TYPES.get(p) for p in cleaned]
    if any(m is None for m in mapped):
        return None
    return ",".join(mapped) + "->void"


def checked_c_exported_symbols(image, nm_prog="nm"):
    """User symbols exported by a compiled shared image, or ``None``.

    ``None`` (fail closed) when ``nm`` is unavailable/fails or any
    defined global symbol is not a plain C identifier after the
    Mach-O leading-underscore strip; compiler-runtime symbols are
    filtered.  ``main`` is returned like any other symbol so C-main
    drivers classify by count, never by name special-casing.
    """
    try:
        proc = subprocess.run(
            [nm_prog, "-g", "--defined-only", str(image)],
            capture_output=True, text=True, timeout=30, check=False)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        # BSD/macOS nm without GNU long options: retry plain -g.
        try:
            proc = subprocess.run(
                [nm_prog, "-g", str(image)], capture_output=True,
                text=True, timeout=30, check=False)
        except (OSError, subprocess.TimeoutExpired):
            return None
        if proc.returncode != 0:
            return None
    darwin = platform.system() == "Darwin"
    symbols = []
    for line in proc.stdout.splitlines():
        toks = line.split()
        if len(toks) < 3 or toks[-2] not in ("T", "t", "D", "d", "B", "b",
                                             "S", "s", "W", "w"):
            continue
        name = toks[-1]
        if darwin and name.startswith("_"):
            name = name[1:]
        if name in _CHECKED_C_RUNTIME_SYMBOLS:
            continue
        if _SYMBOL_OK_RE.fullmatch(name) is None:
            return None
        if name not in symbols:
            symbols.append(name)
    return symbols


_SYMBOL_OK_RE = re.compile(r"[A-Za-z_][A-Za-z0-9_]*")


def _checked_c_local_headers(src):
    """Plain local ``.h`` basenames included by ``src``, or ``None``."""
    try:
        text = src.read_text(encoding="utf-8", errors="strict")
    except (OSError, UnicodeDecodeError):
        return None
    headers, seen = [], set()
    for name in _CHECKED_C_INCLUDE_RE.findall(text):
        if ("/" in name or "\\" in name or not name.endswith(".h")
                or _CHECKED_C_PLAIN_RE.fullmatch(name) is None):
            return None
        if name in seen:
            continue
        seen.add(name)
        if not (src.parent / name).is_file():
            return None
        headers.append(name)
    return headers


def checked_c_candidate_row(src, cc, workdir):
    """One manifest row for a schema-fitting ``.c`` companion, or None.

    Compiles ``src`` with host ``cc`` into ``workdir`` (argv form,
    bounded, cwd = the source directory for its local includes) and
    classifies strictly per the w299 note: plain basenames, exactly
    one exported user symbol, derivable signature, bounded sources.
    """
    src = Path(src)
    if (src.suffix != ".c" or src.is_symlink() or not src.is_file()
            or _CHECKED_C_PLAIN_RE.fullmatch(src.name) is None
            or src.stat().st_size > 16777216):
        return None
    headers = _checked_c_local_headers(src)
    if headers is None:
        return None
    try:
        text = src.read_text(encoding="utf-8", errors="strict")
    except (OSError, UnicodeDecodeError):
        return None
    ext = ".dylib" if platform.system() == "Darwin" else ".so"
    image_name = src.name[:-2] + ext
    if _CHECKED_C_PLAIN_RE.fullmatch(image_name) is None:
        return None
    image = Path(workdir) / image_name
    try:
        proc = subprocess.run(
            [str(cc), "-shared", "-fPIC", "-I", str(src.parent),
             src.name, "-o", str(image)],
            cwd=str(src.parent), capture_output=True, text=True,
            timeout=60, check=False)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0 or not image.is_file():
        return None
    symbols = checked_c_exported_symbols(image)
    if symbols is None or len(symbols) != 1 or symbols[0] == "main":
        return None
    signature = checked_c_signature_for_c_source(text, symbols[0])
    if signature is None:
        # The declaring prototype may live in a local header.
        for name in headers:
            try:
                htext = (src.parent / name).read_text(
                    encoding="utf-8", errors="strict")
            except (OSError, UnicodeDecodeError):
                continue
            signature = checked_c_signature_for_c_source(htext, symbols[0])
            if signature is not None:
                break
    if signature is None:
        return None
    sources = {src.name: hashlib.sha256(src.read_bytes()).hexdigest()}
    for name in headers:
        hdr = src.parent / name
        if hdr.stat().st_size > 16777216:
            return None
        sources[name] = hashlib.sha256(hdr.read_bytes()).hexdigest()
    return {"sources": sources, "image": image_name,
            "sha256": hashlib.sha256(image.read_bytes()).hexdigest(),
            "symbols": {symbols[0]: signature}}


def _checked_c_companion_module():
    """Sibling ``checked_c_companion`` module loaded by path, or None."""
    try:
        import importlib.util as _ilu
        _spec = _ilu.spec_from_file_location(
            "_g37_checked_c_companion", HERE / "checked_c_companion.py")
        _mod = _ilu.module_from_spec(_spec)
        _spec.loader.exec_module(_mod)
        return _mod
    except Exception:
        return None


def provision_checked_c_index(tests_root, cc, nix_prog="nix", env=None):
    """Build + store-install a dynamic companion index, or ``""``.

    See the w299 note above.  ``tests_root`` is the effective
    testsuite ``tests/`` directory; only regular plain ``.c`` files
    below it are candidates.  Fail-open: every failure warns and
    returns ``""`` so the caller keeps the pinned index.
    """
    env = os.environ if env is None else env
    root = Path(tests_root or "")
    nix_prog = shutil.which(nix_prog) or ""
    if not cc or not root.is_dir() or not nix_prog:
        return ""
    companion = _checked_c_companion_module()
    if companion is None:
        _warn("checked-C provisioning: sibling checked_c_companion "
              "unloadable; keeping the pinned index")
        return ""
    pinned_rows, pinned_images = [], {}
    pinned_index = env.get(TEST_C_INDEX_ENV, "")
    if pinned_index:
        try:
            pinned_rows = companion.load_index(pinned_index)
            pinned_dir = Path(pinned_index).parent
            for row in pinned_rows:
                data = (pinned_dir / row["image"]).read_bytes()
                if hashlib.sha256(data).hexdigest() != row["sha256"]:
                    raise companion.CheckedCError("pinned image hash drift")
                pinned_images[row["image"]] = data
        except Exception as exc:
            _warn("checked-C provisioning: pinned index %r unreadable "
                  "(%s); keeping the supplied index for adapter refusal, "
                  "no dynamic provisioning" % (pinned_index, exc))
            return ""
    pinned_basenames = {n for r in pinned_rows for n in r["sources"]
                        if n.endswith(".c")}
    seen = {}
    by_name = {}
    for path in sorted(root.rglob("*.c")):
        if path.is_symlink() or not path.is_file():
            continue
        by_name.setdefault(path.name, []).append(path)
        if path.name in pinned_basenames:
            continue
        digest = hashlib.sha256(path.read_bytes()).hexdigest()
        if path.name in seen and seen[path.name] != digest:
            seen[path.name] = None  # ambiguous basename: fail closed
        else:
            seen[path.name] = digest
    candidates = []
    with tempfile.TemporaryDirectory(prefix="jvm-ghc-c-provision-") as tmp:
        work = Path(tmp)
        for name, digest in sorted(seen.items()):
            if digest is None:
                continue
            srcs = [p for p in by_name.get(name, [])
                    if hashlib.sha256(p.read_bytes()).hexdigest() == digest]
            if len(srcs) != 1:
                continue
            row = checked_c_candidate_row(srcs[0], cc, work)
            if row is not None:
                candidates.append(row)
        if not candidates and not pinned_rows:
            return ""
        store_src = work / "ghc-jvm-pixel-c-companions"
        store_src.mkdir()
        for row in pinned_rows:
            (store_src / row["image"]).write_bytes(pinned_images[row["image"]])
        for row in candidates:
            (store_src / row["image"]).write_bytes(
                (work / row["image"]).read_bytes())
        rows = sorted(pinned_rows + candidates,
                      key=lambda r: sorted(r["sources"])[0])
        manifest = json.dumps({"version": 1, "libraries": rows},
                              sort_keys=True, separators=(",", ":"),
                              ensure_ascii=True).encode("utf-8")
        (store_src / "manifest.json").write_bytes(manifest)
        child_env = dict(os.environ)
        child_env.update(env)
        tmpdir = child_env.get("TMPDIR", "")
        if not tmpdir or "/nix/store/" in tmpdir:
            child_env["TMPDIR"] = "/tmp" if Path("/tmp").is_dir() \
                else tempfile.gettempdir()
        try:
            proc = subprocess.run(
                [nix_prog, "store", "add", str(store_src)],
                capture_output=True, text=True, timeout=180,
                env=child_env, check=False)
        except (OSError, subprocess.TimeoutExpired) as exc:
            _warn("checked-C provisioning: nix store add failed (%s); "
                  "keeping the pinned index" % (exc,))
            return ""
        installed = proc.stdout.strip()
        if proc.returncode != 0 or _CHECKED_C_STORE_DIR_RE.fullmatch(
                installed) is None:
            _warn("checked-C provisioning: nix store add refused (%s); "
                  "keeping the pinned index"
                  % (proc.stderr.strip()[-300:] or proc.returncode,))
            return ""
        index_path = installed + "/manifest.json"
        try:
            companion.load_index(index_path)
        except Exception as exc:
            _warn("checked-C provisioning: dynamic index self-validation "
                  "failed (%s); keeping the pinned index" % (exc,))
            return ""
        print("checked-c-provision: %d dynamic + %d pinned companion(s) "
              "-> %s" % (len(candidates), len(pinned_rows), index_path))
        return index_path


def maybe_provision_checked_c_index(tests_root, exe_ghc_value, env=None):
    """Provision the dynamic index once; pin it into ``env`` on success.

    Only on the validated exe-ghc route (the checked-C lane's sole
    consumer) and never when ``GHC_JVM_TEST_C_PROVISION`` is
    ``0``/``false`` (explicit opt-out keeps the pinned index).
    Returns the provisioned index path or ``""``.
    """
    env = os.environ if env is None else env
    if not exe_ghc_value:
        return ""
    opt_out = str(env.get(_CHECKED_C_PROVISION_ENV, "")).strip().lower()
    if opt_out in ("0", "false", "no"):
        return ""
    key = (str(tests_root or ""),)
    if key in _CHECKED_C_PROVISION_CACHE:
        return _CHECKED_C_PROVISION_CACHE[key]
    cc = resolve_test_cc(None)
    if not cc:
        _warn("checked-C provisioning: no C compiler (TEST_CC/$CC/cc "
              "unresolved); keeping the pinned index")
        _CHECKED_C_PROVISION_CACHE[key] = ""
        return ""
    installed = provision_checked_c_index(tests_root, cc, env=env)
    _CHECKED_C_PROVISION_CACHE[key] = installed
    if installed:
        env[TEST_C_INDEX_ENV] = installed
    return installed


# Note [w299 multimod main-is (staged gate)]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Two exe-lane multimod shapes lose stock semantics in the production
# translation (``unified_testsuite_argv.production_argv``): an explicit
# ``--make`` with no ``-o``/``-main-is`` synthesizes ``-c`` (compile-only,
# no link node), so ``multimod_compile`` rows whose top module is the
# executable root (unnamed module or ``module Main``, both defining
# ``main``: the ``DefaultImport*`` family) report module-count totals
# (``[1 of 3]``) where stock goldens count the link step (``[1 of 4]``),
# and the adapter's link-step alignment never fires on the translated
# (``-c``-bearing) argv.  This staged-driver gate (exe-ghc route
# only, same fail-closed anchor discipline as the gates above;
# pristine tree untouched) restores the stock shape:
# ``multimod_compile{,_fail}`` appends ``-main-is Main`` exactly when
# the top source is unnamed/``module Main`` and defines ``main`` (any
# ``-c``/``-o``/``-fno-code``/``-no-hs-main``/``-main-is`` token in the
# per-test opts, a named non-Main module, or a missing ``main`` leaves
# the opts byte-identical), selecting the production link lane whose
# totals count the link step.
#
# Extras trust propagation is retired and must not be reintroduced:
# upstream ``-trust``/``-distrust`` flags (top_mod-embedded and common
# opts alike, ImpSafe03/Check01/Check04 shapes) reach the main compile
# byte-identical.  Appending extras tokens after them would, under
# last-token-wins, silently re-trust a distrusted package.
_MULTIMOD_MAIN_IS_PRISTINE = (
    "async def multimod_compile( name, way, top_mod, extra_hc_opts ):\n"
    "    return await do_compile( name, way, False, top_mod, [], [], extra_hc_opts )\n")
_MULTIMOD_MAIN_IS_GATED = (
    "async def multimod_compile( name, way, top_mod, extra_hc_opts ):\n"
    "    return await do_compile( name, way, False, top_mod, [], [], _w299_multimod_main_is_opts(name, top_mod, extra_hc_opts) )\n")
_MULTIMOD_MAIN_IS_FAIL_PRISTINE = (
    "async def multimod_compile_fail( name, way, top_mod, extra_hc_opts ):\n"
    "    return await do_compile( name, way, True, top_mod, [], [], extra_hc_opts )\n")
_MULTIMOD_MAIN_IS_FAIL_GATED = (
    "async def multimod_compile_fail( name, way, top_mod, extra_hc_opts ):\n"
    "    return await do_compile( name, way, True, top_mod, [], [], _w299_multimod_main_is_opts(name, top_mod, extra_hc_opts) )\n")
_MULTIMOD_MAIN_IS_HELPER = '''

def _w299_multimod_main_is_opts(name, top_mod, extra_hc_opts):
    """Append ``-main-is Main`` for unnamed/Main multimod tops (w299)."""
    try:
        toks = str(extra_hc_opts or '').split()
        bad = ('-c', '-o', '-fno-code', '-no-hs-main', '-main-is')
        if any(t in bad or t.startswith('-main-is=') or t.startswith('--main-is')
               for t in toks):
            return extra_hc_opts
        src = None
        for suf in ('.hs', '.lhs'):
            cand = in_testdir(name, str(top_mod) + suf)
            if cand.is_file():
                src = cand
                break
        if src is None:
            return extra_hc_opts
        text = src.read_text(encoding='utf-8', errors='replace')[:262144]
        mods = re.findall(r'(?m)^module[ \\t]+([A-Za-z][A-Za-z0-9_.]*)', text)
        if mods and mods[0] != 'Main':
            return extra_hc_opts
        if not re.search(r'(?m)^main[ \\t]*(::|=)', text):
            return extra_hc_opts
        return (str(extra_hc_opts) + ' -main-is Main').strip()
    except Exception:
        return extra_hc_opts

'''
# Note [w299 pre_cmd setup marker (staged gate + recipe shim)]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``pre_cmd`` setup compiles (``ffi023_setup``: ``$(TEST_HC) -c
# ffi023.hs`` to generate the C stub header before the real compile)
# are not evidence compiles, but on the exe-ghc route the recipe shim
# keeps every Haskell ``-c`` on the adapter (production identity), so
# setup steps that only a native ``-c`` can perform (stub generation)
# die as ``[pre_cmd failed: 2]``.  This gate marks the staged driver's
# single ``pre_cmd`` execution with ``JVM_GHC_PRE_CMD_SETUP=1``, and the
# recipe shim (see :func:`test_hc_shim_for_make`) dispatches Haskell
# ``-c`` to the native companion only under that marker on the exe
# route and only for an explicit C dependency (exactly one ``.hs``
# plus a cwd companion C including its ``<module>_stub.h``; the
# marker alone never suffices): driver compiles and ``makefile_test``
# recipes (the evidence
# lanes, e.g. ``size_hello_obj``) keep production identity
# byte-identical, while pre_cmd setup compiles run natively and the
# test's own compile still reaches the adapter for its honest verdict.
# The marker must be child-only: pinned upstream ``testlib.runCmd``
# launches every child with ``env=ghc_env``, a copy of ``os.environ``
# frozen at driver import (``testglobals.ghc_env``), so setting the
# driver process env across the ``await`` never reaches the
# ``pre_cmd`` child (``ffi023_setup`` kept dying ``[pre_cmd failed:
# 2]``) -- and if it did, the process-global would bleed into every
# concurrent test's compiles for the duration of the await.  The gate
# therefore prepends a scoped shell ``export`` to the staged command
# string after the ``cd``: it applies only inside that one child
# shell (and its descendants, e.g. make recipes re-entering the shim),
# preserves the ``runCmd`` timeout/status/shell semantics verbatim,
# and leaves the driver env untouched, so concurrent lanes cannot
# observe each other's marker.
PRE_CMD_SETUP_ENV = "JVM_GHC_PRE_CMD_SETUP"
_PRE_CMD_PRISTINE = (
    "        exit_code = await runCmd('cd \"{0}\" && {1}'.format(opts.testdir, override_options(opts.pre_cmd)),\n"
    "                           stdout = stdout_path,\n"
    "                           stderr = stderr_path,\n"
    "                           print_output = config.verbose >= 3,\n"
    "                           timeout_multiplier = opts.pre_cmd_timeout_multiplier\n"
    "                           )\n")
_PRE_CMD_GATED = (
    "        exit_code = await runCmd('cd \"{0}\" && export JVM_GHC_PRE_CMD_SETUP=1 && {1}'.format(opts.testdir, override_options(opts.pre_cmd)),\n"
    "                           stdout = stdout_path,\n"
    "                           stderr = stderr_path,\n"
    "                           print_output = config.verbose >= 3,\n"
    "                           timeout_multiplier = opts.pre_cmd_timeout_multiplier\n"
    "                           )\n")


def _apply_staged_text_gate(staged_top, pairs, helper_anchor, helper, label):
    """One fail-closed staged-driver text gate (see w299 notes above)."""
    path = Path(staged_top) / "driver" / "testlib.py"
    if not path.is_file():
        _warn("%s: no staged driver at %s; leaving it unchanged" % (label, path))
        return 0
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError as exc:
        _warn("%s: cannot read %s: %s" % (label, path, exc))
        return 0
    if helper_anchor and helper_anchor in text:
        return 0
    for pristine, _gated in pairs:
        if text.count(pristine) != 1:
            _warn("%s: pristine anchor not found exactly once in %s; "
                  "leaving the staged driver unchanged (fail closed)"
                  % (label, path))
            return 0
    if path.is_symlink():
        path.unlink()
    try:
        path.chmod(path.stat().st_mode | stat.S_IWUSR)
        for pristine, gated in pairs:
            text = text.replace(pristine, gated, 1)
        if helper:
            anchor, insertion = helper
            if text.count(anchor) != 1:
                _warn("%s: helper anchor not found exactly once in %s; "
                      "not writing" % (label, path))
                return 0
            text = text.replace(anchor, insertion + anchor, 1)
        path.write_text(text, encoding="utf-8")
    except OSError as exc:
        _warn("%s: cannot rewrite %s: %s" % (label, path, exc))
        return 0
    return 1


def apply_multimod_main_is_gate_to_staged_driver(staged_top):
    """Append ``-main-is Main`` for unnamed/Main multimod tops (see Note)."""
    return _apply_staged_text_gate(
        staged_top,
        ((_MULTIMOD_MAIN_IS_PRISTINE, _MULTIMOD_MAIN_IS_GATED),
         (_MULTIMOD_MAIN_IS_FAIL_PRISTINE, _MULTIMOD_MAIN_IS_FAIL_GATED)),
        "def _w299_multimod_main_is_opts(",
        ("async def multimod_compile( name, way, top_mod, extra_hc_opts ):\n",
         _MULTIMOD_MAIN_IS_HELPER.lstrip("\n") + "\n"),
        "multimod-main-is gate")


def apply_pre_cmd_setup_gate_to_staged_driver(staged_top):
    """Mark staged ``pre_cmd`` execution as setup for the recipe shim."""
    return _apply_staged_text_gate(
        staged_top,
        ((_PRE_CMD_PRISTINE, _PRE_CMD_GATED),),
        "", None, "pre-cmd-setup gate")


# Note [w299 size measurand refusal (staged gate)]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``size_hello_obj`` measures the size of the ``.o`` a ``-c`` compile
# leaves behind; on the exe-ghc lane that compile keeps production
# identity (the native companion is dropped there, see
# :func:`test_hc_shim_for_make`) and emits no cwd ``.o``, so
# upstream ``collect_size_func``'s bare ``os.path.getsize`` raised
# ``FileNotFoundError`` through ``report_stats`` -- a driver traceback
# instead of a verdict.  This gate keeps the measurement identical
# when the measurand exists and refuses through the driver's own
# ``StatsException`` channel (``report_stats`` -> ``failBecause``)
# when it does not: a clean recorded failure, never a pass, never a
# crash.  (Verified in pinned upstream 9.14.1 ``testlib.report_stats``:
# ``StatsException`` is caught there and returned as
# ``failBecause(...)``, i.e. ``PassFail(passed=False)`` in
# ``testutil``, and ``check_generic_stats`` propagates any bad
# result -- so a missing measurand cannot be counted as a pass.)
# Exe-ghc route only, like the sibling w299 gates.
_SIZE_MEASURAND_PRISTINE = (
    "def collect_size_func ( deviation, path_func ):\n"
    "    return collect_generic_stat ( 'size', deviation, lambda way: os.path.getsize(in_testdir(path_func())) )\n")
_SIZE_MEASURAND_GATED = (
    "def _w299_size_or_refuse(path):\n"
    "    _p = in_testdir(path)\n"
    "    if not os.path.isfile(_p):\n"
    "        raise StatsException('unmeasurable size: %s does not exist after compile' % (_p,))\n"
    "    return os.path.getsize(_p)\n"
    "\n"
    "def collect_size_func ( deviation, path_func ):\n"
    "    return collect_generic_stat ( 'size', deviation, lambda way: _w299_size_or_refuse(path_func()) )\n")


def apply_size_measurand_gate_to_staged_driver(staged_top):
    """Refuse missing size measurands via StatsException (see Note)."""
    return _apply_staged_text_gate(
        staged_top,
        ((_SIZE_MEASURAND_PRISTINE, _SIZE_MEASURAND_GATED),),
        "def _w299_size_or_refuse(", None, "size-measurand gate")


# Note [Exe-ghc JAR-lane unobservable target sizes (staged rewrite)]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``perf/size`` ``_dir``/``_so``/``libdir`` metrics ask for the size
# of native library dirs/objects (``collect_size_ghc_pkg`` via bare
# ``ghc-pkg field <pkg> library-dirs``, ``collect_object_size`` via
# ``dynamic-library-dirs``/``.so`` lookup, ``collect_size_dir`` on
# ``config.libdir``): none is observable for the JVM target, whose
# libraries are bytecode in a jar, not host ``.a``/``.so`` dirs.
# Upstream ``path_from_ghcPkg`` swallows a failed field query and
# returns ``None``; ``get_dir_size(None)`` then scans the working
# directory (``os.scandir(None)``), recording a false PASS
# (``array_dir(normal)`` 813,537,477 NEW on the temurin-jar lane).
# Pinning the split-oracle ``ghc-pkg`` for incidental Makefile
# queries (``test.mk`` parse-time ``field ghc-bignum``, T2182) must
# not resurrect that channel against the host/frontend db either.
# On the validated exe-ghc JAR route only
# (:func:`target_size_gate_applies`), this gate rewrites the three
# anchors in the *staged* driver copy: the ghc-pkg/object collectors
# refuse via ``StatsException`` -- which ``report_stats`` turns into
# an explicit per-test failure, keeping the metric in the
# denominator as unsupported (no skip, remap or fake size) --
# *before* any host ``ghc-pkg`` lookup, and the dir collector refuses
# empty paths and any path at/under the frontend ``config.libdir``
# before measuring, while a legitimate dir outside that libdir
# keeps the upstream measurement.  ``collect_size`` (generated
# artifacts), ``collect_stats`` and ``static_stats`` itself are
# untouched, as are native lanes (no staged rewrite there) and the
# ``ghc-pkg`` db pin.  If the gate cannot be installed on this lane
# (missing/duplicated anchor, missing staged driver) ``main``
# aborts rather than risk the false PASS; a pristine tree is never
# mutated.
_TARGET_SIZE_DIR_PRISTINE_ANCHOR = (
    "def collect_size_dir_func( deviation, path_func ):\n"
    "    return collect_generic_stat ( 'size', deviation, "
    "lambda way: get_dir_size(path_func()) )\n")
_TARGET_SIZE_DIR_GATED_ANCHOR = (
    "def _refuse_unobservable_target_size(what):\n"
    "    raise StatsException('unobservable target size on exe-ghc "
    "JAR lane: %s (no native library dirs; refusing before host "
    "ghc-pkg lookup)' % (what,))\n"
    "\n"
    "def _guarded_target_dir_size(path):\n"
    "    if path is None or path == '':\n"
    "        _refuse_unobservable_target_size('empty size path')\n"
    "    libdir = getattr(config, 'libdir', '')\n"
    "    if libdir:\n"
    "        _p = os.path.realpath(str(path))\n"
    "        _l = os.path.realpath(str(libdir))\n"
    "        if _p == _l or os.path.commonpath([_p, _l]) == _l:\n"
    "            _refuse_unobservable_target_size(path)\n"
    "    return get_dir_size(path)\n"
    "\n"
    "def collect_size_dir_func( deviation, path_func ):\n"
    "    return collect_generic_stat ( 'size', deviation, "
    "lambda way: _guarded_target_dir_size(path_func()) )\n")
_TARGET_SIZE_PKG_PRISTINE_ANCHOR = (
    "def collect_size_ghc_pkg (deviation, library):\n"
    "    return collect_size_dir_func(deviation, "
    "lambda: path_from_ghcPkg(library, \"library-dirs\"))\n")
_TARGET_SIZE_PKG_GATED_ANCHOR = (
    "def collect_size_ghc_pkg (deviation, library):\n"
    "    return collect_generic_stat('size', deviation, "
    "lambda way: _refuse_unobservable_target_size(library))\n")
_TARGET_SIZE_OBJ_PRISTINE_ANCHOR = (
    "def collect_object_size (deviation, library, use_non_inplace=False):\n"
    "    if use_non_inplace:\n"
    "        return collect_size_func(deviation, "
    "lambda: find_non_inplace_so(library))\n"
    "    else:\n"
    "        return collect_size_func(deviation, "
    "lambda: find_so(library))\n")
_TARGET_SIZE_OBJ_GATED_ANCHOR = (
    "def collect_object_size (deviation, library, use_non_inplace=False):\n"
    "    return collect_generic_stat('size', deviation, "
    "lambda way: _refuse_unobservable_target_size(library))\n")
_TARGET_SIZE_GATE_MARKER = "_refuse_unobservable_target_size"


def target_size_gate_applies(exe_ghc_value, target) -> bool:
    """True only on the validated exe-ghc JAR route.

    ``exe_ghc_value`` is the non-empty validated route word from
    :func:`validate_exe_ghc_route` (``""``/``None`` on native and
    legacy lanes); the target must additionally be a jar backend.
    Every other lane keeps the pristine collectors untouched.
    """
    return bool(exe_ghc_value and is_jar_target(target))


def apply_target_size_gate_to_staged_driver(staged_top):
    """Refuse unobservable host-library sizes in the staged driver.

    Returns 1 when the gate is present in the staged
    ``driver/testlib.py`` afterwards (newly installed or already
    gated), 0 when it cannot be installed (missing driver, or any
    pristine anchor absent/duplicated -- warned, staged copy left
    byte-identical so the caller can fail closed instead of
    risking a false PASS).  See Note [Exe-ghc JAR-lane unobservable
    target sizes (staged rewrite)].
    """
    path = Path(staged_top) / "driver" / "testlib.py"
    if not path.is_file():
        _warn("target-size gate: no staged driver at %s; refusing "
              "to risk a false-PASS size metric on this lane" % path)
        return 0
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError as exc:
        _warn("target-size gate: cannot read %s: %s" % (path, exc))
        return 0
    if _TARGET_SIZE_GATE_MARKER in text:
        return int(all(text.count(chunk) == 1 for chunk in (
            _TARGET_SIZE_DIR_GATED_ANCHOR, _TARGET_SIZE_PKG_GATED_ANCHOR,
            _TARGET_SIZE_OBJ_GATED_ANCHOR)))
    anchors = (_TARGET_SIZE_DIR_PRISTINE_ANCHOR,
               _TARGET_SIZE_PKG_PRISTINE_ANCHOR,
               _TARGET_SIZE_OBJ_PRISTINE_ANCHOR)
    if any(text.count(a) != 1 for a in anchors):
        _warn("target-size gate: pristine size anchors not found "
              "exactly once in %s; leaving the staged driver "
              "unchanged (fail closed)" % path)
        return 0
    gated = text.replace(anchors[0], _TARGET_SIZE_DIR_GATED_ANCHOR, 1)
    gated = gated.replace(anchors[1], _TARGET_SIZE_PKG_GATED_ANCHOR, 1)
    gated = gated.replace(anchors[2], _TARGET_SIZE_OBJ_GATED_ANCHOR, 1)
    # The staged driver may still point at the immutable original.
    # Replace that directory entry without mutating its target.
    try:
        with tempfile.TemporaryDirectory(dir=path.parent) as scratch:
            replacement = Path(scratch) / path.name
            replacement.write_text(gated, encoding="utf-8")
            replacement.replace(path)
    except OSError as exc:
        _warn("target-size gate: cannot rewrite %s: %s" % (path, exc))
        return 0
    return 1


_HPC_ORACLE_GHC_PKG_RE = re.compile(
    r"/nix/store/[a-z0-9]{32}-[A-Za-z0-9._+\-]+"
    r"/e4-host-ghc/bin/ghc-pkg")
_HPC_ORACLE_HPC_RE = re.compile(
    r"/nix/store/[a-z0-9]{32}-[A-Za-z0-9._+\-]+"
    r"/cabal-store/stage2/host/[A-Za-z0-9._+\-]+/bin/hpc")


def pinned_oracle_hpc_from_ghc_pkg(ghc_pkg):
    """Pinned oracle ``hpc`` derived from an oracle ``ghc-pkg``, or ``""``.

    Only the immutable oracle shape qualifies: ``ghc_pkg`` must be
    exactly ``/nix/store/<32-char hash>-<name>/e4-host-ghc/bin/ghc-pkg``
    (no shell-unsafe characters anywhere, so the path can never
    alter the driver's ``/bin/sh -c`` string beyond naming the
    tool), and the result is the matching root's
    ``cabal-store/stage2/host/<triple>/bin/hpc`` -- the triple
    segment is generic (any single safe component, selected by
    host machine when several exist), never a hardcoded platform.
    The candidate must be a real (non-symlink) executable file.
    Any other input -- a user path, a sibling Nix ``bin/hpc``
    layout, a mismatched root -- returns ``""``.
    """
    if not ghc_pkg or not _HPC_ORACLE_GHC_PKG_RE.fullmatch(ghc_pkg):
        return ""
    root = Path(ghc_pkg).parents[2]
    host = root / "cabal-store" / "stage2" / "host"
    if not host.is_dir():
        return ""
    cands = sorted(
        p for p in host.glob("*/bin/hpc")
        if _HPC_ORACLE_HPC_RE.fullmatch(str(p))
        and p.is_file() and not p.is_symlink()
        and os.access(p, os.X_OK))
    if len(cands) == 1:
        return str(cands[0])
    if not cands:
        return ""
    machine = platform.machine().lower()
    match = [p for p in cands
             if machine and machine in p.parts[-3]]
    return str(match[0]) if len(match) == 1 else ""


# Note [Jar-lane pinned HPC host-tool run_command exemption]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``test_common_work`` blanket-skips every
# ``makefile_test``/``run_command`` when ``needsTargetWrapper()``
# (a target wrapper is configured), and ``simple_run`` prefixes
# that wrapper to the whole command string.  On wrapped lanes a
# *non-compiling* recipe whose entire command is one invocation
# of the pinned host ``hpc`` coverage tool (``{hpc} help|report|
# show|markup ...``) therefore never runs: the wrapper refuses a
# native host binary by magic, and no guest program exists to
# wrap.  This gate rewrites exactly four anchors in the
# *staged* driver copy (same discipline as the gates above; the
# pinned tree is never mutated): a strict-grammar predicate is
# inserted after ``needsTargetWrapper``, the blanket skip is
# narrowed to ``needsTargetWrapper() and not <predicate>``, and
# ``simple_run`` omits the wrapper prefix only when the predicate
# re-validates at run time inside a marker set by the gated
# ``run_command``.  Fail closed on drift: any anchor
# absent or duplicated leaves the staged driver byte-identical
# (blanket skip + wrapper, the historical behaviour).
#
# The predicate is deliberately narrower than "starts with
# {hpc}": the configured tool must be the immutable pinned
# oracle binary itself -- one real (non-symlink) executable file
# whose path matches :data:`_HPC_ORACLE_HPC_RE` exactly (the
# ``cabal-store/stage2/host/<triple>/bin/hpc`` shape under a
# ``/nix/store/<hash>-<name>`` root, no shell-unsafe characters,
# so no user-supplied or metacharacter-bearing path can ever
# qualify; on jar lanes the runner derives that path from the
# resolved oracle ``ghc-pkg`` via
# :func:`pinned_oracle_hpc_from_ghc_pkg`); the template must be
# exactly ``{hpc}`` plus a ``help``/``report``/``show``/
# ``markup`` subcommand and simple literal arguments (long
# flags, ``--flag=value`` with a safe literal value of
# slash-separated safe segments, or bare filenames/module words
# -- single-space separated, no backslash, no ``..``, no
# quotes, expansions, substitutions or shell operators, so the
# later ``cmd.format(**config.__dict__)`` in ``runCmd`` can only
# substitute the pinned tool path itself); and no bypass channel
# may be armed (``opts.cmd_wrapper``, per-test
# ``opts.target_wrapper``, ``extra_run_opts`` on either channel,
# or ``opts.pre_cmd`` each disqualify).  ``makefile_test`` never
# qualifies, and unwrapping happens only on the true
# ``run_command`` call path: a ``contextvars`` marker set by the
# gated ``run_command`` (fourth anchor) must be active, so a
# direct ``simple_run`` call can never escape the wrapper
# through this gate.  Every non-qualifying command keeps the
# wrapper prefix (or the blanket skip).  Qualifying commands
# still execute through the untouched ``simple_run``
# comparisons (exit code, stdout/stderr) under the normal
# ``runCmd`` timeout wrapper.
_HPC_HOST_TOOL_INSERT_ANCHOR = (
    "def needsTargetWrapper() -> bool:\n"
    "    \"\"\" Do we need to use a target wrapper? \"\"\"\n"
    "    return config.target_wrapper is not None\n")
_HPC_HOST_TOOL_HELPER = '''

import contextvars as _hpc_contextvars

_hpc_host_tool_run_active = _hpc_contextvars.ContextVar(
    'hpc_host_tool_run_active', default=False)
_HPC_ORACLE_HPC_RE = re.compile(
    r'/nix/store/[a-z0-9]{32}-[A-Za-z0-9._+\\-]+'
    r'/cabal-store/stage2/host/[A-Za-z0-9._+\\-]+/bin/hpc')


def _hpc_host_tool_ok(prog, opts, extra_run_opts):
    """True only for a strict-grammar pinned-{hpc} host-tool command.

    See Note [Jar-lane pinned HPC host-tool run_command exemption]
    in the staged-driver patch that inserted this predicate: the
    immutable pinned-oracle tool path itself (strict regex, real
    non-symlink executable), a help/report/show/markup
    subcommand, simple literal arguments only, and no
    cmd_wrapper/target_wrapper/extra_run_opts/pre_cmd channel
    armed.  Any doubt (including unexpected option shapes)
    answers False, keeping the wrapper/blanket skip.
    """
    try:
        if opts.cmd_wrapper is not None or opts.target_wrapper is not None:
            return False
        if extra_run_opts or getattr(opts, 'extra_run_opts', ''):
            return False
        if getattr(opts, 'pre_cmd', None):
            return False
        hpc = getattr(config, 'hpc', None)
        if not isinstance(hpc, str) or not hpc or hpc.split() != [hpc]:
            return False
        if not _HPC_ORACLE_HPC_RE.fullmatch(hpc):
            return False
        if os.path.islink(hpc) or not os.path.isfile(hpc):
            return False
        if not os.access(hpc, os.X_OK):
            return False
        if not isinstance(prog, str) or not prog or len(prog) > 512:
            return False
        if '..' in prog or chr(92) in prog or ' '.join(prog.split()) != prog:
            return False
        toks = prog.split(' ')
        if len(toks) < 2 or toks[0] != '{hpc}':
            return False
        if toks[1] not in ('help', 'report', 'show', 'markup'):
            return False
        rest = toks[2:]
        if len(rest) > 16:
            return False
        if toks[1] == 'help':
            return (len(rest) <= 1
                    and all(re.fullmatch(r'[a-z]+', t) for t in rest))
        for t in rest:
            if (re.fullmatch(r'--[a-z][a-z0-9-]*', t)
                    or re.fullmatch(r'--[a-z][a-z0-9-]*='
                                    r'[A-Za-z0-9.][A-Za-z0-9_.+\\-]*'
                                    r'(?:/[A-Za-z0-9.][A-Za-z0-9_.+\\-]*)*', t)
                    or re.fullmatch(r'[A-Za-z0-9][A-Za-z0-9_.+\\-]*', t)):
                continue
            return False
        return True
    except Exception:
        return False


def _hpc_host_tool_run_command(func, args, opts):
    """True only for a run_command (never makefile_test) whose sole
    argument satisfies :func:`_hpc_host_tool_ok`."""
    try:
        if func.__name__ != 'run_command':
            return False
        if not isinstance(args, (list, tuple)) or len(args) != 1:
            return False
        return _hpc_host_tool_ok(args[0], opts, '')
    except Exception:
        return False
'''
_HPC_HOST_TOOL_SKIP_PRISTINE = (
    "            all_ways = config.compile_ways + config.run_ways\n"
    "            if needsTargetWrapper():\n"
    "                opts.skip = True\n")
_HPC_HOST_TOOL_SKIP_GATED = (
    "            all_ways = config.compile_ways + config.run_ways\n"
    "            if needsTargetWrapper() and not "
    "_hpc_host_tool_run_command(func, args, opts):\n"
    "                opts.skip = True\n")
_HPC_HOST_TOOL_WRAP_PRISTINE = (
    "    args = [prog, stats_args, my_rts_flags, extra_run_opts]\n"
    "    if opts.target_wrapper is not None:\n"
    "        args = [opts.target_wrapper] + args\n"
    "    elif config.target_wrapper is not None:\n"
    "        args = [config.target_wrapper] + args\n")
_HPC_HOST_TOOL_WRAP_GATED = (
    "    args = [prog, stats_args, my_rts_flags, extra_run_opts]\n"
    "    _hpc_host = (not stats_args and not my_rts_flags\n"
    "                 and _hpc_host_tool_run_active.get(False)\n"
    "                 and _hpc_host_tool_ok(prog, opts, extra_run_opts))\n"
    "    if _hpc_host:\n"
    "        pass\n"
    "    elif opts.target_wrapper is not None:\n"
    "        args = [opts.target_wrapper] + args\n"
    "    elif config.target_wrapper is not None:\n"
    "        args = [config.target_wrapper] + args\n")
_HPC_HOST_TOOL_RUN_PRISTINE = (
    "async def run_command( name, way, cmd ):\n"
    "    return await simple_run( name, '', override_options(cmd), '' )\n")
_HPC_HOST_TOOL_RUN_GATED = (
    "async def run_command( name, way, cmd ):\n"
    "    _hpc_tok = _hpc_host_tool_run_active.set(\n"
    "        _hpc_host_tool_ok(override_options(cmd), getTestOpts(), ''))\n"
    "    try:\n"
    "        return await simple_run( name, '', override_options(cmd), '' )\n"
    "    finally:\n"
    "        _hpc_host_tool_run_active.reset(_hpc_tok)\n")


def apply_hpc_host_tool_gate_to_staged_driver(staged_top):
    """Exempt strict-grammar pinned-{hpc} run_commands on staged lanes.

    Returns 1 when the staged ``driver/testlib.py`` was rewritten,
    0 when left byte-identical (already gated, missing, or any
    pristine anchor absent/duplicated -- warned, never guessed,
    so drift keeps the blanket skip).  See Note [Jar-lane pinned
    HPC host-tool run_command exemption].
    """
    path = Path(staged_top) / "driver" / "testlib.py"
    if not path.is_file():
        _warn("hpc-host-tool gate: no staged driver at %s; "
              "run_command keeps the blanket wrapper skip" % path)
        return 0
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError as exc:
        _warn("hpc-host-tool gate: cannot read %s: %s" % (path, exc))
        return 0
    if "def _hpc_host_tool_ok(" in text:
        return 0
    for label, anchor in (("insert", _HPC_HOST_TOOL_INSERT_ANCHOR),
                          ("skip", _HPC_HOST_TOOL_SKIP_PRISTINE),
                          ("wrap", _HPC_HOST_TOOL_WRAP_PRISTINE),
                          ("run_command", _HPC_HOST_TOOL_RUN_PRISTINE)):
        if text.count(anchor) != 1:
            _warn("hpc-host-tool gate: pristine %s anchor not found "
                  "exactly once in %s; leaving the staged driver "
                  "unchanged (fail closed)" % (label, path))
            return 0
    if path.is_symlink():
        path.unlink()
    try:
        path.chmod(path.stat().st_mode | stat.S_IWUSR)
        text = text.replace(_HPC_HOST_TOOL_INSERT_ANCHOR,
                            _HPC_HOST_TOOL_INSERT_ANCHOR
                            + _HPC_HOST_TOOL_HELPER, 1)
        text = text.replace(_HPC_HOST_TOOL_SKIP_PRISTINE,
                            _HPC_HOST_TOOL_SKIP_GATED, 1)
        text = text.replace(_HPC_HOST_TOOL_WRAP_PRISTINE,
                            _HPC_HOST_TOOL_WRAP_GATED, 1)
        text = text.replace(_HPC_HOST_TOOL_RUN_PRISTINE,
                            _HPC_HOST_TOOL_RUN_GATED, 1)
        path.write_text(text, encoding="utf-8")
    except OSError as exc:
        _warn("hpc-host-tool gate: cannot rewrite %s: %s" % (path, exc))
        return 0
    return 1


# Note [Exe-ghc pure compile-only makefile_test gate (staged driver)]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``makefile_test`` funnels into ``run_command`` with the
# literal ``$MAKE -s --no-print-directory <target>`` and
# ``test_common_work`` blanket-skips it on wrapped lanes, so a
# compile-only recipe that never executes a guest program (only
# ``$(RM)`` artifact cleanup plus ``"$(TEST_HC)" $(TEST_HC_OPTS)
# --make <plain .hs files> [-v0]`` lines, optionally ``!``-negated;
# make178 widens that literal subset token-wise: either quote
# spelling for ``$(TEST_HC)``, the ``-c`` mode beside ``--make``,
# argument-free ``-v0``/``-O*`` flags in any position, plain
# ``.hs-boot`` sources beside ``.hs``, one redundant ``-f`` on
# ``$(RM)`` lines, GNU Make ``@``/``-`` recipe prefixes (``-``
# reproduces the upstream ignore-errors semantics exactly), inert
# empty/comment recipe lines (no ``$``, no ``\`` continuation), and
# a spaced literal header ``<target> :``.  Blank/whitespace and
# column-0 comment lines between tab lines do not end a recipe:
# the tt181 scan validates every tab block to the next header whole
# (first block must still carry a compile, so no rule is newly
# admitted).  The make178 census over
# the 663 ``makefile_test`` rows of classifications8860 counts 46
# pinned rules under this subset (1 under the f1aa11891 subset);
# the static-pattern extension also accepts a single unambiguous
# literal target list with a %: header. In that rule $* denotes
# the validated target word. The only stem substitutions are
# $*.hs for compilation and $*.hi/$*.o for cleanup. Literal echo
# status lines, -X extension toggles and one final 2>&1 on a compile
# are permitted in both forms. One further shape is a ``-c`` compile
# (never ``--make``) carrying ``-ddump-prep`` exactly once and ending
# in a single ``| grep -c`` of one quoted plain identifier (an
# optional trailing ``#``, no options, globs, escapes, or
# expansions). Negation, ignore-errors, and redirections stay
# refused on that path. The pipeline status would otherwise be
# grep's, so a positive count can come from a compiler that already
# failed; GNU make exports a command-line ``SHELL=<absolute bash>``
# and ``SHELLOPTS=pipefail`` for that rule only, and without that
# bash the rule keeps the blanket skip. One further shape is a
# double-colon rule (exactly one ``<target>::`` header, no
# prerequisites) whose single unbroken tab-block recipe is exactly
# literal ``rm -f`` cleanup of plain artifacts first, then one or
# more plain exact ``-c`` compiles (optional ``@`` only, no other
# flags/sources/redirection), and finally exactly one ``-c``
# compile ending in the literal tail
# ``|| echo "exit($$?)" 1>&2`` (the pinned module shape: the first
# compile writes the ``.hi`` the second imports, and the tail makes
# the real compiler's exit status reach the compared stderr instead
# of failing make; any other exit spelling, a ``--make`` head, an
# ignored-error prefix, a ``$(RM)``/``echo``/prep line, late
# cleanup, or a tail that is not the unbroken last command
# refuses). Other shapes --
# C sources, other pipes, other redirections,
# ``$(GHC_PKG)``/``$(SETUP)``/plugin/package flags, ``-e`` programs,
# prerequisites, guest execution -- stays refused)
# can never run on the exe-ghc jar lane even though every compile
# still reaches the real production shim and every exit-code /
# stdout / stderr comparison in ``simple_run`` stays upstream.
# This gate (applied only on the validated exe-ghc route -- see
# the caller in ``main`` -- and only for the pinned immutable Nix
# source tree, :func:`pinned_nix_ghc_src`) rewrites four more
# anchors in the *staged* driver copy, after the HPC gate above
# (its skip/wrap anchors are the HPC-gated texts): a predicate is
# inserted after ``needsTargetWrapper``, the blanket skip is
# narrowed with ``and not _mkc_skip_ok(...)``, ``simple_run`` omits
# the wrapper only when a ``contextvars`` marker set exclusively
# by the gated ``makefile_test`` is active and the predicate
# re-validates, and ``makefile_test`` itself is wrapped to set
# that marker around its ``run_command`` call (a direct
# ``run_command``/``simple_run`` can never forge it).  Fail closed
# on any drift: absent/duplicated anchors leave the staged driver
# byte-identical to the HPC-gated copy (historical blanket skip).
#
# The predicate is the positive evidence, re-derived at run time
# from the trusted immutable original: the staged ``Makefile`` in
# the test's source directory must be byte-identical to the
# pinned-store ``Makefile`` at the same tree-relative path, and
# that file must carry exactly one literal ``<target>:`` rule
# with no prerequisites whose recipe is exclusively ``$(RM)``
# cleanup lines (plain artifact words only) and compile lines of
# the exact shape above (one or more plain ``.hs`` files, one
# optional trailing ``-v0``, no other token expansions, no shell
# metacharacters, no output redirections, no interactive opts);
# the file must not reassign ``TEST_HC``/``TEST_HC_OPTS``/``RM``/
# ``MAKE``/``SHELL``, redefine the recipe prefix, or include
# anything but the two upstream ``$(TOP)/mk`` files.  The lane
# must re-prove itself at run time: the pinned exe-ghc backend
# word plus the embedded validated ``GHC_JVM_EXE`` word in the
# driver env, a single-token absolute executable non-symlink
# ``TEST_HC`` (the real production recipe shim the runner
# exports), ``MAKE`` equal to the embedded verified absolute
# gmake path (ambient ``$MAKE`` never trusted; the runner pins
# that same verified path into the driver env and scrubs
# ``MAKEFLAGS``/``MFLAGS``, both of which the predicate also
# refuses when non-empty), a clean single-token absolute
# ``SHELL`` when set, and no ``cmd_wrapper``/per-test
# ``target_wrapper``/``extra_run_opts``/``pre_cmd``/``stdin``/
# ``ignore_stdout``/``ignore_stderr``/``combined_output``/
# ``exit_code != 0`` channel armed (a skip-comparison channel
# would make a ``!``-negated failure exit make 0 without the
# golden comparison that gives the negation meaning).  Arming
# additionally requires a clean configuration (no explicit
# ``--config-file``/``$CONFIG``, ``--top``/``$TOP``, ``--rootdir``
# or ``--allow-foreign-testsuite``; see
# :func:`_mkc_arming_config_clean`).  Unrelated ``run_command``
# strings, config/command overrides, and every nonconforming
# recipe keep the wrapper and the blanket skip, unchanged.
_PINNED_GHC_SRC_RE = re.compile(
    r"/nix/store/[a-z0-9]{32}-[A-Za-z0-9._+\-]+")


def pinned_nix_ghc_src(ghc_src):
    """The pinned immutable Nix GHC source root, or ``""``.

    Only the exact store shape ``/nix/store/<32-char hash>-<name>``
    (absolute, no ``..`` spelling) carrying a real non-symlink
    ``testsuite/driver/testlib.py`` qualifies; every writable
    checkout, relative path, or foreign tree returns ``""`` so the
    makefile-compile gate below can never arm outside the pinned
    tree whose ``Makefile`` texts it treats as trusted evidence.
    """
    path = Path(str(ghc_src or ""))
    if not path.is_absolute() or ".." in path.parts:
        return ""
    if not _PINNED_GHC_SRC_RE.fullmatch(str(path)):
        return ""
    driver = path / "testsuite" / "driver" / "testlib.py"
    if driver.is_symlink() or not driver.is_file():
        return ""
    return str(path)


def verified_make_path():
    """Immutable Nix GNU Make executable, or ``""``.

    Ambient ``$MAKE`` is deliberately ignored: the makefile-compile
    gate embeds this exact path into the staged driver and the
    runner pins it into the driver env, so an untrusted ambient
    executable word can never be the ``$MAKE`` the gate trusts.
    """
    cand = _which_non_sip(("gmake", "make"))
    if not cand:
        return ""
    try:
        pinned = Path(cand).resolve(strict=True)
    except (OSError, RuntimeError):
        return ""
    if (re.fullmatch(r"/nix/store/[a-z0-9]{32}-gnumake-[0-9.]+/bin/(?:g?make)", str(pinned))
            and pinned.is_file() and os.access(pinned, os.X_OK)):
        return str(pinned)
    return ""


def _mkc_arming_config_clean(config_file, top, rootdir, allow_foreign):
    """True only when no explicit config/top/rootdir/foreign override.

    Captured in ``main`` before the defaults are filled in and
    ``args.top`` is redirected at the staged copy: an explicit
    ``--config-file`` (or ``$CONFIG``), ``--top`` (or ``$TOP``),
    any ``--rootdir``, or ``--allow-foreign-testsuite`` disqualifies
    arming, so a foreign config cannot arm skip-comparison opts
    the predicate would otherwise have to trust.
    """
    return not (config_file or top or rootdir or allow_foreign)


_MKC_INSERT_ANCHOR = _HPC_HOST_TOOL_INSERT_ANCHOR
_MKC_HELPER = r'''

import contextvars as _mkc_contextvars

_mkc_compile_active = _mkc_contextvars.ContextVar(
    'mkc_compile_active', default=False)
_MKC_PINNED_SRC = __MKC_PINNED_SRC__
_MKC_EXPECTED_MAKE = __MKC_EXPECTED_MAKE__
_MKC_EXPECTED_EXE = __MKC_EXPECTED_EXE__
_MKC_TARGET_RE = re.compile(r'[A-Za-z0-9][A-Za-z0-9._-]*')
_MKC_ARTIFACT_RE = re.compile(
    r'[A-Za-z0-9][A-Za-z0-9_.+\-]*'
    r'(?:/[A-Za-z0-9][A-Za-z0-9_.+\-]*)*')
_MKC_HS_RE = re.compile(
    r'[A-Za-z0-9][A-Za-z0-9_.+\-]*'
    r'(?:/[A-Za-z0-9][A-Za-z0-9_.+\-]*)*\.(?:hs|hs-boot)')
_MKC_COMPILE_FLAGS = frozenset(['-v0', '-O', '-O0', '-O1', '-O2'])
_MKC_COMPILE_MODES = frozenset(['-c', '--make'])
_MKC_X_FLAG_RE = re.compile(r'-X[A-Za-z][A-Za-z0-9]*')
_MKC_ECHO_RE = re.compile(r'[A-Za-z0-9][A-Za-z0-9 _.\-+]*')
_MKC_PREP_IDENT_RE = re.compile(r'[A-Za-z][A-Za-z0-9_]{0,127}#?')
_MKC_STEM_TARGETS = frozenset(['$*.hi', '$*.o'])
_MKC_EXIT_TAIL = ' || echo "exit($$?)" 1>&2'
_MKC_BAD_ASSIGN_RE = re.compile(
    r'\s*(?:override\s+|export\s+)?'
    r'(TEST_HC|TEST_HC_OPTS|RM|MAKE|SHELL)\s*[:+?]?=')


def _mkc_strip_recipe_prefixes(cmd):
    """Strip GNU Make recipe prefixes, or None on any repetition.

    Only `@` (silent) and `-` (ignore-errors), each at most once
    and in either order, directly before the command word; `+`
    (force under `-n`) and every other leading character are left
    for the caller's exact-shape checks to refuse.
    """
    seen = ''
    while cmd[:1] in ('@', '-'):
        if cmd[0] in seen:
            return None
        seen += cmd[0]
        cmd = cmd[1:]
    return cmd


def _mkc_compile_ok(cmd, stem_ok=False, *, prep=False):
    """True only for one literal TEST_HC compile-only command.

    Exact token shape after optional Make `@`/`-` prefixes and an
    optional shell `!` negation: a quoted `$(TEST_HC)` (single or
    double quotes -- _mkc_env_ok pins TEST_HC to one plain absolute
    path token with no quote or shell-special characters, so both
    spellings expand to that same word), the literal
    `$(TEST_HC_OPTS)`, exactly one mode token (`-c` or `--make`),
    one or more plain `.hs`/`.hs-boot` sources (never C or other
    inputs), any number of the argument-free pure compile flags
    in _MKC_COMPILE_FLAGS or `-X<Extension>` toggles (extension
    names are plain alphanumeric words and take no argument, file
    or program), and one optional exact final `2>&1` token (stderr
    merged into the compared stdout, as the pinned rule spells
    it; the token anywhere else, or any other redirection,
    refuses).  The literal source `$*.hs` counts only when
    ``stem_ok`` proves the rule header is a static-pattern rule
    whose stem is exactly the requested plain target name (see
    :func:`_mkc_rule_ok`); under any other header `$*` is unproven
    and refuses. The prep-count path requires exactly one
    `-ddump-prep` after the literal command prefix and one `-c`.
    Its caller checks the pipe separately. Any other token -- pipes, other variables,
    argument-taking or program-naming flags, or external
    commands -- refuses.
    """
    try:
        rest = _mkc_strip_recipe_prefixes(cmd)
        if rest is None:
            return False
        if rest.startswith('! '):
            rest = rest[2:]
        elif rest.startswith('!'):
            return False
        for quoted in ('"$(TEST_HC)"', "'$(TEST_HC)'"):
            if rest.startswith(quoted):
                rest = rest[len(quoted):]
                break
        else:
            return False
        if not rest.startswith(' $(TEST_HC_OPTS)'):
            return False
        operands = rest[len(' $(TEST_HC_OPTS)'):]
        if prep and not operands.startswith((' ', '\t')):
            return False
        toks = operands.split()
        if prep:
            if toks.count('-ddump-prep') != 1 or '-c' not in toks:
                return False
            toks.remove('-ddump-prep')
        elif toks and toks[-1] == '2>&1':
            toks = toks[:-1]
        if not toks or '2>&1' in toks:
            return False
        modes = 0
        sources = 0
        for tok in toks:
            if tok in _MKC_COMPILE_MODES:
                modes += 1
            elif tok in _MKC_COMPILE_FLAGS or _MKC_X_FLAG_RE.fullmatch(tok):
                continue
            elif _MKC_HS_RE.fullmatch(tok):
                sources += 1
            elif stem_ok and tok == '$*.hs':
                sources += 1
            else:
                return False
        return modes == 1 and sources >= 1
    except Exception:
        return False


def _mkc_plain_c_ok(cmd):
    """True only for one exact plain ``-c`` compile (exit shape).

    Optional silent ``@`` only (no ``-`` ignore-errors, ``+``, or
    ``!`` negation): a quoted ``$(TEST_HC)``, the literal
    ``$(TEST_HC_OPTS)``, exactly ``-c`` (never ``--make``, no
    extra flags, sources, or any redirection), and exactly one
    plain ``.hs``/``.hs-boot`` source. Stricter than
    :func:`_mkc_compile_ok`, which the legacy plain/prep shapes
    keep using unchanged.
    """
    try:
        if not isinstance(cmd, str) or not cmd or len(cmd) > 512:
            return False
        if cmd.startswith('@'):
            cmd = cmd[1:]
        if not cmd or cmd[:1] in ('@', '-', '+', '!'):
            return False
        toks = cmd.split()
        if len(toks) != 4:
            return False
        if toks[0] not in ('"$(TEST_HC)"', "'$(TEST_HC)'"):
            return False
        if toks[1] != '$(TEST_HC_OPTS)' or toks[2] != '-c':
            return False
        return _MKC_HS_RE.fullmatch(toks[3]) is not None
    except Exception:
        return False


def _mkc_exit_compile_ok(cmd):
    """True only for one exact plain ``-c`` compile plus exit tail.

    The head must satisfy :func:`_mkc_plain_c_ok` and the line
    must end with the single literal tail
    `` || echo "exit($$?)" 1>&2`` occurring once. Any other exit
    spelling, fd, separator, or expansion refuses, so a faked
    status can never substitute for the real compiler exit.
    """
    try:
        if not isinstance(cmd, str) or not cmd or len(cmd) > 512:
            return False
        if not cmd.endswith(_MKC_EXIT_TAIL) or cmd.count('||') != 1:
            return False
        return _mkc_plain_c_ok(cmd[:-len(_MKC_EXIT_TAIL)])
    except Exception:
        return False


def _mkc_exit_body_ok(cmds):
    """True only for the unbroken pinned exit recipe sequence.

    Single positional pass over the raw recipe commands (no
    skipping): exactly literal ``rm -f`` cleanup first, then one
    or more plain exact ``-c`` compiles, then exactly one final
    ``-c`` compile with the literal exit tail as the last
    command. Any ``$(RM)``/``echo``/prep/other command, a late
    or repeated cleanup, a comment, or an empty line refuses.
    """
    try:
        if not (3 <= len(cmds) <= 16):
            return False
        if not _mkc_literal_rm_ok(cmds[0]):
            return False
        if not _mkc_exit_compile_ok(cmds[-1]):
            return False
        return all(_mkc_plain_c_ok(c) for c in cmds[1:-1])
    except Exception:
        return False


def _mkc_echo_ok(cmd):
    """True only for a harmless literal status `echo` line.

    Optional Make `@`/`-` prefixes, the literal word `echo`, one
    space, and 1..256 characters from a shell-inert literal
    charset (alphanumerics, space, and `_.-+`) starting with an
    alphanumeric -- no `$`, quotes, backslash, glob, redirection,
    pipe or separator character can occur, so the line can only
    print its literal text to the compared stdout.  Anything
    else (quoted text, expansion, redirection, a shell option
    word in first position) refuses.
    """
    try:
        rest = _mkc_strip_recipe_prefixes(cmd)
        if rest is None or not rest.startswith('echo '):
            return False
        body = rest[5:]
        return (1 <= len(body) <= 256
                and _MKC_ECHO_RE.fullmatch(body) is not None)
    except Exception:
        return False


def _mkc_artifacts_ok(toks, stem_ok=False):
    """True only for 1..16 plain relative artifact words.

    Shared cleanup grammar of :func:`_mkc_rm_ok` and the exit
    shape's literal ``rm -f``: no globs, absolute paths, or
    ``..`` escapes, plus the proven ``$*.hi``/``$*.o`` stem
    artifacts when ``stem_ok`` holds.
    """
    try:
        return (1 <= len(toks) <= 16
                and all((_MKC_ARTIFACT_RE.fullmatch(t) and '..' not in t)
                        or (stem_ok and t in _MKC_STEM_TARGETS)
                        for t in toks))
    except Exception:
        return False


def _mkc_literal_rm_ok(cmd, stem_ok=False):
    """True only for exactly literal ``rm -f`` cleanup (exit shape).

    No Make prefix at all (no ``@``/``-``), the literal words
    ``rm -f`` first, then plain artifacts per
    :func:`_mkc_artifacts_ok`. Admitted only as the first
    command of the double-colon exit shape; the legacy
    :func:`_mkc_rm_ok` stays ``$(RM)``-only.
    """
    try:
        if not isinstance(cmd, str) or not cmd.startswith(('rm ', 'rm\t')):
            return False
        toks = cmd.split()
        if len(toks) < 2 or toks[0] != 'rm' or toks[1] != '-f':
            return False
        return _mkc_artifacts_ok(toks[2:], stem_ok)
    except Exception:
        return False


def _mkc_rm_ok(cmd, stem_ok=False):
    """True only for literal $(RM) cleanup of plain artifacts.

    Optional Make `@`/`-` prefixes, the literal `$(RM)`, one
    optional redundant `-f` (GNU Make's $(RM) is already `rm -f`),
    and 1..16 plain relative artifact words (see
    :func:`_mkc_artifacts_ok`) -- no globs, absolute paths, or
    `..` escapes.  When ``stem_ok`` proves the static-pattern
    header (see :func:`_mkc_compile_ok`), the literal stem
    artifacts `$*.hi`/`$*.o` are also admitted (`$*` is exactly
    the plain requested target name there); `$*.hs` and every
    other `$*` form refuse.  `-rf` is deliberately not admitted:
    recursive deletion is never needed to prove a compile-only
    rule under this subset. Literal `rm` cleanup is not admitted
    here; only the exit shape's first command may spell it.
    """
    try:
        rest = _mkc_strip_recipe_prefixes(cmd)
        if rest is None or not rest.startswith('$(RM)'):
            return False
        tail = rest[5:]
        if tail and not tail.startswith((' ', '\t')):
            return False
        toks = tail.split()
        if toks and toks[0] == '-f':
            toks = toks[1:]
        return _mkc_artifacts_ok(toks, stem_ok)
    except Exception:
        return False


def _mkc_channels_clean(opts, extra_run_opts):
    """True when no command/wrapper/skip-comparison channel is armed.

    Beyond the wrapper and command-override channels, any
    ``stdin``/``ignore_stdout``/``ignore_stderr``/
    ``combined_output`` setter or a non-zero expected
    ``exit_code`` disqualifies: each would let a recipe pass
    without the upstream stdout/stderr/exit-code comparison
    that makes a ``!``-negated compile failure meaningful.
    """
    try:
        return (opts.cmd_wrapper is None
                and opts.target_wrapper is None
                and not extra_run_opts
                and not getattr(opts, 'extra_run_opts', '')
                and not getattr(opts, 'pre_cmd', None)
                and not getattr(opts, 'stdin', None)
                and not getattr(opts, 'ignore_stdout', False)
                and not getattr(opts, 'ignore_stderr', False)
                and not getattr(opts, 'combined_output', False)
                and not getattr(opts, 'exit_code', 0))
    except Exception:
        return False


def _mkc_env_ok():
    """True only on the pinned exe-ghc lane with real recipe tools.

    The backend word must be the runner-pinned ``exe-ghc``;
    ``GHC_JVM_EXE`` must equal the embedded validated exe when
    one is embedded; ``MAKEFLAGS``/``MFLAGS`` must be empty (a
    crafted ``--file=`` there would redirect the sub-make);
    ``SHELL``, when set, must be one plain absolute executable
    token; ``TEST_HC`` must be the single-token absolute
    executable non-symlink production shim the runner exports
    for recipes; ``MAKE`` must be one plain token naming a
    real executable and, when a verified path is embedded,
    exactly that path.  Any doubt answers False, keeping the
    wrapper/blanket skip.
    """
    try:
        if os.environ.get('GHC_JVM_BACKEND_DRIVER') != 'exe-ghc':
            return False
        if _MKC_EXPECTED_EXE and \
                os.environ.get('GHC_JVM_EXE') != _MKC_EXPECTED_EXE:
            return False
        if any(os.environ.get(k) for k in
               ('MAKEFLAGS', 'MFLAGS', 'GNUMAKEFLAGS', 'MAKEFILES')):
            return False
        shell = os.environ.get('SHELL', '')
        if shell and (shell.split() != [shell]
                      or not os.path.isabs(shell)
                      or not os.path.isfile(shell)
                      or not os.access(shell, os.X_OK)):
            return False
        test_hc = os.environ.get('TEST_HC', '')
        if (not test_hc or test_hc.split() != [test_hc]
                or not re.fullmatch(r'[A-Za-z0-9._+\-/]+', test_hc)
                or not os.path.isabs(test_hc)
                or os.path.islink(test_hc)
                or not os.path.isfile(test_hc)
                or not os.access(test_hc, os.X_OK)):
            return False
        make = os.environ.get('MAKE', '')
        if (not make or make.split() != [make]
                or not re.fullmatch(r'[A-Za-z0-9._+\-/]+', make)
                or '..' in make):
            return False
        return (bool(_MKC_EXPECTED_MAKE) and make == _MKC_EXPECTED_MAKE
                and os.path.isfile(make) and os.access(make, os.X_OK))
    except Exception:
        return False


def _mkc_prep_shell_ok():
    """True only for one absolute bash that will honor pipefail.

    ``compile | grep -c`` reports grep's status, so a positive count
    can come from a compiler that already exited non-zero. Bash
    enables ``pipefail`` from ``SHELLOPTS`` at startup, and GNU make
    applies a command-line ``SHELL`` (it does not take ``SHELL`` from
    the environment). Any other shell answers False and the prep-grep
    rule keeps the blanket skip.
    """
    try:
        shell = os.environ.get('SHELL', '')
        if (not shell or shell.split() != [shell]
                or not re.fullmatch(r'[A-Za-z0-9._+\-/]+', shell)
                or '..' in shell or not os.path.isabs(shell)
                or not os.path.isfile(shell)
                or not os.access(shell, os.X_OK)):
            return False
        return os.path.basename(shell) == 'bash'
    except Exception:
        return False


def _mkc_prep_make_suffix():
    """`` SHELL=<bash> SHELLOPTS=pipefail``, or ``''`` when unproven."""
    try:
        if not _mkc_prep_shell_ok():
            return ''
        return ' SHELL=' + os.environ.get('SHELL', '') + ' SHELLOPTS=pipefail'
    except Exception:
        return ''


def _mkc_quoted_grep_count_ok(tail):
    """True for ``grep -c`` of one quoted plain identifier."""
    try:
        if (not isinstance(tail, str) or len(tail) > 160
                or not tail.startswith('grep -c ')):
            return False
        quoted = tail[len('grep -c '):]
        if len(quoted) < 3 or quoted[0] not in ('"', "'"):
            return False
        quote = quoted[0]
        if quoted[-1] != quote or quoted.count(quote) != 2:
            return False
        return _MKC_PREP_IDENT_RE.fullmatch(quoted[1:-1]) is not None
    except Exception:
        return False


def _mkc_prep_grep_ok(cmd, stem_ok=False):
    """True for one ``-c -ddump-prep`` compile piped into ``grep -c``.

    Optional silent ``@`` only: negation, ignore-errors, redirection,
    a second pipe, a conjunction, a subshell, a glob, an escape, or
    a variable other than the pinned ``$(TEST_HC)`` /
    ``$(TEST_HC_OPTS)`` (and ``$*.hs`` when the static-pattern header
    proved the stem) refuses. The mode is ``-c`` and ``-ddump-prep``
    occurs exactly once. The grep is exactly ``grep -c`` plus one
    single- or double-quoted plain identifier, optional trailing
    ``#``, with no options or further operands. Compiler success is
    not decided here; :func:`_mkc_prep_make_suffix` arms bash
    ``pipefail`` or the rule stays skipped.
    """
    try:
        if not isinstance(cmd, str) or not cmd or len(cmd) > 512:
            return False
        comp, sep, tail = cmd.partition(' | ')
        if not sep or not _mkc_quoted_grep_count_ok(tail):
            return False
        # Validate the original command prefix and operand boundaries.
        # Removing flags before parsing could turn a misplaced flag
        # into an apparently valid TEST_HC / TEST_HC_OPTS sequence.
        if not comp.removeprefix('@').startswith(('"$(TEST_HC)" ', "'$(TEST_HC)' ")):
            return False
        return _mkc_compile_ok(comp, stem_ok, prep=True)
    except Exception:
        return False


def _mkc_rule_kind(opts, target):
    """``'plain'``, ``'prep'``, ``'exit'``, or ``''`` for one rule.

    ``'prep'`` is the plain shape plus at least one
    :func:`_mkc_prep_grep_ok` line. ``'exit'`` is the separate
    double-colon shape matched by :func:`_mkc_exit_body_ok`:
    exactly one ``<target>::`` header, then in one unbroken tab
    block exactly literal ``rm -f`` cleanup first, one or more
    plain exact ``-c`` compiles, and one final ``-c`` compile
    with the literal exit tail last (no ``$(RM)``/``echo``/prep
    or any other recipe line). ``''`` refuses.

    Positive evidence is read from the trusted immutable pinned
    original: the staged ``Makefile`` beside the test must be
    byte-identical to the pinned-store file at the same
    tree-relative path, and that file must define exactly one
    literal ``<target>:`` rule (optional whitespace before the
    colon, nothing after it) without prerequisites -- or exactly
    one literal static-pattern rule ``<targets...>: %:`` with no
    prerequisites, the requested target among the plain listed
    target words (GNU Make then sets ``$*`` to exactly that word,
    which a plain-token/`..`-free check keeps one safe filename
    segment, so only the proven `$*.hs` source and `$*.hi`/`$*.o`
    cleanup forms of :func:`_mkc_compile_ok`/:func:`_mkc_rm_ok`
    may use it) -- whose recipe lines are exclusively plain
    ``$(RM)`` artifact cleanup, harmless literal ``echo`` status
    lines (see :func:`_mkc_echo_ok`), and exact
    ``"$(TEST_HC)"``/``'$(TEST_HC)' $(TEST_HC_OPTS)``
    compiles (see :func:`_mkc_compile_ok`), the one prep-dump
    ``grep -c`` shape (see :func:`_mkc_prep_grep_ok`), plus inert
    empty or
    comment lines carrying no ``$`` expansion and no ``\\``
    continuation.  Blank/whitespace-only lines and column-0
    comment lines between tab lines do not end a GNU Make recipe,
    so every tab block up to the next header is validated whole
    (a recipe whose first block is empty of compiles stays refused,
    exactly as before this multi-block scan).  Tool-variable
    reassignment, a non-upstream
    include, or a recipe-prefix redefinition anywhere in the
    file refuses.  See Note [Exe-ghc pure compile-only
    makefile_test gate] in the staged-driver patch that inserted
    this predicate.
    """
    try:
        if (not isinstance(target, str)
                or not _MKC_TARGET_RE.fullmatch(target)):
            return False
        srcdir = getattr(opts, 'srcdir', None)
        if srcdir is None:
            return False
        staged_mk = Path(srcdir) / 'Makefile'
        if staged_mk.is_symlink() or not staged_mk.is_file():
            return False
        if staged_mk.stat().st_size > 1048576:
            return False
        staged_text = staged_mk.read_text(encoding='utf-8')
        top = Path(config.top).resolve()
        src = Path(srcdir).resolve()
        orig_texts = set()
        for base in (top, top.parent):
            try:
                rel = src.relative_to(base)
            except ValueError:
                continue
            cand = Path(_MKC_PINNED_SRC) / rel / 'Makefile'
            if (cand.is_symlink() or not cand.is_file()
                    or cand.stat().st_size > 1048576):
                continue
            orig_texts.add(cand.read_text(encoding='utf-8'))
        if len(orig_texts) != 1 or staged_text not in orig_texts:
            return False
        lines = staged_text.splitlines()
        for line in lines:
            if '$(eval' in line or _MKC_BAD_ASSIGN_RE.match(line):
                return False
            if line.startswith('.RECIPEPREFIX'):
                return False
            for inc in ('include ', 'include\t',
                        '-include ', '-include\t'):
                if line.startswith(inc):
                    arg = line[len(inc):].strip()
                    if arg not in ('$(TOP)/mk/boilerplate.mk',
                                   '$(TOP)/mk/test.mk'):
                        return False
        # Inspect every literal header naming this target before
        # classifying it. GNU Make can replace a plain recipe with
        # a shared one (or vice versa), even if the target is not
        # the first word. Validate exactly one definition.
        headers = [i for i, line in enumerate(lines)
                   if not line.startswith('\t') and ':' in line
                   and target in line.partition(':')[0].split()]
        if len(headers) != 1:
            return False
        hdr_idx = headers[0]
        header = lines[hdr_idx]
        stem_ok = False
        double_colon = False
        if not re.fullmatch(re.escape(target) + r'[ \t]*:[ \t]*', header):
            if re.fullmatch(re.escape(target) + r'[ \t]*::[ \t]*', header):
                double_colon = True
            else:
                pattern = re.fullmatch(
                    r'([A-Za-z0-9][A-Za-z0-9._-]*'
                    r'(?:[ \t]+[A-Za-z0-9][A-Za-z0-9._-]*)*)'
                    r'[ \t]*:[ \t]*%:[ \t]*', header)
                if pattern is None:
                    return False
                names = pattern.group(1).split()
                if (len(names) > 32 or len(set(names)) != len(names)
                        or any('..' in name for name in names)):
                    return False
                stem_ok = True
        body = []
        first = []
        sep = False
        hdr_like_re = re.compile(r'[^\s:=#][^:=#]*:(?!=)')
        dir_re = re.compile(
            r'[ \t]*(?:ifeq|ifneq|ifdef|ifndef|else|endif'
            r'|define|endef|undefine|export|override)\b')
        idx = hdr_idx + 1
        while idx < len(lines):
            line = lines[idx]
            if line.startswith('\t'):
                body.append(line[1:])
                if not sep:
                    first.append(line[1:])
            elif not line.strip():
                sep = True
            elif line.lstrip(' \t').startswith('#'):
                if line.rstrip().endswith('\\'):
                    return False
                sep = True
            else:
                if not hdr_like_re.match(line):
                    nxt = idx + 1
                    while nxt < len(lines) and (
                            not lines[nxt].strip()
                            or lines[nxt].lstrip(' \t').startswith('#')
                            or dir_re.match(lines[nxt])):
                        nxt += 1
                    if nxt < len(lines) \
                            and lines[nxt].startswith('\t'):
                        return False
                break
            idx += 1
        if not (1 <= len(body) <= 16):
            return False
        if double_colon:
            # Separate single-pass exit matcher (see
            # _mkc_exit_body_ok): one unbroken tab block only
            # (first == body), never the legacy counter below.
            return 'exit' if (first == body
                              and _mkc_exit_body_ok(body)) else False
        prep = False
        def _count(cmds):
            nonlocal prep
            n = 0
            for cmd in cmds:
                if not cmd.strip():
                    continue
                if cmd.startswith('#') and '$' not in cmd \
                        and not cmd.rstrip().endswith('\\'):
                    continue
                if _mkc_rm_ok(cmd, stem_ok):
                    continue
                if _mkc_echo_ok(cmd):
                    continue
                if _mkc_compile_ok(cmd, stem_ok):
                    n += 1
                    continue
                if _mkc_prep_grep_ok(cmd, stem_ok):
                    prep = True
                    n += 1
                    continue
                return -1
            return n
        if _count(body) < 1 or _count(first) < 1:
            return False
        return 'prep' if prep else 'plain'
    except Exception:
        return False


def _mkc_rule_ok(opts, target):
    """True when :func:`_mkc_rule_kind` admits the rule text."""
    try:
        return _mkc_rule_kind(opts, target) in ('plain', 'prep', 'exit')
    except Exception:
        return False


def _mkc_make_cmd(target):
    """Historical ``$MAKE -s --no-print-directory`` spelling.

    A prep-grep rule appends ``SHELL=<bash> SHELLOPTS=pipefail``
    when that shell is proven. Otherwise the historical spelling
    is kept and :func:`_mkc_ok` refuses the prep rule.
    """
    base = '$MAKE -s --no-print-directory ' + str(target)
    try:
        if _mkc_rule_kind(getTestOpts(), target) != 'prep':
            return base
        suffix = _mkc_prep_make_suffix()
        if not suffix:
            return base
        return base + suffix
    except Exception:
        return base


def _mkc_skip_ok(func, args, opts, name):
    """True only for a makefile_test whose rule is compile-only."""
    try:
        if func.__name__ != 'makefile_test':
            return False
        if not isinstance(args, (list, tuple)) or len(args) > 1:
            return False
        target = args[0] if args else name
        kind = _mkc_rule_kind(opts, target)
        if kind not in ('plain', 'prep', 'exit'):
            return False
        if kind == 'prep' and not _mkc_prep_make_suffix():
            return False
        return _mkc_channels_clean(opts, '') and _mkc_env_ok()
    except Exception:
        return False


def _mkc_ok(prog, marker, opts, extra_run_opts):
    """True only for the literal $MAKE command of a marked test.

    The marker is set exclusively by the gated ``makefile_test``
    (never by ``run_command``/``simple_run`` directly) and carries
    the target; ``prog`` must be the exact upstream
    ``$MAKE -s --no-print-directory <target>`` string (the
    verbose>=5 ``override_options`` stripped spelling alike). A
    prep-grep rule additionally requires the
    ``SHELL=<bash> SHELLOPTS=pipefail`` suffix from
    :func:`_mkc_prep_make_suffix` so a matching count cannot pass
    when the compiler has already failed. The rule/env/channel
    evidence must re-validate in full.
    """
    try:
        if (not isinstance(marker, str)
                or not _MKC_TARGET_RE.fullmatch(marker)):
            return False
        if not isinstance(prog, str) or len(prog) > 1024:
            return False
        kind = _mkc_rule_kind(opts, marker)
        if kind not in ('plain', 'prep', 'exit'):
            return False
        exact = '$MAKE -s --no-print-directory ' + marker
        if kind == 'prep':
            suffix = _mkc_prep_make_suffix()
            if not suffix:
                return False
            exact = exact + suffix
        if prog != exact:
            stripped = exact.replace(' -s', '', 1)
            verbose = getattr(config, 'verbose', 0) or 0
            if not (verbose >= 5 and prog == stripped):
                return False
        return (_mkc_channels_clean(opts, extra_run_opts)
                and _mkc_env_ok())
    except Exception:
        return False
'''
# The skip/wrap pristine anchors below are the HPC-gated texts:
# this gate is scripted only after the HPC gate in main, so a
# missing HPC gate (drift) fails this gate closed as well.
_MKC_SKIP_PRISTINE = _HPC_HOST_TOOL_SKIP_GATED
_MKC_SKIP_GATED = (
    "            all_ways = config.compile_ways + config.run_ways\n"
    "            if needsTargetWrapper() and not "
    "_hpc_host_tool_run_command(func, args, opts) "
    "and not _mkc_skip_ok(func, args, opts, name):\n"
    "                opts.skip = True\n")
_MKC_WRAP_PRISTINE = _HPC_HOST_TOOL_WRAP_GATED
_MKC_WRAP_GATED = (
    "    args = [prog, stats_args, my_rts_flags, extra_run_opts]\n"
    "    _hpc_host = (not stats_args and not my_rts_flags\n"
    "                 and _hpc_host_tool_run_active.get(False)\n"
    "                 and _hpc_host_tool_ok(prog, opts, extra_run_opts))\n"
    "    _mkc_host = (not stats_args and not my_rts_flags\n"
    "                 and _mkc_ok(prog, _mkc_compile_active.get(False),\n"
    "                             opts, extra_run_opts))\n"
    "    if _hpc_host or _mkc_host:\n"
    "        pass\n"
    "    elif opts.target_wrapper is not None:\n"
    "        args = [opts.target_wrapper] + args\n"
    "    elif config.target_wrapper is not None:\n"
    "        args = [config.target_wrapper] + args\n")
_MKC_MAKE_PRISTINE = (
    "async def makefile_test( name, way, target=None ):\n"
    "    if target is None:\n"
    "        target = name\n"
    "\n"
    "    cmd = '$MAKE -s --no-print-directory {target}'.format(target=target)\n"
    "    return await run_command(name, way, cmd)\n")
_MKC_MAKE_GATED = (
    "async def makefile_test( name, way, target=None ):\n"
    "    if target is None:\n"
    "        target = name\n"
    "\n"
    "    cmd = _mkc_make_cmd(target)\n"
    "    _mkc_tok = _mkc_compile_active.set(target)\n"
    "    try:\n"
    "        return await run_command(name, way, cmd)\n"
    "    finally:\n"
    "        _mkc_compile_active.reset(_mkc_tok)\n")


def apply_makefile_compile_gate_to_staged_driver(staged_top, pinned_src,
                                                  expected_exe=""):
    """Unwrap strict pure compile-only makefile_tests (see Note).

    Returns 1 when the staged ``driver/testlib.py`` was rewritten,
    0 when left byte-identical (already gated, missing, unpinned
    source root, or any pristine anchor absent/duplicated --
    warned, never guessed, so drift keeps the blanket skip).
    """
    if not pinned_src or not _PINNED_GHC_SRC_RE.fullmatch(str(pinned_src)):
        _warn("makefile-compile gate: source root %r is not the pinned "
              "Nix GHC tree; makefile_test keeps the blanket wrapper "
              "skip" % (pinned_src,))
        return 0
    path = Path(staged_top) / "driver" / "testlib.py"
    if not path.is_file():
        _warn("makefile-compile gate: no staged driver at %s; "
              "makefile_test keeps the blanket wrapper skip" % path)
        return 0
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError as exc:
        _warn("makefile-compile gate: cannot read %s: %s" % (path, exc))
        return 0
    if "def _mkc_ok(" in text:
        return 0
    for label, anchor in (("insert", _MKC_INSERT_ANCHOR),
                          ("skip", _MKC_SKIP_PRISTINE),
                          ("wrap", _MKC_WRAP_PRISTINE),
                          ("makefile_test", _MKC_MAKE_PRISTINE)):
        if text.count(anchor) != 1:
            _warn("makefile-compile gate: pristine %s anchor not found "
                  "exactly once in %s; leaving the staged driver "
                  "unchanged (fail closed)" % (label, path))
            return 0
    helper = (_MKC_HELPER.replace("__MKC_PINNED_SRC__", repr(str(pinned_src)))
              .replace("__MKC_EXPECTED_MAKE__", repr(verified_make_path()))
              .replace("__MKC_EXPECTED_EXE__", repr(str(expected_exe or ""))))
    if path.is_symlink():
        path.unlink()
    try:
        path.chmod(path.stat().st_mode | stat.S_IWUSR)
        text = text.replace(_MKC_INSERT_ANCHOR,
                            _MKC_INSERT_ANCHOR + helper, 1)
        text = text.replace(_MKC_SKIP_PRISTINE, _MKC_SKIP_GATED, 1)
        text = text.replace(_MKC_WRAP_PRISTINE, _MKC_WRAP_GATED, 1)
        text = text.replace(_MKC_MAKE_PRISTINE, _MKC_MAKE_GATED, 1)
        path.write_text(text, encoding="utf-8")
    except OSError as exc:
        _warn("makefile-compile gate: cannot rewrite %s: %s" % (path, exc))
        return 0
    return 1


def have_gdb_readelf():
    """Probe gdb/readelf presence (mirrors test.mk HAVE_GDB/HAVE_READELF)."""
    return bool(shutil.which("gdb")), bool(shutil.which("readelf"))


# Note [Serial ghc-config pre-warm for makefile tests]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Every test ``Makefile`` includes ``$(TOP)/mk/boilerplate.mk``, which
# builds ``$(TOP)/ghc-config/ghc-config`` on demand (``"$(TEST_HC)"
# $(EXTRA_HC_OPTS) --make -o $@ $<``) and generates a per-compiler
# ``$(TOP)/mk/<hash>_ghcconfig<sani>.mk`` config file via ``-include``
# (see :func:`ghc_config_mk_name` for the exact mirror of make's own
# ``sanitized_hc``/``test_hc_hash`` expansion).  The pinned 9.14.1
# tree's formula has no ``test_hc_hash`` component
# (``ghcconfig$(sanitized_hc).mk``; see
# :func:`ghc_config_mk_legacy_name`), so the pre-warm writes both
# names with identical bytes -- otherwise the file make actually
# reads stays missing however warm the hashed name is, and the first
# parallel wave rebuilds it racy on demand (a missing or torn
# ``mk`` leaves ``GhcDynamic`` unset, which selects
# ``ghcThWayFlags=-static`` and fails TH recipes with the
# ``AnnHelper.dyn_o`` link error; see Note [TH-way make variables
# for makefile tests] in :func:`th_way_make_env`).  On a fresh staged
# top (:func:`stage_writable_top` copies the read-only store tree per
# run) both artifacts are always missing at driver start, so the first
# parallel makefile tests race to build them: losers die with make
# exit 2 before their recipe runs, and winners capture the
# ``ghc --make`` ``[N of M] Compiling/Linking ghc-config`` progress
# chatter in the test's own stdout/stderr (split across racers, so
# repeated runs report the same tests as ``bad exit code``,
# ``bad stdout``, or ``bad stderr`` interchangeably).  Upstream CI is
# immune in steady state because its persistent tree already carries
# both artifacts.  :func:`prewarm_ghc_config` therefore builds both
# serially with the tree's own recipe semantics before the driver
# spawns, restoring the steady state deterministically; parallel makes
# then find everything up to date and stay silent.  Warming is scoped
# to a single-token absolute ``TEST_HC`` executable (native/stock
# lanes; jar-adapter commands and spaced paths keep today's behavior)
# and to writable tops, and it never weakens a test expectation: the
# commands are byte-identical to what make would run.  A skipped or
# failed warm-up warns and continues (the run then behaves exactly as
# before, and a deterministically broken toolchain still fails its
# makefile tests loudly, as upstream).
_GHC_CONFIG_HASH_TOOLS = ("openssl", "sha256sum", "shasum")

# Bound for the serial pre-warm subprocesses (see Note [Serial
# ghc-config pre-warm for makefile tests]): a single-module
# ``ghc --make`` plus one ``ghc-config`` run, far below any real
# driver timeout.
PREWARM_BUILD_TIMEOUT = 300
PREWARM_GEN_TIMEOUT = 120


def _ghc_config_hash_tool(path):
    """First hash tool in make's preference order, or ``""``.

    ``path`` is the ``PATH`` value make's own ``command -v`` probes
    see; mirrors the ``openssl``/``sha256sum``/``shasum`` chain in
    ``testsuite/mk/boilerplate.mk`` (``test_hc_hash``).  Every listed
    tool digests file bytes identically, so the choice only matters
    for the no-tool ``no_hash`` fallback.
    """
    for name in _GHC_CONFIG_HASH_TOOLS:
        if shutil.which(name, path=path):
            return name
    return ""


def _sanitize_hc_for_mk(test_hc):
    """Make-side ``sanitized_hc`` for a ``TEST_HC`` value.

    Doubled backslashes, then ``/``, then ``:``, then space become
    ``_``, in that order.  Note: make's ``\\`` pattern is two literal
    characters (it matches only doubled backslashes, as the
    make-oracle triad pins), so the Python mirror replaces the
    two-character sequence, never singles.
    """
    text = str(test_hc)
    return (text.replace("\\\\", "_").replace("/", "_")
            .replace(":", "_").replace(" ", "_"))


def ghc_config_mk_name(test_hc, path=None):
    """Per-compiler config ``mk`` filename from make's own rules.

    Mirrors ``sanitized_hc`` (see :func:`_sanitize_hc_for_mk`) and
    ``test_hc_hash`` (first 8 sha256 hex digits of the ``TEST_HC``
    file; ``no_hash`` when no hash tool
    is on ``PATH``; empty when hashing fails -- exactly what make's
    ``awk`` then yields).  ``path`` scopes the tool lookup (the driver
    child ``PATH``); ``None`` uses the ambient ``PATH``.
    """
    sani = _sanitize_hc_for_mk(test_hc)
    if not _ghc_config_hash_tool(path):
        return "no_hash_ghcconfig%s.mk" % sani
    try:
        with open(test_hc, "rb") as handle:
            digest = hashlib.sha256(handle.read()).hexdigest()[:8]
    except OSError:
        digest = ""
    return "%s_ghcconfig%s.mk" % (digest, sani)


def ghc_config_mk_legacy_name(test_hc):
    """Legacy (hash-free) config ``mk`` filename make may read.

    The pinned 9.14.1 ``testsuite/mk/boilerplate.mk`` computes
    ``ghc_config_mk`` as ``ghcconfig$(sanitized_hc).mk`` with NO
    ``test_hc_hash`` component (see Note [Serial ghc-config pre-warm
    for makefile tests]): warming only :func:`ghc_config_mk_name`
    leaves the file make actually ``-include``s missing, so the
    first parallel wave still builds it racy on demand.  Later trees
    may carry the hashed form, so the pre-warm writes both names
    (same bytes) and this helper names the legacy one.
    """
    return "ghcconfig%s.mk" % _sanitize_hc_for_mk(test_hc)


def th_way_make_env(facts):
    """TH-way make variables for makefile-test recipes (see Note below).

    Note [TH-way make variables for makefile tests]
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    Every test ``Makefile`` includes ``$(TOP)/mk/boilerplate.mk``,
    which derives ``ghcThWayFlags``/``ghciWayFlags``/``ghcPluginWayFlags``
    from the make variables ``$(GhcDynamic)``/``$(GhcProfiled)``
    (``GhcDynamic=YES`` selects ``-dynamic``, anything else selects
    ``-static``).  Those variables come only from the generated
    ``ghcconfig*.mk`` (probed from ``TEST_HC --info``) unless the
    environment provides them: ``?=` never overrides an imported
    environment binding, and a correct ``mk`` agrees with it anyway
    (same probe source), so exporting is behavior-preserving when the
    ``mk`` is healthy.  The stock 9.14.1 bindist GHC is itself
    host-dynamic (``GHC Dynamic: YES``), so per
    ``compiler/GHC/Linker/Deps.hs`` ``checkNonStdWay`` a normal-way
    (non-``-dynamic``) TH final-link against it demands the host-way
    object (``build_compunits/AnnHelper.dyn_o``): a recipe that ran
    with ``GhcDynamic`` unset (missing or torn on-demand ``mk`` under
    ``--threads 8``) builds static ``.o`` files only and dies with
    exactly ``cannot find object file
    'build_compunits/AnnHelper.dyn_o' while linking an interpreted
    expression`` (job-1278 normal + job-1279 optasm ``annth_compunits``
    /``annth_make``; solo runs pass because a lone make generates a
    correct ``mk`` and re-execs).  Exporting the probed facts here
    makes the make side agree with the driver side
    (``config.ghc_dynamic``/``config.ghc_th_way_flags=-dynamic``)
    deterministically, on fresh staged tops and whenever the pre-warm
    is skipped.  ``DYNAMIC_GHC_PROGRAMS`` is not part of this
    contract (absent from ``testsuite/mk/`` and the recipe), and
    ``TEST_HC_OPTS`` deliberately keeps traveling via the
    ``ghc_compiler_always_flags`` driver channel.
    """
    return {
        "GhcDynamic": "YES" if facts["ghc_dynamic"] else "NO",
        "GhcProfiled": "YES" if facts["compiler_profiled"] else "NO",
    }


def _mtime_or_missing(path):
    """``getmtime`` of ``path``, or ``-1.0`` when unreadable."""
    try:
        return os.path.getmtime(path)
    except OSError:
        return -1.0


def _prewarm_iconv_flags(builder):
    """Find the Darwin oracle's own Nix iconv for the native helper link.

    Note [w300 iconv resolver sibling fallback]: on split-oracle
    pixel lanes the shim's native companion is often a wrapper
    binary that does not itself link the oracle libiconv, so
    ``otool -L`` on it alone yields no flag and native C links die
    ``ld: library not found for -liconv``.  Probe the builder's
    same-toolchain siblings (``ghc``/``ghc-pkg`` beside it, and the
    oracle-root ``bin/`` pair for the ``e4-host-ghc`` layout) with
    the identical strict store-shape acceptance; the first match
    wins.  A wrapper/script sibling simply yields no lines (otool
    failure is skipped per candidate), and no guessed or system
    ``-L`` is ever emitted -- unresolved still falls back loud.
    """
    if sys.platform != "darwin" or not str(builder).startswith("/nix/store/"):
        return []
    bpath = Path(str(builder))
    cands = [bpath, bpath.parent / "ghc", bpath.parent / "ghc-pkg",
             bpath.parent.parent / "bin" / "ghc",
             bpath.parent.parent / "bin" / "ghc-pkg"]
    seen = set()
    for cand in cands:
        if str(cand) in seen or not cand.is_file() or cand.is_symlink():
            continue
        seen.add(str(cand))
        try:
            deps = subprocess.check_output(
                ["/usr/bin/otool", "-L", str(cand)], text=True,
                stderr=subprocess.DEVNULL, timeout=10)
        except (OSError, subprocess.SubprocessError):
            continue
        for line in deps.splitlines()[1:]:
            lib = Path(line.strip().split(" (", 1)[0])
            if (lib.name.startswith("libiconv.") and lib.name.endswith(".dylib")
                    and lib.parent.parent.parent == Path("/nix/store")
                    and (lib.parent / "libiconv.dylib").is_file()):
                return ["-L" + str(lib.parent)]
    return []


def prewarm_ghc_config(top, test_hc, env, build_hc=None):
    """Serially warm ``ghc-config`` + config mk; True when warm.

    ``top`` is the effective testsuite top (staged or checkout),
    ``test_hc`` the recipe ``TEST_HC`` string (naming the ``mk``
    files exactly as ``boilerplate.mk`` derives them), ``env`` the
    driver child environment (source of ``EXTRA_HC_OPTS`` and
    ``PATH``).  Builds ``<top>/ghc-config/ghc-config`` exactly as
    ``boilerplate.mk`` would (``TEST_HC`` + ``EXTRA_HC_OPTS`` words +
    ``--make -o <bin> <hs>``) when it is missing or older than its
    ``.hs``, then generates ``<top>/mk/<name>.mk`` (see
    :func:`ghc_config_mk_name`) by running the binary with
    ``TEST_HC`` exactly as the ``mk`` rule does (removing the file
    again when generation fails, as the rule does).  Returns True only
    when both artifacts exist and are up to date.  Scoped out (False,
    silently) for multi-token ``TEST_HC`` commands and non-absolute
    compilers; warns and returns False on any failure (fail open:
    the run then behaves exactly as before).

    ``build_hc`` overrides the compiler used for the build and
    generation steps (jar lanes per Note [Jar-lane make recipes need
    a single-token TEST_HC]: the recipe ``TEST_HC`` is a shimmed
    adapter command that cannot produce a runnable native binary, so
    the lane's native companion builds instead while the ``mk`` names
    still derive from ``test_hc``).  ``None`` keeps the historical
    single-compiler behavior byte-identical (native lanes).
    """
    hc = str(test_hc or "")
    if len(hc.split()) != 1:
        # Jar-adapter commands (``python -B <adapter>``) and spaced
        # paths: make's own unquoted hash probe cannot name the mk
        # file there, so leave the whole warm-up out of scope.
        return False
    builder = str(build_hc or test_hc or "")
    if len(builder.split()) != 1:
        return False
    if not (os.path.isabs(builder) and os.path.isfile(builder)
            and os.access(builder, os.X_OK)):
        return False
    top_path = Path(top) if top is not None else None
    if top_path is None or not top_path.is_dir():
        return False
    cfg_dir = top_path / "ghc-config"
    mk_dir = top_path / "mk"
    hs = cfg_dir / "ghc-config.hs"
    if not hs.is_file():
        _warn("skipping ghc-config pre-warm: no %s (makefile tests "
              "needing it fail as before)" % hs)
        return False
    # Note: a staged top keeps the store's 0555 mode on the top
    # directory itself (only children are owner-writable), so gate on
    # the artifact directories make actually writes -- not the top.
    if not (cfg_dir.is_dir() and os.access(str(cfg_dir), os.W_OK)
            and mk_dir.is_dir() and os.access(str(mk_dir), os.W_OK)):
        _warn("skipping ghc-config pre-warm: %s or %s not writable "
              "(makefile tests build it on demand as before)"
              % (cfg_dir, mk_dir))
        return False
    binary = cfg_dir / "ghc-config"
    extra = str((env or {}).get("EXTRA_HC_OPTS") or "").split()
    child = dict(env or os.environ)
    try:
        if (not binary.is_file()
                or _mtime_or_missing(hs) > _mtime_or_missing(binary)):
            # Keep the host library path out of TEST_HC and guest flags.
            link = _prewarm_iconv_flags(builder) if build_hc else []
            build = subprocess.run(
                [builder] + extra + link + ["--make", "-o", str(binary),
                                     str(hs)],
                cwd=str(cfg_dir), env=child, capture_output=True,
                text=True, timeout=PREWARM_BUILD_TIMEOUT, check=False)
            if build.returncode != 0 or not binary.is_file():
                _warn("ghc-config pre-warm build failed (rc=%d): %s%s "
                      "(makefile tests build it on demand as before)"
                      % (build.returncode, build.stdout, build.stderr))
                return False
        mk_names = [ghc_config_mk_name(hc, child.get("PATH", ""))]
        legacy = ghc_config_mk_legacy_name(hc)
        if legacy not in mk_names:
            # The pinned-tree formula make actually reads (see
            # :func:`ghc_config_mk_legacy_name`); warming it too keeps
            # in-run makes from rebuilding it racy on demand.
            mk_names.append(legacy)
        mk_files = [top_path / "mk" / name for name in mk_names]
        if any(not mk_file.is_file()
               or _mtime_or_missing(binary) > _mtime_or_missing(mk_file)
               for mk_file in mk_files):
            gen = subprocess.run(
                [str(binary), builder], cwd=str(cfg_dir), env=child,
                capture_output=True, text=True,
                timeout=PREWARM_GEN_TIMEOUT, check=False)
            if gen.returncode != 0:
                _warn("ghc-config pre-warm generation failed (rc=%d): "
                      "%s%s (makefile tests generate it on demand as "
                      "before)" % (gen.returncode, gen.stdout,
                                    gen.stderr))
                return False
            for mk_file in mk_files:
                if (mk_file.is_file()
                        and _mtime_or_missing(binary)
                        <= _mtime_or_missing(mk_file)):
                    continue
                tmp = mk_file.parent / (mk_file.name + ".prewarm-%d" % os.getpid())
                try:
                    tmp.write_text(gen.stdout, encoding="utf-8")
                    os.replace(tmp, mk_file)
                except OSError as exc:
                    try:
                        tmp.unlink()
                    except OSError:
                        pass
                    _warn("ghc-config pre-warm cannot write %s: %s "
                          "(makefile tests generate it on demand as before)"
                          % (mk_file, exc))
                    return False
    except (OSError, subprocess.SubprocessError) as exc:
        _warn("ghc-config pre-warm failed: %s (makefile tests build "
              "it on demand as before)" % exc)
        return False
    return True


# Note [Interpreter-debug capability probe]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Makefile tests that drive the interpreter (``"<TEST_HC>" ... --run ...
# +RTS -Di -RTS``, ``--interactive`` sessions with ``-D`` flags) need a
# TEST_HC binary whose own linked RTS is a DEBUG RTS: ``-D`` flags are
# ``DEBUG_BUILD_ONLY`` (see ``rts/RtsFlags.c``), so a non-debug binary
# refuses them with ``the flag -Di requires the program to be built
# with -debug`` (recipe rc 1, make Error 1, driver ``[bad exit code
# (2)]``).  In-tree builds link such a binary, but release bindists
# (e.g. stock 9.14.1) do not -- while ``config.debug_rts`` (probed from
# ``<hc> --info`` ``RTS ways``) only proves the debug RTS *libraries*
# exist for compiled ``-debug`` programs, never that the compiler
# binary itself accepts ``-D`` flags in ``--run``/``--interactive``
# sessions (upstream ``testlib.py`` carries the same conflation; see
# its FIXME on the neighboring requirement).  Probing the effective
# TEST_HC once up front turns that opaque per-test exit-2 into one
# loud actionable warning naming the binary.  The probe is fail-open
# (warn and continue): it never skips or alters any test, runs only
# for single-token absolute executables in a fresh temp dir, and a
# deterministically broken toolchain still fails its tests loudly, as
# before.
INTERP_DEBUG_PROBE_TIMEOUT = 120

# Fragment a non-debug ``ghc`` binary prints when refusing ``-D`` RTS
# flags (stable across the refusal path; matched as a substring only
# for the warning text, never for control flow).
_DEBUG_RTS_REFUSAL_MARK = "requires the program to be built with -debug"

_INTERP_DEBUG_PROBE_PROGRAM = 'main = putStrLn "jvm-ghc-interp-debug-probe-ok"\n'


def compiler_binary_has_debug_rts(hc, timeout=INTERP_DEBUG_PROBE_TIMEOUT):
    """True when ``<hc> --run`` accepts ``-D`` RTS flags (fail-open).

    Runs a trivial ``--run`` program with ``+RTS -Ds -RTS`` (the
    cheapest ``DEBUG_BUILD_ONLY`` flag; ``-Di`` exercises the same
    gate with a far larger trace) in a fresh temp dir and reports
    whether the session ran.  Scoped out (silent ``False``) for
    multi-token commands and non-absolute/missing/non-executable
    compilers.  Never raises: timeouts, crashes, and refusals all
    report ``False`` (the caller warns), so a broken probe toolchain
    keeps today's behavior.
    """
    if not (isinstance(hc, str) and hc and len(hc.split()) == 1
            and os.path.isabs(hc) and os.path.isfile(hc)
            and os.access(hc, os.X_OK)):
        return False
    try:
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-interp-debug-probe-") as tmp:
            hs = Path(tmp) / "InterpDebugProbe.hs"
            hs.write_text(_INTERP_DEBUG_PROBE_PROGRAM, encoding="utf-8")
            proc = subprocess.run(
                [hc, "--run", str(hs), "+RTS", "-Ds", "-RTS"],
                cwd=tmp, capture_output=True, text=True,
                timeout=timeout, check=False)
    except (OSError, subprocess.SubprocessError):
        return False
    return (proc.returncode == 0
            and "jvm-ghc-interp-debug-probe-ok" in proc.stdout)


def have_fast_bignum(ghc_pkg, libdir):
    """Mirror test.mk BIGNUM_GMP: True iff ghc-bignum exposes GMP modules.

    Adapter runs carry no package db (``ghc_pkg == ""``); honestly
    ``False`` without spawning a probe.
    """
    if not ghc_pkg:
        return False
    try:
        proc = subprocess.run(
            [ghc_pkg, "--global-package-db",
             str(Path(libdir) / "package.conf.d"),
             "field", "ghc-bignum", "exposed-modules"],
            capture_output=True, text=True, timeout=120, check=False)
    except (OSError, subprocess.SubprocessError):
        return False
    out = proc.stdout if proc.returncode == 0 else ""
    if "GMP" not in out:
        # Fall back to the default package db (relocatable installs).
        try:
            proc = subprocess.run(
                [ghc_pkg, "field", "ghc-bignum", "exposed-modules"],
                capture_output=True, text=True, timeout=120, check=False)
        except (OSError, subprocess.SubprocessError):
            return False
        out = proc.stdout if proc.returncode == 0 else ""
    return "GMP" in out


def validate_ghc_src(ghc_src, *, require_utils=False, config_file=None):
    """Fail closed unless ``ghc_src`` is a usable GHC source tree.

    Always required: ``testsuite/driver/runtests.py`` (plus the
    default driver config ``testsuite/config/ghc`` when no explicit
    ``config_file`` is given; an explicit file is checked by the
    caller instead).  With ``require_utils`` (``--use-test-mk``) the
    tree must additionally carry ``testsuite/tests/`` and ``utils/``:
    perf/ghc-api tests copy ``extra_files`` from outside
    ``testsuite/`` (e.g. ``T23103`` copies
    ``../../../../../utils/check-exact/ExactPrint.hs``), and a
    testsuite-only checkout framework-fails every such test with
    ``extra_file does not exist``.  Returns the ``Path`` unchanged.
    """
    src = Path(ghc_src)
    driver = src / "testsuite" / "driver" / "runtests.py"
    if not driver.is_file():
        raise SystemExit("no upstream driver at %s" % driver)
    if config_file is None:
        config = src / "testsuite" / "config" / "ghc"
        if not config.is_file():
            raise SystemExit("no driver config file at %s (pass "
                             "--config-file or set $CONFIG)" % config)
    if require_utils:
        tests = src / "testsuite" / "tests"
        if not tests.is_dir():
            raise SystemExit(
                "no testsuite/tests at %s: --use-test-mk needs the "
                "full GHC source tree" % tests)
        if not (src / "utils").is_dir():
            raise SystemExit(
                "no utils/ at %s: --use-test-mk needs the full GHC "
                "source tree (perf/ghc-api tests copy extra_files "
                "such as utils/check-exact/ExactPrint.hs from outside "
                "testsuite/; a testsuite-only checkout fails them "
                "with 'extra_file does not exist')" % (src / "utils"))
    return src


# Note [Foreign testsuite tree guard]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Lane 113 incident: unmodified ``stock`` GHC 9.14.1 was accidentally
# run against the ``stable-ghc-9.14`` ``testsuite/`` tree, which
# contains ~25 post-9.14.1 regression tests (``T26465*``, ``T26537``,
# ``T26681``, ``prog-mhu005*``, ...) absent from stock 9.14.1,
# producing ~25 false version-skew failures.  The guard below fails
# closed (non-zero exit, actionable diagnostic) whenever the compiler
# under test (``--hc``) and the testsuite tree (``--ghc-src``) do not
# belong to the same release, before anything stages or runs:
#
# * the compiler identity comes from ``<hc> --numeric-version`` and
#   ``<hc> --info`` (``Project version`` / ``Project Git commit id``),
#   captured into the probed facts by :func:`probe_compiler` (native)
#   or :func:`probe_adapter_info` (JVM wrapper route, whose pinned
#   frontend version the adapter reports);
# * the ``--target`` class decides the strictness: ``stock`` /
#   ``stock-ghc-oracle`` demand the EXACT same release (a stock
#   bindist must run the stock tree), as does ``stock-stable-ghc``
#   (see :data:`PINNED_NATIVE_EXACT_TARGETS`: the Nix-built stable
#   oracle embeds release-exact library paths and panic strings, so
#   waving a neighboring patch through merely records skew as
#   unexpected failures); every other target (``ghc-ng-*``,
#   ``temurin-*``, ``graal-*``, legacy ``jvm*``) demands only the
#   same major.minor (a JVM wrapper run against its pinned
#   ``stable-ghc-9.14`` tree keeps working seamlessly: same 9.14
#   frontend, no patch check);
# * the tree identity comes from ``configure.ac`` (``AC_INIT``) or the
#   ``VERSION`` file, plus the git ``HEAD`` commit when ``.git`` is
#   present, plus known post-9.14.1 sentinel tests below;
# * ``--allow-foreign-testsuite`` is the explicit opt-in for
#   intentional cross-tree diagnostic comparisons: it logs a loud
#   warning and the returned record carries
#   ``foreign_testsuite_override=True`` instead of refusing.
STOCK_EXACT_TARGETS = frozenset({"stock", "stock-ghc-oracle"})

# Note [stock-stable-ghc exact release, stock-only sentinels]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``stock-stable-ghc`` is a pinned native NCG oracle built from its
# own tree (``ghc-src`` ``stable-haskell/ghc``), exactly like
# ``stock``: its installed libraries embed release-exact source
# paths (ghc-internal built with a Cabal package-root ``src/...``
# layout, not the Hadrian tree-root ``libraries/...`` layout) and
# its panic strings name its own ``9.14`` release, so running a
# neighboring patch tree (stock ``9.14.1``) can only record skew as
# unexpected failures (the job-1005 ``normal`` shape: ~20
# ``HasCallStack backtrace`` path mismatches plus ``ghc-9.14`` vs
# ``ghc-9.14.1`` panics).  It therefore joins the exact-release
# discipline below.  The post-9.14.1 sentinel policing stays
# stock-only: the pinned stable branch legitimately carries tests
# newer than its ``9.14`` compiler (``T26465b`` is present at the
# pin), so sentinel presence proves nothing about a
# ``stock-stable-ghc`` tree/compiler mismatch.
PINNED_NATIVE_EXACT_TARGETS = STOCK_EXACT_TARGETS | {"stock-stable-ghc"}


def _known_commit_id(value):
    """True when a commit identity is a real git hash (else absent).

    Nix-built oracles report the literal ``GIT_COMMIT_ID``
    placeholder when the build system's git-env wiring is skipped;
    comparing that placeholder against a real tree ``HEAD`` can only
    false-refuse, so it (and any other non-hex token) means "no
    commit exposed" and the commit check is skipped exactly like an
    absent ``.git``.  Real identities are full git hashes (40 hex
    sha1, tolerating 64 hex sha256).
    """
    return bool(re.fullmatch(r"[0-9a-fA-F]{40,64}",
                             str(value or "").strip()))

# Post-9.14.1 regression tests proving a tree is newer than stock
# 9.14.1 (see Note above): exact tree-relative paths plus filename
# prefixes scanned under ``testsuite/tests`` (a stock 9.14.1 tree
# owns none of these names; ticket-numbered and ``prog-mhu*`` names
# never predate the release they were filed against).
FOREIGN_TESTSUITE_SENTINELS = frozenset({
    "testsuite/tests/patsyn/should_compile/T26465b.hs",
    "testsuite/tests/ghci/prog-mhu005",
})
FOREIGN_TESTSUITE_SENTINEL_PREFIXES = frozenset({
    "T26465", "T26537", "T26681", "prog-mhu005",
})

# Note [GHC-identifying AC_INIT]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The ``configure.ac`` version is only the tree release when the
# ``AC_INIT`` package name identifies the GHC project itself
# (upstream: ``The Glorious Glasgow Haskell Compilation System``).
# Builder/wrapper stubs (the stable-haskell ``ghc-builder`` stub
# declares ``AC_INIT([ghc-builder], [0.1.0], ...)`` and carries the
# release in a ``--with-project-version`` default instead) report a
# build-system version, not the compiler release: trusting it would
# identify the pinned stable tree as release ``0.1.0`` and refuse
# the compiler's own tree as foreign.  The regex therefore captures
# the name; :func:`compiler_tree_version` only trusts a name
# containing ``glasgow`` and otherwise falls through to ``VERSION``
# (failing closed when nothing names a GHC release).
_AC_INIT_GLASGOW_MARKER = "glasgow"
_VERSION_RE = re.compile(r"(\d+)\.(\d+)(?:\.(\d+))?")
_AC_INIT_RE = re.compile(
    r"AC_INIT\(\s*\[([^\]]*)\]\s*,\s*\[([0-9]+\.[0-9]+(?:\.[0-9]+)?)\]")


def _parse_ghc_version(text):
    """Parse ``X.Y[.Z]`` into ``(major, minor, patch)`` (patch ``0``).

    Returns ``None`` when the text carries no parseable release.
    """
    match = _VERSION_RE.search(str(text or ""))
    if match is None:
        return None
    return (int(match.group(1)), int(match.group(2)),
            int(match.group(3) or 0))


def compiler_tree_version(ghc_src):
    """Tree release ``((major, minor, patch), raw, source)``.

    Reads ``configure.ac`` (``AC_INIT``) first, then the ``VERSION``
    file.  Fails closed (``SystemExit``) when neither yields a
    version: running a version-unidentifiable tree can never be
    proven version-matched.  See Note [GHC-identifying AC_INIT]: a
    non-GHC ``AC_INIT`` name is recorded for the diagnostic but its
    version is never trusted.
    """
    src = Path(ghc_src)
    configure = src / "configure.ac"
    try:
        text = configure.read_text(encoding="utf-8")
    except OSError:
        text = ""
    stub_note = ""
    if text:
        match = _AC_INIT_RE.search(text)
        if match is not None:
            if _AC_INIT_GLASGOW_MARKER in match.group(1).lower():
                parsed = _parse_ghc_version(match.group(2))
                if parsed is not None:
                    return parsed, match.group(2), "configure.ac"
            else:
                stub_note = ("; %s declares AC_INIT([%s], [%s]), "
                             "which names no GHC release"
                             % (configure, match.group(1).strip(),
                                match.group(2)))
    version_file = src / "VERSION"
    try:
        raw = version_file.read_text(encoding="utf-8").strip().split()
    except OSError:
        raw = []
    if raw:
        parsed = _parse_ghc_version(raw[0])
        if parsed is not None and _VERSION_RE.fullmatch(raw[0].strip()):
            return parsed, raw[0].strip(), "VERSION"
    raise SystemExit(
        "cannot determine testsuite tree version: no readable GHC "
        "release in %s nor %s%s (pass the matching --ghc-src tree "
        "for the compiler under test, or override explicitly with "
        "--allow-foreign-testsuite)" % (configure, version_file,
                                         stub_note))


def tree_head_commit(ghc_src):
    """Tree git ``HEAD`` commit hash, or ``""`` when unavailable.

    Reads ``.git/HEAD`` (resolving ``ref:`` pointers to the ref
    file); a store checkout without ``.git`` (or an unreadable one)
    honestly reports ``""`` and the guard skips the commit check
    rather than inventing an identity.
    """
    head = Path(ghc_src) / ".git" / "HEAD"
    try:
        text = head.read_text(encoding="utf-8").strip()
    except OSError:
        return ""
    if text.startswith("ref:"):
        try:
            ref = (Path(ghc_src) / ".git"
                   / text[4:].strip()).read_text(encoding="utf-8").strip()
        except OSError:
            return ""
        return ref.split()[0] if ref.split() else ""
    return text.split()[0] if text.split() else ""


def testsuite_sentinels_present(ghc_src):
    """Sorted post-9.14.1 sentinel markers found under ``ghc_src``.

    Exact :data:`FOREIGN_TESTSUITE_SENTINELS` paths (file or
    directory) plus any ``testsuite/tests`` entry whose basename
    starts with a :data:`FOREIGN_TESTSUITE_SENTINEL_PREFIXES`
    prefix.  Returns ``[]`` for a clean (matching-era) tree.
    """
    src = Path(ghc_src)
    found = set()
    for rel in FOREIGN_TESTSUITE_SENTINELS:
        if os.path.lexists(str(src / rel)):
            found.add(rel)
    tests = src / "testsuite" / "tests"
    if tests.is_dir():
        for root, dirs, files in os.walk(tests):
            for name in dirs + files:
                for prefix in FOREIGN_TESTSUITE_SENTINEL_PREFIXES:
                    if name.startswith(prefix):
                        found.add(os.path.join(
                            os.path.relpath(root, str(src)), name))
                        break
    return sorted(found)


def verify_testsuite_tree_matches_compiler(hc, ghc_src, target, *,
                                           allow_foreign=False,
                                           facts=None, python=None):
    """Fail closed unless ``ghc_src`` is the compiler's own testsuite tree.

    ``facts`` is the :func:`probe_compiler_for_target` dict (probed
    when omitted); it must carry ``ghc_numeric_version`` (and
    preferably ``project_commit``).  The tree must exist as a
    ``testsuite/`` checkout with a readable release identity (see
    :func:`compiler_tree_version`); then:

    * major.minor must match for every target;
    * ``stock`` / ``stock-ghc-oracle`` additionally demand the exact
      patch release, equal git commits (when both sides expose a
      real hash; the ``GIT_COMMIT_ID`` placeholder counts as
      absent), and no post-9.14.1 sentinel tests for compilers at
      or before 9.14.1 (the Lane 113 incident shape);
    * ``stock-stable-ghc`` (see Note [stock-stable-ghc exact
      release, stock-only sentinels]) joins the exact patch-release
      and commit discipline, without the sentinel policing.

    Returns the match record (compiler/tree versions, commits,
    sentinels, ``foreign_testsuite_override``).  On mismatch raises
    ``SystemExit`` naming the expected ``--ghc-src`` and the
    ``--allow-foreign-testsuite`` override; with ``allow_foreign``
    set, logs a loud warning and returns the record with
    ``foreign_testsuite_override=True`` instead.
    """
    if facts is None:
        facts = probe_compiler_for_target(
            hc, target, python or sys.executable)
    numeric = str(facts.get("ghc_numeric_version") or "").strip()
    compiler_version = _parse_ghc_version(numeric)
    if compiler_version is None:
        raise SystemExit(
            "cannot determine compiler version identity for %s "
            "(no ghc_numeric_version in probed facts; pass the "
            "matching --ghc-src tree for the compiler under test, "
            "or override explicitly with --allow-foreign-testsuite)"
            % (hc,))
    src = Path(ghc_src)
    if not (src / "testsuite").is_dir():
        raise SystemExit(
            "no testsuite tree at %s (pass the matching --ghc-src "
            "tree for the compiler under test, or override "
            "explicitly with --allow-foreign-testsuite)"
            % (src / "testsuite",))
    tree_version, tree_raw, tree_source = compiler_tree_version(ghc_src)
    compiler_commit = str(facts.get("project_commit") or "").strip()
    tree_commit = tree_head_commit(ghc_src)
    sentinels = (testsuite_sentinels_present(ghc_src)
                 if target in STOCK_EXACT_TARGETS else [])
    # Raw release spellings for diagnostics (a compiler reporting
    # "9.14" must read as "9.14", never as normalized "9.14.0").
    compiler_label = "%d.%d.%d" % compiler_version
    problems = []
    if compiler_version[:2] != tree_version[:2]:
        problems.append(
            "major.minor mismatch: compiler %s is GHC %s but the "
            "--ghc-src tree is GHC %s (%s %s)" % (
                hc, numeric, tree_raw, tree_source, ghc_src))
    elif target in PINNED_NATIVE_EXACT_TARGETS:
        if compiler_version != tree_version:
            if target in STOCK_EXACT_TARGETS:
                problems.append(
                    "stock patch mismatch: unmodified stock compiler %s "
                    "is GHC %s but the --ghc-src tree is GHC %s (%s); "
                    "a stock release must run its own tree" % (
                        hc, numeric, tree_raw, tree_source))
            else:
                problems.append(
                    "pinned-oracle patch mismatch: %s compiler %s "
                    "is GHC %s but the --ghc-src tree is GHC %s (%s); "
                    "a pinned native oracle must run its own tree (its "
                    "embedded library paths and panic strings are "
                    "release-exact)" % (
                        target, hc, numeric, tree_raw, tree_source))
        if (compiler_commit and tree_commit
                and compiler_commit != tree_commit
                and _known_commit_id(compiler_commit)):
            problems.append(
                "commit mismatch: compiler %s reports Project Git "
                "commit id %s but the --ghc-src tree HEAD is %s; "
                "a stock release must run its own tree" % (
                    hc, compiler_commit, tree_commit))
        if sentinels and compiler_version <= (9, 14, 1):
            problems.append(
                "post-9.14.1 tests present in a stock %s tree: %s "
                "(these tests do not exist in stock %s; the tree is "
                "newer than the compiler)" % (
                    numeric, ", ".join(sentinels[:8])
                    + (" (and %d more)" % (len(sentinels) - 8)
                       if len(sentinels) > 8 else ""),
                    numeric))
    record = {
        "compiler": str(hc),
        "target": target,
        "compiler_version": compiler_label,
        "compiler_commit": compiler_commit,
        "tree": str(ghc_src),
        "tree_version": "%d.%d.%d" % tree_version,
        "tree_source": tree_source,
        "tree_commit": tree_commit,
        "sentinels": sentinels,
        "foreign_testsuite_override": False,
    }
    if not problems:
        return record
    detail = "; ".join(problems)
    if allow_foreign:
        _warn("allowing foreign testsuite tree "
              "(foreign_testsuite_override=True): %s; cross-tree "
              "diagnostic comparison only" % detail)
        record["foreign_testsuite_override"] = True
        return record
    raise SystemExit(
        "refusing foreign testsuite tree: %s (pass the matching "
        "--ghc-src tree for %s, or override explicitly with "
        "--allow-foreign-testsuite)" % (detail, hc))


def resolve_test_cc(explicit=None):
    """C compiler for makefile recipes (``TEST_CC``), or ``""``.

    Precedence is the explicit ``--test-cc`` flag, then ``$CC`` (the
    ``nix-ci.yml`` ``${CC:-cc}`` spelling), then ``cc`` on ``PATH``.
    ``""`` leaves ``TEST_CC`` unset for the child (recipes that need a
    C compiler then fail loudly instead of running under a surprise
    default).
    """
    if explicit:
        return explicit
    env_cc = os.environ.get("CC") or ""
    if env_cc:
        return env_cc
    return shutil.which("cc") or ""


_AR_ATFILE_SETTING_RE = re.compile(
    r'\(\s*"ar supports at file"\s*,\s*"([^"]*)"\s*\)')


def ar_supports_atfile(libdir):
    """True when the compiler under test demands an ``@file`` archiver.

    Reads ``("ar supports at file","YES")`` from the installed
    ``<libdir>/settings`` file (the same source ``ghc --info``
    summarizes).  ``False`` on ``"NO"``, and ``False`` when there is
    no libdir (jar-backend adapter runs) or the settings file is
    missing, unreadable, or corrupt: a best-effort probe that never
    fails a run (see :func:`resolve_ar`).
    """
    if not libdir:
        return False
    try:
        text = Path(libdir, "settings").read_text(encoding="utf-8",
                                                  errors="replace")
    except OSError:
        return False
    match = _AR_ATFILE_SETTING_RE.search(text)
    if not match:
        return False
    return match.group(1).strip().upper() == "YES"


def _rsp_capable_ar():
    """First ``@file``-capable archiver, or ``""``.

    ``llvm-ar`` first, else a non-system ``ar``.  Apple's
    ``/usr/bin/ar`` rejects ``@file.rsp`` response files, so on macOS
    only non-SIP binaries qualify (a Nix ``llvm-ar`` or the Nix
    ``cctools`` wrapper ``ar`` on ``PATH``/the Nix profile dirs);
    elsewhere ``_which_non_sip`` degrades to the first ``llvm-ar``
    or ``ar`` on ``PATH`` (GNU ``ar`` answers ``@file``).
    """
    return _which_non_sip(("llvm-ar", "ar"))


def resolve_ar(libdir=""):
    """Archiver for makefile recipes (``AR``), or ``""``.

    Explicit ``$AR`` wins (trusted as-is; a loud warning names it
    when the compiler's settings demand ``@file`` but ``$AR`` is a
    SIP-gated system ``ar``).  Otherwise, when
    ``("ar supports at file","YES")`` (see
    :func:`ar_supports_atfile`), the first ``@file``-capable
    archiver; a missing capable tool warns loudly and falls back to
    ``ar`` on ``PATH`` (fail-open: ``plugins``/``cabal``/``bkpcabal``
    recipes fail loudly at the recipe instead of running under a
    silently wrong default).  ``""`` leaves ``AR`` unset for the
    child (recipes needing an archiver, e.g. ``rts/T11788``, then
    fail loudly at the recipe instead of running under a surprise
    default).
    """
    env_ar = os.environ.get("AR") or ""
    if env_ar:
        if ar_supports_atfile(libdir) and _is_sip_gated(env_ar):
            _warn("explicit $AR=%r is SIP-gated (Apple system ar rejects "
                  "@file.rsp response files but the compiler demands "
                  "them): plugins/cabal/bkpcabal recipes invoking plain "
                  "`ar` will fail (point $AR at llvm-ar or a Nix ar, or "
                  "unset $AR for auto-resolution)" % (env_ar,))
        return env_ar
    if ar_supports_atfile(libdir):
        capable = _rsp_capable_ar()
        if capable:
            return capable
        _warn("no @file-capable archiver (llvm-ar or non-system ar) on "
              "PATH or the Nix dirs, but the compiler demands @file "
              "response files: falling back to `ar` on PATH "
              "(plugins/cabal recipes fail loudly if it is Apple's "
              "/usr/bin/ar)")
    return shutil.which("ar") or ""


def child_path_bindirs(*, hc, ghc_pkg, timeout_prog, hsc2hs, unlit,
                       runghc, ar_prog):
    """Ordered tool bindirs prepended to the driver child ``PATH``.

    The resolved archiver's bindir leads so plain ``ar`` invocations
    (``ghc``/``cabal`` subprocesses honor ``$AR`` but also exec a
    bare ``ar``) resolve to the ``@file``-capable tool instead of
    Apple's ``/usr/bin/ar``; the compiler/tool bindirs follow in the
    historical order.  Empty entries contribute nothing;
    de-duplication against the inherited ``PATH`` happens at assembly
    in :func:`main`.
    """
    ordered = (ar_prog, hc, ghc_pkg, timeout_prog, hsc2hs, unlit,
               runghc)
    return [str(Path(p).parent) for p in ordered if p]


# Note [w303 helper-tool PATH and locale parity]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream Hadrian/test.mk runs inherit a full developer PATH plus an
# ambient UTF-8 locale, so tests spawning bare helpers (``cat`` in
# T1780, ``head -n 1`` in T4889, ``sleep`` in T8343, ``sleep 1 |`` as
# hReady002's cmd_prefix, ``sh``-spawned self-runs in
# hWaitForInput-accurate-stdin) resolve them, and a ``sleep`` holding
# a stdin pipe open keeps semantics the test names.  The pixel lanes
# instead export nix-only PATHs (remote bootstrap pins single-nix-tool
# bindirs), so the driver child env froze a PATH with no helper
# directory at all: spawn failed (exit 1) or the prefix pipe closed
# early (EOF where "no data yet" was expected).  ``helper_tool_bindirs``
# therefore resolves each helper through the ambient PATH, then the
# Nix tool dirs (whose subpath the jar runtime sandbox permits
# executing, unlike ``/bin``), and ``child_path_string`` appends the
# system dirs last so helpers resolve even on an empty ambient PATH
# while pinned tool bindirs still lead.  ``pin_utf8_locale`` fills
# C.UTF-8 only when the caller set neither LANG nor LC_ALL; an
# explicit locale is never overridden.  No test, golden, or expected
# output is altered: this only restores the environment upstream
# assumes.
HELPER_TOOL_NAMES = ("cat", "head", "sleep")
SYSTEM_PATH_DIRS = ("/usr/bin", "/bin")


def helper_tool_bindirs(env=None):
    """Ordered bindirs resolving ``cat``/``head``/``sleep``, else ``[]``.

    Probes the ``PATH`` in ``env`` (default ``os.environ``), then
    ``_NIX_TOOL_DIRS``, per helper in :data:`HELPER_TOOL_NAMES` order;
    each bindir appears once, at its first resolution.
    """
    env = os.environ if env is None else env
    search = [d for d in str(env.get("PATH", "")).split(os.pathsep) if d]
    seen_dirs = set(search)
    for extra in _NIX_TOOL_DIRS:
        if extra not in seen_dirs:
            seen_dirs.add(extra)
            search.append(extra)
    out, seen = [], set()
    for name in HELPER_TOOL_NAMES:
        for directory in search:
            if _executable(os.path.join(directory, name)):
                if directory not in seen:
                    seen.add(directory)
                    out.append(directory)
                break
    return out


def child_path_string(tool_dirs, helper_dirs, ambient_path,
                      system_dirs=SYSTEM_PATH_DIRS):
    """Assemble the driver child ``PATH``: tools, helpers, ambient, system.

    Empty entries drop out; first occurrence wins so pinned tool
    bindirs keep their historical lead over every later source.
    """
    ordered = (list(tool_dirs) + list(helper_dirs)
               + str(ambient_path or "").split(os.pathsep)
               + list(system_dirs))
    seen, out = set(), []
    for entry in ordered:
        if entry and entry not in seen:
            seen.add(entry)
            out.append(entry)
    return os.pathsep.join(out)


def pin_utf8_locale(env):
    """Pin ``LANG``/``LC_ALL`` to C.UTF-8 iff the caller set neither.

    Returns True when pinned; an explicit value in either key is
    the caller's choice and is preserved verbatim (False).
    """
    if env.get("LC_ALL") or env.get("LANG"):
        return False
    env["LANG"] = "C.UTF-8"
    env["LC_ALL"] = "C.UTF-8"
    return True


def maybe_warn_test_cc_gap(test_cc):
    """Warn (fail-open) when no C compiler resolved for makefile tests.

    Mirrors :func:`maybe_warn_make_gap`: without ``TEST_CC`` in the
    driver child environment every ``$(TEST_CC)`` recipe (``rts``
    ``exec_signals*``, ``T13617``, ``Capi_*``) fails opaquely.
    Returns True when warned.
    """
    if test_cc:
        return False
    _warn("no C compiler resolved ($CC unset and no cc on PATH): "
          "recipes using $(TEST_CC) fail (export CC=cc, or install "
          "a C compiler)")
    return True


# Hostile package-environment keys scrubbed from the driver child
# environment (see Note [Hermetic makefile-test child env] below).
_SCRUBBED_PACKAGE_ENV_KEYS = ("GHC_PACKAGE_PATH", "GHC_ENVIRONMENT")


def scrub_hostile_package_env(env):
    """Remove hostile package keys from the child env; count removed.

    Returns the number of keys removed (``0`` when already clean).
    The caller warns once when anything was scrubbed.  Never raises:
    a missing key is simply already clean.
    """
    removed = 0
    for key in _SCRUBBED_PACKAGE_ENV_KEYS:
        if env.pop(key, None) is not None:
            removed += 1
    return removed


def test_mk_env_bundle(*, test_hc, ghc_pkg, hp2ps, hpc, runghc, test_cc,
                       always_flags, skip_perf_tests):
    """The ``nix-ci.yml``/``test.mk`` child-env recipe as pairs.

    ``TEST_HC``/``GHC_PKG``/``HP2PS_ABS``/``HPC``/``RUNGHC``/``TEST_CC``/
    ``TEST_HC_OPTS`` mirror the ``make -C testsuite/tests test``
    invocation (empty tools stay empty: the caller leaves them
    unexported so recipes fail loudly instead of running under a
    version-skewed substitute); ``SKIP_PERF_TESTS=YES`` is present
    exactly when perf tests are skipped.  The same pairs feed
    ``--dry-run`` output and the real child env, so the printed recipe
    is the executed recipe: ``TEST_HC_OPTS`` (the validated
    ``ghc_compiler_always_flags`` string) is exported verbatim into
    the driver child env, exactly as ``test.mk`` exports it for its
    sub-makes (see Note [TEST_HC_OPTS parity for makefile recipes
    (w256-03)]).  (``TEST_HC`` alone differs: the child env carries
    the single-token recipe shim from
    :func:`test_hc_shim_for_make` while the bundle keeps the
    multi-token driver channel.)
    """
    bundle = [
        ("TEST_HC", test_hc),
        ("GHC_PKG", ghc_pkg),
        ("HP2PS_ABS", hp2ps or ""),
        ("HPC", hpc or ""),
        ("RUNGHC", runghc or ""),
        ("TEST_CC", test_cc or ""),
        ("TEST_HC_OPTS", always_flags),
    ]
    if skip_perf_tests:
        bundle.append(("SKIP_PERF_TESTS", "YES"))
    return bundle


# Note [TEST_HC_OPTS parity for makefile recipes (w256-03)]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The w256 ``[pre_cmd failed: 2]`` cluster (``T4198``, ``T2615``,
# ``process007``, ``process011``, ``multipleHomeUnits_o-files``,
# ``size_hello_obj`` with ``FileNotFoundError: .../size_hello_obj.o``
# in stats, ``size_hello_artifact_gzip``,
# ``size_hello_unicode_gzip``) matches a recipe/stats flag split in
# the driver child environment this runner assembles: every
# ``pre_cmd``/``makefile_test`` recipe re-enters make, and upstream
# ``testsuite/mk/test.mk`` exports ``TEST_HC_OPTS`` for those
# sub-makes, but the runner never set it -- the ``--dry-run`` bundle
# advertised ``TEST_HC_OPTS=<validated always_flags>`` while the real
# child env inherited the worker's ambient ``TEST_HC_OPTS`` verbatim
# (unvalidated: the :func:`validate_always_flags_for_multimod` gate
# only sees the driver ``-e ghc_compiler_always_flags=`` channel).
# A stale worker value (e.g. an ``-o``/``-odir``/``-outputdir``
# spelling, or flags from another toolchain) then compiles each
# recipe differently from the driver: make exits 2 (``[pre_cmd
# failed: 2]``) or the ``.o`` lands outside the test directory so the
# stats phase dies with ``FileNotFoundError`` on the expected
# artifact.  :func:`resolve_recipe_test_hc_opts` therefore exports the
# composed, validated ``always_flags`` string (the same value the
# driver channel and the ``--dry-run`` bundle already carry) into the
# child env, warning once when a divergent inherited value is
# replaced (same stale-env discipline as ``$GHC_PKG``/``$HSC2HS``/
# ``$RUNGHC`` in :func:`resolve_ghc_pkg` et al.; the documented extra
# flag channels ``$EXTRA_HC_OPTS``/``--always-flags`` already flow
# into ``always_flags``, so no customization is lost).  No upstream
# ``.T``/golden/normalizer surface is touched: only the recipe
# environment changes, toward byte parity with ``test.mk``.
def resolve_recipe_test_hc_opts(always_flags, inherited=None):
    """Effective ``TEST_HC_OPTS`` for the driver child environment.

    Always the composed, validated ``ghc_compiler_always_flags``
    string (see Note [TEST_HC_OPTS parity for makefile recipes
    (w256-03)] and :func:`validate_always_flags_for_multimod`): a
    divergent inherited ``TEST_HC_OPTS`` warns (naming the ignored
    value) and is replaced, so ``pre_cmd`` recipes can never compile
    under stale worker flags while the driver uses the validated
    channel.  ``inherited`` defaults to the live ``$TEST_HC_OPTS``.
    Returns ``always_flags`` unchanged.
    """
    if inherited is None:
        inherited = os.environ.get("TEST_HC_OPTS", "")
    if inherited and inherited != always_flags:
        _warn("ignoring divergent $TEST_HC_OPTS=%r: pre_cmd recipes run "
              "with the validated ghc_compiler_always_flags %r "
              "(pass extra flags via $EXTRA_HC_OPTS or --always-flags)"
              % (inherited, always_flags))
    return always_flags


# Note [Zero-Hadrian/Cabal tool guard]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The guard refuses genuine Hadrian/Cabal tool invocations -- executable
# basenames/paths (``hadrian-ghc-pkg``, ``/opt/cabal/bin/ghc``,
# ``/tmp/hadrian-wrapper/timeout``), ``--hadrian*``/``--cabal*`` flags,
# and bare ``hadrian``/``cabal`` words -- never source-tree paths.  A
# Nix store GHC-source derivation component
# (``<32-char-hash>-hadrian-source``) merely names the upstream checkout
# (job-0092: ``staged-top`` under ``/nix/store/...-hadrian-source/...``)
# and is explicitly allowed, so store checkouts never trip the guard.
# ``--only`` test names (``bkpcabal01``) are exempt positionally by the
# caller. Matching is per-token over path components, never a joined
# substring, so a checkout path cannot smuggle a tool token and a tool
# token cannot hide inside a longer word.
_NIX_SOURCE_DERIVATION_RE = re.compile(r"[a-z0-9]{32}-hadrian-source")
_NIX_STORE_CABAL_STORE_RE = re.compile(
    r"(?:^|[=:])(?:r?['\"]?)?/nix/store/[a-z0-9]{32}-[^/:\\'\" ]+/cabal-store(?:/|$)"
)

# Note [B3 upstream single-pass argv probes]: the per-token component
# split and the Cabal-tests path redaction were recompiled from inline
# string patterns on every argv token (O(T) compilations per driver
# launch); both are hoisted once with byte-identical matching.
_TOKEN_SPLIT_RE = re.compile(r"[/\\=:]")
_CABAL_TESTS_PATH_RE = re.compile(
    r"(?:^|[/\\])libraries[/\\]Cabal[/\\]tests(?:[/\\].*)?$"
)


def _has_forbidden_tool_token(token) -> bool:
    """True when an argv token invokes a Hadrian/Cabal tool.

    Splits the token into path components and flag words; any
    component naming Hadrian/Cabal (case-insensitive) refuses, except:
    (a) a Nix store GHC-source derivation name (see Note
        [Zero-Hadrian/Cabal tool guard]), and
    (b) an exact ``cabal-store`` directory component anchored inside a
        ``/nix/store/<hash>-<drv>/cabal-store/...`` compiler libdir
        (e.g. ``stock-stable-ghc``'s Nix-built ``--print-libdir``).
    Non-string tokens never match (validation fails them closed
    elsewhere).
    """
    if not isinstance(token, str):
        return False
    lowered = token.lower()
    if "hadrian" not in lowered and "cabal" not in lowered:
        return False
    in_nix_cabal_store = bool(_NIX_STORE_CABAL_STORE_RE.search(token))
    for part in _TOKEN_SPLIT_RE.split(token):
        low = part.lower()
        if "hadrian" not in low and "cabal" not in low:
            continue
        if _NIX_SOURCE_DERIVATION_RE.fullmatch(low):
            continue
        if in_nix_cabal_store and low == "cabal-store":
            continue
        return True
    return False


# Note [Staged driver must be the executed driver (w274-s2c)]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``main`` stages a writable top and rewrites the staged
# ``driver/testlib.py`` in place (the have_th gate above, the recipe
# ``{compiler}`` gate above).  Those rewrites only ever execute when
# the driver argv names the *staged* ``runtests.py``: Python puts the
# script's own directory on ``sys.path`` (the launch transport does
# the same from argv[3]), so ``from testlib import *`` loads the
# staged module exactly when the staged script runs.  Exec'ing the
# pristine ``<ghc-src>/testsuite/driver/runtests.py`` instead left
# both gates inert on every staged jar lane -- the remaining ~367
# direct-run ``UNEXPECTED_PASS`` rows (``th/`` and ``annotations/``
# ``req_th`` funnelling to ``expect='fail'`` under
# ``have_interp=False`` while PureTH genuinely passes, e.g.
# ``ClosedFam1TH``/``CodeQ_HKD``) plus ``size_hello_obj``'s missing
# native ``.o`` in the stats phase -- however faithfully the staged
# copy was rewritten and however ingest-side classification masked
# the stale verdicts in the pixel matrix.  :func:`driver_script_path`
# therefore prefers ``<effective-top>/driver/runtests.py`` whenever
# that file exists (staged tops always carry it via ``copytree``;
# unstaged runs resolve to the identical ``ghc-src`` path) and falls
# back to the pristine driver only when the effective top carries
# no driver at all (custom out-of-tree ``--top`` selections keep
# today's behavior verbatim).  ``validate_ghc_src`` still validates
# the pristine tree; no other argv element changes.
def driver_script_path(ghc_src, top):
    """Executed driver script: staged top's when present, else pristine."""
    top_path = Path(top) if top else Path(ghc_src) / "testsuite"
    staged = top_path / "driver" / "runtests.py"
    if staged.is_file():
        return staged
    return Path(ghc_src) / "testsuite" / "driver" / "runtests.py"


# Note [build_argv caller-composed defaults]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# :func:`main` composes ``--config-file`` from ``--ghc-src`` before
# calling, but legacy direct callers (acknowledged in
# ``test_absent_target_keeps_historical_default``) arrive with the
# ``parse_args`` default (``None``).  Emitting that ``None`` verbatim
# poisons the argv (a ``None`` element: ``TypeError`` on join, exec
# failure downstream -- the same crash shape as an unset way
# translation), so the exact default :func:`main` applies is resolved
# here at the single choke point instead of forwarded.  An explicit
# value (every in-repo direct caller that sets one, and every
# ``main`` flow) rides byte-identical; a missing ``--ghc-src``
# fails closed with main's own message instead of a ``TypeError``
# from ``Path(None)``.
def build_argv(args, facts, tools):
    """Assemble the exact upstream driver argv; never touches Hadrian/Cabal.

    ``--config-file`` defaults to ``<ghc-src>/testsuite/config/ghc``
    when the caller left it unset (see Note [build_argv
    caller-composed defaults]); an explicit value rides verbatim.
    """
    if not getattr(args, "ghc_src", None):
        raise SystemExit("no GHC source tree: pass --ghc-src or set $GHC_SRC")
    ghc_src = Path(args.ghc_src)
    top = Path(args.top) if args.top else ghc_src / "testsuite"
    # See Note [Staged driver must be the executed driver (w274-s2c)].
    driver = driver_script_path(ghc_src, top)
    rootdirs = (list(args.rootdir or [])
                or discover_default_rootdirs(args.ghc_src))
    python = args.python or os.environ.get("PYTHON") or sys.executable
    # See Note [build_argv caller-composed defaults].
    configured = getattr(args, "config_file", None)
    config_file = (configured if configured is not None
                   else str(ghc_src / "testsuite" / "config" / "ghc"))
    argv = [python, "-B", "-u", str(driver),
            "--config-file", config_file,
            "--top", str(top)]
    for rootdir in rootdirs:
        argv += ["--rootdir", rootdir]
    argv += ["--way", getattr(args, "driver_way", args.way),
             "--threads", str(args.threads),
             "--junit", args.junit,
             "--summary-file", args.summary_file]
    if getattr(args, "skip_perf_tests", False):
        argv += ["--skip-perf-tests"]
    if getattr(args, "metrics_file", None):
        argv += ["--metrics-file", args.metrics_file]
    wrapper_cmd = (tools or {}).get("target_wrapper") or ""
    if wrapper_cmd:
        # See Note [Why both wrapper channels]: the flag is the
        # effective channel, the --config the config-channel record.
        argv += ["--target-wrapper", wrapper_cmd,
                 "--config", "target_wrapper=%s" % wrapper_cmd]
    for name in args.only or []:
        argv += ["--only", name]
    # Paths travel via --config (setattr); -e is exec'd Python where a
    # bare path is a SyntaxError (see module Note).  Jar-backend runs
    # drive TEST_HC through the compiler adapter (see resolve_test_hc):
    # the raw prefix wrapper carries no --info and cannot serve as the
    # driver's compiler seam.
    test_hc = (tools or {}).get("test_hc") or args.hc
    argv += ["--config", "compiler=%s" % test_hc,
             "--config", "ghc_pkg=%s" % tools["ghc_pkg"],
             "--config", "haddock=%s" % tools["haddock"],
             "--config", "hp2ps=%s" % tools["hp2ps"],
             "--config", "hpc=%s" % tools["hpc"],
             "--config", "gs=%s" % tools["gs"],
             "--config", "timeout_prog=%s" % tools["timeout_prog"],
             "--config",
             "stats_files_dir=%s" % (Path(args.top or ghc_src / "testsuite")
                                     / "tests" / "perf" / "haddock")]
    argv += ["-e", "windows=%s" % facts["windows"],
             "-e", "darwin=%s" % facts["darwin"],
             "-e", "config.local=%s" % bool(args.local),
             "-e", "config.cleanup=True",
             "-e", "config.accept=False",
             "-e", "config.exeext=''",

             "-e", "config.compiler_debugged=%s"
             % facts["compiler_debugged"],
             "-e", "config.debug_rts=%s" % facts["debug_rts"],
             "-e", "ghc_with_native_codegen=%s" % facts["have_ncg"],
             "-e", "config.have_ncg=%s" % facts["have_ncg"],
             "-e", "config.have_llvm=%s"
             % have_llvm_for_target(getattr(args, "target", "")),
             "-e", "config.compiler_profiled=%s"
             % facts["compiler_profiled"],
             "-e", "config.have_RTS_linker=%s" % facts["have_rts_linker"],
             "-e", "config.have_interp=%s"
             % (facts["have_interp"] and facts["stage"] != "1"),
             "-e", "config.cross=%s" % tools.get("cross", False),
             "-e", "config.interp_force_dyn=False",
             "-e", "config.unregisterised=%s" % facts["unregisterised"],
             "-e", "config.tables_next_to_code=%s"
             % facts["tables_next_to_code"],
             "-e", "ghc_compiler_always_flags=%s"
             % repr(validate_always_flags_for_multimod(args.always_flags)),
             "-e", "ghc_with_dynamic_rts=%s" % facts["dynamic_rts"],
             # Note [Dual-style SMP/threaded facts]
             # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
             # Older ``testsuite/config/ghc`` revisions gate threaded ways
             # on the bare top-level names (``ghc_with_threaded_rts``,
             # ``ghc_with_smp``; a missing name is a driver-startup
             # ``NameError``), while newer ones read the ``config.``-qualified
             # spellings (``config.ghc_with_threaded_rts``,
             # ``config.target_has_smp``; a missing ``-e`` silently disables
             # threaded2).  Emit both spellings from the same probed facts
             # so every tree style enables exactly the ways its RTS supports.
             "-e", "ghc_with_threaded_rts=%s" % facts["threaded_rts"],
             "-e", "config.ghc_with_threaded_rts=%s" % facts["threaded_rts"],
             "-e", "config.have_fast_bignum=%s" % tools["have_fast_bignum"],
             "-e", "ghc_with_smp=%s" % facts["target_has_smp"],
             "-e", "config.target_has_smp=%s" % facts["target_has_smp"],
             "-e", "config.ghc_dynamic=%s" % facts["ghc_dynamic"],
             "-e", "config.leading_underscore=%s"
             % facts["leading_underscore"],
             "-e", "config.wordsize=%s" % repr(str(facts["wordsize"])),
             "-e", "config.os=%s" % repr(facts["os"]),
             "-e", "config.arch=%s" % repr(facts["arch"]),
             "-e", "config.platform=%s" % repr(facts["platform"]),
             "-e", "config.stage=%s" % facts["stage"],
             "-e", "config.in_tree_compiler=False",
             # W297: never emit the empty word ghc-api rows refuse on
             # (see staged_libdir_for_hc); underivable layouts keep "".
             "-e", "config.libdir=r%s" % repr(staged_libdir_for_hc(
                 getattr(args, "hc", ""), facts["libdir"])),
             "-e", "config.have_gdb=%s" % tools["have_gdb"],
             "-e", "config.have_readelf=%s" % tools["have_readelf"]]
    if is_jar_target(getattr(args, "target", "")):
        # See Note [Jar-lane have_th gate (staged driver rewrite)]:
        # jar-lane TH runs in the frontend (PureTH) without GHCi, so
        # advertise have_th while have_interp stays probed (false).
        # Inert on a pristine driver; effective on the staged gated
        # driver (or a tree carrying the w255 upstream patch).
        argv += ["-e", "config.have_th=True"]
    if args.timeout is not None:
        argv += ["-e", "config.timeout=%d" % args.timeout]
    if args.speed is not None:
        argv += ["-e", "config.speed=%d" % args.speed]
    # ``--only`` values are test names/dirs (e.g. bkpcabal01), never
    # tool selections: exclude them positionally so a test name
    # containing "cabal" is never falsely rejected, while genuine
    # Cabal/Hadrian tool flags and executables anywhere else in the
    # argv stay fail-closed.  Similarly, ``--rootdir`` values targeting
    # the upstream ``libraries/Cabal/tests`` suite carry ``Cabal`` only
    # as the Haskell package directory name under ``libraries/``: strip
    # that exact suffix before running the tool-token guard so genuine
    # tool/store leaks (e.g. ``--rootdir /opt/cabal/bin``) stay refused.
    only_positions = set()
    rootdir_positions = set()
    for i, tok in enumerate(argv):
        if tok == "--only" and i + 1 < len(argv):
            only_positions.add(i + 1)
        elif tok == "--rootdir" and i + 1 < len(argv):
            rootdir_positions.add(i + 1)
    for i, tok in enumerate(argv):
        if i in only_positions:
            continue
        check_tok = tok
        if i in rootdir_positions:
            check_tok = _CABAL_TESTS_PATH_RE.sub("", tok)
        if _has_forbidden_tool_token(check_tok):
            raise ValueError(
                "driver argv must stay zero-Hadrian/Cabal-free "
                "(offending token: %r)" % tok
            )
    return argv


def parse_args(argv=None):
    parser = argparse.ArgumentParser(
        description="Run upstream testsuite/driver/runtests.py "
                    "with TEST_HC/GHC_PKG and no Hadrian.")
    parser.add_argument("--ghc-src", default=os.environ.get("GHC_SRC"),
                        help="GHC source tree (owns testsuite/driver/; "
                             "default: $GHC_SRC)")
    parser.add_argument("--allow-foreign-testsuite", action="store_true",
                        default=False,
                        help="run even when the --ghc-src testsuite tree "
                             "does not match the --hc compiler release "
                             "(explicit opt-in for cross-tree diagnostic "
                             "comparison only; logs a loud warning and "
                             "records foreign_testsuite_override=True)")
    parser.add_argument("--hc", default=os.environ.get("TEST_HC"),
                        help="compiler under test (default: $TEST_HC)")
    parser.add_argument("--ghc-pkg", default=os.environ.get("GHC_PKG"),
                        help="ghc-pkg for the compiler (default: $GHC_PKG; "
                             "a stale $GHC_PKG never overrides a good --hc "
                             "sibling, see resolve_ghc_pkg)")
    parser.add_argument("--hsc2hs", default=None,
                        help="hsc2hs for PATH (default: $HSC2HS or beside "
                             "--hc/--ghc-pkg)")
    parser.add_argument("--unlit", default=None,
                        help="unlit for PATH (default: beside --hc/--ghc-pkg; "
                             "empty when absent)")
    parser.add_argument("--runghc", default=None,
                        help="runghc for make recipes (default: $RUNGHC or "
                             "beside --hc/--ghc-pkg; empty when absent)")
    parser.add_argument("--timeout-prog", default=None,
                        help="timeout wrapper (default: $TIMEOUT_PROG, the "
                             "inplace-built binary, or a cached "
                             "timeout.py shim)")
    parser.add_argument("--python", default=None,
                        help="python running the driver (default: $PYTHON or "
                             "this interpreter)")
    for tool in ("haddock", "hp2ps", "hpc", "gs"):
        parser.add_argument("--" + tool, default=None,
                            help="%s path (default: beside --hc/--ghc-pkg; "
                                 "empty when absent)" % tool)
    parser.add_argument("--config-file", default=os.environ.get("CONFIG"),
                        help="driver config file (default: $CONFIG or "
                             "<ghc-src>/testsuite/config/ghc)")
    parser.add_argument("--top", default=os.environ.get("TOP"),
                        help="top of testsuite/ tree (default: $TOP or "
                             "<ghc-src>/testsuite)")
    # Profiling ways (CCS Slice 7+1): passed straight through to the
    # upstream driver, which owns their -prof/-fprof-auto compile flags
    # and +RTS -p run lane. Mirrored in run_ccs_prof_ways_probe.py.
    parser.add_argument("--way", default="normal",
                        help="upstream way to run (default: normal; -O/-O1 "
                             "spell opt (-O1) via the --way=-O1 equals form "
                             "(a bare -O1 reads as a flag); repo-level "
                             "optimized ways opt/O2/threaded2_O2 are "
                             "translated to honest upstream invocations "
                             "(normal with -O1/-O2, threaded2 with -O2) "
                             "since upstream knows no such gate key; "
                             "optasm is native-NCG-only and refused for "
                             "managed targets, optllvm is the LLVM "
                             "optimized way (honest exactly on LLVM "
                             "backends via config.have_llvm); profiling "
                             "ways prof/profasm/profthreaded pass through "
                             "to the upstream driver)")
    parser.add_argument("--only-way", default=None,
                        help="deprecated alias for --way")
    parser.add_argument("--threads", type=int,
                        default=int(os.environ.get("THREADS", "8")),
                        help="driver threads (default: $THREADS or 8)")
    parser.add_argument("--timeout", type=int, default=None,
                        help="per-test timeout seconds (-e config.timeout=)")
    parser.add_argument("--speed", type=int, default=None,
                        help="testsuite speed 0..2 (-e config.speed=)")
    parser.add_argument("--always-flags", default=None,
                        help="ghc_compiler_always_flags (default: test.mk "
                             "TEST_HC_OPTS + $EXTRA_HC_OPTS)")
    parser.add_argument("--use-test-mk", action="store_true",
                        help="reproduce the stable-ghc-9.14 nix-ci.yml "
                             "standalone recipe (testsuite/mk/test.mk): "
                             "canonical TEST_HC_OPTS order, "
                             "--skip-perf-tests on, config.local=True, "
                             "full --ghc-src validation incl. utils/, "
                             "TEST_CC/SKIP_PERF_TESTS child env")
    parser.add_argument("--skip-perf-tests", action="store_true",
                        help="pass --skip-perf-tests to the driver (as "
                             "SKIP_PERF_TESTS=YES does under test.mk; "
                             "implied by --use-test-mk)")
    parser.add_argument("--metrics-file", default=None,
                        help="perf metrics CSV (default: unset; test.mk "
                             "METRICS_FILE)")
    parser.add_argument("--test-cc", default=None,
                        help="C compiler for makefile recipes "
                             "(default: $CC or cc on PATH; nix-ci "
                             "TEST_CC=${CC:-cc})")
    parser.add_argument("--local", action="store_true",
                        help="run tests in-tree (-e config.local=True); "
                             "default runs each test in /tmp")
    parser.add_argument("--rootdir", action="append", default=None,
                        help="root of tree containing tests "
                             "(repeatable; default: <ghc-src>/testsuite/tests "
                             "plus each <ghc-src>/libraries/*/tests)")
    parser.add_argument("--junit", default="junit.xml",
                        help="JUnit XML output (default: junit.xml)")
    parser.add_argument("--summary-file", default="summary.txt",
                        help="human-readable summary output "
                             "(default: summary.txt)")
    parser.add_argument("--only", action="append", default=[],
                        help="just this test (repeatable; plain test names "
                             "or relative suite directories; path "
                             "traversal is refused)")
    parser.add_argument("--shard", default=None, metavar="K/N",
                        help="run shard K of N over the sorted --only "
                             "selection, or over the full discovered test "
                             "list when --only is omitted (1-based; repeat "
                             "the run with every K and merge via "
                             "--ingest-into to resume; empty shards fail "
                             "closed)")
    parser.add_argument("--dry-run", action="store_true",
                        help="print the driver argv without executing it")
    parser.add_argument("--ingest-into", default=None, metavar="RUNS_JSON",
                        help="pixel-matrix run store to write after the run")
    parser.add_argument("--cluster-report", default=None, metavar="REPORT_JSON",
                        help="write the analyze_pixel_clusters JSON summary "
                             "for the ingested store after --ingest-into "
                             "(requires --ingest-into)")
    parser.add_argument("--catalog", default=str(DEFAULT_CATALOG),
                        help="testsuite catalog for --ingest-into")
    parser.add_argument("--target", default="stock-ghc-oracle",
                        help="matrix target label for --ingest-into "
                             "(default: stock-ghc-oracle; accepts the 8 "
                             "canonical variant keys stock, "
                             "stock-stable-ghc, ghc-ng-ncg, ghc-ng-llvm, "
                             "temurin-jar, temurin-ncg, temurin-llvm, "
                             "graal-jar plus stock-ghc-oracle/jvm/"
                             "jvm-temurin/jvm-graal; managed/cross "
                             "targets forward --config target_wrapper=)")
    parser.add_argument("--target-wrapper", default=None,
                        help="target wrapper script for managed/cross "
                             "targets (default: the repo-sibling "
                             "ghc_testsuite_target_wrapper.py run under "
                             "the driver python; must exist when "
                             "--target needs it)")
    parser.add_argument("--commit", default="UNKNOWN",
                        help="implementation commit for --ingest-into")
    parser.add_argument("--source-way", default=None, metavar="WAY",
                        help="evidence way label inside the produced "
                             "JUnit/summary for --ingest-into (default: "
                             "--way, except --way opt/O2 with --ingest-into "
                             "infers normal (threaded2 for threaded2_O2) "
                             "unless --only-way is given; "
                             "pass --source-way normal explicitly with "
                             "--way opt/O2 for single-way opt/O2 runs "
                             "whose evidence is labeled normal while "
                             "running with -O1/-O2 via "
                             "ghc_compiler_always_flags)")
    args = parser.parse_args(argv)
    if (args.ingest_into is not None and args.source_way is None
            and args.only_way is None):
        # Translated repo-level ways (see resolve_driver_way) label
        # their JUnit/summary evidence with the executed driver way
        # (normal, or threaded2) while the optimization level travels
        # via ghc_compiler_always_flags (-O1/-O2): infer the evidence
        # way so --ingest-into lands on the honest facet.  An explicit
        # --source-way wins, the deprecated --only-way alias keeps the
        # strict contract, and the standalone pixel-matrix ingest
        # stays strict (no inference there).
        if normalize_way(args.way) in ("opt", "O2"):
            args.source_way = "normal"
        elif normalize_way(args.way) == "threaded2_O2":
            args.source_way = "threaded2"
    return args


def _fail_closed_merge(old_run, new_run):
    """Union two same-``run_id`` shard runs (FAIL-wins, deterministic).

    Shard ``K`` of ``N`` runs cover disjoint test selections, so overlap
    only happens on resume re-runs (identical verdicts, idempotent) or
    genuinely conflicting evidence.  Conflicts resolve FAIL-wins
    (mirroring ledger retry accounting in ``testsuite_pixel_matrix``);
    disjoint keys union; the timestamp keeps the earliest evidence and
    ``attempts`` sum.  Returns the merged run dict.
    """
    old_out = old_run.get("outcomes") or {}
    new_out = new_run.get("outcomes") or {}
    if new_out == old_out:
        # Identical evidence (resume re-run): a strict no-op so
        # re-ingesting a shard is byte-stable (attempts/timestamps kept).
        return dict(old_run)
    merged = dict(old_run)
    outcomes = dict(old_out)
    for tid, status in new_out.items():
        prev = outcomes.get(tid)
        if prev is None or prev == status:
            outcomes[tid] = status
        elif str(prev).startswith("FAIL"):
            outcomes[tid] = prev
        elif str(status).startswith("FAIL"):
            outcomes[tid] = status
        else:
            outcomes[tid] = status
    merged["outcomes"] = outcomes
    merged["attempts"] = (old_run.get("attempts") or 0) + (new_run.get("attempts") or 0)
    stamps = [s for s in (old_run.get("timestamp"), new_run.get("timestamp")) if s]
    if stamps:
        merged["timestamp"] = min(stamps)
    return merged


def merge_shard_store(dest_path, shard_store_path, catalog_path):
    """Merge one shard's run store into the destination store (resume).

    Same-``run_id`` runs union via :func:`_fail_closed_merge` (so every
    ``--shard K/N`` slice accumulates instead of clobbering); new runs
    append chronologically.  Fails closed (``SystemExit``) when either
    file is corrupt, schemas disagree, or the catalog revisions differ.
    Returns the merged store dict.
    """
    try:
        shard_doc = json.loads(Path(shard_store_path).read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        raise SystemExit("shard merge: cannot read %s: %s" % (shard_store_path, exc))
    if not isinstance(shard_doc, dict) or not isinstance(shard_doc.get("runs"), list):
        raise SystemExit("shard merge: %s is not a run store "
                         "(object with a runs list)" % shard_store_path)
    if not shard_doc["runs"]:
        raise SystemExit("shard merge: refusing empty shard store %s "
                         "(nothing was ingested)" % shard_store_path)
    dest = Path(dest_path)
    if dest.is_file():
        try:
            existing = json.loads(dest.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise SystemExit("shard merge: cannot merge into existing %s: %s"
                             % (dest_path, exc))
        if (not isinstance(existing, dict)
                or not isinstance(existing.get("runs"), list)):
            raise SystemExit("shard merge: existing %s is not a run store "
                             "(object with a runs list)" % dest_path)
        if existing.get("schema") != shard_doc.get("schema"):
            raise SystemExit("shard merge: schema mismatch (%r vs %r)"
                             % (existing.get("schema"), shard_doc.get("schema")))
        if existing.get("catalog_sha256") != shard_doc.get("catalog_sha256"):
            raise SystemExit("shard merge: existing %s came from a different "
                             "catalog revision; move it aside or re-ingest "
                             "from scratch" % dest_path)
    else:
        existing = {"schema": shard_doc.get("schema"),
                    "catalog_sha256": shard_doc.get("catalog_sha256"),
                    "runs": []}
    by_id = {r.get("run_id"): dict(r) for r in existing["runs"]}
    for incoming in shard_doc["runs"]:
        rid = incoming.get("run_id")
        if rid in by_id:
            by_id[rid] = _fail_closed_merge(by_id[rid], incoming)
        else:
            by_id[rid] = dict(incoming)
    merged_runs = sorted(by_id.values(),
                         key=lambda r: (r.get("timestamp", ""),
                                        r.get("commit", ""),
                                        r.get("run_id", "")))
    merged = {"schema": shard_doc.get("schema"),
              "catalog_sha256": shard_doc.get("catalog_sha256"),
              "runs": merged_runs}
    try:
        with open(catalog_path, "rb") as fh:
            digest = hashlib.sha256(fh.read()).hexdigest()
    except OSError as exc:
        raise SystemExit("shard merge: cannot hash catalog %s: %s"
                         % (catalog_path, exc))
    if digest != merged["catalog_sha256"]:
        raise SystemExit("shard merge: catalog %s changed since ingest; "
                         "refusing to merge" % catalog_path)
    dest.write_text(json.dumps(merged, separators=(",", ":")), encoding="utf-8")
    return merged


def write_cluster_report(store_path, catalog_path, report_path):
    """Write the compact cluster summary for an ingested store.

    Runs :func:`analyze_pixel_clusters.analyze` over the merged store
    and writes :func:`analyze_pixel_clusters.summarize` as sorted JSON.
    Fails closed (``SystemExit``) on corrupt stores or catalogs.
    """
    sys.path.insert(0, str(HERE))
    try:
        import analyze_pixel_clusters as apc
    except ImportError as exc:
        raise SystemExit("cluster report: cannot load analyzer: %s" % exc)
    catalog = catalog_path if Path(catalog_path).is_file() else None
    try:
        report = apc.analyze(str(store_path), str(catalog) if catalog else None)
    except (ValueError, OSError) as exc:
        # StoreError subclasses ValueError; keep the message actionable.
        raise SystemExit("cluster report: corrupt store/catalog: %s" % exc)
    summary = apc.summarize(report)
    Path(report_path).write_text(
        json.dumps(summary, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    return summary


# Note [Driver outputs are always written]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``runtests.py`` tabulates perf metrics BEFORE writing
# ``--junit`` / ``--summary-file``: ``tabulate_metrics`` runs
# ``int(x.stat.value)`` over every collected ``PerfMetric``.  On this
# lane most perf compiles fail closed at the adapter, so their stats
# are absent (``None``) and the driver dies with ``TypeError: int()
# ... NoneType`` at the very end of a long run -- leaving
# ``junit.xml`` 0 bytes and no ``summary.txt`` for the ingest below
# (job-0119: all 10,463 verdicts lost).  The pinned driver file
# cannot be patched, so this runner launches it through a minimal
# inline ``-c`` transport (:func:`build_driver_launch_argv`) that
# re-execs the driver's own source with an in-memory None-guard
# (a ``None`` stat renders as ``0``; every non-``None`` value formats
# exactly as before) plus a ``sys.meta_path`` import hook guarding
# the imported ``perf_notes`` module (see Note [perf_notes None-stat
# guard]: a ``None``/``'None'`` stat contributes no value instead of
# dying with ``ValueError`` in ``get_commit_metric``), and -- after
# the driver exits -- ``ensure_driver_outputs`` verifies both files
# (present, non-empty, and -- for JUnit -- parsing as XML with a
# testsuite root) as an additional safety net.  Anything missing or
# unusable is replaced by a minimal well-formed fallback recording
# the harness-level failure, and the run reports nonzero.  Valid
# driver outputs are never touched, so honest per-test evidence
# always wins.
#
# Note [None-safe driver launch]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The transport is the same source, same interpreter, same arguments,
# with only the crashing formats guarded: it preserves the driver's
# ``sys.argv`` (``argv[0]`` is the driver path, exactly as in a
# direct launch), ``__file__``, ``__name__ == '__main__'``,
# ``sys.path[0]`` (the driver directory, exactly as in a direct
# launch), stdio, exit code, and every ``--config`` / ``-e`` payload
# byte-identically.  When a guard pattern is absent (a future
# driver that fixed or reworded the line), that source runs
# unmodified and ``ensure_driver_outputs`` below stays the safety
# net.
DRIVER_NONE_GUARD_PATTERN = (
    r"int\(([A-Za-z_][A-Za-z0-9_]*\.stat\.value)\)")
DRIVER_NONE_GUARD_REPLACEMENT = (
    r"(0 if \1 is None else int(\1))")

# Note [perf_notes None-stat guard]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``testsuite/driver/perf_notes.py`` is IMPORTED as a module
# (by ``testlib.py``), so the ``re.sub`` over the ``runtests.py``
# source above can never reach it: ``get_commit_metric`` runs
# ``currentValues.append(float(perfStat.value))`` (line 587) over
# every collected stat, and on lanes where perf compiles fail closed
# the stat value is the string ``'None'`` (or ``None``), killing a
# 4+ hour ``--skip-perf-tests`` run with ``ValueError: could not
# convert string to float: 'None'`` AFTER all verdicts were computed
# (d3 job-1592 / d4 job-1610: ``runtests.py`` exits ``rc=1`` with no
# usable outputs).  The transport therefore installs a ``sys.meta_path``
# finder BEFORE executing the driver: when the driver imports
# ``perf_notes`` (top-level or as ``<pkg>.perf_notes``), the hook
# loads that module's own file with a single in-memory statement
# guard -- ``<list>.append(float(<expr>.value))`` runs only when
# ``<expr>.value`` is neither ``None`` nor ``'None'`` (the missing
# stat contributes no value instead of crashing the tabulation).
# Every other statement -- including ``float(...)`` over genuinely
# corrupt values such as ``'bad-num'`` -- executes unmodified, so a
# real ``ValueError`` still surfaces exactly as upstream raises it.
# ``builtins.float`` is never touched: the guard is purely a
# source-level statement skip inside the imported ``perf_notes``
# module, applied through the documented single-source pairs below.
#
# Additionally (d4 job-1641 / d5 job-1642 RCA), because upstream
# calls ``values_by_cache_key_b.setdefault(currentCacheKey, [])``
# BEFORE appending, a metric key whose stats were all ``'None'`` leaves
# an empty ``[]`` value list, which crashes line 597 with
# ``ZeroDivisionError: division by zero`` in
# ``sum(currentValues) / len(currentValues)``.
# ``PERF_NOTES_NONEMPTY_BASELINE_PATTERN`` skips empty value lists at
# baseline calculation so ``baseline_by_cache_key_b.get(...)`` returns
# ``None`` (standard upstream "no baseline available" contract) without
# fabricating a ``0.0`` baseline or dividing by zero.
PERF_NOTES_NONE_GUARD_PATTERN = (
    r"^([ \t]*)([A-Za-z_][A-Za-z0-9_\.]*)\.append\(\s*float\(\s*"
    r"([A-Za-z_][A-Za-z0-9_\.]*\.value)\s*\)\s*\)")
PERF_NOTES_NONE_GUARD_REPLACEMENT = (
    r"\1if \3 not in (None, 'None'): \2.append(float(\3))")
PERF_NOTES_NONEMPTY_BASELINE_PATTERN = (
    r"^([ \t]*)for ([A-Za-z_][A-Za-z0-9_]*), ([A-Za-z_][A-Za-z0-9_]*) "
    r"in ([A-Za-z_][A-Za-z0-9_]*)\.items\(\):\n"
    r"(\1[ \t]+)([A-Za-z_][A-Za-z0-9_]*\[\2\] =)")
PERF_NOTES_NONEMPTY_BASELINE_REPLACEMENT = (
    r"\1for \2, \3 in \4.items():\n"
    r"\5if not \3: continue\n"
    r"\5\6")

# Inline ``-c`` transport re-executing the upstream driver None-safely
# (see Notes [None-safe driver launch] and [perf_notes None-stat
# guard]).  Operands: ``sys.argv[1]`` is the driver path,
# ``sys.argv[2:]`` the driver args.  Built from the single-source
# guard pairs above so the transport can never drift from the
# documented patterns.
DRIVER_RUNNER_CODE = (
    "import importlib.abc as _iabc\n"
    "import os, re, sys\n"
    "driver = sys.argv[1]\n"
    "sys.argv = sys.argv[1:]\n"
    "driver_dir = os.path.dirname(os.path.abspath(driver))\n"
    "if sys.path and sys.path[0] == '':\n"
    "    sys.path[0] = driver_dir\n"
    "else:\n"
    "    sys.path.insert(0, driver_dir)\n"
    "class _PerfNotesNoneGuardFinder(_iabc.MetaPathFinder, _iabc.Loader):\n"
    "    def find_spec(self, name, path=None, target=None):\n"
    "        if name.rpartition('.')[2] != 'perf_notes':\n"
    "            return None\n"
    "        import importlib.machinery as _imm\n"
    "        search = list(path) if path is not None else list(sys.path)\n"
    "        for entry in search:\n"
    "            if not entry:\n"
    "                continue\n"
    "            cand = os.path.join(entry, 'perf_notes.py')\n"
    "            if os.path.isfile(cand):\n"
    "                return _imm.ModuleSpec(name, self, origin=cand)\n"
    "        return None\n"
    "    def create_module(self, spec):\n"
    "        return None\n"
    "    def exec_module(self, module):\n"
    "        src = open(module.__spec__.origin, encoding='utf-8').read()\n"
    "        src = re.sub(r'" + PERF_NOTES_NONE_GUARD_PATTERN + "',\n"
    "                     r\"" + PERF_NOTES_NONE_GUARD_REPLACEMENT + "\",\n"
    "                     src, flags=re.M)\n"
    "        src = re.sub(r'" + PERF_NOTES_NONEMPTY_BASELINE_PATTERN + "',\n"
    "                     r\"" + PERF_NOTES_NONEMPTY_BASELINE_REPLACEMENT + "\",\n"
    "                     src, flags=re.M)\n"
    "        code = compile(src, module.__spec__.origin, 'exec')\n"
    "        exec(code, module.__dict__)\n"
    "sys.meta_path.insert(0, _PerfNotesNoneGuardFinder())\n"
    "text = open(driver, encoding='utf-8').read()\n"
    "text = re.sub(r'" + DRIVER_NONE_GUARD_PATTERN + "',\n"
    "              r'" + DRIVER_NONE_GUARD_REPLACEMENT + "', text)\n"
    "code = compile(text, driver, 'exec')\n"
    "exec(code, {'__name__': '__main__', '__file__': driver})\n"
)


def build_driver_launch_argv(argv):
    """Map a :func:`build_argv` driver argv to the None-safe launch argv.

    ``argv[:3]`` is ``[python, -B, -u]``, ``argv[3]`` the driver path,
    ``argv[4:]`` the driver args.  The launch runs the inline
    transport (:data:`DRIVER_RUNNER_CODE`) under the same interpreter
    with the driver path as its first operand and the driver args
    following untouched.  :func:`build_argv` output (and
    ``--dry-run``) stays the canonical readable driver argv; this is
    the execution transport only.  Raises ``ValueError`` on a short
    argv (never a driver invocation).
    """
    if len(argv) < 4:
        raise ValueError(
            "driver argv needs [python, -B, -u, driver, ...args], "
            "got %d token(s)" % len(argv))
    return [argv[0], "-B", "-u", "-c", DRIVER_RUNNER_CODE,
            argv[3], *argv[4:]]


# Note [Driver SIGHUP disposition under nohup]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Queue runners launch remote commands under ``nohup``, which sets
# ``SIGHUP`` to ``SIG_IGN`` -- and the ignore disposition is inherited
# across ``fork``/``exec`` into the driver child and every test it
# spawns.  Upstream ``process009`` expects the standard disposition
# (death by ``SIGHUP``, observed as ``ExitFailure (-1)``) and reports
# ``ExitSuccess`` when the ignored ``SIGHUP`` leaks through.  The
# driver spawn below therefore resets ``SIGHUP`` to ``SIG_DFL`` in a
# POSIX ``preexec_fn``: the reset runs in the forked child before
# ``exec``, so the parent's (possibly ignored) disposition is never
# consulted and every test observes standard delivery.
def _restore_sighup_dfl():
    """Child ``preexec_fn``: reset ``SIGHUP`` to ``SIG_DFL``.

    Best effort by design: a platform without ``SIGHUP`` returns
    without touching anything (the caller only installs this function
    where ``SIGHUP`` exists), and a failed reset is swallowed -- the
    child then behaves exactly as before, never worse.
    """
    sighup = getattr(signal, "SIGHUP", None)
    if sighup is None:
        return
    try:
        signal.signal(sighup, signal.SIG_DFL)
    except (OSError, RuntimeError, ValueError):
        pass


def _driver_preexec_fn():
    """``preexec_fn`` resetting ``SIGHUP``, or ``None`` off-POSIX.

    ``preexec_fn`` is POSIX-only (passing it on Windows raises
    ``ValueError``) and ``SIGHUP`` likewise does not exist there:
    return :func:`_restore_sighup_dfl` exactly when the platform can
    both install it and honor it, ``None`` otherwise.
    """
    if os.name != "posix":
        return None
    if getattr(signal, "SIGHUP", None) is None:
        return None
    return _restore_sighup_dfl


def _is_usable_junit(path) -> bool:
    """True when ``path`` is a non-empty JUnit file with a testsuite root."""
    try:
        raw = Path(path).read_bytes()
    except OSError:
        return False
    if not raw.strip():
        return False
    try:
        root = ET.fromstring(raw)
    except ET.ParseError:
        return False
    return root.tag in ("testsuite", "testsuites")


# Note [JUnit illegal XML 1.0 control characters]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``testsuite/driver/junit.py`` serializes the raw compiler
# stdout/stderr bytes of every test into the ``--junit`` document via
# ``ET.ElementTree(testsuites).write(...)``.  Compiler diagnostics for
# bidi/binary tests (``T20263`` and friends) carry ANSI escapes and
# bidirectional controls (``\\x1b``, ``\\u202a``-``\\u202e`` renders,
# raw ``\\x00``-``\\x1f`` bytes), which are illegal in an XML 1.0
# document: ``ET.fromstring`` then fails with ``ParseError:
# not well-formed (invalid token)`` and the whole campaign verdict set
# is lost to the one-error fallback below.  The repair here strips
# ONLY the code points XML 1.0 forbids -- ``\\x00``-``\\x08``,
# ``\\x0b``, ``\\x0c``, ``\\x0e``-``\\x1f``, ``\\x7f``-``\\x84``,
# ``\\x86``-``\\x9f`` (tab/LF/CR and ``\\x85`` stay: they are legal)
# -- and ONLY when the stripped bytes parse clean with a testsuite
# root.  Anything else (empty, missing, truncated, structurally
# invalid XML, undecodable bytes) keeps the historical fail-closed
# behavior: the fallback below still replaces the file and the run
# still reports nonzero.  Genuine malformed-XML failure behavior is
# therefore preserved exactly; only the control-character corruption
# the upstream writer demonstrably produces is repaired.
_ILLEGAL_XML_1_0_RE = re.compile(
    "[\x00-\x08\x0b\x0c\x0e-\x1f\x7f-\x84\x86-\x9f]")


def _repair_illegal_xml_chars(path) -> bool:
    """Strip illegal XML 1.0 control chars in place; True on repair.

    Reads ``path`` as UTF-8, removes exactly
    :data:`_ILLEGAL_XML_1_0_RE` matches, and -- only when the stripped
    text parses with a ``testsuite``/``testsuites`` root -- replaces
    the file atomically (same-directory temp file plus ``os.replace``,
    so observers see old or complete bytes, never partial).  Returns
    True when the file was repaired and is now usable.  Returns False
    (leaving every byte untouched) when the file already parses, when
    it is undecodable, or when stripping does not yield a usable
    document -- the caller then takes the historical fallback path.
    """
    target = Path(path)
    try:
        text = target.read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError):
        return False
    try:
        ET.fromstring(text)
    except ET.ParseError:
        pass
    else:
        return False
    cleaned = _ILLEGAL_XML_1_0_RE.sub("", text)
    if cleaned == text:
        return False
    try:
        root = ET.fromstring(cleaned)
    except ET.ParseError:
        return False
    if root.tag not in ("testsuite", "testsuites"):
        return False
    tmp = target.parent / (target.name + ".clean-%d" % os.getpid())
    try:
        tmp.write_text(cleaned, encoding="utf-8")
        os.replace(tmp, target)
    except OSError:
        try:
            tmp.unlink()
        except OSError:
            pass
        return False
    return True


def _is_usable_summary(path) -> bool:
    """True when ``path`` is a non-empty summary file."""
    try:
        return Path(path).stat().st_size > 0
    except OSError:
        return False


def _write_fallback_junit(path, *, driver_rc, problems) -> None:
    """Write a minimal well-formed harness-error JUnit document.

    One ``<error>`` testcase (named so the matrix ingest records an
    honest harness ``FAIL``, never per-test verdicts) carrying the
    driver exit and what was wrong with the outputs.  Callers treat a
    written fallback as a failed run.
    """
    detail = ("upstream driver rc=%d produced no usable outputs (%s); "
              "no per-test results survived" % (driver_rc, "; ".join(problems)))
    doc = ("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
           "<testsuite name=\"upstream-driver\" tests=\"1\" "
           "failures=\"0\" errors=\"1\" skipped=\"0\">\n"
           "  <testcase classname=\"harness\" name=\"driver-outputs(normal)\">\n"
           "    <error type=\"harness\" message=\"%s\">%s</error>\n"
           "  </testcase>\n"
           "</testsuite>\n"
           % (_xml_escape(detail, {'"': "&quot;"}), _xml_escape(detail)))
    target = Path(path)
    try:
        if target.parent and str(target.parent):
            target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(doc, encoding="utf-8")
    except OSError as exc:
        raise SystemExit("cannot write fallback JUnit %s: %s" % (path, exc))


def _write_fallback_summary(path, *, driver_rc, problems) -> None:
    """Write a minimal human-readable harness-error summary file."""
    text = ("Upstream driver run produced no usable summary "
            "(rc=%d; %s).\n"
            "No per-test results survived; see the fallback JUnit "
            "harness error for detail.\n"
            % (driver_rc, "; ".join(problems)))
    target = Path(path)
    try:
        if target.parent and str(target.parent):
            target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(text, encoding="utf-8")
    except OSError as exc:
        raise SystemExit("cannot write fallback summary %s: %s" % (path, exc))


def ensure_driver_outputs(args, driver_rc) -> int:
    """Guarantee usable ``--junit`` / ``--summary-file`` after a driver run.

    Verifies each file independently; missing, empty, or (for JUnit)
    malformed outputs are replaced by well-formed fallbacks recording
    the harness-level failure, except that JUnit rejected only for
    illegal XML 1.0 control characters (see Note [JUnit illegal XML
    1.0 control characters]) is repaired in place and kept.  Returns
    ``0`` when both files were already usable (the caller preserves
    the driver exit), else ``1``.  Never touches valid driver
    outputs, and never rewrites a file whose stripped bytes still do
    not parse.
    """
    junit, summary = args.junit, args.summary_file
    problems = []
    if junit and not _is_usable_junit(junit):
        if _repair_illegal_xml_chars(junit):
            print("run_upstream_runtests: junit %r carried illegal XML 1.0 "
                  "control characters; cleaned in place" % (junit,))
        else:
            problems.append("junit %r missing/empty/malformed" % (junit,))
            _write_fallback_junit(junit, driver_rc=driver_rc,
                                  problems=list(problems))
    elif not junit:
        problems.append("junit %r missing/empty/malformed" % (junit,))
        _write_fallback_junit(junit or "junit.xml", driver_rc=driver_rc,
                              problems=list(problems))
    if not summary or not _is_usable_summary(summary):
        problems.append("summary %r missing/empty" % (summary,))
        _write_fallback_summary(summary or "summary.txt", driver_rc=driver_rc,
                                problems=list(problems))
    if problems:
        print("run_upstream_runtests: driver outputs unusable; "
              "wrote fallbacks (%s)" % "; ".join(problems))
        return 1
    return 0


def ingest_and_report(args) -> int:
    """Ingest one shard's evidence, merge for resume, then cluster-report.

    Ingests ``--junit`` (+ ``--summary-file`` when present) into a
    scratch store via the pixel-matrix CLI, union-merges it into
    ``--ingest-into`` (every ``--shard K/N`` slice accumulates), and
    writes ``--cluster-report`` when requested.  Returns ``0``; corrupt
    JUnit/summary inputs surface as the CLI's nonzero exit, merge and
    cluster failures raise ``SystemExit``.
    """
    with tempfile.TemporaryDirectory() as tmpd:
        shard_store = str(Path(tmpd) / "shard.json")
        ingest = [sys.executable, str(HERE / "testsuite_pixel_matrix.py"),
                  "ingest", "--catalog", args.catalog,
                  "--from-runtests", args.junit,
                  "--target", args.target, "--way", args.way,
                  "--commit", args.commit, "--out", shard_store]
        if getattr(args, "source_way", None) is not None:
            ingest += ["--source-way", args.source_way]
        if Path(args.summary_file).is_file():
            ingest[7:7] = ["--runtests-summary", args.summary_file]
        res = subprocess.run(ingest, check=False)
        if res.returncode != 0:
            return res.returncode
        merge_shard_store(args.ingest_into, shard_store, args.catalog)
    if args.cluster_report:
        write_cluster_report(args.ingest_into, args.catalog, args.cluster_report)
        print("cluster-report=%s" % args.cluster_report)
    print("runs-merged out=%s" % args.ingest_into)
    return 0


# Pixel opt-in key for the installed compiler's embedded daemon
# client (see ``GHCD_USE_VARS`` in the Slot-9-owned compiler
# adapter; repeated here so this runner never imports Slot-9-owned
# modules). It travels with the lifecycle keys below: leaving it set
# while the managed daemon is down would make every child compile
# dial a dead daemon, so the strip set covers it too.
RESIDENT_DAEMON_EXTRA_STRIP_VARS = ("GHC_JVM_USE_GHCD",)

#: Runner-JVM heap knob shared with the compiler adapter's resident
#: worker spawn (``RESIDENT_WORKER_HEAP_ENV`` there; same name here
#: so one setting governs both). The default keeps large compiles
#: and test runs inside a bounded heap instead of OOM-killing on the
#: JVM default; an explicit caller value always wins (never
#: overwritten). Plain ``-Xmx`` shape only; anything else is the
#: adapter's refusal, never silently corrected here.
RUNNER_JVM_HEAP_ENV = "GHC_JVM_RUNNER_HEAP"
RUNNER_JVM_HEAP_DEFAULT = "-Xmx4g"


def _resident_daemon_requested(env) -> bool:
    """True when the env opts into the managed resident daemon.

    The lifecycle keys (``GHC_USE_DAEMON``/``GHC_JVM_USE_DAEMON``)
    plus the pixel-flow opt-in above (same truthy spellings the
    lifecycle honors); anything else is cold by default.
    """
    for key in RESIDENT_DAEMON_EXTRA_STRIP_VARS:
        raw = env.get(key, "")
        if isinstance(raw, str) and raw.strip().lower() in (
                "1", "true", "yes", "on"):
            return True
    try:
        import ghc_daemon_lifecycle as lifecycle
    except ImportError:
        return False
    return bool(lifecycle.daemon_enabled(env))


def _strip_resident_daemon_env(env, lifecycle) -> dict:
    """Copy of ``env`` with every daemon-routing key removed.

    Covers the lifecycle contract set plus the pixel opt-in above so
    child compiles fall back to the deterministic cold path instead
    of dialing a dead daemon. Never mutates its input; the heap knob
    (see ``RUNNER_JVM_HEAP_ENV``) is always preserved.
    """
    stripped = lifecycle.strip_daemon_env(dict(env))
    for key in RESIDENT_DAEMON_EXTRA_STRIP_VARS:
        stripped.pop(key, None)
    return stripped


#: Daemon-routing keys mirrored inline (``DAEMON_ENV_VARS`` in
#: ``ghc_daemon_lifecycle``) for the path where the lifecycle module
#: itself is unavailable: the strip must not depend on importing the
#: very module whose absence is being handled, or a requested daemon
#: would leak its keys to every child compile.
_DAEMON_STRIP_FALLBACK_VARS = (
    "GHC_USE_DAEMON", "GHC_JVM_USE_DAEMON",
    "GHC_NO_DAEMON", "GHC_JVM_NO_DAEMON",
    "GHC_DAEMON_SOCKET", "GHC_JVM_DAEMON_SOCKET",
)

#: Truthy enable spellings (mirrors ``ghc_daemon_lifecycle``).
_TRUTHY_ENV_VALUES = ("1", "true", "yes", "on")


def _daemon_requested_inline(env) -> bool:
    """Daemon opt-in check that never imports the lifecycle module.

    Mirrors ``daemon_enabled`` (any ``NO_*`` key holding a non-empty
    value other than ``0`` disables) over the lifecycle enable keys
    plus the pixel ``RESIDENT_DAEMON_EXTRA_STRIP_VARS`` opt-in.
    """
    for key in ("GHC_NO_DAEMON", "GHC_JVM_NO_DAEMON"):
        raw = env.get(key, "")
        if isinstance(raw, str) and raw.strip() and raw.strip() != "0":
            return False
    for key in ("GHC_USE_DAEMON", "GHC_JVM_USE_DAEMON",
                *RESIDENT_DAEMON_EXTRA_STRIP_VARS):
        raw = env.get(key, "")
        if isinstance(raw, str) \
                and raw.strip().lower() in _TRUTHY_ENV_VALUES:
            return True
    return False


def _strip_daemon_env_fallback(env) -> dict:
    """Copy of ``env`` minus every daemon-routing key (no lifecycle)."""
    stripped = dict(env)
    for key in (*_DAEMON_STRIP_FALLBACK_VARS,
                *RESIDENT_DAEMON_EXTRA_STRIP_VARS):
        stripped.pop(key, None)
    return stripped


def _with_runner_heap_default(env) -> dict:
    """``env`` carrying the runner-JVM heap default when unset.

    Mutates and returns the passed dict (the driver child env this
    runner owns); an explicit caller value is never overwritten, and
    a blank value keeps the deterministic ``-Xmx4g`` default rather
    than an empty flag.
    """
    raw = env.get(RUNNER_JVM_HEAP_ENV, "")
    if not isinstance(raw, str) or not raw.strip():
        env[RUNNER_JVM_HEAP_ENV] = RUNNER_JVM_HEAP_DEFAULT
    return env


# Note [Resident daemon lifecycle for managed runs]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# When the operator opts into the resident compiler daemon
# (``GHC_USE_DAEMON``/``GHC_JVM_USE_DAEMON``, see
# ``ghc_daemon_lifecycle``, plus the pixel-flow ``GHC_JVM_USE_GHCD``
# opt-in), the driver run manages one daemon for
# the whole campaign instead of paying a cold JVM per test: a
# per-run socket/state dir is created under caller temp, the daemon
# is served proactively with a bounded readiness wait, the pinned
# socket is exported to the driver (hence to every per-test adapter
# invocation, which self-routes and probes per compile), and the
# daemon is stopped and the state dir removed afterwards. Any
# lifecycle failure warns once and continues with the daemon keys
# stripped (a copy; the caller's env is never mutated), so child
# compiles fall back to the deterministic cold compile instead of
# dialing a dead daemon. Disabled or inapplicable (non-jar) runs
# keep the env untouched apart from the shared runner-JVM heap
# default. Native/non-jar targets never manage a
# daemon. No new CLI flags: enablement, socket, target, and
# compiler-id all travel via the existing curated env contract, so
# flags, oracle behavior, and goldens stay byte-identical
# (INV-TEST-001/003). Every returned env (success, bypass, and
# failure) carries the ``GHC_JVM_RUNNER_HEAP`` default (``-Xmx4g``
# unless the caller pins another value) so runner JVMs stay bounded.
# A runner lost to SIGKILL leaves the detached
# serve child to its idle self-exit (binary default 60s); normal and
# exception exits always stop it in ``finally`` below.
# Note [Unified Pixel warm pool lifecycle]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``GHC_JVM_PIXEL_DAEMON=1`` on a validated managed exe-ghc production
# jar lane (``temurin-jar``/``graal-jar``) outside ``--dry-run`` arms
# the unified warm pool (``scripts/pixel_daemon.py``,
# ``managed_pixel_pool(args, env)``): for the one driver run the pool
# owns a private broker listener and yields a NEW driver env carrying
# only its fresh internal endpoint, so per-test adapter invocations
# serve translated sandboxed production compiles from warm workers
# instead of cold ``exe:ghc`` subprocesses. Every other lane -- dry
# runs, native/legacy targets, a missing or non-``1`` opt-in, a
# missing broker module, or a pool that fails to open -- keeps the
# historical env apart from stripping every stale ``GHC_JVM_PIXEL_*``
# key (an absolute caller timing log rides only the eligible lane),
# so no stale endpoint can leak into cold compiles or recursively
# re-arm them. The older resident daemon/worker lifecycles above are
# untouched and stay disabled on the exe-ghc route exactly as before;
# this pool is entered only around the actual driver subprocess in
# ``main``, inside their scope. Pool-open failure warns once and
# continues cold (the deterministic fallback), never with a stale or
# half-pinned endpoint.
def _strip_pixel_env(env, keep_timing=False, keep_daemon=False):
    """Copy of ``env`` minus every ``GHC_JVM_PIXEL_*`` key.

    With ``keep_timing``, an absolute-path ``GHC_JVM_PIXEL_TIMING``
    caller value survives (the eligible lane's private log only);
    with ``keep_daemon``, the exact ``GHC_JVM_PIXEL_DAEMON=1`` opt-in
    survives for the pool/driver pair (the eligible lane only, where
    the gate already proved it). Every other pixel key -- above all a
    stale endpoint -- is removed. Never mutates its input.
    """
    stripped = {key: value for key, value in dict(env or {}).items()
                if not key.upper().startswith(PIXEL_ENV_PREFIX)}
    if keep_daemon and env and env.get(PIXEL_DAEMON_ENV, "") == "1":
        stripped[PIXEL_DAEMON_ENV] = "1"
    if keep_timing:
        timing = env.get(PIXEL_TIMING_ENV, "") if env else ""
        if isinstance(timing, str) and timing \
                and Path(timing).is_absolute():
            stripped[PIXEL_TIMING_ENV] = timing
    return stripped


def _pixel_pool_eligible(args, env, exe_ghc) -> bool:
    """True only for the managed warm-pool lane (see the Note above).

    Requires the exact ``GHC_JVM_PIXEL_DAEMON=1`` opt-in, a validated
    exe-ghc word (``exe_ghc`` from ``validate_exe_ghc_route``, so the
    route is the unified production one), a jar-backend ``--target``,
    and a non-dry run. Carries no filesystem or broker checks: a
    missing/failing broker degrades to the stripped cold env in
    :func:`_managed_pixel_pool`.
    """
    if getattr(args, "dry_run", False):
        return False
    if not exe_ghc:
        return False
    if str(getattr(args, "target", "") or "") \
            not in JAR_BACKEND_VARIANT_KEYS:
        return False
    raw = env.get(PIXEL_DAEMON_ENV, "") if env else ""
    return isinstance(raw, str) and raw == "1"


def _load_pixel_daemon():
    """The sibling ``pixel_daemon`` module, or None when unavailable.

    Plain import first (``scripts/`` is ``sys.path[0]`` for this
    runner and tests inject fakes through ``sys.modules``); the
    by-path fallback mirrors the ``unified_testsuite_argv`` load for
    exec_module'd copies. Unavailable disables the pool (cold env),
    never an import traceback before the driver run.
    """
    try:
        import pixel_daemon
        return pixel_daemon
    except ImportError:
        pass
    try:
        import importlib.util as _ilu
        _spec = _ilu.spec_from_file_location(
            "pixel_daemon", HERE / "pixel_daemon.py")
        if _spec is None or _spec.loader is None:
            return None
        module = _ilu.module_from_spec(_spec)
        _spec.loader.exec_module(module)
        return module
    except Exception:
        return None


@contextlib.contextmanager
def _managed_pixel_pool(args, env, exe_ghc):
    """Yield the driver env for one run, pool-managed when eligible.

    Eligible (see :func:`_pixel_pool_eligible`): enters the broker's
    ``managed_pixel_pool(args, base)`` where ``base`` is the env with
    stale pixel keys stripped (absolute timing kept) and yields the
    pool's env with the shared runner-heap default ensured. Every
    other path -- ineligible, no broker module/callable, a pool that
    fails to open, or a non-mapping yielded env -- warns (where the
    lane was requested) and yields the stripped cold env, so the
    driver run proceeds byte-identically to the historical route.
    The caller's ``env`` is never mutated.
    """
    if not _pixel_pool_eligible(args, env, exe_ghc):
        yield _with_runner_heap_default(_strip_pixel_env(env))
        return
    module = _load_pixel_daemon()
    pool_factory = getattr(module, "managed_pixel_pool", None) \
        if module is not None else None
    base = _strip_pixel_env(env, keep_timing=True, keep_daemon=True)
    if not callable(pool_factory):
        _warn("unified warm Pixel pool unavailable (no "
              "pixel_daemon.managed_pixel_pool); continuing with "
              "the cold compile")
        yield _with_runner_heap_default(base)
        return
    stack = contextlib.ExitStack()
    try:
        pooled = stack.enter_context(pool_factory(args, dict(base)))
    except Exception as exc:
        _warn("unified warm Pixel pool unavailable (%s); "
              "continuing with the cold compile" % (exc,))
        yield _with_runner_heap_default(base)
        return
    try:
        if not isinstance(pooled, dict):
            _warn("unified warm Pixel pool yielded a malformed env; "
                  "continuing with the cold compile")
            yield _with_runner_heap_default(base)
            return
        # The pool contract is "unchanged except endpoint"; merge over
        # ``base`` and re-pin the opt-in so a broker that strips every
        # pixel key before adding its endpoint cannot disarm the seam.
        pooled_env = {**base, **pooled}
        pooled_env[PIXEL_DAEMON_ENV] = "1"
        yield _with_runner_heap_default(pooled_env)
    finally:
        stack.close()


def maybe_start_managed_daemon(args, env):
    """Start the per-run daemon; return ``(daemon, env)``.

    ``daemon`` is a started ``ManagedDaemon`` (its socket already
    pinned into the returned env) or None when the daemon is
    disabled, inapplicable, or unavailable. Success pins the socket
    via the lifecycle helper; every requested-but-unavailable path
    warns once and returns a daemon-stripped copy (cold fallback);
    disabled/inapplicable paths return the env untouched. All paths
    ensure the shared ``-Xmx4g`` runner-JVM heap default.
    """
    if _exe_ghc_route_applies(args.hc, args.target, env):
        # See Note [exe-ghc backend driver route for jar lanes]: the
        # unified exe serves compiles in-process, so the legacy
        # resident daemon is disabled on this route and its routing
        # keys never reach child compiles.
        return None, _with_runner_heap_default(
            _strip_daemon_env_fallback(env))
    try:
        import ghc_daemon_lifecycle as lifecycle
    except ImportError as exc:
        _warn("resident daemon lifecycle unavailable (%s); "
              "continuing without per-run daemon management" % (exc,))
        if _daemon_requested_inline(env):
            # Requested but unmanageable: strip inline (the module
            # that owns the canonical strip set is the one missing)
            # so children never dial a dead daemon.
            return None, _with_runner_heap_default(
                _strip_daemon_env_fallback(env))
        return None, _with_runner_heap_default(env)
    if not is_jar_target(args.target):
        return None, _with_runner_heap_default(env)
    if not _resident_daemon_requested(env):
        return None, _with_runner_heap_default(env)
    native = env.get(COMPILER_ADAPTER_ENV, "") \
        if Path(args.hc).name == COMPILER_ADAPTER_FILENAME else args.hc
    if not native or not Path(native).is_absolute() or \
            not Path(native).is_file():
        _warn("resident daemon enabled but no usable installed compiler "
              "(%r); continuing with the cold compile" % (native,))
        return None, _with_runner_heap_default(
            _strip_resident_daemon_env(env, lifecycle))
    try:
        daemon = lifecycle.ManagedDaemon(native, env)
        socket_path = daemon.start()
    except lifecycle.DaemonUnavailable as exc:
        _warn("resident daemon unavailable (%s); continuing with "
              "the cold compile" % (exc,))
        return None, _with_runner_heap_default(
            _strip_resident_daemon_env(env, lifecycle))
    except (OSError, ValueError) as exc:
        _warn("resident daemon failed to start (%s); continuing with "
              "the cold compile" % (exc,))
        return None, _with_runner_heap_default(
            _strip_resident_daemon_env(env, lifecycle))
    print("run_upstream_runtests: resident daemon serving on %s"
          % (socket_path,))
    return daemon, _with_runner_heap_default(
        lifecycle.daemon_env_for_run(env, socket_path))


#: Resident-worker env contract shared with the compiler adapter
#: (``RESIDENT_WORKER_ENV`` / ``RESIDENT_WORKER_CLASSPATH_ENV`` /
#: ``RESIDENT_WORKER_MAIN`` there; repeated here so this runner never
#: imports Slot-9-owned modules). The socket path travels in the
#: EXISTING ``GHC_JVM_RESIDENT_WORKER`` value (path-like = socket
#: mode in the adapter), never a new ``GHC_JVM_*`` env name, so
#: ``audit_flag_sprawl`` inventories no new flag.
RESIDENT_WORKER_ENV = "GHC_JVM_RESIDENT_WORKER"
RESIDENT_WORKER_CLASSPATH_ENV = "GHC_JVM_WORKER_CLASSPATH"
RESIDENT_WORKER_MAIN = "ghcjvm.compiler.driver.ResidentSourceWorker"
RESIDENT_WORKER_SOCKET_NAME = "resident-worker.sock"

#: Bounded waits (seconds) for the managed resident worker: startup
#: readiness mirrors the warm pool's spawn bound; one proxied
#: request may wait out the worker's own request bound plus slack
#: (mirrors ``RESIDENT_WORKER_TIMEOUT_MS`` in the adapter), and
#: shutdown stays inside a short terminate grace.
RESIDENT_WORKER_START_TIMEOUT_S = 120.0
RESIDENT_WORKER_REQUEST_TIMEOUT_S = 630.0
RESIDENT_WORKER_STOP_TIMEOUT_S = 10.0

#: The worker's own per-request bound (``MAX_TIMEOUT_MS`` in
#: ``ResidentSourceWorker``; the adapter sends exactly this). The
#: relay waits this plus slack, never an unbounded or shorter fixed
#: wait: a fixed short wait manufactures TIMEOUT_99 verdicts on
#: legitimate compiles, and a fixed 630s wait on a 1s request pins
#: the relay thread ten minutes past a dead worker.
RESIDENT_WORKER_MAX_TIMEOUT_MS = 600_000
RESIDENT_REQUEST_SLACK_S = 30.0


def _resident_request_wait_s(payload) -> float:
    """Bounded relay wait for one forwarded request (seconds).

    Derives from the request's own ``timeout_ms`` plus slack,
    clamped to ``[1, RESIDENT_WORKER_REQUEST_TIMEOUT_S]``; a payload
    without a usable integer bound (absent, bool, or non-numeric)
    takes the full worker bound plus slack, so the wait is never
    shorter than the verdict the worker may legitimately take.
    """
    raw = payload.get("timeout_ms") if isinstance(payload, dict) else None
    if isinstance(raw, bool) or not isinstance(raw, int):
        return RESIDENT_WORKER_REQUEST_TIMEOUT_S
    wait = raw / 1000.0 + RESIDENT_REQUEST_SLACK_S
    return min(max(wait, 1.0), RESIDENT_WORKER_REQUEST_TIMEOUT_S)

#: Unix socket path bound (macOS ``sun_path``; mirrors
#: ``ghc_daemon_lifecycle.MAX_SOCKET_PATH_BYTES``).
RESIDENT_WORKER_MAX_SOCKET_BYTES = 104

#: Plain ``-Xmx`` heap shape (mirrors the adapter's
#: ``_RESIDENT_WORKER_HEAP_RE``): digits plus an optional unit.
_RUNNER_WORKER_HEAP_RE = re.compile(r"-Xmx[0-9]+[kKmMgGtT]?$")


class ResidentWorkerUnavailable(RuntimeError):
    """The managed resident worker could not serve (cold fallback)."""


def _resident_worker_mode(env):
    """``"spawn"`` / ``"pinned"`` / None from the worker env value.

    A truthy shorthand opts into a runner-spawned persistent
    worker; an absolute path pins an operator-owned socket
    (probe-only, never spawned or stopped here); anything else is
    disabled and keeps the legacy cold path byte-identical.
    """
    raw = env.get(RESIDENT_WORKER_ENV, "")
    if not isinstance(raw, str) or not raw.strip():
        return None
    value = raw.strip()
    if value.lower() in _TRUTHY_ENV_VALUES:
        return "spawn"
    if Path(value).is_absolute():
        return "pinned"
    return None


def _strip_resident_worker_env(env) -> dict:
    """Copy of ``env`` without the worker-routing key (cold fallback)."""
    stripped = dict(env)
    stripped.pop(RESIDENT_WORKER_ENV, None)
    return stripped


def _probe_resident_socket(sock_path: str, timeout_s: float = 5.0) -> bool:
    """Bounded ping over a Unix socket; True only on a clean answer."""
    try:
        with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as conn:
            conn.settimeout(timeout_s)
            conn.connect(sock_path)
            conn.sendall(b'{"op":"ping"}\n')
            data = b""
            while b"\n" not in data:
                chunk = conn.recv(4096)
                if not chunk:
                    break
                data += chunk
    except (OSError, ValueError):
        return False
    try:
        reply = json.loads(data.split(b"\n", 1)[0].decode("utf-8"))
    except (UnicodeError, ValueError):
        return False
    return isinstance(reply, dict) and (
        reply.get("ok") is True or "rc" in reply)


# Note [Resident worker lifecycle for managed runs]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# When the operator opts into the resident worker
# (``GHC_JVM_RESIDENT_WORKER`` truthy shorthand), the driver run
# manages ONE persistent ``ResidentSourceWorker`` JVM for the whole
# sweep instead of paying a cold spawn per test: the worker speaks
# its stdio JSONL protocol to a runner-side relay thread, which
# fronts it with a Unix socket at ``<per-run dir>/resident-worker.sock``
# (the Java worker itself is stdio-only; the relay forwards whole
# JSONL lines verbatim, serialized by a lock because the worker is
# single-flight). The pinned socket path is exported back through
# the same env value (path-like), and the per-test adapter serves
# compiles over the socket directly. Startup is bounded (spawn
# ping, then a socket ping) and every failure warns once and
# continues cold with the worker key stripped (a copy; the
# caller's env is never mutated). ``stop()`` closes the listener,
# terminates the worker, and removes the state dir; ``main`` stops
# it in ``finally`` beside the daemon. An operator-pinned socket
# value is probe-only (adopted when live, stripped when dead),
# mirroring the daemon's pinned mode. No new CLI flags and no new
# env names: enablement, classpath, heap, and socket all travel
# via the existing curated contract. The persistent worker serves
# under its spawn-time env, so the adapter keeps staged compiles
# on the one-shot route (see Note [Adapter resident worker route]).
class ManagedResidentWorker:
    """Per-run persistent worker + Unix-socket relay lifecycle."""

    def __init__(self, worker_argv, environ, tmpdir=None,
                 start_timeout_s=RESIDENT_WORKER_START_TIMEOUT_S) -> None:
        self._argv = list(worker_argv)
        self._environ = dict(environ)
        self._tmpdir = tmpdir
        self._start_timeout_s = float(start_timeout_s)
        self._proc = None
        self._listener = None
        self._thread = None
        self._state_dir = None
        self._socket = None
        self._active = False
        self._stopped = threading.Event()
        self._lock = threading.Lock()

    @property
    def socket_path(self):
        """The socket this run pinned (None until :meth:`start`)."""
        return self._socket

    def start(self):
        """Spawn, ping, bind, and probe; return the socket path.

        Raises :class:`ResidentWorkerUnavailable` on any failure
        (state dir, spawn, spawn ping, bind, or socket probe), after
        tearing the partial start down so no JVM or dir leaks.
        """
        if self._active:
            assert self._socket is not None
            return self._socket
        base = (self._tmpdir or self._environ.get("TMPDIR")
                or os.environ.get("TMPDIR") or "/tmp")
        try:
            self._state_dir = Path(
                tempfile.mkdtemp(prefix="ghc-worker-", dir=base))
        except OSError as exc:
            raise ResidentWorkerUnavailable(
                "cannot create worker state dir under %r: %s"
                % (base, exc)) from exc
        self._socket = str(self._state_dir / RESIDENT_WORKER_SOCKET_NAME)
        if any(c in self._socket for c in ("\0", "\r", "\n")) \
                or len(self._socket.encode("utf-8")) \
                > RESIDENT_WORKER_MAX_SOCKET_BYTES:
            self._cleanup_dir()
            raise ResidentWorkerUnavailable(
                "worker socket path is unusable: %r" % (self._socket,))
        log_path = self._state_dir / "worker.log"
        try:
            handle = log_path.open("wb")
        except OSError as exc:
            self._cleanup_dir()
            raise ResidentWorkerUnavailable(
                "cannot open worker log %s: %s" % (log_path, exc)) from exc
        spawn_env = dict(os.environ)
        spawn_env.update(self._environ)
        try:
            self._proc = subprocess.Popen(
                list(self._argv), stdin=subprocess.PIPE,
                stdout=subprocess.PIPE, stderr=handle, text=True,
                encoding="utf-8", errors="replace",
                start_new_session=True, env=spawn_env)
        except OSError as exc:
            handle.close()
            self._cleanup_dir()
            raise ResidentWorkerUnavailable(
                "worker spawn failed: %s" % (exc,)) from exc
        finally:
            try:
                handle.close()
            except OSError:
                pass
        try:
            reply = self._stdio_request(
                {"op": "ping"}, self._start_timeout_s)
            if not (isinstance(reply, dict) and reply.get("ok") is True):
                raise ResidentWorkerUnavailable(
                    "worker failed its spawn ping: %r" % (reply,))
            listener = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
            listener.bind(self._socket)
            listener.listen(16)
            listener.settimeout(0.2)
            self._listener = listener
            self._thread = threading.Thread(
                target=self._serve_loop, name="resident-worker-relay",
                daemon=True)
            self._thread.start()
            if not _probe_resident_socket(self._socket):
                raise ResidentWorkerUnavailable(
                    "worker socket did not answer a ping: %s"
                    % (self._socket,))
        except ResidentWorkerUnavailable:
            self.stop()
            raise
        except (OSError, ValueError) as exc:
            self.stop()
            raise ResidentWorkerUnavailable(
                "worker failed to start: %s" % (exc,)) from exc
        self._active = True
        return self._socket

    def _stdio_request(self, payload, wait_s):
        """One JSONL round trip on the worker's stdio (bounded)."""
        proc = self._proc
        if proc is None or proc.stdin is None or proc.stdout is None:
            raise ResidentWorkerUnavailable("worker is not spawned")
        line = json.dumps(payload, separators=(",", ":"))
        try:
            proc.stdin.write(line + "\n")
            proc.stdin.flush()
        except (OSError, ValueError) as exc:
            raise ResidentWorkerUnavailable(
                "worker stdin write failed: %s" % (exc,)) from exc
        ready, _, _ = select.select([proc.stdout], [], [], wait_s)
        if not ready:
            raise ResidentWorkerUnavailable(
                "no worker response within %.1fs" % (wait_s,))
        text = proc.stdout.readline()
        if not text or not text.strip():
            raise ResidentWorkerUnavailable("worker closed stdout")
        try:
            reply = json.loads(text.strip())
        except ValueError as exc:
            raise ResidentWorkerUnavailable(
                "worker sent a non-JSON line: %s" % (exc,)) from exc
        if not isinstance(reply, dict):
            raise ResidentWorkerUnavailable("worker reply is not an object")
        return reply

    def _serve_loop(self) -> None:
        listener = self._listener
        if listener is None:
            return
        while not self._stopped.is_set():
            try:
                conn, _ = listener.accept()
            except socket.timeout:
                continue
            except OSError:
                return
            try:
                self._handle_conn(conn)
            except (OSError, ValueError, ResidentWorkerUnavailable):
                pass
            finally:
                try:
                    conn.close()
                except OSError:
                    pass

    def _handle_conn(self, conn) -> None:
        with conn.makefile("rwb") as fh:
            while not self._stopped.is_set():
                raw = fh.readline()
                if not raw:
                    return
                if not raw.strip():
                    continue
                # The worker is single-flight: serialize the whole
                # round trip so concurrent adapter connections can
                # never interleave on its stdio protocol stream.
                with self._lock:
                    payload = json.loads(raw.decode("utf-8"))
                    reply = self._stdio_request(
                        payload, _resident_request_wait_s(payload))
                fh.write((json.dumps(reply, separators=(",", ":"))
                          + "\n").encode("utf-8"))
                fh.flush()

    def stop(self) -> None:
        """Close the relay, terminate the worker, remove the dir."""
        self._stopped.set()
        self._active = False
        listener, self._listener = self._listener, None
        if listener is not None:
            try:
                listener.close()
            except OSError:
                pass
        thread, self._thread = self._thread, None
        if thread is not None:
            thread.join(timeout=5)
        proc, self._proc = self._proc, None
        if proc is not None:
            if proc.poll() is None:
                try:
                    proc.terminate()
                except (OSError, ProcessLookupError):
                    pass
                try:
                    proc.wait(timeout=RESIDENT_WORKER_STOP_TIMEOUT_S)
                except (OSError, subprocess.SubprocessError):
                    try:
                        proc.kill()
                    except (OSError, ProcessLookupError):
                        pass
                    try:
                        proc.wait(timeout=RESIDENT_WORKER_STOP_TIMEOUT_S)
                    except (OSError, subprocess.SubprocessError):
                        pass
            for stream in (proc.stdin, proc.stdout):
                try:
                    if stream is not None:
                        stream.close()
                except (OSError, ValueError):
                    pass
        self._cleanup_dir()

    def _cleanup_dir(self) -> None:
        if self._state_dir is not None:
            shutil.rmtree(self._state_dir, ignore_errors=True)
        self._state_dir = None

    def close(self) -> None:
        """Idempotent shutdown plus owned-dir cleanup."""
        self.stop()

    def __enter__(self) -> "ManagedResidentWorker":
        self.start()
        return self

    def __exit__(self, *exc: object) -> None:
        self.close()


def _resident_worker_java(env):
    """Recorded-JDK ``java`` for the spawn, or None (never a PATH guess).

    ``JAVA_HOME`` first (the runner env binds the JDK, as the
    adapter's target does), then the ``java`` beside a ``javac`` on
    the env's PATH. Anything else refuses fail-closed to cold.
    """
    home = env.get("JAVA_HOME", "")
    if isinstance(home, str) and home.strip():
        cand = Path(home.strip()) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    javac = shutil.which("javac", path=env.get("PATH") or None)
    if javac:
        cand = Path(javac).resolve().parent / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _resident_worker_spawn_argv(env, java):
    """Worker spawn argv, or ``(None, reason)`` when unconfigurable."""
    raw_cp = env.get(RESIDENT_WORKER_CLASSPATH_ENV, "")
    if not isinstance(raw_cp, str) or not raw_cp.strip() \
            or any(c in raw_cp for c in ("\0", "\r", "\n")):
        return None, "%s must name the worker classpath" \
            % (RESIDENT_WORKER_CLASSPATH_ENV,)
    entries = [e for e in raw_cp.strip().split(os.pathsep) if e.strip()]
    if not entries:
        return None, "%s must name the worker classpath" \
            % (RESIDENT_WORKER_CLASSPATH_ENV,)
    for entry in entries:
        if not Path(entry).is_absolute() or not Path(entry).exists():
            return None, "classpath entry is not an existing absolute " \
                "path: %r" % (entry,)
    heap_raw = env.get(RUNNER_JVM_HEAP_ENV, "")
    if isinstance(heap_raw, str) and heap_raw.strip():
        heap = heap_raw.strip()
        if _RUNNER_WORKER_HEAP_RE.fullmatch(heap) is None:
            return None, "%s must be a plain -Xmx flag, got %r" \
                % (RUNNER_JVM_HEAP_ENV, heap_raw)
    else:
        heap = RUNNER_JVM_HEAP_DEFAULT
    return [str(java), heap, "-cp", os.pathsep.join(entries),
            RESIDENT_WORKER_MAIN], ""


def maybe_start_resident_worker(args, env):
    """Start the per-run resident worker; return ``(worker, env)``.

    ``worker`` is a started ``ManagedResidentWorker`` (its socket
    already pinned into the returned env under the existing worker
    key) or None when the route is disabled, inapplicable,
    probe-only (operator pin adopted), or unavailable. Every
    requested-but-unavailable path warns once and returns a
    worker-stripped copy (cold/one-shot fallback in the adapter);
    disabled/inapplicable paths return the env untouched apart
    from the shared runner-JVM heap default. See Note [Resident
    worker lifecycle for managed runs].
    """
    if exe_ghc_route_requested(env) and is_jar_target(args.target):
        # See Note [exe-ghc backend driver route for jar lanes]: the
        # legacy resident worker fronts the retired Java compiler,
        # so it stays disabled (and unpinned) on the unified route.
        # This guard also runs before validation of the adapter path.
        return None, _with_runner_heap_default(
            _strip_resident_worker_env(env))
    if not is_jar_target(args.target):
        return None, _with_runner_heap_default(env)
    mode = _resident_worker_mode(env)
    if mode is None:
        return None, _with_runner_heap_default(env)
    if mode == "pinned":
        sock = env.get(RESIDENT_WORKER_ENV, "").strip()
        if any(c in sock for c in ("\0", "\r", "\n")) \
                or len(sock.encode("utf-8")) \
                > RESIDENT_WORKER_MAX_SOCKET_BYTES \
                or not _probe_resident_socket(sock):
            _warn("resident worker socket %r is not live; continuing "
                  "with the cold compile" % (sock,))
            return None, _with_runner_heap_default(
                _strip_resident_worker_env(env))
        return None, _with_runner_heap_default(env)
    java = _resident_worker_java(env)
    if java is None:
        _warn("resident worker enabled but no usable JDK java "
              "(JAVA_HOME or javac sibling); continuing with the "
              "cold compile")
        return None, _with_runner_heap_default(
            _strip_resident_worker_env(env))
    worker_argv, reason = _resident_worker_spawn_argv(env, java)
    if worker_argv is None:
        _warn("resident worker misconfigured (%s); continuing with "
              "the cold compile" % (reason,))
        return None, _with_runner_heap_default(
            _strip_resident_worker_env(env))
    spawn_env = dict(env)
    native = env.get(COMPILER_ADAPTER_ENV, "") \
        if Path(args.hc).name == COMPILER_ADAPTER_FILENAME else args.hc
    if native and Path(native).name == JVM_COMPILER_BASENAME:
        # The worker JVM discovers its install tree from
        # GHC_JVM_HOME; derive the prefix from the bound compiler
        # exactly as the daemon path resolves it (caller value wins).
        spawn_env.setdefault(
            "GHC_JVM_HOME", str(Path(native).resolve().parent.parent))
    worker = ManagedResidentWorker(worker_argv, spawn_env)
    try:
        socket_path = worker.start()
    except (ResidentWorkerUnavailable, OSError, ValueError) as exc:
        _warn("resident worker unavailable (%s); continuing with "
              "the cold compile" % (exc,))
        return None, _with_runner_heap_default(
            _strip_resident_worker_env(env))
    print("run_upstream_runtests: resident worker serving on %s"
          % (socket_path,))
    managed = _with_runner_heap_default(dict(env))
    managed[RESIDENT_WORKER_ENV] = socket_path
    return worker, managed


def main(argv=None) -> int:
    args = parse_args(argv)
    if args.only_way is not None:
        if args.way != "normal":
            raise SystemExit("--way and --only-way conflict; use one")
        args.way = args.only_way
    args.way = normalize_way(args.way)
    validate_way(args.way)
    args.target = validate_variant_target(args.target)
    check_way_for_target(args.way, args.target)
    # See Note [Pixel P0 ng-ncg b2: repo-level optimized ways need
    # translation]: the driver channel carries the upstream-known way
    # while the repo way stays on ``args.way`` for ingest facets and
    # run IDs.  The opt flag joins ``always_flags`` below so driver
    # compilations, ``TEST_HC_OPTS``, and makefile recipes share it.
    args.driver_way, args.driver_opt_flag = resolve_driver_way(args.way)
    args.only = validate_only_names(args.only)
    if args.shard is not None:
        try:
            args.only = resolve_shard_selection(args)
        except ValueError as exc:
            raise SystemExit(str(exc))
    if args.cluster_report and not args.ingest_into:
        raise SystemExit("--cluster-report requires --ingest-into")
    if getattr(args, "source_way", None) is not None:
        if not args.ingest_into:
            raise SystemExit("--source-way requires --ingest-into")
        if (not isinstance(args.source_way, str)
                or not args.source_way.strip()
                or "\0" in args.source_way):
            raise SystemExit("bad --source-way %r: pass the evidence way "
                             "label (e.g. normal)" % (args.source_way,))
    if args.ingest_into and args.speed == 2:
        # The pixel-matrix ingest maps phase-ambiguous conditional
        # duplicates (``gadt/records``: ``compile`` under ``fast()``
        # vs ``compile_and_run`` otherwise) to the default-speed
        # branch; a ``--speed 2`` sweep runs the other branch, so
        # ingesting it would misattribute a real verdict.  Refuse
        # honestly instead of silently misrecording.
        raise SystemExit("--ingest-into refuses --speed 2 (fast mode runs "
                         "the alternate branch of conditional-duplicate "
                         "tests such as gadt/records, which ingest maps "
                         "to the default-speed branch)")
    if not args.hc:
        raise SystemExit("no compiler: pass --hc or set $TEST_HC")
    if not args.ghc_src:
        raise SystemExit("no GHC source tree: pass --ghc-src or set $GHC_SRC")
    # See Note [exe-ghc backend driver route for jar lanes]: validate
    # the explicit unified-exe route before any probe/staging, so a
    # missing or mismatched stage1 exe (or boot archive) refuses
    # fail-closed here -- including --dry-run preflights -- instead
    # of surfacing as opaque per-test compile failures.  ``None`` on
    # every other lane keeps the historical route byte-identical.
    exe_ghc = validate_exe_ghc_route(args.hc, args.target)
    if exe_ghc:
        print("backend-driver: exe-ghc (%s)" % exe_ghc)
    validate_ghc_src(args.ghc_src,
                     require_utils=getattr(args, "use_test_mk", False),
                     config_file=args.config_file)
    # Captured before the config default below and the staged
    # ``args.top`` redirect: only the pristine configuration may
    # arm the makefile-compile gate (see _mkc_arming_config_clean).
    mkc_config_clean = _mkc_arming_config_clean(
        args.config_file, args.top, args.rootdir,
        args.allow_foreign_testsuite)
    if args.config_file is None:
        args.config_file = str(Path(args.ghc_src) / "testsuite" / "config"
                               / "ghc")
    if not Path(args.config_file).is_file():
        raise SystemExit("no driver config file at %s (pass --config-file "
                         "or set $CONFIG)" % args.config_file)
    if args.threads is not None and args.threads < 1:
        raise SystemExit("--threads must be >= 1")
    if getattr(args, "use_test_mk", False):
        # See Note [test.mk parity]: in-tree runs, no perf tests.
        args.local = True
        args.skip_perf_tests = True
    elif (not getattr(args, "skip_perf_tests", False)
            and os.environ.get("SKIP_PERF_TESTS", "").strip().upper()
            in ("YES", "1", "TRUE")):
        args.skip_perf_tests = True
    if args.always_flags is None:
        extra = os.environ.get("EXTRA_HC_OPTS", "")
        base = (TEST_MK_CANONICAL_FLAGS
                if getattr(args, "use_test_mk", False)
                else DEFAULT_COMPILER_ALWAYS_FLAGS)
        args.always_flags = base + (" " + extra if extra else "")
    if getattr(args, "driver_opt_flag", ""):
        # Repo-level optimized way (see resolve_driver_way): the level
        # travels after the base flags (and after $EXTRA_HC_OPTS) so it
        # wins; the driver way token itself is already upstream-known.
        args.always_flags = (args.always_flags + " "
                             + args.driver_opt_flag).strip()
    python = args.python or os.environ.get("PYTHON") or sys.executable
    facts = probe_compiler_for_target(args.hc, args.target, python)
    # Lane 113 foreign-testsuite guard: fail closed BEFORE staging or
    # running anything when the testsuite tree is not the compiler's
    # own release (unmodified stock 9.14.1 vs a post-9.14.1
    # stable-ghc tree produced ~25 false skew failures).  The facts
    # above already carry the compiler version identity, so the
    # guard performs no further probing here.
    verify_testsuite_tree_matches_compiler(
        args.hc, args.ghc_src, args.target,
        allow_foreign=args.allow_foreign_testsuite, facts=facts)
    src_top = args.top or str(Path(args.ghc_src) / "testsuite")
    wanted = (list(args.rootdir) if args.rootdir
              else discover_default_rootdirs(args.ghc_src))
    # See Note [Staging when only the library suites are read-only]:
    # a writable top alone must not skip staging while a wanted
    # library suite stays read-only in the store.
    # Jar lanes force staging even on a writable top so the
    # have_th gate below always lands on a staged driver copy
    # (see stage_writable_top's ``force`` contract).
    staged = stage_writable_top(args.ghc_src, args.top, wanted,
                                force=is_jar_target(args.target))
    if staged is not None:
        args.top = staged
        # Writable mirrors for the libraries suites (default rootdirs
        # outside testsuite/); then the stock-stable-ghc Cabal-prefix
        # rewrite over the staged expectations (strict no-op unless
        # that target asked for it).
        mirror_library_tests_into_staged(args.ghc_src, staged, wanted)
        rewritten, replacements = \
            normalize_stock_stable_ghc_expectations(staged, args.target)
        if rewritten:
            print("stable-ghc-normalise: %d file(s), %d path(s) "
                  "Hadrian -> Cabal prefix" % (rewritten, replacements))
        # See Note [Jar-lane have_th gate (staged driver rewrite)].
        if is_jar_target(args.target) and \
                apply_have_th_gate_to_staged_driver(staged):
            print("have-th-gate: staged req_th consults config.have_th")
        # See Note [Exe-ghc JAR-lane unobservable target sizes (staged rewrite)]:
        # only on the validated exe-ghc JAR route; cannot install
        # the gate there aborts (fail closed) rather than letting a
        # host/cwd size false-PASS.  The T2182 ghc-pkg db pin below
        # stays for incidental Makefile queries only.
        if target_size_gate_applies(exe_ghc, args.target):
            if apply_target_size_gate_to_staged_driver(staged):
                print("target-size-gate: staged host-library size "
                      "metrics refuse before any ghc-pkg lookup")
            else:
                raise RuntimeError(
                    "target-size gate could not be installed on the "
                    "exe-ghc JAR lane; refusing to run rather than "
                    "risk a false-PASS host/cwd size metric")
        # See Note [w299 dynamic checked-C companion provisioning]:
        # register every schema-fitting upstream .c companion of the
        # effective tree in a runner-built pinned-shape index before
        # the copy gate below reads the env (never on dry runs: no
        # store writes for a printed argv).
        if exe_ghc and not args.dry_run:
            maybe_provision_checked_c_index(
                str(Path(staged) / "tests"), exe_ghc)
        # See Note [Checked-C .c/.h copies into .run (staged driver rewrite)]:
        # only on the
        # validated exe-ghc JAR route with the checked-C index set.
        if checked_c_copy_gate_applies(exe_ghc) and \
                apply_checked_c_copy_gate_to_staged_driver(staged):
            print("checked-c-copy-gate: staged .c/.h inputs are copied "
                  "into .run (opts.copy_files/wasm32 retained)")
        # See Note [Sandbox-copy gate for directory inputs]: independent
        # of the checked-C gate above; exe-ghc lane only.
        if exe_ghc and \
                apply_sandbox_copy_gate_to_staged_driver(staged):
            print("sandbox-copy-gate: staged directory inputs are copied "
                  "into .run (root symlinks rejected, nested symlinks "
                  "preserved)")
        # See Notes [w299 multimod main-is]
        # and [w299 pre_cmd setup marker]: exe-ghc route only.
        if exe_ghc:
            if apply_multimod_main_is_gate_to_staged_driver(staged):
                print("multimod-main-is-gate: staged multimod_compile "
                      "selects the link lane for unnamed/Main tops")
            if apply_pre_cmd_setup_gate_to_staged_driver(staged):
                print("pre-cmd-setup-gate: staged pre_cmd execution marks "
                      "setup compiles for the recipe shim")
            if apply_size_measurand_gate_to_staged_driver(staged):
                print("size-measurand-gate: missing artifacts fail measurement")
        # See Note [Jar-lane pinned HPC host-tool run_command exemption]:
        # only on lanes that configure a target wrapper (the helper
        # itself re-checks the pinned absolute tool at run time).
        if (needs_target_wrapper(args.target)
                or cross_emulator_for_facts(facts)) and \
                apply_hpc_host_tool_gate_to_staged_driver(staged):
            print("hpc-host-tool-gate: staged pinned {hpc} host-tool "
                  "run_command keeps normal timeout/comparisons, "
                  "no target wrapper")
        # See Note [Exe-ghc pure compile-only makefile_test gate (staged driver)]:
        # scripted after the HPC gate (its skip/wrap anchors are the
        # HPC-gated texts), only on the validated exe-ghc route and
        # only for the pinned immutable Nix source tree.
        if exe_ghc and mkc_config_clean and \
                (needs_target_wrapper(args.target)
                 or cross_emulator_for_facts(facts)):
            pinned_src = pinned_nix_ghc_src(args.ghc_src)
            if pinned_src and \
                    apply_makefile_compile_gate_to_staged_driver(
                        staged, pinned_src, expected_exe=exe_ghc):
                print("makefile-compile-gate: staged pure compile-only "
                      "makefile_test keeps upstream $MAKE, timeout and "
                      "comparisons, no target wrapper")
            elif not pinned_src:
                _warn("exe-ghc lane without the pinned Nix source tree: "
                      "the makefile-compile gate is inert, so "
                      "makefile_test keeps the blanket wrapper skip")
        elif exe_ghc and (needs_target_wrapper(args.target)
                          or cross_emulator_for_facts(facts)):
            _warn("exe-ghc lane with an explicit --config-file/--top/"
                  "--rootdir/--allow-foreign-testsuite override: the "
                  "makefile-compile gate is inert, so makefile_test "
                  "keeps the blanket wrapper skip")
        args.rootdir = _redirect_rootdirs_into_staged(
            args.rootdir, args.ghc_src, src_top, staged)
        print("staged-top: %s -> %s" % (src_top, staged))
        if not os.access(os.getcwd(), os.W_OK):
            # Relative outputs would land in a read-only cwd: keep
            # them beside the staged top instead of crashing (beside
            # the source top when there is no staged copy).
            staged_root = str(Path(staged).parent)
            if args.junit and not os.path.isabs(args.junit):
                args.junit = str(Path(staged_root) / Path(args.junit).name)
            if args.summary_file and not os.path.isabs(args.summary_file):
                args.summary_file = str(
                    Path(staged_root) / Path(args.summary_file).name)
    elif args.target == STABLE_GHC_PATH_NORMALIZE_TARGET:
        _warn("stock-stable-ghc without a staged copy: the Cabal "
              "source-prefix normalisation is skipped (a writable tree "
              "is never mutated), so HasCallStack backtrace goldens "
              "fail as before")
    if staged is None and exe_ghc and not args.dry_run:
        # See Note [w299 dynamic checked-C companion provisioning]:
        # a writable pristine tree still gets its dynamic index in
        # the child env (the copy gate stays inert above by design).
        maybe_provision_checked_c_index(
            str(Path(src_top) / "tests"), exe_ghc)
    if staged is None and checked_c_copy_gate_applies(exe_ghc):
        _warn("checked-C exe-ghc lane without a staged copy: the "
              ".c/.h copy gate is inert on a pristine driver (a "
              "writable tree is never mutated), so .c/.h inputs keep "
              "outward symlinks the adapter refuses")
    if staged is None and target_size_gate_applies(exe_ghc, args.target):
        raise RuntimeError(
            "exe-ghc JAR lane without a staged copy: the target-size "
            "gate cannot be installed on a pristine driver; refusing "
            "to run rather than risk a false-PASS host/cwd size metric")
    if staged is None and is_jar_target(args.target):
        _warn("jar lane without a staged copy: config.have_th=True "
              "is inert on a pristine driver (a writable tree is "
              "never mutated), so req_th tests keep the historical "
              "have_interp classification")
    if staged is None and (needs_target_wrapper(args.target)
                            or cross_emulator_for_facts(facts)):
        _warn("wrapped lane without a staged copy: the pinned HPC "
              "host-tool exemption is inert on a pristine driver "
              "(a writable tree is never mutated), so run_command "
              "keeps the blanket wrapper skip")
    if staged is None and exe_ghc and (needs_target_wrapper(args.target)
                                       or cross_emulator_for_facts(facts)):
        _warn("exe-ghc lane without a staged copy: the pure "
              "compile-only makefile_test gate is inert on a pristine "
              "driver (a writable tree is never mutated), so "
              "makefile_test keeps the blanket wrapper skip")
    # Jar-backend runs delegate TEST_HC through the compiler adapter:
    # the raw prefix wrapper answers no --info and cannot serve as
    # the driver's compiler seam (Slot-9-owned adapter; this runner
    # only references its path).  Native runs keep --hc verbatim.
    test_hc = resolve_test_hc(args.hc, args.target, python)
    ghc_pkg = resolve_ghc_pkg(args.hc, args.ghc_pkg, args.target,
                             facts["libdir"])
    # See Note [Jar-lane pinned HPC host-tool run_command exemption]:
    # capture the real oracle package tool before the db-pin shim
    # below may replace it with a temporary wrapper path.
    hpc_source_ghc_pkg = ghc_pkg
    # See Note [Jar-lane make recipes need a single-token TEST_HC]:
    # make recipes get the shim (single-token, executable) while the
    # driver channel below keeps the multi-token form byte-identical.
    # Native lanes shim to themselves (no output, no behavior change).
    # See Note [Recipe compiler dispatch for native-shaped pre_cmds]:
    # on legacy jar lanes the shim also routes native-shaped invocations
    # (pure C/object helpers, compile-only -c) to the native
    # companion beside ghc-pkg/--hc, and the staged driver's
    # {compiler} formatting routes through the same shim (env key
    # exported below); without a companion the plain shim stands.
    try:
        _multi_token_hc = len(shlex.split(test_hc)) > 1
    except ValueError:
        _multi_token_hc = True  # shim builder below refuses fail-closed
    # Toolchain companion for the recipe shim/pre-warm: the standard
    # native beside ghc-pkg/--hc wins; on the exe-ghc route the
    # validated unified exe itself is the fallback native toolchain
    # (see Note [exe-ghc backend driver route for jar lanes]).
    # Resolve before ghc_pkg_wrapper moves the tool into a temporary
    # directory. Only a native compiler can build ghc-config.
    prewarm_hc = native_companion_ghc(args.hc, ghc_pkg) if _multi_token_hc else ""
    recipe_native_hc = (prewarm_hc or exe_ghc or "") if _multi_token_hc else ""
    recipe_test_hc = test_hc_shim_for_make(test_hc, recipe_native_hc)
    if recipe_test_hc != test_hc:
        print("recipe-test-hc: %s -> %s" % (test_hc, recipe_test_hc))
    recipe_dispatch = bool(recipe_native_hc) and recipe_test_hc != test_hc
    if recipe_dispatch and staged is not None:
        if apply_recipe_compiler_gate_to_staged_driver(args.top):
            print("recipe-compiler-gate: staged {compiler} routes "
                  "through %s" % recipe_test_hc)
    if should_pin_ghc_pkg_db(args.ghc_pkg, args.hc, ghc_pkg,
                              facts["libdir"]):
        # Oracle-split layout (see ghc_pkg_wrapper): pin the default
        # db.  The content rule covers pixel.sh-mediated runs (pixel.sh
        # always forwards its validated auto-resolution via --ghc-pkg,
        # and may export it when the user passed --ghc-pkg explicitly,
        # so provenance alone cannot identify an auto-resolution);
        # the provenance rule keeps direct-runner auto-resolution of
        # non-sibling tools pinned exactly as before.  Explicit
        # selections of ordinary tools and standard layouts keep the
        # tool untouched.  On the exe-ghc jar lane the resolved
        # tool is the explicit split-oracle ghc-pkg while the
        # installed route probes a nonempty facts["libdir"], so
        # the pin db is that oracle tool's own verified libdir
        # (see ghc_pkg_pin_libdir) — it pins only the ghc-pkg shim
        # used by driver field queries and make recipes (test.mk's
        # parse-time ghc-bignum query); facts["libdir"] is left
        # exactly as probed (no target fact invented or rewritten)
        # and no compilation is routed to the companion.
        # hpc_source_ghc_pkg above already captured the unshimmed
        # tool for the HPC pin.
        ghc_pkg = ghc_pkg_wrapper(
            ghc_pkg, ghc_pkg_pin_libdir(ghc_pkg, facts["libdir"]))
    ghc_src = Path(args.ghc_src)
    top = Path(args.top) if args.top else ghc_src / "testsuite"
    timeout_prog = resolve_timeout_prog(args.timeout_prog, ghc_src, top,
                                        python)
    have_gdb, have_readelf = have_gdb_readelf()
    # Cross-native route: the probed target triple (not a new flag)
    # decides emulation.  Managed targets always wrap; other targets wrap
    # exactly when the probed (os, arch) needs an emulator.  ``cross``
    # marks genuine emulator runs so the driver records the honest
    # cross-compiling setting (jar runs keep the historical False).
    cross_emulator = ("" if needs_target_wrapper(args.target)
                      else cross_emulator_for_facts(facts))
    tools = {
        "ghc_pkg": ghc_pkg,
        "test_hc": test_hc,
        "timeout_prog": timeout_prog,
        "cross": bool(cross_emulator),
        "target_wrapper": resolve_target_wrapper(
            args.target, args.target_wrapper, python, facts),
        # hp2ps/haddock/hpc adjuncts anchor on the pre-shim ghc-pkg
        # (hpc_source_ghc_pkg): ghc_pkg may already be the /tmp db-pin
        # shim, whose directory carries no oracle adjuncts, while
        # --hc is the staged exe-ghc shim outside the oracle root
        # (see Note [hptool254]).
        "haddock": resolve_tool("haddock", args.hc,
                                hpc_source_ghc_pkg, args.haddock),
        "hp2ps": resolve_tool("hp2ps", args.hc,
                              hpc_source_ghc_pkg, args.hp2ps),
        # Production jar lanes only: the pinned oracle hpc derived
        # from the resolved oracle ghc-pkg (never a user/explicit,
        # sibling, or PATH executable -- see the HPC note above).
        "hpc": (pinned_oracle_hpc_from_ghc_pkg(hpc_source_ghc_pkg)
                if is_jar_target(args.target)
                else resolve_tool("hpc", args.hc,
                                  hpc_source_ghc_pkg, args.hpc)),
        "gs": resolve_tool("gs", args.hc, ghc_pkg, args.gs),
        "unlit": resolve_tool("unlit", args.hc, ghc_pkg, args.unlit),
        "have_gdb": have_gdb,
        "have_readelf": have_readelf,
        # Jar runs without a target package db (libdir == "") make no
        # GMP-bignum claim about the JVM target: probing the companion
        # ghc-pkg's host database here would leak the *host* toolchain's
        # bignum backend as a target fact. The companion tool itself is
        # still resolved (driver ``field ... library-dirs`` mechanics),
        # but the claim stays honestly False.
        "have_fast_bignum": (False if (is_jar_target(args.target)
                                       and not facts["libdir"])
                             else have_fast_bignum(ghc_pkg,
                                                   facts["libdir"])),
    }
    # Fail-open oracle-gap diagnostic: a bindist without the
    # settings-baked ``../bin/unlit`` fails every ``.lhs`` test, so say
    # so once up front (in dry runs too) instead of leaving 13 opaque
    # failures.  When a companion ``unlit`` resolved, additionally
    # close the gap with a ``-pgmL`` override (see
    # :func:`unlit_pgm_flag`): it joins the driver ``-e`` channel via
    # ``always_flags`` (``testsuite/config/ghc`` splits it into
    # ``config.compiler_always_flags``) and the makefile-test channel
    # via ``$EXTRA_HC_OPTS`` (``testsuite/mk/test.mk`` appends it to
    # ``TEST_HC_OPTS``), so driver-driven ``compile`` tests and
    # ``$MAKE`` recipes (``cabal01``/``Setup.lhs`` et al.) share the
    # same override.  Never fail closed, never skip: without a
    # companion the tests still run and fail loudly.
    unlit_flag = unlit_pgm_flag(facts["libdir"], tools["unlit"], exe_ghc=exe_ghc)
    if not unlit_flag and not exe_ghc:
        maybe_warn_unlit_gap(args.hc, facts["libdir"], tools["unlit"])
    if unlit_flag:
        print("run_upstream_runtests: closing settings-baked unlit gap "
              "with %s" % unlit_flag)
        args.always_flags = (args.always_flags + " " + unlit_flag).strip()
    # Upstream boilerplate.mk derives RUNGHC from TEST_HC's bindir when
    # the env is empty; resolve the recipe companions before the
    # dry-run exit so --dry-run prints the executed recipe env (see
    # Note [test.mk parity]).
    runghc = resolve_runghc(args.hc, ghc_pkg, args.runghc)
    test_cc = resolve_test_cc(getattr(args, "test_cc", None))
    bundle = test_mk_env_bundle(
        test_hc=test_hc, ghc_pkg=ghc_pkg, hp2ps=tools["hp2ps"],
        hpc=tools["hpc"], runghc=runghc, test_cc=test_cc,
        always_flags=args.always_flags,
        skip_perf_tests=getattr(args, "skip_perf_tests", False))
    if exe_ghc:
        # Dry-run visibility for the exe-ghc route's env dispatch
        # (the executed driver env pins the same words below).  On
        # the installed route the companions are the validated
        # prefix paths, derived here when the caller set none.
        installed_env = _exe_ghc_installed_env(exe_ghc)
        # Keep the validated caller word (prefix or merged boot jar)
        # over the prefix asset; unset fills from the prefix.  The
        # real dispatch below resolves the identical word.
        boot_word = exe_ghc_boot_jar_word(installed_env, os.environ)
        bundle = bundle + [
            (BACKEND_DRIVER_ENV, BACKEND_DRIVER_EXE_GHC),
            (EXE_GHC_ENV, exe_ghc),
            (COMPILER_ADAPTER_ENV, exe_ghc),
            (PRODUCTION_BOOT_JAR_ENV, boot_word),
        ] + [(key, value) for key, value in sorted(installed_env.items())
             if key != PRODUCTION_BOOT_JAR_ENV]
    argv = build_argv(args, facts, tools)
    if args.dry_run:
        for key, value in bundle:
            print("%s=%s" % (key, shlex.quote(value)))
        print(" ".join(argv))
        return 0
    # Note [Hermetic makefile-test child env]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # Every ``pre_cmd``/``makefile_test`` recipe (``plugins``
    # ``package.*``, ``ffi``/``rts`` ``*_setup``, ``mhu-perf``,
    # ``T7702``) re-invokes ``TEST_HC``/``ghc-pkg`` under the driver
    # child environment.  A worker-exported ``GHC_PACKAGE_PATH`` or
    # ``GHC_ENVIRONMENT`` (e.g. from a Nix develop shell pinning an
    # unrelated GHC) leaks a foreign package db into those
    # invocations, so the recipe fails with make exit 2 while the
    # compiler itself is healthy.  Scrub both keys fail-open (warn
    # once, keep running): the recipes then resolve exactly the
    # compiler under test, and no upstream expectation is touched.
    env = dict(os.environ)
    # GNU Make can import settings and alternate makefiles from the
    # environment before reading the selected rule. Keep these out of
    # the wrapped recipe lane, leaving native test runs unchanged.
    if exe_ghc and mkc_config_clean:
        for key in ("MAKEFLAGS", "MFLAGS", "GNUMAKEFLAGS", "MAKEFILES"):
            env.pop(key, None)
    # Note [w271-s4c: -Xmx4g propagation precedes every subprocess]:
    # the runner-JVM heap default must ride the driver child env from
    # its creation, not only from the resident lifecycle helpers
    # applied just before the driver launch below: pre-warm builds
    # and capability probes spawned in between inherit this env and
    # previously ran under the JVM-default heap, OOM-killing on the
    # large compiles the 4g bound exists for. Idempotent: the
    # lifecycle helpers re-apply the same default, and an explicit
    # caller ``GHC_JVM_RUNNER_HEAP`` is never overwritten.
    _with_runner_heap_default(env)
    if scrub_hostile_package_env(env):
        _warn("scrubbed hostile package env "
              "(GHC_PACKAGE_PATH/GHC_ENVIRONMENT) from the driver "
              "child environment: pre_cmd recipes now resolve only "
              "the compiler under test")
    # See Note [Jar-lane make recipes need a single-token TEST_HC]:
    # recipes execute through the shim; the driver channel (bundle,
    # ``--config compiler=``) already carries the multi-token form.
    env["TEST_HC"] = recipe_test_hc
    if recipe_dispatch:
        # See Note [Recipe compiler dispatch for native-shaped
        # pre_cmds]: the staged driver's {compiler} formatting
        # substitutes this shim; unset/inert on every other lane.
        env[RECIPE_COMPILER_SHIM_ENV] = recipe_test_hc
    if unlit_flag:
        # Makefile-test channel for the -pgmL override above: the
        # driver inherits this env, and test.mk appends it to every
        # sub-make's TEST_HC_OPTS (driver compilations already carry
        # the flag via always_flags).
        prev_extra = env.get("EXTRA_HC_OPTS", "")
        env["EXTRA_HC_OPTS"] = (prev_extra + " " + unlit_flag).strip()
    # The adapter resolves its installed prefix compiler from its env
    # key: default it to --hc for prefix-binary runs, preserve the
    # caller binding when --hc already names the adapter itself.
    if test_hc != args.hc:
        env.setdefault(COMPILER_ADAPTER_ENV, args.hc)
    if exe_ghc:
        # Pin (never default) the exe-ghc route's env dispatch: the
        # adapter's compiler-environment/sandbox seams read the same
        # validated words the driver child inherits, and a stale
        # inherited value must not reroute this run to the legacy
        # installed compiler.  The boot word is absolutized exactly
        # as validated; every other lane keeps the inherited env
        # untouched here.
        env[COMPILER_ADAPTER_ENV] = exe_ghc
        env[EXE_GHC_ENV] = exe_ghc
        env[BACKEND_DRIVER_ENV] = BACKEND_DRIVER_EXE_GHC
        # Installed route: pin every derived companion (RTS/native/
        # bcprov/licenses/libdir) so a stale inherited word from
        # another root cannot mix into this prefix's compile.  The
        # boot jar is the one exception: pinning the prefix asset
        # over the validated caller word would silently drop the
        # merged closure modules, so resolve it against the
        # pre-update env (unset fills from the prefix asset).
        installed_env = _exe_ghc_installed_env(exe_ghc)
        boot_word = exe_ghc_boot_jar_word(installed_env, env)
        env.update({key: value for key, value in installed_env.items()
                    if key != PRODUCTION_BOOT_JAR_ENV})
        if boot_word:
            env[PRODUCTION_BOOT_JAR_ENV] = boot_word
    env["GHC_PKG"] = ghc_pkg
    if args.timeout_prog or os.environ.get("TIMEOUT_PROG"):
        env["TIMEOUT_PROG"] = timeout_prog
    hsc2hs = resolve_hsc2hs(args.hc, ghc_pkg, args.hsc2hs)
    if hsc2hs:
        env["HSC2HS"] = hsc2hs
    # Export the resolved recipe companions so makefile recipes find
    # a same-toolchain interpreter (runghc/, T17171a/b) and C compiler
    # instead of failing on the oracle's missing ``bin/runghc``.
    # See Note [TEST_HC_OPTS parity for makefile recipes (w256-03)]:
    # ``TEST_HC_OPTS`` is the SAME validated flag string the driver
    # channel carries (``args.always_flags`` == the bundle's
    # ``TEST_HC_OPTS``), exported so ``pre_cmd`` recipes compile under
    # the identical flags instead of a stale worker value -- exactly
    # as ``test.mk`` exports it for its sub-makes.
    env["TEST_HC_OPTS"] = resolve_recipe_test_hc_opts(
        args.always_flags, env.get("TEST_HC_OPTS", ""))
    if runghc:
        env["RUNGHC"] = runghc
    if test_cc:
        env["TEST_CC"] = test_cc
        # Companion spellings for recipes using plain ``$(CC)``.
        env["CC"] = test_cc
    else:
        # Fail-open env-gap diagnostic (see maybe_warn_test_cc_gap):
        # without TEST_CC every $(TEST_CC) recipe fails opaquely.
        maybe_warn_test_cc_gap(test_cc)
    ar_prog = resolve_ar(facts["libdir"])
    if ar_prog:
        env["AR"] = ar_prog
    if getattr(args, "skip_perf_tests", False):
        env["SKIP_PERF_TESTS"] = "YES"
    unlit = tools["unlit"]
    # Makefile-test plumbing: upstream boilerplate.mk hard-requires
    # GHC_PKG/HSC2HS/HP2PS_ABS/HPC to exist (only HADDOCK is optional)
    # and test.mk runs the driver with ``export MAKE`` for the same
    # recipes.  Export exactly what resolved honestly; when hp2ps/hpc
    # are honestly absent the recipes fail closed at the boilerplate
    # existence check instead of running under a version-skewed tool.
    # TH-way make variables (see Note [TH-way make variables for
    # makefile tests] in th_way_make_env): without GhcDynamic in the
    # child env, TH recipes whose on-demand ghcconfig mk is missing
    # or torn silently select ghcThWayFlags=-static and fail the final
    # TH link with the AnnHelper.dyn_o error on host-dynamic bindists.
    env.update(th_way_make_env(facts))
    # On the gated exe-ghc lane pin the verified absolute gmake
    # path the staged predicate embeds (ambient $MAKE ignored);
    # every other lane keeps the historical resolve_make() word.
    make_prog = (verified_make_path()
                 if exe_ghc and mkc_config_clean else "") or resolve_make()
    if make_prog:
        env["MAKE"] = make_prog
    else:
        # Fail-open env-gap diagnostic (see maybe_warn_make_gap):
        # without MAKE every makefile recipe 127s, so say so once up
        # front instead of leaving hundreds of opaque failures.
        maybe_warn_make_gap(make_prog)
    # Recipe shell: a Nix bash preserves DYLD_LIBRARY_PATH where
    # Apple's /bin/sh would strip it (see resolve_shell).
    shell_prog = resolve_shell()
    if shell_prog:
        env["SHELL"] = shell_prog
    if tools["hp2ps"]:
        env["HP2PS_ABS"] = tools["hp2ps"]
    if tools["hpc"]:
        env["HPC"] = tools["hpc"]
    if tools["haddock"]:
        env["HADDOCK"] = tools["haddock"]
    path_dirs = child_path_bindirs(
        hc=args.hc, ghc_pkg=ghc_pkg, timeout_prog=timeout_prog,
        hsc2hs=hsc2hs, unlit=unlit, runghc=runghc, ar_prog=ar_prog)
    # See Note [w303 helper-tool PATH and locale parity]: helper
    # bindirs follow the pinned tool bindirs so bare ``cat``/``head``/
    # ``sleep`` resolve even on nix-only lane PATHs, and an unset
    # locale pins C.UTF-8 instead of leaving encoding ambient.
    env["PATH"] = child_path_string(
        path_dirs, helper_tool_bindirs(env), env.get("PATH", ""))
    pin_utf8_locale(env)
    # See Note [Serial ghc-config pre-warm for makefile tests]: a
    # fresh staged top always lacks the on-demand ghc-config binary
    # and config mk, which parallel makefile tests would otherwise
    # race to build (exit-2 / misattributed-output flakes).  Warm
    # them serially with the tree's own recipe before spawning the
    # driver; a skipped or failed warm-up keeps today's behavior plus
    # a loud warning.  See also Note [Jar-lane make recipes need a
    # single-token TEST_HC]: the recipe TEST_HC on jar lanes is a
    # shimmed adapter command that cannot emit a runnable native
    # binary, so the lane's native companion builds instead (names
    # still derive from the shim, exactly what in-run makes read).
    if recipe_test_hc != test_hc:
        native_hc = prewarm_hc
        if native_hc:
            prewarm_ghc_config(top, recipe_test_hc, env,
                               build_hc=native_hc)
        # Else: no native compiler to seed with; on-demand builds
        # proceed exactly as before this change (fail open).
    else:
        prewarm_ghc_config(top, test_hc, env)
    # See Note [Interpreter-debug capability probe]: a non-debug
    # TEST_HC binary refuses -D RTS sessions (interpreter/makefile
    # tests fail opaquely with [bad exit code (2)]); fail open with
    # one loud warning naming the binary.
    if not compiler_binary_has_debug_rts(test_hc):
        _warn("TEST_HC %r embeds a non-debug RTS (or the probe could "
              "not run it): `%s --run` sessions with -D RTS flags are "
              "refused (%s), so makefile/interpreter tests needing "
              "them fail with [bad exit code (2)]; use a debug-linked "
              "TEST_HC (in-tree build) for those tests"
              % (test_hc, test_hc, _DEBUG_RTS_REFUSAL_MARK))
    # See Note [None-safe driver launch]: the pinned driver is
    # re-executed through the inline transport, so a None perf stat
    # renders as 0 instead of killing the run before --junit /
    # --summary-file are written.  See Note [Driver outputs are
    # always written]: a driver that still dies (genuinely, before
    # writing) leaves junit.xml empty and no summary behind.
    # Guarantee usable outputs before any ingest, and report nonzero
    # when fallbacks were written (the driver's own exit is preserved
    # when its outputs were fine).
    # See Note [Driver SIGHUP disposition under nohup]: the forked
    # driver child resets SIGHUP to SIG_DFL before exec (POSIX only),
    # so nohup-inherited SIG_IGN never reaches process009 et al.
    # See Note [Resident daemon lifecycle for managed runs]: the
    # per-run daemon (if any) is stopped in the finally below, so
    # normal and exception exits never leak a serve child or a state
    # dir; outputs/ingest handling below is unchanged.
    daemon, env = maybe_start_managed_daemon(args, env)
    # See Note [Resident worker lifecycle for managed runs]: the
    # per-run resident worker (if any) is stopped in the finally
    # below beside the daemon, so normal and exception exits never
    # leak the worker JVM, its socket, or its state dir.
    worker = None
    try:
        worker, env = maybe_start_resident_worker(args, env)
        # See Note [Unified Pixel warm pool lifecycle]: the managed
        # warm pool (unified exe-ghc production jar lanes only) wraps
        # the actual driver run; every other lane yields the stripped
        # cold env and the launch below is unchanged.
        with _managed_pixel_pool(args, env, exe_ghc) as driver_env:
            # See Note [w303 stdin parity]: the driver reads no stdin of
            # its own (per-test input rides files/pipes inside testlib),
            # so pin DEVNULL -- deterministic EOF -- instead of inheriting
            # whatever the coordinator's stdin happens to be.
            proc = subprocess.run(build_driver_launch_argv(argv),
                                  env=driver_env,
                                  stdin=subprocess.DEVNULL,
                                  check=False,
                                  preexec_fn=_driver_preexec_fn())
    finally:
        if worker is not None:
            worker.stop()
        if daemon is not None:
            daemon.stop()
    outputs_rc = ensure_driver_outputs(args, proc.returncode)
    if args.ingest_into:
        rc = ingest_and_report(args)
        if rc != 0:
            return rc
    return outputs_rc if outputs_rc != 0 else proc.returncode


if __name__ == "__main__":
    sys.exit(main())
