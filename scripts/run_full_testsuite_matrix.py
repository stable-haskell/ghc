#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Full testsuite matrix runner: catalog x target x way.

Runs every catalog test through compile and (where the runner demands it)
run actions under a bounded sandbox, and emits a pixel-matrix-compatible
run store. Standard library only.

RETIRED (INV-QUAL-006, Slot 5): the CLI campaign runner below
(``main``) is retired and fails closed with exit 2. Run the upstream
driver instead::

  python3 -B scripts/run_upstream_runtests.py --ghc-src /path/to/ghc ...
  python3 -B scripts/ghc_testsuite_run.py --work-root ... [--only ...]

with ``--config target_wrapper=scripts/ghc_testsuite_target_wrapper.py``
for managed/cross targets (``temurin-jar``/``graal-jar``). This module
stays importable: the pure helpers (``canonical_way``,
``select_tests``, ``apply_shard``, ``classify_result``,
``apply_errmsg_filters``, ``merge_run_store``, ...) are shared with
``testsuite_pixel_matrix.py`` and the triad suites.

Usage (historical; retired):
  python3 -B scripts/run_full_testsuite_matrix.py --catalog docs/testing/testsuite-catalog.json \\
      --ghc-source /path/to/ghc --target stock-ghc-oracle --compiler /path/to/ghc \\
      --out-dir .build/tmp/matrix-stock-normal [--way normal] [--band 01...]
      [--suite <suite>...] [--shard I/M] [--limit N]
      [--runner-types compile,compile_and_run] [--jobs N]
      [--test-timeout 30] [--resume] [--ingest-into runs.json]
      [--warm-worker --worker-classpath CP --worker-recycle-every 500]
      [--reuse-compile-from matrix-run.json]

Filtering: --band/--suite select catalog subsets (repeatable and
comma-separated; bands accept ``01``..``16``, plain order numbers, or
band ids); --runner-types selects catalog runner actions (``r`` field
values such as ``compile``, ``compile_and_run``,
``multimod_compile_and_run``); --shard selects ``I/M`` (1-based,
deterministic modulo interleave) of the filtered list; --limit caps
the count. NOTE: shards are 1-based ``I/M``; ``0/M`` is rejected.

Ways map to upstream GHC flags for native-oracle targets
(``normal`` -> [], ``optasm`` -> [-O], ``O2`` -> [-O2],
``threaded1`` -> [-threaded], ``threaded2`` -> [-threaded -O],
``threaded2_O2`` -> [-threaded -O2],
``prof``/``profasm`` -> [-prof -fprof-auto],
``profthreaded`` -> [-prof -fprof-auto -threaded],
plus ``+RTS -N2 -RTS`` at program
runtime for threaded ways (``+RTS -p -RTS`` for prof ways, ``-N2`` added
for ``profthreaded``); ``--way O1``/``--way opt`` are aliases for
``optasm``). Upstream's
``-debug`` threaded1 flag is intentionally not passed: the pinned
oracle is not a debug build. Tests ineligible for --way via
``only_ways``/``omit_ways`` (catalog ``wl``) or ghci-way confinement
are reported ``SKIPPED:WAY_NA`` without invoking the compiler.

Verdicts per test: PASS / FAIL:* / EXPECTED_BROKEN / UNEXPECTED_PASS /
BLOCKED / SKIPPED. Runners this script cannot execute (ghci_script,
makefile_test, unknown) are reported as ``BLOCKED:UNSUPPORTED_RUNNER``
-- never a faked PASS. Backpack lanes (``backpack_compile``,
``backpack_compile_fail``, ``backpack_run``, ``backpack_typecheck``,
``backpack_typecheck_fail``) execute one ``<name>.bkp`` recipe via
``ghc --backpack`` (``-o`` for run, ``-fno-code -fwrite-interface``
for typecheck) with the same baseline/way/golden verdicts; compilers
whose subset refuses ``--backpack`` (the JVM wrapper driver: exit 2
naming the lane flag) never attempt the recipe, so no upstream golden
applies. A refusal on a success-expected lane (``backpack_compile``,
``backpack_typecheck``, ``backpack_run``) reports the missing product
feature honestly as ``BLOCKED:UNSUPPORTED_BACKPACK`` with the driver's
own diagnostic -- indefinite units, signatures, thinning/renaming, and
per-unit instantiation need upstream Backpack elaboration (indefinite
``.hi``) the subset compiler does not implement. A refusal on a
``_fail`` lane (``backpack_compile_fail``,
``backpack_typecheck_fail``) stays ``FAIL:COMPILE`` with the same
diagnostic: the recipe was never attempted, so the failure is
reported, never compared as a wrong error against the golden.
Native-oracle compiles mirror upstream
``testlib.simple_build``: single-module ``compile``/``compile_fail`` pass
``-c`` (never link), multi-module runners pass ``--make`` with all the tops
module, and every invocation carries the ``TEST_HC_OPTS`` baseline
(``-fno-diagnostics-show-caret``,
``-fprint-error-index-links=never``, ``-no-user-package-db``,
...). Compile-only runners verdict on compilation (plus the ``.stderr``
golden when one exists, matched against compiler stdout+stderr combined
per testlib.simple_build under the errmsg + whitespace normalizers); run
runners additionally execute and compare stdout/stderr/exit against the
upstream oracle files selected in ``find_expected_file`` candidate order.

Resume: every finished test is streamed immediately as one JSONL line
to ``<out-dir>/outcomes.jsonl`` (crash-safe) alongside its per-test
``result.json``; with --resume, tests already present in either are
skipped, so an interrupted campaign resumes with zero wasted work.
Ingest: ``<out-dir>/matrix-run.json`` is always written in
``testsuite_pixel_matrix.py ingest --matrix-run`` shard schema
(``commit``/``target``/``way``/``outcomes``); with --ingest-into PATH,
this run's outcomes are additionally merged into the run store at PATH
(created when missing) so ``testsuite_pixel_matrix.py render`` can
consume it directly.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shlex
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from datetime import datetime, timezone
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
try:
    from testsuite_pixel_matrix import (
        load_catalog as _load_catalog,
        classify_ingested as _classify_ingested,
        way_excluded as _way_excluded,
    )
except Exception:  # noqa: BLE001 -- standalone fallback below
    _load_catalog = None
    _classify_ingested = None
    _way_excluded = None

try:
    import testsuite_warm_worker as _warm
except Exception:  # noqa: BLE001 -- cold path stays available standalone
    _warm = None

SCHEMA = 1

# Upstream GHC way flags for native-oracle targets (compile-time). The
# interpreter pair (ghci/ghci-opt) has no meaning for batch compilation
# and maps to no flags; ghci-way confinement is handled by way gating.
WAY_HC_FLAGS = {
    "normal": [],
    "optasm": ["-O"],
    "O2": ["-O2"],
    "threaded1": ["-threaded"],
    "threaded2": ["-threaded", "-O"],
    "threaded2_O2": ["-threaded", "-O2"],
    # Profiling ways (CCS Slice 7+1): compile-time cost-centre
    # attribution plus the matching ``+RTS -p`` run lane. ``profasm``
    # shares ``prof``'s flags (the backend selects native codegen);
    # ``profthreaded`` adds SMP on both sides. Mirrored by
    # ``PROF_WAY_HC_FLAGS``/``PROF_WAY_RTS_FLAGS`` in
    # ``run_ccs_prof_ways_probe.py`` (the probe is standalone so the
    # triad can import it without the matrix harness).
    "prof": ["-prof", "-fprof-auto"],
    "profasm": ["-prof", "-fprof-auto"],
    "profthreaded": ["-prof", "-fprof-auto", "-threaded"],
}
# Runtime RTS flags appended to program argv for threaded/prof ways.
WAY_RTS_FLAGS = {
    "threaded1": ["+RTS", "-N2", "-RTS"],
    "threaded2": ["+RTS", "-N2", "-RTS"],
    "threaded2_O2": ["+RTS", "-N2", "-RTS"],
    "prof": ["+RTS", "-p", "-RTS"],
    "profasm": ["+RTS", "-p", "-RTS"],
    "profthreaded": ["+RTS", "-p", "-N2", "-RTS"],
}

# CLI aliases for matrix ways: bare -O level spellings map to the
# upstream .T gate key they mean (optasm is the optimized batch way).
WAY_ALIASES = {
    "O1": "optasm",
    "opt": "optasm",
    "O0": "normal",
}


def canonical_way(way: str) -> str:
    """Map a ``--way`` spelling to its canonical ``.T`` gate key."""
    return WAY_ALIASES.get(way, way)

# Targets whose compiler is a plain GHC binary invoked natively.
NATIVE_ORACLE_TARGETS = {"stock-ghc-oracle"}

# Opt flags for JVM-wrapper compilers (``jvm-unknown-java25-ghc`` and
# siblings): the demo driver parses its documented subset (one source
# file, ``-c`` for compile-only, ``-o``, ``-O0``/``-O1``/``-O2`` plus
# the GHC spellings ``-O``/``-Onot``/``-O3+``), so GHC batch
# flag ``--make`` and the matrix ``--target``/``--way`` pair must never
# appear in its argv -- the driver rejects them with exit 2
# (``unrecognized arguments``), which once turned every jvm-temurin
# campaign red. Compile-only tests pass ``-c`` (the driver's
# ``.hs -> .jstg -> .class`` plus ``Loader.check`` lane: no
# ``:Main.main`` entry, no Main-pruning, no fat-JAR packaging),
# mirroring upstream ``-c`` for non-``Main`` compile-only tests. The
# way survives as the opt flag below (``normal`` pins ``-O0`` so the
# unoptimized/optimized way distinction stays meaningful under the
# driver's ``-O1`` default); unknown ways fall back to the driver
# default (no flag). Profiling ways additionally carry their way-table
# compile flags verbatim: the driver's documented subset forwards
# ``-prof``/``-fprof-auto*``/``-threaded`` to the pinned frontend, where
# the CCS phase hook (``CcsProfPhaseHook``) arms attribution and the
# backend build JVM picks up the ``-Dghcjvm.codegen.prof*`` properties.
# The run lane maps ``WAY_RTS_FLAGS`` onto the same launch properties
# (see the ``+RTS`` translation in the run action); catalog ``hc``
# tokens naming extra profiling shapes ride the entry argv unchanged.
JVM_WRAPPER_OPT_FLAGS = {
    "normal": ["-O0"],
    "optasm": ["-O1"],
    "O1": ["-O1"],
    "opt": ["-O1"],
    "O2": ["-O2"],
    "threaded1": ["-O0"],
    "threaded2": ["-O1"],
    "threaded2_O2": ["-O2"],
    # Profiling ways (CCS Slice 7+1): the optimized lane plus the exact
    # ``WAY_HC_FLAGS`` profiling spellings, so ``--way prof`` compiles
    # reach the real JVM compiler pipeline (never stripped, never
    # re-spelled). ``profasm`` shares ``prof``'s flags; ``profthreaded``
    # adds ``-threaded`` (forwarded verbatim; SMP is inherent to the
    # JVM scheduler, and the hook ignores it while GHC validates it).
    "prof": ["-O1", "-prof", "-fprof-auto"],
    "profasm": ["-O1", "-prof", "-fprof-auto"],
    "profthreaded": ["-O1", "-prof", "-fprof-auto", "-threaded"],
}

# Baseline GHC flags for native-oracle targets, mirroring upstream
# ``testsuite/mk/test.mk`` TEST_HC_OPTS (which runtests.py feeds to every
# TEST_HC invocation as ``compiler_always_flags``; see also the
# ``TEST_HC_OPTS`` shim in ``scripts/run_stock_ghc_testsuite.py``). These
# are stderr-golden relevant: without ``-fno-diagnostics-show-caret`` and
# ``-fprint-error-index-links=never`` GHC >= 9.8 emits source carets and
# hyperlink footers that upstream ``.stderr`` goldens omit. ``-O0`` from
# the shim is intentionally absent: optimization level is way-controlled.
# ``-v0`` is likewise absent on purpose: upstream TEST_HC_OPTS carries no
# verbosity flag (only the interactive ``TEST_HC_OPTS_INTERACTIVE``
# variant adds ``-v0``), and testlib ``simple_build`` runs
# ``--make`` multimod compiles at default verbosity -- upstream
# ``.stderr`` goldens record the ``[N of M] Compiling`` progress lines,
# which a blanket ``-v0`` would silence into STDERR_MISMATCH failures.
NATIVE_BASELINE_FLAGS = [
    "-dcore-lint", "-dstg-lint", "-dcmm-lint",
    "-fno-dump-with-ways",
    "-no-user-package-db",
    "-rtsopts",
    "-fno-warn-missed-specialisations",
    "-fshow-warning-groups",
    "-fdiagnostics-color=never",
    "-fno-diagnostics-show-caret",
    "-fprint-error-index-links=never",
    "-Werror=compat",
    "-dno-debug-output",
]

# Baseline GHC diagnostic/lint flags for JVM-wrapper targets
# (``jvm-unknown-java25-ghc`` and siblings), mirroring the same upstream
# ``testsuite/mk/test.mk`` TEST_HC_OPTS the native baseline above
# carries. These are stderr-golden relevant: without
# ``-fno-diagnostics-show-caret`` and ``-fprint-error-index-links=never``
# GHC >= 9.8 emits source carets and hyperlink footers (plus the
# ``(in -Wdefault)`` group suffix from ``-fshow-warning-groups``) that
# upstream ``.stderr`` goldens omit. Only flags the wrapper driver
# forwards verbatim to the pinned frontend belong here: GHC-namespaced
# single tokens (``-f``/``-W``/``-d``) the driver passes through and GHC
# validates. Driver-rejected shapes (``--make``, ``--target``/``--way``)
# and native-only packaging flags (``-no-user-package-db``,
# ``-rtsopts``, ``-dcmm-lint``) stay out per INV-TEST-003 --
# normalizers are not weakened to absorb the difference.  (``-v0`` is in
# neither baseline: upstream TEST_HC_OPTS carries no verbosity flag.)
JVM_BASELINE_FLAGS = [
    "-fshow-warning-groups",
    "-fno-diagnostics-show-caret",
    "-fprint-error-index-links=never",
    "-fdiagnostics-color=never",
    "-fno-warn-missed-specialisations",
    "-fno-dump-with-ways",
    "-Werror=compat",
    "-dno-debug-output",
    "-dcore-lint",
    "-dstg-lint",
]

# File-level and fragment-level ``extra_hc_opts`` resolution (upstream
# ``executeSetups`` fidelity).  The catalog records only the per-test
# ``hc`` line, but upstream also applies file-wide ``setTestOpts``
# settings (``thisdir_settings`` runs before every per-test setup) and
# the static halves of ``'<flags> ' + config.<dynamic>`` runner flag
# concatenations.  Both are resolved here from the test's own ``.T``
# file with :mod:`testsuite_t_parser` -- pure static extraction, never
# executed, never guessed: anything dynamic resolves to nothing and the
# catalog value is used unchanged.  The result is cached per ``.T``
# file; an absent or unparsable file silently keeps catalog behavior.
_SUITE_HC_CACHE: dict = {}


def _t_file_suite(test: dict, ghcsource) -> tuple[list, dict] | None:
    """Parse (and cache) the test's own ``.T`` file.

    Returns ``(file_flags, by_name)`` where ``by_name`` maps test
    names to their raw parser records (which carry ``args_src``,
    ``exec`` fragments and ``em`` filters), or ``None`` when the
    parser is unavailable or the file cannot be read. Results are
    cached per ``.T`` path in :data:`_SUITE_HC_CACHE`.
    """
    try:
        from testsuite_t_parser import parse_t_file as _parse_t_file
    except Exception:  # noqa: BLE001 -- parser unavailable: catalog only
        return None
    key = str(test.get("f") or "")
    if not key:
        return None
    hit = _SUITE_HC_CACHE.get(key)
    if hit is None:
        try:
            parsed = _parse_t_file(
                Path(ghcsource) / key,
                t_relpath=key, suite_relpath=str(test.get("s", "")))
        except Exception:  # noqa: BLE001 -- unreadable .T: catalog only
            _SUITE_HC_CACHE[key] = None
            return None
        by_name = {}
        for rec in parsed.records:
            if rec.get("name"):
                by_name.setdefault(rec["name"], rec)
        _SUITE_HC_CACHE[key] = (list(parsed.file_hc_opts), by_name)
        hit = _SUITE_HC_CACHE[key]
    return hit


def _t_file_test_record(test: dict, ghcsource) -> dict | None:
    """The test's own parsed ``.T`` record (or ``None``).

    The record carries the raw ``args_src`` runner-flags spelling
    alongside the resolved ``exec`` fragments, so callers can tell a
    static-fragment ``+`` concat or module-level name apart from a
    plain string literal even when both resolve to the same tokens.
    """
    hit = _t_file_suite(test, ghcsource)
    if hit is None:
        return None
    _file_flags, by_name = hit
    return by_name.get(str(test.get("n", test.get("name", ""))))


def _t_file_hc_opts(test: dict, ghcsource) -> tuple[list, list | None]:
    """Return ``(file_flags, test_fragments)`` for *test*.

    ``file_flags`` is the file-wide static ``extra_hc_opts`` list (in
    source order, possibly empty).  ``test_fragments`` is the parser's
    static per-test ``hc`` list, or ``None`` when the parser yields
    nothing (or cannot run) so the caller keeps the catalog ``hc``.
    """
    hit = _t_file_suite(test, ghcsource)
    if hit is None:
        return [], None
    file_flags, by_name = hit
    rec = by_name.get(str(test.get("n", test.get("name", ""))))
    if rec is None:
        return list(file_flags), None
    frags = list(rec.get("exec", {}).get("hc", []) or [])
    return list(file_flags), (frags or None)


# Suffixes of non-Haskell compilation units (testlib ``c_src``: C,
# assembly, C--, objects, archives). The JVM-wrapper drivers accept
# exactly one Haskell source, so the matrix JVM branch strips these
# from the entry argv -- mirroring how the native branch passes them
# to GHC (which drives gcc/as for them) while the wrapper contract
# is "never C inputs" (see ``ghc_compile_argv``). Matching is by
# suffix plus exact staged name so an odd spelling never leaks a
# second positional into the single-source driver (exit 2 ``only
# one source file is supported``) where GHC compiles it with gcc.
NON_HASKELL_UNIT_SUFFIXES = (".c", ".s", ".S", ".cmm", ".o", ".a")


def jvm_entry_unique(hc_extra, entry, c_inputs, strip_entry_duplicates=True):
    """Entry-argv tokens for a JVM-wrapper compiler (unit-testable core).

    ``hc_extra`` is the tokenized catalog ``hc`` line, ``entry`` the
    single ``Path`` source the driver compiles, ``c_inputs`` the
    staged non-Haskell inputs. Drops every non-Haskell compilation
    unit -- by staged name and by suffix -- so a ``hc``-named
    ``T11983.c`` never becomes a second positional (driver exit 2
    ``only one source file is supported``) where GHC compiles it with
    gcc. The entry file / bare stem (the native no-double-source rule)
    is dropped only for link lanes (``strip_entry_duplicates``): a
    link-lane duplicate would turn the link into a false duplicate-main
    refusal, but compile lanes never link, so an ``hc`` token naming
    the entry is the test's own input and rides through -- the driver
    forwards redundant same-file spellings and GHC reports the
    duplicate itself (testsuite ``driver:MultiRootsErr``), exactly like
    upstream ``testlib`` which never dedupes. Everything else rides
    through: the single-source driver, not this filter, stays the loud
    judge of unknown options and second Haskell sources.
    """
    entry_names = {entry.name, entry.stem}
    c_names = {p.name for p in c_inputs}
    return [t for t in hc_extra
            if (t not in entry_names or not strip_entry_duplicates)
            and t not in c_names
            and Path(t).suffix not in NON_HASKELL_UNIT_SUFFIXES]

# Runners whose action is compilation only, success expected.
# The ``backpack_*`` lanes mirror upstream ``testlib`` exactly: one
# ``.bkp`` multi-unit recipe elaborated via ``ghc --backpack`` (see
# ``backpack_argv``); ``_typecheck`` adds ``-fno-code
# -fwrite-interface``, ``_run`` links with ``-o`` and executes.
COMPILE_OK = {"compile", "multimod_compile", "multi_compile", "compile_and_link",
              "compile-only", "compile_artifact",
              "backpack_compile", "backpack_typecheck"}
# Runners whose action is compilation only, failure expected.
COMPILE_FAIL = {"compile_fail", "multimod_compile_fail", "multi_compile_fail",
                "compile-fail",
                "backpack_compile_fail", "backpack_typecheck_fail"}
# Runners whose action is compile then execute the linked program.
RUNNERS_RUN = {"compile_and_run", "multimod_compile_and_run",
               "multi_compile_and_run", "warn_and_run", "run", "compile_run",
               "backpack_run"}
COMPILE_ONLY = COMPILE_OK  # legacy alias

#: Every upstream ``testlib`` Backpack lane the matrix executes (the
#: ``cabal``/``makefile_test``/``run_command`` Backpack entries stay
#: ``BLOCKED:UNSUPPORTED_RUNNER``: they need cabal or make, not just
#: ``ghc --backpack``).
BACKPACK_RUNNERS = frozenset({
    "backpack_compile", "backpack_compile_fail", "backpack_run",
    "backpack_typecheck", "backpack_typecheck_fail",
})
#: Backpack lanes whose verdict is compile-only (eligible for
#: ``--reuse-compile-from`` via :mod:`testsuite_warm_worker`).
BACKPACK_COMPILE_ONLY = frozenset({
    "backpack_compile", "backpack_compile_fail",
    "backpack_typecheck", "backpack_typecheck_fail",
})

#: Multimod lanes whose declared tops (``mm``/``top_module``) upstream
#: hands verbatim to one ``ghc --make`` invocation (see the compile
#: action in :func:`run_one` and Note [Multimod missing-top
#: fail-closed]).
MULTIMOD_RUNNERS = frozenset({
    "multimod_compile", "multi_compile",
    "multimod_compile_fail", "multi_compile_fail",
    "multimod_compile_and_run", "multi_compile_and_run",
})


# Note [Multimod missing-top fail-closed]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``multimod_compile`` hands its ``top_mod`` argument verbatim
# to one ``ghc --make`` invocation, so every declared file-shaped top
# is a load-bearing build root: a top absent from the suite tree fails
# the upstream build outright (``can't find module`` / ``no such
# file``, exit 1). The matrix used to drop unresolvable tops silently
# and degrade to a single-file ``-c`` of the primary source, which can
# report ``PASS`` for a lane whose declared build graph was never
# attempted (observed live: ``multimod_compile`` with ``mm='GhostTop'``
# over a tree containing only ``TriMod.hs`` compiled cleanly, and a
# declared ``[A, GhostB]`` pair compiled just ``A``). ``run_one`` now
# fails closed before spawning any compiler: a multimod lane with
# declared file-shaped tops that stage nothing reports
# ``SKIPPED:MISSING_TOP_MODULE`` naming the missing tops -- the same
# missing-input convention as ``MISSING_BACKPACK_RECIPE`` and
# ``NO_HASKELL_SOURCE`` -- on success and ``_fail`` lanes alike.
# Flag-shaped ``mm`` tokens (upstream flag spill such as ``-ddump-*``
# or ``-v0`` riding in ``top_mod`` position, e.g. ``simplCore/T9646``
# or ``programs/hs-boot``) and hierarchical tops (``Foreign.Ptr``) are
# not judged: only bare or ``.hs``/``.lhs``-suffixed tokens count as
# declared tops. Lanes with no declared tops (``multi_compile`` over
# prefix-staged trees, e.g. ``typecheck/T20524``) execute exactly as
# before.


# Note [P3 concurrent/rts C-input fast-fail] (Batch 41 Slot 4A).
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# JVM-wrapper compilers (``jvm-unknown-java25-ghc`` and siblings) take
# exactly one Haskell source and never compile C inputs (see
# ``jvm_entry_unique``): staged ``.c``/``.s``/``.cmm``/``.o``/``.a``
# companions -- whether named positionally in ``hc`` (upstream
# ``testlib`` c_src, e.g. ``rts/T21465 T21465_c.c``) or collected as
# catalog ``cs`` rows -- are stripped from the entry argv by suffix.
# The pinned frontend runs with ``-no-link``, so the missing native
# symbol is never caught there (``T21465.hs`` alone exports JSTG with
# exit 0 in ~0.7s); the link lane then recompiles the full ~207
# boot-document closure (~76s cold, over the 30s per-test deadline)
# before the program could ever fail at run time for the absent
# object. The outcome is deterministic: the link is unbuildable on
# this lane, yet the matrix burns the whole budget proving it --
# ``FAIL:COMPILE_TIMEOUT`` for ``concurrent/should_run``
# ``hs_try_putmvar002`` and ``rts`` ``T21465``/``T21556a``/
# ``T21556b``/``T2615`` on ``jvm-temurin/normal``.
#
# ``jvm_lane_c_inputs_refusal`` fails these closed before any compile
# is spawned: link-lane tests (every ``RUNNERS_RUN`` runner plus the
# linking ``compile_and_link``/``compile_artifact``) on a JVM lane
# whose staged tree carries C/Cmm companions (arch-filtered exactly
# like ``c_inputs``, but independent of ``hc`` naming so an
# ``hc``-named ``.c`` is caught too) or whose gates demand a C
# toolchain (``req_c``) report
# ``BLOCKED:UNSUPPORTED_C_INPUTS`` with attribution instead of
# burning the deadline. Compile-only lanes never link, so a lone
# ``.hs`` that typechecks still compiles exactly as before; native
# targets drive gcc/as for the companions exactly as before. The
# rule is property-based (staged companion shape, never test names);
# the suite leash is the Slot 4A rollout scope -- concurrent and rts
# triage only, every other suite byte-identical -- matching the slot
# constraint while Slots 2 & 7 own their suites.
#
# 48-5 extension (``ts-cluster-o2-codegen-fail-compile-timeout`` /
# ``ts-cluster-normal-codegen-fail-compile-timeout``): staging the
# real catalog against the pinned source shows 12 of the 164 O2 (168
# normal) ``codeGen`` ``FAIL:COMPILE_TIMEOUT`` rows carry staged
# C/Cmm companions the lane strips by contract (``CCallConv_c.c``,
# ``CallConv_<arch>.s``, ``MulMayOflo_full.cmm``, ``PopCnt_cmm.cmm``,
# ``T18527FFI.c``, ``T19149_c.c``, ``T20137C.c`` + ``req_c``,
# ``T20735_c.c`` + ``req_c``, ``T23034_c.c``, ``T5149_cmm.cmm``,
# ``cgrun069_cmm.cmm``) -- the same deterministic unbuildable-link
# shape, so the leash admits ``codeGen`` too. The remaining codeGen
# timeouts (152 O2 / 156 normal) plus the driver (9 O2), simplStg (1
# O2), and numeric (68 O2) timeouts stage companion-free: honest
# structural link-lane residual owned by the boot-archive reuse and
# buffered-assembly fixes, never laundered into a refusal. ``deriving``,
# ``indexed-types`` (Slots 2 & 10) and ``dependent``/``annotations``/
# ``cpranal`` (Slot 3) stay outside the leash, byte-identical.
def _p3_c_inputs_scope(suite: str) -> bool:
    """Whether *suite* is in this rule's triage scope.

    ``concurrent`` / ``rts`` (Slot 4A) and ``codeGen`` (48-5) plus
    everything below them (``concurrent/should_run``,
    ``rts/continuations``, ``codeGen/should_run``, ...).
    """
    return (suite in ("concurrent", "rts", "codeGen")
            or suite.startswith("concurrent/")
            or suite.startswith("rts/")
            or suite.startswith("codeGen/"))


#: Runners whose JVM-lane invocation links (and therefore needs every
#: native companion): all run runners plus the linking compile-only
#: shapes (see the ``link`` binding in ``run_one``).
LINK_RUNNERS_NEEDING_C = frozenset(RUNNERS_RUN) | {
    "compile_and_link", "compile_artifact",
}


def jvm_lane_c_inputs_refusal(*, runner: str, native: bool, suite: str,
                              staged, gates) -> str | None:
    """Fast-fail a JVM-lane link that cannot consume its C companions.

    Returns the ``BLOCKED:UNSUPPORTED_C_INPUTS`` detail, or ``None``
    when the test may proceed. Pure and unit-testable: ``staged`` is
    the staged path list, ``gates`` the catalog ``g`` list. Never
    fires for native targets (gcc/as own the companions there),
    never for non-linking runners (``-c`` never needs the objects),
    and never outside this slot's suite scope.
    """
    if native:
        return None
    if runner not in LINK_RUNNERS_NEEDING_C:
        return None
    if not _p3_c_inputs_scope(suite or ""):
        return None
    names = sorted({p.name for p in (staged or [])
                    if p.suffix in NON_HASKELL_UNIT_SUFFIXES
                    and _arch_match(p.name)})
    if names:
        return ("BLOCKED:UNSUPPORTED_C_INPUTS " + ",".join(names)
                + " (JVM lane strips C/Cmm inputs; link needs them)")
    if isinstance(gates, list) and "req_c" in gates:
        return ("BLOCKED:UNSUPPORTED_C_INPUTS req_c"
                " (JVM lane strips C/Cmm inputs; link needs them)")
    return None


# Heap-census RTS flags have no JVM execution: the RTS writes headed
# ``.prof`` cost-centre reports (``-p``) and ``-xc`` backtraces for
# real, but performs no heap census (no ``.hp`` writer), so these
# shapes are refused honestly instead of running decoratively.
JVM_UNSUPPORTED_HEAP_RTS = frozenset({
    "-hb", "-hc", "-hd", "-hm", "-hr", "-hy", "-hT", "-hC", "-h",
})

# Capability requests the JVM scheduler owns inherently: accepted and
# dropped (never forwarded to the program, never presented to getArgs
# as if they had taken effect). Exactly the way-table ``-N2`` shape;
# any other ``-N`` spelling fails closed like any unknown control.
JVM_ACKNOWLEDGED_SMP_RTS = frozenset({"-N2"})


def jvm_run_rts_translation(run_opts: list[str]) -> tuple[list[str], list[str], str | None]:
    """Split JVM-lane run options into JVM properties and program args.

    Returns ``(jvm_opts, prog_args, refusal)``. ``+RTS ... -RTS``
    brackets are consumed: ``-p``/``-prof`` arms ``-Dghcjvm.rts.prof``,
    ``-xc`` arms ``-Dghcjvm.rts.xc``, ``-po PATH``/``-poPATH`` routes
    ``-Dghcjvm.rts.profOutput`` (empty paths fail closed), and ``-N2``
    is acknowledged-and-dropped (SMP is inherent to the scheduler).
    The bracket itself never reaches the program, so ``getArgs`` parity
    with the oracle (which strips ``+RTS``) holds. Anything else
    effective inside a bracket -- heap-census flags, unknown ``-p...``
    tokens, other ``-N`` shapes, stray tokens, or an unterminated
    bracket -- returns a ``BLOCKED:UNSUPPORTED_RTS ...`` refusal
    (never silent, never a crash). Non-bracket tokens (program
    arguments, including bare dash-led ones) ride through verbatim.
    ``--`` is passed through and disables all further ``+RTS`` /
    ``-RTS`` processing (pinned ``rts/RtsFlags.c``: "The '--' argument
    is passed through to the program, but disables all further +RTS ...
    -RTS processing"), so markers after ``--`` ride through verbatim
    exactly like the oracle. Pure and unit-testable.
    """
    jvm_opts: list[str] = []
    prog_args: list[str] = []
    i, n = 0, len(run_opts)
    while i < n:
        tok = run_opts[i]
        i += 1
        if tok is None:
            continue
        if tok == "--":
            # Pinned RtsFlags.c rule: '--' passes through and ends RTS
            # processing, so it and everything after it are program args.
            prog_args.append(tok)
            prog_args.extend(a for a in run_opts[i:] if a is not None)
            break
        if tok != "+RTS":
            if tok == "-RTS":
                return [], [], ("BLOCKED:UNSUPPORTED_RTS lone -RTS "
                                "closes no bracket")
            prog_args.append(tok)
            continue
        end = i
        while end < n and run_opts[end] != "-RTS" and run_opts[end] != "--":
            end += 1
        if end >= n:
            return [], [], ("BLOCKED:UNSUPPORTED_RTS unterminated +RTS "
                            "bracket; refusing")
        if run_opts[end] == "--":
            # Pinned RtsFlags.c rule: '--' ends RTS processing in any
            # mode. The '+RTS' opener is swallowed as the mode switch
            # (it never reaches the program natively either) while
            # '--' and everything after it ride through verbatim.
            prog_args.append("--")
            prog_args.extend(a for a in run_opts[end + 1:] if a is not None)
            break
        j = i
        while j < end:
            r = run_opts[j]
            j += 1
            if r is None:
                continue
            if r in ("-p", "-prof"):
                jvm_opts.append("-Dghcjvm.rts.prof=true")
            elif r == "-xc":
                jvm_opts.append("-Dghcjvm.rts.xc=true")
            elif r == "-po":
                # GHC's own separate-value spelling (``-po PATH``);
                # the value rides even when dash-led (never confused
                # with the next control).
                if j >= end or not run_opts[j]:
                    return [], [], ("BLOCKED:UNSUPPORTED_RTS -po needs "
                                    "a non-empty path")
                jvm_opts.append("-Dghcjvm.rts.profOutput=" + run_opts[j])
                j += 1
            elif r.startswith("-po") and len(r) > 3:
                jvm_opts.append("-Dghcjvm.rts.profOutput=" + r[3:])
            elif r in JVM_ACKNOWLEDGED_SMP_RTS:
                continue
            elif r in JVM_UNSUPPORTED_HEAP_RTS or r.startswith("-h"):
                return [], [], ("BLOCKED:UNSUPPORTED_RTS heap-census " + r +
                                " has no JVM execution; refusing")
            elif r.startswith("-p"):
                return [], [], ("BLOCKED:UNSUPPORTED_RTS unknown profiling "
                                "option: " + r)
            elif r.startswith("-N"):
                return [], [], ("BLOCKED:UNSUPPORTED_RTS capability " + r +
                                " is not a JVM capability request; refusing")
            else:
                return [], [], ("BLOCKED:UNSUPPORTED_RTS effective " + r +
                                " is unsupported by the packaged runtime")
        i = end + 1
    return jvm_opts, prog_args, None


def jvm_is_jar_artifact(path) -> bool:
    """True when *path* is a ZIP/JAR artifact (magic bytes, never the name)."""
    try:
        with open(path, "rb") as fh:
            return fh.read(4) == b"PK\x03\x04"
    except OSError:
        return False


# --------------------------------------------------------------------------
# Normalizers (same contract as run_upstream_testsuite_campaign.py)
# --------------------------------------------------------------------------

def normalize_output(data: bytes) -> str:
    """Decode subprocess bytes; CRLF -> LF."""
    return data.decode("utf-8", errors="replace").replace("\r\n", "\n")


def normalise_whitespace(s: str) -> str:
    """Upstream ``testlib.normalise_whitespace``: squash all whitespace runs."""
    return " ".join(s.split())


def _modify_lines(s: str, f) -> str:
    out = "\n".join(f(line) for line in s.splitlines())
    if out and not out.endswith("\n"):
        out += "\n"
    return out


# Boot packages whose versions vary between the pinned source goldens
# and the oracle compiler (upstream spells this per test as e.g.
# ``normalise_version('ghc-internal', 'base')`` on T18406b, which the
# catalog does not record). Package versions are environmental noise,
# so the lite normalizers canonicalize them exactly the way upstream
# ``normalise_version_`` does (``pkg-<VERSION>-<HASH>``). Longer names
# come first so ``ghc-prim``/``ghc-internal`` win over bare ``ghc``.
_VERSION_NORMALIZED_PKGS = (
    "ghc-internal", "ghc-prim", "template-haskell", "transformers",
    "containers", "bytestring", "deepseq", "process", "text", "base",
    "ghc",
)


def _normalise_pkg_versions(s: str) -> str:
    pkgs = "|".join(re.escape(p) for p in _VERSION_NORMALIZED_PKGS)
    return re.sub("(" + pkgs + r")-[0-9.]+(?:-[0-9a-zA-Z+]+)?(?:-[0-9a-zA-Z+]+)?",
                  r"\1-<VERSION>-<HASH>", s)


# Exact upstream ``testlib`` patterns (pinned source): library-backtrace
# call sites are build-version noise (#10834) while user-code
# ``file:line:col`` diagnostic spans never match the ``, called at`` /
# ``in <package-id>:`` shape and stay strict.
_CALLSITE_RE = re.compile(r', called at (.+):[\d]+:[\d]+ in [<>\w\-\.]+:')
_TYCON_RE = re.compile(r'TyCon\s*\d+\#\#\d?\d?\s*\d+\#\#\d?\d?\s*',
                       flags=re.MULTILINE)


def _normalise_callstacks(s: str) -> str:
    """Exact port of upstream ``testlib.normalise_callstacks``.

    Normalizes only library ``, called at <path>:<line>:<col> in
    <pkg>:`` backtrace frames (e.g. the ``SafeLang15`` ``HasCallStack``
    drift ``169:13 vs 170:37``); user-code diagnostic locations,
    error codes, and messages are untouched. Upstream strips ``-prof``
    callstacks unless ``keep_prof_callstacks``; the matrix has no such
    option, so the upstream default (strip) applies.
    """
    def repl(matches):
        location = matches.group(1)
        location = re.sub(r'\\', '/', location)
        location = re.sub(r'//', '/', location)
        location = re.sub(r'libraries/\w+(-\w+)*/', '', location)
        location = re.sub(r'utils/\w+(-\w+)*/', '', location)
        location = re.sub(r'compiler/', '', location)
        location = re.sub(r'\./', '', location)
        return ', called at {0}:<line>:<column> in <package-id>:'.format(
            location)
    s = re.sub(_CALLSITE_RE, repl, s)
    s = s.replace('from ImplicitParams', 'from HasCallStack')
    s = re.sub(r'CallStack \(from -prof\):(\n  .*)*\n?', '', s)
    return s


def _normalise_type_reps(s: str) -> str:
    """Exact port of upstream ``testlib.normalise_type_reps``."""
    return re.sub(_TYCON_RE, 'TyCon FINGERPRINT FINGERPRINT ', s)


def normalise_errmsg_lite(s: str) -> str:
    """Portable subset of upstream ``testlib.normalise_errmsg``.

    Covers the platform- and version-dependent noise that otherwise
    breaks ``.stderr`` golden comparison: ``error:``/``Warning:``
    spellings, library call-stack line/columns, ``Typeable`` TyCon
    fingerprints, backslash separators, ``.exe``/``.wasm``/``.jsexe``
    suffixes, versioned/staged/cross compiler names, ``...plus N
    others`` counts, boot-package versions, bullet separators, and the
    unconditional linker/LLVM/strip/clang/Emscripten noise lines.

    Strictness (INV-TEST-003): user-code ``file:line:col`` spans,
    ``[GHC-*]`` codes, warning flags, and message text are never
    rewritten -- only the upstream noise shapes above collapse.
    Deliberately skipped: the ``aix``/``msys``-gated branches (never
    fire on this Linux lane) and the oracle-compiler basename rewrite
    (no ``config.compiler`` here; JVM-driver identity differences such
    as the ``.lhs`` refusal stay strict ``FAIL``).
    """
    s = _modify_lines(s, lambda line: re.sub(" error:", "", line))
    s = _modify_lines(s, lambda line: re.sub(" Warning:", " warning:", line))
    s = _normalise_callstacks(s)
    s = _normalise_type_reps(s)
    # Upstream lookbehind: never normalize backslashes in char literals.
    s = re.sub(r"(?<!('|‘))\\", "/", s)
    s = re.sub(r"([^\s])\.exe", r"\1", s)
    s = re.sub(r"([^\s])\.wasm", r"\1", s)
    s = re.sub(r"([^\s])\.jsexe", r"\1", s)
    s = re.sub("hpc-ghc", "hpc", s)
    s = re.sub("ghc-stage[123]", "ghc", s)
    s = re.sub(r"\w+(-\w+)*-ghc", "ghc", s)
    s = re.sub(r"\w+(-\w+)*-unlit", "unlit", s)
    s = re.sub("ghc-[0-9.]+", "ghc", s)
    s = re.sub("runghc-[0-9.]+", "runghc", s)
    s = re.sub("hpc-[0-9.]+", "hpc", s)
    s = re.sub("ghc-pkg-[0-9.]+", "ghc-pkg", s)
    s = re.sub('...plus ([a-z]+|[0-9]+) others',
               '...plus N others', s)
    s = re.sub('...plus ([a-z]+|[0-9]+) instances involving out-of-scope types',
               '...plus N instances involving out-of-scope types', s)
    s = s.replace("\u2022", "")
    s = re.sub('.* warning: alignment .* of atom .* is too small and may result in unaligned pointers.*\n', '', s)
    s = _modify_lines(s, lambda line: re.sub(r'^(.+)warning: (.+): unsupported GNU_PROPERTY_TYPE (?:\(5\) )?type: 0xc000000(.*)$', '', line))
    s = re.sub(r'ld: warning: passed .* min versions \(.*\) for platform macOS. Using [\.0-9]+.', '', s)
    s = re.sub('ld: warning: -sdk_version and -platform_version are not compatible, ignoring -sdk_version', '', s)
    s = re.sub('ld: warning: .*, ignoring unexpected dylib file\n', '', s)
    s = re.sub('ld: warning: reexported library with install name .* couldn.t be matched with any parent library and will be linked directly\n', '', s)
    s = re.sub('You are using an unsupported version of LLVM!.*\n', '', s)
    s = re.sub('Currently only [\\.0-9]+ is supported. System LLVM version: [\\.0-9]+.*\n', '', s)
    s = re.sub('We will try though\\.\\.\\..*\n', '', s)
    s = re.sub('.*strip: changes being made to the file will invalidate the code signature in.*\n', '', s)
    s = re.sub('.*warning: argument unused during compilation:.*\n', '', s)
    s = re.sub('cache:INFO: .*\n', '', s)
    s = _normalise_pkg_versions(s)
    return s


def normalise_run_stdout_lite(s: str) -> str:
    """Portable subset of upstream ``testlib.normalise_output`` (run stdout)."""
    s = _modify_lines(s, lambda line: re.sub(" error:", "", line))
    s = _modify_lines(s, lambda line: re.sub(" Warning:", " warning:", line))
    s = re.sub(r"([^\s])\.exe", r"\1", s)
    s = re.sub(r"([^\s])\.wasm", r"\1", s)
    s = re.sub(r"([^\s])\.jsexe", r"\1", s)
    s = re.sub(r"\w+(-\w+)*-ghc", "ghc", s)
    s = _normalise_pkg_versions(s)
    return s


def outputs_match(actual: str, expected: str) -> bool:
    """True when outputs agree up to trailing newlines."""
    if actual == expected:
        return True
    return actual.rstrip("\n") == expected.rstrip("\n")


def stderr_match(actual: str, expected: str) -> bool:
    """Upstream ``do_compile`` stderr contract: errmsg normalizer plus the
    default ``normalise_whitespace`` comparison."""
    return normalise_whitespace(
        normalise_errmsg_lite(actual)) == normalise_whitespace(
            normalise_errmsg_lite(expected))


def stdout_match(actual: str, expected: str) -> bool:
    """Upstream ``stdout_ok`` contract: ``normalise_output`` then exact
    (trailing-newline tolerant) comparison."""
    return outputs_match(normalise_run_stdout_lite(actual),
                         normalise_run_stdout_lite(expected))


def _host_platform() -> tuple[str, str, int]:
    """Detect ``(wordsize, platform, opsys)`` in upstream config terms."""
    import platform as _plat
    machine = _plat.machine().lower()
    wordsize = 32 if machine in ("i386", "i686", "armv7l") else 64
    sysname = _plat.system().lower()
    if sysname.startswith("darwin"):
        opsys, arch = "darwin", "aarch64" if "arm" in machine else "x86_64"
    elif sysname.startswith("win"):
        opsys, arch = "mingw32", machine or "x86_64"
    else:
        opsys, arch = "linux", machine or "x86_64"
    return wordsize, f"{arch}-{opsys}", opsys


def expected_output(suite_dir: Path, name: str, stream: str,
                    opsys: str | None = None, arch: str | None = None,
                    wordsize: int | None = None) -> tuple[str, str | None]:
    """Select the expected ``stream`` oracle in upstream candidate order.

    Mirrors ``testlib.find_expected_file``: ``ws`` varies fastest, so
    ``basename-ws-W-platform`` precedes ``basename-platform``, and the bare
    ``basename`` is last. Platform triples default to host detection.
    """
    _ws, _plat, _os = _host_platform()
    if wordsize is None:
        wordsize = _ws
    if opsys is None:
        opsys = _os
    if arch is None:
        arch = _plat
    else:
        arch = f"{arch}-{opsys}" if "-" not in arch else arch
    cands = [
        f"{name}.{stream}-ws-{wordsize}-{arch}",
        f"{name}.{stream}-ws-{wordsize}-{opsys}",
        f"{name}.{stream}-ws-{wordsize}",
        f"{name}.{stream}-{arch}",
        f"{name}.{stream}-{opsys}",
        f"{name}.{stream}",
    ]
    for cand in cands:
        p = suite_dir / cand
        if p.is_file():
            return normalize_output(p.read_bytes()), cand
    return "", None


def snippet(text: str, limit: int = 300) -> str:
    one = text.replace("\n", "\\n")
    return one if len(one) <= limit else one[:limit] + "..."


def _expect_broken(test: dict, way: str) -> bool:
    # Structured entries (xb) are way-precise: a bare ticket applies to
    # every way, a [ticket, ways] entry only to its listed ways. Without
    # structured entries, fall back to the legacy gate tags.
    xb = test.get("xb")
    if xb:
        for entry in xb:
            if isinstance(entry, list):
                _ticket, ways = entry
                if not ways or way in ways:
                    return True
            else:
                return True
        return False
    gates = test.get("g") or []
    if "expect_broken_for" in gates:
        return True
    return "expect_broken" in gates


def _expect_fail_gated(test: dict) -> bool:
    """Standalone fallback mirroring
    ``testsuite_pixel_matrix._expect_fail_gated`` (used when that
    module is not importable): upstream ``expect_fail`` honored only
    for compile-lane tests with no platform-conditional co-gate.
    Passes and timeouts never consult this predicate.
    """
    gates = test.get("g") or []
    if "expect_fail" not in gates:
        return False
    if "arch_specific" in gates or "os_specific" in gates:
        return False
    runner = str(test.get("r") or "")
    if runner in RUNNERS_RUN:
        return False
    return True


def classify_result(raw: str, test: dict, way: str) -> str:
    """Map a raw PASS/FAIL/BLOCKED/SKIPPED verdict to a matrix status."""
    if _classify_ingested is not None:
        try:
            return _classify_ingested(raw, test, way, apply_gates=True)
        except Exception:  # noqa: BLE001 -- fall through to local copy
            pass
    if raw in ("PASS", "pass", "expected_pass"):
        return "UNEXPECTED_PASS" if _expect_broken(test, way) else "PASS"
    if raw in ("FAIL", "fail", "unexpected_failure"):
        if _expect_broken(test, way) or _expect_fail_gated(test):
            return "EXPECTED_BROKEN"
        return "FAIL"
    if raw in ("fail_expected", "expected_fail", "EXPECTED_BROKEN"):
        return "EXPECTED_BROKEN"
    if raw in ("pass_unexpected", "unexpected_pass", "XPASS"):
        return "UNEXPECTED_PASS"
    if raw in ("BLOCKED", "blocked"):
        return "BLOCKED"
    if raw in ("SKIPPED", "skipped", "WAY_NA"):
        return "SKIPPED"
    return "NOT_RUN"


# --------------------------------------------------------------------------
# Catalog
# --------------------------------------------------------------------------

def load_catalog(path: Path) -> dict:
    if _load_catalog is not None:
        catalog, _ = _load_catalog(str(path))
        return catalog
    return json.loads(Path(path).read_text(encoding="utf-8"))


def file_sha256(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for blk in iter(lambda: fh.read(1 << 20), b""):
            h.update(blk)
    return h.hexdigest()


def split_csv(values: list[str]) -> list[str]:
    """Flatten repeatable filters, also splitting comma-separated items."""
    out = []
    for v in values or []:
        out.extend([p for p in str(v).split(",") if p != ""])
    return out


def _band_keys(test: dict, catalog: dict) -> set[str]:
    """All matchable keys for a catalog test's band (order forms + ids)."""
    keys = set()
    order = test.get("b", test.get("band", ""))
    try:
        n = int(str(order))
        keys.add(str(n))
        keys.add("%02d" % n)
    except (TypeError, ValueError):
        keys.add(str(order))
    for b in catalog.get("bands", []):
        if b.get("order") == test.get("b", test.get("band")):
            keys.add(str(b.get("id", "")))
    return keys


def base_runner(runner: str) -> str:
    """Canonicalize a catalog runner string to its upstream base runner.

    The catalog records the T-file runner source verbatim, which carries
    two lexical artifacts that never match the runner sets below:

    * line-continuation junk: a stray backslash plus a tab prefix
      (from a backslash-newline-tab continuation spelling the runner
      on the next line, as in libraries/base/tests/System/all.T);
    * wrapper lists whose last element is the real runner (e.g.
      ``"[fragile_for(17269, 'threaded1'), multimod_compile_and_run]"``
      for ``concurrent/T13615``).

    Both normalize to the base runner, which is exactly what upstream
    executes. ``'X (via helper ...)'`` markers are intentionally NOT
    unwrapped: the helper injects dynamic options the catalog drops
    (e.g. ``check_bounds_test``'s ``exit_code(127 if opsys(...) else 134)``),
    so executing the bare base with catalog data alone would misverdict;
    those entries stay ``BLOCKED`` pending helper-aware extraction.
    """
    r = (runner or "").strip()
    r = r.lstrip("\\").strip()
    if r.startswith("[") and r.endswith("]"):
        parts = [p.strip().strip("'\"") for p in r[1:-1].split(",")]
        parts = [p for p in parts if p]
        if parts:
            r = parts[-1]
    return r


def select_tests(catalog: dict, bands: list[str], suites: list[str],
                 runner_types: list[str]) -> list[dict]:
    bands = split_csv(bands)
    suites = split_csv(suites)
    out = []
    for t in catalog.get("tests", []):
        # Bands accept "01".."16", plain order numbers, or band ids.
        if bands and not (_band_keys(t, catalog) & set(bands)):
            continue
        if suites and str(t.get("s", "")) not in suites and str(t.get("suite", "")) not in suites:
            continue
        # Runner-type filtering matches the canonical base runner (same
        # predicate run_one executes), so backslash/tab-prefixed
        # runner spellings stay discoverable as their base runner.
        if runner_types and base_runner(str(t.get("r", ""))) not in runner_types:
            continue
        out.append(t)
    return out


def way_ineligible(test: dict, way: str) -> tuple[bool, str]:
    """True when *test* must not run under *way* (SKIPPED, no compile)."""
    if _way_excluded is not None:
        try:
            return _way_excluded(test, way)
        except Exception:  # noqa: BLE001 -- fall through to local copy
            pass
    wl = test.get("wl") or {}
    only, omit = wl.get("only"), wl.get("omit")
    if omit and way in omit:
        return True, "omit_ways"
    if only is not None and way not in only:
        return True, "only_ways"
    runner = test.get("r") or ""
    gates = test.get("g") or []
    if runner.startswith("ghci") or "req_interp" in gates:
        if way not in ("ghci", "ghci-opt"):
            return True, "ghci-way-only"
    return False, ""


# Note [Matrix req_profiling gate]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``req_profiling`` means "skip unless the compiler serves a
# ``-prof`` compile" (``have_profiling = compiler_supports_way(['-prof'])``
# in ``testsuite/config/ghc``: a real test compile, never a version
# string). The matrix never implemented it, so every ``-prof``-carrying
# test ran on lanes whose toolchain has no profiling libraries and
# died with ``FAIL:COMPILE`` ("profiling libraries for package
# 'base-...' not installed"), e.g. ``simplCore/should_compile:T15002``
# and ``T21694`` on ``jvm-temurin/O2``. The stock oracle skips the
# same tests (they are absent from its outcomes), so the JVM lane
# disagreed with the oracle on unevaluatable rows.
#
# The gate fires only when ``-prof`` actually rides the effective
# compile flags (way flags plus the test's file/test ``hc`` tokens,
# exact token match): a ``req_profiling``-tagged test that compiles
# without ``-prof`` on this lane (e.g. ``typecheck`` goldens that omit
# the prof ways) still runs, so no passing row flips to SKIP.
# Capability is a cached per-(target, compiler) live ``-prof`` probe
# compile, mirroring upstream's operational definition; any probe
# failure (including timeouts and spawn errors) fails closed to
# "no profiling" and the test SKIPs honestly instead of burning its
# budget on a predetermined ``FAIL:COMPILE``. A lane that later gains
# profiling re-passes the probe and runs the tests again.
# Note [Shell-quoted hc flags ride one token]
#
# Upstream ``.T`` flag strings are shell words: the testsuite driver
# splices ``extra_hc_opts`` into a shell command line, so quoting is
# significant -- ``-package "base(Prelude, Text.Printf as P')"`` is two
# tokens (``-package`` plus the thinning), never five. A naive
# whitespace split shreds such flags into garbage the compiler loudly
# rejects (``Can't parse package flag: "base(Prelude,``), which owned
# the ``rename/should_compile:T24732`` ``FAIL:COMPILE`` on
# ``jvm-temurin/O2`` (the stock oracle passes the same test through
# its shell lane). The same shredding hit every quoted carrier:
# ``-this-unit-id="me"``, ``-with-rtsopts="..."``,
# ``-package "containers (...)"``, ``-main-is "..."``.
#
# Tokenization is therefore shell-aware (:func:`shlex.split`, POSIX
# mode): quote-free fragments split exactly as before (verified over
# the whole catalog -- only quote-carrying fragments change), while
# quoted flags ride as the single tokens upstream's shell produces.
# An unbalanced fragment (``shlex`` ``ValueError``) is never a
# refusal: it keeps the historical whitespace split so the driver
# stays the loud judge of the raw tokens. Staging
# (``stage_sources``) keeps its own existence-guarded whitespace
# scan -- a multiword flag never names a file either way -- and run
# opts (``ro_extra``) are a different lane, untouched.
def _split_hc_flags(fragment) -> list[str]:
    """Shell-aware tokenization of one ``hc`` flag fragment."""
    text = str(fragment)
    try:
        return shlex.split(text)
    except ValueError:
        return text.split()


def _effective_hc_extra(test: dict, ghcsource) -> list[str]:
    """File flags first, then per-test flags, exactly as upstream orders them."""
    file_flags, test_frags = _t_file_hc_opts(test, ghcsource)
    out = [str(x) for frag in file_flags for x in _split_hc_flags(frag)]
    if test_frags is None:
        hc = test.get("hc")
        rest = (_split_hc_flags(hc) if isinstance(hc, str) else [])
        out += [str(x) for x in rest]
    else:
        out += [str(x) for frag in test_frags
                for x in _split_hc_flags(frag)]
    return out


_profiling_probe_cache: dict[tuple[str, str], bool] = {}


def lane_have_profiling(args, timeout_s: float = 120.0) -> bool:
    """True when the lane compiler serves a ``-prof`` compile (cached)."""
    key = (str(args.target), str(args.compiler))
    if key not in _profiling_probe_cache:
        _profiling_probe_cache[key] = _probe_profiling(args, timeout_s)
    return _profiling_probe_cache[key]


def _probe_profiling(args, timeout_s: float) -> bool:
    """Compile one trivial module with ``-prof``; False on any failure."""
    native = args.target in NATIVE_ORACLE_TARGETS
    tmp = Path(tempfile.mkdtemp(prefix="prof-probe-"))
    try:
        if not shutil.which(str(args.compiler)) and not Path(args.compiler).is_file():
            return False
        src = tmp / "ProfProbe.hs"
        src.write_text("module ProfProbe where\nprobe :: Int\nprobe = 1\n",
                       encoding="utf-8")
        if native:
            argv = [str(args.compiler), "-prof", "-c", src.name]
        else:
            argv = [str(args.compiler), "-prof", src.name, "-c"]
        try:
            proc = subprocess.run(
                argv, cwd=str(tmp), capture_output=True, text=True,
                timeout=timeout_s,
                env={"TMPDIR": str(tmp), "HOME": str(tmp),
                     "PATH": os.environ.get("PATH", "")})
        except Exception:  # noqa: BLE001 -- any probe failure means no profiling
            return False
        return proc.returncode == 0
    finally:
        shutil.rmtree(tmp, ignore_errors=True)


def profiling_skip(test: dict, args, way: str) -> str | None:
    """SKIP reason when the test needs ``-prof`` the lane cannot serve."""
    gates = test.get("g") or []
    if "req_profiling" not in gates:
        return None
    native = args.target in NATIVE_ORACLE_TARGETS
    way_flags = (WAY_HC_FLAGS if native else JVM_WRAPPER_OPT_FLAGS).get(way, [])
    hc_extra = _effective_hc_extra(test, Path(args.ghcsource))
    # No per-call list materialization: generator membership probes the
    # flag spellings without building two throwaway lists per test.
    if "-prof" not in (str(t) for t in way_flags) \
            and "-prof" not in (str(t) for t in hc_extra):
        return None
    if lane_have_profiling(args):
        return None
    return ("SKIPPED:NO_PROFILING req_profiling with -prof in flags but "
            "lane compiler serves no -prof compile")


def apply_shard(tests: list[dict], shard: str | None) -> list[dict]:
    if not shard:
        return tests
    m = re.fullmatch(r"\s*(\d+)\s*/\s*(\d+)\s*", shard)
    if not m:
        raise ValueError(f"bad --shard {shard!r}; want I/M (1-based)")
    idx, total = int(m.group(1)), int(m.group(2))
    if idx < 1 or idx > total or total < 1:
        raise ValueError(f"bad --shard {shard!r}; want 1 <= I <= M")
    return [t for i, t in enumerate(tests) if i % total == (idx - 1)]


# --------------------------------------------------------------------------
# Sandboxed subprocess (start_new_session + killpg + timeout)
# --------------------------------------------------------------------------

def run_bounded(argv: list[str], cwd: Path, timeout: int,
                stdin_data: bytes | None = None,
                env: dict | None = None,
                merge_stderr: bool = False) -> tuple[int | None, str, str]:
    """Run argv; kill the whole process group on timeout. Returns (rc, out, err).

    ``rc`` is 124 on timeout (never raises), ``None`` when the process
    could not be spawned. With ``merge_stderr``, the child stderr is
    redirected into stdout (``stderr=subprocess.STDOUT``, as upstream
    ``testlib.simple_build`` does for every compile) so ``out`` carries
    both streams in write order and ``err`` is empty; without it the
    streams stay split for the run-phase goldens, which compare them
    separately.
    """
    try:
        proc = subprocess.Popen(
            argv, cwd=str(cwd), stdin=subprocess.PIPE if stdin_data else None,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT if merge_stderr else subprocess.PIPE,
            env=env, start_new_session=True)
    except OSError as exc:
        return None, "", f"spawn failed: {exc}"
    try:
        out_b, err_b = proc.communicate(input=stdin_data, timeout=timeout)
        return (proc.returncode, normalize_output(out_b or b""),
                normalize_output(err_b or b"") if not merge_stderr else "")
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (OSError, ProcessLookupError):
            pass
        try:
            out_b, err_b = proc.communicate(timeout=10)
        except Exception:  # noqa: BLE001
            return 124, "", f"timeout after {timeout}s"
        return (124, normalize_output(out_b or b""),
                normalize_output(err_b or b"") if not merge_stderr else "")


# --------------------------------------------------------------------------
# Per-test execution
# --------------------------------------------------------------------------

def suite_dir_of(ghcsource: Path, test: dict) -> Path:
    # Catalog "f" is the t-file path, either in-tree
    # (testsuite/tests/<suite>/all.T) or out-of-tree
    # (libraries/<pkg>/tests/all.T, testsuite/tests/... variants).
    rel = test.get("f", "")
    p = Path(rel)
    if len(p.parts) >= 2 and p.name in ("all.T", "test.T"):
        rel = str(p.parent)
    base = ghcsource / "testsuite" / "tests"
    rp = Path(rel)
    if rp.parts[:2] == ("testsuite", "tests"):
        cand = ghcsource / rp
    elif rp.parts[:1] == ("testsuite",):
        cand = ghcsource / rp
    else:
        # Out-of-tree suites (libraries/..., compiler/...) root at ghcsource.
        cand = ghcsource / rel
    if cand.is_dir():
        return cand
    # Fall back to the suite key "s".
    return base / str(test.get("s", test.get("suite", "")))


def _resolve_in(suite_dir: Path, stem: str) -> str | None:
    """Resolve a module stem or filename to a suite-relative filename.

    ``.bkp`` resolves alongside ``.hs``/``.lhs`` so Backpack lanes
    stage ``<name>.bkp`` by stem exactly like single-module lanes
    stage ``<name>.hs`` (the prefix scan below would usually find it
    anyway, but stem resolution is exact where the scan is approximate
    -- e.g. ``bkp1`` must not resolve to ``bkp10.bkp``).
    """
    if stem.endswith((".hs", ".lhs", ".bkp")):
        return stem if (suite_dir / stem).is_file() else None
    for ext in (".hs", ".lhs", ".bkp"):
        if (suite_dir / f"{stem}{ext}").is_file():
            return f"{stem}{ext}"
    return None


_STAGE_IMPORT_RE = re.compile(
    r"^[ \t]*import[ \t]+(?:\{-#\s*SOURCE\s*#-\}\s+)?"
    r"(?:qualified\s+)?([A-Za-z][\w.]*)",
    re.MULTILINE,
)


def _stage_include_dirs(test: dict) -> list[str]:
    """Suite-relative ``-i`` search dirs from the test's own hc flags.

    Upstream passes helper include dirs joined (``-iGEq``), never bare
    (GHC ``OptPrefix``: a bare ``-i`` adds an empty path and consumes
    nothing, so consuming the next token would steal a source file).
    Only joined, relative, confined dirs ride; anything else is ignored
    so a flag never becomes a staged path. One general rule over the
    data, never per-test.
    """
    hc_raw = test.get("hc") if isinstance(test.get("hc"), str) else ""
    dirs: list[str] = []
    for tok in (hc_raw or "").split():
        if not tok.startswith("-i") or len(tok) <= 2:
            continue
        rest = tok[2:]
        if (not rest or os.path.isabs(rest) or rest.startswith("-")
                or ".." in Path(rest).parts or rest in dirs):
            continue
        dirs.append(rest)
    return dirs


def _stage_suite_path(suite_dir: Path, rel: str, staging: Path,
                      staged: list[Path], do_not_stage) -> bool:
    """Copy one suite-relative file or directory tree into staging.

    Layout-preserving (``T1735_Help/Basics.hs`` lands at
    ``staging/T1735_Help/Basics.hs``) so GHC's module finder resolves
    it exactly as upstream's ``cwd=testdir`` run does. Only regular
    files are copied; symlinks, hidden entries, and ``do_not_stage``
    suffixes are skipped; every write stays confined to ``staging``.
    Returns True when at least one new path joined ``staged``.
    """
    # Note [B3 Staging dedup sets]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # The ``dst not in staged`` / ``tok not in wanted`` checks below
    # used to scan caller-owned dedup lists (O(staged) per staged
    # file, i.e. quadratic over a suite tree).  Each list keeps its
    # exact order and contents for callers, but membership is answered
    # by a companion set that is built from the incoming list once
    # per call and kept in sync on every append.
    if not rel or os.path.isabs(rel):
        return False
    parts = Path(rel).parts
    if (not parts or any(not p or p in (".", "..") or p.startswith(".")
                         for p in parts)):
        return False
    src = suite_dir.joinpath(*parts)
    try:
        if src.is_symlink():
            return False
    except OSError:
        return False
    # See Note [B3 Staging dedup sets].
    staged_set = set(staged)
    added = False
    if src.is_file():
        dst = staging.joinpath(*parts)
        try:
            dst.parent.mkdir(parents=True, exist_ok=True)
            if not dst.exists():
                shutil.copy2(src, dst)
            if dst not in staged_set:
                staged.append(dst)
                staged_set.add(dst)
                added = True
        except OSError:
            return False
        return added
    if not src.is_dir():
        return False
    try:
        entries: list[tuple[Path, Path]] = []
        for root, dirnames, filenames in os.walk(src):
            dirnames[:] = sorted(
                d for d in dirnames if not d.startswith("."))
            for fn in sorted(filenames):
                if fn.startswith("."):
                    continue
                if os.path.splitext(fn)[1] in do_not_stage:
                    continue
                full = Path(root) / fn
                if full.is_symlink() or not full.is_file():
                    continue
                try:
                    sub = full.relative_to(src)
                except ValueError:
                    continue
                if any(p.startswith(".") for p in sub.parts):
                    continue
                entries.append((full, staging.joinpath(*parts,
                                                       *sub.parts)))
    except OSError:
        return False
    for full, dst in entries:
        try:
            dst.parent.mkdir(parents=True, exist_ok=True)
            if not dst.exists():
                shutil.copy2(full, dst)
            # See Note [B3 Staging dedup sets].
            if dst not in staged_set:
                staged.append(dst)
                staged_set.add(dst)
                added = True
        except OSError:
            continue
    return added


def _confined_suite_file(suite_dir: Path, rel: str) -> Path | None:
    """Suite-relative file confined to the suite dir, or None.

    Sandbox confinement for the copy loop below: catalog entries are
    upstream data, and a ``..``/absolute entry (or a symlink escaping
    the suite) must never pull outside files into the scratch dir.
    In-suite symlinks stay allowed (resolved target inside the suite);
    the explicit ghcsource fallback keeps its own allowlisted root.
    """
    if not rel or os.path.isabs(rel):
        return None
    if ".." in Path(rel).parts:
        return None
    cand = suite_dir / rel
    try:
        resolved = cand.resolve()
        resolved.relative_to(suite_dir.resolve())
    except (OSError, ValueError, RuntimeError):
        return None
    if not resolved.is_file():
        return None
    return cand


def _split_top_modules(mm) -> list[str]:
    """Whitespace-separated multimod tops, in ``.T`` order, deduplicated.

    Upstream ``multimod_compile`` passes its ``top_mod`` argument verbatim
    to ``--make`` and several suites name several roots there (``'I.hs
    K.hs'``, ``'O.hs N.hs'``, ``'T23944 T23944A'``).  The catalog records
    the verbatim string, so the split happens here -- one general rule
    over the data, never per-test.
    """
    seen, out = set(), []
    for tok in str(mm or "").split():
        if tok not in seen:
            seen.add(tok)
            out.append(tok)
    return out


def stage_sources(suite_dir: Path, test: dict, staging: Path,
                  ghcsource: Path | None = None) -> list[Path]:
    name = str(test.get("n", test.get("name", "")))
    # Enriched catalog keys ("mm"/"mc"/"ef") with legacy fallbacks.
    # Upstream stages ``extra_files`` verbatim (any suffix: helpers, data,
    # .stdin, C sources); the compile argv below selects which Haskell
    # sources to pass, mirroring testlib's ``srcname`` choice.
    # Upstream testlib links every suite-dir file sharing the test-name
    # prefix (so `Cpr001_imp.hs` is visible to `Cpr001`), excluding build
    # artifacts; extra_files and hc-referenced files join them below.
    _DO_NOT_STAGE = (".hi", ".o", ".dyn_hi", ".dyn_o", ".out",
                     ".hi-boot", ".o-boot", ".run")
    # See Note [B3 Staging dedup sets]: ``wanted`` keeps caller-visible
    # order while ``wanted_set`` answers the per-entry membership probes.
    wanted: list[str] = []
    wanted_set: set[str] = set()
    try:
        siblings = sorted(os.listdir(suite_dir))
    except OSError:
        siblings = []
    for entry in siblings:
        if (entry.startswith(name) and entry != name
                and not entry.endswith(".run")
                and os.path.splitext(entry)[1] not in _DO_NOT_STAGE):
            if entry not in wanted_set:
                wanted_set.add(entry)
                wanted.append(entry)
    for stem in [name]:
        resolved = _resolve_in(suite_dir, stem)
        if resolved and resolved not in wanted_set:
            wanted_set.add(resolved)
            wanted.append(resolved)
    for top in _split_top_modules(
            test.get("mm") or test.get("top_module", "")):
        resolved = _resolve_in(suite_dir, top)
        if resolved and resolved not in wanted_set:
            wanted_set.add(resolved)
            wanted.append(resolved)
    mc = test.get("mc")
    mods: list[str] = []
    if isinstance(mc, list):
        mods = [str(m) for m in mc if m]
    elif isinstance(mc, str) and mc:
        mods = [mc]
    for mod in mods:
        resolved = _resolve_in(suite_dir, mod)
        if resolved and resolved not in wanted_set:
            wanted_set.add(resolved)
            wanted.append(resolved)
    extras = list(test.get("ef") or []) + list(test.get("csrc") or [])
    # Catalog "cs"/"c" carry testlib c_src entries (C/assembler/Cmm
    # inputs compiled and linked with the test, e.g. CallConv .s files
    # or T11076_prim.cmm). "c" may also hold a prose note, so every
    # entry is file-existence guarded below.
    for key in ("cs", "c"):
        val = test.get(key)
        if isinstance(val, list):
            extras.extend(str(v) for v in val if v)
        elif isinstance(val, str) and val:
            extras.append(val)
    for extra in extras:
        extra = str(extra)
        if extra not in wanted_set:
            wanted_set.add(extra)
            wanted.append(extra)
    # Test-level flags (catalog "hc") may name suite files positionally
    # (e.g. extra_hc_opts "T11076_prim.cmm" or "CCallConv_c.c"): anything
    # that resolves to a real suite file must be staged so the sandbox
    # invocation can reference it by relative name.
    hc_raw = test.get("hc") if isinstance(test.get("hc"), str) else ""
    for tok in (hc_raw or "").split():
        if tok not in wanted_set:
            wanted_set.add(tok)
            wanted.append(tok)
    staged: list[Path] = []
    staged_set: set[Path] = set()
    for filename in wanted:
        # Sandbox confinement (see _confined_suite_file): catalog
        # entries never read outside the suite dir. The explicit
        # ghcsource fallback keeps its own allowlisted root.
        cand = _confined_suite_file(suite_dir, filename)
        if cand is None and ghcsource is not None:
            # Catalog "c" entries may be ghcsource-rooted
            # (e.g. codeGen/should_run/CallConv_x86_64.s).
            alt = Path(ghcsource) / "testsuite" / "tests" / filename
            if alt.is_file():
                cand = alt
        if cand is not None:
            dst = staging / cand.name
            if not dst.exists():
                shutil.copy2(cand, dst)
            # Distinct suite paths can share a basename (ghcsource-rooted
            # "c" entries resolving to an already-staged file): keep one.
            # See Note [B3 Staging dedup sets].
            if dst not in staged_set:
                staged_set.add(dst)
                staged.append(dst)
    # Note [Import-directed helper-subdir staging]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # Upstream runs every test with ``cwd=testdir``, so helper
    # subdirectories (``T1735_Help/``, ``Monad/``, ``GEnum/``/``GEq/``/
    # ``GFunctor/``) and same-dir helpers that share no filename prefix
    # with the test (``Vector.hs`` beside ``qdorun001.hs``) are visible
    # to GHC's module finder with no declaration. The sandbox above
    # copies only declared files, so any helper the catalog does not
    # name (no ``ef`` entry, no ``mm`` top, no filename-prefix match)
    # is silently absent and the lane dies ``FAIL:COMPILE`` on a
    # missing import -- observed live on 10 stock-PASS rows
    # (``typecheck/should_run:T1735``, ``generics:T5462Yes1``/
    # ``T5462No1``, ``qualifieddo/should_run:qdorun00[1-3,5-7]``).
    # Two general rules close the loop, never per-test: explicit
    # ``ef``/``csrc``/``cs``/``c`` directory entries (upstream
    # ``extra_files``, verbatim) stage as layout-preserving trees, and
    # an import-directed fixpoint stages every suite-relative module
    # the staged sources actually reference (the test's own ``-i``
    # flags extend the search exactly like GHC's). Unresolvable
    # imports (boot libraries, ``Prelude``) simply miss; nothing
    # outside the suite dir is ever read.
    include_dirs = _stage_include_dirs(test)
    for extra in extras:
        rel = str(extra).strip().rstrip("/")
        if not rel or rel.startswith("-"):
            continue
        cand = suite_dir / rel
        try:
            is_dir = (not cand.is_symlink()) and cand.is_dir()
        except OSError:
            is_dir = False
        if is_dir:
            _stage_suite_path(suite_dir, rel, staging, staged,
                              _DO_NOT_STAGE)

    def _import_roots(paths: list[Path]) -> list[str]:
        roots: list[str] = []
        seen: set[str] = set()
        for path in paths:
            if path.suffix not in (".hs", ".lhs"):
                continue
            try:
                text = path.read_text(encoding="utf-8",
                                      errors="replace")
            except OSError:
                continue
            for mod in _STAGE_IMPORT_RE.findall(text):
                if mod in ("Prelude",) or mod in seen:
                    continue
                seen.add(mod)
                roots.append(mod)
        return roots

    scanned: set[Path] = set()
    while True:
        pending = [p for p in staged
                   if p.suffix in (".hs", ".lhs") and p not in scanned]
        if not pending:
            break
        for path in pending:
            scanned.add(path)
        progressed = False
        for mod in _import_roots(pending):
            parts = mod.split(".")
            if any(not p or not p[0].isalpha() for p in parts):
                continue
            rel_base = "/".join(parts)
            candidates = [rel_base] + [
                d + "/" + rel_base for d in include_dirs]
            for cand_rel in candidates:
                done = False
                for suff in (".hs", ".lhs"):
                    if _stage_suite_path(suite_dir, cand_rel + suff,
                                         staging, staged,
                                         _DO_NOT_STAGE):
                        progressed = True
                        done = True
                        break
                if done:
                    break
                cand = suite_dir / cand_rel
                try:
                    is_dir = ((not cand.is_symlink())
                              and cand.is_dir())
                except OSError:
                    is_dir = False
                if is_dir:
                    if _stage_suite_path(suite_dir, cand_rel, staging,
                                         staged, _DO_NOT_STAGE):
                        progressed = True
                    break
        if not progressed:
            break
    # Upstream run fallback: ``<name>.stdin`` doubles as staged input.
    stdin_cand = _confined_suite_file(suite_dir, f"{name}.stdin")
    if stdin_cand is not None:
        dst = staging / stdin_cand.name
        if not dst.exists():
            shutil.copy2(stdin_cand, dst)
    return staged


# Architecture tokens used in variant input filenames (upstream
# ``when(arch(...))`` gates pick one per host; the catalog records all of
# them under "cs"). A file naming a non-host arch is never a compiler input.
_ARCH_TOKENS = ("x86_64", "amd64", "aarch64", "arm64", "i386", "i686",
                "armv7", "powerpc", "ppc64", "ppc64le", "riscv64", "s390x",
                "loongarch64", "wasm32", "javascript")


def _host_arch_aliases() -> set[str]:
    import platform as _plat
    machine = _plat.machine().lower()
    if machine in ("arm64", "aarch64"):
        return {"aarch64", "arm64"}
    if machine in ("x86_64", "amd64"):
        return {"x86_64", "amd64"}
    return {machine}


def _arch_match(filename: str) -> bool:
    """True when a variant input file applies to this host.

    Files with no arch token always apply; files naming exactly the host
    arch apply; files naming only foreign arches are dropped.
    """
    import re as _re
    lowered = filename.lower()
    hits = {tok for tok in _ARCH_TOKENS
            if _re.search(r"(^|[^a-z0-9])" + tok + r"([^a-z0-9]|$)", lowered)}
    if not hits:
        return True
    return bool(hits & _host_arch_aliases())


def io_flags(test: dict) -> tuple[bool, bool, bool, bool]:
    """Decode the catalog ``io`` compact flags: (has_stdin, ignore_stdout,
    ignore_stderr, combined_output)."""
    io = test.get("io") or ""
    if isinstance(io, dict):
        return (bool(io.get("stdin")), bool(io.get("ignore_stdout")),
                bool(io.get("ignore_stderr")), bool(io.get("combined")))
    flags = str(io)
    return ("s" in flags, "S" in flags, "E" in flags, "C" in flags)


def check_oracle(suite_dir: Path, name: str, actual_exit: int,
                 actual_out: str, actual_err: str,
                 expected_exit: int = 0,
                 ignore_stdout: bool = False,
                 ignore_stderr: bool = False) -> tuple[str, str]:
    """Compare exit/stdout/stderr; return (verdict, detail).

    Mirrors upstream ``stdout_ok``/``stderr_ok``: run-stdout uses the
    ``normalise_output`` contract (exact after normalization),
    run-stderr uses the errmsg normalizer plus whitespace squashing.
    """
    if actual_exit != expected_exit:
        tail = (actual_err.strip().splitlines() or [""])[-3:]
        return ("FAIL:RUNTIME",
                f"exit {actual_exit} want {expected_exit}: {snippet(' | '.join(tail), 200)}")
    if not ignore_stdout:
        expected_out, oracle = expected_output(suite_dir, name, "stdout")
        if not stdout_match(actual_out, expected_out):
            return ("FAIL:OUTPUT_MISMATCH",
                    f"stdout mismatch vs {oracle or '<empty>'}: want "
                    f"{snippet(expected_out)} got {snippet(actual_out)}")
    else:
        oracle = None
    if not ignore_stderr:
        expected_err, err_oracle = expected_output(suite_dir, name, "stderr")
        if not stderr_match(actual_err, expected_err):
            return ("FAIL:OUTPUT_MISMATCH",
                    f"stderr mismatch vs {err_oracle or '<empty>'}: want "
                    f"{snippet(expected_err)} got {snippet(actual_err)}")
    return ("PASS", f"exit {actual_exit}" + ("" if oracle else " (no stdout oracle)"))


def apply_errmsg_filters(text: str, specs) -> str:
    """Port upstream ``testlib`` errmsg normaliser calls to both compare sides.

    ``specs`` are catalog ``em`` entries (``{"f", "needle"[, "groups"]}``,
    extracted from the test's ``grep_errmsg``/``check_errmsg``/
    ``multiline_grep_errmsg`` opts). Upstream joins the test's
    ``extra_errmsg_normaliser`` with ``normalise_errmsg`` and applies the
    result to expected AND actual output (``compare_outputs``), so the same
    filter runs here on both sides before ``stderr_match``. Semantics mirror
    ``testlib`` exactly: ``grep_errmsg`` keeps matching lines (or group
    matches joined by newlines), ``check_errmsg`` reduces each side to a
    contained/not-contained verdict line, and ``multiline_grep_errmsg``
    keeps the first whole-output match. Unknown shapes fail closed with
    ``ValueError`` (never silently passed through).
    """
    out = text
    for spec in specs or []:
        fname = spec.get("f") if isinstance(spec, dict) else None
        needle = spec.get("needle") if isinstance(spec, dict) else None
        if not isinstance(needle, str):
            raise ValueError("bad errmsg filter (needle must be str): %r" % (spec,))
        if fname == "grep_errmsg":
            groups = spec.get("groups")
            if groups is None:
                out = "".join(
                    line for line in out.splitlines(keepends=True)
                    if re.search(needle, line))
            else:
                if (not isinstance(groups, list)
                        or not all(isinstance(g, int) for g in groups)):
                    raise ValueError(
                        "bad errmsg filter (groups must be [int]): %r" % (spec,))
                matches = []
                for line in out.splitlines(keepends=True):
                    m = re.search(needle, line)
                    if m:
                        try:
                            got = "".join(
                                g for g in
                                (m.group(i) for i in groups)
                                if g is not None)
                        except IndexError:
                            raise ValueError(
                                "bad errmsg filter (group out of range): %r"
                                % (spec,))
                        matches.append(got)
                out = "\n".join(x for x in matches if x)
        elif fname == "check_errmsg":
            if "groups" in spec:
                raise ValueError(
                    "bad errmsg filter (check_errmsg takes no groups): %r" % (spec,))
            if needle in out:
                out = "%s contained in -ddump-simpl\n" % needle
            else:
                out = "%s not contained in -ddump-simpl\n" % needle
        elif fname == "multiline_grep_errmsg":
            if "groups" in spec:
                raise ValueError(
                    "bad errmsg filter (multiline_grep_errmsg takes no groups): %r"
                    % (spec,))
            m = re.search(needle, out)
            out = m.group(0) if m is not None else ""
        else:
            raise ValueError("unknown errmsg filter: %r" % (spec,))
    return out


def backpack_lane_refused(rc: int | None, out: str, err: str) -> bool:
    """True when the compiler refused the ``--backpack`` lane itself.

    A subset compiler (the JVM wrapper driver) rejects the lane flag
    with a command-line usage error (exit 2) naming ``--backpack``
    instead of attempting the recipe -- observed live as ``error:
    unrecognized arguments: --backpack``. Stock GHC never signals this
    way: genuine elaboration failures (bad recipes included) exit 1, so
    the conjunction never fires for an attempted compilation. Callers
    use this to report the refusal honestly (``FAIL:COMPILE`` with the
    driver's own diagnostic) instead of comparing a never-attempted
    elaboration against an upstream golden.
    """
    if rc != 2:
        return False
    return "--backpack" in ((out or "") + (err or ""))


def check_compile_stderr(suite_dir: Path, name: str,
                         actual_err: str,
                         actual_out: str = "",
                         filters=None) -> tuple[str, str]:
    """Upstream ``do_compile`` stderr contract for compile-only and
    ``compile_fail`` tests: the actual stderr must match the expected
    ``.stderr`` golden (when one exists) after errmsg + whitespace
    normalization. Successful compiles may still carry warnings.
    Mirrors ``testlib.simple_build`` (testlib.py:2295), which redirects
    compiler stdout and stderr to the same ``comp.stderr`` file
    (``stderr=subprocess.STDOUT``): ``-ddump-*`` output on stdout is part
    of the ``.stderr`` golden, so match against stdout+stderr combined.
    ``filters`` are the test's catalog ``em`` normalisers
    (``grep_errmsg``/``check_errmsg``/...), applied to both sides exactly
    as upstream ``compare_outputs`` applies ``extra_errmsg_normaliser``."""
    expected_err, err_oracle = expected_output(suite_dir, name, "stderr")
    if err_oracle is None:
        return ("PASS", "no stderr oracle")
    combined = (actual_out or "") + (actual_err or "")
    if filters:
        combined = apply_errmsg_filters(combined, filters)
        expected_err = apply_errmsg_filters(expected_err, filters)
    if not stderr_match(combined, expected_err):
        return ("FAIL:STDERR_MISMATCH",
                f"stderr mismatch vs {err_oracle}: want "
                f"{snippet(expected_err)} got {snippet(combined)}")
    return ("PASS", f"stderr vs {err_oracle}")


def effective_compile_timeout(base_timeout: int, staged: list[Path],
                            test: dict) -> int:
    """Scale the compile timeout by staged size and TH cost, generally.

    Cold compiles pay frontend + validator + compiler + JVM startup; large
    sources (e.g. Happy grammars) and TH splices (which expand at compile
    time, invisible in staged size) exceed a flat deadline even when
    correct. Scale: ``+1s`` per ``20KB`` staged, plus ``60s`` when the
    ``req_th`` gate is present (TH expansion cost), capped at ``+120s``
    over base and ``300s`` absolute. No test names; purely size plus gate
    driven, so small/large and TH/non-TH boundaries behave uniformly.
    """
    try:
        base = int(base_timeout)
    except (TypeError, ValueError):
        base = 30
    if base <= 0:
        base = 30
    total = 0
    try:
        for p in staged or []:
            try:
                total += max(0, int(Path(p).stat().st_size))
            except (OSError, ValueError):
                continue
    except (TypeError, AttributeError):
        total = 0
    size_extra = total // 20000
    gates = test.get("g") if isinstance(test, dict) else []
    if not isinstance(gates, list):
        gates = []
    th_extra = 60 if "req_th" in gates else 0
    scaled = base + min(120, size_extra + th_extra)
    return min(300, max(base, scaled))


def run_one(test: dict, args, out_dir: Path) -> dict:
    # Absolute-dir contract: per-test scratch (and the TMPDIR/HOME/cwd
    # handed to the compiler) derives from out_dir. A relative out_dir
    # would hand the child a relative TMPDIR that GHC joins onto its own
    # cwd -- a nonexistent nested path, so every compile dies with
    # ``createDirectory: does not exist`` while compile_fail tests
    # bogus-PASS as "correctly rejected" (observed live, T9208).
    out_dir = Path(out_dir).absolute()
    started = time.time()
    tid = test["id"]
    way = args.way

    def done(status: str, detail: str = "", **extra) -> dict:
        rec = {
            "id": tid,
            "suite": test.get("s", test.get("suite", "")),
            "name": test.get("n", test.get("name", "")),
            "runner": test.get("r", ""),
            "target": args.target,
            "way": way,
            "status": status,
            "detail": detail,
            "elapsed_s": round(time.time() - started, 3),
        }
        rec.update(extra)
        return rec

    raw_runner = str(test.get("r", ""))
    # Lexical artifacts (line-continuation junk, [..., runner] wrappers)
    # canonicalize to the base runner upstream executes; ' (via helper ...)'
    # markers intentionally survive so helper-dependent entries stay BLOCKED.
    runner = base_runner(raw_runner)
    if runner not in COMPILE_OK and runner not in COMPILE_FAIL and runner not in RUNNERS_RUN:
        return done("BLOCKED", f"BLOCKED:UNSUPPORTED_RUNNER runner={raw_runner or '<none>'}")

    # Way gating comes after the runner-support check so unsupported
    # runners stay BLOCKED (never silently SKIPPED), while executable
    # runners that are ineligible for --way skip without compiling.
    ineligible, why = way_ineligible(test, way)
    if ineligible:
        return done("SKIPPED", f"SKIPPED:WAY_NA {why} way={way}")

    # Upstream requirement gates that need no staging: a test that
    # needs -prof on a lane whose compiler serves none skips honestly
    # (see Note [Matrix req_profiling gate]) instead of burning its
    # budget on a predetermined FAIL:COMPILE. Evaluated live on every
    # run, before the reuse short-circuit, so a lane that gains
    # profiling re-runs the tests instead of reusing a stale SKIP.
    prof_skip = profiling_skip(test, args, way)
    if prof_skip is not None:
        return done("SKIPPED", prof_skip)

    # --reuse-compile-from short-circuit (INV-TEST-001..004): a stored
    # verdict for a compile-only runner is returned without compiling.
    # Run runners always execute live below and never consult the map,
    # even when the store carries an entry for them.
    reuse_map = getattr(args, "reuse_outcomes", None)
    if reuse_map is not None and _warm is not None \
            and _warm.is_reusable_runner(runner):
        stored = reuse_map.get(tid)
        if stored is not None:
            reuse_src = getattr(args, "reuse_compile_from", "<store>")
            return done(stored, f"REUSED:{stored} from {reuse_src}")

    ghcsource = Path(args.ghcsource)
    suite_dir = suite_dir_of(ghcsource, test)
    if not suite_dir.is_dir():
        return done("SKIPPED", f"SKIPPED:MISSING_SUITE_DIR {suite_dir}")

    scratch = Path(tempfile.mkdtemp(prefix="matrix-", dir=str(out_dir / ".scratch")))
    try:
        staged = stage_sources(suite_dir, test, scratch, ghcsource)
        name = str(test.get("n", test.get("name", "")))
        hs_staged = [s for s in staged if s.suffix in (".hs", ".lhs")]
        bkp_staged = [s for s in staged if s.suffix == ".bkp"]
        is_backpack = runner in BACKPACK_RUNNERS
        # Test-level extra flags and extra run opts ("ro"). File-wide
        # ``setTestOpts`` flags and static fragments of dynamic
        # ``'<flags> ' + config.*`` concatenations resolve from the
        # test's own ``.T`` file (see ``_t_file_hc_opts``): file flags
        # first, exactly as upstream ``executeSetups`` orders them,
        # then the per-test flags -- parser fragments when the ``.T``
        # states them, else the catalog line unchanged. For
        # non-compile runners (ghci_script, ...) "hc" may name a
        # script instead of flags, but those runners never reach argv
        # construction (BLOCKED above).
        hc_extra = _effective_hc_extra(test, ghcsource)
        # Non-Haskell compiler inputs (testlib c_src: .c/.s/.cmm/.o) are
        # staged verbatim and passed to GHC, which drives gcc/as for them.
        # Files already named positionally in the resolved hc_extra are
        # not duplicated. Arch-variant inputs (CallConv_x86_64.s vs
        # CallConv_aarch64.s, selected upstream via when(arch(...)))
        # are filtered to the host.
        hc_names = set(hc_extra)
        c_inputs = [s for s in staged
                    if s.suffix in (".c", ".s", ".S", ".cmm", ".o", ".a")
                    and s.name not in hc_names
                    and _arch_match(s.name)]
        # Effective compile deadline: base plus size/TH scaling, generally.
        # Large sources and TH expansion exceed a flat deadline even when
        # correct; scaling keeps small tests tight while letting large/TH
        # tests finish. No test names.
        compile_timeout = effective_compile_timeout(
            getattr(args, "test_timeout", 30), staged, test)
        # Slot 4A C-input fast-fail (see Note [P3 concurrent/rts
        # C-input fast-fail], extended to codeGen by 48-5): a JVM-lane
        # link carrying native companions is deterministically
        # unbuildable -- refuse before spawning any compile instead
        # of burning the per-test deadline. Scoped to
        # concurrent/rts/codeGen suites; every other suite and
        # target flows through untouched.
        c_refusal = jvm_lane_c_inputs_refusal(
            runner=runner,
            native=args.target in NATIVE_ORACLE_TARGETS,
            suite=str(test.get("s", test.get("suite", ""))),
            staged=staged, gates=test.get("g") or [])
        if c_refusal is not None:
            return done("BLOCKED", c_refusal)
        if is_backpack and not bkp_staged:
            return done("SKIPPED", "SKIPPED:MISSING_BACKPACK_RECIPE staging found no .bkp")
        if not hs_staged and not (is_backpack and bkp_staged):
            return done("SKIPPED", "SKIPPED:NO_HASKELL_SOURCE staging found no .hs/.lhs")

        def backpack_recipe() -> Path | None:
            """The staged ``.bkp`` recipe this Backpack lane elaborates.

            Upstream ``testlib.simple_build`` derives the recipe from the
            test name (``add_suffix(name, 'bkp')``), so the stem-matched
            recipe wins deterministically even when the prefix scan
            staged similarly-named siblings (``bkp1`` beside
            ``bkp10.bkp``). A lone recipe covers hand-staged trees;
            anything else is missing data, never a guess.
            """
            for s in bkp_staged:
                if s.stem == name:
                    return s
            if len(bkp_staged) == 1:
                return bkp_staged[0]
            return None

        ro_extra = [str(x) for x in ((test.get("ro") or "").split()
                                     if isinstance(test.get("ro"), str) else [])]
        has_stdin, ignore_stdout, ignore_stderr, combined = io_flags(test)

        def primary_source() -> Path:
            """The single-module source, mirroring testlib's srcname choice."""
            for s in hs_staged:
                if s.stem == name or s.name == name:
                    return s
            return hs_staged[0]

        def top_sources() -> list[Path]:
            """Every staged multi-module top file, in ``.T`` order.

            Upstream ``multimod_compile`` hands all whitespace-separated
            tops to one ``--make`` invocation; the catalog records them
            as one verbatim string, split here by
            :func:`_split_top_modules`.
            """
            out = []
            for tok in _split_top_modules(
                    test.get("mm") or test.get("top_module", "")):
                for s in hs_staged:
                    if (s.name == tok or s.stem == tok
                            or s.stem == Path(tok).stem):
                        if s not in out:
                            out.append(s)
                        break
            return out

        # Note [Test-named top leads the JVM single entry]
        #
        # Upstream ``multimod_compile`` hands every whitespace-separated
        # top to one ``ghc --make`` invocation, which builds the union of
        # the tops and their imports. The JVM lane compiles exactly one
        # entry file (the driver has no ``--make`` spelling), so the entry
        # must be the module that pulls the rest in: the test-named top
        # (``T13352_hard`` of ``T13352_hard_A T13352_hard_B T13352_hard``),
        # which is the root that imports the helpers. Compiling the first
        # listed top instead (``T13352_hard_A``) builds a helper alone and
        # can report success for a test whose failure needs the full
        # combination (``multimod_compile_fail`` ``T13352_hard`` compiled
        # cleanly as ``A`` alone: ``FAIL:UNEXPECTED_COMPILE_SUCCESS``),
        # while a pass-lane test can pass without ever building its real
        # top. Single-top entries are unaffected (the named top is the
        # first top), as is the native branch (``--make`` takes all tops
        # and the bare-top rule already requires a single source).
        # When no staged top matches the test name, the first top wins,
        # exactly as before.
        def top_source() -> Path | None:
            """The test-named staged multi-module top, else the first top."""
            tops = top_sources()
            if not tops:
                return None
            for s in tops:
                if s.stem == name or s.name == name:
                    return s
            return tops[0]

        def extra_mod_sources(excludes) -> list[Path]:
            mc = test.get("mc")
            mods: list[str] = []
            if isinstance(mc, list):
                mods = [str(m) for m in mc if m]
            elif isinstance(mc, str) and mc:
                mods = [mc]
            excluded = set(excludes or ())
            out = []
            for mod in mods:
                for s in hs_staged:
                    if s.name == mod or s.stem == mod or s.stem == Path(mod).stem:
                        if s not in excluded and s not in out:
                            out.append(s)
            return out

        native = args.target in NATIVE_ORACLE_TARGETS
        way_flags = WAY_HC_FLAGS.get(way, [])
        baseline = NATIVE_BASELINE_FLAGS if native else []
        # The linked program is named after the test (upstream ``-o <name>``)
        # so run-phase diagnostics carry the golden program-name prefix.
        prog_name = name.replace("/", "_").replace("\\", "_")

        def ghc_compile_argv(mode: str, sources: list[Path],
                             link: bool) -> list[str]:
            """Build the compile argv for one invocation.

            ``mode`` mirrors testlib.simple_build's ``to_do``: ``-c`` for
            single-module compile (never links, so non-``Main`` modules
            emit ``.o``/``.hi`` instead of failing the link), ``--make``
            for multi-module tops, and ``link`` for a plain link of the
            named sources (``-o`` names the test-named program). ``--make``
            without ``-o`` compiles without linking for non-``Main`` tops,
            exactly like upstream ``multimod_compile``.

            JVM-wrapper compilers take a different branch: only the
            driver's documented subset (one entry source, ``-c`` for
            compile-only, ``-o``, ``-O0``/``-O1``/``-O2``) is passed -- never
            ``--make``, never C inputs, and never the matrix
            ``--target``/``--way`` pair. ``-c`` selects the driver's
            compile-only lane (``.hs -> .jstg -> .class`` plus
            ``Loader.check``, without the ``:Main.main`` entry,
            Main-pruning, or fat-JAR packaging), mirroring upstream
            ``-c`` for single-module compile-only tests. The driver's
            frontend already runs with ``--make`` semantics over the
            source directory, so sibling helpers resolve from the
            single entry file.
            """
            # Never pass the same translation unit twice: a catalog "hc"
            # token that names an already-passed source (exact file name
            # or a bare stem GHC would resolve to it, e.g. hc "T13615"
            # beside "T13615.hs") makes GHC abort with "module ... is
            # defined in multiple files" (GHC-29235, observed against the
            # oracle). Distinct files ("T.cmm") and real flags
            # ("-fcheck-prim-bounds") are kept.
            src_names = {p.name for p in sources}
            src_stems = {p.stem for p in sources}
            hc_unique = [t for t in hc_extra
                         if t not in src_names
                         and (Path(t).suffix != "" or t not in src_stems)]
            # Upstream passes a multimod top as the bare module name
            # (``ghc --make Completesig03``, never ``Completesig03.hs``),
            # so object paths and progress render exactly like the
            # goldens (``Completesig03.o`` even when the top file
            # declares ``module Module``); single-module compiles pass
            # the file (``ghc -c T11245.hs``). Falls back to the staged
            # file name when the catalog top does not name it.
            mm = str(test.get("mm") or "")
            bare_top = (top is not None and mm != ""
                        and "/" not in mm and "\\" not in mm
                        and Path(mm).stem == top.stem
                        and len(sources) == 1 and sources[0] == top)
            if native:
                argv = ([args.compiler] + baseline + way_flags + hc_unique)
                if mode == "--make":
                    argv += ["--make"]
                elif mode == "-c":
                    argv += ["-c"]
                # Relative names with cwd=scratch: diagnostics show
                # suite-relative paths like the goldens.
                if bare_top:
                    argv += [mm]
                else:
                    argv += [p.name for p in sources]
                argv += [p.name for p in c_inputs]
                if link:
                    argv += ["-o", prog_name]
                return argv
            entry = top_source() or primary_source()
            # Same no-double-source rule as the native branch: a token
            # naming the entry file or its bare stem would re-pass the
            # driver's single entry source. Non-Haskell compilation
            # units (testlib c_src, staged above as ``c_inputs`` and
            # also named in ``hc``, e.g. ``T11983.c``) are stripped:
            # GHC compiles them with gcc, but the wrapper contract is
            # one Haskell source and "never C inputs" -- a leaked
            # ``.c`` dies as ``only one source file is supported``
            # (exit 2) instead of compiling the entry. Entry-name
            # ``hc`` tokens are stripped only for link lanes: compile
            # lanes never link, so the test's own duplicate input rides
            # through and GHC reports it (testsuite
            # ``driver:MultiRootsErr``), like upstream testlib.
            entry_unique = jvm_entry_unique(hc_extra, entry, c_inputs, link)
            # Fidelity for warm compiles: the resident worker co-tunes
            # the frontend at -O1/-O2 by default (FRONTEND_COTUNE_FLAGS
            # plus the -O2 unfolding flags), which upstream GHC never
            # passes -- so -ddump-* goldens produced by upstream at the
            # test's own flags mismatch. The cold lane never adds them,
            # so warm must opt out to reproduce upstream's flag
            # environment exactly. Gated on the live pool (mirroring
            # run_compile's route): the cold driver rejects the flag
            # with exit 2, so it must never ride a cold argv.
            warm_fidelity = (["--no-frontend-cotune"]
                             if getattr(args, "warm_pool", None) is not None
                             else [])
            # Multimod tops travel bare (see the ``bare_top`` rule above):
            # the driver resolves the module target itself, so object
            # paths and progress match the goldens exactly like upstream
            # ``ghc --make <Top>``. Single-module entries keep the file.
            entry_spelling = (mm if (bare_top and entry == top)
                              else entry.name)
            argv = ([args.compiler] + JVM_WRAPPER_OPT_FLAGS.get(way, [])
                    + warm_fidelity
                    + JVM_BASELINE_FLAGS + entry_unique + [entry_spelling])
            if link:
                argv += ["-o", prog_name]
            else:
                argv += ["-c"]
            return argv

        def backpack_argv(recipe: Path, link: bool,
                          typecheck_only: bool) -> list[str]:
            """Build the ``--backpack`` compile argv for one recipe.

            Mirrors upstream ``testlib.simple_build`` with
            ``backpack=True`` exactly: ``{compiler} {to_do} {recipe}
            {flags} {extra_hc_opts} -outputdir {name}.out`` where
            ``to_do`` is ``--backpack`` (compile), ``-fno-code
            -fwrite-interface`` added for ``_typecheck``, or ``-o
            {prog} --backpack`` (run). ``{flags}`` is the matrix way
            pair plus the harness baseline, exactly like every other
            lane; the recipe's own ``.bkp`` text carries the
            indefinite-module instantiation, so no ``--make`` tops,
            module lists, or entry guessing apply -- one general rule
            over the runner, never per-test.

            JVM-wrapper compilers receive the same general shape: the
            driver's documented single-``.hs`` subset refuses
            ``--backpack`` with exit 2, which the verdict path below
            reports honestly (``FAIL:COMPILE`` with the driver's own
            diagnostic) -- never a fabricated ``PASS`` and never a
            silent skip.
            """
            outdir = f"{name}.out"
            if native:
                argv = ([args.compiler] + baseline + way_flags)
            else:
                argv = ([args.compiler]
                        + JVM_WRAPPER_OPT_FLAGS.get(way, [])
                        + JVM_BASELINE_FLAGS)
            # Never pass the recipe twice: a catalog ``hc`` token
            # naming the recipe (exact file or bare stem, the native
            # no-double-source rule) is dropped, while real flags and
            # distinct files ride along.
            hc_unique = [t for t in hc_extra
                         if t != recipe.name
                         and (Path(t).suffix != "" or t != recipe.stem)]
            argv += hc_unique
            if typecheck_only:
                argv += ["-fno-code", "-fwrite-interface"]
            if link:
                argv += ["-o", prog_name]
            argv += ["--backpack", recipe.name,
                     "-outputdir", outdir]
            if native:
                argv += [p.name for p in c_inputs]
            return argv

        def run_compile(argv: list[str],
                        merge_stderr: bool = False) -> tuple[int | None, str, str] | dict:
            # ``merge_stderr`` is the Backpack compile-phase contract
            # (progress to stdout, diagnostics to stderr, merged in
            # write order exactly like upstream ``testlib``); every
            # other lane keeps split streams. The warm route serves
            # only non-native targets, whose drivers refuse
            # ``--backpack`` with a short diagnostic either way, so
            # merging applies to the cold path that produces goldens.
            env = {"TMPDIR": str(scratch), "HOME": str(scratch),
                   "PATH": os.environ.get("PATH", "")}
            pool = getattr(args, "warm_pool", None)
            if pool is not None and not native and _warm is not None:
                # Warm route: the worker IS the driver JVM, so argv[0]
                # (the cold launcher) is stripped and argv[1:] is the
                # exact driver argv the worker serves. A launcher
                # mismatch falls back to the cold path rather than
                # risking a miscompiled request.
                if argv and argv[0] == args.compiler:
                    try:
                        rc, out, err = pool.compile(
                            argv[1:], str(scratch),
                            compile_timeout * 1000)
                    except Exception as exc:  # noqa: BLE001 -- never fake PASS
                        return done("BLOCKED",
                                    f"BLOCKED:WARM_WORKER {exc!r}")
                else:
                    rc, out, err = run_bounded(argv, scratch,
                                               compile_timeout, env=env)
            else:
                rc, out, err = run_bounded(argv, scratch, compile_timeout,
                                           env=env,
                                           merge_stderr=merge_stderr)
            if rc is None:
                return done("BLOCKED", f"BLOCKED:SPAWN_FAILED {err}")
            if rc == 124:
                return done("FAIL:COMPILE_TIMEOUT",
                            f"compile timeout after {compile_timeout}s",
                            actual_exit=124)
            return (rc, out, err)

        # -- compile action(s) --
        # Every whitespace-separated ``mm`` top rides the single
        # upstream ``--make`` invocation (``testlib.simple_build``
        # passes ``top_mod`` verbatim: ``'I.hs K.hs'``,
        # ``'T23944 T23944A'``).
        tops = top_sources()
        # Single-top spelling for the ``bare_top`` rule inside
        # ``ghc_compile_argv``: the first staged top, or ``None`` when
        # there is none. Multi-top invocations never go bare (the rule
        # itself requires exactly one source equal to this top).
        top = top_source()
        # Note [Multimod missing-top fail-closed]: a declared
        # file-shaped top that stages nothing is a broken build graph
        # (upstream ``--make`` would fail outright), so the lane fails
        # closed here instead of degrading to a single-file ``-c`` of
        # the primary source. Flag-shaped ``mm`` tokens and lanes with
        # no declared tops are not judged (see the Note).
        declared_tops = [tok for tok in _split_top_modules(
            test.get("mm") or test.get("top_module", ""))
            if not tok.startswith("-")
            and Path(tok).suffix in ("", ".hs", ".lhs")]
        if runner in MULTIMOD_RUNNERS and declared_tops:
            missing_tops = [tok for tok in declared_tops
                            if not any(s.name == tok or s.stem == tok
                                       or s.stem == Path(tok).stem
                                       for s in hs_staged)]
            if missing_tops:
                return done("SKIPPED",
                            "SKIPPED:MISSING_TOP_MODULE staging found no "
                            + ",".join(missing_tops)
                            + " for declared multimod tops")
        multi = bool(tops) or bool(extra_mod_sources(set(tops)))
        if runner in COMPILE_FAIL or runner in COMPILE_OK:
            link = runner in ("compile_and_link", "compile_artifact")
            if is_backpack:
                # Backpack recipes are self-contained multi-unit texts:
                # one ``ghc --backpack`` elaboration, never ``--make``
                # tops or helper precompiles.
                recipe = backpack_recipe()
                if recipe is None:
                    return done("SKIPPED",
                                "SKIPPED:MISSING_BACKPACK_RECIPE "
                                "no <name>.bkp staged")
                res = run_compile(backpack_argv(
                    recipe, link=False,
                    typecheck_only=runner in ("backpack_typecheck",
                                              "backpack_typecheck_fail")),
                    merge_stderr=True)
            elif multi:
                # Mirror testlib extras_build: precompile helper modules
                # with -c, then --make the tops (or -c the primary source
                # when no top module is recorded).
                prim = primary_source()
                for mod_src in extra_mod_sources(
                        set(tops) if tops else {prim}):
                    res = run_compile(ghc_compile_argv("-c", [mod_src], False))
                    if isinstance(res, dict):
                        return res
                    if res[0] != 0:
                        tail = ((res[1] + res[2]).strip().splitlines()
                                or ["helper compile failed"])[-1]
                        return done("FAIL:COMPILE",
                                    f"helper {mod_src.name}: {snippet(tail.strip(), 200)}",
                                    actual_exit=res[0])
                if tops:
                    # Compile-only --make carries no -o: non-Main tops
                    # compile to .o/.hi without linking, like upstream.
                    res = run_compile(ghc_compile_argv("--make", list(tops), False))
                else:
                    res = run_compile(ghc_compile_argv("-c", [prim], False))
            else:
                # Single-module: -c (never link), so non-Main modules
                # compile to .o/.hi like upstream testlib.simple_build.
                res = run_compile(ghc_compile_argv("-c", [primary_source()], link))
            if isinstance(res, dict):
                return res
            rc, out, err = res
        else:
            # -- run runners: link the program --
            if is_backpack:
                # Upstream ``compile_and_run__`` with ``backpack=True``:
                # ``-o <name> --backpack`` links the recipe's ``Main``
                # unit, then the program executes below like any run.
                recipe = backpack_recipe()
                if recipe is None:
                    return done("SKIPPED",
                                "SKIPPED:MISSING_BACKPACK_RECIPE "
                                "no <name>.bkp staged")
                res = run_compile(backpack_argv(recipe, link=True,
                                                typecheck_only=False),
                                merge_stderr=True)
            elif multi:
                prim = primary_source()
                for mod_src in extra_mod_sources(
                        set(tops) if tops else {prim}):
                    res = run_compile(ghc_compile_argv("-c", [mod_src], False))
                    if isinstance(res, dict):
                        return res
                    if res[0] != 0:
                        tail = ((res[1] + res[2]).strip().splitlines()
                                or ["helper compile failed"])[-1]
                        return done("FAIL:COMPILE",
                                    f"helper {mod_src.name}: {snippet(tail.strip(), 200)}",
                                    actual_exit=res[0])
                link_srcs = list(tops) if tops else [prim]
                res = run_compile(ghc_compile_argv("--make", link_srcs, True))
            else:
                # Plain link of the single primary source (no -c/--make
                # flag), mirroring testlib's '-o <name>' to_do for run
                # runners: GHC follows imports, and every staged sibling
                # stays on disk for that. Passing all prefix-sharing
                # staged files (often other tests' mains, e.g. gadt22.hs
                # beside gadt2.hs) turns the link into a false
                # FAIL:COMPILE duplicate-main refusal.
                res = run_compile(
                    ghc_compile_argv("link", [primary_source()], True))
            if isinstance(res, dict):
                return res
            rc, out, err = res
        if runner in COMPILE_FAIL:
            # Failure to compile is the expected outcome; an unexpected
            # successful compile is the failure mode.
            if rc == 0:
                verdict = classify_result("FAIL", test, way)
                if verdict == "EXPECTED_BROKEN" and not _expect_broken(test, way):
                    # The EXPECTED_BROKEN came only from the
                    # ``expect_fail`` gate: an unexpected compile
                    # success on a ``_fail`` lane stays loud (never
                    # downgrade _fail-lane unexpected success to
                    # expected-broken).
                    verdict = "FAIL"
                return done(verdict,
                            "FAIL:UNEXPECTED_COMPILE_SUCCESS compiled cleanly",
                            actual_exit=rc)
            if is_backpack and backpack_lane_refused(rc, out, err):
                # The compiler refused the lane itself (subset usage
                # error naming ``--backpack``) instead of attempting
                # the recipe, so no upstream golden applies: report the
                # refusal honestly with the driver's own diagnostic,
                # exactly like the COMPILE_OK lanes. expect_broken
                # stays EXPECTED_BROKEN (raw FAIL:COMPILE) -- never a
                # faked PASS and never a WRONG-ERROR FAIL.
                tail = ((out + err).strip().splitlines()
                        or ["compile failed"])[-1]
                detail = snippet(tail.strip(), 200)
                if classify_result("FAIL", test, way) == "EXPECTED_BROKEN":
                    return done("EXPECTED_BROKEN", detail, actual_exit=rc,
                                raw_verdict="FAIL:COMPILE")
                return done("FAIL:COMPILE", detail, actual_exit=rc)
            verdict, detail = check_compile_stderr(
                suite_dir, name, err, out, filters=test.get("em"))
            if verdict != "PASS":
                return done(classify_result("FAIL", test, way),
                            f"FAIL:STDERR_MISMATCH {detail}",
                            actual_exit=rc)
            return done(classify_result("PASS", test, way),
                        "correctly rejected: " + detail,
                        actual_exit=rc)
        if rc != 0:
            if is_backpack and backpack_lane_refused(rc, out, err):
                # The compiler refused the ``--backpack`` lane itself
                # (subset usage error naming the flag) instead of
                # attempting the recipe: the product lacks Backpack
                # elaboration (indefinite units, signatures,
                # thinning/renaming, per-unit instantiation all need
                # upstream indefinite-``.hi`` semantics), so the
                # success-expected lane is unevaluatable, not failed.
                # The rule keys on the runner lane plus the usage-error
                # signal, never on test or driver names, so stock GHC
                # (exit 1 for genuine failures, verified live) never
                # triggers it. ``_fail`` lanes never reach this branch
                # (handled above as ``FAIL:COMPILE``): a refusal is
                # still a compile failure there. Expect-broken gates
                # do not apply: a blocked lane consumes no expectation.
                tail = ((out + err).strip().splitlines()
                        or ["compile failed"])[-1]
                return done(
                    "BLOCKED",
                    f"BLOCKED:UNSUPPORTED_BACKPACK runner={runner} "
                    f"{snippet(tail.strip(), 200)}",
                    actual_exit=rc)
            tail = ((out + err).strip().splitlines() or ["compile failed"])[-1]
            detail = snippet(tail.strip(), 200)
            if classify_result("FAIL", test, way) == "EXPECTED_BROKEN":
                return done("EXPECTED_BROKEN", detail, actual_exit=rc,
                            raw_verdict="FAIL:COMPILE")
            return done("FAIL:COMPILE", detail, actual_exit=rc)
        if runner in COMPILE_OK:
            verdict, detail = check_compile_stderr(
                suite_dir, name, err, out, filters=test.get("em"))
            if verdict != "PASS":
                return done(classify_result("FAIL", test, way),
                            f"FAIL:STDERR_MISMATCH {detail}", actual_exit=rc)
            return done(classify_result("PASS", test, way),
                        "compile ok" + (f" ({detail})" if detail != "no stderr oracle" else ""),
                        actual_exit=rc)
        # -- run action --
        if runner == "warn_and_run":
            # Upstream checks the compile stderr against the .ghc.stderr
            # golden in addition to running the program.
            ghc_expected, ghc_oracle = expected_output(
                suite_dir, name, "ghc.stderr")
            if ghc_oracle is not None and not stderr_match(out + err, ghc_expected):
                return done(classify_result("FAIL", test, way),
                            f"FAIL:STDERR_MISMATCH vs {ghc_oracle}",
                            actual_exit=rc)
        prog = scratch / prog_name
        if not prog.exists():
            return done("FAIL:COMPILE", "no program emitted", actual_exit=rc)
        stdin_data = None
        stdin_path = scratch / f"{name}.stdin"
        if stdin_path.is_file():
            stdin_data = stdin_path.read_bytes()
        elif has_stdin:
            # Upstream feeds opts.stdin (often the named source itself,
            # e.g. set_stdin("<name>.hs")); the catalog only records that
            # stdin is set, so fall back to the primary source.
            try:
                stdin_data = primary_source().read_bytes()
            except OSError:
                stdin_data = None
        # Upstream runs './<name>' with cwd=testdir; invoke the same way so
        # the RTS program-name prefix in run stderr matches the goldens.
        # JVM-wrapper lanes link a packaged ``java -jar`` artifact (never
        # a native executable), so a ZIP/JAR program executes under the
        # ambient JDK with its ``+RTS`` controls translated onto the
        # launch properties the RTS honors (``jvm_run_rts_translation``);
        # anything the packaged runtime cannot honor fails closed as
        # ``BLOCKED:UNSUPPORTED_RTS`` before anything executes. Native
        # lanes keep the exact upstream ``./<name>`` shape below.
        run_extra = ro_extra + WAY_RTS_FLAGS.get(way, [])
        if not native and jvm_is_jar_artifact(prog):
            jvm_opts, prog_args, rts_refusal = jvm_run_rts_translation(run_extra)
            if rts_refusal is not None:
                return done("BLOCKED", rts_refusal)
            java = shutil.which("java")
            if not java:
                return done("BLOCKED", "BLOCKED:NO_JAVA no java on PATH")
            prog_argv = [java, *jvm_opts, "-jar", prog_name, *prog_args]
        else:
            prog_argv = ["./" + prog_name] + run_extra
        env = {"TMPDIR": str(scratch), "HOME": str(scratch),
               "PATH": os.environ.get("PATH", "")}
        if combined:
            # Upstream merges run stderr into stdout (single stream).
            rc2, out2, err2 = run_bounded(prog_argv, scratch, args.test_timeout,
                                          stdin_data=stdin_data, env=env)
            out2 = out2 + err2
            err2 = ""
        else:
            rc2, out2, err2 = run_bounded(prog_argv, scratch, args.test_timeout,
                                          stdin_data=stdin_data, env=env)
        if rc2 is None:
            return done("BLOCKED", f"BLOCKED:SPAWN_FAILED {err2}")
        if rc2 == 124:
            return done("FAIL:RUNTIME", f"runtime timeout after {args.test_timeout}s",
                        actual_exit=124)
        expect_exit = test.get("ec", 0)
        try:
            expect_exit = int(expect_exit)
        except (TypeError, ValueError):
            expect_exit = 0
        verdict, detail = check_oracle(
            suite_dir, name, rc2, out2, err2,
            expected_exit=expect_exit,
            ignore_stdout=ignore_stdout, ignore_stderr=ignore_stderr)
        if verdict == "PASS":
            status = classify_result("PASS", test, way)
            # classify_result maps gated PASS -> UNEXPECTED_PASS.
            return done(status, detail, actual_exit=rc2)
        kind = verdict.split(":")[0]  # FAIL
        status = classify_result(kind, test, way)
        if status in ("EXPECTED_BROKEN", "UNEXPECTED_PASS"):
            return done(status, detail, actual_exit=rc2, raw_verdict=verdict)
        return done(verdict, detail, actual_exit=rc2)
    finally:
        shutil.rmtree(scratch, ignore_errors=True)


# --------------------------------------------------------------------------
# Driver
# --------------------------------------------------------------------------

def build_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--catalog", required=True, help="catalog JSON path")
    ap.add_argument("--ghcsource", "--ghc-source", dest="ghcsource", required=True,
                    help="pinned GHC source root")
    ap.add_argument("--target", required=True, help="matrix target (e.g. jvm)")
    ap.add_argument("--compiler", required=True, help="compiler frontend command")
    ap.add_argument("--way", default="normal",
                    help="matrix way (default normal; O1/opt alias optasm)")
    ap.add_argument("--commit", default="UNBOUND",
                    help="implementation commit key for matrix-run grouping")
    ap.add_argument("--band", action="append", default=[],
                    help="band filter (repeatable, comma-separated; 01..16, order, or id)")
    ap.add_argument("--suite", action="append", default=[],
                    help="suite filter (repeatable, comma-separated)")
    ap.add_argument("--shard", default=None, help="shard I/M (1-based)")
    ap.add_argument("--limit", type=int, default=None, help="max tests to run")
    ap.add_argument("--runner-types", default=None,
                    help="comma-separated catalog runner actions (r field)")
    ap.add_argument("--out-dir", required=True, help="per-test result directory")
    ap.add_argument("--jobs", type=int, default=min(8, os.cpu_count() or 8),
                    help="parallel workers")
    ap.add_argument("--test-timeout", type=int, default=30,
                    help="seconds per compile/run action")
    ap.add_argument("--resume", action="store_true",
                    help="skip tests already in result.json/outcomes.jsonl")
    ap.add_argument("--ingest-into", default=None,
                    help="merge outcomes into this pixel-matrix run store JSON")
    ap.add_argument("--warm-worker", action="store_true",
                    help="route JVM-target compiles through one persistent "
                    "ResidentSourceWorker JVM per worker thread")
    ap.add_argument("--worker-java", default="java",
                    help="java launcher for warm workers (default: java from PATH)")
    ap.add_argument("--worker-classpath", default=None,
                    help="worker classpath (compiler+rts+validator jars/classes; "
                    "required with --warm-worker)")
    ap.add_argument("--worker-recycle-every", type=int, default=500,
                    help="retire each warm worker after N requests (default 500)")
    ap.add_argument("--reuse-compile-from", default=None,
                    help="reuse compile-only verdicts from this matrix-run.json "
                    "shard doc (matching way+commit only; run runners always "
                    "execute live)")
    return ap


def write_result(out_dir: Path, rec: dict) -> None:
    d = out_dir / rec["id"].replace(":", "__")
    d.mkdir(parents=True, exist_ok=True)
    (d / "result.json").write_text(json.dumps(rec, indent=2, sort_keys=True) + "\n",
                                   encoding="utf-8")
    # Crash-safe checkpoint stream: one JSONL line per finished test.
    with open(out_dir / "outcomes.jsonl", "a", encoding="utf-8") as fh:
        fh.write(json.dumps({"id": rec["id"], "status": rec.get("status", "NOT_RUN"),
                             "detail": rec.get("detail", "")},
                            sort_keys=True) + "\n")


def read_outcomes_jsonl(out_dir: Path) -> dict[str, dict]:
    """Map of test id -> checkpoint line for resumed runs (tolerates junk)."""
    done: dict[str, dict] = {}
    p = out_dir / "outcomes.jsonl"
    if not p.is_file():
        return done
    try:
        with open(p, encoding="utf-8") as fh:
            for line in fh:
                line = line.strip()
                if not line:
                    continue
                try:
                    obj = json.loads(line)
                except json.JSONDecodeError:
                    continue
                if isinstance(obj, dict) and obj.get("id"):
                    done[obj["id"]] = obj
    except OSError:
        return done
    return done


def read_result(out_dir: Path, tid: str) -> dict | None:
    p = out_dir / tid.replace(":", "__") / "result.json"
    if p.is_file():
        try:
            return json.loads(p.read_text(encoding="utf-8"))
        except (OSError, json.JSONDecodeError):
            return None
    return None


def _commit_of(args) -> str:
    return str(getattr(args, "commit", None) or "UNBOUND")


def format_run_summary_text(target: str, way: str, commit: str,
                            summary: dict, total: int,
                            elapsed_s: float | None = None,
                            jobs: int | None = None,
                            timestamp: str | None = None) -> str:
    """Format the end-of-run ``summary.txt`` block (GHC OVERALL SUMMARY style).

    ``summary`` maps raw verdicts (``PASS``/``FAIL:*``/``BLOCKED:*``/...)
    to counts; ``FAIL:COMPILE`` and ``FAIL:*TIMEOUT*`` split out exactly
    as the pixel-matrix composition chart buckets them.
    """
    passed = summary.get("PASS", 0)
    xpass = summary.get("UNEXPECTED_PASS", 0)
    xfail = summary.get("EXPECTED_BROKEN", 0)
    compile_fail = sum(n for s, n in summary.items() if s == "FAIL:COMPILE")
    timeouts = sum(n for s, n in summary.items()
                   if s != "FAIL:COMPILE" and "TIMEOUT" in s
                   and ":" in s and (s.startswith("FAIL") or s == "TIMEOUT"))
    fail = sum(n for s, n in summary.items() if s.startswith("FAIL"))
    blocked = sum(n for s, n in summary.items() if s.startswith("BLOCKED"))
    skipped = sum(n for s, n in summary.items() if s.startswith("SKIPPED"))
    lines = [
        "OVERALL SUMMARY for test run started at %s"
        % (timestamp or datetime.now(timezone.utc)
           .strftime("%Y-%m-%dT%H:%M:%SZ")),
        "  target: %s  way: %s  commit: %s" % (target, way, commit),
        "  %d total tests: %d passed, %d unexpected passes, "
        "%d expected failures, %d unexpected failures "
        "(%d compile failures, %d timeouts), %d blocked, %d skipped"
        % (total, passed, xpass, xfail, fail, compile_fail, timeouts,
           blocked, skipped),
    ]
    if elapsed_s is not None or jobs is not None:
        lines.append("  elapsed: %ss  jobs: %s"
                     % ("%.1f" % elapsed_s if elapsed_s is not None else "?",
                        jobs if jobs is not None else "?"))
    return "\n".join(lines)


def nonpass_details(records: list[dict]) -> dict:
    """Map test id to the runner's diagnostic note for non-PASS records.

    ``SKIPPED``/``BLOCKED`` verdicts store coarse in ``outcomes`` while
    the fine-grained reason (``SKIPPED:MISSING_SUITE_DIR`` vs
    ``SKIPPED:WAY_NA``, ``BLOCKED:UNSUPPORTED_RUNNER``, helper-compile
    tails, timeout notes) lives only in the record ``detail``.  Without
    this map a swapped GHC checkout rendering a whole suite
    ``SKIPPED`` is indistinguishable in the store from genuine way
    gating, producing unactionable regression alerts.  PASS details
    (``compile ok`` chatter) stay out to keep the store lean; the map is
    additive and ignored by older readers.
    """
    details = {}
    for rec in records:
        if rec.get("status") == "PASS":
            continue
        note = rec.get("detail", "")
        if note:
            details[rec["id"]] = note
    return details


def matrix_run_doc(catalog_path: Path, args, records: list[dict],
                   summary_text: str | None = None) -> dict:
    """Shard-shaped doc for ``ingest --matrix-run`` (commit/target/way)."""
    outcomes = {}
    for rec in records:
        outcomes[rec["id"]] = rec.get("status", "NOT_RUN")
    doc = {
        "commit": _commit_of(args),
        "target": args.target,
        "way": args.way,
        "timestamp": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "ghc_rev": str(Path(args.ghcsource).name),
        "shard": getattr(args, "shard", None) or "full",
        "outcomes": outcomes,
        "details": nonpass_details(records),
    }
    if summary_text:
        doc["summary_text"] = summary_text
        doc["summary_source"] = "matrix_runner"
    return doc


def merge_run_store(store_path: Path, catalog_path: Path, args,
                    records: list[dict],
                    summary_text: str | None = None,
                    elapsed_s: float | None = None) -> dict:
    outcomes = {}
    for rec in records:
        status = rec.get("status", "NOT_RUN")
        outcomes[rec["id"]] = status
    commit = _commit_of(args)
    run_id = (f"matrix:{args.target}:{args.way}" if commit == "UNBOUND"
              else f"matrix:{commit[:12]}:{args.target}:{args.way}")
    run = {
        "run_id": run_id,
        "source": "matrix",
        "commit": commit if commit != "UNBOUND" else "UNBOUND:matrix",
        "timestamp": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "target": args.target,
        "way": args.way,
        "ghc_rev": str(Path(args.ghcsource).name),
        "outcomes": outcomes,
        "details": nonpass_details(records),
    }
    if summary_text:
        run["summary_text"] = summary_text
        run["summary_source"] = "matrix_runner"
    run["elapsed_s"] = elapsed_s
    run["jobs"] = getattr(args, "jobs", None)
    store: dict
    if store_path.is_file():
        try:
            store = json.loads(store_path.read_text(encoding="utf-8"))
        except (OSError, json.JSONDecodeError):
            store = {}
    else:
        store = {}
    store.setdefault("schema", SCHEMA)
    store["catalog_sha256"] = file_sha256(Path(catalog_path))
    runs = store.setdefault("runs", [])
    # Replace any previous run with the same run_id.
    runs[:] = [r for r in runs if r.get("run_id") != run["run_id"]]
    runs.append(run)
    store_path.parent.mkdir(parents=True, exist_ok=True)
    store_path.write_text(json.dumps(store, separators=(",", ":")), encoding="utf-8")
    return store


def infer_install_prefix(compiler: str) -> Path | None:
    """Infer ``<prefix>`` from a ``<prefix>/bin/jvm-unknown-java25-ghc*`` path.

    Returns the prefix only when ``<prefix>/libexec/ghc-jvm`` exists;
    otherwise None so the caller fails closed with an actionable error
    instead of launching a campaign whose compiles all die at
    resource discovery (``GHC_JVM_HOME is not set``).
    """
    comp = Path(compiler)
    if not comp.name.startswith("jvm-unknown-java25-ghc"):
        return None
    if comp.parent.name != "bin":
        return None
    prefix = comp.parent.parent
    if not (prefix / "libexec" / "ghc-jvm").is_dir():
        return None
    return prefix


def augment_worker_classpath(classpath: str, prefix: Path) -> str:
    """Append ``<prefix>/libexec/ghc-jvm/deps/*.jar`` to a classpath.

    Sorted and deterministic, never duplicating entries already
    present. Returns the classpath unchanged when the deps directory
    is absent (a worker spawned without e.g. ``bcprov`` fails every
    compile, so the matrix always augments a known install tree).
    """
    deps = prefix / "libexec" / "ghc-jvm" / "deps"
    if not deps.is_dir():
        return classpath
    jars = sorted(deps.glob("*.jar"))
    if not jars:
        return classpath
    parts = classpath.split(os.pathsep) if classpath else []
    have = set(parts)
    for jar in jars:
        entry = str(jar)
        if entry not in have:
            parts.append(entry)
            have.add(entry)
    return os.pathsep.join(parts)


def main(argv: list[str] | None = None) -> int:
    # Note [Retired custom matrix runner]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # INV-QUAL-006 (Slot 5): the custom ``OVERALL SUMMARY`` campaign
    # runner is retired. CLI invocation fails closed immediately
    # (exit 2) so a stale wrapper script, alias, or muscle-memory
    # command can never silently run the old matrix again. Run the
    # upstream driver instead:
    #   python3 -B scripts/run_upstream_runtests.py --ghc-src ... \
    #       --target temurin-jar [...] --config target_wrapper=...
    # or the admitted controller:
    #   python3 -B scripts/ghc_testsuite_run.py --work-root ... [...]
    # with ``--config
    # target_wrapper=scripts/ghc_testsuite_target_wrapper.py`` for
    # managed/cross targets. The pure helpers in this module stay
    # importable (no ``main`` call on import); only CLI use is refused.
    # See Note [Retired custom matrix runner] in
    # tests/foundation/test_retire_custom_testsuite_runner_triad.py.
    _ = argv
    print("run_full_testsuite_matrix: retired (INV-QUAL-006): this custom "
          "OVERALL SUMMARY runner no longer executes campaigns; run the "
          "upstream driver via scripts/run_upstream_runtests.py "
          "(--ghc-src ... --target ... --config "
          "target_wrapper=scripts/ghc_testsuite_target_wrapper.py) or "
          "the admitted controller scripts/ghc_testsuite_run.py",
          file=sys.stderr)
    return 2

if __name__ == "__main__":
    raise SystemExit(main())
