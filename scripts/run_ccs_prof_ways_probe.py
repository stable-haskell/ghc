#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Standalone ``prof*`` way probe for the upstream GHC testsuite (CCS profiling).

Maps the profiling ways (``prof`` / ``profasm`` / ``profthreaded``) onto
their compile-time (``-prof`` / ``-fprof-auto``) and run-time
(``+RTS -p -xc -hc -RTS``) option shapes, resolves which catalog tests
each way may run, and checks deterministic cost-centre report headers.
Standard library only; safe to import from tests or run directly::

    python3 scripts/run_ccs_prof_ways_probe.py --list-ways
    python3 scripts/run_ccs_prof_ways_probe.py --catalog docs/testing/testsuite-catalog.json --check
    python3 scripts/run_ccs_prof_ways_probe.py --way prof --show-flags

Way table (upstream ``.T`` gate keys, same spellings the catalog ``wl``
entries use):

* ``prof`` — compile ``-prof -fprof-auto``, run ``+RTS -p -RTS``;
* ``profasm`` — same flags as ``prof`` (native-codegen profiling lane);
* ``profthreaded`` — compile ``-prof -fprof-auto -threaded``,
  run ``+RTS -p -N2 -RTS``.

``-xc`` arms exception stack traces and ``-hc``/``-po`` name the report;
both are recognized inside ``+RTS ... -RTS`` runs. Unknown ``-p...``
tokens, empty/missing ``-po`` paths, and out-of-budget CCS depths fail
closed with ``ValueError`` (mirroring the ``ProfReportEmitter`` /
``CcsPhaseHookAdapter`` refusal contract); nothing here ever crashes.

Heap-profiling ways (``prof_hb`` / ``prof_hr`` / ``prof_hc_hb`` /
``prof_hy``) are classified, never executed: ``--check`` partitions
them over the catalog and reports ``unsupported-heap-census`` (the JVM
RTS performs no heap census -- no ``.hp`` writer -- so only ``-p``
``.prof`` reports and ``-xc`` backtraces execute for real; see
``heap_way_support`` and ``runtime_token_support``).
"""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path

# Upstream profiling ways this probe drives. ``profasm`` shares ``prof``'s
# flags (the backend selects native codegen); ``profthreaded`` adds SMP.
PROF_WAYS = ("prof", "profasm", "profthreaded")

# Upstream heap-profiling ways (``extra_prof_ways`` in the testsuite
# ``.T`` files, e.g. ``profiling/should_run:T3001`` with
# ``only: [prof_hb]``). The JVM RTS performs no heap census (no
# ``.hp`` writer: only headed ``.prof`` cost-centre reports via ``-p``
# and ``-xc`` backtraces execute for real), so these ways are
# classified, never executed: ``resolve_way_schedule`` partitions them
# honestly (heap-gated tests eligible, everything else ``WAY_NA``),
# and ``heap_way_support`` reports the execution refusal. Real
# execution where supported, explicit honest classification where
# heap-census flags differ (INV-TEST-003).
HEAP_PROF_WAYS = ("prof_hb", "prof_hr", "prof_hc_hb", "prof_hy")

# Note [B3 heap-way membership set]: ``is_heap_way`` / ``heap_way_support``
# ran tuple membership per call. The frozenset keeps the public
# ``HEAP_PROF_WAYS`` tuple verbatim (receipt compatibility) while lookups
# are O(1); classification results are unchanged.
_HEAP_PROF_WAY_SET = frozenset(HEAP_PROF_WAYS)

# Runtime RTS tokens the JVM executes for real (mapped onto
# ``-Dghcjvm.rts.*`` launch properties by the matrix run lane and the
# packaged target wrapper).
JVM_REAL_RTS_TOKENS = frozenset({"-p", "-prof", "-xc", "-po"})

# Heap-census RTS tokens with no JVM execution (refused honestly by
# the matrix run lane and the packaged target wrapper).
JVM_UNSUPPORTED_HEAP_RTS = frozenset({
    "-hb", "-hc", "-hd", "-hm", "-hr", "-hy", "-hT", "-hC", "-h",
})

# Capability requests the JVM scheduler owns inherently: accepted and
# dropped by the matrix run lane and the packaged target wrapper.
# Exactly the way-table ``-N2`` shape; anything else ``-N``-led is not
# a token this probe classifies.
JVM_ACKNOWLEDGED_SMP_RTS = frozenset({"-N2"})

# Compile-time flags per prof way (native-oracle lane, mirroring
# ``WAY_HC_FLAGS`` in ``run_full_testsuite_matrix.py``).
PROF_WAY_HC_FLAGS: dict[str, list[str]] = {
    "prof": ["-prof", "-fprof-auto"],
    "profasm": ["-prof", "-fprof-auto"],
    "profthreaded": ["-prof", "-fprof-auto", "-threaded"],
}

# Runtime RTS flags per prof way (appended to program argv, mirroring
# ``WAY_RTS_FLAGS`` in ``run_full_testsuite_matrix.py``).
PROF_WAY_RTS_FLAGS: dict[str, list[str]] = {
    "prof": ["+RTS", "-p", "-RTS"],
    "profasm": ["+RTS", "-p", "-RTS"],
    "profthreaded": ["+RTS", "-p", "-N2", "-RTS"],
}

# Deterministic ``.prof`` header contract: every report carries these
# column headers, and profiled programs attribute to these centres.
REQUIRED_PROF_HEADERS = ("COST CENTRE", "MODULE")
REQUIRED_PROF_CENTRES = ("MAIN", "CAF")

# Slice-7 deep-recursion budget (mirrors
# ``CostCentreStack.MAX_PATH_DEPTH``): deeper stacks compress instead of
# growing the report key without bound.
MAX_CCS_DEPTH = 512


def is_prof_way(way: str) -> bool:
    """True when ``way`` is a profiling way this probe drives."""
    return way in PROF_WAY_HC_FLAGS


def is_heap_way(way: str) -> bool:
    """True when ``way`` is a heap-profiling way (classified, never run)."""
    return way in _HEAP_PROF_WAY_SET


def heap_way_support(way: str) -> str:
    """Execution support for a heap-profiling ``way`` on the JVM target.

    Always ``"unsupported-heap-census"``: the RTS performs no heap
    census there (no ``.hp`` writer). Unknown ways fail closed with
    ``ValueError`` (never a silent "real").
    """
    if way not in _HEAP_PROF_WAY_SET:
        raise ValueError("unknown heap prof way: %r" % (way,))
    return "unsupported-heap-census"


def runtime_token_support(token: str) -> str:
    """Execution support for one RTS ``token`` on the JVM target.

    Returns ``"real"`` (executed via ``-Dghcjvm.rts.*`` properties),
    ``"acknowledged-smp"`` (accepted and dropped: SMP is inherent), or
    ``"unsupported-heap-census"`` (refused honestly). Anything else --
    including non-string input -- fails closed with ``ValueError``.
    """
    if not isinstance(token, str) or not token:
        raise ValueError("runtime token must be a non-empty string")
    if token in JVM_REAL_RTS_TOKENS:
        return "real"
    if token in JVM_ACKNOWLEDGED_SMP_RTS:
        return "acknowledged-smp"
    if token in JVM_UNSUPPORTED_HEAP_RTS or token.startswith("-h"):
        return "unsupported-heap-census"
    raise ValueError("unknown runtime token: %r" % (token,))


def prof_hc_flags(way: str) -> list[str]:
    """Compile-time flags for ``way``; unknown ways fail closed."""
    try:
        return list(PROF_WAY_HC_FLAGS[way])
    except KeyError:
        raise ValueError("unknown prof way: %r" % (way,)) from None


def prof_rts_flags(way: str) -> list[str]:
    """Runtime RTS flags for ``way``; unknown ways fail closed."""
    try:
        return list(PROF_WAY_RTS_FLAGS[way])
    except KeyError:
        raise ValueError("unknown prof way: %r" % (way,)) from None


def parse_prof_rts_args(args: list[str] | None) -> dict:
    """Parse ``+RTS ... -RTS`` profiling tokens (fail-closed).

    Returns ``{"prof": bool, "xc": bool, "hc": str | None,
    "prof_output": str | None}``. Unknown ``-p...`` tokens, empty or
    missing ``-po``/``-hc`` values, and null input raise ``ValueError``;
    unrecognized non-profiling tokens (``-N2`` and friends) pass through.
    """
    if args is None:
        raise ValueError("profiling args must not be None")
    prof = xc = False
    hc: str | None = None
    out: str | None = None
    i = 0
    while i < len(args):
        tok = args[i]
        i += 1
        if tok is None:
            continue
        if tok in ("+RTS", "-RTS"):
            continue
        if tok in ("-p", "-prof"):
            prof = True
        elif tok == "-xc":
            xc = True
        elif tok == "-po":
            if i >= len(args) or not args[i]:
                raise ValueError("-po needs a non-empty path")
            out = args[i]
            i += 1
        elif tok.startswith("-po") and len(tok) > 3:
            out = tok[3:]
        elif tok == "-hc":
            if i >= len(args) or not args[i]:
                raise ValueError("-hc needs a non-empty cost-centre name")
            hc = args[i]
            i += 1
        elif tok.startswith("-hc") and len(tok) > 3:
            hc = tok[3:]
        elif tok.startswith("-p"):
            raise ValueError("unknown profiling option: %s" % tok)
    if out is not None and not out:
        raise ValueError("-po needs a non-empty path")
    return {"prof": prof, "xc": xc, "hc": hc, "prof_output": out}


def check_ccs_depth(depth: int) -> bool:
    """True when ``depth`` fits the profiling budget (fail-closed).

    Non-integer or negative depths raise ``ValueError``; depths beyond
    ``MAX_CCS_DEPTH`` return ``False`` (compress, never crash).
    """
    if not isinstance(depth, int) or isinstance(depth, bool) or depth < 0:
        raise ValueError("ccs depth must be a non-negative int: %r" % (depth,))
    return depth <= MAX_CCS_DEPTH


def check_prof_report_headers(text: str | None) -> bool:
    """True when ``text`` carries the deterministic ``.prof`` headers.

    Requires the ``COST CENTRE`` / ``MODULE`` column headers. Null or
    non-string input fails closed with ``ValueError``; a headerless
    (corrupt/truncated) report returns ``False``, never throws.
    """
    if not isinstance(text, str):
        raise ValueError("prof report must be text")
    return all(h in text for h in REQUIRED_PROF_HEADERS)


def check_prof_report_centres(text: str) -> bool:
    """True when ``text`` attributes the ``MAIN`` and ``CAF`` centres."""
    if not isinstance(text, str):
        raise ValueError("prof report must be text")
    return all(c in text for c in REQUIRED_PROF_CENTRES)


def _gate_set(values: object) -> object:
    """O(1) gate membership with verbatim non-list ``in`` semantics.

    Lists/tuples/sets of hashables become a frozenset; anything else
    (strings keep substring semantics, dicts keep key semantics, and
    unhashable members keep linear-scan semantics) passes through
    untouched so corrupt catalogs behave exactly as before.
    """
    if not isinstance(values, (list, tuple, set, frozenset)):
        return values
    try:
        return frozenset(values)
    except TypeError:
        return values


def resolve_way_schedule(
    tests: list[dict], way: str
) -> tuple[list[dict], list[tuple[str, str]]]:
    """Split catalog ``tests`` into (eligible, skipped) for ``way``.

    Gating mirrors ``way_ineligible`` in ``run_full_testsuite_matrix.py``:
    ``wl.only`` confines, ``wl.omit`` excludes, and ghci runners only run
    under ghci ways. Heap-profiling ways (``is_heap_way``) partition the
    same way but are classified, never executed (see ``heap_way_support``).
    Unknown ways fail closed with ``ValueError``.
    """
    if not (is_prof_way(way) or is_heap_way(way)):
        raise ValueError("unknown prof way: %r" % (way,))
    eligible: list[dict] = []
    skipped: list[tuple[str, str]] = []
    # Note [B3 hoisted per-test lookups]: ``str(test.get("id", "?"))``
    # was recomputed on every skip arm and ``omit`` / ``only`` / ``gates``
    # were scanned as raw JSON lists per test. The id renders once and
    # each gate list becomes a set once, so the loop body is one
    # O(1)-lookup pass with identical (eligible, skipped) results.
    for test in tests:
        tid = str(test.get("id", "?"))
        wl = test.get("wl") or {}
        only, omit = wl.get("only"), wl.get("omit")
        omit_set = _gate_set(omit)
        only_set = _gate_set(only) if only is not None else None
        if omit and way in omit_set:
            skipped.append((tid, "omit_ways"))
            continue
        if only_set is not None and way not in only_set:
            skipped.append((tid, "only_ways"))
            continue
        runner = str(test.get("r") or "")
        gates = test.get("g") or []
        if runner.startswith("ghci") or "req_interp" in _gate_set(gates):
            skipped.append((tid, "ghci-way-only"))
            continue
        eligible.append(test)
    return eligible, skipped


def load_catalog_tests(path: Path) -> list[dict]:
    """Load the ``tests`` list from a testsuite catalog file."""
    return json.loads(Path(path).read_text(encoding="utf-8"))["tests"]


def build_parser() -> argparse.ArgumentParser:
    """Build the probe CLI parser."""
    ap = argparse.ArgumentParser(
        description="Probe prof/profasm/profthreaded way configuration.")
    ap.add_argument("--catalog",
                    default="docs/testing/testsuite-catalog.json",
                    help="testsuite catalog file")
    ap.add_argument("--way", default="prof",
                    help="prof way to inspect (default: prof)")
    ap.add_argument("--list-ways", action="store_true",
                    help="print the driven prof ways and exit")
    ap.add_argument("--show-flags", action="store_true",
                    help="print the compile + RTS flags for --way and exit")
    ap.add_argument("--check", action="store_true",
                    help="resolve the --way schedule over the catalog")
    return ap


def main(argv: list[str] | None = None) -> int:
    """Run the probe CLI."""
    args = build_parser().parse_args(argv)
    if args.list_ways:
        print(" ".join(PROF_WAYS))
        return 0
    if args.show_flags:
        try:
            hc = prof_hc_flags(args.way)
            rts = prof_rts_flags(args.way)
        except ValueError as exc:
            print("probe: error: %s" % exc, file=sys.stderr)
            return 2
        print("hc: %s" % " ".join(hc))
        print("rts: %s" % " ".join(rts))
        return 0
    if args.check:
        try:
            tests = load_catalog_tests(Path(args.catalog))
            eligible, skipped = resolve_way_schedule(tests, args.way)
        except (OSError, ValueError, KeyError) as exc:
            print("probe: error: %s" % exc, file=sys.stderr)
            return 2
        print("way %s: %d eligible, %d skipped (of %d catalog tests)"
              % (args.way, len(eligible), len(skipped), len(tests)))
        if is_heap_way(args.way):
            print("way %s: heap-census lane (%s): eligible tests are "
                  "classified, never executed on JVM"
                  % (args.way, heap_way_support(args.way)))
        return 0
    build_parser().print_usage(sys.stderr)
    return 2


if __name__ == "__main__":
    sys.exit(main())
