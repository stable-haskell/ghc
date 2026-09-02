#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Harvest proof for the C3-HOST-LINK slice: positive evidence that every
GHC executable-link pass in a realized `ghc-jvm-native-oracle` output that
was actually linked BY GHC 9.14 (the host compiler, the only compiler that
can race under `-j`) received `-j1`, not just a matching output hash.

WHY THIS TOOL EXISTS (read nix/optp_out_stable.py before touching this
file -- do not re-derive from memory, re-read the source):

GHC `--make` links executables in compile-completion order
(Pipeline.hs:413 unsorted `hptCollectObjects`; PackageTable.hs:245-249
bare `foldr` over HPT insertion order). Under `-j` that order -- and
therefore the linked executable's bytes -- is a scheduling race. A fix
coerces every host (GHC 9.14, `inject_object_determinism=True`) `--make`
invocation that also links an executable (predicate:
`nix/optp_out_stable.py::is_host_make_link_invocation`) to `-j1`
(`coerce_bootstrap_serial_jobs`). A matching output hash across two
realizations is NOT sufficient proof this fix worked: with two
independent leaf modules a lucky `-j` run is byte-identical to a correct
`-j1` run roughly one time in two. The fix therefore also emits an
unconditional trace line, one per matching invocation, of the shape

    OptPHostLinkSerialJobsTrace v1 o=<redacted -o target> jobs_before=<jobs-or-issue-> jobs_after=<jobs>

(`nix/optp_out_stable.py::host_link_serial_jobs_trace_emit`, prefix
constant `HOST_LINK_SERIAL_JOBS_TRACE_PREFIX`). cabal-install captures
GHC's stderr for stage1/stage2 store packages into
`$out/stage*/logs/<flavour>/<platform>/<package>` -- NOT into
`nix-build.stderr.log`.

CORRESPONDENCE RULE (`Linking <path>` target vs trace `o=` value):
EXACT STRING EQUALITY. No path normalization (relative/absolute, or
build-tree vs install-path) is applied, and none is needed. This is a
control-flow fact, not a guess:

  1. `nix/optp_out_stable.py::ghc_argv_after_transform` calls
     `finalize_ghc_argv(argv_out)` on the SAME `argv_out` list that (with
     `-j1`/`-fobject-determinism` prepended, and optionally wrapped into
     an `@rsp` file) is what actually reaches the real GHC binary. So the
     `-o <value>` token `host_link_serial_jobs_trace_emit` reads (the
     `before` argv, i.e. `argv_out` prior to job-flag coercion) is
     byte-identical to the `-o` token GHC itself parses.
  2. GHC stores that value verbatim (`GHC/Driver/Session.hs:697
     setOutputFile f d = d { outputFile_ = f }` -- no path resolution).
  3. `GHC/Unit/Module/Graph.hs:800-808 showModMsg` (the "Linking "
     progress-message body) reproduces the `-o` argument UNCHANGED for
     this recipe's only target (aarch64-darwin dynamic executable;
     `GHC/Linker/Static/Utils.hs:17-29 exeFileName`).
  4. `redact_diag_token` is a no-op unless the value looks like a secret
     (see `nix/optp_out_stable.py::looks_secret`); no `-o` value in this
     recipe's build tree contains one.

  Net effect: `o=<value>` and the `Linking <path>` target are IDENTICAL
  strings whenever both exist for the same invocation. This tool
  therefore does exact string matching only -- deliberately no
  suffix/prefix/basename/substring matching, which is the failure mode
  most likely to silently "prove" a broken build (a sloppy matcher could
  pair a trace for one executable with the Linking line of a different
  one that merely shares a directory prefix).

SCOPING -- BY ARTIFACT, NOT BY PATH (Revision: this replaces an earlier,
WRONG stage1-vs-stage2 directory proxy; see git history and
oracle/0001 evidence for the negative-control run that caught it):

  A prior version of this tool scoped the proof obligation by whether a
  `Linking` line was under `$out/stage1/` or `$out/stage2/`, treating
  `stage1` as "compiled by the bootstrap compiler, out of scope" and
  `stage2` as "compiled by the host compiler, in scope". That proxy is
  WRONG: `stage2/logs/build/**` is a build-FLAVOUR directory (packages
  Cabal cross-compiles with the *build* compiler, e.g. `alex`/`happy`
  used as build-time tools), and Cabal compiles every package's
  `Setup.hs` with the build compiler too
  (`nix/cabal-e1-storedir-wrapper.py::is_build_invocation`, which
  recognizes and rewrites `--with-build-compiler`). Neither of those is
  determined by which `stage*/` directory the log happens to live under.
  On the first real post-fix realization, the directory-proxy rule
  reported `proof_holds=False` with 6 "unmatched" `Linking` lines that
  were all, on inspection, legitimately linked by the BOOTSTRAP compiler
  (9.8.4) under `stage2/logs/build/**` and `stage2/logs/host/**`
  (`ghc-boot-9.14/setup/setup`, `ghc-9.14/setup/setup`, both `Setup.hs`
  binaries) -- a false failure caused entirely by the proxy, not by any
  real coercion miss.

  The fix: classify each `Linking` target by an ARTIFACT-LEVEL fact
  instead -- the wired-in unit-id symbol family actually linked into the
  binary, read directly from the executable with `nm`. This works
  because GHC's build produces internal packages under distinct unit-ids
  depending on which GHC compiled them:

    - GHC 9.14 (built in this recipe) ships `ghc-internal`, so anything
      it compiles and links pulls in symbols whose mangled names start
      with `ghczminternal_` (the `z`-encoded unit-id `ghc-internal`).
    - The GHC 9.8.4 bootstrap compiler predates `ghc-internal`; its
      `base` package's symbols mangle to `_base_GHC...` (no
      `ghczminternal_` prefix at all).

  Verified directly against four real binaries from the post-fix
  realization (`nm <binary> | grep -c <marker>`; see
  `default_classify_symbols` below for the exact rule applied
  programmatically):

      binary                          ghczminternal_   _base_GHC   class
      stage2 host ghc-bin/ghc/ghc     53922             0           9.14
      stage2 build happy/happy        0                 17362       9.8.4
      stage2 host ghc-boot setup      0                 17486       9.8.4
      stage2 host hp2ps/hp2ps         0                 0           C-only

  This requires no build (the binaries already exist in the realized
  output), is deterministic (global symbol table of a store artifact
  never changes), and works even though these binaries are stripped of
  debug info -- `ghczminternal_*`/`_base_GHC*` are ordinary EXPORTED
  (or at least symtab-visible) global symbols, not debug symbols.

  This is STRICTER than the directory proxy it replaces, not more
  lenient: the directory proxy only ever produced spurious FAILURES
  (stage2-but-bootstrap-linked executables reported as missing a trace
  they could never have gotten) or spurious PASSES via the exemption
  (stage1 executables silently exempted regardless of what actually
  linked them). The artifact-level rule adds a check the directory proxy
  had no way to express at all: a bootstrap-linked (9.8.4) executable
  that DOES carry a trace is now itself a hard failure, not an
  exemption -- because `coerce_bootstrap_serial_jobs` on the bootstrap
  branch fires UNCONDITIONALLY (no predicate gate), so a trace can only
  appear there if the wrong code path ran, which the fix must never do.

CLASSIFICATION RULES applied to every `Linking <path>` line's target,
via `nm <path>`:

  1. `ghczminternal_` count > 0 and `_base_GHC` count == 0
       -> linked by GHC 9.14 (the host compiler, the raced surface).
          MUST have a preceding, same-log, exact-target-match trace with
          `jobs_after=-j1`. Missing, or wrong `jobs_after` -> FAILURE.
  2. `_base_GHC` count > 0 and `ghczminternal_` count == 0
       -> linked by GHC 9.8.4 (the bootstrap compiler; unconditional
          coercion, no predicate gate, no trace emitter on this path --
          see `nix/optp_out_stable.py::finalize_ghc_argv`).
          MUST NOT have any same-log trace naming this exact target.
          A trace here is NOT an exemption or a bonus -- it means the
          predicate-gated (host) code path ran on what should be the
          unconditional (bootstrap) path, so it is a hard FAILURE, and
          this is the one respect in which this tool is DELIBERATELY
          stricter than a "trace absent is fine" reading of rule 1 alone
          would suggest.
  3. neither marker present -> a C-only executable (no Haskell home-
       package modules at all, e.g. `hp2ps`, `unlit`: hand-written C
       `main`, cabal only invokes GHC to drive the C compiler/linker).
       No `-o`/argv-shape predicate cares which compiler produced it, so
       neither obligation above applies; whether or not a trace happens
       to precede it is purely informational (see also rule 5 below,
       which is the far more common way a C-only executable shows up).
  4. BOTH markers present -> ambiguous provenance for this target. This
       must never happen given how GHC's `ghc-internal`/`base` package
       databases are unit-id-disjoint per compiler, so if it ever does,
       it is a FINDING (fail closed), not something to average away.
  5. Every trace with NO matching `Linking` line in the same log (GHC's
       own "Linking" progress message is gated on `NeedsRecompile`:
       `UpToDate` skips it -- `compiler/GHC/Driver/Messager.hs`; the
       trace predicate fires purely from argv shape and has no such
       gate) is itself classified by running `nm` on ITS `o=` target:
         - neither marker (C-only) -> `c_main_no_hpt`, informational.
           This is the normal case: `hp2ps` and `unlit` are C-only
           executables whose C objects were already up to date on the
           `cabal build` invocation that produced this log, so GHC's
           link step ran (argv shape matched, trace fired) but printed
           no "Linking" progress message.
         - either marker present (the target carries Haskell symbols)
           -> FAILURE: a Haskell-symbol-carrying executable that was
           supposedly linked (trace fired) but for which GHC never
           printed "Linking" is exactly the kind of silent gap this
           tool exists to catch, not wave through as "orphan".
  6. Total-count assertion (redundant-by-construction safety net, catches
       matcher bugs that individual per-row checks might not): the total
       number of validly-parsed trace lines across all logs must equal
       (# `Linking` lines classified 9.14) + (# orphan traces classified
       `c_main_no_hpt`). If it does not, that is itself a FINDING (fail
       closed) even when no individual row was flagged -- see
       `EXPECTED_C_MAIN_NO_HPT_COUNT` below for the one additional,
       recipe-specific sanity check layered on top of this.
  7. A `Linking` target missing from disk, or on which `nm` itself fails
       (nonzero exit, cannot exec, ...), is NEVER silently skipped: it is
       a FINDING (fail closed), reported by name.

Symbol classification is injectable (`classify_symbols` parameter of
`build_report`/`iter_and_evaluate`) precisely so the test suite can
exercise every branch above on synthetic log trees with no real binaries
on disk -- see test_harvest_proof.py.

USAGE:
    python3 harvest_proof.py <realized-output-path> [--json OUT.json]

Read-only: this tool never writes anywhere under the path it inspects,
and never builds or runs the executables it inspects -- `nm` reads a
binary's symbol table without executing it.
"""
from __future__ import annotations

import argparse
import datetime
import json
import re
import subprocess
import sys
from dataclasses import dataclass, field
from pathlib import Path
from typing import Callable, Optional

# Mirrors nix/optp_out_stable.py::HOST_LINK_SERIAL_JOBS_TRACE_PREFIX and
# ::BOOTSTRAP_SERIAL_JOBS. This tool deliberately does NOT import
# nix/optp_out_stable.py (a read-only harvest tool has no business
# importing a module whose only contract is argv transformation). These
# two literals are copied, not derived; if the emitted format ever
# changes, this parser must be updated in lockstep by re-reading that
# source.
TRACE_PREFIX = "OptPHostLinkSerialJobsTrace v1"
COERCED_JOBS = "-j1"

# [ 1 of 10] Linking /abs/or/rel/path   (GHC compiler/GHC/Driver/Messager.hs
# showModuleIndex <> "Linking" <> showModMsg; always exactly this shape).
LINKING_RE = re.compile(r"^\[\s*\d+\s+of\s+\d+\]\s+Linking\s+(?P<target>\S.*?)\s*$")

TRACE_RE = re.compile(
    r"^OptPHostLinkSerialJobsTrace v1"
    r" o=(?P<o>\S+)"
    r" jobs_before=(?P<jobs_before>\S+)"
    r" jobs_after=(?P<jobs_after>\S+)\s*$"
)

# Wired-in unit-id symbol-family markers read from `nm` output. See the
# module docstring's CLASSIFICATION RULES section for the verified
# separation and the reasoning for why these are unambiguous per
# compiler. Matched as a plain substring against each `nm` output line
# (equivalent to `nm <path> | grep -c <marker>`), counting LINES that
# contain the marker (not raw occurrences), matching how the four real
# binaries above were hand-verified while writing this tool.
MARKER_GHC_9_14 = "ghczminternal_"
MARKER_GHC_9_8_4 = "_base_GHC"

CLASS_9_14 = "HASKELL_9_14"
CLASS_9_8_4 = "HASKELL_9_8_4"
CLASS_C_ONLY = "C_ONLY"
CLASS_AMBIGUOUS = "AMBIGUOUS_BOTH_MARKERS"
CLASS_MISSING = "MISSING_TARGET"
CLASS_NM_FAILED = "NM_FAILED"

# This recipe's host farm has exactly two known C-only Cabal executables
# with no Haskell home-package modules: hp2ps and unlit (both hand-
# written C `main`s that cabal only drives GHC to compile/link). This is
# a recipe-specific fact, not a general property of "C-only executables"
# -- it is intentionally NOT applied inside build_report() by default
# (None disables it; see CliIntegrationTests/RealFixture tests), only by
# the CLI entry point, which IS specific to this one recipe. A deviation
# is a structural surprise (a C-only executable appeared or disappeared
# from the host farm) worth a human look, not a silent pass-through.
EXPECTED_C_MAIN_NO_HPT_COUNT = 2


@dataclass
class SymbolClassification:
    """Result of classifying one binary's wired-in unit-id symbol
    family. `label` is one of the CLASS_* constants above.
    """

    label: str
    ghczminternal_count: int = 0
    base_ghc_count: int = 0
    detail: str = ""

    def has_haskell_symbols(self) -> bool:
        return self.label in (CLASS_9_14, CLASS_9_8_4, CLASS_AMBIGUOUS)


def default_classify_symbols(path: str) -> SymbolClassification:
    """Classify one linked executable by running `nm` on it and counting
    lines containing each marker. No build, deterministic, read-only:
    `nm` reads the symbol table without executing the binary. Never
    raises -- a missing file or a failing `nm` becomes a MISSING_TARGET
    / NM_FAILED classification, which build_report() treats as a
    fail-closed finding rather than silently skipping the row (rule 7).
    """
    p = Path(path)
    if not p.is_file():
        return SymbolClassification(CLASS_MISSING, detail=f"not a regular file (or does not exist): {p}")
    try:
        proc = subprocess.run(
            ["nm", str(p)], capture_output=True, text=True, check=False
        )
    except OSError as exc:
        return SymbolClassification(CLASS_NM_FAILED, detail=f"could not exec nm: {exc}")
    if proc.returncode != 0:
        stderr_tail = proc.stderr.strip()[:300]
        return SymbolClassification(
            CLASS_NM_FAILED, detail=f"nm exited {proc.returncode}: {stderr_tail}"
        )
    n914 = 0
    n984 = 0
    for line in proc.stdout.splitlines():
        if MARKER_GHC_9_14 in line:
            n914 += 1
        if MARKER_GHC_9_8_4 in line:
            n984 += 1
    if n914 > 0 and n984 == 0:
        label = CLASS_9_14
    elif n984 > 0 and n914 == 0:
        label = CLASS_9_8_4
    elif n914 > 0 and n984 > 0:
        label = CLASS_AMBIGUOUS
    else:
        label = CLASS_C_ONLY
    return SymbolClassification(label, n914, n984)


ClassifyFn = Callable[[str], SymbolClassification]


@dataclass
class LinkEntry:
    log: str
    lineno: int
    target: str
    stage: str
    flavour: str
    package: str


@dataclass
class TraceEntry:
    log: str
    lineno: int
    o: str
    jobs_before: str
    jobs_after: str
    stage: str
    flavour: str
    package: str


# Per-row statuses. BLOCKING rows are exactly the ones that make
# proof_holds False; everything else is informational.
STATUS_PROVEN = "PROVEN"
STATUS_UNMATCHED = "UNMATCHED"
STATUS_TRACE_WRONG_JOBS_AFTER = "TRACE_WRONG_JOBS_AFTER"
STATUS_OK_NO_TRACE = "OK_NO_TRACE"
STATUS_FORBIDDEN_TRACE = "FORBIDDEN_TRACE_ON_BOOTSTRAP_LINK"
STATUS_C_ONLY_NO_OBLIGATION = "C_ONLY_NO_OBLIGATION"
STATUS_AMBIGUOUS = "AMBIGUOUS_SYMBOLS"
STATUS_MISSING_TARGET = "MISSING_TARGET"
STATUS_NM_FAILED = "NM_FAILED"
STATUS_C_MAIN_NO_HPT = "c_main_no_hpt"
STATUS_HASKELL_ORPHAN = "HASKELL_ORPHAN_NO_LINKING"

BLOCKING_STATUSES = {
    STATUS_UNMATCHED,
    STATUS_TRACE_WRONG_JOBS_AFTER,
    STATUS_FORBIDDEN_TRACE,
    STATUS_AMBIGUOUS,
    STATUS_MISSING_TARGET,
    STATUS_NM_FAILED,
    STATUS_HASKELL_ORPHAN,
}


@dataclass
class LinkRow:
    link: LinkEntry
    classification: SymbolClassification
    status: str
    note: str
    trace: Optional[TraceEntry]


@dataclass
class OrphanRow:
    trace: TraceEntry
    classification: SymbolClassification
    status: str
    note: str


def classify_path(rel: Path) -> tuple[str, str, str]:
    """(stage, flavour, package) from a path relative to $out, e.g.
    stage2/logs/host/aarch64-apple-darwin/ghc-bin-9.14-ghc ->
    ("stage2", "host", "ghc-bin-9.14-ghc"). Purely descriptive metadata
    for reporting now (the proof obligation no longer depends on stage
    or flavour -- see module docstring). Degrades gracefully (never
    raises) for shapes a synthetic test tree might simplify.
    """
    parts = rel.parts
    stage = parts[0] if len(parts) > 0 else "unknown"
    flavour = parts[2] if len(parts) > 2 else "unknown"
    package = parts[-1] if parts else str(rel)
    return stage, flavour, package


def scan_log(out_root: Path, log_path: Path) -> tuple[list[LinkEntry], list[TraceEntry]]:
    rel = log_path.relative_to(out_root)
    stage, flavour, package = classify_path(rel)
    links: list[LinkEntry] = []
    traces: list[TraceEntry] = []
    text = log_path.read_text(encoding="utf-8", errors="replace")
    for i, raw_line in enumerate(text.splitlines(), start=1):
        line = raw_line.rstrip("\r")
        m = LINKING_RE.match(line)
        if m:
            links.append(
                LinkEntry(
                    log=str(rel),
                    lineno=i,
                    target=m.group("target"),
                    stage=stage,
                    flavour=flavour,
                    package=package,
                )
            )
            continue
        stripped = line.strip()
        if stripped.startswith(TRACE_PREFIX):
            tm = TRACE_RE.match(stripped)
            if tm:
                traces.append(
                    TraceEntry(
                        log=str(rel),
                        lineno=i,
                        o=tm.group("o"),
                        jobs_before=tm.group("jobs_before"),
                        jobs_after=tm.group("jobs_after"),
                        stage=stage,
                        flavour=flavour,
                        package=package,
                    )
                )
            else:
                # Starts with the prefix but doesn't parse: this must not
                # be silently dropped -- surface it as a malformed trace
                # so a human looks at it (fail closed).
                traces.append(
                    TraceEntry(
                        log=str(rel),
                        lineno=i,
                        o="<UNPARSEABLE:" + stripped + ">",
                        jobs_before="?",
                        jobs_after="?",
                        stage=stage,
                        flavour=flavour,
                        package=package,
                    )
                )
    return links, traces


def _find_nearest_preceding(
    traces: list[TraceEntry], used: list[bool], target: str, before_lineno: int
) -> Optional[int]:
    """Nearest strictly-earlier, same-target, not-yet-used trace. Exact
    string equality on target vs o= (see module docstring's
    CORRESPONDENCE RULE): no substring/prefix/basename matching.
    """
    best_idx: Optional[int] = None
    for idx, tr in enumerate(traces):
        if used[idx]:
            continue
        if tr.lineno >= before_lineno:
            continue
        if tr.o != target:
            continue
        if best_idx is None or tr.lineno > traces[best_idx].lineno:
            best_idx = idx
    return best_idx


def _find_anywhere(traces: list[TraceEntry], used: list[bool], target: str) -> Optional[int]:
    """Any not-yet-used trace naming this exact target, regardless of
    line order. Used only for the rule-2 (9.8.4/bootstrap) prohibition
    check: the violation is the trace's mere EXISTENCE for this target,
    not its position relative to the Linking line, so this deliberately
    does not restrict to "preceding" the way _find_nearest_preceding
    does -- restricting it would let a forbidden trace that happens to
    land after the Linking line slip through unnoticed, which would be
    a weakening, not the required strictness.
    """
    for idx, tr in enumerate(traces):
        if used[idx]:
            continue
        if tr.o == target:
            return idx
    return None


def evaluate_log(
    links: list[LinkEntry],
    traces: list[TraceEntry],
    classify: ClassifyFn,
    classify_cache: dict[str, SymbolClassification],
) -> tuple[list[LinkRow], list[OrphanRow]]:
    """Evaluate one log file's Linking lines and traces against the
    classification rules (module docstring, rules 1-5). `traces` may
    include malformed placeholder entries (o starting with
    "<UNPARSEABLE:") -- those never match anything by construction and
    are filtered out of the orphan pool by the caller.
    """

    def cls(path: str) -> SymbolClassification:
        c = classify_cache.get(path)
        if c is None:
            c = classify(path)
            classify_cache[path] = c
        return c

    used = [False] * len(traces)
    link_rows: list[LinkRow] = []

    for link in links:
        c = cls(link.target)

        if c.label == CLASS_MISSING:
            link_rows.append(
                LinkRow(link, c, STATUS_MISSING_TARGET, c.detail, None)
            )
            continue
        if c.label == CLASS_NM_FAILED:
            link_rows.append(LinkRow(link, c, STATUS_NM_FAILED, c.detail, None))
            continue

        if c.label == CLASS_AMBIGUOUS:
            idx = _find_nearest_preceding(traces, used, link.target, link.lineno)
            trace = None
            if idx is not None:
                used[idx] = True
                trace = traces[idx]
            link_rows.append(
                LinkRow(
                    link,
                    c,
                    STATUS_AMBIGUOUS,
                    (
                        f"both ghczminternal_ ({c.ghczminternal_count}) and "
                        f"_base_GHC ({c.base_ghc_count}) symbols present: "
                        "ambiguous linker provenance, fail closed"
                    ),
                    trace,
                )
            )
            continue

        if c.label == CLASS_C_ONLY:
            idx = _find_nearest_preceding(traces, used, link.target, link.lineno)
            trace = None
            if idx is not None:
                used[idx] = True
                trace = traces[idx]
            link_rows.append(
                LinkRow(
                    link,
                    c,
                    STATUS_C_ONLY_NO_OBLIGATION,
                    (
                        "C-only executable (neither ghczminternal_ nor "
                        "_base_GHC present): no proof obligation either way"
                        + (
                            "; a preceding matching trace happens to be present (informational)"
                            if trace is not None
                            else "; no trace present (informational)"
                        )
                    ),
                    trace,
                )
            )
            continue

        if c.label == CLASS_9_14:
            idx = _find_nearest_preceding(traces, used, link.target, link.lineno)
            if idx is None:
                link_rows.append(
                    LinkRow(
                        link,
                        c,
                        STATUS_UNMATCHED,
                        (
                            "linked by GHC 9.14 (ghczminternal_="
                            f"{c.ghczminternal_count}, _base_GHC=0) but no "
                            "preceding same-log trace names this exact "
                            "target: missing -> failure"
                        ),
                        None,
                    )
                )
                continue
            used[idx] = True
            trace = traces[idx]
            if trace.jobs_after != COERCED_JOBS:
                link_rows.append(
                    LinkRow(
                        link,
                        c,
                        STATUS_TRACE_WRONG_JOBS_AFTER,
                        (
                            "matching trace found but jobs_after="
                            f"{trace.jobs_after} (expected {COERCED_JOBS}): "
                            "the coercion did not actually reach -j1 for "
                            "this link pass"
                        ),
                        trace,
                    )
                )
            else:
                link_rows.append(
                    LinkRow(
                        link,
                        c,
                        STATUS_PROVEN,
                        "linked by GHC 9.14 with a matching preceding trace, jobs_after=-j1",
                        trace,
                    )
                )
            continue

        if c.label == CLASS_9_8_4:
            idx = _find_anywhere(traces, used, link.target)
            if idx is not None:
                used[idx] = True
                trace = traces[idx]
                link_rows.append(
                    LinkRow(
                        link,
                        c,
                        STATUS_FORBIDDEN_TRACE,
                        (
                            "linked by GHC 9.8.4 (_base_GHC="
                            f"{c.base_ghc_count}, ghczminternal_=0): C3 "
                            "coerces this branch unconditionally with no "
                            "predicate gate and no trace emitter on that "
                            "path, so this trace must not exist -- a "
                            "matching trace here is a hard failure, not an "
                            "exemption"
                        ),
                        trace,
                    )
                )
            else:
                link_rows.append(
                    LinkRow(
                        link,
                        c,
                        STATUS_OK_NO_TRACE,
                        "linked by GHC 9.8.4: unconditional bootstrap coercion, correctly carries no trace",
                        None,
                    )
                )
            continue

        raise AssertionError(f"unreachable classification label: {c.label!r}")

    orphan_rows: list[OrphanRow] = []
    for idx, tr in enumerate(traces):
        if used[idx]:
            continue
        if tr.o.startswith("<UNPARSEABLE:"):
            continue  # malformed traces are reported separately, not as orphans
        c = cls(tr.o)
        if c.label == CLASS_MISSING:
            orphan_rows.append(OrphanRow(tr, c, STATUS_MISSING_TARGET, c.detail))
        elif c.label == CLASS_NM_FAILED:
            orphan_rows.append(OrphanRow(tr, c, STATUS_NM_FAILED, c.detail))
        elif c.has_haskell_symbols():
            orphan_rows.append(
                OrphanRow(
                    tr,
                    c,
                    STATUS_HASKELL_ORPHAN,
                    (
                        "trace names a target carrying Haskell symbols "
                        f"(ghczminternal_={c.ghczminternal_count}, "
                        f"_base_GHC={c.base_ghc_count}) but no 'Linking' "
                        "line for this exact target appears anywhere in "
                        "this log: failure, not an informational orphan"
                    ),
                )
            )
        else:
            orphan_rows.append(
                OrphanRow(
                    tr,
                    c,
                    STATUS_C_MAIN_NO_HPT,
                    (
                        "trace names a C-only target (no ghczminternal_/"
                        "_base_GHC) with no 'Linking' line in this log: "
                        "recompilation avoidance skipped GHC's own "
                        "progress message; informational, not a failure"
                    ),
                )
            )
    return link_rows, orphan_rows


def iter_log_files(out_root: Path) -> list[Path]:
    files: list[Path] = []
    for stage_dir in sorted(p for p in out_root.glob("stage*") if p.is_dir()):
        logs_dir = stage_dir / "logs"
        if not logs_dir.is_dir():
            continue
        for f in sorted(logs_dir.rglob("*")):
            if f.is_file():
                files.append(f)
    return files


def build_report(
    out_root: Path,
    classify_symbols: ClassifyFn = default_classify_symbols,
    expected_c_main_no_hpt_count: Optional[int] = None,
) -> dict:
    """Build the full proof report for one realized $out tree.

    `classify_symbols` is injectable so tests can exercise every branch
    of the classification rules on synthetic log trees with no real
    binaries on disk (see test_harvest_proof.py). `default_classify_symbols`
    (the production default) runs `nm` on each target.

    `expected_c_main_no_hpt_count` is None by default (no check) so this
    function stays generic over arbitrary synthetic trees; the CLI entry
    point below passes the recipe-specific value 2 (see
    EXPECTED_C_MAIN_NO_HPT_COUNT), because THIS one recipe's host farm is
    known to have exactly two C-only Cabal executables (hp2ps, unlit).
    """
    out_root = out_root.resolve()
    classify_cache: dict[str, SymbolClassification] = {}

    all_link_rows: list[LinkRow] = []
    all_orphan_rows: list[OrphanRow] = []
    malformed_traces: list[TraceEntry] = []
    logs_with_evidence: set[str] = set()

    for log_file in iter_log_files(out_root):
        links, traces = scan_log(out_root, log_file)
        malformed_traces.extend(t for t in traces if t.o.startswith("<UNPARSEABLE:"))
        if not links and not traces:
            continue
        logs_with_evidence.add(str(log_file.relative_to(out_root)))
        link_rows, orphan_rows = evaluate_log(links, traces, classify_symbols, classify_cache)
        all_link_rows.extend(link_rows)
        all_orphan_rows.extend(orphan_rows)

    n_914 = sum(1 for r in all_link_rows if r.classification.label == CLASS_9_14)
    n_914_proven = sum(1 for r in all_link_rows if r.status == STATUS_PROVEN)
    n_984 = sum(1 for r in all_link_rows if r.classification.label == CLASS_9_8_4)
    n_984_forbidden = sum(1 for r in all_link_rows if r.status == STATUS_FORBIDDEN_TRACE)
    n_c_only_linking = sum(1 for r in all_link_rows if r.classification.label == CLASS_C_ONLY)
    n_ambiguous = sum(1 for r in all_link_rows if r.classification.label == CLASS_AMBIGUOUS)
    n_link_missing_or_nm_failed = sum(
        1 for r in all_link_rows if r.status in (STATUS_MISSING_TARGET, STATUS_NM_FAILED)
    )

    n_c_main_no_hpt = sum(1 for r in all_orphan_rows if r.status == STATUS_C_MAIN_NO_HPT)
    n_haskell_orphan = sum(1 for r in all_orphan_rows if r.status == STATUS_HASKELL_ORPHAN)
    n_orphan_missing_or_nm_failed = sum(
        1 for r in all_orphan_rows if r.status in (STATUS_MISSING_TARGET, STATUS_NM_FAILED)
    )

    # Rule 6: total-count assertion. trace_valid_total is every trace
    # line that parsed (excludes malformed placeholders): each one ends
    # up consumed by exactly one Linking row (914-proven/wrong-jobs-after,
    # 984-forbidden, C_ONLY/AMBIGUOUS-informational) or left as an orphan
    # (c_main_no_hpt/HASKELL_ORPHAN/missing/nm_failed). In the clean case
    # (every 914 Linking line matched, no forbidden 984 trace, no stray
    # C_ONLY/AMBIGUOUS match) this reduces to n_914 + n_c_main_no_hpt.
    trace_valid_total = sum(1 for r in all_link_rows if r.trace is not None) + len(all_orphan_rows)
    totals_expected = n_914 + n_c_main_no_hpt
    totals_ok = trace_valid_total == totals_expected

    c_main_no_hpt_count_ok = (
        expected_c_main_no_hpt_count is None or n_c_main_no_hpt == expected_c_main_no_hpt_count
    )

    blocking_link_rows = [r for r in all_link_rows if r.status in BLOCKING_STATUSES]
    blocking_orphan_rows = [r for r in all_orphan_rows if r.status in BLOCKING_STATUSES]

    findings: list[str] = []
    if not totals_ok:
        findings.append(
            "totals assertion violated: "
            f"{trace_valid_total} valid trace line(s) but expected "
            f"{totals_expected} (= {n_914} linked-by-9.14 + {n_c_main_no_hpt} c_main_no_hpt)"
        )
    if not c_main_no_hpt_count_ok:
        findings.append(
            f"c_main_no_hpt count is {n_c_main_no_hpt}, expected exactly "
            f"{expected_c_main_no_hpt_count} for this recipe's known host-farm "
            "C-only executables (hp2ps, unlit): structural surprise, fail closed"
        )
    if malformed_traces:
        findings.append(
            f"{len(malformed_traces)} MALFORMED trace line(s) starting with the "
            "prefix but not parsing -- treated as a proof-blocking anomaly"
        )

    proof_holds = (
        n_914 > 0
        and not blocking_link_rows
        and not blocking_orphan_rows
        and not findings
    )

    def link_row_json(r: LinkRow) -> dict:
        row = {
            "log": r.link.log,
            "stage": r.link.stage,
            "flavour": r.link.flavour,
            "package": r.link.package,
            "lineno": r.link.lineno,
            "target": r.link.target,
            "classification": r.classification.label,
            "ghczminternal_count": r.classification.ghczminternal_count,
            "base_ghc_count": r.classification.base_ghc_count,
            "status": r.status,
            "note": r.note,
        }
        if r.trace is not None:
            row["trace"] = {
                "lineno": r.trace.lineno,
                "o": r.trace.o,
                "jobs_before": r.trace.jobs_before,
                "jobs_after": r.trace.jobs_after,
            }
        else:
            row["trace"] = None
        return row

    def orphan_row_json(r: OrphanRow) -> dict:
        return {
            "log": r.trace.log,
            "stage": r.trace.stage,
            "flavour": r.trace.flavour,
            "package": r.trace.package,
            "lineno": r.trace.lineno,
            "o": r.trace.o,
            "jobs_before": r.trace.jobs_before,
            "jobs_after": r.trace.jobs_after,
            "classification": r.classification.label,
            "ghczminternal_count": r.classification.ghczminternal_count,
            "base_ghc_count": r.classification.base_ghc_count,
            "status": r.status,
            "note": r.note,
        }

    def malformed_row_json(t: TraceEntry) -> dict:
        return {
            "log": t.log,
            "stage": t.stage,
            "flavour": t.flavour,
            "package": t.package,
            "lineno": t.lineno,
            "raw": t.o,
        }

    executables = [link_row_json(r) for r in all_link_rows]
    blocking_executables = [link_row_json(r) for r in blocking_link_rows]
    orphan_traces = [orphan_row_json(r) for r in all_orphan_rows]
    blocking_orphan_traces = [orphan_row_json(r) for r in blocking_orphan_rows]
    malformed_rows = [malformed_row_json(t) for t in malformed_traces]

    summary_bits = [
        f"{len(all_link_rows)} Linking line(s) across {len(logs_with_evidence)} log(s) with evidence",
        f"{n_914} linked-by-9.14 ({n_914_proven} proven)",
        f"{n_984} linked-by-9.8.4 ({n_984_forbidden} carrying a forbidden trace)",
        f"{n_c_only_linking} C-only Linking line(s), {n_ambiguous} ambiguous (both markers)",
        f"{n_link_missing_or_nm_failed} Linking target(s) missing or nm-failed",
        f"{len(all_orphan_rows)} orphan trace(s): {n_c_main_no_hpt} c_main_no_hpt, "
        f"{n_haskell_orphan} on Haskell-symbol targets (failure), "
        f"{n_orphan_missing_or_nm_failed} missing/nm-failed",
        f"totals assertion {'holds' if totals_ok else 'VIOLATED'} "
        f"({trace_valid_total} traces vs {totals_expected} expected)",
    ]
    if findings:
        summary_bits.append("findings: " + "; ".join(findings))
    summary = "; ".join(summary_bits) + f". proof_holds={proof_holds}."

    return {
        "schema_version": 2,
        "tool": "agent-scratch/2026-09-02-harvest-proof/harvest_proof.py",
        "invariant": "INV-TEST-002",
        "target_out": str(out_root),
        "generated_at": datetime.datetime.now(datetime.timezone.utc)
        .isoformat(timespec="seconds"),
        "proof_holds": proof_holds,
        "summary": summary,
        "counts": {
            "linking_total": len(all_link_rows),
            "linked_by_9_14": n_914,
            "linked_by_9_14_proven": n_914_proven,
            "linked_by_9_14_unproven": n_914 - n_914_proven,
            "linked_by_9_8_4": n_984,
            "linked_by_9_8_4_forbidden_trace": n_984_forbidden,
            "c_only_linking_lines": n_c_only_linking,
            "ambiguous_linking_lines": n_ambiguous,
            "linking_target_missing_or_nm_failed": n_link_missing_or_nm_failed,
            "trace_valid_total": trace_valid_total,
            "orphan_traces_total": len(all_orphan_rows),
            "orphan_c_main_no_hpt": n_c_main_no_hpt,
            "orphan_haskell_no_linking": n_haskell_orphan,
            "orphan_missing_or_nm_failed": n_orphan_missing_or_nm_failed,
            "malformed_traces": len(malformed_traces),
            "totals_assertion_holds": totals_ok,
            "totals_assertion_expected": totals_expected,
        },
        "executables": executables,
        "blocking_executables": blocking_executables,
        "orphan_traces": orphan_traces,
        "blocking_orphan_traces": blocking_orphan_traces,
        "malformed_traces": malformed_rows,
        "findings": findings,
        "expected_c_main_no_hpt_count": expected_c_main_no_hpt_count,
        "classification_rules": {
            "HASKELL_9_14": "ghczminternal_>0, _base_GHC==0 -> linked by GHC 9.14; trace required",
            "HASKELL_9_8_4": "_base_GHC>0, ghczminternal_==0 -> linked by GHC 9.8.4; trace forbidden",
            "C_ONLY": "neither marker -> no Haskell home-package modules; no obligation either way",
            "AMBIGUOUS_BOTH_MARKERS": "both markers present -> ambiguous provenance; finding, fail closed",
        },
    }


def main(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("out_path", help="Realized $out path to inspect (read-only)")
    parser.add_argument(
        "--json", dest="json_out", default=None, help="Write PROOF.json here (default: stdout only)"
    )
    args = parser.parse_args(argv)

    out_root = Path(args.out_path)
    if not out_root.is_dir():
        print(f"error: not a directory: {out_root}", file=sys.stderr)
        return 2

    report = build_report(
        out_root, expected_c_main_no_hpt_count=EXPECTED_C_MAIN_NO_HPT_COUNT
    )
    text = json.dumps(report, indent=2, sort_keys=False)
    if args.json_out:
        Path(args.json_out).write_text(text + "\n", encoding="utf-8")
    print(text)
    return 0 if report["proof_holds"] else 1


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
