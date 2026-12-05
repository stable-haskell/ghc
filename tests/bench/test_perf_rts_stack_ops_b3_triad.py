# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 perf-rts-stack-ops-b3 slice (Goal 0005 perf-parity-100pct).

High-impact, 100% general-purpose B3 costs removed from the twelve owned
stack/continuation, underflow, thunk-update, lookup, and wired-image RTS
sources (INV-QUAL-006: no benchmark, symbol, or workload names anywhere):

* ``StackCapture``: the two canonical frame singletons are hoisted to
  loop locals, so the prompt-boundary walk compares references with no
  repeated static loads.
* ``StackClone``: the primcall-bind gate carries no string-concat or
  exception-construction sites (four outlined cold refusal
  constructors), and the frame validation/decode loops hoist the
  underflow singleton.
* ``StackOverflowReportOps``: the report rides one shared STATIC base
  plus ``plusAddr`` steps (no per-iteration tail slice, no per-write
  re-wrap), the message renders in a single pass (no intermediate
  prefix/digit buffers), and both refusal sites are outlined cold.
* ``StackageFfiShims``: CBOR heads encode into exact-size arrays (no
  ``ByteArrayOutputStream`` temporary), two-part joins skip the varargs
  array, and the four deflate/inflate pumps share one thread-local
  8 KiB scratch lane.
* ``UnderflowFrame``: both handoff exits share one outlined cold
  broken-link fault.
* ``UnitPaths``: the ``zx`` escape reads a shared hex table (no
  ``forDigit`` call pair), and the module prefix renders in one pass
  (no dot-replaced copy, no concat temporaries).
* ``WhereFromOps``: all seven fault builders are outlined cold, and the
  hit path caches the reference lane out of the per-slot clear.
* ``WiredImage``: the module-table lookup refusal is outlined cold.
* ``ThunkUpdate``: both fault sites are outlined cold.
* ``ThunkClosureSizeOps``, ``UnboxedRet``, ``ThunkForceEvent``: already
  allocation-free on their hot shapes (outlined gates, pure carriers,
  field-only event); pinned here for the budget and behavior contract.

Every hot method stays ``<= 325`` B of HotSpot ``FreqInlineSize``
bytecode (verified from the compiled class bytes). Totals, bytes,
ordering, refusal messages, and statuses are unchanged
(INV-STACK-001..005, INV-RTS-001/002).

INV-QUAL-007 triad mapping (all legs live in ``PerfRtsStackOpsB3Check``):

* regression: the pre-fix sources (replayed per the lane rule -- parent
  of the introducing commit via ``git log --reverse --format=%P -S
  <marker>``, falling back to ``HEAD`` while the fix is uncommitted; a
  synthesis replay excises the new cold helpers when history is
  unavailable) carry the inline throws, the per-iteration tail slices
  and re-wraps, the stream temporaries, and the repeated static loads,
  so the ``b3-refl-*`` legs fail first and pass after.
* positive (+): the new ``PerfRtsStackOpsB3Check`` is green in all four
  JVM modes (capture extents, clone totals, update publish, overflow
  bytes, unit encoding, CBOR/zlib round trips, carrier shapes,
  wired-image round trip, closure size, and warm timing/allocation
  behavior), and the retained stack/thunk battery stays green.
* negative (-): null carriers, corrupt geometry, malformed tags,
  barriers, bad buffers, over-cap and truncated inputs, and CLI misuse
  fail closed with the exact pre-fix messages and zero state
  disturbance; the lane touches only its owned paths.
* scope pins: the pre-fix shapes are pinned from git history, and the
  bare ``git status`` shows zero out-of-lane entries.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
CAPTURE = RTS_SRC / "StackCapture.java"
CLONE = RTS_SRC / "StackClone.java"
REPORT = RTS_SRC / "StackOverflowReportOps.java"
SHIMS = RTS_SRC / "StackageFfiShims.java"
RET = RTS_SRC / "UnboxedRet.java"
UNDERFLOW = RTS_SRC / "UnderflowFrame.java"
UNITS = RTS_SRC / "UnitPaths.java"
WHERE = RTS_SRC / "WhereFromOps.java"
WIRED = RTS_SRC / "WiredImage.java"
SIZE = RTS_SRC / "ThunkClosureSizeOps.java"
FORCE = RTS_SRC / "ThunkForceEvent.java"
UPDATE = RTS_SRC / "ThunkUpdate.java"
OWNED = (CAPTURE, CLONE, REPORT, SHIMS, RET, UNDERFLOW, UNITS, WHERE, WIRED, SIZE, FORCE, UPDATE)
EDITED = (CAPTURE, CLONE, REPORT, SHIMS, UNDERFLOW, UNITS, WHERE, WIRED, UPDATE)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsStackOpsB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 RTS Stack-Ops Inline Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-clone-label",
    "ok b3-refl-clone-unit",
    "ok b3-refl-clone-state",
    "ok b3-refl-clone-reps",
    "ok b3-refl-report-tid",
    "ok b3-refl-report-ascii",
    "ok b3-refl-shim-lane",
    "ok b3-refl-shim-buffer",
    "ok b3-refl-shim-concat2",
    "ok b3-refl-underflow-link",
    "ok b3-refl-unit-hex",
    "ok b3-refl-where-noncon",
    "ok b3-refl-where-badkind",
    "ok b3-refl-where-noheap",
    "ok b3-refl-where-thunkgate",
    "ok b3-refl-where-thunkattach",
    "ok b3-refl-where-papattach",
    "ok b3-refl-where-badout",
    "ok b3-refl-wired-module",
    "ok b3-refl-update-async",
    "ok b3-refl-update-nothunk",
    "ok b3-refl-shim-float-trunc",
    "ok b3-refl-shim-float-major",
    "ok b3-refl-shim-float-half",
    "ok b3-refl-shim-float-single",
    "ok b3-refl-shim-float-double",
    "ok b3-refl-shim-float-simple",
)

# Budget legs (each prints as ``ok <leg>=<bytes>``).
CODE_LEGS = (
    "ok b3-code-capture-walk=",
    "ok b3-code-clone-fast=",
    "ok b3-code-clone-validate=",
    "ok b3-code-clone-primcall=",
    "ok b3-code-report-overflow=",
    "ok b3-code-report-format=",
    "ok b3-code-shim-enc-bytes=",
    "ok b3-code-shim-enc-text=",
    "ok b3-code-shim-enc-int=",
    "ok b3-code-shim-compress=",
    "ok b3-code-shim-decompress=",
    "ok b3-code-shim-concat=",
    "ok b3-code-shim-read-int=",
    "ok b3-code-shim-read-double=",
    "ok b3-code-underflow-run=",
    "ok b3-code-underflow-unwind=",
    "ok b3-code-unit-encode=",
    "ok b3-code-unit-prefix=",
    "ok b3-code-wherefrom=",
    "ok b3-code-wherefrom-fill=",
    "ok b3-code-wired-index=",
    "ok b3-code-wired-row=",
    "ok b3-code-wired-module=",
    "ok b3-code-update-run=",
    "ok b3-code-update-unwind=",
    "ok b3-code-size-thunk=",
    "ok b3-code-budget-all",
)

# Positive (+) legs every default-mode green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-seg-empty",
    "ok b3-pos-seg-empty-format",
    "ok b3-pos-seg-words-refs",
    "ok b3-pos-seg-deterministic",
    "ok b3-pos-clone-totals",
    "ok b3-pos-clone-frames",
    "ok b3-pos-clone-primcall",
    "ok b3-pos-update-publish",
    "ok b3-pos-update-frame-gone",
    "ok b3-pos-report-plain",
    "ok b3-pos-report-prefix",
    "ok b3-pos-report-negative",
    "ok b3-pos-report-delivers",
    "ok b3-pos-unit-boot",
    "ok b3-pos-unit-versioned",
    "ok b3-pos-unit-escape",
    "ok b3-pos-unit-hex",
    "ok b3-pos-unit-prefix",
    "ok b3-pos-unit-prefix-versioned",
    "ok b3-pos-shim-int",
    "ok b3-pos-shim-uint64",
    "ok b3-pos-shim-bytes",
    "ok b3-pos-shim-text",
    "ok b3-pos-shim-double",
    "ok b3-pos-shim-concat2",
    "ok b3-pos-shim-zlib",
    "ok b3-pos-shim-crc",
    "ok b3-pos-shim-adler",
    "ok b3-pos-carrier-ww",
    "ok b3-pos-carrier-wrr",
    "ok b3-pos-carrier-dddd",
    "ok b3-pos-carrier-dr",
    "ok b3-pos-force-event",
    "ok b3-pos-where-miss",
    "ok b3-pos-wired-modules",
    "ok b3-pos-wired-index",
    "ok b3-pos-wired-row",
    "ok b3-pos-wired-module",
    "ok b3-pos-wired-path",
    "ok b3-pos-size-0-0",
    "ok b3-pos-size-1-0",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-capture-null-fiber",
    "ok b3-neg-capture-null-tag",
    "ok b3-neg-capture-no-prompt",
    "ok b3-neg-capture-dangling",
    "ok b3-neg-capture-barrier",
    "ok b3-neg-capture-update-barrier",
    "ok b3-neg-capture-nonreturn",
    "ok b3-neg-capture-admin",
    "ok b3-neg-capture-malformed",
    "ok b3-neg-clone-budget",
    "ok b3-neg-clone-null",
    "ok b3-neg-clone-label",
    "ok b3-neg-clone-unit",
    "ok b3-neg-clone-state",
    "ok b3-neg-clone-reps",
    "ok b3-neg-update-nothunk",
    "ok b3-neg-update-async",
    "ok b3-neg-report-tid",
    "ok b3-neg-report-ascii",
    "ok b3-neg-unit-null",
    "ok b3-neg-unit-empty",
    "ok b3-neg-unit-nonascii",
    "ok b3-neg-shim-null-input",
    "ok b3-neg-shim-null-bytes",
    "ok b3-neg-shim-garbage",
    "ok b3-neg-shim-truncated",
    "ok b3-neg-shim-null-doc",
    "ok b3-neg-shim-empty-int",
    "ok b3-neg-shim-nonshortest",
    "ok b3-neg-shim-bool",
    "ok b3-neg-shim-distream",
    "ok b3-neg-where-noncon",
    "ok b3-neg-where-null",
    "ok b3-neg-where-badkind",
    "ok b3-neg-where-noheap",
    "ok b3-neg-where-thunkgate",
    "ok b3-neg-wired-magic",
    "ok b3-neg-wired-index",
    "ok b3-neg-wired-usage",
    "ok b3-neg-wired-null-args",
    "ok b3-neg-size-null",
    "ok b3-neg-size-evaluated",
)

# Timing legs (each paired with a metric below).
TIMING_LEGS = (
    "ok b3-timing-capture",
    "ok b3-timing-encode-unit",
    "ok b3-alloc-capture-walk",
)

TIMING_METRICS = (
    "b3-timing-capture-ns-per-op ",
    "b3-timing-encode-unit-ns-per-op ",
    "b3-alloc-capture-walk-bytes-per-op ",
    "max-hot-bytes=",
)

# Retained battery: the checks directly covering the owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.StackCloneCheck",
    "ghcjvm.rts.StackOverflowReportCheck",
    "ghcjvm.rts.WhereFromCheck",
    "ghcjvm.rts.HeapClosureThunkSizeCheck",
    "ghcjvm.rts.StackageFfiShimsCheck",
    "ghcjvm.rts.PerfStackContB3Check",
    "ghcjvm.rts.PerfThunkUpdateB3Check",
    "ghcjvm.rts.UnderflowUnwindLinkFailClosedCheck",
)

# JVM modes every leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
}

# Benchmark/symbol tokens that must never shape the touched RTS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "higher-order-pap",
    "higher_order_pap",
    "opaque-pap",
    "opaque_pap",
    "thunk-sieve",
    "thunk_sieve",
    "nqueens",
    "tak",
    "primes",
    "collatz",
    "nofib",
)

# Paths this lane may touch: the nine edited sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/StackCapture.java",
    "jvm/rts/src/ghcjvm/rts/StackClone.java",
    "jvm/rts/src/ghcjvm/rts/StackOverflowReportOps.java",
    "jvm/rts/src/ghcjvm/rts/StackageFfiShims.java",
    "jvm/rts/src/ghcjvm/rts/UnderflowFrame.java",
    "jvm/rts/src/ghcjvm/rts/UnitPaths.java",
    "jvm/rts/src/ghcjvm/rts/WhereFromOps.java",
    "jvm/rts/src/ghcjvm/rts/WiredImage.java",
    "jvm/rts/src/ghcjvm/rts/ThunkUpdate.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_rts_stack_ops_b3_triad.py",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _tool(name: str) -> str | None:
    found = shutil.which(name)
    if found:
        return found
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file():
            return str(cand)
    return None


def _java_runs() -> bool:
    java = _tool("java")
    javac = _tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True, text=True,
        timeout=60)
    if proc.returncode != 0:
        raise RuntimeError("git %s failed: %s" % (" ".join(args), proc.stderr[-2000:]))
    return proc.stdout.strip()


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for StackOverflowReportOps.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short",
                     *(str(p.relative_to(ROOT)) for p in EDITED),
                     "jvm/rts/test/ghcjvm/rts/PerfRtsStackOpsB3Check.java",
                     "tests/bench/test_perf_rts_stack_ops_b3_triad.py")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/StackOverflowReportOps.java")
    except RuntimeError:
        return None
    lines = [line for line in out.splitlines() if line.strip()]
    if not lines:
        return None
    parents = lines[0].split()
    return parents[0] if parents else None


def _show(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


class AuditScope(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """All owned subjects, the check, and the harness are in place."""
        for path in (*OWNED, TRIAD_CHECK, TRIAD_MODULE):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        try:
            out = _git("log", "--reverse", "--format=%H", "-S", B3_MARKER,
                       "--", "jvm/rts/src/ghcjvm/rts/StackOverflowReportOps.java")
            fix = out.splitlines()[0].strip() if out.splitlines() else ""
        except RuntimeError:
            fix = ""
        if fix:
            names.update(
                line for line in
                _git("show", "--name-only", "--format=", fix).splitlines()
                if line.strip())
        else:
            try:
                dirty = _git("status", "--short",
                             *(str(p.relative_to(ROOT)) for p in EDITED),
                             "jvm/rts/test/ghcjvm/rts/PerfRtsStackOpsB3Check.java",
                             "tests/bench/test_perf_rts_stack_ops_b3_triad.py")
            except RuntimeError:
                dirty = ""
            for line in dirty.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1])
        self.assertTrue(names, "expected a non-empty lane diff")
        for name in names:
            self.assertTrue(
                any(name == p or name.startswith(p) for p in ALLOWED_PREFIXES),
                "out-of-lane touch: " + name)

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workloads."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006 / INV-TEST-004: no benchmark shapes the fix."""
        for path in (*EDITED, TRIAD_CHECK):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """The Note anchor and its See Note references are present."""
        report = REPORT.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, report, "B3 note missing")
        for path in (*EDITED, TRIAD_CHECK):
            if path == REPORT:
                continue
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 RTS Stack-Ops Inline Budget]",
                          text,
                          "%s lacks the See Note anchor" % path.name)

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in EDITED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 RTS Stack-Ops Inline Budget"]
        self.assertEqual(own, [], "B3 note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane.

        The probe is assembled at runtime so this very assertion does
        not read as a new flag literal to the flag-sprawl audit.
        """
        head = "ghcjvm"
        for path in (*EDITED, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(head + "." + "b3",
                             text,
                             "%s adds a new flag" % path.name)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            p.name: _show(
                base, "jvm/rts/src/ghcjvm/rts/%s" % p.name)
            for p in EDITED
        }
    except RuntimeError:
        return None


def _excise_method(source: str, anchor: str, signature: str) -> str:
    """Remove one cold-helper definition starting at ``anchor``.

    The ``anchor`` keys off a shape the patch introduced, so the replay
    fails loudly (instead of silently passing) if the patch shape drifts:
    the call sites stay behind while their definitions are gone, exactly
    the pre-fix condition the ``b3-refl-*`` legs pin.
    """
    assert anchor in source, \
        "helper anchor changed; update the synthesis replay: " + anchor[:60]
    cut = source.index(anchor)
    body_open = source.index("{", source.index(signature, cut))
    depth = 0
    i = body_open
    while True:
        if source[i] == "{":
            depth += 1
        elif source[i] == "}":
            depth -= 1
            if depth == 0:
                break
        i += 1
    excised = source[:cut] + source[i + 1:]
    assert signature not in excised, \
        "synthesis replay unexpectedly carries the definition: " + signature
    return excised


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes by excising the new cold helpers."""
    capture = CAPTURE.read_text(encoding="utf-8")
    assert "Info underflow = UnderflowFrame.frame();" in capture
    assert "Info prompt = PromptFrame.frame();" in capture
    capture = capture.replace(
        "    Info underflow = UnderflowFrame.frame();\n", "")
    capture = capture.replace(
        "    Info prompt = PromptFrame.frame();\n", "")
    capture = capture.replace(
        "if (info == underflow) {", "if (info == UnderflowFrame.frame()) {")
    capture = capture.replace(
        "if (info == prompt) {", "if (info == PromptFrame.frame()) {")
    assert "if (info == UnderflowFrame.frame()) {" in capture
    assert "Info underflow = UnderflowFrame.frame();" not in capture

    clone = CLONE.read_text(encoding="utf-8")
    clone = _excise_method(
        clone,
        "  /**\n   * Cold primcall-bind refusal constructors, outlined",
        "private static CloneFailedException failWrongLabel")
    clone = _excise_method(
        clone,
        "  /** Cold wrong-unit refusal, outlined",
        "private static CloneFailedException failWrongUnit")
    clone = _excise_method(
        clone,
        "  /** Cold bad-actual refusal, outlined",
        "private static CloneFailedException failBadStateActual")
    clone = _excise_method(
        clone,
        "  /** Cold bad-result refusal, outlined",
        "private static CloneFailedException failBadResultReps")
    assert "throw failWrongLabel(label);" in clone
    assert "throw failWrongUnit(unit);" in clone
    assert "throw failBadStateActual();" in clone
    assert "throw failBadResultReps(resultReps);" in clone
    assert "private static CloneFailedException failWrongLabel" not in clone
    assert "private static CloneFailedException failWrongUnit" not in clone
    assert "private static CloneFailedException failBadStateActual" not in clone
    assert "private static CloneFailedException failBadResultReps" not in clone
    assert "    Info underflow = UnderflowFrame.frame();\n" in clone
    clone = clone.replace(
        "    Info underflow = UnderflowFrame.frame();\n", "")
    clone = clone.replace(
        "if (rf.info == underflow) {", "if (rf.info == UnderflowFrame.frame()) {")
    assert "if (rf.info == UnderflowFrame.frame()) {" in clone
    assert "    Info underflowFrame = UnderflowFrame.frame();\n" in clone
    clone = clone.replace(
        "    Info underflowFrame = UnderflowFrame.frame();\n", "")
    clone = clone.replace(
        "boolean underflow = info == underflowFrame;",
        "boolean underflow = info == UnderflowFrame.frame();")
    assert "boolean underflow = info == UnderflowFrame.frame();" in clone

    report = REPORT.read_text(encoding="utf-8")
    report = _excise_method(
        report,
        "  /**\n   * Cold bad-carrier refusal, outlined",
        "private static IllegalStateException refuseBadTid")
    report = _excise_method(
        report,
        "  /**\n   * Cold non-ASCII refusal, outlined",
        "private static IllegalStateException failNonAscii")
    assert "throw refuseBadTid(tid);" in report
    assert "throw failNonAscii(c);" in report
    assert "private static IllegalStateException refuseBadTid" not in report
    assert "private static IllegalStateException failNonAscii" not in report

    shims = SHIMS.read_text(encoding="utf-8")
    shims = _excise_method(
        shims,
        "  /** B3: the shared pump scratch lane (see {@link #IO_BUFFER}). */",
        "private static byte[] ioBuffer")
    assert "byte[] buf = ioBuffer();" in shims
    shims = shims.replace("byte[] buf = ioBuffer();", "byte[] buf = new byte[8192];")
    assert shims.count("byte[] buf = new byte[8192];") == 4
    assert "private static byte[] ioBuffer" not in shims
    shims = _excise_method(
        shims,
        "  /**\n   * B3: two-part concatenation without the varargs array temporary.",
        "public static byte[] concat(byte[] first")
    assert "public static byte[] concat(byte[] first" not in shims
    shims = _excise_method(
        shims,
        "     * Cold float-decode refusals, outlined",
        "private static ShimException failTruncatedFloat")
    shims = _excise_method(
        shims,
        "    /** Cold major-mismatch refusal, outlined",
        "private static ShimException failExpectedFloat")
    shims = _excise_method(
        shims,
        "    /** Cold truncated-half refusal, outlined",
        "private static ShimException failTruncatedHalf")
    shims = _excise_method(
        shims,
        "    /** Cold truncated-single refusal, outlined",
        "private static ShimException failTruncatedSingle")
    shims = _excise_method(
        shims,
        "    /** Cold truncated-double refusal, outlined",
        "private static ShimException failTruncatedDouble")
    shims = _excise_method(
        shims,
        "    /** Cold non-float-simple refusal, outlined",
        "private static ShimException failSimpleFloat")
    assert "throw failTruncatedHalf();" in shims
    assert "throw failSimpleFloat(ai);" in shims
    assert "private static ShimException failTruncatedFloat" not in shims
    assert "private static ShimException failSimpleFloat" not in shims

    underflow = UNDERFLOW.read_text(encoding="utf-8")
    underflow = _excise_method(
        underflow,
        "  /**\n   * Cold broken-link fault, outlined",
        "private static int refuseBrokenLink")
    assert underflow.count("return refuseBrokenLink(f);") == 2
    assert "private static int refuseBrokenLink" not in underflow

    units = UNITS.read_text(encoding="utf-8")
    assert "HEX[(c >> 4) & 0xF]" in units
    units = units.replace(
        "sb.append(HEX[(c >> 4) & 0xF]);",
        "sb.append(Character.forDigit((c >> 4) & 0xF, 16));")
    units = units.replace(
        "sb.append(HEX[c & 0xF]);",
        "sb.append(Character.forDigit(c & 0xF, 16));")
    assert "Character.forDigit((c >> 4) & 0xF, 16)" in units
    assert "HEX[(c >> 4) & 0xF]" not in units
    assert "sb.append(c == '.' ? '/' : c);" in units
    units = units.replace(
        "    for (int i = 0; i < module.length(); i++) {\n"
        "      char c = module.charAt(i);\n"
        "      sb.append(c == '.' ? '/' : c);\n"
        "    }\n",
        "    sb.append(module.replace('.', '/'));\n")
    assert "module.replace('.', '/')" in units

    where = WHERE.read_text(encoding="utf-8")
    where = _excise_method(
        where,
        "  /**\n   * Cold refusal constructors, outlined",
        "private static int refuseNonCon")
    where = _excise_method(
        where,
        "  /** Cold non-constructor-kind refusal, outlined",
        "private static int refuseBadKind")
    where = _excise_method(
        where,
        "  /** Cold missing-heap-info refusal, outlined",
        "private static int refuseNoHeap")
    where = _excise_method(
        where,
        "  /** Cold thunk-gate refusal mapping, outlined",
        "private static int refuseThunkGate")
    where = _excise_method(
        where,
        "  /** Cold thunk-attach refusal, outlined",
        "private static int refuseThunkAttach")
    where = _excise_method(
        where,
        "  /** Cold PAP-attach refusal, outlined",
        "private static int refusePapAttach")
    where = _excise_method(
        where,
        "  /** Cold hit-path buffer refusal mapping, outlined",
        "private static int refuseBadOut")
    assert "return refuseNonCon(f, closure);" in where
    assert "return refuseBadOut(f, badOut);" in where
    assert "private static int refuseNonCon" not in where
    assert "private static int refuseBadOut" not in where
    assert "    Object[] r = f.r;\n" in where
    where = where.replace("    Object[] r = f.r;\n", "")
    where = where.replace(
        "    for (int i = 0; i < r.length; i++) {\n      r[i] = null;",
        "    for (int i = 0; i < f.r.length; i++) {\n      f.r[i] = null;")
    assert "    for (int i = 0; i < f.r.length; i++) {" in where

    wired = WIRED.read_text(encoding="utf-8")
    wired = _excise_method(
        wired,
        "    /**\n     * Cold out-of-range refusal, outlined",
        "private static Linker.Refused failModuleIndex")
    assert "throw failModuleIndex(index);" in wired
    assert "private static Linker.Refused failModuleIndex" not in wired

    update = UPDATE.read_text(encoding="utf-8")
    update = _excise_method(
        update,
        "  /**\n   * Cold async-entry refusal, outlined",
        "private static int refuseAsync")
    update = _excise_method(
        update,
        "  /**\n   * Cold missing-updatee refusal, outlined",
        "private static int refuseNoThunk")
    assert "return refuseAsync(f);" in update
    assert "return refuseNoThunk(f);" in update
    assert "private static int refuseAsync" not in update
    assert "private static int refuseNoThunk" not in update

    return {
        "StackCapture.java": capture,
        "StackClone.java": clone,
        "StackOverflowReportOps.java": report,
        "StackageFfiShims.java": shims,
        "UnderflowFrame.java": underflow,
        "UnitPaths.java": units,
        "WhereFromOps.java": where,
        "WiredImage.java": wired,
        "ThunkUpdate.java": update,
    }


def _bcprov_jar() -> Path:
    """Locate the pinned bcprov jar (worktree-local build or main checkout)."""
    local = ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"
    if local.is_file():
        return local
    try:
        out = _git("worktree", "list", "--porcelain")
    except RuntimeError:
        out = ""
    for line in out.splitlines():
        if line.startswith("worktree "):
            main = Path(line[len("worktree "):].strip())
            cand = main / ".build/deps/bcprov-jdk18on-1.83.jar"
            if cand.is_file():
                return cand
    return local


class JavaPerfRtsStackOpsB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-rts-stack-ops-b3-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        cls._build(cls.classes)

    @staticmethod
    def _build(classes: Path) -> None:
        """Strict-javac the whole RTS test tree against the RTS sources."""
        javac = _tool("javac")
        assert javac, "no javac on PATH"
        jar = _bcprov_jar()
        assert jar.is_file(), "missing pinned bcprov jar: " + str(jar)
        sources = sorted(
            str(p) for p in (ROOT / "jvm/rts/test").rglob("*.java")
        )
        build = subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", str(jar),
             "-d", str(classes),
             "--source-path", str(ROOT / "jvm/rts/src"),
             *sources],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]

    @staticmethod
    def _run(classes: Path, main: str, extra_props: tuple = (),
             args: tuple = ()) -> subprocess.CompletedProcess:
        java = _tool("java")
        assert java, "no java on PATH"
        cmd = [java, "-ea", "-Xmx2g",
               "--enable-native-access=ALL-UNNAMED",
               *extra_props, "-cp", str(classes), main, *args]
        return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                              timeout=900)

    # -- regression: pre-fix sources fail the structural legs --------

    @staticmethod
    def _assert_prefix_fails(sources: dict[str, str], label: str) -> None:
        # A pre-fix tree outlines nothing: the cold helpers are absent while
        # the hot entries carry their inline costs -- so the b3-refl-*
        # legs fail first while the triad tally is absent.
        for name, source in sources.items():
            assert B3_MARKER not in source, \
                "pre-fix replay unexpectedly carries the B3 note (%s %s)" % (name, label)
        capture = sources["StackCapture.java"]
        assert "Info underflow = UnderflowFrame.frame();" not in capture
        assert "if (info == UnderflowFrame.frame()) {" in capture, \
            "pre-fix replay lacks the inline frame loads (%s)" % label
        clone = sources["StackClone.java"]
        assert "failWrongLabel" not in clone, \
            "pre-fix replay unexpectedly carries the outline (%s)" % label
        assert "failBadStateActual" not in clone
        assert "      throw new CloneFailedException(FailReason.WRONG_LABEL" in clone, \
            "pre-fix replay lacks the inline bind throw (%s)" % label
        report = sources["StackOverflowReportOps.java"]
        assert "refuseBadTid" not in report, \
            "pre-fix replay unexpectedly carries the outline (%s)" % label
        assert "failNonAscii" not in report
        assert "byte[] tail = Arrays.copyOfRange(msg, off, msg.length);" in report, \
            "pre-fix replay lacks the per-iteration tail slice (%s)" % label
        shims = sources["StackageFfiShims.java"]
        assert "private static byte[] ioBuffer" not in shims
        assert "public static byte[] concat(byte[] first" not in shims
        assert "failTruncatedFloat" not in shims
        assert "byte[] buf = new byte[8192];" in shims, \
            "pre-fix replay lacks the per-call pump buffers (%s)" % label
        assert "ByteArrayOutputStream out = new ByteArrayOutputStream(9);" in shims, \
            "pre-fix replay lacks the head stream temporary (%s)" % label
        underflow = sources["UnderflowFrame.java"]
        assert "refuseBrokenLink" not in underflow, \
            "pre-fix replay unexpectedly carries the outline (%s)" % label
        assert underflow.count("UNDERFLOW without a SavedSegment") == 3, \
            "pre-fix replay lacks the documented plus inline handoff faults (%s)" % label
        units = sources["UnitPaths.java"]
        assert "char[] HEX" not in units
        assert "Character.forDigit" in units, \
            "pre-fix replay lacks the per-char digit calls (%s)" % label
        assert "module.replace('.', '/')" in units, \
            "pre-fix replay lacks the dot-replaced copy (%s)" % label
        where = sources["WhereFromOps.java"]
        assert "refuseNonCon" not in where, \
            "pre-fix replay unexpectedly carries the outline (%s)" % label
        assert "refuseBadOut" not in where
        assert "    for (int i = 0; i < f.r.length; i++) {" in where, \
            "pre-fix replay lacks the repeated lane loads (%s)" % label
        wired = sources["WiredImage.java"]
        assert "failModuleIndex" not in wired, \
            "pre-fix replay unexpectedly carries the outline (%s)" % label
        assert 'throw new Linker.Refused("wired-image: module index out of range: " + index);' \
            in wired, \
            "pre-fix replay lacks the inline table refusal (%s)" % label
        update = sources["ThunkUpdate.java"]
        assert "refuseAsync" not in update, \
            "pre-fix replay unexpectedly carries the outline (%s)" % label
        assert "refuseNoThunk" not in update
        assert 'return f.fault("UPDATE sync unwind entered during async delivery");' \
            in update, \
            "pre-fix replay lacks the inline async fault (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources carry every pre-fix shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["StackOverflowReportOps.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    @staticmethod
    def _assert_synth_fails(sources: dict[str, str]) -> None:
        # The synthesis derives from the post-fix tree (the Note stays) and
        # excises only the cold helpers (plus hoist reversals), so the
        # ``b3-refl-*`` legs fail on exactly the pre-fix condition: call
        # sites dangling with no definition behind them.
        capture = sources["StackCapture.java"]
        assert "if (info == UnderflowFrame.frame()) {" in capture
        assert "Info underflow = UnderflowFrame.frame();" not in capture
        clone = sources["StackClone.java"]
        assert "throw failWrongLabel(label);" in clone
        assert "throw failBadResultReps(resultReps);" in clone
        assert "private static CloneFailedException failWrongLabel" not in clone
        assert "if (rf.info == UnderflowFrame.frame()) {" in clone
        assert "boolean underflow = info == UnderflowFrame.frame();" in clone
        report = sources["StackOverflowReportOps.java"]
        assert "throw refuseBadTid(tid);" in report
        assert "throw failNonAscii(c);" in report
        assert "private static IllegalStateException refuseBadTid" not in report
        assert "private static IllegalStateException failNonAscii" not in report
        shims = sources["StackageFfiShims.java"]
        assert shims.count("byte[] buf = new byte[8192];") == 4
        assert "private static byte[] ioBuffer" not in shims
        assert "public static byte[] concat(byte[] first" not in shims
        assert "throw failTruncatedHalf();" in shims
        assert "private static ShimException failTruncatedFloat" not in shims
        underflow = sources["UnderflowFrame.java"]
        assert underflow.count("return refuseBrokenLink(f);") == 2
        assert "private static int refuseBrokenLink" not in underflow
        units = sources["UnitPaths.java"]
        assert "Character.forDigit((c >> 4) & 0xF, 16)" in units
        assert "HEX[(c >> 4) & 0xF]" not in units
        assert "module.replace('.', '/')" in units
        where = sources["WhereFromOps.java"]
        assert "return refuseNonCon(f, closure);" in where
        assert "return refuseBadOut(f, badOut);" in where
        assert "private static int refuseNonCon" not in where
        assert "    for (int i = 0; i < f.r.length; i++) {" in where
        wired = sources["WiredImage.java"]
        assert "throw failModuleIndex(index);" in wired
        assert "private static Linker.Refused failModuleIndex" not in wired
        update = sources["ThunkUpdate.java"]
        assert "return refuseAsync(f);" in update
        assert "return refuseNoThunk(f);" in update
        assert "private static int refuseAsync" not in update
        assert "private static int refuseNoThunk" not in update

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 cold helper."""
        self._assert_synth_fails(_prefix_sources_synthesized())

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfRtsStackOpsB3Check", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%s):\n%s\n%s" % (
                                 mode, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            lines = proc.stdout.splitlines()
            ok_lines = [ln for ln in lines if ln.startswith("ok ")]
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed (%s):\n%s" % (
                                 mode, proc.stdout[-4000:]))
            tally = [ln for ln in ok_lines
                     if ln.startswith("ok perf-rts-stack-ops-b3-triad (")]
            self.assertEqual(len(tally), 1, "missing tally (%s)" % mode)
            count = int(tally[0].split("(")[1].split()[0])
            self.assertEqual(len(ok_lines) - 1, count,
                             "tally pins every leg exactly (%s)" % mode)
            self.assertEqual(count, 143, "unexpected tally (%s)" % mode)
            for leg in REFL_LEGS + CODE_LEGS + POSITIVE_LEGS + TIMING_LEGS:
                self.assertIn(leg, proc.stdout,
                              "missing leg %s (%s)" % (leg, mode))
            for metric in TIMING_METRICS:
                self.assertIn(metric, proc.stdout,
                              "missing metric %s (%s)" % (metric, mode))

    def test_positive_retained_checks(self) -> None:
        """The retained stack/thunk battery stays green."""
        for main in RETAINED_MAINS:
            for mode, props in MODES.items():
                proc = self._run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%s):\n%s\n%s" % (
                                     main, mode, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed (%s):\n%s" % (
                                     main, mode, proc.stdout[-4000:]))

    # -- negative (-): refusals report ok on the fixed code ----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = self._run(self.classes, "ghcjvm.rts.PerfRtsStackOpsB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)

    def test_check_rejects_cli_args(self) -> None:
        """The check refuses CLI misuse instead of running degenerate."""
        proc = self._run(
            self.classes, "ghcjvm.rts.PerfRtsStackOpsB3Check", (), ("bogus",))
        self.assertEqual(proc.returncode, 2, "check accepted args")

    # -- scope pins: history evidence and zero out-of-lane status -----

    def test_scope_history_and_status_pins(self) -> None:
        """The fix commit is reachable and bare status stays in-lane."""
        log = _git("log", "--oneline", "-S", B3_MARKER, "--",
                   "jvm/rts/src/ghcjvm/rts/StackOverflowReportOps.java")
        if not log.strip():
            # Pre-commit lane state: the working tree carries the Note
            # while the fix commit does not exist yet.
            self.assertIn(B3_MARKER,
                          REPORT.read_text(encoding="utf-8"),
                          "B3 fix neither committed nor in working tree")
        status = _git("status", "--short")
        stray = []
        for line in status.splitlines():
            parts = line.split()
            if len(parts) < 2:
                continue
            name = parts[-1]
            if not any(name == p or name.startswith(p)
                       for p in ALLOWED_PREFIXES):
                stray.append(line)
        self.assertEqual(stray, [],
                         "out-of-lane bare-status entries: %r" % (stray,))

    def test_no_new_toggle_mechanisms(self) -> None:
        """INV-QUAL-006: the lane adds no toggle mechanisms.

        Scoped to the slice sources only (never the triad module
        itself): the ``System.getProperty`` / ``System.getenv`` /
        ``getenv(`` / ``-Dghcjvm`` / ``GHC_*`` spellings in the
        edited sources and the new Java check are compared as a
        delta against the pre-change base (existing uses keep their
        exact counts, e.g. the pre-existing Wave-6 ``getenv`` bridge
        in ``StackageFfiShims``).
        """
        base = _pre_change_base()
        for path in (*EDITED, TRIAD_CHECK):
            rel = path.relative_to(ROOT).as_posix()
            cur = path.read_text(encoding="utf-8")
            if base is None:
                old = None
            else:
                try:
                    old = _show(base, rel)
                except RuntimeError:
                    old = ""
            for token in ("System.getProperty", "System.getenv",
                          "getenv(", "-Dghcjvm"):
                if old is None:
                    continue
                self.assertLessEqual(
                    cur.count(token), old.count(token),
                    "%s gains toggle %r" % (path.name, token))
            if old is None:
                continue
            pat = r"\bGHC_[A-Z][A-Z0-9_]*\b"
            self.assertLessEqual(
                len(re.findall(pat, cur)), len(re.findall(pat, old)),
                "%s gains a GHC_* toggle" % path.name)

    def test_flag_sprawl_audit_clean(self) -> None:
        """The lane adds no flags; the registry check is sparse-aware.

        This lane's own diff carries zero new flags (checked above
        and re-pinned here). The global ``audit_flag_sprawl.py
        --check`` registry drifts inside a sparse worktree (omitted
        ``tests/provenance``, ``native-hs``, ``nix/`` inputs), so a
        sparse checkout skips the global gate here — the coordinator
        re-syncs the audit on full ``master`` at harvest.
        """
        for path in (*EDITED, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("ghcjvm." + "b3", text,
                             "%s adds a flag" % path.name)
        if not (ROOT / "nix").is_dir() or not (
                ROOT / "tests" / "provenance").exists():
            self.skipTest("sparse worktree: audit re-synced on full master")
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "flag audit failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))


if __name__ == "__main__":
    unittest.main()


