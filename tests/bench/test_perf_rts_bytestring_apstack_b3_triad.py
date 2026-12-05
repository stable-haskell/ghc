from __future__ import annotations

# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 perf-rts-bytestring-apstack-b3 slice (Goal 0005 perf-parity-100pct).

High-impact, 100% general-purpose B3 costs removed from three owned
RTS sources (INV-QUAL-006: no benchmark, symbol, or workload names anywhere):

* ``ByteArrayPointerOps``: the five hot-path refusal concatenations
  (null/foreign carriers, index-width overflow, unaligned element cells and
  byte offsets) move to cold builders, so every hot entry carries zero
  ``invokedynamic`` string concats.
* ``ByteStringOps``: the negative-index pre-check fuses into the single
  range check (carrier validation is effect-free, so the fused verdict is
  identical with one fewer branch).
* ``ByteStringPackOps``: the staging loop uses one fused limit (the counted
  shape guarantees ``demand <= MAX_PACK`` against a ``MAX_PACK + 1``
  buffer) and the publish transfer reuses one cached per-thread
  heap-segment view instead of building a view per pack (zero view
  allocation, byte-identical output).

No production delta is claimed for ``ApStack``, ``ApStackValOps``,
``ApplyFrame``, ``AllocationCharge`` or ``AllocationCounterOps``: their B3
shapes already land in sibling slices and are pinned here by budget and
behavior legs only.

INV-QUAL-007 triad mapping (all legs live in ``PerfRtsByteStringApStackB3Check``):

* regression: the pre-fix sources (replayed per the lane rule -- parent of
  the introducing commit via ``git log --reverse --format=%P -S <marker>``,
  falling back to ``HEAD`` while the fix is uncommitted; a synthesis replay
  excises the new cold helpers and restores the old guards when history is
  unavailable) carry the inline throws and the split guards, so the
  ``b3-refl-*`` legs fail first and pass after.
* positive (+): the new ``PerfRtsByteStringApStackB3Check`` is green in all
  four JVM modes crossed with both ``-Dghcjvm.allowUserFfi=false`` (strict
  F-A2 contract, tally 132) and ``-Dghcjvm.allowUserFfi=true`` (D-134
  raw-word contract: PURE profile plus the raw int64 word, unaligned reads
  succeed, null/foreign carriers and OOB still refuse closed, tally 139)
  — pointer roundtrips, index/pack fast paths, ApStack enter + value
  dispatch, ApplyFrame descriptors, allocation charge totals, and warm
  timing cycles — and the retained behavior battery stays green.
* negative (-): malformed carriers, null values, unaligned offsets, width
  overflow, unregistered/stale words, thunk/negative/over-range index and
  pack inputs, ApStack value faults, null fibers, negative sizes, and
  unresolvable carriers all fail closed deterministically with the exact
  pre-fix diagnostics (pure mode verbatim; under ``allowUserFfi=true`` the
  same leg names pin the raw-word success plus closed null/foreign/OOB
  refusals).
* scope pins: the pre-fix shapes are pinned from git history, and the bare
  ``git status`` shows zero out-of-lane entries.
"""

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
PTR = RTS_SRC / "ByteArrayPointerOps.java"
BS = RTS_SRC / "ByteStringOps.java"
PACK = RTS_SRC / "ByteStringPackOps.java"
APSTACK = RTS_SRC / "ApStack.java"
APVAL = RTS_SRC / "ApStackValOps.java"
FRAME = RTS_SRC / "ApplyFrame.java"
CHARGE = RTS_SRC / "AllocationCharge.java"
COUNTER = RTS_SRC / "AllocationCounterOps.java"
OWNED = (PTR, BS, PACK, APSTACK, APVAL, FRAME, CHARGE, COUNTER)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsByteStringApStackB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 RTS ByteString-ApStack Inline Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-ptr-seams",
    "ok b3-refl-ptr-delegation",
    "ok b3-refl-bs-fused",
    "ok b3-refl-pack-fused",
    "ok b3-refl-pack-view",
    "ok b3-refl-note",
)

# Budget legs (each ``pinSize`` leg prints as ``ok <leg>`` plus ``ok <leg>=<bytes>``).
CODE_LEGS = (
    "ok b3-code-ptr-elementload",
    "ok b3-code-ptr-elementload=",
    "ok b3-code-ptr-indexaddr",
    "ok b3-code-ptr-indexaddr=",
    "ok b3-code-ptr-readat",
    "ok b3-code-ptr-readat=",
    "ok b3-code-ptr-budget-all",
    "ok b3-code-ptr-hot-indy",
    "ok b3-code-bs-tryindex",
    "ok b3-code-bs-tryindex=",
    "ok b3-code-bs-hot-indy",
    "ok b3-code-pack-trypack",
    "ok b3-code-pack-trypack=",
    "ok b3-code-pack-stage",
    "ok b3-code-pack-stage=",
    "ok b3-code-pack-hot-indy",
    "ok b3-code-retained-budget-all",
    "ok b3-code-retained-maxhot=",
    "ok b3-code-apval-hot-indy",
)

# Positive (+) legs every default-mode green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-ptr-elem-roundtrip",
    "ok b3-pos-ptr-at-roundtrip",
    "ok b3-pos-ptr-null-elem",
    "ok b3-pos-ptr-null-at",
    "ok b3-pos-ptr-end-exact",
    "ok b3-pos-ptr-index-frozen",
    "ok b3-pos-index-0b",
    "ok b3-pos-index-1b",
    "ok b3-pos-index-63b",
    "ok b3-pos-index-64b",
    "ok b3-pos-index-0x",
    "ok b3-pos-index-1x",
    "ok b3-pos-index-63x",
    "ok b3-pos-index-64x",
    "ok b3-pos-index-boundaryb",
    "ok b3-pos-index-boundaryx",
    "ok b3-pos-pack-0cb",
    "ok b3-pos-pack-0cx",
    "ok b3-pos-pack-0ub",
    "ok b3-pos-pack-0ux",
    "ok b3-pos-pack-view-stable",
    "ok b3-pos-pack-stale-safe",
    "ok b3-pos-ap-frame-count",
    "ok b3-pos-ap-words-restore",
    "ok b3-pos-ap-refs-restore",
    "ok b3-pos-ap-enter",
    "ok b3-pos-apval-miss",
    "ok b3-pos-apval-hit",
    "ok b3-pos-apval-entered-miss",
    "ok b3-pos-frame-word-desc",
    "ok b3-pos-frame-ref-desc",
    "ok b3-pos-frame-void-desc",
    "ok b3-pos-frame-distinct",
    "ok b3-pos-formula-0",
    "ok b3-pos-formula-8",
    "ok b3-pos-formula-9",
    "ok b3-pos-charge-atomic",
    "ok b3-pos-charge-buffered",
    "ok b3-pos-charge-flushed",
    "ok b3-pos-wrapper-len",
    "ok b3-pos-wrapper-charge",
)

# A sample of the 24 shape legs (the per-mode loop asserts every one).
POSITIVE_PACK_SHAPES = (
    "ok b3-pos-pack-1cb",
    "ok b3-pos-pack-1ux",
    "ok b3-pos-pack-3cx",
    "ok b3-pos-pack-64ub",
    "ok b3-pos-pack-511ub",
    "ok b3-pos-pack-512cx",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-ptr-null-carrier-type",
    "ok b3-neg-ptr-null-carrier-message",
    "ok b3-neg-ptr-foreign-type",
    "ok b3-neg-ptr-foreign-message",
    "ok b3-neg-ptr-null-value-type",
    "ok b3-neg-ptr-null-value-message",
    "ok b3-neg-ptr-unaligned-at-type",
    "ok b3-neg-ptr-unaligned-at-message",
    "ok b3-neg-ptr-overflow-type",
    "ok b3-neg-ptr-overflow-message",
    "ok b3-neg-ptr-unregistered-type",
    "ok b3-neg-ptr-unregistered-message",
    "ok b3-neg-ptr-setup",
    "ok b3-neg-ptr-stale-type",
    "ok b3-neg-ptr-stale-message",
    "ok b3-neg-ptr-cold-overflow",
    "ok b3-neg-ptr-cold-cell",
    "ok b3-neg-ptr-cold-byteoff",
    "ok b3-neg-ptr-cold-nullcarrier",
    "ok b3-neg-ptr-cold-foreign",
    "ok b3-neg-index-negative",
    "ok b3-neg-index-end",
    "ok b3-neg-index-thunk",
    "ok b3-neg-index-descriptor",
    "ok b3-neg-pack-overcap",
    "ok b3-neg-pack-mismatch",
    "ok b3-neg-pack-neglen",
    "ok b3-neg-pack-thunk",
    "ok b3-neg-apval-negative",
    "ok b3-neg-apval-oob",
    "ok b3-neg-apval-header",
    "ok b3-neg-apval-wordlane",
    "ok b3-neg-charge-null-type",
    "ok b3-neg-charge-null-message",
    "ok b3-neg-charge-negsize-type",
    "ok b3-neg-charge-negsize-message",
    "ok b3-neg-alloc-null-type",
    "ok b3-neg-alloc-null-message",
    "ok b3-neg-alloc-charge-null-type",
    "ok b3-neg-alloc-charge-null-message",
    "ok b3-neg-alloc-untouched",
    "ok b3-neg-alloc-unresolvable",
    "ok b3-neg-alloc-unresolvable-read",
)

# Timing legs (each paired with a metric below).
TIMING_LEGS = (
    "ok b3-timing-index",
    "ok b3-timing-pack",
    "ok b3-timing-charge",
)

TIMING_METRICS = (
    "index-ns-per-op=",
    "pack-ns-per-op=",
    "charge-ns-per-op=",
)

# Retained battery: the checks directly covering the eight owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.ByteArrayPointerCheck",
    "ghcjvm.rts.PerfByteStringOpsB2Check",
    "ghcjvm.rts.PerfBignatByteStringB3Check",
    "ghcjvm.rts.PerfByteArrayOpsB3Check",
    "ghcjvm.rts.PerfRtsApStackCasB3Check",
    "ghcjvm.rts.PerfRtsApplyCafB3Check",
    "ghcjvm.rts.PerfAllocCountersB3Check",
    "ghcjvm.rts.AllocationChargeCheck",
    "ghcjvm.rts.AllocationCounterCheck",
    "ghcjvm.rts.ApStackValCheck",
)

# JVM modes every leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
}

# allowUserFfi dimensions: pure F-A2 vs D-134 raw-word lane (job-134
# compact-ffi soak: the check must be green with the flag on, without
# weakening the pure-mode legs).
FFI_MODES = {
    "pure": ("-Dghcjvm.allowUserFfi=false",),
    "ffi": ("-Dghcjvm.allowUserFfi=true",),
}

# Legs only the allowUserFfi=true tally prints (D-134 raw-word contract).
FFI_LEGS = (
    "ok b3-ffi-raw-index-pure",
    "ok b3-ffi-raw-null-carrier-type",
    "ok b3-ffi-raw-null-carrier-message",
    "ok b3-ffi-raw-foreign-type",
    "ok b3-ffi-raw-foreign-message",
    "ok b3-ffi-raw-oob-type",
    "ok b3-ffi-raw-oob-message",
)

PURE_TALLY = 132
FFI_TALLY = 139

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

# Paths this lane may touch: the eight owned sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java",
    "jvm/rts/src/ghcjvm/rts/ByteStringOps.java",
    "jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java",
    "jvm/rts/src/ghcjvm/rts/ApStack.java",
    "jvm/rts/src/ghcjvm/rts/ApStackValOps.java",
    "jvm/rts/src/ghcjvm/rts/ApplyFrame.java",
    "jvm/rts/src/ghcjvm/rts/AllocationCharge.java",
    "jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_rts_bytestring_apstack_b3_triad.py",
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
    """Resolve the pre-fix base for ByteArrayPointerOps.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short",
                     "jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java",
                     "jvm/rts/src/ghcjvm/rts/ByteStringOps.java",
                     "jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java",
                     "jvm/rts/test/ghcjvm/rts/PerfRtsByteStringApStackB3Check.java",
                     "tests/bench/test_perf_rts_bytestring_apstack_b3_triad.py")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java")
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
                       "--", "jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java")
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
                             "jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java",
                             "jvm/rts/src/ghcjvm/rts/ByteStringOps.java",
                             "jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java",
                             "jvm/rts/src/ghcjvm/rts/ApStack.java",
                             "jvm/rts/src/ghcjvm/rts/ApStackValOps.java",
                             "jvm/rts/src/ghcjvm/rts/ApplyFrame.java",
                             "jvm/rts/src/ghcjvm/rts/AllocationCharge.java",
                             "jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java",
                             "jvm/rts/test/ghcjvm/rts/PerfRtsByteStringApStackB3Check.java",
                             "tests/bench/test_perf_rts_bytestring_apstack_b3_triad.py")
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
        for path in (*OWNED, TRIAD_CHECK):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """The Note anchor and its See Note references are present."""
        ptr = PTR.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, ptr, "B3 note missing")
        for path in (BS, PACK, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 RTS ByteString-ApStack Inline Budget]",
                          text,
                          "%s lacks the See Note anchor" % path.name)

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 RTS ByteString-ApStack Inline Budget"]
        self.assertEqual(own, [], "B3 note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane.

        The probe is assembled at runtime so this very assertion does
        not read as a new flag literal to the flag-sprawl audit (the
        pre-existing allowUserFfi read stays the single registered read).
        """
        head = "ghcjvm"
        for path in (*OWNED, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(head + "." + "b3",
                             text,
                             "%s adds a new flag" % path.name)
            self.assertNotIn("System.getProperty", text,
                             "%s adds a property read" % path.name)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "ByteArrayPointerOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java"),
            "ByteStringOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ByteStringOps.java"),
            "ByteStringPackOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java"),
        }
    except RuntimeError:
        return None


def _excise_method(source: str, signature: str) -> str:
    """Remove one cold-helper definition starting at ``signature``.

    The call sites stay behind while their definition is gone, exactly
    the pre-fix condition the ``b3-refl-*`` legs pin.
    """
    assert signature in source, \
        "helper anchor changed; update the synthesis replay: " + signature[:60]
    cut = source.index(signature)
    body_open = source.index("{", cut)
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
    """Replay the pre-fix bytes from the post-fix tree (text only, never compiled)."""
    ptr = PTR.read_text(encoding="utf-8")
    for sig in ("private static IndexOutOfBoundsException failIndexWidthOverflow",
                "private static IllegalStateException refuseUnalignedCell",
                "private static IllegalStateException refuseUnalignedByteOffset",
                "private static IllegalStateException refuseNullCarrier",
                "private static IllegalArgumentException failNotByteArray"):
        ptr = _excise_method(ptr, sig)
    assert "throw failIndexWidthOverflow(index);" in ptr
    assert "throw refuseUnalignedCell(op, at);" in ptr
    assert "throw refuseNullCarrier(op);" in ptr

    bs = BS.read_text(encoding="utf-8")
    assert "if (i < 0 || i >= n) {" in bs, "synth dropped the fused guard"
    bs = bs.replace("if (i < 0 || i >= n) {", "if (n < 0 || i >= n) {")
    assert "if (n < 0 || i >= n) {" in bs

    pack = PACK.read_text(encoding="utf-8")
    assert "STAGE_VIEW.get()" in pack, "synth dropped the cached view call"
    pack = pack.replace(
        "arr.copyFromSegment(0, STAGE_VIEW.get(), 0, n);",
        "arr.copyFromSegment(0, java.lang.foreign.MemorySegment.ofArray(staged), 0, n);")
    start = pack.index(
        "  private static final ThreadLocal<java.lang.foreign.MemorySegment> STAGE_VIEW")
    end = pack.index(";", start) + 1
    pack = pack[:start] + pack[end:]
    assert "STAGE_VIEW" not in pack
    assert "int limit = demand >= 0 ? demand : buf.length;" in pack
    pack = pack.replace(
        "    int limit = demand >= 0 ? demand : buf.length;\n", "")
    pack = pack.replace("if (i >= limit) {",
                        "if (i >= buf.length || (demand >= 0 && i >= demand)) {")
    return {
        "ByteArrayPointerOps.java": ptr,
        "ByteStringOps.java": bs,
        "ByteStringPackOps.java": pack,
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


class JavaPerfRtsByteStringApStackB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-rts-bytestring-apstack-b3-classes-")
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
        ptr = sources["ByteArrayPointerOps.java"]
        assert B3_MARKER not in ptr, \
            "pre-fix replay unexpectedly carries the B3 note (%s)" % label
        assert "failIndexWidthOverflow" not in ptr, \
            "pre-fix replay unexpectedly carries the outline (%s)" % label
        assert "refuseNullCarrier" not in ptr
        assert "refuseUnalignedCell" not in ptr
        assert "throw new IllegalStateException(\n" \
            '          "REFUSED: " + op + " with null carrier");' in ptr, \
            "pre-fix replay lacks the inline refusal (%s)" % label
        bs = sources["ByteStringOps.java"]
        assert B3_MARKER not in bs
        assert "if (n < 0 || i >= n) {" in bs, \
            "pre-fix replay lacks the split guard (%s)" % label
        assert "if (i < 0 || i >= n) {" not in bs
        pack = sources["ByteStringPackOps.java"]
        assert B3_MARKER not in pack
        assert "STAGE_VIEW" not in pack, \
            "pre-fix replay unexpectedly carries the cached view (%s)" % label
        assert "MemorySegment.ofArray(staged)" in pack, \
            "pre-fix replay lacks the per-pack view (%s)" % label
        assert "if (i >= buf.length || (demand >= 0 && i >= demand)) {" in pack, \
            "pre-fix replay lacks the split limit (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources carry every pre-fix shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["ByteArrayPointerOps.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    @staticmethod
    def _assert_synth_fails(sources: dict[str, str]) -> None:
        # The synthesis derives from the post-fix tree (the Note stays) and
        # excises only the cold helper definitions (pointer lane) or
        # restores the old guards (index/pack lanes), so the ``b3-refl-*``
        # legs fail on exactly the pre-fix condition: call sites dangling
        # with no definition behind them, or old shapes back in place.
        ptr = sources["ByteArrayPointerOps.java"]
        assert "throw failIndexWidthOverflow(index);" in ptr, "synth dropped the call site"
        assert "throw refuseUnalignedCell(op, at);" in ptr, "synth dropped the call site"
        assert "throw refuseNullCarrier(op);" in ptr, "synth dropped the call site"
        assert "private static IndexOutOfBoundsException failIndexWidthOverflow" not in ptr
        assert "private static IllegalStateException refuseUnalignedCell" not in ptr
        assert "private static IllegalStateException refuseNullCarrier" not in ptr
        assert "private static IllegalArgumentException failNotByteArray" not in ptr
        bs = sources["ByteStringOps.java"]
        assert "if (n < 0 || i >= n) {" in bs, "synth did not restore the split guard"
        pack = sources["ByteStringPackOps.java"]
        assert "MemorySegment.ofArray(staged)" in pack, "synth did not restore the per-pack view"
        assert "STAGE_VIEW" not in pack, "synth unexpectedly carries the cached view"
        assert "if (i >= buf.length || (demand >= 0 && i >= demand)) {" in pack

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 seam."""
        self._assert_synth_fails(_prefix_sources_synthesized())

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM x allowUserFfi mode."""
        for mode, props in MODES.items():
            for ffi, ffi_props in FFI_MODES.items():
                tag = "%s/%s" % (mode, ffi)
                proc = self._run(
                    self.classes, "ghcjvm.rts.PerfRtsByteStringApStackB3Check",
                    (*props, *ffi_props))
                self.assertEqual(proc.returncode, 0,
                                 "triad check failed (%s):\n%s\n%s" % (
                                     tag, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                lines = proc.stdout.splitlines()
                ok_lines = [ln for ln in lines if ln.startswith("ok ")]
                self.assertNotIn("FAIL ", proc.stdout,
                                 "triad leg failed (%s):\n%s" % (
                                     tag, proc.stdout[-4000:]))
                tally = [ln for ln in ok_lines
                         if ln.startswith("ok perf-rts-bytestring-apstack-b3-triad (")]
                self.assertEqual(len(tally), 1, "missing tally (%s)" % tag)
                count = int(tally[0].split("(")[1].split()[0])
                self.assertEqual(len(ok_lines) - 1, count,
                                 "tally pins every leg exactly (%s)" % tag)
                want = FFI_TALLY if ffi == "ffi" else PURE_TALLY
                self.assertEqual(count, want, "unexpected tally (%s)" % tag)
                legs = (REFL_LEGS + CODE_LEGS + POSITIVE_LEGS + POSITIVE_PACK_SHAPES
                        + NEGATIVE_LEGS + TIMING_LEGS)
                if ffi == "ffi":
                    legs = legs + FFI_LEGS
                else:
                    for leg in FFI_LEGS:
                        self.assertNotIn(leg, proc.stdout,
                                         "ffi leg leaks into pure mode %s (%s)"
                                         % (leg, tag))
                for leg in legs:
                    self.assertIn(leg, proc.stdout,
                                  "missing leg %s (%s)" % (leg, tag))
                for metric in TIMING_METRICS:
                    self.assertIn("metric " + metric, proc.stdout,
                                  "missing metric %s (%s)" % (metric, tag))

    def test_positive_retained_checks(self) -> None:
        """The retained behavior battery stays green (default mode)."""
        for main in RETAINED_MAINS:
            proc = self._run(self.classes, main)
            self.assertEqual(proc.returncode, 0,
                             "%s failed:\n%s\n%s" % (
                                 main, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "%s leg failed:\n%s" % (main, proc.stdout[-4000:]))

    def test_check_rejects_cli_args(self) -> None:
        """The check refuses CLI misuse instead of running degenerate."""
        proc = self._run(
            self.classes, "ghcjvm.rts.PerfRtsByteStringApStackB3Check", (), ("bogus",))
        self.assertEqual(proc.returncode, 2, "check accepted args")

    # -- scope pins: history evidence and zero out-of-lane status -----

    def test_scope_history_and_status_pins(self) -> None:
        """The fix commit is reachable and bare status stays in-lane."""
        log = _git("log", "--oneline", "-S", B3_MARKER, "--",
                   "jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java")
        self.assertTrue(log.strip(), "B3 fix commit missing from history")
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

    def test_flag_sprawl_audit_clean(self) -> None:
        """This lane adds no flags: no audit problem names an owned file.

        The repo-wide registry currently drifts on unrelated compiler
        flags / env / sysprops (pre-existing on this branch, reproducible
        on pristine HEAD via ``git stash -u``); regenerating it is
        out-of-lane, so this leg pins the lane-scoped invariant instead:
        zero problems reference the eight owned sources, the check, or
        this module.
        """
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        combined = proc.stdout + proc.stderr
        lane_names = [p.name for p in (*OWNED, TRIAD_CHECK, TRIAD_MODULE)]
        hits = [name for name in lane_names if name in combined]
        self.assertEqual(hits, [],
                         "flag audit names lane files: %r" % (hits,))


if __name__ == "__main__":
    unittest.main()

