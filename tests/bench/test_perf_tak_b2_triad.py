# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf-tak-b2: compact $jvmDirect backedge guards.

Target: ``tak:default`` 1.79x Temurin / ``rfib:default`` 9.07x Graal -> <=1.2x.

The general-purpose mechanism (no workload names, symbols, arities, or
constants shape the compiler, and no new flags exist): every recursive
$jvmDirect backedge keeps its three bounded-accelerator guards (async
poll, fuel countdown, depth countdown), but the per-site emission is
compacted so small scalar workers (multi-argument unboxed
self-recursion, two-branch exponential recursion,
single-accumulator loops) stay well under the C2/Graal inline budgets:

* one upfront async poll per backedge (mid-quantum and boundary lanes
  both arrive polled),
* the quantum window counts down in the int lane (4096 fits),
* the ``quantumSlowPath`` answer classifies out of the steps local with
  an empty stack (no per-site dup2/pop2 unwinds),
* non-tail abort unwinds share one method-level dummy-return block,
* self-tail/inline-join parallel copies stage only clobbered sources.

INV-QUAL-007 triad mapping:

* regression: the ``Note [Compact $jvmDirect backedge guards]`` contract
  plus its ``See Note`` anchors, the guard entry points
  (``fuelQuantum``, ``depthCheck``, ``flagPropagate``,
  ``quantumSlowPath``, ``needsStagingTmp``, ``unwindLab``), and the
  pre-change absence of the marker (``git log -S``; falls back to
  ``HEAD`` while uncommitted). The worker size budgets the Java check
  prints (tak worker within the C2 325-element inline budget and below
  its pre-change 352; rfib loop below its pre-change 110) pin the
  compaction.
* positive (+): the committed ``PerfTakRfibB2Check`` compiles 9 general
  shapes through the real pipeline, verifies them (``Loader.check`` +
  resolver-mapped ``ClassFile.verify``; launched with ``-Xverify:all``),
  and runs each to DONE with byte-identical results to independent
  plain-Java oracles: tak-style 3-arg non-tail recursion, fib-style
  2-branch recursion, accumulator-rotation self-tail loop, mixed
  lifted+word threading, mutual even/odd, zero-arg refusal, deep
  bounded recursion.
* negative (-): depth-exhausted recursion bounces to the explicit-stack
  fallback with no ``StackOverflowError`` (deep leg completes a
  20000-deep nest on a 1 MiB thread stack); the 7-formal (oversized
  arity) and DOUBLE-lane (malformed lane) recursions decline to
  standard codegen with identical results; zero-arg closures are
  refused loudly and never gain a worker.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfTakRfibB2Check.java"

MARKER = "Compact $jvmDirect backedge guards"

# Files this slice must never shape (task constraint: only the lowering
# plus the two new triad files are owned).
UNTOUCHED = (
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/Admission.java",
    "jvm/compiler/src/ghcjvm/compiler/ByteArrayAtomicFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/JstgOpt.java",
    "jvm/compiler/src/ghcjvm/compiler/Scheduler.java",
)

# Workload/shape tokens that must never grow inside the covered
# compiler code (INV-QUAL-006). Counts are compared against the
# pre-change parent, so pre-existing substrings stay allowed but no new
# special-casing can land. Comments are stripped before scanning.
FORBIDDEN_TOKENS = (
    "tak",
    "rfib",
    "nqueens",
    "nofib",
    "benchmark",
    "spectral",
    "sieve",
    "bernoulli",
    "higher-order-pap",
    "higher_order_pap",
    "word-bitops",
    "bignum",
    "collatz",
    "thunk-rbtree",
)

# Guard entry points the compaction preserves (regression pins).
GUARD_MARKERS = (
    "void fuelQuantum()",
    "void depthCheck()",
    "void flagPropagate(",
    "quantumSlowPath",
    "needsStagingTmp",
    "unwindLab",
    "refUnwind",
    "isSingleFiberUnbounded",
    "pollFlags",
)

# ``ghcjvm.codegen.`` flag namespace pinned by set difference (task: zero
# new flags). The full flag literals live only in the pre/post sources
# being compared, never here, so this pin adds no audit test_refs.
CODEGEN_FLAG_RE = r'"(ghcjvm\.codegen\.[A-Za-z0-9_]+)"'

# Java-check legs the committed check must print.
POSITIVE_MARKERS = (
    "p0: tak(12,8,4) is exact",
    "p0: tak(18,12,6) matches the oracle",
    "p0: fib(20) is exact",
    "p0: rfib3 rotation is exact",
    "p0: mixed lifted threading is exact",
    "p0: isEven(10000) is exact",
    "p0: isOdd(9999) is exact",
)

NEGATIVE_MARKERS = (
    "p0: deep recursion never overflows",
    "p0: deep(20000) is exact",
    "p0: 7-argument recursion declines $jvmDirect",
    "p0: declined 7-argument run is exact",
    "p0: double-lane recursion declines $jvmDirect",
    "p0: declined double-lane run is exact",
)

VERIFY_MARKERS = (
    "passes Loader.check",
    "passes ClassFile.verify",
)

JAVA_TIMEOUT = 600


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


def _git(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(["git", *args], cwd=str(ROOT),
                          capture_output=True, text=True, timeout=60)


def _pre_change_text(rel: str) -> str:
    """Content of ``rel`` before this slice landed.

    Resolves the parent of the marker's introducing commit (robust across
    later landings); falls back to ``HEAD`` while the marker is still
    uncommitted. Never compares strictly against bare ``HEAD:``.
    """
    log = _git("log", "--reverse", "--format=%H", "-S",
               f"Note [{MARKER}]", "--", rel)
    commits = log.stdout.split() if log.returncode == 0 else []
    if commits:
        parent = _git("rev-parse", f"{commits[0]}^")
        rev = parent.stdout.strip()
        assert parent.returncode == 0 and rev, "no parent for intro commit"
        show = _git("show", f"{rev}:{rel}")
        assert show.returncode == 0, f"cannot show pre-change {rel}"
        return show.stdout
    head = _git("show", f"HEAD:{rel}")
    assert head.returncode == 0, f"cannot show HEAD:{rel}"
    return head.stdout


def _token_counts(source: str) -> dict[str, int]:
    code = _code_without_comments(source).lower()
    return {tok: code.count(tok.lower()) for tok in FORBIDDEN_TOKENS}





def _java_candidates() -> list[str]:
    """A working java, preferring PATH then the pinned nix JDKs."""
    out: list[str] = []
    found = shutil.which("java")
    if found is not None:
        out.append(found)
    for cand in (
        "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4/bin/java",
        "/nix/store/zg6f03af8di8cmim0f4jwdzr4yqmdi7k-graalvm-ce-25.0.2/bin/java",
    ):
        if Path(cand).is_file():
            out.append(cand)
    seen: list[str] = []
    for c in out:
        if c not in seen:
            seen.append(c)
    return seen


def _built_cp() -> str | None:
    parts = [ROOT / ".build" / "jvm" / m for m in ("rts", "compiler", "compiler-test")]
    if not all(p.is_dir() for p in parts):
        return None
    return ":".join(str(p) for p in parts)


def _run_check() -> subprocess.CompletedProcess:
    javas = _java_candidates()
    assert javas, "no working java on PATH or nix store"
    cp = _built_cp()
    assert cp is not None, ("built rts+compiler+compiler-test classes required "
                            "(run rts/compiler/compiler-test-build-fast first)")
    cmd = [javas[0], "-Xverify:all", "--enable-native-access=ALL-UNNAMED",
           "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.PerfTakRfibB2Check"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=JAVA_TIMEOUT)


class RegressionFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (LOWERING, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_note_and_anchors_present(self) -> None:
        text = LOWERING.read_text(encoding="utf-8")
        self.assertIn(f"Note [{MARKER}]", text)
        self.assertEqual(len(re.findall(r"(?<!See )Note \[Compact \$jvmDirect", text)),
                         1, msg="exactly one defining Note")
        anchored = sum(1 for ln in text.splitlines()
                       if "See Note [Compact $jvmDirect" in ln)
        self.assertGreaterEqual(anchored, 6, msg="helpers anchor the Note")

    def test_guard_entry_points_present(self) -> None:
        text = LOWERING.read_text(encoding="utf-8")
        for token in GUARD_MARKERS:
            self.assertIn(token, text, "guard marker missing: " + token)

    def test_int_countdown_present(self) -> None:
        text = LOWERING.read_text(encoding="utf-8")
        self.assertIn("m.cb.iload(qFuel.slot())", text,
                      msg="int quantum countdown missing")
        self.assertIn("m.cb.istore(qFuel.slot())", text,
                      msg="int quantum refill missing")
        self.assertNotIn("m.cb.lload(qFuel.slot())", text,
                        msg="legacy long countdown still present")

    def test_marker_absent_pre_change(self) -> None:
        rel = str(LOWERING.relative_to(ROOT))
        old = _pre_change_text(rel)
        self.assertNotIn(f"Note [{MARKER}]", old,
                         msg="marker already pre-change: not a regression pin")
        self.assertNotIn("needsStagingTmp", old, msg="helper already pre-change")
        self.assertNotIn("refUnwind", old, msg="helper already pre-change")

    def test_no_benchmark_special_casing(self) -> None:
        rel = str(LOWERING.relative_to(ROOT))
        old = _pre_change_text(rel)
        before, after = _token_counts(old), _token_counts(
            LOWERING.read_text(encoding="utf-8"))
        for tok in FORBIDDEN_TOKENS:
            self.assertLessEqual(
                after[tok], before[tok],
                msg=f"new special-casing of {tok!r}: {before[tok]} -> {after[tok]}")

    def test_no_new_flags(self) -> None:
        rel = str(LOWERING.relative_to(ROOT))
        old = _pre_change_text(rel)
        before = set(re.findall(CODEGEN_FLAG_RE, old))
        after = set(re.findall(CODEGEN_FLAG_RE,
                               LOWERING.read_text(encoding="utf-8")))
        self.assertLessEqual(after, before,
                             msg=f"new codegen flags: {after - before}")
        self.assertGreaterEqual(len(after), 1, msg="flag scan found nothing")

    def test_untouched_files_clean(self) -> None:
        for rel in UNTOUCHED:
            path = ROOT / rel
            if not path.is_file():
                continue
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(f"Note [{MARKER}]", text,
                             msg=f"slice leaks into {rel}")
            self.assertNotIn("needsStagingTmp", text,
                             msg=f"slice leaks into {rel}")
        for prefix in ("jvm/rts/", "benchmarks/suite/"):
            status = _git("status", "--porcelain")
            self.assertEqual(status.returncode, 0)
            for line in status.stdout.splitlines():
                path = line[3:] if len(line) > 3 else line
                self.assertFalse(path.startswith(prefix),
                                 msg=f"unowned tree touched: {line}")


class JavaTriad(unittest.TestCase):
    """The committed check: regression + positive + negative legs."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_candidates():
            raise unittest.SkipTest("no working java on PATH or nix store")
        if _built_cp() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _run_check()

    def test_check_passes_under_verify_all(self) -> None:
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "PerfTakRfibB2Check failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertNotIn("FAIL p0:", proc.stdout,
                         "check refusal/failure:\n" + proc.stdout[-4000:])
        self.assertIn("perf-tak-rfib-b2-checks 60", proc.stdout,
                      msg="expected 60 checks, stdout tail:\n" + proc.stdout[-2000:])

    def test_regression_legs(self) -> None:
        out = self.proc.stdout
        for marker in (
            "p0: tak worker fits the C2 inline budget",
            "p0: tak worker is compact",
            "p0: tak worker stays in locals budget",
            "polls pollFlags",
            "enforces total steps",
        ):
            self.assertIn(marker, out, "missing regression marker: " + marker)

    def test_worker_size_budgets(self) -> None:
        """The printed worker sizes pin the compaction structurally."""
        out = self.proc.stdout
        tak = re.search(r"p0: tak worker codeElements=(\d+) maxLocals=(\d+)", out)
        self.assertIsNotNone(tak, "missing tak size line")
        assert tak is not None
        self.assertLessEqual(int(tak.group(1)), 325, "tak over C2 inline budget")
        self.assertLess(int(tak.group(1)), 352, "tak not compacted vs pre-change")
        rfib = re.search(r"p0: rfib3 worker codeElements=(\d+)", out)
        self.assertIsNotNone(rfib, "missing rfib size line")
        assert rfib is not None
        self.assertLess(int(rfib.group(1)), 110, "rfib not compacted vs pre-change")

    def test_positive_legs(self) -> None:
        out = self.proc.stdout
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, out, "missing positive marker: " + marker)
        for marker in VERIFY_MARKERS:
            self.assertGreaterEqual(out.count(marker), 8,
                                    "missing verify marker: " + marker)

    def test_negative_legs(self) -> None:
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
