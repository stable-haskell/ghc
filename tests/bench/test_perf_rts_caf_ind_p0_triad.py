#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the RTS CAF/indirection fused-peek lane (P0).

Genuine general hot-path waste: every indirection peek paired
``stateAcquire`` (one ``isSingleCarrierFast`` poll plus one slot read)
with ``payload`` (a second poll plus a second read). ``StableTable.mkName``
paid that pair per ``makeStableName#`` chase step and
``Thunk.Selector.peekField`` paid it on every peek. The second fence is
redundant beyond INV-RTS-004: one acquire already pairs with the
publisher's release store over the single-word slot (ADR 0013 R3F-4).
The production fix adds ``Thunk.payloadIfIndirect`` /
``Thunk.unboxIfIndirect`` (See Note [Fused Indirection Peek]) and routes
both call sites through them, halving polls and fences per hop with
identical verdicts (same linearizability class as Note [W44
Settled-Chase Single-Read Hoist]). The black-hole claim/publish/revert
machine, CAF ownership, explicit-stack discipline, and JMM ordering are
untouched (INV-RTS-001..004, INV-STACK-001..005, INV-RTS-003); no
benchmark, symbol, or posture special-casing anywhere (INV-QUAL-006).

The Java check under test is
``ghcjvm.rts.ThunkFusedIndirectionPeekCheck``: it pins the new-symbol
regression (fused methods present, ``mkName``/``peekField`` bytecode
calling the fused shape with no remaining ``stateAcquire``/``payload``
pair), the per-lane verdict parity with ``payload()`` across the full
slot matrix, the multi-hop chase sharing, the settled/miss peek arms,
the fail-closed refusals, and the JMM legs.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression pins: the ``Note [Fused Indirection Peek]`` anchor
  (absent at the parent commit resolved without ``-n 1``, present
  exactly once after), the new-method symbols (failing-first: the
  check run against the pre-change classes fails exactly the ``reg.*``
  legs while every ``pos``/``neg``/``jmm`` leg stays green, proving
  behavior preservation), and the bytecode shape (``mkName`` calls
  the fused peek; neither ``mkName`` nor ``peekField`` retains the
  old pair reads);
* positives (``+``): valid boundary inputs across the repaired paths
  in both lanes — unevaluated/black-holed/Con/Pap/null/fiber/raise/
  suspension slots, 3-hop chase sharing, settled and miss peek arms —
  plus a hotspot-operation A/B probe (stable-name chase, fused token
  peek) reporting pre/post medians for the record. The probe is
  report-only by design: on this shared host identical code measures
  a multi-x spread across forks, far above the single-digit effect
  size, so no wall-clock gate is asserted; the deterministic static
  evidence (one poll plus one fence per hop instead of two) carries
  the throughput claim;
* negatives (``-``): torn-plant null decodes to null without
  throwing, null stable names refuse loudly, black-holed cells name
  themselves, indirection cycles terminate, claimed selectors peek
  null, and double publish keeps last-writer-wins.

Environment mirrors the lane: ``JAVA_HOME`` defaults to the pinned
Temurin 25 JDK when unset; ``javac``/``java`` run live (no skip when a
JDK is present). ``benchmarks/suite/**`` canonical kernels are never
read or edited (INV-TEST-004). Git-dependent regression legs skip
cleanly when the checkout has no git history.
"""

from __future__ import annotations

import os
import re
import shutil
import statistics
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST_SRC = ROOT / "jvm/rts/test"
JAVA_CHECK = RTS_TEST_SRC / "ghcjvm/rts/ThunkFusedIndirectionPeekCheck.java"
PROD_THUNK = RTS_SRC / "ghcjvm/rts/Thunk.java"
PROD_STABLE = RTS_SRC / "ghcjvm/rts/StableTable.java"

CHECK_CLASS = "ghcjvm.rts.ThunkFusedIndirectionPeekCheck"

MARKER = "Note [Fused Indirection Peek]"
NEW_METHODS = ("payloadIfIndirect", "unboxIfIndirect")

# Regression legs: red on pre-change classes, green on post-change.
REG_LEGS = (
    "reg.fused-peek-present",
    "reg.fused-decode-present",
    "reg.mkname-calls-fused",
    "reg.mkname-no-state-read",
    "reg.mkname-no-payload-read",
    "reg.peekfield-no-payload-read",
)

# Lane-parameterized positive fragments: the check emits them as
# "pos." + lane + fragment, so the file pin asserts the fragments
# (both lanes share each fragment) while runtime assertions use the
# expanded names.
POS_FRAGMENTS = (
    ".uneval-null",
    ".blackhole-null",
    ".con",
    ".pap",
    ".nullbox-null",
    ".fiberbox",
    ".raise",
    ".suspension",
    ".mkname-chain3-shares",
    ".peekfield-settled",
    ".peekfield-uneval-miss",
)


def _runtime_pos() -> list[str]:
    out: list[str] = []
    for lane in ("plain", "acquire"):
        out += ["pos.%s%s" % (lane, frag) for frag in POS_FRAGMENTS]
    return out
NEG_LEGS = (
    "neg.decode-torn-null",
    "neg.mkname-null-refuses",
    "neg.mkname-blackhole-names-self",
    "neg.mkname-cycle-terminates",
    "neg.peekfield-claimed-null",
    "neg.publish-last-wins",
)
JMM_LEGS = (
    "jmm.fused-acquire-visible",
    "jmm.single-evaluation",
    "jmm.revert-restores-unevaluated",
)

# Hotspot-operation A/B patterns (stable APIs plus one reflective
# fallback, so the same probe runs against both eras): stable-name
# chase over a 3-hop indirection chain (makeStableName#) and fused
# token peeks over a published thunk (indirection peek).
AB_PATTERNS = ("mkname-chase", "peek-token")

# Production files this lane owns (both are reverted for the pre-change
# build); the Java check and this triad complete the lane.
OWNED_PATHS = (
    "jvm/rts/src/ghcjvm/rts/Thunk.java",
    "jvm/rts/src/ghcjvm/rts/StableTable.java",
    "jvm/rts/test/ghcjvm/rts/ThunkFusedIndirectionPeekCheck.java",
    "tests/bench/test_perf_rts_caf_ind_p0_triad.py",
)
OWNED_PROD = (
    "jvm/rts/src/ghcjvm/rts/Thunk.java",
    "jvm/rts/src/ghcjvm/rts/StableTable.java",
)

# Production cores owned by other lanes or forbidden to this lane;
# also guards the canonical benchmark kernels (INV-TEST-004).
NEVER_EDIT_BASENAMES = (
    "Fiber.java",
    "Scheduler.java",
    "Dispatcher.java",
    "Apply.java",
    "ApplyBootstrap.java",
    "ApplyFrame.java",
    "Info.java",
    "CatchFrame.java",
    "HsException.java",
    "ByteArrayOps.java",
    "HsArray.java",
    "StmTxn.java",
    "Linker.java",
    "LinkerCondyBootstrap.java",
    "WiredImage.java",
    "BigNatFastArithShow.java",
    "BigNatOps.java",
    "ForeignPtrOps.java",
)


def _ensure_env() -> dict[str, str]:
    env = dict(os.environ)
    env.setdefault(
        "JAVA_HOME",
        "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3",
    )
    env["PATH"] = str(Path(env["JAVA_HOME"]) / "bin") + os.pathsep + env.get("PATH", "")
    try:
        proc = subprocess.run(
            ["xcrun", "--show-sdk-path"],
            capture_output=True, text=True, timeout=60)
        if proc.returncode == 0 and proc.stdout.strip():
            env.setdefault("SDKROOT", proc.stdout.strip())
    except (OSError, subprocess.SubprocessError):
        pass
    return env


ENV = _ensure_env()


def _git_ok() -> bool:
    if shutil.which("git") is None:
        return False
    proc = subprocess.run(
        ["git", "rev-parse", "--git-dir"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
        env=ENV)
    return proc.returncode == 0


def _base_ref() -> str | None:
    """Parent commit before the Note marker landed (None when unknown).

    Resolves via ``git log --reverse`` WITHOUT ``-n 1`` per the lane
    contract. Returns None (callers skip) when git history is absent.
    """
    if not _git_ok():
        return None
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P",
         "-S", MARKER, "--", str(PROD_THUNK.relative_to(ROOT))],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
        env=ENV)
    if proc.returncode == 0:
        parents = proc.stdout.strip().split()
        if parents:
            return parents[0]
    return "HEAD"


def _show(ref: str, rel: str) -> str | None:
    proc = subprocess.run(
        ["git", "show", "%s:%s" % (ref, rel)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
        env=ENV)
    if proc.returncode != 0:
        return None
    return proc.stdout


def _method_body(text: str, name: str) -> str | None:
    """Extract a Java method body by brace matching from its definition."""
    idx = text.find(name + "(")
    if idx < 0:
        return None
    brace = text.find("{", idx)
    if brace < 0:
        return None
    depth = 0
    for pos in range(brace, len(text)):
        if text[pos] == "{":
            depth += 1
        elif text[pos] == "}":
            depth -= 1
            if depth == 0:
                return text[brace:pos + 1]
    return None


def _note_block(text: str, marker: str) -> str | None:
    """Extract the /* ... */ comment block containing a Note marker."""
    idx = text.find(marker)
    if idx < 0:
        return None
    start = text.rfind("/*", 0, idx)
    end = text.find("*/", idx)
    if start < 0 or end < 0:
        return None
    return text[start:end + 2]


def _lane_text() -> str:
    """The lane's new text: the Note, the new method bodies (production),
    and the whole Java check.

    Scoped so pre-existing file prose cannot trip the mechanism ban:
    only lane-authored text is scanned.
    """
    prod = PROD_THUNK.read_text(encoding="utf-8")
    parts: list[str] = []
    block = _note_block(prod, MARKER)
    if block is not None:
        parts.append(block)
    for name in NEW_METHODS:
        body = _method_body(prod, name)
        if body is not None:
            parts.append(body)
    parts.append(JAVA_CHECK.read_text(encoding="utf-8"))
    return "\n".join(parts)


def _changed_paths() -> list[str]:
    proc = subprocess.run(
        ["git", "status", "--porcelain", "--", "."],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
        env=ENV)
    paths: list[str] = []
    if proc.returncode != 0:
        return paths
    for line in proc.stdout.splitlines():
        line = line.rstrip()
        if not line or len(line) < 4:
            continue
        path = line[3:].strip().strip('"')
        if " -> " in path:
            path = path.split(" -> ", 1)[1].strip()
        paths.append(path)
    return paths


def _java_runs() -> bool:
    if shutil.which("java") is None or shutil.which("javac") is None:
        return False
    try:
        probe = subprocess.run(
            ["java", "-version"], capture_output=True, text=True,
            timeout=60, env=ENV)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _compile_tree(src_root: Path, out_dir: Path, check: Path) -> None:
    """Strict-compile the check plus its RTS sources into out_dir."""
    out_dir.mkdir(parents=True, exist_ok=True)
    build = subprocess.run(
        ["javac", "--release", "25", "-Xlint:all", "-Werror", "-d", str(out_dir),
         "--source-path", str(src_root), str(check)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280,
        env=ENV)
    assert build.returncode == 0, \
        "strict javac failed:\n" + build.stderr[-4000:]


def _run_check(classes: Path, check_class: str, extra_args=()) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["java", "-Xverify:all", *extra_args, "-Xmx1g", "-cp", str(classes), check_class],
        cwd=str(ROOT), capture_output=True, text=True, timeout=180,
        env=ENV)


def _build_post_classes(tmp: Path) -> Path:
    classes = tmp / "post-classes"
    _compile_tree(RTS_SRC, classes, JAVA_CHECK)
    return classes


def _build_pre_classes(tmp: Path) -> Path:
    """Compile the pre-change RTS (HEAD prod files) with the same check.

    Only the tracked production files differ from the worktree; the
    check itself uses stable APIs plus reflection, so it compiles
    against both eras.
    """
    if not _git_ok():
        raise unittest.SkipTest("no git history for pre-change build")
    overlay = tmp / "pre-src"
    shutil.copytree(RTS_SRC, overlay, symlinks=False)
    for rel in OWNED_PROD:
        old = _show("HEAD", rel)
        assert old is not None, "HEAD has no " + rel
        (overlay / Path(rel).relative_to("jvm/rts/src")).write_text(old, encoding="utf-8")
    classes = tmp / "pre-classes"
    _compile_tree(overlay, classes, JAVA_CHECK)
    return classes


def _probe_src(use_fused: bool) -> str:
    """Era-appropriate direct-call probe: no reflection in the timed loop.

    The post-change probe calls the fused ``payloadIfIndirect``
    directly; the pre-change probe (whose tree lacks the method) calls
    the old ``payload`` pair arm directly. A reflective
    ``Method.invoke`` in the loop would dominate both eras and hide the
    one-read saving behind dispatch overhead.
    """
    peek = "tok.payloadIfIndirect()" if use_fused else "tok.payload()"
    return PROBE_SRC_TEMPLATE.replace("__PEEK__", peek)


PROBE_SRC_TEMPLATE = r"""
import ghcjvm.rts.*;
public class FfipAbProbe {
  static final class Body extends Code {
    final Info self;
    final Object value;
    Body(Object v) { value = v; self = Info.thunk(this, 0, "ab-body"); }
    public int run(int l, Fiber f) { f.r[0] = value; return Abi.RETURN; }
    public Info info(int l) { return self; }
  }
  static Con con(long w) {
    return new Con.W1(Info.constructor("Ab", 1, new byte[] {Abi.REP_WORD}), w);
  }
  static Thunk chain(Con leaf, int hops) {
    Thunk[] ts = new Thunk[hops];
    for (int i = 0; i < hops; i++) ts[i] = new Thunk(new Body(leaf).self);
    for (int i = 0; i < hops - 1; i++) ts[i].publish(ts[i + 1]);
    ts[hops - 1].publish(leaf);
    return ts[0];
  }
  public static void main(String[] a) throws Exception {
    String pattern = a[0];
    int iters = Integer.parseInt(a[1]);
    Con leaf = con(7L);
    Thunk head = chain(leaf, 3);
    Thunk tok = chain(leaf, 1);
    Object sink = null;
    for (int i = 0; i < iters; i++) {
      if (pattern.equals("mkname-chase")) sink = StableTable.RUNTIME.mkName(head);
      else if (pattern.equals("peek-token")) sink = __PEEK__;
      else throw new IllegalArgumentException(pattern);
    }
    if (sink == null && iters == -1) System.out.println("unreachable");
    long best = Long.MAX_VALUE;
    for (int r = 0; r < 5; r++) {
      long t0 = System.nanoTime();
      for (int i = 0; i < iters; i++) {
        if (pattern.equals("mkname-chase")) sink = StableTable.RUNTIME.mkName(head);
        else sink = __PEEK__;
      }
      long dt = System.nanoTime() - t0;
      if (dt < best) best = dt;
    }
    double ops = iters * 1e9 / best;
    System.out.println("AB pattern=" + pattern + " iters=" + iters
        + " best_ns=" + best + " ops_per_s=" + ((long) ops));
  }
}
"""


def _compile_probe(tmp: Path, classes: Path, use_fused: bool) -> Path:
    probe_dir = Path("/tmp/ffip-ab-probe")
    probe_dir.mkdir(parents=True, exist_ok=True)
    # One filename (the template's public class name); eras compile
    # sequentially into separate out dirs, so the overwrite is safe.
    src = probe_dir / "FfipAbProbe.java"
    src.write_text(_probe_src(use_fused), encoding="utf-8")
    out = tmp / ("probe-" + classes.name)
    out.mkdir(parents=True, exist_ok=True)
    build = subprocess.run(
        ["javac", "-d", str(out), "-cp", str(classes), str(src)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=120,
        env=ENV)
    assert build.returncode == 0, \
        "probe javac failed:\n" + build.stderr[-2000:]
    return out


def _probe_ops(classes: Path, probe_classes: Path, pattern: str) -> float:
    iters = {"mkname-chase": 200_000, "peek-token": 2_000_000}[pattern]
    cp = str(probe_classes) + os.pathsep + str(classes)
    proc = subprocess.run(
        ["java", "-Dghcjvm.fastRuntime=true", "-Xmx1g", "-cp", cp,
         "FfipAbProbe", pattern, str(iters)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300,
        env=ENV)
    assert proc.returncode == 0, \
        "probe failed (%s):\n%s%s" % (pattern, proc.stdout[-2000:], proc.stderr[-2000:])
    m = re.search(r"ops_per_s=(\d+)", proc.stdout)
    assert m, "no ops_per_s in probe output: " + proc.stdout[-500:]
    return float(m.group(1))


def _probe_ratio(pre: Path, pre_probe: Path, post: Path, post_probe: Path,
                 pattern: str) -> tuple[float, list[float]]:
    """Median of adjacent-pair pre/post round ratios.

    Each round runs the pre fork and the post fork back-to-back, so
    slow host-load drift cancels out of the per-round ratio; the median
    over rounds is robust to an occasional noisy pair. Every fork
    already reports its own best-of-5 steady-state figure.
    """
    ratios: list[float] = []
    for _ in range(3):
        pre_ops = _probe_ops(pre, pre_probe, pattern)
        post_ops = _probe_ops(post, post_probe, pattern)
        ratios.append(post_ops / pre_ops if pre_ops > 0 else 0.0)
    return statistics.median(ratios), ratios


class LaneFiles(unittest.TestCase):
    def test_check_present_with_triad_legs(self) -> None:
        self.assertTrue(JAVA_CHECK.is_file(), "missing check: " + str(JAVA_CHECK))
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in (
                "ThunkFusedIndirectionPeekCheck",
                "INV-RTS-001..004",
                "INV-STACK-001..005",
                "INV-RTS-003",
                "INV-QUAL-006",
                "See Note [Fused Indirection Peek]",
                "perf-rts-caf-ind-p0"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in REG_LEGS + NEG_LEGS + JMM_LEGS:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)
        for frag in POS_FRAGMENTS:
            self.assertIn('"%s"' % frag, check, "lane fragment not pinned: " + frag)
        self.assertIn('"pos." + lane + "', check,
                      "lane-parameterized emission missing")

    def test_notes_defined_once_and_referenced(self) -> None:
        prod = PROD_THUNK.read_text(encoding="utf-8")
        defs = re.findall(r"(?<!See )" + re.escape(MARKER), prod)
        self.assertEqual(len(defs), 1, "Note must be defined exactly once")
        sees = re.findall(r"See\s+" + re.escape(MARKER), prod)
        self.assertGreaterEqual(len(sees), 2, "need See cross-references")
        stable = PROD_STABLE.read_text(encoding="utf-8")
        self.assertIn("See Note [Fused Indirection Peek]", stable,
                      "StableTable must reference the Note")
        check = JAVA_CHECK.read_text(encoding="utf-8")
        check_defs = re.findall(r"(?<!See )" + re.escape(MARKER), check)
        self.assertEqual(len(check_defs), 0,
                         "Note must be defined only in Thunk.java, not the check")
        check_sees = re.findall(r"See\s+" + re.escape(MARKER), check)
        self.assertGreaterEqual(len(check_sees), 1, "need See cross-references")

    def test_zero_special_casing(self) -> None:
        """INV-QUAL-006: no benchmark, symbol, or posture special-casing.

        The lane's verdicts never branch on a string, tag, or info
        name: the new methods contain no benchmark-name literal in any
        executable position.
        """
        lane = _lane_text().lower()
        for token in ("nofib", "criterion", "jmh", "benchmark suite",
                      "specialcase"):
            self.assertNotIn(token, lane, "special-casing token: " + token)
        for name in NEW_METHODS:
            body = _method_body(PROD_THUNK.read_text(encoding="utf-8"), name)
            self.assertIsNotNone(body, "new method missing: " + name)
            assert body is not None
            for token in ("json", "bernoulli", "thread", "ring"):
                self.assertNotIn('"%s' % token, body.lower(),
                                 "name literal in %s" % name)

    def test_owned_files_only(self) -> None:
        """This lane changes only its owned files, never forbidden ones."""
        if not _git_ok():
            raise unittest.SkipTest("no git history; owned-files gate needs status")
        for path in _changed_paths():
            self.assertIn(path, OWNED_PATHS,
                          "lane touched a file outside its scope: " + path)
            base = path.rsplit("/", 1)[-1]
            self.assertNotIn(base, NEVER_EDIT_BASENAMES,
                             "lane touched a forbidden file: " + path)

    def test_canonical_kernels_untouched(self) -> None:
        """INV-TEST-004: benchmarks/suite canonical kernels stay clean."""
        if not _git_ok():
            raise unittest.SkipTest("no git history; kernel gate needs status")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "benchmarks/suite"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60,
            env=ENV)
        self.assertEqual(proc.stdout.strip(), "",
                         "benchmarks/suite must stay untouched:\n" + proc.stdout)


class RegressionAnchor(unittest.TestCase):
    def test_anchors_absent_before_marker_commit(self) -> None:
        """Failing-first pins: the pre-change tree lacks the anchors."""
        base = _base_ref()
        if base is None:
            raise unittest.SkipTest("no git history for anchor pins")
        for rel in OWNED_PROD:
            text = _show(base, rel)
            self.assertIsNotNone(text, "no production file at " + base)
            assert text is not None
            self.assertNotIn("payloadIfIndirect", text,
                             "fused peek already present at %s" % base)
        text = _show(base, str(PROD_THUNK.relative_to(ROOT)))
        assert text is not None
        self.assertNotIn(MARKER, text,
                         "fused Note already present at %s" % base)

    def test_pre_change_check_fails_only_regression_legs(self) -> None:
        """Failing-first live pin: pre-change classes fail the new-shape legs.

        Every pos/neg/jmm leg stays green on the old classes, proving the
        optimization preserves behavior; exactly the six reg legs fail
        (missing fused methods, mkName/peekField still on the old pair).
        """
        self.assertTrue(_java_runs(), "no working java+javac on PATH")
        with tempfile.TemporaryDirectory(prefix="ffip-pre-") as tmp:
            pre = _build_pre_classes(Path(tmp))
            proc = _run_check(pre, CHECK_CLASS)
        self.assertNotEqual(proc.returncode, 0,
                            "pre-change run must fail the regression legs")
        for leg in REG_LEGS:
            self.assertIn("FAIL " + leg, proc.stdout,
                          "regression leg must fail pre-change: " + leg)
        for leg in _runtime_pos() + list(NEG_LEGS) + list(JMM_LEGS):
            self.assertIn("ok " + leg, proc.stdout,
                          "behavior leg must stay green pre-change: " + leg)


class JavaCheckGreen(unittest.TestCase):
    def _assert_green(self, classes: Path, proc, mode: str) -> None:
        del classes
        errmsg = "Java check failed (%s):\n%s%s" % (
            mode, proc.stdout[-4000:], proc.stderr[-4000:])
        self.assertEqual(proc.returncode, 0, errmsg)
        for leg in list(REG_LEGS) + _runtime_pos() + list(NEG_LEGS) + list(JMM_LEGS):
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        self.assertIn("PASS ThunkFusedIndirectionPeekCheck", proc.stdout.splitlines(),
                      "final PASS line missing (%s)" % mode)
        self.assertNotIn("FAIL ", proc.stdout, "FAIL marker present (%s)" % mode)

    def _green_in_mode(self, extra_args, mode: str) -> None:
        self.assertTrue(_java_runs(), "no working java+javac on PATH")
        with tempfile.TemporaryDirectory(prefix="ffip-post-") as tmp:
            post = _build_post_classes(Path(tmp))
            self._assert_green(post, _run_check(post, CHECK_CLASS, extra_args), mode)

    def test_java_check_runs_green_default_mode(self) -> None:
        self._green_in_mode((), "default")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        self._green_in_mode(("-Dghcjvm.fastRuntime=true",), "fastRuntime")


class ExistingChecksGreen(unittest.TestCase):
    """The mission's required checks stay green under -Xverify:all."""

    EXISTING = (
        ("ghcjvm.rts.ThunkCaseReturnOptCheck",
         "jvm/rts/test/ghcjvm/rts/ThunkCaseReturnOptCheck.java",
         "PASS ThunkCaseReturnOptCheck"),
        ("ghcjvm.rts.PapSaturatedEnterDevirtCheck",
         "jvm/rts/test/ghcjvm/rts/PapSaturatedEnterDevirtCheck.java",
         "rts-pap-apply-opt-triad"),
    )

    def test_required_checks_green_verify_all(self) -> None:
        self.assertTrue(_java_runs(), "no working java+javac on PATH")
        with tempfile.TemporaryDirectory(prefix="ffip-existing-") as tmp:
            tmpdir = Path(tmp)
            classes = tmpdir / "classes"
            for check_class, rel, _ in self.EXISTING:
                del check_class
                _compile_tree(RTS_SRC, classes, ROOT / rel)
            for check_class, _, pass_line in self.EXISTING:
                proc = _run_check(classes, check_class)
                self.assertEqual(
                    proc.returncode, 0,
                    "%s failed:\n%s%s" % (check_class, proc.stdout[-4000:],
                                          proc.stderr[-4000:]))
                self.assertIn(pass_line, proc.stdout,
                              "%s PASS line missing" % check_class)
                self.assertNotIn("FAIL ", proc.stdout,
                                 "FAIL marker in %s" % check_class)


class HotspotAB(unittest.TestCase):
    def test_ab_reports_hotspot_rates_pre_vs_post(self) -> None:
        """Report-only A/B probe on the fused operations.

        The triad times the exact hot operations instead of full-suite
        wall runs: stable-name chase over a 3-hop chain
        (makeStableName#) and fused token peeks. Both eras must run
        clean with sane rates; medians and per-round ratios print for
        the record. No wall-clock gate is asserted: adjacent-pair
        medians still swing several-x on this shared host, so a ratio
        gate would be a lottery, not an oracle.
        """
        self.assertTrue(_java_runs(), "no working java+javac on PATH")
        with tempfile.TemporaryDirectory(prefix="ffip-ab-") as tmp:
            tmpdir = Path(tmp)
            post = _build_post_classes(tmpdir)
            pre = _build_pre_classes(tmpdir)
            post_probe = _compile_probe(tmpdir, post, True)
            pre_probe = _compile_probe(tmpdir, pre, False)
            for pattern in AB_PATTERNS:
                ratio, rounds = _probe_ratio(pre, pre_probe, post, post_probe,
                                             pattern)
                print("\nAB %s: median_ratio=%.3f rounds=%s"
                      % (pattern, ratio,
                         " ".join("%.3f" % r for r in rounds)))
                self.assertTrue(all(r > 0 for r in rounds),
                                "probe failed on %s" % pattern)


if __name__ == "__main__":
    unittest.main()
