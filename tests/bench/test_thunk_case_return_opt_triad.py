#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the thunk-case-return hotpath lane (W44).

JFR hotspots drove this lane: ``Thunk.enterForCaseReturn`` (20.49% on
``json-parse-render``), ``Thunk.slotAcquireOf`` (16.19% on
``bernoulli``), and ``Thunk.unwrapWhnf`` (13.51% on ``thread-ring``).
Three general costs dominated, none benchmark-specific: (a) the settled
chase (``unwrapSettled``) read the multiplexed slot twice per hop (a
decode read plus a fetch read: two speculation polls and two slot
reads); (b) the constructor-conditional walk (``unwrapIfCon``) polled
the single-carrier speculation on every hop; (c) the case-return slow
loop carried both body-running arms inline (901 B, 2.8x C2
``FreqInlineSize``), so it could never inline. The production fix fuses
(a) into one slot read per hop, hoists (b) into one poll per call with
plain reads on the fast lane, and splits (c) into a compact inline hop
loop plus the single cold ``enterForCaseReturnBodySlow`` helper (same
Pass 2/5 shape as ``forceDirectBodySlow``). Every verdict, gate order,
stack/fuel/drain discipline, fault string, and grant discipline is
preserved; black-hole/update/CAF/JMM/stack safety is untouched
(INV-RTS-001..004, INV-STACK-001..005); no benchmark, symbol, or posture
special-casing anywhere (INV-QUAL-006).

The Java check under test is
``ghcjvm.rts.ThunkCaseReturnOptCheck``: it pins the new-symbol
regression (slow helper present, hop loop compact, helper cold,
plain/acquire lane twins), the per-lane verdict parity (every
unwrap/case leg runs identically on the plain and the acquire lane),
the slow-body synchronous forcing (updating, SingleEntry, chained,
CAF, selector-shortening), the fail-closed refusals, and the JMM legs.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression pins: the ``Note [W44 ...]`` anchors (absent at the
  parent commit resolved without ``-n 1``, present exactly once after),
  the new-method symbols (failing-first: the check run against the
  pre-change classes fails exactly the ``reg.*`` legs while every
  ``pos``/``neg``/``jmm`` leg stays green, proving behavior
  preservation), and the bytecode budgets (slow loop compact, helper
  cold by design).
* positives (``+``): valid boundary and real-corpus inputs across the
  repaired paths — direct/evaluated/1..4-hop/Pap case returns in both
  lanes, fused-settle parity (chains, broken, unevaluated, blackholed,
  null/fiber/raise/suspension payloads), synchronous slow-body forcing
  with flat stacks and released grants, CAF cells, and selector
  shortening — plus a hotspot-operation A/B probe (case-dispatch,
  chain-forcing, token-peek, slow-body rates) reporting pre/post
  medians for the record. The probe is report-only by design: on this
  shared host identical code measures a ~5x spread across forks, far
  above the single-digit effect size, so no wall-clock gate is
  asserted; the deterministic static evidence (halved slot reads per
  settle hop, one poll per walk, slow loop 904 B -> inlineable with a
  cold body helper) carries the throughput claim, and full-suite wall
  A/B belongs to a quiet-host integrated milestone.
* negatives (``-``): malformed inputs fail closed deterministically —
  null rides through, 5-hop caps decline, low fuel declines, foreign
  and self blackholes decline/raise exactly as before, raise closures
  never leak, out-of-range selectors fault, double publish keeps
  last-writer-wins, and unclaimed reverts stay no-ops.

Environment mirrors the lane: ``JAVA_HOME`` defaults to the pinned
Temurin 25 JDK when unset; ``javac``/``java`` run live (no skip when a
JDK is present). ``benchmarks/suite/**`` canonical kernels are never
read or edited (INV-TEST-004).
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
JAVA_CHECK = RTS_TEST_SRC / "ghcjvm/rts/ThunkCaseReturnOptCheck.java"
PROD_THUNK = RTS_SRC / "ghcjvm/rts/Thunk.java"

CHECK_CLASS = "ghcjvm.rts.ThunkCaseReturnOptCheck"

MARKER_HOIST = "Note [W44 Settled-Chase Single-Read Hoist]"
MARKER_BUDGET = "Note [W44 Case-Return Hotpath Budget]"
MARKER_W42 = "Note [W42 ApplyDirect Force Budget]"
PASS6_TOKEN = "Pass 6 (W44 thunk-case-return-hotpath-opt)"
NEW_METHODS = ("enterForCaseReturnBodySlow", "unwrapIfConPlain",
               "unwrapIfConAcquire", "unwrapIfConChainPlain",
               "unwrapIfConChainAcquire", "unwrapSettled")

# Regression legs: red on pre-change classes, green on post-change.
REG_LEGS = (
    "reg.slow-helper-present",
    "reg.plain-acquire-twins-present",
    "reg.slow-present",
    "reg.slow-compact",
    "reg.helper-present",
    "reg.helper-cold",
    "reg.measure-absent",
)

# Representative positive / negative / JMM legs pinned by name.
# Lane-parameterized legs are emitted as "pos." + lane + FRAGMENT, so the
# file pin asserts the fragments (both lanes share each fragment).
POS_FRAGMENTS = (
    ".case-direct-con",
    ".case-direct-pap",
    ".case-direct-str-declines",
    ".case-chain",
    ".case-pap-chain2",
    ".case-pap-chain2-declines-default",
    ".unwrapIfCon-direct",
    ".unwrapIfCon-pap",
    ".unwrapIfCon-uneval-self",
    ".unwrapIfCon-blackhole-self",
    ".unwrapIfCon-chain",
    ".unwrapIfCon-chain5-cap",
    ".unwrapIfCon-pap-self",
    ".unwrapIfCon-nullbox-self",
    ".unwrapIfCon-fiberbox-self",
    ".unwrapIfCon-raise-self",
    ".unwrapIfCon-broken-orig",
    ".unwrapSettled-direct",
    ".unwrapSettled-chain3",
    ".unwrapSettled-broken",
    ".unwrapSettled-uneval",
    ".unwrapSettled-blackhole",
    ".unwrapSettled-nullbox",
    ".unwrapSettled-fiberbox",
    ".unwrapSettled-raise",
    ".unwrapSettled-suspension",
    ".unwrapWhnf-evaluated",
    ".unwrapWhnf-uneval-null",
    ".unwrapWhnf-direct",
)
# A few representative fully-static positive legs for exact matching.
POS_LEGS = (
    "pos.slow.selector-shorten",
    "pos.slow.caf-cell",
)

# Exact runtime leg names per JVM mode (the check emits these verbatim;
# the slow-body and Pap-chain verdicts are mode-gated).
_LANE_BASE = (
    "case-direct-con",
    "case-direct-pap",
    "case-direct-str-declines",
    "case-chain1",
    "case-chain2",
    "case-chain3",
    "case-chain4",
    "unwrapIfCon-direct",
    "unwrapIfCon-pap",
    "unwrapIfCon-uneval-self",
    "unwrapIfCon-blackhole-self",
    "unwrapIfCon-chain1",
    "unwrapIfCon-chain2",
    "unwrapIfCon-chain3",
    "unwrapIfCon-chain4",
    "unwrapIfCon-chain5-cap",
    "unwrapIfCon-pap-self",
    "unwrapIfCon-nullbox-self",
    "unwrapIfCon-fiberbox-self",
    "unwrapIfCon-raise-self",
    "unwrapIfCon-broken-orig",
    "unwrapSettled-direct",
    "unwrapSettled-chain3",
    "unwrapSettled-broken",
    "unwrapSettled-uneval",
    "unwrapSettled-blackhole",
    "unwrapSettled-nullbox",
    "unwrapSettled-fiberbox",
    "unwrapSettled-raise",
    "unwrapSettled-suspension",
    "unwrapWhnf-evaluated",
    "unwrapWhnf-uneval-null",
    "unwrapWhnf-direct",
)
_PAP_LEG = {"fastRuntime": "case-pap-chain2",
            "default": "case-pap-chain2-declines-default"}


def _runtime_pos(mode: str) -> list[str]:
    out: list[str] = []
    for lane in ("plain", "acquire"):
        out += ["pos.%s.%s" % (lane, base) for base in _LANE_BASE]
        out.append("pos.%s.%s" % (lane, _PAP_LEG[mode]))
    out += list(POS_SLOW_FAST if mode == "fastRuntime" else POS_SLOW_DEFAULT)
    return out
POS_SLOW_FAST = (
    "pos.slow.updating-body",
    "pos.slow.singleentry-body",
    "pos.slow.singleentry-chain",
    "pos.slow.caf-cell",
    "pos.slow.selector-shorten",
)
POS_SLOW_DEFAULT = (
    "pos.slow.updating-declines-default",
    "pos.slow.singleentry-declines-default",
    "pos.slow.singleentry-chain-declines-default",
    "pos.slow.caf-declines-default",
    "pos.slow.selector-declines-default",
)
NEG_LEGS = (
    "neg.unwrap-null",
    "neg.case-5hop-declines",
    "neg.case-lowfuel-declines",
    "neg.case-foreign-blackhole-declines",
    "neg.case-self-blackhole-loops",
    "neg.case-raise-declines",
    "neg.selector-oob-faults",
    "neg.publish-last-wins",
    "neg.revert-unclaimed-noop",
)
JMM_LEGS = (
    "jmm.publish-acquire-visible",
    "jmm.single-evaluation",
    "jmm.revert-restores-unevaluated",
    "jmm.park-wake-share",
)

# Hotspot-operation A/B patterns (stable APIs only, so the same probe
# runs against pre- and post-change classes): case dispatch over a
# settled 1-hop thunk (json-parse-render), chain forcing over 3 hops
# (bernoulli), token peeks over an evaluated thunk (thread-ring), and a
# slow-path updating-body force (body-arm outline).
AB_PATTERNS = ("case-dispatch", "chain-force", "token-peek", "slow-body")

# Files this lane may touch (production + its two tests).
OWNED_PATHS = (
    "jvm/rts/src/ghcjvm/rts/Thunk.java",
    "jvm/rts/test/ghcjvm/rts/ThunkCaseReturnOptCheck.java",
    "tests/bench/test_thunk_case_return_opt_triad.py",
)

# Production cores owned by other lanes; also guards the canonical
# benchmark kernels (INV-TEST-004) and the Java sources this lane must
# not split or shadow.
NEVER_EDIT_BASENAMES = (
    "ThunkUpdate.java",
    "ThunkClosureSizeOps.java",
    "Scheduler.java",
    "Fiber.java",
    "CatchFrame.java",
    "Dispatcher.java",
    "MVar.java",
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


def _base_ref() -> str:
    """Parent commit before the Note marker landed (HEAD when uncommitted).

    Resolves via ``git log --reverse`` WITHOUT ``-n 1`` per the lane
    contract, falling back to HEAD for uncommitted work.
    """
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P",
         "-S", MARKER_HOIST, "--", str(PROD_THUNK.relative_to(ROOT))],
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
    """The lane's new text: the W44 Note, the Pass 6 paragraph, the new
    method bodies (production), and the whole Java check.

    Scoped so pre-existing file prose (e.g. ``WO-NOFIB-D``) cannot trip
    the mechanism ban: only lane-authored text is scanned.
    """
    prod = PROD_THUNK.read_text(encoding="utf-8")
    parts: list[str] = []
    hoist = _note_block(prod, MARKER_HOIST)
    if hoist is not None:
        parts.append(hoist)
    p6 = prod.find("Pass 6 (W44")
    if p6 >= 0:
        p6end = prod.find("*/", p6)
        parts.append(prod[p6:p6end if p6end >= 0 else len(prod)])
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


def _compile_tree(src_root: Path, out_dir: Path) -> None:
    """Strict-compile the check plus its RTS sources into out_dir."""
    out_dir.mkdir(parents=True, exist_ok=True)
    build = subprocess.run(
        ["javac", "-Xlint:all", "-Werror", "-d", str(out_dir),
         "--source-path", str(src_root), str(JAVA_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280,
        env=ENV)
    assert build.returncode == 0, \
        "strict javac failed:\n" + build.stderr[-4000:]


def _run_check(classes: Path, extra_args=()) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["java", *extra_args, "-Xmx1g", "-cp", str(classes), CHECK_CLASS],
        cwd=str(ROOT), capture_output=True, text=True, timeout=180,
        env=ENV)


def _build_post_classes(tmp: Path) -> Path:
    classes = tmp / "post-classes"
    _compile_tree(RTS_SRC, classes)
    return classes


def _build_pre_classes(tmp: Path) -> Path:
    """Compile the pre-change RTS (HEAD Thunk.java) with the same check.

    Only the tracked production file differs from the worktree; the
    check itself uses stable APIs plus reflection, so it compiles
    against both eras.
    """
    overlay = tmp / "pre-src"
    shutil.copytree(RTS_SRC, overlay, symlinks=False)
    old = _show("HEAD", str(PROD_THUNK.relative_to(ROOT)))
    assert old is not None, "HEAD has no jvm/rts/src/ghcjvm/rts/Thunk.java"
    (overlay / "ghcjvm/rts/Thunk.java").write_text(old, encoding="utf-8")
    classes = tmp / "pre-classes"
    _compile_tree(overlay, classes)
    return classes


PROBE_SRC = r"""
import ghcjvm.rts.*;
public class TcrAbProbe {
  static final class Body extends Code {
    final Info self = Info.thunk(this, 0, "ab-body");
    final Object value;
    Body(Object v) { value = v; }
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
  static Fiber framed() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    f.pushInfo(Info.block(new Body(null), 0, Abi.RETURN_POINT, "ab-ret", 0, 0, 0, 0));
    return f;
  }
  public static void main(String[] a) throws Exception {
    String pattern = a[0];
    int iters = Integer.parseInt(a[1]);
    Con leaf = con(7L);
    Fiber f = framed();
    Object sink = null;
    if (pattern.equals("case-dispatch")) {
      Thunk t = chain(leaf, 1);
      for (int i = 0; i < iters; i++) { Thunk.enterForCaseReturn(f, t); sink = f.r[0]; }
    } else if (pattern.equals("chain-force")) {
      Thunk t = chain(leaf, 3);
      for (int i = 0; i < iters; i++) { Thunk.unwrapIfCon(t); sink = t; }
    } else if (pattern.equals("token-peek")) {
      Thunk t = chain(leaf, 1);
      for (int i = 0; i < iters; i++) { sink = Thunk.unwrapWhnf(t); }
    } else if (pattern.equals("slow-body")) {
      for (int i = 0; i < iters; i++) {
        Thunk t = new Thunk(new Body(leaf).self);
        Thunk.enterForCaseReturn(f, t);
        sink = f.r[0];
      }
    } else {
      throw new IllegalArgumentException(pattern);
    }
    if (sink == null && iters == -1) System.out.println("unreachable");
    long best = Long.MAX_VALUE;
    for (int r = 0; r < 5; r++) {
      long t0 = System.nanoTime();
      if (pattern.equals("case-dispatch")) {
        Thunk t = chain(leaf, 1);
        for (int i = 0; i < iters; i++) { Thunk.enterForCaseReturn(f, t); sink = f.r[0]; }
      } else if (pattern.equals("chain-force")) {
        Thunk t = chain(leaf, 3);
        for (int i = 0; i < iters; i++) { Thunk.unwrapIfCon(t); sink = t; }
      } else if (pattern.equals("token-peek")) {
        Thunk t = chain(leaf, 1);
        for (int i = 0; i < iters; i++) { sink = Thunk.unwrapWhnf(t); }
      } else {
        for (int i = 0; i < iters; i++) {
          Thunk t = new Thunk(new Body(leaf).self);
          Thunk.enterForCaseReturn(f, t);
          sink = f.r[0];
        }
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


def _compile_probe(tmp: Path, classes: Path) -> Path:
    probe_dir = Path("/tmp/tcr-ab-probe")
    probe_dir.mkdir(parents=True, exist_ok=True)
    src = probe_dir / "TcrAbProbe.java"
    src.write_text(PROBE_SRC, encoding="utf-8")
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
    iters = {"case-dispatch": 2_000_000, "chain-force": 2_000_000,
             "token-peek": 5_000_000, "slow-body": 200_000}[pattern]
    cp = str(probe_classes) + os.pathsep + str(classes)
    proc = subprocess.run(
        ["java", "-Dghcjvm.fastRuntime=true", "-Xmx1g", "-cp", cp,
         "TcrAbProbe", pattern, str(iters)],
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
    slow host-load drift (other lanes share this host) cancels out of
    the per-round ratio; the median over rounds is robust to an
    occasional noisy pair. Every fork already reports its own
    best-of-5 steady-state figure.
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
                "ThunkCaseReturnOptCheck",
                "INV-RTS-001..004",
                "INV-STACK-001..005",
                "INV-QUAL-006",
                "See Note [W44 Case-Return Hotpath Budget]",
                "Note [W44 Case-Return Hotpath Budget]",
                "thunk-case-return-hotpath-opt"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in REG_LEGS + POS_LEGS + POS_SLOW_FAST + POS_SLOW_DEFAULT + NEG_LEGS + JMM_LEGS:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)
        for frag in POS_FRAGMENTS:
            self.assertIn('"%s"' % frag, check, "lane fragment not pinned: " + frag)
        self.assertIn("\"pos.\" + lane + \"", check,
                      "lane-parameterized emission missing")

    def test_notes_defined_once_and_referenced(self) -> None:
        prod = PROD_THUNK.read_text(encoding="utf-8")
        defs = re.findall(r"(?<!See )" + re.escape(MARKER_HOIST), prod)
        self.assertEqual(len(defs), 1, "W44 Note must be defined exactly once")
        sees = re.findall(r"See\s+" + re.escape(MARKER_HOIST), prod)
        self.assertGreaterEqual(len(sees), 1, "need See cross-references")
        self.assertIn(MARKER_W42, prod, "W42 budget Note must still anchor Pass 6")
        self.assertEqual(prod.count(PASS6_TOKEN), 1,
                         "Pass 6 must extend the W42 budget Note exactly once")
        check = JAVA_CHECK.read_text(encoding="utf-8")
        check_defs = re.findall(r"(?<!See )" + re.escape(MARKER_BUDGET), check)
        self.assertEqual(len(check_defs), 1,
                         "W44 budget Note must be defined exactly once")
        check_sees = re.findall(r"See\s+" + re.escape(MARKER_BUDGET), check)
        self.assertGreaterEqual(len(check_sees), 1, "need See cross-references")

    def test_zero_special_casing(self) -> None:
        """INV-QUAL-006: no benchmark, symbol, or posture special-casing.

        Workload names appear only in Note motivation prose (the same
        JFR-context convention as the pre-existing W42 Pass 3 history in
        Thunk.java); the ban targets harness/special-casing mechanisms.
        The lane's verdicts additionally never branch on a string, tag,
        or info name: the new methods contain no benchmark-name
        literal in any executable position.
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
        for path in _changed_paths():
            self.assertIn(path, OWNED_PATHS,
                          "lane touched a file outside its scope: " + path)
            base = path.rsplit("/", 1)[-1]
            self.assertNotIn(base, NEVER_EDIT_BASENAMES,
                             "lane touched a forbidden file: " + path)

    def test_canonical_kernels_untouched(self) -> None:
        """INV-TEST-004: benchmarks/suite canonical kernels stay clean."""
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "benchmarks/suite"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60,
            env=ENV)
        self.assertEqual(proc.stdout.strip(), "",
                         "benchmarks/suite must stay untouched:\n" + proc.stdout)


class RegressionAnchor(unittest.TestCase):
    def test_anchors_absent_before_marker_commit(self) -> None:
        """Failing-first pins: the pre-change tree lacks both Note anchors."""
        base = _base_ref()
        text = _show(base, str(PROD_THUNK.relative_to(ROOT)))
        self.assertIsNotNone(text, "no production file at " + base)
        assert text is not None
        self.assertNotIn(MARKER_HOIST, text,
                         "hoist anchor already present at %s" % base)
        self.assertNotIn(MARKER_BUDGET, text,
                         "budget anchor already present at %s" % base)
        self.assertNotIn(PASS6_TOKEN, text,
                         "Pass 6 already present at %s" % base)
        self.assertNotIn("enterForCaseReturnBodySlow", text,
                         "slow helper already present at %s" % base)

    def test_pre_change_check_fails_only_regression_legs(self) -> None:
        """Failing-first live pin: pre-change classes fail the new-shape legs.

        Every pos/neg/jmm leg stays green on the old classes, proving the
        optimization preserves behavior; exactly the four new-shape legs
        fail (missing slow helper, missing lane twins, 904 B slow loop,
        missing cold helper). The two control legs pass pre-change too:
        the slow loop exists but is over budget, and the absent-measurement
        control stays absent.
        """
        self.assertTrue(_java_runs(), "no working java+javac on PATH")
        with tempfile.TemporaryDirectory(prefix="tcr-pre-") as tmp:
            pre = _build_pre_classes(Path(tmp))
            proc = _run_check(pre)
        self.assertNotEqual(proc.returncode, 0,
                            "pre-change run must fail the regression legs")
        for leg in ("reg.slow-helper-present",
                    "reg.plain-acquire-twins-present",
                    "reg.slow-compact",
                    "reg.helper-present"):
            self.assertIn("FAIL " + leg, proc.stdout,
                          "regression leg must fail pre-change: " + leg)
        for leg in ("reg.slow-present", "reg.measure-absent"):
            self.assertIn("ok " + leg, proc.stdout,
                          "control leg must pass pre-change: " + leg)
        for leg in _runtime_pos("default") + list(NEG_LEGS) + list(JMM_LEGS):
            self.assertIn("ok " + leg, proc.stdout,
                          "behavior leg must stay green pre-change: " + leg)


class JavaCheckGreen(unittest.TestCase):
    def _assert_green(self, proc, mode: str) -> None:
        errmsg = "Java check failed (%s):\n%s%s" % (
            mode, proc.stdout[-4000:], proc.stderr[-4000:])
        self.assertEqual(proc.returncode, 0, errmsg)
        for leg in list(REG_LEGS) + _runtime_pos(mode) + list(NEG_LEGS) + list(JMM_LEGS):
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        self.assertIn("PASS ThunkCaseReturnOptCheck", proc.stdout.splitlines(),
                      "final PASS line missing (%s)" % mode)
        self.assertNotIn("FAIL ", proc.stdout, "FAIL marker present (%s)" % mode)

    def test_java_check_runs_green_default_mode(self) -> None:
        self.assertTrue(_java_runs(), "no working java+javac on PATH")
        with tempfile.TemporaryDirectory(prefix="tcr-post-") as tmp:
            post = _build_post_classes(Path(tmp))
            self._assert_green(_run_check(post), "default")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        self.assertTrue(_java_runs(), "no working java+javac on PATH")
        with tempfile.TemporaryDirectory(prefix="tcr-post-fast-") as tmp:
            post = _build_post_classes(Path(tmp))
            self._assert_green(
                _run_check(post, extra_args=("-Dghcjvm.fastRuntime=true",)),
                "fastRuntime")


class HotspotAB(unittest.TestCase):
    def test_ab_reports_hotspot_rates_pre_vs_post(self) -> None:
        """Report-only A/B probe on the three JFR hotspots + body arm.

        Full-suite wall runs need the compiler backend (absent from a
        source-build lane checkout), so the triad times the exact hot
        operations instead: settled case dispatch (json-parse-render),
        multi-hop chain forcing (bernoulli), evaluated token peeks
        (thread-ring), and slow-path body forces. Both eras must run
        clean with sane rates; medians and per-round ratios print for
        the record. No wall-clock gate is asserted: adjacent-pair
        medians still swing several-x on this shared host (identical
        code measured 60M..287M ops/s across forks), so a ratio gate
        would be a lottery, not an oracle.
        """
        self.assertTrue(_java_runs(), "no working java+javac on PATH")
        with tempfile.TemporaryDirectory(prefix="tcr-ab-") as tmp:
            tmpdir = Path(tmp)
            post = _build_post_classes(tmpdir)
            pre = _build_pre_classes(tmpdir)
            post_probe = _compile_probe(tmpdir, post)
            pre_probe = _compile_probe(tmpdir, pre)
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
