#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Perf B3 CAF bootstrap + fork/kill/raise lane (P0).

Genuine hot-path waste: :meth:`KillThreadOps.killThread` — the hottest entry
in the fork/kill/raise seam, on every ``throwTo`` round — carried 453B of
``Code`` (over the 325B C2 ``FreqInlineSize`` budget) because all eight loud
refusal builders (four with string concatenation), the
holder/canonical/unknown resolution (with its exception table), and the whole
cross-scheduler park gate lived inline in the hot body. The repair (lane files
only) outlines the cold refusals, the canonical-target resolution, and the
cross-scheduler park into out-of-line helpers behind ``Note [Kill Cold
Refusal and Cross-Scheduler Outlining]``; the hot body keeps only the null
guards, the scheduler-identity split, the fiber-private USER-wrapper reuse,
and the two same-scheduler acknowledgement maps, with byte-identical
exception types, messages, check order, and ``throwTo`` semantics. CAF
sealing, fork spawning, raise wrapping, and raise-resume transitions are
unchanged (``INV-RTS-001..004``, ``INV-STACK-001..004``; no benchmark,
symbol, or posture special-casing anywhere, INV-QUAL-006).

The Java check under test is ``ghcjvm.rts.PerfCafForkB3Check``: it pins the
new-symbol regression (cold helpers present with exact signatures, hot
``killThread`` ``Code`` ``<= 325``B, zero ``invokedynamic`` on the hot body —
all failing-first: the check run against the pre-change classes fails exactly
the ``reg.*`` legs while every ``pos``/``neg``/``jmm`` leg stays green,
proving behavior preservation), the valid boundary inputs across the repaired
paths, the fail-closed refusals with byte-identical messages, and the JMM
legs.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression pins: the ``Note`` anchor (absent at the parent commit
  resolved without ``-n 1``, present exactly once after), the new cold-helper
  symbols, the static gates (every lane method ``Code`` length ``<= 325``B,
  zero string concatenation on the hot ``killThread`` path, confinement of
  concatenation to the cold builders, hot-body call shape), and the
  failing-first run described above;
* positives (``+``): valid boundary inputs across the repaired paths —
  CAF evaluate-once/reset/re-seal/raise-never-seals/flush, fork and forkOn
  spawn, self-kill raise, dead-target no-op, cross-fiber park/dead-ack wake,
  interruptible-park sync delivery, USER carrier identity and wrapper reuse,
  armed raise-resume transition — plus a hotspot-operation A/B probe
  (dead-target kill, fork spawn) reporting pre/post medians for the record.
  The probe is report-only by design: on this shared host identical code
  measures multi-x spread across forks, far above the single-digit effect
  size, so no wall-clock gate is asserted; the deterministic static evidence
  (hot ``killThread`` 453B to 244B, four concatenations and the exception
  table out of the hot body) carries the throughput claim;
* negatives (``-``): null/non-holder/unknown/non-canonical/
  scheduler-unknown/cross-scheduler/continuation refusal legs with
  byte-identical messages, fork/entry/guard/raise-resume/missing-cell
  refusals;
* JMM: single published value under seal races, reset visibility, seal
  visibility after the batched fence.

Environment mirrors the lane: ``JAVA_HOME`` defaults to the pinned Temurin
25 JDK when unset; ``javac``/``java`` run live (no skip when a JDK is
present). ``benchmarks/suite/**`` canonical kernels are never read or edited
(INV-TEST-004). Git-dependent regression legs skip cleanly when the checkout
has no git history.
"""

from __future__ import annotations

import os
import re
import shutil
import statistics
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST_SRC = ROOT / "jvm/rts/test"
JAVA_CHECK = RTS_TEST_SRC / "ghcjvm/rts/PerfCafForkB3Check.java"
PROD_BOOT = RTS_SRC / "ghcjvm/rts/CafBootstrap.java"
PROD_ENTRY = RTS_SRC / "ghcjvm/rts/CafEntryOps.java"
PROD_REG = RTS_SRC / "ghcjvm/rts/CafRegistry.java"
PROD_FORK = RTS_SRC / "ghcjvm/rts/ForkOps.java"
PROD_KILL = RTS_SRC / "ghcjvm/rts/KillThreadOps.java"
PROD_RAISE = RTS_SRC / "ghcjvm/rts/RaiseOps.java"
PROD_RESUME = RTS_SRC / "ghcjvm/rts/RaiseResume.java"

CHECK_CLASS = "ghcjvm.rts.PerfCafForkB3Check"

SIZE_BUDGET = 325

NOTES = (
    "Kill Cold Refusal and Cross-Scheduler Outlining",
)

# Regression legs: red on pre-change classes, green on post-change.
REG_LEGS = (
    "reg.kill-cold-outlined",
    "reg.kill-hot-compact",
    "reg.kill-hot-zero-indy",
)
POS_LEGS = (
    "pos.caf-evaluate-once",
    "pos.caf-reset-reseal",
    "pos.caf-raise-never-seals",
    "pos.caf-flush-batched",
    "pos.fork-spawn",
    "pos.fork-on-cpu",
    "pos.kill-self-raise",
    "pos.kill-dead-noop",
    "pos.kill-cross-block-dead-ack",
    "pos.kill-interruptible-sync",
    "pos.raise-user-carrier",
    "pos.raise-resume-armed",
)
NEG_LEGS = (
    "neg.kill-null-sender",
    "neg.kill-null-holder",
    "neg.kill-null-exception",
    "neg.kill-string-holder",
    "neg.kill-fiber-holder",
    "neg.kill-unknown-thread",
    "neg.kill-unknown-sender-pristine",
    "neg.kill-non-canonical",
    "neg.kill-scheduler-unknown",
    "neg.kill-cross-scheduler",
    "neg.kill-cross-scheduler-pristine",
    "neg.kill-missing-continuation",
    "neg.kill-missing-continuation-pristine",
    "neg.kill-self-no-continuation-raise",
    "neg.fork-null-parent",
    "neg.fork-null-action",
    "neg.entry-non-thunk",
    "neg.entry-null-cell",
    "neg.guard-refuses-non-action",
    "neg.raise-resume-unarmed",
    "neg.caf-missing-cell",
)
JMM_LEGS = (
    "jmm.seal-published-once",
    "jmm.reset-visibility",
    "jmm.flush-seal-visible",
)

# Hotspot-operation A/B patterns (stable APIs only, so the same probe runs
# against both eras): dead-target kills (guard/canonical/split/ack fast
# path) and fork spawns.
AB_PATTERNS = ("dead-kill", "fork-spawn")

# Production files this lane owns (reverted for the pre-change build); the
# Java check and this triad complete the lane.
OWNED_PATHS = (
    "jvm/rts/src/ghcjvm/rts/CafBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/CafEntryOps.java",
    "jvm/rts/src/ghcjvm/rts/CafRegistry.java",
    "jvm/rts/src/ghcjvm/rts/ForkOps.java",
    "jvm/rts/src/ghcjvm/rts/KillThreadOps.java",
    "jvm/rts/src/ghcjvm/rts/RaiseOps.java",
    "jvm/rts/src/ghcjvm/rts/RaiseResume.java",
    "jvm/rts/test/ghcjvm/rts/PerfCafForkB3Check.java",
    "tests/bench/test_perf_caf_fork_b3_triad.py",
)
OWNED_PROD = (
    "jvm/rts/src/ghcjvm/rts/CafBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/CafEntryOps.java",
    "jvm/rts/src/ghcjvm/rts/CafRegistry.java",
    "jvm/rts/src/ghcjvm/rts/ForkOps.java",
    "jvm/rts/src/ghcjvm/rts/KillThreadOps.java",
    "jvm/rts/src/ghcjvm/rts/RaiseOps.java",
    "jvm/rts/src/ghcjvm/rts/RaiseResume.java",
)

# Production cores owned by other lanes or forbidden to this lane; also
# guards the canonical benchmark kernels (INV-TEST-004).
NEVER_EDIT_BASENAMES = (
    "ByteArray.java",
    "ByteArrayOps.java",
    "ByteArrayAddrCopyOps.java",
    "ByteArrayPointerOps.java",
    "ByteArrayVecMemSeam.java",
    "Scheduler.java",
    "Capability.java",
    "Fiber.java",
    "Thunk.java",
    "StmTxn.java",
    "MVar.java",
    "MVarOps.java",
    "StmOps.java",
    "Codegen.java",
)
NEVER_EDIT_PREFIXES = ("benchmarks/suite/",)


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
         "-S", "Note [Kill Cold Refusal and Cross-Scheduler Outlining]",
         "--", "jvm/rts/src/ghcjvm/rts/KillThreadOps.java"],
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


def _run_check(classes: Path, check_class: str, extra_args=()) -> "subprocess.CompletedProcess[str]":
    return subprocess.run(
        ["java", "-Xverify:all", *extra_args, "-Xmx1g", "-cp", str(classes), check_class],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300,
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
    ref = _base_ref() or "HEAD"
    for rel in OWNED_PROD:
        old = _show(ref, rel)
        assert old is not None, "%s has no %s" % (ref, rel)
        (overlay / Path(rel).relative_to("jvm/rts/src")).write_text(old, encoding="utf-8")
    classes = tmp / "pre-classes"
    _compile_tree(overlay, classes, JAVA_CHECK)
    return classes


def _legs_of(output: str, prefix: str) -> set[str]:
    found: set[str] = set()
    for line in output.splitlines():
        m = re.match(r"^(?:ok|FAIL) (\S+?)(?::|\s*$)", line.strip())
        if m and m.group(1).startswith(prefix):
            found.add(m.group(1))
    return found


def _failures_of(output: str) -> set[str]:
    return {m.group(1) for m in
            (re.match(r"^FAIL (\S+?)(?::|\s|$)", line.strip())
             for line in output.splitlines()) if m}


# ---------------------------------------------------------------- class bytes

def _parse_methods(class_file: Path) -> dict[str, int | None]:
    """Map method name to Code code_length (None when abstract/no Code)."""
    d = class_file.read_bytes()
    assert d[:4] == b"\xca\xfe\xba\xbe", class_file
    pos = 8
    n = int.from_bytes(d[pos:pos + 2], "big"); pos += 2
    cp: list = [None] * n
    i = 1
    while i < n:
        tag = d[pos]; pos += 1
        if tag == 1:
            ln = int.from_bytes(d[pos:pos + 2], "big"); pos += 2
            cp[i] = d[pos:pos + ln].decode("utf-8", "replace"); pos += ln
        elif tag in (7, 8, 16, 19, 20):
            pos += 2
        elif tag == 15:
            pos += 3
        elif tag in (9, 10, 11, 12, 17, 18):
            pos += 4
        elif tag in (3, 4):
            pos += 4
        elif tag in (5, 6):
            pos += 8; i += 1
        else:
            raise ValueError((class_file, tag, pos))
        i += 1
    pos += 6
    ni = int.from_bytes(d[pos:pos + 2], "big"); pos += 2 + 2 * ni
    nf = int.from_bytes(d[pos:pos + 2], "big"); pos += 2
    for _ in range(nf):
        pos += 6
        na = int.from_bytes(d[pos:pos + 2], "big"); pos += 2
        for _ in range(na):
            al = int.from_bytes(d[pos + 2:pos + 6], "big"); pos += 6 + al
    nm = int.from_bytes(d[pos:pos + 2], "big"); pos += 2
    out: dict[str, int | None] = {}
    for _ in range(nm):
        name = cp[int.from_bytes(d[pos + 2:pos + 4], "big")]; pos += 6
        na = int.from_bytes(d[pos:pos + 2], "big"); pos += 2
        clen: int | None = None
        for _ in range(na):
            an = cp[int.from_bytes(d[pos:pos + 2], "big")]
            al = int.from_bytes(d[pos + 2:pos + 6], "big")
            if an == "Code":
                clen = int.from_bytes(d[pos + 6 + 4:pos + 6 + 8], "big")
            pos += 6 + al
        out[name] = clen
    return out


_JAVAP_CACHE: dict[str, str] = {}


def _javap_block(classes: Path, cls: str, method: str) -> str:
    """Disassembly block of one method via javap (cached per class)."""
    if cls not in _JAVAP_CACHE:
        proc = subprocess.run(
            ["javap", "-c", "-p", "-cp", str(classes), cls],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120,
            env=ENV)
        assert proc.returncode == 0, "javap failed for " + cls
        _JAVAP_CACHE[cls] = proc.stdout
    out = _JAVAP_CACHE[cls]
    if method == "<init>":
        # javap prints constructors as ClassName(...), never <init>(...).
        want = r"  .*%s\(.*;" % re.escape(cls.split(".")[-1].split("$")[0])
    else:
        # No closing-paren anchor: throws-signatures end "...Error;", and
        # a literal name-plus-paren cannot false-match sibling overloads
        # (refuseArg vs refuseUnknown, badAck vs badSelfAck share no exact
        # name-plus-paren prefix with each other).
        want = r"  .*?%s\(.*;" % re.escape(method)
    rx = re.compile(want)
    blocks = re.split(r"\n(?=  (?:public|private|protected|static|final|\S))", out)
    for block in blocks:
        if rx.match(block.split("\n")[0]):
            return block
    raise AssertionError("no javap block for %s#%s" % (cls, method))


# ------------------------------------------------------------------- A/B probe

PROBE_SRC = r"""
package ghcjvm.rts;
public class CafForkB3AbProbe {
  static Info cont() {
    Code c = new Code() {
      public int run(int l, Fiber f) { return Abi.DONE; }
      public Info info(int l) { return Info.block(this, 0, Abi.RETURN_POINT, "ab-cont", 0, 0, 0, 0); }
    };
    return Info.block(c, 0, Abi.RETURN_POINT, "ab-cont", 0, 0, 0, 0);
  }
  public static void main(String[] a) throws Throwable {
    String pattern = a[0];
    int n = Integer.parseInt(a[1]);
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      if (pattern.equals("dead-kill")) {
        Fiber t = s.newFiber(0);
        ThreadId tid = ThreadId.forFiber(t);
        t.state = FiberState.DONE;
        Fiber snd = s.newFiber(0);
        snd.next = cont();
        Object payload = "ab-dead";
        long best = Long.MAX_VALUE;
        for (int r = 0; r < 5; r++) {
          long t0 = System.nanoTime();
          for (int i = 0; i < n; i++)
            KillThreadOps.killThread(snd, tid, payload);
          long dt = System.nanoTime() - t0;
          if (dt < best) best = dt;
        }
        System.out.println("AB pattern=dead-kill n=" + n
            + " best_ns=" + best + " ops_per_s=" + ((long) (n * 1e9 / best)));
      } else if (pattern.equals("fork-spawn")) {
        Fiber parent = s.newFiber(0);
        Object action = new Object();
        long best = Long.MAX_VALUE;
        for (int r = 0; r < 5; r++) {
          long t0 = System.nanoTime();
          for (int i = 0; i < n; i++)
            ForkOps.fork(parent, action);
          long dt = System.nanoTime() - t0;
          if (dt < best) best = dt;
        }
        System.out.println("AB pattern=fork-spawn n=" + n
            + " best_ns=" + best + " ops_per_s=" + ((long) (n * 1e9 / best)));
      } else {
        throw new IllegalArgumentException(pattern);
      }
    } finally {
      s.unbindCarrier(0);
    }
  }
}
"""


def _compile_probe(tmp: Path, classes: Path, tag: str) -> Path:
    probe_dir = Path("/tmp/cafforkb3-ab-probe")
    probe_dir.mkdir(parents=True, exist_ok=True)
    src = probe_dir / "CafForkB3AbProbe.java"
    src.write_text(PROBE_SRC, encoding="utf-8")
    out = tmp / ("probe-" + tag)
    out.mkdir(parents=True, exist_ok=True)
    build = subprocess.run(
        ["javac", "-d", str(out), "-cp", str(classes), str(src)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=120,
        env=ENV)
    assert build.returncode == 0, \
        "probe javac failed:\n" + build.stderr[-2000:]
    return out


def _probe_ops(classes: Path, probe_classes: Path, pattern: str, round_ix: int) -> float:
    iters = {"dead-kill": 20000, "fork-spawn": 5000}[pattern]
    cp = str(probe_classes) + os.pathsep + str(classes)
    proc = subprocess.run(
        ["java", "-Xmx1g", "-cp", cp,
         "ghcjvm.rts.CafForkB3AbProbe", pattern, str(iters), str(round_ix)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300,
        env=ENV)
    assert proc.returncode == 0, \
        "probe failed (%s):\n%s%s" % (pattern, proc.stdout[-2000:], proc.stderr[-2000:])
    m = re.search(r"ops_per_s=(\d+)", proc.stdout)
    assert m, "no ops_per_s in probe output: " + proc.stdout[-500:]
    return float(m.group(1))


def _probe_ratio(pre: Path, pre_probe: Path, post: Path, post_probe: Path,
                 pattern: str) -> "tuple[float, list[float]]":
    """Median of adjacent-pair pre/post round ratios.

    Each round runs the pre fork and the post fork back-to-back, so
    slow host-load drift cancels out of the per-round ratio; the median
    over rounds is robust to an occasional noisy pair. Every fork
    already reports its own best-of-5 steady-state figure.
    """
    ratios: list[float] = []
    for rnd in range(3):
        pre_ops = _probe_ops(pre, pre_probe, pattern, rnd)
        post_ops = _probe_ops(post, post_probe, pattern, rnd)
        ratios.append(post_ops / pre_ops if pre_ops > 0 else 0.0)
    return statistics.median(ratios), ratios


class LaneFiles(unittest.TestCase):
    def test_check_present_with_triad_legs(self) -> None:
        self.assertTrue(JAVA_CHECK.is_file(), "missing check: " + str(JAVA_CHECK))
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in (
                "PerfCafForkB3Check",
                "INV-RTS-001..004",
                "INV-STACK-001..005",
                "INV-RTS-003",
                "INV-RTS-002",
                "INV-QUAL-006",
                "perf-caf-fork-b3"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in REG_LEGS + POS_LEGS + NEG_LEGS + JMM_LEGS:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)

    def test_notes_defined_once_and_referenced(self) -> None:
        texts = {
            "CafBootstrap.java": PROD_BOOT.read_text(encoding="utf-8"),
            "CafRegistry.java": PROD_REG.read_text(encoding="utf-8"),
            "CafEntryOps.java": PROD_ENTRY.read_text(encoding="utf-8"),
            "ForkOps.java": PROD_FORK.read_text(encoding="utf-8"),
            "KillThreadOps.java": PROD_KILL.read_text(encoding="utf-8"),
            "RaiseOps.java": PROD_RAISE.read_text(encoding="utf-8"),
            "RaiseResume.java": PROD_RESUME.read_text(encoding="utf-8"),
        }
        for note in NOTES:
            definers = [name for name, text in texts.items()
                        if ("Note [%s]" % note) in text]
            self.assertEqual(len(definers), 1,
                             "Note [%s] must be defined exactly once, found in %s"
                             % (note, definers))
            total_see = sum(text.count("See Note [%s]" % note) for text in texts.values())
            self.assertGreaterEqual(
                total_see, 1, "Note [%s] has no See reference" % note)

    def test_no_forbidden_edits(self) -> None:
        if not _git_ok():
            self.skipTest("no git history for change guard")
        for path in _changed_paths():
            base = Path(path).name
            self.assertNotIn(
                base, NEVER_EDIT_BASENAMES,
                "lane must not edit forbidden core: " + path)
            for prefix in NEVER_EDIT_PREFIXES:
                self.assertFalse(
                    path.startswith(prefix),
                    "lane must not touch canonical kernels: " + path)

    def test_no_new_flags(self) -> None:
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=180,
            env=ENV)
        self.assertEqual(
            proc.returncode, 0,
            "flag-sprawl audit must stay green:\n%s\n%s"
            % (proc.stdout[-2000:], proc.stderr[-2000:]))


class StaticGates(unittest.TestCase):
    """Deterministic static pins over the post-change classes."""

    OWNED_CLASSES = (
        "ghcjvm.rts.CafBootstrap",
        "ghcjvm.rts.CafBootstrap$CafSite",
        "ghcjvm.rts.CafRegistry",
        "ghcjvm.rts.CafEntryOps",
        "ghcjvm.rts.CafEntryOps$Entry",
        "ghcjvm.rts.CafEntryOps$Guard",
        "ghcjvm.rts.ForkOps",
        "ghcjvm.rts.ForkOps$ChildBoot",
        "ghcjvm.rts.KillThreadOps",
        "ghcjvm.rts.RaiseOps",
        "ghcjvm.rts.RaiseResume",
    )

    # Every lane method must fit the C2 FreqInlineSize budget.
    HOT_METHODS_NO_CONCAT = (
        ("ghcjvm.rts.KillThreadOps", "killThread"),
        ("ghcjvm.rts.KillThreadOps", "canResumeInline"),
        ("ghcjvm.rts.CafBootstrap", "bootstrap"),
        ("ghcjvm.rts.CafBootstrap", "slowGetKeyed"),
        ("ghcjvm.rts.CafRegistry", "get"),
        ("ghcjvm.rts.CafRegistry", "putIfAbsent"),
        ("ghcjvm.rts.CafEntryOps", "guardedApply"),
        ("ghcjvm.rts.CafEntryOps$Entry", "run"),
        ("ghcjvm.rts.CafEntryOps$Guard", "run"),
        ("ghcjvm.rts.ForkOps", "fork"),
        ("ghcjvm.rts.ForkOps", "forkOn"),
        ("ghcjvm.rts.ForkOps", "spawn"),
        ("ghcjvm.rts.ForkOps$ChildBoot", "run"),
        ("ghcjvm.rts.RaiseOps", "raise"),
        ("ghcjvm.rts.RaiseResume", "run"),
    )

    # String building lives only in the cold builders.
    COLD_CONCAT_METHODS = (
        ("ghcjvm.rts.KillThreadOps", "refuseNotHolder"),
        ("ghcjvm.rts.KillThreadOps", "refuseUnknown"),
        ("ghcjvm.rts.KillThreadOps", "refuseBadSelfAck"),
        ("ghcjvm.rts.KillThreadOps", "refuseBadAck"),
    )

    # Cold helpers the hot killThread delegates to.
    COLD_HELPERS = (
        "canonicalTarget",
        "killCrossScheduler",
        "refuseNull",
        "refuseArg",
        "refuseNotHolder",
        "refuseUnknown",
        "refuseState",
        "refuseBadSelfAck",
        "refuseBadAck",
    )

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK for static gates")
        _JAVAP_CACHE.clear()
        cls._tmp = Path(tempfile.mkdtemp(prefix="cafforkb3-static-"))
        cls._classes = _build_post_classes(cls._tmp)

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(str(cls._tmp), ignore_errors=True)
        _JAVAP_CACHE.clear()

    def _class_file(self, cls_name: str) -> Path:
        short = cls_name.split(".")[-1] + ".class"
        return self._classes / "ghcjvm/rts" / short

    def test_method_size_budget(self) -> None:
        for cls_name in self.OWNED_CLASSES:
            methods = _parse_methods(self._class_file(cls_name))
            self.assertTrue(methods, "no methods parsed in " + cls_name)
            for name, clen in methods.items():
                if clen is None:
                    continue
                self.assertLessEqual(
                    clen, SIZE_BUDGET,
                    "%s#%s Code is %dB, budget is %dB"
                    % (cls_name, name, clen, SIZE_BUDGET))

    def test_hot_paths_zero_concat(self) -> None:
        for cls_name, method in self.HOT_METHODS_NO_CONCAT:
            block = _javap_block(self._classes, cls_name, method)
            self.assertNotIn("makeConcat", block,
                             "%s#%s concatenates on the hot path" % (cls_name, method))
            self.assertNotIn("StringConcatFactory", block,
                             "%s#%s concatenates on the hot path" % (cls_name, method))

    def test_concat_confined_to_cold_builders(self) -> None:
        for cls_name, method in self.COLD_CONCAT_METHODS:
            block = _javap_block(self._classes, cls_name, method)
            self.assertTrue(
                "makeConcat" in block or "StringConcatFactory" in block,
                "%s#%s should own its concatenation: %s"
                % (cls_name, method, block.split("\n")[0]))

    def test_hot_delegates_to_cold_helpers(self) -> None:
        hot = _javap_block(self._classes, "ghcjvm.rts.KillThreadOps", "killThread")
        for helper in ("canonicalTarget", "killCrossScheduler", "refuseNull",
                       "refuseArg", "refuseState", "refuseBadAck", "refuseBadSelfAck"):
            self.assertIn(helper, hot,
                          "hot killThread must delegate to cold " + helper)
        self.assertNotIn("Exception table", hot,
                         "hot killThread must not carry the catch table")


class FailingFirst(unittest.TestCase):
    """The check fails exactly the reg legs pre-change, passes post-change."""

    def test_regression_triad(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK for failing-first legs")
        with tempfile.TemporaryDirectory(prefix="cafforkb3-failfirst-") as tmp:
            tmp_path = Path(tmp)
            post = _build_post_classes(tmp_path)
            post_run = _run_check(post, CHECK_CLASS)
            self.assertEqual(
                post_run.returncode, 0,
                "post-change check must be green:\n%s\n%s"
                % (post_run.stdout[-3000:], post_run.stderr[-2000:]))
            for leg in REG_LEGS + POS_LEGS + NEG_LEGS + JMM_LEGS:
                self.assertIn("ok " + leg, post_run.stdout,
                              "post run missing leg: " + leg)
            pre = _build_pre_classes(tmp_path)
            pre_run = _run_check(pre, CHECK_CLASS)
            self.assertNotEqual(
                pre_run.returncode, 0,
                "pre-change check must fail the regression legs")
            pre_failures = _failures_of(pre_run.stdout)
            self.assertEqual(
                set(REG_LEGS), pre_failures,
                "pre-change must fail exactly the reg legs, got: %s"
                % sorted(pre_failures))
            for leg in POS_LEGS + NEG_LEGS + JMM_LEGS:
                self.assertIn("ok " + leg, pre_run.stdout,
                              "pre run must preserve behavior leg: " + leg)


NEIGHBORS = (
    "ghcjvm.rts.KillThreadCheck",
    "ghcjvm.rts.RaiseOpsCheck",
    "ghcjvm.rts.CafEntryCheck",
    "ghcjvm.rts.PerfCafBootstrapB2Check",
    "ghcjvm.rts.RtsConcOpsAuditCheck",
)


NEIGHBOR_SRCS = (
    RTS_TEST_SRC / "ghcjvm/rts/KillThreadCheck.java",
    RTS_TEST_SRC / "ghcjvm/rts/RaiseOpsCheck.java",
    RTS_TEST_SRC / "ghcjvm/rts/CafEntryCheck.java",
    RTS_TEST_SRC / "ghcjvm/rts/PerfCafBootstrapB2Check.java",
    RTS_TEST_SRC / "ghcjvm/rts/RtsConcOpsAuditCheck.java",
)


# Every retained CAF/fork/kill/raise check must hold in each JIT mode.
JIT_MODES: "tuple[tuple[str, ...], ...]" = (
    (),
    ("-Xint",),
    ("-XX:TieredStopAtLevel=1",),
    ("-XX:+UseCompactObjectHeaders",),
)


def _compile_neighbors(out_dir: Path) -> None:
    """Strict-compile the neighbor checks into out_dir (project flags)."""
    for src in NEIGHBOR_SRCS:
        assert src.is_file(), "missing neighbor: " + str(src)
    build = subprocess.run(
        ["javac", "--release", "25", "-Xlint:all", "-Werror", "-d", str(out_dir),
         "--source-path", str(RTS_SRC), *[str(s) for s in NEIGHBOR_SRCS]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280,
        env=ENV)
    assert build.returncode == 0, \
        "strict neighbor javac failed:\n" + build.stderr[-4000:]


class NeighborChecks(unittest.TestCase):
    """CAF/fork/kill/raise neighbor checks stay green on the repaired tree."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK for neighbor checks")
        cls._tmp = Path(tempfile.mkdtemp(prefix="cafforkb3-neighbors-"))
        cls._classes = _build_post_classes(cls._tmp)
        _compile_neighbors(cls._classes)

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(str(cls._tmp), ignore_errors=True)

    def _run_neighbor(self, neighbor: str, extra=()) -> None:
        proc = subprocess.run(
            ["java", "-Xverify:all", *extra, "-Xmx1g", "-cp",
             str(self._classes), neighbor],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300,
            env=ENV)
        self.assertEqual(
            proc.returncode, 0,
            "%s%s failed:\n%s\n%s" % (
                neighbor, " " + " ".join(extra) if extra else "",
                proc.stdout[-3000:], proc.stderr[-2000:]))

    def test_neighbors_all_jit_modes(self) -> None:
        for neighbor in NEIGHBORS:
            for mode in JIT_MODES:
                with self.subTest(neighbor=neighbor, mode=mode or ("default",)):
                    self._run_neighbor(neighbor, mode)

    def test_new_check_all_jit_modes(self) -> None:
        for mode in JIT_MODES:
            with self.subTest(check=CHECK_CLASS, mode=mode or ("default",)):
                self._run_neighbor(CHECK_CLASS, mode)


class ProbeRatios(unittest.TestCase):
    """Report-only A/B medians for the record (no wall-clock gate)."""

    def test_probe_ratios_report_only(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK for A/B probes")
        with tempfile.TemporaryDirectory(prefix="cafforkb3-ab-") as tmp:
            tmp_path = Path(tmp)
            post = _build_post_classes(tmp_path)
            pre = _build_pre_classes(tmp_path)
            post_probe = _compile_probe(tmp_path, post, "post")
            pre_probe = _compile_probe(tmp_path, pre, "pre")
            for pattern in AB_PATTERNS:
                median, ratios = _probe_ratio(pre, pre_probe, post, post_probe, pattern)
                print("\nAB %s post/pre median=%.3f rounds=%s"
                      % (pattern, median,
                         ",".join("%.3f" % r for r in ratios)))
                self.assertGreater(median, 0.0, "probe produced no ratio")


if __name__ == "__main__":
    unittest.main(verbosity=2)
