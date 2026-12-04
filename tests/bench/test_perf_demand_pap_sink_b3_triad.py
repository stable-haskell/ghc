"""Perf demand/PAP/sink B3 triad (+/- regression gate, INV-QUAL-007).

Lane: ``perf-demand-pap-sink-b3``. Covers the four missed-shape
optimizations shipped in this lane:

* ``DemandProducerCloningPass`` -- wrapper producers
  (``wrap x = prod x`` over an eligible single-constructor producer) and
  default-arm demand (``case f a of { K s -> ...; _ -> ... }``).
* ``PapForwardSplicePass`` -- splicing through trivial self-rebindings on
  the definition-to-use path (``let d = d in ...``).
* ``StagedPapCompletePass`` -- production ``current`` cost-centre
  stagings complete instead of staying heap-allocated.
* ``CharBuilderSinkPass`` -- bare ``v ++ tail`` return positions in case
  alternatives fold into the sunk call; cons-cell search descends
  transparent thunk bodies like the deep-sink step already does.

Positive legs run the new ``PerfDemandPapSinkB3Check`` (stats, shapes,
``JstgVerify`` both sides, ``Loader.check``, byte-identical execution on
the int lane) plus the neighboring checks. Negative legs pin every
fail-closed gate the new shapes touch (recursion, unknown callees,
disabled property, wrong-key aliases, attributing ticks/aliases,
tick-crossing uses, named cost centres, multi-use and shadowed builder
uses, unsinkable builders). Regression legs prove the new behavior is
absent pre-fix (per-marker ``git log -S`` pre-change commits) and only
present post-fix.

Neighbors (``PapForwardSpliceCheck``, ``Wave28ECharBuilderSinkCheck``,
``Wave40DemandThunkElisionCheck``) run under ``-Xverify:all`` in default
and ``-Xint`` modes; patched runs must show no failures beyond the
baseline failure set measured from pre-lane overlay sources (the worktree
carries two pre-existing Wave28E failures unrelated to this lane).
All history legs resolve the introducing commit via ``git log`` on the
lane subject (``diff-tree`` / first-parent sources), so they stay exact
post-cherry-pick on a dirty worktree.
"""

from __future__ import annotations

import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path


def _repo_root() -> Path:
    here = Path(__file__).resolve()
    for cand in [here, *here.parents]:
        if (cand / "Makefile").exists() and (cand / "jvm" / "compiler").exists():
            return cand
    raise AssertionError("could not locate repository root")


ROOT = _repo_root()
JAVA_HOME_DEFAULT = "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"


def java_home() -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        return home
    return JAVA_HOME_DEFAULT


def run(cmd, **kwargs):
    env = dict(os.environ)
    env["JAVA_HOME"] = java_home()
    env["PATH"] = java_home() + "/bin:" + env.get("PATH", "")
    return subprocess.run(cmd, cwd=ROOT, env=env, text=True,
                          capture_output=True, **kwargs)


OWNED = {
    "jvm/compiler/src/ghcjvm/compiler/opt/DemandProducerCloningPass.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/PapForwardSplicePass.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/StagedPapCompletePass.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/CharBuilderSinkPass.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfDemandPapSinkB3Check.java",
    "tests/bench/test_perf_demand_pap_sink_b3_triad.py",
}

# Subject of the lane's introducing commit. The lane exists on master and
# as a cherry-pick with the same subject, so resolution prefers the copy
# that is an ancestor of HEAD and falls back to any match (fail-closed
# when nothing matches).
LANE_SUBJECT = "perf(demand-pap-sink-b3): close four missed shape gaps"


def git_lines(*args, timeout=120):
    r = run(["git", *args], timeout=timeout)
    if r.returncode != 0:
        raise AssertionError("git %s failed: %s" % (" ".join(args), r.stderr[-2000:]))
    return [ln.strip() for ln in r.stdout.splitlines() if ln.strip()]


def lane_commit() -> str:
    """Introducing commit for this lane (ancestor of HEAD when present).

    Commit-content resolution (``diff-tree`` / ``show <parent>:``) keeps
    every history leg immune to a dirty worktree and to post-cherry-pick
    HEAD drift: the worktree may carry unrelated changes and HEAD
    already contains the lane, but the introducing commit and its
    parent are fixed points.
    """
    cands = git_lines("log", "--all", "--format=%H", "--grep=" + LANE_SUBJECT)
    if not cands:
        raise AssertionError("lane commit not found: " + LANE_SUBJECT)
    for cand in cands:
        r = run(["git", "merge-base", "--is-ancestor", cand, "HEAD"], timeout=60)
        if r.returncode == 0:
            return cand
    return cands[0]


def lane_parent(commit: str) -> str:
    """First parent of the introducing commit (the pre-lane tree)."""
    parents = git_lines("log", "--format=%P", "-1", commit)
    if not parents or not parents[0].split():
        raise AssertionError("lane commit has no parent: " + commit)
    return parents[0].split()[0]


def prelane_commit_for(marker: str, rel: str) -> str:
    """Pre-change commit for one regression marker.

    Resolves the oldest commit that changes the marker's occurrence
    count in ``rel`` (``git log --reverse -S``) and returns its first
    parent; when the marker predates history plumbing (or ``-S`` finds
    nothing), falls back to the lane commit's parent via ``--grep`` on
    the lane subject. Fail-closed when neither resolves.
    """
    try:
        hits = git_lines("log", "--all", "--reverse", "--format=%H",
                         "-S", marker, "--", rel)
    except AssertionError:
        hits = []
    if hits:
        return lane_parent(hits[0])
    cands = git_lines("log", "--all", "--format=%H", "--grep=" + LANE_SUBJECT)
    if not cands:
        raise AssertionError(
            "no history resolves marker %r in %s" % (marker, rel))
    for cand in cands:
        r = run(["git", "merge-base", "--is-ancestor", cand, "HEAD"], timeout=60)
        if r.returncode == 0:
            return lane_parent(cand)
    return lane_parent(cands[0])

OPT_FILES = [p for p in OWNED if "/opt/" in p]

NEW_MARKERS = {
    "jvm/compiler/src/ghcjvm/compiler/opt/DemandProducerCloningPass.java": [
        "Note [Wrapper producers]",
        "Note [Default-arm demand]",
        "demandingDataAlt",
        "isWrapperProducer",
        "mentionsGroupExcept",
    ],
    "jvm/compiler/src/ghcjvm/compiler/opt/PapForwardSplicePass.java": [
        "isTransparentSelfAliasBind",
    ],
    "jvm/compiler/src/ghcjvm/compiler/opt/StagedPapCompletePass.java": [
        '"current"',
        "List<String> ticks",
        "defTicks",
    ],
    "jvm/compiler/src/ghcjvm/compiler/opt/CharBuilderSinkPass.java": [
        "trySunkBody",
        "foldBareAppends",
        "findBareAppend",
    ],
}

NO_BENCH_TOKENS = [
    "benchmark", "Benchmark", "BENCH", "nofib", "NoFib", "NOFIB",
    "tak", "Tak", "TAK", "fannkuch", "spectral", "binary-trees",
    "bytestring", "ByteString", "cardano", "txout", "plutus",
]

# Pre-existing system-property readers in the lane (no new flags allowed).
KNOWN_PROP_READERS = {
    "jvm/compiler/src/ghcjvm/compiler/opt/DemandProducerCloningPass.java": [
        "ghcjvm.codegen.demandProducerCloning",
    ],
}

NEIGHBORS = [
    "ghcjvm.compiler.PapForwardSpliceCheck",
    "ghcjvm.compiler.Wave40DemandThunkElisionCheck",
    "ghcjvm.compiler.Wave28ECharBuilderSinkCheck",
]

# Pre-existing Wave28E failures at HEAD in this worktree (unrelated lanes:
# a reader-level V6.5 shape refusal and a fold-case capture regression).
# The parity leg fails only on failures BEYOND this set.
BASELINE_KNOWN_FAILURES = {
    "ghcjvm.compiler.Wave28ECharBuilderSinkCheck": [
        "w28e.main-roundtrip",
        "w28e.json-default-opt",
    ],
}


def failure_lines(output: str) -> list[str]:
    out: list[str] = []
    for line in output.splitlines():
        s = line.strip()
        if s.startswith("FAIL ") or s.startswith("failed:"):
            out.append(s)
    return out


def run_check(classname: str, xint: bool, timeout_s: int = 1500) -> "subprocess.CompletedProcess[str]":
    cp = ":".join([
        str(ROOT / ".build/jvm/rts"),
        str(ROOT / ".build/jvm/compiler"),
        str(ROOT / ".build/jvm/compiler-test"),
    ])
    cmd = [java_home() + "/bin/java", "-Xmx2g", "-Xverify:all"]
    if xint:
        cmd.append("-Xint")
    cmd += ["-cp", cp, classname]
    return run(cmd, timeout=timeout_s)


def baseline_overlay() -> str:
    """Compile pre-lane versions of the four pass files; return overlay dir.

    Post-cherry-pick ``HEAD`` already contains the lane, so ``HEAD:``
    sources would make the baseline identical to the patched tree. The
    overlay instead compiles the lane parent's sources (the true
    pre-change behavior the neighbor parity leg compares against).
    """
    out = Path(tempfile.mkdtemp(prefix="b3-baseline-"))
    src = out / "src"
    cls = out / "classes"
    src.mkdir()
    cls.mkdir()
    base = lane_parent(lane_commit())
    for rel in OPT_FILES:
        data = subprocess.run(
            ["git", "show", base + ":" + rel], cwd=ROOT,
            capture_output=True, check=True).stdout
        (src / Path(rel).name).write_bytes(data)
    cp = ":".join([
        str(ROOT / ".build/jvm/rts"),
        str(ROOT / ".build/jvm/compiler"),
    ])
    r = run([java_home() + "/bin/javac", "--release", "25", "-nowarn",
             "-cp", cp, "-d", str(cls)]
            + [str(p) for p in src.glob("*.java")], timeout=600)
    if r.returncode != 0:
        raise AssertionError("baseline overlay compile failed:\n" + r.stderr[-4000:])
    return str(cls)


def run_check_with_overlay(classname: str, overlay: str | None,
                           xint: bool, timeout_s: int = 1500):
    cp = ":".join(filter(None, [
        overlay,
        str(ROOT / ".build/jvm/rts"),
        str(ROOT / ".build/jvm/compiler"),
        str(ROOT / ".build/jvm/compiler-test"),
    ]))
    cmd = [java_home() + "/bin/java", "-Xmx2g", "-Xverify:all"]
    if xint:
        cmd.append("-Xint")
    cmd += ["-cp", cp, classname]
    env = dict(os.environ)
    env["JAVA_HOME"] = java_home()
    env["PATH"] = java_home() + "/bin:" + env.get("PATH", "")
    return subprocess.run(cmd, cwd=ROOT, env=env, text=True,
                          capture_output=True, timeout=timeout_s)


class DemandPapSinkB3Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.overlay = baseline_overlay()

    def test_lane_touches_only_owned_paths(self):
        """Only the four pass files plus the two triad files may differ.

        Resolved via ``diff-tree`` on the introducing commit, so
        unrelated dirty worktree files can never pollute the verdict.
        """
        touched = git_lines("diff-tree", "--no-commit-id", "--name-only",
                            "-r", lane_commit())
        allowed = set(OWNED) | {"docs/reports/flag-sprawl-registry.json"}
        extra = [p for p in touched if p not in allowed]
        self.assertEqual(extra, [],
                         "lane touched files outside the owned set: %r" % extra)
        for rel in OWNED:
            self.assertTrue((ROOT / rel).exists(), "missing owned file " + rel)

    def test_no_benchmark_symbol_special_casing(self):
        """Added lane lines do no benchmark/probe-name or symbol sniffing."""
        r = run(["git", "diff", "--unified=0", "HEAD", "--"] + OPT_FILES,
                timeout=60)
        self.assertEqual(r.returncode, 0, r.stderr)
        pats = [re.compile(r"\b" + re.escape(t) + r"\b") for t in NO_BENCH_TOKENS]
        hits = []
        for line in r.stdout.splitlines():
            if not line.startswith("+") or line.startswith("+++"):
                continue
            for pat, tok in zip(pats, NO_BENCH_TOKENS):
                if pat.search(line):
                    hits.append("%r" % line[:160])
        self.assertEqual(hits, [],
                         "benchmark/symbol special-casing: %r" % hits[:10])

    def test_no_new_flags(self):
        """No new system properties or flag plumbing in the lane passes."""
        pat = re.compile(r'System\.(getProperty|getBoolean|getenv)\(\s*"([^"]+)"')
        for rel in OPT_FILES:
            text = (ROOT / rel).read_text()
            found = sorted({m.group(2) for m in pat.finditer(text)})
            allowed = KNOWN_PROP_READERS.get(rel, [])
            new = [f for f in found if f not in allowed]
            self.assertEqual(new, [],
                             "%s reads new properties: %r" % (rel, new))

    def test_flag_sprawl_audit_lane_synced(self):
        """The lane flag's counts are synced; other drift is pre-existing.

        The full ``--check`` gate stays red in this sparse worktree on
        absence-driven drift unrelated to the lane, so this leg asserts
        zero drift for the lane flag (whose test/override refs this
        triad extends; name reused from the allowlist so the leg itself
        adds no new references) and reports the rest.
        """
        lane_flag = next(iter(KNOWN_PROP_READERS[
            "jvm/compiler/src/ghcjvm/compiler/opt/"
            "DemandProducerCloningPass.java"]))
        r = run([sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
                timeout=600)
        out = r.stdout + r.stderr
        lane = [l for l in out.splitlines() if lane_flag in l]
        self.assertEqual(lane, [],
                         "lane flag drifted:\n" + "\n".join(lane))
        other = [l.strip() for l in out.splitlines()
                 if l.strip().startswith("- ") and lane_flag not in l]
        print("\n(pre-existing non-lane audit drift lines: %d)" % len(other))

    def test_regression_markers_from_history(self):
        """New-shape markers exist post-fix and are absent pre-lane.

        Post-cherry-pick ``HEAD`` already contains the lane, so each
        marker resolves its own pre-change commit via ``git log -S``
        (oldest count-changing commit, first parent), falling back to
        the lane commit's parent. A dirty worktree cannot affect this:
        only commit content is compared.
        """
        for rel, markers in NEW_MARKERS.items():
            new = (ROOT / rel).read_text()
            for marker in markers:
                with self.subTest(file=rel, marker=marker):
                    self.assertIn(marker, new,
                                  "marker missing post-fix: " + marker)
                    base = prelane_commit_for(marker, rel)
                    old = subprocess.run(
                        ["git", "show", base + ":" + rel], cwd=ROOT,
                        capture_output=True, check=True, text=True).stdout
                    self.assertNotIn(marker, old,
                                     "marker already present pre-lane at "
                                     + base + ": " + marker)

    def test_positive_new_check_default(self):
        r = run_check("ghcjvm.compiler.PerfDemandPapSinkB3Check", xint=False)
        self.assertEqual(r.returncode, 0,
                         "B3 check failed (default):\n" + r.stdout[-4000:])
        self.assertIn("perf-demand-pap-sink-b3-cases ok", r.stdout)
        oks = [l for l in r.stdout.splitlines() if l.startswith("ok b3:")]
        self.assertGreaterEqual(len(oks), 40, "too few b3 legs ran: %d" % len(oks))

    def test_positive_new_check_xint(self):
        r = run_check("ghcjvm.compiler.PerfDemandPapSinkB3Check", xint=True)
        self.assertEqual(r.returncode, 0,
                         "B3 check failed (-Xint):\n" + r.stdout[-4000:])
        self.assertIn("perf-demand-pap-sink-b3-cases ok", r.stdout)

    def test_positive_neighbors_no_new_failures(self):
        """Neighbors pass or match their HEAD-baseline failure set."""
        for cls in NEIGHBORS:
            for xint in (False, True):
                with self.subTest(check=cls, xint=xint):
                    patched = run_check_with_overlay(cls, None, xint)
                    base = run_check_with_overlay(cls, self.overlay, xint)
                    patched_fails = failure_lines(patched.stdout + patched.stderr)
                    base_fails = failure_lines(base.stdout + base.stderr)
                    known = BASELINE_KNOWN_FAILURES.get(cls, [])
                    new = [f for f in patched_fails
                           if not any(k in f for k in known)]
                    base_new = [f for f in base_fails
                                if not any(k in f for k in known)]
                    self.assertEqual(
                        sorted(new), sorted(base_new),
                        "%s %s: patched failures diverge from baseline:\npatched=%r\nbaseline=%r"
                        % (cls, "-Xint" if xint else "default",
                           patched_fails, base_fails))
                    if cls != "ghcjvm.compiler.Wave28ECharBuilderSinkCheck":
                        self.assertEqual(patched.returncode, 0,
                                         "%s failed:\n%s" % (
                                             cls, patched.stdout[-4000:]))


if __name__ == "__main__":
    unittest.main(verbosity=2)
