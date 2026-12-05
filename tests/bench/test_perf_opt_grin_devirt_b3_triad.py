from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(opt-grin-devirt-b3).

Hot-path B3 optimizer slice over the five GRIN/devirtualization passes
(``grin-points-to-eval-devirt``, ``forwarder-call-through``,
``known-hof-specialize``, ``small-wrapper-inline``,
``demand-producer-clone``): redundant compiler work removed while every
rewrite decision stays byte-identical (zero benchmark/symbol
special-casing, zero new flags):

* ``GrinPointsToEvalDevirtPass`` takes a single-walk direct-loop callee
  census per binding (Note [Single-walk direct-loop callee census])
  instead of one full body walk per group sibling, and shares one
  ``UNKNOWN`` miss instance instead of allocating a record per failed
  resolution.
* ``ForwarderCallThroughPass`` memoizes the transitive terminus with
  path compression (Note [Memoized forwarder terminus]): shared chain
  suffixes are walked once per document, not once per key.
* ``KnownHofSpecializePass`` censuses one call site's argument mapping
  in a single linear pass (Note [Single-pass specialization mapping
  census]) instead of up to six stream pipelines per saturated call.
* ``SmallWrapperInlinePass`` fuses the node count and the closure scan
  into one body census (Note [Single-walk wrapper body census]), keeps
  an O(1) chain-membership set, and checks static delegation with a
  plain loop instead of a stream pipeline.
* ``DemandProducerCloningPass`` splits the join-key retarget map into
  per-kind maps (Note [Join-key retarget maps without string concat])
  and tests sibling mentions without set allocations (Note [Set-free
  sibling mention walks]).
* Lookup tables that were inline literals are hoisted to ``static
  final`` sets/constants, per-call ``merge`` lambdas become lambda-free
  bumps, cold null-document diagnostics and capture-repair accounting
  are outlined, and hot walks use indexed loops.

INV-QUAL-007 triad mapping:

* regression: the new remediation members absent pre-fix (the pins
  below, asserted present post-fix and absent at the pre-change parent
  via ``git log --reverse --format=%H %P -S <marker>`` scoped to each
  owned path), plus the committed ``PerfOptGrinDevirtB3Check``
  reflection legs that fail first without the new members (the
  ``b3.grin-callee-census`` / ``b3.fwd-terminus-memo`` /
  ``b3.wrapper-body-census`` / ``b3.demand-direct-mention`` /
  ``b3.hof-mapping-census`` legs: the pre-slice classes lack those
  members).
* positive (``+``): the B3 Java harness passes in all four JVM modes
  (default JIT, ``-Xint -Xverify:all``,
  ``-XX:TieredStopLevel=1``, ``-XX:+UseCompactObjectHeaders``), every
  owned pass still fires on its eligible shape, every rewritten
  document verifies, the forwarder pre/post pair Loader-verifies and
  executes to the same value, the real-corpus default pipeline
  verifies clean and is deterministic, and every retained neighbor
  check stays green unmodified in all four modes.
* negative (``-``): every owned pass leaves the trigger-free document
  untouched (zero rewrites, Writer-identical, reference-identical),
  the gates restore their callers' properties, no benchmark-id gating,
  no new ``-Dghcjvm.*`` flags, zero ``benchmarks/suite`` edits, zero
  ``docs/reports`` edits, no new stash entries from this lane, only the owned
  paths plus the two new files differ from HEAD, and the flag-sprawl
  audit reports no unregistered flags (metric/bucket refresh stays out
  of scope: it would touch docs/reports, which this lane must not
  modify).

No timing assertions: this module pins the mechanism (the fused walks,
intact refusals, unbroken existing legs), not wall-clock ratios. This
module never skips: an unavailable JDK or unbuilt classes fail loudly
instead of passing vacuously. The provenance legs require the slice
commit and fail (not skip) when it is missing.
"""

import os
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TRIAD_MODULE = Path(__file__).resolve()

OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
GRIN = OPT / "GrinPointsToEvalDevirtPass.java"
FORWARD = OPT / "ForwarderCallThroughPass.java"
KNOWNHOF = OPT / "KnownHofSpecializePass.java"
WRAPPER = OPT / "SmallWrapperInlinePass.java"
DEMAND = OPT / "DemandProducerCloningPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfOptGrinDevirtB3Check.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = (GRIN, FORWARD, KNOWNHOF, WRAPPER, DEMAND)
NEW_CHECKS = (CHECK,)

# Lane scope: these files (plus the triad itself) are the only paths
# allowed to differ from HEAD.
ALLOWED_DIRTY = {str(p.relative_to(ROOT)) for p in (*OWNED_SOURCES, *NEW_CHECKS)}
ALLOWED_DIRTY.add(str(TRIAD_MODULE.relative_to(ROOT)))

# Regression pins: new remediation shapes absent pre-fix.
REGRESSION_PINS = (
    ("Note [Single-walk direct-loop callee census]", GRIN),
    ("collectCalleeKeys", GRIN),
    ("Unknown.INSTANCE", GRIN),
    ("JVM_DIRECT_SUFFIX", GRIN),
    ("Note [Memoized forwarder terminus]", FORWARD),
    ("backfillTerminus", FORWARD),
    ("AGNOSTIC_CCS", FORWARD),
    ("Note [Single-pass specialization mapping census]", KNOWNHOF),
    ("UPDATE_REENTRANT", KNOWNHOF),
    ("noteCaptureRepair", KNOWNHOF),
    ("bumpCloneCount", KNOWNHOF),
    ("Note [Single-walk wrapper body census]", WRAPPER),
    ("bodyStats", WRAPPER),
    ("chainSet", WRAPPER),
    ("UPDATE_REENTRANT", WRAPPER),
    ("Note [Join-key retarget maps without string concat]", DEMAND),
    ("Note [Set-free sibling mention walks]", DEMAND),
    ("mentionsKeyDirect", DEMAND),
    ("retargetCpr", DEMAND),
    ("b3.grin-callee-census", CHECK),
    ("b3.fwd-terminus-memo", CHECK),
    ("b3.wrapper-body-census", CHECK),
    ("b3.demand-direct-mention", CHECK),
    ("b3.hof-mapping-census", CHECK),
    ("b3.demand-split-retarget", CHECK),
)

# Positive legs the live harness must print (every JVM mode).
POSITIVE_MARKERS = (
    "ok b3.grin-callee-census",
    "ok b3.grin-unknown-singleton",
    "ok b3.grin-direct-suffix-const",
    "ok b3.fwd-terminus-memo",
    "ok b3.fwd-agnostic-ccs",
    "ok b3.wrapper-body-census",
    "ok b3.wrapper-chain-set",
    "ok b3.demand-direct-mention",
    "ok b3.demand-split-retarget",
    "ok b3.hof-mapping-census",
    "ok b3.grin-fires",
    "ok b3.grin-cone",
    "ok b3.forwarder-fires",
    "ok b3.forwarder-target",
    "ok b3.wrapper-fires",
    "ok b3.wrapper-op",
    "ok b3.hof-clone",
    "ok b3.hof-clone-landed",
    "ok b3.demand-clone",
    "ok b3.demand-retarget",
    "ok b3.corpus-verifies",
    "ok b3.corpus-deterministic",
    "ok b3.exec-pre-loader",
    "ok b3.exec-post-loader",
    "ok b3.exec-pre",
    "ok b3.exec-post",
    "ok b3.exec-agree",
)

# Negative legs: every owned pass leaves the trigger-free document alone.
OWNED_PASS_NAMES = (
    "grin-points-to-eval-devirt",
    "forwarder-call-through",
    "known-hof-specialize",
    "small-wrapper-inline",
    "demand-producer-clone",
)
NEGATIVE_MARKERS = tuple(
    "ok b3.neg-%s-%s" % (name, kind)
    for name in OWNED_PASS_NAMES
    for kind in ("zero", "unchanged", "identical")
)

TALLY_LINE = "PerfOptGrinDevirtB3Check: 42/42 assertions passed"
PASSED_LINE = "PerfOptGrinDevirtB3Check PASSED"

# Retained neighbor checks that must stay green unmodified (all modes).
RETAINED_CHECKS = (
    "ghcjvm.compiler.Wave41GrinCprOptGateCheck",
    "ghcjvm.compiler.ForwarderChainCheck",
    "ghcjvm.compiler.PerfOptPassesB3Check",
)

# The four JVM modes for every live run.
MODES = (
    ("default", ()),
    ("xint", ("-Xint", "-Xverify:all")),
    ("tiered1", ("-XX:TieredStopAtLevel=1",)),
    ("coheaders", ("-XX:+UseCompactObjectHeaders",)),
)

# INV-QUAL-006: benchmark ids must never gate lane logic (comments that
# name the motivating workload are the established repo precedent and
# stay; only code outside comments is scanned).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "spectral",
    "primes",
    "word-bitops",
    "thunk-sieve",
    "divmod",
    "bernoulli",
)

# The only system-property gates this lane may touch (pre-existing).
KNOWN_PROPS = (
    "ghcjvm.codegen.grinPointsToEvalDevirt",
    "ghcjvm.codegen.demandProducerCloning",
)


def _code_without_comments(text: str, suffix: str) -> str:
    if suffix == ".java":
        text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
        text = re.sub(r"//[^\n]*", "", text)
        return text
    if suffix == ".py":
        lines = []
        for line in text.splitlines():
            stripped = line.lstrip()
            if stripped.startswith("#"):
                continue
            lines.append(re.sub(r"#.*$", "", line))
        return "\n".join(lines)
    return text


def _pre_change_parent(path: str, marker: str) -> str | None:
    """Newest commit whose parent lacks marker while the worktree has it."""
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%H %P", "-S", marker, "--", path],
        cwd=ROOT, capture_output=True, text=True, check=False,
    )
    commits = [line.split() for line in proc.stdout.splitlines() if line.split()]
    if not commits:
        try:
            wt_has = marker in (ROOT / path).read_text()
        except OSError:
            return None
        return None if not wt_has else "HEAD"
    first, parents = commits[0][0], commits[0][1:]
    if not parents:
        return first
    parent = parents[0]
    blob = subprocess.run(
        ["git", "show", f"{parent}:{path}"],
        cwd=ROOT, capture_output=True, text=True, check=False,
    )
    if blob.returncode != 0:
        return parent
    return None if marker in blob.stdout else parent


def _run_java(check: str, extra_args=()):
    java_home = os.environ.get("JAVA_HOME")
    env_java = str(Path(java_home) / "bin/java") if java_home else "java"
    bcprov = ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"
    if not bcprov.is_file():
        raise AssertionError(
            f"missing pinned provider {bcprov}; run a fast build first "
            "(scripts/jvm_module_build_fast.py materializes and verifies it)"
        )
    cp = ":".join(
        [str(ROOT / ".build/jvm" / p)
         for p in ("rts", "compiler", "compiler-test", "rts-test")]
        + [str(bcprov)]
    )
    for part in ("rts", "compiler", "compiler-test", "rts-test"):
        if not (ROOT / ".build/jvm" / part).is_dir():
            raise AssertionError(
                f"unbuilt classes: .build/jvm/{part} missing; "
                "run make rts-build-fast compiler-build-fast "
                "compiler-test-build-fast first (plus rts-test)"
            )
    proc = subprocess.run(
        [env_java, "-Xverify:all", *extra_args, "-cp", cp, check],
        cwd=ROOT, capture_output=True, text=True, timeout=600,
    )
    return proc


class B3RegressionTest(unittest.TestCase):
    def test_regression_markers_present_post_fix(self):
        for marker, path in REGRESSION_PINS:
            self.assertIn(marker, path.read_text(),
                            f"missing post-fix marker: {marker}")

    def test_regression_markers_absent_pre_change(self):
        for marker, path in REGRESSION_PINS:
            if path in NEW_CHECKS:
                continue
            rel = str(path.relative_to(ROOT))
            parent = _pre_change_parent(rel, marker)
            self.assertIsNotNone(
                parent, f"marker {marker!r} already present before this slice")

    def test_regression_java_check_passes_all_modes(self):
        for label, args in MODES:
            with self.subTest(mode=label):
                proc = _run_java("ghcjvm.compiler.PerfOptGrinDevirtB3Check", args)
                self.assertEqual(proc.returncode, 0,
                                 f"java check failed [{label}]:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
                self.assertIn(TALLY_LINE, proc.stdout,
                              f"[{label}] missing tally:\n{proc.stdout[-2000:]}")
                self.assertIn(PASSED_LINE, proc.stdout)


class B3PositiveTest(unittest.TestCase):
    def test_positive_java_legs_green_all_modes(self):
        for label, args in MODES:
            with self.subTest(mode=label):
                proc = _run_java("ghcjvm.compiler.PerfOptGrinDevirtB3Check", args)
                for leg in POSITIVE_MARKERS:
                    self.assertIn(leg, proc.stdout,
                                  f"[{label}] missing positive leg: {leg}")

    def test_positive_no_failures_reported(self):
        proc = _run_java("ghcjvm.compiler.PerfOptGrinDevirtB3Check")
        self.assertNotIn("FAIL ", proc.stdout)
        self.assertNotIn("FAILURES:", proc.stdout)

    def test_positive_retained_checks_still_green_all_modes(self):
        for check in RETAINED_CHECKS:
            for label, args in MODES:
                with self.subTest(check=check, mode=label):
                    proc = _run_java(check, args)
                    self.assertEqual(proc.returncode, 0,
                                     f"{check} [{label}] failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")


class B3NegativeTest(unittest.TestCase):
    def test_negative_java_refusals_green(self):
        proc = _run_java("ghcjvm.compiler.PerfOptGrinDevirtB3Check")
        for leg in NEGATIVE_MARKERS:
            self.assertIn(leg, proc.stdout, f"missing refusal leg: {leg}")

    def test_negative_no_special_casing(self):
        # Precedent (test_perf_opt_passes_b3_triad.py): the lane's
        # delivered code is scanned; the triad module itself only names
        # these tokens inside its own docstring and token table.
        for path in list(OWNED_SOURCES) + list(NEW_CHECKS):
            code = _code_without_comments(path.read_text(), path.suffix)
            for tok in FORBIDDEN_TOKENS:
                self.assertNotIn(tok, code, f"{path.name} mentions {tok!r}")
            self.assertNotIn("benchmarkharness", code.lower(),
                             f"{path.name} couples to the harness")

    def test_negative_no_new_flags(self):
        texts = []
        diff = subprocess.run(
            ["git", "diff", "HEAD", "--", *[str(p.relative_to(ROOT))
                                           for p in OWNED_SOURCES if p.exists()]],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout
        texts.append("\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++")))
        for path in NEW_CHECKS:
            status = subprocess.run(
                ["git", "status", "--porcelain", "--", str(path.relative_to(ROOT))],
                cwd=ROOT, capture_output=True, text=True, check=True,
            ).stdout.strip()
            if status.startswith("??"):
                texts.append(path.read_text())
            elif status:
                rel = str(path.relative_to(ROOT))
                staged = subprocess.run(
                    ["git", "diff", "HEAD", "--", rel],
                    cwd=ROOT, capture_output=True, text=True, check=True,
                ).stdout
                texts.append("\n".join(
                    line[1:] for line in staged.splitlines()
                    if line.startswith("+") and not line.startswith("+++")))
        blob = "\n".join(texts)
        self.assertNotIn("-dghcjvm", blob.lower(),
                         "added lines contain a -Dghcjvm flag")
        props = set(re.findall(r"[gs]etProperty\(\s*\"([^\"]+)\"", blob))
        props |= set(re.findall(r"getProperty\(\s*\"([^\"]+)\"", blob))
        for prop in props:
            self.assertIn(prop, KNOWN_PROPS,
                          f"new system-property gate {prop!r} not in the known set")

    def test_negative_scope_pin(self):
        # Verify the committed opt-grin-devirt-b3 slice stayed confined to
        # ALLOWED_DIRTY, and that no uncommitted source edits leaked into code
        # trees even when coordinator root hosts live dashboard/scratch outputs.
        committed = subprocess.run(
            ["git", "log", "-1", "--grep=opt-grin-devirt-b3",
             "--name-only", "--pretty=format:"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout.split()
        if committed:
            for path in committed:
                self.assertIn(path, ALLOWED_DIRTY, f"{path} outside slice scope")
        status = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm", "native-hs",
             "benchmarks", "scripts", "tests", "Makefile", "flake.nix"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout.splitlines()
        for line in status:
            parts = line.split()
            if len(parts) >= 2:
                self.assertIn(parts[-1], ALLOWED_DIRTY,
                              f"{parts[-1]} outside lane scope")

    def test_negative_no_report_or_benchmark_edits(self):
        committed = subprocess.run(
            ["git", "log", "-1", "--grep=opt-grin-devirt-b3",
             "--name-only", "--pretty=format:"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout.split()
        for tree in ("benchmarks/suite/", "docs/reports/"):
            hits = [p for p in committed if p.startswith(tree)]
            self.assertEqual(hits, [], f"{tree} must stay untouched")
        bench_diff = subprocess.run(
            ["git", "diff", "HEAD", "--name-only", "--", "benchmarks/suite"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout.strip()
        self.assertEqual(bench_diff, "", "benchmarks/suite must stay untouched")

    def test_negative_no_stash_entries(self):
        # The worktree shares pre-existing stashes from other lanes
        # (never delete another lane's stash); this lane must add none.
        # A stash created on this branch would carry the branch name.
        proc = subprocess.run(
            ["git", "stash", "list"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        )
        for line in proc.stdout.splitlines():
            lowered = line.lower()
            self.assertNotIn("perf/opt-grin-devirt-b3", lowered,
                             f"this lane stashed work: {line}")
            self.assertNotIn("grin-devirt-b3", lowered,
                             f"this lane stashed work: {line}")
            self.assertNotIn("grindevirtb3", lowered,
                             f"this lane stashed work: {line}")

    def test_negative_flag_sprawl_audit_clean(self):
        # Lane-scoped flag-sprawl gate: this lane must introduce zero
        # unregistered flags. The stock `--check` exit code cannot go
        # green here by design: this worktree is sparse (missing
        # dirs flip live buckets to retire-dead), the HEAD-committed
        # registry already drifts on unrelated flags at base, and a
        # `--write` refresh would touch docs/reports, which this lane
        # must not modify. So the committed registry is used read-only
        # (extracted via git, never into docs/) and only the hard
        # failure -- a flag the registry never saw -- fails the lane.
        if not FLAG_AUDIT.exists():
            self.fail("flag-sprawl auditor not present in this checkout")
        reg_blob = subprocess.run(
            ["git", "show", "HEAD:docs/reports/flag-sprawl-registry.json"],
            cwd=ROOT, capture_output=True, text=True, check=False,
        )
        self.assertEqual(reg_blob.returncode, 0,
                         "committed flag-sprawl registry missing at HEAD")
        import tempfile
        with tempfile.NamedTemporaryFile(
                mode="w", suffix=".json", delete=False) as tmp:
            tmp.write(reg_blob.stdout)
            reg_path = tmp.name
        try:
            proc = subprocess.run(
                ["python3", str(FLAG_AUDIT), "--check",
                 "--root", str(ROOT), "--registry", reg_path],
                cwd=ROOT, capture_output=True, text=True, timeout=300)
        finally:
            os.unlink(reg_path)
        unregistered = [line for line in proc.stdout.splitlines()
                        if "unregistered flag" in line]
        self.assertEqual(unregistered, [],
                         f"lane introduces unregistered flags:\n{unregistered}")


class B3ProvenanceTest(unittest.TestCase):
    """Provenance: the slice commit resolves via scoped git log."""

    def test_slice_commit_resolves(self):
        proc = subprocess.run(
            ["git", "log", "--format=%H %s", "--grep=perf(opt-grin-devirt-b3)",
             "--", "jvm/compiler"],
            cwd=ROOT, capture_output=True, text=True, check=False,
        )
        self.assertIn("perf(opt-grin-devirt-b3)", proc.stdout,
                      "slice commit with perf(opt-grin-devirt-b3) not found")

    def test_slice_symbol_resolves(self):
        proc = subprocess.run(
            ["git", "log", "--format=%H %s", "-S",
             "Single-walk direct-loop callee census",
             "--", "jvm/compiler/src/ghcjvm/compiler/opt"],
            cwd=ROOT, capture_output=True, text=True, check=False,
        )
        self.assertIn("perf(opt-grin-devirt-b3)", proc.stdout,
                      "introducing commit for the census note not found")


if __name__ == "__main__":
    unittest.main()
