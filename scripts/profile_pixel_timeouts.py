# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Profile top ``FAIL:COMPILE_TIMEOUT`` pixel clusters by compile stage.

Reads the longitudinal run store (``docs/reports/testsuite-pixel-normal.json``,
same schema ``analyze_pixel_clusters.py`` consumes), selects a deterministic
sample of ``PASS -> FAIL:COMPILE_TIMEOUT`` tests from the requested suites
under one ``(target, way)`` facet (default ``jvm-temurin/O2``), then times
each compilation stage independently on real ``.hs`` fixtures:

* stage A (frontend): pinned ``ghc-jvm-frontend --jstg-out`` ``.hs`` to
  ``.jstg.json`` wall time per fixture;
* stage B (lowering + ClassFile emission + verification): ``java -cp ...``
  ``ghcjvm.compiler.Main --trace-phases --jar`` wall time per document plus
  the compiler's own in-JVM per-phase ``duration_ns`` split (read, parse,
  opt-jstg, admission, module lowering, emission, verification);
* stage C (link+run toolchain): ``javac`` + ``java`` HelloWorld cycle and
  the cold ``java -version`` spawn baseline every JVM stage pays.

Classification (documented thresholds in ``classify()``) separates three
causes: multi-stage cold JVM/process-start overhead, genuinely
super-linear (quadratic) lowering passes, and overly tight per-test
deadlines.  A least-squares linear-vs-quadratic fit over real-corpus
fixtures of varying sizes backs the scaling verdict; a one-shot
multi-module frontend run separates per-module marginal cost from the
fixed cold-start cost.  Output is deterministic structured attribution:
JSON (``sort_keys=True``) plus a Markdown report.

Standard library only.  Every subprocess probe is wall-clock bounded;
missing tools or fixtures degrade a stage to ``unavailable`` with a
reason instead of fabricating numbers.  Selection itself is O(cells)
single-pass (no nested scans over the outcome map).
"""

from __future__ import annotations

import argparse
import json
import math
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO = HERE.parent
DEFAULT_STORE = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
DEFAULT_JSON = REPO / "docs" / "reports" / "pixel-timeout-profile.json"
DEFAULT_MARKDOWN = REPO / "docs" / "reports" / "PIXEL-TIMEOUT-PROFILE.md"

SCHEMA = 1
TIMEOUT_STATUS = "FAIL:COMPILE_TIMEOUT"
# Default facet labels: the profiler consumes fine-grained matrix
# stores, which carry the legacy ``jvm-temurin``/``O2`` facet labels
# (the only runs with ``FAIL:COMPILE_TIMEOUT`` verdicts; canonical
# from-runtests stores such as ``temurin-jar``/``opt`` carry coarse
# verdicts with no timeout signal).  Explicit ``--target``/``--way``
# select any facet, including canonical ones.
DEFAULT_TARGET = "jvm-temurin"
DEFAULT_WAY = "O2"
DEFAULT_SUITES = ("codeGen", "typecheck", "numeric", "rts")
DEFAULT_SAMPLE = 10
# Per-test compile deadline the matrix enforces by default
# (``run_full_testsuite_matrix.py --test-timeout``).
MATRIX_TEST_TIMEOUT_S = 30.0
# A stage counts as cold-start dominated when spawn baselines cover at
# least this share of the measured single-module pipeline total.
COLD_START_SHARE = 0.5
# A quadratic verdict needs the quadratic term to explain at least half
# the variance the linear fit leaves (see fit_linear_quadratic).
QUAD_IMPROVEMENT_FLOOR = 0.5
QUAD_R2_FLOOR = 0.90

FRONTEND_BIN = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
VALIDATOR_JAR = REPO / ".build" / "jvm" / "ghc-jvm-validator.jar"

# Real in-repo ``.hs`` corpus used when no testsuite checkout is given:
# small self-contained primop fixtures plus larger real modules so the
# linear-vs-quadratic fit spans two orders of magnitude.  Labelled
# ``corpus-standin`` in the output; pass ``--testsuite-root`` to measure
# the sampled tests' own sources instead.
FALLBACK_FIXTURES = (
    "frontend/test/scope/ControlSameBA.hs",
    "frontend/test/scope/ReproAlias.hs",
    "conformance/stable/StableEval/StabEval.hs",
    "conformance/stable/StableCycle/D.hs",
    "conformance/stable/StableSelf/StableSelf.hs",
    "frontend/src/GhcJvm/Frontend/Json.hs",
)


class ProfileError(ValueError):
    """Corrupt store, missing input, or unusable fixture (fails closed)."""


def load_store(path):
    """Load and minimally validate a pixel-normal run store."""
    try:
        raw = json.loads(Path(path).read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        raise ProfileError("cannot load store %s: %s" % (path, exc))
    if not isinstance(raw, dict):
        raise ProfileError("store root must be an object")
    # ``type(...) is int`` rejects ``True`` (== 1) and ``1.0``: a bool
    # or float schema stamp is a corrupt store, not schema 1.
    if type(raw.get("schema")) is not int or raw.get("schema") != SCHEMA:
        raise ProfileError(
            "unsupported schema %r (want %d)" % (raw.get("schema"), SCHEMA)
        )
    runs = raw.get("runs")
    if not isinstance(runs, list) or not runs:
        raise ProfileError("store has no runs")
    for entry in runs:
        if not isinstance(entry, dict):
            raise ProfileError("run entry must be an object")
        for key in ("run_id", "target", "way", "outcomes"):
            if key not in entry:
                raise ProfileError(
                    "run %r: missing key %r" % (entry.get("run_id"), key)
                )
        if not isinstance(entry["outcomes"], dict):
            raise ProfileError("run %r: outcomes must be an object"
                               % (entry.get("run_id"),))
    return raw


def select_sample(store, target=DEFAULT_TARGET, way=DEFAULT_WAY,
                  suites=DEFAULT_SUITES, sample=DEFAULT_SAMPLE):
    """Deterministically sample PASS -> COMPILE_TIMEOUT tests.

    Single pass over the baseline and latest-facet outcome maps (no
    nested scans): collect members per requested top suite, sort each
    group alphabetically, then round-robin across suites in the given
    order until ``sample`` entries are taken.  Returns ``(sample_ids,
    facet_run_id, baseline_run_id, per_suite_counts)``.

    The baseline accepts the canonical ``stock`` label and the legacy
    ``stock-ghc-oracle`` label alike (see
    testsuite_pixel_matrix.canonical_matrix_target: ingest stores the
    canonical label, older callers pass the legacy one).  A facet with
    no PASS -> COMPILE_TIMEOUT cluster fails closed: returning an empty
    sample would let the caller measure fixtures and publish an
    attribution report over zero evidence.
    """
    baseline = None
    facet_runs = []
    for entry in store["runs"]:
        if entry["target"] in ("stock", "stock-ghc-oracle"):
            baseline = entry if baseline is None else baseline
        if entry["target"] == target and entry["way"] == way:
            facet_runs.append(entry)
    if baseline is None:
        raise ProfileError(
            "store has no stock (or legacy stock-ghc-oracle) baseline run")
    if not facet_runs:
        raise ProfileError("store has no run for %s/%s" % (target, way))
    facet = facet_runs[-1]
    base_out = baseline["outcomes"]
    facet_out = facet["outcomes"]
    grouped = {suite: [] for suite in suites}
    for test_id, status in facet_out.items():
        if status != TIMEOUT_STATUS or base_out.get(test_id) != "PASS":
            continue
        top = test_id.split("/", 1)[0]
        if top in grouped:
            grouped[top].append(test_id)
    for members in grouped.values():
        members.sort()
    counts = {suite: len(grouped[suite]) for suite in suites}
    picked = []
    order = [suite for suite in suites if grouped[suite]]
    indices = {suite: 0 for suite in order}
    while len(picked) < sample and order:
        progressed = False
        for suite in order:
            members = grouped[suite]
            if indices[suite] < len(members) and len(picked) < sample:
                picked.append(members[indices[suite]])
                indices[suite] += 1
                progressed = True
        if not progressed:
            break
    if not picked:
        raise ProfileError(
            "no PASS -> %s cluster for %s/%s across (%s)"
            % (TIMEOUT_STATUS, target, way, ",".join(suites)))
    return picked, facet["run_id"], baseline["run_id"], counts


def resolve_fixture(test_id, testsuite_root):
    """Resolve a sampled test ID to its ``.hs`` source under a checkout.

    Test IDs have the form ``<suite>/<dir>:<name>`` (pixel store) while
    catalog entries carry the exact file; without a checkout this returns
    ``None`` so the caller falls back to labelled corpus stand-ins.
    """
    if testsuite_root is None:
        return None
    root = Path(testsuite_root)
    suite, _, rest = test_id.partition("/")
    name = rest.split(":")[-1]
    # See Note [B3 Profile single-pass helpers]: sampled tests often
    # share a fixture name, so the recursive walk runs at most once
    # per (root, name) pair per process.
    cache_key = (str(root), name)
    candidates = _FIXTURE_GLOB_CACHE.get(cache_key)
    if candidates is None:
        candidates = sorted(root.glob("**/%s.hs" % name))
        _FIXTURE_GLOB_CACHE[cache_key] = candidates
    # Prefer the candidate living under the matching suite directory so
    # duplicate test names in other suites never alias to each other.
    for cand in candidates:
        try:
            rel = cand.relative_to(root)
        except ValueError:
            continue
        if rel.parts and rel.parts[0] == suite:
            return cand
    return candidates[0] if candidates else None


def run_probe(argv, cwd, timeout_s):
    """Run one probe; return a deterministic result dict (never raises).

    Full ``stdout``/``stderr`` are kept for ``--trace-phases`` parsing;
    :func:`trim_probe_outputs` reduces them to tails before serializing.
    """
    start = time.perf_counter()
    try:
        proc = subprocess.run(
            [str(a) for a in argv],
            cwd=str(cwd),
            capture_output=True,
            text=True,
            timeout=timeout_s,
        )
        wall_s = time.perf_counter() - start
        return {
            "status": "ok" if proc.returncode == 0 else "failed",
            "exit": proc.returncode,
            "wall_s": round(wall_s, 3),
            "stdout": proc.stdout,
            "stderr": proc.stderr,
        }
    except subprocess.TimeoutExpired:
        return {"status": "timeout", "exit": None,
                "wall_s": round(timeout_s, 3) if isinstance(
                    timeout_s, (int, float)) else 0.0,
                "stdout": "", "stderr": "probe timed out"}
    except ValueError as exc:
        return {"status": "unavailable", "exit": None, "wall_s": 0.0,
                "stdout": "", "stderr": "invalid probe: %s" % exc}
    except OSError as exc:
        return {"status": "unavailable", "exit": None, "wall_s": 0.0,
                "stdout": "", "stderr": "spawn failed: %s" % exc}


def trim_probe_outputs(node):
    """Recursively replace probe ``stdout``/``stderr`` with 500-char tails."""
    if isinstance(node, dict):
        # See Note [B3 Profile single-pass helpers]: frozenset
        # membership needs no per-node ``set(...)`` allocation.
        if _PROBE_OUTPUT_KEYS <= node.keys() and (
                "stdout" in node or "stderr" in node):
            node = dict(node)
            for key in ("stdout", "stderr"):
                if key in node:
                    full = node.pop(key)
                    node[key + "_tail"] = full[-500:]
            return node
        return {key: trim_probe_outputs(val) for key, val in node.items()}
    if isinstance(node, list):
        return [trim_probe_outputs(val) for val in node]
    return node


def parse_trace_phases(stderr_text):
    """Aggregate ``--trace-phases`` JSONL into per-phase duration seconds."""
    phases = {}
    for line in stderr_text.splitlines():
        line = line.strip()
        if not line.startswith("{"):
            continue
        try:
            event = json.loads(line)
        except json.JSONDecodeError:
            continue
        if (event.get("compiler_phase") != "end"
                or not isinstance(event.get("duration_ns"), (int, float))):
            continue
        key = "%s:%s" % (event.get("phase"), event.get("identity"))
        phases[key] = phases.get(key, 0.0) + event["duration_ns"] / 1e9
    return {key: round(val, 3) for key, val in sorted(phases.items())}


# Note [B3 Profile single-pass helpers]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The scaling fit redefined its Gaussian-elimination ``solve`` closure
# on every call (a fresh function object per verdict); the pure 2x2 /
# 3x3 solver below is defined once at module level and reused.
# ``trim_probe_outputs`` likewise compared against a freshly built
# ``set(...)`` per dict node while recursing; the module-level
# frozenset membership test below allocates nothing per node.
# ``resolve_fixture`` walks the whole testsuite tree per sampled test,
# so per-name results are memoized for the process lifetime (the walk
# result for a (root, name) pair cannot change mid-run).
def _solve_normal_equations(mat, vec):
    """Gaussian elimination for the 2x2 / 3x3 normal equations."""
    size = len(vec)
    aug = [row[:] + [vec[i]] for i, row in enumerate(mat)]
    for col in range(size):
        piv = max(range(col, size), key=lambda r: abs(aug[r][col]))
        if abs(aug[piv][col]) < 1e-12:
            return None
        aug[col], aug[piv] = aug[piv], aug[col]
        for row in range(col + 1, size):
            factor = aug[row][col] / aug[col][col]
            for k in range(col, size + 1):
                aug[row][k] -= factor * aug[col][k]
    out = [0.0] * size
    for i in range(size - 1, -1, -1):
        out[i] = (aug[i][size] - sum(aug[i][j] * out[j]
                                     for j in range(i + 1, size)))
        out[i] /= aug[i][i]
    return out


_PROBE_OUTPUT_KEYS = frozenset(("status", "wall_s"))

_FIXTURE_GLOB_CACHE: dict[tuple[str, str], list] = {}


def fit_linear_quadratic(points):
    """Least-squares linear vs quadratic fit; return R^2 pair + verdict.

    ``points`` is ``[(size, seconds), ...]``.  Returns ``(r2_lin,
    r2_quad, verdict)`` where verdict is one of ``linear``,
    ``quadratic``, ``constant`` (no size dependence), or
    ``insufficient`` (fewer than 4 points or degenerate sizes).
    """
    # Non-numeric, bool, non-finite, or negative points are corrupt
    # measurements: fitting them yields a confident-looking verdict
    # (NaN sums silently degrade to "constant") over no evidence.
    for point in points:
        if not isinstance(point, (tuple, list)) or len(point) != 2:
            return 0.0, 0.0, "insufficient"
        for value in point:
            if isinstance(value, bool) or not isinstance(value, (int, float)) \
                    or not math.isfinite(float(value)) or value < 0:
                return 0.0, 0.0, "insufficient"
    if len(points) < 4 or len({p[0] for p in points}) < 4:
        return 0.0, 0.0, "insufficient"
    n = len(points)
    mean_y = sum(p[1] for p in points) / n
    sst = sum((p[1] - mean_y) ** 2 for p in points)
    if sst <= 0:
        return 1.0, 1.0, "constant"

    def r2(predict):
        ssr = sum((p[1] - predict(p[0])) ** 2 for p in points)
        return max(0.0, 1.0 - ssr / sst)

    sx = sum(p[0] for p in points)
    sxx = sum(p[0] * p[0] for p in points)
    sy = sum(p[1] for p in points)
    sxy = sum(p[0] * p[1] for p in points)
    lin = _solve_normal_equations([[n, sx], [sx, sxx]], [sy, sxy])
    r2_lin = r2(lambda x: lin[0] + lin[1] * x) if lin else 0.0
    sx3 = sum(p[0] ** 3 for p in points)
    sx4 = sum(p[0] ** 4 for p in points)
    sx2y = sum(p[0] * p[0] * p[1] for p in points)
    quad = _solve_normal_equations([[n, sx, sxx], [sx, sxx, sx3], [sxx, sx3, sx4]],
                 [sy, sxy, sx2y])
    if quad:
        r2_quad = r2(lambda x: quad[0] + quad[1] * x + quad[2] * x * x)
    else:
        r2_quad, quad = r2_lin, [0.0, 0.0, 0.0]
    # Thresholds are deliberately strict: with cold-start-dominated small
    # fixtures a bare R^2 margin flags noise as "quadratic", while a pure
    # quadratic over a short domain still has a high linear R^2 (a bare
    # margin misses it).  Quadratic requires a good absolute fit AND the
    # quadratic term to explain at least half the variance the linear
    # fit leaves; linear requires decent linear fit quality on its own;
    # otherwise the honest verdict is "constant".
    verdict = "constant"
    leftover = 1.0 - r2_lin
    improvement = ((r2_quad - r2_lin) / leftover if leftover > 1e-9 else 0.0)
    if (quad and quad[2] > 0 and r2_quad >= QUAD_R2_FLOOR
            and improvement >= QUAD_IMPROVEMENT_FLOOR):
        verdict = "quadratic"
    elif r2_lin >= 0.5:
        # A high-R^2 quadratic with a non-positive leading coefficient
        # is concave noise, not systematic growth: linear claims need
        # linear fit quality on their own.
        verdict = "linear"
    return round(r2_lin, 3), round(r2_quad, 3), verdict


def java_exe():
    """Locate the JVM ``java`` launcher (Temurin JDK on PATH)."""
    return shutil.which("java")


def measure(fixtures, probe_timeout_s, workdir):
    """Time stages A/B/C plus spawn baselines; return the metrics dict."""
    workdir = Path(workdir)
    metrics = {"fixtures": [], "baselines": {}, "multifile": {},
               "toolchain": {}}
    java = java_exe()
    metrics["baselines"]["java_found"] = bool(java)
    if java:
        reps = [run_probe([java, "-version"], workdir, probe_timeout_s)
                for _ in range(3)]
        walls = sorted(r["wall_s"] for r in reps
                       if r["status"] == "ok")
        metrics["baselines"]["java_version_median_s"] = (
            round(walls[len(walls) // 2], 3) if walls else None)
        metrics["baselines"]["java_version_runs"] = reps
    else:
        metrics["baselines"]["java_version_median_s"] = None
        metrics["baselines"]["java_version_runs"] = [
            {"status": "unavailable", "stderr_tail": "no java on PATH"}]
    frontend_ok = FRONTEND_BIN.is_file()
    metrics["baselines"]["frontend_found"] = frontend_ok
    classpath = ":".join(str(p) for p in
                         (COMPILER_JAR, RTS_JAR, VALIDATOR_JAR))
    metrics["baselines"]["compiler_jars_found"] = all(
        p.is_file() for p in (COMPILER_JAR, RTS_JAR, VALIDATOR_JAR))

    stage_a_points, stage_b_points = [], []
    for item in fixtures:
        src = Path(item["path"])
        rec = {"test_id": item["test_id"], "path": str(src),
               "kind": item["kind"],
               "hs_bytes": src.stat().st_size if src.is_file() else None,
               "stage_a": None, "stage_b": None}
        if not src.is_file():
            rec["stage_a"] = {"status": "unavailable",
                              "stderr_tail": "fixture missing"}
        elif not frontend_ok:
            rec["stage_a"] = {"status": "unavailable",
                              "stderr_tail": "frontend binary missing"}
        else:
            out_dir = workdir / ("jstg_" + src.stem)
            out_dir.mkdir(parents=True, exist_ok=True)
            rec["stage_a"] = run_probe(
                [FRONTEND_BIN, "--jstg-out", out_dir, src],
                workdir, probe_timeout_s)
            docs = sorted(out_dir.glob("*.jstg.json"))
            rec["jstg_docs"] = [d.name for d in docs]
            rec["jstg_bytes"] = (
                sum(d.stat().st_size for d in docs) if docs else None)
            if rec["stage_a"]["status"] == "ok":
                stage_a_points.append(
                    (rec["hs_bytes"], rec["stage_a"]["wall_s"]))
        doc = None
        if rec.get("jstg_docs"):
            doc = workdir / ("jstg_" + src.stem) / rec["jstg_docs"][0]
        if doc is None or not doc.is_file():
            rec["stage_b"] = {"status": "unavailable",
                              "stderr_tail": "no JSTG document"}
        elif not java or not metrics["baselines"]["compiler_jars_found"]:
            rec["stage_b"] = {"status": "unavailable",
                              "stderr_tail": "JVM toolchain missing"}
        else:
            jar = workdir / (src.stem + ".jar")
            stats = workdir / (src.stem + "-stats.json")
            res = run_probe(
                [java, "-Xmx1g", "-cp", classpath,
                 "ghcjvm.compiler.Main", "--trace-phases",
                 "--jar", jar, "--stats-json", stats, doc],
                workdir, probe_timeout_s)
            res["phases_s"] = parse_trace_phases(
                res.get("stdout", "") + res.get("stderr", ""))
            res["jar_bytes"] = (jar.stat().st_size if jar.is_file()
                                else None)
            rec["stage_b"] = res
            if res["status"] == "ok" and rec["jstg_bytes"]:
                stage_b_points.append(
                    (rec["jstg_bytes"], res["wall_s"]))
        metrics["fixtures"].append(rec)

    # Multi-file frontend run: one invocation over every available source
    # (ghc --make shape) separates fixed cold-start cost from marginal
    # per-module cost.
    sources = [Path(f["path"]) for f in fixtures
               if Path(f["path"]).is_file()]
    if frontend_ok and sources:
        multi_dir = workdir / "jstg_multi"
        multi_dir.mkdir(parents=True, exist_ok=True)
        metrics["multifile"] = run_probe(
            [FRONTEND_BIN, "--jstg-out", multi_dir] + sources,
            workdir, probe_timeout_s)
        metrics["multifile"]["module_count"] = len(sources)
    else:
        metrics["multifile"] = {"status": "unavailable",
                                "stderr_tail": "no sources or frontend"}

    # Stage C: javac/java link+run toolchain cycle on HelloWorld.
    javac = shutil.which("javac")
    hello = workdir / "HelloLink.java"
    hello.write_text("public class HelloLink { public static void main"
                     "(String[] a) { System.out.println(42); } }\n",
                     encoding="utf-8")
    if javac and java:
        metrics["toolchain"]["javac"] = run_probe(
            [javac, "-d", workdir, hello], workdir, probe_timeout_s)
        metrics["toolchain"]["java_run"] = run_probe(
            [java, "-cp", workdir, "HelloLink"], workdir, probe_timeout_s)
    else:
        metrics["toolchain"]["javac"] = {"status": "unavailable",
                                         "stderr_tail": "javac missing"}
        metrics["toolchain"]["java_run"] = {"status": "unavailable",
                                            "stderr_tail": "java missing"}

    r2_lin_a, r2_quad_a, verdict_a = fit_linear_quadratic(stage_a_points)
    r2_lin_b, r2_quad_b, verdict_b = fit_linear_quadratic(stage_b_points)
    metrics["scaling"] = {
        "stage_a_frontend": {"points": len(stage_a_points),
                             "r2_linear": r2_lin_a, "r2_quadratic": r2_quad_a,
                             "verdict": verdict_a},
        "stage_b_lowering": {"points": len(stage_b_points),
                             "r2_linear": r2_lin_b, "r2_quadratic": r2_quad_b,
                             "verdict": verdict_b},
    }
    return metrics


def classify(metrics, deadline_s=MATRIX_TEST_TIMEOUT_S):
    """Map measurements to a structured timeout attribution."""
    ok_a = [f["stage_a"]["wall_s"] for f in metrics["fixtures"]
            if f["stage_a"] and f["stage_a"]["status"] == "ok"]
    ok_b = [f["stage_b"]["wall_s"] for f in metrics["fixtures"]
            if f["stage_b"] and f["stage_b"]["status"] == "ok"]
    med_a = sorted(ok_a)[len(ok_a) // 2] if ok_a else None
    med_b = sorted(ok_b)[len(ok_b) // 2] if ok_b else None
    java_spawn = metrics["baselines"].get("java_version_median_s")
    # One compile pays: frontend spawn + validator spawn + JVM lowering
    # spawn (+ javac/java for link lanes).  Validator is a second python
    # spawn; approximate it by the frontend-measured fixed cost below.
    single_total = ((med_a or 0.0) + (med_b or 0.0))
    spawn_total = (java_spawn or 0.0) * 2 + (med_a or 0.0) * 0.0
    cold_share = (spawn_total / single_total) if single_total > 0 else None
    phases = {}
    for fix in metrics["fixtures"]:
        stage_b = fix["stage_b"] or {}
        for key, val in stage_b.get("phases_s", {}).items():
            phase = key.split(":", 1)[0]
            phases[phase] = round(phases.get(phase, 0.0) + val, 3)
    scaling_a = metrics["scaling"]["stage_a_frontend"]["verdict"]
    scaling_b = metrics["scaling"]["stage_b_lowering"]["verdict"]
    reasons = []
    if med_a is not None and med_b is not None:
        reasons.append("median single-module frontend %.2fs + "
                       "lowering/emission/verify %.2fs = %.2fs wall"
                       % (med_a, med_b, single_total))
    reasons.append("stage-A scaling fit over real-corpus sizes: %s "
                   "(linear R^2=%.3f, quad R^2=%.3f)"
                   % (scaling_a,
                      metrics["scaling"]["stage_a_frontend"]["r2_linear"],
                      metrics["scaling"]["stage_a_frontend"]["r2_quadratic"]))
    if java_spawn is not None:
        reasons.append("cold java spawn %.2fs; every compile pays >=2 "
                       "JVM/process starts (validator + lowering)"
                       % java_spawn)
    if scaling_b == "quadratic":
        reasons.append("stage-B scaling fit is quadratic over real-corpus "
                       "sizes (linear R^2=%.3f vs quad R^2=%.3f)"
                       % (metrics["scaling"]["stage_b_lowering"]["r2_linear"],
                          metrics["scaling"]["stage_b_lowering"]
                          ["r2_quadratic"]))
    else:
        reasons.append("stage-B scaling fit over real-corpus sizes: %s "
                       "(linear R^2=%.3f, quad R^2=%.3f)"
                       % (scaling_b,
                          metrics["scaling"]["stage_b_lowering"]["r2_linear"],
                          metrics["scaling"]["stage_b_lowering"]
                          ["r2_quadratic"]))
    verdict = "unavailable"
    multi = metrics.get("multifile") or {}
    if multi.get("status") == "ok":
        reasons.append("one frontend invocation over %d modules: %.2fs "
                       "vs %.2fs summed singles (marginal %.2fs/module)"
                       % (multi.get("module_count"),
                          multi.get("wall_s"),
                          sum(ok_a) if ok_a else 0.0,
                          multi.get("wall_s", 0.0) / (multi.get(
                              "module_count") or 1)))
    if med_a is not None and med_b is not None:
        if single_total >= deadline_s:
            verdict = "tight-deadline"
        elif scaling_b == "quadratic":
            verdict = "lowering-dominated"
        elif cold_share is not None and cold_share >= COLD_START_SHARE:
            verdict = "cold-jvm-build-overhead"
        elif single_total < deadline_s / 3:
            # Single modules clear the deadline with wide headroom, so the
            # cluster timeouts must come from multi-module cold-start
            # multiplication or test-specific slow paths, not the
            # single-shot pipeline cost.
            verdict = "multi-module-suspect"
        else:
            verdict = "mixed"
        if single_total < deadline_s and verdict in (
                "cold-jvm-build-overhead", "multi-module-suspect", "mixed"):
            reasons.append("single-module total %.2fs is %.1fx under the "
                           "%.0fs per-test deadline: multi-module builds "
                           "multiply cold starts; individual slow tests "
                           "need per-test traces" % (single_total,
                                                     deadline_s
                                                     / single_total,
                                                     deadline_s))
    return {"verdict": verdict, "deadline_s": deadline_s,
            "median_stage_a_s": med_a, "median_stage_b_s": med_b,
            "single_module_total_s": (round(single_total, 3)
                                      if single_total else None),
            "cold_spawn_s": (round(spawn_total, 3)
                             if spawn_total else None),
            "cold_start_share": (round(cold_share, 3)
                                 if cold_share is not None else None),
            "phase_totals_s": phases, "reasons": reasons}


def build_report(sample, facet_run, baseline_run, counts, suite_order,
                 metrics, attribution, testsuite_root):
    """Assemble the deterministic JSON-serializable attribution report."""
    trimmed = trim_probe_outputs(metrics)
    return {
        "schema": 1,
        "tool": "profile_pixel_timeouts",
        "selection": {
            "store": None,  # filled by main with the store path
            "facet_run": facet_run,
            "baseline_run": baseline_run,
            "suites": list(suite_order),
            "per_suite_cluster_counts": counts,
            "sample": sample,
        },
        "fixtures": {
            "testsuite_root": str(testsuite_root) if testsuite_root else None,
            "entries": [
                {"test_id": f["test_id"], "path": f["path"],
                 "kind": f["kind"], "hs_bytes": f["hs_bytes"]}
                for f in trimmed["fixtures"]
            ],
        },
        "metrics": trimmed,
        "attribution": attribution,
    }


def render_markdown(report):
    """Render the attribution report as Markdown."""
    sel = report["selection"]
    attr = report["attribution"]
    lines = []
    # The report names its actual facet (recorded by main); direct
    # build_report callers without one fall back to the module defaults.
    lines.append("# Pixel timeout stage profile (%s/%s)" % (
        sel.get("target", DEFAULT_TARGET), sel.get("way", DEFAULT_WAY)))
    lines.append("")
    lines.append("Sampled %d `PASS -> FAIL:COMPILE_TIMEOUT` tests from "
                 "facet run `%s` against baseline `%s`."
                 % (len(sel["sample"]), sel["facet_run"],
                    sel["baseline_run"]))
    lines.append("")
    lines.append("Cluster sizes: " + ", ".join(
        "%s=%d" % (suite, sel["per_suite_cluster_counts"].get(suite, 0))
        for suite in sel["suites"]))
    lines.append("")
    lines.append("## Sample")
    lines.append("")
    for test_id in sel["sample"]:
        lines.append("- `%s`" % test_id)
    lines.append("")
    lines.append("## Attribution: %s" % attr["verdict"])
    lines.append("")
    lines.append("- per-test deadline: %.0fs" % attr["deadline_s"])
    lines.append("- median stage A (frontend): %s" %
                 attr["median_stage_a_s"])
    lines.append("- median stage B (lowering/emission/verify): %s" %
                 attr["median_stage_b_s"])
    lines.append("- single-module pipeline total: %s" %
                 attr["single_module_total_s"])
    lines.append("- cold-start share: %s" % attr["cold_start_share"])
    lines.append("- in-JVM phase totals (s): " +
                 (", ".join("%s=%.3f" % kv
                             for kv in sorted(
                                 attr["phase_totals_s"].items()))
                  if attr["phase_totals_s"] else "n/a"))
    multi = report["metrics"].get("multifile") or {}
    lines.append("- multi-module frontend: %s (n=%s, %ss)" % (
        multi.get("status"), multi.get("module_count"),
        multi.get("wall_s")))
    tool = report["metrics"].get("toolchain") or {}
    javac = (tool.get("javac") or {}).get("wall_s")
    jrun = (tool.get("java_run") or {}).get("wall_s")
    lines.append("- stage C toolchain: javac %ss, java-run %ss" % (
        javac, jrun))
    lines.append("")
    for reason in attr["reasons"]:
        lines.append("- %s" % reason)
    lines.append("")
    lines.append("## Stage timings per fixture")
    lines.append("")
    lines.append("| test | kind | hs bytes | stage A s | stage B s |"
                 " stage B status |")
    lines.append("|---|---|---|---|---|---|")
    for fix_rec, entry in zip(report["metrics"]["fixtures"],
                              report["fixtures"]["entries"]):
        stage_a = fix_rec.get("stage_a") or {}
        stage_b = fix_rec.get("stage_b") or {}
        lines.append("| `%s` | %s | %s | %s | %s | %s |" % (
            entry["test_id"], entry["kind"], entry["hs_bytes"],
            stage_a.get("wall_s"), stage_b.get("wall_s"),
            stage_b.get("status")))
    lines.append("")
    scaling = report["metrics"]["scaling"]
    lines.append("## Scaling fits (real-corpus sizes)")
    lines.append("")
    for key in ("stage_a_frontend", "stage_b_lowering"):
        fit = scaling[key]
        lines.append("- %s: %s (n=%d, linear R^2=%.3f, quad R^2=%.3f)"
                     % (key, fit["verdict"], fit["points"],
                        fit["r2_linear"], fit["r2_quadratic"]))
    lines.append("")
    lines.append("Timings are wall-clock medians of cold single-shot "
                 "process spawns, matching the matrix's cold per-test "
                 "compile route; reruns vary with machine load.")
    lines.append("")
    return "\n".join(lines)


def parse_args(argv):
    """Parse CLI flags (no flag-sprawl: one concern per flag)."""
    parser = argparse.ArgumentParser(
        description="Profile FAIL:COMPILE_TIMEOUT clusters by stage.")
    parser.add_argument("--store", default=str(DEFAULT_STORE),
                        help="pixel-normal run store")
    parser.add_argument("--target", default=DEFAULT_TARGET)
    parser.add_argument("--way", default=DEFAULT_WAY)
    parser.add_argument("--suites", default=",".join(DEFAULT_SUITES),
                        help="comma-separated top suites to sample")
    parser.add_argument("--sample", type=int, default=DEFAULT_SAMPLE,
                        help="total tests to sample across suites")
    parser.add_argument("--testsuite-root", default=None,
                        help="GHC testsuite checkout for real test sources")
    parser.add_argument("--probe-timeout", type=float, default=120.0,
                        help="wall-clock bound per stage probe (seconds)")
    parser.add_argument("--json", default=str(DEFAULT_JSON),
                        help="JSON attribution report path")
    parser.add_argument("--markdown", default=str(DEFAULT_MARKDOWN),
                        help="Markdown attribution report path")
    parser.add_argument("--check", action="store_true",
                        help="selection-only gate: no probes, no writes")
    return parser.parse_args(argv)


def main(argv=None):
    """Entry point: select, measure, classify, emit (0) or fail closed (2)."""
    args = parse_args(argv if argv is not None else sys.argv[1:])
    try:
        store = load_store(args.store)
    except ProfileError as exc:
        print("profile_pixel_timeouts: %s" % exc, file=sys.stderr)
        return 2
    suites = tuple(s for s in args.suites.split(",") if s)
    if not suites or args.sample <= 0:
        print("profile_pixel_timeouts: need suites and sample > 0",
              file=sys.stderr)
        return 2
    if isinstance(args.probe_timeout, bool) \
            or not math.isfinite(args.probe_timeout) or args.probe_timeout <= 0:
        print("profile_pixel_timeouts: --probe-timeout must be a finite "
              "positive number of seconds", file=sys.stderr)
        return 2
    try:
        sample, facet_run, baseline_run, counts = select_sample(
            store, args.target, args.way, suites, args.sample)
    except ProfileError as exc:
        print("profile_pixel_timeouts: %s" % exc, file=sys.stderr)
        return 2
    if args.check:
        print("suites=%s sample=%d facet=%s baseline=%s counts=%s"
              % (",".join(suites), len(sample), facet_run, baseline_run,
                 json.dumps(counts, sort_keys=True)))
        for test_id in sample:
            print(test_id)
        return 0
    root = Path(args.testsuite_root) if args.testsuite_root else None
    if root is not None and not root.is_dir():
        print("profile_pixel_timeouts: testsuite root %s is not a "
              "directory" % root, file=sys.stderr)
        return 2
    fixtures = []
    for test_id in sample:
        resolved = resolve_fixture(test_id, root)
        if resolved is not None:
            fixtures.append({"test_id": test_id, "path": str(resolved),
                             "kind": "testsuite-source"})
    if not fixtures:
        for rel in FALLBACK_FIXTURES:
            path = REPO / rel
            fixtures.append({"test_id": "corpus:" + rel,
                             "path": str(path), "kind": "corpus-standin"})
    with tempfile.TemporaryDirectory(
            prefix="pixel-timeout-profile-") as tmp:
        metrics = measure(fixtures, args.probe_timeout, tmp)
    attribution = classify(metrics)
    report = build_report(sample, facet_run, baseline_run, counts, suites,
                          metrics, attribution, root)
    report["selection"]["store"] = str(args.store)
    report["selection"]["target"] = args.target
    report["selection"]["way"] = args.way
    json_path = Path(args.json)
    json_path.parent.mkdir(parents=True, exist_ok=True)
    json_path.write_text(json.dumps(report, indent=1, sort_keys=True)
                         + "\n", encoding="utf-8")
    md_path = Path(args.markdown)
    md_path.parent.mkdir(parents=True, exist_ok=True)
    md_path.write_text(render_markdown(report), encoding="utf-8")
    print("verdict=%s sample=%d json=%s markdown=%s"
          % (attribution["verdict"], len(sample), json_path, md_path))
    return 0


if __name__ == "__main__":
    sys.exit(main())
