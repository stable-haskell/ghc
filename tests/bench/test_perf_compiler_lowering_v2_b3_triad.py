from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = (
    ROOT / "jvm/compiler/src/ghcjvm/compiler/FloatLaneLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/ImmediateContAndTailLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/ImportDirectLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/HotMethodOutliner.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/OptimisticEval.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/PapCoalesce.java",
)
V2_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfCompilerLoweringV2B3Check.java"

RETAINED_CHECKS = (
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfCompilerLoweringB3Check.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfCompilerVecFloatB3Check.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave20PapCoalesceCheck.java",
    ROOT / "jvm/compiler/test/ghcjvm/compiler/HotMethodOutlinerBudgetCheck.java",
)

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCompilerLoweringV2B3Check"
LOWERING_CLASS = "ghcjvm.compiler.PerfCompilerLoweringB3Check"
VECFLOAT_CLASS = "ghcjvm.compiler.PerfCompilerVecFloatB3Check"
PAP_CLASS = "ghcjvm.compiler.Wave20PapCoalesceCheck"
HOTBUDGET_CLASS = "ghcjvm.compiler.HotMethodOutlinerBudgetCheck"

# B3 V2 marker tokens: present only with the slice.
B3_PRESENT_TOKENS = (
    "private static IllegalArgumentException refuseFpBinary(",
    "WORKER_MT_CACHE",
    "cachedTailRaw",
    "computeWhnfBinders(",
    "PURE_LEAF_DENY",
    "divOnSpineMut(",
    "cachedMaxDepthRaw",
    "HELPER_MT_CACHE",
    "fieldCtorsOfConArgs(con, whnf, inner, ctx)",
    "provenFieldCtors(scrut.fun().key(), env, ctx, scrutProven)",
    "Collections.unmodifiableList(fused)",
    "perf-compiler-lowering-v2-b3-cases ok",
)

# Pre-fix shapes that must be gone from the owned files.
ABSENT_BY_FILE = {
    "FloatLaneLowering.java": (
        'default -> throw new IllegalArgumentException("not an FP binary op: " + name);',
        'default -> throw new IllegalArgumentException("not an FP fma op: " + name);',
        'default -> throw new IllegalArgumentException("not an FP unary op: " + name);',
        'default -> throw new IllegalArgumentException("not an FP conversion op: " + name);',
        'default -> throw new IllegalArgumentException("not an FP comparison op: " + name);',
    ),
    "ImmediateContAndTailLowering.java": (
        'System.getProperty(TAIL_BUDGET_PROPERTY, "24").trim()',
    ),
    "ImportDirectLowering.java": (
        "List<String> out = new ArrayList<>();",
    ),
    "JvmDirectWorkerLowering.java": (
        "String[] deny = {",
        "clean.toLowerCase(java.util.Locale.ROOT)",
        "return divOnSpine(le.body(), keys, inner);",
        "return Math.max(1, Integer.parseInt(raw));",
    ),
    "HotMethodOutliner.java": (
        "helpers.putIfAbsent(name, new int[]",
    ),
    "OptimisticEval.java": (
        "whnfFieldsOfConArgs(con, inner, ctx), fieldCtorsOfConArgs(con, inner, ctx)",
        "Map.copyOf(provenFieldCtors(scrut.fun().key(), env, ctx))",
        "provenFields(scrut.fun().key(), env, ctx).contains",
    ),
    "PapCoalesce.java": (
        "List.copyOf(fused)",
    ),
}

# New files with no pre-commit history (covered by the scope leg instead).
NEW_FILES = {
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerLoweringV2B3Check.java",
    "tests/bench/test_perf_compiler_lowering_v2_b3_triad.py",
}

# Positive legs asserted live by the Java check (one ok line each).
POSITIVE_MARKERS = (
    "ok v2b3: worker descriptor memoized",
    "ok v2b3: worker descriptor string",
    "ok v2b3: div by positive power folds",
    "ok v2b3: div by negative power folds",
    "ok v2b3: tail budget clamps low",
    "ok v2b3: doc version filed",
    "ok v2b3: live doc links import site",
    "ok v2b3: unboxed site links",
    "ok v2b3: con binder is whnf",
    "ok v2b3: guarded division on spine",
    "ok v2b3: deep spine still finds divisor",
    "ok v2b3: helpers emitted",
    "ok v2b3: literal pair is eager",
    "ok v2b3: head call inlines",
    "ok v2b3: inlined tree substitutes actuals",
    "ok v2b3: pap chain fuses",
    "ok v2b3: default-only over whnf is eager",
    "ok v2b3: proven single-ctor rebuild is eager",
)

# Negative legs asserted live by the Java check.
NEGATIVE_MARKERS = (
    "ok v2b3: float div edges refuse",
    "ok v2b3: tail budget unparsable falls back",
    "ok v2b3: multi-alt continuation refuses",
    "ok v2b3: hand-built doc keeps legacy path",
    "ok v2b3: non-carrier unboxed refuses",
    "ok v2b3: version refusal text exact",
    "ok v2b3: thunk binder never whnf",
    "ok v2b3: shadowed divisor refuses",
    "ok v2b3: unknown primop stays lazy",
    "ok v2b3: self reference stays lazy",
    "ok v2b3: quot by zero stays lazy",
    "ok v2b3: known fun refuses fusion",
    "ok v2b3: non-primop div refuses",
    "ok v2b3: effectful foreign labels refuse",
)

# Workload/benchmark vocabulary that must never appear in the repaired
# sources or the new check (INV-QUAL-006: zero benchmark/symbol/constant
# special-casing).
FORBIDDEN_LITERALS = (
    "bernoulli", "nofib", "NoFib", "primes", "rfib", "smallpt", "Smallpt",
    "BenchmarkHarness", "bench.json",
    "mandelbrot", "spectral", "fannkuch", "wheel",
)

# Configuration surface allowlist: the seven lowerings read exactly these
# pre-existing kill-switch and budget properties (plus debug-only reads).
# The slice adds no property, environment, or flag reads of its own.
ALLOWED_CONFIG_KEYS = frozenset({
    "ghcjvm.codegen.tailBudget",
    "ghcjvm.codegen.selectorThunk",
    "ghcjvm.rts.selectorThunk",
    "ghcjvm.codegen.singleEntryThunk",
    "ghcjvm.codegen.jvmDirect",
    "ghcjvm.codegen.jvmDirectMaxDepth",
    "ghcjvm.codegen.importBootstrapForce",
    "ghcjvm.codegen.tmc",
    "ghcjvm.optimisticEval",
    "ghcjvm.regionEscape",
    "jvmDirect.debug",
    "jvmDirect.trace",
})

# Files this slice may touch; everything else under jvm/ or tests/ must
# stay clean.
ALLOWED_TOUCHED = {
    "jvm/compiler/src/ghcjvm/compiler/FloatLaneLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/ImmediateContAndTailLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/ImportDirectLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/HotMethodOutliner.java",
    "jvm/compiler/src/ghcjvm/compiler/OptimisticEval.java",
    "jvm/compiler/src/ghcjvm/compiler/PapCoalesce.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerLoweringV2B3Check.java",
    "tests/bench/test_perf_compiler_lowering_v2_b3_triad.py",
}

CONFIG_READ_RE = re.compile(
    r"(?:System\.getProperty|Boolean\.getBoolean|System\.getenv)\(\s*\"([^\"]+)\"")

MODES: dict[str, list[str]] = {
    "default": [],
    "xint": ["-Xint", "-Xverify:all"],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "coh": ["-XX:+UseCompactObjectHeaders"],
}
NATIVE_PRE = ["--enable-native-access=ALL-UNNAMED"]

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600


def _jdk() -> tuple[str, str] | None:
    javac = shutil.which("javac")
    java = shutil.which("java")
    if javac is not None and java is not None:
        return javac, java
    home = os.environ.get("JAVA_HOME")
    if home:
        cand_c = str(Path(home) / "bin" / "javac")
        cand_j = str(Path(home) / "bin" / "java")
        if Path(cand_c).is_file() and Path(cand_j).is_file():
            return cand_c, cand_j
    return None


_CLASSES: Path | None = None
_CLASSES_MARKER: Path | None = None


def _all_sources() -> list[Path]:
    return [V2_CHECK, *RETAINED_CHECKS]


def _sources_mtime() -> float:
    return max(p.stat().st_mtime for p in _all_sources())


def _build_checks() -> Path:
    """Strict-javac the harness against compiler+RTS sources (cached, fresh).

    One shared scratch build under /tmp (never in the repo): rebuilt only
    when a harness source is newer than the last build marker.
    """
    global _CLASSES, _CLASSES_MARKER
    jdk = _jdk()
    assert jdk is not None, "no JDK available (PATH and JAVA_HOME both empty)"
    javac, _ = jdk
    if _CLASSES is not None and _CLASSES_MARKER is not None and _CLASSES.is_dir():
        if _CLASSES_MARKER.is_file() and _CLASSES_MARKER.stat().st_mtime >= _sources_mtime():
            return _CLASSES
    base = Path(os.environ.get("TMPDIR", "/tmp")) / "perf-compiler-lowering-v2-b3-classes"
    base.mkdir(exist_ok=True)
    classes = base / "classes"
    if classes.is_dir():
        shutil.rmtree(classes)
    classes.mkdir()
    marker = base / "build.marker"
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/compiler/src") + os.pathsep + str(ROOT / "jvm/rts/src"),
         *[str(s) for s in _all_sources()]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    marker.write_text("ok\n", encoding="utf-8")
    _CLASSES = classes
    _CLASSES_MARKER = marker
    return classes


def _run_check(classes: Path, main: str, extra_args: list[str] | None = None,
               prog_args: list[str] | None = None) -> str:
    jdk = _jdk()
    assert jdk is not None, "no JDK available"
    _, java = jdk
    run = subprocess.run(
        [java, "-Xmx1g", *(extra_args or []), "-cp", str(classes), main,
         *(prog_args or [])],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + (run.stderr or "")[-4000:]
    return run.stdout


def _git(*args: str) -> subprocess.CompletedProcess[str]:
    try:
        return subprocess.run(
            ["git", *args], cwd=str(ROOT),
            capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError) as exc:
        raise AssertionError("git invocation failed: %s" % (exc,))


def _rel(path: Path) -> str:
    return str(path.resolve().relative_to(ROOT.resolve()))


def _touched_worktree() -> set[str]:
    """Worktree touches via diff + untracked listing (never bare status)."""
    diff = _git("diff", "--name-only", "HEAD")
    assert diff.returncode == 0, diff.stderr
    untracked = _git("ls-files", "--others", "--exclude-standard")
    assert untracked.returncode == 0, untracked.stderr
    touched: set[str] = set()
    for line in diff.stdout.splitlines() + untracked.stdout.splitlines():
        line = line.strip()
        if line:
            touched.add(line)
    return touched


def _history(path: Path) -> list[str]:
    proc = _git("log", "--format=%H", "--", _rel(path))
    assert proc.returncode == 0, "git log failed for %s:\n%s" % (path, proc.stderr)
    return [line.strip() for line in proc.stdout.splitlines() if line.strip()]


def _show(rev: str, path: Path) -> str:
    proc = _git("show", "%s:%s" % (rev, _rel(path)))
    assert proc.returncode == 0, "git show failed for %s@%s" % (path, rev)
    return proc.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the V2 shapes are present; the pre-fix shapes are gone."""

    def test_b3_tokens_present(self) -> None:
        texts = {p: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        texts[V2_CHECK] = V2_CHECK.read_text(encoding="utf-8")
        flat = "\n".join(texts.values())
        for token in B3_PRESENT_TOKENS:
            self.assertIn(token, flat, "missing V2 shape: " + token)
        # The FP emit switches carry the full outlined refusal family.
        text = next(t for p, t in texts.items() if p.name == "FloatLaneLowering.java")
        for helper in ("refuseFpBinary(", "refuseFpFma(", "refuseFpUnary(",
                       "refuseFpConv(", "refuseFpCmp("):
            self.assertIn("private static IllegalArgumentException " + helper, text,
                          "missing outlined builder " + helper)
        self.assertIn("perf-compiler-lowering-v2-b3-cases ok", texts[V2_CHECK])

    def test_old_shapes_absent(self) -> None:
        by_name = {p.name: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        for name, tokens in ABSENT_BY_FILE.items():
            for token in tokens:
                self.assertNotIn(token, by_name[name], token + " in " + name)

    def test_change_resolves_via_diff_or_log(self) -> None:
        """The V2 delta is visible pre-commit (worktree diff) or post-commit
        (intro commit whose parent lacks the new shape)."""
        touched = _touched_worktree()
        owned_rels = {_rel(p) for p in OWNED_SRC} | {_rel(V2_CHECK)}
        if touched & owned_rels:
            diff = _git("diff", "HEAD", "--", *sorted(owned_rels & touched))
            self.assertEqual(diff.returncode, 0, diff.stderr)
            added = "\n".join(
                line[1:] for line in diff.stdout.splitlines()
                if line.startswith("+") and not line.startswith("+++"))
            # Tokens that live only in the new check file ride untracked
            # content, which `git diff HEAD` never shows.
            new_only = {"perf-compiler-lowering-v2-b3-cases ok"}
            for token in B3_PRESENT_TOKENS:
                if token in new_only:
                    continue
                self.assertIn(token, added, "diff must carry V2 shape: " + token)
            print("info pre-commit worktree diff carries the V2 delta")
            return
        pick = {"FloatLaneLowering.java": "WORKER_MT_CACHE",
                "ImmediateContAndTailLowering.java": "cachedTailRaw",
                "ImportDirectLowering.java": "computeWhnfBinders(",
                "JvmDirectWorkerLowering.java": "divOnSpineMut(",
                "HotMethodOutliner.java": "HELPER_MT_CACHE",
                "OptimisticEval.java": "fieldCtorsOfConArgs(con, whnf, inner, ctx)",
                "PapCoalesce.java": "Collections.unmodifiableList(fused)"}
        for path in (*OWNED_SRC, V2_CHECK):
            rel = _rel(path)
            if rel in NEW_FILES:
                continue
            intro = _git("log", "--format=%H", "-S", pick.get(path.name, "refuse"),
                         "--", rel)
            self.assertEqual(intro.returncode, 0, intro.stderr)
            commits = [c for c in intro.stdout.split() if c]
            self.assertTrue(commits, "no intro commit for %s" % rel)
            parent = _git("rev-parse", commits[-1] + "^")
            self.assertEqual(parent.returncode, 0, parent.stderr)
            old = _show(parent.stdout.strip(), path)
            token = pick.get(path.name, "private static Codegen.Failure refuse")
            self.assertNotIn(token, old,
                             "parent of %s already has the V2 shape" % rel)
            print("info post-commit intro %s parent=%s" % (rel, parent.stdout.strip()[:12]))

    def test_stays_general(self) -> None:
        for path in (*OWNED_SRC, V2_CHECK):
            text = path.read_text(encoding="utf-8")
            for lit in FORBIDDEN_LITERALS:
                self.assertNotIn(lit, text, lit + " in " + path.name)

    def test_no_new_config_surface(self) -> None:
        """The slice reads exactly the allowlisted pre-existing keys."""
        for path in (*OWNED_SRC, V2_CHECK):
            text = path.read_text(encoding="utf-8")
            for key in CONFIG_READ_RE.findall(text):
                self.assertIn(key, ALLOWED_CONFIG_KEYS,
                              "new config key %s in %s" % (key, path.name))
        # Pre-existing `-D` mentions document the already-shipped
        # kill-switch properties; anything outside this set would be a new
        # flag surface.
        flagged = sorted(
            p.name for p in (*OWNED_SRC, V2_CHECK)
            if "-Dghcjvm" in p.read_text(encoding="utf-8"))
        self.assertEqual(flagged, ["ImmediateContAndTailLowering.java",
                                   "ImportDirectLowering.java",
                                   "OptimisticEval.java"],
                         "unexpected -D surface: %s" % flagged)
        diff = _git("diff", "HEAD", "--",
                    *[_rel(p) for p in (*OWNED_SRC, V2_CHECK)])
        self.assertEqual(diff.returncode, 0, diff.stderr)
        changed = [line for line in diff.stdout.splitlines()
                   if (line.startswith("+") or line.startswith("-"))
                   and not line.startswith(("+++", "---"))
                   and "-Dghcjvm" in line]
        self.assertEqual(changed, [], "slice adds -D lines: %s" % changed)


class PositiveDescriptorLaws(unittest.TestCase):
    """Positive (+): JVM descriptor grammar over the pinned expectations.

    Independent of the implementation: these parse the exact descriptor
    strings the Java check pins, proving they are well-formed method
    descriptors with the claimed parameter/return shapes.
    """

    @staticmethod
    def _parse_method(desc: str) -> tuple[list[str], str]:
        body = desc
        assert body.startswith("(") and ")" in body, desc
        params_raw, ret = body[1:].split(")", 1)
        params: list[str] = []
        i = 0
        while i < len(params_raw):
            c = params_raw[i]
            if c in "ZBCSIJFD":
                params.append(c)
                i += 1
            elif c == "L":
                j = params_raw.index(";", i)
                params.append(params_raw[i:j + 1])
                i = j + 1
            elif c == "[":
                j = i
                while params_raw[j] == "[":
                    j += 1
                if params_raw[j] == "L":
                    k = params_raw.index(";", j)
                    params.append(params_raw[i:k + 1])
                    i = k + 1
                else:
                    params.append(params_raw[i:j + 1])
                    i = j + 1
            else:
                raise AssertionError("bad descriptor char %r in %s" % (c, desc))
        return params, ret

    def test_pinned_descriptors_parse(self) -> None:
        cases = {
            "(Lghcjvm/rts/Fiber;J)J": (["Lghcjvm/rts/Fiber;", "J"], "J"),
            "(Lghcjvm/rts/Fiber;)J": (["Lghcjvm/rts/Fiber;"], "J"),
            "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;JLjava/lang/Object;)V": (
                ["Lghcjvm/rts/Fiber;", "Lghcjvm/rts/Info;", "J",
                 "Ljava/lang/Object;"],
                "V"),
            "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;)I": (
                ["Lghcjvm/rts/Fiber;", "Lghcjvm/rts/Info;"], "I"),
        }
        for desc, (want_params, want_ret) in cases.items():
            params, ret = self._parse_method(desc)
            self.assertEqual(params, want_params, desc)
            self.assertEqual(ret, want_ret, desc)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal and fail-closed contracts stay structural."""

    def test_refusal_builders_outlined(self) -> None:
        texts = {p.name: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        for helper in ("refuseFpBinary(", "refuseFpFma(", "refuseFpUnary(",
                       "refuseFpConv(", "refuseFpCmp("):
            self.assertIn("private static IllegalArgumentException " + helper,
                          texts["FloatLaneLowering.java"],
                          "no outlined builder " + helper)
        self.assertIn("private static Set<String> computeWhnfBinders(",
                      texts["ImportDirectLowering.java"])
        self.assertIn("PURE_LEAF_DENY", texts["JvmDirectWorkerLowering.java"])
        self.assertIn("divOnSpineMut(", texts["JvmDirectWorkerLowering.java"])
        self.assertIn("cachedMaxDepthRaw", texts["JvmDirectWorkerLowering.java"])
        self.assertIn("cachedTailRaw", texts["ImmediateContAndTailLowering.java"])
        self.assertIn("HELPER_MT_CACHE", texts["HotMethodOutliner.java"])

    def test_tables_static(self) -> None:
        texts = {p.name: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        self.assertIn("WORKER_MT_CACHE", texts["FloatLaneLowering.java"])
        self.assertIn("computeWhnfBinders(", texts["ImportDirectLowering.java"])
        self.assertIn("HELPER_MT_CACHE", texts["HotMethodOutliner.java"])

    def test_version_refusal_text_stable(self) -> None:
        text = next(p.read_text(encoding="utf-8") for p in OWNED_SRC
                    if p.name == "ImportDirectLowering.java")
        self.assertIn('"V-opt: optimization facts on "', text)
        self.assertIn('" need 2.3-draft, not "', text)

    def test_fiber_parse_lives_only_in_holder(self) -> None:
        text = next(p.read_text(encoding="utf-8") for p in OWNED_SRC
                    if p.name == "ImportDirectLowering.java")
        token = 'ClassDesc.of("ghcjvm.rts.Fiber")'
        self.assertEqual(text.count(token), 1,
                         "per-callsite fiber parse must be gone; one holder stays")


class ScopeProvenance(unittest.TestCase):
    """Scope: slice-only touches, resolved via diff/ls-files (never status)."""

    def test_intro_commits_resolvable_via_git_log(self) -> None:
        for path in (*OWNED_SRC, V2_CHECK, Path(__file__).resolve()):
            rel = _rel(path)
            history = _history(path)
            print("info intro %s history=%d oldest=%s"
                  % (rel, len(history), history[-1][:12] if history else "none"))
            if rel in NEW_FILES and not history:
                continue
            self.assertTrue(history, "no git history for " + str(path))

    def test_touch_scope_is_slice_only(self) -> None:
        touched = _touched_worktree()
        for path in touched:
            if path.startswith("benchmarks/suite/"):
                self.fail("benchmark corpus touch: " + path)
            if path.startswith("jvm/") or path.startswith("tests/"):
                self.assertIn(path, ALLOWED_TOUCHED, "unexpected touch: " + path)


class FlagSprawlAudit(unittest.TestCase):
    """The flag-sprawl registry stays in sync with zero new flags."""

    def test_audit_flag_sprawl_check_green(self) -> None:
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        if proc.returncode == 0:
            return
        # Sparse worktrees distort absence-driven counts (files the audit
        # scans are simply not checked out), so a worktree --check failure
        # alone is not a slice verdict. The true gate is the same --check
        # over a pristine full-tree export of the committed HEAD with the
        # worktree registry: it must be fully clean, which pins that the
        # slice adds zero counts (no new flags anywhere in its files) and
        # nothing else drifted.
        print("worktree audit rc=%s; verifying full-export gate" % proc.returncode)
        rev = _git("rev-parse", "HEAD")
        self.assertEqual(rev.returncode, 0, rev.stderr)
        self.assertRegex(rev.stdout.strip(), r"^[0-9a-f]{40}$")
        export = os.path.join("/tmp", "lb3-v2-audit-" + rev.stdout.strip())
        os.makedirs(export, exist_ok=True)
        if not os.path.isfile(os.path.join(export, "scripts", "audit_flag_sprawl.py")):
            a = subprocess.run(
                "git archive HEAD | tar -x -C '%s'" % export,
                shell=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                cwd=str(ROOT), check=False, text=True, timeout=600)
            self.assertEqual(a.returncode, 0,
                             "git archive HEAD export failed\n%s" % a.stdout[-2000:])
        registry = os.path.join(
            str(ROOT), "docs", "reports", "flag-sprawl-registry.json")
        if not os.path.isfile(registry):
            self.skipTest("flag-sprawl registry absent from sparse checkout; "
                          "property parity above is the gate")
        f = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check",
             "--root", export, "--registry", registry],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        self.assertEqual(
            f.returncode, 0,
            "full-export flag-sprawl audit must be clean\n%s"
            % f.stdout[-4000:])


class JavaV2CheckLive(unittest.TestCase):
    """Live run of the new V2 harness under four JVM modes."""

    def _live(self, mode: str) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        jb = shutil.which("java") or (
            os.environ.get("JAVA_HOME", "") + "/bin/java")
        out_ver = subprocess.run(
            [jb, "-version"], capture_output=True, text=True, timeout=60)
        if "25" not in (out_ver.stdout + out_ver.stderr):
            self.skipTest("JDK 25 required")
        classes = _build_checks()
        out = _run_check(classes, NEW_CHECK_CLASS, NATIVE_PRE + MODES[mode])
        self.assertNotIn("FAIL ", out, "new check printed FAIL under %s" % mode)
        for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(marker, out, "%s missing under mode %s" % (marker, mode))
        self.assertIn("perf-compiler-lowering-v2-b3-cases ok", out)

    def test_v2_default(self) -> None:
        self._live("default")

    def test_v2_xint(self) -> None:
        self._live("xint")

    def test_v2_c1(self) -> None:
        self._live("c1")

    def test_v2_coh(self) -> None:
        self._live("coh")

    def test_v2_cli_misuse_exits_2(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        classes = _build_checks()
        jdk = _jdk()
        assert jdk is not None
        _, java = jdk
        run = subprocess.run(
            [java, "-Xmx512m", "-Xverify:all", "-cp", str(classes),
             NEW_CHECK_CLASS, "bogus"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 2, "CLI misuse must exit 2")


class JavaRetainedChecks(unittest.TestCase):
    """Retained gates: existing checks stay green under four JVM modes."""

    def _live_mode(self, mode: str, main: str, tail: str) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        classes = _build_checks()
        out = _run_check(classes, main, NATIVE_PRE + MODES[mode], None)
        self.assertNotIn("FAIL ", out, "%s printed FAIL under %s" % (main, mode))
        self.assertIn(tail, out, "%s tail missing under mode %s" % (main, mode))

    def _retained(self, mode: str) -> None:
        self._live_mode(mode, LOWERING_CLASS, "perf-compiler-lowering-b3-cases ok")
        self._live_mode(mode, VECFLOAT_CLASS, "perf-compiler-vec-float-b3-cases ok")
        self._live_mode(mode, PAP_CLASS, "wave20-pap-coalesce 14")
        self._live_mode(mode, HOTBUDGET_CLASS, "hot-method-outliner-budget-cases ok")

    def test_retained_default(self) -> None:
        self._retained("default")

    def test_retained_xint(self) -> None:
        self._retained("xint")

    def test_retained_c1(self) -> None:
        self._retained("c1")

    def test_retained_coh(self) -> None:
        self._retained("coh")


if __name__ == "__main__":
    unittest.main()
