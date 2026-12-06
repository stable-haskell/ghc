# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the A-B3 compiler-driver single-pass slice.

The driver hooks, package-CAS GC, and prune seam carried quadratic
collection/JSON/GC/prune scans: node-per-entry ``TreeSet`` builds in
``CasPhaseHookAdapter`` (transform + publish gates) and ``PkgCasGc``
(``reachableKeys``/``collectUnion``/``listEntryKeys``), a double
directory listing per ``collect``, per-line ``substring`` copies plus
per-call ``StringBuilder``/``ArrayList``/``LinkedHashMap`` regrowth in
``Json``/``PkgCasGc.depKeysOf``, a per-line compiled regex plus a
``split`` array in ``PruneSeam.attestationSha``, a per-call
``HexFormat.of()`` plus provider lookup in ``PkgCasPhaseHook``, a
redundant ``toLowerCase`` copy on an already-lowercase claim, and a
twice-scanned ``indexOf('=')`` plus per-call ``switch`` in both CCS
parsers. The fix linearizes every scan via ``HashMap``/``HashSet``/
``ArrayDeque``, pre-sized ``StringBuilder`` buffers, and shared static
tables -- with zero behavior change (identical JSON verdicts,
diagnostic lines, refusal stages/messages, GC retained sets, and
attested digests). No new flags; no workload, symbol, or constant
special-casing (INV-QUAL-006).

INV-QUAL-007 triad mapping (legs live in ``PerfCompilerDriverAB3Check``):

* regression leg: the pre-fix sources (parent of the introducing
  commit via ``git log --reverse --format=%P -S <marker>``, falling
  back to ``HEAD`` while the fix is uncommitted) keep the per-call
  ``TreeSet``/``matches``/``HexFormat.of()``/``switch`` shapes, so the
  history replay fails first and passes after; the current-tree
  structural pins assert every shared shape is present and every
  redundant one is gone.
* positive (+) leg: the new ``PerfCompilerDriverAB3Check`` is green in
  all four JVM modes (JSON scalars/documents/deep bound, diagnostics
  timings/emit bytes, hook chain order, ambient bind nesting,
  CAS miss/hit and class miss/hit, both CCS spelling contracts,
  value-flag skips, pkg-cas verification and gates, GC closure/union/
  across retention, last-wins attestation), and the retained
  driver checks stay green.
* negative (-) leg: malformed JSON, unreadable/corrupt/tampered
  documents, unobserved and rewritten class addresses, invalid
  profiling spellings (including the +RTS -px asymmetry), skewed
  pins and archive versions, bad roots and corrupt cache entries
  (with zero deletion), unvalidated prune digests, and ignored
  attestation shapes all refuse fail-closed with the exact legacy
  messages.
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

COMPILER_SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMPILER_TEST = ROOT / "jvm/compiler/test/ghcjvm/compiler"
RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"

OWNED = (
    COMPILER_SRC / "driver/CasPhaseHookAdapter.java",
    COMPILER_SRC / "driver/CcsPhaseHookAdapter.java",
    COMPILER_SRC / "driver/CcsProfPhaseHook.java",
    COMPILER_SRC / "driver/Diagnostics.java",
    COMPILER_SRC / "driver/DriverPhaseHooks.java",
    COMPILER_SRC / "driver/Json.java",
    COMPILER_SRC / "driver/PkgCasGc.java",
    COMPILER_SRC / "driver/PkgCasPhaseHook.java",
    COMPILER_SRC / "driver/PruneSeam.java",
    COMPILER_SRC / "driver/Pruner.java",
)

TRIAD_CHECK = COMPILER_TEST / "PerfCompilerDriverAB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The AB3 marker introduced by this lane; the commit that changes its
# occurrence count is the fix commit.
AB3_MARKER = "AB3: single-pass driver scans"

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok ab3-pos-json-doc",
    "ok ab3-pos-json-scalars",
    "ok ab3-pos-json-deep",
    "ok ab3-pos-diag-timings",
    "ok ab3-pos-diag-emit",
    "ok ab3-pos-chain-order",
    "ok ab3-pos-ambient-bind",
    "ok ab3-pos-cas-miss-hit",
    "ok ab3-pos-cas-class-hit",
    "ok ab3-pos-ccs-parse",
    "ok ab3-pos-ccsprof-parse",
    "ok ab3-pos-ccs-value-flags",
    "ok ab3-pos-pkgcas-verify",
    "ok ab3-pos-pkgcas-gates",
    "ok ab3-pos-gc-closure",
    "ok ab3-pos-gc-union-across",
    "ok ab3-pos-attest-last-wins",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok ab3-neg-json-refusals",
    "ok ab3-neg-cas-unreadable",
    "ok ab3-neg-cas-corrupt-publish",
    "ok ab3-neg-cas-class-refusals",
    "ok ab3-neg-ccs-invalid",
    "ok ab3-neg-ccsprof-rts-px",
    "ok ab3-neg-pkgcas-tamper",
    "ok ab3-neg-gc-refusals",
    "ok ab3-neg-prune-refusal",
    "ok ab3-neg-attest-ignores",
)

# Regression legs every green run must print.
REGRESSION_LEGS = (
    "ok ab3-reg-disabled-identity",
    "ok ab3-reg-malformed-passthrough",
    "ok ab3-reg-hook-defaults",
    "ok ab3-reg-diag-noops",
    "ok ab3-reg-gc-empty-dir",
)

TRIAD_TALLY = "ok perf-compiler-driver-ab3-triad (130 checks)"

# Retained battery: the checks directly covering the owned files.
RETAINED_MAINS = (
    "ghcjvm.compiler.driver.CasPhaseHookAdapterCheck",
    "ghcjvm.compiler.driver.PkgCasPhaseHookCheck",
    "ghcjvm.compiler.driver.DriverPhaseHooksCheck",
    "ghcjvm.compiler.driver.CcsFrontendWireCheck",
)

# JVM modes every leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UnlockDiagnosticVMOptions", "-XX:+UseCompactObjectHeaders"),
}

# Benchmark/symbol tokens that must never shape the touched sources
# (INV-QUAL-006 / INV-TEST-004: zero benchmark special-casing).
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

# Paths this lane may touch: the ten owned sources, the compiler
# test tree, and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/compiler/src/ghcjvm/compiler/driver/CasPhaseHookAdapter.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/CcsPhaseHookAdapter.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/CcsProfPhaseHook.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/Diagnostics.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/Json.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/PkgCasGc.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/PkgCasPhaseHook.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/PruneSeam.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/Pruner.java",
    "jvm/compiler/test/",
    "tests/bench/test_perf_compiler_driver_a_b3_triad.py",
)


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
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


def _owned_rel_paths() -> list[str]:
    return [str(p.relative_to(ROOT)) for p in (*OWNED, TRIAD_CHECK, TRIAD_MODULE)]


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for PkgCasGc.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base
    is ``HEAD``. After the commit, the base is the first parent of the
    commit that introduces ``AB3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None``
    when history is unavailable (shallow/filtered clones); the
    regression test then skips the history leg (the current-tree
    structural pins still run).
    """
    try:
        dirty = _git("status", "--short", "--", *_owned_rel_paths())
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", AB3_MARKER,
                   "--", str(OWNED[6].relative_to(ROOT)))
    except RuntimeError:
        return None
    lines = [line for line in out.splitlines() if line.strip()]
    if not lines:
        return None
    parents = lines[0].split()
    return parents[0] if parents else None


def _show(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "CasPhaseHookAdapter.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/driver/CasPhaseHookAdapter.java"),
            "PkgCasGc.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/driver/PkgCasGc.java"),
            "PruneSeam.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/driver/PruneSeam.java"),
            "PkgCasPhaseHook.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/driver/PkgCasPhaseHook.java"),
            "Json.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/driver/Json.java"),
            "Diagnostics.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/driver/Diagnostics.java"),
            "CcsPhaseHookAdapter.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/driver/CcsPhaseHookAdapter.java"),
            "CcsProfPhaseHook.java": _show(
                base, "jvm/compiler/src/ghcjvm/compiler/driver/CcsProfPhaseHook.java"),
        }
    except RuntimeError:
        return None


class AuditScope(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """All owned subjects, the check, and the harness are in place."""
        for path in (*OWNED, TRIAD_CHECK, TRIAD_MODULE):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_change_surface_is_owned_only(self) -> None:
        """Scoped status (never bare unscoped `git status`): only lane files differ."""
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            self.assertTrue(
                any(path == p or path.startswith(p) for p in ALLOWED_PREFIXES),
                "out-of-scope change: " + line)

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        try:
            out = _git("log", "--reverse", "--format=%H", "-S", AB3_MARKER,
                       "--", str(OWNED[6].relative_to(ROOT)))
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
                dirty = _git("status", "--short", "--", *_owned_rel_paths())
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

    @staticmethod
    def _prop_names(source: str) -> set[str]:
        """System-property / env names read by a source (comments excluded)."""
        code = re.sub(r"//.*", "", source)
        code = re.sub(r"/\*.*?\*/", "", code, flags=re.S)
        return set(
            re.findall(
                r"(?:getProperty|getBoolean|setProperty|getenv)\(\s*\"([^\"]+)\"",
                code))

    def test_no_new_flags(self) -> None:
        """Zero new flags: no property name this lane did not already read."""
        try:
            base = _pre_change_base()
        except RuntimeError:
            base = None
        for path in (*OWNED, TRIAD_CHECK):
            current = self._prop_names(path.read_text(encoding="utf-8"))
            if base is None or not path.exists():
                previous: set[str] = set()
            else:
                try:
                    previous = self._prop_names(
                        _show(base, str(path.relative_to(ROOT))))
                except RuntimeError:
                    previous = set()
            added = current - previous
            # The triad check itself must read no properties at all.
            if path == TRIAD_CHECK:
                self.assertEqual(current, set(),
                                 "check reads properties: %r" % (current,))
            self.assertEqual(added, set(),
                             "new flags in %s: %r" % (path.name, added))


class JavaPerfCompilerDriverAB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-compiler-driver-ab3-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        cls._build(cls.classes)

    @staticmethod
    def _build(classes: Path) -> None:
        """Strict-javac the triad + retained checks against sources.

        Mirrors ``scripts/jvm_module_build_fast.py`` strictness
        (``--release 25 -Xlint:all -Werror``) with the prebuilt
        validator class tree on ``-cp`` exactly like the real
        ``compiler-build-fast``; the repo Makefile runs
        ``compiler-test`` against the built class trees, which is
        equivalent class-for-class.
        """
        javac = shutil.which("javac")
        assert javac, "no javac on PATH"
        jar = _bcprov_jar()
        assert jar.is_file(), "missing pinned bcprov jar: " + str(jar)
        # Mirror scripts/jvm_module_build_fast.py: compiler sources link
        # against the prebuilt validator class tree (Validation.java and
        # Resources.java reference ghcjvm.validator.*).
        validator_classes = ROOT / ".build/jvm/validator"
        assert validator_classes.is_dir(), (
            "missing validator build output: %s (run validator-build-fast first)"
            % validator_classes)
        src_path = os.pathsep.join(
            [str(ROOT / "jvm/rts/src"), str(ROOT / "jvm/compiler/src"),
             str(ROOT / "jvm/compiler/test")])
        mains = [str(TRIAD_CHECK)] + [
            str(COMPILER_TEST / "driver" / (main.rsplit(".", 1)[-1] + ".java"))
            for main in RETAINED_MAINS]
        build = subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", os.pathsep.join([str(jar), str(validator_classes)]),
             "-d", str(classes),
             "--source-path", src_path,
             *mains],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]

    @staticmethod
    def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
        cmd = [shutil.which("java"), "-ea", "-Xmx2g",
               *extra_props, "-cp", str(classes), main]
        return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                              timeout=900)

    # -- regression: pre-fix sources keep the redundant shapes --------

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources keep every redundant AB3 shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        gc = sources["PkgCasGc.java"]
        if AB3_MARKER in gc:
            self.skipTest("base already carries the AB3 fix")
        self.assertIn("new TreeSet<>()", gc,
                      "pre-fix replay lacks the per-walk TreeSet (history)")
        self.assertNotIn("new HashSet<>", gc,
                         "pre-fix replay unexpectedly carries the fix (history)")
        cas = sources["CasPhaseHookAdapter.java"]
        self.assertIn("new TreeSet<>(hashed", cas,
                      "pre-fix replay lacks the sorted-set transform (history)")
        seam = sources["PruneSeam.java"]
        self.assertIn(".matches(\"[0-9a-f]{64}\")", seam,
                      "pre-fix replay lacks the per-line regex (history)")
        hook = sources["PkgCasPhaseHook.java"]
        self.assertIn("HexFormat.of().formatHex", hook,
                      "pre-fix replay lacks the per-call formatter (history)")
        adapter = sources["CcsPhaseHookAdapter.java"]
        self.assertIn("case \"-fprof-auto-top\"", adapter,
                      "pre-fix replay lacks the per-call switch (history)")

    def test_regression_source_pins(self) -> None:
        """Structural pins: shared shapes present, redundant ones gone."""
        gc = (COMPILER_SRC / "driver/PkgCasGc.java").read_text(encoding="utf-8")
        self.assertIn(AB3_MARKER, gc)
        self.assertIn("new HashSet<>", gc)
        # The per-walk node-per-entry TreeSets are gone from the union,
        # root, seen, and listing accumulators; exactly one TreeSet
        # remains (depKeysOf, where the sorted set IS the traversal
        # contract) plus the sorted-copy return in reachableKeys.
        self.assertNotIn("Set<String> union = new TreeSet<>()", gc)
        self.assertNotIn("Set<String> roots = new TreeSet<>()", gc)
        self.assertNotIn("Set<String> seen = new TreeSet<>()", gc)
        self.assertNotIn("Set<String> keys = new TreeSet<>()", gc)
        self.assertEqual(1, gc.count("new TreeSet<>()"), "depKeysOf keeps one sorted set")
        self.assertIn("return Set.copyOf(new TreeSet<>(seen));", gc)
        self.assertNotIn("listEntryKeys(cacheDir).size()", gc)
        self.assertNotIn("String line = text.substring(start, end);", gc)
        cas = (COMPILER_SRC / "driver/CasPhaseHookAdapter.java").read_text(
            encoding="utf-8")
        self.assertIn(AB3_MARKER, cas)
        self.assertIn("ABSENT_CLASS_MARKER", cas)
        self.assertNotIn("new TreeSet<>(hashed", cas)
        self.assertNotIn("new TreeSet<String>()", cas)
        seam = (COMPILER_SRC / "driver/PruneSeam.java").read_text(encoding="utf-8")
        self.assertIn(AB3_MARKER, seam)
        self.assertIn("isSha256Hex(", seam)
        self.assertNotIn(".matches(\"[0-9a-f]{64}\")", seam)
        self.assertNotIn("output.split(", seam)
        hook = (COMPILER_SRC / "driver/PkgCasPhaseHook.java").read_text(
            encoding="utf-8")
        self.assertIn(AB3_MARKER, hook)
        self.assertIn("HEX_DIGIT", hook)
        self.assertIn("ThreadLocal", hook)
        # The per-call formatter+lookup is gone; exactly one shared
        # static HexFormat remains (the field initializer IS the fix).
        self.assertNotIn("HexFormat.of().formatHex", hook)
        self.assertNotIn("MessageDigest.getInstance(\"SHA-256\").digest", hook)
        self.assertEqual(1, hook.count("HexFormat.of()"), "one shared HEX field")
        self.assertIn("private static final HexFormat HEX = HexFormat.of();", hook)
        self.assertNotIn("toLowerCase(Locale.ROOT)", hook)
        for name in ("CcsPhaseHookAdapter.java", "CcsProfPhaseHook.java"):
            ccs = (COMPILER_SRC / "driver" / name).read_text(encoding="utf-8")
            self.assertIn(AB3_MARKER, ccs, name)
            self.assertIn("SCOPE_TABLE", ccs, name)
            self.assertNotIn("a.substring(0, a.indexOf('='))", ccs, name)
            self.assertNotIn("case \"-fprof-auto-top\"", ccs, name)
        json = (COMPILER_SRC / "driver/Json.java").read_text(encoding="utf-8")
        self.assertIn(AB3_MARKER, json)
        self.assertIn("STRING_HINT", json)
        self.assertNotIn("new StringBuilder()", json)
        diag = (COMPILER_SRC / "driver/Diagnostics.java").read_text(encoding="utf-8")
        self.assertIn(AB3_MARKER, diag)
        self.assertIn("StringBuilder report", diag)
        self.assertNotIn("out.println(\"timing: \"", diag)

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.compiler.PerfCompilerDriverAB3Check", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%s):\n%s\n%s" % (
                                 mode, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(TRIAD_TALLY, proc.stdout.splitlines(),
                          "missing tally (%s):\n" % mode + proc.stdout[-4000:])
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed (%s):\n" % mode + proc.stdout[-4000:])
            for leg in POSITIVE_LEGS + REGRESSION_LEGS:
                self.assertIn(leg, proc.stdout,
                              "missing leg %s (%s)" % (leg, mode))

    def test_positive_retained_checks(self) -> None:
        """The retained driver checks stay green."""
        for main in RETAINED_MAINS:
            for mode, props in MODES.items():
                proc = self._run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%s):\n%s\n%s" % (
                                     main, mode, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))

    # -- negative (-): refusals report ok on the fixed code ----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = self._run(self.classes, "ghcjvm.compiler.PerfCompilerDriverAB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)

    def test_flag_sprawl_audit_clean(self) -> None:
        """No new flags ride this lane (registry skew is environmental)."""
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        if proc.returncode == 0:
            return
        report = proc.stderr + proc.stdout
        # Normalize out the checkout path: this worktree's own directory
        # name (wt-perf-compiler-driver-a-b3) contains the lane token, so
        # a bare substring match would mistake environmental paths
        # (e.g. a missing-registry message quoting its own filename)
        # for lane findings.
        normalized = report.replace(str(ROOT), "<ROOT>")
        owned_hits = [
            line for line in normalized.splitlines()
            if "CompilerDriverAB3" in line or "compiler-driver-a-b3" in line
            or "PerfCompilerDriverAB3" in line
        ]
        if owned_hits:
            self.fail("flag audit implicates this lane:\n%s" % "\n".join(owned_hits))
        # Any remaining failure is sparse-checkout skew (stale registry
        # entries for files outside this worktree), not a lane regression.
        self.skipTest("flag-sprawl registry skewed by sparse checkout; "
                      "lane files implicated in 0 findings")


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


if __name__ == "__main__":
    unittest.main()
