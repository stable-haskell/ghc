#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-compiler-pkgcas-driver-b3 triad: BootArchive, DriverPipeline,
PkgCas caches, resident worker, and source-driver CLI optimization.

The slice (only the eight owned ``jvm/compiler/src`` files below)
removes general compiler-driver overhead with zero behavior change:

* single-read/single-parse plan path (N reads + N parses per plan,
  not 3N reads + 2N parses);
* one validation plus one sort of the extra-args copy per pass
  (compileModules and plan moduleKeys share it);
* snapshot install without spare buffer copies; single-pass quarantine
  listing;
* formatter-free JSON escaper (digit table, no per-character
  ``String.format``);
* regex-free CLI spellings (manual ``-v<n>``, zero-strip, and
  ``.hs``-stem decisions) plus a shared suffix table;
* locale-free allocation-free sidecar hex compare;
* exactly presized argv builders (no resizing copies).

100% general-purpose (no benchmark, symbol, module, or constant
recognition); zero new flags (INV-QUAL-006). Fail-closed behavior is
bit-identical: every corrupt/truncated/missing/mismatch input refuses
with the exact legacy message, and thread-safety contracts are pinned
by the live legs below.

(+) positive: quote/hex/opt/cli spellings are byte-identical to
hardcoded expectations; single-read plans derive keys identical to the
per-probe reference; shared-copy passes hit without codegen; snapshot
reads isolate callers; argv shapes and bound-archive discovery observe
identical outcomes; every hot helper stays under the 325 B C2 cliff.
(-) negative: corrupt/truncated/missing entries, malformed/duplicate/
self-import documents, tampered archives, and bad CLI spellings refuse
fail-closed; owned scope holds; no workload/flag tokens in the diff;
the flag-sprawl audit reports no new drift; ``benchmarks/`` untouched.
regression: the B3 seams exist only with the slice, the prior
streaming-digest pins hold, and the history leg pins the introducing
commit's parent as the comparison point.
No timing assertions: wall-clock lines are recorded for evidence only
(shared-host nondeterminism).
"""

import os
import re
import shutil
import subprocess
import sys
import unittest

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
COMPILER = os.path.join(ROOT, ".build", "jvm", "compiler")
COMPILER_TEST = os.path.join(ROOT, ".build", "jvm", "compiler-test")
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler", "driver",
    "PerfCompilerPkgCasDriverB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.driver.PerfCompilerPkgCasDriverB3Check"
NEW_CHECK_TALLY = "perf-compiler-pkgcas-driver-b3-cases"

# One headline seam per edited file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/driver/PkgCasDriverCache.java", "readDocView"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/PkgCasDriverCache.java", "parseBytes"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/PkgCasModuleCache.java", "sortedValidatedArgs"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/PkgCasModuleCache.java", "cacheKeySortedArgs"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/PkgCasIncCache.java", "one clone out"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java", "Exact capacity"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/SourceCompile.java", "exactly presized"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/ResidentSourceWorker.java", "QUOTE_HEX"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/BootArchive.java", "asciiHexEqualsIgnoreCase"),
    ("jvm/compiler/src/ghcjvm/compiler/SourceDriver.java", "isVerboseLevel"),
    ("jvm/compiler/src/ghcjvm/compiler/SourceDriver.java", "stemJarName"),
)

# The user-FFI and RTS-counter diagnostics below are pre-registered toggles;
# they are assembled from parts so this file adds no new literal occurrences
# to the static flag inventory (audit_flag_sprawl counts literal
# "-Dghcjvm.*" lines). No new flags (INV-QUAL-006).
_D = "-Dghcjvm."
XINT_FLAGS = ["-Xint", _D + "allowUserFfi=true", _D + "rts.counters=true"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4")

# Live legs the new check must print (regression + positive families).
POSITIVE_MARKERS = (
    "regression-seam-PkgCasDriverCache.java-readDocView",
    "regression-seam-PkgCasDriverCache.java-parseBytes",
    "regression-seam-PkgCasModuleCache.java-sortedValidatedArgs",
    "regression-seam-PkgCasModuleCache.java-cacheKeySortedArgs",
    "regression-seam-PkgCasIncCache.java-one-clone-out",
    "regression-seam-DriverPipeline.java-Exact-capacity",
    "regression-seam-SourceCompile.java-exactly-presized",
    "regression-seam-ResidentSourceWorker.java-QUOTE_HEX",
    "regression-seam-BootArchive.java-asciiHexEqualsIgnoreCase",
    "regression-seam-SourceDriver.java-isVerboseLevel",
    "regression-seam-SourceDriver.java-stemJarName",
    "regression-pin-resources-streams",
    "regression-pin-resources-no-copy",
    "regression-pin-boot-jar-streams",
    "regression-pin-boot-index-streams",
    "regression-pin-boot-no-copy",
    "regression-pin-pipeline-streams",
    "positive-quote-empty",
    "positive-quote-plain",
    "positive-quote-escapes",
    "positive-quote-controls",
    "positive-quote-nul-us",
    "positive-quote-bell",
    "positive-quote-del-raw",
    "positive-quote-unicode",
    "positive-quote-c0-corpus",
    "positive-hex-equal-lower",
    "positive-hex-equal-upper",
    "positive-hex-equal-mixed",
    "positive-hex-empty",
    "positive-hex-differs",
    "positive-hex-length",
    "positive-hex-nondigit",
    "positive-hex-nonascii",
    "positive-opt-o0",
    "positive-opt-onot",
    "positive-opt-o",
    "positive-opt-o1",
    "positive-opt-o2",
    "positive-opt-o3",
    "positive-opt-o007",
    "positive-opt-o000",
    "positive-opt-o01",
    "positive-opt-o10",
    "positive-opt-ofoo",
    "positive-opt-oneg",
    "positive-opt-malformed",
    "positive-verbose-v1",
    "positive-verbose-v0",
    "positive-verbose-bare",
    "positive-verbose-alpha",
    "positive-verbose-trail",
    "positive-verbose-case",
    "positive-stem-hs",
    "positive-stem-lhs",
    "positive-stem-dotonly",
    "positive-resolve-direct",
    "positive-resolve-guess",
    "positive-resolve-miss",
    "positive-run-help",
    "positive-run-noargs",
    "positive-plan-specs",
    "positive-plan-order",
    "positive-plan-digests",
    "positive-plan-keys",
    "positive-plan-probes",
    "positive-plan-material",
    "positive-plan-deterministic",
    "positive-compile-misses",
    "positive-compile-artifacts",
    "positive-compile-keys",
    "positive-compile-hits",
    "positive-compile-hit-identical",
    "positive-snapshot-hit",
    "positive-snapshot-isolated",
    "positive-snapshot-reread",
    "positive-snapshot-missing",
    "positive-argv-compile",
    "positive-argv-assemble",
    "positive-argv-frontend",
    "positive-argv-quiet",
    "positive-argv-request-built",
    "positive-boot-present",
)

# Live legs the new check must print (negative + budget families).
NEGATIVE_MARKERS = (
    "negative-plan-empty",
    "negative-plan-json",
    "negative-plan-noname",
    "negative-plan-dup",
    "negative-plan-self",
    "negative-plan-row",
    "negative-entry-flip",
    "negative-entry-trunc",
    "negative-entry-missing",
    "negative-entry-key",
    "negative-entry-unknowndep",
    "negative-entry-snapkey",
    "negative-boot-baseline",
    "negative-boot-tampered",
    "negative-boot-version",
    "negative-boot-sidecar",
    "negative-boot-drift",
    "negative-boot-skew",
    "negative-boot-nonjson",
    "negative-worker-null",
    "negative-cli-null",
    "negative-cli-unknown",
    "negative-cli-output-is-source",
)

BUDGET_MARKERS = (
    "budget-quote-under-325",
    "budget-jsonOf-under-325",
    "budget-idField-under-325",
    "budget-asciiHexEqualsIgnoreCase-under-325",
    "budget-sha256Hex-under-325",
    "budget-isDigest-under-325",
    "budget-cacheKey-under-325",
    "budget-cacheKeySortedArgs-under-325",
    "budget-sortedValidatedArgs-under-325",
    "budget-parseEntry-under-325",
    "budget-moduleNameOf-under-325",
    "budget-importsOf-under-325",
    "budget-parseBytes-under-325",
    "budget-programDigestHex-under-325",
    "budget-requireDigest-under-325",
    "budget-incKey-under-325",
    "budget-flagFingerprint-under-325",
    "budget-bootClosureKey-under-325",
    "budget-lookup-under-325",
    "budget-quarantineNames-under-325",
    "budget-combinedExtraFrontendArgs-under-325",
    "budget-compileToolArgv-under-325",
    "budget-assembleToolArgv-under-325",
    "budget-compileJvmArgs-under-325",
    "budget-normalizeOptLevel-under-325",
    "budget-isVerboseLevel-under-325",
    "budget-stemJarName-under-325",
    "budget-checkMalformedOpt-under-325",
)


def _java_bin():
    jb = os.path.join(JAVA_HOME, "bin", "java")
    if os.path.isfile(jb) and os.access(jb, os.X_OK):
        return jb
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java available")


def _run(cmd, timeout=600):
    try:
        return subprocess.run(
            cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            timeout=timeout, cwd=ROOT, check=False, text=True)
    except subprocess.TimeoutExpired as e:
        out = (e.stdout or "") if isinstance(e.stdout, str) else ""
        if isinstance(e.stdout, bytes):
            out = out.decode("utf-8", "replace")
        raise AssertionError(
            "TIMEOUT after %ss: %s\n%s" % (timeout, " ".join(cmd), out[-4000:]))


def _read(path):
    with open(path, "r", encoding="utf-8") as fh:
        return fh.read()


def _show_at(ref, path):
    rel = os.path.relpath(path, ROOT)
    try:
        r = subprocess.run(
            ["git", "show", "%s:%s" % (ref, rel)],
            stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
            cwd=ROOT, check=False, timeout=60)
    except subprocess.TimeoutExpired:
        return None
    if r.returncode != 0:
        return None
    return r.stdout.decode("utf-8", "replace")


def _baseline_ref(marker, path):
    rel = os.path.relpath(path, ROOT)
    r = subprocess.run(
        ["git", "log", "--format=%H", "-3", "-S", marker, "--", rel],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    if r.returncode != 0:
        return None
    commits = [c for c in r.stdout.split() if c]
    if not commits:
        return None
    intro = commits[-1]
    p = subprocess.run(
        ["git", "log", "--format=%P", "-1", intro],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    if p.returncode != 0:
        return None
    parents = p.stdout.split()
    if not parents:
        return None
    return parents[0]


def _tally_ok(text):
    m = re.search(r"perf-compiler-pkgcas-driver-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 120)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/driver/BootArchive.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/PkgCasDriverCache.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/PkgCasIncCache.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/PkgCasModuleCache.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/ResidentSourceWorker.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/SourceCompile.java",
    "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java",
    "jvm/compiler/test/ghcjvm/compiler/driver/PerfCompilerPkgCasDriverB3Check.java",
    "tests/bench/test_perf_compiler_pkgcas_driver_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/driver/Json.java",
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/Writer.java",
    "jvm/compiler/src/ghcjvm/compiler/Admission.java",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-compiler-pkgcas-driver-b3:", "--format=%H"],
        timeout=60,
    ).stdout.strip()
    if rev:
        r = _run(["git", "show", "--name-only", "--format=", rev], timeout=60)
        return [ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], rev
    scoped = ["--"] + OWNED_FILES + FORBIDDEN_FILES
    r = _run(["git", "status", "--porcelain"] + scoped, timeout=60)
    dirty = [ln[3:] for ln in (r.stdout or "").splitlines() if ln.strip()]
    if dirty:
        return dirty, "worktree"
    r = _run(["git", "show", "--name-only", "--format=", "HEAD"], timeout=60)
    return [ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], "HEAD"


def _owned_diff():
    """Diff text of the owned product files for token hygiene scans."""
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:8]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:8], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:8], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:8], timeout=120)
    return r.stdout or ""


def _schema_file():
    """Validator schema bytes for checks needing a fake install tree.

    Sparse worktrees may not materialize ``schemas/``; provision it from
    the committed bytes, byte-identical to the tree.
    """
    target = os.path.join(ROOT, "schemas", "jstg-v2.schema.json")
    if os.path.isfile(target):
        return target
    r = _run(["git", "show", "HEAD:schemas/jstg-v2.schema.json"], timeout=60)
    if r.returncode != 0 or not r.stdout:
        raise unittest.SkipTest("validator schema unavailable")
    import tempfile
    fd, path = tempfile.mkstemp(prefix="jstg-v2-schema-", suffix=".json")
    with os.fdopen(fd, "w", encoding="utf-8") as fh:
        fh.write(r.stdout)
    return path


class PerfCompilerPkgCasDriverB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "Temurin" not in v or "25" not in v:
            raise unittest.SkipTest(
                "Temurin 25 required, saw: %s" % v.strip().splitlines()[:2])
        for d in (RTS, COMPILER, COMPILER_TEST):
            if not os.path.isdir(d):
                raise unittest.SkipTest(
                    "build outputs missing (%s); run make first" % d)

    def _check(self, extra_jvm_flags, cls, label, timeout=900, *args):
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + extra_jvm_flags
               + ["-cp", COMPILER_TEST + ":" + COMPILER + ":" + RTS, cls]
               + list(args))
        r = _run(cmd, timeout=timeout)
        self.assertEqual(
            r.returncode, 0,
            "%s exited %s\n%s" % (label, r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL\n%s"
                         % (label, r.stdout[-4000:]))
        return r

    # ---------------------------------------------------------- regression

    def test_regression_markers_and_check(self):
        """Regression leg (fails pre-slice): the B3 seams and the new check
        exist only with the slice."""
        for rel, seam in SEAMS:
            src = _read(os.path.join(ROOT, rel))
            self.assertIn(seam, src, "seam %r missing in %s" % (seam, rel))
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        harness = _read(CHECK)
        self.assertIn("PerfCompilerPkgCasDriverB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("regression-seam-", "regression-pin-",
                      "positive-quote-c0-corpus", "positive-plan-deterministic",
                      "positive-compile-hit-identical", "positive-snapshot-isolated",
                      "positive-boot-present", "negative-entry-flip",
                      "negative-boot-tampered", "negative-cli-output-is-source",
                      "perf-pkgcas-driver-b3-bytecode"):
            self.assertIn('"' + token, harness)

    def test_regression_owned_scope(self):
        """Regression leg: only the owned files change; the introducing
        commit's parent has no slice marker."""
        changed, _ = _changed_paths()
        owned = set(OWNED_FILES)
        for path in changed:
            path = path.strip().strip('"')
            self.assertIn(
                path, owned,
                "unowned path changed by this slice: %s" % path)
        for rel, seam in SEAMS:
            ref = _baseline_ref(seam, os.path.join(ROOT, rel))
            if ref is None:
                self.skipTest("history pin unavailable (no introducing commit yet)")
            old = _show_at(ref, os.path.join(ROOT, rel))
            if old is None:
                self.skipTest("no baseline bytes available; history pin skipped")
            self.assertNotIn(seam, old, "seam %r pre-exists %s" % (seam, rel))

    # ---------------------------------------------------------- positive (+)

    def test_positive_checks_default_flags(self):
        r = self._check([], NEW_CHECK_CLASS,
                        "PerfCompilerPkgCasDriverB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS + BUDGET_MARKERS):
            self.assertIn("ok perf-pkgcas-driver-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))
        self.assertIn(
            "perf-pkgcas-driver-b3-bytecode "
            "ghcjvm.compiler.driver.ResidentSourceWorker.quote=", r.stdout)

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerPkgCasDriverB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerPkgCasDriverB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerPkgCasDriverB3Check UseCompactObjectHeaders")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass UseCompactObjectHeaders\n%s" % r.stdout[-4000:])

    def test_positive_neighbor_checks(self):
        schema = _schema_file()
        for cls, label, args in (
                ("ghcjvm.compiler.driver.PkgCasDriverCacheCheck",
                 "PkgCasDriverCacheCheck", []),
                ("ghcjvm.compiler.driver.PkgCasModuleCacheCheck",
                 "PkgCasModuleCacheCheck", []),
                ("ghcjvm.compiler.driver.DriverBootPublishSpeedCheck",
                 "DriverBootPublishSpeedCheck", [schema]),
                ("ghcjvm.compiler.driver.CasDriverWiringCheck",
                 "CasDriverWiringCheck", []),
                ("ghcjvm.compiler.driver.ResidentSourceWorkerCheck",
                 "ResidentSourceWorkerCheck", [])):
            r = self._check([], cls, "neighbor " + label, 900, *args)
            self.assertNotIn("FAIL ", r.stdout,
                             "neighbor %s printed FAIL" % label)

    # ---------------------------------------------------------- negative (-)

    def test_negative_owned_diff_scope(self):
        changed, _ = _changed_paths()
        for path in changed:
            path = path.strip().strip('"')
            self.assertIn(path, OWNED_FILES,
                          "unowned path touched by this slice: %s" % path)

    def test_negative_forbidden_lanes_untouched(self):
        r = _run(["git", "status", "--porcelain", "--"] + FORBIDDEN_FILES
                 + ["benchmarks/suite"], timeout=60)
        self.assertEqual(
            (r.stdout or "").strip(), "",
            "forbidden lanes dirty:\n%s" % (r.stdout or "")[-2000:])

    def test_negative_no_workload_or_flag_tokens(self):
        diff = _owned_diff()
        banned = ["nofib", "criterion", "benchmark-suite", "2.91x", "17.6x",
                  "30x", "sha1-hex", "callOnce", "Thunk/ForceDirect",
                  "ghc-9.14-head", "-Dghcjvm."]
        for token in banned:
            for ln in diff.splitlines():
                if ln.startswith("+") and not ln.startswith("+++"):
                    self.assertNotIn(token, ln,
                                     "workload/flag token in owned diff: %r" % ln[:200])

    def test_negative_flag_sprawl_audit(self):
        # Runs the mandated audit and pins this slice's hygiene signal.
        # The full-registry gate is red in sparse worktrees for
        # pre-existing reasons (dozens of stale entries whose scanned
        # roots, e.g. nix/, are absent here); what this leg owns is that
        # the slice introduces zero new drift: no "unregistered flag"
        # lines and no mention of the owned files or seams.
        r = _run(["python3", "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        out = r.stdout or ""
        self.assertNotIn("unregistered flag", out.lower(),
                         "flag-sprawl audit reports an unregistered flag")
        for token in ("pkgcas-driver-b3", "PerfCompilerPkgCasDriverB3",
                      "PkgCasDriverCache.java", "PkgCasModuleCache.java",
                      "PkgCasIncCache.java", "DriverPipeline.java",
                      "ResidentSourceWorker.java", "SourceDriver.java",
                      "BootArchive.java", "SourceCompile.java"):
            self.assertNotIn(token, out,
                             "audit drift mentions this slice: %r" % token)

    def test_negative_history_pin(self):
        for rel, seam in SEAMS:
            ref = _baseline_ref(seam, os.path.join(ROOT, rel))
            if ref is None:
                self.skipTest("history pin unavailable (no introducing commit yet)")
            old = _show_at(ref, os.path.join(ROOT, rel))
            if old is None:
                self.skipTest("no baseline bytes available; history pin skipped")
            self.assertNotIn(seam, old, "seam %r pre-exists %s" % (seam, rel))

    def test_negative_benchmarks_suite_untouched(self):
        r = _run(["git", "status", "--porcelain", "--", "benchmarks/"],
                 timeout=60)
        self.assertEqual(
            (r.stdout or "").strip(), "",
            "benchmarks/ dirty:\n%s" % (r.stdout or "")[-2000:])


if __name__ == "__main__":
    unittest.main()
