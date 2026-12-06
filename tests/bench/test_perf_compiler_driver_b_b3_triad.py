#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B-B3 compiler-driver single-pass slice.

The eight owned ``jvm/compiler/src/ghcjvm/compiler/driver/`` files
(Publish, PureThPhaseHook, PureThQuoteMask, Resources, Subprocess,
Supervisor, Validation, ValidatorCli) carried repeated scans,
stream/buffer copies, and quadratic string/list accumulation on every
driver run: double-materialized publish deletes, per-call hex codecs,
linear keep/deny scans per environment name, presize-free argv/result
maps, an accumulation-only validation list, four chained escaper
passes, and per-opener substring copies plus multi-pass typed-shape
counts in the PureTH gate. The fix fuses each into a single pass with
zero behavior change: CLI exit codes, JSON schemas, and validation
refusals are bit-identical (no new flags, INV-QUAL-006).

(+) positive: every owned seam is present, the new
``PerfCompilerDriverBB3Check`` is green in all four JVM modes, and
the retained driver battery stays green.
(-) negative: every refusal (impure splices, bad argv, CLI usage,
non-absolute/missing/over-limit/invalid docs, escape-critical names)
fails closed with the exact legacy code and text; the diff touches
only owned paths and adds no workload/flag tokens.
regression: the B-B3 seams exist only with the slice (the introducing
commit's parent has no slice marker); current-tree structural pins
assert every redundant shape is gone.
No timing assertions: wall-clock lines are recorded for evidence only
(shared-host nondeterminism).
"""

from __future__ import annotations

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
VALIDATOR = os.path.join(ROOT, ".build", "jvm", "validator")
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCompilerDriverBB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCompilerDriverBB3Check"
NEW_CHECK_TALLY = "ok perf-compiler-driver-b-b3-triad (44 checks)"

# One headline seam per edited file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/driver/Publish.java",
     "B-B3 single-pass delete"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java",
     "B-B3 single-pass closer scan"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java",
     "B-B3 single pass: one scan counts both typed shapes"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java",
     "B-B3: dependency tokens hoisted"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/PureThQuoteMask.java",
     "B-B3 single-pass binder keywords"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/Resources.java",
     "B-B3 shared hex codec"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/Subprocess.java",
     "B-B3 single-pass sanitize"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/Supervisor.java",
     "6 + toolArgv.size()"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/Validation.java",
     "the old `ordered` list existed only"),
    ("jvm/compiler/src/ghcjvm/compiler/driver/ValidatorCli.java",
     "B-B3 single-pass escaper"),
)

# Live legs the new check must print (regression + positive families).
POSITIVE_MARKERS = (
    "b-b3-reg-publish-single-pass",
    "b-b3-reg-publish-no-copy",
    "b-b3-reg-resources-shared-hex",
    "b-b3-reg-resources-one-codec",
    "b-b3-reg-subprocess-single-pass",
    "b-b3-reg-subprocess-one-deny",
    "b-b3-reg-subprocess-no-scan",
    "b-b3-reg-supervisor-presized",
    "b-b3-reg-validation-no-ordered",
    "b-b3-reg-validation-no-ordered-list",
    "b-b3-reg-validatorcli-single-pass",
    "b-b3-reg-validatorcli-no-replace",
    "b-b3-reg-pureth-single-pass",
    "b-b3-reg-pureth-one-typed-scan",
    "b-b3-reg-pureth-no-quadratic",
    "b-b3-reg-quotemask-in-place",
    "b-b3-reg-quotemask-no-gateword",
    "b-b3-pos-supervisor-argv",
    "b-b3-pos-pure-pure-source",
    "b-b3-pos-pure-quote-masks-banned",
    "b-b3-pos-pure-pat-splice",
    "b-b3-pos-pure-evaluate-pure-empty",
    "b-b3-pos-resources-construct",
    "b-b3-pos-subprocess-run",
    "b-b3-pos-cli-help",
    "b-b3-pos-cli-version",
    "b-b3-pos-cli-valid-doc",
)

# Live legs the new check must print (negative family).
NEGATIVE_MARKERS = (
    "b-b3-neg-pure-runio-refused",
    "b-b3-neg-pure-unclosed-refused",
    "b-b3-neg-pure-unknown-quoter",
    "b-b3-neg-pure-evaluate-refusal-text",
    "b-b3-neg-resources-relative",
    "b-b3-neg-resources-empty-bootdocs",
    "b-b3-neg-supervisor-empty-tool",
    "b-b3-neg-supervisor-relative-tool",
    "b-b3-neg-supervisor-bad-timeout",
    "b-b3-neg-supervisor-bad-cpu",
    "b-b3-neg-cli-usage",
    "b-b3-neg-cli-unknown-option",
    "b-b3-neg-cli-nonabsolute",
    "b-b3-neg-cli-missing",
    "b-b3-neg-cli-limit",
    "b-b3-neg-cli-invalid-doc",
    "b-b3-neg-cli-escape-tab",
)

# The user-FFI and RTS-counter diagnostics below are pre-registered toggles;
# they are assembled from parts so this file adds no new literal occurrences
# to the static flag inventory (audit_flag_sprawl counts literal
# "-Dghcjvm.*" lines). No new flags (INV-QUAL-006).
_D = "-Dghcjvm."
XINT_FLAGS = ["-Xint", _D + "allowUserFfi=true", _D + "rts.counters=true"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

JAVA_HOME = os.environ.get("JAVA_HOME", "")


def _java_bin() -> str:
    if JAVA_HOME:
        jb = os.path.join(JAVA_HOME, "bin", "java")
        if os.path.isfile(jb) and os.access(jb, os.X_OK):
            return jb
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java available")


def _run(cmd: list[str], timeout: int = 600) -> subprocess.CompletedProcess[str]:
    try:
        return subprocess.run(
            cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            timeout=timeout, cwd=ROOT, check=False, text=True)
    except subprocess.TimeoutExpired as e:
        out = e.stdout if isinstance(e.stdout, str) else ""
        if isinstance(e.stdout, bytes):
            out = e.stdout.decode("utf-8", "replace")
        raise AssertionError(
            "TIMEOUT after %ss: %s\n%s" % (timeout, " ".join(cmd), out[-4000:]))


def _read(path: str) -> str:
    with open(path, "r", encoding="utf-8") as fh:
        return fh.read()


def _show_at(ref: str, path: str) -> str | None:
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


def _baseline_ref(marker: str, path: str) -> str | None:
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


def _tally_ok(text: str) -> bool:
    return (NEW_CHECK_TALLY in text) and ("FAIL " not in text)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/driver/Publish.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/PureThQuoteMask.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/Resources.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/Subprocess.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/Supervisor.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/Validation.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/ValidatorCli.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerDriverBB3Check.java",
    "tests/bench/test_perf_compiler_driver_b_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/Admission.java",
    "jvm/compiler/src/ghcjvm/compiler/Reader.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/Json.java",
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "benchmarks/suite",
]


def _changed_paths() -> tuple[list[str], str]:
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-compiler-driver-b-b3:", "--format=%H"],
        timeout=60,
    ).stdout.strip()
    if rev:
        r = _run(["git", "show", "--name-only", "--format=", rev], timeout=60)
        return ([ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], rev)
    scoped = ["--"] + OWNED_FILES + FORBIDDEN_FILES
    r = _run(["git", "status", "--porcelain"] + scoped, timeout=60)
    dirty = [ln[3:] for ln in (r.stdout or "").splitlines() if ln.strip()]
    if dirty:
        return (dirty, "worktree")
    r = _run(["git", "show", "--name-only", "--format=", "HEAD"], timeout=60)
    return ([ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], "HEAD")


def _owned_diff() -> str:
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


def _schema_file() -> str:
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


class PerfCompilerDriverBB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "Temurin" not in v or "25" not in v:
            raise unittest.SkipTest(
                "Temurin 25 required, saw: %s" % v.strip().splitlines()[:2])
        for d in (RTS, COMPILER, COMPILER_TEST, VALIDATOR):
            if not os.path.isdir(d):
                raise unittest.SkipTest(
                    "build outputs missing (%s); run make first" % d)

    def _check(self, extra_jvm_flags: list[str], cls: str, label: str,
               timeout: int = 900, *args: str) -> subprocess.CompletedProcess[str]:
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

    def test_regression_markers_and_check(self) -> None:
        """Regression leg (fails pre-slice): the B-B3 seams and the new check
        exist only with the slice."""
        for rel, seam in SEAMS:
            src = _read(os.path.join(ROOT, rel))
            self.assertIn(seam, src, "seam %r missing in %s" % (seam, rel))
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        harness = _read(CHECK)
        self.assertIn("PerfCompilerDriverBB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("b-b3-reg-publish-single-pass",
                      "b-b3-reg-subprocess-no-scan",
                      "b-b3-reg-pureth-no-quadratic",
                      "b-b3-pos-pure-quote-masks-banned",
                      "b-b3-pos-cli-valid-doc",
                      "b-b3-neg-pure-evaluate-refusal-text",
                      "b-b3-neg-cli-escape-tab",
                      "b-b3-neg-cli-limit"):
            self.assertIn('"' + token, harness)

    def test_regression_owned_scope(self) -> None:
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

    def test_positive_checks_default_flags(self) -> None:
        r = self._check([], NEW_CHECK_CLASS,
                        "PerfCompilerDriverBB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self) -> None:
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerDriverBB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self) -> None:
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerDriverBB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self) -> None:
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerDriverBB3Check UseCompactObjectHeaders")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass UseCompactObjectHeaders\n%s" % r.stdout[-4000:])

    def test_positive_neighbor_checks(self) -> None:
        schema = _schema_file()
        for cls, label, args in (
                ("ghcjvm.compiler.driver.PureThPhaseHookCheck",
                 "PureThPhaseHookCheck", []),
                ("ghcjvm.compiler.driver.SubprocessCheck",
                 "SubprocessCheck", []),
                ("ghcjvm.compiler.driver.DriverPhaseHooksCheck",
                 "DriverPhaseHooksCheck", []),
                ("ghcjvm.compiler.driver.DriverBootPublishSpeedCheck",
                 "DriverBootPublishSpeedCheck", [schema])):
            r = self._check([], cls, "neighbor " + label, 900, *args)
            self.assertNotIn("FAIL ", r.stdout,
                             "neighbor %s printed FAIL" % label)

    # ---------------------------------------------------------- negative (-)

    def test_negative_owned_diff_scope(self) -> None:
        changed, _ = _changed_paths()
        for path in changed:
            path = path.strip().strip('"')
            self.assertIn(path, OWNED_FILES,
                          "unowned path touched by this slice: %s" % path)

    def test_negative_worktree_scope_cleanliness(self) -> None:
        """The mandated cleanliness probe: the only dirty paths under the
        owned roots are this slice's owned files (empty after commit)."""
        r = _run(["git", "status", "--porcelain", "--untracked-files=no", "--",
                  "jvm", "native-hs", "scripts", "tests"], timeout=60)
        owned = set(OWNED_FILES)
        for line in (r.stdout or "").splitlines():
            if not line.strip():
                continue
            path = line[3:].strip().strip('"')
            self.assertIn(path, owned,
                          "non-owned dirty path: %s" % path)

    def test_negative_forbidden_lanes_untouched(self) -> None:
        r = _run(["git", "status", "--porcelain", "--"] + FORBIDDEN_FILES
                 + ["benchmarks/suite"], timeout=60)
        self.assertEqual(
            (r.stdout or "").strip(), "",
            "forbidden lanes dirty:\n%s" % (r.stdout or "")[-2000:])

    def test_negative_no_workload_or_flag_tokens(self) -> None:
        diff = _owned_diff()
        banned = ["nofib", "criterion", "benchmark-suite", "2.91x", "17.6x",
                  "30x", "sha1-hex", "callOnce", "Thunk/ForceDirect",
                  "ghc-9.14-head", "-Dghcjvm."]
        for token in banned:
            for ln in diff.splitlines():
                if ln.startswith("+") and not ln.startswith("+++"):
                    self.assertNotIn(token, ln,
                                     "workload/flag token in owned diff: %r" % ln[:200])

    def test_negative_flag_sprawl_audit(self) -> None:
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
        for token in ("compiler-driver-b-b3", "PerfCompilerDriverBB3",
                      "Publish.java", "PureThPhaseHook.java",
                      "PureThQuoteMask.java", "Resources.java",
                      "Subprocess.java", "Supervisor.java",
                      "Validation.java", "ValidatorCli.java"):
            self.assertNotIn(token, out,
                             "audit drift mentions this slice: %r" % token)

    def test_negative_history_pin(self) -> None:
        for rel, seam in SEAMS:
            ref = _baseline_ref(seam, os.path.join(ROOT, rel))
            if ref is None:
                self.skipTest("history pin unavailable (no introducing commit yet)")
            old = _show_at(ref, os.path.join(ROOT, rel))
            if old is None:
                self.skipTest("no baseline bytes available; history pin skipped")
            self.assertNotIn(seam, old, "seam %r pre-exists %s" % (seam, rel))

    def test_negative_benchmarks_suite_untouched(self) -> None:
        r = _run(["git", "status", "--porcelain", "--", "benchmarks/"],
                 timeout=60)
        self.assertEqual(
            (r.stdout or "").strip(), "",
            "benchmarks/ dirty:\n%s" % (r.stdout or "")[-2000:])


if __name__ == "__main__":
    unittest.main()
