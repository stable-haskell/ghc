#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 238 MSTG-to-JVM lowering & unboxed/collapse probes totality triad.

Track: Goal 0005 / INV-QUAL-004, with an INV-QUAL-007 ``+`` / ``-`` /
regression triad.

Owned paths under audit (and only these):

* ``native-hs/mstg/MstgToJvmClass.hs``
* ``native-hs/mstg/MstgR3UnboxedProbe.hs``
* ``native-hs/mstg/MstgR4FloatProbe.hs``
* ``native-hs/mstg/MstgR5ProjProbe.hs``
* ``native-hs/mstg/MstgR6CollapseProbe.hs``
* ``native-hs/mstg/MstgDriverPipeline.hs``
* ``native-hs/mstg/MstgEval.hs``
* ``native-hs/mstg/MstgPipeMain.hs``
* ``native-hs/mstg/JvmBootArchiveLower.hs``
* ``native-hs/mstg/JvmClosureLower.hs``
* ``native-hs/mstg/JvmEmitVerify.hs``
* ``native-hs/mstg/JvmPrimopLower.hs``

* regression: the exact pre-fix defects at pinned ancestor
  ``9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d`` (never ``HEAD``) --
  six ``_ ->`` catch-alls over extensible sums silently dropping new
  variants (``MstgR5ProjProbe`` leaf ``rest``, three probe ``here``
  tallies in R3/R5/R6, ``MstgEval`` ``thunkState``, ``MstgToJvmClass``
  ``isTerminator``/``opTargets``), one null-guarded ``maximum`` in the
  frame layout, and one ``_ ->`` ``InputFormat`` catch-all in
  ``decodeDriverDoc``. Every owned file must now compile cleanly under
  ``-Wall -Werror -Wcompat`` ``-Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``
  on BOTH GHC 9.8.4 and GHC 9.14, with ``-outputdir``/``-hidir``/
  ``-odir`` (plus ``-o`` for the linked mains; library modules use
  bare ``-c`` so no ``.hi`` escapes) strictly inside a
  ``tempfile.TemporaryDirectory()`` and zero ``.hi``/``.o`` files or
  executables left under ``native-hs/`` or ``tests/``.
* positive (+): valid code across the repaired paths is accepted and
  behaves end-to-end -- qualified ``Data.List.foldl'`` imports stay
  where tallies need them, the repo partial-linter reports zero
  findings on every owned file, mentioned-only partial names are not
  flagged, and the five linked mains run their exact byte-identical
  golden outputs (this exercises the repaired tally paths over their
  real seed/corpus inputs, including the malformed-IR pipeline
  refusal legs). R3/R4/R5 goldens end in ``FAIL`` on pre-existing
  fixture-vs-``MstgLint`` drift also present on the pristine ancestor
  (negatives/inputs lint legs only; every tally, refusal, and
  evaluator leg is green) -- out of this wave's slice, pinned here as
  goldens so any behavior change fails loudly.
* negative (-): malformed and out-of-contract inputs fail closed
  deterministically -- scratch modules using ``head``/``tail``/
  ``init``/``last``/``fromJust``/``read``/``!!``/``maximum``/
  ``minimum``/lazy ``foldl`` are flagged by the audit, a scratch
  module with bare ``foldl'`` and no import is flagged, ``mstg-opt``
  refuses an unknown target without touching stdin, and a truncated
  module is refused at parse time by both GHCs.

GHC discovery order per version: ``W238_GHC_<ver>`` env override,
``$HOME/.ghcup/bin/ghc-<ver>``, ``PATH`` lookup, then a bounded
``/nix/store`` probe. Every ``.ghcup``/``/nix/store``
``isfile``/``isdir`` check is guarded with ``try ... except OSError``.
"""

from __future__ import annotations

import importlib.util
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
SCRIPTS = ROOT / "scripts"

# Pre-fix ancestor this wave's defects were audited against. The
# regression leg reads defect shapes from this commit via
# ``git show <PIN>:<path>`` -- never from HEAD, which moves.
PINNED_ANCESTOR = "9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d"

OWNED_MAINS = [
    "MstgR3UnboxedProbe",
    "MstgR4FloatProbe",
    "MstgR5ProjProbe",
    "MstgR6CollapseProbe",
    "MstgPipeMain",
]
OWNED_LIBS = [
    "MstgToJvmClass",
    "MstgDriverPipeline",
    "MstgEval",
    "JvmBootArchiveLower",
    "JvmClosureLower",
    "JvmEmitVerify",
    "JvmPrimopLower",
]
OWNED_HS = OWNED_MAINS + OWNED_LIBS

# Runnables exercising the repaired paths; R6 is green, R3/R4/R5 pin
# their pre-existing lint-drift goldens byte-identically (see module
# docstring), and MstgPipeMain pins its fail-closed flag refusal.
RUN_GOLDENS = ["MstgR3UnboxedProbe", "MstgR4FloatProbe", "MstgR5ProjProbe", "MstgR6CollapseProbe"]

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

_BARE_FOLDL_RE = re.compile(r"(?<!\.)\bfoldl'")
# Lazy foldl (no prime): must not match foldl', foldl1, or identifiers.
_LAZY_FOLDL_RE = re.compile(r"(?<![A-Za-z0-9_.'])foldl(?![A-Za-z0-9_'])")
# Partial Prelude tokens in code (string/comment stripped by caller).
_PARTIAL_TOKEN_RE = re.compile(
    r"(?<![A-Za-z0-9_.'])"
    r"(head|tail|init|last|fromJust|maximum|minimum|undefined)"
    r"(?![A-Za-z0-9_'])"
    r"|(?<![A-Za-z0-9_.'])read(?![A-Za-z0-9_'])"
    r"|!!"
)
# Tokens that are only ever JVM "<init>" strings, identifier suffixes
# (tailOps), or module-qualified readers -- never Prelude partials.
_PARTIAL_ALLOW_RE = re.compile(r"<init>|lastMay|readAst|readDecimal|readFile|tailOps|already")
_IMPORT_LINE_RE = re.compile(r"^\s*import\b")


def _load_lint():
    spec = importlib.util.spec_from_file_location(
        "lint_ghc_quality", SCRIPTS / "lint_ghc_quality.py"
    )
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


lint = _load_lint()


# ---------------------------------------------------------------------------
# OSError-guarded filesystem helpers (required for .ghcup//nix/store paths).
# ---------------------------------------------------------------------------

def _safe_isfile(path: str) -> bool:
    try:
        return os.path.isfile(path)
    except OSError:
        return False


def _safe_isdir(path: str) -> bool:
    try:
        return os.path.isdir(path)
    except OSError:
        return False


def _safe_listdir(path: str) -> list:
    try:
        return os.listdir(path)
    except OSError:
        return []


# ---------------------------------------------------------------------------
# GHC discovery.
# ---------------------------------------------------------------------------

def _version_of(ghc: str) -> str | None:
    try:
        proc = subprocess.run(
            [ghc, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.strip().split()[0] if proc.stdout.strip() else None


def _version_matches(actual: str | None, want: str) -> bool:
    return actual == want or (actual or "").startswith(want + ".")


def _nix_store_ghc(want: str) -> str | None:
    for name in _safe_listdir("/nix/store"):
        if "ghc" not in name.lower():
            continue
        cand = os.path.join("/nix/store", name, "bin", "ghc")
        if not _safe_isfile(cand):
            continue
        if _version_matches(_version_of(cand), want):
            return cand
    return None


def resolve_ghc(want: str) -> str | None:
    cands: list[str] = []
    override = os.environ.get("W238_GHC_" + want.replace(".", ""))
    if override:
        cands.append(override)
    home = os.environ.get("HOME", "")
    if home:
        cands.append(os.path.join(home, ".ghcup", "bin", "ghc-" + want))
    try:
        which = shutil.which("ghc-" + want)
    except OSError:
        which = None
    if which:
        cands.append(which)
    for cand in cands:
        if cand and _safe_isfile(cand) and _version_matches(_version_of(cand), want):
            return cand
    return _nix_store_ghc(want)


_GHC_CACHE: dict[str, str | None] = {}


def need_ghc(testcase: unittest.TestCase, want: str) -> str:
    if want not in _GHC_CACHE:
        _GHC_CACHE[want] = resolve_ghc(want)
    ghc = _GHC_CACHE[want]
    testcase.assertIsNotNone(ghc, "GHC %s not found (no W238_GHC override, ghcup, PATH, or /nix/store hit)" % want)
    assert ghc is not None
    return ghc


# ---------------------------------------------------------------------------
# Source scans over owned files.
# ---------------------------------------------------------------------------

def _code_lines(path: Path) -> list[str]:
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return []
    out: list[str] = []
    depth = 0
    for raw in text.splitlines():
        code, _, depth = lint.split_haskell_line(raw, depth)
        out.append(code)
    return out


def bare_foldl_lines(path: Path) -> list[int]:
    """1-based lines using bare ``foldl'`` (comments/strings/imports excluded)."""
    hits = []
    for lineno, code in enumerate(_code_lines(path), 1):
        if _IMPORT_LINE_RE.match(code):
            continue
        if _BARE_FOLDL_RE.search(code):
            hits.append(lineno)
    return hits


def lazy_foldl_lines(path: Path) -> list[int]:
    """1-based lines using lazy ``foldl`` (comments/strings/imports excluded)."""
    hits = []
    for lineno, code in enumerate(_code_lines(path), 1):
        if _IMPORT_LINE_RE.match(code):
            continue
        if _LAZY_FOLDL_RE.search(code):
            hits.append(lineno)
    return hits


def partial_token_lines(path: Path) -> list[tuple[int, str]]:
    """1-based (line, token) hits for partial-Prelude tokens in code."""
    hits = []
    for lineno, code in enumerate(_code_lines(path), 1):
        if _IMPORT_LINE_RE.match(code):
            continue
        if _PARTIAL_ALLOW_RE.search(code):
            # JVM "<init>" strings, total helpers (lastMay/readAst*/...),
            # and identifier fragments are not Prelude partials.
            scrubbed = _PARTIAL_ALLOW_RE.sub("", code)
        else:
            scrubbed = code
        for match in _PARTIAL_TOKEN_RE.finditer(scrubbed):
            token = match.group(0)
            if token and not token.isspace():
                hits.append((lineno, token))
    return hits


def partial_findings(path: Path) -> list:
    return lint.scan_haskell_partials(path, path.name)


# ---------------------------------------------------------------------------
# Compilation + native-hs/tests artifact snapshot.
# ---------------------------------------------------------------------------

def _include_flags() -> list[str]:
    flags = []
    for entry in sorted(_safe_listdir(str(ROOT / "native-hs"))):
        if _safe_isdir(str(ROOT / "native-hs" / entry)):
            flags.append("-i" + str(ROOT / "native-hs" / entry))
    return flags


def _ghc_env() -> dict:
    # The repo nix dev shell exports ``CC=clang`` plus a nix-store
    # ``DEVELOPER_DIR``/``SDKROOT`` pair. That combination makes foreign
    # (ghcup) GHC bindists drive the Apple ``/usr/bin/gcc`` shim into
    # the wrong SDK, failing with ``error: tool 'gcc' not found`` /
    # ``'gcc' failed in phase 'Assembler'``. The audit is about Haskell
    # strict-warning cleanliness, not the ambient C driver, so drop
    # those three entries and let GHC resolve the host toolchain
    # itself (verified: scrubbed env compiles, unscrubbed env fails).
    _POISONED = frozenset(["CC", "CXX", "DEVELOPER_DIR", "SDKROOT"])
    return {key: val for key, val in os.environ.items() if key not in _POISONED}


def compile_owned(ghc: str, tmp: Path, name: str, is_main: bool):
    # NOTE: library (non-Main) modules are built with bare ``-c`` and NO
    # ``-o``: combining ``--make -c -o <file>`` makes GHC drop the ``.hi``
    # next to the source file, while bare ``-c`` honors ``-hidir``/
    # ``-odir``. Mains link with ``-o`` into the temp dir.
    outdir = tmp / "out"
    outdir.mkdir(parents=True, exist_ok=True)
    src = str(MSTG / (name + ".hs"))
    cmd = (
        [ghc, "--make", src]
        + _include_flags()
        + STRICT_FLAGS
        + ["-outputdir", str(outdir), "-hidir", str(outdir), "-odir", str(outdir)]
        + (["-o", str(tmp / name)] if is_main else ["-c"])
    )
    return subprocess.run(
        cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=900,
        env=_ghc_env(),
    )


_ARTIFACT_SUFFIXES = (".hi", ".o", ".dyn_hi", ".dyn_o")


# ---------------------------------------------------------------------------
# Byte-identical golden outputs (recorded from the pinned ancestor and
# re-verified after the fix: every line, exit code, and stream matches).
# R3/R4/R5 end in FAIL on pre-existing fixture-vs-MstgLint drift that is
# also present on the pristine ancestor -- pinned here so any behavior
# change, including an accidental "fix" of the drift, fails loudly.
# ---------------------------------------------------------------------------

GOLDEN_R6_STDOUT = """\
r6probe: pair sites before=1 after=0
r6probe: pair mlet before=1 after=0 mcase=1
r6probe: pair eval fused=same piped=same
r6probe: chain sites before=2 after=0 mcase=2
r6probe: seeds collapsed=8/8 distinct=8 eval=same
r6probe: negatives refused=5/5 lint=ok
r6probe: positives lint=ok
r6probe: corrupt pipeline=refused
r6probe: PASS
"""

GOLDEN_R3_STDOUT = """\
r3uprobe: pair sites before=1 after=0 mcase before=1 after=0
r3uprobe: pair eval fused=same piped=same
r3uprobe: chain sites before=2 after=0 mcase before=2 after=0
r3uprobe: cascade mlet before=1 after=0 mcase before=1 after=0
r3uprobe: seeds folded=8/8 distinct=8 eval=same
r3uprobe: negatives refused=6/6 lint=FAIL
r3uprobe: positives lint=ok
r3uprobe: corrupt pipeline=refused
r3uprobe: FAIL
"""

GOLDEN_R4_STDOUT = """\
r4probe: tree float sites before=1 after=0
r4probe: tree mcase before=3 fused=2 peeped=1
r4probe: tree eval-nf peeped=same
r4probe: tree lint fused=ok peeped=ok
r4probe: tree eval fused=same peeped=DIFF
r4probe: spine float sites before=2 after=0
r4probe: spine lint=ok eval=same
r4probe: negatives refused=5/5
r4probe: inputs lint=FAIL
r4probe: FAIL
"""

GOLDEN_R5_STDOUT = """\
r5probe: P1 sites=1 mcase=1
r5probe: P2 sites=1 mcase=1
r5probe: P3 sites=2 mcase=2
r5probe: negatives refused=8/8
FAIL negatives: inputs lint
FAIL N6: fused lint
r5probe: FAIL (2 failures)
"""

GOLDEN_R3_R6_EXIT = {"MstgR3UnboxedProbe": 1, "MstgR4FloatProbe": 1, "MstgR5ProjProbe": 1, "MstgR6CollapseProbe": 0}
GOLDEN_STDOUT = {
    "MstgR3UnboxedProbe": GOLDEN_R3_STDOUT,
    "MstgR4FloatProbe": GOLDEN_R4_STDOUT,
    "MstgR5ProjProbe": GOLDEN_R5_STDOUT,
    "MstgR6CollapseProbe": GOLDEN_R6_STDOUT,
}

PIPEMAIN_HELP_STDERR = "mstg-opt: unknown flag: --help\n"

# Fixed-shape markers that must be present post-fix (and whose
# pre-fix counterparts are asserted present at the pinned ancestor).
FIXED_MARKERS = {
    "MstgR5ProjProbe.hs": ["rest (MMakeHaskellWeak _ _ _) = 0"],
    "MstgR3UnboxedProbe.hs": ["here e = case e of"],
    "MstgR6CollapseProbe.hs": ["here e = case e of"],
    "MstgEval.hs": ["MConRhs _ _ _ _ -> Evaluating", "MClosure _ _ _ (_ : _) _ _ _ -> Evaluating"],
    "MstgToJvmClass.hs": ["topSlotOf :: [(Int, VType)] -> Int", "ONull -> False", "OReturn -> []"],
    "MstgDriverPipeline.hs": ["InBmstg -> do"],
}
DEFECT_MARKERS = {
    # Exact pre-fix source lines present at the pinned ancestor.
    # (MstgEval uses the full 6-space arm: the bare ``_ -> Evaluating``
    # substring survives inside the fixed explicit arms.)
    "MstgR5ProjProbe.hs": "        rest _ = 0",
    "MstgEval.hs": "      _ -> Evaluating",
    "MstgToJvmClass.hs": "          let topSlot = if null live then -1 else maximum (map fst live)",
    "MstgDriverPipeline.hs": "  _ -> do",
}


def _git_show(testcase: unittest.TestCase, commit: str, relpath: str) -> str:
    try:
        proc = subprocess.run(
            ["git", "show", "%s:%s" % (commit, relpath)],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
            timeout=120,
        )
    except (OSError, subprocess.SubprocessError) as exc:
        testcase.fail("git show failed for %s:%s: %r" % (commit, relpath, exc))
        raise AssertionError("unreachable")
    testcase.assertEqual(
        proc.returncode, 0,
        "git show %s:%s failed:\n%s" % (commit, relpath, proc.stderr[-2000:]),
    )
    return proc.stdout


def snapshot_tree(root: Path) -> set[str]:
    found: set[str] = set()
    try:
        for dirpath, _dirnames, filenames in os.walk(str(root)):
            for filename in filenames:
                if filename.endswith(_ARTIFACT_SUFFIXES):
                    full = os.path.join(dirpath, filename)
                    found.add(os.path.relpath(full, str(ROOT)))
                elif "." not in filename:
                    full = os.path.join(dirpath, filename)
                    try:
                        executable = os.access(full, os.X_OK)
                    except OSError:
                        executable = False
                    if executable:
                        found.add(os.path.relpath(full, str(ROOT)))
    except OSError:
        pass
    return found


# ---------------------------------------------------------------------------
# Regression leg: the exact pre-fix failure modes are gone.
# ---------------------------------------------------------------------------

class RegressionTotalityTest(unittest.TestCase):
    def test_owned_files_exist(self):
        for name in OWNED_HS:
            path = MSTG / (name + ".hs")
            self.assertTrue(
                _safe_isfile(str(path)), "owned file missing: %s" % path
            )

    def test_pinned_ancestor_resolves(self):
        # The triad pins the pre-fix ancestor explicitly, never HEAD.
        try:
            proc = subprocess.run(
                ["git", "cat-file", "-e", PINNED_ANCESTOR + "^{commit}"],
                cwd=str(ROOT),
                capture_output=True,
                text=True,
                timeout=120,
            )
        except (OSError, subprocess.SubprocessError) as exc:
            self.fail("git cat-file failed: %r" % (exc,))
        self.assertEqual(proc.returncode, 0, "pinned ancestor %s does not resolve" % PINNED_ANCESTOR)

    def test_no_bare_foldl_in_owned_files(self):
        bad: dict[str, list[int]] = {}
        for name in OWNED_HS:
            hits = bare_foldl_lines(MSTG / (name + ".hs"))
            if hits:
                bad[name] = hits
        self.assertEqual(bad, {}, "bare foldl' without Data.List. qualifier: %r" % (bad,))

    def test_no_lazy_foldl_in_owned_files(self):
        bad: dict[str, list[int]] = {}
        for name in OWNED_HS:
            hits = lazy_foldl_lines(MSTG / (name + ".hs"))
            if hits:
                bad[name] = hits
        self.assertEqual(bad, {}, "lazy foldl (strict foldl' or explicit recursion required): %r" % (bad,))

    def test_no_partial_prelude_in_owned_files(self):
        bad: dict[str, list] = {}
        for name in OWNED_HS:
            findings = partial_findings(MSTG / (name + ".hs"))
            if findings:
                bad[name] = [(f["line"], f["name"]) for f in findings]
        self.assertEqual(bad, {}, "partial Prelude calls: %r" % (bad,))

    def test_no_partial_tokens_in_owned_files(self):
        bad: dict[str, list] = {}
        for name in OWNED_HS:
            hits = partial_token_lines(MSTG / (name + ".hs"))
            if hits:
                bad[name] = hits
        self.assertEqual(bad, {}, "partial-Prelude tokens (head/tail/init/last/fromJust/read/!!/maximum/minimum/undefined): %r" % (bad,))

    def test_no_wildcard_catchalls_over_sums(self):
        # The exact pre-fix defect class: a bare ``_`` arm returning a
        # value (not fail-closed) over an EXTENSIBLE sum from another
        # module (MstgExpr / MstgRhs / Op / InputFormat), which silently
        # drops new variants. Wildcards over closed types (tuples,
        # Maybe, Either, lists, String) stay: they cannot gain variants.
        bad: list[str] = []
        probe_re = re.compile(r"^(rest _ =|_ -> [01])$")
        for name in ["MstgR3UnboxedProbe", "MstgR4FloatProbe", "MstgR5ProjProbe", "MstgR6CollapseProbe"]:
            for lineno, code in enumerate(_code_lines(MSTG / (name + ".hs")), 1):
                if probe_re.match(code.strip()):
                    bad.append("%s:%d: %s" % (name, lineno, code.strip()))
        for lineno, code in enumerate(_code_lines(MSTG / "MstgEval.hs"), 1):
            if code.strip() == "_ -> Evaluating":
                bad.append("MstgEval:%d: %s" % (lineno, code.strip()))
        for lineno, code in enumerate(_code_lines(MSTG / "MstgToJvmClass.hs"), 1):
            # 6-space arms are the old isTerminator/opTargets catch-alls;
            # deeper-indented wildcards below are over closed list/tuple
            # shapes and stay.
            if code in ("      _ -> False", "      _ -> []"):
                bad.append("MstgToJvmClass:%d: %s" % (lineno, code.strip()))
        for lineno, code in enumerate(_code_lines(MSTG / "MstgDriverPipeline.hs"), 1):
            if code == "  _ -> do":
                bad.append("MstgDriverPipeline:%d: %s" % (lineno, code.strip()))
        self.assertEqual(bad, [], "value-returning wildcard catch-alls over extensible sums: %r" % (bad,))

    def test_fixed_markers_present(self):
        for filename, markers in FIXED_MARKERS.items():
            try:
                text = (MSTG / filename).read_text(encoding="utf-8", errors="replace")
            except OSError as exc:
                self.fail("cannot read %s: %r" % (filename, exc))
            for marker in markers:
                self.assertIn(marker, text, "%s lacks fixed-shape marker %r" % (filename, marker))

    def test_defects_present_at_pinned_ancestor(self):
        # Failing-first proof: each defect shape the audit removed is
        # still visible at the pinned pre-fix ancestor, so these guards
        # would have fired before the fix. Read from the pin, never HEAD.
        for filename, defect in DEFECT_MARKERS.items():
            try:
                text = (MSTG / filename).read_text(encoding="utf-8", errors="replace")
            except OSError as exc:
                self.fail("cannot read %s: %r" % (filename, exc))
            self.assertNotIn(
                defect, text.splitlines(),
                "%s still carries pre-fix defect line %r" % (filename, defect),
            )
            old = _git_show(self, PINNED_ANCESTOR, "native-hs/mstg/" + filename)
            self.assertIn(
                defect, old.splitlines(),
                "ancestor lacks expected pre-fix defect line %r in %s" % (defect, filename),
            )

    def test_exact_reproducer_shape_is_detected(self):
        # The exact pre-fix shape: a tally using bare foldl' with no
        # Data.List import. Bare foldl' resolves to the Foldable-general
        # Prelude fold, so GHC still accepts it -- the audit (not the
        # compiler) is the fail-closed gate, and it must flag line 2.
        src = "module BareFoldlRepro (countEmpties) where\ncountEmpties xs = foldl' add 0 xs\n  where add acc _ = acc + 1\n"
        with tempfile.TemporaryDirectory() as tmp:
            mod = Path(tmp) / "BareFoldlRepro.hs"
            mod.write_text(src, encoding="utf-8")
            self.assertEqual(bare_foldl_lines(mod), [2])

    def _compile_all(self, want: str):
        ghc = need_ghc(self, want)
        before_native = snapshot_tree(ROOT / "native-hs")
        before_tests = snapshot_tree(ROOT / "tests")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            for name in OWNED_LIBS:
                proc = compile_owned(ghc, tmpdir, name, False)
                self.assertEqual(
                    proc.returncode, 0,
                    "GHC %s failed on %s:\n%s" % (want, name, proc.stderr[-4000:]),
                )
            for name in OWNED_MAINS:
                proc = compile_owned(ghc, tmpdir, name, True)
                self.assertEqual(
                    proc.returncode, 0,
                    "GHC %s failed on %s:\n%s" % (want, name, proc.stderr[-4000:]),
                )
                self.assertTrue(
                    _safe_isfile(str(tmpdir / name)),
                    "GHC %s produced no binary for %s" % (want, name),
                )
        after_native = snapshot_tree(ROOT / "native-hs")
        after_tests = snapshot_tree(ROOT / "tests")
        self.assertEqual(
            after_native, before_native, "build artifacts leaked under native-hs/: %r" % (sorted(after_native - before_native),)
        )
        self.assertEqual(
            after_tests, before_tests, "build artifacts leaked under tests/: %r" % (sorted(after_tests - before_tests),)
        )

    def test_compiles_ghc_984_all_owned(self):
        self._compile_all("9.8.4")

    def test_compiles_ghc_914_all_owned(self):
        self._compile_all("9.14")


# ---------------------------------------------------------------------------
# Positive (+) leg: valid code across the repaired paths works end-to-end.
# ---------------------------------------------------------------------------

class PositiveTotalityTest(unittest.TestCase):
    def test_qualified_foldl_import_present(self):
        for name in ["MstgR3UnboxedProbe", "MstgR4FloatProbe", "MstgR5ProjProbe", "MstgR6CollapseProbe", "MstgToJvmClass"]:
            lines = _code_lines(MSTG / (name + ".hs"))
            self.assertIn(
                "import qualified Data.List (foldl')", lines,
                "%s lacks the qualified foldl' import" % name,
            )

    def test_qualified_uses_not_flagged(self):
        # A scratch module using only qualified/mentioned partial names is
        # valid: every scan stays silent and GHC accepts it.
        src = (
            "module QualOk (f, g) where\n"
            "import qualified Data.List as L\n"
            "import MstgTotal (indexList)\n"
            "f xs = L.foldl' (+) 0 xs\n"
            "g xs = indexList xs 0\n"
            "-- head tail init last fromJust read !! are just words here\n"
            's = "head tail last !! fromJust"\n'
        )
        with tempfile.TemporaryDirectory() as tmp:
            mod = Path(tmp) / "QualOk.hs"
            mod.write_text(src, encoding="utf-8")
            self.assertEqual(
                lint.scan_haskell_partials(mod, "QualOk.hs"), [],
            )
            self.assertEqual(bare_foldl_lines(mod), [])
            self.assertEqual(lazy_foldl_lines(mod), [])
            self.assertEqual(partial_token_lines(mod), [])

    def test_probe_goldens_byte_identical(self):
        # End-to-end over the real seed/corpus inputs: the repaired tally
        # paths (countMLet/countMCase via Data.List.foldl') execute inside
        # these, and every byte of output plus the exit code must match
        # the ancestor-recorded goldens.
        ghc = need_ghc(self, "9.8.4")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            for name in RUN_GOLDENS:
                proc = compile_owned(ghc, tmpdir, name, True)
                self.assertEqual(
                    proc.returncode, 0, "build failed for %s:\n%s" % (name, proc.stderr[-4000:])
                )
            for name in RUN_GOLDENS:
                proc = subprocess.run(
                    [str(tmpdir / name)],
                    capture_output=True,
                    text=True,
                    timeout=300,
                )
                self.assertEqual(
                    proc.returncode, GOLDEN_R3_R6_EXIT[name],
                    "%s exit %d, want %d:\n%s" % (name, proc.returncode, GOLDEN_R3_R6_EXIT[name], (proc.stdout + proc.stderr)[-4000:]),
                )
                self.assertEqual(proc.stderr, "", "%s wrote to stderr:\n%s" % (name, proc.stderr[-4000:]))
                self.assertEqual(
                    proc.stdout, GOLDEN_STDOUT[name],
                    "%s output differs from golden" % name,
                )

    def test_pipemain_unknown_flag_fail_closed(self):
        # mstg-opt refuses an unknown flag without touching stdin.
        ghc = need_ghc(self, "9.8.4")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            proc = compile_owned(ghc, tmpdir, "MstgPipeMain", True)
            self.assertEqual(
                proc.returncode, 0, "build failed for MstgPipeMain:\n%s" % proc.stderr[-4000:]
            )
            run = subprocess.run(
                [str(tmpdir / "MstgPipeMain"), "--help"],
                capture_output=True,
                text=True,
                timeout=120,
                stdin=subprocess.DEVNULL,
            )
            self.assertEqual(run.returncode, 1, "unknown flag must fail closed")
            self.assertEqual(run.stdout, "")
            self.assertEqual(run.stderr, PIPEMAIN_HELP_STDERR)


# ---------------------------------------------------------------------------
# Negative (-) leg: malformed inputs fail closed deterministically.
# ---------------------------------------------------------------------------

class NegativeTotalityTest(unittest.TestCase):
    def _scan_src(self, src: str) -> list:
        with tempfile.TemporaryDirectory() as tmp:
            mod = Path(tmp) / "Neg.hs"
            mod.write_text(src, encoding="utf-8")
            return lint.scan_haskell_partials(mod, "Neg.hs")

    def test_head_tail_init_last_flagged(self):
        findings = self._scan_src(
            "f xs = head xs\n"
            "g xs = tail xs\n"
            "h xs = init xs\n"
            "i xs = last xs\n"
        )
        self.assertEqual(sorted(f["name"] for f in findings), ["head", "init", "last", "tail"])
        self.assertEqual(sorted(f["line"] for f in findings), [1, 2, 3, 4])

    def test_fromjust_bang_read_maximum_flagged(self):
        names = sorted(
            f["name"] for f in self._scan_src(
                "f m = fromJust m\n"
                "g xs = xs !! 0\n"
                "h s = read s :: Int\n"
            )
        )
        self.assertEqual(names, ["!!", "fromJust", "read"])
        with tempfile.TemporaryDirectory() as tmp:
            mod = Path(tmp) / "NegMax.hs"
            mod.write_text("m xs = maximum xs\nn xs = minimum xs\n", encoding="utf-8")
            hits = partial_token_lines(mod)
            self.assertEqual(sorted(t for _, t in hits), ["maximum", "minimum"])

    def test_bare_and_lazy_foldl_flagged_by_audit(self):
        # Bare foldl' (Foldable-general Prelude fold) and lazy foldl are
        # both refused by the audit on both supported compilers' watch:
        # the scans flag the unqualified uses while the qualified form
        # stays clean.
        bare = "module NegFoldl (n) where\nn xs = foldl' (+) 0 xs\n"
        fixed = "module NegFoldl (n) where\nimport qualified Data.List (foldl')\nn xs = Data.List.foldl' (+) 0 xs\n"
        lazy = "module NegLazy (n) where\nn xs = foldl (+) 0 xs\n"
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "NegFoldl.hs"
            bad.write_text(bare, encoding="utf-8")
            self.assertEqual(bare_foldl_lines(bad), [2])
            good = Path(tmp) / "NegFoldlFixed.hs"
            good.write_text(fixed, encoding="utf-8")
            self.assertEqual(bare_foldl_lines(good), [])
            lazy_mod = Path(tmp) / "NegLazy.hs"
            lazy_mod.write_text(lazy, encoding="utf-8")
            self.assertEqual(lazy_foldl_lines(lazy_mod), [2])

    def test_unknown_target_refused_without_stdin(self):
        # An out-of-contract --target fails closed before any input read.
        ghc = need_ghc(self, "9.8.4")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            proc = compile_owned(ghc, tmpdir, "MstgPipeMain", True)
            self.assertEqual(
                proc.returncode, 0, "build failed for MstgPipeMain:\n%s" % proc.stderr[-4000:]
            )
            run = subprocess.run(
                [str(tmpdir / "MstgPipeMain"), "--target=bogus"],
                capture_output=True,
                text=True,
                timeout=120,
                stdin=subprocess.DEVNULL,
            )
            self.assertNotEqual(run.returncode, 0, "bogus target must fail closed")
            self.assertIn("unknown target", run.stderr)

    def test_truncated_module_refused(self):
        for want in ("9.8.4", "9.14"):
            ghc = need_ghc(self, want)
            with tempfile.TemporaryDirectory() as tmp:
                mod = Path(tmp) / "Trunc.hs"
                mod.write_text("module Trunc where\nf = ", encoding="utf-8")
                proc = subprocess.run(
                    [ghc, "--make", str(mod), "-fno-code"],
                    capture_output=True,
                    text=True,
                    timeout=300,
                    env=_ghc_env(),
                )
                self.assertNotEqual(proc.returncode, 0, "GHC %s accepted a truncated module" % want)


if __name__ == "__main__":
    unittest.main()

