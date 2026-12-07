#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the hs-jstg audit.

Owned scope: ``native-hs/jstg/*.hs`` (this lane). The sibling
``test_jstg_audit_triad`` lane owns the top-level pin detail
(38 guarded partials, 361 fail-closed catch-alls); this file pins the
``Jstg/`` subtree detail plus the scope-wide machine gates, and
cross-checks the recursive rollup without re-owning top-level files.

Audit outcome (lane ``hs-jstg-audit``): every ``.hs`` file under
``native-hs/jstg/`` was reviewed against INV-QUAL-004. The pinned GHC
9.14 ``-fno-code -Wall -Werror -j2`` gate compiles every check/main
closure cleanly; the ``scripts/lint_ghc_quality.py`` report over
``native-hs/jstg`` shows exactly the pinned advisory totals with the
zero-tolerance classes (flags, dangling/duplicate Notes, synthetic
kernel emitters) at zero. All 39 flagged partials are guarded: the three ``read`` sites
sit behind the ``decimal`` grammar gate plus a short-circuit length
bound, and every ``!!``/``last``/``init`` in ``MstgCasHasher.hs``
indexes a provably in-range position (Tarjan/SCC order slots,
``[0 .. n-1]`` WL refinement indices, ``gi`` bounded by
``length os - 1`` with the ``gi < 0`` floor, ``nextCombo`` digits below
their radix, ``permuteInto`` swap positions inside the list, and the
``inner1`` open stack which only ever grows). All 440 flagged
catch-alls are fail-closed (refusal, ``Nothing``/``False``/``[]``/
``0``), vacuous leaves, accumulator pass-throughs, or exact
constructor dispatch; the ``Jstg/`` subtree detail (79 catch-alls,
1 partial) is classified below. The only residual is the known
lowercase wrapped ``(see Note [...`` at ``Jstg/Ast.hs:331``: it lives
in this lane's subtree but is pinned verbatim by the sibling
``test_jstg_audit_triad.py``
(``test_positive_known_out_of_scope_residual``), so this lane
deliberately does not reword it unilaterally -- fixing it requires
the coordinated two-pin handoff the sibling test prescribes. No other
genuine defect was found, so no source file is changed by this lane;
the triad below pins the audited state as the regression net.

* regression: the pre-change ``AstCheck.hs`` blob (resolved from git
  history via parent-before-marker, never bare ``HEAD:`` once
  committed) carries the informal lowercase wrapped note and no
  canonical reference, failing this audit's Note gate -- while the
  repaired tree passes.
* positive (+): every main/check closure in scope compiles clean
  under the lane gate (``-fno-code -j2 -Wall -Werror
  -Wincomplete-patterns``); the repo linter check exits 0; the
  recursive finding totals (440 catch-alls, 39 partials) and the
  ``Jstg/`` per-file inventory are pinned; the single subtree
  ``read`` site carries its ``decimal``/short-circuit guard; every
  subtree catch-all classifies fail-closed; the Note title is defined
  exactly once (``Jstg/Ast.hs:124``); the ``AstCheck.hs`` canonical
  reference resolves to the existing ``Jstg/Ast.hs`` file and the
  repo line-based linter agrees with zero dangling titles; the known
  ``Jstg/Ast.hs:331`` residual is pinned verbatim for the coordinated
  handoff; and no warning suppressions exist in scope.
* negative (-): synthetic unguarded ``read``/``head`` uses are
  rejected by the guard classifier; data-smuggling catch-alls
  (``_ -> value``, ``_ -> Just got``, ``_ -> Right result``) are
  rejected by the fail-closed classifier while precise-constructor
  and pass-through shapes still pass; bogus Note titles resolve to
  nothing; and the lowercase wrapped ``see Note`` shape (the known
  residual) yields no canonical reference.
"""

from __future__ import annotations

import importlib.util
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
SUBTREE = JSTG / "Jstg"
LINT_PATH = ROOT / "scripts" / "lint_ghc_quality.py"

TITLE = "2.3-draft opt facts are validated and dropped"
# Post-fix marker text (present only after the repair) used for the
# parent-before-marker history resolution.
FIXED_MARKER = "See Note [2.3-draft opt facts are validated and dropped] in Jstg.Ast"

# Lane compile gate (INV-QUAL-004): no code generation, max -j2.
LANE_FLAGS = [
    "-fno-code",
    "-j2",
    "-Wall",
    "-Werror",
    "-Wincomplete-patterns",
]

BASE_PACKAGES = [
    "-package", "base",
    "-package", "bytestring",
    "-package", "text",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "unix",
]

# Audited: exact finding totals over the whole owned scope
# (``native-hs/jstg/`` recursively, 2026-12-03).
AUDITED_CATCHALL_TOTAL = 440
AUDITED_PARTIAL_TOTAL = 39

# Audited per-file partial inventory for the ``Jstg/`` subtree
# (top-level detail is owned by the sibling ``test_jstg_audit_triad``).
AUDITED_SUBTREE_PARTIALS = {
    ("Ast.hs", "read"): 1,
}

# Audited per-file catch-all inventory for the ``Jstg/`` subtree.
AUDITED_SUBTREE_CATCHALLS = {
    "SrcLocRewrite.hs": 52,
    "Ast.hs": 17,
    "Gate.hs": 5,
    "Model.hs": 4,
    "Json.hs": 1,
}

# Every main/check root in scope, with the extra packages/includes its
# closure needs beyond BASE_PACKAGES. Compiling these roots covers all
# 56 library + harness modules (FullValidationCheck pulls the
# 19-module FullValidation closure plus the driver-owned
# BootCanonicalJson sibling; MstgCasHasherCheck needs process).
COMPILE_ROOTS = [
    ("AstCheck.hs", [], []),
    ("BinderValidateCheck.hs", [], []),
    ("BoundedInputCheck.hs", [], []),
    ("CanonicalValidateCheck.hs", [], []),
    ("CaseValidateCheck.hs", [], []),
    ("ComposerCheck.hs", [], []),
    ("EncoderMain.hs", [], []),
    ("ExprValidateCheck.hs", [], []),
    ("ExternalValidateCheck.hs", [], []),
    ("FeatureValidateCheck.hs", [], []),
    ("FreeValidateCheck.hs", [], []),
    ("FullValidationCheck.hs", [], ["-inative-hs/driver"]),
    ("GateCheck.hs", [], []),
    ("HeaderValidateCheck.hs", [], []),
    ("LetValidateCheck.hs", [], []),
    ("LiteralValidateCheck.hs", [], []),
    ("LowerAddLiteralCheck.hs", [], []),
    ("LowererCheck.hs", [], []),
    ("Main.hs", [], []),
    ("MetadataValidateCheck.hs", [], []),
    ("MstgCasHasherCheck.hs", ["-package", "process"], []),
    ("NonRecCardinalityCheck.hs", [], []),
    ("SchemaValidateCheck.hs", [], []),
    ("ScopeValidateCheck.hs", [], []),
    ("TableValidateCheck.hs", [], []),
    ("TickValidateCheck.hs", [], []),
    ("ValidateCheck.hs", [], []),
]

CANONICAL_RE = re.compile(
    r"See\s+Note\s*\[([^\]\n]+)\](?:\s+in\s+(\S+))?"
)
DEF_RE = re.compile(r"Note\s*\[([^\]\n]+)\]")
INFORMAL_RE = re.compile(r"note\s*\[([^\]\n]+)\]", re.IGNORECASE)
STRING_RE = re.compile(r'"(?:[^"\\]|\\.)*"')


def _load_lint():
    """Load the repo's own quality linter as the independent oracle."""
    path = ROOT / "scripts" / "lint_ghc_quality.py"
    spec = importlib.util.spec_from_file_location("lint_ghc_quality", path)
    assert spec is not None and spec.loader is not None, f"no lint module: {path}"
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


LINT = _load_lint()


def _run_git(*args):
    proc = subprocess.run(
        ["git", "-C", str(ROOT), *args],
        capture_output=True,
        text=True,
        timeout=60,
    )
    return proc


def _worktree_differs(path: Path) -> bool:
    rel = str(path.relative_to(ROOT))
    proc = _run_git("status", "--porcelain", "--", rel)
    if proc.returncode != 0:
        return True
    if proc.stdout.strip():
        return True
    staged = _run_git("diff", "--cached", "--quiet", "--", rel)
    return staged.returncode != 0


def _head_source(path: Path, marker: str) -> str:
    """Pre-change content of ``path`` from git history.

    Never bare ``HEAD:`` once committed: resolve the parent of the
    commit that introduced the post-fix marker, falling back to
    ``HEAD`` only when the fix is still uncommitted (HEAD then holds
    the pre-change content) or the marker lookup yields nothing.
    """
    rel = str(path.relative_to(ROOT))
    if _worktree_differs(path):
        proc = _run_git("show", "HEAD:" + rel)
        if proc.returncode == 0 and proc.stdout:
            return proc.stdout
    parent = _run_git(
        "log", "-n", "1", "--reverse", "--format=%P", "-S", marker, "--", rel
    )
    sha = (parent.stdout or "").strip().split()
    if parent.returncode == 0 and sha:
        blob = _run_git("show", sha[0] + ":" + rel)
        if blob.returncode == 0 and blob.stdout:
            return blob.stdout
    fallback = _run_git("show", "HEAD:" + rel)
    if fallback.returncode == 0 and fallback.stdout:
        return fallback.stdout
    raise unittest.SkipTest(f"no git history for {rel}")


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available (PINNED_GHC/ghc)")
    return found


def macos_sdkroot() -> str | None:
    try:
        proc = subprocess.run(
            ["xcrun", "--show-sdk-path"],
            capture_output=True,
            text=True,
            timeout=30,
        )
    except OSError:
        proc = None
    if proc is not None and proc.returncode == 0 and proc.stdout.strip():
        return proc.stdout.strip()
    for candidate in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(candidate).is_dir():
            return candidate
    return None


def subtree_files() -> list[Path]:
    """``native-hs/jstg/Jstg/*.hs`` (this lane's detail scope)."""
    return sorted(SUBTREE.glob("*.hs"))


def all_owned_files() -> list[Path]:
    """Every ``.hs`` file under ``native-hs/jstg/`` (lane audit scope)."""
    return sorted(JSTG.rglob("*.hs"))


def comment_blob(path: Path) -> str:
    """Paragraph-joined ``--`` comment text (wraps joined with space)."""
    parts = []
    for line in path.read_text(encoding="utf-8").splitlines():
        stripped = line.lstrip()
        if stripped.startswith("--"):
            parts.append(stripped[2:].strip())
    return " ".join(parts)


def canonical_refs(blob: str) -> list[tuple[str, str | None]]:
    return [
        (
            m.group(1).strip(),
            m.group(2).strip(" \t@'\"():;,.") if m.group(2) else None,
        )
        for m in CANONICAL_RE.finditer(blob)
    ]


def definitions(blob: str) -> list[str]:
    redacted = CANONICAL_RE.sub("", blob)
    return [m.group(1).strip() for m in DEF_RE.finditer(redacted)]


def informal_mentions(blob: str) -> list[str]:
    """Case-insensitive matches that are neither canonical refs nor defs."""
    canon_raw = [(m.start(), m.end()) for m in CANONICAL_RE.finditer(blob)]
    found = []
    for m in INFORMAL_RE.finditer(blob):
        s = m.start()
        if any(a <= s < b for a, b in canon_raw):
            continue
        snippet = blob[s:s + 60]
        pre = blob[max(0, s - 4):s]
        if re.match(r"Note\s*\[[^\]]+\]", snippet) and pre not in (
            "see ",
            "See ",
        ):
            continue  # standalone Note definition: canonical, not informal
        found.append(m.group(1).strip())
    return found


def lint_notes(path: Path):
    rel = str(path.relative_to(ROOT))
    return LINT.scan_notes(path, rel, ".hs")


def code_text(line: str) -> str:
    """Strip string literals then a trailing line comment."""
    no_strings = STRING_RE.sub('""', line)
    head, _, _ = no_strings.partition("--")
    return head


def catchall_frag(path: Path, lineno: int) -> tuple[str, str]:
    """(raw trigger line, normalized RHS fragment) for one finding line."""
    lines = path.read_text(encoding="utf-8").splitlines()
    raw = lines[lineno - 1]
    code = code_text(raw)
    frag = code.split("->")[-1].strip()
    window = frag
    if not frag:
        window = " ".join(
            code_text(other).strip() for other in lines[lineno:lineno + 2]
        )
        frag = window
    frag = re.sub(r"\s+", " ", frag[:120])
    return raw, frag


# Fail-closed RHS classes for the ``Jstg/`` subtree. Data-carrying
# success constructors (``Right <var>``, ``Just <var>`` on a wildcard
# trigger, bare identifiers outside the pass-through set) are
# deliberately absent: they only pass via the file-pinned exceptions
# in FAIL_CLOSED_SUBTREE_PINNED below.
FAIL_CLOSED_RES = [
    r"^(Left|Nothing|False|True|error)\b",
    r"^\[\]$",
    r"^0$",
    # Accumulator / collection pass-through identity: the scrutinee is
    # returned unchanged (no SrcLoc position can hide there).
    r"^(acc|counts|item|args|expr)$",
    # ``Just <binder>`` rebuild on a precise ``Just`` trigger (the
    # normalized-string replacement); wildcard-triggered ``Just``
    # payloads stay rejected (see the negative leg).
    r"^AstString binder bytes'$",
]

# A precise recursive-descent call: a lowercase worker applied to
# bare variables only (no literals, no nested smuggling).
PRECISE_CALL_RE = re.compile(r"^[a-z][A-Za-z0-9_'.]*( [a-zA-Z_][\w']*)*$")

# (file name, fragment pattern): the only data-adjacent exceptions,
# each reviewed in the audit. Everything else data-shaped is refused.
FAIL_CLOSED_SUBTREE_PINNED = [
    # ``entityText`` is enum-closed to binding/constructor/tycon by the
    # ``enum`` gate above, so the final arm is exactly ``tycon``: a
    # nullary constructor carrying no data.
    ("Ast.hs", r"^TyconEntity$"),
    # ``preflight`` handles ``JObj``/``JArr``/``JStr``/``JNum``
    # explicitly; the wildcard only sees ``JNull``/``JBool`` (the
    # closed 6-constructor ``JVal``), which carry no children.
    ("Ast.hs", r"^walk \(fuel - 1\) chars pending$"),
    # ``goBind`` identity rebuild on a non-closure RHS: the wildcard
    # only sees ``ConRhs`` (the closed 2-constructor ``Rhs``), whose
    # arguments need no rewriting, so the binding is returned as-is.
    ("SrcLocRewrite.hs", r"^AstBind binder rhs$"),
]


def is_fail_closed_subtree(path: Path, frag: str, raw: str) -> bool:
    if any(re.match(p, frag) for p in FAIL_CLOSED_RES):
        return True
    name = path.name
    if any(
        fname == name and re.search(p, frag)
        for fname, p in FAIL_CLOSED_SUBTREE_PINNED
    ):
        return True
    code = code_text(raw)
    # Constructor-headed equation with the body on following lines:
    # one exact constructor dispatched (field wildcards only); GHC
    # ``-Wincomplete-patterns`` (enforced by the compile gate) is the
    # exhaustiveness backstop for the dispatch itself.
    if re.match(r"^\s*[A-Z]\w*\b.*_\s*->$", code):
        return True
    # Constructor-headed single-line equation: the trigger dispatches
    # one exact constructor and the arm recurs precisely (bare-variable
    # recursion only -- no literals, no nested smuggling).
    if re.match(r"^\s*[A-Z]\w*\b", code) and "->" in code:
        if PRECISE_CALL_RE.match(frag):
            return True
    # Precise ``Just`` trigger: ``Just <binder> ->`` rebuilds from the
    # matched payload instead of smuggling wildcard data.
    if re.match(r"^\s*Just\s+[a-z][\w']*", code) and "->" in code:
        return True
    return False


def is_guarded_subtree_read(path: Path, lineno: int) -> bool:
    """The single subtree ``read`` site is short-circuit guarded.

    ``Jstg.Ast.natural`` admits ``read text`` only behind the
    ``decimal`` grammar gate and the ``2^31`` length bound on the same
    guarded equation, so every admitted input is a canonical decimal
    spelling ``read`` consumes totally.
    """
    lines = path.read_text(encoding="utf-8").splitlines()
    line = lines[lineno - 1]
    code = code_text(line)
    if "read" not in code:
        return False
    if "||" not in code and "&&" not in code:
        return False
    blob = path.read_text(encoding="utf-8")
    return "decimal text" in blob and "2147483647" in blob


class HsJstgAuditTriadTests(unittest.TestCase):
    maxDiff = 4096

    # -- regression: the pre-change tree fails this audit's Note gate. --

    def test_regression_informal_note_failed_before_fix(self) -> None:
        target = JSTG / "AstCheck.hs"
        before = _head_source(target, FIXED_MARKER)
        self.assertEqual(
            informal_mentions(comment_blob(target)), [],
            "repaired tree must carry no informal note mentions",
        )
        self.assertEqual(
            informal_mentions(" ".join(
                line.lstrip()[2:].strip()
                for line in before.splitlines()
                if line.lstrip().startswith("--")
            )),
            [TITLE],
            "pre-change blob must carry exactly the informal mention",
        )

    def test_regression_no_canonical_ref_before_fix(self) -> None:
        target = JSTG / "AstCheck.hs"
        before = _head_source(target, FIXED_MARKER)
        blob = " ".join(
            line.lstrip()[2:].strip()
            for line in before.splitlines()
            if line.lstrip().startswith("--")
        )
        self.assertEqual(
            [r for r in canonical_refs(blob) if r[0] == TITLE],
            [],
            "pre-change blob must carry no canonical reference",
        )
        after_refs = [
            r for r in canonical_refs(comment_blob(target)) if r[0] == TITLE
        ]
        self.assertTrue(after_refs, "repaired tree must carry the canonical ref")

    # -- positive: the machine gates and the pinned audit state. --

    def test_positive_ghc_wall_werror_covers_scope(self) -> None:
        ghc = ghc_binary()
        env = dict(os.environ)
        sdk = macos_sdkroot()
        if sdk is not None:
            env["SDKROOT"] = sdk
        with tempfile.TemporaryDirectory(
            prefix="hs-jstg-audit-obj-"
        ) as objdir:
            for root_name, extra_packages, extra_includes in COMPILE_ROOTS:
                target = JSTG / root_name
                self.assertTrue(target.is_file(), f"missing root: {root_name}")
                cmd = (
                    [ghc, "--make"]
                    + LANE_FLAGS
                    + ["-hide-all-packages"]
                    + BASE_PACKAGES
                    + extra_packages
                    + ["-inative-hs/jstg"]
                    + extra_includes
                    + [str(target), "-outputdir", objdir, "-o", str(Path(objdir) / target.stem)]
                    + (["-optl-lcrypto"] if sys.platform.startswith("linux") else [])
                )
                proc = subprocess.run(
                    cmd,
                    capture_output=True,
                    text=True,
                    timeout=280,
                    cwd=str(ROOT),
                    env=env,
                )
                self.assertEqual(
                    proc.returncode, 0,
                    f"{root_name} fails the lane gate:\n{proc.stderr}",
                )

    def test_positive_repo_lint_report_clean(self) -> None:
        # The repo linter's bare ``--check`` exits 1 whenever any
        # finding exists (it is a finding-count signal, gated to zero
        # only for new modules via ``--strict-paths`` or baselines).
        # The lane gate for this reviewed scope is therefore the report
        # itself: the advisory totals are pinned, and the
        # zero-tolerance classes (flags, dangling/duplicate Notes,
        # synthetic kernel emitters) are exactly zero.
        import json

        with tempfile.TemporaryDirectory(
            prefix="hs-jstg-audit-lint-"
        ) as tmp:
            report = Path(tmp) / "lint.json"
            proc = subprocess.run(
                [
                    "python3", str(LINT_PATH), "native-hs/jstg",
                    "--json", str(report),
                ],
                capture_output=True,
                text=True,
                timeout=120,
                cwd=str(ROOT),
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            payload = json.loads(report.read_text(encoding="utf-8"))
        by_rule = payload["summary"]["by_rule"]
        self.assertEqual(
            by_rule.get("partial", 0), AUDITED_PARTIAL_TOTAL, payload["summary"]
        )
        self.assertEqual(
            by_rule.get("catchall", 0), AUDITED_CATCHALL_TOTAL, payload["summary"]
        )
        for hard in ("flags", "note-dangling", "note-duplicate",
                      "synthetic-kernel-emitter"):
            self.assertEqual(
                by_rule.get(hard, 0), 0, f"{hard} must be zero: {payload['summary']}"
            )

    def test_positive_recursive_finding_totals_pinned(self) -> None:
        partials = 0
        catchalls = 0
        for path in all_owned_files():
            rel = str(path.relative_to(ROOT))
            for item in LINT.scan_haskell_partials(path, rel):
                partials += 1
            for _ in LINT.scan_haskell_catchalls(path, rel):
                catchalls += 1
        self.assertEqual(
            catchalls, AUDITED_CATCHALL_TOTAL,
            f"catchall total drifted: {catchalls}",
        )
        self.assertEqual(
            partials, AUDITED_PARTIAL_TOTAL,
            f"partial total drifted: {partials}",
        )

    def test_positive_subtree_finding_inventory_pinned(self) -> None:
        partial_counts: dict[tuple[str, str], int] = {}
        catchall_counts: dict[str, int] = {}
        for path in subtree_files():
            rel = str(path.relative_to(ROOT))
            for item in LINT.scan_haskell_partials(path, rel):
                key = (path.name, item["name"])
                partial_counts[key] = partial_counts.get(key, 0) + 1
            for _ in LINT.scan_haskell_catchalls(path, rel):
                catchall_counts[path.name] = (
                    catchall_counts.get(path.name, 0) + 1
                )
        self.assertEqual(
            partial_counts, AUDITED_SUBTREE_PARTIALS,
            f"subtree partial inventory drifted: {partial_counts}",
        )
        self.assertEqual(
            catchall_counts, AUDITED_SUBTREE_CATCHALLS,
            f"subtree catchall inventory drifted: {catchall_counts}",
        )

    def test_positive_subtree_read_site_guarded(self) -> None:
        flagged = []
        for path in subtree_files():
            rel = str(path.relative_to(ROOT))
            for item in LINT.scan_haskell_partials(path, rel):
                if item["name"] == "read":
                    flagged.append((path, item["line"]))
        self.assertEqual(len(flagged), 1, f"expected one subtree read: {flagged}")
        path, lineno = flagged[0]
        self.assertEqual(path.name, "Ast.hs")
        self.assertTrue(
            is_guarded_subtree_read(path, lineno),
            f"{path.name}:{lineno} read without decimal/short-circuit guard",
        )

    def test_positive_subtree_catchalls_fail_closed(self) -> None:
        failures = []
        for path in subtree_files():
            rel = str(path.relative_to(ROOT))
            for item in LINT.scan_haskell_catchalls(path, rel):
                raw, frag = catchall_frag(path, item["line"])
                if not is_fail_closed_subtree(path, frag, raw):
                    failures.append(
                        f"{path.name}:{item['line']}: {frag!r} (raw: {raw.strip()!r})"
                    )
        self.assertEqual(failures, [], f"non-fail-closed arms:\n" + "\n".join(failures))

    def test_positive_single_note_definition(self) -> None:
        defs, _ = lint_notes(SUBTREE / "Ast.hs")
        here = [d for d in defs if d["title"] == TITLE]
        self.assertEqual(len(here), 1, f"definition sites: {here}")
        self.assertEqual(here[0]["line"], 124)

    def test_positive_canonical_ref_resolves(self) -> None:
        blob = comment_blob(JSTG / "AstCheck.hs")
        refs = [r for r in canonical_refs(blob) if r[0] == TITLE]
        self.assertTrue(refs, "no canonical See Note reference in AstCheck.hs")
        targets = [t for _, t in refs if t]
        self.assertTrue(targets, "canonical reference names no module target")
        for target in targets:
            candidate = JSTG / (target.replace(".", "/") + ".hs")
            self.assertTrue(
                candidate.is_file(),
                f"See Note target has no such file: {target}",
            )

    def test_positive_repo_linter_agrees(self) -> None:
        defs_a, refs_a = lint_notes(JSTG / "AstCheck.hs")
        defs_d, refs_d = lint_notes(SUBTREE / "Ast.hs")
        self.assertTrue(
            any(r["title"] == TITLE for r in refs_a),
            "repo line-based scan misses the AstCheck.hs reference",
        )
        self.assertTrue(
            any(d["title"] == TITLE for d in defs_d),
            "repo line-based scan misses the Jstg/Ast.hs definition",
        )
        stats = LINT.build_note_stats(defs_a + defs_d, refs_a + refs_d)
        self.assertEqual(stats["dangling"], 0, stats["per_title"])
        self.assertIn(TITLE, stats["per_title"])

    def test_positive_known_subtree_residual_pinned(self) -> None:
        # ``Jstg/Ast.hs:331`` keeps the old lowercase wrapped ``(see
        # Note`` shape. It is pinned (not reworded) here because the
        # sibling ``test_jstg_audit_triad`` asserts the same residual
        # verbatim; fixing it requires the coordinated two-pin handoff
        # that sibling test prescribes, not a unilateral reword.
        residual = informal_mentions(comment_blob(SUBTREE / "Ast.hs"))
        self.assertEqual(
            residual,
            [TITLE],
            f"subtree residual moved without the coordinated handoff: {residual}",
        )

    def test_positive_no_warning_suppressions(self) -> None:
        bad = []
        for path in all_owned_files():
            for lineno, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), start=1
            ):
                code = code_text(line)
                if "OPTIONS_GHC" in code or "-Wno-" in code:
                    bad.append(f"{path.name}:{lineno}: {line.strip()}")
        self.assertEqual(bad, [], f"warning suppressions: {bad}")

    # -- negative: the classifiers refuse hostile shapes. --

    def test_negative_unguarded_partials_rejected(self) -> None:
        self.assertFalse(
            is_guarded_subtree_read(SUBTREE / "Ast.hs", 124),
            "definition line carries no read and must be rejected",
        )
        with tempfile.TemporaryDirectory(prefix="hs-jstg-audit-neg-") as tmp:
            probe = Path(tmp) / "Probe.hs"
            probe.write_text(
                "module Probe where\n"
                "grab xs = read xs\n"
                "first xs = head xs\n",
                encoding="utf-8",
            )
            for lineno in (2, 3):
                self.assertFalse(
                    is_guarded_subtree_read(probe, lineno),
                    f"unguarded partial at line {lineno} must be rejected",
                )

    def test_negative_data_catchalls_rejected(self) -> None:
        anchor = SUBTREE / "Model.hs"
        for frag, raw in (
            ("value", "_ -> value"),
            ("Just got", "_ -> Just got"),
            ("Right result", "_ -> Right result"),
        ):
            self.assertFalse(
                is_fail_closed_subtree(anchor, frag, raw),
                f"data-smuggling arm must be rejected: {raw!r}",
            )
        # Precise-constructor and pass-through shapes still pass.
        for frag, raw in (
            ("Nothing", "_ -> Nothing"),
            ("[]", "_ -> []"),
            ("acc", "Just _ -> acc"),
            ("AstString binder bytes'", "Just bytes' -> AstString binder bytes'"),
            (
                "countArgsTotal args counts",
                "AstClosure _ _ _ _ body _ _ -> countExprTotal body counts",
            ),
        ):
            self.assertTrue(
                is_fail_closed_subtree(anchor, frag, raw),
                f"reviewed shape must pass: {raw!r}",
            )

    def test_negative_bogus_note_title_unresolvable(self) -> None:
        defs, _ = lint_notes(SUBTREE / "Ast.hs")
        titles = [d["title"] for d in defs]
        self.assertNotIn("7.7-draft facts that never existed", titles)
        blob = comment_blob(JSTG / "AstCheck.hs")
        refs = [r for r in canonical_refs(blob) if r[0] == "7.7-draft nothing"]
        self.assertEqual(refs, [])

    def test_negative_lowercase_wrapped_yields_no_canonical_ref(self) -> None:
        blob = comment_blob(SUBTREE / "Ast.hs")
        refs = [r for r in canonical_refs(blob) if r[0] == TITLE]
        self.assertEqual(
            refs, [],
            "the known lowercase wrapped residual must not count as canonical",
        )


if __name__ == "__main__":
    unittest.main()


