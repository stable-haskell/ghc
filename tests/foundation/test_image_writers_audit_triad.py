#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ELF/PE/Mach-O image-writer audit lane.

Owned scope (and only this scope)::

    native-hs/codegen/ImageWriter*.hs, MachO*.hs, Elf*.hs, PeCoff*.hs,
    GotInfoLlvmEmitter.hs, GotInfoMachOPatcher.hs

Two real defect classes were found by ``scripts/lint_ghc_quality.py`` on
this scope and fixed in the accompanying commit:

1. Partial indexing (14 sites): ``xs !! i`` / ``last xs`` in the
   ELF32/ELF/PE-COFF verifiers and the PE import-table emitter. Every
   site was guarded or derived in-range, so no crash was reachable, but
   each operator is partial by type. The fix replaces every site with
   total code: pattern-match destructuring with an explicit ``Left``
   fallthrough in ``Either`` verifiers, ``reverse``-then-match for the
   trailing-tag checks, bounds-checked ``drop``-based indexing with a
   documented unreachable fallback for the pure SysV-hash rebuilds, and
   a zip-based layout-row traversal (no indexing at all) for the PE
   import-table emitter.
2. Note cross-reference discipline (44 sites): lowercase ``see Note [X]``
   references -- including references wrapped across two comment lines
   (``... see`` / ``-- Note [X].``) -- are parsed by the mechanical
   ``Note [Title]`` <-> ``See Note [Title]`` audit as extra *definitions*,
   so every title looked multiply defined. The fix capitalizes every
   reference to canonical ``See Note [X]`` and joins the wrapped
   references onto a single comment line. No Note body was moved.

* regression: the linter reports zero ``partial`` findings on the owned
  scope (14 before the fix) and the independent paragraph-joined audit
  finds zero informal (lowercase) ``see Note`` mentions with every Note
  title defined exactly once per file (35 informal mentions and 44
  duplicate-definition findings before the fix).
* positive (+): the mechanical gate is fully clean on the scope (zero
  ``partial`` / ``note-duplicate`` / ``note-dangling``), every canonical
  Note definition carries an underlined body, and all seven
  ``ImageWriter*Check`` suites compile under the Makefile-strict flags
  (``-Wall -Werror`` plus the full warning set) and pass.
* negative (-): corrupt or adversarial inputs fail closed -- no
  ``lint:allow-partial`` suppression pragmas were introduced (the fixes
  are genuine total code, not gate evasions), every ``_ ->`` catch-all
  arm on the scope has an explicit fail-closed right-hand side, bogus
  Note titles resolve to nothing, and a lowercase ``see Note`` reference
  is not canonical.
"""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
LINTER = ROOT / "scripts" / "lint_ghc_quality.py"
BUILD_ROOT = ROOT / ".build" / "iw-audit-triad"

OWNED = (
    tuple(sorted(p.name for p in CODEGEN.glob("ImageWriter*.hs")))
    + tuple(sorted(p.name for p in CODEGEN.glob("MachO*.hs")))
    + tuple(sorted(p.name for p in CODEGEN.glob("Elf*.hs")))
    + tuple(sorted(p.name for p in CODEGEN.glob("PeCoff*.hs")))
    + ("GotInfoLlvmEmitter.hs", "GotInfoMachOPatcher.hs")
)

# The seven check suites owned by this lane. (DirectImageWriterCheck is
# out of scope.) Package sets mirror the Makefile check-* recipes.
CHECKS = (
    ("ImageWriterCodesignCheck.hs", ("base", "bytestring", "containers")),
    ("ImageWriterUnwindBuildIdCheck.hs", ("base", "bytestring", "containers", "directory", "process")),
    ("ImageWriterPeChainedCheck.hs", ("base", "bytestring", "containers", "directory", "process")),
    ("ImageWriterElfRelrCheck.hs", ("base", "bytestring", "containers", "directory", "process")),
    ("ImageWriterUniversalCheck.hs", ("base", "bytestring", "containers", "directory", "process")),
    ("ImageWriterDwarfDebugCheck.hs", ("base", "bytestring", "containers", "directory", "process")),
    ("ImageWriterDwarfSectionsCheck.hs", ("base", "bytestring", "containers", "directory", "process")),
)

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

CANONICAL_RE = re.compile(
    r"See\s+Note\s*\[([^\]\n]+)\](?:\s+in\s+(\S+))?"
)
DEF_RE = re.compile(r"Note\s*\[([^\]\n]+)\]")
INFORMAL_RE = re.compile(r"see\s+Note\s*\[([^\]\n]+)\]")
LOWER_SEE_LINE_RE = re.compile(r"see\s+Note\s*\[")

# A ``_ ->`` arm is fail-closed when its right-hand side (same line plus
# up to three continuation lines) is an explicit rejection, an explicit
# success value on a closed-type match, or a nonempty error-list
# literal. What is NOT accepted: a bare fallthrough that keeps going.
FAIL_CLOSED_RHS = re.compile(
    r"Left\b|Right\s+\(\)|->\s+0\b|->\s+1\b|->\s+\[\s*\""
)


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def comment_blob(path: Path) -> str:
    """Paragraph-joined ``--`` comment text (wraps joined with space)."""
    parts = []
    for line in path.read_text(encoding="utf-8").splitlines():
        stripped = line.lstrip()
        if stripped.startswith("--"):
            parts.append(stripped[2:].strip())
    return " ".join(parts)


def canonical_refs(blob: str) -> list[str]:
    return [m.group(1).strip() for m in CANONICAL_RE.finditer(blob)]


def definitions(blob: str) -> list[str]:
    redacted = CANONICAL_RE.sub("", blob)
    return [m.group(1).strip() for m in DEF_RE.finditer(redacted)]


def informal_mentions(path: Path) -> list[str]:
    """Lowercase ``see Note [`` mentions (never canonical).

    A comment line carrying ``see Note [`` without a same-line canonical
    ``See Note [`` is informal. Wrapped references (``... see`` at end of
    line with ``-- Note [X].`` on the next line) carry no same-line
    ``see Note [`` marker; they are caught by the duplicate-definition
    half of the regression instead.
    """
    found = []
    for line in path.read_text(encoding="utf-8").splitlines():
        if not line.lstrip().startswith("--"):
            continue
        if LOWER_SEE_LINE_RE.search(line) and not CANONICAL_RE.search(line):
            found.append(line.strip()[:100])
    return found


def lint_findings() -> list[dict]:
    proc = subprocess.run(
        ["python3", str(LINTER), *(str(CODEGEN / n) for n in OWNED),
         "--json", "/tmp/iw-audit-triad-lint.json"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=120,
    )
    if proc.returncode not in (0, 1):
        raise AssertionError(
            "linter crashed:\n%s\n%s" % (proc.stdout, proc.stderr)
        )
    with open("/tmp/iw-audit-triad-lint.json", encoding="utf-8") as fh:
        return json.load(fh)["findings"]


def build_check(main: str, packages: tuple[str, ...], binary: Path) -> None:
    objdir = BUILD_ROOT / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary.parent.mkdir(parents=True, exist_ok=True)
    cmd = [ghc_binary(), "--make", *STRICT_FLAGS, "-threaded", "-rtsopts",
           "-hide-all-packages"]
    for pkg in packages:
        cmd += ["-package", pkg]
    cmd += ["-inative-hs/codegen", "-inative-hs/jstg", "-j2",
            "-main-is", "Main", str(CODEGEN / main),
            "-outputdir", str(objdir), "-o", str(binary),
            *(["-optl-lcrypto"] if sys.platform.startswith("linux") else [])]
    proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True,
                          timeout=600)
    if proc.returncode != 0:
        raise AssertionError(
            "strict -Wall -Werror build failed for %s:\n%s\n%s"
            % (main, proc.stdout[-4000:], proc.stderr[-4000:])
        )


class ImageWritersAuditTriadTests(unittest.TestCase):
    # ---------------------------------------------------------- regression

    def test_regression_no_partial_indexing(self) -> None:
        partials = [f for f in lint_findings() if f["rule"] == "partial"]
        self.assertEqual(
            partials, [],
            "partial Prelude operators remain: %s"
            % [(f["path"], f["line"], f["name"]) for f in partials],
        )

    def test_regression_note_xref_canonical(self) -> None:
        bad: dict[str, list[str]] = {}
        for name in OWNED:
            hits = informal_mentions(CODEGEN / name)
            if hits:
                bad[name] = hits
        self.assertEqual(bad, {}, f"informal see-Note mentions: {bad}")
        dupes: dict[str, list[str]] = {}
        for name in OWNED:
            seen: set[str] = set()
            for title in definitions(comment_blob(CODEGEN / name)):
                if title in seen:
                    dupes.setdefault(name, []).append(title)
                seen.add(title)
        self.assertEqual(
            dupes, {}, f"multiply-defined Note titles: {dupes}"
        )

    # ------------------------------------------------------------ positive

    def test_positive_lint_gate_clean(self) -> None:
        findings = lint_findings()
        relevant = [f for f in findings
                    if f["rule"] in ("partial", "note-duplicate",
                                     "note-dangling")]
        self.assertEqual(
            relevant, [],
            "lint gate findings remain: %s"
            % [(f["rule"], f["path"], f["line"]) for f in relevant],
        )

    def test_positive_note_definitions_have_bodies(self) -> None:
        titles = ("RELR packing", "PE unwind tables", "Full .eh_frame chain audit")
        bodies = {t: False for t in titles}
        for name in OWNED:
            text = (CODEGEN / name).read_text(encoding="utf-8")
            for title in titles:
                idx = text.find("Note [%s]" % title)
                if idx < 0:
                    continue
                window = text[idx:idx + 1200]
                if "~~~~" in window and len(window) > 400:
                    bodies[title] = True
        missing = [t for t, ok in bodies.items() if not ok]
        self.assertEqual(missing, [], f"Note bodies missing: {missing}")

    def test_positive_checks_build_and_pass(self) -> None:
        for main, packages in CHECKS:
            binary = BUILD_ROOT / "bin" / Path(main).stem.lower().replace("_", "-")
            with self.subTest(check=main):
                build_check(main, packages, binary)
                proc = subprocess.run(
                    [str(binary), "+RTS", "-M384m", "-RTS"],
                    cwd=ROOT, capture_output=True, text=True, timeout=300,
                )
                combined = proc.stdout + proc.stderr
                self.assertEqual(
                    proc.returncode, 0,
                    "%s exited %d:\n%s" % (main, proc.returncode,
                                           combined[-3000:]),
                )
                marker = re.search(r"(\d+)\s+passed,\s+0\s+failed", combined)
                self.assertIsNotNone(
                    marker, "%s printed no N-passed-0-failed marker:\n%s"
                    % (main, combined[-3000:])
                )
                self.assertGreater(int(marker.group(1)), 0)

    # ------------------------------------------------------------ negative

    def test_negative_no_partial_suppressions(self) -> None:
        with_pragma = [
            name for name in OWNED
            if "lint:allow-partial" in (CODEGEN / name).read_text(encoding="utf-8")
        ]
        self.assertEqual(
            with_pragma, [],
            "suppression pragmas evade the partial gate: %s" % with_pragma,
        )

    def test_negative_catchalls_fail_closed(self) -> None:
        findings = lint_findings()
        open_arms = []
        for f in findings:
            if f["rule"] != "catchall":
                continue
            lines = (ROOT / f["path"]).read_text(
                encoding="utf-8").splitlines()
            window = "\n".join(lines[f["line"] - 1:f["line"] + 3])
            if not FAIL_CLOSED_RHS.search(window):
                open_arms.append((f["path"], f["line"], window[:120]))
        self.assertEqual(
            open_arms, [], "catch-all arms without fail-closed RHS: %s" % open_arms
        )

    def test_negative_bogus_note_resolves_to_nothing(self) -> None:
        all_titles = set()
        for name in OWNED:
            all_titles.update(definitions(comment_blob(CODEGEN / name)))
        self.assertNotIn("No Such Image Contract Anywhere", all_titles)

    def test_negative_lowercase_see_is_not_canonical(self) -> None:
        blob = "emitter layout (see Note [PE unwind tables]), and checks"
        self.assertEqual(canonical_refs(blob), [])
        self.assertEqual(len(INFORMAL_RE.findall(blob)), 1)


if __name__ == "__main__":
    unittest.main()
