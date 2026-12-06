#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Unsupported-surface scanner for Haskell package sources (Goals 0016/0026).

Scans .hs, .hsc, .chs, .c, .h, .s, .S, .cmm, and .cabal files and classifies
package implementation surfaces:

  foreign_import_prim  ``foreign import prim`` (incl. multi-line, and the
                       GHCForeignImportPrim / UnliftedFFITypes extensions)
  handwritten_cmm      ``.cmm`` source files or ``cmm-sources`` in .cabal
  private_rts_header   ``#include "Rts.h"`` / ``#include <Rts.h>`` / ``StgClosure``
                       (``#`` and ``include`` may be separated by spaces/tabs)
  private_ghc_api      imports of ``GHC.StgToCmm.*`` or ``GHC.Cmm.*``
  inline_or_external_asm  ``.s`` / ``.S`` assembly files or ``asm-sources``
                       in .cabal (INV-FFI-003)
  ordinary_ffi         ``foreign import ccall`` / ``capi`` / ``stdcall`` /
                       ``javascript`` (incl. multi-line, and the
                       ForeignFunctionInterface / CApiFFI extensions,
                       ``c-sources`` / ``include-dirs`` in .cabal)
  foreign_export       ``foreign export`` callbacks (INV-FFI-002)
  template_haskell     ``{-# LANGUAGE TemplateHaskell #-}`` (incl. combined
                       ``LANGUAGE`` pragmas), ``QuasiQuotes``, ``$()``
                       splices, ``Language.Haskell.TH`` imports
  cpp                  ``{-# LANGUAGE CPP #-}`` (incl. combined pragmas)

For .hs/.hsc/.chs files, Haskell line comments (``-- ...``) and nested
block comments (``{- ... -}``) that are NOT compiler pragmas
(``{-# ... #-}``) and lie outside string literals are stripped BEFORE
scanning, so commented-out FFI tokens do not trigger false positives.
``foreign import ... prim`` detection collapses whitespace across lines
after comment stripping.

Overall package classification (first match wins, in this order):

  unsupported-private-rts  any of foreign_import_prim, handwritten_cmm,
                           private_rts_header, private_ghc_api,
                           inline_or_external_asm
  shim-required            template_haskell, cpp, or foreign_export
                           (TH/CPP staging/sandbox, export callbacks)
  ffi-allowlisted          ordinary_ffi only
  unchanged-pure           none of the above

Library API: scan_source_text(path, text) and scan_directory(root).
CLI: package_surface_scanner.py ROOT [--json OUT]; the CLI exits nonzero
on any fail-closed condition.

Fail-closed: scan_directory raises ValueError when the root does not
exist, is not a directory, yields zero scanned files, or when any
candidate file fails to read (OSError is never swallowed).

All output is deterministic: files walk in sorted order, findings sort by
(file, line, surface, match), and JSON uses sorted keys.
"""
from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path

SCANNED_SUFFIXES = (".hs", ".hsc", ".chs", ".c", ".h", ".s", ".S", ".cmm", ".cabal")

HASKELL_SUFFIXES = frozenset({".hs", ".hsc", ".chs"})

# Whole-text patterns run against the (comment-stripped, for Haskell) text.
# Foreign patterns use \s (which spans newlines) so multi-line declarations
# are detected after comment stripping.
PATTERNS_WHOLE = (
    ("foreign_import_prim", re.compile(r"foreign\s+import\s+(?:\w+\s+)*prim\b")),
    ("ordinary_ffi", re.compile(r"foreign\s+import\s+(?:\w+\s+)*(?:ccall|capi)\b")),
    ("ordinary_ffi", re.compile(r"foreign\s+import\s+(?:\w+\s+)*stdcall\b")),
    ("ordinary_ffi", re.compile(r"foreign\s+import\s+(?:\w+\s+)*javascript\b")),
    ("foreign_export", re.compile(r"foreign\s+export\b")),
    ("private_rts_header", re.compile(r"^[ \t]*#[ \t]*include[ \t]+[\"<]Rts\.h[\">]", re.MULTILINE)),
    ("private_rts_header", re.compile(r"\bStgClosure\b")),
    ("private_ghc_api", re.compile(r"^\s*import\s+GHC\.StgToCmm\.", re.MULTILINE)),
    ("private_ghc_api", re.compile(r"^\s*import\s+GHC\.Cmm\.", re.MULTILINE)),
    ("template_haskell", re.compile(r"\$\(")),
    ("template_haskell", re.compile(r"^\s*import\s+Language\.Haskell\.TH\b", re.MULTILINE)),
)

LANGUAGE_PRAGMA_RE = re.compile(r"\{-#\s*LANGUAGE\s+(.*?)#-\}", re.DOTALL)

# Note [B3 Python Tooling Perf]: the normalizer/splitter/whitespace probes
# below are compiled once. They run per pragma token, per ``.cabal`` entry,
# and per whole-text match (hot loops over every scanned file), so hoisting
# removes one ``re`` compile per token/row/match. Same patterns and call
# shapes, so findings are byte-identical.
_NORM_KEY_RE = re.compile(r"[\s_-]+")
_LIST_SPLIT_RE = re.compile(r"[,\s]+")
_WS_RUN_RE = re.compile(r"\s+")

# Extension token -> surface for tokens inside LANGUAGE pragmas and .cabal
# default-extensions / other-extensions fields.
EXTENSION_SURFACES = {
    "cpp": "cpp",
    "templatehaskell": "template_haskell",
    "quasiquotes": "template_haskell",
    "ghcforeignimportprim": "foreign_import_prim",
    "unliftedffitypes": "foreign_import_prim",
    "foreignfunctioninterface": "ordinary_ffi",
    "capiffi": "ordinary_ffi",
}


def _line_of(text: str, offset: int) -> int:
    """1-based line number of offset in text."""
    return text.count("\n", 0, offset) + 1


def strip_haskell_comments(text: str) -> str:
    """Strip Haskell comments outside strings/pragmas, preserving newlines.

    Removes ``--`` line comments and nested ``{- ... -}`` block comments
    that are not ``{-# ... #-}`` pragmas. String literals (``"..."`` with
    backslash escapes) suppress comment detection. Removed characters are
    replaced with spaces (newlines preserved) so offsets and line numbers
    of the remaining text are unchanged and pragmas stay scannable.
    """
    out = list(text)
    n = len(text)
    i = 0
    in_str = False
    while i < n:
        c = text[i]
        if in_str:
            if c == "\\" and i + 1 < n:
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "'" and i + 2 < n and text[i + 2] == "'" and text[i + 1] != "\\":
            # Simple char literal 'x'; escaped literals handled below.
            i += 3
            continue
        if c == "'" and i + 3 < n and text[i + 1] == "\\" and text[i + 3] == "'":
            i += 4
            continue
        if c == "-" and i + 1 < n and text[i + 1] == "-":
            # Line comment to end of line (outside strings).
            while i < n and text[i] != "\n":
                out[i] = " "
                i += 1
            continue
        if c == "{" and i + 1 < n and text[i + 1] == "-":
            if i + 2 < n and text[i + 2] == "#":
                # Compiler pragma: keep verbatim for LANGUAGE parsing.
                end = text.find("#-}", i + 3)
                if end == -1:
                    i = n
                else:
                    i = end + 3
                continue
            # Nested block comment: blank it, preserving newlines.
            # GHC nested comments only track {- and -} nesting (never " quotes).
            depth = 1
            out[i] = " "
            out[i + 1] = " "
            i += 2
            while i < n and depth > 0:
                if text[i] == "{" and i + 1 < n and text[i + 1] == "-":
                    depth += 1
                    out[i] = " "
                    out[i + 1] = " "
                    i += 2
                    continue
                if text[i] == "-" and i + 1 < n and text[i + 1] == "}":
                    depth -= 1
                    out[i] = " "
                    out[i + 1] = " "
                    i += 2
                    continue
                if text[i] != "\n":
                    out[i] = " "
                i += 1
            continue
        i += 1
    return "".join(out)


def _language_pragma_findings(path: str, text: str) -> list[dict]:
    """Findings for every comma-separated token in LANGUAGE pragmas."""
    findings: list[dict] = []
    for m in LANGUAGE_PRAGMA_RE.finditer(text):
        body = m.group(1)
        lineno = _line_of(text, m.start())
        for token in body.split(","):
            name = token.strip().strip("\"'")
            key = _NORM_KEY_RE.sub("", name).lower()
            surface = EXTENSION_SURFACES.get(key)
            if surface is not None:
                findings.append(
                    {"surface": surface, "file": path, "line": lineno, "match": name}
                )
    return findings


def _cabal_findings(path: str, text: str) -> list[dict]:
    """Findings from .cabal fields: extensions, cmm/c/asm-sources, include-dirs.

    Handles both single-line values (`c-sources: cbits/x.c`) and multi-line
    indented continuation blocks where values sit on subsequent lines with
    strictly greater indentation than the `field:` line.
    """
    findings: list[dict] = []
    entries: list[tuple[int, str, str]] = []
    active_field: tuple[int, int, str, list[str]] | None = None

    def flush() -> None:
        nonlocal active_field
        if active_field is not None:
            lineno, _indent, key, parts = active_field
            entries.append((lineno, key, " ".join(p for p in parts if p)))
            active_field = None

    for lineno, line in enumerate(text.splitlines(), start=1):
        stripped = line.strip()
        if not stripped or stripped.startswith("--"):
            continue
        indent = len(line) - len(line.lstrip())
        if active_field is not None and indent > active_field[1] and ":" not in stripped:
            active_field[3].append(stripped)
            continue
        flush()
        if ":" not in line:
            continue
        field, _, value = line.partition(":")
        key = field.strip().lower()
        active_field = (lineno, indent, key, [value.strip()])
    flush()

    for lineno, key, val in entries:
        if key in ("default-extensions", "other-extensions", "extensions"):
            for token in _LIST_SPLIT_RE.split(val):
                name = token.strip().strip("\"'")
                if not name:
                    continue
                norm = _NORM_KEY_RE.sub("", name).lower()
                surface = EXTENSION_SURFACES.get(norm)
                if surface is not None:
                    findings.append(
                        {"surface": surface, "file": path, "line": lineno, "match": name}
                    )
        elif key == "cmm-sources":
            if val:
                first_tok = _LIST_SPLIT_RE.split(val)[0].strip()
                findings.append(
                    {
                        "surface": "handwritten_cmm",
                        "file": path,
                        "line": lineno,
                        "match": first_tok,
                    }
                )
        elif key in ("c-sources", "include-dirs"):
            if val:
                first_tok = _LIST_SPLIT_RE.split(val)[0].strip()
                findings.append(
                    {
                        "surface": "ordinary_ffi",
                        "file": path,
                        "line": lineno,
                        "match": first_tok,
                    }
                )
        elif key == "asm-sources":
            if val:
                first_tok = _LIST_SPLIT_RE.split(val)[0].strip()
                findings.append(
                    {
                        "surface": "inline_or_external_asm",
                        "file": path,
                        "line": lineno,
                        "match": first_tok,
                    }
                )
    return findings


def scan_source_text(path: str, text: str) -> list[dict]:
    """Scan one source text; return sorted finding dicts."""
    findings: list[dict] = []
    if path.endswith(".cmm"):
        findings.append(
            {"surface": "handwritten_cmm", "file": path, "line": 0, "match": ".cmm source file"}
        )
    if path.endswith(".s") or path.endswith(".S"):
        findings.append(
            {
                "surface": "inline_or_external_asm",
                "file": path,
                "line": 0,
                "match": "assembly source file",
            }
        )
    if path.endswith(".cabal"):
        findings.extend(_cabal_findings(path, text))
        findings.sort(key=lambda f: (f["file"], f["line"], f["surface"], f["match"]))
        return findings
    scannable = strip_haskell_comments(text) if Path(path).suffix in HASKELL_SUFFIXES else text
    if Path(path).suffix in HASKELL_SUFFIXES:
        # LANGUAGE pragma tokens are preserved verbatim by the stripper.
        findings.extend(_language_pragma_findings(path, scannable))
    for surface, pattern in PATTERNS_WHOLE:
        for m in pattern.finditer(scannable):
            match_text = _WS_RUN_RE.sub(" ", m.group(0)).strip()
            findings.append(
                {
                    "surface": surface,
                    "file": path,
                    "line": _line_of(scannable, m.start()),
                    "match": match_text,
                }
            )
    findings.sort(key=lambda f: (f["file"], f["line"], f["surface"], f["match"]))
    return findings


def classify(surfaces: set[str]) -> str:
    """Overall package classification for a set of observed surfaces."""
    if surfaces & {
        "foreign_import_prim",
        "handwritten_cmm",
        "private_rts_header",
        "private_ghc_api",
        "inline_or_external_asm",
    }:
        return "unsupported-private-rts"
    if surfaces & {"template_haskell", "cpp", "foreign_export"}:
        return "shim-required"
    if "ordinary_ffi" in surfaces:
        return "ffi-allowlisted"
    return "unchanged-pure"


def scan_directory(root: str | Path) -> dict:
    """Scan a package directory; return the deterministic report dict.

    Fail-closed: raises ValueError when root does not exist, is not a
    directory, yields zero scanned files, or when any candidate file
    fails to read.
    """
    root_path = Path(root)
    if not root_path.exists():
        raise ValueError(f"scan root does not exist: {root_path}")
    if not root_path.is_dir():
        raise ValueError(f"scan root is not a directory: {root_path}")
    findings: list[dict] = []
    files_scanned = 0
    for path in sorted(root_path.rglob("*")):
        if not path.is_file() or path.suffix not in SCANNED_SUFFIXES:
            continue
        files_scanned += 1
        rel = path.relative_to(root_path).as_posix()
        try:
            text = path.read_text(encoding="utf-8", errors="strict")
        except (OSError, UnicodeDecodeError) as e:
            raise ValueError(f"cannot read candidate file {rel}: {e}") from e
        findings.extend(scan_source_text(rel, text))
    if files_scanned == 0:
        raise ValueError(f"scan root has no scannable files: {root_path}")
    surfaces = sorted({f["surface"] for f in findings})
    by_surface: dict[str, list[str]] = {}
    for surface in surfaces:
        by_surface[surface] = sorted({f["file"] for f in findings if f["surface"] == surface})
    return {
        "root": root_path.as_posix(),
        "files_scanned": files_scanned,
        "classification": classify(set(surfaces)),
        "surfaces": surfaces,
        "by_surface": by_surface,
        "findings": findings,
    }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("root", help="package directory to scan")
    parser.add_argument("--json", dest="json_out", default=None, help="write JSON report to PATH")
    args = parser.parse_args(argv)
    try:
        report = scan_directory(args.root)
    except ValueError as e:
        print(f"package_surface_scanner: error: {e}", file=sys.stderr)
        return 1
    if args.json_out:
        Path(args.json_out).write_text(json.dumps(report, indent=2, sort_keys=True) + "\n")
    print(f"classification: {report['classification']}")
    print(f"files_scanned: {report['files_scanned']}")
    for surface in report["surfaces"]:
        print(f"{surface}: {len(report['by_surface'][surface])} file(s)")
        for path in report["by_surface"][surface]:
            print(f"  {path}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
