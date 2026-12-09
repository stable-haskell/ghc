# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Deterministic flag-sprawl audit for ``-Dghcjvm.*``, ``GHC_*`` env, and driver flags.

Implements the "Flag Sprawl Audit & Branch Simplification" cleanup pass
(``TODO.md`` lines 513-516): scans the repository for every real system
property, environment toggle, and compiler/codegen flag, computes exact
ground-truth metrics (defining files and lines, defaults, production read
counts versus test reference counts), classifies each toggle into one of
four actionable buckets, and guards the classification against drift.
Trailing-dot namespace prefixes (Java package/class prefixes in
``startsWith``/``Class.forName`` position, script ``-Dghcjvm.<area>.``
prefix placeholders) name no concrete toggle and are excluded outright.

Only the Python standard library is used.  All output is deterministic:
files are walked in sorted order, matches are recorded in file order, and
the registry and report contain no timestamps.

Usage::

    python3 scripts/audit_flag_sprawl.py --check   # verify registry is in sync
    python3 scripts/audit_flag_sprawl.py --write   # regenerate registry + report
"""

from __future__ import annotations

import argparse
import json
import os
import re
import sys
import tempfile
from dataclasses import dataclass, field
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]

SCAN_DIRS = ("jvm", "native-hs", "scripts", "tests")
SCAN_FILES = ("Makefile",)
EXCLUDE_DIRS = frozenset(
    {
        ".git",
        ".worktrees",
        ".build",
        "target",
        "oracle",
        "agent-scratch",
        "__pycache__",
        ".gradle",
        "node_modules",
    }
)

REGISTRY_REL = Path("docs/reports/flag-sprawl-registry.json")
REPORT_REL = Path("docs/reports/FLAG-SPRAWL-AUDIT.md")
# The auditor itself is excluded from the scan: its own patterns, curated
# tables, and report template mention flag names that are not product ground
# truth.  Every other file under scripts/ is scanned as production side.
SELF_REL = Path("scripts/audit_flag_sprawl.py")

# (kind, name) buckets.  ``kind`` is one of "sysprop", "env", "compiler-flag".
BUCKETS = ("keep-user", "keep-diagnostic", "retire-commit-default", "retire-dead")

# Dead-entry pruning (w263b-02): env/sysprop names with zero production
# occurrences (no production read, mention, set, or override) are test-only
# phantoms, not product flags, and are pruned from the inventory instead of
# accumulating as retire-dead registry rows.  ``classify`` is unchanged (its
# retire-dead verdict still describes such a flag when called directly);
# compiler flags keep their test-only rows because they are the driver
# contract, and any flag with a production occurrence stays inventoried.
PRUNED_DEAD_KINDS = frozenset({"env", "sysprop"})

# ---------------------------------------------------------------------------
# Occurrence model
# ---------------------------------------------------------------------------


@dataclass
class Occurrence:
    path: str  # repo-relative posix path
    line: int
    role: str  # "read" | "mention" | "override" | "set"
    exact: bool  # False for namespace-prefix placeholders (e.g. "-Dghcjvm.codegen.")
    detail: str = ""  # accessor, default literal, or flag value


@dataclass
class Flag:
    kind: str
    name: str
    occurrences: list = field(default_factory=list)

    def prod_occs(self):
        return [o for o in self.occurrences if side_of(o.path) == "prod"]

    def test_occs(self):
        return [o for o in self.occurrences if side_of(o.path) == "test"]

    def prod_reads(self):
        return [o for o in self.occurrences if side_of(o.path) == "prod" and o.role == "read"]

    def prod_mentions(self):
        return [
            o for o in self.occurrences if side_of(o.path) == "prod" and o.role == "mention"
        ]

    def test_refs(self):
        return [o for o in self.occurrences if side_of(o.path) == "test"]

    def overrides(self):
        return [o for o in self.occurrences if o.role in ("override", "set")]


def side_of(rel: str) -> str:
    """Classify a repo-relative path as production ("prod"), test ("test"), or other."""
    if rel == "Makefile" or rel.startswith("tests/"):
        return "test"
    if rel.startswith("jvm/"):
        segments = rel.split("/")
        if "test" in segments:
            return "test"
        return "prod"
    if rel.startswith("native-hs/") or rel.startswith("scripts/"):
        return "prod"
    return "other"


def _excluded(rel_parts: tuple) -> bool:
    for part in rel_parts:
        if part in EXCLUDE_DIRS or part.startswith("dist"):
            return True
    return False


# ---------------------------------------------------------------------------
# Extraction patterns
# ---------------------------------------------------------------------------

SYSPROP_CALL_RE = re.compile(
    r"(?P<acc>Boolean\.getBoolean|System\.getProperty"
    r"|Integer\.getInteger|Long\.getLong)"
    r'\s*\(\s*"(?P<name>ghcjvm\.[A-Za-z0-9_.]+)"'
    r"(?P<rest>\s*,[^)]*)?\)"
)
SYSPROP_PARSE_RE = re.compile(
    r"Boolean\.parseBoolean\s*\(\s*System\.getProperty"
    r'\s*\(\s*"(?P<name>ghcjvm\.[A-Za-z0-9_.]+)"'
    r"(?P<rest>\s*,[^)]*)?\)"
)
SYSPROP_LIT_RE = re.compile(r'"(?P<name>ghcjvm\.[A-Za-z0-9_.]+\.?)\"')
SYSPROP_SET_LIT_RE = re.compile(
    r"System\.setProperty\s*\(\s*\"(?P<name>ghcjvm\.[A-Za-z0-9_.]+)\""
    r"(?P<rest>\s*,[^)]*)?\)"
)
SYSPROP_CLEAR_LIT_RE = re.compile(
    r"System\.clearProperty\s*\(\s*\"(?P<name>ghcjvm\.[A-Za-z0-9_.]+)\"\s*\)"
)
SYSPROP_REMOVE_LIT_RE = re.compile(
    r"System\.getProperties\s*\(\s*\)\s*\.\s*remove\s*"
    r"\(\s*\"(?P<name>ghcjvm\.[A-Za-z0-9_.]+)\"\s*\)"
)
# Identifier (constant-reference) forms.  The referenced constant is resolved
# through the repo-wide ``static final String`` table built by
# ``collect_java_property_constants`` (same-file unqualified ``PROPERTY`` or
# class-qualified ``ClassName.PROPERTY``); an unresolvable identifier (method
# parameter, local alias, unknown name) never invents a flag.
CONST_REF = r"[A-Za-z_][A-Za-z0-9_]*(?:\.[A-Za-z_][A-Za-z0-9_]*)*"
SYSPROP_CONST_CALL_RE = re.compile(
    r"(?P<acc>Boolean\.getBoolean|System\.getProperty"
    r"|Integer\.getInteger|Long\.getLong)"
    r"\s*\(\s*(?P<ref>" + CONST_REF + r")"
    r"(?P<rest>\s*,[^)]*)?\)"
)
SYSPROP_CONST_PARSE_RE = re.compile(
    r"Boolean\.parseBoolean\s*\(\s*System\.getProperty"
    r"\s*\(\s*(?P<ref>" + CONST_REF + r")"
    r"(?P<rest>\s*,[^)]*)?\)"
)
SYSPROP_CONST_SET_RE = re.compile(
    r"System\.setProperty\s*\(\s*(?P<ref>" + CONST_REF + r")\s*,"
)
SYSPROP_CONST_CLEAR_RE = re.compile(
    r"System\.clearProperty\s*\(\s*(?P<ref>" + CONST_REF + r")\s*\)"
)
SYSPROP_CONST_REMOVE_RE = re.compile(
    r"System\.getProperties\s*\(\s*\)\s*\.\s*remove\s*"
    r"\(\s*(?P<ref>" + CONST_REF + r")\s*\)"
)
DASHD_CONST_RE = re.compile(r"\"-D\"\s*\+\s*(?P<ref>" + CONST_REF + r")")
# Java `static final String <IDENT> = "ghcjvm..."` property-constant fields.
# Both declaration orders are accepted; arrays (`String[]`) never match.
CONST_DEF_RE = re.compile(
    r"\b(?:static\s+final|final\s+static)\s+String\s+"
    r"(?P<ident>[A-Za-z_][A-Za-z0-9_]*)\s*=\s*"
    r"\"(?P<name>ghcjvm\.[A-Za-z0-9_.]+)\"\s*;"
)
TYPE_DECL_RE = re.compile(
    r"^\s*(?:(?:public|protected|private|static|final|abstract|sealed|strictfp)\s+)*"
    r"(?:class|interface|enum|@interface|record)\s+"
    r"(?P<type>[A-Za-z_][A-Za-z0-9_]*)",
    re.MULTILINE,
)
CONST_TOKEN_RE = re.compile(CONST_REF)
JAVA_STRING_LIT_RE = re.compile(r"\"(?:[^\"\\\n]|\\.)*\"")
CLI_FLAG_RE = re.compile(
    r"-D(?P<name>ghcjvm\.[A-Za-z0-9_]+(?:\.[A-Za-z0-9_]+)*\.?)"
    r"(?P<val>=[^\s\"'`,;\\)]*)?"
)
DEFAULT_LIT_RE = re.compile(r'^\s*,\s*(?P<lit>"(?:[^"\\]|\\.)*"|[^\s,]+)')
# Precompiled (was an inline re.match inside the per-line scan loop).
SETPROP_VAL_RE = re.compile(r'^\s*,\s*"((?:[^"\\]|\\.)*)"')

ENV_GET_RES = [
    re.compile(r'System\.getenv\(\s*"(?P<name>GHC_[A-Z0-9_]+)"\s*\)'),
    re.compile(r'\.getOrDefault\(\s*"(?P<name>GHC_[A-Z0-9_]+)"(?P<rest>\s*,[^)]*)?\)'),
    re.compile(r'lookupEnv\s+"(?P<name>GHC_[A-Z0-9_]+)"'),
    re.compile(r'getEnv\s+"(?P<name>GHC_[A-Z0-9_]+)"'),
    re.compile(
        r'os\.environ(?:\.get)?\(\s*["\'](?P<name>GHC_[A-Z0-9_]+)["\']'
        r"(?P<rest>\s*,[^)]*)?\)"
    ),
    re.compile(r'os\.getenv\(\s*["\'](?P<name>GHC_[A-Z0-9_]+)["\'](?P<rest>\s*,[^)]*)?\)'),
    re.compile(r'os\.environ\s*\[\s*["\'](?P<name>GHC_[A-Z0-9_]+)["\']\s*\]'),
]
ENV_SET_RES = [
    re.compile(r'os\.environ\s*\[\s*["\'](?P<name>GHC_[A-Z0-9_]+)["\']\s*\]\s*='),
    re.compile(r'os\.environ\.pop\(\s*["\'](?P<name>GHC_[A-Z0-9_]+)["\']'),
    re.compile(r'setEnv\s+"(?P<name>GHC_[A-Z0-9_]+)"'),
    re.compile(r"^[A-Za-z_ ]*export\s+(?P<name>GHC_[A-Z0-9_]+)=(?!=)"),
    re.compile(r"^\s*(?P<name>GHC_[A-Z0-9_]+)\s*[:?+]?=(?!=)"),
    re.compile(r"ifdef\s+(?P<name>GHC_[A-Z0-9_]+)"),
    re.compile(r"ifndef\s+(?P<name>GHC_[A-Z0-9_]+)"),
]
ENV_MENTION_RE = re.compile(r"\b(?P<name>GHC_[A-Z][A-Z0-9_]*)\b")
ENV_SHELL_REF_RE = re.compile(
    r"\$(?:\{(?P<n1>GHC_[A-Z0-9_]+)[^}]*\}|(?P<n2>GHC_[A-Z0-9_]+))"
)

COMPILER_RES = [
    ("flag", re.compile(r"(?<![A-Za-z0-9_-])-fjvm-(?P<sfx>[A-Za-z0-9_.-]+)(?P<fval>=[^\s\"'`,;\\)]*)?")),
    ("flag", re.compile(r"(?<![A-Za-z0-9_-])-fclr-(?P<sfx>[A-Za-z0-9_.-]+)(?P<fval>=[^\s\"'`,;\\)]*)?")),
    ("flag", re.compile(r"(?<![A-Za-z0-9_-])--link-mode(?P<sfx>=[^\s\"'`,;\\)]*)?")),
    ("flag", re.compile(r"(?<![A-Za-z0-9_-])--opt-mstg(?P<sfx>[A-Za-z0-9_=.-]*)")),
    ("flag", re.compile(r"(?<![A-Za-z0-9_-])-dmstg-(?P<sfx>[A-Za-z0-9_-]+)")),
    ("flag", re.compile(r"(?<![A-Za-z0-9_-])-optjvm(?P<sfx>=[^\s\"'`,;\\)]*)?")),
    ("flag", re.compile(r"(?<![A-Za-z0-9_-])-optclr(?P<sfx>=[^\s\"'`,;\\)]*)?")),
    (
        "flag",
        re.compile(r"(?<![A-Za-z0-9_-])-fno-jvm-launcher(?![A-Za-z0-9_-])"),
    ),
    (
        "flag",
        re.compile(r"(?<![A-Za-z0-9_-])--pure-jvm-backend(?![A-Za-z0-9_-])"),
    ),
]
COMPILER_BASE = ("-fjvm-", "-fclr-", "--link-mode", "--opt-mstg", "-dmstg-", "-optjvm", "-optclr", "--pure-jvm-backend")

HOT_PATH_RES = [
    re.compile(r"/rts/src/"),
    re.compile(r"Codegen"),
    re.compile(r"Thunk"),
    re.compile(r"Closure"),
    re.compile(r"/compiler/src/"),
    re.compile(r"PAP"),
    re.compile(r"Stg"),
]


def _is_property_name(name: str) -> bool:
    """True when every dot-segment after ``ghcjvm`` starts lowercase.

    Real ``ghcjvm.*`` toggles use lowercase-led segments (``fastRuntime``,
    ``codegen.tmc``, ``rts.directThunkForce``); ``ghcjvm.compiler.Foo`` style
    strings are Java class names, not system properties.
    """
    if not name.startswith("ghcjvm."):
        return False
    segments = name.split(".")[1:]
    if not segments or not all(segments):
        return False
    return all(seg[0].islower() for seg in segments)


def _strip_quotes(lit: str) -> str:
    lit = lit.strip()
    if len(lit) >= 2 and lit[0] == '"' and lit[-1] == '"':
        return lit[1:-1]
    return lit


def _default_for_call(acc: str, rest: str | None) -> str:
    if rest:
        m = DEFAULT_LIT_RE.match(rest)
        if m:
            return _strip_quotes(m.group("lit"))
        return rest.strip().lstrip(",").strip()
    if acc == "Boolean.getBoolean":
        return "false"
    return "unset"


# ---------------------------------------------------------------------------
# Scanning
# ---------------------------------------------------------------------------


def iter_scan_files(root: Path):
    """Yield repo-relative file paths to scan, in deterministic sorted order."""
    rels: list[str] = []
    for sub in SCAN_DIRS:
        base = root / sub
        if not base.is_dir():
            continue
        for dirpath, dirnames, filenames in os.walk(base):
            dirnames[:] = sorted(
                d
                for d in dirnames
                if d not in EXCLUDE_DIRS and not d.startswith("dist")
            )
            for fn in sorted(filenames):
                full = Path(dirpath) / fn
                rel = full.relative_to(root).as_posix()
                if _excluded(Path(rel).parts):
                    continue
                rels.append(rel)
    for name in SCAN_FILES:
        if (root / name).is_file():
            rels.append(name)
    rels = [r for r in rels if Path(r) != SELF_REL]
    return sorted(set(rels))


def _decode_lines(raw: bytes, rel: str | None = None) -> list[str] | None:
    """Decode cached raw bytes with the scan prefilter (no disk I/O)."""
    if b"\x00" in raw:
        return None
    # File-level prefilter: skip files that cannot contain any toggle. This is
    # purely a speed optimization; the line dispatch below decides everything.
    # Java files that only reference a `static final String` property constant
    # (`RefusalHistogram.PROPERTY`) without spelling the literal still count.
    is_java = rel is not None and rel.endswith(".java")
    if not (
        b"ghcjvm" in raw
        or b"GHC_" in raw
        or b"-fjvm" in raw
        or b"-fclr" in raw
        or b"--link-mode" in raw
        or b"--opt-mstg" in raw
        or b"-dmstg" in raw
        or b"optjvm" in raw
        or b"optclr" in raw
        or b"--pure-jvm-backend" in raw
        or (is_java and (b"PROP" in raw or b"MARKER" in raw))
    ):
        return []
    return raw.decode("utf-8", errors="replace").splitlines()


def _read_lines(path: Path, rel: str | None = None) -> list[str] | None:
    try:
        raw = path.read_bytes()
    except OSError:
        return None
    return _decode_lines(raw, rel)


def _line_kinds(line: str) -> tuple[bool, bool, bool]:
    """Cheap dispatch: which pattern families can match this line."""
    has_prop = "ghcjvm" in line
    has_env = "GHC_" in line
    has_flag = (
        "-fjvm" in line
        or "-fclr" in line
        or "--link-mode" in line
        or "--opt-mstg" in line
        or "-dmstg" in line
        or "optjvm" in line
        or "optclr" in line
        or "--pure-jvm-backend" in line
    )
    return has_prop, has_env, has_flag


def _compiler_name(prefix: str, match: re.Match) -> tuple[str, str]:
    if prefix in ("-fjvm-", "-fclr-"):
        sfx = (match.group("sfx") or "").rstrip(".-")
        name = prefix.rstrip("-") + "-" + sfx
        val = (match.group("fval") or "").lstrip("=")
        return name, val
    text = match.group(0)
    if "=" in text:
        base, val = text.split("=", 1)
        return base, val
    return text, ""


def collect_java_property_constants(
    root: Path, rels: list[str], raw_cache: dict[str, bytes | None] | None = None
) -> tuple[dict[tuple[str, str], str], dict[tuple[str, str], str]]:
    """Map Java property-constant fields to their ``ghcjvm.*`` flag names.

    Scans every scanned ``*.java`` file for ``static final String <IDENT> =
    "ghcjvm..."`` fields.  Returns ``(by_file, by_qual)`` where ``by_file``
    maps ``(rel, IDENT)`` (same-file unqualified use) and ``by_qual`` maps
    ``(Qualifier, IDENT)`` (``ClassName.IDENT`` use; the qualifier is the
    defining file's stem plus every top-level type declared in it) to the
    flag name.  A key with conflicting values across the repo maps to no
    flag (fail closed: the reference is left uncounted).  Values that are
    not real toggles (Java class names, non-``ghcjvm`` strings) never enter
    the table.  When ``raw_cache`` is given, every successfully read file's
    bytes are stored (``None`` on read failure) so the later line scan
    decodes from memory instead of re-reading the file from disk.
    """
    by_file: dict[tuple[str, str], str | None] = {}
    by_qual: dict[tuple[str, str], str | None] = {}

    def put(table: dict, key: tuple[str, str], name: str) -> None:
        if key in table:
            if table[key] != name:
                table[key] = None  # conflicting definitions: unresolvable
        else:
            table[key] = name

    for rel in rels:
        if not rel.endswith(".java"):
            continue
        try:
            raw = (root / rel).read_bytes()
        except OSError:
            if raw_cache is not None:
                raw_cache[rel] = None
            continue
        if raw_cache is not None:
            raw_cache[rel] = raw
        if b"\x00" in raw or b"ghcjvm" not in raw:
            continue
        text = raw.decode("utf-8", errors="replace")
        quals = {Path(rel).stem}
        quals.update(m.group("type") for m in TYPE_DECL_RE.finditer(text))
        for m in CONST_DEF_RE.finditer(text):
            if m.group("name").endswith("."):
                continue  # namespace-prefix stem, never a concrete toggle
            name = m.group("name")
            if not name or name == "ghcjvm":
                continue
            if not _is_property_name(name):
                continue
            ident = m.group("ident")
            put(by_file, (rel, ident), name)
            for q in quals:
                put(by_qual, (q, ident), name)
    drop = lambda table: {k: v for k, v in table.items() if v is not None}
    return drop(by_file), drop(by_qual)


def _resolve_const_ref(
    token: str,
    rel: str,
    by_file: dict[tuple[str, str], str],
    by_qual: dict[tuple[str, str], str],
) -> str | None:
    """Resolve ``IDENT`` / ``Class.IDENT`` to a flag name, else None."""
    token = token.strip()
    if not token:
        return None
    if "." in token:
        head, ident = token.rsplit(".", 1)
        cands = set()
        v = by_qual.get((head, ident))
        if v is not None:
            cands.add(v)
        short = head.split(".")[-1]
        if short != head:
            v2 = by_qual.get((short, ident))
            if v2 is not None:
                cands.add(v2)
        if len(cands) == 1:
            return cands.pop()
        return None
    return by_file.get((rel, token))


# Python `UPPER = "GHC_..."` env-constant fields.  Single-line simple and
# tuple-of-literals forms, plus `ALIAS = OTHER_CONST` chains resolved to a
# fixpoint.  Definitions that span lines, hold non-string elements, or
# disagree on one name fail closed (the name keeps today's literal-only
# mention accounting instead of inventing reads).
PY_CONST_SIMPLE_RE = re.compile(
    r"^\s*(?P<ident>_?[A-Z][A-Z0-9_]*)\s*(?::\s*[^=]+)?=\s*"
    r"\"(?P<name>GHC_[A-Z0-9_]+)\"\s*(?:#.*)?$"
)
PY_CONST_TUPLE_RE = re.compile(
    r"^\s*(?P<ident>_?[A-Z][A-Z0-9_]*)\s*(?::\s*[^=]+)?=\s*"
    r"\((?P<body>[^()#]*)\)\s*(?:#.*)?$"
)
PY_CONST_ALIAS_RE = re.compile(
    r"^\s*(?P<ident>_?[A-Z][A-Z0-9_]*)\s*=\s*"
    r"(?P<other>_?[A-Z][A-Z0-9_]*)\s*(?:#.*)?$"
)
PY_TUPLE_LIT_RE = re.compile(r"\"(?P<name>GHC_[A-Z0-9_]+)\"")
# `for <var> in <TUPLE_CONST>:` loop aliases (e.g. `for key in USE_VARS:`).
# One loop variable routinely iterates several different constants in one
# file, so aliases are indent-scoped intervals, never file-scoped names.
PY_FOR_ALIAS_RE = re.compile(
    r"^(?P<indent>\s*)for\s+(?P<var>[a-z_][A-Za-z0-9_]*)\s+in\s+"
    r"(?P<ident>_?[A-Z][A-Z0-9_]*)\s*:"
)
# Accessor-position uses of a constant/alias (read vs set mirrors the
# literal ENV_GET_RES / ENV_SET_RES role split).
PY_CONST_GET_RE = re.compile(
    r"\.get\(\s*(?P<ref>[A-Za-z_][A-Za-z0-9_]*)\s*(?P<rest>,[^)]*)?\)"
)
PY_CONST_POP_RE = re.compile(
    r"\.pop\(\s*(?P<ref>[A-Za-z_][A-Za-z0-9_]*)\s*(?P<rest>,[^)]*)?\)"
)
PY_CONST_SETDEFAULT_RE = re.compile(
    r"\.setdefault\(\s*(?P<ref>[A-Za-z_][A-Za-z0-9_]*)\s*,"
)
# Subscript position: stores resolve on any receiver (every observed
# `MAP[CONST] = ...` shapes an env map), but reads mirror the literal
# `os.environ["LIT"]` rule and resolve only on `os.environ` itself, so
# indexing a non-env mapping with a constant (e.g. an inventory lookup
# `by_name[CONST]` in a test) degrades to a mention instead of a read.
PY_CONST_SUBSCRIPT_RE = re.compile(
    r"(?P<obj>[A-Za-z_][A-Za-z0-9_.]*)\s*"
    r"\[\s*(?P<ref>[A-Za-z_][A-Za-z0-9_]*)\s*\](?P<eq>\s*=(?!=))?"
)
PY_CONST_TOKEN_RE = re.compile(r"\b_?[A-Z][A-Z0-9_]*\b")
PY_STRING_LIT_RE = re.compile(r"\"(?:[^\"\\]|\\.)*\"|'(?:[^'\\]|\\.)*'")


def _valid_env_name(name: str) -> bool:
    """Mirror the fail-closed exclusions in the per-line ``add`` gate."""
    return not (
        name.endswith("_") or name == "GHC_JVM" or name.startswith("GHC_PATHS_")
    )


def collect_python_env_constants(
    root: Path, rels: list[str], raw_cache: dict[str, bytes | None] | None = None
) -> tuple[dict[tuple[str, str], tuple], dict[tuple[str, str], list]]:
    """Map Python env-constant fields to their ``GHC_*`` flag names.

    Scans every scanned ``*.py`` file for ``IDENT = "GHC..."`` and
    ``IDENT = ("GHC_A", "GHC_B", ...)`` fields plus ``IDENT = OTHER``
    alias chains.  Returns ``(by_file, loop_alias)`` where ``by_file``
    maps ``(rel, IDENT)`` to the tuple of flag names and ``loop_alias``
    maps ``(rel, var)`` to a list of ``(start, end, names)`` indent
    intervals: one ``for <var> in <TUPLE_CONST>:`` loop binds ``var``
    from the line after the ``for`` up to (excluding) the first
    subsequent non-blank, non-comment line at or below the ``for``
    indent.  The same variable iterating several constants yields
    disjoint intervals; uses on the ``for`` line itself (single-line
    loops) resolve too.  A name with conflicting values in one file
    maps to no flag, and aliases whose collection never resolves stay
    invisible.  Names are file-scoped (one Python module cannot rebind
    another's field, the same convention as the Java pass where only
    same-file unqualified or class-qualified references resolve), so
    the same name with different values in different files resolves
    file-locally instead of poisoning either file.  ``raw_cache`` is
    filled exactly like the Java pass so the later line scan decodes
    from memory.
    """
    by_file: dict[tuple[str, str], tuple | None] = {}
    loop_intervals: dict[tuple[str, str], list] = {}

    def put(table: dict, key: tuple[str, str], names: tuple) -> None:
        if key in table:
            if table[key] != names:
                table[key] = None  # conflicting definitions: unresolvable
        else:
            table[key] = names

    def is_code(line: str) -> bool:
        stripped = line.strip()
        return bool(stripped) and not stripped.startswith("#")

    pending_alias: list[tuple[str, str, str]] = []  # (rel, ident, other)
    pending_for: list[tuple[str, str, int, int, str]] = []  # (rel, var, lineno, indent, ident)
    for rel in rels:
        if not rel.endswith(".py"):
            continue
        try:
            raw = (root / rel).read_bytes()
        except OSError:
            if raw_cache is not None:
                raw_cache[rel] = None
            continue
        if raw_cache is not None:
            raw_cache[rel] = raw
        if b"\x00" in raw or b"GHC_" not in raw:
            continue
        decoded = raw.decode("utf-8", errors="replace").splitlines()
        for lineno, line in enumerate(decoded, start=1):
            m = PY_CONST_SIMPLE_RE.match(line)
            if m:
                if _valid_env_name(m.group("name")) and m.group("name") != "GHC_JVM":
                    put(by_file, (rel, m.group("ident")), (m.group("name"),))
                continue
            m = PY_CONST_TUPLE_RE.match(line)
            if m:
                names = tuple(
                    n.group("name")
                    for n in PY_TUPLE_LIT_RE.finditer(m.group("body"))
                    if _valid_env_name(n.group("name"))
                )
                rest = PY_TUPLE_LIT_RE.sub("", m.group("body"))
                if names and not rest.replace(",", "").strip():
                    put(by_file, (rel, m.group("ident")), names)
                continue
            m = PY_FOR_ALIAS_RE.match(line)
            if m:
                indent = len(m.group("indent").replace("\t", "        "))
                pending_for.append(
                    (rel, m.group("var"), lineno, indent, m.group("ident"))
                )
                continue
            m = PY_CONST_ALIAS_RE.match(line)
            if m and m.group("other") != m.group("ident"):
                pending_alias.append((rel, m.group("ident"), m.group("other")))
        # Indent scopes are per file: close each pending `for` whose end
        # falls inside this file before moving on.
        open_fors = [e for e in pending_for if e[0] == rel]
        for (frel, var, start, indent, ident) in open_fors:
            end: int | None = None
            for n in range(start, len(decoded)):
                text = decoded[n]
                if not is_code(text):
                    continue
                probe = len(text) - len(text.lstrip())
                if probe <= indent:
                    end = n + 1  # 1-based line number ending the scope
                    break
            pending_for.remove((frel, var, start, indent, ident))
            target = None  # resolved after alias chains below
            loop_intervals.setdefault((frel, var), []).append(
                [start, end or (len(decoded) + 1), ident, target]
            )
    for _ in range(3):  # alias chains resolve to a fixpoint, cycles drop out
        progressed = False
        for rel, ident, other in pending_alias:
            if (rel, ident) in by_file:
                continue
            target = by_file.get((rel, other))
            if target is not None:
                by_file[(rel, ident)] = target
                progressed = True
        if not progressed:
            break
    for key, intervals in loop_intervals.items():
        rel = key[0]
        kept = []
        for start, end, ident, _target in intervals:
            names = by_file.get((rel, ident))
            if names is not None:
                kept.append((start, end, names))
        loop_intervals[key] = kept
    drop_consts = {k: v for k, v in by_file.items() if v is not None}
    drop_alias = {k: v for k, v in loop_intervals.items() if v}
    return drop_consts, drop_alias


# Haskell top-level `ident = "GHC_..."` env-constant bindings.  Haskell
# top-level names are distinctive lowerCamelCase bindings; identical
# names holding identical values merge repo-wide (conflicting values
# fail closed), so same-file and cross-module `lookupEnv ident` reads
# resolve with one table.  Function parameters and let-bindings never
# enter the table: only top-level `ident = "LIT"` lines qualify.
HS_CONST_DEF_RE = re.compile(
    r"^\s*(?P<ident>[a-z][A-Za-z0-9_']*)\s*=\s*"
    r"\"(?P<name>GHC_[A-Z0-9_]+)\"\s*(?:--.*)?$"
)
HS_CONST_USE_RE = re.compile(
    r"(?P<acc>lookupEnv|getEnv|setEnv)\s+"
    r"(?P<ref>[A-Za-z_][A-Za-z0-9_']*(?:\.[A-Za-z_][A-Za-z0-9_']*)*)"
)
HS_CONST_TOKEN_RE = re.compile(r"[A-Za-z_][A-Za-z0-9_']*(?:\.[A-Za-z_][A-Za-z0-9_']*)*")
HS_STRING_LIT_RE = re.compile(r"\"(?:[^\"\\]|\\.)*\"")
HS_SIGDEF_LINE_RE = re.compile(r"^\s*[a-z][A-Za-z0-9_']*\s*(::|=(?!=))")


def collect_haskell_env_constants(
    root: Path, rels: list[str], raw_cache: dict[str, bytes | None] | None = None
) -> dict[str, str]:
    """Map Haskell env-constant bindings to their ``GHC_*`` flag names.

    Scans every scanned ``*.hs`` file for top-level ``ident = "GHC..."``
    bindings.  Returns ``{ident: name}``; an ident with conflicting
    values across the repo maps to no flag.  ``raw_cache`` is filled
    exactly like the Java pass so the later line scan decodes from
    memory.
    """
    table: dict[str, str | None] = {}
    for rel in rels:
        if not rel.endswith(".hs"):
            continue
        try:
            raw = (root / rel).read_bytes()
        except OSError:
            if raw_cache is not None:
                raw_cache[rel] = None
            continue
        if raw_cache is not None:
            raw_cache[rel] = raw
        if b"\x00" in raw or b"GHC_" not in raw:
            continue
        for line in raw.decode("utf-8", errors="replace").splitlines():
            m = HS_CONST_DEF_RE.match(line)
            if not m:
                continue
            if not _valid_env_name(m.group("name")):
                continue
            ident, name = m.group("ident"), m.group("name")
            if ident in table:
                if table[ident] != name:
                    table[ident] = None  # conflicting values: unresolvable
            else:
                table[ident] = name
    return {k: v for k, v in table.items() if v is not None}


def scan_root(root: Path) -> dict[tuple[str, str], Flag]:
    """Scan *root* and return {(kind, name): Flag} with every occurrence."""
    flags: dict[tuple[str, str], Flag] = {}
    # (kind, name, path, line, role) -> Occurrence: O(1) same-line merge
    # lookups instead of a linear scan over all occurrences.
    occ_index: dict[tuple[str, str, str, int, str], Occurrence] = {}

    def get(kind: str, name: str) -> Flag:
        key = (kind, name)
        if key not in flags:
            flags[key] = Flag(kind=kind, name=name)
        return flags[key]

    rels = iter_scan_files(root)
    # Raw-byte cache: the constant table passes already read every *.java,
    # *.py, and *.hs file, so the line scan below decodes those bytes from
    # memory instead of reading each file a second time.
    raw_cache: dict[str, bytes | None] = {}
    const_by_file, const_by_qual = collect_java_property_constants(
        root, rels, raw_cache=raw_cache
    )
    py_by_file, py_loop_alias = collect_python_env_constants(
        root, rels, raw_cache=raw_cache
    )
    hs_consts = collect_haskell_env_constants(root, rels, raw_cache=raw_cache)
    # Per-file Python ident sets for the dispatch prefilter (constant idents
    # plus loop aliases; alias vars alone never produce bare mentions).
    py_idents: dict[str, frozenset] = {}
    for rel, ident in list(py_by_file) + list(py_loop_alias):
        py_idents.setdefault(rel, set()).add(ident)
    for rel in py_idents:
        py_idents[rel] = frozenset(py_idents[rel])
    for rel in rels:
        if rel in raw_cache:
            raw = raw_cache.pop(rel)
            lines = None if raw is None else _decode_lines(raw, rel)
        else:
            lines = _read_lines(root / rel, rel)
        if lines is None:
            continue
        for lineno, line in enumerate(lines, start=1):
            want_prop, want_env, want_flag = _line_kinds(line)
            # Constant-reference lines name the field, not the literal:
            # every collected identifier contains PROP, except MARKER*.
            want_const = rel.endswith(".java") and ("PROP" in line or "MARKER" in line)
            # Python/Haskell env-constant uses name the binding, not the
            # literal, so the dispatch prefilter checks the collected idents.
            want_pyconst = (
                rel.endswith(".py")
                and rel in py_idents
                and any(ident in line for ident in py_idents[rel])
            )
            want_hsconst = rel.endswith(".hs") and any(
                ident in line for ident in hs_consts
            )
            if not (want_prop or want_env or want_flag or want_const or want_pyconst or want_hsconst):
                continue
            seen: set[tuple[str, str, str]] = set()  # (kind, name, role-class)

            def add(kind: str, name: str, role: str, exact: bool, detail: str = ""):
                if not exact:
                    # Namespace-prefix placeholder, never a concrete toggle:
                    # Java package/class prefixes in prefix position (e.g.
                    # startsWith("ghcjvm.gen."), Class.forName("ghcjvm.compiler."
                    # + cls), ClassDesc.of("ghcjvm.rts." + cn)) and script
                    # prefix placeholders (e.g. "-Dghcjvm.codegen." prefix
                    # tuples, "-Dghcjvm.opt.*" doc globs).  A trailing-dot
                    # literal cannot name a toggle, so it is excluded from
                    # the inventory entirely instead of inventoried as a
                    # phantom flag.  Only sysprop mention/override matches
                    # can be inexact; every read names an exact leaf.
                    return
                if kind == "sysprop" and not _is_property_name(name):
                    return  # Java class-name string (e.g. "ghcjvm.compiler.Foo"), not a toggle
                if kind == "env" and (
                        name.endswith("_") or name == "GHC_JVM"
                        or name.startswith("GHC_PATHS_")):
                    return  # dynamic prefix / bare program-nick prose, not a toggle
                cls = "read" if role == "read" else ("override" if role in ("override", "set") else "mention")
                if (kind, name, cls) in seen:
                    return
                seen.add((kind, name, cls))
                occ = Occurrence(path=rel, line=lineno, role=role, exact=exact, detail=detail)
                get(kind, name).occurrences.append(occ)
                occ_index[(kind, name, rel, lineno, role)] = occ

            if want_prop:
                # --- Java system-property reads (exact: always a real read) ---
                for m in SYSPROP_PARSE_RE.finditer(line):
                    rest = m.group("rest")
                    add("sysprop", m.group("name"), "read", True,
                        "parseBoolean(getProperty)=" + _default_for_call("System.getProperty", rest))
                line_wo_parse = SYSPROP_PARSE_RE.sub("", line)
                for m in SYSPROP_CALL_RE.finditer(line_wo_parse):
                    rest = m.group("rest")
                    add("sysprop", m.group("name"), "read", True,
                        m.group("acc") + "=" + _default_for_call(m.group("acc"), rest))
                # --- "-Dghcjvm.*" CLI occurrences (overrides, incl. prefix constants) ---
                for m in CLI_FLAG_RE.finditer(line):
                    raw = m.group("name")
                    exact = not raw.endswith(".")
                    name = raw.rstrip(".")
                    if not name or name == "ghcjvm":
                        continue
                    after = line[m.end("name") : m.end("name") + 1]
                    if after == ".":
                        exact = False
                    val = (m.group("val") or "").lstrip("=")
                    add("sysprop", name, "override", exact, "-D" + ("=" + val if val else "flag"))
                # --- literal setProperty/clearProperty/remove (overrides) ---
                for m in SYSPROP_SET_LIT_RE.finditer(line):
                    detail = "setProperty"
                    rest = m.group("rest")
                    if rest:
                        dm = SETPROP_VAL_RE.match(rest)
                        if dm:
                            detail = "setProperty=" + dm.group(1)
                    add("sysprop", m.group("name"), "override", True, detail)
                for m in SYSPROP_CLEAR_LIT_RE.finditer(line):
                    add("sysprop", m.group("name"), "override", True, "clearProperty")
                for m in SYSPROP_REMOVE_LIT_RE.finditer(line):
                    add("sysprop", m.group("name"), "override", True, "removeProperty")
                # --- bare "ghcjvm.*" literals (constant defs, docs) ---
                for m in SYSPROP_LIT_RE.finditer(line):
                    raw = m.group("name")
                    name = raw.rstrip(".")
                    if not name or name == "ghcjvm":
                        continue
                    if ("sysprop", name, "read") in seen or ("sysprop", name, "override") in seen:
                        continue
                    add("sysprop", name, "mention", not raw.endswith("."), "literal")
            if want_const:
                # --- reads/writes through `static final String` constants ---
                def resolve(token: str) -> str | None:
                    return _resolve_const_ref(token, rel, const_by_file, const_by_qual)

                for m in SYSPROP_CONST_PARSE_RE.finditer(line):
                    name = resolve(m.group("ref"))
                    if name is None:
                        continue
                    rest = m.group("rest")
                    add("sysprop", name, "read", True,
                        "parseBoolean(getProperty)=" + _default_for_call("System.getProperty", rest))
                line_wo_cparse = SYSPROP_CONST_PARSE_RE.sub("", line)
                for m in SYSPROP_CONST_CALL_RE.finditer(line_wo_cparse):
                    name = resolve(m.group("ref"))
                    if name is None:
                        continue
                    rest = m.group("rest")
                    add("sysprop", name, "read", True,
                        m.group("acc") + "=" + _default_for_call(m.group("acc"), rest))
                for m in SYSPROP_CONST_SET_RE.finditer(line):
                    name = resolve(m.group("ref"))
                    if name is None:
                        continue
                    add("sysprop", name, "override", True, "setProperty")
                for m in SYSPROP_CONST_CLEAR_RE.finditer(line):
                    name = resolve(m.group("ref"))
                    if name is None:
                        continue
                    add("sysprop", name, "override", True, "clearProperty")
                for m in SYSPROP_CONST_REMOVE_RE.finditer(line):
                    name = resolve(m.group("ref"))
                    if name is None:
                        continue
                    add("sysprop", name, "override", True, "removeProperty")
                for m in DASHD_CONST_RE.finditer(line):
                    name = resolve(m.group("ref"))
                    if name is None:
                        continue
                    add("sysprop", name, "override", True, "-D+const")
                # --- bare constant references (e.g. `String key = C.PROP;`) ---
                # Constant-definition lines are counted via their literal
                # above; import lines never read a flag.
                if not line.lstrip().startswith("import ") and not CONST_DEF_RE.search(line):
                    code = JAVA_STRING_LIT_RE.sub('""', line)
                    for m in CONST_TOKEN_RE.finditer(code):
                        name = resolve(m.group(0))
                        if name is None:
                            continue
                        if ("sysprop", name, "read") in seen or ("sysprop", name, "override") in seen:
                            continue
                        add("sysprop", name, "mention", True, "const-ref")
            if want_pyconst:
                # --- reads/writes through Python `UPPER = "GHC_..."` constants ---
                def py_names(token: str, accessor: bool) -> tuple:
                    token = token.strip()
                    names = py_by_file.get((rel, token))
                    if names is not None:
                        return names
                    # Loop variables (`for key in TUPLE_CONST:`) resolve only
                    # in accessor position within their indent scope (the
                    # `for` line itself included for single-line loops),
                    # never as bare mentions.  Nested same-name loops pick
                    # the innermost containing interval.
                    if accessor:
                        for start, end, anames in reversed(
                            py_loop_alias.get((rel, token), ())
                        ):
                            if start <= lineno < end:
                                return anames
                    return ()

                for m in PY_CONST_GET_RE.finditer(line):
                    for name in py_names(m.group("ref"), True):
                        rest = m.group("rest")
                        detail = "get"
                        if rest:
                            dm = DEFAULT_LIT_RE.match(rest)
                            detail = "get=" + (_strip_quotes(dm.group("lit")) if dm else rest.strip())
                        add("env", name, "read", True, detail)
                for m in PY_CONST_POP_RE.finditer(line):
                    for name in py_names(m.group("ref"), True):
                        add("env", name, "set", True, "pop")
                for m in PY_CONST_SETDEFAULT_RE.finditer(line):
                    for name in py_names(m.group("ref"), True):
                        add("env", name, "set", True, "setdefault")
                for m in PY_CONST_SUBSCRIPT_RE.finditer(line):
                    for name in py_names(m.group("ref"), True):
                        if m.group("eq"):
                            add("env", name, "set", True, "subscript-store")
                        elif m.group("obj") == "os.environ":
                            add("env", name, "read", True, "subscript")
                # --- bare constant references (e.g. `% (RESIDENT_WORKER_HEAP_ENV, raw)`) ---
                # Literal-valued definition lines are counted via their
                # literal above; import lines never read a flag.  Alias
                # definitions (`ALIAS = OTHER_CONST`) keep the RHS mention.
                if (
                    not line.lstrip().startswith(("import ", "from "))
                    and not PY_CONST_SIMPLE_RE.match(line)
                    and not PY_CONST_TUPLE_RE.match(line)
                ):
                    code = PY_STRING_LIT_RE.sub('""', line)
                    for m in PY_CONST_TOKEN_RE.finditer(code):
                        for name in py_names(m.group(0), False):
                            if ("env", name, "read") in seen or ("env", name, "override") in seen:
                                continue
                            add("env", name, "mention", True, "const-ref")
            if want_hsconst:
                # --- reads/writes through Haskell `ident = "GHC_..."` bindings ---
                def hs_name(token: str) -> str | None:
                    return hs_consts.get(token.split(".")[-1])

                for m in HS_CONST_USE_RE.finditer(line):
                    name = hs_name(m.group("ref"))
                    if name is None:
                        continue
                    if m.group("acc") == "setEnv":
                        add("env", name, "set", True, "setEnv")
                    else:
                        add("env", name, "read", True, "get")
                # --- bare binding references (e.g. error-message context) ---
                # Signature/definition lines are counted via their literal
                # above; anything starting with the binding name and `::`
                # or a single `=` is the signature or definition itself.
                if not HS_SIGDEF_LINE_RE.match(line):
                    code = HS_STRING_LIT_RE.sub('""', line)
                    for m in HS_CONST_TOKEN_RE.finditer(code):
                        name = hs_name(m.group(0))
                        if name is None:
                            continue
                        if ("env", name, "read") in seen or ("env", name, "override") in seen:
                            continue
                        add("env", name, "mention", True, "const-ref")
            if want_env:
                # --- environment toggles ---
                for rx in ENV_GET_RES:
                    for m in rx.finditer(line):
                        rest = m.groupdict().get("rest")
                        detail = "get"
                        if rest:
                            dm = DEFAULT_LIT_RE.match(rest)
                            detail = "get=" + (_strip_quotes(dm.group("lit")) if dm else rest.strip())
                        add("env", m.group("name"), "read", True, detail)
                for rx in ENV_SET_RES:
                    for m in rx.finditer(line):
                        if ("env", m.group("name"), "read") in seen:
                            continue
                        add("env", m.group("name"), "set", True, "set")
                for m in ENV_SHELL_REF_RE.finditer(line):
                    name = m.group("n1") or m.group("n2")
                    if ("env", name, "read") in seen or ("env", name, "set") in seen:
                        continue
                    add("env", name, "mention", True, "shell-ref")
                for m in ENV_MENTION_RE.finditer(line):
                    name = m.group("name")
                    if name == "GHC_JVM":
                        continue  # bare program-nick prose, not a toggle
                    if (
                        ("env", name, "read") in seen
                        or ("env", name, "set") in seen
                        or ("env", name, "mention") in seen
                    ):
                        continue
                    add("env", name, "mention", True, "mention")
            if want_flag:
                # --- compiler / driver flags ---
                for prefix, rx in COMPILER_RES:
                    for m in rx.finditer(line):
                        name, val = _compiler_name(prefix, m)
                        if prefix == "flag" and name in ("-fjvm-", "-fclr-"):
                            continue
                        if ("compiler-flag", name, "read") in seen:
                            # Same flag twice on one line (e.g. two --link-mode
                            # values in a test): merge the value, keep one row.
                            if val:
                                o = occ_index.get(("compiler-flag", name, rel, lineno, "read"))
                                if o is not None:
                                    have = o.detail[6:].split(",") if o.detail.startswith("value=") else []
                                    if val not in set(have):
                                        o.detail = "value=" + ",".join([h for h in have if h] + [val])
                            continue
                        add("compiler-flag", name, "read", True, "value=" + val if val else "flag")
    return flags


# ---------------------------------------------------------------------------
# Classification
# ---------------------------------------------------------------------------

# Supported user-facing runtime/driver contract (keep-user).
KEEP_USER_EXACT = frozenset(
    [
        "ghcjvm.allowUserFfi",
        "ghcjvm.app.jar",
        "ghcjvm.program.jar",
        "ghcjvm.user.libs",
        "ghcjvm.posi.lib",
        "ghcjvm.buildRoot",
        "ghcjvm.build.root",
        "ghcjvm.bootDocsDir",
        "ghcjvm.pinnedJstgDir",
        "ghcjvm.pinnedBignatJstg",
        "ghcjvm.reexec.xrs",
        "ghcjvm.reexec.granted",
        "ghcjvm.aot",
        "ghcjvm.profile",
        "ghcjvm.nativeCache",
        "ghcjvm.nativeCacheRoot",
        "ghcjvm.opt.emitDir",
        "ghcjvm.opt.statsJson",
        "GHC_JVM_HOME",
        "GHC_JVM_JAVA",
        "GHC_JVM_EXTRA_JAVA_OPTS",
        "GHC_JVM_CP",
        "GHC_JVM_FRONTEND_BIN",
        "GHC_JVM_FRONTEND",
        "GHC_JVM_REAL_COMPILER",
        "GHC_JVM_NATIVE_GHC",
        "GHC_JVM_SRC",
        "GHC_JVM_NO_AOT",
        "GHC_JVM_NO_DAEMON",
        "GHC_JVM_USE_DAEMON",
        "GHC_JVM_DAEMON_SOCKET",
        "GHC_JVM_DAEMON_IDLE_MS",
        "GHC_JVM_DAEMON_CORES",
        "GHC_JVM_AOT_CACHE",
        "GHC_JVM_PROFILE",
        "GHC_JVM_SHARED_JAR",
        "GHC_JVM_ARGV0",
        "GHC_JVM_STOCK_CONFIG",
        "GHC_JVM_STOCK_SETUP_ONLY",
        "GHC_USE_DAEMON",
        "GHC_NO_DAEMON",
        "GHC_DAEMON_SOCKET",
        "GHC_DAEMON_TARGET",
        "GHC_DAEMON_COMPILER_ID",
        "-fjvm-target",
        "-fjvm-cp",
        "-fjvm-launcher",
        "-fno-jvm-launcher",
        "-fclr-target",
        "-fclr-ref",
        "-fclr-main",
        "-optjvm",
        "-optclr",
        "--link-mode",
        "--opt-mstg",
        "--pure-jvm-backend",
    ]
)

# Load-bearing diagnostic / verification / profiling switches (keep-diagnostic).
KEEP_DIAG_EXACT = frozenset(
    [
        "ghcjvm.opt.lint",
        "ghcjvm.checkPrimBounds",
        "ghcjvm.rts.counters",
        "ghcjvm.startup.trace",
        "ghcjvm.startup.noop.trace",
        "ghcjvm.tracejit",
        "ghcjvm.rts.traceJit",
        "ghcjvm.rts.profOutput",
        "ghcjvm.rts.stackLimit",
        "ghcjvm.jfr.causal",
        "ghcjvm.jfr.maxThunkDepth",
        "ghcjvm.bench.metrics",
        "ghcjvm.test.nativeasset",
        "ghcjvm.bignat.showMaxBytes",
        "-dmstg-lint",
    ]
)
DIAG_NAME_RES = [
    re.compile(r"trace|lint|verify|jfr|bench|stats|diag|dump|timings|litmus|sanitiz|harness", re.I),
    re.compile(r"CAPTURE|CENSUS|DIAG|TRACE|TIMINGS|REPORT|FIXTURE|TEST_|HARNESS|AGENT_"),
]

# Verified driver defaults (source: native-hs/codegen/PureCompilerMain.hs,
# native-hs/clr/ClrCompilerMain.hs, native-hs/clr/ClrTargetInfo.hs).
COMPILER_DEFAULTS = {
    "-fjvm-target": "25 (Java 25 baseline; releases below 25 refused by parseJvmTarget)",
    "-fjvm-cp": "[] (no extra classpath entries)",
    "-fjvm-launcher": "false (opt-in; -fno-jvm-launcher forces false)",
    "-fno-jvm-launcher": "n/a (negation of -fjvm-launcher)",
    "-fclr-target": "net10 (clr-unknown-net10; 8 accepted, 10 current)",
    "-fclr-ref": "unset (no extra assembly references)",
    "-fclr-main": "unset (no explicit entry class)",
    "-optjvm": "[] (no extra JVM flags forwarded)",
    "-optclr": "[] (no extra CLR flags forwarded)",
    "-dmstg-lint": "off (opt-in MSTG lint pass)",
    "--link-mode": "driver default linker (aot and cas-condy are the exercised modes)",
    "--opt-mstg": "off unless passed (bare --opt-mstg runs default 6-pass pipeline; --opt-mstg=<passes> selects passes)",
    "--pure-jvm-backend": "false (opt-in pure-Haskell MSTG 3.0 -> ClassFile v69 standalone JAR backend with embedded bridge/rt/* RTS)",
}


def is_hot_path(path: str) -> bool:
    return any(rx.search(path) for rx in HOT_PATH_RES)


def canonical_default(flag: Flag) -> str:
    """Deterministic default: first-seen (file, line) read detail, else curated."""
    if flag.kind == "compiler-flag" and flag.name in COMPILER_DEFAULTS:
        return COMPILER_DEFAULTS[flag.name]
    reads = sorted(
        (o for o in flag.occurrences if o.role == "read" and o.detail),
        key=lambda o: (o.path, o.line),
    )
    for o in reads:
        detail = o.detail
        if "=" in detail:
            return detail.split("=", 1)[1] or "unset"
    if flag.kind == "env":
        return "unset"
    if flag.kind == "compiler-flag":
        return "driver default (see defining location)"
    return "unset"


def classify(flag: Flag) -> tuple[str, str]:
    """Return (bucket, rationale) for a flag.  Deterministic."""
    # Single pass: production-reference presence and exactness together.
    prod_count = 0
    has_exact = False
    for o in flag.occurrences:
        if o.exact:
            has_exact = True
        if side_of(o.path) == "prod":
            prod_count += 1
    if not has_exact:
        return (
            "retire-dead",
            "Namespace-prefix placeholder only (no exact read or override anywhere; "
            "concrete leaf flags are inventoried separately).",
        )
    if prod_count == 0:
        if flag.name in KEEP_USER_EXACT or flag.name in KEEP_DIAG_EXACT:
            return (
                "retire-dead",
                "Believed user-facing or diagnostic (curated contract name) but zero "
                "production readers: either wire it into production code or delete "
                "the tests/docs that reference it.",
            )
        return (
            "retire-dead",
            "Unread in production: referenced only in tests/Makefile or via bare "
            "mentions with no production reader. Delete the lookup/plumbing.",
        )
    if flag.kind == "sysprop" and not any(
        o.role in ("read", "override", "set") for o in flag.occurrences
    ):
        return (
            "retire-dead",
            "Mention-only phantom (no System.getProperty/getBoolean read and "
            "no -D override anywhere): bare engine/package literal, not a "
            "committable switch. No lookup or branch exists.",
        )
    if flag.name in KEEP_USER_EXACT:
        if flag.name == "ghcjvm.allowUserFfi":
            return (
                "keep-user",
                "Supported user-facing safety contract: explicit user-FFI allowlist "
                "opt-in (default deny).",
            )
        return ("keep-user", "Supported user-facing runtime/driver contract.")
    if flag.kind == "env":
        # Environment toggles are process-external inputs: either user contract
        # (above) or load-bearing harness/verification plumbing.  Retiring one
        # means deleting readers, not committing to a compiled-in default, so
        # they never land in retire-commit-default.
        if flag.name in KEEP_DIAG_EXACT or any(rx.search(flag.name) for rx in DIAG_NAME_RES):
            return (
                "keep-diagnostic",
                "Load-bearing diagnostic/verification/profiling switch.",
            )
        return (
            "keep-diagnostic",
            "CI/harness orchestration plumbing that load-bearing workflows depend "
            "on (not a user contract; revisit if the workflow retires).",
        )
    if flag.name in KEEP_DIAG_EXACT or any(rx.search(flag.name) for rx in DIAG_NAME_RES):
        return ("keep-diagnostic", "Load-bearing diagnostic/verification/profiling switch.")
    area = flag.name.split(".")[1] if flag.name.startswith("ghcjvm.") and "." in flag.name else "general"
    default = canonical_default(flag)
    return (
        "retire-commit-default",
        f"Experimental {area} wave/ISO switch: commit to a single default "
        f"(in-repo default {default!r}) and delete the alternate branch plus the "
        "property lookup/plumbing in the final hardening pass.",
    )


@dataclass
class Entry:
    kind: str
    name: str
    bucket: str
    rationale: str
    default: str
    prod_reads: int
    prod_mentions: int
    test_refs: int
    override_refs: int
    hot_reads: int
    first_hot_read: str
    values_seen: list
    defining: list  # [{file, line, role, detail}] prod-first, then sorted, capped

    def key(self):
        return (self.kind, self.name)

    def to_json(self) -> dict:
        return {
            "name": self.name,
            "kind": self.kind,
            "bucket": self.bucket,
            "rationale": self.rationale,
            "default": self.default,
            "production_reads": self.prod_reads,
            "production_mentions": self.prod_mentions,
            "test_refs": self.test_refs,
            "override_refs": self.override_refs,
            "hot_reads": self.hot_reads,
            "first_hot_read": self.first_hot_read,
            "values_seen": self.values_seen,
            "defining": self.defining,
        }


def build_inventory(flags: dict[tuple[str, str], Flag]) -> list[Entry]:
    entries: list[Entry] = []
    # Per-path hot-path cache: one 8-regex evaluation per distinct file
    # instead of per occurrence.
    hot_cache: dict[str, bool] = {}

    def hot(path: str) -> bool:
        try:
            return hot_cache[path]
        except KeyError:
            pass
        value = is_hot_path(path)
        hot_cache[path] = value
        return value

    for (kind, name), flag in flags.items():
        bucket, rationale = classify(flag)
        # Single pass over occurrences: all counters, the values set, the
        # defining rows (with side resolved once), and the first-hot minimum.
        prod_count = 0
        prod_reads = 0
        prod_mentions = 0
        test_refs = 0
        override_refs = 0
        hot_reads = 0
        best_hot: tuple[str, int] | None = None
        values_set: set[str] = set()
        defining_rows: list[tuple[int, str, int, str, dict]] = []
        for o in flag.occurrences:
            side = side_of(o.path)
            prod = side == "prod"
            if prod:
                prod_count += 1
            if prod and o.role == "read":
                prod_reads += 1
            if prod and o.role == "mention":
                prod_mentions += 1
            if side == "test":
                test_refs += 1
            if o.role in ("override", "set"):
                override_refs += 1
            if o.detail.startswith("value="):
                for v in o.detail[6:].split(","):
                    if v:
                        values_set.add(v)
            defining_rows.append(
                (0 if prod else 1, o.path, o.line, o.role,
                 {"file": o.path, "line": o.line, "role": o.role, "detail": o.detail})
            )
            if prod and o.role in ("read", "mention") and hot(o.path):
                hot_reads += 1
                key = (o.path, o.line)
                if best_hot is None or key < best_hot:
                    best_hot = key
        defining_rows.sort(key=lambda row: (row[0], row[1], row[2], row[3]))
        if bucket == "retire-dead" and kind in PRUNED_DEAD_KINDS and prod_count == 0:
            continue  # w263b-02: prune dead test-only entry (see PRUNED_DEAD_KINDS)
        entries.append(
            Entry(
                kind=kind,
                name=name,
                bucket=bucket,
                rationale=rationale,
                default=canonical_default(flag),
                prod_reads=prod_reads,
                prod_mentions=prod_mentions,
                test_refs=test_refs,
                override_refs=override_refs,
                hot_reads=hot_reads,
                first_hot_read=f"{best_hot[0]}:{best_hot[1]}" if best_hot is not None else "",
                values_seen=sorted(values_set)[:12],
                defining=[row[4] for row in defining_rows[:40]],
            )
        )
    entries.sort(key=lambda e: (e.kind, e.name))
    return entries


# ---------------------------------------------------------------------------
# Registry + report
# ---------------------------------------------------------------------------


def registry_doc(entries: list[Entry]) -> dict:
    # Single pass: one counter per bucket and kind (summary key order —
    # total, buckets, kinds — is preserved exactly).
    bucket_counts: dict[str, int] = {}
    kind_counts: dict[str, int] = {}
    for e in entries:
        bucket_counts[e.bucket] = bucket_counts.get(e.bucket, 0) + 1
        kind_counts[e.kind] = kind_counts.get(e.kind, 0) + 1
    summary: dict[str, int] = {"total": len(entries)}
    for bucket in BUCKETS:
        summary[bucket] = bucket_counts.get(bucket, 0)
    for kind in ("sysprop", "env", "compiler-flag"):
        summary[kind] = kind_counts.get(kind, 0)
    return {
        "version": 1,
        "spec": "TODO.md lines 513-516 (Flag Sprawl Audit & Branch Simplification)",
        "scope": {
            "scan_dirs": list(SCAN_DIRS),
            "scan_files": list(SCAN_FILES),
            "excluded_dir_names": sorted(EXCLUDE_DIRS),
            "self_excluded": str(SELF_REL),
            "production_side": ["jvm/*/src (non-test paths)", "native-hs/", "scripts/"],
            "test_side": ["jvm/*/test", "tests/", "Makefile"],
        },
        "summary": summary,
        "flags": [e.to_json() for e in entries],
    }


def entry_from_json(d: dict) -> Entry:
    return Entry(
        kind=d["kind"],
        name=d["name"],
        bucket=d["bucket"],
        rationale=d.get("rationale", ""),
        default=d.get("default", ""),
        prod_reads=int(d.get("production_reads", 0)),
        prod_mentions=int(d.get("production_mentions", 0)),
        test_refs=int(d.get("test_refs", 0)),
        override_refs=int(d.get("override_refs", 0)),
        hot_reads=int(d.get("hot_reads", 0)),
        first_hot_read=str(d.get("first_hot_read", "")),
        values_seen=list(d.get("values_seen", [])),
        defining=list(d.get("defining", [])),
    )


def check_entries(live: list[Entry], reg: dict) -> list[str]:
    """Compare live inventory against the registry.  Return human-readable diffs."""
    problems: list[str] = []
    if reg.get("version") != 1:
        problems.append(f"registry version is {reg.get('version')!r}, want 1")
    reg_flags = { (d.get("kind"), d.get("name")): d for d in reg.get("flags", []) }
    live_map = {(e.kind, e.name): e for e in live}
    for key in sorted(set(reg_flags) - set(live_map)):
        problems.append(f"stale registry entry (no longer in source): {key[0]} {key[1]}")
    for key in sorted(set(live_map) - set(reg_flags)):
        kind, name = key
        problems.append(
            f"unregistered flag (add it to the registry with rationale + owner before use): "
            f"{kind} {name}"
        )
    for key in sorted(set(reg_flags) & set(live_map)):
        want = entry_from_json(reg_flags[key])
        got = live_map[key]
        if want.bucket != got.bucket:
            problems.append(
                f"bucket drift for {key[0]} {key[1]}: registry={want.bucket} live={got.bucket}"
            )
        for attr, label in (
            ("default", "default"),
            ("prod_reads", "production_reads"),
            ("prod_mentions", "production_mentions"),
            ("test_refs", "test_refs"),
            ("override_refs", "override_refs"),
            ("hot_reads", "hot_reads"),
        ):
            if getattr(want, attr) != getattr(got, attr):
                problems.append(
                    f"metric drift for {key[0]} {key[1]}: {label} "
                    f"registry={getattr(want, attr)!r} live={getattr(got, attr)!r}"
                )
    return problems


def render_report(entries: list[Entry]) -> str:
    # Single pass: partition into buckets and count kinds together.
    by_bucket: dict[str, list[Entry]] = {b: [] for b in BUCKETS}
    kind_counts: dict[str, int] = {}
    total_prod = 0
    for e in entries:
        if e.bucket in by_bucket:
            by_bucket[e.bucket].append(e)
        kind_counts[e.kind] = kind_counts.get(e.kind, 0) + 1
        total_prod += e.prod_reads + e.prod_mentions
    kinds = ("sysprop", "env", "compiler-flag")
    lines: list[str] = []
    lines.append("<!-- SPDX-License-Identifier: Apache-2.0 -->")
    lines.append("# Flag Sprawl Audit (`-Dghcjvm.*`, `GHC_*`, Compiler `-f*` Toggles)")
    lines.append("")
    lines.append(
        "Source-verified inventory for the Flag Sprawl Audit & Branch Simplification "
        "pass (`TODO.md` lines 513-516). Every row below is extracted from live "
        "repository source by `scripts/audit_flag_sprawl.py`; the machine-readable "
        "contract is `docs/reports/flag-sprawl-registry.json`, and "
        "`audit_flag_sprawl.py --check` fails CI on any unregistered or drifted flag."
    )
    lines.append("")
    lines.append("## Method")
    lines.append("")
    lines.append(
        "Scanned roots: `jvm/`, `native-hs/`, `scripts/`, `tests/`, `Makefile` "
        "(excluding `.git`, `.worktrees`, `.build`, `target`, `dist*`, `oracle`, "
        "`agent-scratch`, and the auditor's own `scripts/audit_flag_sprawl.py`, whose "
        "patterns and curated tables are not product ground truth). "
        "Production side = `jvm/*/src` (non-test paths), "
        "`native-hs/`, `scripts/`; test side = `jvm/*/test`, `tests/`, `Makefile`. "
        "Java properties match `Boolean.getBoolean` / `System.getProperty` / "
        "`Integer.getInteger` / `Long.getLong` (1- and 2-arg forms), "
        "`Boolean.parseBoolean(System.getProperty(..))`, bare `\"ghcjvm.*\"` "
        "literals (constant defs, docs), `System.setProperty` / "
        "`System.clearProperty` / `System.getProperties().remove` overrides, "
        "and `-Dghcjvm.*` CLI occurrences (including `\"-D\" + CONST` "
        "concatenations). Java `static final String <IDENT> = \"ghcjvm...\"` "
        "constant fields are resolved to their flag (same-file unqualified "
        "`PROPERTY` or class-qualified `ClassName.PROPERTY`; conflicting "
        "definitions fail closed), so indirect reads, overrides, and "
        "references count exactly once with no double counting. "
        "Trailing-dot namespace prefixes (`startsWith(\"ghcjvm.gen.\")`, "
        "`Class.forName(\"ghcjvm.compiler.\" + cls)`, `-Dghcjvm.codegen.` "
        "prefix tuples, `-Dghcjvm.opt.*` doc globs) name no concrete toggle "
        "and are excluded from the inventory. "
        "Environment toggles match `System.getenv`, `lookupEnv`/`getEnv`, "
        "`os.environ`/`os.getenv`, shell `$VAR`/`${VAR}`, and `export`/`ifdef` "
        "sites. Compiler flags match `-fjvm-*`, `-fclr-*`, `--link-mode*`, "
        "`--opt-mstg*`, `-dmstg-*`, `-optjvm`/`-optclr`, `-fno-jvm-launcher`. "
        "Counts are per (file, line, role) occurrences; defaults are the first-seen "
        "(file, line) read default. Dead test-only env/sysprop names with zero "
        "production occurrences (w263b-02) are pruned from this inventory rather "
        "than inventoried as retire-dead rows; compiler flags and every flag "
        "with a production occurrence remain. Hot-path reads are production reads/mentions in "
        "`*/rts/src/*`, `*/compiler/src/*`, or `*Codegen*`/`*Thunk*`/`*Closure*`/ "
        "`*PAP*`/`*Stg*` files."
    )
    lines.append("")
    lines.append("## Summary")
    lines.append("")
    lines.append("| Bucket | Count | Meaning |")
    lines.append("| --- | --- | --- |")
    lines.append(f"| keep-user | {len(by_bucket['keep-user'])} | Supported user-facing runtime/driver contract. |")
    lines.append(f"| keep-diagnostic | {len(by_bucket['keep-diagnostic'])} | Load-bearing diagnostic/verification/profiling or harness switch. |")
    lines.append(f"| retire-commit-default | {len(by_bucket['retire-commit-default'])} | Experimental wave/ISO switch; commit to one default, delete the branch. |")
    lines.append(f"| retire-dead | {len(by_bucket['retire-dead'])} | Unread/orphaned; delete lookup and plumbing. |")
    lines.append(f"| **total** | **{len(entries)}** | across {total_prod} production references |")
    lines.append("")
    lines.append("| Kind | Count |")
    lines.append("| --- | --- |")
    for kind in kinds:
        lines.append(f"| {kind} | {kind_counts.get(kind, 0)} |")
    lines.append("")
    hot = sorted(
        (e for e in by_bucket["retire-commit-default"]),
        key=lambda e: (-e.hot_reads, -(e.prod_reads + e.prod_mentions), e.name),
    )
    lines.append("## Priority Hot-Path Retirement Candidates")
    lines.append("")
    lines.append(
        "Top `retire-commit-default` flags by hot-path bytecode/branch impact. "
        "`First hot read` is the exact file:line to start the branch-deletion edit; "
        "the plan column names the concrete removal for the final hardening pass."
    )
    lines.append("")
    lines.append("| Rank | Flag | Hot reads | Prod refs | Default | First hot read | Deletion plan |")
    lines.append("| --- | --- | --- | --- | --- | --- | --- |")
    for i, e in enumerate(hot[:15], start=1):
        first = e.first_hot_read or "-"
        plan = (
            f"Commit to `{e.default}`; delete the property lookup and the "
            f"non-default branch guarded by `{e.name}`."
        )
        lines.append(
            f"| {i} | `{e.name}` | {e.hot_reads} | {e.prod_reads + e.prod_mentions} "
            f"| `{e.default}` | `{first}` | {plan} |"
        )
    if not hot:
        lines.append("| - | (none) | - | - | - | - | - |")
    lines.append("")
    lines.append("## Full Sorted Inventory")
    lines.append("")
    lines.append(
        "| Flag | Kind | Bucket | Default | Prod reads | Test refs | Overrides | Hot |"
    )
    lines.append("| --- | --- | --- | --- | --- | --- | --- | --- |")
    for e in entries:
        lines.append(
            f"| `{e.name}` | {e.kind} | {e.bucket} | `{e.default}` | "
            f"{e.prod_reads + e.prod_mentions} | {e.test_refs} | {e.override_refs} | {e.hot_reads} |"
        )
    lines.append("")
    lines.append(
        "Regenerate deterministically with "
        "`python3 scripts/audit_flag_sprawl.py --write`; verify with `--check`."
    )
    lines.append("")
    return "\n".join(lines)


def _fsync_dir(directory: str) -> None:
    """Persist a directory entry after a rename (best effort)."""
    try:
        fd = os.open(directory or ".", os.O_RDONLY)
    except OSError:
        return
    try:
        os.fsync(fd)
    except OSError:
        pass
    finally:
        os.close(fd)


def _atomic_write_text(path: Path, text: str) -> None:
    """Write *text* to *path* atomically (temp file + rename, both fsynced).

    The registry and report are never truncated in place, so a crash
    mid-write leaves the previous artifacts (or nothing) rather than a
    torn file that ``--check`` would then misread as drift.
    """
    out = Path(path)
    out.parent.mkdir(parents=True, exist_ok=True)
    directory = str(out.parent) or "."
    fd, tmp = tempfile.mkstemp(dir=directory, prefix=".sprawl-",
                               suffix=".tmp")
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            handle.write(text)
            handle.flush()
            os.fsync(handle.fileno())
        os.replace(tmp, out)
        _fsync_dir(directory)
    except Exception:
        try:
            os.unlink(tmp)
        except OSError:
            pass
        raise


def cmd_write(root: Path, registry_path: Path, report_path: Path) -> int:
    flags = scan_root(root)
    entries = build_inventory(flags)
    doc = registry_doc(entries)
    _atomic_write_text(registry_path, json.dumps(doc, indent=2) + "\n")
    _atomic_write_text(report_path, render_report(entries))
    print(f"wrote {len(entries)} flags -> {registry_path} + {report_path}")
    return 0


def cmd_check(root: Path, registry_path: Path) -> int:
    try:
        reg = json.loads(registry_path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        print(f"flag-sprawl registry unreadable: {registry_path}: {exc}")
        return 1
    flags = scan_root(root)
    entries = build_inventory(flags)
    problems = check_entries(entries, reg)
    if problems:
        print(f"flag-sprawl --check FAILED ({len(problems)} problem(s)):")
        for p in problems:
            print(f"  - {p}")
        print("Run `python3 scripts/audit_flag_sprawl.py --write` to regenerate, then")
        print("review the diff: every new flag needs a bucket, rationale, and owner.")
        return 1
    bucket_counts: dict[str, int] = {}
    for e in entries:
        bucket_counts[e.bucket] = bucket_counts.get(e.bucket, 0) + 1
    print(
        f"flag-sprawl --check OK: {len(entries)} flags in sync "
        f"({', '.join(f'{b}={bucket_counts.get(b, 0)}' for b in BUCKETS)})"
    )
    return 0


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Flag-sprawl audit, registry, and drift guard.")
    ap.add_argument("--check", action="store_true", help="verify registry is in sync with live source")
    ap.add_argument("--write", action="store_true", help="regenerate registry + report deterministically")
    ap.add_argument("--root", default=str(REPO), help="repository root to scan (default: repo containing this script)")
    ap.add_argument("--registry", default=None, help="registry path (default: <root>/docs/reports/flag-sprawl-registry.json)")
    ap.add_argument("--report", default=None, help="report path (default: <root>/docs/reports/FLAG-SPRAWL-AUDIT.md)")
    args = ap.parse_args(argv)
    root = Path(args.root)
    registry_path = Path(args.registry) if args.registry else root / REGISTRY_REL
    report_path = Path(args.report) if args.report else root / REPORT_REL
    if args.write and args.check:
        ap.error("--check and --write are mutually exclusive")
    if args.write:
        return cmd_write(root, registry_path, report_path)
    return cmd_check(root, registry_path)


if __name__ == "__main__":
    sys.exit(main())
