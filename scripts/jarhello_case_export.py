#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Export one jarhello variant case's JSTG doc(s) over retained base docs.

Frozen variant interface (packaged-jar variant builds): FIXTURE selects
``tests/e2e/fixtures/jarhello/<name>/*.hs`` case sources, OPT selects
optimization, and ``MAIN_IS=Other.start`` selects ``-main-is`` routing.

Usage:
  jarhello_case_export.py --fixture NAME --opt O0|O1 [--main-is Mod.fn] \\
      --base-docs DIR --frontend BIN --ghc BIN --out OUTDIR [--docs-list PATH] \\
      [--extra-module Mod.Name ...] [--ghc-internal-src DIR]

The pinned frontend binary (``ghc-jvm-frontend --jstg-out``) runs over the
case Haskell sources to export the case Main/Other JSTG doc(s). Retained
base docs (default ``/tmp/hello-closure-fd2/out/*.jstg.json``, passed via
``--base-docs``) are reused, never regenerated. Outputs:

- ``OUTDIR/case.jstg.json`` (the case Main doc, renamed),
- ``OUTDIR/<Mod>.jstg.json`` for ``--main-is Mod.fn`` (e.g. Other),
- ``OUTDIR/<Mod>.jstg.json`` for each ``--extra-module Mod`` (verbatim),
- a per-case docs list (base docs + case docs + extra docs, LC_ALL=C sorted),
- ``OUTDIR/provenance.json`` (exact sources+SHAs, frontend+SHA,
  GHC+version, opt flags, main-is, base-docs dir+count, plus the extra
  modules with their sources+SHAs, flags, and hsc2hs argv when present).

Exit status: 0 success; 2 usage/input error (missing fixture, unknown OPT,
bad --main-is, unreadable inputs); 1 export failure (frontend refusal,
missing expected doc, probe failure, timeout, I/O error).

No network, no Nix invocation: both binaries are passed in. All children
run argv-style (no shell) with bounded timeouts and a credential-stripped
environment. The Hello Main doc is never reused for another fixture: case
docs are always freshly exported, unconditionally overwritten, and the
docs list is built only from the fresh base snapshot plus the fresh case
outputs; a base-docs dir holding a colliding Main doc is refused loudly.

Bounded closure mode (``--extra-module``, repeatable): variant cases that
link-refuse on missing base bindings (e.g. ``argv`` needing
``GHC.Internal.System.Environment``, ``exit7`` needing
``GHC.Internal.System.Exit``) export the named ghc-internal modules at the
exact retained fd1 recipe (generated-first ``-i`` dirs, pinned headers,
forced ``cabal_macros.h``; see RUN-closure-fd1.sh). Sources come from the
pinned tree (``--ghc-internal-src``) with generated artifacts preferred:
a ``.hsc`` module resolves to its preprocessed ``.hs`` in the oracle's
generated build dir, never to a hand-synthesized copy. Base docs stay
immutable: extra docs land in OUTDIR verbatim, duplicates and collisions
with base or case docs are refused loudly, and provenance carries the
extra modules, sources+SHAs, the generated-dir path, and every flag. No
qualification claim beyond the export contract.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

TOOL = "jarhello_case_export.py"
TOOL_VERSION = "1.0"
PROVENANCE_SCHEMA = 1

#: Fixtures the make target + E2E driver converge on (frozen).
#: ``hello`` is the default Hello program (needed for OPT=O0 exports;
#: OPT=O1 reuses the retained docs without calling this tool).
FIXTURES = ("hello", "echo", "uncaught", "exit7", "signalterm", "othermain", "isolation")

#: The only fixture --main-is routing is valid with (frozen).
MAIN_IS_FIXTURE = "othermain"

#: OPT spellings to frontend flags (frozen; no leading-dash forms accepted).
OPT_FLAGS = {"O0": "-O0", "O1": "-O1"}

#: Default retained base-docs dir (read-only reuse, never regenerated).
DEFAULT_BASE_DOCS = "/tmp/hello-closure-fd2/out"

#: Default docs-list filename inside OUTDIR when --docs-list is absent.
DEFAULT_DOCS_LIST_NAME = "docs.txt"

#: The case Main doc's output name (renamed, never Main.jstg.json, so a
#: stale or Hello Main doc can never be mistaken for this fixture's own).
CASE_DOC_NAME = "case.jstg.json"

#: Bounded child timeouts (seconds).
FRONTEND_TIMEOUT = 600
PROBE_TIMEOUT = 60

#: Default pinned ghc-internal source dir for --extra-module (read-only).
DEFAULT_GHC_INTERNAL_SRC = (
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"
    "/libraries/ghc-internal/src"
)

#: Extra-module names: capitalized dotted Haskell modules.
EXTRA_MODULE_RE = re.compile(r"[A-Z][A-Za-z0-9_']*(?:\.[A-Z][A-Za-z0-9_']*)*")

#: `-main-is` takes Module.path.function; module components are capitalized.
MAIN_IS_RE = re.compile(r"([A-Z][A-Za-z0-9_']*(?:\.[A-Z][A-Za-z0-9_']*)*)\.([A-Za-z][A-Za-z0-9_']*)")

# Note [B3 Python Tooling Perf]: the module-declaration probe is compiled
# once (``module_of_source`` runs per fixture source file); same pattern
# and ``match`` shape, so detected modules are byte-identical.
_MODULE_DECL_RE = re.compile(r"module\s+([A-Za-z][A-Za-z0-9_.']*)\b")


class UsageError(Exception):
    """rc2: bad CLI use or bad inputs (message already says what to fix)."""


class ExportError(Exception):
    """rc1: the export itself failed (frontend refusal, timeout, I/O)."""


# ---------------------------------------------------------------------------
# Pure helpers (unit-testable; no I/O, no subprocess, no sys.exit).
# ---------------------------------------------------------------------------

def repo_root_for(script_path: str | os.PathLike[str]) -> Path:
    """Repo root for a script living in the repo's ``scripts/`` dir."""
    return Path(script_path).resolve().parent.parent


def fixture_dir_for(repo_root: str | os.PathLike[str], fixture: str) -> Path:
    """Fixture source dir for a validated fixture name (pure join)."""
    return Path(repo_root) / "tests" / "e2e" / "fixtures" / "jarhello" / fixture


def opt_flag(opt: str) -> str:
    """Map a validated OPT spelling to its frontend flag; raise UsageError."""
    try:
        return OPT_FLAGS[opt]
    except KeyError:
        raise UsageError(f"unknown OPT {opt!r}: want one of {sorted(OPT_FLAGS)}") from None


def parse_main_is(spec: str) -> tuple[str, str]:
    """Split ``Mod.path.fn`` into (module, function); raise UsageError."""
    m = MAIN_IS_RE.fullmatch(spec)
    if not m:
        raise UsageError(
            f"bad --main-is {spec!r}: want Module.path.function "
            "(capitalized module components, dotted, then the function name)"
        )
    return m.group(1), m.group(2)


def main_is_module_file(module: str) -> str:
    """Relative ``.hs`` path of a main-is module inside its fixture dir."""
    return module.replace(".", "/") + ".hs"


def validate_selection(fixture: str, opt: str, main_is: str | None) -> tuple[str, str | None]:
    """Validate the frozen FIXTURE/OPT/MAIN_IS triple; raise UsageError.

    Returns (opt_flag, main_is_module_or_None). Mismatches in either
    direction fail: --main-is outside othermain, or othermain without it.
    """
    if fixture not in FIXTURES:
        raise UsageError(f"unknown fixture {fixture!r}: want one of {list(FIXTURES)}")
    flag = opt_flag(opt)
    module: str | None = None
    if main_is is not None:
        module, _ = parse_main_is(main_is)
        if fixture != MAIN_IS_FIXTURE:
            raise UsageError(f"--main-is {main_is!r} is only valid with fixture {MAIN_IS_FIXTURE!r}, not {fixture!r}")
    elif fixture == MAIN_IS_FIXTURE:
        raise UsageError(f"fixture {MAIN_IS_FIXTURE!r} requires --main-is Mod.fn (e.g. Other.start)")
    return flag, module


def case_output_name(exported_doc: str) -> str:
    """Output name for an exported doc: Main is renamed, others verbatim."""
    if exported_doc == "Main.jstg.json":
        return CASE_DOC_NAME
    return exported_doc


def check_source_names(source_names: list[str]) -> None:
    """Refuse non-flat fixture source names (want top-level ``*.hs``)."""
    for name in source_names:
        if "/" in name or not name.endswith(".hs") or name == ".hs":
            raise UsageError(f"bad fixture source name {name!r}: want top-level <Module>.hs")


def module_name_of(source: Path) -> str:
    """Module name declared by a fixture source (``module X ... where``).

    The frontend exports one doc per MODULE, not per filename
    (``HelloMain.hs`` declares ``module Main`` and yields
    ``Main.jstg.json``), so expectations derive from headers. A
    headerless source is implicitly ``Main`` (the GHC rule); anything
    unreadable fails loud.
    """
    try:
        text = source.read_text(encoding="utf-8")
    except OSError as e:
        raise UsageError(f"cannot read fixture source {source}: {e}") from e
    for line in text.splitlines():
        s = line.strip()
        if not s or s.startswith("--") or s.startswith("{-#"):
            continue
        m = _MODULE_DECL_RE.match(s)
        if m:
            return m.group(1)
        return "Main"
    return "Main"


def expected_case_docs(modules: list[str]) -> dict[str, str]:
    """Map exported doc name -> OUTDIR name, one doc per case MODULE.

    ``Main.jstg.json`` becomes ``case.jstg.json``; every other module doc
    keeps its name. Duplicate modules (two sources declaring one module)
    are refused: the export would be ambiguous.
    """
    expected: dict[str, str] = {}
    for mod in modules:
        exported = mod + ".jstg.json"
        if exported in expected:
            raise UsageError(
                f"duplicate case module {mod!r}: two fixture sources declare one module"
            )
        expected[exported] = case_output_name(exported)
    return expected


def c_sort_key(path: str) -> bytes:
    """LC_ALL=C sort key: raw UTF-8 bytes (UTF-8 preserves code-point order)."""
    return path.encode("utf-8")


def merge_docs_list(base_docs: list[str], case_docs: list[str]) -> list[str]:
    """Merge base + case doc paths into the LC_ALL=C sorted docs list.

    Any overlap (a case doc already listed as a base doc) is refused
    loudly: it means OUTDIR pollutes the base dir or vice versa.
    """
    overlap = set(base_docs) & set(case_docs)
    if overlap:
        raise UsageError(
            "case doc already listed as a base doc (OUTDIR must not live "
            f"inside --base-docs): {sorted(overlap, key=c_sort_key)}"
        )
    return sorted([*base_docs, *case_docs], key=c_sort_key)


def find_collisions(base_names: list[str], case_modules: list[str]) -> list[str]:
    """Base doc basenames that collide with case module docs (must be empty)."""
    wanted = {m + ".jstg.json" for m in case_modules}
    return sorted([n for n in base_names if n in wanted], key=c_sort_key)


def check_no_base_collision(base_names: list[str], case_modules: list[str]) -> None:
    """Refuse a base-docs dir holding a doc a case module would shadow."""
    collisions = find_collisions(base_names, case_modules)
    if collisions:
        raise UsageError(
            "base-docs dir holds a doc the case export would shadow "
            f"(duplicate module; refusing to disambiguate silently): {collisions}"
        )


def validate_extra_modules(mods: list[str] | None) -> list[str]:
    """Validate --extra-module names; refuse bad shapes and duplicates.

    Returns sorted unique names (deterministic regardless of CLI order).
    """
    if not mods:
        return []
    for m in mods:
        if not EXTRA_MODULE_RE.fullmatch(m):
            raise UsageError(
                f"bad --extra-module {m!r}: want a capitalized dotted Haskell "
                "module name (e.g. GHC.Internal.System.Exit)"
            )
    seen: set[str] = set()
    dupes: set[str] = set()
    for m in mods:
        if m in seen:
            dupes.add(m)
        seen.add(m)
    if dupes:
        raise UsageError(
            f"duplicate --extra-module (refusing to export twice): "
            f"{sorted(dupes, key=c_sort_key)}"
        )
    return sorted(seen, key=c_sort_key)


def extra_module_relpath(module: str) -> str:
    """Relative source path (no extension) for an extra module.

    Dotted hierarchies map to nested dirs: ``A.B.C`` -> ``A/B/C``.
    """
    return module.replace(".", "/")


def extra_module_docname(module: str) -> str:
    """JSTG doc basename for an extra module (verbatim, never renamed)."""
    return module + ".jstg.json"


def find_extra_collisions(
    base_names: list[str],
    case_out_names: list[str],
    extra_modules: list[str],
) -> dict[str, list[str]]:
    """Extra docnames colliding with base or case outputs (both must be empty)."""
    base_set = set(base_names)
    case_set = set(case_out_names)
    # Note [B3 Python Tooling Perf]: single pass computing each docname once
    # (the old twin comprehensions evaluated ``extra_module_docname`` twice
    # per module); duplicates and order are preserved pre-sort, so the
    # sorted hits — and the refusal strings built from them — are identical.
    base_hit: list[str] = []
    case_hit: list[str] = []
    for m in extra_modules:
        d = extra_module_docname(m)
        if d in base_set:
            base_hit.append(d)
        if d in case_set:
            case_hit.append(d)
    base_hit.sort(key=c_sort_key)
    case_hit.sort(key=c_sort_key)
    return {"base": base_hit, "case": case_hit}


def check_no_extra_collision(
    base_names: list[str],
    case_out_names: list[str],
    extra_modules: list[str],
) -> None:
    """Refuse extra modules that would shadow base or case docs."""
    hits = find_extra_collisions(base_names, case_out_names, extra_modules)
    if hits["base"]:
        raise UsageError(
            "base-docs dir already holds an extra-module doc "
            f"(refusing to shadow retained docs): {hits['base']}"
        )
    if hits["case"]:
        raise UsageError(
            "case export already writes an extra-module doc name "
            f"(duplicate module; refusing to disambiguate silently): {hits['case']}"
        )


def merge_docs_list_with_extra(
    base_docs: list[str],
    case_docs: list[str],
    extra_docs: list[str],
) -> list[str]:
    """Merge base + case + extra doc paths into the LC_ALL=C sorted docs list.

    Any overlap is refused loudly: base/case overlap means OUTDIR pollutes
    the base dir; extra overlapping base or case means a duplicate module.
    """
    base_case = set(base_docs) & set(case_docs)
    if base_case:
        raise UsageError(
            "case doc already listed as a base doc (OUTDIR must not live "
            f"inside --base-docs): {sorted(base_case, key=c_sort_key)}"
        )
    base_extra = set(base_docs) & set(extra_docs)
    if base_extra:
        raise UsageError(
            "extra doc already listed as a base doc (OUTDIR must not live "
            f"inside --base-docs): {sorted(base_extra, key=c_sort_key)}"
        )
    case_extra = set(case_docs) & set(extra_docs)
    if case_extra:
        raise UsageError(
            "extra doc already listed as a case doc "
            f"(duplicate module output): {sorted(case_extra, key=c_sort_key)}"
        )
    return sorted([*base_docs, *case_docs, *extra_docs], key=c_sort_key)


def frontend_argv(
    frontend: str,
    jstg_out: str,
    outputdir: str,
    flag: str,
    main_is: str | None,
    sources: list[str],
) -> list[str]:
    """Exact frontend argv (list form; never rendered through a shell)."""
    argv = [frontend, "--jstg-out", jstg_out, flag]
    if main_is is not None:
        argv += ["-main-is", main_is]
    argv += ["-no-link", "-outputdir", outputdir, *sources]
    return argv


def extra_frontend_flags(
    *,
    opt_flag_value: str,
    gen_build: str,
    src_dir: str,
    src_include: str,
    gen_include: str,
    rts_include: str,
    cabal_macros: str,
) -> list[str]:
    """Stable frontend flags for extra modules (no scratch paths, no targets).

    Exact retained fd1 recipe (RUN-closure-fd1.sh): case opt, -no-link,
    unit-id, generated-first -i dirs (G, SRCROOT, G/autogen), pinned
    language + warning flags, BIGNUM_NATIVE, pinned -I headers (SI,
    G/include, RI), and forced cabal_macros.h via -optP. Every flag is
    recorded in provenance; --ghc-libdir/--jstg-out/-outputdir are
    mechanical (libdir recorded separately, the rest are scratch).
    """
    return [
        opt_flag_value,
        "-no-link",
        "-this-unit-id", "ghc-internal",
        "-i" + gen_build,
        "-i" + src_dir,
        "-i" + gen_build + "/autogen",
        "-XHaskell2010", "-XNoImplicitPrelude",
        "-Wcompat", "-Wnoncanonical-monad-instances",
        "-DBIGNUM_NATIVE",
        "-I" + src_include,
        "-I" + gen_include,
        "-I" + rts_include,
        "-optP-include", "-optP" + cabal_macros,
    ]


def extra_frontend_argv(
    *,
    frontend: str,
    ghc_libdir: str,
    jstg_out: str,
    outputdir: str,
    extra_flags: list[str],
    targets: list[str],
) -> list[str]:
    """Exact frontend argv for extra modules (list form; never via a shell).

    Follows RUN-closure-fd1.sh order (--ghc-libdir, --jstg-out, flags,
    -outputdir, file-path targets); -outputdir sits after the profile
    flags here rather than before -i as in the shell script, which GHC
    parses identically (mechanical placement, recorded as discipline).
    """
    return [
        frontend,
        "--ghc-libdir", ghc_libdir,
        "--jstg-out", jstg_out,
        *extra_flags,
        "-outputdir", outputdir,
        *targets,
    ]


def build_provenance(
    *,
    fixture: str,
    fixture_dir: str,
    opt: str,
    opt_flag_value: str,
    main_is: str | None,
    main_is_module: str | None,
    frontend_path: str,
    frontend_sha256: str,
    frontend_flags: list[str],
    frontend_sources: list[str],
    ghc_path: str,
    ghc_version: str,
    ghc_sha256: str,
    base_docs_dir: str,
    base_docs_count: int,
    sources: list[dict[str, str]],
    case_docs: list[dict[str, str]],
    docs_list_path: str,
    docs_list_sha256: str,
) -> dict:
    """Provenance record (deterministic: no timestamps, no scratch paths)."""
    return {
        "base_docs": {"count": base_docs_count, "dir": base_docs_dir},
        "case_docs": case_docs,
        "docs_list": {
            "count": base_docs_count + len(case_docs),
            "path": docs_list_path,
            "sha256": docs_list_sha256,
        },
        "fixture": fixture,
        "fixture_dir": fixture_dir,
        "frontend": {
            "flags": frontend_flags,
            "path": frontend_path,
            "sha256": frontend_sha256,
            "sources": frontend_sources,
        },
        "ghc": {"path": ghc_path, "sha256": ghc_sha256, "version": ghc_version},
        "main_is": main_is,
        "main_is_module": main_is_module,
        "opt": opt,
        "opt_flag": opt_flag_value,
        "schema": PROVENANCE_SCHEMA,
        "sources": sources,
        "tool": f"{TOOL} {TOOL_VERSION}",
    }


def attach_extra_provenance(
    record: dict,
    *,
    extra_module_records: list[dict],
    extra_flags: list[str],
    extra_targets: list[str],
    ghc_internal_src_dir: str,
    gen_build: str,
    src_include: str,
    gen_include: str,
    rts_include: str,
    cabal_macros: str,
    ghc_libdir: str,
) -> dict:
    """Copy a base provenance record with extra-module closure keys.

    Pure; deterministic (no timestamps, no scratch paths: all inputs are
    pinned store paths and OUTDIR outputs). Backward-compatible extension:
    no-extra records are unchanged. No qualification claim beyond export.
    """
    out = dict(record)
    out["docs_list"] = dict(record["docs_list"])
    out["docs_list"]["count"] = (
        int(record["docs_list"]["count"]) + len(extra_module_records)
    )
    out["extra_cabal_macros"] = cabal_macros
    out["extra_flags"] = list(extra_flags)
    out["extra_gen_build"] = gen_build
    out["extra_gen_include"] = gen_include
    out["extra_ghc_libdir"] = ghc_libdir
    out["extra_modules"] = [dict(r) for r in extra_module_records]
    out["extra_rts_include"] = rts_include
    out["extra_src_include"] = src_include
    out["extra_targets"] = list(extra_targets)
    out["ghc_internal_src"] = {"dir": ghc_internal_src_dir}
    return out


# ---------------------------------------------------------------------------
# Credential stripping (pure core; the environ snapshot is the only I/O).
# ---------------------------------------------------------------------------

#: Exact variable names that never reach a child.
_STRIPPED_EXACT = frozenset({
    "SSH_AUTH_SOCK",
    "SSH_AGENT_PID",
    "GPG_AGENT_INFO",
    "KUBECONFIG",
    "DOCKER_CONFIG",
    "NPM_TOKEN",
    "CI_JOB_TOKEN",
    "GITHUB_TOKEN",
    "GH_TOKEN",
})

#: Case-insensitive substrings marking a credential variable.
_STRIPPED_SUBSTRINGS = (
    "API_KEY",
    "APIKEY",
    "AUTHTOKEN",
    "AUTH_TOKEN",
    "CLIENT_SECRET",
    "CREDENTIAL",
    "PASSPHRASE",
    "PASSWD",
    "PASSWORD",
    "PRIVATE_KEY",
    "SECRET",
    "TOKEN",
)

#: Case-insensitive prefixes marking a credential variable.
_STRIPPED_PREFIXES = (
    "AWS_",
    "AZURE_",
    "CARGO_REGISTRY",
    "DOCKER_",
    "GCP_",
    "GCLOUD_",
    "GH_",
    "GITHUB_",
    "GOOGLE_",
    "GPG_",
    "KUBE_",
    "NPM_",
    "SSH_",
)


def is_credential_var(name: str) -> bool:
    """True when an env var name carries credentials (pure predicate)."""
    if name in _STRIPPED_EXACT:
        return True
    upper = name.upper()
    if any(upper.startswith(p) for p in _STRIPPED_PREFIXES):
        return True
    return any(s in upper for s in _STRIPPED_SUBSTRINGS)


def strip_credentials(env: dict[str, str]) -> dict[str, str]:
    """Copy an env mapping minus credential variables (pure)."""
    return {k: v for k, v in env.items() if not is_credential_var(k)}


def child_env() -> dict[str, str]:
    """Credential-stripped copy of the current environment for children."""
    return strip_credentials(dict(os.environ))


# ---------------------------------------------------------------------------
# I/O helpers (thin; all policy lives in the pure helpers above).
# ---------------------------------------------------------------------------

def sha256_file(path: Path) -> str:
    """Hex SHA-256 of a file's bytes."""
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def run_bounded(
    argv: list[str],
    *,
    timeout: int,
    cwd: Path | None = None,
) -> subprocess.CompletedProcess[str]:
    """Run argv with a whole-process-group timeout and a stripped env.

    Uses the repo's process-group runner (scripts/procgroup.py) so a
    timeout ends grandchildren too; argv-style, no shell, no network.
    """
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    try:
        import procgroup
    except ImportError as e:
        raise ExportError(f"cannot import the bounded runner scripts/procgroup.py: {e}") from None
    finally:
        sys.path.pop(0)
    try:
        return procgroup.run(argv, cwd=cwd, env=child_env(), capture_output=True, text=True, timeout=timeout)
    except subprocess.TimeoutExpired as e:
        raise ExportError(f"timed out after {timeout}s: {argv[0]}") from e
    except OSError as e:
        raise ExportError(f"cannot run {argv[0]}: {e}") from e


def ghc_numeric_version(ghc: str) -> str:
    """Probe the pinned GHC's version (bounded; loud on failure)."""
    proc = run_bounded([ghc, "--numeric-version"], timeout=PROBE_TIMEOUT)
    if proc.returncode != 0:
        raise ExportError(f"{ghc} --numeric-version exited {proc.returncode}: {proc.stderr.strip()}")
    version = proc.stdout.strip()
    if not version:
        raise ExportError(f"{ghc} --numeric-version printed nothing")
    return version


def oracle_root_of(ghc_bin: Path) -> Path:
    """Oracle root (parent of bin/) for a GHC binary path."""
    return ghc_bin.resolve().parent.parent


def find_extra_recipe_dirs(
    *,
    ghc_bin: Path,
    src_dir: Path,
) -> dict[str, str]:
    """Locate the exact fd1 recipe dirs (loud if any is missing).

    Returns absolute paths for gen_build (G), src_include (SI),
    gen_include (G/include), rts_include (RI), cabal_macros
    (G/autogen/cabal_macros.h), and ghc_libdir (O/lib). All are required:
    a missing dir means --ghc is not the pinned 9.14 oracle or
    --ghc-internal-src is not the pinned tree.
    """
    oracle = oracle_root_of(ghc_bin)
    gen_build_path = (
        oracle / "stage2" / "build" / "host" / "aarch64-apple-darwin"
        / "ghc-internal-9.1400.0" / "build"
    )
    if not (gen_build_path.is_dir()
            and (gen_build_path / "GHC" / "Internal" / "Prim.hs").is_file()):
        raise UsageError(
            f"missing generated ghc-internal build dir under {oracle} "
            f"(want {gen_build_path} with GHC/Internal/Prim.hs; "
            "--ghc must be the pinned 9.14 oracle)"
        )
    gen_include = gen_build_path / "include"
    if not gen_include.is_dir():
        raise UsageError(f"missing generated include dir {gen_include}")
    cabal_macros = gen_build_path / "autogen" / "cabal_macros.h"
    if not cabal_macros.is_file():
        raise UsageError(f"missing forced macros header {cabal_macros}")
    src_include = src_dir.parent / "include"
    if not src_include.is_dir():
        raise UsageError(
            f"missing ghc-internal include dir {src_include} "
            "(sibling of --ghc-internal-src; want the pinned tree)"
        )
    rts_include = oracle / "lib" / "aarch64-apple-darwin" / "rts-1.0.3" / "include"
    if not rts_include.is_dir():
        raise UsageError(
            f"missing rts include dir under {oracle} "
            f"(want {rts_include}; --ghc must be the pinned 9.14 oracle)"
        )
    ghc_libdir = oracle / "lib"
    if not ghc_libdir.is_dir():
        raise UsageError(f"missing GHC libdir {ghc_libdir}")
    return {
        "cabal_macros": os.path.abspath(cabal_macros),
        "gen_build": os.path.abspath(gen_build_path),
        "gen_include": os.path.abspath(gen_include),
        "ghc_libdir": os.path.abspath(ghc_libdir),
        "rts_include": os.path.abspath(rts_include),
        "src_include": os.path.abspath(src_include),
    }


def find_extra_source(
    src_dir: Path,
    gen_build: Path,
    module: str,
) -> tuple[Path, str, str]:
    """Locate an extra module's .hs file, generated-first; loud if missing.

    Returns (path, kind, origin): generated G artifacts win (including the
    preprocessed .hs for .hsc modules and Prim.hs, which exists nowhere
    else); otherwise the pinned src .hs. A .hsc source without a generated
    .hs is refused loudly: hand-synthesizing it is prohibited, so the
    module cannot be exported on this platform/oracle.
    """
    rel = extra_module_relpath(module)
    gen_hs = gen_build / (rel + ".hs")
    if gen_hs.is_file():
        return (gen_hs, "hs", "generated")
    src_hs = src_dir / (rel + ".hs")
    if src_hs.is_file():
        return (src_hs, "hs", "source")
    src_hsc = src_dir / (rel + ".hsc")
    if src_hsc.is_file():
        raise UsageError(
            f"--extra-module {module!r}: {src_hsc} is a .hsc source with no "
            f"preprocessed {gen_hs} in the generated build dir "
            "(refusing to hand-synthesize; the module is unavailable "
            "on this platform/oracle)"
        )
    raise UsageError(
        f"--extra-module {module!r}: neither {gen_hs} nor {src_hs} exists "
        f"(--ghc-internal-src {src_dir})"
    )


def snapshot_base_docs(base_dir: Path) -> list[str]:
    """Absolute base doc paths, snapshotted before any OUTDIR write."""
    if not base_dir.is_dir():
        raise UsageError(f"--base-docs {base_dir} is not a directory")
    docs = sorted(
        (os.path.abspath(p) for p in base_dir.glob("*.jstg.json")),
        key=c_sort_key,
    )
    if not docs:
        raise UsageError(f"--base-docs {base_dir} holds no *.jstg.json (refusing an empty base)")
    return docs


def snapshot_fixture_sources(fixture_dir: Path, fixture: str) -> list[Path]:
    """Fixture ``*.hs`` sources, sorted; loud when the fixture is missing."""
    if not fixture_dir.is_dir():
        raise UsageError(
            f"missing fixture {fixture!r}: {fixture_dir} does not exist "
            "(the jarhello fixtures live under tests/e2e/fixtures/jarhello/)"
        )
    sources = sorted(fixture_dir.glob("*.hs"))
    if not sources:
        raise UsageError(f"missing fixture {fixture!r}: {fixture_dir} holds no *.hs sources")
    return sources


def write_bytes_atomic(path: Path, data: bytes) -> None:
    """Write bytes via tmp + rename so a crash never leaves a half file."""
    tmp = path.with_name(path.name + ".tmp")
    tmp.write_bytes(data)
    os.replace(tmp, path)


def parse_cli(argv: list[str] | None) -> argparse.Namespace:
    """CLI parser for the frozen variant interface (argparse exits rc2)."""
    p = argparse.ArgumentParser(
        prog=TOOL,
        description="Export one jarhello variant case's JSTG doc(s) over retained base docs.",
    )
    p.add_argument("--fixture", required=True, help=f"case name: one of {', '.join(FIXTURES)}")
    p.add_argument("--opt", required=True, help="optimization: O0 or O1")
    p.add_argument("--main-is", default=None, metavar="Mod.fn",
                   help="main-is routing (e.g. Other.start); only valid with --fixture othermain")
    p.add_argument("--base-docs", default=DEFAULT_BASE_DOCS, help=f"retained base-docs dir (default {DEFAULT_BASE_DOCS})")
    p.add_argument("--frontend", required=True, help="pinned ghc-jvm-frontend binary")
    p.add_argument("--ghc", required=True, help="pinned GHC binary (version probe + provenance)")
    p.add_argument("--out", required=True, metavar="OUTDIR", help="output dir for case docs + provenance")
    p.add_argument("--docs-list", default=None, metavar="PATH", help="per-case docs list path (default OUTDIR/docs.txt)")
    p.add_argument("--extra-module", action="append", default=None, metavar="Mod.Name",
                   help="extra ghc-internal module to export (repeatable; e.g. GHC.Internal.System.Exit)")
    p.add_argument("--extra-opt", default=None, metavar="O0|O1",
                   help="opt profile for --extra-module (default: case --opt). Extras extend the"
                   " retained base, so use the base profile (O0 extras clash with the O1 base"
                   " when unboxing changes field representations).")
    p.add_argument("--ghc-internal-src", default=DEFAULT_GHC_INTERNAL_SRC, metavar="DIR",
                   help=f"ghc-internal src dir for --extra-module (default {DEFAULT_GHC_INTERNAL_SRC})")
    return p.parse_args(argv)


def main(argv: list[str] | None = None) -> int:
    """CLI entry: validate (rc2), export (rc1 on failure), write outputs."""
    try:
        args = parse_cli(argv)
        return run(
            fixture=args.fixture,
            opt=args.opt,
            main_is=args.main_is,
            base_docs=args.base_docs,
            frontend=args.frontend,
            ghc=args.ghc,
            out=args.out,
            docs_list=args.docs_list,
            extra_modules=args.extra_module,
            ghc_internal_src=args.ghc_internal_src,
            extra_opt=args.extra_opt,
        )
    except UsageError as e:
        print(f"{TOOL}: {e}", file=sys.stderr)
        return 2
    except ExportError as e:
        print(f"{TOOL}: {e}", file=sys.stderr)
        return 1
    except KeyboardInterrupt:
        print(f"{TOOL}: interrupted", file=sys.stderr)
        return 1


def run(
    *,
    fixture: str,
    opt: str,
    main_is: str | None,
    base_docs: str,
    frontend: str,
    ghc: str,
    out: str,
    docs_list: str | None,
    extra_modules: list[str] | None = None,
    ghc_internal_src: str | None = None,
    extra_opt: str | None = None,
    repo_root: str | os.PathLike[str] | None = None,
) -> int:
    """Implement the frozen variant interface; raise UsageError/ExportError."""
    flag, main_is_module = validate_selection(fixture, opt, main_is)
    # Extras extend the retained base: they compile at the base profile
    # (O0 extras mislink against the O1 base when unboxing changes field
    # representations). Default is the case opt for standalone use.
    extra_flag = opt_flag(extra_opt) if extra_opt is not None else flag
    extra_mods = validate_extra_modules(extra_modules)
    root = Path(repo_root) if repo_root is not None else repo_root_for(__file__)
    fixture_dir = fixture_dir_for(root, fixture)
    base_dir = Path(base_docs)
    out_dir = Path(out)
    # Absolute: the extra-module export runs the frontend under cwd=scratch,
    # so a relative --frontend/--ghc would not resolve there (intake fix).
    frontend_bin = Path(os.path.abspath(frontend))
    ghc_bin = Path(os.path.abspath(ghc))

    if not frontend_bin.is_file():
        raise UsageError(f"--frontend {frontend_bin} does not exist (pass the pinned ghc-jvm-frontend binary)")
    if not os.access(frontend_bin, os.X_OK):
        raise UsageError(f"--frontend {frontend_bin} is not executable")
    if not ghc_bin.is_file():
        raise UsageError(f"--ghc {ghc_bin} does not exist (pass the pinned GHC binary)")
    if not os.access(ghc_bin, os.X_OK):
        raise UsageError(f"--ghc {ghc_bin} is not executable")

    # Snapshot inputs before writing anything.
    base_paths = snapshot_base_docs(base_dir)
    base_names = [os.path.basename(p) for p in base_paths]
    sources = snapshot_fixture_sources(fixture_dir, fixture)
    source_names = [p.name for p in sources]
    check_source_names(source_names)
    expected = expected_case_docs([module_name_of(p) for p in sources])
    case_modules = sorted(doc[: -len(".jstg.json")] for doc in expected)
    check_no_base_collision(base_names, case_modules)
    if main_is_module is not None:
        want = fixture_dir / main_is_module_file(main_is_module)
        if not want.is_file():
            raise UsageError(f"--main-is {main_is!r}: {want} does not exist in fixture {fixture!r}")

    # Bounded closure inputs: recipe dirs + per-module .hs files, all
    # snapshotted before any OUTDIR write. Ignored when no --extra-module.
    recipe: dict[str, str] = {}
    extra_sources: dict[str, tuple[Path, str, str]] = {}
    if extra_mods:
        src_dir = Path(ghc_internal_src or DEFAULT_GHC_INTERNAL_SRC)
        if not src_dir.is_dir():
            raise UsageError(f"--ghc-internal-src {src_dir} is not a directory")
        recipe = find_extra_recipe_dirs(ghc_bin=ghc_bin, src_dir=src_dir)
        gen_build_path = Path(recipe["gen_build"])
        for mod in extra_mods:
            extra_sources[mod] = find_extra_source(src_dir, gen_build_path, mod)

    out_abs = os.path.abspath(out_dir)
    base_abs = os.path.abspath(base_dir)
    if out_abs == base_abs or out_abs.startswith(base_abs + os.sep):
        raise UsageError(f"--out {out_dir} must not live inside --base-docs {base_dir} (it would pollute the retained dir)")
    fixture_root = os.path.abspath(fixture_dir_for(root, ""))
    if out_abs == os.path.abspath(fixture_dir) or out_abs.startswith(fixture_root + os.sep):
        raise UsageError(f"--out {out_dir} must not live inside the fixture tree {fixture_root}")
    docs_list_path = Path(docs_list) if docs_list is not None else out_dir / DEFAULT_DOCS_LIST_NAME
    case_out_paths = {exported: os.path.abspath(out_dir / name) for exported, name in expected.items()}
    extra_out_paths: dict[str, str] = {}
    if extra_mods:
        case_out_names = [os.path.basename(p) for p in case_out_paths.values()]
        check_no_extra_collision(base_names, case_out_names, extra_mods)
        extra_out_paths = {
            mod: os.path.abspath(out_dir / extra_module_docname(mod)) for mod in extra_mods
        }
        merge_docs_list_with_extra(
            base_paths,
            sorted(case_out_paths.values(), key=c_sort_key),
            sorted(extra_out_paths.values(), key=c_sort_key),
        )  # overlap check now, merge later
    else:
        merge_docs_list(base_paths, sorted(case_out_paths.values(), key=c_sort_key))  # overlap check now, merge later

    try:
        out_dir.mkdir(parents=True, exist_ok=True)
        docs_list_path.parent.mkdir(parents=True, exist_ok=True)
    except OSError as e:
        raise ExportError(f"cannot create output dirs: {e}") from e

    # Identity probes before the heavy export, so a dead GHC fails fast
    # instead of after minutes of compilation.
    try:
        frontend_sha = sha256_file(frontend_bin)
        ghc_sha = sha256_file(ghc_bin)
    except OSError as e:
        raise ExportError(f"cannot hash tool binaries: {e}") from e
    ghc_version = ghc_numeric_version(str(ghc_bin))
    if extra_mods and not ghc_version.startswith("9.14"):
        raise UsageError(
            f"--extra-module needs the pinned GHC 9.14 oracle, not {ghc_version} "
            f"({ghc_bin})"
        )

    # Copy sources to scratch and compile there: the fixture tree (owned by
    # the E2E-correction owner) is never written, and a concurrent fixture
    # edit cannot race the export.
    with tempfile.TemporaryDirectory(prefix="jarhello-case-") as tmp:
        scratch = Path(tmp)
        srcdir = scratch / "src"
        jstgdir = scratch / "jstg"
        objdir = scratch / "obj"
        srcdir.mkdir()
        try:
            for src in sources:
                shutil.copyfile(src, srcdir / src.name)
        except OSError as e:
            raise ExportError(f"cannot stage fixture sources: {e}") from e
        argv = frontend_argv(str(frontend_bin), str(jstgdir), str(objdir), flag, main_is, source_names)
        proc = run_bounded(argv, timeout=FRONTEND_TIMEOUT, cwd=srcdir)
        if proc.returncode != 0:
            raise ExportError(
                f"frontend exited {proc.returncode} over fixture {fixture!r} "
                f"({flag}{' -main-is ' + main_is if main_is else ''}): {proc.stderr.strip()}"
            )
        # Every fixture source must have produced exactly its doc; a
        # missing doc fails loud here and never falls back to any
        # previously exported (e.g. Hello Main) doc.
        missing = [d for d in expected if not (jstgdir / d).is_file()]
        if missing:
            have = sorted(p.name for p in jstgdir.glob("*.jstg.json")) if jstgdir.is_dir() else []
            raise ExportError(
                f"frontend wrote no {missing} for fixture {fixture!r} (wrote: {have}); "
                "refusing to substitute any retained doc"
            )
        try:
            for exported, dest in case_out_paths.items():
                dest_path = Path(dest)
                dest_path.parent.mkdir(parents=True, exist_ok=True)
                tmp_dest = dest_path.with_name(dest_path.name + ".tmp")
                shutil.copyfile(jstgdir / exported, tmp_dest)
                os.replace(tmp_dest, dest_path)
        except OSError as e:
            raise ExportError(f"cannot write case docs to {out_dir}: {e}") from e

        # Bounded closure export: one frontend run over the extra .hs file
        # paths at the exact fd1 recipe. Transitive dependencies compile
        # too (and must all serialize; the fd1 unloaded-Float caveat still
        # applies and fails loud here), but only the requested modules'
        # docs are copied to OUTDIR: the base already holds the rest, and
        # anything still missing is added via more --extra-module, loudly.
        if extra_mods:
            extra_jstgdir = scratch / "jstg-extra"
            extra_objdir = scratch / "obj-extra"
            src_abs = os.path.abspath(src_dir)
            extra_flags = extra_frontend_flags(
                opt_flag_value=extra_flag,
                gen_build=recipe["gen_build"],
                src_dir=src_abs,
                src_include=recipe["src_include"],
                gen_include=recipe["gen_include"],
                rts_include=recipe["rts_include"],
                cabal_macros=recipe["cabal_macros"],
            )
            extra_targets = [os.path.abspath(p) for p, _, _ in
                             (extra_sources[m] for m in extra_mods)]
            extra_argv = extra_frontend_argv(
                frontend=str(frontend_bin),
                ghc_libdir=recipe["ghc_libdir"],
                jstg_out=str(extra_jstgdir),
                outputdir=str(extra_objdir),
                extra_flags=extra_flags,
                targets=extra_targets,
            )
            extra_proc = run_bounded(extra_argv, timeout=FRONTEND_TIMEOUT, cwd=scratch)
            if extra_proc.returncode != 0:
                raise ExportError(
                    f"frontend exited {extra_proc.returncode} over extra modules "
                    f"{extra_mods} ({flag}): {extra_proc.stderr.strip()}"
                )
            extra_missing = [
                m for m in extra_mods
                if not (extra_jstgdir / extra_module_docname(m)).is_file()
            ]
            if extra_missing:
                have = sorted(p.name for p in extra_jstgdir.glob("*.jstg.json")) if extra_jstgdir.is_dir() else []
                raise ExportError(
                    f"frontend wrote no {[extra_module_docname(m) for m in extra_missing]} "
                    f"for extra modules {extra_mods} (wrote: {have}); "
                    "refusing to substitute any retained doc"
                )
            try:
                for mod in extra_mods:
                    dest_path = Path(extra_out_paths[mod])
                    dest_path.parent.mkdir(parents=True, exist_ok=True)
                    tmp_dest = dest_path.with_name(dest_path.name + ".tmp")
                    shutil.copyfile(extra_jstgdir / extra_module_docname(mod), tmp_dest)
                    os.replace(tmp_dest, dest_path)
            except OSError as e:
                raise ExportError(f"cannot write extra docs to {out_dir}: {e}") from e

    # Docs list: fresh base snapshot + fresh case outputs (+ extra) only.
    if extra_mods:
        merged = merge_docs_list_with_extra(
            base_paths,
            sorted(case_out_paths.values(), key=c_sort_key),
            sorted(extra_out_paths.values(), key=c_sort_key),
        )
    else:
        merged = merge_docs_list(base_paths, sorted(case_out_paths.values(), key=c_sort_key))
    try:
        write_bytes_atomic(docs_list_path, ("".join(p + "\n" for p in merged)).encode("utf-8"))
    except OSError as e:
        raise ExportError(f"cannot write docs list {docs_list_path}: {e}") from e

    # Provenance last, so output SHAs describe bytes already on disk.
    try:
        source_records = [
            {"name": p.name, "path": os.path.abspath(p), "sha256": sha256_file(p)} for p in sources
        ]
        case_records = [
            {
                "module": exported[: -len(".jstg.json")],
                "name": expected[exported],
                "path": case_out_paths[exported],
                "sha256": sha256_file(Path(case_out_paths[exported])),
            }
            for exported in sorted(expected, key=c_sort_key)
        ]
        docs_list_abs = os.path.abspath(docs_list_path)
        record = build_provenance(
            fixture=fixture,
            fixture_dir=os.path.abspath(fixture_dir),
            opt=opt,
            opt_flag_value=flag,
            main_is=main_is,
            main_is_module=main_is_module,
            frontend_path=os.path.abspath(frontend_bin),
            frontend_sha256=frontend_sha,
            frontend_flags=[flag] + (["-main-is", main_is] if main_is is not None else []),
            frontend_sources=source_names,
            ghc_path=os.path.abspath(ghc_bin),
            ghc_version=ghc_version,
            ghc_sha256=ghc_sha,
            base_docs_dir=base_abs,
            base_docs_count=len(base_paths),
            sources=source_records,
            case_docs=case_records,
            docs_list_path=docs_list_abs,
            docs_list_sha256=sha256_file(docs_list_path),
        )
        if extra_mods:
            extra_module_records = []
            for mod in extra_mods:
                src_path, kind, origin = extra_sources[mod]
                extra_module_records.append({
                    "doc": extra_module_docname(mod),
                    "kind": kind,
                    "module": mod,
                    "origin": origin,
                    "path": extra_out_paths[mod],
                    "sha256": sha256_file(Path(extra_out_paths[mod])),
                    "source_path": os.path.abspath(src_path),
                    "source_sha256": sha256_file(src_path),
                })
            record = attach_extra_provenance(
                record,
                extra_module_records=extra_module_records,
                extra_flags=extra_flags,
                extra_targets=extra_targets,
                ghc_internal_src_dir=src_abs,
                gen_build=recipe["gen_build"],
                src_include=recipe["src_include"],
                gen_include=recipe["gen_include"],
                rts_include=recipe["rts_include"],
                cabal_macros=recipe["cabal_macros"],
                ghc_libdir=recipe["ghc_libdir"],
            )
        write_bytes_atomic(out_dir / "provenance.json", json.dumps(
            record, sort_keys=True, separators=(",", ":"), ensure_ascii=False).encode("utf-8"))
    except OSError as e:
        raise ExportError(f"cannot write provenance for fixture {fixture!r}: {e}") from e
    return 0


if __name__ == "__main__":
    sys.exit(main())
