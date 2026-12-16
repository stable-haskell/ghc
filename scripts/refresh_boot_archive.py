#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""In-place atomic refresh of `.build/boot-archive/boot-archive.jar` & stamps.

Recompiles the prepared `.build/boot-archive/docs/*.jstg.json` boot library
(`ghc-internal`, `base`, `ghc-bignum`) with the current `.build/jvm` compiler
and RTS jars, regenerates `boot-links-stored.jar` (deterministic ZIP_STORED
`(1980, 1, 1, 0, 0, 0)` `.link.json` index matching `ExecutableJarAssembler`),
refreshes `producer-evidence.txt` + compiler/RTS SHA-256 stamps (and optional
`.build/testsuite-closure` stamp), re-emits `boot-archive-manifest.json`, and
atomically replaces each file in `.build/boot-archive/` so concurrent readers
never observe partial writes.

Wave 22A: `--reexport-docs` re-exports the `.jstg.json` docs from pinned
GHC 9.14 source in dependency order before the jar rebuild, and
`--frontend-cotune` selects the W18-1 co-tuning passes (`-O1
-fdicts-strict -fspec-constr -flate-dmd-anal`), recording the effective
`frontend_flags` in `producer-evidence.txt`, the manifest `profile` map
(schema-2 safe: `profile` is a free-form string map), and the JSON
summary. Without either flag the refresh stays a fast bytecode-only
rebuild with byte-identical behavior.

Wave 30F: `--o2-unfoldings` selects the Hadrian-equivalent `-O2`
cross-module unfolding set for `--reexport-docs` and records the full
`-O2 ...` `frontend_flags` the same way.

Boot-inventory staging: the snapshot is Hello-closure derived (204 + 3 =
207 docs), so Template-Haskell support modules
(`GHC.Internal.TH.Syntax`/`TH.Lib`/`TH.Lift`,
`GHC.Internal.Control.Monad.IO.Class`, `Data.Array.Byte`) are absent and
`--reexport-docs` alone can never add them (it only re-exports listed
docs). `--stage-th-support` (pinned `scripts/boot_inventory_th_support.txt`),
`--stage-list`, and `--stage-module` export the named modules from pinned
source with the built frontend, append them to `bootlib.index.json` in
staging order, and record `inventory_classes` in the manifest profile.
Without any staging flag the refresh stays a fast bytecode-only rebuild
with byte-identical behavior.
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
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

#: W25 selective frontend co-tuning passes recorded as boot-archive
#: producer metadata.
FRONTEND_FLAGS_DEFAULT = (
    "-fdicts-strict -fspec-constr -flate-dmd-anal -funbox-small-strict-fields"
)

#: Wave 22A: pinned frontend flag set for boot docs, mirroring
#: ``SourceDriver.FRONTEND_COTUNE_FLAGS`` (W18-1 selective co-tuning)
#: on top of the ``-O1`` opt: ``-O1 -fdicts-strict -fspec-constr
#: -flate-dmd-anal``. Recorded verbatim as ``frontend_flags`` in
#: ``producer-evidence.txt`` and the manifest ``profile`` map whenever
#: ``--frontend-cotune`` (or a cotuned ``--reexport-docs`` run)
#: declares the doc set carries these flags.
FRONTEND_OPT = "-O1"
FRONTEND_COTUNE_FLAGS = ("-fdicts-strict", "-fspec-constr", "-flate-dmd-anal")
FRONTEND_FLAGS = (FRONTEND_OPT, *FRONTEND_COTUNE_FLAGS)

#: Wave 30F: full ``-O2`` cross-module unfolding and specialization passes
#: recorded for ``--o2-unfoldings`` boot-doc re-exports, mirroring
#: ``SourceDriver.FRONTEND_O2_UNFOLDING_FLAGS`` (plus the W25 small-strict
#: field unboxing the Python-side co-tuning tuple otherwise lacks).
#: ``frontend_flags(cotune, o2_unfoldings=True)`` returns the full
#: ``-O2`` set verbatim.
FRONTEND_O2_OPT = "-O2"
FRONTEND_O2_UNFOLDING_FLAGS = (
    "-funbox-small-strict-fields",
    "-fexpose-all-unfoldings",
    "-fspecialise-aggressively",
)

#: Pinned GHC 9.14 oracle for doc re-export (same default as the Makefile
#: ``PINNED_GHC``). Only consulted for ``--reexport-docs``.
PINNED_GHC_ENV = "PINNED_GHC"

#: Pinned GHC source root for doc re-export (``libraries/ghc-internal``,
#: ``libraries/ghc-bignum``, ``libraries/base``). Only consulted for
#: ``--reexport-docs``.
GHC_ROOT_ENV = "GHC_JVM_GHC_ROOT"

#: Candidate library dirs (in order) under the GHC source root when
#: resolving a boot doc stem to its defining ``.hs`` source.
GHC_LIB_DIRS = ("libraries/ghc-internal", "libraries/ghc-bignum", "libraries/base")

#: Pinned Template-Haskell boot-inventory gap set: the exact five modules
#: the th/ link cluster needs beyond the Hello-closure core snapshot
#: (dependency order: TH.Lib/TH.Lift import TH.Syntax). Single source of
#: truth is the sibling inventory list; this tuple only mirrors it for
#: error messages. ``--stage-th-support`` reads the list file.
TH_SUPPORT_INVENTORY = ROOT / "scripts" / "boot_inventory_th_support.txt"

#: Boot-inventory classes: ``core`` (listed in the snapshot before
#: staging), ``th-support`` (the pinned TH gap set), ``extra`` (explicitly
#: staged but in neither pinned set).
BOOT_CLASS_CORE = "core"
BOOT_CLASS_TH_SUPPORT = "th-support"
BOOT_CLASS_EXTRA = "extra"

#: Well-formed dotted module stem (``GHC.Internal.TH.Syntax``).
STEM_RE = re.compile(r"[A-Za-z][A-Za-z0-9_']*(?:\.[A-Za-z][A-Za-z0-9_']*)+")

#: Unit id per source library dir (``-this-unit-id`` for staged exports).
UNIT_FOR_LIB = {
    "libraries/ghc-internal": "ghc-internal",
    "libraries/ghc-bignum": "ghc-bignum",
    "libraries/base": "base",
}

#: Fail-closed ceilings (seconds) for every child process this script
#: spawns. A hung JVM or frontend must abort the refresh loudly instead
#: of wedging automation forever.
FRONTEND_EXPORT_TIMEOUT_S = 600
REEXPORT_TIMEOUT_S = 600
JAR_BUILD_TIMEOUT_S = 600
STAMP_TIMEOUT_S = 300
EMIT_TIMEOUT_S = 300
JAVA_VERSION_TIMEOUT_S = 60


def doc_stem(doc_name: str) -> str:
    """Index doc name to module stem: ``X.jstg.json`` -> ``X``."""
    if doc_name.endswith(".jstg.json"):
        return doc_name[: -len(".jstg.json")]
    return doc_name


def check_module_stem(stem: str, flag: str) -> str:
    """Fail closed on a malformed staged module stem."""
    if not STEM_RE.fullmatch(stem):
        raise SystemExit(
            f"refresh_boot_archive: {flag} holds a malformed module stem {stem!r} "
            "(want Dotted.Module.Stem)"
        )
    return stem


def load_inventory_list(path: Path) -> list[str]:
    """Read a boot-inventory list: ordered unique well-formed stems.

    Blank lines and ``#`` comments are ignored. Refuses loudly on a
    missing file, an empty list, a malformed stem, or a duplicate: a
    staging plan built from a corrupt list must never mint an index.
    """
    try:
        lines = path.read_text(encoding="utf-8").splitlines()
    except OSError as exc:
        raise SystemExit(
            f"refresh_boot_archive: inventory list unreadable: {path}: {exc}"
        )
    # Note [B3 inventory dedup set]: ``text in stems`` scanned the growing
    # list per inventory line (O(N^2) total). The ``seen`` set answers the
    # duplicate test in O(1) while ``stems`` keeps the ordered output and
    # the exact duplicate/malformed error precedence.
    stems: list[str] = []
    seen: set[str] = set()
    for line in lines:
        text = line.split("#", 1)[0].strip()
        if not text:
            continue
        check_module_stem(text, f"--stage-list {path}")
        if text in seen:
            raise SystemExit(
                f"refresh_boot_archive: inventory list {path} "
                f"holds a duplicate stem {text!r}"
            )
        seen.add(text)
        stems.append(text)
    if not stems:
        raise SystemExit(
            f"refresh_boot_archive: inventory list {path} is empty; "
            "refusing an empty staging plan"
        )
    return stems


def classify_boot_module(
    stem: str, *, core_stems: set[str], th_stems: set[str]
) -> str:
    """Inventory class of a module stem: core, th-support, or extra."""
    if stem in core_stems:
        return BOOT_CLASS_CORE
    if stem in th_stems:
        return BOOT_CLASS_TH_SUPPORT
    return BOOT_CLASS_EXTRA


def plan_staging(
    index_stems: set[str], wanted: list[str]
) -> tuple[list[str], list[str]]:
    """Split a wanted staging list into (present, absent), order kept."""
    # Note [B3 single staging partition]: the (present, absent) split used
    # to filter ``wanted`` twice. One pass appends each stem to its bucket
    # with the same membership test and order, so both lists are unchanged.
    present: list[str] = []
    absent: list[str] = []
    for m in wanted:
        if m in index_stems:
            present.append(m)
        else:
            absent.append(m)
    return present, absent


def frontend_flags(cotune: bool, *, o2_unfoldings: bool = False) -> list[str]:
    """Effective frontend flag list: ``-O1`` plus the co-tuning passes.

    Mirrors the ``SourceDriver --frontend-cotune`` contract (and the
    ``compile_adapters.FRONTEND_COTUNE_FLAGS`` mirror): plain ``-O1``
    unless opted in, ``-O1 -fdicts-strict -fspec-constr -flate-dmd-anal``
    with ``--frontend-cotune``.

    Wave 30F: with ``o2_unfoldings`` (``--o2-unfoldings``) the full
    Hadrian-equivalent ``-O2`` cross-module unfolding set is returned
    verbatim, regardless of ``cotune``. The default (``o2_unfoldings``
    unset) is byte-identical to the historical one-argument behavior.
    """
    if o2_unfoldings:
        return [FRONTEND_O2_OPT, *FRONTEND_COTUNE_FLAGS, *FRONTEND_O2_UNFOLDING_FLAGS]
    return [FRONTEND_OPT, *(FRONTEND_COTUNE_FLAGS if cotune else ())]


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def build_stored_links_jar(boot_jar: Path, out_stored_jar: Path) -> int:
    count = 0
    try:
        with zipfile.ZipFile(boot_jar, "r") as src, zipfile.ZipFile(
            out_stored_jar, "w"
        ) as dst:
            for info in src.infolist():
                if info.is_dir() or not info.filename.endswith(".link.json"):
                    continue
                payload = src.read(info.filename)
                zi = zipfile.ZipInfo(
                    filename=info.filename, date_time=(1980, 1, 1, 0, 0, 0)
                )
                zi.compress_type = zipfile.ZIP_STORED
                zi.external_attr = 0o644 << 16
                dst.writestr(zi, payload, compress_type=zipfile.ZIP_STORED)
                count += 1
    except zipfile.BadZipFile as exc:
        raise SystemExit(
            f"refresh_boot_archive: corrupt boot jar {boot_jar}: {exc}"
        )
    except OSError as exc:
        raise SystemExit(
            f"refresh_boot_archive: cannot rebuild stored links jar "
            f"from {boot_jar}: {exc}"
        )
    return count


def find_java() -> Path:
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    which_java = shutil.which("java")
    if which_java:
        return Path(which_java)
    raise SystemExit("refresh_boot_archive: JAVA_HOME/bin/java or java on PATH required")


def resolve_ghc_exe(explicit: str | None) -> Path:
    """Pinned GHC 9.14 oracle for ``--reexport-docs`` (explicit ``--ghc`` or ``$PINNED_GHC``)."""
    raw = explicit or os.environ.get(PINNED_GHC_ENV, "")
    if not raw:
        raise SystemExit(
            "refresh_boot_archive: --reexport-docs needs the pinned GHC 9.14 "
            f"oracle: pass --ghc or set ${PINNED_GHC_ENV}"
        )
    exe = Path(raw)
    if not exe.is_file() or not os.access(exe, os.X_OK):
        raise SystemExit(f"refresh_boot_archive: pinned GHC oracle not executable: {exe}")
    return exe


def resolve_ghc_root(explicit: str | None) -> Path:
    """Pinned GHC source root for ``--reexport-docs`` (explicit ``--ghc-root`` or ``$GHC_JVM_GHC_ROOT``)."""
    raw = explicit or os.environ.get(GHC_ROOT_ENV, "")
    if not raw:
        raise SystemExit(
            "refresh_boot_archive: --reexport-docs needs the pinned GHC source root "
            f"(`libraries/...`): pass --ghc-root or set ${GHC_ROOT_ENV}"
        )
    root = Path(raw)
    for lib in GHC_LIB_DIRS:
        if (root / lib).is_dir():
            return root
    raise SystemExit(
        f"refresh_boot_archive: GHC source root has none of {list(GHC_LIB_DIRS)}: {root}"
    )


def resolve_doc_source(ghc_root: Path, doc: Path) -> tuple[Path, Path]:
    """Map a boot doc to its defining ``.hs`` source: ``<Stem>.jstg.json`` in
    dependency (index) order resolves ``A.B.C`` to ``A/B/C.hs`` under the
    first candidate library dir that holds it. Returns ``(source, srcdir)``
    with ``srcdir`` the ``-i`` root. Refuses loudly on no match.

    The pinned 9.14 tree lays ``ghc-internal``/``base`` sources under a
    ``src/`` subdir, so each library dir is probed flat (built-tree
    layout) first and then under ``src/`` (raw-tree layout); the returned
    ``srcdir`` is the directory that actually holds the module tree, which
    is what ``-i`` needs. Generated-only modules (e.g. the in-snapshot
    ``GHC.Internal.Prim``, which exists only under the oracle's
    ``stage2`` build dir) have no raw-tree source: re-exporting them needs
    the staging path below, which consults the generated dirs first.
    """
    stem = doc_stem(doc.name)
    rel = Path(stem.replace(".", "/") + ".hs")
    for lib in GHC_LIB_DIRS:
        flat = ghc_root / lib / rel
        if flat.is_file():
            return flat, ghc_root / lib
    for lib in GHC_LIB_DIRS:
        nested = ghc_root / lib / "src" / rel
        if nested.is_file():
            return nested, ghc_root / lib / "src"
    raise SystemExit(
        f"refresh_boot_archive: no .hs source for boot doc {doc.name} "
        f"under {ghc_root} ({list(GHC_LIB_DIRS)} with src/ fallback)"
    )


def resolve_frontend(explicit: str | None, repo_root: Path) -> Path:
    """Built frontend binary for staging exports (explicit ``--frontend``
    or ``<root>/.build/frontend/bin/ghc-jvm-frontend``)."""
    raw = explicit or str(repo_root / ".build" / "frontend" / "bin" / "ghc-jvm-frontend")
    exe = Path(raw)
    if not exe.is_file() or not os.access(exe, os.X_OK):
        raise SystemExit(
            f"refresh_boot_archive: staging needs the built frontend binary: {exe} "
            "(make frontend, or pass --frontend)"
        )
    return exe


def find_unit_gen_build(oracle: Path, unit: str) -> Path:
    """Locate a unit's generated build dir under the oracle: exactly one
    ``stage2/build/host/<triple>/<unit>-<ver>/build`` match, else refuse."""
    host_dir = oracle / "stage2" / "build" / "host"
    if not host_dir.is_dir():
        raise SystemExit(
            f"refresh_boot_archive: no stage2 build tree under {oracle} "
            "(staging needs the pinned 9.14 oracle with its build tree)"
        )
    triples = sorted(p for p in host_dir.iterdir() if p.is_dir())
    if len(triples) != 1:
        raise SystemExit(
            f"refresh_boot_archive: want exactly one stage2 host triple "
            f"under {host_dir} (got {[p.name for p in triples]})"
        )
    cands = sorted((triples[0] / f"{unit}-*").parent.glob(f"{unit}-*/build"))
    cands = [p for p in cands if p.is_dir()]
    if len(cands) != 1:
        raise SystemExit(
            f"refresh_boot_archive: want exactly one {unit}-*/build dir "
            f"under {triples[0]} (got {[str(p) for p in cands]})"
        )
    return cands[0]


def locate_stage_module(
    ghc_root: Path, gen_dirs: dict[str, Path], stem: str
) -> tuple[Path, Path, str, str]:
    """Locate a staged module's source, generated-first.

    Probes each candidate library dir for a generated ``<Stem>.hs`` under
    its unit ``gen_dirs`` entry first (preprocessed ``.hsc`` output lives
    only there), then the pinned raw-tree ``src/`` source, then the flat
    built-tree source. Returns ``(source, srcdir, unit, origin)`` with
    ``srcdir`` the ``-i`` root. A ``.hsc`` source with no generated ``.hs``
    refuses loudly (never hand-synthesize); no match refuses loudly.
    """
    check_module_stem(stem, "--stage-module")
    rel = stem.replace(".", "/")
    for lib in GHC_LIB_DIRS:
        gen = gen_dirs.get(lib)
        if gen is not None:
            gen_hs = gen / (rel + ".hs")
            if gen_hs.is_file():
                return gen_hs, gen, UNIT_FOR_LIB[lib], "generated"
    for lib in GHC_LIB_DIRS:
        src_hs = ghc_root / lib / "src" / (rel + ".hs")
        if src_hs.is_file():
            return src_hs, ghc_root / lib / "src", UNIT_FOR_LIB[lib], "source"
    for lib in GHC_LIB_DIRS:
        flat_hs = ghc_root / lib / (rel + ".hs")
        if flat_hs.is_file():
            return flat_hs, ghc_root / lib, UNIT_FOR_LIB[lib], "source"
    for lib in GHC_LIB_DIRS:
        if (ghc_root / lib / "src" / (rel + ".hsc")).is_file() or (
            ghc_root / lib / (rel + ".hsc")
        ).is_file():
            raise SystemExit(
                f"refresh_boot_archive: staged module {stem!r} is a .hsc source "
                "with no preprocessed .hs in the oracle generated build dir "
                "(refusing to hand-synthesize)"
            )
    raise SystemExit(
        f"refresh_boot_archive: no .hs source for staged module {stem!r} "
        f"under {ghc_root} ({list(GHC_LIB_DIRS)})"
    )


def stage_unit_argv(
    *,
    frontend: Path,
    ghc_libdir: Path,
    jstg_out: Path,
    outputdir: Path,
    unit: str,
    gen_build: Path,
    src_dirs: list[Path],
    rts_include: Path,
    cabal_macros: Path,
    flags: list[str],
    targets: list[Path],
) -> list[str]:
    """Frontend argv for one staged unit export.

    Mirrors the retained fd1 recipe owned by
    ``scripts/jarhello_case_export.py`` (``extra_frontend_flags``):
    generated-first ``-i`` dirs, pinned language flags, unit
    ``cabal_macros.h`` forced via ``-optP``. Proven shapes: the
    ``ghc-internal`` set carries ``-DBIGNUM_NATIVE`` plus the unit and
    generated include dirs; the ``base`` set is the same shape without
    them (only existing dirs are passed ``-I``).
    """
    include_argv: list[str] = []
    if unit == "ghc-internal":
        for src_dir in src_dirs:
            src_include = src_dir.parent / "include"
            if src_include.is_dir() and (
                "-I" + os.path.abspath(src_include)
            ) not in include_argv:
                include_argv += ["-I" + os.path.abspath(src_include)]
        gen_include = gen_build / "include"
        if gen_include.is_dir():
            include_argv += ["-I" + os.path.abspath(gen_include)]
    include_argv += ["-I" + os.path.abspath(rts_include)]
    argv = [
        str(frontend),
        "--ghc-libdir",
        str(ghc_libdir),
        "--jstg-out",
        str(jstg_out),
        *flags,
        "-no-link",
        "-this-unit-id",
        unit,
        "-i" + os.path.abspath(gen_build),
        *["-i" + os.path.abspath(d) for d in src_dirs],
        "-i" + os.path.abspath(gen_build / "autogen"),
        "-XHaskell2010",
        "-XNoImplicitPrelude",
        "-Wcompat",
        "-Wnoncanonical-monad-instances",
    ]
    if unit == "ghc-internal":
        argv += ["-DBIGNUM_NATIVE"]
    argv += [
        *include_argv,
        "-optP-include",
        "-optP" + os.path.abspath(cabal_macros),
        "-outputdir",
        str(outputdir),
        *[str(t) for t in targets],
    ]
    return argv


def export_staged_docs(
    *,
    frontend: Path,
    ghc_bin: Path,
    ghc_root: Path,
    out_dir: Path,
    stems: list[str],
    flags: list[str],
    log_dir: Path,
) -> dict[str, Path]:
    """Export absent snapshot modules with the built frontend.

    Groups stems by owning unit, runs one frontend export per unit (each
    export emits its unit home closure; only the wanted stems are
    collected), and checks every collected doc parses as JSON carrying the
    wanted ``module`` name. Returns ``{doc_name: doc_path}`` in ``stems``
    order. Refuses loudly on any export or shape failure.
    """
    oracle = ghc_bin.resolve().parent.parent
    ghc_libdir = oracle / "lib"
    if not ghc_libdir.is_dir():
        raise SystemExit(
            f"refresh_boot_archive: missing GHC libdir {ghc_libdir} "
            f"(--ghc must be the pinned 9.14 oracle)"
        )
    lib_subdirs = sorted(p for p in (oracle / "lib").iterdir() if p.is_dir())
    rts_cands = [p / "rts-1.0.3" / "include" for p in lib_subdirs]
    rts_cands = [p for p in rts_cands if p.is_dir()]
    if len(rts_cands) != 1:
        raise SystemExit(
            "refresh_boot_archive: want exactly one rts-1.0.3/include dir "
            f"under {oracle}/lib (got {[str(p) for p in rts_cands]})"
        )
    rts_include = rts_cands[0]
    gen_dirs = {lib: find_unit_gen_build(oracle, UNIT_FOR_LIB[lib])
                for lib in GHC_LIB_DIRS}
    by_unit: dict[str, list[tuple[str, Path, Path]]] = {}
    for stem in stems:
        source, srcdir, unit, _ = locate_stage_module(ghc_root, gen_dirs, stem)
        by_unit.setdefault(unit, []).append((stem, source, srcdir))
    found: dict[str, Path] = {}
    for unit, triples in by_unit.items():
        gen_build = gen_dirs[
            next(lib for lib in GHC_LIB_DIRS if UNIT_FOR_LIB[lib] == unit)
        ]
        # Every target's -i root, deduped in first-seen order (the
        # generated build dir is always one of them; raw-tree src/ roots
        # cover the rest).
        src_dirs: list[Path] = []
        for _, _, srcdir in triples:
            if srcdir not in src_dirs:
                src_dirs.append(srcdir)
        cabal_macros = gen_build / "autogen" / "cabal_macros.h"
        if not cabal_macros.is_file():
            raise SystemExit(
                f"refresh_boot_archive: missing forced macros header {cabal_macros}"
            )
        unit_out = out_dir / f"unit-{unit}"
        unit_jstg = unit_out / "jstg"
        unit_jstg.mkdir(parents=True, exist_ok=True)
        argv = stage_unit_argv(
            frontend=frontend,
            ghc_libdir=ghc_libdir,
            jstg_out=unit_jstg,
            outputdir=unit_out / "ghc",
            unit=unit,
            gen_build=gen_build,
            src_dirs=src_dirs,
            rts_include=rts_include,
            cabal_macros=cabal_macros,
            flags=flags,
            targets=[source for _, source, _ in triples],
        )
        log_path = log_dir / f"stage-{unit}.log"
        try:
            with log_path.open("wb") as log_f:
                proc = subprocess.run(
                    argv,
                    stdout=log_f,
                    stderr=subprocess.STDOUT,
                    timeout=FRONTEND_EXPORT_TIMEOUT_S,
                )
        except subprocess.TimeoutExpired as exc:
            raise SystemExit(
                f"refresh_boot_archive: staged export for unit {unit} timed out "
                f"after {FRONTEND_EXPORT_TIMEOUT_S}s: {exc}"
            )
        except OSError as exc:
            raise SystemExit(
                f"refresh_boot_archive: staged export for unit {unit} "
                f"failed to spawn {argv[0]}: {exc}"
            )
        if proc.returncode != 0:
            tail = log_path.read_text(encoding="utf-8", errors="replace")[-2000:]
            raise SystemExit(
                f"refresh_boot_archive: staged export for unit {unit} failed "
                f"(rc={proc.returncode}):\n{tail}"
            )
        for stem, _, _ in triples:
            want = unit_jstg / f"{stem}.jstg.json"
            if not want.is_file():
                raise SystemExit(
                    f"refresh_boot_archive: staged export for unit {unit} "
                    f"produced no doc for {stem} (want exactly {want.name})"
                )
            try:
                obj = json.loads(want.read_bytes().decode("utf-8"))
            except (ValueError, UnicodeDecodeError) as exc:
                raise SystemExit(
                    f"refresh_boot_archive: staged doc for {stem} is not JSON: {exc}"
                )
            module = obj.get("module") if isinstance(obj, dict) else None
            if not isinstance(module, dict) or module.get("name") != stem:
                raise SystemExit(
                    f"refresh_boot_archive: staged doc for {stem} carries a "
                    "foreign module name"
                )
            found[stem] = want
    return {stem: found[stem] for stem in stems}


def reexport_docs(
    docs: list[Path],
    *,
    ghc_exe: Path,
    ghc_root: Path,
    cotune: bool,
    log_dir: Path,
    o2_unfoldings: bool = False,
) -> dict[str, str]:
    """Re-export every boot doc from pinned GHC 9.14 source in dependency
    (index) order with ``-O1`` plus the co-tuning passes when ``cotune``,
    or the full ``-O2`` unfolding set when ``o2_unfoldings``.

    ``ghc_exe`` must accept frontend argv (``--jstg-out``): in practice
    the built ``ghc-jvm-frontend``, not stock ``ghc`` (which has no
    ``--jstg-out`` flag). Callers pass the same binary ``--frontend``
    names for staged exports."""
    flags = frontend_flags(cotune, o2_unfoldings=o2_unfoldings)
    replaced: dict[str, str] = {}
    for doc in docs:
        source, srcdir = resolve_doc_source(ghc_root, doc)
        with tempfile.TemporaryDirectory(prefix=f".reexport-{doc.stem}-") as tmp_s:
            tmp = Path(tmp_s)
            cmd = [
                str(ghc_exe),
                "--jstg-out",
                str(tmp),
                *flags,
                "-no-link",
                "-outputdir",
                str(tmp),
                f"-i{srcdir}",
                str(source),
            ]
            log_path = log_dir / f"reexport-{doc.stem}.log"
            try:
                with log_path.open("wb") as log_f:
                    proc = subprocess.run(
                        cmd,
                        stdout=log_f,
                        stderr=subprocess.STDOUT,
                        timeout=REEXPORT_TIMEOUT_S,
                    )
            except subprocess.TimeoutExpired as exc:
                raise SystemExit(
                    f"refresh_boot_archive: re-export of {doc.name} timed out "
                    f"after {REEXPORT_TIMEOUT_S}s: {exc}"
                )
            except OSError as exc:
                raise SystemExit(
                    f"refresh_boot_archive: re-export of {doc.name} "
                    f"failed to spawn {cmd[0]}: {exc}"
                )
            if proc.returncode != 0:
                tail = log_path.read_text(encoding="utf-8", errors="replace")[-2000:]
                raise SystemExit(
                    f"refresh_boot_archive: re-export of {doc.name} failed "
                    f"(rc={proc.returncode}, {source}):\n{tail}"
                )
            exported = sorted(tmp.rglob("*.jstg.json"))
            if len(exported) != 1:
                raise SystemExit(
                    f"refresh_boot_archive: re-export of {doc.name} produced "
                    f"{len(exported)} .jstg.json files (want exactly 1)"
                )
            payload = exported[0].read_bytes()
            try:
                obj = json.loads(payload.decode("utf-8"))
            except (ValueError, UnicodeDecodeError) as exc:
                raise SystemExit(
                    f"refresh_boot_archive: re-export of {doc.name} is not JSON: {exc}"
                )
            if not isinstance(obj, dict) or obj.get("module") is None:
                raise SystemExit(
                    f"refresh_boot_archive: re-export of {doc.name} has no module field"
                )
            doc.write_bytes(payload)
            replaced[doc.name] = sha256_file(doc)
    return replaced


def profile_entries(
    profile: dict[str, str],
    recorded: list[str] | None,
    inventory_classes: list[str] | None = None,
) -> list[tuple[str, str]]:
    """Manifest ``profile`` entries: the old profile plus ``frontend_flags``
    (space-joined) when ``recorded`` declares the doc set carries those
    flags, overriding any stale ``frontend_flags`` the old profile holds,
    plus ``inventory_classes`` (comma-joined) when staging ran.
    Schema-2 safe: ``profile`` stays a free-form string map. The
    ``frontend_flags``/``inventory_classes`` extras stay absent on the
    legacy path; the INV-COMP-008 ``ghc_jvm_link_schema=3`` epoch (the
    ghc-jvm-link/3 bound also carried by boot_archive_stamp's sentinel
    and enforced by emit_boot_archive_manifest) is always bound,
    overriding any stale epoch the old profile holds, so a refreshed
    manifest can never validate as fresh for a retired link-v2 copy."""
    rows = [(k, v) for k, v in profile.items()
            if k not in ("frontend_flags", "inventory_classes",
                         "ghc_jvm_link_schema")]
    rows.append(("ghc_jvm_link_schema", "3"))
    if recorded is not None:
        rows.append(("frontend_flags", " ".join(recorded)))
    if inventory_classes is not None:
        rows.append(("inventory_classes", ",".join(inventory_classes)))
    return rows


def resolve_staging_request(
    *,
    stage_th_support: bool,
    stage_lists: list[str] | None,
    stage_modules: list[str] | None,
) -> list[str]:
    """Ordered deduped staging list from the three staging selectors."""
    # Note [B3 staging dedup set]: ``stem not in wanted`` scanned the
    # growing ordered list per candidate stem (O(N^2) total). The
    # ``wanted_set`` companion answers the test in O(1); ``wanted`` keeps
    # the exact first-seen order.
    wanted: list[str] = []
    wanted_set: set[str] = set()

    def _extend(items: list[str]) -> None:
        for stem in items:
            if stem not in wanted_set:
                wanted_set.add(stem)
                wanted.append(stem)

    if stage_th_support:
        _extend(load_inventory_list(TH_SUPPORT_INVENTORY))
    for raw_list in stage_lists or []:
        _extend(load_inventory_list(Path(raw_list)))
    for stem in stage_modules or []:
        _extend([check_module_stem(stem.strip(), "--stage-module")])
    return wanted


def _load_json_object(path: Path, what: str) -> dict:
    """Read ``path`` as a JSON object, failing closed with a message."""
    try:
        obj = json.loads(path.read_text(encoding="utf-8"))
    except OSError as exc:
        raise SystemExit(f"refresh_boot_archive: cannot read {what} {path}: {exc}")
    except (ValueError, UnicodeDecodeError) as exc:
        raise SystemExit(f"refresh_boot_archive: {what} {path} is not JSON: {exc}")
    if not isinstance(obj, dict):
        raise SystemExit(
            f"refresh_boot_archive: {what} {path} must be a JSON object"
        )
    return obj


def _resolve_index_doc(boot_dir: Path, rel: object) -> Path:
    """Resolve an index ``path`` entry inside ``boot_dir`` (fail closed).

    Absolute paths and ``..`` escapes are refused: an index entry must
    never pull the refresh (or a reader) outside the boot directory.
    """
    if not isinstance(rel, str) or not rel:
        raise SystemExit(
            f"refresh_boot_archive: bootlib.index.json holds a non-string "
            f"doc path: {rel!r}"
        )
    if os.path.isabs(rel):
        raise SystemExit(
            f"refresh_boot_archive: refusing absolute boot doc path: {rel!r}"
        )
    candidate = boot_dir / rel
    # Resolve symlinks before the containment test: abspath alone lets a
    # symlinked component (e.g. boot_dir/docs -> outside) escape silently.
    resolved_boot = Path(boot_dir).resolve()
    try:
        candidate.resolve().relative_to(resolved_boot)
    except ValueError:
        raise SystemExit(
            f"refresh_boot_archive: boot doc escapes boot dir: {rel!r}"
        )
    return candidate


def refresh(
    repo_root: Path,
    *,
    frontend_flags_str: str = FRONTEND_FLAGS_DEFAULT,
    reexport_docs_flag: bool = False,
    frontend_cotune: bool = False,
    ghc: str | None = None,
    ghc_root: str | None = None,
    o2_unfoldings: bool = False,
    frontend: str | None = None,
    stage_th_support: bool = False,
    stage_lists: list[str] | None = None,
    stage_modules: list[str] | None = None,
) -> dict[str, object]:
    build_root = repo_root / ".build"
    boot_dir = build_root / "boot-archive"
    index_path = boot_dir / "bootlib.index.json"
    old_manifest_path = boot_dir / "boot-archive-manifest.json"
    compiler_jar = build_root / "jvm" / "ghc-jvm-compiler.jar"
    rts_jar = build_root / "jvm" / "ghc-jvm-rts.jar"
    bcprov_jar = build_root / "deps" / "bcprov-jdk18on-1.83.jar"
    licenses_dir = boot_dir / "licenses"
    closure_dir = build_root / "testsuite-closure"

    for req in (index_path, old_manifest_path, compiler_jar, rts_jar, bcprov_jar):
        if not req.is_file():
            raise SystemExit(f"refresh_boot_archive: missing required input: {req}")
    if not licenses_dir.is_dir():
        raise SystemExit(f"refresh_boot_archive: missing licenses dir: {licenses_dir}")

    index_obj = _load_json_object(index_path, "bootlib.index.json")
    old_manifest = _load_json_object(old_manifest_path, "boot-archive-manifest.json")
    if not isinstance(index_obj.get("docs"), list) or not index_obj["docs"]:
        raise SystemExit(
            "refresh_boot_archive: bootlib.index.json lists 0 docs"
        )
    for entry in index_obj["docs"]:
        if not isinstance(entry, dict) or not isinstance(entry.get("path"), str):
            raise SystemExit(
                "refresh_boot_archive: bootlib.index.json holds a doc "
                f"entry without a string path: {entry!r}"
            )
    for key in (
        "frontend_sha256",
        "feature_manifest_sha256",
        "profile",
        "writer_version",
        "producer",
    ):
        if key not in old_manifest:
            raise SystemExit(
                "refresh_boot_archive: boot-archive-manifest.json "
                f"is missing required key {key!r}"
            )
    if not isinstance(old_manifest["profile"], dict) or not isinstance(
        old_manifest["producer"], dict
    ):
        raise SystemExit(
            "refresh_boot_archive: boot-archive-manifest.json has a "
            "non-object profile/producer"
        )
    core_stems = {doc_stem(str(e["path"]).split("/")[-1]) for e in index_obj["docs"]}

    # Boot-inventory staging: export snapshot-absent modules (the pinned
    # TH-support gap set and any explicitly named extras) and append them
    # to the index in staging order. Without any staging selector this
    # block is skipped entirely and the refresh stays byte-identical.
    wanted = resolve_staging_request(
        stage_th_support=stage_th_support,
        stage_lists=stage_lists,
        stage_modules=stage_modules,
    )
    staged: list[str] = []
    if wanted:
        present, absent = plan_staging(core_stems, wanted)
        del present
        if absent:
            frontend_bin = resolve_frontend(frontend, repo_root)
            ghc_exe = resolve_ghc_exe(ghc)
            root = resolve_ghc_root(ghc_root)
            log_dir = boot_dir / "stage-logs"
            log_dir.mkdir(parents=True, exist_ok=True)
            with tempfile.TemporaryDirectory(
                dir=str(boot_dir), prefix=".stage-"
            ) as stage_s:
                exported = export_staged_docs(
                    frontend=frontend_bin,
                    ghc_bin=ghc_exe,
                    ghc_root=root,
                    out_dir=Path(stage_s),
                    stems=absent,
                    flags=frontend_flags(
                        frontend_cotune, o2_unfoldings=o2_unfoldings
                    ),
                    log_dir=log_dir,
                )
                docs_dir = boot_dir / "docs"
                docs_dir.mkdir(parents=True, exist_ok=True)
                for stem in absent:
                    dest = docs_dir / f"{stem}.jstg.json"
                    shutil.copy2(exported[stem], dest)
                    index_obj["docs"].append(
                        {"path": f"docs/{stem}.jstg.json", "sha256": sha256_file(dest)}
                    )
            index_path.write_text(
                json.dumps(index_obj, indent=2, sort_keys=False) + "\n",
                encoding="utf-8",
            )
            staged = absent
            core_stems |= set(absent)

    docs: list[Path] = []
    for entry in index_obj["docs"]:
        p = _resolve_index_doc(boot_dir, entry["path"])
        if not p.is_file():
            raise SystemExit(f"refresh_boot_archive: missing boot doc: {p}")
        docs.append(p)

    # Wave 22A: optional JSTG re-export from pinned GHC 9.14 source in
    # dependency (index) order. Without it the refresh stays a fast
    # bytecode-only rebuild, which is clean exactly when the prepared
    # docs already carry the recorded frontend flags.
    if reexport_docs_flag:
        ghc_exe = resolve_ghc_exe(ghc)
        root = resolve_ghc_root(ghc_root)
        log_dir = boot_dir / "reexport-logs"
        log_dir.mkdir(parents=True, exist_ok=True)
        new_hashes = reexport_docs(
            docs,
            ghc_exe=ghc_exe,
            ghc_root=root,
            cotune=frontend_cotune,
            log_dir=log_dir,
            o2_unfoldings=o2_unfoldings,
        )
        by_name = {Path(e["path"]).name: e for e in index_obj["docs"]}
        for name, sha in new_hashes.items():
            by_name[name]["sha256"] = sha
        index_path.write_text(
            json.dumps(index_obj, indent=2, sort_keys=False) + "\n", encoding="utf-8"
        )

    # The recorded frontend flag set: the re-exported (or already
    # cotuned) doc set carries these flags. Recorded in evidence and the
    # manifest profile only when declared; the legacy path records
    # nothing and stays byte-identical. Staging always declares it: the
    # freshly exported docs carry exactly this set.
    recorded_flags: list[str] | None = (
        frontend_flags(frontend_cotune, o2_unfoldings=o2_unfoldings)
        if (reexport_docs_flag or frontend_cotune or o2_unfoldings or wanted)
        else None
    )

    # Manifest profile inventory classes (schema-2 free-form string map):
    # recorded only when staging ran, so the legacy path stays
    # byte-identical. ``core`` is always present; ``th-support`` joins when
    # a final index stem sits in the pinned TH gap set, ``extra`` when a
    # final index stem sits in neither pinned set.
    inventory_classes: list[str] | None = None
    if wanted:
        th_stems = set(load_inventory_list(TH_SUPPORT_INVENTORY))
        final_stems = {
            doc_stem(str(e["path"]).split("/")[-1]) for e in index_obj["docs"]
        }
        classes = [BOOT_CLASS_CORE]
        if final_stems & th_stems:
            classes.append(BOOT_CLASS_TH_SUPPORT)
        if any(s not in th_stems for s in staged):
            classes.append(BOOT_CLASS_EXTRA)
        inventory_classes = classes

    java_bin = find_java()
    cp = f"{compiler_jar}:{rts_jar}:{bcprov_jar}"

    with tempfile.TemporaryDirectory(dir=str(boot_dir), prefix=".refresh-") as tmp_s:
        tmp = Path(tmp_s)
        tmp_jar = tmp / "boot-archive.jar"
        tmp_stored = tmp / "boot-links-stored.jar"
        tmp_log = tmp / "setup-build.log"
        tmp_evidence = tmp / "producer-evidence.txt"
        tmp_manifest = tmp / "boot-archive-manifest.json"

        import shlex

        compiler_opts = [
            tok
            for tok in shlex.split(os.environ.get("GHC_JVM_COMPILER_JAVA_OPTS", ""))
            if tok.startswith(("-Dghcjvm.codegen.", "-Dghcjvm.loader.", "-X"))
        ]
        cmd = [
            str(java_bin),
            "-Xmx1g",
            *compiler_opts,
            "-cp",
            cp,
            "ghcjvm.compiler.Main",
            "--jar",
            str(tmp_jar),
            *[str(d) for d in docs],
        ]
        try:
            with tmp_log.open("wb") as log_f:
                proc = subprocess.run(
                    cmd,
                    stdout=log_f,
                    stderr=subprocess.STDOUT,
                    timeout=JAR_BUILD_TIMEOUT_S,
                )
        except subprocess.TimeoutExpired as exc:
            raise SystemExit(
                "refresh_boot_archive: compiler jar build timed out after "
                f"{JAR_BUILD_TIMEOUT_S}s: {exc}"
            )
        except OSError as exc:
            raise SystemExit(
                "refresh_boot_archive: compiler jar build "
                f"failed to spawn {cmd[0]}: {exc}"
            )
        if proc.returncode != 0:
            tail = tmp_log.read_text(encoding="utf-8", errors="replace")[-2000:]
            raise SystemExit(
                f"refresh_boot_archive: Main --jar failed (rc={proc.returncode}):\n{tail}"
            )

        stored_count = build_stored_links_jar(tmp_jar, tmp_stored)
        if stored_count == 0:
            raise SystemExit("refresh_boot_archive: 0 .link.json entries in rebuilt boot-archive.jar")

        arch_sha = sha256_file(tmp_jar)
        index_sha = sha256_file(index_path)
        compiler_sha = sha256_file(compiler_jar)
        rts_sha = sha256_file(rts_jar)
        bcprov_sha = sha256_file(bcprov_jar)
        front_sha = old_manifest["frontend_sha256"]
        feature_sha = old_manifest["feature_manifest_sha256"]
        toolchain = old_manifest.get("toolchain")
        if not isinstance(toolchain, dict):
            toolchain = {}
        ghc_ver = toolchain.get("ghc_version") or old_manifest["profile"].get(
            "ghc_version"
        )
        if not ghc_ver:
            raise SystemExit(
                "refresh_boot_archive: boot-archive-manifest.json has no "
                "toolchain.ghc_version or profile.ghc_version"
            )
        if "jdk_profile" not in old_manifest["profile"]:
            raise SystemExit(
                "refresh_boot_archive: boot-archive-manifest.json "
                "profile is missing required key 'jdk_profile'"
            )
        if "kind" not in old_manifest["producer"]:
            raise SystemExit(
                "refresh_boot_archive: boot-archive-manifest.json "
                "producer is missing required key 'kind'"
            )
        profile = old_manifest["profile"]

        try:
            ver_proc = subprocess.run(
                [str(java_bin), "-version"],
                capture_output=True,
                text=True,
                check=True,
                timeout=JAVA_VERSION_TIMEOUT_S,
            )
        except subprocess.TimeoutExpired as exc:
            raise SystemExit(
                "refresh_boot_archive: java -version timed out after "
                f"{JAVA_VERSION_TIMEOUT_S}s: {exc}"
            )
        except (subprocess.CalledProcessError, OSError) as exc:
            raise SystemExit(
                f"refresh_boot_archive: java -version failed: {exc}"
            )
        java_ver_lines = (ver_proc.stderr or ver_proc.stdout).splitlines()[:3]
        java_version = ";".join(java_ver_lines) + ";"

        argv_str = " ".join(
            [
                str(java_bin),
                "-Xmx1g",
                "-cp",
                cp,
                "ghcjvm.compiler.Main",
                "--jar",
                str(boot_dir / "boot-archive.jar"),
                *[str(d) for d in docs],
            ]
        )
        eff_flags = " ".join(recorded_flags) if recorded_flags is not None else frontend_flags_str
        evidence_lines = [
            "producer reference-java-bootstrap",
            f"argv: {argv_str}",
            f"frontend_flags: {eff_flags}",
            f"archive_sha256: {arch_sha}",
            f"output_bytes: {tmp_jar.stat().st_size}",
            f"compiler_jar_sha256: {compiler_sha}",
            f"rts_jar_sha256: {rts_sha}",
            f"bcprov_jar_sha256: {bcprov_sha}",
            f"java_version: {java_version}",
        ]
        tmp_evidence.write_text("\n".join(evidence_lines) + "\n", encoding="utf-8")

        stamp_script = repo_root / "scripts" / "boot_archive_stamp.py"
        stamp_cmd = [
            sys.executable,
            str(stamp_script),
            "stamp",
            "--root",
            str(repo_root),
            "--evidence",
            str(tmp_evidence),
        ]
        if closure_dir.is_dir():
            stamp_cmd.extend(["--closure-dir", str(closure_dir)])
        try:
            subprocess.run(
                stamp_cmd,
                check=True,
                capture_output=True,
                text=True,
                timeout=STAMP_TIMEOUT_S,
            )
        except subprocess.TimeoutExpired as exc:
            raise SystemExit(
                "refresh_boot_archive: boot_archive_stamp timed out after "
                f"{STAMP_TIMEOUT_S}s: {exc}"
            )
        except subprocess.CalledProcessError as exc:
            raise SystemExit(
                "refresh_boot_archive: boot_archive_stamp failed "
                f"(rc={exc.returncode}): {(exc.stderr or exc.stdout or '').strip()[-2000:]}"
            )
        except OSError as exc:
            raise SystemExit(
                f"refresh_boot_archive: boot_archive_stamp failed to spawn: {exc}"
            )

        receipt_sha = sha256_file(tmp_evidence)

        lic_args: list[str] = []
        for lic_file in sorted(p for p in licenses_dir.rglob("*") if p.is_file()):
            rel = lic_file.relative_to(licenses_dir).as_posix()
            lic_args.extend(["--license", f"{rel}={sha256_file(lic_file)}"])

        profile_args: list[str] = []
        for k, v in profile_entries(profile, recorded_flags, inventory_classes):
            profile_args.extend(["--profile-key", f"{k}={v}"])

        shutil.copy2(index_path, tmp / "bootlib.index.json")
        emit_script = repo_root / "scripts" / "emit_boot_archive_manifest.py"
        emit_cmd = [
            sys.executable,
            str(emit_script),
            "--index-index-json",
            "bootlib.index.json",
            "--archive",
            "boot-archive.jar",
            "--archive-sha256",
            arch_sha,
            "--index-sha256",
            index_sha,
            "--frontend-sha256",
            front_sha,
            "--ghc-version",
            str(ghc_ver),
            "--jdk-profile",
            profile["jdk_profile"],
            "--writer-version",
            old_manifest["writer_version"],
            "--producer",
            old_manifest["producer"]["kind"],
            "--producer-receipt-sha256",
            receipt_sha,
            "--producer-input",
            f"compiler.jar={compiler_sha}",
            "--producer-input",
            f"rts.jar={rts_sha}",
            "--producer-input",
            f"bcprov.jar={bcprov_sha}",
            "--feature-sha256",
            feature_sha,
            *lic_args,
            *profile_args,
            *[arg for stem in wanted for arg in ("--expect-module", stem)],
            "--out",
            str(tmp_manifest),
        ]
        try:
            subprocess.run(
                emit_cmd, cwd=str(tmp), check=True, timeout=EMIT_TIMEOUT_S
            )
        except subprocess.TimeoutExpired as exc:
            raise SystemExit(
                "refresh_boot_archive: emit_boot_archive_manifest timed out "
                f"after {EMIT_TIMEOUT_S}s: {exc}"
            )
        except subprocess.CalledProcessError as exc:
            raise SystemExit(
                "refresh_boot_archive: emit_boot_archive_manifest failed "
                f"(rc={exc.returncode})"
            )
        except OSError as exc:
            raise SystemExit(
                "refresh_boot_archive: emit_boot_archive_manifest "
                f"failed to spawn: {exc}"
            )

        tmp_arch_sha = tmp / "boot-archive.jar.sha256"
        tmp_arch_sha.write_text(f"{arch_sha}\n", encoding="utf-8")
        tmp_rcpt_sha = tmp / "boot-archive-producer-receipt.sha256"
        tmp_rcpt_sha.write_text(f"{receipt_sha}\n", encoding="utf-8")

        for src_f, dst_name in (
            (tmp_jar, "boot-archive.jar"),
            (tmp_stored, "boot-links-stored.jar"),
            (tmp_log, "setup-build.log"),
            (tmp_evidence, "producer-evidence.txt"),
            (tmp_manifest, "boot-archive-manifest.json"),
            (tmp_arch_sha, "boot-archive.jar.sha256"),
            (tmp_rcpt_sha, "boot-archive-producer-receipt.sha256"),
        ):
            os.chmod(src_f, 0o644)
            os.replace(src_f, boot_dir / dst_name)

        summary: dict[str, object] = {
            "status": "refreshed",
            "docs_compiled": len(docs),
            "stored_links": stored_count,
            "archive_sha256": arch_sha,
            "output_bytes": (boot_dir / "boot-archive.jar").stat().st_size,
            "compiler_jar_sha256": compiler_sha,
            "rts_jar_sha256": rts_sha,
            "producer_receipt_sha256": receipt_sha,
        }
        if recorded_flags is not None:
            summary["frontend_flags"] = recorded_flags
        if reexport_docs_flag:
            summary["docs_reexported"] = len(docs)
        if wanted:
            summary["docs_staged"] = len(staged)
            summary["staged"] = staged
            if inventory_classes is not None:
                summary["inventory_classes"] = inventory_classes
        return summary


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=ROOT)
    parser.add_argument(
        "--frontend-flags",
        default=FRONTEND_FLAGS_DEFAULT,
        help="space-separated frontend flag set recorded as "
        "producer metadata (default: pinned W25 co-tune set)",
    )
    parser.add_argument(
        "--reexport-docs",
        action="store_true",
        help=(
            "Re-export every .jstg.json boot doc from pinned GHC 9.14 source "
            "in dependency (index) order before rebuilding the jars "
            "(needs --ghc/--ghc-root or $PINNED_GHC/$GHC_JVM_GHC_ROOT)."
        ),
    )
    parser.add_argument(
        "--frontend-cotune",
        action="store_true",
        help=(
            "Re-export/declare boot docs with the W18-1 co-tuning passes "
            "(-O1 -fdicts-strict -fspec-constr -flate-dmd-anal) and record "
            "frontend_flags in producer-evidence.txt, the manifest profile, "
            "and the summary."
        ),
    )
    parser.add_argument(
        "--o2-unfoldings",
        action="store_true",
        help=(
            "Re-export/declare boot docs with the Hadrian-equivalent -O2 "
            "cross-module unfolding set (-O2 plus the co-tuning passes, "
            "-funbox-small-strict-fields, -fexpose-all-unfoldings and "
            "-fspecialise-aggressively) and record frontend_flags in "
            "producer-evidence.txt, the manifest profile, and the summary."
        ),
    )
    parser.add_argument(
        "--ghc",
        default=None,
        help="Pinned GHC 9.14 oracle for --reexport-docs (default $PINNED_GHC).",
    )
    parser.add_argument(
        "--ghc-root",
        default=None,
        help="Pinned GHC source root for --reexport-docs (default $GHC_JVM_GHC_ROOT).",
    )
    parser.add_argument(
        "--frontend",
        default=None,
        help="Built ghc-jvm-frontend binary for staging exports "
        "(default <root>/.build/frontend/bin/ghc-jvm-frontend).",
    )
    parser.add_argument(
        "--stage-th-support",
        action="store_true",
        help=(
            "Stage the pinned Template-Haskell support inventory "
            "(scripts/boot_inventory_th_support.txt) into bootlib.index.json "
            "before rebuilding the jars (needs --frontend/--ghc/--ghc-root)."
        ),
    )
    parser.add_argument(
        "--stage-list",
        action="append",
        default=[],
        metavar="PATH",
        help="Stage every module stem of an inventory list file (repeatable).",
    )
    parser.add_argument(
        "--stage-module",
        action="append",
        default=[],
        metavar="MOD",
        help="Stage one extra module stem by name (repeatable).",
    )
    args = parser.parse_args(argv)
    summary = refresh(
        args.root.resolve(),
        frontend_flags_str=args.frontend_flags,
        reexport_docs_flag=args.reexport_docs,
        frontend_cotune=args.frontend_cotune,
        ghc=args.ghc,
        ghc_root=args.ghc_root,
        o2_unfoldings=args.o2_unfoldings,
        frontend=args.frontend,
        stage_th_support=args.stage_th_support,
        stage_lists=args.stage_list,
        stage_modules=args.stage_module,
    )
    print(json.dumps(summary, indent=2, sort_keys=True))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
