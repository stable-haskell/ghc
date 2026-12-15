#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Build (once per compiler+RTS digest) `.build/testsuite-closure/closure-archive.jar`.

The testsuite closure (`.build/testsuite-closure/*.jstg.json`, ensured by
`scripts/build_testsuite_closure.py`) holds library documents the
`jvm-unknown-java25-ghc` link lane must resolve (Control.Arrow,
Text.PrettyPrint.*, Data.ByteString.*, Data.Set.*, Data.Array.*,
GHC.Internal.System.Mem, ...). The standalone driver consumes them
opt-in through `GHC_JVM_EXTRA_CLOSURE_DOCS_DIR` (documents, riding as
`--ref-doc`) and `GHC_JVM_EXTRA_CLOSURE_JAR` (this archive, merged as a
further `--program` at assembly).

This helper compiles exactly the closure documents into one library JAR
on the sole backend driver, ``exe-ghc`` (``--backend-driver`` /
``GHC_JVM_BACKEND_DRIVER``, legacy ``GHC_JVM_USE_EXE_GHC=1``; see Note
[w298 backend driver]): stage1 ``exe:ghc``
(``$GHC_JVM_EXE``, ``ghc --target=jvm --rts-abi=production
--boot-archive``) in-process with zero ``jvm/compiler/`` Java
subprocesses (never `--require-entry`: a library set, exactly like the
driver's library link lane). It records a digest binding the exe, the
RTS tree, the boot index bytes, and every closure document. A matching
bound digest with a present, artifact-verified archive is a zero-cost
no-op; any drift rebuilds once. There is no Java-compiler route and no
fallback: an explicit ``java-compiler`` request is refused (exit 2)
before anything runs.

# Note [closeboot88 jvm/compiler retirement]: the legacy
# ``java-compiler`` lane (installed ``ghcjvm.compiler.Main`` Java
# subprocess, toolchain-jar preconditions, single-token digest) is
# retired and unreachable from this CLI/production route: the default
# is ``exe-ghc`` even when the stage1 binary is absent, a missing exe
# fails closed only at the real compiler need, and an explicit
# ``java-compiler`` request -- flag, env, legacy-prefixed spelling, or
# ``GHC_JVM_USE_EXE_GHC=0`` -- is refused clearly (exit 2) before
# anything runs. Historical ``java_closure_argv``/``_fingerprint``
# helpers are preserved for existing independent unit-test callers;
# no production path here invokes them. All production guards
# (pristine documents, stamp, bound digest/artifact cache) unchanged.

# Note [production boot companion]: the exe lane always requests the
# production RTS ABI on its existing ``--boot-archive`` door (the raw
# exe accepts ``--target=jvm --rts-abi=production --boot-archive`` for
# frozen ``.jstg.json`` library inputs and refuses the bridge retry;
# there is no silent fallback). When ``GHC_JVM_PRODUCTION_BOOT_JAR``
# (or ``--production-boot-jar``) names the separate production
# 207+Panic boot archive, the closure modules instead ride the raw
# exe's validated ``--boot-jar`` index door: the boot documents leave
# the positional inputs (the companion index already provides them, so
# compiling them again would duplicate every boot class in the
# closure jar), any closure document the companion already provides
# (notably ``GHC.Internal.Prim.Panic``) is dropped for the same
# reason, and the companion itself is passed by flag only, never as a
# positional input. An explicitly configured companion that is
# missing, empty, corrupt, or lacks the Panic module fails closed
# (exit 1) instead of falling back to boot-doc inputs. Unconfigured,
# the exe lane keeps compiling the boot documents as inputs exactly
# as before.

No network, no downloads, no silent skips on the exe-ghc lane (the sole
production lane): absent inputs (no closure documents, no boot index)
refuse with a stderr note instead of succeeding without inputs, and
present-but-broken inputs rebuild-fail loudly (exit 1). A retired
``java-compiler`` request or a stage1 exe missing at the real compiler
need exits 2; neither falls back to a Java lane or a silent no-op.

# Note [closure44 exe-lane hardening]: on the exe-ghc lane an empty input set
# (no closure/boot documents, nothing beyond the companion) or a
# missing/empty output archive is a failure (exit 1), never a silent
# success; an explicitly set-but-invalid GHC_JVM_BOOT_DOCS_DIR refuses
# instead of borrowing another tree's documents. The companion is
# validated early and exactly (see ``production_boot_modules``):
# STORED paired entries via the production_boot_closure validators,
# actual manifest module uniqueness, and duplicate binding identities
# mirroring the exe boot-index reader. Duplicate modules among the
# remaining compile inputs (bare vs unit-prefixed spellings) refuse;
# the one legitimate duplicate -- a closure/TH document the companion
# already provides, notably the vendored Panic doc -- is excluded
# with a note before that check, never compiled twice.

# Note [jarstamp70 production companion gate]: on the real companion
# exe lane (this driver + an explicitly configured production boot
# companion) reuse and build both require, before anything runs, a
# fresh unified producer stamp matching the actual exe, the exact
# ``expected_unified_docs`` set by module, and the contract vendored
# documents not already provided by the companion (Panic rides the
# companion). Absent/stale/missing/unreadable inputs and duplicate
# modules fail closed naming the exact missing items; no count is
# asserted and no fallback lane exists. Reduced fixtures that never
# configure a companion do not enter this gate.
#
# Note [climit79 production compile bounds]: the production
# (``exe-ghc``) closure compile is one bounded subprocess invocation:
# CPU 1260 s via ``RLIMIT_CPU`` in the child, wall min(existing
# timeout, 1290 s), and RTS heap ``+RTS -M9600m -RTS`` in its argv.
# No limit is ever raised: a stricter inherited CPU rlimit or a
# stricter existing wall timeout is retained (see
# ``effective_exe_wall_timeout_secs`` / ``_effective_cpu_limit``), and
# any outer sandbox wrapping this script is untouched. Publication
# is fail-closed: the jar and its digest are published as a pair
# only after a successful, verified compile, staged via same-
# directory temps; any failure leaves no partial published jar or
# digest (a failed jar replace leaves the prior pair intact).
#
# Note [bindjar81 artifact bound]: on the production (``exe-ghc``)
# lane only, the published digest binds the actual artifact bytes:
# ``<input fingerprint> <jar SHA-256>``. Reuse requires that exact
# pair (recomputed over the jar on disk), the full emitted set to be
# exact class/link pairs whose manifest modules equal the compiled
# document modules, and no watched-refusal audit evidence beside the
# jar; a mismatched jar refuses reuse even when its zip CRCs are
# intact and the old single-token digest still matches the inputs.
# Publication verifies the staged jar's SHA-256 before the pair is
# replaced, so no partial or mismatched pair is ever published. The
# legacy single-token digest form survives only in the preserved
# ``_publish_jar_and_digest``/``_parse_production_digest`` helpers for
# existing independent unit-test callers; production always publishes
# and requires the bound two-token pair.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import subprocess
import sys
import tempfile
import zipfile
from pathlib import Path

try:
    import resource
except ImportError:  # non-POSIX hosts: exe CPU bound unavailable
    resource = None  # type: ignore[assignment]

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
from build_testsuite_closure import (BACKEND_DRIVERS, FRONTEND_STAMP_NAME,
                                     EXE_ACCEPTED_JSTG_VERSIONS,
                                     ensure_testsuite_closure,
                                     exact_unit_map,
                                     frontend_stamp_matches, require_exe_ghc,
                                     resolve_backend_driver, resolve_exe_ghc,
                                     resolve_producer_profile,
                                     unified_producer_fingerprint)
from production_boot_closure import LINK_EPOCH
from production_boot_closure import _read_archive as _read_stored_archive
from production_boot_closure import validate_link_manifests

COMPILER_NAME = "jvm-unknown-java25-ghc"
CLOSURE_JAR_NAME = "closure-archive.jar"
CLOSURE_DIGEST_NAME = "closure-archive.digest"
REFUSAL_AUDIT_NAME = "closure-archive.refusals.json"
BUILD_TIMEOUT_SECS = 1800
# Note [climit79 production compile bounds]: caps for the single
# production (exe-ghc) compile subprocess. The 1800 s legacy wall
# timeout alone overruns the CPU cap; the exe lane therefore uses
# min(BUILD_TIMEOUT_SECS, EXE_WALL_LIMIT_SECS), retaining any
# stricter existing timeout, and never raises a limit.
EXE_CPU_LIMIT_SECS = 1260
EXE_WALL_LIMIT_SECS = 1290
EXE_RTS_HEAP_LIMIT = "-M9600m"

# Note [Closure refusal audit]: the compiler diagnoses one
# ``ghc-jvm-compiler: <module>: refused <binding>: <reason>`` line per
# refused binding on stderr (Main.emitOne) yet still exits 0 for a library
# jar, so a regression in a watched unit (text/bytestring/containers/unix/
# process/directory) used to surface only as a downstream pixel rc=3.
# ``audit_refusals`` records every refusal deterministically (sorted,
# every compiled document present, zero counts explicit) beside the jar;
# ``--require-zero-refusals`` fail-closes on any watched refusal.
_REFUSAL_RE = re.compile(r"^ghc-jvm-compiler: (\S+): refused (\S+): (.*)$")
# Note [closure44 exe refusal audit]: the exe lane never emits the
# Java line above; its whole-compile failures surface as
# ``ghc: refusing: <msg>`` (GhcdMain refuseBackend, exit 1). Recording
# those lines keeps the audit truthful on this lane instead of a
# false zero-refusal clean record (the nonzero exit already fails
# the build; the audit must not claim otherwise).
_EXE_REFUSAL_RE = re.compile(r"^ghc: refusing: (.*)$")
_REFUSAL_SUFFIX = ".jstg.json"
WATCHED_PACKAGES = ("text", "bytestring", "containers", "unix", "process", "directory")

# Note [pyepoch239 link epoch]: explicit ghc-jvm-link schema epoch bound
# into _exe_fingerprint below. Bumping the link schema (v2 -> v3) changes
# this value, so every closure-archive stamp minted in the v2 era misses
# and rebuilds exactly once; a v2 jar also fails the emitted-set gate.
CLOSURE_LINK_EPOCH = LINK_EPOCH
PRODUCTION_RTS_ABI = "production"
PRODUCTION_BOOT_JAR_ENV = "GHC_JVM_PRODUCTION_BOOT_JAR"
PRODUCTION_BOOT_PANIC_MODULE = "GHC.Internal.Prim.Panic"


def resolve_production_boot_jar(explicit=None, env=None) -> Path | None:
    """Configured production boot companion jar, or None when unset.

    Explicit ``--production-boot-jar`` wins over
    ``GHC_JVM_PRODUCTION_BOOT_JAR``; blank counts as unset (legacy
    behaviour). No default path is invented: unconfigured runs never
    pass ``--boot-jar`` (see Note [production boot companion]).
    """
    raw = explicit if explicit is not None else (env if env is not None else os.environ).get(
        PRODUCTION_BOOT_JAR_ENV, "")
    raw = str(raw).strip()
    return Path(raw) if raw else None


def effective_exe_wall_timeout_secs(existing_timeout_secs=BUILD_TIMEOUT_SECS) -> int:
    """Wall timeout for the production compile: min(existing, 1290).

    A stricter existing timeout is retained; a looser one (the
    legacy 1800 s ``BUILD_TIMEOUT_SECS``) is capped at
    ``EXE_WALL_LIMIT_SECS``. Non-positive existing timeouts refuse
    (``ValueError``) rather than disabling the bound.
    """
    if existing_timeout_secs <= 0:
        raise ValueError(
            f"existing wall timeout must be positive: {existing_timeout_secs!r}")
    return min(int(existing_timeout_secs), EXE_WALL_LIMIT_SECS)


def _effective_cpu_limit(soft, hard) -> tuple[int, int]:
    """(soft, hard) CPU rlimit: min(1260, any finite inherited limit)."""
    infinity = resource.RLIM_INFINITY if resource is not None else -1
    effective = EXE_CPU_LIMIT_SECS
    for value in (soft, hard):
        if value != infinity and 0 <= value < effective:
            effective = value
    return (effective, effective)


def _apply_exe_cpu_limit() -> None:
    """Child ``preexec_fn``: cap CPU by RLIMIT_CPU, never raising it.

    Runs in the forked compiler child before exec. An inherited
    stricter soft/hard limit is retained via ``_effective_cpu_limit``;
    failure to read or set the limit propagates and fails the spawn
    closed instead of running unbounded.
    """
    if resource is None or not hasattr(resource, "RLIMIT_CPU"):
        return
    soft, hard = resource.getrlimit(resource.RLIMIT_CPU)
    resource.setrlimit(resource.RLIMIT_CPU, _effective_cpu_limit(soft, hard))


def run_exe_compile(argv, *, wall_timeout_secs=BUILD_TIMEOUT_SECS):
    """Run the single production compile with CPU + wall bounds.

    One ``subprocess.run`` of the exact ``exe_closure_argv``: wall
    ``effective_exe_wall_timeout_secs(wall_timeout_secs)``, CPU
    ``EXE_CPU_LIMIT_SECS`` (retaining stricter inherited rlimits).
    The RTS heap cap rides the argv itself (see ``exe_closure_argv``).
    """
    timeout = effective_exe_wall_timeout_secs(wall_timeout_secs)
    preexec = (_apply_exe_cpu_limit
               if resource is not None and hasattr(resource, "RLIMIT_CPU")
               else None)
    return subprocess.run(argv, capture_output=True, text=True,
                          timeout=timeout, preexec_fn=preexec)


def _remove_quietly(path) -> None:
    try:
        Path(path).unlink()
    except OSError:
        pass


def _write_text_atomic(path, text: str) -> None:
    """Write ``text`` to ``path`` via a same-directory temp + rename.

    On any failure the temp is removed and ``path`` is untouched
    (no partial/truncated file is ever published).
    """
    path = Path(path)
    fd, tmp_name = tempfile.mkstemp(prefix=path.name + ".", suffix=".tmp",
                                     dir=path.parent)
    tmp_path = Path(tmp_name)
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as stream:
            stream.write(text)
        os.replace(tmp_path, path)
    except BaseException:
        _remove_quietly(tmp_path)
        raise


def _publish_jar_and_digest(tmp_jar, jar_path, digest_path, fingerprint: str,
                            *, artifact_sha256: str | None = None) -> None:
    """Publish the jar+digest pair, or leave no partial pair.

    The digest is staged to a same-directory temp first. If the jar
    replace fails, the staged digest is dropped and any prior
    jar+digest pair remains intact. If the digest replace fails
    after the jar landed, both published paths are withdrawn so a
    jar without its matching digest (or vice versa) is never left
    behind; the next run simply rebuilds.

    With ``artifact_sha256`` (production exe-ghc lane only) the
    staged jar's actual SHA-256 must equal it before anything is
    staged over the published pair, and the digest binds both tokens
    (``<fingerprint> <artifact SHA-256>``); a mismatch refuses with
    ``ValueError`` and leaves the prior pair intact. Without it the
    legacy single-token digest is written unchanged; that form is
    preserved for existing independent unit-test callers -- the
    production exe-ghc lane always passes ``artifact_sha256``.
    """
    tmp_jar = Path(tmp_jar)
    if artifact_sha256 is not None:
        actual = _sha_file(tmp_jar)
        if len(artifact_sha256) != 64 or any(
                c not in "0123456789abcdef" for c in artifact_sha256) \
                or actual != artifact_sha256:
            _remove_quietly(tmp_jar)
            raise ValueError(
                f"artifact SHA-256 mismatch for staged jar {tmp_jar}: "
                f"bound {artifact_sha256!r}, actual {actual}; refusing")
    jar_path, digest_path = Path(jar_path), Path(digest_path)
    fd, tmp_name = tempfile.mkstemp(prefix=digest_path.name + ".",
                                     suffix=".tmp", dir=digest_path.parent)
    digest_tmp = Path(tmp_name)
    digest_text = fingerprint if artifact_sha256 is None else (
        f"{fingerprint} {artifact_sha256}")
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as stream:
            stream.write(digest_text + "\n")
    except BaseException:
        _remove_quietly(digest_tmp)
        _remove_quietly(tmp_jar)
        raise
    try:
        os.replace(tmp_jar, jar_path)
    except BaseException:
        _remove_quietly(digest_tmp)
        _remove_quietly(tmp_jar)
        raise
    try:
        os.replace(digest_tmp, digest_path)
    except BaseException:
        _remove_quietly(digest_tmp)
        _remove_quietly(jar_path)
        _remove_quietly(digest_path)
        raise


def _parse_production_digest(text: str):
    """(input fingerprint, artifact SHA-256) of a bound digest, or None.

    Exactly two lowercase 64-hex tokens; the legacy single-token
    digest (input fingerprint alone) parses to None so pre-bindjar81
    pairs rebuild exactly once instead of hitting on inputs alone.
    """
    tokens = (text or "").split()
    if len(tokens) != 2:
        return None
    for token in tokens:
        if len(token) != 64 or any(c not in "0123456789abcdef" for c in token):
            return None
    return (tokens[0], tokens[1])


def _production_emitted_modules(jar_path) -> set[str] | None:
    """Manifest modules of a production jar with exact class/link pairs.

    Every entry must be an ``hs/**`` ``.class`` or ``.link.json``
    entry, entry paths unique, class and link stems identical sets
    (no unpaired entry), CRCs intact, and every class passes a
    CAFEBABE header prefilter (major >= 45) plus the complete
    class-file walk (modified-UTF-8 constant pool, consuming every
    byte, non-empty pool/no referenced holes, this_class internal
    name equal to the manifest owner, valid superclass and other
    required constant-pool references -- structural checks inside
    the shared validator only, never a JDK subprocess here; full
    bytecode verification remains the external Loader/HotSpot lane)
    inside the shared validator; manifest modules come from
    the shared ``validate_link_manifests`` rules under
    ``require_current_schema=True`` -- a warm hit never reuses a
    legacy ``{}`` placeholder, a malformed v3 manifest, or a
    truncated/header-only paired class: genuine pinned schema-3
    manifests only, with well-formed forwarded bindings and their
    paired ``GhcForwarders`` class-attribute SHA-256 evidence
    enforced. None on any refusal.
    """
    path = Path(jar_path)
    if not path.is_file() or not zipfile.is_zipfile(path):
        return None
    try:
        with zipfile.ZipFile(path) as zf:
            if zf.testzip() is not None:
                return None
            names = [i.filename for i in zf.infolist() if not i.is_dir()]
            if not names or len(names) != len(set(names)):
                return None
            entries: dict[str, bytes] = {}
            for name in names:
                if "\\" in name or not name.startswith("hs/") or not (
                        name.endswith(".class") or name.endswith(".link.json")):
                    return None
                entries[name] = zf.read(name)
        classes = {n[: -len(".class")] for n in entries if n.endswith(".class")}
        links = {n[: -len(".link.json")] for n in entries
                 if n.endswith(".link.json")}
        if not classes or classes != links:
            return None
        # Cheap header prefilter only; completeness (full walk, no
        # truncation/trailing bytes, paired GhcForwarders evidence)
        # is enforced by validate_link_manifests below.
        for stem in classes:
            head = entries[stem + ".class"][:8]
            if len(head) < 8 or head[:4] != b"\xca\xfe\xba\xbe" \
                    or int.from_bytes(head[6:8], "big") < 45:
                return None
        return validate_link_manifests(
            entries, f"production closure jar {path}",
            require_current_schema=True)
    except (OSError, ValueError, zipfile.BadZipFile, RuntimeError,
            NotImplementedError):
        return None


def production_emitted_set_matches(jar_path, expected_modules) -> bool:
    """True when the jar's exact emitted modules equal ``expected_modules``."""
    expected = set(expected_modules)
    if not expected:
        return False
    return _production_emitted_modules(jar_path) == expected


def production_audit_blocks_cache_hit(audit_path) -> bool:
    """True when refusal-audit evidence beside the jar blocks reuse.

    An absent audit blocks nothing (legacy pairs predating the audit
    keep their other gates); a present but unreadable/malformed audit
    blocks (fail closed, the rebuild rewrites it), as does a parseable
    audit recording any watched-package refusal -- the strict gate
    that already refuses such builds must not be bypassed by a hit.
    """
    path = Path(audit_path)
    if not path.is_file():
        return False
    try:
        audit = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, UnicodeError, ValueError):
        return True
    if not isinstance(audit, dict) \
            or not isinstance(audit.get("watched_refusals"), dict):
        return True
    return any(type(count) is not int or count != 0
               for count in audit["watched_refusals"].values())


def production_cache_hit(digest_text, fingerprint, jar_path,
                         expected_modules, audit_path) -> bool:
    """Production (exe-ghc) reuse gate: bound digest + exact artifact.

    All must hold: the digest is a bound two-token digest whose input
    fingerprint equals the current one, the jar's actual SHA-256
    equals the bound artifact token (exact output bytes, regardless
    of intact zip CRCs or a still-matching old input digest), the
    refusal audit beside the jar does not block reuse, and the full
    emitted set is exact class/link pairs for ``expected_modules``.
    """
    parsed = _parse_production_digest(digest_text)
    if parsed is None or parsed[0] != fingerprint:
        return False
    jar_path = Path(jar_path)
    if not jar_path.is_file():
        return False
    try:
        actual = _sha_file(jar_path)
    except OSError:
        return False
    if actual != parsed[1]:
        return False
    if production_audit_blocks_cache_hit(audit_path):
        return False
    return production_emitted_set_matches(jar_path, expected_modules)


# Note [shared link-manifest rules]: the pinned v3 schema, entry-owner
# derivation and binding-identity validation live in
# ``production_boot_closure.validate_link_manifests`` so the single-jar
# door below and the merged boot+closure door apply identical rules
# without a circular import (this module already imports the STORED
# archive reader from there).


def production_boot_modules(boot_jar) -> set[str]:
    """Module names a production boot jar provides; fail closed.

    Exact STORED companion validation: entry shape (STORED, paired
    ``.class``/``.link.json`` under ``hs/``, unique paths, no Zip64,
    no encryption, intact CRCs) is the existing
    ``production_boot_closure`` validator's job.  On top of it, the
    shared ``validate_link_manifests`` applies the exe boot-index
    reader's manifest rules (pinned ABI/schema, entry-owner and
    unit/module-derived owner, module and binding-identity uniqueness,
    legacy ``{}`` placeholders path-derived only).  This door adds the
    production-companion requirement the merger does not: the archive
    must provide ``GHC.Internal.Prim.Panic``.  Raises ``ValueError`` on
    any refusal; there is no fallback.
    """
    path = Path(boot_jar)
    entries = _read_stored_archive("production boot", path)
    modules = validate_link_manifests(entries, f"production boot jar {path}")
    if PRODUCTION_BOOT_PANIC_MODULE not in modules:
        raise ValueError(
            f"production boot jar lacks {PRODUCTION_BOOT_PANIC_MODULE} "
            f"(want the production 207+Panic archive): {path}")
    return modules


def _doc_stem(path: Path) -> str:
    name = path.name
    return name[: -len(_REFUSAL_SUFFIX)] if name.endswith(_REFUSAL_SUFFIX) else path.stem


def module_name_of(stem: str) -> str:
    """Haskell module name from a closure document stem.

    Stems are ``<unit>_<Module>`` for out-of-tree units (unit ids carry
    hyphens/dots, never ``_``) or the bare module name otherwise.
    """
    head, sep, tail = stem.partition("_")
    if sep and tail[:1].isupper():
        return tail
    return stem


def duplicate_doc_modules(docs) -> dict[str, list[str]]:
    """Modules supplied by more than one distinct document path.

    Filename dedup alone misses the bare vs unit-prefixed spelling
    pair (``Data.Fixed.jstg.json`` and
    ``containers-0.8_Data.Fixed.jstg.json`` compile the same module
    twice); the exe refuses duplicate input paths but not duplicate
    modules, so the exe lane checks this on its final input set.
    Returns ``{module: sorted document names}`` for offenders only.
    """
    by_module: dict[str, dict[str, str]] = {}
    for path in docs:
        path = Path(path)
        module = module_name_of(_doc_stem(path))
        by_module.setdefault(module, {})[str(path)] = path.name
    return {module: sorted(set(names.values()))
            for module, names in sorted(by_module.items())
            if len(names) > 1}


def exclude_companion_docs(docs, boot_modules) -> tuple[list, list]:
    """Split docs into (kept, dropped-by-companion-module), input order.

    The legitimate duplicate: a document whose module the production
    companion already provides (notably the vendored
    ``GHC.Internal.Prim.Panic`` doc) is excluded with a note instead
    of being compiled a second time. Applies to closure and TH-only
    documents alike on the exe lane.
    """
    kept, dropped = [], []
    for path in docs:
        if module_name_of(_doc_stem(Path(path))) in boot_modules:
            dropped.append(path)
        else:
            kept.append(path)
    return kept, dropped


def _filename_unit(name: str) -> str | None:
    """Unit prefix of a ``<unit>_<Module>.jstg.json`` name, else None."""
    head, sep, tail = _doc_stem(Path(name)).partition("_")
    return head if sep and tail[:1].isupper() else None


def _doc_content_problem(path: Path,
                         unit_map: dict[str, str] | None = None) -> str | None:
    """Exact content refusal for one present document, or None.

    A listed path is never trusted by filename alone on this lane:
    the file must exist, parse as one JSTG JSON object carrying a
    ``module`` record and a ``bindings`` list, declare the module
    its filename names, and -- for unit-prefixed names -- declare
    exactly that unit. Truncated, renamed-substitute and
    wrong-unit documents therefore refuse before reuse or build.
    Under the 9.14.1 profile (``unit_map`` given, filenames keep
    their spec-unit prefixes) the declared unit must instead equal
    the exact mapped registration id for the filename prefix.
    """
    try:
        raw = path.read_bytes()
    except OSError:
        return f"unreadable-doc:{path.name}"
    try:
        doc = json.loads(raw.decode("utf-8"))
    except (UnicodeDecodeError, ValueError):
        return f"truncated-doc:{path.name}"
    module = doc.get("module") if isinstance(doc, dict) else None
    if not isinstance(module, dict) or not isinstance(
            doc.get("bindings"), list):
        return f"truncated-doc:{path.name}"
    if module.get("name") != module_name_of(_doc_stem(path)):
        return f"doc-module-mismatch:{path.name}"
    unit = module.get("unit")
    prefix = _filename_unit(path.name)
    if not isinstance(unit, str) or not unit:
        return f"doc-unit-mismatch:{path.name}"
    if prefix is not None and unit != prefix:
        # 9.14.1 profile: unchanged spec-unit filename prefix, exact
        # hashed registration id inside the document (and vice versa
        # never forgiven: any other declared unit refuses).
        if unit_map is None or unit_map.get(prefix) != unit:
            return f"doc-unit-mismatch:{path.name}"
    return None


def production_companion_refusals(*, closure_dir, exe_path, boot_docs,
                                  present_docs, vendored_docs,
                                  companion_modules, libdir=None) -> list[str]:
    """Fail-closed problems on the real production-companion exe lane.

    Empty means the lane may reuse/build: the closure tree carries a
    fresh unified producer stamp matching the actual exe (absent,
    stale, unreadable or uncomputable stamps refuse, each labelled),
    every required document is present under its exact
    ``expected_unified_docs`` filename over the raw boot module
    names (the production 207+Panic companion plus the 422
    expected documents and the vendored pair in the pinned corpus;
    no count is ever asserted), every present document is a real
    readable JSTG document declaring its filename module/unit, no
    spurious document rides along (anything beyond the expected
    set, the vendored documents the companion does not provide,
    and the pinned TH subset refuses by exact name), every
    contract vendored document not already provided by the
    companion is present (Panic rides the companion; the remaining
    vendored docs must be on disk), and no module is supplied
    twice. Problems name the exact missing documents/modules;
    there is no fallback lane.
    """
    problems: list[str] = []
    # Note [9.14.1 exact unit IDs]: resolve the producer profile the
    # same way ensure_testsuite_closure does, so the stamp, the exact
    # registration map and this companion gate all agree on one
    # libdir. An explicit ``libdir`` still wins for the fingerprint,
    # but the exe version decides the profile/map.
    _unit_map: dict[str, str] | None = None
    try:
        # An absent executable has no profile to probe. Report it once
        # via the unavailable producer fingerprint below.
        if not Path(exe_path).is_file():
            _is_9141 = False
        elif libdir is None:
            libdir, _is_9141 = resolve_producer_profile(Path(exe_path))
        else:
            _is_9141 = resolve_producer_profile(Path(exe_path))[1]
    except ValueError as exc:
        problems.append(f"producer-libdir:{exc}")
        _is_9141 = False
    if _is_9141 and libdir is not None:
        try:
            _unit_map = exact_unit_map(libdir, is_9141=True)
        except ValueError as exc:
            problems.append(f"unit-registrations:{exc}")
    fingerprint = unified_producer_fingerprint(Path(exe_path), libdir)
    if fingerprint is None:
        problems.append(
            f"producer-stamp:unavailable for exe {Path(exe_path)}")
    else:
        stamp = Path(closure_dir) / FRONTEND_STAMP_NAME
        try:
            stamped = stamp.read_text(encoding="utf-8").strip()
        except (OSError, UnicodeError):
            problems.append(f"producer-stamp:absent-or-unreadable {stamp}")
        else:
            if stamped != fingerprint or not frontend_stamp_matches(
                    closure_dir, fingerprint):
                problems.append(f"producer-stamp:stale {stamp}")
    try:
        from build_testsuite_closure import (DRIVER_VENDORED_CLOSURE_MODULES,
                                             expected_unified_docs)
    except ImportError as exc:
        problems.append(f"expected-docs:unavailable ({exc})")
        return problems
    present_paths = [Path(p) for p in present_docs]
    present_names = {p.name for p in present_paths}
    boot_modules = {module_name_of(_doc_stem(Path(p))) for p in boot_docs}
    expected_names = expected_unified_docs(boot_modules)
    expected_modules = {module_name_of(_doc_stem(Path(n)))
                        for n in expected_names}
    for name in sorted(expected_names):
        if name not in present_names:
            problems.append(f"missing-doc:{name}")
    if PRODUCTION_BOOT_PANIC_MODULE not in companion_modules:
        problems.append(f"missing-panic:{PRODUCTION_BOOT_PANIC_MODULE} "
                        "not provided by the production boot companion")
    vendored_modules = {module_name_of(_doc_stem(Path(p)))
                        for p in vendored_docs}
    vendored_needed = set(DRIVER_VENDORED_CLOSURE_MODULES) - set(
        companion_modules)
    for module in sorted(vendored_needed):
        if module not in vendored_modules:
            problems.append(f"missing-vendored-doc:{module}.jstg.json")
    th_modules = set(_th_stems())
    for path in sorted(present_paths, key=lambda p: p.name):
        problem = _doc_content_problem(path, _unit_map)
        if problem is not None:
            problems.append(problem)
        module = module_name_of(_doc_stem(path))
        if module in expected_modules or module in vendored_needed \
                or module in th_modules:
            continue
        problems.append(f"extra-doc:{path.name}")
    for module, names in duplicate_doc_modules(present_docs).items():
        problems.append(
            f"duplicate-module:{module} ({', '.join(names)})")
    # The packaging CLI also admits preexisting trees without first
    # calling ensure_testsuite_closure. Check the actual inputs on this
    # path too, before any cache hit or invocation of the compiler.
    if not problems:
        from build_testsuite_closure import _read_documents_manifest, _file_digest_or_none
        manifest = _read_documents_manifest(closure_dir)
        if manifest is None or set(manifest) != expected_names:
            problems.append("producer-doc:invalid-manifest")
        else:
            for path in present_paths:
                if path.name in expected_names and manifest[path.name] != _file_digest_or_none(path):
                    problems.append("producer-doc:stale " + path.name)
    return problems


def watched_package(stem: str, module: str) -> str | None:
    """Watched-package label for a closure document, or None."""
    if stem.startswith("containers-") or module.startswith(
            ("Data.Map", "Data.Set", "Data.IntMap", "Data.IntSet",
             "Data.Sequence", "Data.Tree", "Data.Graph")):
        return "containers"
    if module == "Data.Text" or module.startswith("Data.Text."):
        return "text"
    if module == "Data.ByteString" or module.startswith("Data.ByteString."):
        return "bytestring"
    if module.startswith("System.Posix"):
        return "unix"
    if module.startswith("System.Process"):
        return "process"
    if module.startswith("System.Directory"):
        return "directory"
    return None


def classify_refusal_reason(reason: str) -> str:
    """Deterministic refusal category from the compiler's reason text."""
    if "not in the program" in reason:
        return "missing-binding"
    if reason.startswith("primop"):
        return "primop"
    if "unsupported" in reason:
        return "unsupported"
    if "refused" in reason:
        return "opt-refusal"
    return "other"


def audit_refusals(stderr_text: str, doc_paths) -> dict:
    """Per-module refusal audit over every compiled closure document.

    Pure and deterministic: modules keyed by sorted document stem (all
    inputs present, refusals empty when clean), refusals sorted by
    (binding, reason), watched counts covering every watched package.
    Stderr lines naming a module with no input document are recorded
    under that module name so nothing is silently dropped.
    """
    modules: dict[str, dict] = {}
    by_module: dict[str, str] = {}
    for path in doc_paths:
        stem = _doc_stem(Path(path))
        module = module_name_of(stem)
        modules[stem] = {"module": module, "watched": watched_package(stem, module),
                         "refusals": []}
        by_module.setdefault(module, stem)
    for line in (stderr_text or "").splitlines():
        match = _REFUSAL_RE.match(line.strip())
        if match is None:
            exe_match = _EXE_REFUSAL_RE.match(line.strip())
            if exe_match is None:
                continue
            reason = exe_match.group(1)
            stem = next((s for s in sorted(modules)
                         if s in reason or modules[s]["module"] in reason),
                        None)
            if stem is None:
                stem = "ghc-refusing"
                modules.setdefault(stem, {"module": stem, "watched": None,
                                           "refusals": []})
                by_module.setdefault(stem, stem)
            modules[stem]["refusals"].append(
                {"binding": "refusing",
                 "category": classify_refusal_reason(reason),
                 "reason": reason})
            continue
        module, binding, reason = match.groups()
        stem = by_module.get(module)
        if stem is None:
            stem = module
            modules[stem] = {"module": module,
                             "watched": watched_package(stem, module), "refusals": []}
            by_module[module] = stem
        modules[stem]["refusals"].append(
            {"binding": binding, "category": classify_refusal_reason(reason),
             "reason": reason})
    watched = {label: 0 for label in WATCHED_PACKAGES}
    refused = 0
    total = unwatched = 0
    for entry in modules.values():
        entry["refusals"].sort(key=lambda r: (r["binding"], r["reason"]))
        if entry["refusals"]:
            refused += 1
        total += len(entry["refusals"])
        if entry["watched"] is not None:
            watched[entry["watched"]] += len(entry["refusals"])
        else:
            unwatched += len(entry["refusals"])
    # Zero-refusal (clean) vs known-refusals (unwatched only, tolerated
    # by the strict gate) vs watched-refusals (strict gate refuses):
    # the one-line summary must never lump the three together.
    if total == 0:
        refusal_class = "zero-refusal"
    elif sum(watched.values()) > 0:
        refusal_class = "watched-refusals"
    else:
        refusal_class = "known-refusals"
    return {"schema": "closure-refusal-audit-1", "docs": len(modules),
            "refused_docs": refused, "watched_refusals": watched,
            "total_refusals": total, "unwatched_refusals": unwatched,
            "refusal_class": refusal_class,
            "modules": {stem: modules[stem] for stem in sorted(modules)}}


def audit_json(audit: dict) -> str:
    """Canonical audit rendering: sorted keys, stable bytes."""
    return json.dumps(audit, sort_keys=True, indent=2) + "\n"


def zero_refusal_refuses(audit: dict, *, strict: bool) -> bool:
    """True when strict zero-refusal mode must fail on a watched refusal."""
    return bool(strict) and sum(audit.get("watched_refusals", {}).values()) > 0


def refusal_audit_summary(audit: dict) -> str:
    watched = " ".join(f"{k}={v}" for k, v in sorted(audit["watched_refusals"].items()))
    # Older audit files lack the classification fields; derive them so
    # the summary stays truthful for every audit shape.
    total = audit.get("total_refusals")
    if total is None:
        total = sum(audit.get("watched_refusals", {}).values()) + audit.get(
            "unwatched_refusals", 0)
    refusal_class = audit.get("refusal_class") or (
        "zero-refusal" if total == 0 else "known-refusals")
    return (f"refusal audit: {refusal_class} total={total} "
            f"unwatched={audit.get('unwatched_refusals', 0)}; "
            f"{audit['refused_docs']}/{audit['docs']} modules refused; "
            f"watched {watched}")


def _sha_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _resolve_prefix(explicit: str | None, compiler_env: str) -> Path | None:
    if explicit:
        return Path(explicit)
    raw = os.environ.get(compiler_env, "") or os.environ.get("GHC_JVM_TEST_COMPILER", "")
    if not raw:
        return None
    compiler = Path(raw)
    if compiler.name != COMPILER_NAME or compiler.parent.name != "bin":
        return None
    try:
        return compiler.parent.parent.resolve(strict=True)
    except OSError:
        return None


def _resolve_java(explicit: str | None, prefix: Path | None) -> Path | None:
    if explicit:
        candidate = Path(explicit)
        return candidate if candidate.is_file() else None
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        candidate = Path(java_home) / "bin/java"
        if candidate.is_file():
            return candidate
    if prefix is not None:
        try:
            record = (prefix / "libexec/ghc-jvm/jdk-home.txt").read_text(encoding="utf-8").strip()
        except OSError:
            record = ""
        if record:
            candidate = Path(record) / "bin/java"
            if candidate.is_file():
                return candidate
    return None


def _boot_doc_paths(prefix: Path) -> list[Path] | None:
    """Boot document paths from the installed index, or None when absent."""
    index = prefix / "share/ghc-jvm/bootlib.index.json"
    try:
        raw = index.read_bytes()
    except OSError:
        return None
    try:
        value = json.loads(raw.decode("utf-8"))
    except (ValueError, UnicodeDecodeError):
        print(f"closure-archive: installed boot index is malformed: {index}", file=sys.stderr)
        raise SystemExit(1)
    rows = value.get("docs")
    if not isinstance(rows, list) or not rows:
        print(f"closure-archive: installed boot index has no documents: {index}", file=sys.stderr)
        raise SystemExit(1)
    docs: list[Path] = []
    for row in rows:
        if not isinstance(row, dict):
            print(f"closure-archive: invalid boot document row in {index}", file=sys.stderr)
            raise SystemExit(1)
        rel, digest = row.get("path"), row.get("sha256")
        if not isinstance(rel, str) or not rel or "\0" in rel \
                or not isinstance(digest, str) or len(digest) != 64 \
                or any(c not in "0123456789abcdef" for c in digest):
            print(f"closure-archive: invalid boot document path/hash in {index}", file=sys.stderr)
            raise SystemExit(1)
        docs.append(index.parent / rel)
    return docs


TH_INVENTORY = ROOT / "scripts" / "boot_inventory_th_support.txt"


def _th_inventory_stems() -> list[str]:
    """Pinned ghc-internal TH stems (the single source refresh_boot_archive stages)."""
    try:
        lines = TH_INVENTORY.read_text(encoding="utf-8").splitlines()
    except OSError:
        return []
    return [line.strip() for line in lines
            if line.strip() and not line.strip().startswith("#")
            and line.strip().startswith(("GHC.Internal.TH.", "GHC.Boot.TH."))]


# Note [TH closure refs]: TH test programs (T20842, T20711, T23968,
# T24111, TH_overloaded_csp, TH_viewPatPrint, TH_nameSpace, T10734)
# link against BOTH TH units: ``ghc-boot-th-9.14`` (GHC.Boot.TH.*,
# the boot TH surface real GHC links TH programs against) and
# ``ghc-internal`` (GHC.Internal.TH.Syntax/Lift/Lib, staged by
# refresh_boot_archive --stage-th-support). The inventory pins only
# the ghc-internal stems, so Boot.TH refs were never located as
# --ref-doc and TH programs compiled past missing units. The pinned
# universe below is the ghc-boot-th-9.14 exposed-module list (its
# TH.* modules, dependency order) plus the always-required
# ghc-internal support modules; stems join the inventory stems
# deduplicated, in order, and docs are located bare or unit-prefixed
# (``ghc-boot-th-9.14_GHC.Boot.TH.Syntax.jstg.json``).
BOOT_TH_STEMS = (
    "GHC.Boot.TH.Syntax",
    "GHC.Boot.TH.Quote",
    "GHC.Boot.TH.Lib.Map",
    "GHC.Boot.TH.Lib",
    "GHC.Boot.TH.Lift",
    "GHC.Boot.TH.PprLib",
    "GHC.Boot.TH.Ppr",
)
ALWAYS_TH_STEMS = ("GHC.Internal.TH.Syntax", "GHC.Internal.TH.Lift",
                   "GHC.Internal.TH.Quote", "GHC.Internal.TH.Lib",
                   "GHC.Internal.Lexeme")
# ghc-boot-th-9.14 also exposes the TH-adjacent peer modules
# GHC.Boot.TH.Syntax/Quote bodies reference (language-extension and
# foreign-source declarations); pin them in the same universe so a
# Boot.TH doc referencing a peer locates it instead of compiling
# past a missing unit (same failure shape as the TH.* stems).
BOOT_TH_PEER_STEMS = (
    "GHC.LanguageExtensions.Type",
    "GHC.ForeignSrcLang.Type",
    "GHC.Lexeme",
)
BOOT_TH_UNIT = "ghc-boot-th-9.14"

# Note [w297 closure-archive units]: darwin-5 pixel logs (job-1881..1883,
# job-1899) proved closure-archive.jar carried none of the burn-down
# units below, so TH/heap/os-string/transformers importers refused rc=3
# at link. The TH stems are now *emitted* into the archive (not ref-only):
# closure specs materialize their documents, `_th_ref_docs` locates them,
# and `main` keeps them as compile targets instead of stripping them
# into `th_only`. Boot isolation is unchanged -- no TH stem joins the
# 207-document boot index; only the closure archive grows.
W297_EMITTED_TH_STEMS = frozenset((
    *ALWAYS_TH_STEMS, *BOOT_TH_STEMS, *BOOT_TH_PEER_STEMS))

# Driver-vendored closure documents (single-provider rule owned by
# DRIVER_VENDORED_CLOSURE_MODULES in build_testsuite_closure.py; paths
# mirror UpstreamTestsuiteBatchDriver's committed defaults). The closure
# builder never emits these modules into testsuite-closure/, so the jar
# builder ships the vendored documents themselves: without this,
# GHC.Internal.System.Mem.perform{GC,MajorGC} and
# GHC.Internal.Control.Monad.{unless,forever,replicateM_} (w297, 13x/15x)
# had no provider in closure-archive.jar even though their specs exist.
VENDORED_CLOSURE_DOC_RELS = (
    "tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json",
    "tests/weak-qual-src/closure/GHC.Internal.System.Mem.jstg.json",
    "s0-prep/managed-span/closure/GHC.Internal.Control.Monad.jstg.json",
)


def vendored_closure_docs(root=ROOT) -> list[Path]:
    """Existing driver-vendored closure docs under `root`, sorted by name.

    Absent files (sparse checkout without the vendored tree) are simply
    omitted -- never invented, never an error (mirrors the documented
    no-op behaviour for absent inputs in the module docstring).
    """
    root = Path(root)
    found = [root / rel for rel in VENDORED_CLOSURE_DOC_RELS
             if (root / rel).is_file()]
    return sorted(found, key=lambda p: p.name)


def th_doc_stem(name: str) -> str:
    """Bare module stem of a closure document file name.

    ``ghc-boot-th-9.14_GHC.Boot.TH.Syntax.jstg.json`` ->
    ``GHC.Boot.TH.Syntax``; bare names pass through unchanged.
    Total: unknown shapes return the ``.jstg.json``-stripped name.
    """
    stem = _doc_stem(Path(name))
    _head, sep, tail = stem.partition("_")
    if sep and tail[:1].isupper():
        return tail
    return stem


def _th_stems() -> list[str]:
    """TH ref-doc stem universe: inventory + ghc-boot-th + internal support."""
    seen: list[str] = []
    for stem in (*_th_inventory_stems(), *BOOT_TH_STEMS, *ALWAYS_TH_STEMS,
                 *BOOT_TH_PEER_STEMS):
        if stem not in seen:
            seen.append(stem)
    return seen


def _th_ref_docs(boot_docs, closure_docs, closure_dir, build_dir, prefix):
    """Ref-docs for ghc-internal TH modules the closure documents reference.

    Containers documents (Data.IntSet.Internal / Data.Map.Internal)
    reference `GHC.Internal.TH.Syntax`/`TH.Lib`/`TH.Lift` (unit
    `ghc-internal`), which the 207-document boot index deliberately
    lacks; without them the compiler warns on every missing unit.
    Needed stems are inventory stems referenced by any compile input:
    the extra closure documents AND the boot ref-docs (w275-s2a: boot
    ref-doc ``Data.Fixed`` references ``GHC.Internal.TH.Syntax.$p1Quote``
    transitively, so scanning closure docs alone missed the need and
    Data.Fixed/Data.Array.Byte compiles failed). Located docs are
    scanned too (fixed point: TH.Lib/Lift reference TH.Syntax), bounded
    by the inventory size. Each stem is located deterministically in
    the boot index, the closure dir, the staged boot-archive docs, or
    the installed prefix docs, in that order. Returns (found, missing)
    in inventory order, deduplicated by document name.
    """
    stems = _th_stems()
    if not stems:
        return [], []

    def _blob(doc):
        try:
            return doc.read_bytes()
        except OSError:
            return b""

    blobs = [_blob(doc) for doc in (*boot_docs, *closure_docs)]
    by_name = {p.name: p for p in boot_docs}
    search_dirs = [closure_dir, build_dir / "boot-archive" / "docs"]
    if prefix is not None:
        search_dirs.append(prefix / "share" / "ghc-jvm" / "docs")

    def _locate(stem):
        hit = by_name.get(f"{stem}.jstg.json")
        if hit is not None:
            return hit
        # Out-of-tree units stage unit-prefixed docs (ghc-boot-th-9.14_
        # GHC.Boot.TH.Syntax.jstg.json, ghc-internal-9.1401_GHC.Internal
        # .TH.Lift.jstg.json); bare-name lookup alone misses them.
        for name in sorted(by_name):
            if th_doc_stem(name) == stem:
                return by_name[name]
        for directory in search_dirs:
            candidate = directory / f"{stem}.jstg.json"
            if candidate.is_file():
                return candidate
            prefixed = sorted(directory.glob(f"*_{stem}.jstg.json"))
            if prefixed:
                return prefixed[0]
        return None

    needed, found_by_stem = [], {}
    for _ in range(len(stems) + 1):
        fresh = [s for s in stems if s not in needed
                 and any(s.encode() in b for b in blobs)]
        if not fresh:
            break
        for stem in fresh:
            needed.append(stem)
            hit = _locate(stem)
            if hit is not None:
                found_by_stem[stem] = hit
                blobs.append(_blob(hit))
    found = [found_by_stem[s] for s in stems if s in found_by_stem]
    missing = [s for s in stems if s in needed and s not in found_by_stem]
    return found, missing


def th_missing_refuses(missing, *, strict: bool) -> bool:
    """Remote pixel runs stage only the 207 boot docs (no TH support), so a
    missing referenced TH ref-doc warns and proceeds (legacy missing-unit
    warnings) unless strict (`--require-th-support` /
    $GHC_JVM_REQUIRE_TH_SUPPORT=1, e.g. a `--stage-th-support` validation
    run) demands fail-closed refusal."""
    return bool(missing) and strict


def exe_closure_argv(exe, out_jar, boot_docs, closure_docs, th_only=(),
                     production_boot_jar=None) -> list[str]:
    """Stage1 ``exe:ghc`` argv for the closure archive (w298 cutover).

    ``ghc --target=jvm --rts-abi=production --boot-archive`` compiles
    the boot + TH-ref + closure documents whole, in-process: zero
    ``jvm/compiler/`` Java subprocesses, no ``ghcjvm.compiler.Main``.
    Deterministic order (boot sorted, then th_only, then closure
    sorted) keeps the jar byte-stable for a fixed input set.

    With ``production_boot_jar`` the validated companion (see
    :func:`production_boot_modules`) rides ``--boot-jar`` only: the
    boot documents are *not* positional inputs (their classes would
    duplicate the companion's), and a companion passed among the
    inputs refuses with ``ValueError`` before any invocation. A
    missing/non-file companion likewise refuses here; full archive
    validation is :func:`production_boot_modules`' job in ``main``.
    """
    docs = [str(p) for p in sorted(boot_docs, key=lambda p: Path(p).name)]
    docs += [str(p) for p in th_only]
    docs += [str(p) for p in sorted(closure_docs, key=lambda p: Path(p).name)]
    # Note [climit79 production compile bounds]: the RTS heap cap
    # rides the single exe invocation (+RTS ... -RTS, mirroring
    # production_boot_jar.sh); CPU/wall bounds are applied by
    # run_exe_compile at spawn time.
    argv = [str(exe), "+RTS", EXE_RTS_HEAP_LIMIT, "-RTS",
            "--target=jvm", f"--rts-abi={PRODUCTION_RTS_ABI}", "--boot-archive"]
    if production_boot_jar is not None:
        boot = Path(production_boot_jar)
        if not boot.is_file():
            raise ValueError(
                f"production boot jar is not an existing file: {boot}; refusing")
        boot_abs = os.path.abspath(boot)
        if any(os.path.abspath(p) == boot_abs for p in (*boot_docs, *th_only, *closure_docs)):
            raise ValueError(
                "production boot jar is a companion archive passed via "
                f"--boot-jar only, never a positional input: {boot}; refusing")
        argv += ["--boot-jar", str(boot)]
        docs = [str(p) for p in th_only]
        docs += [str(p) for p in sorted(closure_docs, key=lambda p: Path(p).name)]
    return [*argv, "-o", str(out_jar), *docs]


def java_closure_argv(java, cp_jars, out_jar, boot_docs, closure_docs, th_only=()) -> list[str]:
    """Legacy compiler argv, preserved for independent unit tests only.

    Not invoked by any production path since closeboot88 retired the
    ``java-compiler`` lane; see Note [closeboot88 jvm/compiler retirement].
    """
    return [str(java), "-Xmx4g", "-XX:ActiveProcessorCount=4",
            "-cp", os.pathsep.join(str(p) for p in cp_jars),
            "ghcjvm.compiler.Main",
            *[arg for doc in sorted(boot_docs, key=lambda p: str(p)) for arg in ("--ref-doc", str(doc))],
            *[arg for doc in th_only for arg in ("--ref-doc", str(doc))],
            "--jar", str(out_jar),
            *[str(doc) for doc in sorted(closure_docs, key=lambda p: str(p))]]


def _exe_fingerprint(exe, boot_docs, closure_docs, extra_docs=(), th_missing=(),
                     production_boot_jar=None) -> str:
    """INV-COMP-008 digest for ``exe-ghc`` archives.

    Binds the real stage1 exe bytes, the production RTS ABI every exe
    closure compile now requests, every positional document, and --
    where the ``--boot-jar`` companion route is used -- the companion
    jar's SHA-256 (``boot_docs`` then contributes no entries because
    the boot documents are not inputs; the jar bytes cover them).
    Schema 5 binds the archive recipe, the staged RTS tree, and the
    explicit ``link_epoch`` entry (CLOSURE_LINK_EPOCH, currently
    ``ghc-jvm-link-3``): a v2-era stamp or archive can never match.
    Standalone document-to-library builds without a runtime use a
    separate namespace,
    so they cannot populate a Pixel cache for a specific runtime.
    """
    entries: list[tuple[str, str, str]] = [
        ("exe_ghc", Path(exe).name, _sha_file(Path(exe))),
        ("builder", "closure", _sha_file(Path(__file__))),
        ("rts_abi", PRODUCTION_RTS_ABI, ""),
        ("link_epoch", CLOSURE_LINK_EPOCH, ""),
        # Note [climit79 production compile bounds]: archives built
        # unbounded (legacy 1800 s wall, no CPU/heap cap) never digest-
        # match a bounded compile.
        ("compile_cpu_secs", str(EXE_CPU_LIMIT_SECS), ""),
        ("compile_wall_secs", str(EXE_WALL_LIMIT_SECS), ""),
        ("rts_heap", EXE_RTS_HEAP_LIMIT, "")]
    rts = os.environ.get("GHC_JVM_RTS_CLASSES", "")
    if not rts and Path(exe).parent.name == "bin":
        installed = Path(exe).parent.parent / "libexec/ghc-jvm"
        if installed.is_dir():
            rts = str(installed / "rts-classes")
    if rts:
        from unified_testsuite_argv import _walk_files
        root = Path(rts)
        paths = _walk_files(root, "GHC_JVM_RTS_CLASSES")
        if "ghcjvm/rts/JarMain.class" not in paths:
            raise ValueError("GHC_JVM_RTS_CLASSES lacks ghcjvm/rts/JarMain.class")
        entries.extend(("rts_file", name, _sha_file(root / name)) for name in paths)
    else:
        entries.append(("rts_unstaged", "", ""))
    if production_boot_jar is not None:
        boot = Path(production_boot_jar)
        entries.append(("production_boot_jar", boot.name, _sha_file(boot)))
    for role, docs in (("boot_doc", boot_docs), ("th_only", extra_docs),
                       ("closure_doc", closure_docs)):
        for path in docs:
            path = Path(path)
            entries.append((role, path.name, _sha_file(path)))
    entries.extend(("th_missing", str(stem), "") for stem in th_missing)
    digest = hashlib.sha256()
    digest.update(b"closure-fingerprint-exe-5\0")
    for role, name, file_sha in sorted(entries):
        digest.update(f"{role}\0{name}\0{file_sha}\n".encode("utf-8"))
    return digest.hexdigest()



def exe_doc_version_refusals(docs) -> list[str]:
    """``name:version`` for docs stage1 ``exe:ghc`` refuses to read.

    The exe AST reader accepts only ``jstg`` 2.2/2.3-draft; a stale
    vendored document (e.g. a 2.0-draft document such as the former
    ``GHC.Internal.Prim.Panic`` copy, since regenerated at 2.3-draft
    from pinned source -- see its PROVENANCE.md)
    must fail closed here, naming the offender, instead of surfacing
    as an opaque downstream compile refusal.
    """
    refused = []
    for path in docs:
        path = Path(path)
        try:
            doc = json.loads(path.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            refused.append(f"{path.name}:unreadable")
            continue
        if doc.get("format") != "jstg" or doc.get("version") not in EXE_ACCEPTED_JSTG_VERSIONS:
            refused.append(f"{path.name}:{doc.get('version')}")
    return refused


def _docs_in(docs_dir) -> list[Path] | None:
    """Sorted ``*.jstg.json`` in ``docs_dir``, or None when absent/empty."""
    try:
        docs = sorted(Path(docs_dir).glob("*.jstg.json"))
    except OSError:
        return None
    return docs or None


def resolve_boot_docs_exe(build_dir) -> list[Path] | None:
    """Boot documents for the exe lane (no installed prefix required).

    ``$GHC_JVM_BOOT_DOCS_DIR`` > staged ``boot-archive``/``demo-bootlib``
    docs under the build dir > the same trees under any ancestor's
    ``.build`` (fleet slots share the main checkout's 207-doc tree).
    An explicitly set override that holds no documents orients no
    fallback: it raises ``ValueError`` (closure44) instead of silently
    borrowing another tree's documents.
    """
    override = os.environ.get("GHC_JVM_BOOT_DOCS_DIR", "")
    if override:
        hit = _docs_in(override)
        if hit is None:
            raise ValueError(
                f"GHC_JVM_BOOT_DOCS_DIR={override} holds no *.jstg.json "
                "documents; refusing to borrow boot documents from "
                "another tree")
        return hit
    build_dir = Path(build_dir)
    for cand in (build_dir / "boot-archive" / "docs", build_dir / "demo-bootlib" / "docs"):
        hit = _docs_in(cand)
        if hit is not None:
            return hit
    for anc in ROOT.parents:
        for cand in (anc / ".build" / "demo-bootlib" / "docs",
                     anc / ".build" / "boot-archive" / "docs",
                     anc / "demo-bootlib" / "docs"):
            hit = _docs_in(cand)
            if hit is not None:
                return hit
    return None


def loader_check_argv(java, cp_jars, jar_path) -> list[str]:
    """Argv for the production compile-only LoaderCheck gate over a jar."""
    return [str(java), "-cp", os.pathsep.join(str(p) for p in cp_jars),
            "ghcjvm.compiler.LoaderCheck", "--program", str(jar_path)]


def verify_loader(java, cp_jars, jar_path) -> bool:
    """Fail-closed library-jar class validation smoke.

    A stale or corrupt closure archive must never silently poison a
    Pixel run behind a matching digest stamp. Measured w275-s2a:
    ``ghcjvm.compiler.LoaderCheck`` (a program-jar gate) refuses even
    a producer-built library closure jar (rc=1, java/lang/Throwable
    allowlist), so it cannot gate library archives; this hook instead
    requires a readable zip with intact CRCs, at least one class, a
    link manifest, and a well-formed CAFEBABE header (major >= 45)
    on every class entry. `java`/`cp_jars` are accepted for symmetry
    with `loader_check_argv` callers.
    """
    del java, cp_jars
    path = Path(jar_path)
    if not zipfile.is_zipfile(path):
        return False
    try:
        with zipfile.ZipFile(path) as zf:
            if zf.testzip() is not None:
                return False
            names = zf.namelist()
            classes = [n for n in names if n.endswith(".class")]
            if not classes or not any(n.endswith(".link.json") for n in names):
                return False
            for name in classes:
                head = zf.read(name)[:8]
                if len(head) < 8 or head[:4] != b"\xca\xfe\xba\xbe":
                    return False
                if int.from_bytes(head[6:8], "big") < 45:
                    return False
    except (OSError, zipfile.BadZipFile, RuntimeError, NotImplementedError):
        return False
    return True


def _fingerprint(compiler_jar: Path, rts_jar: Path, bcprov_jar: Path,
                 index: Path, boot_docs: list[Path], closure_docs: list[Path],
                 extra_docs=(), th_missing=()) -> str:
    """Role-labelled, relocation-independent cache fingerprint (INV-COMP-008).

    Every compile input -- compiler/RTS/bcprov jars, boot index,
    boot docs, th_only ref-docs, closure docs, and referenced-but-
    missing TH stems -- contributes one ``(role, name, sha256)``
    entry; entries are hashed in sorted-entry order, never in path
    or discovery order. Relocating the same set under a differently
    ordered prefix (installed prefix vs staged boot-archive vs
    closure dir) therefore rehashes identically, while any content
    change -- including a compiler/RTS ABI bump -- changes the
    digest and forces one clean rebuild. Role labels keep a jar
    swapped into another slot from colliding. Schema 2: digests
    stamped under the positional/path-ordered schema never match,
    so existing archives rebuild exactly once.
    """
    entries: list[tuple[str, str, str]] = [
        ("compiler_jar", Path(compiler_jar).name, _sha_file(Path(compiler_jar))),
        ("rts_jar", Path(rts_jar).name, _sha_file(Path(rts_jar))),
        ("bcprov_jar", Path(bcprov_jar).name, _sha_file(Path(bcprov_jar))),
        ("boot_index", Path(index).name, _sha_file(Path(index))),
    ]
    for role, docs in (("boot_doc", boot_docs), ("th_only", extra_docs),
                       ("closure_doc", closure_docs)):
        for path in docs:
            path = Path(path)
            entries.append((role, path.name, _sha_file(path)))
    entries.extend(("th_missing", str(stem), "") for stem in th_missing)
    digest = hashlib.sha256()
    digest.update(b"closure-fingerprint-2\0")
    for role, name, file_sha in sorted(entries):
        digest.update(f"{role}\0{name}\0{file_sha}\n".encode("utf-8"))
    return digest.hexdigest()


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--build-dir", default=None,
                        help="build root holding testsuite-closure/ (default: <repo>/.build)")
    parser.add_argument("--prefix", default=None,
                        help="installed prefix (default: from GHC_JVM_TEST_COMPILER)")
    parser.add_argument("--java", default=None, help="java executable (default: $JAVA_HOME/bin/java)")
    parser.add_argument("--compiler-env", default="TEST_HC",
                        help="env var naming the compiler under test (default: TEST_HC)")
    parser.add_argument("--require-th-support", action="store_true",
                        help="fail closed when a referenced ghc-internal TH "
                             "ref-doc is absent (default: warn and proceed; "
                             "see also $GHC_JVM_REQUIRE_TH_SUPPORT=1)")
    parser.add_argument("--verify-loader", action="store_true",
                        help="run the LoaderCheck class-validation gate over "
                             "the archive post-build (and over a digest-hit "
                             "archive, rebuilding on failure) so a stale/bad "
                             "closure-archive.jar cannot silently poison "
                             "runs (see also $GHC_JVM_VERIFY_LOADER=1)")
    parser.add_argument("--backend-driver", default=None,
                        help="closure archive driver (only 'exe-ghc'; default: "
                             "$GHC_JVM_BACKEND_DRIVER, $GHC_JVM_USE_EXE_GHC=1, "
                             "else exe-ghc even when stage1 exe:ghc is absent; "
                             "'java-compiler' is retired and refused)")
    parser.add_argument("--exe", dest="exe_ghc", default=None,
                        help="stage1 exe:ghc path (default: $GHC_JVM_EXE or "
                             ".build/goal0037/stage1/ghc)")
    parser.add_argument("--production-boot-jar", default=None,
                        help="separate production 207+Panic boot archive "
                             "companion for the exe-ghc lane "
                             "(default: $GHC_JVM_PRODUCTION_BOOT_JAR; "
                             "see Note [production boot companion])")
    parser.add_argument("--require-zero-refusals", action="store_true",
                        help="fail closed when the refusal audit records any "
                             "refused binding in a watched package (text/"
                             "bytestring/containers/unix/process/directory); "
                             "the audit is always recorded beside the jar "
                             "(see also $GHC_JVM_REQUIRE_ZERO_CLOSURE_REFUSALS=1)")
    args = parser.parse_args()
    strict_th = args.require_th_support or os.environ.get(
        "GHC_JVM_REQUIRE_TH_SUPPORT", "") == "1"
    strict_zero = args.require_zero_refusals or os.environ.get(
        "GHC_JVM_REQUIRE_ZERO_CLOSURE_REFUSALS", "") == "1"
    verify = args.verify_loader or os.environ.get(
        "GHC_JVM_VERIFY_LOADER", "") == "1"
    production_boot_jar = resolve_production_boot_jar(args.production_boot_jar)

    build_dir = Path(args.build_dir) if args.build_dir else (ROOT / ".build")
    try:
        exe_path = Path(args.exe_ghc) if args.exe_ghc else resolve_exe_ghc()
        driver = resolve_backend_driver(args.backend_driver, exe=exe_path)
        # closeboot88: no require_exe_ghc here -- a missing exe fails
        # closed only at the real compiler need (fingerprint/compile
        # below, after ensure's warm skip and before any cache-hit
        # reuse that needs the exe-bound fingerprint).
    except ValueError as exc:
        print(f"closure-archive: {exc}", file=sys.stderr)
        return 2
    try:
        closure_dir = ensure_testsuite_closure(
            build_dir, backend_driver=driver, exe_ghc=exe_path)
    except ValueError as exc:
        print(f"closure-archive: {exc}", file=sys.stderr)
        return 2
    closure_docs = sorted(closure_dir.glob("*.jstg.json"))
    jar_path = closure_dir / CLOSURE_JAR_NAME
    digest_path = closure_dir / CLOSURE_DIGEST_NAME
    if not closure_docs:
        print("closure-archive: no closure documents; nothing to package", file=sys.stderr)
        return 1

    prefix = _resolve_prefix(args.prefix, args.compiler_env)
    compiler_jar = rts_jar = bcprov_jar = None
    # Capture and packaging must agree on which modules the boot jar
    # supplies. A retained capture supersedes any older install index.
    use_index = prefix is not None and not os.environ.get("GHC_JVM_BOOT_DOCS_DIR")
    boot_docs = _boot_doc_paths(prefix) if use_index else None
    if boot_docs is None:
        try:
            boot_docs = resolve_boot_docs_exe(build_dir)
        except ValueError as exc:
            print(f"closure-archive: {exc}; refusing", file=sys.stderr)
            return 1
    if boot_docs is None:
        print("closure-archive: no boot documents; refusing on the "
              "exe-ghc lane (no success without inputs)", file=sys.stderr)
        return 1
    java = _resolve_java(args.java, prefix)
    boot_names = {p.name for p in boot_docs}
    closure_docs = [p for p in closure_docs if p.name not in boot_names]
    # Ship the driver-vendored documents (see VENDORED_CLOSURE_DOC_RELS):
    # deterministic name dedup, boot names stay excluded (boot isolation).
    _by_name = {p.name: p for p in closure_docs}
    vendored_present_docs = vendored_closure_docs()
    for _vendored in vendored_present_docs:
        if _vendored.name not in boot_names and _vendored.name not in _by_name:
            _by_name[_vendored.name] = _vendored
    closure_docs = [_by_name[name] for name in sorted(_by_name)]
    if not closure_docs:
        print("closure-archive: no extra closure documents; nothing to package", file=sys.stderr)
        return 1
    absent = [str(p) for p in (*boot_docs, *closure_docs) if not p.is_file()]
    if absent:
        print(f"closure-archive: documents absent ({', '.join(absent[:4])}"
              f"{'...' if len(absent) > 4 else ''}); refusing", file=sys.stderr)
        return 1

    # ghc-internal TH ref-docs: containers documents reference
    # GHC.Internal.TH.Syntax/TH.Lift (unit ghc-internal is absent from
    # the boot index by design). w297: the pinned TH stems are emitted
    # into this closure archive as compile targets (see
    # W297_EMITTED_TH_STEMS); boot isolation is unchanged. Fail loudly
    # when a referenced one cannot be located instead of compiling
    # past missing-unit warnings.
    th_ref_docs, th_missing = _th_ref_docs(boot_docs, closure_docs, closure_dir, build_dir, prefix)
    # w297: TH stems are emitted into the archive (compile targets), not
    # stripped ref-only; any other located ref-doc stays th_only.
    emitted_th = [p for p in th_ref_docs
                  if p.name not in boot_names
                  and th_doc_stem(p.name) in W297_EMITTED_TH_STEMS]
    th_only = [p for p in th_ref_docs
               if p.name not in boot_names and p not in emitted_th]
    _present = {p.name for p in closure_docs}
    for _th_doc in emitted_th:
        if _th_doc.name not in _present:
            closure_docs.append(_th_doc)
            _present.add(_th_doc.name)
    closure_docs = sorted(closure_docs, key=lambda p: p.name)
    if th_missing_refuses(th_missing, strict=strict_th):
        print(f"closure-archive: ghc-internal TH ref-docs absent ({', '.join(th_missing)}); "
              "stage them via scripts/refresh_boot_archive.py --stage-th-support; refusing",
              file=sys.stderr)
        return 1
    if th_missing:
        print(f"closure-archive: warning: ghc-internal TH ref-docs absent "
              f"({', '.join(th_missing)}); proceeding without them (remote "
              "207-doc staging); stage via scripts/refresh_boot_archive.py "
              "--stage-th-support or pass --require-th-support to refuse",
              file=sys.stderr)
    if th_only:
        th_names = {p.name for p in th_only}
        closure_docs = [p for p in closure_docs if p.name not in th_names]
        if not closure_docs:
            print("closure-archive: no extra closure documents; nothing to package", file=sys.stderr)
            return 1

    # Note [production boot companion]: an explicitly configured
    # companion takes over boot provision on the exe lane -- validate
    # it fail-closed, drop the boot documents (and any closure doc the
    # companion already provides, e.g. Panic) from the inputs so no
    # class is emitted twice, and never fall back silently. (The
    # driver here is always exe-ghc; java-compiler was refused in
    # main's driver resolution above.)
    effective_boot_docs = boot_docs
    companion_modules: set[str] | None = None
    if driver == "exe-ghc" and production_boot_jar is not None:
        try:
            boot_modules = production_boot_modules(production_boot_jar)
            companion_modules = boot_modules
        except ValueError as exc:
            print(f"closure-archive: {exc}; refusing (no fallback to "
                  "boot-doc inputs)", file=sys.stderr)
            return 1
        effective_boot_docs = []
        closure_docs, dropped = exclude_companion_docs(closure_docs, boot_modules)
        th_only, dropped_th = exclude_companion_docs(th_only, boot_modules)
        dropped_all = dropped + dropped_th
        if dropped_all:
            print("closure-archive: production boot companion already provides "
                  f"({', '.join(sorted(p.name for p in dropped_all))}); "
                  "excluding from closure inputs (no duplicate classes)",
                  file=sys.stderr)
        if not closure_docs and not th_only:
            print("closure-archive: no closure documents beyond the production "
                  "boot companion; refusing on the exe-ghc lane "
                  "(no success without inputs)", file=sys.stderr)
            return 1
    if driver == "exe-ghc":
        # Real compiler need (closeboot88): companion-stamp gate,
        # exe-bound fingerprint and any compile require the stage1
        # binary; ensure's warm skip already had its chance above, so
        # a missing exe fails closed here, never via a Java fallback.
        try:
            exe_path = require_exe_ghc(driver, explicit=args.exe_ghc)
        except ValueError as exc:
            print(f"closure-archive: {exc}", file=sys.stderr)
            return 2
        if production_boot_jar is not None and companion_modules is not None:
            # Real production companion lane: stamp, exact required
            # docs by module, vendored docs and duplicates gate both
            # digest reuse and any rebuild (Note in
            # production_companion_refusals). Reduced fixtures without
            # a companion never enter here.
            gate_problems = production_companion_refusals(
                closure_dir=closure_dir, exe_path=exe_path,
                boot_docs=boot_docs,
                present_docs=[*th_only, *closure_docs],
                vendored_docs=vendored_present_docs,
                companion_modules=companion_modules)
            if gate_problems:
                print("closure-archive: production companion gate refused "
                      f"({'; '.join(gate_problems)}); "
                      "refusing (no reuse, no build, no fallback)",
                      file=sys.stderr)
                return 1
        duplicates = duplicate_doc_modules(
            [*effective_boot_docs, *th_only, *closure_docs])
        if duplicates:
            detail = "; ".join(
                f"{module} ({', '.join(names)})"
                for module, names in list(duplicates.items())[:4])
            print(f"closure-archive: duplicate module documents on the "
                  f"exe-ghc lane: {detail}; refusing", file=sys.stderr)
            return 1
        version_refusals = exe_doc_version_refusals(
            [*effective_boot_docs, *th_only, *closure_docs])
        if version_refusals:
            print(f"closure-archive: exe:ghc refuses JSTG versions "
                  f"({', '.join(version_refusals[:4])}"
                  f"{'...' if len(version_refusals) > 4 else ''}); "
                  "regenerate the documents at jstg "
                  f"{'/'.join(EXE_ACCEPTED_JSTG_VERSIONS)}; refusing", file=sys.stderr)
            return 1
        try:
            fingerprint = _exe_fingerprint(
                exe_path, effective_boot_docs, closure_docs, th_only,
                th_missing=th_missing,
                production_boot_jar=production_boot_jar)
        except (OSError, ValueError, ImportError) as exc:
            print(f"closure-archive: cannot fingerprint production inputs: {exc}",
                  file=sys.stderr)
            return 1
    else:
        # Unreachable: resolve_backend_driver returns only exe-ghc or
        # refuses (closeboot88). Kept fail-closed, never a Java lane.
        print("closure-archive: unsupported backend driver; refusing", file=sys.stderr)
        return 2
    try:
        stamped = digest_path.read_text(encoding="utf-8").strip()
    except (OSError, UnicodeError):
        stamped = ""
    cp_jars = () if driver == "exe-ghc" else (compiler_jar, rts_jar, bcprov_jar)
    if driver == "exe-ghc" and jar_path.is_file() and production_cache_hit(
            stamped, fingerprint, jar_path,
            {module_name_of(_doc_stem(Path(p)))
             for p in (*effective_boot_docs, *th_only, *closure_docs)},
            closure_dir / REFUSAL_AUDIT_NAME):
        print(f"closure-archive: ready: {len(closure_docs)} modules in {jar_path} (digest match)")
        return 0
    if stamped == fingerprint and jar_path.is_file():
        if driver == "exe-ghc":
            print("closure-archive: existing archive does not match the "
                  "bound digest/artifact/emitted set; rebuilding",
                  file=sys.stderr)
        elif verify and not verify_loader(java, cp_jars, jar_path):
            print("closure-archive: existing archive failed LoaderCheck; rebuilding",
                  file=sys.stderr)
        else:
            print(f"closure-archive: ready: {len(closure_docs)} modules in {jar_path} (digest match)")
            return 0

    if driver == "exe-ghc":
        # Unique temp name: parallel fleet slots must not collide on
        # one fixed temp path.
        fd, tmp_name = tempfile.mkstemp(
            prefix=CLOSURE_JAR_NAME + ".", suffix=".tmp", dir=jar_path.parent)
        os.close(fd)
        tmp_jar = Path(tmp_name)
    else:
        tmp_jar = jar_path.with_name(CLOSURE_JAR_NAME + ".tmp")
        try:
            tmp_jar.unlink()
        except OSError:
            pass
    if driver == "exe-ghc":
        try:
            argv = exe_closure_argv(exe_path, tmp_jar, effective_boot_docs,
                                    closure_docs, th_only,
                                    production_boot_jar=production_boot_jar)
        except ValueError as exc:
            print(f"closure-archive: {exc}; refusing", file=sys.stderr)
            try:
                tmp_jar.unlink()
            except OSError:
                pass
            return 1
    else:
        print("closure-archive: unsupported backend driver; refusing "
              "(no Java subprocess lane)", file=sys.stderr)
        _remove_quietly(tmp_jar)
        return 2
    # Deterministic refusal audit over every compiled document (see Note
    # [Closure refusal audit]); recorded even on compiler failure so the
    # classification survives the rc!=0 tail below. The exe lane audits
    # its whole input set (boot + th_only + closure), not closure alone.
    audit_docs = ([*effective_boot_docs, *th_only, *closure_docs]
                  if driver == "exe-ghc" else closure_docs)
    audit_path = closure_dir / REFUSAL_AUDIT_NAME
    try:
        # Note [climit79 production compile bounds]: the sole
        # production lane is the single bounded invocation in
        # run_exe_compile (CPU 1260, wall min(existing, 1290), RTS
        # -M9600m in argv); no other lane runs here.
        proc = run_exe_compile(argv)
    except subprocess.TimeoutExpired as exc:
        print(f"closure-archive: compiler timed out after "
              f"{exc.timeout}s; refusing (no partial artifact published)",
              file=sys.stderr)
        if driver == "exe-ghc":
            partial = exc.stderr
            if isinstance(partial, (bytes, bytearray)):
                partial = bytes(partial).decode("utf-8", "replace")
            try:
                _write_text_atomic(
                    audit_path,
                    audit_json(audit_refusals(partial or "", audit_docs)))
            except OSError as audit_exc:
                print(f"closure-archive: refusal audit write failed: {audit_exc}",
                      file=sys.stderr)
        _remove_quietly(tmp_jar)
        return 1
    except (OSError, subprocess.SubprocessError) as exc:
        print(f"closure-archive: compiler spawn failed: {exc}", file=sys.stderr)
        _remove_quietly(tmp_jar)
        return 1
    audit = audit_refusals(proc.stderr or "", audit_docs)
    try:
        _write_text_atomic(audit_path, audit_json(audit))
    except OSError as exc:
        print(f"closure-archive: refusal audit write failed: {exc}", file=sys.stderr)
        _remove_quietly(tmp_jar)
        return 1
    print(f"closure-archive: {refusal_audit_summary(audit)}; recorded in {audit_path}",
          file=sys.stderr)
    if zero_refusal_refuses(audit, strict=strict_zero or driver == "exe-ghc"):
        print("closure-archive: watched-package refusals present; refusing "
              "(--require-zero-refusals)", file=sys.stderr)
        _remove_quietly(tmp_jar)
        return 1
    if proc.returncode != 0 or not tmp_jar.is_file():
        tail = ((proc.stderr or "") + "\n" + (proc.stdout or "")).strip().splitlines()
        detail = "; ".join(line.strip() for line in tail[-4:] if line.strip())[:400]
        print(f"closure-archive: compiler failed (rc={proc.returncode}): {detail}", file=sys.stderr)
        _remove_quietly(tmp_jar)
        return 1
    if (verify or driver == "exe-ghc") \
            and not verify_loader(java, cp_jars, tmp_jar):
        print("closure-archive: rebuilt archive failed LoaderCheck; refusing", file=sys.stderr)
        _remove_quietly(tmp_jar)
        return 1
    if driver == "exe-ghc" and not production_emitted_set_matches(
            tmp_jar,
            {module_name_of(_doc_stem(Path(p))) for p in audit_docs}):
        print("closure-archive: rebuilt archive emitted set is not the "
              "exact class/link pairs for the compiled documents; "
              "refusing (no partial artifact published)", file=sys.stderr)
        _remove_quietly(tmp_jar)
        return 1
    try:
        if driver == "exe-ghc":
            _publish_jar_and_digest(tmp_jar, jar_path, digest_path, fingerprint,
                                    artifact_sha256=_sha_file(tmp_jar))
        else:
            _publish_jar_and_digest(tmp_jar, jar_path, digest_path, fingerprint)
    except (OSError, ValueError) as exc:
        print(f"closure-archive: publish failed: {exc}; "
              "no partial artifact published", file=sys.stderr)
        return 1
    print(f"closure-archive: ready: {len(closure_docs)} modules in {jar_path} (rebuilt)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
