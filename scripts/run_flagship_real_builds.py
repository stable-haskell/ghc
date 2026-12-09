#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Flagship-apps full-upstream real builds (``INV-FFI-004`` + Addendum).

Track 11 (``flagship-apps``) P1 promotion: while
``scripts/run_flagship_apps_matrix.py`` runs live kernel *probes*
(``phase: "kernel-probe"``), this tool performs REAL full-upstream
builds and upstream test-suite executions
(``phase: "full-upstream-build"``) and records honest per-variant
build/test-suite receipts:

* boot/standalone tier (``alex``, ``happy``, ``hscolour``,
  ``ShellCheck``): unpack the pinned upstream Hackage tarball from the
  offline ``ghc-hackage-offline-tarballs`` store (``/nix/store``),
  configure + build + test with the pinned oracle GHC, and verify
  byte-exact outputs (``--version`` bytes, generated-lexer bytes,
  test-suite stdout) across the native variants ``stock``,
  ``stock-stable-ghc`` and ``ghc-ng-ncg``.
* full-system tier (``cabal-install``, ``pandoc``, ``ghcup``):
  real native-dependency + binary readiness assessment (tarball
  presence, nixpkgs native-lib provisioning, executable link
  feasibility); receipts only when genuinely built.
* agent/node tier (``simplex-chat``, ``cardano-node``): real
  native-dependency readiness with ``INV-FFI-004`` provenance checks
  (``blst`` / ``secp256k1`` / ``libsodium``-VRF strictly from
  ``input-output-hk/iohk-nix`` ``iohkNix.overlays.crypto``; stock
  nixpkgs ``libsodium`` and Homebrew prefixes refused).

Receipts go to ``docs/reports/flagship-real-builds.json`` (durable)
and are merged into ``docs/reports/flagship-apps-status.json`` under
the ``full_builds`` key ONLY for genuinely built artifacts; anything
else is an honest structured blocker (``missing-hackage-tarball``,
``missing-build-deps-offline``, ``variant-toolchain-unavailable``,
``missing-package``, ...) that is explicitly distinct from kernel
probes (``phase: "full-upstream-build"`` never claims a probe).

``temurin-jar`` tier-1 builds run the repository's own JVM backend
(``scripts/ghc_jvm.py`` over ``.build`` artifacts on Temurin
``java``) for real; ``graal-jar`` stays honestly blocked. Offline
sources resolve across every realized store dir plus the pinned
``nix/hackage-tarballs.nix`` manifest (``INV-FFI-004`` Nix flakes
only; network fetch is always refused).

``--check`` runs the tier-1 real builds (``--app`` bounds the subset),
verifies every ``INV-FFI-004`` provenance pin, validates both
documents, and writes them (sorted keys, no timestamps; reruns are
byte-stable). ``--app`` subsets merge without disturbing other apps'
``full_builds`` entries or previously written receipts.
Exit status: 0 success, 1 build/contract/evidence mismatch,
2 usage or missing-toolchain environment failure.

Only the standard library is used. Children run argv-style with a
credential-stripped environment, in their own process session, with
whole-group SIGKILL plus reap on timeout. Scratch lives in a
temporary directory outside the repository. No network use anywhere.
"""

from __future__ import annotations

import argparse
import glob
import hashlib
import json
import os
import platform
import re
import shutil
import signal
import subprocess
import sys
import tarfile
import tempfile
import time
from pathlib import Path

TOOL = "run_flagship_real_builds.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

from compiler_variants import VARIANT_ORDER  # noqa: E402
import run_flagship_apps_matrix as M  # noqa: E402

DEFAULT_STATUS = ROOT / "docs" / "reports" / "flagship-apps-status.json"
DEFAULT_RECEIPTS = ROOT / "docs" / "reports" / "flagship-real-builds.json"

#: Native variants with a real build toolchain on this host. Each
#: receipt records the ACTUAL compiler path + version it ran under;
#: the same pinned oracle serves all three native keys transparently
#: (never silently substituted for a JVM variant).
NATIVE_VARIANTS = ("stock", "stock-stable-ghc", "ghc-ng-ncg")

#: JVM variants: ``temurin-jar`` executes for real through the
#: repository's own JVM backend (``scripts/ghc_jvm.py`` ``build`` +
#: ``run`` over ``.build/frontend`` + ``.build/jvm`` on Temurin
#: ``java``); ``graal-jar`` stays ``variant-toolchain-unavailable``
#: until a GraalVM toolchain exists on the host. A JVM receipt is
#: ``BUILT+TESTED`` only for a genuine pipeline success, otherwise
#: an honest structured blocker carrying the real tool output.
JVM_VARIANTS = ("temurin-jar", "graal-jar")

#: Pinned upstream versions (must match ``flagship-apps-status.json``).
PINNED = {
    "alex": "3.5.4.0",
    "happy": "2.1.7",
    "happy-lib": "2.1.7",
    "hscolour": "1.25",
    "ShellCheck": "0.11.0",
    "cabal-install": "3.17.0.0",
    "pandoc": "3.7.0.2",
    "ghcup": "0.2.6.2",
    "simplex-chat": "6.2.0",
    "cardano-node": "10.5.2",
}

#: Boot/standalone tier: real full-upstream build + test-suite target.
TIER1 = ("alex", "happy", "hscolour", "ShellCheck")

#: Pinned boot-snapshot documents the JVM backend compiles positionally
#: with a package's own units (``ghc_jvm.py build --boot-docs``): the
#: 207 ``.build/boot-archive/docs/*.jstg.json`` modules that bind
#: ``base``/``ghc-internal``. Without them every tier-1 unit importing
#: ``base`` refuses at link time (``call of ... from unit
#: ghc-internal, which is not in the program``) -- the exact
#: ``alex/temurin-jar`` compiler-step refusal past the ``GHC-83865``
#: fix. One checkout-wide snapshot for every app: no package,
#: module, or flag name is special-cased here.
BOOT_SNAPSHOT_DOCS = ROOT / ".build" / "boot-archive" / "docs"

#: Pre-exported library closure (``array``, ``bytestring``,
#: ``containers``, ``mtl``, ``text``, ``transformers``, ...): the
#: ``.build/testsuite-closure/*.jstg.json`` documents binding the
#: tier-1 ``build-depends`` beyond ``base``. Compiled positionally
#: right after the boot snapshot, exactly like the boot documents.
LIBRARY_CLOSURE_DOCS = ROOT / ".build" / "testsuite-closure"


def snapshot_doc_dirs() -> tuple[Path | None, list[Path]]:
    """Snapshot doc directories for one JVM-backend package build.

    Returns ``(boot, extras)``: the mandatory boot-snapshot
    directory (``None`` when the checkout carries no snapshot
    document) plus every optional library-closure directory that
    exists with documents. Callers fail closed on a missing boot
    snapshot; an absent closure simply rides no ``--boot-docs``
    entry, and the missing packages refuse honestly downstream.
    The recorded build command carries exactly the passed entries.
    """
    boot: Path | None = None
    try:
        if BOOT_SNAPSHOT_DOCS.is_dir() and any(
                BOOT_SNAPSHOT_DOCS.glob("*.jstg.json")):
            boot = BOOT_SNAPSHOT_DOCS
    except OSError:
        boot = None
    extras: list[Path] = []
    try:
        if LIBRARY_CLOSURE_DOCS.is_dir() and any(
                LIBRARY_CLOSURE_DOCS.glob("*.jstg.json")):
            extras.append(LIBRARY_CLOSURE_DOCS)
    except OSError:
        pass
    return boot, extras


def boot_snapshot_dir() -> Path | None:
    """The pinned boot-snapshot doc directory, or ``None``.

    ``None`` unless the checkout carries at least one snapshot
    document; callers fail closed with a structured blocker instead
    of linking a base-less program.
    """
    boot, _ = snapshot_doc_dirs()
    return boot

#: All nine flagship apps in canonical order (``--app`` filters this).
ALL_APPS = list(TIER1) + ["cabal-install", "pandoc", "ghcup",
                          "simplex-chat", "cardano-node"]

#: O(1) membership mirror of ``ALL_APPS`` for ``parse_apps`` probes.
_ALL_APPS_SET = frozenset(ALL_APPS)


def parse_apps(spec: str | None) -> list[str]:
    """Parse the ``--app`` filter into an app list.

    ``None``/``""``/``"all"`` selects every app; otherwise a comma
    separated subset. Unknown names raise ``ValueError`` (CLI: exit 2).
    Duplicates collapse, order is the caller's.
    """
    if spec is None or spec.strip() in ("", "all"):
        return list(ALL_APPS)
    wanted = [a.strip() for a in spec.split(",") if a.strip()]
    # Note [B3 Python Tooling Perf]: membership probes run against a
    # frozenset and dedup tracks a set alongside the order-preserving
    # result list, so ``--app`` parsing is O(W) instead of O(W*A + W^2)
    # with byte-identical order, lists, and refusal strings.
    unknown = [a for a in wanted if a not in _ALL_APPS_SET]
    if unknown:
        raise ValueError(f"unknown app(s): {', '.join(unknown)}")
    seen: set[str] = set()
    ordered: list[str] = []
    for app in wanted:
        if app not in seen:
            seen.add(app)
            ordered.append(app)
    return ordered

#: Structured blocker codes (distinct from kernel-probe verdicts).
BLOCKER_TARBALL = "missing-hackage-tarball"
BLOCKER_DEPS = "missing-build-deps-offline"
BLOCKER_TOOLCHAIN = "variant-toolchain-unavailable"
BLOCKER_TESTSUITE = "test-suite-failed"
BLOCKER_LINK = "native-link-blocked"
#: Canonical honest-offline-source code (``INV-TEST-004`` family):
#: ``missing-hackage-tarball`` is the concrete tarball leg of
#: ``MISSING_OFFLINE_SOURCE``. Both validate; new receipts prefer the
#: canonical code while historic tarball receipts keep validating.
BLOCKER_MISSING_SOURCE = "MISSING_OFFLINE_SOURCE"
BLOCKED_STATUSES = ("BLOCKED",)
HONEST_STATUSES = ("BUILT+TESTED", "BLOCKED")

COMPILE_TIMEOUT = 900.0
RUN_TIMEOUT = 300.0

#: Per-app test-phase wall budgets. ``alex`` and ``happy`` ship
#: Makefile-driven upstream suites that compile ~100 generated
#: modules with a fresh GHC each (``tests/Makefile`` ``%.bin``
#: pattern); the default 900 s budget demonstrably expires
#: mid-suite on this host while the suite itself keeps passing.
#: The larger budget covers the suite, never a hang: expiry still
#: records ``test-suite-failed`` fail-closed.
TEST_TIMEOUTS = {
    "alex": 3600.0,
    "happy": 3600.0,
}

#: Per-app JVM entry points for the real ``ghc_jvm.py build`` attempt
#: (``--io`` contract: ``Main.main``). The backend compiles the
#: package's own shipped ``.hs`` units through the genuine
#: frontend -> validator -> compiler -> link pipeline; anything the
#: backend cannot yet express fails closed with the real refusal.
JVM_ENTRY = {"alex": "Main.main", "happy": "Main.main",
             "hscolour": "Main.main", "ShellCheck": "Main.main"}

#: Wall budget for one JVM-backend package build attempt. The native
#: suites take longer; the JVM attempt is a single driver invocation
#: over shipped sources, so a tighter bound applies. Expiry records a
#: fail-closed blocker, never a pass.
JVM_BUILD_TIMEOUT = 600.0

#: Parallelism for upstream Makefile-driven test suites (``alex`` /
#: ``happy``). ``MAKEFLAGS=-j4`` parallelizes ``alex``'s serial
#: ``make -k`` driver across its independent per-test ``%.bin``
#: targets; ``happy``'s own driver passes an explicit ``-j`` (serial
#: ``-j1`` under ``./Setup test``), which overrides this env for its
#: own make, so happy stays serial. Identical tests and verdicts
#: either way, only the schedule changes. 4 jobs follows the
#: repository resource norm (at most half logical cores, initially
#: capped at 4; see ``docs/operations/RESOURCE-BUDGETS.md``). Serial
#: suites exceed feasible wall budgets on loaded hosts (serial ``alex``
#: suite exceeded ``3600s`` at load ~80 in the 2026-11-29 --check run).
#: ``GHCRTS`` is deliberately ABSENT here: the upstream suite drivers
#: are non-threaded binaries, and ``GHCRTS=-N`` kills them at startup
#: (``the flag -N requires -threaded`` + RTS usage dump, observed as
#: a happy ``test-suite-failed`` with rc 1).
TEST_MAKE_JOBS = 4
TEST_SUITE_ENV = {"MAKEFLAGS": f"-j{TEST_MAKE_JOBS}"}

#: Patterns scrubbed from suite logs before digesting (see
#: ``_canonicalize_suite_output``): wall-clock dates and durations
#: vary run to run and carry no build-identity signal.
_DATE_RE = re.compile(
    r"\d{4}-\d{2}-\d{2}[T ]\d{2}:\d{2}(?::\d{2})?(?:\.\d+)?"
    r"(?:Z|[+-]\d{2}:?\d{2})?")
_DURATION_RE = re.compile(r"\b\d+\.\d+\s?(?:s|sec|secs|seconds|ms)\b")


def _canonicalize_suite_output(blob: bytes,
                               *scrub_paths: Path | str) -> bytes:
    """Map suite log bytes to a byte-reproducible canonical form.

    Note [Reproducible suite digests]: upstream ``./Setup test``
    output embeds ephemeral run state: absolute scratch/work paths
    (``mkdtemp`` suffixes differ every run), wall-clock dates,
    per-target durations, and ``make -j`` completion interleaving.
    None of it identifies the built artifact, but all of it perturbs
    a naive ``sha256(stdout)`` (observed ``daf4e248... !=
    668d27ca...`` across two identical ``alex`` builds). The digest
    input therefore replaces every known-ephemeral path with
    ``<EPHEMERAL>``, dates/durations with fixed tokens, and sorts
    lines so parallel-schedule interleaving cannot perturb it.
    Verdict content (pass/fail lines, counts, errors) is preserved
    verbatim, so a genuinely different suite outcome still digests
    differently. Raw logs stay in blocker details for diagnosis.
    """
    text = blob.decode("utf-8", "replace")
    for path in scrub_paths:
        token = str(path)
        if token:
            text = text.replace(token, "<EPHEMERAL>")
    text = _DATE_RE.sub("<DATE>", text)
    text = _DURATION_RE.sub("<DUR>", text)
    lines = text.splitlines()
    lines.sort()
    return ("\n".join(lines) + "\n").encode("utf-8")


def _suite_env_for_test(app: str, exe: Path | None, compiler: str,
                        comp_parent: Path, old_path: str) -> dict[str, str]:
    """Compose the environment for the upstream ``./Setup test`` run.

    Note [Suite tool PATH]: ``cabal test`` places the freshly built
    executable on ``PATH`` (via ``build-tools``/``build-tool-depends``)
    before invoking the suite driver, but the ``./Setup test``
    (``Distribution.Simple``) path used here does not. The upstream
    ``happy`` ``tests/Makefile`` has no fallback (``HAPPY ?= happy``),
    so its suite fails with ``make: happy: No such file or
    directory`` unless the just-built bindir is prepended (``alex``
    only survives via its ``../dist/build/alex/alex`` fallback).
    The composed ``PATH`` therefore leads with the newly built binary
    directory, then the compiler bindir (``ghc``/``ghc-pkg``
    discovery), then a GNU ``sed`` bindir when one is realized on the
    host (upstream suites use GNU-``sed`` spellings that macOS
    ``/usr/bin/sed`` refuses with ``invalid command code``; this is a
    toolchain-environment repair, never an edit to upstream tests),
    then the inherited ``PATH`` (Nix ``make`` and system tools).
    ``HAPPY``/``ALEX`` pin the exact binary the Makefiles must
    invoke, and ``HC`` pins the suite's GHC to the build compiler.
    ``TEST_SUITE_ENV`` (``MAKEFLAGS``, never ``GHCRTS``) is preserved
    verbatim.
    """
    parts = []
    if exe is not None:
        parts.append(str(exe.parent))
    parts.append(str(comp_parent))
    gnu_sed = find_gnu_sed()
    if gnu_sed is not None and str(gnu_sed) not in parts:
        parts.append(str(gnu_sed))
    parts.append(old_path)
    env = dict(TEST_SUITE_ENV)
    env["PATH"] = ":".join(parts)
    env["HC"] = compiler
    if exe is not None:
        if app == "happy":
            env["HAPPY"] = str(exe)
        elif app == "alex":
            env["ALEX"] = str(exe)
    return env


def _check_suite_tools(suite_path: str) -> list[str]:
    """Verify the suite driver prerequisites resolve on ``suite_path``.

    Returns a list of missing tool names (empty when clean). ``ghc``
    compiles every per-test target (``HC ?= ghc``) and ``make``
    (Nix-provided) drives the suite; either absent is a fail-closed
    test-phase finding, never a silent PATH fallback.
    """
    missing = []
    for tool in ("ghc", "make"):
        if shutil.which(tool, path=suite_path) is None:
            missing.append(tool)
    return missing


def find_gnu_sed() -> Path | None:
    """Locate a GNU ``sed`` bindir for upstream suite drivers.

    Upstream suites (observed: ``happy`` ``tests/Makefile``
    ``check.error001.y``) use GNU-``sed`` in-place/filter spellings
    that BSD ``sed`` (macOS ``/usr/bin/sed``) refuses with
    ``invalid command code``. ``gsed`` on ``PATH`` wins; otherwise the
    first realized ``/nix/store/*gnused*/bin/sed`` whose
    ``--version`` names GNU. ``None`` when no GNU sed exists (the
    caller proceeds without it; a suite that needs GNU spellings
    then fails closed with its real output, never a silent skip).
    """
    gsed = shutil.which("gsed")
    if gsed:
        return Path(gsed).parent
    for cand in sorted(glob.glob("/nix/store/*gnused*/bin/sed")):
        try:
            proc = subprocess.run(
                [cand, "--version"], capture_output=True, timeout=30)
        except (OSError, subprocess.TimeoutExpired):
            continue
        if proc.returncode == 0 and b"GNU" in (proc.stdout or b""):
            return Path(cand).parent
    return None


def ghc_pkg_for_compiler(compiler: str | Path) -> Path | None:
    """Resolve ``ghc-pkg`` beside ``compiler`` (general, no app names).

    ``./Setup configure`` (Cabal ``Distribution.Simple``) requires
    ``ghc-pkg``; the pinned oracle bindirs ship ``ghc`` only, while
    full GHC bindirs ship both. Returns ``<bindir>/ghc-pkg`` when it
    exists, else the first ``<bindir>/ghc-pkg-*`` versioned spelling,
    else ``None`` (the caller configures without ``--with-ghc-pkg``
    and records the absence in the receipt instead of guessing).
    """
    bindir = Path(compiler).parent
    plain = bindir / "ghc-pkg"
    if plain.exists():
        return plain
    versioned = sorted(bindir.glob("ghc-pkg-*"))
    return versioned[0] if versioned else None


def _is_store_exe(cand: Path) -> bool:
    """True when *cand* is an executable file under ``/nix/store``."""
    try:
        return (cand.is_file() and os.access(cand, os.X_OK)
                and str(cand.resolve()).startswith("/nix/store/"))
    except OSError:
        return False


def find_unlit() -> Path | None:
    """Locate a real store-pinned ``unlit`` literate preprocessor.

    Search order: ``unlit`` beside the pinned oracle ``ghc``, then
    a bounded scan of the store root above the oracle
    (``<root>/<sub>/bin/unlit`` over sorted immediate
    subdirectories -- the same general rule the frontend itself
    applies in ``frontend/app/Main.hs`` Note [Literate preprocessing
    finds unlit], without naming any layout), then ``unlit`` beside
    the Setup-capable full GHC. Only ``/nix/store`` executables
    qualify (``INV-FFI-004``: no silent host ``unlit``, mirroring
    ``run_flagship_tools_real.py``); ``None`` when nothing resolves
    (the caller then passes no ``-pgmL`` and GHC fails closed with
    its standard diagnostic, never a guessed preprocessor).
    """
    oracle = find_oracle()
    if oracle is not None:
        cand = oracle.parent / "unlit"
        if _is_store_exe(cand):
            return cand
        root = oracle.parent.parent
        try:
            subs = sorted(p for p in root.iterdir() if p.is_dir())
        except OSError:
            subs = []
        for sub in subs:
            cand = sub / "bin" / "unlit"
            if _is_store_exe(cand):
                return cand
    full = find_full_ghc()
    if full is not None:
        cand = full.parent / "unlit"
        if _is_store_exe(cand):
            return cand
    return None


def jvm_pgm_args(units: list[Path], unlit: Path | None) -> list[str]:
    """``-pgmL`` argv for one JVM-backend build (general, no app names).

    Literate units (``.lhs``) need the real literate preprocessor
    named explicitly: the pinned oracle's ``lib/settings`` points at
    ``$topdir/../bin/unlit``, which its split-output derivation does
    not ship. Returns ``["-pgmL", str(unlit)]`` exactly when the unit
    closure holds a literate source AND a real ``unlit`` resolved;
    otherwise ``[]`` (no literate units, or no discoverable
    ``unlit``: no ``-pgmL`` is passed and GHC fails closed with its
    standard diagnostic, never a guessed preprocessor).
    """
    if unlit is not None and any(u.suffix == ".lhs" for u in units):
        return ["-pgmL", str(unlit)]
    return []


def setup_configure_argv(compiler: str, prefix: Path) -> list[str]:
    """The general ``./Setup configure`` argv for one compiler.

    Always ``--user`` (the global package db may live in a read-only
    ``/nix/store``) with an explicit ``--with-compiler``; appends
    ``--with-ghc-pkg=...`` exactly when ``ghc_pkg_for_compiler``
    resolves one beside the compiler, so a Setup-capable toolchain
    is pinned explicitly while a ``ghc``-only bindir (e.g. the probe
    oracle) is reported by Cabal itself instead of inheriting a
    ``ghc-pkg`` from an unrelated toolchain on ``PATH``.
    """
    argv = ["./Setup", "configure", "--user", f"--prefix={prefix}",
            "--with-compiler=" + compiler, "--enable-tests"]
    ghc_pkg = ghc_pkg_for_compiler(compiler)
    if ghc_pkg is not None:
        argv.append("--with-ghc-pkg=" + str(ghc_pkg))
    return argv


# ---------------------------------------------------------------------------
# General `.cabal` build-info extraction (zero app-name special-casing)
# ---------------------------------------------------------------------------
#
# Note [Cabal build-info, not guessed flags]: the JVM backend compiles a
# package's own shipped units through the real ``ghc_jvm.py`` pipeline,
# so it needs the same per-component flags a native ``./Setup build``
# applies: ``default-language`` (as ``-X<Lang>``),
# ``default-extensions`` (as ``-X...``; ``other-extensions`` is never
# forwarded globally -- those live in per-file ``LANGUAGE`` pragmas,
# exactly like ``Distribution.Simple``),
# forwardable ``ghc-options`` tokens, ``cpp-options`` ``-D``/``-U``
# tokens, ``include-dirs`` (as ``-I...``), and the component unit
# closure (``hs-source-dirs`` + ``main-is`` + ``other-modules`` +
# ``exposed-modules``). Everything is parsed from the unpacked
# package's own ``.cabal`` file with the small indent-aware reader
# below; no package, module, or flag name is special-cased anywhere.
# Anything the reader cannot represent (a malformed extension name, an
# unresolvable unit, a non-``-D``/``-U`` cpp token) is reported in the
# ``refused``/``missing`` channels and fails closed with a structured
# blocker, never a guessed flag set. ``if``/``elif``/``else``
# conditionals are transparent: fields nested inside them still belong
# to their stanza (extension and option flags are additive, so the
# over-approximation is safe; per-component selection below keeps a
# test-suite's flags out of the executable build).

#: Extension identifiers the tool forwards as ``-X...``: plain GHC
#: extension names with an optional ``No`` prefix. Anything else
#: (empty, ``-X``-prefixed, dashed, spaced, or shell-metachar text)
#: is refused fail-closed and never reaches a compiler argv.
_EXTENSION_RE = re.compile(r"^(No)?[A-Za-z][A-Za-z0-9_']*$")

_FIELD_RE = re.compile(r"^([A-Za-z][A-Za-z0-9_-]*)\s*:(.*)$")
_COND_RE = re.compile(r"^(if|elif|else)\b")

#: ``ghc-options``/``cpp-options`` tokens forwarded verbatim (the
#: ``ghc_jvm.py build`` driver validates them again; anything else is
#: refused, never silently dropped). Single-token
#: ``-X``/``-f``/``-W``/``-d`` shapes, ``-O*`` (normalized by the
#: driver's opt extractor), ``-rtsopts``/``-rtsopts=`` (accepted by
#: the frontend step), and the joined/lone ``-D``/``-U``/``-I``/``-i``
#: shapes ride; value-taking flags (``-package``, ``-main-is``,
#: ``-outputdir``, ...) are refused here because they would consume
#: the following unit path as their value.
_FORWARDABLE_OPT_RE = re.compile(
    r"^(-X\S+|-f\S+|-W\S+|-d\S+|-O\S*|-rtsopts(=\S*)?|"
    r"-D\S*|-U\S*|-I\S*|-i\S*)$")

#: Base language names a ``default-language`` field may name (each
#: verified against the pinned oracle GHC: every one is accepted as
#: ``-X<Lang>`` there). The language selects the default flag set the
#: whole component compiles under (Haskell2010 still permits datatype
#: contexts that GHC2021 refuses as ``GHC-87429``), so omitting it
#: silently changes program meaning: an unknown or ``-X``-prefixed
#: spelling is refused fail-closed, never guessed.
_LANGUAGE_RE = re.compile(r"^(Haskell98|Haskell2010|GHC2021|GHC2024)$")


def _strip_cabal_comment(line: str) -> str:
    """Cut a ``--`` comment starting at line start or after whitespace.

    ``--`` elsewhere (URLs, ``-D`` values) survives, so only genuine
    comment markers are stripped.
    """
    for i in range(len(line) - 1):
        if line[i:i + 2] == "--" and (i == 0 or line[i - 1] in " \t"):
            return line[:i]
    return line


def parse_cabal_stanzas(text: str) -> tuple[
        dict[str, str], list[tuple[str, dict[str, str]]]]:
    """Split ``.cabal`` text into top-level fields and stanzas.

    Returns ``(top, [(header, fields)])`` with lower-cased field
    names. Stanza headers are the non-indented non-field lines
    (``executable alex``, ``library``, ...); indented ``field: value``
    lines at the stanza's first-field indent start a field while
    deeper/comma-first lines continue it. Comment-only lines are
    dropped; a stray indented line with no open field is ignored,
    never guessed into a field.
    """
    top: dict[str, str] = {}
    stanzas: list[tuple[str, dict[str, str]]] = []
    owner: dict[str, str] = top
    cur_field: str | None = None
    field_indent = 0
    for raw in text.splitlines():
        line = _strip_cabal_comment(raw).rstrip()
        if not line.strip():
            continue
        indent = len(line) - len(line.lstrip(" \t"))
        stripped = line.strip()
        if indent == 0:
            m = _FIELD_RE.match(stripped)
            if m:
                owner = top
                top[m.group(1).lower()] = m.group(2).strip()
                cur_field = None
            else:
                owner = {}
                stanzas.append((stripped, owner))
                cur_field = None
                field_indent = 0
            continue
        if _COND_RE.match(stripped):
            cur_field = None
            continue
        m = _FIELD_RE.match(stripped)
        if m and (cur_field is None or indent <= field_indent):
            owner[m.group(1).lower()] = m.group(2).strip()
            cur_field = m.group(1).lower()
            field_indent = indent
        elif cur_field is not None:
            owner[cur_field] += " " + stripped
        # else: stray indented text with no open field: ignored.
    return top, stanzas


# Note [B3 Python Tooling Perf]: the comma/whitespace splitter is compiled
# once (``split_cabal_list`` runs per stanza field per parsed file), so the
# cabal-field sweep is O(fields) regex scans with no per-call compile.
_LIST_SPLIT_RE = re.compile(r"[,\s]+")


def split_cabal_list(value: str) -> list[str]:
    """Split a comma/whitespace-separated ``.cabal`` field value."""
    return [t for t in _LIST_SPLIT_RE.split(value.strip()) if t]


def select_cabal_component(
        stanzas: list[tuple[str, dict[str, str]]],
        entry_module: str) -> tuple[str, dict[str, str]] | None:
    """The executable stanza whose ``main-is`` stem is ``entry_module``.

    General over every stanza (no package or stanza-name matching):
    the ``Main.main`` entry selects the stanza whose ``main-is`` file
    stem is ``Main``. ``None`` when no executable stanza matches, so
    the caller fails closed instead of compiling a random component.
    """
    for header, fields in stanzas:
        if not header.lower().startswith("executable"):
            continue
        main_is = fields.get("main-is", "").strip().split()
        if not main_is:
            continue
        if Path(main_is[0]).stem == entry_module:
            return header, fields
    return None


def cabal_component_flags(
        fields: dict[str, str]) -> tuple[list[str], list[str]]:
    """Map one stanza's extension/option fields to GHC flags.

    Returns ``(flags, refused)``: ``default-language`` becomes a
    single ``-X<Lang>`` (unknown spellings land in ``refused``),
    ``default-extensions`` and the deprecated ``extensions`` alias
    become ``-X...`` (malformed names land in ``refused``), and
    ``ghc-options`` tokens ride only when they match the forwardable
    shapes (``-X``/``-f``/``-W``/``-d``/``-O``/``-rtsopts``/joined
    ``-D``/``-U``/``-I``/``-i``); anything else is refused, never
    silently dropped.

    ``other-extensions`` is deliberately NOT forwarded: per the Cabal
    specification it names extensions some modules enable through
    their own per-file ``LANGUAGE`` pragmas (``Distribution.Simple``
    passes only ``default-extensions`` as global ``-X`` flags).
    Forwarding it globally miscompiles pragma-less modules: ``alex``
    lists ``OverloadedLists`` there while only ``CharSet``/``UTF8``
    opt in, so a global ``-XOverloadedLists`` rejects ``Main.hs``
    list literals with ``GHC-83865`` ambiguity errors that the real
    ``./Setup build`` never reports.
    """
    flags: list[str] = []
    refused: list[str] = []
    for lang in split_cabal_list(fields.get("default-language", "")):
        if _LANGUAGE_RE.match(lang):
            flags.append("-X" + lang)
        else:
            refused.append(lang)
    for key in ("default-extensions", "extensions"):
        for ext in split_cabal_list(fields.get(key, "")):
            if _EXTENSION_RE.match(ext):
                flags.append("-X" + ext)
            else:
                refused.append(ext)
    for tok in fields.get("ghc-options", "").strip().split():
        if _FORWARDABLE_OPT_RE.match(tok):
            flags.append(tok)
        else:
            refused.append(tok)
    for tok in fields.get("cpp-options", "").strip().split():
        if ((tok.startswith(("-D", "-U")) and len(tok) > 2)
                or tok in ("-D", "-U")):
            flags.append(tok)
        else:
            refused.append(tok)
    return flags, refused


def cabal_component_units(
        package_root: Path,
        fields: dict[str, str]) -> tuple[list[Path], list[str]]:
    """Resolve one stanza's unit closure to source files.

    ``main-is`` plus ``other-modules`` / ``exposed-modules`` resolve
    under ``hs-source-dirs`` (default ``.``) with ``.hs`` / ``.lhs`` /
    ``.hsig`` suffixes. Returns ``(units, missing)``: every
    unresolvable module name lands in ``missing`` for a fail-closed
    blocker, except an unresolvable ``Paths_<pkg>`` module, which the
    caller may synthesize via ``synthesize_paths_module`` when a
    compiled unit actually imports it.
    """
    dirs = [package_root / d
            for d in split_cabal_list(
                fields.get("hs-source-dirs", "") or ".")]
    units: list[Path] = []
    missing: list[str] = []
    main_is = fields.get("main-is", "").strip().split()
    if main_is:
        hit: Path | None = None
        for d in dirs:
            cand = d / main_is[0]
            if cand.is_file():
                hit = cand
                break
        root_cand = package_root / main_is[0]
        if hit is None and root_cand.is_file():
            hit = root_cand
        if hit is None:
            missing.append(main_is[0])
        else:
            units.append(hit)
    for key in ("other-modules", "exposed-modules"):
        for mod in split_cabal_list(fields.get(key, "")):
            rel = mod.replace(".", "/")
            hit = None
            for d in dirs:
                for suffix in (".hs", ".lhs", ".hsig"):
                    cand = d / (rel + suffix)
                    if cand.is_file():
                        hit = cand
                        break
                if hit is not None:
                    break
            if hit is None:
                missing.append(mod)
            else:
                units.append(hit)
    return units, missing


def paths_module_name(package_name: str) -> str:
    """The Cabal autogen module name (dashes become underscores)."""
    return "Paths_" + package_name.replace("-", "_")


def synthesize_paths_module(package_name: str, version: str) -> str:
    """A minimal Cabal-compatible ``Paths_<pkg>`` stub source.

    Cabal generates this module at configure time (``version``,
    directory getters); a JVM-backend build compiles shipped sources
    directly, so the stub stands in for it. Numeric version parts
    become ``versionBranch``, the rest ``versionTags``. Only
    synthesized when a compiled unit really imports the module (see
    ``units_importing``), and the synthesis is recorded in the
    receipt's build command detail, exactly like the default
    ``Setup.hs`` synthesis for setup-less tarballs.
    """
    branch: list[str] = []
    tags: list[str] = []
    for part in version.split("."):
        (branch if part.isdigit() else tags).append(part)
    branch_lit = ", ".join(branch) if branch else "0"
    tags_lit = ", ".join(f'"{t}"' for t in tags) if tags else ""
    mod = paths_module_name(package_name)
    getters = ("\n".join(
        f"{name} :: IO FilePath\n{name} = return \".\""
        for name in ("getBinDir", "getLibDir", "getDynLibDir",
                     "getDataDir", "getLibexecDir", "getSysconfDir")))
    return (f"module {mod} (version, getBinDir, getLibDir, "
            "getDynLibDir, getDataDir, getLibexecDir, getSysconfDir, "
            "getDataFileName) where\n"
            "import Data.Version (Version(..))\n"
            "version :: Version\n"
            f"version = Version {{ versionBranch = [{branch_lit}], "
            f"versionTags = [{tags_lit}] }}\n"
            f"{getters}\n"
            "getDataFileName :: FilePath -> IO FilePath\n"
            "getDataFileName name = return name\n")


# Note [B3 Python Tooling Perf]: the per-module import probe is compiled
# once per distinct module and cached (``units_importing`` runs per
# candidate autogen module over every unit file); the cache keeps the
# exact ``re.escape`` + ``re.M`` shape, so matches are byte-identical
# while the sweep drops from O(modules) compiles to one per module.
_UNITS_IMPORTING_RES: dict[str, re.Pattern] = {}


def units_importing(units: list[Path], module: str) -> list[Path]:
    """Units whose text has a real ``import <module>`` line.

    Literate (``.lhs``) bird-track lines (``> import ...``) count:
    the code a literate preprocessor feeds GHC is the de-birded
    text, so a ``Paths_<pkg>`` import behind ``> `` still needs the
    synthesized autogen stub. LaTeX-style ``\\begin{code}`` blocks
    need no special case (their imports are already plain lines).
    """
    try:
        pat = _UNITS_IMPORTING_RES[module]
    except KeyError:
        pat = re.compile(r"^\s*(?:>\s*)?import\s+(?:qualified\s+)?"
                         + re.escape(module) + r"\b", re.M)
        _UNITS_IMPORTING_RES[module] = pat
    found = []
    for unit in units:
        try:
            text = unit.read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        if pat.search(text):
            found.append(unit)
    return found

#: Canonical default ``Setup.hs`` body (what ``cabal`` itself
#: generates for a missing setup script). Synthesized only when the
#: pinned upstream tarball ships a ``.cabal`` file but no
#: ``Setup.hs`` (e.g. ``happy-lib``); its SHA-256 is recorded in the
#: install detail string.
DEFAULT_SETUP_HS = ("import Distribution.Simple\n"
                    "main = defaultMain\n")
DEFAULT_SETUP_SHA256 = hashlib.sha256(
    DEFAULT_SETUP_HS.encode("utf-8")).hexdigest()

_SHA_RE = re.compile(r"^[0-9a-f]{64}$")

_SECRET_ENV_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                          "PRIVATE", "KEY", "AUTH")

# Note [B3 Python Tooling Perf]: the per-variable seven-substring scan is
# one precompiled alternation probe. All literals are plain ``[A-Z]+``,
# so ``_SECRET_ENV_RE.search(k.upper())`` is true exactly when
# ``any(s in k.upper() ...)`` was; verdicts are byte-identical while the
# scrub drops from O(7) substring probes to one regex scan per variable.
_SECRET_ENV_RE = re.compile("|".join(_SECRET_ENV_SUBSTRINGS))

#: Prefixes that must never provision a flagship native library.
REFUSED_PREFIXES = ("/opt/homebrew", "/usr/local")

#: The one blessed crypto provenance schema for cardano-node.
CRYPTO_OVERLAY = "iohkNix.overlays.crypto"


def _sanitized_env() -> dict[str, str]:
    env = {k: v for k, v in os.environ.items()
           if not _SECRET_ENV_RE.search(k.upper())}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


#: Hadrian tokens refused in every child argv (Hadrian-free
#: Cabal/GHC invocation: ``cabal`` / ``ghc`` / ``./Setup`` only).
HADRIAN_TOKENS = ("hadrian",)

#: Canonical remote-builder alias for Hermetic Linux x86_64 runs.
LINUX_X86_64_BUILDER = "x86_64-linux-9"
LINUX_X86_64_SHORT = "linux-9"

#: Build-system identity recorded in every receipts document.
BUILD_SYSTEM = "hadrian-free (cabal/ghc + ./Setup; never Hadrian)"


def host_platform_tag() -> str:
    """``<arch>-<os>`` for this host (e.g. ``x86_64-linux``)."""
    return f"{platform.machine()}-{sys.platform}"


def is_linux_x86_64() -> bool:
    """True on Hermetic Linux x86_64 (``x86_64-linux-9`` family)."""
    return sys.platform.startswith("linux") and platform.machine() == "x86_64"


def assert_hadrian_free(argv: list[str] | tuple[str, ...]) -> None:
    """Refuse any child invocation routed through Hadrian.

    Raises ``ValueError`` when any argv token names ``hadrian``
    (case-insensitive basename match). All builds in this tool run
    through ``cabal`` / ``ghc`` / ``./Setup`` only.
    """
    for token in argv:
        if Path(str(token)).name.lower() in HADRIAN_TOKENS:
            raise ValueError(
                f"Hadrian invocation refused: {token!r} "
                "(Hadrian-free Cabal/GHC builds only)")


def _run_child(argv: list[str], *, cwd: Path, timeout: float,
               extra_env: dict[str, str] | None = None,
               stdin_bytes: bytes = b"") -> subprocess.CompletedProcess[bytes]:
    assert_hadrian_free(argv)
    env = _sanitized_env()
    if extra_env:
        env.update(extra_env)
    proc = subprocess.Popen(
        [str(a) for a in argv],
        stdin=subprocess.PIPE if stdin_bytes else None,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=str(cwd), env=env, start_new_session=True)
    try:
        out, err = proc.communicate(input=stdin_bytes or None,
                                    timeout=timeout)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        proc.wait()
        for stream in (proc.stdout, proc.stderr, proc.stdin):
            try:
                if stream is not None:
                    stream.close()
            except OSError:
                pass
        raise
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


def _sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def find_oracle() -> Path | None:
    for cand in M.ORACLE_CANDIDATES:
        if cand.exists():
            return cand
    found = shutil.which("ghc")
    if found:
        return Path(found)
    return None


def find_tarball_dirs() -> list[Path]:
    """All realized offline Hackage tarball stores (never ``.drv``)."""
    return sorted(
        Path(p) for p in glob.glob(
            "/nix/store/*-ghc-hackage-offline-tarballs")
        if not p.endswith(".drv") and Path(p).is_dir())


def find_tarball_dir() -> Path | None:
    dirs = find_tarball_dirs()
    return dirs[0] if dirs else None


#: Pinned Hackage derivations (``INV-FFI-004`` Nix flakes only): the
#: offline source of truth for which upstream tarballs are pinned,
#: consulted alongside the realized store dirs so a missing tarball
#: is reported with its pin status instead of silence.
PIN_MANIFEST = ROOT / "nix" / "hackage-tarballs.nix"


def nix_pin_present(name_version: str) -> bool:
    """Whether ``nix/hackage-tarballs.nix`` pins ``name-version``.

    Pure offline text scan of the committed manifest; ``False`` when
    the manifest is unreadable (reported by the caller, never
    invented).
    """
    try:
        text = PIN_MANIFEST.read_text(encoding="utf-8")
    except OSError:
        return False
    return f'"{name_version}" = fetchurl' in text


def resolve_app_source(app: str, version: str,
                       tarball_dirs: list[Path] | None = None) -> dict:
    """Resolve the offline source for one pinned app.

    Scans every realized store dir in order and reports
    ``{"kind": "tarball", "path": ...}`` on the first hit, else
    ``{"kind": "missing", ...}``. Both shapes carry the checked
    locations plus the ``nix/hackage-tarballs.nix`` pin status, so a
    ``BLOCKED`` receipt names exactly where the tool looked and
    whether the version is even pinned (``hscolour`` is pinned
    nowhere in the offline manifest and realized nowhere in the
    store: honestly unbuildable offline).
    """
    dirs = (list(tarball_dirs) if tarball_dirs is not None
            else find_tarball_dirs())
    checked = [str(d) for d in dirs]
    for cand_dir in dirs:
        cands = sorted(cand_dir.glob(f"{app}-{version}.tar.gz*"))
        if cands:
            return {"kind": "tarball", "path": str(cands[0]),
                    "checked": checked,
                    "nix_pin": nix_pin_present(f"{app}-{version}")}
    return {"kind": "missing", "path": "",
            "checked": checked,
            "nix_pin": nix_pin_present(f"{app}-{version}")}


def _all_tarball_dirs(first: Path | None) -> list[Path]:
    """The preferred store dir followed by every other realized one."""
    rest = [d for d in find_tarball_dirs() if d != first]
    return ([first] if first is not None else []) + rest


def store_ghc_candidates() -> list[str]:
    """Hermetic offline GHC bindir candidates (no hardcoded hashes).

    Nix ``/nix/store`` globs only (hash-agnostic, so Darwin and
    Hermetic Linux x86_64 stores resolve identically), then
    user-local ``~/.ghcup`` bindirs, then ``PATH``. No network, no
    hash pins: every candidate still needs ``ghc-pkg`` beside it
    plus a real ``--version`` probe at the call site.
    """
    cands = sorted(glob.glob("/nix/store/*-ghc-*/bin/ghc"))
    cands += sorted(glob.glob(
        os.path.expanduser("~/.ghcup/ghc/*/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        cands.append(which)
    return cands


def find_full_ghc() -> Path | None:
    """Locate a Setup-capable stock GHC 9.14 (ships ``ghc-pkg``).

    The pinned oracle bindir carries ``ghc`` only, so ``Setup
    configure`` (which requires ``ghc-pkg``) cannot run under it.
    Hermetic discovery across Darwin and Linux x86_64
    (``x86_64-linux-9``): realized ``/nix/store`` bindirs (never a
    hardcoded hash), then ``~/.ghcup``, then ``PATH``. It serves the
    ``stock`` variant while the oracle serves the probe matrix. Both
    identities are recorded verbatim in every receipt.
    """
    for cand in store_ghc_candidates():
        if "oracle" in cand:
            continue
        if Path(cand).parent.joinpath("ghc-pkg").exists():
            return Path(cand)
    return None


#: Process-lifetime toolchain caches: the store scans plus
#: ``--version`` probes cost seconds each, and the realized host
#: toolchains cannot change under a single harness run.
_STABLE_GHC_CACHE: list[Path | None] | None = None
_GHC_NG_CACHE: list[Path | None] | None = None


def find_stable_ghc() -> Path | None:
    """Locate a Setup-capable Stable-Haskell-family GHC 9.14.

    The ``stock-stable-ghc`` variant is the ``stable-haskell/ghc``
    ``stable-ghc-9.14`` branch built as a native compiler; it must
    ship ``ghc-pkg`` (``./Setup configure`` requires it) and report
    the Stable Haskell Edition identity. Candidates cover realized
    nix store bindirs first (immutable), then user-local ``ghcup``
    bindirs, then ``PATH``; each needs ``ghc-pkg`` beside it and a
    real ``ghc --version`` naming ``9.14`` plus ``Stable Haskell
    Edition`` (a path name alone never qualifies a toolchain).
    ``None`` when no candidate qualifies. The result is cached for
    the process lifetime (see ``_STABLE_GHC_CACHE``).
    """
    global _STABLE_GHC_CACHE
    if _STABLE_GHC_CACHE is not None:
        return _STABLE_GHC_CACHE[0]
    cands = sorted(glob.glob("/nix/store/*-ghc-*/bin/ghc"))
    cands += sorted(glob.glob(
        os.path.expanduser("~/.ghcup/ghc/*/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        cands.append(which)
    seen: set[str] = set()
    for cand in cands:
        if cand in seen:
            continue
        seen.add(cand)
        comp = Path(cand)
        if not comp.is_file():
            continue
        if ghc_pkg_for_compiler(comp) is None:
            continue
        try:
            proc = _run_child([cand, "--version"], cwd=Path("/tmp"),
                              timeout=30.0)
        except Exception:  # noqa: BLE001 - keep probing
            continue
        if proc.returncode != 0:
            continue
        text = (proc.stdout + proc.stderr).decode("utf-8", "replace")
        if "9.14" in text and "Stable Haskell Edition" in text:
            _STABLE_GHC_CACHE = [comp]
            return comp
    _STABLE_GHC_CACHE = [None]
    return None


def find_ghc_ng() -> Path | None:
    """Locate a realized ``ghc-ng`` NCG toolchain (general probe).

    Candidates are realized nix store ``*ghc-ng*`` bindirs plus a
    ``ghc-ng`` on ``PATH``; each needs ``ghc-pkg`` beside it and a
    successful ``--version`` run (the exact version string is
    recorded verbatim in the receipt, never asserted here).
    ``None`` on this host: no ``ghc-ng`` toolchain is realized, so
    the variant records an honest ``variant-toolchain-unavailable``
    blocker instead of borrowing another variant's compiler. The
    result is cached for the process lifetime (see ``_GHC_NG_CACHE``).
    """
    global _GHC_NG_CACHE
    if _GHC_NG_CACHE is not None:
        return _GHC_NG_CACHE[0]
    cands = sorted(glob.glob("/nix/store/*ghc-ng*/bin/ghc"))
    which = shutil.which("ghc-ng")
    if which:
        cands.append(which)
    seen: set[str] = set()
    for cand in cands:
        if cand in seen:
            continue
        seen.add(cand)
        comp = Path(cand)
        if not comp.is_file():
            continue
        if ghc_pkg_for_compiler(comp) is None:
            continue
        try:
            proc = _run_child([cand, "--version"], cwd=Path("/tmp"),
                              timeout=30.0)
        except Exception:  # noqa: BLE001 - keep probing
            continue
        if proc.returncode == 0:
            _GHC_NG_CACHE = [comp]
            return comp
    _GHC_NG_CACHE = [None]
    return None


def compiler_for_variant(variant: str) -> tuple[Path | None, str]:
    """Return ``(compiler, note)`` for a native variant.

    ``stock`` uses the Setup-capable stock GHC; ``stock-stable-ghc``
    uses a Setup-capable Stable-Haskell-family GHC when one is
    realized on the host; ``ghc-ng-ncg`` uses a realized ``ghc-ng``
    toolchain when one exists. A variant with no Setup-capable
    toolchain returns ``None`` (the caller records an honest
    ``variant-toolchain-unavailable`` blocker) -- never the pinned
    oracle borrowed under another variant's name.
    """
    if variant == "stock":
        full = find_full_ghc()
        if full is not None:
            return full, "stock GHC 9.14.1 with ghc-pkg (Setup-capable)"
        return None, "no Setup-capable stock GHC on this host"
    if variant == "stock-stable-ghc":
        stable = find_stable_ghc()
        if stable is not None:
            return (stable, "Stable Haskell GHC 9.14 with ghc-pkg "
                    "(Setup-capable)")
        return None, ("no Setup-capable Stable-Haskell GHC on this host "
                      "(realized nix bindirs, ~/.ghcup bindirs, and PATH "
                      "probed; ghc-pkg beside the compiler required)")
    if variant == "ghc-ng-ncg":
        ng = find_ghc_ng()
        if ng is not None:
            return ng, "ghc-ng NCG toolchain with ghc-pkg (Setup-capable)"
        return None, ("no realized ghc-ng NCG toolchain on this host "
                      "(nix store *ghc-ng* bindirs and PATH probed)")
    oracle = find_oracle()
    if oracle is None:
        return None, "no pinned oracle GHC on this host"
    return oracle, "pinned oracle GHC (ghc binary only; no ghc-pkg)"


def find_store_cabal() -> Path | None:
    """Resolve the pinned ``cabal-install`` binary (Nix store only).

    Lane 107 (``INV-FFI-004``): only a realized
    ``/nix/store/*-cabal-install-*/bin/cabal`` is accepted. A ``PATH``
    ``cabal`` is never used: it is unpinned and could silently
    substitute an unverified toolchain. Returns ``None`` (honest
    ``BLOCKED`` at call sites) when no store binary exists.
    """
    cands = sorted(
        p for p in glob.glob("/nix/store/*-cabal-install-*/bin/cabal")
        if Path(p).exists())
    if cands:
        return Path(cands[0])
    return None


# ---------------------------------------------------------------------------
# INV-FFI-004 provenance checks (pure, offline)
# ---------------------------------------------------------------------------

def stock_nixpkgs_libsodium_paths() -> list[str]:
    """Realized stock-nixpkgs ``libsodium`` store paths (never cardano).

    Hermetic ``/nix/store`` glob (hash-agnostic: Darwin and Linux
    x86_64 identical). ``libsodium-vrf`` (the iohk-nix VRF fork) is
    excluded: only the stock ``nixpkgs`` spelling counts. Presence
    here is a refusal signal for ``cardano-node``, never a substitute
    crypto provider (``INV-TEST-004`` honest-``BLOCKED``, never a toy
    probe pass).
    """
    return sorted(
        p for p in glob.glob("/nix/store/*-libsodium-[0-9]*")
        if "vrf" not in p and not p.endswith(".drv"))


def cardano_crypto_provenance_ok(crypto_report: dict) -> tuple[bool, str]:
    """``True`` only when the iohk-nix crypto triple backs cardano.

    Fails closed when any of ``blst`` / ``secp256k1`` /
    ``libsodium-vrf`` has no realized store path, when the overlay
    schema is not ``iohkNix.overlays.crypto``, or when the
    stock-nixpkgs-libsodium refusal flag is absent. Stock nixpkgs
    ``libsodium`` is NEVER an acceptable cardano provider, even when
    realized on disk.
    """
    realized = (crypto_report or {}).get("realized_store_paths", {})
    missing = [lib for lib in ("libsodium-vrf", "secp256k1", "blst")
               if not realized.get(lib)]
    if missing:
        return False, ("cardano crypto missing iohk-nix store paths: "
                       + ", ".join(missing)
                       + " (never stock nixpkgs libsodium)")
    if CRYPTO_OVERLAY not in str((crypto_report or {}).get("overlay", "")):
        return False, (f"cardano crypto overlay is not {CRYPTO_OVERLAY} "
                       "(stock nixpkgs libsodium refused)")
    if not (crypto_report or {}).get(
            "refuses_stock_nixpkgs_libsodium_for_cardano"):
        return False, "stock-nixpkgs-libsodium refusal flag absent"
    return True, ("cardano crypto via iohkNix.overlays.crypto "
                  "(blst/secp256k1/libsodium-vrf; "
                  "stock nixpkgs libsodium refused)")

def check_ffi_provenance() -> tuple[dict, list[str]]:
    """Verify native-lib provenance pins; fail closed on violation.

    Returns ``(report, problems)``. ``report`` records the cardano
    crypto provenance (must name ``iohkNix.overlays.crypto``), the
    stock-nixpkgs-libsodium refusal, the Homebrew-prefix refusal, and
    the realized ``/nix/store`` crypto paths backing the claim.
    """
    problems: list[str] = []
    realized: dict[str, list[str]] = {}
    for lib in ("libsodium-vrf", "secp256k1", "blst"):
        paths = sorted(
            p for p in glob.glob(f"/nix/store/*{lib}*")
            if not p.endswith(".drv"))
        realized[lib] = paths
        if not paths:
            problems.append(f"no realized /nix/store path for {lib}")
    stock_sodium = stock_nixpkgs_libsodium_paths()
    for prefix in REFUSED_PREFIXES:
        if Path(prefix).exists():
            # Presence alone is not use; linkage is checked per build
            # via ``ghc --info`` RTS ld flags below. Record honestly.
            pass
    manifest_path = ROOT / "nix" / "flagship-native-deps.nix"
    manifest_text = (manifest_path.read_text(encoding="utf-8")
                     if manifest_path.exists() else "")
    if CRYPTO_OVERLAY not in manifest_text:
        problems.append(
            f"nix/flagship-native-deps.nix lacks {CRYPTO_OVERLAY}")
    if "NEVER stock nixpkgs libsodium" not in manifest_text:
        problems.append("manifest lacks stock-nixpkgs-libsodium refusal")
    for prefix in REFUSED_PREFIXES:
        if prefix in manifest_text and "refused" not in manifest_text:
            problems.append(f"manifest references refused {prefix}")
    report = {
        "overlay": CRYPTO_OVERLAY,
        "iohk_nix_source": "input-output-hk/iohk-nix",
        "refuses_stock_nixpkgs_libsodium_for_cardano": True,
        "refused_prefixes": list(REFUSED_PREFIXES),
        "realized_store_paths": realized,
        "stock_nixpkgs_libsodium_present_but_unused": stock_sodium,
    }
    return report, problems


def check_link_flags_clean(ghc: Path, scratch: Path) -> list[str]:
    """Refuse Homebrew / /usr/local linkage in the real toolchain."""
    problems: list[str] = []
    try:
        info = _run_child([str(ghc), "--info"], cwd=scratch,
                          timeout=RUN_TIMEOUT)
        text = (info.stdout + info.stderr).decode("utf-8", "replace")
    except Exception as exc:  # noqa: BLE001 - record, don't crash
        return [f"ghc --info failed: {exc}"]
    for prefix in REFUSED_PREFIXES:
        if prefix in text:
            problems.append(f"toolchain info references refused {prefix}")
    for var in ("LD_LIBRARY_PATH", "LIBRARY_PATH", "DYLD_LIBRARY_PATH",
                "C_INCLUDE_PATH"):
        for prefix in REFUSED_PREFIXES:
            if prefix in os.environ.get(var, ""):
                problems.append(f"${var} references refused {prefix}")
    return problems


# ---------------------------------------------------------------------------
# Tier-1 real full-upstream builds (alex / happy / hscolour / ShellCheck)
# ---------------------------------------------------------------------------

#: Minimal fixed lexer grammar used as a byte-exact functional check
#: of a genuinely built ``alex`` binary (POSIX-ly small on purpose).
ALEX_SAMPLE = """{
module Main (main) where
}
%wrapper "basic"
$alpha = [a-zA-Z]
tokens :-
  $alpha+ { \\s -> s }
{
main :: IO ()
main = interact id
}
"""

#: Minimal fixed grammar used as a byte-exact functional check of a
#: genuinely built ``happy`` binary.
HAPPY_SAMPLE = """{
module Main where
}
%tokentype { Char }
%token '+' { '+' } 'x' { 'x' }
%%
E : E '+' T { $1 + $3 } | T { $1 } ;
T : 'x' { 1 } ;
{
happyError :: [Char] -> a
happyError _ = error "parse error"
main :: IO ()
main = print "happy-sample-ok"
}
"""


def _build_result(app: str, variant: str, status: str, *,
                  tarball: str = "", tarball_sha256: str = "",
                  build_cmd: list[str] | None = None,
                  build_rc: int | None = None,
                  test_cmd: list[str] | None = None,
                  test_rc: int | None = None,
                  test_passed: int = 0, test_failed: int = 0,
                  output_sha256: str = "",
                  compiler: str = "", compiler_version: str = "",
                  blocker: dict | None = None) -> dict:
    return {
        "phase": "full-upstream-build",
        "app": app,
        "variant": variant,
        "status": status,
        "tarball": tarball,
        "tarball_sha256": tarball_sha256,
        "compiler": compiler,
        "compiler_version": compiler_version,
        "build_command": build_cmd or [],
        "build_exit": build_rc,
        "test_command": test_cmd or [],
        "test_exit": test_rc,
        "test_passed": test_passed,
        "test_failed": test_failed,
        "output_sha256": output_sha256,
        "blocker": blocker,
    }


def _blocker(app: str, variant: str, code: str, detail: str,
             **kw: str) -> dict:
    return _build_result(app, variant, "BLOCKED",
                         blocker={"code": code, "detail": detail}, **kw)


def _install_dep(name: str, tarball_dir: Path, compiler: str,
                 scratch: Path) -> tuple[bool, str]:
    """Build + user-db-install one offline dependency (e.g. happy-lib).

    Uses the pinned upstream tarball and the real compiler only; the
    user package db lives under scratch ``HOME`` so the host profile
    is never touched. Returns ``(ok, detail)``.

    The install ``--prefix`` lives directly under ``scratch`` (NOT
    inside the temporary unpack dir): the user-db registration points
    at those files, so deleting them with the unpack dir leaves
    ``ghc-pkg check`` reporting missing files and breaks downstream
    builds (observed with happy-lib sublibraries). The prefix
    persists for the caller's scratch lifetime; only the unpack dir
    is removed here.
    """
    cands = sorted(tarball_dir.glob(f"{name}.tar.gz*"))
    if not cands:
        for other in find_tarball_dirs():
            if other != tarball_dir:
                cands = sorted(other.glob(f"{name}.tar.gz*"))
                if cands:
                    break
    if not cands:
        return False, f"{name} tarball absent from offline store"
    digest = _sha256_file(cands[0])
    prefix = scratch / f"dep-prefix-{name}"
    shutil.rmtree(prefix, ignore_errors=True)
    work = Path(tempfile.mkdtemp(prefix=f"dep-{name}-", dir=str(scratch)))
    try:
        with tarfile.open(str(cands[0]), "r:gz") as tf:
            tf.extractall(str(work))
        top = sorted(p for p in work.iterdir() if p.is_dir())
        if not top:
            return False, f"{name}: tarball unpacked to no directory"
        src = top[0]
        setup_note = "shipped Setup.hs"
        if not (src / "Setup.hs").exists():
            cabal_files = sorted(src.glob("*.cabal"))
            if not cabal_files:
                return False, (f"{name}: no Setup.hs and no .cabal file; "
                               "refusing to invent a build")
            (src / "Setup.hs").write_text(DEFAULT_SETUP_HS,
                                           encoding="utf-8")
            setup_note = (f"synthesized default Setup.hs "
                          f"(sha256:{DEFAULT_SETUP_SHA256[:16]}) "
                          f"for {cabal_files[0].name}")
        for step, cmd in (
                ("setup-make", [compiler, "--make", "Setup.hs",
                                "-o", "Setup"]),
                # ``--user`` is mandatory: the global package db lives
                # in the read-only ``/nix/store``. ``HOME`` is already
                # contained by the caller, so the user db stays inside
                # scratch and the host profile is never touched.
                # ``--with-ghc-pkg`` is pinned explicitly by
                # ``setup_configure_argv`` whenever one sits beside
                # the compiler (general, never inherited from PATH).
                ("configure", setup_configure_argv(compiler, prefix)),
                ("build", ["./Setup", "build"]),
                ("install", ["./Setup", "install"])):
            try:
                proc = _run_child(cmd, cwd=src,
                                  timeout=COMPILE_TIMEOUT)
            except subprocess.TimeoutExpired:
                return False, f"{name}: {step} timed out"
            if proc.returncode != 0:
                err = proc.stderr.decode("utf-8",
                                         "replace")[-1500:]
                return False, f"{name}: {step} failed: {err}"
        return True, f"{name} installed ({digest[:16]}; {setup_note})"
    finally:
        shutil.rmtree(work, ignore_errors=True)


def real_build_tier1(app: str, variant: str, ghc: Path,
                     tarball_dir: Path, scratch: Path) -> dict:
    """Genuinely unpack, configure, build and test one tier-1 app.

    Never a probe substitution: the pinned upstream tarball is
    unpacked, compiled with the real GHC, and its own test-suite (or a
    byte-exact functional check of the built executable) is executed.
    Missing sources or toolchains yield structured blockers.
    """
    version = PINNED[app]
    if variant in JVM_VARIANTS:
        # JVM tier-1 builds run the real backend pipeline, never the
        # native Setup flow and never a probe substitution.
        if variant == "temurin-jar":
            src = resolve_app_source(
                app, version,
                tarball_dirs=(_all_tarball_dirs(tarball_dir)
                              if tarball_dir is not None else None))
            jvm = jvm_toolchain_status(scratch)
            if src["kind"] != "tarball":
                return _blocker(
                    app, variant, BLOCKER_TARBALL,
                    f"{app}-{version}.tar.gz absent from offline store "
                    f"(checked: {', '.join(src['checked']) or 'none'}; "
                    f"nix pin: {'present' if src['nix_pin'] else 'absent'}); "
                    "network fetch refused (offline). "
                    f"JVM toolchain: {jvm['detail']}",
                    compiler=jvm["operation"] or "ghc_jvm.py (absent)",
                    compiler_version=(jvm["java_version"]
                                      or jvm["detail"]))
            if not jvm["ok"]:
                return _blocker(app, variant, BLOCKER_TOOLCHAIN,
                                jvm["detail"],
                                tarball=Path(src["path"]).name,
                                compiler=(jvm["operation"]
                                          or "ghc_jvm.py (absent)"),
                                compiler_version=(jvm["java_version"]
                                                  or jvm["detail"]))
            return real_build_tier1_jvm(app, version, variant,
                                        Path(src["path"]), scratch, jvm)
        return _blocker(app, variant, BLOCKER_TOOLCHAIN,
                        "no GraalVM toolchain on this host "
                        "(graal-jar needs a GraalVM java; only "
                        "Temurin/PATH java is probed)",
                        compiler=str(ghc))
    comp, comp_note = compiler_for_variant(variant)
    if comp is None:
        return _blocker(app, variant, BLOCKER_TOOLCHAIN, comp_note)
    compiler = str(comp)
    # Compiler bindir on PATH (ghc-pkg discovery) and a contained
    # HOME (user package db) for every child below; restored in the
    # ``finally`` so in-process callers (tests) never observe it.
    old_path, old_home = (os.environ.get("PATH", ""),
                          os.environ.get("HOME", ""))
    contained_home = scratch / f"home-{app}-{variant}"
    contained_home.mkdir(parents=True, exist_ok=True)
    os.environ["PATH"] = str(comp.parent) + ":" + old_path
    os.environ["HOME"] = str(contained_home)
    try:
        ver = _run_child([compiler, "--version"], cwd=scratch,
                         timeout=RUN_TIMEOUT)
        compiler_version = ver.stdout.decode().strip()
    except Exception as exc:  # noqa: BLE001
        os.environ["PATH"], os.environ["HOME"] = old_path, old_home
        return _blocker(app, variant, BLOCKER_TOOLCHAIN,
                        f"compiler --version failed: {exc}")
    src = resolve_app_source(app, version,
                               tarball_dirs=_all_tarball_dirs(
                                   tarball_dir))
    if src["kind"] != "tarball":
        os.environ["PATH"], os.environ["HOME"] = old_path, old_home
        return _blocker(
            app, variant, BLOCKER_TARBALL,
            f"{app}-{version}.tar.gz absent from offline store "
            f"(checked: {', '.join(src['checked']) or 'none'}; "
            f"nix pin: {'present' if src['nix_pin'] else 'absent'}); "
            "network fetch refused (offline)",
            compiler=compiler,
            compiler_version=compiler_version)
    tarball = Path(src["path"])
    digest = _sha256_file(tarball)
    work = Path(tempfile.mkdtemp(prefix=f"realbuild-{app}-",
                                 dir=str(scratch)))
    try:
        with tarfile.open(str(tarball), "r:gz") as tf:
            tf.extractall(str(work))
        top = sorted(p for p in work.iterdir() if p.is_dir())
        if not top:
            return _blocker(app, variant, BLOCKER_DEPS,
                            "tarball unpacked to no directory",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version)
        src = top[0]
        if app == "happy":
            ok, detail = _install_dep("happy-lib-2.1.7", tarball_dir,
                                      compiler, scratch)
            if not ok:
                return _blocker(app, variant, BLOCKER_DEPS, detail,
                                tarball=tarball.name,
                                tarball_sha256=digest,
                                compiler=compiler,
                                compiler_version=compiler_version)
        setup = src / "Setup.hs"
        if not setup.exists():
            return _blocker(app, variant, BLOCKER_DEPS,
                            "upstream tarball has no Setup.hs",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version)
        try:
            setup_bin = _run_child(
                [compiler, "--make", "Setup.hs", "-o", "Setup"],
                cwd=src, timeout=COMPILE_TIMEOUT)
        except subprocess.TimeoutExpired:
            return _blocker(app, variant, BLOCKER_DEPS,
                            "Setup.hs compile timed out",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version)
        if setup_bin.returncode != 0:
            return _blocker(
                app, variant, BLOCKER_DEPS,
                "Setup.hs failed to compile against global db: "
                + setup_bin.stderr.decode("utf-8", "replace")[-2000:],
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version,
                build_cmd=[compiler, "--make", "Setup.hs"],
                build_rc=setup_bin.returncode)
        prefix = work / "install"
        # ``--user`` is mandatory: the global package db lives in the
        # read-only ``/nix/store`` and tier-1 deps are installed into
        # the contained ``HOME`` user db by ``_install_dep`` above.
        # ``setup_configure_argv`` pins ``--with-ghc-pkg`` explicitly
        # whenever one sits beside the compiler (general: the probe
        # oracle bindirs ship ``ghc`` only, full GHC bindirs ship
        # both; a ``ghc``-only bindir is never silently paired with an
        # unrelated ``ghc-pkg`` from ``PATH``).
        conf_argv = setup_configure_argv(compiler, prefix)
        try:
            conf = _run_child(conf_argv, cwd=src, timeout=RUN_TIMEOUT)
        except subprocess.TimeoutExpired:
            return _blocker(app, variant, BLOCKER_DEPS,
                            "Setup configure timed out",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version)
        if conf.returncode != 0:
            ghc_pkg = ghc_pkg_for_compiler(compiler)
            pkg_note = (f" (--with-ghc-pkg={ghc_pkg} pinned)"
                        if ghc_pkg is not None else
                        " (no ghc-pkg beside this compiler, so no "
                        "--with-ghc-pkg was passed; the compiler bindir "
                        "was already first on PATH)")
            return _blocker(
                app, variant, BLOCKER_DEPS,
                "Setup configure refused offline (missing build-deps)"
                f"{pkg_note}: "
                + conf.stderr.decode("utf-8", "replace")[-2000:],
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version,
                build_cmd=["./Setup", "configure"],
                build_rc=conf.returncode)
        try:
            build = _run_child(["./Setup", "build"], cwd=src,
                               timeout=COMPILE_TIMEOUT)
        except subprocess.TimeoutExpired:
            return _blocker(app, variant, BLOCKER_DEPS,
                            "Setup build timed out",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version)
        if build.returncode != 0:
            return _blocker(
                app, variant, BLOCKER_DEPS,
                "Setup build failed: "
                + build.stderr.decode("utf-8", "replace")[-2000:],
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version,
                build_cmd=["./Setup", "build"],
                build_rc=build.returncode)
        # Upstream test-suite first; byte-exact functional check of
        # the built executable as the portable fallback.
        exe = None
        for cand in sorted((src / "dist" / "build").rglob(app)):
            if cand.is_file() and os.access(cand, os.X_OK):
                exe = cand
                break
        test_cmd: list[str] = []
        test_rc: int | None = None
        passed, failed = 0, 0
        out_digest = ""
        details = ""
        # Upstream suite drivers resolve their tool, compiler, and
        # ``make`` from the environment (see Note [Suite tool PATH]):
        # lead PATH with the just-built bindir so ``HAPPY ?= happy``
        # (no Makefile fallback) resolves, and fail closed when the
        # suite prerequisites do not resolve cleanly.
        suite_env = _suite_env_for_test(app, exe, compiler,
                                        comp.parent, old_path)
        missing_tools = _check_suite_tools(suite_env["PATH"])
        if missing_tools:
            return _blocker(
                app, variant, BLOCKER_TESTSUITE,
                "suite tool prerequisites missing from PATH: "
                + ", ".join(missing_tools),
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version,
                build_cmd=["./Setup", "build"], build_rc=0,
                test_cmd=["./Setup", "test"], test_rc=None)
        try:
            # Suite-phase only: upstream-sanctioned make parallelism
            # (see TEST_MAKE_JOBS); identical tests and verdicts.
            tst = _run_child(["./Setup", "test"], cwd=src,
                             timeout=TEST_TIMEOUTS.get(app,
                                                       COMPILE_TIMEOUT),
                             extra_env=suite_env)
            test_cmd = ["./Setup", "test"]
            test_rc = tst.returncode
            combined = (tst.stdout + tst.stderr).decode("utf-8", "replace")
            if tst.returncode != 0:
                # A failing upstream suite is a real finding: block
                # loudly instead of masking it with a weaker check.
                return _blocker(
                    app, variant, BLOCKER_TESTSUITE,
                    "upstream test-suite failed (rc "
                    f"{tst.returncode}): "
                    + combined[-2000:],
                    tarball=tarball.name, tarball_sha256=digest,
                    compiler=compiler,
                    compiler_version=compiler_version,
                    build_cmd=["./Setup", "build"], build_rc=0,
                    test_cmd=["./Setup", "test"],
                    test_rc=tst.returncode)
            if "No test suites" not in combined:
                passed, failed = 1, 0
                # Digest the canonical form (see Note [Reproducible
                # suite digests]), never raw stdout: scratch paths,
                # dates, durations, and ``-j`` interleaving vary.
                out_digest = hashlib.sha256(
                    _canonicalize_suite_output(
                        tst.stdout, work, scratch,
                        contained_home)).hexdigest()
                details = combined[-500:]
            elif exe is not None and app in ("alex", "happy"):
                sample = ALEX_SAMPLE if app == "alex" else HAPPY_SAMPLE
                ext = ".x" if app == "alex" else ".y"
                (work / f"sample{ext}").write_text(sample)
                gen = _run_child([str(exe), f"sample{ext}"],
                                 cwd=work, timeout=RUN_TIMEOUT)
                if gen.returncode == 0:
                    artifacts = sorted(work.glob("Main.hs"))
                    blob = b"".join(p.read_bytes() for p in artifacts)
                    blob += gen.stdout
                    out_digest = hashlib.sha256(
                        _canonicalize_suite_output(
                            blob, work, scratch,
                            contained_home)).hexdigest()
                    passed, failed = 1, 0
                    test_cmd = [str(exe), f"sample{ext}"]
                    test_rc = gen.returncode
                else:
                    failed = 1
                    return _blocker(
                        app, variant, BLOCKER_TESTSUITE,
                        "built executable failed functional check: "
                        + gen.stderr.decode("utf-8", "replace")[-1000:],
                        tarball=tarball.name, tarball_sha256=digest,
                        compiler=compiler,
                        compiler_version=compiler_version,
                        build_cmd=["./Setup", "build"], build_rc=0,
                        test_cmd=test_cmd or ["./Setup", "test"],
                        test_rc=test_rc)
            elif exe is not None:
                ver = _run_child([str(exe), "--version"], cwd=work,
                                 timeout=RUN_TIMEOUT)
                if ver.returncode == 0 and ver.stdout:
                    out_digest = hashlib.sha256(ver.stdout).hexdigest()
                    passed, failed = 1, 0
                    test_cmd = [str(exe), "--version"]
                    test_rc = ver.returncode
                else:
                    failed = 1
                    return _blocker(
                        app, variant, BLOCKER_TESTSUITE,
                        "built executable --version failed",
                        tarball=tarball.name, tarball_sha256=digest,
                        compiler=compiler,
                        compiler_version=compiler_version,
                        build_cmd=["./Setup", "build"], build_rc=0,
                        test_cmd=[str(exe), "--version"],
                        test_rc=ver.returncode)
            else:
                return _blocker(
                    app, variant, BLOCKER_TESTSUITE,
                    "no test suite and no built executable found",
                    tarball=tarball.name, tarball_sha256=digest,
                    compiler=compiler,
                    compiler_version=compiler_version,
                    build_cmd=["./Setup", "build"], build_rc=0,
                    test_cmd=["./Setup", "test"], test_rc=test_rc)
        except subprocess.TimeoutExpired:
            return _blocker(app, variant, BLOCKER_TESTSUITE,
                            "test phase timed out after "
                            f"{TEST_TIMEOUTS.get(app, COMPILE_TIMEOUT):.0f}s",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version,
                            build_cmd=["./Setup", "build"], build_rc=0)
        if failed:
            return _blocker(app, variant, BLOCKER_TESTSUITE,
                            f"test phase failed: {details[-500:]}",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version,
                            build_cmd=["./Setup", "build"], build_rc=0,
                            test_cmd=test_cmd, test_rc=test_rc)
        # Byte-exact determinism gate: the built executable must
        # print identical bytes across two consecutive runs.
        if exe is not None and passed:
            abouts = []
            for _ in range(2):
                probe = _run_child([str(exe), "--version"], cwd=work,
                                   timeout=RUN_TIMEOUT)
                if probe.returncode != 0 or not probe.stdout:
                    break
                abouts.append(probe.stdout)
            if len(abouts) == 2 and abouts[0] == abouts[1]:
                out_digest = hashlib.sha256(
                    out_digest.encode() + abouts[0]).hexdigest()
            elif len(abouts) == 2:
                return _blocker(
                    app, variant, BLOCKER_TESTSUITE,
                    "built executable output not byte-stable across runs",
                    tarball=tarball.name, tarball_sha256=digest,
                    compiler=compiler,
                    compiler_version=compiler_version,
                    build_cmd=["./Setup", "build"], build_rc=0,
                    test_cmd=test_cmd, test_rc=test_rc)
        return _build_result(
            app, variant, "BUILT+TESTED", tarball=tarball.name,
            tarball_sha256=digest, compiler=compiler,
            compiler_version=compiler_version,
            build_cmd=["./Setup", "configure+build"], build_rc=0,
            test_cmd=test_cmd, test_rc=test_rc,
            test_passed=passed, test_failed=0,
            output_sha256=out_digest)
    finally:
        os.environ["PATH"], os.environ["HOME"] = old_path, old_home
        shutil.rmtree(work, ignore_errors=True)


# ---------------------------------------------------------------------------
# Full-system / agent-node tier readiness (honest, no fake builds)
# ---------------------------------------------------------------------------

def readiness_result(app: str, variant: str, ghc: Path | None,
                     tarball_dir: Path | None,
                     crypto_report: dict) -> dict:
    """Real native-dep + binary readiness for non-tier-1 apps.

    Records what genuinely exists (offline tarballs, realized Nix
    native libs, crypto provenance) and refuses to fabricate a build
    receipt: without upstream sources a structured blocker is the
    only honest record.
    """
    compiler = str(ghc) if ghc else ""
    version = PINNED[app]
    tarball_present = False
    if tarball_dir is not None:
        pats = [f"{app}-{version}.tar.gz*"]
        if app == "simplex-chat":
            pats = ["simplex-chat-*.tar.gz*", "simplexmq-*.tar.gz*"]
        if app == "cardano-node":
            pats = ["cardano-node-*.tar.gz*", "ouroboros-*.tar.gz*"]
        tarball_present = any(sorted(tarball_dir.glob(p)) for p in pats)
    native_ok = True
    notes: list[str] = []
    if app == "cardano-node":
        ok, detail = cardano_crypto_provenance_ok(crypto_report)
        if not ok:
            native_ok = False
            notes.append(detail)
        for lib, paths in crypto_report.get(
                "realized_store_paths", {}).items():
            if not paths:
                notes.append(f"{lib}: no realized store path")
    if app == "simplex-chat":
        sodium = sorted(
            p for p in glob.glob("/nix/store/*libsodium*")
            if not p.endswith(".drv"))
        sqlite = sorted(
            p for p in glob.glob("/nix/store/*-sqlite-*/lib/libsqlite3*"))
        if not sodium:
            native_ok = False
            notes.append("libsodium: no realized store path")
        if not sqlite:
            notes.append("sqlite3: no realized libsqlite3 in store "
                         "(nixpkgs sqlite only)")
    if not tarball_present:
        return _blocker(
            app, variant, BLOCKER_TARBALL,
            f"{app}-{version} upstream source absent from offline store; "
            "full upstream build refused offline. "
            + (" ".join(notes) if notes else
               "native-dep readiness recorded separately."),
            compiler=compiler)
    if not native_ok:
        return _blocker(app, variant, BLOCKER_LINK,
                        "; ".join(notes), compiler=compiler)
    return _blocker(app, variant, BLOCKER_LINK,
                    "upstream source present but full executable link "
                    "stays pending (allowlisted native handles only)",
                    compiler=compiler)


def java_available() -> tuple[bool, str]:
    for cand in ("java", "/usr/bin/java"):
        path = shutil.which(cand) if cand == "java" else cand
        if path and Path(path).exists():
            try:
                proc = _run_child([path, "-version"], cwd=Path("/tmp"),
                                  timeout=30.0)
                text = (proc.stdout + proc.stderr).decode("utf-8",
                                                          "replace")
                if proc.returncode == 0:
                    return True, text.strip().splitlines()[0] if text else path
            except Exception:  # noqa: BLE001 - keep probing
                continue
    return False, ""


def find_java() -> tuple[Path | None, str]:
    """Locate a working Temurin ``java`` (store first, then ``PATH``).

    Every candidate is verified by a real ``java -version`` child
    process (exit 0 required); an unverified binary is never
    returned. Returns ``(path, first_version_line)``.
    """
    cands = sorted(glob.glob("/nix/store/*-temurin-bin-*/bin/java"))
    which = shutil.which("java")
    if which:
        cands.append(which)
    for cand in cands:
        if not Path(cand).exists():
            continue
        try:
            proc = _run_child([cand, "-version"], cwd=Path("/tmp"),
                              timeout=30.0)
        except Exception:  # noqa: BLE001 - keep probing
            continue
        text = (proc.stdout + proc.stderr).decode("utf-8", "replace")
        if proc.returncode == 0:
            first = text.strip().splitlines()[0] if text.strip() else cand
            return Path(cand), first
    return None, "no working java on this host"


#: Backend pieces the ``temurin-jar`` attempt genuinely executes:
#: the repository's own ``ghc_jvm.py`` shared operation over the
#: checked-out ``.build`` frontend and backend jars on Temurin java.
#: (The ``jvm-unknown-java25-ghc`` wrapper delegates to exactly this
#: operation, but needs an install tree this checkout does not ship,
#: so the attempt invokes the operation directly — the same real
#: pipeline, never a stub.)
JVM_OPERATION = ROOT / "scripts" / "ghc_jvm.py"
JVM_BACKEND_NEEDS = (".build/frontend/bin/ghc-jvm-frontend",
                     ".build/jvm/ghc-jvm-compiler.jar",
                     ".build/jvm/ghc-jvm-rts.jar")


def find_ghc_jvm_operation() -> tuple[Path | None, str]:
    """Locate the real JVM backend operation and its backend pieces.

    Returns ``(scripts/ghc_jvm.py, note)`` only when the driver file
    plus every ``.build`` backend piece exists; otherwise ``(None,
    note)`` naming the first missing piece. Pure file checks, no
    execution (execution happens in ``jvm_toolchain_status`` and the
    build attempt itself).
    """
    missing = [rel for rel in JVM_BACKEND_NEEDS
               if not (ROOT / rel).exists()]
    if not JVM_OPERATION.exists():
        return None, f"{JVM_OPERATION} absent from checkout"
    if missing:
        return None, ("ghc_jvm backend incomplete in checkout; "
                      f"missing: {', '.join(missing)}")
    return JVM_OPERATION, "ghc_jvm.py + .build frontend/compiler/rts"


_JVM_STATUS_CACHE: dict | None = None


def jvm_toolchain_status(scratch: Path,
                         *, refresh: bool = False) -> dict:
    """Verify the real ``temurin-jar`` toolchain end to end.

    Runs ``java -version`` for real (exit 0 required) and requires
    the ``ghc_jvm.py`` operation plus its ``.build`` backend pieces
    to exist. The returned dict carries ``ok``, the verified
    ``java``/``operation`` paths, the real ``java_version`` line, and
    a human ``detail``. Results are cached per process; pass
    ``refresh=True`` to re-probe. A toolchain that cannot even
    ``-version`` is ``ok: False`` — never papered over.
    """
    global _JVM_STATUS_CACHE
    if _JVM_STATUS_CACHE is not None and not refresh:
        return dict(_JVM_STATUS_CACHE)
    java, java_note = find_java()
    op, op_note = find_ghc_jvm_operation()
    ok = java is not None and op is not None
    if ok:
        detail = (f"java={java} ({java_note}); "
                  f"operation={op} ({op_note})")
    else:
        why = []
        if java is None:
            why.append(java_note)
        if op is None:
            why.append(op_note)
        detail = "; ".join(why)
    status = {"ok": ok,
              "java": str(java) if java else "",
              "java_version": java_note if java else "",
              "operation": str(op) if op else "",
              "detail": detail}
    _JVM_STATUS_CACHE = dict(status)
    return status


def _jvm_program_sources(src: Path) -> list[Path]:
    """Shipped program units for the JVM build attempt.

    Every ``*.hs`` under the unpacked source except the Cabal
    ``Setup.hs`` scaffolding (which needs ``Distribution.Simple``,
    a native build-system library, not program code) and anything
    under a test/tests tree (upstream suites, not the program).

    Legacy heuristic: the live ``temurin-jar`` path now resolves the
    component unit closure from the package's own ``.cabal`` file
    (``cabal_component_units``); this stays as the documented
    fallback shape and for unit tests.
    """
    units = []
    for cand in sorted(src.rglob("*.hs")):
        if cand.name == "Setup.hs":
            continue
        if any(part.lower() in ("test", "tests", "test-suite",
                                "testsuite", "testing")
               for part in cand.parts):
            continue
        units.append(cand)
    return units


def _jvm_child_env(jvm: dict) -> dict[str, str]:
    """Environment for the ``ghc_jvm.py`` backend children.

    The harness verified exactly one ``java``
    (``jvm_toolchain_status``: real ``-version``, exit 0 required);
    the backend driver resolves its JVM as ``$JAVA_HOME/bin/java``
    else ``java`` on ``PATH`` (``ghc_jvm.java``), so both are pinned
    to the verified JDK here. Otherwise an ambient ``java`` (e.g.
    the macOS ``/usr/bin/java`` stub) silently substitutes for the
    Temurin runtime the receipt's ``compiler_version`` names --
    observed as ``Unable to locate a Java Runtime`` in the compiler
    step. ``JAVA_HOME`` plus a leading ``PATH`` bindir, exactly like
    the suite ``PATH`` repair in ``_suite_env_for_test``.
    """
    env: dict[str, str] = {}
    java = jvm.get("java", "")
    if java:
        java_path = Path(java)
        env["JAVA_HOME"] = str(java_path.parent.parent
                               if java_path.parent.name == "bin"
                               else java_path.parent)
        env["PATH"] = (str(java_path.parent) + ":"
                       + os.environ.get("PATH", ""))
    return env


def real_build_tier1_jvm(app: str, version: str, variant: str,
                         tarball: Path, scratch: Path,
                         jvm: dict) -> dict:
    """Genuinely build one tier-1 app with the JVM backend.

    Unpacks the pinned upstream tarball, reads the component
    build-info (extensions, options, unit closure) from its own
    ``.cabal`` file (see Note [Cabal build-info, not guessed
    flags]), and runs the real ``ghc_jvm.py build --io`` pipeline
    over exactly that component's units with those flags on Temurin
    ``java``, then ``ghc_jvm.py run --io`` on the produced jar.
    Success (build rc 0 AND run rc 0) records ``BUILT+TESTED`` with
    the tarball digest plus the jar/run-output digest and the real
    ``ghc_jvm.py`` + ``java`` identity. Any refusal, failure, or
    timeout records an honest ``BLOCKED`` whose detail carries the
    real tool output tail — never a stub pass.
    """
    digest = _sha256_file(tarball)
    compiler = jvm["operation"] or "ghc_jvm.py (absent)"
    compiler_version = jvm["java_version"] or jvm["detail"]
    # The pinned snapshots bind ``base`` plus the library closure
    # for every tier-1 program (see ``snapshot_doc_dirs``); a checkout
    # without the boot snapshot fails closed before unpacking instead
    # of linking a base-less jar. This is a checkout precondition,
    # independent of the package, so it precedes all per-package work.
    boot_dir, extra_dirs = snapshot_doc_dirs()
    if boot_dir is None:
        return _blocker(
            app, variant, BLOCKER_TOOLCHAIN,
            "checkout has no boot-snapshot docs "
            f"({BOOT_SNAPSHOT_DOCS} missing or empty); refusing "
            "to link a base-less program",
            tarball=tarball.name, tarball_sha256=digest,
            compiler=compiler,
            compiler_version=compiler_version)
    work = Path(tempfile.mkdtemp(prefix=f"realbuild-{app}-{variant}-",
                                 dir=str(scratch)))
    try:
        with tarfile.open(str(tarball), "r:gz") as tf:
            tf.extractall(str(work))
        top = sorted(p for p in work.iterdir() if p.is_dir())
        if not top:
            return _blocker(app, variant, BLOCKER_DEPS,
                            "tarball unpacked to no directory",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version)
        src = top[0]
        entry = JVM_ENTRY.get(app, "Main.main")
        entry_module = (entry.rsplit(".", 1)[0] if "." in entry
                        else entry)
        cabal_files = sorted(src.glob("*.cabal"))
        if len(cabal_files) != 1:
            return _blocker(
                app, variant, BLOCKER_DEPS,
                "JVM backend needs exactly one .cabal file for "
                f"build-info (found {len(cabal_files)} in unpacked "
                "source); refusing to guess extensions/flags",
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version)
        try:
            cabal_text = cabal_files[0].read_text(encoding="utf-8")
        except OSError as exc:
            return _blocker(
                app, variant, BLOCKER_DEPS,
                f".cabal file unreadable ({exc}); refusing to guess "
                "extensions/flags",
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version)
        cabal_top, stanzas = parse_cabal_stanzas(cabal_text)
        package = cabal_top.get("name", "").strip()
        if not package:
            return _blocker(
                app, variant, BLOCKER_DEPS,
                ".cabal file has no top-level name field; refusing "
                "to guess the package identity",
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version)
        selected = select_cabal_component(stanzas, entry_module)
        if selected is None:
            return _blocker(
                app, variant, BLOCKER_DEPS,
                f"no executable stanza with main-is {entry_module} "
                "in .cabal; refusing to compile a random component",
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version)
        header, fields = selected
        flags, refused = cabal_component_flags(fields)
        if refused:
            return _blocker(
                app, variant, BLOCKER_DEPS,
                f".cabal '{header}' has unforwardable options "
                f"({', '.join(refused)}); refusing to silently drop "
                "build flags",
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version)
        for inc in split_cabal_list(fields.get("include-dirs", "")):
            flags.append("-I" + str(src / inc))
        units, missing = cabal_component_units(src, fields)
        want_paths = paths_module_name(package)
        autogen = [m for m in missing if m == want_paths]
        missing = [m for m in missing if m != want_paths]
        if missing:
            return _blocker(
                app, variant, BLOCKER_DEPS,
                f".cabal '{header}' units unresolvable under "
                f"hs-source-dirs ({', '.join(missing)}); refusing to "
                "guess the unit closure",
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version)
        if autogen:
            if units_importing(units, want_paths):
                stub = work / (want_paths + ".hs")
                stub.write_text(
                    synthesize_paths_module(
                        package,
                        cabal_top.get("version", "").strip() or version),
                    encoding="utf-8")
                units.append(stub)
            # else: listed but imported by nothing: dropped, not built.
            # Either way the stub path (or its absence) is visible in
            # the recorded build command, like the default Setup.hs
            # synthesis detail.
        if not units:
            return _blocker(app, variant, BLOCKER_DEPS,
                            "no compilable units in the selected "
                            ".cabal component",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version)
        outdir = work / "jvm-out"
        # An explicit ``-pgmL`` always wins in the frontend, and the
        # flag is recorded verbatim in the receipt's build command
        # (see ``jvm_pgm_args``).
        pgm_args = jvm_pgm_args(units, find_unlit())
        snapshot_args = ["--boot-docs", str(boot_dir)]
        for extra in extra_dirs:
            snapshot_args += ["--boot-docs", str(extra)]
        build_cmd = ([sys.executable, compiler, "build", "--io",
                      "--out", str(outdir), "--entry", entry]
                     + snapshot_args
                     + flags + pgm_args + [str(u) for u in units])
        # The verified JDK rides along (see ``_jvm_child_env``): the
        # backend resolves ``java`` itself, so the receipt's java
        # identity must be the child's java too.
        jvm_env = _jvm_child_env(jvm)
        try:
            build = _run_child(build_cmd, cwd=work,
                               timeout=JVM_BUILD_TIMEOUT,
                               extra_env=jvm_env)
        except subprocess.TimeoutExpired:
            return _blocker(app, variant, BLOCKER_DEPS,
                            f"JVM backend build timed out after "
                            f"{JVM_BUILD_TIMEOUT:.0f}s",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version,
                            build_cmd=build_cmd)
        except Exception as exc:  # noqa: BLE001 - launch refusal is data
            return _blocker(app, variant, BLOCKER_TOOLCHAIN,
                            f"JVM backend failed to launch: {exc}",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version,
                            build_cmd=build_cmd)
        combined = (build.stdout + build.stderr).decode("utf-8",
                                                        "replace")
        if build.returncode != 0:
            return _blocker(app, variant, BLOCKER_DEPS,
                            "JVM backend refused the package build "
                            f"(rc {build.returncode}): "
                            + combined[-2000:],
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version,
                            build_cmd=build_cmd,
                            build_rc=build.returncode)
        jar = outdir / "program.jar"
        if not jar.exists():
            return _blocker(app, variant, BLOCKER_DEPS,
                            "JVM backend rc 0 but no program.jar emitted: "
                            + combined[-1000:],
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version,
                            build_cmd=build_cmd,
                            build_rc=build.returncode)
        run_cmd = [sys.executable, compiler, "run", "--io",
                   str(jar), entry]
        try:
            run = _run_child(run_cmd, cwd=work, timeout=RUN_TIMEOUT,
                             extra_env=jvm_env)
        except subprocess.TimeoutExpired:
            return _blocker(app, variant, BLOCKER_TESTSUITE,
                            "JVM run phase timed out",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version,
                            build_cmd=build_cmd, build_rc=0,
                            test_cmd=run_cmd)
        except Exception as exc:  # noqa: BLE001 - launch refusal is data
            return _blocker(app, variant, BLOCKER_TESTSUITE,
                            f"JVM run phase failed to launch: {exc}",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version,
                            build_cmd=build_cmd, build_rc=0,
                            test_cmd=run_cmd)
        run_combined = (run.stdout + run.stderr).decode("utf-8",
                                                        "replace")
        if run.returncode != 0:
            return _blocker(app, variant, BLOCKER_TESTSUITE,
                            "JVM-built jar failed its run check "
                            f"(rc {run.returncode}): "
                            + run_combined[-2000:],
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version,
                            build_cmd=build_cmd, build_rc=0,
                            test_cmd=run_cmd,
                            test_rc=run.returncode)
        out_digest = hashlib.sha256(
            jar.read_bytes() + _canonicalize_suite_output(
                run.stdout, work, scratch)).hexdigest()
        return _build_result(
            app, variant, "BUILT+TESTED", tarball=tarball.name,
            tarball_sha256=digest, compiler=compiler,
            compiler_version=compiler_version,
            build_cmd=build_cmd, build_rc=0,
            test_cmd=run_cmd, test_rc=0,
            test_passed=1, test_failed=0,
            output_sha256=out_digest)
    finally:
        shutil.rmtree(work, ignore_errors=True)


# ---------------------------------------------------------------------------
# Collection, validation, CLI
# ---------------------------------------------------------------------------

def collect_builds(run_builds: bool = True,
                   apps: list[str] | None = None) -> tuple[dict, list[str]]:
    problems: list[str] = []
    scratch = Path(tempfile.mkdtemp(prefix="realbuilds-"))
    try:
        ghc = find_oracle()
        if ghc is None:
            return {}, ["no GHC toolchain found"]
        problems.extend(check_link_flags_clean(ghc, scratch))
        crypto_report, crypto_problems = check_ffi_provenance()
        problems.extend(crypto_problems)
        tarball_dir = find_tarball_dir()
        if tarball_dir is None:
            problems.append("offline hackage tarball store absent")
        java_ok, java_ver = java_available()
        selected = list(apps) if apps is not None else list(ALL_APPS)
        builds: dict[str, dict[str, dict]] = {}
        for app in selected:
            builds[app] = {}
            for variant in NATIVE_VARIANTS:
                if app in TIER1 and run_builds and tarball_dir is not None:
                    builds[app][variant] = real_build_tier1(
                        app, variant, ghc, tarball_dir, scratch)
                elif app in TIER1:
                    builds[app][variant] = _blocker(
                        app, variant,
                        BLOCKER_TARBALL if tarball_dir is None
                        else BLOCKER_TOOLCHAIN,
                        "build skipped (no store or no run)",
                        compiler=str(ghc))
                else:
                    builds[app][variant] = readiness_result(
                        app, variant, ghc, tarball_dir, crypto_report)
            for variant in JVM_VARIANTS:
                if (app in TIER1 and run_builds
                        and variant == "temurin-jar"):
                    # Real backend-pipeline attempt (honest verdict).
                    builds[app][variant] = real_build_tier1(
                        app, variant, ghc, tarball_dir, scratch)
                elif java_ok:
                    builds[app][variant] = _blocker(
                        app, variant, BLOCKER_TOOLCHAIN,
                        f"java present ({java_ver}); JVM-backend build "
                        "not executed for this app "
                        "(tier-1 temurin-jar attempts run the real "
                        "ghc_jvm pipeline; others stay pending)",
                        compiler=str(ghc))
                else:
                    builds[app][variant] = _blocker(
                        app, variant, BLOCKER_TOOLCHAIN,
                        "no JVM toolchain on this host (java -version "
                        "failed); JVM-backend build stays pending",
                        compiler=str(ghc))
        cabal = find_store_cabal()
        doc = {
            "schema": SCHEMA,
            "tool": TOOL,
            "tool_version": TOOL_VERSION,
            "phase": "full-upstream-build",
            "inv": "INV-FFI-004",
            "build_system": BUILD_SYSTEM,
            "host_platform": host_platform_tag(),
            "linux_builder": LINUX_X86_64_BUILDER,
            "cabal": str(cabal) if cabal else "",
            "compat": dict(M.COMPAT_PROFILE),
            "ffi_provenance": crypto_report,
            "builds": builds,
        }
        return doc, problems
    finally:
        shutil.rmtree(scratch, ignore_errors=True)


def dry_run_plan(apps: list[str] | None = None) -> dict:
    """Offline plan for ``--dry-run`` (no children, no writes).

    Resolves the app filter, the host platform tag, the hermetic
    toolchain candidates (paths only, never executed), the realized
    offline store dirs, and each app's offline-source kind
    (``tarball``/``missing``). Executing the plan would run
    Hadrian-free ``cabal``/``ghc``/``./Setup`` builds only; a missing
    source plans an honest ``MISSING_OFFLINE_SOURCE``/``BLOCKED``
    receipt, never a probe substitution.
    """
    selected = list(apps) if apps is not None else list(ALL_APPS)
    tarball_dirs = find_tarball_dirs()
    sources: dict[str, dict] = {}
    for app in selected:
        src = resolve_app_source(app, PINNED[app],
                                 tarball_dirs=tarball_dirs)
        sources[app] = {
            "kind": src["kind"],
            "nix_pin": src["nix_pin"],
            "blocker": (None if src["kind"] == "tarball"
                        else BLOCKER_MISSING_SOURCE),
        }
    return {
        "tool": TOOL,
        "dry_run": True,
        "phase": "full-upstream-build",
        "build_system": BUILD_SYSTEM,
        "host_platform": host_platform_tag(),
        "linux_builder": LINUX_X86_64_BUILDER,
        "apps": selected,
        "toolchain_candidates": store_ghc_candidates(),
        "cabal": str(find_store_cabal() or ""),
        "tarball_dirs": [str(d) for d in tarball_dirs],
        "sources": sources,
    }


def validate_builds(doc: dict) -> list[str]:
    problems: list[str] = []
    if not isinstance(doc, dict):
        return ["builds document is not an object"]
    if doc.get("schema") != SCHEMA:
        problems.append(f"schema {doc.get('schema')} != {SCHEMA}")
    if doc.get("phase") != "full-upstream-build":
        problems.append("phase is not full-upstream-build")
    if doc.get("inv") != "INV-FFI-004":
        problems.append("inv is not INV-FFI-004")
    builds = doc.get("builds", {})
    expected_apps = list(TIER1) + ["cabal-install", "pandoc", "ghcup",
                                   "simplex-chat", "cardano-node"]
    if not builds:
        problems.append("build apps empty (nothing selected)")
    elif not set(builds) <= set(expected_apps):
        problems.append(f"build apps {sorted(builds)} not a subset "
                        f"of {expected_apps}")
    for app, per in builds.items():
        for variant in list(NATIVE_VARIANTS) + list(JVM_VARIANTS):
            rec = (per or {}).get(variant)
            if not isinstance(rec, dict):
                problems.append(f"{app}/{variant}: missing receipt")
                continue
            if rec.get("phase") != "full-upstream-build":
                problems.append(f"{app}/{variant}: phase not "
                                "full-upstream-build (probe substitution?)")
            if rec.get("status") not in HONEST_STATUSES:
                problems.append(f"{app}/{variant}: bad status "
                                f"{rec.get('status')!r} "
                                "(toy probes never substitute: "
                                "BUILT+TESTED or BLOCKED only)")
            if rec.get("status") == "BUILT+TESTED":
                if not rec.get("tarball_sha256") or not _SHA_RE.match(
                        rec.get("tarball_sha256", "")):
                    problems.append(f"{app}/{variant}: BUILT+TESTED "
                                    "without tarball sha256")
                if not rec.get("output_sha256") or not _SHA_RE.match(
                        rec.get("output_sha256", "")):
                    problems.append(f"{app}/{variant}: BUILT+TESTED "
                                    "without output sha256")
                if not rec.get("compiler"):
                    problems.append(f"{app}/{variant}: BUILT+TESTED "
                                    "without compiler identity")
                if rec.get("blocker") is not None:
                    problems.append(f"{app}/{variant}: BUILT+TESTED "
                                    "carries a blocker")
            else:
                blocker = rec.get("blocker") or {}
                if blocker.get("code") not in (
                        BLOCKER_TARBALL, BLOCKER_DEPS, BLOCKER_TOOLCHAIN,
                        BLOCKER_TESTSUITE, BLOCKER_LINK, "missing-package",
                        BLOCKER_MISSING_SOURCE):
                    problems.append(f"{app}/{variant}: bad blocker code "
                                    f"{blocker.get('code')!r}")
    ffi = doc.get("ffi_provenance", {})
    if CRYPTO_OVERLAY not in str(ffi.get("overlay", "")):
        problems.append("ffi_provenance overlay is not iohk-nix crypto")
    if not ffi.get("refuses_stock_nixpkgs_libsodium_for_cardano"):
        problems.append("stock-nixpkgs-libsodium refusal missing")
    for prefix in REFUSED_PREFIXES:
        if prefix in json.dumps(ffi.get("realized_store_paths", {})):
            problems.append(f"realized store path under {prefix}")
    return problems


def merge_into_status(builds_doc: dict,
                      status_path: Path = DEFAULT_STATUS) -> list[str]:
    """Merge genuine BUILT+TESTED receipts into the status document.

    Only ``BUILT+TESTED`` records are wired in; blockers stay in the
    durable ``flagship-real-builds.json`` and are never presented as
    builds. Existing probe/status content is preserved verbatim, and
    apps outside this run (``--app`` subsets) keep their previous
    ``full_builds`` entries. Within an app that has at least one
    genuine build in this run, the merge is per variant
    (``full_builds[app][variant]``): previously recorded sibling
    variants (``stock``, ``stock-stable-ghc``, ``temurin-jar``, ...)
    are preserved and only genuinely built variants are added or
    refreshed -- a run that adds ``stock-stable-ghc`` must never wipe
    a verified ``stock`` record. Apps in this run with no genuine
    build at all have their stale entries dropped.
    """
    if not status_path.exists():
        return [f"status document absent: {status_path}"]
    try:
        status_doc = json.loads(status_path.read_text(encoding="utf-8"))
    except (json.JSONDecodeError, OSError) as exc:
        return [f"status document unreadable: {exc}"]
    full = dict(status_doc.get("full_builds", {}))
    for app, per in (builds_doc.get("builds") or {}).items():
        built = {variant: rec for variant, rec in (per or {}).items()
                 if rec.get("status") == "BUILT+TESTED"}
        if built:
            merged = dict(full.get(app, {}) or {})
            merged.update(built)
            full[app] = merged
        else:
            full.pop(app, None)
    status_doc["full_builds"] = full
    status_doc["full_builds_phase"] = "full-upstream-build"
    status_doc["full_builds_tool"] = TOOL
    status_path.write_text(json.dumps(status_doc, indent=2, sort_keys=True)
                           + "\n", encoding="utf-8")
    return []


def _load_receipts(path: Path) -> dict:
    """Previously written receipts, or ``{}`` when absent/unusable.

    A missing or corrupt receipts file never blocks a run: the fresh
    document wins and the merged write recreates the file. Callers
    must still merge per (app, variant) so an ``--app`` subset never
    drops apps or variants it did not execute (slot7: a single-app
    run overwrote the nine-app document with one app).
    """
    try:
        prev = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError):
        return {}
    return prev if isinstance(prev, dict) else {}


def merge_receipts_docs(prev_doc: dict, fresh_doc: dict) -> dict:
    """Merge one run's receipts over previously written receipts.

    Per ``(app, variant)``: every variant the fresh run executed
    replaces its previous receipt; apps and variants outside this
    run are preserved verbatim. Top-level metadata (schema, tool,
    compat, ...) comes from the fresh run, which is byte-identical
    across reruns for unchanged code and environment.
    """
    merged_builds: dict[str, dict] = {}
    for app, per in ((prev_doc or {}).get("builds") or {}).items():
        merged_builds[app] = dict(per or {})
    for app, per in ((fresh_doc or {}).get("builds") or {}).items():
        slot = merged_builds.setdefault(app, {})
        slot.update(per or {})
    merged = dict(fresh_doc or {})
    merged["builds"] = merged_builds
    return merged


def _cli_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Full-upstream flagship builds (INV-FFI-004)")
    parser.add_argument("--check", action="store_true",
                        help="run real builds, verify pins, write receipts")
    parser.add_argument("--no-builds", action="store_true",
                        help="skip executing builds (provenance/structure "
                             "validation only)")
    parser.add_argument("--dry-run", action="store_true",
                        help="print the offline build plan without "
                             "executing builds or writing receipts")
    parser.add_argument("--app", default="all",
                        help="comma-separated app subset "
                             f"({','.join(ALL_APPS)}) or 'all' "
                             "(default: all)")
    parser.add_argument("--json", default=str(DEFAULT_RECEIPTS),
                        help="receipts output path")
    parser.add_argument("--status", default=str(DEFAULT_STATUS),
                        help="status document to merge genuine builds into")
    return parser


def main(argv: list[str] | None = None) -> int:
    parser = _cli_parser()
    args = parser.parse_args(argv)
    if not args.check:
        parser.print_help()
        return 2
    try:
        selected = parse_apps(args.app)
    except ValueError as exc:
        parser.error(str(exc))
        return 2
    if args.dry_run:
        plan = dry_run_plan(selected)
        print(json.dumps(plan, indent=2, sort_keys=True))
        return 0
    doc, problems = collect_builds(run_builds=not args.no_builds,
                                   apps=selected)
    if not doc:
        print(f"{TOOL}: FATAL: {'; '.join(problems)}")
        return 2
    # An ``--app`` subset merges over the previously written receipts
    # per (app, variant): apps outside this run keep their receipts
    # verbatim instead of being dropped by the overwrite (slot7).
    out = Path(args.json)
    merged = merge_receipts_docs(_load_receipts(out), doc)
    problems.extend(validate_builds(merged))
    out.write_text(json.dumps(merged, indent=2, sort_keys=True) + "\n",
                   encoding="utf-8")
    merge_problems = merge_into_status(doc, Path(args.status))
    problems.extend(merge_problems)
    if problems:
        print(f"{TOOL}: FAIL")
        for problem in problems:
            print(f"  - {problem}")
        return 1
    built = sum(1 for per in doc["builds"].values() for rec in per.values()
                if rec.get("status") == "BUILT+TESTED")
    print(f"{TOOL}: ok builds={built} "
          f"receipts={args.json} status={args.status}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
