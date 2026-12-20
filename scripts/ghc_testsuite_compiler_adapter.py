#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Thin compiler/config seam for the exact pinned upstream GHC harness.

Initial profile: JVM64/Java25, normal/opt/O2 compile_and_run, per-way
compiler_always_flags default (normal -O0, opt -O1, O2 -O2). This is a
target-specific recipe, NOT the native mk/test.mk lint recipe. Supplied
flags are never discarded except the exact ``-static`` / ``-fPIC``
native-linkage selectors (see Note [Adapter dropped native-linkage
selectors]) and an inert GHC C dialect (see Note [Adapter inert GHC
C dialect option]). Supported options are passed to the installed
native CLI; all others refuse before exec. --make denotes that CLI's
existing fresh whole-source/module load and link, not native object
generation. Exact -O0/-O1/-O2 preserve their order and repeats, so original
per-test options follow the explicit default flag. O2 forwarding is source
support; activation requires the selected native cohort's original-source
native/JAR qualification. No O2 compatibility result is implied here.
Exact -v0 and -dcore-lint/-dstg-lint/-dcmm-lint reach the qualified native CLI
unchanged. The lint options check GHC's producer/oracle-native
stages; Cmm lint does not validate JVM lowering. Exact -c rides verbatim:
upstream should_compile tests invoke {{compiler}} -c src flags (no link),
and the installed CLI owns that compile-only lane (.hs -> .jstg ->
.class, no :Main.main entry, no fat-JAR packaging); the adapter only
relaxes the link profile (one .hs + explicit -o) to the compile-only
profile (at least one .hs, -o optional) and never drops the flag.
Package queries, other diagnostics and RTS flags remain unsupported.
There is no quiet-output filter or alternate compiler pipeline; the
default recipe remains normal/-O0.

Harness variants: temurin-jar/graal-jar run JVM bytecode under the target
wrapper; ghc-ng-ncg/ghc-ng-llvm/temurin-ncg/temurin-llvm are native-cross
routes running test executables directly. GHC_JVM_TEST_VARIANT selects one;
when unset the legacy JVM jar recipe applies unchanged. No executable is
run by queries or JVM configuration; the native-cross route alone probes
ONLY the caller-bound installed binary (--numeric-version/--info, bounded
argv, no shell) and never checkout build guards (no inplace/hadrian/cabal
paths are consulted anywhere).

GHC_JVM_TEST_COMPILER selects one absolute installed bin/jvm-unknown-java25-ghc.
Metadata checks bind that prefix's frontend/profile and recorded JDK, including
the native boot-consumer bridge's exact producer/index/consumer/doc bindings.
The recorded JDK may be a Temurin 25 or a GraalVM 25 build; load_target
reports the vendor and jar-run variant while the exact Java-major-25,
binding, and executable checks stay the single acceptance gate.
They do not prove an installation qualified, nor interrogate the host GHC. Actual runs
still require a caller-bound complete installation and the existing admitted
whole-tree/resource controller. That controller keeps the harness outside SB.
With no native lease request, this adapter execs the caller-bound compiler SB
once. For the exact leased installed native command, the controller admits and
supervises trusted native orchestration directly; generated frontend and guest
stages retain their product-owned sandbox boundaries. The separate upstream
target wrapper still applies the guest SB once. All routes preserve FDs/status.

No executable is run by queries; binding probes only the caller-bound
native-cross binary (--numeric-version/--info, bounded argv, no shell).
Python here is a development
test tool and is not an installed production compilation dependency.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import shlex
import signal
import stat
import socket
import subprocess
import sys
import tempfile
from collections.abc import Mapping as _AbcMapping
from dataclasses import dataclass
from pathlib import Path
from typing import Mapping

try:
    import pixel_pkg_and_banner_compat as pkg_compat
except ImportError:
    # File-loaded without scripts/ on sys.path (several triads load
    # this module by path): fall back to the sibling directory beside
    # this file, mirroring the test loaders. Never silently dropped: a
    # still-missing module propagates the ImportError, since without
    # the pinned table there is no evidence to admit new units.
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    import pixel_pkg_and_banner_compat as pkg_compat

try:
    import checked_c_companion as checked_c
except ImportError:
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    import checked_c_companion as checked_c

PINNED_SOURCE = Path('/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source')
PINNED_REV = '2c2ebfa8a18a017f023d3681efc98e6731281abd'
GHC_CONFIG_SHA256 = 'ebcd7e709f6efe0cf149d7fd36fa8a99f4aa3763fd3b28a4015b391c6582ed08'
COMPILER_ENV = 'GHC_JVM_TEST_COMPILER'
PROFILE_ENV = 'GHC_JVM_TEST_COMPILER_PROFILE'
VARIANT_ENV = 'GHC_JVM_TEST_VARIANT'
LEASE_ENV = 'GHC_JVM_NATIVE_PLAN_LEASED'
INSTALLED_COMMAND_ENV = 'GHC_JVM_DEMO_CMD'
COMPILER_NAME = 'jvm-unknown-java25-ghc'
SANDBOX = '/usr/bin/sandbox-exec'
MAX_METADATA = 1048576
MAX_PROBE_BYTES = 65536
PROBE_TIMEOUT_SECONDS = 60
TARGET = 'jvm-unknown-java25'

# Explicit production route (Goal 0037 cutover): only the exact
# ``GHC_JVM_BACKEND_DRIVER=exe-ghc`` value on a JVM (non-native-cross)
# backend selects the stage1 ``exe:ghc`` binding in
# :func:`load_production_target`; every other value (unset,
# ``java-compiler``, unknown) preserves the legacy/native behaviour
# byte for byte. The production compiler is ``GHC_JVM_EXE`` itself,
# never an invented ``bin/jvm-unknown-java25-ghc`` legacy alias.
BACKEND_DRIVER_ENV = 'GHC_JVM_BACKEND_DRIVER'
EXE_GHC_ENV = 'GHC_JVM_EXE'
GHC_LIBDIR_ENV = 'GHC_JVM_GHC_LIBDIR'
PRODUCTION_BOOT_JAR_ENV = 'GHC_JVM_PRODUCTION_BOOT_JAR'
PRODUCTION_DRIVER = 'exe-ghc'

# Private per-test BMSTG cache opt-in (see Note [Checked BMSTG cache]
# in GHC.Driver.MstgCapture): set ONLY by this adapter, ONLY on the
# supported production auto-link / no-link / bare -c one-shot lanes
# with no custom output dirs. Ambient values are stripped in compiler_environment
# and neutralized by the capture when malformed, so a stray or
# forged env can never enable the cache in production use. The
# epoch binds the validated compiler SHA-256, the loaded boot
# index SHA-256 (which includes the RTS classes of the verified
# boot layout) and a hash of the real RTS class entries, computed
# here with hashlib -- harness only; no Python enters the product.
BMSTG_ENABLE_ENV = 'GHCJVM_TESTSUITE_BMSTG_ENABLE'
BMSTG_ROOT_ENV = 'GHCJVM_TESTSUITE_BMSTG_ROOT'
BMSTG_EPOCH_ENV = 'GHCJVM_TESTSUITE_BMSTG_EPOCH'
BMSTG_ENVS = frozenset({BMSTG_ENABLE_ENV, BMSTG_ROOT_ENV, BMSTG_EPOCH_ENV})

# Unified warm-daemon Pixel opt-in (see Note [Unified Pixel warm-daemon
# seam] at :func:`run_compiler_and_forward`): the runner's managed pool
# (``pixel_daemon.managed_pixel_pool``) pins a private endpoint into the
# driver env; only ``GHC_JVM_PIXEL_DAEMON=1`` arms it, and the optional
# timing log must be an absolute harness path. Every ``GHC_JVM_PIXEL_*``
# key is stripped by :func:`compiler_environment`, so the cold, legacy
# daemon and resident-worker routes stay neutral and no stale endpoint
# can leak or recursively re-arm a cold compile.
PIXEL_DAEMON_ENV = 'GHC_JVM_PIXEL_DAEMON'
PIXEL_ENDPOINT_ENV = 'GHC_JVM_PIXEL_ENDPOINT'
PIXEL_TIMING_ENV = 'GHC_JVM_PIXEL_TIMING'
PIXEL_ENV_PREFIX = 'GHC_JVM_PIXEL_'

# Upstream way vocabulary for this seam: normal (-O0), opt (-O1), O2 (-O2).
# optasm names emitted native assembly and is refused on managed/JVM routes
# with guidance to use opt (mirrors run_upstream_runtests.check_way_for_target).
HARNESS_WAYS = {'normal': '-O0', 'opt': '-O1', 'O2': '-O2'}

# Harness variant keys: jar backends run under the target wrapper, native
# backends execute test binaries directly (mirrors the canonical 8-variant
# registry in scripts/compiler_variants.py; only these six go through this
# seam, stock/stock-stable-ghc stay on their own native drivers).
JAR_BACKEND_VARIANTS = frozenset({'temurin-jar', 'graal-jar'})
NATIVE_BACKEND_VARIANTS = frozenset({'ghc-ng-ncg', 'ghc-ng-llvm',
                                      'temurin-ncg', 'temurin-llvm'})
HARNESS_VARIANTS = JAR_BACKEND_VARIANTS | NATIVE_BACKEND_VARIANTS
NATIVE_BACKENDS = {'ghc-ng-ncg': 'ncg', 'ghc-ng-llvm': 'llvm',
                   'temurin-ncg': 'ncg', 'temurin-llvm': 'llvm'}


class AdapterError(ValueError):
    """Unsupported invocation or missing/incompatible setup; never a pass."""


class GhcCliError(AdapterError):
    """A GHC-CLI-shaped refusal carrying exact GHC banner bytes.

    ``str()`` is the banner itself (``ghc: unrecognised flag: ...`` /
    ``ghc: on the commandline: missing argument for flag: ...`` plus
    the ``Usage:`` trailer, rendered by
    :mod:`pixel_pkg_and_banner_compat`), with no adapter prefix, so
    :func:`main` emits it verbatim with GHC's exit code 1 and
    ``should_fail`` goldens compare byte-identical. A subclass of
    :class:`AdapterError` so ``except AdapterError`` sweeps keep
    catching it; only the exit-code/message mapping differs. See Note
    [W254 pinned boot-package and CLI-banner compat].
    """


# Note [W265 GHC-native banner for misspelt -f toggles]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# driver:T11789a pins GHC's own banner for ``-fppr-cols=1000``
# (``unrecognised flag`` + ``did you mean one of: -dppr-cols`` +
# ``Usage:``, exit 1); the seam answered with its exit-2 refusal.
# GHC reaches that banner only for flags absent from its flag table,
# so the seam must never bannerize a real-but-refused flag. For
# ``-f``/``-fno-``-shaped unknowns only, the known-spelling universe
# below (every dash-led spelling in this module's own tables, the
# ``-fno-`` pair spellings GHC also registers, plus regex-carried
# lane bases such as ``-dppr-cols``) decides: a spelling already
# known (or the name of a known ``=`` lane) keeps the exit-2
# refusal; an unknown spelling with GHC-ranked suggestions
# (:func:`pixel_pkg_and_banner_compat.flag_suggestions`, mirroring
# ``flagSuggestions``/``fuzzyLookup``) renders GHC's banner.
# Everything else -- non-``-f`` unknowns, suggestion-free unknowns --
# keeps the pinned refusals byte-identical.
_FLAG_LANE_BASES = ('-dppr-cols', '-fmax-relevant-binds')
_KNOWN_FLAG_SPELLINGS_CACHE: frozenset[str] | None = None


def _known_flag_spellings() -> frozenset[str]:
    """Adapter-known flag spellings: table strings plus ``-fno-`` pairs.

    The pair derivation runs both ways for the spellings below: every
    ``-fno-`` table spelling also registers its ``-f`` pair, and the
    info-table toggle registers its ``-fno-`` reverse polarity (a
    real-but-refused flag; see the derivation comment in the body).
    """
    global _KNOWN_FLAG_SPELLINGS_CACHE
    if _KNOWN_FLAG_SPELLINGS_CACHE is not None:
        return _KNOWN_FLAG_SPELLINGS_CACHE
    found: set[str] = set(_FLAG_LANE_BASES)

    def visit(obj) -> None:
        if isinstance(obj, str):
            if obj.startswith('-') and not any(c in obj for c in ' \t\r\n\0'):
                found.add(obj)
        elif isinstance(obj, dict):
            for key in obj:
                visit(key)
        elif isinstance(obj, (set, frozenset, tuple, list)):
            for item in obj:
                visit(item)

    for value in globals().values():
        visit(value)
    found.update('-f' + s[5:] for s in tuple(found) if s.startswith('-fno-'))
    # Note [Adapter info-table reverse polarity is known-refused]
    # GHC registers both polarities for every ordinary ``flagSpec``
    # toggle, so the unevidenced reverse polarity of the info-table
    # codegen toggle is a real-but-refused flag: it must keep the
    # exit-2 refusal (see Note [W265 GHC-native banner for misspelt
    # -f toggles]), never GHC's ``unrecognised flag`` banner. Derive
    # ``-fno-`` pairs only from ``_INFO_TABLE_TOGGLES`` -- a blanket
    # ``-f``-to-``-fno-`` derivation would wrongly swallow spellings
    # GHC never defines (they keep their banner), and no other lane
    # gains a polarity here.
    for spelling in _INFO_TABLE_TOGGLES:
        if spelling.startswith('-f') and not spelling.startswith('-fno-'):
            found.add('-fno-' + spelling[2:])
    _KNOWN_FLAG_SPELLINGS_CACHE = frozenset(found)
    return _KNOWN_FLAG_SPELLINGS_CACHE


def _unknown_bool_flag_banner(arg: str) -> str | None:
    """GHC banner for a suggestion-bearing misspelt ``-f`` toggle, else None.

    None keeps the caller's exit-2 refusal: non-``-f`` shapes,
    whitespace/NUL-carrying tokens, spellings this adapter already
    knows (supported or deliberately refused real flags alike), and
    unknowns with no candidate inside GHC's fuzzy threshold.
    """
    if not arg.startswith('-f') or any(c in arg for c in ' \t\r\n\0'):
        return None
    universe = _known_flag_spellings()
    if arg in universe:
        return None
    if arg.split('=', 1)[0] in {s.split('=', 1)[0] for s in universe}:
        return None
    suggestions = pkg_compat.flag_suggestions(arg, universe)
    if not suggestions:
        return None
    # Lane-namespace probes stay refused (batch5 pins): an unknown
    # sharing a long (>= 8 char) prefix with a known spelling is
    # extending that lane's namespace (``-fno-dump-with-foo`` beside
    # ``-fno-dump-with-ways``), not misspelling a flag the way
    # ``-fppr-cols``/``-fflul-laziness`` do (prefixes ``-``/``-ffl``).
    for sugg in suggestions:
        prefix = 0
        for a_ch, b_ch in zip(arg, sugg):
            if a_ch != b_ch:
                break
            prefix += 1
        if prefix >= 8:
            return None
    return pkg_compat.unknown_flag_banner(arg, suggestions=tuple(suggestions))


@dataclass(frozen=True)
class InstalledTarget:
    compiler: Path
    prefix: Path
    java_home: Path
    ghc_version: str
    compiler_sha256: str
    index_sha256: str
    java_version: str
    jdk_vendor: str = 'unknown'
    jdk_variant: str = 'host-jdk'
    harness_variant: str = ''
    backend: str = 'jar'
    # Production-only bindings (see :func:`load_production_target`):
    # ``None`` on every legacy/native-constructed target. The boot jar
    # is the companion ``production_argv`` translates against; the
    # libdir is the real pinned GHC libdir ``staged_libdir`` answers.
    production_boot_jar: Path | None = None
    ghc_libdir: Path | None = None


@dataclass(frozen=True)
class NativeTarget:
    """Bound native-cross compiler for the ghc-ng-*/temurin-ncg/llvm routes.

    No JVM/JDK binding: test executables run directly under outer admission
    without the target wrapper. Facts below come ONLY from probing the
    caller-bound installed binary (``--numeric-version``/``--info`` via
    :func:`_probe_native`); checkout build guards are never consulted.
    Capability facts (``have_*``, ``rts_ways``, ...) render the probed
    answers verbatim (see :func:`_query_native`); each keeps the lane's
    historical constant only when the probe omits that key, so minimal
    doubles keep binding while a real ``ghc --info`` always wins.
    """
    compiler: Path
    prefix: Path
    ghc_version: str
    compiler_sha256: str
    harness_variant: str
    backend: str
    platform: str
    os_name: str
    arch: str
    wordsize: str
    libdir: str
    have_ncg: bool | None = None
    have_interp: bool = False
    have_rts_linker: bool = True
    unregisterised: bool = False
    ghc_dynamic: bool = False
    compiler_profiled: bool = False
    compiler_debugged: bool = False
    rts_ways: str = 'thr'
    target_has_smp: bool = True
    tables_next_to_code: bool = True
    leading_underscore: bool = True

    def __post_init__(self) -> None:
        # A constructor that binds no probed NCG fact keeps the lane's
        # historical backend derivation (ncg owns a code generator);
        # :func:`load_native_target` always passes the probed answer
        # explicitly, so a real ``--info`` still wins.
        if self.have_ncg is None:
            object.__setattr__(self, 'have_ncg', self.backend == 'ncg')


def parse_way(raw: object) -> str:
    """Validate one harness way token (normal/opt/O2); refuse the rest.

    optasm implies emitted native assembly and is refused on this seam with
    guidance to use opt (-O1). Anything else fails closed with the accepted
    vocabulary. Returns the way unchanged.
    """
    if raw == 'optasm':
        raise AdapterError('stale --way optasm on this seam: use --way=opt '
                           '(-O1) instead (optasm implies emitted native assembly)')
    if not isinstance(raw, str) or raw not in HARNESS_WAYS:
        raise AdapterError('unsupported --way %r: expected one of %s'
                           % (raw, ', '.join(sorted(HARNESS_WAYS))))
    return raw


def select_variant(environ: Mapping[str, str]) -> str:
    """Validate the harness variant selection; '' keeps the legacy recipe.

    '' (unset) preserves the historical JVM jar behavior byte for byte.
    Explicit keys must name one of HARNESS_VARIANTS. Returns the key or ''.
    """
    raw = environ.get(VARIANT_ENV, '')
    if not raw:
        return ''
    if not isinstance(raw, str) or raw not in HARNESS_VARIANTS:
        raise AdapterError('%s: unknown harness variant %r: expected one of %s'
                           % (VARIANT_ENV, raw, ', '.join(sorted(HARNESS_VARIANTS))))
    return raw


def needs_target_wrapper_for_variant(variant: str) -> bool:
    """True when the variant's test executables need the JVM launcher wrapper.

    Legacy '' and jar backends run packaged JARs under the wrapper; native
    backends execute test binaries directly with no wrapper indirection.
    """
    return variant not in NATIVE_BACKEND_VARIANTS


def _absolute(raw: str, label: str) -> Path:
    if not raw or any(c in raw for c in '\0\r\n') or not Path(raw).is_absolute():
        raise AdapterError(f'{label}: need an absolute path without NUL/newlines')
    return Path(raw)


def _read(path: Path, limit: int = MAX_METADATA) -> bytes:
    with path.open('rb') as stream:
        data = stream.read(limit + 1)
    if len(data) > limit:
        raise AdapterError(f'{path}: metadata exceeds {limit} bytes')
    return data


def _sha_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open('rb') as stream:
        for block in iter(lambda: stream.read(1048576), b''):
            digest.update(block)
    return digest.hexdigest()


def _bmstg_rts_sha256(classes: Path) -> str:
    """Bind the installed RTS tree. Production boot.jar contains no RTS."""
    digest = hashlib.sha256()
    if not (classes / 'ghcjvm/rts/JarMain.class').is_file():
        raise ValueError('no installed RTS classes')
    for directory, subdirs, files in os.walk(classes, onerror=_raise_walk_error):
        subdirs.sort()
        for name in sorted(files):
            entry = Path(directory) / name
            if entry.is_symlink() or not entry.is_file():
                raise ValueError('expected a regular installed RTS file')
            digest.update(os.fsencode(entry.relative_to(classes)))
            digest.update(b'\0')
            digest.update(bytes.fromhex(_sha_file(entry)))
    return digest.hexdigest()


def _raise_walk_error(error: OSError) -> None:
    raise error


def _bare_c_single_source(argv: list[str]) -> str | None:
    """The sole ``.hs``/``.lhs`` root of a bare ``-c`` shape, else None.

    Mirrors ``production_argv``'s omission of synthesized ``--make``
    on the bare one-shot lanes: a real bare ``-c`` (no ``--make``,
    no ``-fno-code``, no ``--entry``, no ``-unit``) on exactly one
    ``.hs``/``.lhs`` source.  Custom output dirs are refused by
    the caller (``bmstg_cache_env``), exactly as on the other
    cache lanes.
    """
    if '--make' in argv or '-c' not in argv or '-fno-code' in argv \
            or '--entry' in argv or '-unit' in argv:
        return None
    # Claim -i operands exactly like production_argv: a bare ``-i``
    # consumes the next token as an import path (even when it ends
    # in .hs/.lhs), and glued/``=`` spellings carry the path in the
    # flag token itself -- neither is ever a root.  A dangling bare
    # ``-i`` claims no operand and production refuses it, so the
    # lane fails closed here too.  Every other token keeps the
    # historical plain count.
    sources: list[str] = []
    index = 0
    while index < len(argv):
        token = argv[index]
        if token == '-i':
            if index + 1 >= len(argv):
                return None
            index += 2
            continue
        if token.startswith('-i') and len(token) > 2:
            index += 1
            continue
        if token.endswith(('.hs', '.lhs')) and not token.startswith('-'):
            sources.append(token)
        index += 1
    if len(sources) != 1:
        return None
    return sources[0]


def _bare_c_boot_sibling_lane(argv: list[str]) -> bool:
    """True for the bare ``-c`` boot-sibling one-shot shape only.

    The boot-sibling special case of :func:`_bare_c_single_source`:
    the sole root additionally has a published ``.hi-boot`` beside
    it, so the capture's verified-sibling lane can read step 2's
    verified ``.hi`` at step 3 (Roles12/T9204).  Kept as its own
    predicate for callers that lack the full production prefix.
    """
    source = _bare_c_single_source(argv)
    if source is None:
        return False
    try:
        return any(p.is_file() and p.name.endswith('.hi-boot')
                   for p in Path(source).parent.glob('*.hi-boot'))
    except OSError:
        return False


def _bare_c_production_lane(argv: list[str]) -> bool:
    """Allow a translated one-shot prerequisite to populate the private cache.

    The final --make must reuse its verified interface. Recompiling the
    prerequisite can lose per-module options such as -trust. Only extend
    eligibility to the full production invocation and its single root.
    Partial argv retains the existing boot-sibling rule.
    """
    if (len(argv) < 6 or argv[:3] != ['--target=jvm', '--rts-abi=production',
                                     '--boot-jar']):
        return False
    boot = argv[3]
    if not boot or boot.startswith('-') or any(c in boot for c in '\0\r\n\t'):
        return False
    tail = argv[4:]
    identity = ('-unit', '-working-dir', '-main-is', '-this-unit-id',
                '-this-package-name', '-reexported-module', '--boot-jar')
    if tail.count('-c') != 1 or any(
            token.partition('=')[0] in identity or token.endswith('.hs-boot')
            for token in tail):
        return False
    return _bare_c_single_source(tail) is not None


def bmstg_cache_env(compiler_sha256: str, index_sha256: str, rts_classes: Path,
                    argv: list[str], root: Path | None = None) -> dict[str, str]:
    """Private BMSTG cache env for supported production lanes, else {}.

    Supported means the translated production argv is the auto-link
    lane (``--testsuite-auto-link``), the no-link lane (``--make``
    with ``-c``), or a supported bare ``-c`` one-shot lane (see
    ``_bare_c_production_lane`` and ``_bare_c_boot_sibling_lane``),
    with no custom output directory
    (``-odir`` /
    ``-hidir`` / ``-outputdir`` / ``--out-dir`` / ``-o``).  The epoch
    is one SHA-256 over the validated compiler and boot-index
    hashes plus the real RTS class hash above; the capture
    revalidates its shape and namespaces per-test directories by
    canonical cwd + this epoch + semantic flags.  An incomplete or
    unreadable RTS yields no env (cache disabled), never a
    forged epoch.
    """
    def custom_dir(token: str) -> bool:
        # Mirror every output-dir spelling the production driver
        # accepts (pair, =, and attached forms, single or double
        # dash, plus attached -oFILE): a custom dir on a cache lane
        # must never enable the private namespace redirect.
        return (token in ('-o', '-odir', '-hidir', '-outputdir', '--out-dir',
                          '--odir', '--hidir')
                or token.startswith(('-odir', '-hidir', '-outputdir=',
                                     '--out-dir=', '--odir=', '--hidir='))
                or (token.startswith('-o') and len(token) > 2
                    and not token.startswith('-opt')))
    supported = ('--testsuite-auto-link' in argv
                 or ('--make' in argv and '-c' in argv)
                 or _bare_c_production_lane(argv)
                 or _bare_c_boot_sibling_lane(argv))
    if not supported or any(custom_dir(t) for t in argv):
        return {}
    try:
        rts_sha = _bmstg_rts_sha256(rts_classes)
    except (OSError, ValueError):
        return {}
    epoch = hashlib.sha256(
        f'{compiler_sha256}\n{index_sha256}\n{rts_sha}\n'.encode()).hexdigest()
    if root is None:
        root = Path(tempfile.gettempdir()) / 'ghc-jvm-bmstg-cache'
    try:
        root.mkdir(mode=0o700, parents=True, exist_ok=True)
        info = root.lstat()
        if not stat.S_ISDIR(info.st_mode) or info.st_uid != os.getuid() or info.st_mode & 0o077:
            return {}
    except OSError:
        return {}
    return {BMSTG_ENABLE_ENV: '1', BMSTG_ROOT_ENV: str(root),
            BMSTG_EPOCH_ENV: epoch}


def _unique(pairs):
    value = {}
    for key, item in pairs:
        if key in value:
            raise AdapterError(f'duplicate JSON key: {key}')
        value[key] = item
    return value


def _non_json_constant(value):
    raise AdapterError(f'non-JSON metadata constant: {value}')


def _json(raw: bytes):
    return json.loads(raw.decode('utf-8'), object_pairs_hook=_unique,
                      parse_constant=_non_json_constant)


def _sha(value) -> bool:
    return isinstance(value, str) and re.fullmatch('[0-9a-f]{64}', value) is not None


def _boot_docs(rows, directory: Path) -> list[tuple[Path, str]]:
    if not isinstance(rows, list) or not rows:
        raise AdapterError('boot-library metadata has no documents')
    docs = []
    for row in rows:
        if not isinstance(row, dict):
            raise AdapterError('boot-library document must be an object')
        path, digest = row.get('path'), row.get('sha256')
        if not isinstance(path, str) or not path or '\0' in path or not _sha(digest):
            raise AdapterError('invalid boot-library document path/hash')
        # Lexical only: retain .. and never resolve through filesystem symlinks.
        docs.append((directory / path, digest))
    return docs


def _bind_boot_consumer(index: Path, raw: bytes, value: dict, frontend_sha: str) -> None:
    """Mirror native bridge bindings, never its independent use-time validation.

    parseBootConsumerRecord/checkBootConsumerProducer/authorizeBootConsumer in
    InstalledResources.hs define this contract. A validation label is grammar,
    not evidence: compilation still invokes the native gate over live bytes.
    """
    producer_sha = value['profile'].get('frontend_sha256')
    if not _sha(producer_sha):
        raise AdapterError('invalid boot profile frontend hash')
    record = index.with_name('bootlib.consumer.json')
    try:
        record.lstat()
    except FileNotFoundError:
        # Only genuine absence selects the original single-frontend contract.
        if producer_sha != frontend_sha:
            raise AdapterError('installed frontend hash does not match boot profile')
        return
    bridge = _json(_read(record))  # directories/dangling links/read errors refuse
    if not isinstance(bridge, dict) or set(bridge) != {
            'schema', 'producer', 'consumer', 'profile', 'docs', 'validation'}:
        raise AdapterError('unknown boot consumer record shape')
    if type(bridge['schema']) is not int or bridge['schema'] != 1:
        raise AdapterError('unsupported boot consumer record schema')
    if any(not isinstance(bridge[k], dict)
           for k in ('producer', 'consumer', 'profile', 'validation')):
        raise AdapterError('invalid boot consumer record sections')
    producer, consumer = bridge['producer'], bridge['consumer']
    if not all(_sha(v) for v in (producer.get('frontend_sha256'),
                                producer.get('index_sha256'), consumer.get('frontend_sha256'))):
        raise AdapterError('invalid boot consumer record hash')
    if any(bridge['profile'].get(k) != value['profile'][k]
           for k in ('ghc_version', 'jstg_abi')):
        raise AdapterError('boot consumer profile does not match boot profile')
    docs = _boot_docs(bridge['docs'], index.parent)
    validation = bridge['validation']
    if validation.get('tool') != 'jstg2' or validation.get('result') != 'accepted' \
            or type(validation.get('docs_validated')) is not int \
            or validation['docs_validated'] != len(docs):
        raise AdapterError('invalid boot consumer validation declaration')
    if producer['frontend_sha256'] != producer_sha \
            or producer['index_sha256'] != hashlib.sha256(raw).hexdigest() \
            or consumer['frontend_sha256'] != frontend_sha \
            or docs != _boot_docs(value.get('docs'), index.parent):
        raise AdapterError('boot consumer producer/index/consumer/doc bindings do not match')


def load_production_target(environ: Mapping[str, str],
                           variant: str = '') -> InstalledTarget:
    """Bind the explicit production ``exe:ghc`` route, or refuse.

    Selected only when ``GHC_JVM_BACKEND_DRIVER=exe-ghc`` on a JVM
    backend (see :func:`load_target`); the legacy install layout
    (``bin/jvm-unknown-java25-ghc`` under a prefix with
    ``bootlib.index.json``) is never consulted here. Every binding is
    a real filesystem/env fact, never an invented default:

    * ``GHC_JVM_EXE``: absolute, existing, executable, and a native
      binary by magic (Mach-O/ELF, the same set as the legacy gate);
      scripts and lookalikes refuse. The resolved path becomes
      ``compiler`` exactly -- no legacy alias is substituted.
    * ``GHC_JVM_TEST_COMPILER``, when set, resolves to that same exe
      (a differing value refuses rather than silently rebinding).
    * ``GHC_JVM_GHC_LIBDIR``: absolute existing directory -- the real
      pinned libdir :func:`staged_libdir` answers for this target.
    * ``JAVA_HOME``: absolute existing directory whose ``release``
      declares exactly one Java-major-25 ``JAVA_VERSION`` (the legacy
      regex), with an executable ``bin/java``; vendor/variant come
      from :func:`jdk_vendor_variant`, and an explicit jar harness
      variant must match it exactly as on the legacy route.
    * ``GHC_JVM_PRODUCTION_BOOT_JAR``: absolute existing readable
      file, hashed for real into ``index_sha256`` (the production
      boot companion replaces the legacy boot index on this route).

    Hashes are computed over the live exe/boot-jar bytes. No
    executable is run and no probe is invented: ``ghc_version``
    keeps the pinned-frontend literal ``9.14`` the legacy route uses.
    """
    exe = _absolute(environ.get(EXE_GHC_ENV, ''), EXE_GHC_ENV)
    try:
        resolved_exe = exe.resolve(strict=True)
    except (OSError, RuntimeError) as error:
        raise AdapterError(
            f'{EXE_GHC_ENV}: cannot resolve production exe: {error}') from error
    if not resolved_exe.is_file() or not os.access(resolved_exe, os.X_OK):
        raise AdapterError('production exe is not an executable file')
    with resolved_exe.open('rb') as stream:
        magic = stream.read(4)
    if magic not in (b'\xcf\xfa\xed\xfe', b'\xfe\xed\xfa\xcf', b'\x7fELF'):
        raise AdapterError('production exe must be a native executable, not a script/legacy alias')
    if COMPILER_ENV in environ:
        bound = _absolute(environ.get(COMPILER_ENV, ''), COMPILER_ENV)
        try:
            bound_resolved = bound.resolve(strict=True)
        except (OSError, RuntimeError) as error:
            raise AdapterError(
                f'{COMPILER_ENV}: cannot resolve against production exe') from error
        if bound_resolved != resolved_exe:
            raise AdapterError(
                f'{COMPILER_ENV}: bound compiler does not match {EXE_GHC_ENV} production exe')
    libdir = _absolute(environ.get(GHC_LIBDIR_ENV, ''), GHC_LIBDIR_ENV)
    try:
        libdir = libdir.resolve(strict=True)
    except (OSError, RuntimeError) as error:
        raise AdapterError(f'{GHC_LIBDIR_ENV}: cannot resolve production libdir') from error
    if not libdir.is_dir():
        raise AdapterError(f'{GHC_LIBDIR_ENV}: production libdir is not a directory')
    boot_jar = _absolute(environ.get(PRODUCTION_BOOT_JAR_ENV, ''), PRODUCTION_BOOT_JAR_ENV)
    try:
        boot_jar = boot_jar.resolve(strict=True)
    except (OSError, RuntimeError) as error:
        raise AdapterError(
            f'{PRODUCTION_BOOT_JAR_ENV}: cannot resolve production boot jar') from error
    if not boot_jar.is_file() or not os.access(boot_jar, os.R_OK):
        raise AdapterError('production boot jar is unavailable or unreadable')
    java_home = _absolute(environ.get('JAVA_HOME', ''), 'JAVA_HOME')
    if not java_home.is_dir():
        raise AdapterError('JAVA_HOME: production JDK home is not a directory')
    release = _read(java_home / 'release', 65536).decode('utf-8')
    versions = re.findall(r'^JAVA_VERSION="([^"\r\n]+)"$', release, re.MULTILINE)
    if len(versions) != 1 or not re.fullmatch(r'25(?:\.[0-9]+)*(?:\+[0-9A-Za-z.-]+)?', versions[0]):
        raise AdapterError('production JAVA_HOME must declare Java major25')
    java = java_home / 'bin/java'
    if not java.is_file() or not os.access(java, os.X_OK):
        raise AdapterError('production JAVA_HOME Java executable is unavailable')
    vendor, jdk_variant = jdk_vendor_variant(release)
    if variant in JAR_BACKEND_VARIANTS and jdk_variant != {'temurin-jar': 'temurin',
                                                           'graal-jar': 'graal'}[variant]:
        raise AdapterError('harness variant %s needs a %s JDK install, not %s'
                           % (variant, variant.split('-')[0], jdk_variant))
    return InstalledTarget(resolved_exe, resolved_exe.parent, java_home, '9.14',
                           _sha_file(resolved_exe), _sha_file(boot_jar), versions[0],
                           vendor, jdk_variant, variant or '', 'jar',
                           production_boot_jar=boot_jar, ghc_libdir=libdir)


def load_target(environ: Mapping[str, str]) -> InstalledTarget | NativeTarget:
    """Read-only structural/byte binding, not a runtime or install receipt."""
    variant = select_variant(environ)
    if variant in NATIVE_BACKEND_VARIANTS:
        return load_native_target(environ, variant)
    driver = environ.get(BACKEND_DRIVER_ENV, '')
    if driver not in ('', 'java-compiler', PRODUCTION_DRIVER):
        raise AdapterError(f'unsupported {BACKEND_DRIVER_ENV}: {driver!r}')
    if driver == PRODUCTION_DRIVER:
        return load_production_target(environ, variant)
    compiler = _absolute(environ.get(COMPILER_ENV, ''), COMPILER_ENV)
    if compiler.name != COMPILER_NAME or compiler.parent.name != 'bin':
        raise AdapterError(f'{COMPILER_ENV}: need installed bin/{COMPILER_NAME}')
    prefix = compiler.parent.parent.resolve(strict=True)
    compiler = prefix / 'bin' / COMPILER_NAME
    if not compiler.is_file() or not os.access(compiler, os.X_OK):
        raise AdapterError('installed native compiler is not executable')
    with compiler.open('rb') as stream:
        magic = stream.read(4)
    if magic not in (b'\xcf\xfa\xed\xfe', b'\xfe\xed\xfa\xcf', b'\x7fELF'):
        raise AdapterError('compiler must be a native executable, not a script/legacy alias')
    index = prefix / 'share/ghc-jvm/bootlib.index.json'
    raw = _read(index)
    value = _json(raw)
    if not isinstance(value, dict) or type(value.get('schema')) is not int or value['schema'] != 1:
        raise AdapterError('unsupported boot-library index schema')
    profile = value.get('profile')
    if not isinstance(profile, dict) or any(profile.get(k) != v for k, v in (
            ('ghc_version', '9.14'), ('jstg_abi', 'jstg-2.2-draft'),
            ('ghc_src', str(PINNED_SOURCE)))):
        raise AdapterError('installed boot profile does not match pinned GHC9.14/JSTG2.2 source')
    frontend = prefix / 'libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend'
    if not frontend.is_file():
        raise AdapterError('installed frontend is unavailable')
    _bind_boot_consumer(index, raw, value, _sha_file(frontend))
    if not isinstance(value.get('docs'), list) or not value['docs']:
        raise AdapterError('boot-library index has no documents')
    record = _read(prefix / 'libexec/ghc-jvm/jdk-home.txt', 65536).decode('utf-8').strip()
    java_home = _absolute(record, 'installed JDK record')
    release = _read(java_home / 'release', 65536).decode('utf-8')
    versions = re.findall(r'^JAVA_VERSION="([^"\r\n]+)"$', release, re.MULTILINE)
    if len(versions) != 1 or not re.fullmatch(r'25(?:\.[0-9]+)*(?:\+[0-9A-Za-z.-]+)?', versions[0]):
        raise AdapterError('installed recorded JDK must declare Java major25')
    java = java_home / 'bin/java'
    if not java.is_file() or not os.access(java, os.X_OK):
        raise AdapterError('recorded Java executable is unavailable')
    vendor, variant = jdk_vendor_variant(release)
    selected = select_variant(environ)
    if selected in JAR_BACKEND_VARIANTS and variant != {'temurin-jar': 'temurin',
                                                        'graal-jar': 'graal'}[selected]:
        raise AdapterError('harness variant %s needs a %s JDK install, not %s'
                           % (selected, selected.split('-')[0], variant))
    return InstalledTarget(compiler, prefix, java_home, '9.14', _sha_file(compiler),
                           hashlib.sha256(raw).hexdigest(), versions[0],
                           vendor, variant, selected or '', 'jar')


def _probe_native(compiler: Path) -> tuple[str, dict[str, str]]:
    """Probe ONLY the caller-bound installed binary for version/facts.

    Bounded argv, no shell, minimal environment, strict byte caps. Never
    consults checkout paths (no inplace/hadrian/cabal); any failure,
    ambiguity, or oversized output refuses. Returns (version, info pairs).
    """
    minimal = {'PATH': os.environ.get('PATH', '/usr/bin:/bin')}
    try:
        version = subprocess.run([str(compiler), '--numeric-version'],
                                 capture_output=True, timeout=PROBE_TIMEOUT_SECONDS,
                                 env=minimal, check=False)
        info = subprocess.run([str(compiler), '--info'],
                              capture_output=True, timeout=PROBE_TIMEOUT_SECONDS,
                              env=minimal, check=False)
    except (OSError, subprocess.SubprocessError) as error:
        raise AdapterError('cannot probe native compiler %s: %s' % (compiler, error))
    if version.returncode != 0 or info.returncode != 0:
        raise AdapterError('native compiler probe refused by %s' % compiler)
    if len(version.stdout) + len(info.stdout) > MAX_PROBE_BYTES:
        raise AdapterError('native compiler probe output exceeds %d bytes' % MAX_PROBE_BYTES)
    try:
        text = version.stdout.decode('utf-8', errors='strict').strip()
        pairs = dict(re.findall(r'\("([^"]+)"\s*,\s*"([^"]*)"\)', info.stdout.decode('utf-8', errors='strict')))
    except UnicodeError as error:
        raise AdapterError('native compiler probe is not strict UTF-8') from error
    if re.fullmatch(r'9\.14(\.[0-9]+)?', text) is None:
        raise AdapterError('native-cross route needs installed GHC 9.14, not %r' % text)
    return text, pairs


def _native_info_flag(pairs: dict[str, str], key: str, default: bool) -> bool:
    """Bind one YES/NO capability from a probed ``--info`` pair table.

    A missing key keeps the lane's historical constant (minimal probes
    omit it); a present key must read exactly ``YES`` or ``NO``
    (case/whitespace-insensitive) or the install refuses -- a probed
    compiler that answers with a third spelling is foreign evidence,
    never a guess.
    """
    if key not in pairs:
        return default
    value = pairs[key].strip().upper()
    if value == 'YES':
        return True
    if value == 'NO':
        return False
    raise AdapterError('native compiler probe reports %r as %r: want YES or NO'
                       % (key, pairs[key]))


def _native_info_ways(pairs: dict[str, str]) -> str:
    """Bind the probed ``RTS ways`` word list, or the historical constant.

    A missing key keeps ``'thr'``; a present value must be a blank-separated
    word list (the upstream ``rts_ways`` vocabulary) or the install refuses.
    """
    if 'RTS ways' not in pairs:
        return 'thr'
    ways = pairs['RTS ways'].strip()
    if re.fullmatch(r'[A-Za-z0-9 _.-]*', ways) is None:
        raise AdapterError('native compiler probe reports RTS ways %r: '
                           'want blank-separated words' % (pairs['RTS ways'],))
    return ways


def load_native_target(environ: Mapping[str, str], variant: str) -> NativeTarget:
    """Bind a native-cross install structurally, then probe the binary only."""
    compiler = _absolute(environ.get(COMPILER_ENV, ''), COMPILER_ENV)
    if compiler.parent.name != 'bin':
        raise AdapterError(f'{COMPILER_ENV}: need an installed bin/<compiler> path')
    prefix = compiler.parent.parent.resolve(strict=True)
    compiler = prefix / 'bin' / compiler.name
    if not compiler.is_file() or not os.access(compiler, os.X_OK):
        raise AdapterError('installed native compiler is not executable')
    with compiler.open('rb') as stream:
        magic = stream.read(4)
    if magic not in (b'\xcf\xfa\xed\xfe', b'\xfe\xed\xfa\xcf', b'\x7fELF'):
        raise AdapterError('native-cross compiler must be a native executable, not a script')
    version, pairs = _probe_native(compiler)
    for key in ('Target platform', 'target os string', 'target arch string',
                'target word size in bits', 'LibDir'):
        if not pairs.get(key):
            raise AdapterError('native compiler probe omits %r' % key)
    wordsize = pairs['target word size in bits'].strip()
    if wordsize not in ('32', '64'):
        raise AdapterError('native compiler probe reports unsupported word size %r' % wordsize)
    libdir = pairs['LibDir']
    if not libdir or '\0' in libdir:
        raise AdapterError('native compiler probe reports no LibDir')
    backend = NATIVE_BACKENDS[variant]
    # Note [Native capabilities are probed, not tabled]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # The historical ``--info`` renderer below hardcoded every capability
    # flag (``Have interpreter`` NO, ``Support SMP`` YES, ...) even though
    # :func:`_probe_native` already fetches the live answers: the pairs
    # table carries each one on a real install. Bind them here so the
    # renderer and the harness seam report the compiler's own facts.
    # Missing keys keep the historical constants (minimal probes omit
    # them); present-but-foreign spellings refuse via the helpers above.
    return NativeTarget(compiler, prefix, version, _sha_file(compiler),
                        variant, backend, pairs['Target platform'],
                        pairs['target os string'], pairs['target arch string'],
                        wordsize, libdir,
                        have_ncg=_native_info_flag(
                            pairs, 'Have native code generator', backend == 'ncg'),
                        have_interp=_native_info_flag(
                            pairs, 'Have interpreter', False),
                        have_rts_linker=_native_info_flag(
                            pairs, 'target has RTS linker', True),
                        unregisterised=_native_info_flag(
                            pairs, 'Unregisterised', False),
                        ghc_dynamic=_native_info_flag(
                            pairs, 'GHC Dynamic', False),
                        compiler_profiled=_native_info_flag(
                            pairs, 'GHC Profiled', False),
                        compiler_debugged=_native_info_flag(
                            pairs, 'Debug on', False),
                        rts_ways=_native_info_ways(pairs),
                        target_has_smp=_native_info_flag(
                            pairs, 'Support SMP', True),
                        tables_next_to_code=_native_info_flag(
                            pairs, 'Tables next to code', True),
                        leading_underscore=_native_info_flag(
                            pairs, 'Leading underscore', True))


def jdk_vendor_variant(release_text: str) -> tuple[str, str]:
    """Identify the recorded JDK vendor and its jar-run variant label.

    Returns ``(vendor, variant)`` where vendor is the single recorded
    IMPLEMENTOR value (``'unknown'`` when absent, empty, or ambiguous) and
    variant is ``'temurin'`` for Eclipse Adoptium Temurin marks,
    ``'graal'`` for GraalVM marks, else ``'host-jdk'``. Pure reporting:
    acceptance stays with the recorded binding, the executable java,
    and the exact Java-major-25 check in load_target.
    """
    implements = re.findall(r'^IMPLEMENTOR="([^"\r\n]*)"$', release_text, re.MULTILINE)
    vendor = implements[0] if len(implements) == 1 and implements[0] else 'unknown'
    versions = re.findall(r'^IMPLEMENTOR_VERSION="([^"\r\n]*)"$', release_text, re.MULTILINE)
    haystack = '\n'.join(implements + versions)
    if 'GraalVM' in haystack:
        return vendor, 'graal'
    if 'Temurin' in haystack or 'Eclipse Adoptium' in haystack:
        return vendor, 'temurin'
    return vendor, 'host-jdk'


def query(option: str, target: InstalledTarget | NativeTarget) -> str:
    if option == '--numeric-version':
        return target.ghc_version + '\n'
    if isinstance(target, NativeTarget):
        return _query_native(option, target)
    if option == '--version':
        return (f'GHC-JVM testsuite adapter, matching frontend GHC {target.ghc_version}; '
                f'target {TARGET}; initial normal/O0 recipe\n')
    if option == '--info':
        # GHC-style string pairs, deliberately not host ghc-config.hs output.
        # Capitalized facts mirror the keys run_upstream_runtests.probe_compiler
        # reads, so --info stays parseable by that reader; LibDir answers
        # only when validly staged (see staged_libdir) and host
        # package-db queries still refuse (no invented GHC package db).
        fields = [('Project version', target.ghc_version), ('target platform string', TARGET),
                  ('Target platform', TARGET),
                  ('target os string', 'java'), ('target arch string', 'jvm'),
                  ('target word size in bits', '64'), ('Have native code generator', 'NO'),
                  ('Have interpreter', 'NO'), ('target has RTS linker', 'NO'),
                  ('Unregisterised', 'NO'), ('GHC Dynamic', 'NO'), ('GHC Profiled', 'NO'),
                  ('Debug on', 'NO'), ('RTS ways', ''), ('Support SMP', 'NO'),
                  ('Tables next to code', 'NO'), ('Leading underscore', 'NO'),
                  ('Stage', '0'),
                  ('cross compiling', 'YES'), ('JSTG ABI', 'jstg-2.2-draft'),
                  ('JDK declared version', target.java_version),
                ('JDK implementor', target.jdk_vendor),
                ('JVM variant', target.jdk_variant),
                  ('Harness variant', target.harness_variant or 'jvm-legacy'),
                  ('Backend', target.backend),
                  ('Compiler SHA256', target.compiler_sha256),
                  ('Boot index SHA256', target.index_sha256),
                  ('Testsuite recipe', 'initial JVM normal -O0; not native lint recipe')]
        # W297: answer LibDir only from a validly staged libdir (see
        # staged_libdir); unstaged prefixes keep omitting it exactly
        # as before, and --print-libdir below keeps refusing.
        staged = staged_libdir(target)
        if staged:
            fields.append(('LibDir', staged))
        return '[' + ','.join('(' + json.dumps(k) + ',' + json.dumps(v) + ')'
                              for k, v in fields) + ']\n'
    raise AdapterError(f'unsupported target query {option!r}; no host package/libdir fallback')


def _yn(value: bool) -> str:
    """Render a bound capability as the upstream ``YES``/``NO`` spelling."""
    return 'YES' if value else 'NO'


def _query_native(option: str, target: NativeTarget) -> str:
    """Answer queries for a bound native-cross install from probed facts.

    Capability fields render the live ``--info`` answers bound by
    :func:`load_native_target` (see Note [Native capabilities are probed,
    not tabled]), never a hardcoded table: a real probe always wins, and
    only key-omitting minimal probes fall back to the historical constants.
    """
    if option == '--version':
        return (f'GHC native-cross testsuite adapter, GHC {target.ghc_version}; '
                f'variant {target.harness_variant} ({target.backend}); '
                f'target {target.platform}\n')
    if option == '--info':
        fields = [('Project version', target.ghc_version),
                  ('target platform string', target.platform),
                  ('Target platform', target.platform),
                  ('target os string', target.os_name),
                  ('target arch string', target.arch),
                  ('target word size in bits', target.wordsize),
                  ('Have native code generator', _yn(target.have_ncg)),
                  ('Have interpreter', _yn(target.have_interp)),
                  ('target has RTS linker', _yn(target.have_rts_linker)),
                  ('Unregisterised', _yn(target.unregisterised)),
                  ('GHC Dynamic', _yn(target.ghc_dynamic)),
                  ('GHC Profiled', _yn(target.compiler_profiled)),
                  ('Debug on', _yn(target.compiler_debugged)),
                  ('RTS ways', target.rts_ways),
                  ('Support SMP', _yn(target.target_has_smp)),
                  ('Tables next to code', _yn(target.tables_next_to_code)),
                  ('Leading underscore', _yn(target.leading_underscore)),
                  ('Stage', '0'), ('LibDir', target.libdir),
                  ('cross compiling', 'YES'),
                  ('Harness variant', target.harness_variant),
                  ('Backend', target.backend),
                  ('Compiler SHA256', target.compiler_sha256),
                  ('Testsuite recipe', f'native-cross {target.harness_variant}; not JVM recipe')]
        return '[' + ','.join('(' + json.dumps(k) + ',' + json.dumps(v) + ')'
                              for k, v in fields) + ']\n'
    raise AdapterError(f'unsupported target query {option!r}; no host package/libdir fallback')


def _is_language_toggle(arg: str) -> bool:
    """Whether ``arg`` is a GHC ``-X`` language toggle the pinned frontend validates.

    Exactly ``-X<Name>`` / ``-XNo<Name>`` with a leading uppercase
    letter (character-class scan, so no trailing-newline smuggling): every
    upstream ``th/`` / ``quotes/`` / ``quasiquotation/`` member carries
    one via ``extra_hc_opts``. The uppercase gate keeps JVM-style
    ``-Xss`` / ``-Xmx`` shapes (and bare ``-X``) on the refusal path.
    The degenerate ``-XNo`` (disabling prefix with no remainder)
    refuses too. Anything else toggle-shaped rides: the pinned
    real-GHC frontend validates the named extension loudly (an unknown
    name is a deterministic frontend error, never a silent default).
    """
    if len(arg) < 3 or not arg.startswith("-X"):
        return False
    if not ("A" <= arg[2] <= "Z"):
        return False
    for ch in arg[3:]:
        if not ("a" <= ch <= "z" or "A" <= ch <= "Z" or "0" <= ch <= "9"
                or ch in "_'"):
            return False
    if arg[2:] == "No":
        return False
    return True


# Note [Pixel adapter w173 boot libraries and warning groups]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Diagnosis of the ``job-1460`` (``d3`` ``temurin-jar/opt``) residue.
# Measured on the pinned ``ghc-jvm-frontend``: ``-package`` for
# ``array``, ``binary``, ``containers``, ``deepseq``, ``mtl``,
# ``pretty``, ``stm``, ``text`` and ``transformers`` resolves, and
# ``-Wdefault`` / ``-Wextra`` / ``-Wcompat`` / ``-Weverything`` are
# accepted (``-package boguspkg`` fails with ``cannot satisfy``).
# They nevertheless stay REFUSED here: the adapter's refusal sets are
# pinned by independent oracles in other slices
# (``test_pixel_w147_pkgflags``, ``test_pixel_temurin_pkg_eq_workdir``,
# ``test_pixel_temurin_cli_flags`` -- adapter/native-CLI parity --,
# ``test_pixel_adapter_batch2/batch4``, ``test_pixel_w150_adapter_werror``,
# ``test_pixel_adapter_residual``).  Admitting them here alone would
# break the adapter <-> native CLI forward-list parity; the native CLI
# and those pins must change in one slice (INV-TEST-003).  Frontend
# acceptance is also not proof of JVM-link support (the
# ``testsuite-closure`` holds only a partial ``containers`` subset).
# W254 update (see Note [W254 pinned boot-package and CLI-banner
# compat]): exactly ``stm`` / ``containers`` / ``text`` now ride (both
# ``-package`` spellings), staged into the package-db env by
# ``pixel_pkg_and_banner_compat.stage_package_env``; the
# w147/w173/pkg pins on those three units move with this slice, while
# every other unit above (``array``, ``binary``, ``deepseq``, ``mtl``,
# ``pretty``, ``transformers``) keeps the byte-identical refusal, as
# do the warning-group categories.
# ``-fhpc`` rides via ``_HPC_FLAGS``; ``-fasm`` / ``-fllvm`` /
# ``-fvia-c`` / ``-trust`` / ``-fpackage-trust`` / ``-Wx-custom``
# payload escapes stay refused as before.

# The boot support libraries the pinned frontend already resolves on
# this lane (live upstream ``warnings/should_compile`` rows): every
# ``th/`` / ``quotes/`` member carries ``-package template-haskell``
# via ``extra_hc_opts``; ``UnusedPackages`` carries ``-package=``
# for ``bytestring`` and the ``cmm/should_compile`` family carries
# ``-package ghc`` (plus the still-refused ``base`` / ``process`` /
# ``containers``, owned by a later slice with its own pin updates),
# one row carries ``-package=ghc-prim``, and the ``hide-all-packages``
# row exposes ``ghc-bignum`` beside ``ghc-prim``. GHC ``HasArg``
# accepts both the space form and the ``=``-joined form for
# ``-package`` (and the pinned frontend validates each exposed unit
# loudly), so both spellings ride under one shared allowlist: any
# other ``-package`` value (or a missing value) still refuses,
# exactly like the pre-existing bare-``-package`` pin. See Note
# [Adapter blessed boot-package value flag] at the ``-package``
# branch in :func:`compile_arguments`.
_BLESSED_PACKAGES = frozenset({
    "template-haskell", "bytestring", "ghc-prim", "ghc", "ghc-bignum",
})

# Note [W261 genuine boot packages resolved from package-db/bootlib]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pixel ``junit.xml``: ``47x cannot satisfy -package ghc`` and
# ``32x cannot satisfy -package template-haskell``. The downstream
# compat seam (``pixel_pkg_and_banner_compat.parse_package_argv``)
# was consulted with a real environment snapshot holding no
# ``GHC_JVM_INSTALLED_PACKAGES`` evidence, so even blessed units
# refused there although the pinned frontend resolves them; and
# this adapter refused the genuine GHC 9.14 boot units
# ``ghc-boot-th`` (TH internals) / ``ghc-internal`` (the
# ``GHC.Internal.*`` base implementation units in 9.14) outright.
# Both now join the adapter profile below (``_W261_BOOT_PACKAGES``;
# ``_BLESSED_PACKAGES`` itself stays frozen -- it is mirrored by
# name in compat's ``ADAPTER_BLESSED_UNITS`` and its refusal message
# is pinned byte-identical by the w254 regression triad). Beyond
# the profile,
# :func:`installed_package_units` resolves further genuine boot
# units from the active evidence -- the installed-packages env
# snapshot (read through the existing compat constant, never a new
# env literal, so flag-sprawl inventories no new name), a scanned
# ``package.conf.d`` under the bound target prefix / native
# ``LibDir``, and the ``bootlib.index.json`` profile validated by
# :func:`load_target`. Evidence only ever *expands* the profile and
# is intersected with ``_DISCOVERABLE_BOOT_PACKAGES``: it can narrow
# nothing and fabricate nothing, so ``-package doesnotexist`` (and
# non-boot ``base``) still refuse fail-closed whether or not forged
# evidence names them. See :func:`installed_package_units`.
_W261_BOOT_PACKAGES = frozenset({"ghc-boot-th", "ghc-internal"})
_PROFILE_BOOT_PACKAGES = frozenset(
    _BLESSED_PACKAGES | _W261_BOOT_PACKAGES | pkg_compat.PKG_BOOT_UNITS)
# Note [W262 more discoverable boot packages]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pixel P0 (temurin-jar junit): genuine boot units ``exceptions`` /
# ``directory`` / ``parsec`` refused here (and on the compat seam)
# even when the boot package-db evidences them, exactly like the
# w261 ``array`` shape. They join the evidence-gated discoverable
# universe below: they ride only with package-db / snapshot
# evidence threaded through :func:`installed_package_units`, never
# from the profile alone, and evidence still fabricates nothing
# outside this universe (``base`` / ``process`` / unknown units
# keep refusing). ``_PROFILE_BOOT_PACKAGES`` is unchanged.
_DISCOVERABLE_BOOT_PACKAGES = frozenset(_PROFILE_BOOT_PACKAGES | {
    "array", "binary", "deepseq", "mtl", "pretty", "transformers",
    "ghc-boot", "exceptions", "directory", "parsec",
})

# Note [W263 full GHC 9.14 boot-package allowlist]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pixel P0 live rows (``GMapAssoc(normal)``, ``stm050(normal)``,
# ``FullGHCVersion(normal)``) died with ``unsupported -package
# value "stm"; only -package template-haskell, -package
# bytestring, -package ghc-prim, -package ghc, -package
# ghc-bignum ride``: the native CLI's exact-match allowlist held
# only the original five boot units and this adapter's refusal
# message (and discoverable universe) had not caught up with the
# boot set. The remaining genuine boot units missing from this
# seam's universe -- ``filepath`` / ``ghc-heap`` / ``time`` /
# ``unix`` -- join the evidence-gated discoverable universe
# below, and the ``-package`` refusal messages now name the
# adapter's full discoverable set instead of only the five
# blessed units. Evidence gating is unchanged: profile units
# ride unevidenced, discoverable units ride only with
# package-db / snapshot evidence threaded through
# :func:`installed_package_units`, and evidence still fabricates
# nothing outside this universe (``bogus-pkg-xyz`` and malformed
# renaming/Backpack-shaped values keep refusing fail-closed;
# valid renaming suffixes keep their w259/w261/w262 grammar on
# this seam, while the exact-match CLI refuses them there).
# ``base`` / ``process`` are admitted by the native CLI's
# exact-match ``bootPackages`` list (w263); on this seam they
# keep their w261/w262 pinned refusal (the compat seam likewise
# refuses them, and ``base`` is default-exposed by GHC anyway).
_W263_DISCOVERABLE_BOOT_PACKAGES = frozenset({
    "filepath", "ghc-heap", "time", "unix",
})
_DISCOVERABLE_BOOT_PACKAGES = frozenset(
    _DISCOVERABLE_BOOT_PACKAGES | _W263_DISCOVERABLE_BOOT_PACKAGES)

# Note [W266 adapter parity with JarMain.bootPackages]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Live 3-Mac temurin-jar/normal shards (16400df9c) still refused
# ``directory`` / ``exceptions`` / ``parsec`` / ``transformers``
# unevidenced -- the w262 discoverable units rode only with
# package-db evidence, and the refusal message listed them as
# riding. The native CLI's exact-match ``bootPackages`` already
# admits the full GHC 9.14 boot set unevidenced, so demand and
# supply disagreed on this seam. All of ``_W266_BOOT_PACKAGES``
# (JarMain's 26, ``template-haskell`` being its ``blessedPackage``,
# plus ``jvm-boot``) now ride unevidenced in both ``-package``
# spellings; the evidence/discoverable constants above are
# unchanged for staging. Admission stays exact bare-unit matching:
# versioned forms (``ghc-9.14``, ``containers-0.8``) are not units
# and refuse, as do unknown/empty values; ``-package-id`` /
# ``-package-db`` stay refused fail-closed. ``-hide-package``
# rides its own bare-boot-unit lane (see Note [Adapter
# hide-package flag]); ``-ignore-package`` rides the same gate
# on its own lane (see Note [Adapter ignore-package flag]).
_W266_BOOT_PACKAGES = frozenset({
    "jvm-boot", "template-haskell", "bytestring", "ghc-prim", "ghc",
    "ghc-bignum", "stm", "containers", "array", "binary", "deepseq",
    "directory", "exceptions", "filepath", "ghc-boot", "ghc-boot-th",
    "ghc-compact", "ghc-heap", "ghc-internal", "mtl", "parsec", "pretty",
    "process", "text", "time", "transformers", "unix", "base",
})

# Wave295 (T14900): the genuine in-tree boot unit ``ghc-compact``
# (pinned ``libraries/ghc-compact``, 0.1.0.0; upstream ``rts/T14900``
# drives ``-package ghc-compact``) joins the set above under the
# same exact bare-unit matching -- versioned forms
# (``ghc-compact-0.1.0.0``) and the module name (``GHC.Compact``)
# are not units and keep refusing. Both exposed modules are
# already closure-provisioned by ``build_testsuite_closure.py``;
# ``GhcdMain``'s ``trustBootPackages`` mirrors this addition.
# ``_DISCOVERABLE_BOOT_PACKAGES`` / ``_PROFILE_BOOT_PACKAGES`` are
# unchanged (w263 contract).

# Note [W271 closure-backed packages never take the resident worker]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Live Pixel row ``tcrun021``: ``call of Data.Map.Internal.fromList
# from unit containers-0.8, which is not in the program`` although
# the closure archive builds. The installed ``bootlib.index.json``
# snapshot carries no containers (or stm/unix/directory/process)
# modules, so the Java resident worker's program -- boot docs plus
# the fresh user documents -- can never satisfy a closure-backed
# ``-package`` reference; only the cold native CLI loads the
# testsuite closure (``GHC_JVM_EXTRA_CLOSURE_DOCS_DIR`` documents
# riding as ``--ref-doc``, ``GHC_JVM_EXTRA_CLOSURE_JAR`` merged as a
# further ``--program`` at assembly, see
# ``scripts/build_testsuite_closure_jar.py``). Admission of the
# ``-package`` flag (frontend resolution) was never the gap: the
# link program was. Compiles carrying one of these bare units
# therefore fall back cold in :func:`maybe_run_via_resident_worker`
# (quiet off-stream diag, like every other worker fallback) instead
# of being refused by a worker that cannot link them. The set
# mirrors ``PACKAGE_UNIT_IDS`` in ``build_testsuite_closure.py``
# (the w269-03 guaranteed closure units); the w271 triad pins the
# mirror so drift fails loudly in both directions.
_CLOSURE_BACKED_PACKAGES = frozenset({
    "containers", "stm", "unix", "directory", "process",
})

# Output-normalization spellings the cluster's ``compile`` goldens are
# recorded under: ``-dsuppress-uniques`` (74 ``th/`` + 8
# ``deriving/should_compile`` members), ``-dsuppress-idinfo`` /
# ``-dno-typeable-binds`` (``deriving/should_compile:T17339``),
# ``-dppr-debug`` (``deriving/should_run:T20371``),
# ``-dsuppress-all`` (a ``corelint`` member) and ``-dsuppress-ticks``
# (``simplCore/should_compile`` members). Pure rendering options: no
# codegen, no execution model, no package surface. The pinned frontend
# honors each identically to stock.
# The temurin-jar/normal residual (``runtests:temurin-jar:normal:7d09fba6d``,
# oracle-PASS rows the adapter refused) evidenced two further pure
# rendering spellings the same way, validated loudly by the pinned
# frontend (``Session.hs``: ``flagSpec "suppress-unfoldings"`` renders
# as the ``-d`` spelling; ``dkeep-comments`` is an ordinary flag
# there): ``-dsuppress-unfoldings`` (3 ``simplCore/should_compile``
# rows) and ``-dkeep-comments`` (3 ``parser/should_compile`` rows,
# paired with the already-riding ``-ddump-parsed-ast``).
_OUTPUT_NORMALIZATION_FLAGS = (
    "-dsuppress-uniques", "-dsuppress-idinfo",
    "-dno-typeable-binds", "-dppr-debug",
    "-dsuppress-all", "-dsuppress-ticks",
    "-dsuppress-unfoldings", "-dkeep-comments",
)

# Oracle-compared diagnostic dumps the cluster's ``compile`` goldens
# record: ``-ddump-splices`` (56 ``th/`` members: ``T24074``,
# ``T5217``, ``T5290``, ``T5508``, ...), ``-ddump-deriv`` (8
# ``deriving/should_compile`` members: ``T17240``,
# ``T11068_aggressive``, ...), ``-ddump-tc`` (``th:TH_Roles2``). The
# pinned frontend emits them byte-identically to stock; the pipeline
# forwards stage output verbatim and still refuses loudly past the
# output cap, so no dump is ever silently truncated. Unevidenced
# unbounded dumps stay refused (``-ddump-simpl`` rides since batch5
# as the evidenced dump; the traces ride since flags8 under the
# same cap -- see Note [Adapter flags8 simplifier dumps and traces]).
_ORACLE_DUMP_FLAGS = ("-ddump-splices", "-ddump-deriv", "-ddump-tc")

# Diagnostic-behavior toggles the cluster's goldens are recorded under:
# ``-fdefer-type-errors`` (``quotes:LiftErrMsgDefer`` expects deferred
# errors), ``-fdiagnostics-show-caret`` (``QQError`` / ``QQTopError``
# goldens carry carets), ``-fenable-th-splice-warnings``
# (``th:T17270b``), ``-fno-max-valid-hole-fits`` (``th:T10267``),
# ``-fno-max-refinement-hole-fits`` (four ``typecheck`` hole-fit
# rows), ``-fno-show-error-context`` (a ``driver`` compile_fail
# row), ``-fdefer-typed-holes`` (``partial-sigs``
# typed-hole rows), ``-funclutter-valid-hole-fits`` (``typecheck``
# hole-fit rows) and ``-w`` (a ``typecheck`` row suppressing every
# warning). The pinned frontend implements each identically to stock
# (``Session.hs``: ``fmax-refinement-hole-fits`` /
# ``show-error-context`` are ordinary ``f`` flags). The temurin-jar
# residual (oracle-PASS rows the adapter refused) evidenced four
# sibling spellings the same way (``Session.hs`` ``flagSpec``
# entries the pinned frontend validates loudly):
# ``-fdefer-out-of-scope-variables`` (a ``rep-poly``
# compile_fail golden), ``-fdefer-diagnostics`` (a ``driver``
# multimod golden), the negative polarity
# ``-fno-defer-typed-holes`` (a ``typecheck`` compile_fail golden,
# beside the riding positive) and
# ``-fsort-by-subsumption-hole-fits`` (a ``typecheck`` hole-fit
# golden, beside the riding hole-fit display toggles).
# ``-fabstract-refinement-hole-fits`` (the ``typecheck``
# ``abstract_refinement_hole_fits`` row, beside the riding
# refinement-level width) is the remaining ``fHoleFlags`` spelling
# those rows carry; exact spelling only, no polarity escape.
# Pure diagnostic behavior: no codegen,
# no execution model, no package surface. The
# execution-model toggle ``-fexternal-interpreter`` stays refused
# (no interpreter on this lane); ``-fobject-code`` rides below as
# the exact compiled-mode selector (see Note [Adapter
# -fobject-code production mode]).
_DIAGNOSTIC_TOGGLES = (
    "-fdefer-type-errors", "-fdiagnostics-show-caret",
    "-fenable-th-splice-warnings", "-fno-max-valid-hole-fits",
    "-fno-max-refinement-hole-fits", "-fno-show-error-context",
    "-fdefer-typed-holes", "-funclutter-valid-hole-fits",
    "-w",
    "-fdefer-out-of-scope-variables", "-fdefer-diagnostics",
    "-fno-defer-typed-holes", "-fsort-by-subsumption-hole-fits",
    "-fabstract-refinement-hole-fits",
)

# Type-printing toggles the cluster's ``compile`` / ``compile_fail``
# goldens are recorded under: ``-fprint-explicit-foralls``
# (``roles`` rows), ``-fprint-explicit-kinds`` (``polykinds`` /
# ``partial-sigs`` rows), ``-fprint-explicit-runtime-reps`` (a
# ``polykinds`` row), ``-fprint-expanded-synonyms`` (``typecheck`` /
# ``perf/compiler`` rows) and ``-fprint-typechecker-elaboration``
# (``typecheck`` / ``roles`` rows). Pure error/dump rendering: no
# codegen, no execution model, no package surface. The pinned frontend
# honors each identically to stock. The temurin-jar/normal residual
# (``runtests:temurin-jar:normal:7d09fba6d``, oracle-PASS rows the
# adapter refused) evidenced three sibling spellings the same way
# (``Session.hs`` ``flagSpec`` entries the pinned frontend validates
# loudly): ``-fprint-explicit-coercions`` (two ``dependent`` /
# ``rep-poly`` compile_fail goldens), ``-fprint-equality-relations``
# (two ``partial-sigs`` goldens) and the negative polarity
# ``-fno-print-explicit-kinds`` (a ``dependent`` compile_fail
# golden). The w257 drain evidenced one further ordinary
# ``flagSpec`` spelling the same way (``Session.hs``: ``flagSpec
# "print-unicode-syntax"`` the pinned frontend validates loudly):
# ``-fprint-unicode-syntax`` (``typecheck`` / ``polykinds`` unicode
# goldens render with unicode syntax). Exact spelling only: the
# unevidenced reverse polarity (``-fno-print-unicode-syntax``) and
# every ``=``-payload shape stay refused -- no polarity or namespace
# escape.
_PRINT_TOGGLES = (
    "-fprint-explicit-foralls", "-fprint-explicit-kinds",
    "-fprint-explicit-runtime-reps", "-fprint-expanded-synonyms",
    "-fprint-typechecker-elaboration",
    "-fprint-explicit-coercions", "-fprint-equality-relations",
    "-fno-print-explicit-kinds",
    "-fprint-unicode-syntax",
)

# Exact lint spellings evidenced by live upstream ``all.T`` rows:
# ``-dcore-lint`` / ``-dstg-lint`` / ``-dcmm-lint`` (the long-standing
# qualified lane), ``-dlinear-core-lint`` (``linear`` rows) and
# ``-dlint`` (``core-to-stg`` / ``typecheck`` rows). They check GHC's
# producer/oracle-native stages; no lint validates JVM lowering. The
# pinned frontend honors each identically to stock.
# ``-dtag-inference-checks`` (``th`` T24870, ``simplStg`` T22840) is
# the same Session.hs ``make_ord_flag`` NoArg family beside
# ``-dcmm-lint``: the pinned frontend validates it loudly and its
# only consumer is the StgToCmm tag-check config, so the qualified
# lane runs it for real and the pre-Cmm capture accepts it inertly.
_LINT_FLAGS = (
    "-dcore-lint", "-dstg-lint", "-dcmm-lint",
    "-dlinear-core-lint", "-dlint", "-dtag-inference-checks",
)

# Exact interface-output spelling evidenced by live upstream rows:
# ``-fwrite-interface`` (multimod ``-fno-code -fwrite-interface``
# lanes in the ``driver`` and ``splice-imports`` suites). The pinned
# CLI owns per-module interface output and validates every combination
# loudly; the adapter only forwards the token verbatim. The residual
# replay evidenced one sibling spelling the same way (ordinary
# ``make_ord_flag`` in ``Session.hs``): ``-no-keep-hi-files`` (a
# ``driver`` golden). Neighboring pipeline, codegen, and
# interpreter spellings stay refused.
_INTERFACE_SPELLINGS = (
    "-fwrite-interface",
    "-no-keep-hi-files",
)

# Note [Adapter output-path suffix and keep-files flags]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The ``driver`` slice (w272-s1c): ``T4114d`` carries
# ``-hisuf .myhi -osuf .myo -no-keep-o-files`` and ``T4114c``
# ``-no-keep-o-files`` (both ``compile_and_run`` under a
# ``-fobject-code`` way gate); the ``driver/Makefile`` lanes
# (``test013``/``test023``/``test018a``) carry ``-ohi <path>`` and
# ``-osuf <suf>`` under ``-c``. All are ordinary ``hasArg`` /
# ``make_ord_flag`` entries in GHC 9.14 ``Session.hs`` the pinned
# frontend implements identically to stock, and the Java driver's
# ``FRONTEND_VALUE_FLAGS`` / bool tables already forward the same
# spellings (see the w271/w272 should-fail-stderr triads) -- the
# adapter was the lagging layer, refusing them with
# ``unsupported compiler flag`` before exec. Suffix spellings ride
# in space, ``=``-joined and joined forms (GHC ``dropEq``), each
# validated by :func:`_is_suffix_path_value` (relative, no
# traversal/blank/whitespace/NUL, never dash-led); the keep-files
# toggles ride as exact booleans beside the already-riding
# ``-no-keep-hi-files``. The pinned-refused output-DIRECTORY
# neighbours (``-outputdir`` / ``-odir`` / ``-hidir`` / ``-stubdir``,
# batch3/batch4 pins) stay refused: no output-dir lane opens here.
_SUFFIX_PATH_FLAGS = (
    "-hiesuf", "-hisuf", "-osuf", "-ohi",
)
_KEEP_FILES_FLAGS = (
    "-keep-hi-files", "-keep-o-files", "-no-keep-o-files",
)

# Exact codegen spellings evidenced by live upstream ``all.T`` rows:
# ``-fcheck-prim-bounds`` (a ``codeGen`` should_fail row plus its
# should_run bounds-check row) and
# ``-funoptimized-core-for-interpreter`` (the same bounds-check
# row). Pure pipeline options validated loudly by the pinned
# frontend. Neighboring ``-f`` toggles and
# ``-fexternal-interpreter`` stay refused.
_CODEGEN_TOGGLES = (
    "-fcheck-prim-bounds", "-fno-check-prim-bounds",
    "-funoptimized-core-for-interpreter",
)

# Note [Adapter -fobject-code production mode]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``-fobject-code`` selects the object-code backend over
# the bytecode interpreter backend, last selector winning
# (``Session.hs``). On the JVM production lane the compiled product
# is JAR/classes, so the exact token rides verbatim and in order to
# GhcdMain's --make parser, which consumes it as the compiled-mode
# selector (never forwarded to the pinned session's native
# backend, never dropped, never a native object path -- no native
# ``.o`` is named or sought). The selector rides on the executable
# link lane (explicit ``-o``) and on explicit ``-c``: GhcdMain's
# production compile-only door publishes per-root JVM JAR/classes
# and honestly names that product, so the ``partial-sigs``
# ``T12732`` row (``-c -fobject-code -fdefer-typed-holes``,
# synthesized ``-c`` by testlib) compiles for real and the pinned
# frontend owns its diagnostics, exactly as stock. A no-link
# ``--make``/Backpack lane with no ``-o`` and no ``-c`` still
# refuses here and at ``production_argv``. Byte-code selectors
# keep their make-lane ride below; the production argv and
# GhcdMain layers refuse a final byte-code mode (no JVM
# interpreter lane) while a later ``-fobject-code`` restores
# compiled mode. Beside ``-fno-code`` (any order) the token
# refuses here, exactly as NativeSession's typecheck-only lane
# already refuses it. The pinned rows are the
# ``numeric/should_run`` compile_and_run rows
# (``add2``/``mul2``/``mul2int``/``quotRem2``/``quotRem2Large``).
# Checked ``-main-is`` pairs ride the same lanes (see the
# unit/entry value-pair branch below): on ``-c`` the validated
# operand forwards to the pinned session with no link step
# (``module:T13704a``), never stripped here.
_OBJECT_CODE_FLAG = "-fobject-code"

# Note [Adapter force-recomp flag]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# GHC defines ``-fforce-recomp`` as an ordinary ``flagSpec`` entry
# (``Session.hs``: ``Opt_ForceRecomp``): it discards interface
# staleness and recompiles in full. A live upstream boot-file
# ``compile_fail`` golden carries exactly this spelling beside the
# riding dump spellings, and its diagnostic is produced by the
# pinned frontend itself -- refusing here replaced that real
# diagnostic with the adapter's own refusal line. The pinned CLI
# already forwards the token verbatim (harmless-toggle vocabulary),
# so the exact spelling rides here too and the frontend validates
# it loudly. Exact spelling only: neighboring ``-f`` toggles stay
# refused -- no polarity or namespace escape.
_FORCE_RECOMP_FLAGS = (
    "-fforce-recomp",
)

# Note [Adapter info-table codegen toggle]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# GHC defines ``-fdistinct-constructor-tables`` as an ordinary
# ``flagSpec`` entry (``Session.hs``: ``flagSpec
# "distinct-constructor-tables" Opt_DistinctConstructorTables``): it
# gives each constructor its own info table, feeding ``-finfo-table-map``
# (which already rides via ``_PIXEL_W172_TOGGLES``) and the IPE/profiler
# lanes. Live upstream rows carry exactly this spelling beside the
# riding info-table/debug spellings (``rts/ipe`` ``T24005``
# ``compile_and_run`` and two ``profiling/should_run`` rows:
# ``-O0 -g3 -fdistinct-constructor-tables -finfo-table-map``). Pure
# pipeline metadata: no execution model, no package surface, no
# oracle comparison change; the pinned frontend honors it identically
# to stock. Exact spelling only: the unevidenced reverse polarity
# (``-fno-distinct-constructor-tables``) and every neighboring ``-f``
# toggle stay refused -- no polarity or namespace escape. See Note
# [Adapter info-table codegen toggle] at the branch in
# :func:`compile_arguments`.
_INFO_TABLE_TOGGLES = (
    "-fdistinct-constructor-tables",
)

# Note [Adapter HPC coverage flag]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# GHC defines ``-fhpc`` as an ordinary general flag (``Session.hs``
# ``flagSpec "hpc" Opt_Hpc``): it annotates the program for
# Haskell Program Coverage, carried transparently by the JSTG
# pipeline as tick annotations; on backends without HPC support
# GHC itself warns ``Ignoring -fhpc`` and continues. Live
# ``hpc`` and ``typecheck`` coverage rows compile with exactly
# this spelling. Exact spelling only: the ``=``-joined shape has
# no GHC meaning for this flag and refuses. See Note [Adapter
# HPC coverage flag] at the branch in :func:`compile_arguments`.
_HPC_FLAGS = (
    "-fhpc",
)

# Note [Adapter Safe Haskell trust flags]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# GHC defines ``-trust`` / ``-distrust`` as ordinary ``HasArg`` package
# flags (``Session.hs``: ``trustPackage`` / ``distrustPackage`` -- each
# one exposes the package exactly like ``-package`` and additionally
# records it trusted/distrusted) and ``-fpackage-trust`` /
# ``-distrust-all-packages`` as ordinary ``NoArg`` flags (``Session.hs``:
# ``setPackageTrust`` / ``Opt_DistrustAllPackages``). Live upstream
# Safe Haskell rows carry them on the command line (``safeHaskell/flags``
# ``SafeFlags20`` ``compile ['-trust base']`` with the ``-fpackage-trust``
# pragma in-source, ``SafeFlags18`` ``compile_fail ['-trust base
# -Werror']``, and the ``safeHaskell/check`` ``multi_compile`` /
# ``multimod_compile`` lanes pairing per-module ``-trust base`` with a
# lane ``-fpackage-trust``). They ride verbatim: the space form consumes
# the next token literally under the usual pair-lane hygiene (missing,
# flag-led, blank, or NUL/CR/LF-carrying values refuse here, exactly
# like ``-unit`` / ``-this-unit-id`` -- a real package argument never
# starts with ``-``), the ``=``-joined form rides whole under the same
# payload hygiene as ``-with-rtsopts=``, and the pinned real-GHC
# frontend validates every value loudly. Values ride only when they
# name a bare unit of the same boot-package universe as the
# ``-package`` lane (``_W266_BOOT_PACKAGES`` plus ``installed``
# evidence; see :func:`is_riding_trust_value`): ``trustPackage``
# also *exposes* its package (``Session.hs``), so an untargeted
# value would widen the package surface exactly like an untargeted
# ``-package`` -- it refuses here instead, deterministically.
# Renaming suffixes and version qualifiers refuse on this lane
# (bare units only, like the production door's ``-package`` grammar).
# Exact spellings only, and only spellings the pinned ``Session.hs``
# actually defines: ``-fno-package-trust`` has no live command-line
# row (``SafeFlags19`` fails inside its own pragma, never through this
# seam) and stays refused -- no polarity guessing; the w267 spellings
# ``-trust-all-packages`` / ``-package-trust`` name no ``flagSpec``
# entry at all (fake flags) and likewise refuse here rather than
# riding to a downstream leftover. ``-package-db`` /
# ``-package-id`` neighbors stay refused (no
# package database on this lane; the ``safeHaskell/check/pkg01``
# ``ImpSafeOnly*`` rows that need one stay refused with it). See
# Note [Adapter Safe Haskell trust flags] at the branches in
# :func:`compile_arguments`.
_SAFE_HASKELL_TOGGLES = (
    "-fpackage-trust",
    "-distrust-all-packages",
)

# Note [Adapter dropped native-linkage selectors]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Live Pixel rows (job-1857/1859: ``th:T10697_source`` / ``T15815`` /
# ``T15843`` via ``config.ghc_th_way_flags="-static"``, and ``th:T25252``
# via ``-fPIC``) died rc=2 ``unsupported compiler flag ...; not dropped
# or translated`` although the native oracle passes them. Both are
# exact GHC ``NoArg`` selectors of the native linkage/relocation model
# (GHC 9.14 ``Session.hs``: ``"static"`` removes ``WayDyn``; ``"fPIC"``
# sets ``Opt_PIC``) and neither has a JVM lane: bytecode classes are
# position-independent by construction, and JAR packaging always
# bundles the RTS classes, so there is no static/dynamic RTS link
# choice to honour. The installed native CLI already admits both
# spellings as build-mode no-ops (w170 B7), so dropping the exact
# tokens at this seam is deterministic on every variant route and can
# never reach a lane that misinterprets them. Exact spellings only:
# ``-fpic`` (not a GHC spelling), ``-fno-PIC``, ``-dynamic``,
# ``-pie`` / ``-no-pie``, ``=`` payloads and suffixed forms keep the
# fail-closed refusal below -- no polarity or namespace escape. The
# ``T25252`` ``.c`` companion still refuses on its own C lane (see Note
# [Adapter C-companion source refusal]); dropping ``-fPIC`` alone
# admits no C FFI. See Note [Adapter dropped native-linkage selectors]
# at the branch in :func:`compile_arguments`.
_DROPPED_NATIVE_LINKAGE_FLAGS = (
    "-static", "-fPIC",
)

# Note [Pixel adapter flag classification]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``job-1460`` (``d3`` ``temurin-jar/opt``) showed oracle-PASS rows the
# adapter refused on flags that are ordinary GHC general/dynamic flags
# with no effect on the execution model, the package surface or the
# oracle comparison.  Every flag the adapter sees falls in exactly one
# class, decided by grammar, never by test name:
#
#   RIDE (forward verbatim; the pinned real-GHC frontend validates):
#     * strictness/unboxing optimizer toggles ``-fpedantic-bottoms``,
#       ``-funbox-strict-fields``, ``-fno-unbox-strict-fields``
#       (``_PIXEL_W172_TOGGLES``; ``Session.hs`` ``flagSpec`` entries);
#     * ``-finfo-table-map`` (IPE info-table provenance: STG/Cmm-level,
#       carried transparently, same table);
#     * debug-info levels ``-g0`` .. ``-g3`` (``_DEBUG_INFO_FLAGS``;
#       exact spellings, native-debug only: the JVM lane has no DWARF,
#       the frontend accepts and ignores the level exactly like stock
#       on a non-DWARF backend);
#     * ``-frefinement-level-hole-fits=<decimal>`` (the one evidenced
#       ``=``-payload hole-fit width, ``_REFINEMENT_LEVEL_RE``; GHC
#       ``intSuffix``).  Every other ``=`` payload still refuses.
#
#   DROP (exact spellings, never forwarded, never refused):
#     * ``-static`` / ``-fPIC`` (see Note [Adapter dropped native-
#       linkage selectors]): native linkage/relocation selectors with
#       no JVM lane; bytecode is position-independent and JAR RTS
#       packaging is unconditional, so both drop cleanly here.
#
#   REFUSE (fail closed, deliberately unchanged):
#     * ``-fasm`` / ``-fllvm`` / ``-fvia-c``: they select a native
#       code generator this lane does not have; forwarding would
#       silently run a different pipeline than the row asks for.
#     * ``-prof`` / ``-threaded`` / ``-single-threaded`` / ``-fexternal-
#       interpreter``: execution-model changes (``-fhpc`` is the sole
#       evidenced coverage spelling and rides via ``_HPC_FLAGS``).
#     * bare ``-g`` (unevidenced here), ``-g4`` and any other ``-g``
#       neighbor; ``-fno-info-table-map`` and other polarity siblings.
#     * ``-trust`` / ``-distrust`` / ``-fpackage-trust`` USED to refuse
#       here on the theory that every live row couples them with
#       ``-package-db`` -- superseded (see Note [Adapter Safe Haskell
#       trust flags]): the ``safeHaskell/flags`` ``SafeFlags20``
#       ``compile ['-trust base']`` row and the ``safeHaskell/check``
#       ``multi_compile`` lanes carry bare trust flags with no
#       package database, so the value flags and the two exact
#       toggles ride and the pinned frontend validates each loudly.
#     * every other value outside ``_BLESSED_PACKAGES`` and the pinned
#       w254 trio (``-package stm`` / ``containers`` / ``text`` now
#       ride and stage; see Note [W254 pinned boot-package and
#       CLI-banner compat]): admitting an unevidenced unit would turn
#       a clear refusal into a late resolution error.
#     * unknown ``-W`` names and ``-Werror=x-...`` payloads (``-Wfoo``):
#       INV-TEST-003.  Valid ``x-`` custom categories keep riding via
#       Note [Adapter custom warning categories] (unchanged).
_PIXEL_W172_TOGGLES = (
    "-fpedantic-bottoms", "-funbox-strict-fields",
    "-fno-unbox-strict-fields", "-finfo-table-map",
)
_DEBUG_INFO_FLAGS = ("-g0", "-g1", "-g2", "-g3")
_REFINEMENT_LEVEL_RE = re.compile(r"-frefinement-level-hole-fits=[0-9]+")
# ``-fmax-relevant-binds=<n>`` / ``-fno-max-relevant-binds`` (w268):
# ordinary GHC ``intSuffix`` diagnostic-width toggle (pinned GHC 9.14
# ``--show-options`` lists both spellings); the frontend parses the
# payload loudly, so only the 1..9 digit grammar rides here and every
# malformed payload (empty, signed, non-decimal, bare) refuses.
_MAX_RELEVANT_BINDS_RE = re.compile(r"-fmax-relevant-binds=[0-9]{1,9}")
_MAX_RELEVANT_BINDS_OFF = "-fno-max-relevant-binds"

# Note [Adapter pinned-frontend toggles]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The pixel-temurin-normal merged junit records the exact refusal
# ``-ffull-laziness'; not dropped or translated``: ordinary pinned
# ``flagSpec`` toggles (Session.hs ``Opt_FullLaziness``,
# ``Opt_LocalFloatOutTopLevel``, ``Opt_SolveConstantDicts``,
# ``Opt_DictsStrict``, ``Opt_KeepAutoRules``,
# ``Opt_IgnoreInterfacePragmas``; ``--show-options`` in GHC 9.14.1
# lists both polarities of each) that act on Core/STG before the
# JSTG handoff and refuse at whichever layer lacks the literal.
# Both polarities ride verbatim (order and repeats kept); the
# pinned frontend validates each loudly. ``-fno-diagnostics-as-json``
# is the paired polarity of the riding ``-fdiagnostics-as-json``
# (``_RENDERING_FLAGS``); both render only through the pinned
# frontend's own diagnostics. Exact spellings only: ``=`` payloads,
# near misses and every neighboring toggle stay refused.
# ``-freduction-depth=<n>`` below is the bounded value sibling
# (``intSuffix``; see Note [Adapter reduction-depth value flag]).
# See Note [Adapter pinned-frontend toggles] at the branch in
# :func:`compile_arguments`.
_PINNED_FRONTEND_TOGGLES = (
    "-ffull-laziness",
    "-flocal-float-out-top-level", "-fno-local-float-out-top-level",
    "-fsolve-constant-dicts", "-fno-solve-constant-dicts",
    "-fdicts-strict", "-fno-dicts-strict",
    "-fkeep-auto-rules", "-fno-keep-auto-rules",
    "-fignore-interface-pragmas",
    "-fno-diagnostics-as-json",
    # Flags8 Core-pipeline toggles acting before the JSTG handoff.
    # ``-fomit-yields`` (only consumed by StgToCmm, bypassed by
    # capture) and ``-fwrite-if-simplified-core`` (only writes
    # iface-embedded core to scratch) are inert here and stay
    # refused in both polarities. Exact spellings only.
    "-ffloat-in", "-fliberate-case",
    "-fstatic-argument-transformation",
    "-fno-static-argument-transformation",
    "-fno-safe-haskell", "-fcatch-nonexhaustive-cases", "-fno-catch-nonexhaustive-cases",
)

# Note [Adapter reduction-depth value flag]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pinned Session.hs registers ``-freduction-depth`` as ``intSuffix``
# (``reductionDepth``, zero treated as infinite): the ``=`` spelling
# is canonical (the deprecated ``-fcontext-stack`` message names
# ``-freduction-depth=<n>``). Only the 1..9 digit ``=`` grammar rides
# (mirrors ``_MAX_RELEVANT_BINDS_RE``); bare, empty, signed,
# non-decimal and overlong payloads refuse fail-closed here, and
# the pinned frontend remains the loud validator of the payload.
_REDUCTION_DEPTH_RE = re.compile(r"-freduction-depth=[0-9]{1,9}")

# Note [Adapter flags8 value flags]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pinned Session.hs registers ``-fmax-pmcheck-models`` as
# ``intSuffix`` (``maxPmCheckModels``; ``0`` disables model
# enumeration in pattern-match checking): only the 1..9 digit
# ``=`` grammar rides, mirroring ``_REDUCTION_DEPTH_RE``. Bare,
# signed, non-decimal and overlong payloads refuse fail-closed.
# ``-dppr-user-length`` is the ``intSuffix`` sibling of the riding
# ``-dppr-cols`` width flag (``pprUserLength``): the ``=``-joined
# and bare-joined spellings ride, payload a signed Int64 decimal
# (the bound the production door and GhcdMain enforce). Bare,
# empty, signed-only, non-decimal, whitespace and out-of-range
# payloads refuse here. The space-separated form stays refused.
_MAX_PMCHECK_MODELS_RE = re.compile(r"-fmax-pmcheck-models=[0-9]{1,9}")
_DPPR_USER_LENGTH_RE = re.compile(
    r"-dppr-user-length=?([+-]?)([0-9]+)")


def _dppr_user_length_flag(arg: str) -> bool:
    m = _DPPR_USER_LENGTH_RE.fullmatch(arg)
    if m is None:
        return False
    # Match GhcdMain.signedInt64Payload without converting unbounded
    # strings to Python integers, including long runs of leading zeros.
    bound = "9223372036854775808" if m.group(1) == "-" else "9223372036854775807"
    digits = m.group(2).lstrip("0")
    return (len(digits), digits) <= (len(bound), bound)


# Demand/arity optimizer spellings evidenced by live upstream
# ``all.T`` rows (see Note [Adapter demand/arity optimizer toggles]):
# ``-flate-dmd-anal`` (``cpranal/should_compile:T18401`` runs demand
# analysis late, after SpecConstr) and ``-fno-call-arity``
# (``dmdanal/should_compile:T18894b`` disables call-arity analysis).
# Ordinary ``flagSpec`` entries in ``Session.hs`` the pinned frontend
# implements identically to stock; the oracle compares the demand
# dumps these passes feed (``grep_errmsg`` on stderr), so forwarding
# preserves golden semantics exactly like the riding ``-ddump-simpl``
# lane. Pure pipeline options: no execution model, no package surface.
# Exact spellings only -- the unevidenced reverse polarities
# (``-fno-late-dmd-anal``, ``-fcall-arity``) and every neighboring
# ``-f`` optimizer toggle (``-fstrictness``,
# ``-fworker-wrapper``, ``-fexitification``, ``-flate-specialise``,
# ...) stay refused: no polarity or namespace escape (``-fspec-constr``,
# ``-fworker-wrapper-cbv`` and ``-fno-worker-wrapper`` ride via
# ``_OPTIMIZER_TOGGLES``; see Note [Adapter SpecConstr and
# worker-wrapper optimizer toggles]).
# The batch5 drain (eight specialisation ``compile`` /
# ``multimod_compile`` goldens: ``simplCore`` ``T13873`` /
# ``T17366`` / ``T17366_AR`` / ``T25703`` / ``T25703a`` /
# ``T17810`` / ``T20200KG`` / ``T22715_2``; see Note [Adapter
# specialisation optimizer toggles]) evidenced two further ordinary
# ``flagSpec`` spellings the same way:
# ``-fpolymorphic-specialisation`` (five rows) and
# ``-fspecialise-aggressively`` (three rows).
# The batch6 drain (five simplifier-pipeline ``compile`` /
# ``multimod_compile`` goldens: ``simplCore`` ``T22112`` /
# ``T22272`` (interface-pragma family) and ``T22347`` / ``T22347a``
# (full laziness), plus ``driver`` ``T22048`` (interface pragmas);
# see Note [Adapter interface-pragma and full-laziness optimizer
# toggles]) evidenced five further ordinary ``flagSpec`` spellings
# the same way: ``-fexpose-all-unfoldings`` (two rows),
# ``-fno-omit-interface-pragmas`` (one row),
# ``-fno-ignore-interface-pragmas`` (one row),
# ``-fomit-interface-pragmas`` (one row) and ``-fno-full-laziness``
# (two rows).
# The batch7 drain (three SpecConstr/worker-wrapper ``compile`` /
# ``multimod_compile`` goldens: ``simplCore`` ``T26615``
# (multimod: ``-fspec-constr`` specialises the overloaded call the
# golden greps for) and ``OpaqueNoStrictArgWW``
# (``-fworker-wrapper-cbv`` keeps the strict-argument worker the
# golden greps for), plus ``arityanal`` ``T21755``
# (``-fno-worker-wrapper`` disables worker-wrapper splitting so the
# ``Arity=`` dump is stable); see Note [Adapter SpecConstr and
# worker-wrapper optimizer toggles]) evidenced three further
# ordinary ``flagSpec`` spellings the same way: ``-fspec-constr``
# (two rows), ``-fworker-wrapper-cbv`` (one row) and
# ``-fno-worker-wrapper`` (five rows).
_OPTIMIZER_TOGGLES = (
    "-flate-dmd-anal", "-fno-call-arity",
    "-fpolymorphic-specialisation", "-fspecialise-aggressively",
    "-fexpose-all-unfoldings", "-fno-omit-interface-pragmas",
    "-fno-ignore-interface-pragmas", "-fomit-interface-pragmas",
    "-fno-full-laziness",
    "-fspec-constr", "-fworker-wrapper-cbv", "-fno-worker-wrapper",
)

# Note [Pixel adapter w173 optimizer toggles]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``job-1460`` rows carry ordinary Core-level ``flagSpec`` switches
# (CSE, state hack, strictness, specialise, float-in, liberate-case,
# rewrite rules, case-merge, CPR, eta-reduction, assertion removal).
# They act on Core/STG before the JSTG handoff, so they are orthogonal
# to the JVM backend, execution model and package surface; the pinned
# frontend validates each loudly.  Kept in their own table so the
# evidenced ``_OPTIMIZER_TOGGLES`` pin stays exact.  Exact spellings
# only: no ``=`` payloads, no polarity guessing beyond this list.
_PIXEL_W173_TOGGLES = (
    "-fcse", "-fno-cse", "-fno-state-hack", "-fno-strictness",
    "-fno-specialise", "-fno-float-in", "-fno-liberate-case",
    "-fno-enable-rewrite-rules", "-fno-case-merge", "-fno-cpr-anal",
    "-fno-do-eta-reduction", "-fignore-asserts", "-fno-ignore-asserts",
)

# Note [Adapter allocator and loop codegen toggles]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The job-1702 Pixel drain (``codeGen/should_compile`` ``T23002``,
# ``codeGen/should_run`` ``T22798`` / ``T24295a`` / ``T24295b`` /
# ``T26537``) carries ``-fregs-graph`` (graph-colouring register
# allocator) and ``-floopification`` (Cmm loopification) on the
# command line. Both are ordinary ``flagSpec`` entries in GHC 9.14
# ``Session.hs`` (``Opt_RegsGraph``, ``Opt_Loopification``) acting
# on Core/STG/Cmm before the JSTG handoff, exactly like the riding
# ``_PIXEL_W173_TOGGLES`` / ``_OPTIMIZER_TOGGLES`` families: they
# are pipeline options orthogonal to the JVM backend, the execution
# model, and the package surface, and the pinned real-GHC frontend
# validates each loudly, identically to stock. They ride verbatim
# (order and repeats kept). Exact spellings only: the unevidenced
# reverse polarities (``-fno-regs-graph``, ``-fno-loopification``)
# and every neighboring native codegen selector (``-fasm`` /
# ``-fllvm`` / ``-fvia-c``) stay refused -- no polarity or namespace
# escape. (``-fPIC`` is no longer refused beside them: it drops under
# Note [Adapter dropped native-linkage selectors].)
# See Note [Adapter allocator and loop codegen toggles] at the
# branch in :func:`compile_arguments`.
_ALLOCATOR_LOOP_TOGGLES = (
    "-fregs-graph", "-floopification",
)

# Note [Adapter unique-seed value flags]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The job-1702 Pixel drain (``polykinds/should_compile`` ``T11362``,
# ``determinism`` ``determ004``) carries unique-supply seeds on the
# command line (``-dunique-increment=-1 -dinitial-unique=16777215``,
# ``-dinitial-unique=8388608 -dunique-increment=-1``). Both are
# ordinary ``intSuffix`` debug flags in GHC 9.14 ``Session.hs``
# (``uniqueIncrement``, ``initialUnique``): pure determinism
# metadata with no effect on the execution model, the package
# surface, or golden comparison beyond the byte-identical dumps the
# pinned frontend already emits. Both spellings ride under one
# shared signed-decimal grammar (the only shapes live rows carry;
# the pinned frontend parses the forwarded spelling loudly with
# ``reads``, exactly like ``-dppr-cols``), and anything else --
# bare, empty, non-decimal, or whitespace/NUL-carrying payloads --
# refuses fail-closed. No other ``-d`` ``=`` spelling rides here.
# See Note [Adapter unique-seed value flags] at the branch in
# :func:`compile_arguments`.
_UNIQUE_SEED_INT_RE = re.compile(r"[+-]?[0-9]+")
_UNIQUE_SEED_PREFIXES = ("-dunique-increment=", "-dinitial-unique=")

# Note [Adapter upstream default TEST_HC_OPTS]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``testsuite/mk/test.mk`` passes ``TEST_HC_OPTS`` on EVERY
# driver compile: ``testlib.get_compiler_flags`` prepends
# ``config.compiler_always_flags`` ahead of per-test ``extra_hc_opts``
# (``testsuite/config/ghc`` splits the runner's
# ``ghc_compiler_always_flags`` string verbatim). The full default
# line is ``-dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways
# -no-user-package-db -rtsopts -fno-warn-missed-specialisations
# -fshow-warning-groups -fdiagnostics-color=never
# -fno-diagnostics-show-caret -fprint-error-index-links=never
# -Werror=compat -dno-debug-output`` (minus ``-fno-hide-source-paths``,
# which this lane deliberately omits: there is no output-dir staging
# here). Lint spellings, the warning control and half the diagnostic
# spellings already rode; the rest ride below -- each forwarded
# verbatim (never dropped: the pinned real-GHC frontend validates
# every one loudly, exactly like the native oracle run), each for a
# stated fidelity reason. Anything outside this evidenced set stays
# refused: no generic namespace escape.
#
# Dump control (job-0100: 7,091 mass refusals on
# ``-fno-dump-with-ways``): ``-fno-dump-with-ways`` is the default-line
# spelling and ``-fdump-with-ways`` its paired polarity (per-test
# overrides). Job-0119 (``temurin-jar/normal``) evidenced
# ``-ddump-to-file`` (5 rows) the same way: it only redirects dump
# output into ``<module>.dump-*`` files. Pure dump-file naming: no
# codegen, no execution model, no package surface.
_DUMP_CONTROL_FLAGS = (
    "-fno-dump-with-ways", "-fdump-with-ways",
    "-ddump-to-file",
)

# Simplifier dump evidenced by a live job-0100 refusal singleton (a
# ``deriving/should_compile`` row carries ``-ddump-simpl
# -dsuppress-idinfo -dno-typeable-binds``): the dump goes to stdout,
# which testlib redirects into ``comp.stderr`` and compares honestly
# against the golden, so forwarding preserves exit-code semantics and
# never masks output. Job-0119 (``temurin-jar/normal``) evidenced the
# remaining unbounded dump siblings the same way (per-test
# ``extra_hc_opts`` the pinned frontend validates loudly):
# ``-ddump-types`` (58 rows), ``-ddump-rule-firings`` (10),
# ``-ddump-rules`` (10), ``-ddump-parsed-ast`` (9) and ``-ddump-spec``
# (5). The temurin-jar/normal residual
# (``runtests:temurin-jar:normal:7d09fba6d``, oracle-PASS rows the
# adapter refused) evidenced four further unbounded dump siblings the
# same way (per-test ``extra_hc_opts`` the pinned frontend validates
# loudly; ordinary ``make_ord_flag`` dumps in ``Session.hs``):
# ``-ddump-parsed`` (52 rows: the ``haddock`` compile family plus one
# ``warnings`` row), ``-ddump-prep`` (3 ``core-to-stg``/``simplCore``
# rows), ``-ddump-stg-final`` (3 ``core-to-stg``/``simplCore`` rows)
# and ``-ddump-ds`` (3 ``deSugar``/``patsyn`` rows). The residual
# replay (oracle-PASS rows the adapter refused) evidenced five
# further unbounded dump siblings the same way (ordinary
# ``make_ord_flag`` / ``flagSpec`` dumps in ``Session.hs`` the pinned
# frontend validates loudly): ``-ddump-rn`` (a ``qualifieddo``
# golden), ``-ddump-rn-ast`` (two ``parser`` goldens),
# ``-ddump-tc-ast`` (a ``parser`` golden), ``-ddump-rule-rewrites``
# (a ``simplCore`` golden) and ``-ddump-cmm-from-stg`` (a
# ``codeGen`` golden). The batch4 drain (seven demand/arity
# ``should_compile`` goldens: ``dmdanal`` ``T18894`` / ``T18894b`` /
# ``T20510`` / ``T20817`` / ``T21150`` and ``cpranal`` ``T18401`` /
# ``T18824``) evidenced two further oracle-compared demand dumps the
# same way (ordinary ``make_ord_flag`` dumps in ``Session.hs`` the
# pinned frontend validates loudly): ``-ddump-exitify`` (three rows)
# and ``-ddump-dmdanal`` (three rows).
# Still-unevidenced dumps (``-ddump-worker-wrapper``,
# ``-ddump-dmd-signatures``, ``-ddump-cpr-signatures``,
# ``-ddump-spec-constr``, ``-ddump-cse`` and ``-ddump-stg-from-core``
# singletons stay refused for future batches) stay refused. The
# rename/interface/typecheck traces and the four simplifier dumps
# ride since flags8 (see Note [Adapter flags8 simplifier dumps and
# traces] below).
_UNBOUNDED_DUMP_FLAGS = (
    "-ddump-simpl",
    "-ddump-types", "-ddump-rule-firings", "-ddump-rules",
    "-ddump-parsed-ast", "-ddump-spec",
    "-ddump-parsed", "-ddump-prep", "-ddump-stg-final", "-ddump-ds",
    "-ddump-rn", "-ddump-rn-ast", "-ddump-tc-ast",
    "-ddump-rule-rewrites", "-ddump-cmm-from-stg",
    "-ddump-exitify", "-ddump-dmdanal",
)

# Note [Adapter flags8 simplifier dumps and traces]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Ordinary ``make_ord_flag`` dump spellings in pinned Session.hs
# the frontend validates loudly: the four simplifier dumps the
# ``grep_errmsg`` rows record (full laziness, float-in, liberate
# case, static argument transformation) and the rename/interface/
# typecheck traces. Traces ride the same budget as the riding
# dumps above: the pipeline forwards stage output verbatim and
# refuses loudly past the output cap, so no trace is ever silently
# truncated. ``-ddump-json`` rides separately (see Note
# [Adapter -ddump-json legacy dump] below): its goldens do carry
# the pinned deprecation warning, in the legacy JSON stream.
_FLAGS8_DUMP_FLAGS = (
    "-ddump-full-laziness", "-ddump-float-in", "-ddump-liberate-case",
    "-ddump-static-argument-transformation",
    "-ddump-rn-trace", "-ddump-if-trace", "-ddump-tc-trace",
)

# Note [Adapter -ddump-json legacy dump]
# Pinned Session.hs registers ``-ddump-json`` via ``make_dep_flag``
# (``setDumpFlag Opt_D_dump_json``), deprecated in favour of
# ``-fdiagnostics-as-json``.  Forwarding is verbatim, never
# translated: both upstream goldens (``driver:json2``,
# ``driver:json_dump``) carry the deprecation warning as their
# first line in the legacy JSON stream, so the pinned frontend
# must emit it itself.  Exact token only; glued/payload and
# ``-fno-`` spellings refuse below.
_JSON_DUMP_FLAGS = (
    "-ddump-json",
)

# C-source lane marker: upstream ``testlib.simple_build`` appends
# ``-no-hs-main`` for every ``c_src`` / ``cxx_src`` compile (the link
# takes its ``main`` from C). The pinned CLI owns linking on this lane
# and validates the combination loudly. ``.cmm`` inputs still refuse
# on the input itself, so this opens only compilable ``.hs`` /
# module lanes.
_NO_HS_MAIN_FLAGS = (
    "-no-hs-main",
)

# Package-database suppression from the default line:
# ``-no-user-package-db``. This lane has no package database at all
# (``--print-libdir`` refuses; see ``query``), so the flag is a
# hermetic no-op the pinned frontend accepts natively. Neighboring
# database spellings (``-package-db``) stay
# refused; the Safe Haskell trust flags ride their own boot-lane
# surface (see Note [Adapter Safe Haskell trust flags]).
_PACKAGE_DB_SUPPRESSION_FLAGS = (
    "-no-user-package-db",
)

# Note [Adapter explicit package visibility flag]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# GHC defines ``-hide-all-packages`` as an ordinary ``NoArg`` flag
# (``Session.hs``: ``setGeneralFlag Opt_HideAllPackages``): it
# hides every package, and each explicit ``-package`` then
# re-exposes exactly one unit, validated loudly by the pinned
# frontend. Live ``rename/should_compile`` and ``package`` rows
# combine it with ``-package ghc-prim`` / ``-package ghc-bignum``
# / ``-this-unit-id`` under ``-v0``; the multimod ``driver``
# lanes pair it with ``-package-db``-adjacent shapes that stay
# refused here. Exact spelling only: the ``=``-joined shape has
# no GHC meaning for a ``NoArg`` flag and refuses. See Note
# [Adapter explicit package visibility flag] at the branch in
# :func:`compile_arguments`.
_HIDE_ALL_PACKAGES_FLAGS = (
    "-hide-all-packages",
)

# Link-time RTS support from the default line: ``-rtsopts`` lets the
# linked test binary accept ``+RTS`` at runtime. A pure link option on
# this lane; runtime ``+RTS ... -RTS`` word brackets ride their own
# verbatim lane (see Note [Adapter RTS bracket forwarding]).
_RTS_LINK_FLAGS = (
    "-rtsopts",
)

# Diagnostic-rendering spellings from the default line:
# ``-fshow-warning-groups`` (warning grouping),
# ``-fno-diagnostics-show-caret`` (pairs the already-riding positive
# polarity), ``-fdiagnostics-color=never`` and
# ``-fprint-error-index-links=never`` (exact ``=never`` spellings:
# keep ``comp.stderr`` byte-stable and link-free for golden
# comparison, exactly like the native oracle run). Pure rendering: no
# codegen, no execution model, no package surface. The residual
# replay evidenced four sibling rendering spellings the same way
# (``Session.hs`` ``flagSpec`` / ``make_ord_flag`` entries the pinned
# frontend validates loudly): ``-fdiagnostics-as-json`` (two
# ``driver`` json goldens), ``-ferror-spans`` (a ``warnings``
# caret golden) and the paired polarities
# ``-fdiagnostics-color=always`` (``ghc-e`` / ``warnings``
# compile_fail goldens) and ``-fprint-error-index-links=always``
# (a ``typecheck`` compile_fail golden). No generic ``=``-payload
# escape:
# every other ``=`` spelling (``-frefinement-level-hole-fits=2``,
# ...) stays refused (``-dppr-cols=`` rides via its own value lane;
# see Note [Adapter pretty-printing width value flag]).
_RENDERING_FLAGS = (
    "-fshow-warning-groups", "-fno-diagnostics-show-caret",
    "-fdiagnostics-color=never", "-fprint-error-index-links=never",
    "-fdiagnostics-as-json", "-ferror-spans",
    "-fdiagnostics-color=always", "-fprint-error-index-links=always",
)

# Warning-behavior spelling from the default line:
# ``-Werror=compat``. The native oracle compiles every test with it,
# so forwarding (not dropping) keeps warning-to-error behavior
# identical; the pinned frontend validates the ``compat`` warning
# category loudly. ``-Werror=<name>`` / ``-Wno-error=<name>`` ride
# for the pinned ``_WARNING_NAMES`` via ``_is_warning_error_payload``;
# the ``-Werror=`` / ``-Wwarn=`` / ``-Wno-error=`` payloads for the
# pinned warning groups ride via ``_is_warning_group_payload``
# (w273; ``--show-options`` lists all three forms per group);
# every other ``-W`` ``=``-payload spelling
# (``-Werror=x-dangerous``, ``-Werror=<unknown>``,
# ``-Wwarn=<name>``, ``-Wno-error=<unpinned-name>``) stays
# refused: no generic ``-W`` escape.
_WARNING_ERROR_FLAGS = (
    "-Werror=compat",
)

# Debug-output suppression from the default line:
# ``-dno-debug-output``. Keeps ``comp.stderr`` free of frontend debug
# chatter for golden comparison, exactly like the native oracle run.
# The residual replay evidenced the paired positive polarity
# ``-ddebug-output`` the same way (ordinary ``make_ord_flag`` in
# ``Session.hs``; two ``simplCore`` goldens and a ``driver`` golden
# record the debug chatter): the pinned frontend emits it
# byte-identically to stock, so forwarding preserves exit-code and
# golden semantics.
_DEBUG_OUTPUT_FLAGS = (
    "-dno-debug-output", "-ddebug-output",
)

# Check-output spellings evidenced by live upstream ``all.T`` rows:
# ``-drule-check`` (a ``driver`` compile_fail golden) and
# ``-dinline-check`` (a ``driver`` golden and a ``simplCore``
# golden). Ordinary ``make_ord_flag`` entries in ``Session.hs``:
# the check output goes to stdout, which testlib redirects into
# ``comp.stderr`` and compares honestly against the golden, exactly
# like the admitted unbounded dumps. Pure rendering: no codegen, no
# execution model, no package surface. The pinned frontend validates
# each loudly.
_CHECK_OUTPUT_FLAGS = (
    "-drule-check", "-dinline-check",
)

# No-link mode evidenced by a live upstream row:
# ``-no-link`` (a ``driver`` multimod golden). A pure pipeline mode
# on this lane (compile without linking, like the ``-c`` shape):
# the installed CLI owns link/no-link and validates the combination
# loudly. Neighboring link/packaging spellings stay refused.
_NO_LINK_FLAGS = (
    "-no-link",
)

# Version-macro suppression evidenced by a live upstream row:
# ``-fno-version-macros`` (a ``driver`` compile_and_run golden). An
# ordinary ``flagSpec`` entry in ``Session.hs`` controlling CPP
# version-macro defines; the pinned frontend implements it
# identically to stock. Pure preprocessing content: no codegen, no
# execution model, no package surface. The positive polarity and
# neighboring preprocessor selectors (``-D`` / ``-U`` / ``-I``,
# ``-pgmP``) stay refused.
_VERSION_MACRO_FLAGS = (
    "-fno-version-macros",
)

# A GHC ``--make`` target word: a bare identifier or dotted path.
# Upstream ``testlib.simple_build`` passes the runner's ``top_mod``
# verbatim as the source position (``--make -o <name> <name>``,
# ``--make <Module>``), and ``extras_build`` compiles module-named
# extra sources with ``-c`` -- so a target word rides exactly like a
# ``.hs`` source and the pinned CLI resolves it loudly. Dotted file
# spellings (``Main.lhs``, ``Main.hi``, ``Main.o``) are not targets:
# every component after the first must stay uppercase-led, so they
# still refuse.
#
# Note [W294 hyphenated multiunit dummy targets]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The multiunit branch passes the test *name* verbatim as the dummy
# positional (``--make -unit @<unit-file> <test-name>``;
# stock ``doMake`` ignores leftover positionals in multi-unit mode).
# Two live names carry a hyphen segment
# (``multipleHomeUnits_unit-clash``, ``multipleHomeUnits_unit-cycles``)
# and refused here as non-targets, so the genuine frontend unit-clash
# / unit-cycle diagnostics never fired. The first component therefore
# also admits single-hyphen-separated alphanumeric segments
# (``unit-clash``): a trailing hyphen, a double hyphen, and every
# dotted-lowercase file spelling still refuse, and the pinned
# frontend remains the loud validator of every target word. The
# hyphenated spelling rides only after a ``-unit @<file>`` pair was
# seen (the multiunit lane, in upstream emission order); elsewhere
# it keeps the batch2-pinned non-target refusal.
_TARGET_NAME_RE = re.compile(
    r"[A-Za-z][A-Za-z0-9_]*(-[A-Za-z0-9_]+)*(\.[A-Z][A-Za-z0-9_]*)*")

# Note [W294 per-test parallelism on the --make lane]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# GHC's parallelism spelling is joined-only: bare ``-j`` (the number
# of capabilities defaults to the core count) or ``-j<N>`` with a
# positive decimal count. Upstream ``driver/T20030`` test1j
# (``req_smp``) carries a per-test ``-v1 -j`` beside its multi-source
# ``--make`` roots, and the downstream wrapper already consumes the
# spelling for its own scheduling (``ghc_jvm`` parallelism handling),
# so refusing it here killed the row at the adapter seam. The lane
# is deliberately narrow, keeping every pinned refusal intact:
# ``-j`` rides only after ``--make`` was seen (the parallel
# whole-graph lane the spelling belongs to -- the plain link profile
# keeps its refusal). See Note [Adapter nonpositive -j count banner].
_JOBS_RE = re.compile(r"-j([1-9][0-9]*)?")
_JOBS_NONPOSITIVE_RE = re.compile(r"-j=?(-?[0-9]+)")
_JOBS_MINBOUND_MAGNITUDE = str(1 << 63)


def _jobs_count_nonpositive(arg: str) -> bool:
    """Recognize zero and negative decimal counts in the pinned Int range."""
    # Note [Adapter nonpositive -j count banner]
    # GHC uses OptIntSuffix with reads on the suffix after an optional
    # equals sign. A plus sign is malformed, and overflow can wrap to a
    # positive Int. Keep both outside the syntax diagnostic. Compare
    # magnitudes as strings so long runs of zeros need no int conversion.
    match = _JOBS_NONPOSITIVE_RE.fullmatch(arg)
    if match is None:
        return False
    payload = match.group(1)
    digits = payload.lstrip('-').lstrip('0')
    if not digits:
        return True  # exact zero run: value 0, signed or not
    if payload[0] != '-':
        return False  # positive nonzero count
    return (len(digits) < len(_JOBS_MINBOUND_MAGNITUDE)
            or (len(digits) == len(_JOBS_MINBOUND_MAGNITUDE)
                and digits <= _JOBS_MINBOUND_MAGNITUDE))

# A ``-main-is`` value: the entry point's dotted path (``Main.main``
# style: a dotted module path plus the entry name; components may
# start lowercase for the trailing function and carry primes). The
# pinned frontend validates the entry point loudly.
_MAIN_IS_RE = re.compile(r"[A-Za-z][A-Za-z0-9_']*(\.[A-Za-z][A-Za-z0-9_']*)*")

# Note [Adapter -main-is banner classification]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pinned GHC parses one identifier or module and requires end of input.
# Two space-separated words cannot form a qualified name. Limit the
# diagnostic to that unambiguous prefix and printable ASCII.
_MAIN_IS_TWO_WORD_RE = re.compile(
    r"[A-Za-z][A-Za-z0-9_']* +[A-Za-z][A-Za-z0-9_']*")


def _main_is_ghc_rejects(value: str) -> bool:
    """True only for printable-ASCII two-word prefixes GHC must reject."""
    return (all(' ' <= ch <= '~' for ch in value)
            and _MAIN_IS_TWO_WORD_RE.match(value) is not None)


# A ``-unit`` value: a plain unit id, an ``@``-prefixed unit-group
# reference, or an ``@``-prefixed relative response-file path, as
# emitted by upstream ``testlib.simple_build``'s units branch
# (``--make -unit @<unit>``; see the multiple-home-unit lanes).
# The single-file lanes spell the file bare (``@unitB``); the
# subdirectory lanes spell it with its relative path
# (``@t25139/u1``). The pinned frontend validates the unit loudly.
# The same grammar validates ``-this-unit-id`` values (see Note
# [Adapter home-unit identity value flag]): one shared unit-id
# notion, never a per-test value list. Response-file paths share the
# single working-directory component grammar (see
# ``_is_working_dir_value``): relative, no traversal, no blank
# components -- never a per-test path list.
_UNIT_ID_RE = re.compile(r"@?[A-Za-z0-9_][A-Za-z0-9_.+-]*")

# A ``-dppr-cols`` width payload: an optionally-signed ASCII decimal
# integer (see Note [Adapter pretty-printing width value flag]): the
# decimal subset of GHC's ``IntSuffix``/``parseInt`` grammar that
# covers every live row. The pinned frontend parses the forwarded
# spelling with ``reads`` loudly (exotic ``reads``-legal spellings
# such as hex stay refused here, fail-closed, never mistranslated).
_DPPR_COLS_INT_RE = re.compile(r"[+-]?[0-9]+")
# Joined ``=``-less spelling the same ``IntSuffix`` flag accepts
# (beside the ``=``-joined spelling); bare ``-dppr-cols`` matches
# neither this nor the ``=`` form and refuses as missing.
_DPPR_COLS_JOINED_RE = re.compile(r"-dppr-cols[+-]?[0-9]+")

# Note [W301 adapter CPP define/undef and Cmm lane diagnosis]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The 893009f10 pixel clusters split three ways at this seam.
# (1) Glued CPP defines ride: pinned ``Session.hs`` registers
# ``D``/``U`` as ``AnySuffix`` spellings (``-D<name>[=<value>]`` /
# ``-U<name>``, C-identifier names) feeding the frontend's own Cpp
# phase, and JarMain's legacy CLI already forwards them
# (``isCppDefine``); ``driver:T12752pass`` (``-DSHOULD_PASS=1``)
# died only here. The grammar mirrors JarMain plus this seam's
# whitespace hygiene: a nonempty ``=`` payload with no
# blank/whitespace/NUL/CR/LF. AnySuffix consumes no separate
# token, so bare ``-D``, ``-D NAME`` and every malformed payload
# refuse fail-closed; the pinned frontend validates loudly.
# ``-I<dir>`` keeps its C-toolchain refusal below and the
# external-preprocessor family (``-F`` / ``-pgmF`` / ``-optF``,
# tool/program flags GhcdMain likewise refuses) stays refused:
# no lane here executes a caller-named preprocessor program.
# (2) Already riding at 45aa13622 (pinned, not re-litigated):
# renaming ``-package`` + ``-hide-package`` (``package07e`` /
# ``package08e`` / ``T22884``) and exact ``-ddump-json``
# (``json_dump``). Execution-model spellings that change the
# answer (``-threaded`` / ``-single-threaded`` ==
# ``hostIsThreaded`` in ``T22795b``/``c``) and the zero-cores
# ``-j0`` spelling ``T12062`` carries stay refused, as does inert
# ``-fwrite-if-simplified-core`` (``T22376``; flags8 refusal).
# ``-ddump-cmm`` on ``.hs`` stays refused: source capture replaces
# StgToCmm, so the dump would be empty against its goldens (the
# riding ``-ddump-cmm-from-stg`` / ``-dcmm-lint`` lanes stand).
# (3) ``.cmm`` positionals have no JVM lane in either upstream
# shape -- pure ``cmm_src`` compile checks (``-c -no-hs-main
# file.cmm``) or mixed ``.hs + *_cmm.cmm`` ``cmm_test`` rows --
# and INV-FFI-003 forbids fake Cmm lowering, so they refuse
# naming the Cmm lane; ``.hsig`` positionals likewise name the
# Backpack lane. See the branches in :func:`compile_arguments`.
_CPP_DEFINE_RE = re.compile(r"-[DU][A-Za-z_][A-Za-z0-9_]*(=[^\0\r\n \t]+)?")

# Note [B3 Hot-grammar single compilation]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The warning/home-unit/include/working-dir classifiers below run per
# compiler argument (hundreds per observed command), and each used an
# inline ``re.fullmatch(r"...")`` — recompiling (or at best
# cache-probing) the same pattern on every argument.  The grammars
# are compiled once here and reused by every call; ``fullmatch``
# semantics and refusal strings are unchanged.
_WARNING_CONTROL_NAME_RE = re.compile(r"[a-z][a-z0-9-]*")
_INCLUDE_DIR_BODY_RE = re.compile(r"[^\0\r\n\s]+")
_WORKDIR_COMPONENT_RE = re.compile(r"[A-Za-z0-9_][A-Za-z0-9_.\-]*")

# Note [Adapter package renaming suffix]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# GHC's ``-package`` value is not a bare unit id: ``parsePackageFlag``
# (``Session.hs``) parses ``pkg_arg [with] [(renamings)]`` where each
# renaming is ``Mod [as Alias]``, comma-separated. Live upstream rows
# quote the whole value as one shell word (``package`` suite:
# ``-package "containers (Data.Map as Map, Data.Set)"``,
# ``-package "ghc (GHC.Hs.Type as GHC.Hs.MyTypes, GHC.Hs.Utils)"``,
# ``-package "ghc (GHC.Types.Unique.FM as Prelude)"``; the ``ghci``
# suite: ``-package 'containers (Data.Map as Prelude)'``). The unit
# gate is unchanged (exactly the blessed units plus the pinned w254
# trio -- see Note [W254 pinned boot-package and CLI-banner compat]);
# the suffix is grammar, never a per-test module list: dotted
# uppercase-led module paths (every component uppercase-led, exactly
# like Haskell source and ``_TARGET_NAME_RE``'s dotted tail),
# the exact lowercase ``as`` keyword, the exact lowercase ``with``
# keyword, single-or-run ASCII spaces (a shell word can only carry
# control whitespace via quoting, which refuses fail-closed like
# every other pair-lane value), comma separators with no trailing
# comma (GHC's ``sepBy`` rejects those too), and balanced parens.
# The pinned frontend validates every mentioned module loudly
# (unknown modules fail there, never here). Malformed suffixes
# (unbalanced parens, ``with`` without parens, lowercase module
# paths, ``As`` / missing alias, empty units, NUL/newline smuggling,
# renaming on an unpinned unit) refuse exactly like the pre-existing
# unblessed-unit pin. The bare unit feeds package-db staging (see
# :func:`_staged_package_units`); the suffix never reaches the env.
# The bare-unit prefix of a ``-package`` value: the leading
# space/paren-free run (``match``, never ``fullmatch``). GHC's
# ``parsePackageArg`` stops at a space or paren the same way.
_PACKAGE_UNIT_PREFIX_RE = re.compile(r"[^ ()]+")
# One dotted uppercase-led module path (every component
# uppercase-led, exactly like Haskell source, primes included:
# a Haskell ``modid`` admits trailing ``'`` and so do the sibling
# ``-unit`` / ``-main-is`` lanes here -- the pinned frontend
# validates every mentioned module loudly). Shared by the renaming
# suffix below.
_PACKAGE_MOD = r"[A-Z][A-Za-z0-9_']*(\.[A-Z][A-Za-z0-9_']*)*"
# One ``-reexported-module`` value (w274): the same dotted
# uppercase-led module grammar as the package-renaming items.
_REEXPORTED_MODULE_RE = re.compile(_PACKAGE_MOD)
# One ``-hidden-module`` value: the same dotted uppercase-led
# grammar.  The pinned flag is ``HasArg addHiddenModule``
# (``mkModuleName`` only -- no ``Mod as Alias`` renaming parser,
# unlike ``parseReexportedModule``), so a renaming spelling
# refuses here exactly like a reexported one.
_HIDDEN_MODULE_RE = re.compile(_PACKAGE_MOD)
# One renaming item: ``Mod`` or ``Mod as Alias`` (the exact lowercase
# ``as`` keyword; ``As`` / a missing alias is not an item).
_PACKAGE_ITEM = _PACKAGE_MOD + "( +as +" + _PACKAGE_MOD + ")?"
# The optional renaming suffix: spaces, an optional exact ``with``
# keyword (spaces around it are GHC's ``tok`` skipping, so ``with(A)``
# rides exactly like ``with (A)``), and a paren group holding zero or
# more comma-separated items with no trailing comma (GHC's ``sepBy``
# rejects those too). ``fullmatch``ed against the value tail, so
# unbalanced parens, a ``with`` without parens, or trailing words
# never match. Module components admit Haskell ``'`` primes (see
# ``_PACKAGE_MOD``); lowercase-led paths, ``As``, tab-separated
# words, and empty units still refuse exactly like before.
_PACKAGE_SUFFIX_RE = re.compile(
    r" *(with *)?\( *(" + _PACKAGE_ITEM + r"( *, *" + _PACKAGE_ITEM
    + r")*)? *\)")


def _is_target_name(arg: str) -> bool:
    """Whether ``arg`` is a GHC --make target word (grammar, never a list)."""
    return _TARGET_NAME_RE.fullmatch(arg) is not None


# Warning-group spellings evidenced by live upstream rows: bare ``-W``
# (``W_extra``: a ``deSugar`` should_compile member and five
# siblings), ``-Wall`` (24 members across the ``ado`` / ``module`` /
# ``warnings`` suites, link and multimod lanes) and ``-Werror`` (16
# members across the ``quotes`` / ``rename`` / ``warnings`` suites).
# Pure frontend controls pinned by GHC 9.14 ``Session.hs``
# (``setWarningGroup`` / ``Opt_WarnIsError``); the pinned frontend
# validates each loudly, including turning the member's own warnings
# into errors under ``-Werror``. ``-Wdefault`` / ``-Weverything`` and
# their ``-Wno-`` variants ride too (w268): pinned GHC 9.14 registers
# both groups (``--show-options``) and the native CLI already forwards
# them, so the frontend validates each loudly. The remaining bare
# pinned groups ride the same way (w272, ``graal-jar`` XML rows):
# ``-Wcompat`` / ``-Wextra`` / ``-Wextended-warnings`` /
# ``-Wwarnings-deprecations`` and their ``-Wno-`` variants, plus
# ``-Wno-all`` (the ``-Wall`` negation ``--show-options`` lists);
# each is silent on the pinned frontend, so forwarding verbatim
# matches native stderr exactly (unknown ``-W`` names still refuse
# here and never reach the frontend to raise ``[GHC-93741]``).
# w273: bare ``-Wunused-binds`` / ``-Wno-unused-binds`` join the
# same way, and every pinned group also rides in its
# ``-Werror=<g>`` / ``-Wwarn=<g>`` / ``-Wno-error=<g>`` payload
# forms (``--show-options`` lists all three per group; the genuine
# frontend accepts each silently, rc 0 with empty stderr, while
# unpinned payloads would only raise spurious ``[GHC-93741]``
# lines downstream, so they keep refusing here). The
# ``deprecations`` category spelling is not a listed group; its
# bare pair rides the custom-category lane (w277, see Note
# [Adapter custom warning categories]).
# See Note [Pixel adapter w173 boot libraries and warning groups].
_WARNING_GROUPS = (
    "-W", "-Wall", "-Werror",
    "-Wdefault", "-Wno-default", "-Weverything", "-Wno-everything",
    "-Wcompat", "-Wno-compat", "-Wextra", "-Wno-extra",
    "-Wextended-warnings", "-Wno-extended-warnings",
    "-Wwarnings-deprecations", "-Wno-warnings-deprecations",
    "-Wunused-binds", "-Wno-unused-binds",
    "-Wno-all",
)
_WARNING_GROUP_NAMES = (
    "all", "compat", "default", "everything", "extra",
    "extended-warnings", "unused-binds", "warnings-deprecations",
)

# WarningFlag names pinned by GHC 9.14
# ``GHC.Driver.Flags.warnFlagNames`` and evidenced by live upstream
# ``all.T`` rows in ``simple_build`` lanes, plus ``missing-methods``
# (live ``job-1189`` ``normal`` failure: the ``unsatisfiable``
# missing-method row carries ``-Werror=missing-methods``, a genuine
# ``--show-options`` spelling the pinned frontend diagnoses loudly
# as ``[GHC-06201]``) and ``compat-unqualified-imports`` (a live
# ``rename/should_compile`` ``normal`` row carries
# ``-Wno-error=compat-unqualified-imports``; ``Flags.hs`` pins the
# name under ``Opt_WarnCompatUnqualifiedImports`` and ``Session.hs``
# ``depWarnSpec`` registers the ordinary ``FlagSpec`` spellings the
# pinned frontend validates loudly, deprecated no-op included).
# ``-W<name>`` / ``-Wno-<name>`` ride verbatim
# in either polarity (``Session.hs`` generates both spellings
# uniformly via ``setWarningFlag`` / ``unSetWarningFlag``), even
# when only one polarity is live for a given name, and the
# ``-Werror=<name>`` / ``-Wno-error=<name>`` payload spellings ride
# for exactly the same pinned names (``Session.hs`` accepts the
# payload for every warning flag; ``--show-options`` lists the same
# name set under ``-W``, ``-Werror=`` and ``-Wno-error=`` alike).
# Unknown spellings (``-Wfoo``, ``-Wbar``, ``-Wfoobar``) and
# every other
# ``=``-payload spelling (``-Wwarn=<name>`` for ordinary names,
# custom-category payloads such as ``-Wwarn=x-mostly-harmless``,
# ``-Wno-error=`` for unpinned names including custom-category
# payloads, empty payloads) stay refused: they are outside the
# pinned vocabulary this lane forwards. Group payloads
# (``-Werror=<g>`` / ``-Wwarn=<g>`` / ``-Wno-error=<g>``) ride via
# ``_is_warning_group_payload`` (w273, superseding the w272
# payload-group refusal pins); batch2 ``-Wfoo`` and batch3
# ``-Wbar`` refusals plus INV-TEST-003 hold.
# Custom categories (``-Wx-...`` / ``-Wno-x-...``) ride instead via
# ``_is_custom_warning_flag`` (see Note [Adapter custom warning
# categories]); the ``-Werror=x-dangerous`` payload stays refused
# under the same existing pin.
_WARNING_NAMES = (
    "all-missed-specialisations", "compat-unqualified-imports",
    "cpp-undef",
    "defaulted-exception-context", "deprecated-flags",
    "deriving-typeable", "dodgy-exports", "dodgy-imports",
    "duplicate-exports", "gadt-mono-local-binds", "implicit-lift",
    "incomplete-export-warnings", "incomplete-patterns",
    "incomplete-record-selectors", "incomplete-record-updates",
    "incomplete-uni-patterns", "invalid-haddock",
    "missing-home-modules", "missing-methods", "missing-signatures",
    "missed-specialisations",
    "name-shadowing",
    "overlapping-patterns", "overflowed-literals",
    "partial-type-signatures", "prepositive-qualified-module",
    "redundant-bang-patterns", "redundant-constraints",
    "redundant-record-wildcards", "redundant-strictness-flags",
    "safe", "simplifiable-class-constraints", "tabs",
    "term-variable-capture", "type-defaults",
    "unicode-bidirectional-format-characters",
    "unrecognised-warning-flags", "unsupported-llvm-version",
    "unused-foralls", "unused-imports", "unused-matches",
    "unused-packages", "unused-record-wildcards", "unused-top-binds",
    "unused-type-patterns",
)

# Exact preprocessing spelling evidenced by live upstream rows:
# ``-cpp`` (a ``driver`` compile_and_run member, a ``parser``
# compile_fail member). The pinned frontend runs the Cpp stage
# identically to stock (oracle-verified on pinned GHC 9.14: a
# ``#define`` module preprocesses under ``-cpp`` and lexically
# errors without it, using the default ``pgmP``). Custom
# preprocessors and C-toolchain companions (``-pgmP`` / ``-pgmL``,
# ``-D`` / ``-U`` / ``-I``, ``-optP*``, ``-optl*``, and every
# non-warning ``-optc`` payload except Note [Adapter inert GHC C
# dialect option]) stay refused: arbitrary program exec and C/linker
# surface have no lane here. Safe C warning controls ride via the
# pinned ``-optc`` warning lane (see ``_is_optc_warning`` / Note
# [Adapter C-compiler warning value flag]).
_CPP_FLAGS = ("-cpp",)

# Exact Haddock doc-mode spelling evidenced by job-0119
# (``temurin-jar/normal``: 62 rows carry ``-haddock`` in per-test
# ``extra_hc_opts``). The pinned frontend (real GHC) implements the
# mode identically to stock, and the sibling driver
# (``scripts/ghc_jvm.py`` ``_FRONTEND_BOOL_FLAGS``, grounded in the
# pinned GHC flag table) already forwards it as a boolean flag, so
# this seam forwards it verbatim for parity. The negated spelling
# (``-no-haddock``, pinned Session.hs ``unSetGeneralFlag
# Opt_Haddock``) rides beside it since the flags8 drain: the live
# row carries ``-haddock -no-haddock`` (last wins, in argv order).
# Exact spellings only, no polarity escape beyond the pair.
_HADDOCK_FLAGS = ("-haddock", "-no-haddock")

# Exact source-path rendering spelling evidenced by job-0119
# (``temurin-jar/normal``: 19 rows carry ``-fhide-source-paths`` in
# per-test ``extra_hc_opts``). Pure diagnostic rendering (hides
# source paths in messages for byte-stable goldens); the pinned
# frontend validates it loudly. Neighboring unlisted ``-f`` toggles
# (``-fshow-valid-hole-fits``, ...) stay refused: no generic ``-f``
# escape (``-fno-full-laziness`` rides via ``_OPTIMIZER_TOGGLES``;
# see Note [Adapter interface-pragma and full-laziness optimizer
# toggles]).
_SOURCE_PATH_FLAGS = (
    "-fhide-source-paths",
)


def is_frontend_warning(arg: str) -> bool:
    """Warning vocabulary shared with the production argv translator.

    The adapter also enforces positional rules, including make-only
    custom payloads. The translator receives those validated tokens.
    """
    return (_is_warning_flag(arg) or _is_custom_warning_flag(arg)
            or _is_warning_error_payload(arg) or _is_warning_group_payload(arg)
            or _is_custom_warning_payload(arg) or _is_warning_control(arg))


def _is_warning_flag(arg: str) -> bool:
    """Whether ``arg`` is a pinned GHC warning spelling this lane forwards.

    Exactly ``-W`` / ``-Wall`` / ``-Werror`` or ``-W<name>`` /
    ``-Wno-<name>`` with ``name`` in ``_WARNING_NAMES``
    (prefix scan, so no newline smuggling and no ``=`` payloads).
    The name set is the intersection of GHC 9.14 ``warnFlagNames``
    with spellings live in upstream ``simple_build`` rows (plus
    ``missing-methods``, evidenced by the live ``job-1189`` payload
    row); the pinned real-GHC frontend validates each loudly.
    """
    if arg in _WARNING_GROUPS:
        return True
    for prefix in ("-Wno-", "-W"):
        if arg.startswith(prefix):
            return arg[len(prefix):] in _WARNING_NAMES
    return False


def _is_warning_error_payload(arg: str) -> bool:
    """Whether ``arg`` is a pinned ``-Werror=``/``-Wno-error=`` payload.

    Exactly ``-Werror=<name>`` / ``-Wno-error=<name>`` with ``name``
    in ``_WARNING_NAMES`` -- the same pinned vocabulary
    :func:`_is_warning_flag` forwards (``Session.hs`` accepts the
    payload for every warning flag, and pinned ``--show-options``
    lists the identical name set under ``-W``, ``-Werror=`` and
    ``-Wno-error=`` alike). Membership is by exact string compare,
    so NUL/newline smuggling, empty payloads, unpinned group names
    (``extra``, ``all``, ...) and bogus names (``x-dangerous``,
    ``bogus-xyz``) refuse here, fail closed; the pinned real-GHC
    frontend validates every forwarded payload loudly. ``-Wwarn=``
    for ordinary names stays refused (see the batch3 pin); the
    pinned-group forms ride via :func:`_is_warning_group_payload`.
    """
    for prefix in ("-Wno-error=", "-Werror="):
        if arg.startswith(prefix):
            return arg[len(prefix):] in _WARNING_NAMES
    return False


def _is_warning_group_payload(arg: str) -> bool:
    """Whether ``arg`` is a pinned warning-group payload spelling.

    Exactly ``-Werror=<g>`` / ``-Wwarn=<g>`` / ``-Wno-error=<g>``
    with ``g`` in ``_WARNING_GROUP_NAMES`` -- the three payload
    forms pinned ``--show-options`` lists for every warning group
    (w273). Membership is by exact string compare, so empty,
    unknown (``foo``), category (``deprecations``, ``x-custom``)
    and smuggled payloads refuse here, fail closed, and never
    reach the frontend to raise spurious ``[GHC-93741]`` lines;
    the pinned real-GHC frontend accepts each forwarded form
    silently and validates it loudly.
    """
    for prefix in ("-Wno-error=", "-Werror=", "-Wwarn="):
        if arg.startswith(prefix):
            return arg[len(prefix):] in _WARNING_GROUP_NAMES
    return False


# Note [Adapter custom warning categories]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# A ``WARNING`` pragma may carry a user-defined category such as
# ``x-partial`` or ``x-custom`` (``Warnings.hs``:
# ``validWarningCategory``): the category is either the known
# ``deprecations`` spelling or starts with ``x-`` and holds only
# letters, digits, apostrophes and dashes. Such warnings are
# controlled with ``-Wx-custom`` / ``-Wno-x-custom``
# (``Session.hs`` ``customOrUnrecognisedWarning`` distinguishes
# them from genuinely unrecognised spellings the same way), and
# the pinned frontend validates each loudly. This lane forwards
# exactly the ``-W`` / ``-Wno-`` polarity pair for valid custom
# categories -- the five live ``rename/should_compile`` rows need
# ``-Wx-custom`` beside ``-Wno-duplicate-exports``; w277 adds the
# ``deprecations`` default-category spelling itself (live
# ``warnings/should_fail`` ``WarningCategory6`` carries
# ``-Wdeprecations`` beside ``-Werror=warnings-deprecations``, WC5
# ``-Wno-deprecations``; stock GHC accepts both silently --
# category controls only -- while the earlier refusal pins mistook
# the category for the ``warnings-deprecations`` group) -- while
# the ``=``-payload family (``-Werror=x-...`` / ``-Wwarn=x-...`` /
# ``-Wno-error=x-...`` / ``-Werror=deprecations``) and every other
# ``-W`` shape stay refused under the existing pins (the bare
# warning-group spellings ride via ``_WARNING_GROUPS``, see w272
# above). Grammar, never a per-warning list: the two
# ``validWarningCategory`` arms are the whole rule. See
# Note [Adapter custom warning categories] at the branch in
# :func:`compile_arguments`.
_CUSTOM_WARNING_CATEGORY_RE = re.compile(r"x-[A-Za-z0-9'-]+")


def _is_custom_warning_category(value: str) -> bool:
    """Whether ``value`` is a GHC user-defined warning category.

    Exactly the ``Warnings.hs`` ``validWarningCategory`` grammar:
    the ``deprecations`` default category (w277: live
    ``WarningCategory6``/WC5 rows carry its bare polarity pair;
    see Note [Adapter custom warning categories]), or ``x-`` plus
    one or more of letters, digits, apostrophes and dashes
    (character-class scan, so no NUL/newline/whitespace smuggling
    and no ``=`` payloads).
    """
    if value == "deprecations":
        return True
    # See Note [B3 Hot-grammar single compilation].
    return _CUSTOM_WARNING_CATEGORY_RE.fullmatch(value) is not None


def _is_custom_warning_flag(arg: str) -> bool:
    """Whether ``arg`` is a custom-category warning spelling.

    Exactly ``-W<cat>`` / ``-Wno-<cat>`` with
    :func:`_is_custom_warning_category` holding for ``cat``
    (prefix scan, so no newline smuggling and no ``=`` payloads):
    GHC generates both polarities uniformly, and the pinned
    real-GHC frontend validates each loudly.
    """
    for prefix in ("-Wno-", "-W"):
        if arg.startswith(prefix):
            return _is_custom_warning_category(arg[len(prefix):])
    return False


# Note [W298 make-lane bytecode/breakpoint/rtsopts/custom-payload lanes]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The d0ef burn-down residual dies rc=2 at this seam on ordinary
# pinned-GHC spellings the frontend (and the installed CLI's ``-f`` /
# ``-W`` forwarding lanes) already validate loudly. Each family below
# rides verbatim ONLY on the ``--make`` lane (testlib whole-module
# emission, where every live row carries them); the plain link and
# ``-c`` profiles keep their pinned refusals, so no older triad pin
# outside the residual list moves. Exact spellings/payloads only:
# byte-code selectors (``flagSpec`` entries selecting bytecode
# alongside object code; the compile-only shape already emits the
# object lane, so the selector is inert here), the breakpoint-off
# polarity (``flagSpec "break-points"``; insertion needs the
# interpreter, disabling it never does), the compile-time RTS-access
# payloads spelled by live rows (``all`` keeps its pinned refusal:
# bare ``-rtsopts`` already rides and no live row needs the joined
# spelling), and the custom-category ``=`` payloads (the same
# ``validWarningCategory`` grammar as :func:`_is_custom_warning_flag`,
# now in ``-Werror=`` / ``-Wwarn=`` / ``-Wno-error=`` form so
# ``should_fail`` goldens keep the frontend's own diagnostics instead
# of this seam's refusal banner). ``-shell`` names no GHC flag and
# stays on the generic refusal below.
_BYTECODE_MAKE_FLAGS = (
    "-fbyte-code-and-object-code", "-fprefer-byte-code", "-fbyte-code",
)
_BREAKPOINT_OFF_FLAGS = (
    "-fno-break-points",
)
_RTSOPTS_MAKE_PAYLOADS = ("none", "some", "ignore", "ignoreAll")

# Note [rtsopt150 malformed joined -rtsopts mode diagnostic]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# driver:T11789b pins GHC's own diagnostic for the misspelt joined
# mode ``-rtsopts=somw`` (``ghc: unrecognised flag: -rtsopts=somw``
# plus ``did you mean one of: -rtsopts=some / -rtsopts=none /
# -rtsopts``, exit 1); the seam answered with its exit-2 refusal.
# GHC's flag table knows exactly the five joined modes in
# ``_RTSOPTS_VALID_PAYLOADS`` below (``Session.hs`` flagSpec), so a
# joined spelling whose payload is outside that set names no real
# flag: it rides verbatim through the diagnostic flags route
# (production argv -> GhcdMain frontend flags -> the pinned
# session's ``parseDynamicFlags``), where the pinned GHC API itself
# renders the unrecognised-flag diagnostic and its fuzzy
# suggestions -- no banner text is copied or synthesised here, and
# no valid option gains support (``all`` keeps its refusal above;
# the supported make-lane payloads keep theirs). Only a safe
# payload rides: nonempty ASCII letters (character-class scan, so
# no empty/digit/second-``=``/whitespace/NUL smuggling rides to the
# frontend); every other joined shape keeps the generic refusal.
_RTSOPTS_VALID_PAYLOADS = ("all", "some", "none", "ignore", "ignoreAll")
_RTSOPTS_MODE_RE = re.compile(r"[A-Za-z]+")


def _is_malformed_rtsopts_flag(arg: str) -> bool:
    """Whether ``arg`` is a joined ``-rtsopts=<mode>`` misspelling.

    Exactly ``-rtsopts=`` plus a nonempty ASCII-letter payload that
    is not one of GHC's five valid joined modes (see Note
    [rtsopt150 malformed joined -rtsopts mode diagnostic]): the
    pinned frontend owns the diagnostic; valid modes (supported or
    refused) and unsafe payloads never ride here.
    """
    if not arg.startswith("-rtsopts="):
        return False
    payload = arg[len("-rtsopts="):]
    return payload not in _RTSOPTS_VALID_PAYLOADS \
        and _RTSOPTS_MODE_RE.fullmatch(payload) is not None


def _is_custom_warning_payload(arg: str) -> bool:
    """Whether ``arg`` is a custom-category ``=`` warning payload.

    Exactly ``-Werror=<cat>`` / ``-Wwarn=<cat>`` / ``-Wno-error=<cat>``
    with :func:`_is_custom_warning_category` holding for ``cat``
    (prefix scan, so no newline smuggling and no second ``=``).
    """
    for prefix in ("-Wno-error=", "-Werror=", "-Wwarn="):
        if arg.startswith(prefix):
            payload = arg[len(prefix):]
            return "=" not in payload and _is_custom_warning_category(payload)
    return False


def _is_warning_control(arg: str) -> bool:
    """Whether ``arg`` is a GHC warning control the frontend validates.

    Exactly ``-fwarn-<name>`` / ``-fno-warn-<name>`` with a
    lowercase-led hyphenated name (character-class scan, so no
    newline smuggling and no ``=`` payloads): the ``warnings/``,
    ``typecheck/``, ``rename/``, ``partial-sigs/`` and ``pmcheck/``
    suites carry dozens of these via ``extra_hc_opts``. The name set
    is open by grammar -- no per-warning allowlist -- and the pinned
    real-GHC frontend validates each name loudly. Deliberately not a
    generic ``-W``/``-f`` escape: ``-Werror=compat``,
    ``-fshow-warning-groups`` and every other ``-W`` / ``-f`` shape
    still refuse.
    """
    for prefix in ("-fwarn-", "-fno-warn-"):
        if arg.startswith(prefix):
            # See Note [B3 Hot-grammar single compilation].
            return _WARNING_CONTROL_NAME_RE.fullmatch(arg[len(prefix):]) is not None
    return False


def _is_include_dir(arg: str) -> bool:
    """Whether ``arg`` is a joined GHC ``-i<dir>`` import-path spelling.

    Exactly ``-i`` followed by a nonempty directory word (character-class
    scan, so no NUL/newline/whitespace smuggling, and never dash-led so
    ``-ignore-dot-ghci`` and other ``-i...`` spellings cannot ride along
    here -- the GHCi flag refuses explicitly below).  The pinned
    ``CmdLine.findArg`` prefers the longest registered match, so any
    token beginning with the full ``HasArg`` name ``-ignore-package``
    is that flag (space pair, glued, or ``=``-joined), never a glued
    ``-i`` path: this guard keeps the exact pair for its checked
    branch below and lets the glued/``=`` spellings refuse there,
    while a truncated ``-ignore-packag`` does not carry the full
    registered prefix and remains a genuine ``-i`` OptPrefix path,
    exactly as pinned.  Evidenced live by
    ``parser/should_compile:T17045b`` (``multimod_compile`` with the
    ``'-iT17045 Test'`` top-mod string, i.e. ``--make -iT17045 Test``
    after shell splitting). The pinned real-GHC frontend resolves the
    directory loudly. Bare ``-i`` (which would CLEAR the import path in
    GHC) stays refused: no live row carries it.
    """
    if not arg.startswith("-i") or len(arg) <= 2:
        return False
    if arg.startswith("-ignore-package"):
        return False
    rest = arg[2:]
    if rest.startswith("-"):
        return False
    # See Note [B3 Hot-grammar single compilation].
    return _INCLUDE_DIR_BODY_RE.fullmatch(rest) is not None


def _is_suffix_path_value(value: str) -> bool:
    """Whether ``value`` is a safe suffix / ``-ohi`` path word.

    Exactly a nonempty relative path word (see Note [Adapter
    output-path suffix and keep-files flags]): no NUL/CR/LF/tab or
    space smuggling, never dash-led (a following flag is never
    eaten as the value), never absolute, and no empty, ``.`` or
    ``..`` components (no traversal out of the test directory, no
    ``a//b`` or trailing-slash smuggling). Leading-dot suffixes
    such as ``.myhi``/``.o`` ride: a component may start with a
    dot so long as it is not exactly ``.`` or ``..``.
    """
    if not value or any(c in value for c in '\0\r\n \t'):
        return False
    if value.startswith('-') or value.startswith('/'):
        return False
    for component in value.split('/'):
        if component in ('', '.', '..'):
            return False
        if _WORKDIR_COMPONENT_RE.fullmatch(component) is None \
                and _WORKDIR_COMPONENT_RE.fullmatch(component.lstrip('.')) is None:
            return False
        if component.startswith('.') and len(component) > 1 \
                and not component[1].isalnum() and component[1] not in '_':
            return False
    return True


def _suffix_path_flag(arg: str) -> tuple[str, str | None] | None:
    """Split a suffix-path flag word into (flag, payload-or-None).

    ``None`` payload marks the bare space form (the caller consumes
    the next token); a string payload is the ``=``-joined or joined
    remainder. Longest flag first so ``-hiesuf`` never reads as
    ``-hi`` + ``esuf``. Returns None for non-suffix words.
    """
    for flag in _SUFFIX_PATH_FLAGS:
        if arg == flag:
            return flag, None
        if arg.startswith(flag + '='):
            return flag, arg[len(flag) + 1:]
        if arg.startswith(flag) and len(arg) > len(flag):
            return flag, arg[len(flag):]
    return None


def _is_optc_warning_value(value: str) -> bool:
    """Whether ``value`` is a safe C-compiler warning control.

    Exactly ``-w`` (suppress all), ``-W`` (enable all), or
    ``-W<name>`` / ``-Wno-<name>`` with a lowercase-led hyphenated
    name (character-class scan, so no NUL/newline/whitespace
    smuggling and no ``=`` payloads): the ``ffi/should_compile``
    file-wide ``extra_hc_opts`` carry ``-optc-Wno-implicit``, and
    the sibling C warning suppressions ride the same shape. The
    pinned real-GHC frontend validates each loudly (GHC passes the
    option to the C compiler verbatim, which warns on genuinely
    unknown names). Deliberately not a generic ``-optc`` escape:
    optimization, machine, include, define, and standard-library
    payloads (``-O2``, ``-march=native``, ``-I...``, ``-D...``,
    ``-std=...``) are not warning values, nor is any other
    ``-opt<phase>`` family (``-optP``, ``-optl``, ``-opta``, ...).
    The two inert dialects are Note [Adapter inert GHC C dialect
    option].
    """
    if value in ("-w", "-W"):
        return True
    for prefix in ("-Wno-", "-W"):
        if value.startswith(prefix):
            # See Note [B3 Hot-grammar single compilation].
            return _WARNING_CONTROL_NAME_RE.fullmatch(
                value[len(prefix):]) is not None
    return False


def _is_working_dir_value(value: str) -> bool:
    """Whether ``value`` is a safe GHC ``-working-dir`` directory word.

    Exactly a nonempty relative path with no NUL/newline/whitespace,
    never dash-led (so a following flag is never eaten as the
    directory), never absolute (no leading ``/``, no drive/tilde
    shapes: ``:``/``\\\\``/``~`` never match the grammar), and with
    no ``.`` / ``..`` / empty components (no traversal out of the
    test directory, no ``a//b`` / trailing-slash smuggling):
    components match ``[A-Za-z0-9_][A-Za-z0-9_.\\\\-]*``. Evidenced
    live by ``driver:T22676`` (``-working-dir src``) and the
    ``t25150`` / ``T21349`` / multiple-home-unit rows
    (``t25150/dir``, ``cpp-import``, ``th``, ``p1``). The pinned
    real-GHC frontend resolves the directory loudly (``Session.hs``
    ``setWorkingDirectory`` offsets every relative path, never a
    real ``chdir``).
    """
    if not value or any(c in value for c in '\0\r\n \t'):
        return False
    if value.startswith('-') or value.startswith('/'):
        return False
    for component in value.split('/'):
        # See Note [B3 Hot-grammar single compilation].
        if _WORKDIR_COMPONENT_RE.fullmatch(component) is None:
            return False
    return True


def _is_unit_response_path(value: str) -> bool:
    """Whether ``value`` is a ``-unit @<file>`` relative response path.

    Exactly ``@`` followed by a relative path whose components share
    the single working-directory component grammar (see
    :func:`_is_working_dir_value`): no NUL/newline/whitespace, never
    dash-led (a flag is never eaten as the path), never absolute, and
    no ``.`` / ``..`` / empty components (no traversal out of the
    test directory). Evidenced live by the multiple-home-unit
    subdirectory lanes (``-unit @t25139/u1``); the bare ``@<unit>``
    spelling keeps riding via ``_UNIT_ID_RE``. The pinned real-GHC
    frontend expands the file loudly (``expandResponse`` relative to
    the invocation directory).
    """
    if not value.startswith('@') or len(value) < 2:
        return False
    path = value[1:]
    if any(c in path for c in '\0\r\n \t'):
        return False
    if path.startswith('-') or path.startswith('/'):
        return False
    for component in path.split('/'):
        # See Note [B3 Hot-grammar single compilation].
        if _WORKDIR_COMPONENT_RE.fullmatch(component) is None:
            return False
    return True


def _is_optc_warning(arg: str) -> bool:
    """Whether ``arg`` is a glued/``=``-joined safe ``-optc`` warning.

    Exactly ``-optc<value>`` or ``-optc=<value>`` with
    ``_is_optc_warning_value(value)`` (GHC ``HasArg`` accepts both
    spellings as single tokens, like the driver's sibling lane in
    ``scripts/ghc_jvm.py``). The bare ``-optc`` shape takes a
    separate value instead and is consumed by its own branch, so it
    refuses here -- a following source positional is never eaten as
    the option value. Empty payloads (``-optc=``) refuse.
    """
    if not arg.startswith("-optc"):
        return False
    rest = arg[len("-optc"):]
    if rest.startswith("="):
        rest = rest[1:]
        if not rest:
            return False
    if not rest:
        return False
    return _is_optc_warning_value(rest)


# Note [Adapter inert GHC C dialect option]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# GHC's C99 probe is exactly ``-std=gnu99`` or ``-std=c99``. ``T2469``
# passes ``-optc-std=gnu99`` on a Haskell-only wrapper/dynamic callback.
# Glued, ``=``-joined, and separate-value spellings are omitted only
# when :func:`compile_arguments` enters neither the checked-C companion
# branch (``checked_c_seen``) nor ``_NO_HS_MAIN_FLAGS``. Otherwise the
# command fails closed and the option is not dropped. Legacy ``.c``
# without ``checked_c_environ`` still raises inside the scan. Membership
# is the whole vocabulary; there is no second argv scan.
_GHC_C_DIALECT_VALUES = frozenset({"-std=gnu99", "-std=c99"})
_INERT_OPT_C_DIALECTS = frozenset(
    prefix + value
    for value in _GHC_C_DIALECT_VALUES
    for prefix in ("-optc", "-optc="))


def _is_ghc_c_dialect_value(value: object) -> bool:
    """Exact ``-std=gnu99`` or ``-std=c99``. See the Note above."""
    return isinstance(value, str) and value in _GHC_C_DIALECT_VALUES


def _is_inert_optc_dialect(arg: object) -> bool:
    """Glued or ``=``-joined form of :func:`_is_ghc_c_dialect_value`."""
    return isinstance(arg, str) and arg in _INERT_OPT_C_DIALECTS


def _evidence_package_units(installed: object) -> frozenset[str]:
    """Normalize ``installed`` evidence to genuine discoverable units.

    Mirrors the compat seam's evidence shapes (a mapping holding the
    colon-joined installed-packages snapshot, a single unit string,
    or an iterable of unit ids) but intersects with
    ``_DISCOVERABLE_BOOT_PACKAGES``: evidence can only ever admit a
    genuine GHC boot unit, never fabricate one. ``None`` (the
    adapter profile default) contributes nothing here; profile units
    ride through ``_BLESSED_PACKAGES`` / the pinned trio directly.
    """
    if installed is None:
        return frozenset()
    if isinstance(installed, _AbcMapping):
        raw = installed.get(pkg_compat.INSTALLED_PACKAGES_ENV, "")
        items = raw.split(":") if isinstance(raw, str) else []
    elif isinstance(installed, str):
        items = [installed]
    else:
        try:
            items = list(installed)  # type: ignore[arg-type]
        except TypeError:
            return frozenset()
    return frozenset(unit for unit in items
                     if isinstance(unit, str)
                     and unit in _DISCOVERABLE_BOOT_PACKAGES)


def _package_conf_units(dbdir: Path) -> frozenset[str]:
    """Unit names from one ``package.conf.d`` directory (bounded scan).

    Reads at most 512 ``*.conf`` files of at most 64 KiB each and
    takes each file's ``name:`` field; unreadable, oversized, or
    non-UTF-8 files contribute nothing (fail closed, never a guess).
    """
    units = set()
    try:
        entries = sorted(dbdir.glob("*.conf"))[:512]
    except OSError:
        return frozenset()
    for path in entries:
        try:
            if not path.is_file() or path.stat().st_size > 65536:
                continue
            text = path.read_text(encoding="utf-8", errors="strict")
        except (OSError, UnicodeError):
            continue
        for line in text.splitlines():
            if line.startswith("name:"):
                name = line[len("name:"):].strip()
                if name and not any(c in name for c in " \0\r\n\t"):
                    units.add(name)
                break
    return frozenset(units)


def _package_db_dirs(target) -> list[Path]:
    """Candidate ``package.conf.d`` directories for a bound target."""
    dirs: list[Path] = []
    if isinstance(target, NativeTarget):
        if target.libdir:
            dirs.append(Path(target.libdir) / "package.conf.d")
    elif isinstance(target, InstalledTarget) and target.ghc_libdir is not None:
        # Production: the real pinned libdir replaces the legacy
        # staged-prefix layout (see :func:`load_production_target`).
        dirs.append(target.ghc_libdir / "package.conf.d")
    elif isinstance(target, InstalledTarget):
        dirs.append(target.prefix / "lib" / "package.conf.d")
        try:
            dirs.extend(sorted(
                target.prefix.glob("lib/ghc-*/package.conf.d")))
        except OSError:
            pass
    return dirs


def installed_package_units(environ=None, target=None) -> frozenset[str]:
    """Genuine boot units resolvable from the active package evidence.

    Unions (each intersected with ``_DISCOVERABLE_BOOT_PACKAGES``):
    the installed-packages snapshot in ``environ`` (read through
    ``pkg_compat.INSTALLED_PACKAGES_ENV``, the existing registered
    compat constant -- no new env literal is introduced here), a
    bounded ``package.conf.d`` scan under the bound ``target``
    (install prefix, or probed native ``LibDir``), and -- for an
    installed target whose ``bootlib.index.json`` is present (its
    profile was already validated by :func:`load_target`) -- the
    adapter profile units. Absent evidence contributes nothing;
    callers keep the profile default through
    :func:`compile_arguments`, so this evidence only expands.
    """
    units: set[str] = set()
    if environ is not None:
        units |= _evidence_package_units(environ)
    if target is not None:
        for dbdir in _package_db_dirs(target):
            units |= _package_conf_units(dbdir)
        if isinstance(target, InstalledTarget):
            index = target.prefix / "share/ghc-jvm/bootlib.index.json"
            try:
                present = index.is_file()
            except OSError:
                present = False
            if present:
                units |= _PROFILE_BOOT_PACKAGES
    return frozenset(unit for unit in units
                     if unit in _DISCOVERABLE_BOOT_PACKAGES)


def _split_package_value(value: str, installed: object = None) -> tuple[str, str]:
    """Split a ``-package`` value into its bare unit and renaming tail.

    Returns ``(unit, tail)`` where ``tail`` is ``''`` for a bare unit
    or the validated renaming suffix (see Note [Adapter package
    renaming suffix]). Raises :class:`AdapterError` for anything else:
    empty values, NUL/CR/LF/TAB smuggling, a unit outside the blessed
    set plus the pinned w254 trio plus any genuine boot unit in the
    ``installed`` evidence (see Note [W261 genuine boot packages
    resolved from package-db/bootlib]; evidence only expands, never
    narrows, and is intersected with the discoverable universe), or a
    malformed suffix. The pinned frontend remains the loud validator
    of every mentioned module.
    """
    if not isinstance(value, str) or not value \
            or any(c in value for c in '\0\r\n\t'):
        raise AdapterError(f'unsupported -package value {value!r}')
    # The bare unit is the leading space/paren-free prefix -- GHC's
    # ``parsePackageArg`` (``munch1`` over alphanumerics plus
    # ``:``/``-``/``_``/``.``) stops at a space or paren the same way,
    # so ``ghc(M as N)`` splits exactly like ``ghc (M as N)``. The
    # allowlist gate below decides the unit; the suffix grammar
    # decides the tail.
    prefix = _PACKAGE_UNIT_PREFIX_RE.match(value)
    if prefix is None:
        raise AdapterError(f'unsupported -package value {value!r}')
    head, tail = prefix.group(0), value[prefix.end():]
    if tail and _PACKAGE_SUFFIX_RE.fullmatch(tail) is None:
        raise AdapterError(f'unsupported -package value {value!r}')
    if head not in _W266_BOOT_PACKAGES \
            and head not in _evidence_package_units(installed):
        raise AdapterError(f'unsupported -package value {value!r}')
    return head, tail


def _is_riding_package_value(value: object,
                             installed: object = None) -> bool:
    """Whether ``value`` is a rideable ``-package`` unit or renaming shape."""
    try:
        _split_package_value(value, installed)  # type: ignore[arg-type]
    except AdapterError:
        return False
    return True


def is_riding_trust_value(value: object,
                          installed: object = None) -> bool:
    """Whether ``value`` names a boot unit on the ``-package`` lane.

    The ``-trust`` / ``-distrust`` value gate (see Note [Adapter Safe
    Haskell trust flags]): a bare unit of ``_W266_BOOT_PACKAGES`` --
    the same universe the ``-package`` lane rides, ``base`` included
    (its trust state is exactly what the ``safeHaskell`` rows set) --
    or of the ``installed`` evidence (intersected with the
    discoverable universe by :func:`_evidence_package_units`, so
    evidence only ever expands). Missing, flag-led, blank,
    whitespace/NUL-carrying, version-qualified, renaming-suffixed,
    and untargeted values all refuse: ``trustPackage`` exposes its
    package in GHC, so admitting an arbitrary name here would widen
    the package surface beyond this lane.
    """
    if not isinstance(value, str) or not value \
            or value.startswith('-') \
            or any(c in value for c in '\0\r\n\t '):
        return False
    return value in _W266_BOOT_PACKAGES \
        or value in _evidence_package_units(installed)


def is_riding_hide_value(value: object,
                         installed: object = None) -> bool:
    """Whether ``value`` names a bare boot unit for ``-hide-package``.

    Same gate as :func:`is_riding_trust_value`: ``hidePackage``
    (``Session.hs``) only hides an exposed unit, so a rideable
    value is exactly a bare name on the ``-package`` lane universe.
    Versioned, renaming-suffixed, flag-led, blank, and untargeted
    values refuse here; unknown names never reach the frontend.
    """
    return is_riding_trust_value(value, installed)


def validated_package_units(argv: list[str],
                            installed: object = None) -> list[str]:
    """Bare units of every ``-package`` word in validated ``argv``.

    Adapter-side mirror of
    ``pixel_pkg_and_banner_compat.parse_package_argv``: first-seen
    order, duplicates kept, renaming values contribute their bare
    unit. Unlike the compat entry point (whose blessed mirror does
    not yet name the w261 units, and whose empty-snapshot evidence
    refuses every blessed unit), the profile here is the adapter's
    own ``_BLESSED_PACKAGES`` plus the pinned trio plus the
    ``installed`` evidence (see :func:`installed_package_units`).
    A missing value refuses with GHC's missing-argument wording; an
    unknown or malformed value with GHC's own ``cannot satisfy
    -package`` wording -- never a silent drop.
    """
    units: list[str] = []
    index = 0
    while index < len(argv):
        arg = argv[index]
        if arg == '-package':
            if index + 1 >= len(argv):
                raise AdapterError('missing argument for flag: -package')
            value = argv[index + 1]
            index += 2
        elif isinstance(arg, str) and arg.startswith('-package='):
            value = arg[len('-package='):]
            index += 1
        else:
            index += 1
            continue
        try:
            unit, _tail = _split_package_value(value, installed)
        except AdapterError:
            raise AdapterError(
                'cannot satisfy -package %s' % (value,)) from None
        units.append(unit)
    return units


def _staged_package_units(argv: list[str],
                          installed: object = None) -> list[str]:
    """Bare units for package-db staging from validated forwarded argv.

    Returns the bare unit of every forwarded ``-package`` word,
    stripping the validated renaming suffix (see Note [Adapter package
    renaming suffix]): staging records units, never modules. Unlike
    ``pixel_pkg_and_banner_compat.parse_package_argv`` this never
    refuses blessed units -- :func:`main` stages only the pinned
    subset and blessed units resolve via the frontend directly.
    Every word here already rode through :func:`compile_arguments`,
    so a still-unparseable word is a caller bug and refuses
    fail-closed instead of staging garbage.
    """
    units: list[str] = []
    index = 0
    while index < len(argv):
        arg = argv[index]
        if arg == '-package':
            index += 1
            if index >= len(argv):
                raise AdapterError('missing argument for flag: -package')
            unit, _tail = _split_package_value(argv[index], installed)
            units.append(unit)
        elif arg.startswith('-package='):
            unit, _tail = _split_package_value(
                arg[len('-package='):], installed)
            units.append(unit)
        index += 1
    return units


def _closure_backed_package_units(argv: list[str]) -> frozenset[str]:
    """Closure-backed bare units named by ``-package`` words in ``argv``.

    See Note [W271 closure-backed packages never take the resident
    worker]: these units' documents live only in the testsuite
    closure, never in the installed boot snapshot, so a worker
    compile cannot link them. Reuses the staged-unit parse (both
    spellings, renaming suffixes strip to the bare unit); an
    unparseable word raises exactly as there -- fail closed, never
    a silent worker serve. ``argv`` here is already validated by
    :func:`compile_arguments`, so no new refusal can arise in
    :func:`main`.
    """
    return frozenset(unit for unit in _staged_package_units(list(argv))
                     if unit in _CLOSURE_BACKED_PACKAGES)


# Note [W271 response-file and unit-lane propagation]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Stock GHC expands a bare ``@<file>`` argv word as a response file
# before flag parsing, but a ``-unit @<file>`` value is NOT expanded
# that way: it names a home unit whose targets/flags the frontend
# reads per unit (see Note [Adapter unit/entry value pairs]). The
# adapter therefore expands every bare ``@<relpath>`` word here
# (bounded bytes/depth, cycle-refusing, relative-to-cwd exactly like
# the exec below it), recursively through the same classifier, while
# the token after ``-unit`` rides verbatim as the unit reference.
# A ``-unit`` lane needs no top-level source: upstream ``--make``
# lanes append only a dummy ``<name>.hs`` positional and the
# makefile lanes carry none at all -- the targets live in the unit
# files -- so a sourceless ``--make`` (or unit-only) invocation rides
# iff a ``-unit @<file>`` pair was seen; a bare sourceless ``--make``
# still refuses as before.
_MAX_RESPONSE_BYTES = 262144
_MAX_RESPONSE_DEPTH = 8


def _is_bare_response_path(value: str) -> bool:
    """Whether ``value`` is a bare ``@<file>`` response word to expand.

    Broader than the ``-unit @<file>`` grammar (:func:`_is_unit_response_path`,
    which still guards unit values verbatim): stock GHC expands a bare
    response word whatever its relative shape, so ``@./r.txt``,
    ``@sub/../r.txt`` and absolute ``@/abs/r.txt`` stage files ride
    here too (w275: the ``./`` and ``..`` forms previously fell through
    to the source-positional refusal). Hygiene is unchanged: ``@``
    plus a nonempty path with no NUL/CR/LF/whitespace, never dash-led,
    no empty components (``a//b``, trailing ``/``); ``.``/``..``
    components and a leading ``/`` are admitted because the word only
    ever names this compile's own staged response file, whose bytes
    then face the exact flag classifier below.
    """
    if not value.startswith('@') or len(value) < 2:
        return False
    path = value[1:]
    if any(c in path for c in '\0\r\n \t') or path.startswith('-'):
        return False
    parts = path.split('/')
    if path.startswith('/'):
        parts = parts[1:]
    return bool(parts) and all(
        part in ('.', '..') or _WORKDIR_COMPONENT_RE.fullmatch(part) is not None
        for part in parts)


def _expand_response_args(argv: list[str], _stack: tuple = (),
                          _depth: int = 0) -> list[str]:
    """Expand bare ``@<file>`` response words (never a ``-unit`` value)."""
    if _depth > _MAX_RESPONSE_DEPTH:
        raise AdapterError('response file nesting exceeds %d levels'
                           % _MAX_RESPONSE_DEPTH)
    expanded: list[str] = []
    after_unit = False
    for arg in argv:
        if isinstance(arg, str) and arg.startswith('@') and not after_unit \
                and _is_bare_response_path(arg):
            rel = arg[1:]
            path = Path(os.path.abspath(Path.cwd() / rel))
            key = str(path)
            if key in _stack:
                raise AdapterError('response file cycle at @%s (fail closed)' % rel)
            try:
                raw = path.read_bytes()
            except OSError as error:
                raise AdapterError('response file @%s not found or unreadable: %s'
                                   % (rel, error)) from error
            if len(raw) > _MAX_RESPONSE_BYTES:
                raise AdapterError('response file @%s exceeds %d bytes'
                                   % (rel, _MAX_RESPONSE_BYTES))
            try:
                tokens = shlex.split(raw.decode('utf-8', errors='strict'))
            except (UnicodeError, ValueError) as error:
                raise AdapterError('response file @%s is not strict UTF-8/'
                                   'shell words: %s' % (rel, error)) from error
            nested = _expand_response_args(tokens, _stack + (key,),
                                           _depth + 1)
            expanded.extend(nested)
            # A response file ending on ``-unit`` makes the NEXT outer
            # word its value: it rides verbatim like any ``-unit``
            # value, never expanded as a bare response word (w275).
            after_unit = bool(nested) and nested[-1] == '-unit'
        else:
            expanded.append(arg)
            after_unit = arg == '-unit'
    return expanded


def compile_arguments(argv: list[str],
                      installed: object = None,
                      backpack_lane: bool = False,
                      backpack_typecheck_lane: bool = False,
                      checked_c_environ: Mapping[str, str] | None = None,
                      checked_c_out: dict | None = None,
                      production_lane: bool = False,
                      backpack_elaborate_lane: bool = False,
                      cmdline_diag_out: dict | None = None) -> list[str]:
    """Translate structural link mode only; never drop an explicit GHC flag.

    Sole exceptions: the exact ``-static`` / ``-fPIC`` native-linkage
    selectors (see Note [Adapter dropped native-linkage selectors])
    and an inert GHC C dialect (see Note [Adapter inert GHC C dialect
    option]). Every surviving token keeps its order and repeats.

    ``installed`` is optional package evidence (see
    :func:`installed_package_units`): genuine boot units resolved
    from the active package-db / bootlib index ride beside the
    adapter profile; ``None`` keeps the profile-only default.
    ``backpack_lane`` defaults off (the jar lane has no Backpack
    elaboration, so ``--backpack`` keeps its lane refusal); only a
    bound native GHC target enables it, and then only the exact
    upstream ``simple_build`` backpack shape rides (see Note
    [W294 native-target Backpack shape]).
    ``backpack_typecheck_lane`` (production target, gated in
    :func:`main` on a bound production boot jar) enables only the
    typecheck-only sub-shape (see Note [Back121 Backpack
    typecheck-only lane]); compile-mode rows are never rewritten.
    ``checked_c_environ`` (production target only, gated in
    :func:`main`) enables the checked-C companion lane: one explicitly
    supplied ``.c`` positional in a real ``-o`` link recipe, or in the
    no-output ``--make`` default-output shape (see Note [Adapter
    checked-C no-output --make default output]), is validated
    against the pinned index in :mod:`checked_c_companion` (exact
    staged names+hashes), stripped from the forwarded Haskell argv,
    and its plain basename plus the exact validated index path are
    recorded in ``checked_c_out`` (``c_source``/``index``) for
    :func:`main` to hand to the compiler after production-argv
    translation; the compiler revalidates independently and no
    binding env value is accepted or emitted. Without
    ``checked_c_environ``, ``.c`` keeps the legacy refusal.

    Exact spelling allowlist only: the four hiefile-cluster spellings
    (the typecheck-only spelling, the two IDE-info spellings, and the
    HIE-dump spelling) ride verbatim to the installed native CLI --
    the pinned real-GHC frontend validates them loudly (typecheck-only
    success with no documents, ``.hie`` files written and validated).
    GHC ``-X`` language toggles (``-X<Name>`` / ``-XNo<Name>``, leading
    uppercase) and the blessed boot-unit spellings (``-package`` /
    ``-package=`` for ``template-haskell`` / ``bytestring`` /
    ``ghc-prim`` / ``ghc`` / ``ghc-bignum``, plus the pinned w254 trio
    ``stm`` / ``containers`` / ``text`` staged into the package-db env,
    each with GHC's optional module-renaming suffix (see Note
    [Adapter package renaming suffix]), plus ``-working-dir`` /
    ``-working-dir=``) ride
    verbatim too: every upstream ``th/`` / ``quotes/`` /
    ``quasiquotation/`` member carries them via ``extra_hc_opts``,
    and the pinned frontend validates each loudly. The cluster's
    remaining exact flag shapes
    ride likewise: output-normalization spellings
    (``_OUTPUT_NORMALIZATION_FLAGS``), oracle-compared diagnostic dumps
    (``_ORACLE_DUMP_FLAGS``), diagnostic-behavior toggles
    (``_DIAGNOSTIC_TOGGLES``), type-printing toggles
    (``_PRINT_TOGGLES``), exact lint spellings (``_LINT_FLAGS``),
    the interface-output spelling (``_INTERFACE_SPELLINGS``),
    the output-path suffix spellings (``_SUFFIX_PATH_FLAGS``:
    ``-hisuf``/``-osuf``/``-hiesuf``/``-ohi``, space/``=``/joined;
    see Note [Adapter output-path suffix and keep-files flags])
    and the keep-files booleans (``_KEEP_FILES_FLAGS``),
    exact codegen spellings (``_CODEGEN_TOGGLES``), the info-table
    codegen spelling (``_INFO_TABLE_TOGGLES``; see Note [Adapter
    info-table codegen toggle]), the exact HPC
    coverage spelling (``_HPC_FLAGS``; see Note [Adapter HPC
    coverage flag]), the exact Safe Haskell trust toggles
    (``_SAFE_HASKELL_TOGGLES``; see Note [Adapter Safe Haskell trust
    flags]), demand/arity and
    specialisation optimizer spellings (``_OPTIMIZER_TOGGLES``; see
    Note [Adapter demand/arity optimizer toggles] and Note [Adapter
    specialisation optimizer toggles]), the allocator and loop
    codegen spellings (``_ALLOCATOR_LOOP_TOGGLES``; see Note
    [Adapter allocator and loop codegen toggles]), the exact
    preprocessing spelling (``_CPP_FLAGS``), the ``-haddock``
    doc-mode spelling (``_HADDOCK_FLAGS``), the
    ``-fhide-source-paths`` rendering spelling
    (``_SOURCE_PATH_FLAGS``), and the ``-with-rtsopts`` value flag in
    space form (consumed literally, even dash-led, exactly like GHC)
    and ``=``-joined form -- every one evidenced by live ``all.T``
    rows (job-0119 for the last three families) and validated loudly
    by the pinned frontend. The upstream default ``TEST_HC_OPTS``
    line rides too (see Note [Adapter upstream default
    TEST_HC_OPTS]): dump-control spellings
    (``_DUMP_CONTROL_FLAGS``), the evidenced unbounded dumps
    (``_UNBOUNDED_DUMP_FLAGS``), the C-source lane marker
    (``_NO_HS_MAIN_FLAGS``), package-db suppression
    (``_PACKAGE_DB_SUPPRESSION_FLAGS``), the explicit
    package-visibility spelling (``_HIDE_ALL_PACKAGES_FLAGS``; see
    Note [Adapter explicit package visibility flag]), the RTS link
    option (``_RTS_LINK_FLAGS``), diagnostic-rendering spellings
    (``_RENDERING_FLAGS``), the warning-behavior spelling
    (``_WARNING_ERROR_FLAGS``), debug-output suppression
    (``_DEBUG_OUTPUT_FLAGS``), check-output spellings
    (``_CHECK_OUTPUT_FLAGS``), the no-link mode (``_NO_LINK_FLAGS``),
    and version-macro suppression (``_VERSION_MACRO_FLAGS``) -- every
    one forwarded verbatim and validated loudly by the pinned
    frontend, exactly like the native oracle run. The remaining valid GHC families ride by pinned
    grammar, never by test name: bare ``-O`` (the documented
    ``-O1`` alias, carried by driver ``compile`` rows), ``-v1``
    verbosity (driver multimod rows), ``-fwarn-`` / ``-fno-warn-``
    warning controls (``warnings/``, ``pmcheck/``, ...), pinned
    ``-W`` / ``-Wall`` / ``-Werror`` groups, ``-W<name>`` /
    ``-Wno-<name>`` spellings for ``_WARNING_NAMES``
    (``warnings/``, ``unsatisfiable/``, ``pmcheck/``, ...) and the
    ``-Werror=<name>`` / ``-Wno-error=<name>`` payload spellings for
    the same pinned names (see ``_is_warning_error_payload``),
    ``-W<cat>`` / ``-Wno-<cat>`` spellings for valid ``x-`` custom
    warning categories (see ``_is_custom_warning_flag``),
    ``-unit`` / ``-main-is`` value pairs (multiple-home-unit and
    module entry-point rows, riding beside ``-i<dir>`` includes and
    ``-working-dir`` scopes on the same ``--make`` lane), the blessed
    boot-unit value flag plus
    the pinned w254 trio (``-package`` space and ``=`` spellings, each
    with the optional renaming suffix; see
    Note [Adapter blessed boot-package value flag], Note [W254
    pinned boot-package and CLI-banner compat], and Note [Adapter
    package renaming suffix]), the Safe Haskell trust value flags
    (``-trust`` / ``-distrust`` space and ``=`` spellings; see Note
    [Adapter Safe Haskell trust flags]), the working-directory value
    flag (``-working-dir`` space and ``=`` spellings; see Note
    [Adapter working-directory value flag]), the home-unit identity
    value flag (``-this-unit-id`` space and ``=`` spellings; see
    Note [Adapter home-unit identity value flag]), the
    pretty-printing width
    value flag (``-dppr-cols`` ``=``-joined and joined spellings;
    see Note [Adapter pretty-printing width value flag]), the
    unique-seed value flags (``-dunique-increment=`` /
    ``-dinitial-unique=`` signed-decimal payloads; see Note
    [Adapter unique-seed value flags]),
    joined ``-i<dir>`` import paths
    (``parser:T17045b`` multimod rows), safe C-compiler warning
    controls (``-optc`` glued / ``=``-joined / value-flag spellings
    for ``-w`` / ``-W`` / ``-W<name>`` / ``-Wno-<name>``;
    ``ffi/should_compile`` rows; see ``_is_optc_warning``; inert
    dialects are Note [Adapter inert GHC C dialect option]), and
    module-name source positionals (``testlib.simple_build`` passes
    the runner's ``top_mod`` verbatim: ``--make -o <name> <name>``,
    ``--make <Module>``; ``extras_build`` compiles module-named
    extras with ``-c``; hyphenated multiunit dummy targets ride
    since W294 -- see Note [W294 hyphenated multiunit dummy
    targets]), and the per-test parallelism spellings ``-j`` /
    ``-j<N>`` (``N`` positive) on the ``--make`` lane only (see
    Note [W294 per-test parallelism on the --make lane]). A parsed
    nonpositive count produces GHC's syntax diagnostic on every lane.
    See Note [Adapter nonpositive -j count banner].
    Deliberately no generic namespace escape: spelling variants such
    as ``-dcore-lint=yes``, still-unevidenced unbounded dumps,
    the interpreter toggle
    (``-fexternal-interpreter``) and neighboring unlisted ``-f``
    toggles (``-fshow-valid-hole-fits``, ``-fno-distinct-constructor-tables``,
    ``-fno-regs-graph``, ``-fno-loopification``,
    ...), optimizer/codegen
    toggles beyond the evidenced ``_CODEGEN_TOGGLES`` /
    ``_INFO_TABLE_TOGGLES`` / ``_OPTIMIZER_TOGGLES`` /
    ``_ALLOCATOR_LOOP_TOGGLES`` spellings,
    profiling/threaded/dynamic
    flags (other than the evidenced ``-fhpc`` coverage spelling,
    which rides via ``_HPC_FLAGS``), the GHCi flag
    (``-ignore-dot-ghci``: no interpreter lane),
    dependency mode (``-M``: makefile-dependency output, never a
    compile), package-database spellings beyond the suppression
    and visibility spellings
    (``-package-db``, ``-package-id``; the trust
    value flags ``-trust`` / ``-distrust`` and the toggles
    ``-fpackage-trust`` / ``-distrust-all-packages`` ride their own
    Safe Haskell lane instead -- see Note [Adapter Safe Haskell
    trust flags]),
    ``-hidir`` / ``-odir`` (no such lane; ``-outputdir`` rides only
    on the ``--make`` lane under the working-dir value grammar --
    see Note [W298 make-lane bytecode/breakpoint/rtsopts/custom-payload
    lanes]), bare ``-i`` (which would
    clear the import path), C-toolchain companions (``-pgmP`` /
    ``-pgmL``, ``-D`` / ``-U`` / ``-I``, ``-optP*`` / ``-optl*`` /
    non-warning ``-optc`` payloads -- safe C warning controls ride
    via ``_is_optc_warning``; inert dialects are Note [Adapter inert
    GHC C dialect option]),
    ``--backpack`` (no Backpack elaboration on the jar lane; the
    unit-identity companions ``-unit-id`` /
    ``-instantiated-with``, space and ``=`` spellings, refuse on the
    same lane signal instead of riding or rewriting -- see Note
    [Adapter Backpack unit-flag lane refusal] -- while the exact
    upstream backpack shape rides only on the native-target lane
    behind ``backpack_lane``; see Note [W294 native-target
    Backpack shape]), JVM-style ``-Xss`` /
    ``-Xmx``, unpinned/unknown
    ``-W`` spellings (``-Wfoo``, ``-Wbar``, ``-Wfoobar``,
    warning-group categories -- the deliberate invalid-warning probes
    in the ``driver`` invalid-warning rows keep refusing
    here: there is no warning-emission lane on this seam, so the
    adapter fails closed before exec instead of forging a quietly
    passing compile) and the remaining ``-W``
    ``=``-payload spellings beyond the custom-category payloads
    riding on the ``--make`` lane (see Note [W298 make-lane
    bytecode/breakpoint/rtsopts/custom-payload lanes]:
    ``-Werror=<unpinned-group>``, ``-Wwarn=<unpinned-name>``,
    ``-Wno-error=<unpinned-name>``), other ``=``-payload
    spellings beyond the pinned ``=never`` / ``=always`` rendering
    pairs, the evidenced ``-with-rtsopts=`` value form, the
    ``-dppr-cols`` width value lane (see Note [Adapter
    pretty-printing width value flag]), and the unique-seed value
    lane (see Note [Adapter unique-seed value flags])
    (``-frefinement-level-hole-fits=2``, ``-rtsopts=all``),
    non-``.hs`` inputs
    (``.cmm``; ``.hs-boot`` rides only on the ``-c`` compile-only
    lane, see Note [Adapter explicit .hs-boot compile-only lane];
    Cmm has no JVM
    lane; ``.c`` C companions refuse with a lane-naming message --
    there is no C toolchain lane on this JVM target, so a
    ``foreign import ccall`` companion can never link into the
    packaged JAR (the validated production checked-C lane above is
    the sole exception) -- and every other non-source positional keeps the
    generic link-profile refusal; ``.lhs`` rides like ``.hs`` (see
    Note [W297 deterministic .lhs unlit lane]) since the installed
    CLI unlits it in-process, deterministically, with no external
    ``unlit`` binary), unblessed ``-package`` /
    ``-package=`` values (``foo``, ``boguspkg``, ``base``, ...; the
    pinned w254 trio ``stm`` / ``containers`` / ``text`` rides both
    spellings and stages, see Note [W254 pinned boot-package and
    CLI-banner compat]), malformed ``-working-dir`` / ``-working-dir=``
    values (missing, flag-led, absolute, traversal, blank,
    whitespace/NUL-carrying), and any other ``-working-dir``
    neighbor still refuse here (see
    ``test_lint_spelling_variants_are_not_a_generic_ghc_argument_escape``),
    exactly like the pre-existing ``-dcore-lint``/``-v0`` exact entries.
    GHC-CLI-shaped refusals instead emit GHC's own banner bytes
    with GHC's exit code 1 (``GhcCliError``; ``should_fail`` goldens
    compare stderr): a trailing bare ``-I`` with no include directory
    (driver:T12625), any otherwise-unknown ``--long`` flag, a parsed
    nonpositive ``-j`` count, and a trailing bare check flag without
    its required argument. An ``-I`` with a value, joined ``-I<dir>`` spellings, bare ``--``,
    and single-dash unknowns (``-bogus-new-flag``) keep the lane
    refusals above. The one single-dash exception is a misspelt
    joined ``-rtsopts=<letters>`` mode, which rides to the pinned
    frontend's own unrecognised-flag diagnostic instead (see Note
    [rtsopt150 malformed joined -rtsopts mode diagnostic]).
    The ``+RTS ... -RTS`` word bracket rides verbatim in order (see
    Note [Adapter RTS bracket forwarding]): only a NUL/CR/LF smuggled
    inside a bracket word refuses here.
    """
    # See Note [W271 response-file and unit-lane propagation]: bare
    # ``@<file>`` words expand here (the ``-unit`` value never does),
    # so every expanded token faces the exact classifier below.
    argv = _expand_response_args(list(argv))
    # See Note [W298 make-lane bytecode/breakpoint/rtsopts/custom-payload lanes]
    # and the ``-outputdir`` branch below: recipe invocations spell
    # ``-outputdir <dir>`` before ``--make``, so the lane gate scans
    # the whole argv instead of the already-seen prefix.
    make_anywhere = '--make' in argv
    forwarded, sources = [], []
    boot_sources = []
    boot_working_dir = None
    deferred_trust_error = None
    checked_c_seen, checked_c_binding = False, None
    checked_c_source, checked_c_index = None, None
    output, make_seen, opt_seen = None, False, False
    compile_only = False
    unit_at_seen = False
    backpack_seen = False
    unknown_warnings = []
    backpack_stem = None
    backpack_outputdir_seen = False
    fno_code_seen = False
    asm_seen = cmm_dump_seen = False
    object_code_seen = False
    c_dialect_seen = False
    no_hs_main_seen = False
    check_operand_at = -1
    index = 0
    while index < len(argv):
        arg = argv[index]
        if arg == '--make':
            if make_seen:
                raise AdapterError('duplicate --make')
            make_seen = True  # native CLI always performs the real whole-source link
        elif arg == '-c':
            # Note [Adapter compile-only lane]
            # Upstream should_compile tests invoke {{compiler}} -c src
            # flags (testlib simple_build, non-link branch): compile-only
            # with no link step. The installed CLI owns that lane
            # (.hs -> .jstg -> .class, no :Main.main entry, no fat-JAR
            # packaging); the adapter forwards the exact token verbatim
            # and only relaxes the invocation profile below (at least
            # one .hs source, -o optional). Repeats ride like every
            # other repeat-preserving flag; the pinned CLI validates
            # the combination (e.g. with --make) loudly.
            compile_only = True
            forwarded.append(arg)
        elif arg == '-o':
            index += 1
            if output is not None or index == len(argv) or not argv[index] \
                    or argv[index].startswith('-'):
                raise AdapterError('need one nonempty -o output path')
            output = argv[index]
            forwarded.extend([arg, output])
        elif arg.startswith('-o') and len(arg) > 2 and arg[2] != '=' \
                and not arg.startswith(('-odir', '-hidir', '-opt',
                                        '-outputdir')) \
                and _suffix_path_flag(arg) is None:
            # Joined -o<path> spelling: production_argv admits it as
            # the same one-output link trigger, so ride it whole
            # under the pair form's validation (one nonempty,
            # non-flag-like output; duplicates refuse) instead of
            # refusing a shape the door supports -- including when
            # it arrives via an expanded (nested) response file.
            # The ``-o=`` spelling, suffix-path flags (-ohi/-osuf),
            # and -odir/-hidir/-opt/-outputdir neighbours keep
            # their existing lanes below.
            if output is not None or arg[2:].startswith('-') \
                    or any(c in arg[2:] for c in '\0\r\n'):
                raise AdapterError('need one nonempty -o output path')
            output = arg[2:]
            forwarded.append(arg)
        elif arg in ('-O', '-O0', '-O1', '-O2'):
            # Note [Adapter bare -O alias]: bare -O is GHC's documented
            # -O1 alias (a driver should_compile row plus its 170
            # sibling all.T rows ride it). It forwards verbatim and
            # counts as an explicit opt level like every other -O<n>,
            # so the harness -O0 default still yields exactly when no
            # opt level is present.
            opt_seen = True
            forwarded.append(arg)  # preserve order: per-test levels follow default -O0
        elif arg in ('-v0', '-v1'):
            forwarded.append(arg)  # exact verbosity spellings, order/repeats kept
        elif make_seen and _JOBS_RE.fullmatch(arg) is not None:
            # See Note [W294 per-test parallelism on the --make lane]:
            # bare ``-j`` / ``-j<N>`` (N positive) rides verbatim only
            # on the whole-graph lane; off that lane (plain link
            # profile) positive spellings keep the generic
            # fail-closed refusal below.
            forwarded.append(arg)
        elif index != check_operand_at and _jobs_count_nonpositive(arg):
            # See Note [Adapter nonpositive -j count banner].
            raise GhcCliError(pkg_compat.jobs_syntax_banner())
        elif arg in _DROPPED_NATIVE_LINKAGE_FLAGS:
            # See Note [Adapter dropped native-linkage selectors]:
            # the exact ``-static`` / ``-fPIC`` selectors have no JVM
            # lane (position-independent bytecode, unconditional JAR
            # RTS packaging), so they drop cleanly -- never forwarded,
            # never refused. Order/repeats of survivors are preserved;
            # neighbours (``-fpic``, ``-fno-PIC``, ``-dynamic``,
            # ``=`` payloads) keep the generic fail-closed refusal.
            pass
        elif arg in _CPP_FLAGS:
            forwarded.append(arg)  # exact preprocessing spelling; real GHC validates
        elif _is_warning_flag(arg):
            forwarded.append(arg)  # pinned warning group/flag; real GHC validates
        elif _is_custom_warning_flag(arg):
            # See Note [Adapter custom warning categories]: the
            # ``-W`` / ``-Wno-`` polarity pair for valid ``x-``
            # categories; the pinned frontend validates each loudly.
            forwarded.append(arg)
        elif arg in _LINT_FLAGS:
            forwarded.append(arg)  # exact lint spelling; real GHC validates
        elif arg in ('-fno-code', '-fwrite-ide-info',
                     '-fvalidate-ide-info', '-ddump-hie'):
            if arg == '-fno-code':
                fno_code_seen = True
            forwarded.append(arg)  # exact hiefile spellings; real GHC validates
        elif arg in _INTERFACE_SPELLINGS:
            forwarded.append(arg)  # exact interface-output spelling
        elif arg in _KEEP_FILES_FLAGS:
            # See Note [Adapter output-path suffix and keep-files
            # flags]: exact keep-files booleans beside the riding
            # ``-no-keep-hi-files``; the pinned frontend validates
            # each loudly. ``=`` payloads on these booleans refuse
            # on the generic lane below.
            forwarded.append(arg)
        elif _suffix_path_flag(arg) is not None:
            # See Note [Adapter output-path suffix and keep-files
            # flags]: ``-hisuf``/``-osuf``/``-hiesuf``/``-ohi`` in
            # space, ``=``-joined and joined spellings. The space
            # form consumes the next token only when it is a safe
            # relative suffix/path word (never a flag, absolute,
            # traversing, blank, or whitespace/NUL-carrying word);
            # joined/``=`` payloads face the same grammar. The
            # pinned frontend validates each spelling loudly.
            _sflag, _spayload = _suffix_path_flag(arg)  # type: ignore[misc]
            if _spayload is None:
                index += 1
                if index >= len(argv) or not _is_suffix_path_value(argv[index]):
                    raise AdapterError(
                        '%s needs one relative suffix/path value '
                        '(no absolute/traversal/blank/whitespace/NUL '
                        'input, never a flag)' % _sflag)
                forwarded.extend([arg, argv[index]])
            elif not _is_suffix_path_value(_spayload):
                raise AdapterError(
                    '%s needs one relative suffix/path payload '
                    '(no absolute/traversal/blank/whitespace/NUL '
                    'input)' % _sflag)
            else:
                forwarded.append(arg)
        elif arg in _OUTPUT_NORMALIZATION_FLAGS:
            forwarded.append(arg)  # exact output-normalization spelling
        elif arg in _ORACLE_DUMP_FLAGS:
            forwarded.append(arg)  # exact oracle-compared dump spelling
        elif arg in _PRINT_TOGGLES:
            forwarded.append(arg)  # exact type-printing toggle
        elif arg in _DIAGNOSTIC_TOGGLES:
            forwarded.append(arg)  # exact diagnostic-behavior toggle
        elif production_lane and arg in ("-fasm", "-ddump-cmm-from-stg"):
            # See Note [Native Cmm diagnostics on JVM no-link builds].
            asm_seen |= arg == "-fasm"
            cmm_dump_seen |= arg == "-ddump-cmm-from-stg"
            forwarded.append(arg)
        elif arg == _OBJECT_CODE_FLAG:
            # See Note [Adapter -fobject-code production mode]:
            # exact compiled-mode selector rides verbatim, in order;
            # GhcdMain's make parser consumes it. The post-scan gates
            # refuse it beside -fno-code (any order) and off both
            # the executable link lane and explicit -c.
            object_code_seen = True
            forwarded.append(arg)
        elif arg in _CODEGEN_TOGGLES:
            forwarded.append(arg)  # exact codegen spelling; real GHC validates
        elif arg in _FORCE_RECOMP_FLAGS:
            forwarded.append(arg)  # exact force-recomp spelling; real GHC validates
        elif arg in _PIXEL_W172_TOGGLES or arg in _DEBUG_INFO_FLAGS \
                or arg in _PIXEL_W173_TOGGLES \
                or arg == _MAX_RELEVANT_BINDS_OFF \
                or _MAX_RELEVANT_BINDS_RE.fullmatch(arg) is not None \
                or arg in _PINNED_FRONTEND_TOGGLES \
                or _REDUCTION_DEPTH_RE.fullmatch(arg) is not None \
                or _MAX_PMCHECK_MODELS_RE.fullmatch(arg) is not None \
                or _dppr_user_length_flag(arg) \
                or _REFINEMENT_LEVEL_RE.fullmatch(arg) is not None:
            # See Note [Pixel adapter flag classification].
            forwarded.append(arg)
        elif arg in _ALLOCATOR_LOOP_TOGGLES:
            # See Note [Adapter allocator and loop codegen toggles]:
            # exact allocator/loop spellings; the pinned frontend
            # validates each loudly.
            forwarded.append(arg)
        elif arg in _HPC_FLAGS:
            # See Note [Adapter HPC coverage flag]: exact coverage
            # spelling; the pinned frontend validates it loudly.
            forwarded.append(arg)
        elif arg in _SAFE_HASKELL_TOGGLES:
            # See Note [Adapter Safe Haskell trust flags]: exact
            # Safe Haskell toggle spellings; the pinned frontend
            # validates each loudly.
            forwarded.append(arg)
        elif arg in _INFO_TABLE_TOGGLES:
            # See Note [Adapter info-table codegen toggle]: exact
            # codegen spelling; the pinned frontend validates it
            # loudly.
            forwarded.append(arg)
        elif production_lane and arg in _PRODUCTION_INERT_FLAGS:
            # See Note [W299 production-lane inert flags, elaboration
            # and MHU units]: exact JVM-inert spellings ride only on
            # the production lane, where main strips them before the
            # production door; other lanes keep the pinned refusals.
            forwarded.append(arg)
        elif arg in _OPTIMIZER_TOGGLES:
            # Note [Adapter demand/arity optimizer toggles]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Seven live upstream ``compile`` demand/arity goldens
            # (``dmdanal`` ``T18894`` / ``T18894b`` / ``T20510`` /
            # ``T20817`` / ``T21150`` and ``cpranal`` ``T18401`` /
            # ``T18824``) need one optimizer pass toggle beside the
            # already-riding dump/normalization spellings:
            # ``-flate-dmd-anal`` (late demand analysis, after
            # SpecConstr: the ``cpranal`` comment records that
            # ``T18401`` needs it) and ``-fno-call-arity``
            # (``T18894b`` pins ``Arity=2`` with call-arity off).
            # ``Session.hs`` defines both as ordinary ``flagSpec``
            # entries (``Opt_LateDmdAnal``, ``Opt_CallArity``), so
            # the pinned real-GHC frontend implements them
            # identically to stock; the demand dumps they feed
            # (``-ddump-dmdanal`` / ``-ddump-exitify``, drained in
            # the same batch) are oracle-compared on stderr, exactly
            # like the riding ``-ddump-simpl`` lane. Exact spellings
            # only (never a per-test list): the unevidenced reverse
            # polarities and every neighboring ``-f`` toggle refuse,
            # fail-closed, and the pinned frontend remains the loud
            # validator of each forwarded spelling. Pure pipeline:
            # no execution model, no package surface.
            # Note [Adapter specialisation optimizer toggles]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Eight live upstream ``simplCore`` specialisation goldens
            # (``T13873`` / ``T17366`` / ``T17366_AR`` / ``T25703`` /
            # ``T25703a`` carrying ``-fpolymorphic-specialisation``;
            # ``T17810`` / ``T20200KG`` / ``T22715_2`` carrying
            # ``-fspecialise-aggressively``) need one specialisation
            # pass toggle beside the already-riding dump/opt/verbose
            # spellings (``-ddump-rules`` / ``-ddump-rule-firings``,
            # ``-O`` / ``-O2``, ``-v0``, ``-dcore-lint``). The
            # goldens compare the specialisation output itself on
            # stderr (``grep_errmsg`` for ``SPEC`` rules and rule
            # firings), so forwarding preserves golden semantics
            # exactly like the riding dump lanes: the pinned
            # real-GHC frontend implements both spellings
            # identically to stock (ordinary ``flagSpec`` entries
            # ``Opt_PolymorphicSpecialisation`` /
            # ``Opt_SpecialiseAggressively`` in ``Session.hs``).
            # Exact spellings only (never a per-test list): the
            # unevidenced reverse polarities
            # (``-fno-polymorphic-specialisation``,
            # ``-fno-specialise-aggressively``) and every neighboring
            # ``-f`` toggle (``-fstrictness``,
            # ``-fworker-wrapper``, ``-flate-specialise``, ...)
            # refuse, fail-closed, and the pinned frontend remains
            # the loud validator of each forwarded spelling. Pure
            # pipeline: no execution model, no package surface.
            # (``-fspec-constr``, ``-fworker-wrapper-cbv`` and
            # ``-fno-worker-wrapper`` ride via ``_OPTIMIZER_TOGGLES``;
            # see Note [Adapter SpecConstr and worker-wrapper
            # optimizer toggles]).
            # Note [Adapter interface-pragma and full-laziness optimizer toggles]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Five live upstream simplifier-pipeline goldens need one
            # inlining/interface or float-out toggle beside the
            # already-riding dump/opt spellings (``-ddump-simpl``,
            # ``-dsuppress-uniques``, ``-dno-typeable-binds``,
            # ``-O`` / ``-O2``): ``simplCore`` ``T22112``
            # (``-fexpose-all-unfoldings``: expose every unfolding
            # to the simplifier so the golden's ``never matches``
            # output is stable), ``simplCore`` ``T22272``
            # (multimod: ``-fexpose-all-unfoldings`` with
            # ``-fno-omit-interface-pragmas`` and
            # ``-fno-ignore-interface-pragmas``: keep interface
            # pragmas and unfoldings visible across the home-unit
            # boundary), ``driver`` ``T22048`` (``only_ways``
            # ``normal``: ``-fomit-interface-pragmas`` drops
            # interface pragmas so the ``_rule`` grep output is
            # stable), and ``simplCore`` ``T22347`` / ``T22347a``
            # (``-O`` / ``-O2``: ``-fno-full-laziness`` disables
            # float-out so the golden output is stable). The goldens
            # compare the simplifier output itself on stderr
            # (``grep_errmsg``) or compile cleanly under ``normal``,
            # so forwarding preserves golden semantics exactly like
            # the riding dump lanes: the pinned real-GHC frontend
            # implements every spelling identically to stock
            # (ordinary ``flagSpec`` entries
            # ``Opt_ExposeAllUnfoldings``, ``Opt_OmitInterfacePragmas``,
            # ``Opt_IgnoreInterfacePragmas``, ``Opt_FullLaziness`` in
            # ``Session.hs``). Exact spellings only (never a per-test
            # list): the unevidenced reverse polarities
            # (``-fno-expose-all-unfoldings``; ``-ffull-laziness``
            # and ``-fignore-interface-pragmas`` ride separately,
            # see Note [Adapter pinned-frontend toggles])
            # and every neighboring ``-f`` toggle (``-fstrictness``,
            # ``-fworker-wrapper``, ``-flate-specialise``, ...)
            # refuse, fail-closed, and the pinned frontend remains
            # the loud validator of each forwarded spelling. Pure
            # pipeline: no execution model, no package surface.
            # Note [Adapter SpecConstr and worker-wrapper optimizer toggles]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Three live upstream SpecConstr/worker-wrapper goldens need
            # one call-pattern specialisation or worker-wrapper toggle
            # beside the already-riding dump/opt/width spellings
            # (``-ddump-simpl``, ``-dsuppress-uniques``,
            # ``-dno-typeable-binds``, the ``-dppr-cols`` width value
            # lane, ``-O`` / ``-O2``): ``simplCore`` ``T26615``
            # (multimod: ``-fspec-constr`` specialises the overloaded
            # call the golden greps for), ``simplCore``
            # ``OpaqueNoStrictArgWW`` (``-fworker-wrapper-cbv``
            # keeps the call-by-value strict-argument worker the
            # golden greps for), and ``arityanal`` ``T21755``
            # (``-fno-worker-wrapper`` disables worker-wrapper
            # splitting so the ``Arity=`` dump is stable). The goldens
            # compare the simplifier output itself on stderr
            # (``grep_errmsg``), so forwarding preserves golden
            # semantics exactly like the riding dump lanes: the pinned
            # real-GHC frontend implements every spelling identically
            # to stock (ordinary ``flagSpec`` entries
            # ``Opt_SpecConstr``, ``Opt_WorkerWrapperUnlift``,
            # ``Opt_WorkerWrapper`` in ``Session.hs``). Exact spellings
            # only (never a per-test list): the unevidenced reverse
            # polarities (``-fno-spec-constr``,
            # ``-fno-worker-wrapper-cbv``) and the zero-row positive
            # polarity (``-fworker-wrapper``), and every neighboring
            # ``-f`` toggle (``-fstrictness``, ``-fexitification``,
            # ``-flate-specialise``, ``-fliberate-case``,
            # ``-fspec-constr-keen``, ``-fpedantic-bottoms``, ...) and
            # sibling dumps (``-ddump-worker-wrapper``,
            # ``-ddump-dmd-signatures``, ``-ddump-cpr-signatures``,
            # ``-ddump-spec-constr``, ...) refuse, fail-closed, and
            # the pinned frontend remains the loud validator of each
            # forwarded spelling. Pure pipeline: no execution model,
            # no package surface.
            forwarded.append(arg)  # exact optimizer spelling; real GHC validates
        elif arg in _DUMP_CONTROL_FLAGS:
            forwarded.append(arg)  # exact dump-control spelling; real GHC validates
        elif arg in _UNBOUNDED_DUMP_FLAGS:
            forwarded.append(arg)  # exact simpl-dump spelling; honest golden compare
        elif arg in _FLAGS8_DUMP_FLAGS:
            # See Note [Adapter flags8 simplifier dumps and traces]:
            # exact dump/trace spellings; the pinned frontend
            # validates each loudly.
            forwarded.append(arg)
        elif arg in _JSON_DUMP_FLAGS:
            # See Note [Adapter -ddump-json legacy dump]: exact
            # legacy token, verbatim (never translated); the
            # pinned frontend emits its deprecation warning and
            # JSON stream itself.
            forwarded.append(arg)
        elif arg in _NO_HS_MAIN_FLAGS:
            no_hs_main_seen = True
            forwarded.append(arg)  # exact C-source lane marker; pinned CLI owns link
        elif arg in _PACKAGE_DB_SUPPRESSION_FLAGS:
            forwarded.append(arg)  # exact hermetic no-op; real GHC validates
        elif arg in _HIDE_ALL_PACKAGES_FLAGS:
            # See Note [Adapter explicit package visibility flag]:
            # exact visibility spelling; the pinned frontend owns
            # package visibility and validates the combination
            # with each explicit -package loudly.
            forwarded.append(arg)
        elif arg in _RTS_LINK_FLAGS:
            forwarded.append(arg)  # exact link option; runtime +RTS brackets ride verbatim
        elif make_seen and arg in _BYTECODE_MAKE_FLAGS:
            # See Note [W298 make-lane bytecode/breakpoint/rtsopts/custom-payload lanes].
            forwarded.append(arg)  # exact selector; pinned frontend validates
        elif make_seen and arg in _BREAKPOINT_OFF_FLAGS:
            forwarded.append(arg)  # exact off polarity; pinned frontend validates
        elif make_seen and arg.startswith("-rtsopts=") \
                and arg[len("-rtsopts="):] in _RTSOPTS_MAKE_PAYLOADS:
            forwarded.append(arg)  # exact payload; installed CLI owns the mode
        elif _is_malformed_rtsopts_flag(arg):
            # See Note [rtsopt150 malformed joined -rtsopts mode
            # diagnostic]: a misspelt joined mode rides verbatim on
            # every lane so the pinned frontend renders its own
            # unrecognised-flag diagnostic (exit 1); it can never
            # compile, so no valid semantics ride with it.
            forwarded.append(arg)
        elif arg in _RENDERING_FLAGS:
            forwarded.append(arg)  # exact rendering spelling; real GHC validates
        elif arg in _WARNING_ERROR_FLAGS:
            forwarded.append(arg)  # exact warning-behavior spelling; real GHC validates
        elif _is_warning_error_payload(arg):
            forwarded.append(arg)  # pinned -Werror=/-Wno-error= payload; real GHC validates
        elif _is_warning_group_payload(arg):
            forwarded.append(arg)  # pinned warning-group payload (w273); real GHC validates
        elif make_seen and _is_custom_warning_payload(arg):
            # See Note [W298 make-lane bytecode/breakpoint/rtsopts/custom-payload lanes].
            forwarded.append(arg)  # custom-category payload; real GHC validates
        elif arg in _DEBUG_OUTPUT_FLAGS:
            forwarded.append(arg)  # exact debug-output spelling; real GHC validates
        elif arg in _CHECK_OUTPUT_FLAGS:
            # Pinned GHC registers these as SepArg. The production driver
            # owns the pair. Remember the operand position so a flag-shaped
            # operand cannot trigger a second command-line diagnostic here.
            if index != check_operand_at:
                check_operand_at = index + 1
                if check_operand_at == len(argv):
                    raise GhcCliError(pkg_compat.missing_arg_banner(arg))
            forwarded.append(arg)
        elif arg in _NO_LINK_FLAGS:
            forwarded.append(arg)  # exact no-link mode; pinned CLI owns link/no-link
        elif arg in _VERSION_MACRO_FLAGS:
            forwarded.append(arg)  # exact version-macro spelling; real GHC validates
        elif arg in _HADDOCK_FLAGS:
            forwarded.append(arg)  # exact doc-mode spelling; real GHC validates
        elif arg in _SOURCE_PATH_FLAGS:
            forwarded.append(arg)  # exact rendering spelling; real GHC validates
        elif arg == "-with-rtsopts":
            # Note [Adapter RTS default-options value flag]: the
            # standard GHC value flag (job-0119: 6 rows), the mirror
            # of the already-supported ``-rtsopts`` link option. The
            # space form consumes the next token literally -- even a
            # dash-led RTS value such as ``-T`` (``rts:T17574``),
            # exactly like GHC -- and the pinned frontend validates
            # the value loudly. A missing or NUL/newline-carrying
            # value refuses here (never silently dropped); a value
            # that looks like a source is consumed as the value
            # (again exactly like GHC), so the profile check below
            # fails the sourceless invocation closed.
            index += 1
            if index >= len(argv) or not argv[index] \
                    or any(c in argv[index] for c in '\0\r\n'):
                raise AdapterError(
                    '-with-rtsopts needs one nonempty value '
                    '(no NUL/newline smuggling)')
            forwarded.extend([arg, argv[index]])
        elif arg.startswith("-with-rtsopts="):
            # The ``=``-joined spelling rides whole and consumes
            # nothing further (GHC ``HasArg`` dropEq precedent); an
            # empty or NUL/newline-carrying payload refuses.  Exact
            # ``-with-rtsopts=`` prefix only: no generic ``=`` escape
            # (``-Werror=x-dangerous`` and every other unevidenced
            # payload spelling still refuse; ``-dppr-cols=`` rides
            # via its own value lane).
            payload = arg[len("-with-rtsopts="):]
            if not payload or any(c in payload for c in '\0\r\n'):
                raise AdapterError(
                    '-with-rtsopts= needs a nonempty payload '
                    '(no NUL/newline smuggling)')
            forwarded.append(arg)  # exact value spelling; real GHC validates
        elif arg == "-instantiated-with":
            # See Note [Adapter Backpack unit-flag lane refusal]:
            # this Backpack flag would otherwise match the joined
            # ``-i<dir>`` grammar below (``nstituted-with`` is
            # grammar-valid) and ride as a search path the pinned
            # frontend then parses as its own Backpack flag -- a
            # silent rewrite, never a refusal. It fails closed here
            # by name on the ``--backpack`` lane signal instead.
            index += 1
            if index >= len(argv) or not argv[index] \
                    or argv[index].startswith('-') \
                    or any(c in argv[index] for c in '\0\r\n \t'):
                raise AdapterError('-instantiated-with needs one nonempty instantiation, '
                                   'not a flag, blank, or whitespace/NUL input')
            raise AdapterError('unsupported --backpack lane: -instantiated-with has no '
                               'JVM target lane (fail closed)')
        elif arg.startswith("-instantiated-with="):
            # See Note [Adapter Backpack unit-flag lane refusal]:
            # exact ``-instantiated-with=`` prefix only, no generic
            # ``=`` escape; kept ahead of the joined ``-i<dir>``
            # grammar for the same rewrite reason as the space form.
            payload = arg[len("-instantiated-with="):]
            if not payload or any(c in payload for c in '\0\r\n \t'):
                raise AdapterError('-instantiated-with= needs a nonempty instantiation payload '
                                   '(no blank/whitespace/NUL/newline input)')
            raise AdapterError('unsupported --backpack lane: -instantiated-with has no '
                               'JVM target lane (fail closed)')
        elif arg == "-ignore-dot-ghci":
            # Note [Adapter no GHCi lane]: the interactive flag would
            # otherwise match the joined ``-i<dir>`` grammar below
            # (``gnore-dot-ghci`` is grammar-valid). There is no
            # interpreter on this lane, so it fails closed here by
            # name instead of riding as a misclassified include dir.
            raise AdapterError('unsupported GHCi flag -ignore-dot-ghci; '
                               'no interpreter lane (use -fno-code lane flags)')
        elif arg.startswith("-ignore-package") and arg != "-ignore-package":
            # Note [Adapter ignore-package flag] guard: the pinned
            # longest-match ``HasArg`` name claims every token with
            # the full ``-ignore-package`` prefix, so glued/``=``
            # spellings are that flag in another shape -- only the
            # checked space pair rides (branch below), these refuse
            # here instead of riding as a glued ``-i`` import path.
            # A truncated ``-ignore-packag`` lacks the full prefix
            # and falls through to the genuine ``-i`` grammar below.
            raise AdapterError(
                'unsupported -ignore-package spelling %r; only the '
                'space pair -ignore-package <boot-unit> rides' % (arg,))
        elif _is_include_dir(arg):
            forwarded.append(arg)  # joined -i<dir>; pinned frontend resolves loudly
        elif _is_warning_control(arg):
            forwarded.append(arg)  # GHC warning control; pinned frontend validates
        elif arg in ('-unit', '-main-is'):
            # Note [Adapter unit/entry value pairs]: upstream
            # testlib.simple_build emits '--make -unit @<unit>' for its
            # units branch and module entry-point rows carry '-main-is
            # <dotted.entry>'. Both ride as verbatim two-token pairs;
            # the pinned frontend validates the unit id / entry point
            # loudly. Anything else in value position (missing,
            # dash-led, whitespace/NUL, or a -main-is value outside
            # the dotted-path grammar) refuses here.
            index += 1
            if index >= len(argv) or not argv[index] \
                    or argv[index].startswith('-') \
                    or any(c in argv[index] for c in '\0\r\n \t'):
                # See Note [Adapter -main-is banner classification].
                if (arg == '-main-is' and index - 1 != check_operand_at
                        and index < len(argv) and _main_is_ghc_rejects(argv[index])):
                    raise GhcCliError(pkg_compat.main_is_banner(argv[index]))
                raise AdapterError(f'{arg} needs one nonempty value, '
                                   'not a flag, blank, or whitespace/NUL input')
            value = argv[index]
            if arg == '-main-is' and _MAIN_IS_RE.fullmatch(value) is None:
                raise AdapterError(f'unsupported -main-is value {value!r}; '
                                   'need a dotted entry path like Main.main')
            if arg == '-unit' and _UNIT_ID_RE.fullmatch(value) is None \
                    and not _is_unit_response_path(value):
                raise AdapterError(f'unsupported -unit value {value!r}; '
                                   'need a unit id like main, @<unit>, '
                                   'or @<relative/path> (no absolute/traversal/blank input)')
            if arg == '-unit' and value.startswith('@'):
                unit_at_seen = True  # sourceless unit lane (see W271 note)
            forwarded.extend([arg, value])
        elif arg == "-this-unit-id":
            # Note [Adapter home-unit identity value flag]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # One live upstream ``driver`` row (``normal,
            # compile_and_run``) names its home unit explicitly
            # (``-this-unit-id=<unit>``; a trivial ``main = return ()``
            # whose empty golden needs no ``.stdout`` file).
            # ``Session.hs`` defines the flag as an ordinary
            # ``hasArg`` entry (``setUnitId``), so both the space form
            # and the ``=``-joined form ride -- the live row carries
            # the latter, the former is the documented canonical
            # spelling -- each validated loudly by the pinned
            # real-GHC frontend exactly like stock. Values share the
            # single ``_UNIT_ID_RE`` unit-id grammar (never a per-test
            # value list); missing, flag-led, blank, or
            # whitespace/NUL-carrying values refuse here, exactly like
            # the ``-unit`` / ``-main-is`` pair lane. This names only
            # the home unit: it needs no package database, and the
            # package-database surface (``-package-db``) stays
            # refused (the trust flags ride their own lane above).
            index += 1
            if index >= len(argv) or not argv[index] \
                    or argv[index].startswith('-') \
                    or any(c in argv[index] for c in '\0\r\n \t'):
                raise AdapterError('-this-unit-id needs one nonempty value, '
                                   'not a flag, blank, or whitespace/NUL input')
            value = argv[index]
            if _UNIT_ID_RE.fullmatch(value) is None:
                raise AdapterError(f'unsupported -this-unit-id value {value!r}; '
                                   'need a unit id like main or unit-1.0')
            forwarded.extend([arg, value])
        elif arg.startswith("-this-unit-id="):
            # The ``=``-joined spelling rides whole under the same
            # grammar (the live-row evidence); an empty or
            # NUL/newline/whitespace-carrying or grammar-invalid
            # payload refuses. Exact ``-this-unit-id=`` prefix only:
            # no generic ``=`` escape.
            payload = arg[len("-this-unit-id="):]
            if not payload or any(c in payload for c in '\0\r\n \t') \
                    or _UNIT_ID_RE.fullmatch(payload) is None:
                raise AdapterError(
                    '-this-unit-id= needs a nonempty unit-id payload '
                    '(no blank/whitespace/NUL/newline input)')
            forwarded.append(arg)  # exact value spelling; real GHC validates
        elif arg in ("-this-package-name", "-package-id",
                     "-reexported-module", "-hidden-module") \
                or arg.startswith(("-this-package-name=", "-package-id=",
                                   "-reexported-module=",
                                   "-hidden-module=")):
            # Note [W274 MHU unit-file identity/reexport/home-id flags]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # The remaining ``driver/multipleHomeUnits`` unit files
            # (``o-files``/``pi-roots``/``reexport``) name the unit
            # with ``-this-package-name p1`` (every ``unitP*`` file),
            # reexport a dependency module with ``-reexported-module
            # Data.Text`` (``reexport/unitP1``), and pin the sibling
            # home unit with ``-package-id p1-0`` (``pi-roots/unitP2``,
            # ``reexport/unitP2``). The Java driver already forwards
            # each (``ghc_jvm.py`` ``_UNIT_VALUE_FLAGS`` /
            # ``_FRONTEND_VALUE_FLAGS``); this seam refused them, so
            # an expanded unit lane never reached the CLI. Both the
            # space and ``=`` spellings ride under the
            # ``-this-unit-id`` pair-lane hygiene (missing, flag-led,
            # blank, whitespace/NUL-carrying values refuse). Values
            # are grammar only -- the pinned frontend validates each
            # loudly: a package name / home unit id shares the
            # single ``_UNIT_ID_RE`` grammar minus the ``@``-file
            # lead, and a reexported module shares the dotted
            # uppercase-led module grammar of ``_PACKAGE_MOD``.
            # ``-hidden-module`` rides the same lane (raw MHU
            # ``unitWarnings`` / ``unitMV`` pair forms): pinned
            # ``addHiddenModule`` accumulates a module-name set
            # downstream, repeats included, in argv order.
            # ``-package-id`` scope (INV-TEST-003): a bare boot unit
            # (``base`` / ``stm`` / ``ghc``, see ``_W266_BOOT_PACKAGES``)
            # keeps the w254/w266 pinned refusal -- boot exposure
            # rides ``-package`` only -- while a non-boot home-unit
            # id (``p1-0``) rides.
            if arg in ("-this-package-name", "-package-id",
                       "-reexported-module", "-hidden-module"):
                index += 1
                if index >= len(argv) or not argv[index] \
                        or argv[index].startswith('-') \
                        or any(c in argv[index] for c in '\0\r\n \t'):
                    raise AdapterError(f'{arg} needs one nonempty value, '
                                       'not a flag, blank, or '
                                       'whitespace/NUL input')
                value = argv[index]
                pair = [arg, value]
            else:
                value = arg.split('=', 1)[1]
                pair = [arg]
            if arg.startswith("-reexported-module"):
                ok = _REEXPORTED_MODULE_RE.fullmatch(value) is not None
            elif arg.startswith("-hidden-module"):
                ok = _HIDDEN_MODULE_RE.fullmatch(value) is not None
            else:
                ok = not value.startswith('@') \
                    and _UNIT_ID_RE.fullmatch(value) is not None \
                    and not (arg.startswith("-package-id")
                             and value in _W266_BOOT_PACKAGES)
            if not ok:
                raise AdapterError(
                    f'unsupported compiler flag {arg.split("=")[0]!r} '
                    f'value {value!r}; not dropped or translated')
            forwarded.extend(pair)
        elif arg == "-unit-id":
            # Note [Adapter Backpack unit-flag lane refusal]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # GHC's Backpack unit-identity flags (``Session.hs``
            # ``hasArg`` ``"unit-id"`` / ``"instantiated-with"``) name
            # the unit under elaboration and how its signatures
            # instantiate. That elaboration is the ``--backpack`` lane
            # (upstream ``testlib.simple_build`` emits ``ghc [--backpack
            # <name>.bkp ...]``; indefinite-unit ``ghc -c`` rows carry
            # these flags beside ``.hsig`` companions), which has no
            # JVM target lane (see Note [Adapter Backpack lane
            # refusal]). Both spellings (the space form consuming the
            # next token literally, the ``=``-joined form riding whole)
            # therefore refuse naming the ``--backpack`` lane (exit 2
            # at :func:`main`), exactly like the ``--backpack`` token
            # itself, so the harness lane classifier keeps firing on
            # one signal instead of a generic flag message and no
            # half-elaboration ever proceeds. The space form mirrors
            # the ``-unit`` / ``-this-unit-id`` pair-lane hygiene
            # (missing, flag-led, blank, or whitespace/NUL-carrying
            # values refuse as malformed here); the ``=``-joined form
            # mirrors the ``-this-unit-id=`` payload hygiene. Exact
            # prefixes only: no generic ``=`` or namespace escape.
            index += 1
            if index >= len(argv) or not argv[index] \
                    or argv[index].startswith('-') \
                    or any(c in argv[index] for c in '\0\r\n \t'):
                raise AdapterError('-unit-id needs one nonempty value, '
                                   'not a flag, blank, or whitespace/NUL input')
            raise AdapterError('unsupported --backpack lane: -unit-id has no '
                               'JVM target lane (fail closed)')
        elif arg.startswith("-unit-id="):
            # See Note [Adapter Backpack unit-flag lane refusal]:
            # exact ``-unit-id=`` prefix only, no generic ``=`` escape.
            payload = arg[len("-unit-id="):]
            if not payload or any(c in payload for c in '\0\r\n \t'):
                raise AdapterError(
                    '-unit-id= needs a nonempty unit-id payload '
                    '(no blank/whitespace/NUL/newline input)')
            raise AdapterError('unsupported --backpack lane: -unit-id has no '
                               'JVM target lane (fail closed)')
        elif arg.startswith("-unit="):
            # See Note [W271 response-file and unit-lane propagation]:
            # the ``=``-joined unit spelling (the JarMain w264 contract
            # already normalizes it to the pair) rides as the exact
            # pair under the same ``-unit`` value grammar; an empty,
            # blank, absolute, or traversal payload refuses here
            # (``-unit`` needs a @file for the unit-file lanes).
            payload = arg[len("-unit="):]
            if not payload or any(c in payload for c in '\0\r\n \t') \
                    or (_UNIT_ID_RE.fullmatch(payload) is None
                        and not _is_unit_response_path(payload)):
                raise AdapterError(f'unsupported -unit= value {payload!r}; '
                                   '-unit needs a @file like @unitA or '
                                   '@t25139/u1 (no absolute/traversal/blank input)')
            if payload.startswith('@'):
                unit_at_seen = True
            forwarded.extend(['-unit', payload])
        elif arg == "-dppr-cols" or arg.startswith("-dppr-cols=") \
                or _DPPR_COLS_JOINED_RE.fullmatch(arg) is not None:
            # Note [Adapter pretty-printing width value flag]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Twenty-one live upstream ``compile`` rows (``dmdanal``,
            # ``cpranal``, ``callarity``, ``simplCore`` and
            # ``arityanal`` ``should_compile`` demand/arity goldens)
            # pin the pretty-printer width explicitly (a two- to
            # five-digit width beside ``-ddump-simpl`` /
            # ``-ddump-prep`` / ``-ddump-spec``) so wrapped dump
            # lines compare byte-stable. ``Session.hs`` defines ``-dppr-cols`` as
            # an ordinary ``intSuffix`` flag (``pprCols``), and
            # ``CmdLine.hs`` parses the suffix with ``parseInt``
            # (``reads``) after ``dropEq`` strips one leading
            # ``=`` -- so the ``=``-joined and the joined spellings
            # ride, while a bare ``-dppr-cols`` is GHC's
            # malformed-integer error and refuses here the same
            # way. There is no space form: ``IntSuffix`` consumes
            # only the joined suffix, so a following ``200`` token
            # stays a source positional (and refuses as one).
            # Payloads share the single ``_DPPR_COLS_INT_RE``
            # decimal grammar (never a per-test value list);
            # missing, empty, NUL/newline/whitespace-carrying, or
            # non-decimal payloads refuse, exactly like the
            # ``-unit`` / ``-main-is`` pair lane. Exotic
            # ``reads``-legal spellings (hex/octal) stay refused,
            # fail-closed: the pinned frontend remains the loud
            # validator of every forwarded width. Pure rendering:
            # no codegen, no execution model, no package surface.
            payload = arg[len("-dppr-cols"):]
            if payload.startswith("="):
                payload = payload[1:]
            if not payload or any(c in payload for c in '\0\r\n \t') \
                    or _DPPR_COLS_INT_RE.fullmatch(payload) is None:
                raise AdapterError(
                    '-dppr-cols needs one nonempty decimal integer payload '
                    '(no blank/whitespace/NUL/newline input)')
            forwarded.append(arg)  # exact value spelling; real GHC validates
        elif arg.startswith(_UNIQUE_SEED_PREFIXES):
            # See Note [Adapter unique-seed value flags]: the
            # ``=``-joined seed spellings ride whole under the
            # shared signed-decimal grammar (the live-row
            # evidence); an empty, non-decimal, or
            # NUL/newline/whitespace-carrying payload refuses.
            # Exact prefixes only: no generic ``-d`` ``=`` escape,
            # and the bare flag (no ``=``) refuses on the generic
            # lane below, exactly like bare ``-dppr-cols``.
            _seed_name, _, _seed_payload = arg.partition("=")
            if not _seed_payload \
                    or any(c in _seed_payload for c in '\0\r\n \t') \
                    or _UNIQUE_SEED_INT_RE.fullmatch(_seed_payload) is None:
                raise AdapterError(
                    '%s needs one nonempty signed decimal integer payload '
                    '(no blank/whitespace/NUL/newline input)'
                    % (_seed_name + "="))
            forwarded.append(arg)  # exact value spelling; real GHC validates
        elif _CPP_DEFINE_RE.fullmatch(arg) is not None:
            # See Note [W301 adapter CPP define/undef and Cmm lane
            # diagnosis]: glued ``-D<name>[=<value>]`` / ``-U<name>``
            # only (AnySuffix; no separate-token form), forwarded
            # verbatim to the frontend's own Cpp phase exactly like
            # the legacy CLI's ``isCppDefine`` lane. Bare, spaced,
            # empty-payload and non-identifier spellings never match
            # and keep the generic refusal below.
            forwarded.append(arg)  # exact define spelling; real GHC validates
        elif arg == '--backpack':
            # Note [Adapter Backpack lane refusal]: Backpack
            # elaboration ('ghc --backpack recipe.bkp', emitted by
            # upstream testlib.simple_build's backpack branch) has no
            # lane on this target. The refusal names the lane and its
            # exit-2 usage signal so harness classifiers keep firing
            # on it instead of on a generic flag message.
            #
            # Note [W294 native-target Backpack shape]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # The bound compiler matters: the jar wrapper's pinned
            # frontend parses dynamic flags only and reports
            # ``unrecognised flag: --backpack`` (probed live), so
            # the jar lane keeps the refusal above byte-identical.
            # A bound *native* GHC target is the real ``ghc``
            # binary, whose top level owns Backpack elaboration --
            # refusing the shape there only killed valid rows at
            # this seam. Behind the default-off ``backpack_lane``
            # (enabled by :func:`main` for ``NativeTarget`` only)
            # exactly the upstream emission rides: ``--backpack``
            # first (or right after ``-o <name>``), one bare
            # ``<stem>.bkp`` recipe in the invocation directory,
            # no ``--make``/``-c``/unit pair before it, and the
            # matching ``-outputdir <stem>.out`` later (validated
            # at the profile check below). Every other shape --
            # missing/flag-led/traversing recipe, stem mismatch,
            # duplicate lane -- refuses fail-closed on the same
            # lane signal. The bound GHC validates the recipe and
            # its signatures loudly; paths never escape the test
            # directory through this lane.
            # Note [Back121 Backpack typecheck-only lane]: the
            # production lane (InstalledTarget + boot jar, gated in
            # main) enables only the typecheck sub-shape -- head
            # --backpack, no -o prefix, explicit -fno-code at the
            # profile check below. GhcdMain runs pinned doBackpack
            # in-process, backend forced off; compile/run shapes
            # keep the refusal, never rewritten with -fno-code.
            if not (backpack_lane or backpack_typecheck_lane):
                raise AdapterError('unsupported --backpack lane: Backpack elaboration '
                                   'has no JVM target lane (fail closed)')
            _at_head = index == 0 or (index == 2 and argv[0] == '-o'
                                      and (backpack_lane or backpack_elaborate_lane))
            if backpack_seen or not _at_head or make_seen or compile_only \
                    or unit_at_seen or sources:
                raise AdapterError('unsupported --backpack lane: Backpack elaboration '
                                   'has no JVM target lane (fail closed)')
            index += 1
            if index >= len(argv) or '/' in argv[index] \
                    or not argv[index].endswith('.bkp') \
                    or not _is_working_dir_value(argv[index][:-4]) \
                    or (output is not None and argv[index][:-4] != output):
                raise AdapterError('unsupported --backpack lane: Backpack elaboration '
                                   'has no JVM target lane (fail closed)')
            backpack_seen = True
            backpack_stem = argv[index][:-4]
            sources.append(argv[index])
            forwarded.extend(['--backpack', argv[index]])
        elif arg == '-outputdir' and (backpack_lane
                                      or backpack_typecheck_lane) and backpack_seen:
            # See Note [W294 native-target Backpack shape]: only the
            # exact upstream pair rides -- one ``-outputdir
            # <stem>.out`` (space form, stem shared with the recipe,
            # safe relative word) on the gated lane. Every other
            # ``-outputdir`` shape (jar lane, ``=``-joined, stem
            # mismatch, duplicate, missing value) keeps the generic
            # fail-closed refusal below; the profile check refuses
            # a backpack lane whose pair never arrives.
            index += 1
            if backpack_outputdir_seen or index >= len(argv) \
                    or argv[index] != backpack_stem + '.out' \
                    or not _is_working_dir_value(argv[index]):
                raise AdapterError('unsupported --backpack lane: Backpack elaboration '
                                   'has no JVM target lane (fail closed)')
            backpack_outputdir_seen = True
            forwarded.extend([arg, argv[index]])
        elif arg == '-outputdir' and make_anywhere and not backpack_lane:
            # See Note [W298 make-lane bytecode/breakpoint/rtsopts/custom-payload lanes]:
            # recipe lanes spell ``-outputdir <dir> --make ...``; the
            # value must be a safe relative directory word (the
            # working-dir grammar: no traversal, absolute, dash-led or
            # blank smuggling) and the installed CLI appends its own
            # owned outputdir after it, so artifacts stay confined.
            # Off the ``--make`` lane the pinned refusals below stand.
            index += 1
            if index >= len(argv) or not _is_working_dir_value(argv[index]):
                raise AdapterError(
                    'unsupported compiler flag -outputdir; needs one safe '
                    'relative directory value on the --make lane')
            forwarded.extend([arg, argv[index]])
        elif arg.startswith('-outputdir=') and make_anywhere \
                and not backpack_lane:
            if not _is_working_dir_value(arg[len('-outputdir='):]):
                raise AdapterError(
                    'unsupported compiler flag -outputdir=; needs one safe '
                    'relative directory value on the --make lane')
            forwarded.append(arg)  # exact value spelling; pinned CLI validates
        elif _is_language_toggle(arg):
            forwarded.append(arg)  # GHC language toggle; pinned frontend validates
        elif arg == '-package':
            # Note [Adapter blessed boot-package value flag]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Live upstream rows expose boot units explicitly: the
            # ``th/`` / ``quotes/`` family carries
            # ``-package template-haskell`` (space form), one family
            # carries ``-package=bytestring`` (``=`` form), one row
            # carries ``-package=ghc-prim`` (``=`` form) and the
            # ``cmm`` family carries ``-package ghc`` (space form).
            # GHC ``HasArg`` accepts both spellings for ``-package``
            # (``Session.hs`` ``exposePackage``), so both ride here
            # under the one shared ``_BLESSED_PACKAGES`` allowlist
            # -- never a per-test value list, never a generic
            # ``-package`` escape (``-package-db``,
            # ``-package-id`` stay refused; unknown units like
            # ``foo`` / ``boguspkg`` refuse; see
            # Note [Adapter explicit package visibility flag] for
            # the ``-hide-all-packages`` lane). The space form
            # consumes the next token literally (a following source
            # positional is never eaten: only an allowlisted unit
            # rides, anything else -- missing, dash-led,
            # NUL/newline/whitespace-carrying, or foreign --
            # refuses here). The pinned frontend validates each
            # exposed unit loudly. Pure package surface: no codegen,
            # no execution model.
            # Note [W254 pinned boot-package and CLI-banner compat]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Strategic Pivot Item 3(c): ~49 pixel rows die on
            # ``-package stm`` / ``containers`` / ``text``
            # (surfacing as ``Could not load module Data.Map`` /
            # ``Data.IntMap`` and unresolved STM/Text imports).
            # Exactly those three pinned units (see
            # ``pixel_pkg_and_banner_compat.PKG_BOOT_UNITS``) ride
            # both ``-package`` spellings verbatim; :func:`main`
            # stages them into the package-db env
            # (``stage_package_env`` records the sorted colon-joined
            # list under ``GHC_JVM_STAGED_PACKAGES``). Genuinely
            # unpinned values (``foo`` / ``boguspkg`` / ``base`` /
            # ``array`` / ..., and missing values) keep the
            # byte-identical refusal below. The pinned frontend
            # validates each exposed unit loudly, exactly like the
            # blessed lane.
            index += 1
            if index >= len(argv) or not _is_riding_package_value(
                    argv[index], installed):
                raise AdapterError(
                    'unsupported -package value %r; only %s ride'
                    % (argv[index] if index < len(argv) else None,
                       ', '.join('-package ' + unit
                                 for unit in sorted(
                                     _W266_BOOT_PACKAGES))))
            forwarded.extend([arg, argv[index]])
        elif arg.startswith("-package="):
            # The ``=``-joined spelling rides whole under the same
            # shared allowlist (the live ``UnusedPackages`` /
            # ``T23212`` evidence), now with the same optional
            # renaming suffix as the space form (see Note [Adapter
            # package renaming suffix]); an empty, foreign, or
            # malformed payload refuses. Exact ``-package=`` prefix
            # only: no generic ``=`` escape.
            payload = arg[len("-package="):]
            if not _is_riding_package_value(payload, installed):
                raise AdapterError(
                    'unsupported -package= value %r; only %s ride'
                    % (payload, ', '.join('-package=' + unit
                                          for unit in sorted(
                                              _W266_BOOT_PACKAGES))))
            forwarded.append(arg)  # exact value spelling; real GHC validates
        elif arg == "-hide-package":
            # Note [Adapter hide-package flag]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # GHC defines ``-hide-package`` as an ordinary ``HasArg``
            # flag (``Session.hs``: ``hidePackage``): it hides one
            # exposed package, applied in argv order by the pinned
            # frontend (upstream ``package07e``/``package08e`` show
            # ``ghc`` then hide it; ``T22884`` hides ``text``).
            # The space pair rides verbatim only when the operand
            # passes :func:`is_riding_hide_value` -- a bare unit of
            # the ``-package`` boot universe or ``installed``
            # evidence. Glued/``=`` spellings, renaming suffixes,
            # version qualifiers, and unknown names refuse here;
            # the operand is consumed literally, so a following
            # flag or source is never eaten as the value.
            index += 1
            value = argv[index] if index < len(argv) else None
            if not is_riding_hide_value(value, installed):
                raise AdapterError(
                    'unsupported -hide-package value %r; only %s ride'
                    % (value, ', '.join('-hide-package ' + unit
                                        for unit in sorted(
                                            _W266_BOOT_PACKAGES))))
            forwarded.extend([arg, value])
        elif arg == "-ignore-package":
            # Note [Adapter ignore-package flag]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # GHC defines ``-ignore-package`` as an ordinary
            # ``HasArg`` flag (``Session.hs``: ``ignorePackage``)
            # on its own ``ignorePackageFlags`` lane, applied by
            # the unit state after the package-flag closure
            # (``ignoreUnits``): the named unit is ignored and
            # dependents become unusable (upstream ``T4806``
            # ignores ``containers`` directly; ``T4806a`` ignores
            # ``deepseq``, leaving ``containers`` unusable). It is
            # never reinterpreted as ``-hide-package`` here. The
            # space pair rides verbatim only when the operand
            # passes :func:`is_riding_hide_value` -- a bare unit
            # of the ``-package`` boot universe or ``installed``
            # evidence, exactly the ``-hide-package`` gate (no
            # separate ignore helper). Glued/``=`` spellings,
            # renaming suffixes, version qualifiers, and unknown
            # names refuse here; the operand is consumed
            # literally, so a following flag or source is never
            # eaten as the value (nor read as a glued ``-i``
            # import path).  This legacy layer is the first gate
            # on the integrated path, so the checked pair must
            # ride here; the lane gate (regular compile-only
            # ``-c``/``-fno-code`` only, never MHU units) belongs
            # to the production door in
            # ``unified_testsuite_argv.production_argv``.
            index += 1
            value = argv[index] if index < len(argv) else None
            if not is_riding_hide_value(value, installed):
                raise AdapterError(
                    'unsupported -ignore-package value %r; only %s ride'
                    % (value, ', '.join('-ignore-package ' + unit
                                        for unit in sorted(
                                            _W266_BOOT_PACKAGES))))
            forwarded.extend([arg, value])
        elif arg == "-working-dir":
            # Note [Adapter working-directory value flag]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Live upstream ``driver`` rows scope relative paths
            # through ``-working-dir`` (``T22676``:
            # ``-working-dir src`` with ``multimod_compile``;
            # ``t25150``: ``-working-dir t25150/dir``; plus the
            # ``T21349`` and multiple-home-unit rows). ``Session.hs``
            # defines it as an ordinary ``hasArg`` entry
            # (``setWorkingDirectory``): both the space form and the
            # ``=``-joined form ride, each validated loudly by the
            # pinned real-GHC frontend exactly like stock. The flag
            # never performs a real ``chdir``: GHC offsets every
            # relative path instead (``augmentByWorkingDirectory``:
            # ``-i``, ``-I``, output dirs, and input files), so
            # forwarding verbatim preserves golden semantics with no
            # adapter-side path rewriting. Values share the single
            # ``_is_working_dir_value`` grammar (never a per-test
            # value list); missing, flag-led, absolute, traversal
            # (``..``), blank, or whitespace/NUL-carrying values
            # refuse here, so no invocation escapes its test
            # directory through this lane.
            index += 1
            if index >= len(argv) or not _is_working_dir_value(argv[index]):
                raise AdapterError('-working-dir needs one relative directory value '
                                   '(no absolute/traversal/blank/whitespace/NUL input, '
                                   'never a flag)')
            boot_working_dir = argv[index]
            forwarded.extend([arg, argv[index]])
        elif arg.startswith("-working-dir="):
            # The ``=``-joined spelling rides whole under the same
            # grammar (the multiple-home-unit evidence:
            # ``-working-dir=cpp-import``); an empty or
            # grammar-invalid payload refuses. Exact
            # ``-working-dir=`` prefix only: no generic ``=``
            # escape.
            payload = arg[len("-working-dir="):]
            if not _is_working_dir_value(payload):
                raise AdapterError('-working-dir= needs a relative directory payload '
                                   '(no absolute/traversal/blank/whitespace/NUL input)')
            boot_working_dir = payload
            forwarded.append(arg)  # exact value spelling; real GHC validates
        elif arg in ("-trust", "-distrust"):
            # Value must name a bare boot unit (is_riding_trust_value).
            # Record a refusal and keep scanning: the profile checks
            # below fire first for empty roots, so sourceless
            # `-c -trust M.hs` reports the missing source, while a
            # sourced invocation still refuses before forwarding.
            index += 1
            value = argv[index] if index < len(argv) else None
            if is_riding_trust_value(value, installed):
                forwarded.extend([arg, value])
            elif deferred_trust_error is None:
                deferred_trust_error = (
                    'unsupported %s value %r; only bare boot packages '
                    'on the -package lane (%s) ride'
                    % (arg, value,
                       ', '.join(sorted(_W266_BOOT_PACKAGES))))
        elif arg.startswith("-trust=") or arg.startswith("-distrust="):
            # Same boot-lane gate as the space form, deferred alike.
            name, _, payload = arg.partition("=")
            if is_riding_trust_value(payload, installed):
                forwarded.append(arg)
            elif deferred_trust_error is None:
                deferred_trust_error = (
                    'unsupported %s= value %r; only bare boot packages '
                    'on the -package lane (%s) ride'
                    % (name, payload,
                       ', '.join(sorted(_W266_BOOT_PACKAGES))))
        elif arg == '-optc':
            # Note [Adapter C-compiler warning value flag]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # The ``ffi/should_compile`` file-wide ``extra_hc_opts``
            # carry the glued spelling (``-optc-Wno-implicit``), and
            # GHC ``HasArg`` accepts the bare flag with a separate
            # value token too. The space form consumes the next token
            # literally -- but only when it is warning-shaped (see
            # ``_is_optc_warning_value``) or a member of
            # ``_GHC_C_DIALECT_VALUES`` (see Note [Adapter inert GHC C
            # dialect option]): a following source positional is never
            # eaten as the option value. The pinned frontend validates
            # a warning value loudly. A dialect value is not forwarded.
            index += 1
            if index < len(argv) and _is_ghc_c_dialect_value(argv[index]):
                c_dialect_seen = True
            elif index >= len(argv) or not _is_optc_warning_value(argv[index]):
                raise AdapterError(
                    '-optc needs one warning-shaped value like '
                    '-Wno-implicit (no blank/whitespace/NUL/newline input, '
                    'never a source positional)')
            else:
                forwarded.extend([arg, argv[index]])
        elif _is_inert_optc_dialect(arg):
            c_dialect_seen = True  # See Note [Adapter inert GHC C dialect option].
        elif _is_optc_warning(arg):
            forwarded.append(arg)  # safe C warning control; real GHC validates
        elif arg == '+RTS':
            # Note [Adapter RTS bracket forwarding]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Upstream heap-cap rows carry a ``+RTS ... -RTS`` word
            # bracket among the forwarded compiler flags (the
            # driver's shell string splits it into separate argv
            # words). The pinned frontend is linked ``-rtsopts``
            # exactly like the oracle ``ghc`` binary, so its own RTS
            # consumes such a bracket from its argv before ``main``
            # runs -- heap and behavior caps apply exactly like
            # stock. The bracket therefore rides verbatim in order
            # onto the forwarded argv (see Note [RTS bracket
            # forwarding] in ``SourceToJar`` for the receiving-end
            # contract). Shapes mirror the receiving classifier: the
            # opener runs to the next ``-RTS`` (an unclosed opener
            # runs to the end of argv, exactly like the consuming
            # RTS), an empty bracket rides, and nesting stays inside
            # the enclosing region. The single shape refused here is
            # the transport hazard the supervised invocation cannot
            # carry: a NUL/CR/LF smuggled inside a bracket word.
            # General: no test-name matching, no new flags -- only
            # GHC's own ``+RTS``/``-RTS`` markers are recognized.
            forwarded.append(arg)
            while index + 1 < len(argv) and argv[index + 1] != '-RTS':
                index += 1
                word = argv[index]
                if any(c in word for c in '\0\r\n'):
                    raise AdapterError(
                        'RTS bracket word carries NUL/CR/LF; refusing '
                        f'smuggled RTS bracket: {word!r}')
                forwarded.append(word)
            if index + 1 < len(argv):
                index += 1  # argv[index] == '-RTS': the verbatim closer
                forwarded.append('-RTS')
        elif arg == '-RTS':
            # A stray closer with no opener rides verbatim: the
            # oracle RTS silently ignores it, so refusing here would
            # diverge from stock (see Note [Adapter RTS bracket
            # forwarding] above and the receiving-end contract).
            forwarded.append(arg)
        elif arg == '-I' and index + 1 >= len(argv):
            # Bare trailing ``-I`` carries no include directory: GHC's
            # own missing-argument shape (driver:T12625), emitted with
            # GHC's banner and exit 1 (see Note [W254 pinned
            # boot-package and CLI-banner compat]). ``-I`` with a
            # value, and every joined ``-I<dir>`` spelling, stay on
            # the C-toolchain refusal below (batch4 pin).
            raise GhcCliError(pkg_compat.missing_arg_banner('-I'))
        elif arg.startswith('--') and len(arg) > 2:
            # No other ``--`` flag rides this seam (``--make`` matched
            # above, ``--backpack`` with its lane signal, queries never
            # reach here): GHC itself calls these ``unrecognised``, so
            # ``should_fail`` goldens get GHC's banner and exit 1
            # instead of the adapter's exit-2 refusal (see Note [W254
            # pinned boot-package and CLI-banner compat]).
            # Single-dash unknowns keep the lane refusal below
            # (batch5 pin: ``-bogus-new-flag``), as do bare ``--``
            # and ``-I`` with a value.
            raise GhcCliError(pkg_compat.unknown_flag_banner(arg))
        elif production_lane and _is_plain_unknown_warning(arg):
            # See Note [W299 production-lane inert flags, elaboration
            # and MHU units]: bare unknown -W spellings are diagnosed
            # with GHC's own [GHC-93741] bytes after the loop (error
            # severity raises GhcCliError; warnings are handed to
            # main via cmdline_diag_out) and never forwarded -- the
            # production door would refuse them with adapter chrome.
            unknown_warnings.append(arg)
        elif arg.startswith('-'):
            # See Note [W265 GHC-native banner for misspelt -f toggles].
            banner = _unknown_bool_flag_banner(arg)
            if banner is not None:
                raise GhcCliError(banner)
            raise AdapterError(f'unsupported compiler flag {arg!r}; not dropped or translated')
        elif arg.endswith('.hs') and not any(c in arg for c in '\0\r\n'):
            sources.append(arg)
            forwarded.append(arg)
        elif arg.endswith('.lhs') and not any(c in arg for c in '\0\r\n'):
            # Note [W297 deterministic .lhs unlit lane]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Literate rows (``read041.lhs``) refused here as
            # ``unsupported source/input ...; initial .hs link
            # profile only`` even though the installed CLI already
            # owns the lane: ``PureSourceToJar.isHsInput`` admits
            # ``.lhs`` and stages ``unlitForLhs True`` output under
            # an owned ``.hs`` name, so the frontend always compiles
            # plain Haskell with no external ``unlit`` binary and
            # the same deterministic bytes on every run. The word
            # therefore rides verbatim exactly like ``.hs`` (same
            # profile accounting) -- but only through the strict
            # gate in :func:`_lhs_source_ok` (file exists, strict
            # UTF-8, deterministic unlit mirror succeeds): missing
            # or malformed literate inputs keep failing closed
            # here, and ``.c``/``.cmm``/``.o`` neighbors keep their
            # refusals below.
            if not _lhs_source_ok(arg):
                raise AdapterError(
                    f'unsupported source/input {arg!r}; initial .hs link profile only')
            sources.append(arg)
            forwarded.append(arg)
        elif arg.endswith('.hs-boot') and not any(c in arg for c in '\0\r\n'):
            # Note [Adapter explicit .hs-boot compile-only lane]
            # Upstream Makefiles pass boot files as explicit ``-c``
            # positionals (Tc267/T1133/T4003 sequences); they do NOT
            # only ever arrive as ``extra_files``.  The pinned
            # frontend owns explicit boot targets and GhcdMain
            # publishes the session's genuine ``.hi-boot`` bytes for
            # them (never a JAR).  The word rides verbatim like
            # ``.hs`` but only through the strict gate in
            # :func:`_boot_source_ok`, and the deferred check below
            # refuses it off the compile-only lane: a bare
            # ``.hs-boot`` link-profile positional keeps refusing.
            # The bytes gate itself is deferred past the scan (see
            # the post-loop check): the positional may precede the
            # ``-working-dir`` that the pinned frontend offsets it
            # by, and only the final effective directory is legal.
            boot_sources.append(arg)
            sources.append(arg)
            forwarded.append(arg)
        elif _is_target_name(arg) and ('-' not in arg or unit_at_seen):
            # See Note [W294 hyphenated multiunit dummy targets]: a
            # hyphenated target word rides only on the multiunit lane
            # (a ``-unit @<file>`` pair already seen, exactly the
            # upstream emission order); hyphenated words anywhere
            # else keep the batch2-pinned non-target refusal.
            # Note [Adapter module-name sources]: upstream
            # testlib.simple_build passes the runner's top_mod verbatim
            # as the source position, so link/no-link --make lanes
            # arrive with module names ('--make -o <name> <name>',
            # '--make <Module>', 'multimod --make A.hs B.hs'), and
            # extras_build compiles module-named extras with '-c'
            # alongside .hs inputs. A grammar-valid target word rides
            # exactly like a .hs source; the pinned CLI resolves it
            # loudly. File positionals that merely look source-ish
            # ('Main.hi', 'Main.o') still refuse below: they match
            # neither suffix nor grammar ('Main.lhs' rides via the
            # .lhs lane above).
            sources.append(arg)
            forwarded.append(arg)
        elif arg.endswith('.cmm') and not any(c in arg for c in '\0\r\n'):
            # See Note [W301 adapter CPP define/undef and Cmm lane
            # diagnosis]: neither upstream shape has a JVM lane --
            # pure ``cmm_src`` compile checks (``-c -no-hs-main``
            # ``file.cmm``, however linted/dumped) nor mixed
            # ``.hs + *_cmm.cmm`` ``cmm_test`` run rows -- and
            # INV-FFI-003 forbids fake Cmm lowering. Fail closed
            # naming the Cmm lane, never the generic .hs profile.
            raise AdapterError(
                f'unsupported Cmm source {arg!r}; no JVM Cmm lane '
                '(pure .cmm compile/lint/dump checks and mixed '
                '.hs+.cmm cmm_test rows have no JVM target)')
        elif arg.endswith('.hsig') and not any(c in arg for c in '\0\r\n'):
            # See Note [W301 ...] above: a .hsig signature rides only
            # as a Backpack-lane companion, never as a positional
            # compile/link source on this seam.
            raise AdapterError(
                f'unsupported Backpack signature source {arg!r}; '
                '.hsig signatures ride only on the --backpack lane')
        elif arg.endswith('.c') and not any(c in arg for c in '\0\r\n'):
            # Note [Adapter C-companion source refusal]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Upstream ``compile_and_run`` rows with C FFI companions
            # (``T23034_c.c``, ``T18527FFI.c``, ``cc*.c``: ``foreign
            # import ccall`` against a natively compiled companion)
            # have no lane on this JVM target: there is no C toolchain
            # here, and the packaged JAR cannot link a native
            # companion, so the refusal names the C lane instead of
            # the generic link profile. The ``-optc`` warning controls
            # and ``-no-hs-main`` still ride their own lanes; the
            # companion file itself never does. Fail closed, never
            # silently dropped.
            # Note [Adapter checked-C companion lane (production)]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # On the production ``exe:ghc`` route only
            # (``checked_c_environ`` gated in :func:`main`), exactly
            # one explicitly supplied ``.c`` positional rides instead:
            # :mod:`checked_c_companion` validates it against the
            # pinned immutable index (exact staged names+hashes, one
            # signed-integral unsafe symbol), the token is stripped
            # from the forwarded Haskell argv (no ``cc`` is ever
            # invoked on the staging directory), and the plain
            # basename plus exact validated index path are recorded
            # for :func:`main` to append after ``production_argv``
            # translation and set as ``GHC_JVM_TEST_C_INDEX`` so the
            # compiler revalidates hashed .c+headers+image itself;
            # no binding env value is accepted or emitted. Missing
            # index, tampered staging, a second ``.c``, or any
            # non-link profile refuses below/above; the legacy route
            # keeps the refusal above byte for byte.
            if checked_c_environ is None:
                raise AdapterError(
                    f'unsupported C companion source {arg!r}; no C toolchain '
                    'lane on this JVM target (foreign companions cannot link '
                    'into the packaged JAR)')
            if checked_c_seen:
                raise AdapterError(
                    'checked-C companion lane takes exactly one .c source')
            checked_c_seen = True
            # Binding validation is deferred until after the scan
            # (see the deferred block below): the effective
            # -working-dir is only final once every token has been
            # seen (last wins, regardless of position), and it
            # scopes where the staged .c/.h files are hashed. The
            # token is stripped from the forwarded argv either way.
            checked_c_source = arg
        elif arg.endswith('.o') and (make_seen or unit_at_seen) \
                and not compile_only and _is_working_dir_value(arg) \
                and not any(c in arg for c in '\0\r\n'):
            # Note [W274 MHU o-file targets]: ``o-files/unitP1``
            # (``-working-dir p1 Main ... hello.o``) names a prebuilt
            # object among the unit's ``--make`` targets; GHC links
            # it without compiling it. The object rides only on the
            # make/unit lane, as a safe relative path word (the
            # working-dir grammar); the pinned frontend validates it
            # loudly. Off that lane (``-c foo.o``, the plain link
            # profile's second positional) it keeps the batch2
            # pinned ``unsupported source/input`` refusal below --
            # this branch simply does not fire there.
            sources.append(arg)
            forwarded.append(arg)
        else:
            raise AdapterError(f'unsupported source/input {arg!r}; initial .hs link profile only')
        index += 1
    # Note [Adapter .hs-boot gate uses the final working directory]
    # The pinned frontend applies ``-working-dir`` to every relative
    # input regardless of token order: ``setWorkingDirectory``
    # overwrites, so the last occurrence is the final effective
    # directory, and ``augmentByWorkingDirectory`` offsets a
    # relative path by it exactly once (absolute paths unchanged).
    # Each boot positional is therefore gated here, once, against
    # that final directory -- never against the directory seen at
    # its own position and never with an invocation-directory
    # fallback.  Every ``-working-dir`` word has already passed
    # :func:`_is_working_dir_value` during the scan, so a late
    # escaping value refuses before this gate and no offset can
    # leave the invocation directory through the flag itself.
    for boot_source in boot_sources:
        if not _boot_source_ok(boot_source, boot_working_dir):
            raise AdapterError(
                f'unsupported source/input {boot_source!r}; initial .hs link profile only')
    if checked_c_seen:
        # Deferred checked-C binding validation (see Note [Adapter
        # checked-C companion lane (production)]): bindings_for
        # load-validates the pinned index and requires staged
        # name+SHA-256 equality, now scoped to the final effective
        # -working-dir exactly like the boot gate above -- a .c
        # staged under that directory (``t25150``: ``a.c`` under
        # ``t25150/dir``) hashes there, never at the invocation
        # root, and a .c staged only at the root does not ride
        # under a named working directory. The returned bindings (one
        # per declared symbol of the matched library) are validation
        # evidence only; they are never recorded for
        # emission. No-working-dir recipes keep the exact
        # two-argument call.
        try:
            if boot_working_dir is None:
                checked_c_bindings = checked_c.bindings_for(
                    checked_c_source, checked_c_environ)
            else:
                checked_c_bindings = checked_c.bindings_for(
                    checked_c_source, checked_c_environ,
                    staging_dir=boot_working_dir)
            for checked_c_binding in checked_c_bindings:
                checked_c.validate_binding(checked_c_binding)
        except checked_c.CheckedCError as error:
            raise AdapterError(str(error)) from error
        checked_c_index = checked_c_environ.get(checked_c.INDEX_ENV, '') \
            if isinstance(checked_c_environ, Mapping) else ''
        if not checked_c_index:
            raise AdapterError('checked-C validated index path is missing')
    if boot_sources and not compile_only:
        # See Note [Adapter explicit .hs-boot compile-only lane]:
        # explicit boot roots ride only beside -c; the link profile
        # and bare --make keep the generic refusal.
        raise AdapterError(
            'explicit .hs-boot sources need compile-only (-c); '
            'a .hs-boot file is never a linkable object')
    if c_dialect_seen and (checked_c_seen or no_hs_main_seen):
        # See Note [Adapter inert GHC C dialect option]. Raised before
        # ``checked_c_out`` is written, so a refusal records nothing.
        raise AdapterError(
            'C dialect option is not dropped for a command that requests C '
            'compilation; this target does not invoke a C compiler')
    # Note [Adapter plain one-shot implicit link (production lane)]:
    # upstream perf/size pre_cmd recipes run a plain
    # ``ghc ./file.hs -v0 -fforce-recomp`` (no --make, no -o, no -c)
    # and expect the implicit executable named from the graph's main
    # source. On the production lane only, exactly one plain .hs
    # source with no retained exclusion re-homes onto the approved
    # --make auto graph below (forwarded '--make' at the head): the
    # publisher links when the graph root is Main and publishes
    # per-root no-link artifacts when it is not. The adapter guesses
    # no output name and inspects no source. Every other lane keeps
    # the initial-profile refusal unchanged.
    plain_implicit = production_lane and not make_seen \
        and not compile_only and not fno_code_seen and not backpack_seen \
        and not unit_at_seen and not no_hs_main_seen \
        and not checked_c_seen and output is None \
        and len(sources) == 1 and sources[0].endswith('.hs') \
        and "-no-link" not in forwarded \
        and "-fwrite-interface" not in forwarded \
        and not any(tok == '-main-is' or tok.startswith('-main-is=')
                    or tok == '-this-unit-id'
                    or tok.startswith('-this-unit-id=')
                    for tok in forwarded)
    if backpack_seen:
        # See Note [W294 native-target Backpack shape]: the gated
        # lane is complete only with its matching ``-outputdir``
        # pair and exactly the one recipe source; ``--make``/``-c``
        # arriving later, a second positional, or a missing pair
        # refuses on the lane signal instead of riding half-shaped.
        if make_seen or compile_only or not backpack_outputdir_seen \
                or len(sources) != 1 \
                or (backpack_typecheck_lane and not backpack_lane
                    and ((fno_code_seen and output is not None)
                         or (not fno_code_seen and not backpack_elaborate_lane))):
            raise AdapterError('unsupported --backpack lane: Backpack elaboration '
                               'has no JVM target lane (fail closed)')
        # Note [Backpack concrete elaboration]: compile and -o run
        # shapes ride the production concrete door with no injected
        # -fno-code -- pinned doBackpack compiles concrete units for
        # real and GhcdMain lowers captured STG to JVM jars. The
        # typecheck shape keeps its own explicit -fno-code. Nothing
        # is rewritten here and no progress is guessed downstream.
    elif compile_only:
        # See Note [Adapter compile-only lane]: the link profile
        # (exactly one .hs plus explicit -o) does not apply -- GHC
        # -c compiles each named module with no link step, and -o is
        # optional (names the object file). Multi-source -c rides for
        # the same reason: the pinned CLI validates each file loudly.
        if not sources:
            raise AdapterError('compile-only (-c) needs at least one .hs source')
    elif make_seen:
        # Note [Adapter make lane profile]: '--make' is the upstream
        # whole-module lane (testlib.simple_build: '--make ' [+ '-o
        # name'] + srcname, where srcname is a module name, one file,
        # or a spaced file list). It needs at least one .hs/module
        # source; -o is optional (present: link, absent: multimod
        # no-link compile like the driver multimod and module
        # no-link rows). The pinned CLI validates link vs no-link
        # loudly.
        if not sources and not unit_at_seen:
            raise AdapterError('--make needs at least one .hs or module-name source')
    elif unit_at_seen:
        # See Note [W271 response-file and unit-lane propagation]: a
        # unit-only lane (the makefile multipleHomeUnits rows: no
        # ``--make``, no ``-o``, no positional) carries its targets
        # inside the ``-unit @<file>`` units; the frontend owns the
        # genuine diagnostic for a missing unit target.
        pass
    elif plain_implicit:
        # See Note [Adapter plain one-shot implicit link (production
        # lane)]: the single plain .hs implicit link rides the
        # --make auto lane; no output is synthesized here.
        pass
    elif len(sources) != 1 or output is None:
        raise AdapterError('initial link profile needs exactly one .hs source and explicit -o output')
    if plain_implicit:
        forwarded.insert(0, '--make')
    if deferred_trust_error is not None:
        raise AdapterError(deferred_trust_error)
    if asm_seen and (not compile_only or not cmm_dump_seen
                     or fno_code_seen or backpack_seen or output == "-"):
        raise AdapterError("-fasm requires -c -ddump-cmm-from-stg on the JVM lane")
    if object_code_seen and fno_code_seen:
        # See Note [Adapter -fobject-code production mode]: the
        # typecheck-only lane refuses the compiled-mode selector in
        # either order (NativeSession validateNoCodeArgs contract).
        raise AdapterError('-fobject-code conflicts with -fno-code '
                           '(typecheck-only lane; no JVM interpreter lane)')
    auto_make = (make_seen or plain_implicit) and not compile_only \
        and not fno_code_seen and output is None and not no_hs_main_seen \
        and "-no-link" not in forwarded
    if object_code_seen and (backpack_seen or "-no-link" in forwarded
                             or (not compile_only and output is None
                                 and not auto_make)):
        # See Note [Adapter -fobject-code production mode]: the
        # selector rides on the executable link lane (explicit -o)
        # and on explicit -c, whose production door publishes
        # per-root JVM JAR/classes (never a native .o).  A no-link
        # --make/Backpack invocation (no explicit -o, no -c) keeps
        # the refusal here exactly as production_argv refuses it.
        # The plain explicit --make shape (``auto_make``) is the
        # production auto-link lane downstream, so it admits the
        # selector there; retained exclusions production_argv
        # still refuses (explicit -no-link, -this-unit-id,
        # -odir/--out-dir) fail closed at that translation.
        raise AdapterError('-fobject-code needs executable link mode '
                           'or explicit compile-only -c (no-link '
                           '--make/Backpack lanes take no '
                           '-fobject-code)')
    # Note [Adapter checked-C no-output --make default output]
    # Upstream t25150 is a multimod_compile row: ``--make Main.hs
    # -v0 -working-dir <dir> a.c`` with no ``-o``. Pinned GHC links
    # such a graph when it has a Main module, naming the output by
    # ``guessOutputFile`` (dropExtension of the actual main source
    # path); the adapter guesses no name here -- the shape rides
    # the production auto-link lane, whose door derives and guards
    # that default output from the pinned graph exactly like plain
    # ``--make`` rows. Admission therefore mirrors
    # ``production_argv``'s auto-link eligibility token for token
    # (flag positions only, pair operands hidden): explicit
    # ``--make``, exactly one ``.hs``/``.lhs`` source, and none of
    # ``-c``/``-fno-code``/``-no-link``/``-main-is``/``--entry``/
    # ``-no-hs-main``/``-this-unit-id``/``-this-package-name``/
    # ``-reexported-module``/``-hidden-module``/``-odir``/
    # ``--out-dir``. Every other no-``-o`` shape keeps the
    # explicit-``-o`` refusal below, a user ``-o``/``-O``/``-v``
    # rides verbatim (never overridden), and the binding
    # validation above is unchanged (exact hashes scoped to the
    # effective working directory).
    _cc_flags = _production_flag_positions(forwarded) \
        if checked_c_seen else []

    def _cc_has(flag):
        return any(t == flag or t.startswith(flag + "=") for t in _cc_flags)

    checked_c_default_output = checked_c_seen and make_seen \
        and output is None and len(sources) == 1 \
        and sources[0].endswith(('.hs', '.lhs')) \
        and not compile_only and not fno_code_seen and not backpack_seen \
        and not unit_at_seen and not no_hs_main_seen \
        and "-no-link" not in _cc_flags \
        and not _cc_has("-main-is") and not _cc_has("--entry") \
        and not _cc_has("-this-unit-id") \
        and not _cc_has("-this-package-name") \
        and not _cc_has("-reexported-module") \
        and not _cc_has("-hidden-module") \
        and not any(t in ("-odir", "--odir", "--out-dir")
                    or t.startswith(("-odir=", "--odir=", "--out-dir="))
                    or (t.startswith("-odir") and len(t) > 5)
                    for t in _cc_flags)
    # Note [Adapter checked-C one-shot compile-only lane]: upstream
    # ``ffi`` ``compile`` rows (``T11983``: ``{{compiler}} -c
    # T11983.hs T11983.c``) carry neither ``--make`` nor ``-o``.
    # Exactly that narrow shape also rides: one bare ``-c``, exactly
    # one ``.hs``/``.lhs`` root, no ``--make``/``-fno-code``/
    # Backpack/unit/``-working-dir``/boot root and no explicit
    # output or identity flag (mirroring ``production_argv``'s
    # bare-source-shot eligibility, which omits the synthesized
    # ``--make`` prefix only for it, so the installed door sees
    # ``ccExplicitMake`` false). The companion still validates
    # above and revalidates at the compiler; every other ``-c``
    # shape keeps the refusal below unchanged.
    checked_c_one_shot = checked_c_seen and compile_only \
        and not make_seen and not fno_code_seen and not backpack_seen \
        and not unit_at_seen and boot_working_dir is None \
        and len(sources) == 1 and not boot_sources \
        and sources[0].endswith(('.hs', '.lhs')) \
        and output is None and not no_hs_main_seen \
        and "-no-link" not in _cc_flags \
        and not _cc_has("-main-is") and not _cc_has("--entry") \
        and not _cc_has("-this-unit-id") \
        and not _cc_has("-this-package-name") \
        and not _cc_has("-reexported-module") \
        and not _cc_has("-hidden-module") \
        and not _cc_has("-working-dir") \
        and not _cc_has("-hidir") and not _cc_has("--stem") \
        and not any(t in ("-odir", "--odir", "--out-dir")
                    or t.startswith(("-odir=", "--odir=", "--out-dir=",
                                      "-odir", "--out-dir="))
                    for t in _cc_flags)
    if checked_c_seen and not checked_c_one_shot and \
            (compile_only or fno_code_seen or backpack_seen
             or unit_at_seen or len(sources) != 1
             or "-no-link" in _cc_flags
             or (output is None
                 and not checked_c_default_output)):
        # See Note [Adapter checked-C companion lane (production)]:
        # the companion rides only a real link of exactly one Haskell
        # source -- an explicit ``-o`` link, or the no-output
        # ``--make`` default-output shape above -- or the narrow
        # bare ``-c`` one-shot shape above; never ``--make -c``,
        # no-link ``--make``, unit or Backpack lanes.
        raise AdapterError(
            'checked-C companion requires a link of exactly one Haskell '
            'source with explicit -o or plain --make with default output')
    if output is not None and any(c in output for c in '\0\r\n'):
        raise AdapterError('invalid output path')
    if checked_c_seen and checked_c_out is not None:
        # No binding is recorded: only the validated plain .c
        # basename and exact index path ride to :func:`main`.
        checked_c_out['c_source'] = checked_c_source
        checked_c_out['index'] = checked_c_index
    if unknown_warnings:
        # See Note [W299 production-lane inert flags, elaboration and
        # MHU units]: GHC's exact [GHC-93741] diagnostic for bare
        # unknown -W spellings collected on the production lane.
        _diag_text, _has_error = _unrecognised_warning_diag(argv, unknown_warnings)
        if _has_error:
            raise GhcCliError(_diag_text[:-1] if _diag_text.endswith('\n')
                              else _diag_text)
        if _diag_text and cmdline_diag_out is not None:
            cmdline_diag_out['cmdline_diag'] = _diag_text
    # Note [Explicit make progress on compile-only graphs]
    # A real --make defaults to verbosity 1, including --make -c and
    # --make -fno-code. The installed driver also synthesizes --make for
    # a quiet one-shot -c, and needs -c on the typecheck route. Preserve
    # the user's mode here while it is still distinct. Pinned GHC emits
    # the actual graph progress. An explicit verbosity always wins.
    if (production_lane and make_seen and (compile_only or fno_code_seen)
            and _verbosity_level(_production_flag_positions(forwarded)) is None):
        forwarded.insert(0, '-v1')
    if opt_seen:
        return forwarded
    if backpack_typecheck_lane and not backpack_lane and backpack_seen:
        # Note [Back211 Backpack -O0 default placement]: upstream
        # backpack_typecheck on way normal supplies no -O token, and
        # the production Backpack door requires --backpack to head
        # the argv. The default -O0 therefore rides right after the
        # leading '--backpack <stem>.bkp' pair instead of ahead of
        # it; native (--backpack_lane) and ordinary invocations keep
        # the historical prepend. Misplaced/duplicated raw
        # --backpack tokens still refuse above / in production_argv.
        _bp = forwarded.index('--backpack')
        return forwarded[:_bp + 2] + ['-O0'] + forwarded[_bp + 2:]
    return ['-O0', *forwarded]


# Note [W299 production-lane inert flags, elaboration and MHU units]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The production ``exe:ghc`` door (``unified_testsuite_argv``) refuses
# several exact pinned-GHC spellings that are inert on the JVM lane:
# C-compiler warning controls (``-optc``; no C compiler ever runs),
# debug-info levels (``-g``..``-g3``; no DWARF), breakpoint-off /
# safe-haskell-off / orig-thunk-info toggles, info-table provenance,
# and a user ``-outputdir`` on the --make lane (the installed CLI
# appends its own owned outputdir). On the production lane only
# (:func:`main` passes ``production_lane``) those spellings are
# accepted here and stripped by :func:`_production_strip_inert`
# before translation; every other lane keeps its pinned refusals.
# ``-with-rtsopts`` strips only on compile-only shapes -- on a link
# lane it changes the packaged program's RTS defaults, so it rides
# to ``production_argv``, which forwards it ``=``-joined on the
# executable link lane only (see Note [Baked RTS options on the
# link lane] there). ``-working-dir`` is never stripped (it
# changes source resolution).
# Backpack compile shapes (no ``-o``) elaborate through the real
# pinned frontend on the production typecheck door only when
# ``backpack_elaborate_lane`` injects the door's ``-fno-code``
# (see the profile check in :func:`compile_arguments`); ``-o``
# backpack links stay refused. Unknown plain ``-W<name>`` warnings
# on the production lane get GHC's own [GHC-93741] diagnostic
# (:func:`_unrecognised_warning_diag`): error severity raises
# :class:`GhcCliError` (exit 1), warning severity is recorded in
# ``cmdline_diag_out`` for :func:`main` to emit before compiling.
_PRODUCTION_INERT_FLAGS = frozenset({
    "-g", "-fno-break-points",
    "-forig-thunk-info", "-fno-orig-thunk-info",
})
_PRODUCTION_STRIP_FLAGS = _PRODUCTION_INERT_FLAGS | frozenset({
    "-g0", "-g1", "-g2", "-g3", "-finfo-table-map",
    "-fdistinct-constructor-tables",
})
# Note [bare -i pairing outside unit files]: ``-i`` rides this
# pair table for the private/general helpers (inert-strip, MHU
# outer flags, warning scan) and ``production_argv`` keeps its
# driver-private paired ``-i DIR`` contract there, unchanged.
# Only ``_expand_unit_tokens`` below special-cases bare ``-i``:
# upstream MHU unit files spell pinned GHC's ``OptPrefix`` ``-i``
# (reset, consumes nothing), and that meaning is scoped to the
# unit-file expansion path -- never guessed in ``production_argv``
# from whether a path exists or from earlier roots.
_PRODUCTION_PAIR_FLAGS = frozenset({
    "-o", "-i", "-package", "-package-id", "-hide-package",
    "-trust", "-distrust",
    "-working-dir", "-main-is", "-this-unit-id", "-unit", "-hidir",
    "-odir", "-dppr-cols", "-unit-id", "-instantiated-with",
})
# Unit-file expansion only: bare HasArg/SepArg spellings (pinned
# CmdLine ``processOneArg`` claims the next token unconditionally,
# flag-like or not) whose operand must never be re-read as a bare
# ``-i`` reset or an ``@file`` -- otherwise the reset launders an
# operand into invented import-path clearing.  Superset of the
# production pairs with the production door's own SepArg checks,
# the inert-strip pairs, and the pinned GHC HasArg/SepArg names
# (Session.hs: main-is/dep-suffix/dep-makefile/exclude-module/
# ghcversion-file/haddock-opts/ghci-script/interactive-print/
# ignore-package/hpcdir/package-env/fplugin-opt/H).  NoArg
# spellings are NOT here: they claim nothing, so a following
# bare ``-i`` stays a genuine reset.
_UNIT_PAIR_FLAGS = _PRODUCTION_PAIR_FLAGS | frozenset({
    "-optc", "-outputdir", "-with-rtsopts",
    "-dinline-check", "-drule-check",
    "-interactive-print", "-ignore-package", "-exclude-module",
    "-dep-suffix", "-dep-makefile", "-ghcversion-file",
    "-haddock-opts", "-ghci-script", "-hpcdir",
    "-package-env", "-fplugin-opt", "-H",
})
# ``-i``-led spellings that are not import paths.  Exact NoArg
# names claim nothing (a glued suffix falls back to pinned
# ``-i`` OptPrefix by longest-match/arg_ok, so the check is exact);
# HasArg names claim their glued/= payload in one token (the bare
# form is claimed as a pair above, so only glued forms reach the
# prefix check).  Without this, ``-interactive-print`` and kin
# were split as glued ``-i`` include paths in unit expansion.
_UNIT_I_NOARG_FLAGS = frozenset({
    "-ignore-dot-ghci", "-include-pkg-deps", "-include-cpp-deps",
})
_UNIT_I_GLUED_PREFIXES = ("-interactive-print", "-ignore-package")
_UNRECOGNISED_CAT = "unrecognised-warning-flags"


def _is_plain_unknown_warning(arg: str) -> bool:
    """Plain ``-W<name>`` / ``-Wno-<name>`` with a grammar-valid name.

    Only reached after every pinned warning branch above it in
    :func:`compile_arguments` declined, so known names, groups and
    payload spellings never land here.
    """
    if arg in ("-Werror", "-Wno-error"):
        return False
    for prefix in ("-Wno-", "-W"):
        if arg.startswith(prefix):
            return _WARNING_CONTROL_NAME_RE.fullmatch(
                arg[len(prefix):]) is not None
    return False


def _unrecognised_warning_diag(argv, unknown):
    """(diagnostic text, has_error) for bare unknown ``-W`` spellings.

    Mirrors pinned GHC: category enablement is sequential in argv
    order (``-w`` disables, ``-Wunrecognised-warning-flags``
    re-enables), while error severity is the final
    ``-Werror`` / ``-Werror=<cat>`` state (``-Wno-error=<cat>``
    cancels it). Value tokens of pair flags and ``+RTS`` bracket
    contents are not flag positions.
    """
    enabled, error_on, diagnosed = True, False, []
    unknown_set, skip_next, in_rts = set(unknown), False, False
    for tok in argv:
        if in_rts:
            if tok == "-RTS":
                in_rts = False
            continue
        if tok == "+RTS":
            in_rts = True
            continue
        if skip_next:
            skip_next = False
            continue
        if tok in _PRODUCTION_PAIR_FLAGS or tok in ("-optc", "-outputdir",
                                                    "-with-rtsopts"):
            skip_next = True
            continue
        if tok == "-w":
            enabled = False
        elif tok in ("-W", "-W" + _UNRECOGNISED_CAT):
            enabled = True
        elif tok == "-Wno-" + _UNRECOGNISED_CAT:
            enabled = False
        elif tok in ("-Werror", "-Werror=" + _UNRECOGNISED_CAT):
            error_on = True
        elif tok == "-Wno-error=" + _UNRECOGNISED_CAT:
            error_on = False
        elif tok in unknown_set and enabled:
            diagnosed.append(tok)
    if not diagnosed:
        return "", error_on
    bracket = ("[-W%s, Werror=%s]" % (_UNRECOGNISED_CAT, _UNRECOGNISED_CAT)
               if error_on else "[-W%s (in -Wdefault)]" % _UNRECOGNISED_CAT)
    word = "error" if error_on else "warning"
    return "".join("\non the commandline: %s: [GHC-93741] %s\n"
                   "    unrecognised warning flag: %s\n" % (word, bracket, tok)
                   for tok in diagnosed), error_on


def _is_joined_output_token(token) -> bool:
    """Whether ``token`` is production_argv's joined ``-o<name>`` spelling."""
    return (isinstance(token, str) and len(token) > 2 and token[2] != "="
            and token.startswith("-o")
            and not token.startswith(("-odir", "-hidir", "-opt",
                                      "-outputdir")))


def _production_flag_positions(forwarded):
    """Flag-position tokens of ``forwarded`` for link-shape classification.

    Pair-flag operands (``_UNIT_PAIR_FLAGS`` / ``--entry``) and
    ``+RTS`` bracket payload are hidden -- never flag positions --
    exactly as ``production_argv`` scans them, so an operand spelled
    like ``-o``/``-odir=``/``-c`` can neither trigger nor exclude a
    link lane.  Response-file words reach here already expanded by
    :func:`compile_arguments`, so nested ``@file`` flags classify by
    their expanded tokens.
    """
    positions, index, in_rts = [], 0, False
    while index < len(forwarded):
        tok = forwarded[index]
        if in_rts:
            if tok == "-RTS":
                in_rts = False
            index += 1
            continue
        if tok == "+RTS":
            in_rts = True
            index += 1
            continue
        positions.append(tok)
        index += 2 if tok in _UNIT_PAIR_FLAGS or tok == "--entry" else 1
    return positions


def _production_link_shape(forwarded, *, _mhu_sole_auto_link=False) -> bool:
    """Link test mirroring ``production_argv``'s ``link`` exactly.

    Joined ``-o<name>`` triggers (``-o=`` refuses at the door and
    never triggers); joined ``-odir<dir>`` excludes the ``--make``
    auto-link lane exactly like its pair/``=`` spellings.  The
    private ``_mhu_sole_auto_link`` knob (sole-unit MHU elaboration
    only) additionally admits ``-this-unit-id`` /
    ``-this-package-name`` as auto-link identities, mirroring
    ``production_argv``; every other exclusion is unchanged.
    """
    flags = _production_flag_positions(forwarded)

    def _has(flag):
        return any(t == flag or t.startswith(flag + "=") for t in flags)

    auto_excluded = (
        "-no-hs-main" in flags
        or (not _mhu_sole_auto_link
            and (_has("-this-unit-id") or _has("-this-package-name")))
        or _has("-reexported-module")
        or _has("-hidden-module")
        or any(t in ("-odir", "--odir", "--out-dir")
               or t.startswith(("-odir=", "--odir=", "--out-dir="))
               or (t.startswith("-odir") and len(t) > 5) for t in flags))
    trigger = (any(t == "-o" or _is_joined_output_token(t) for t in flags)
               or _has("-main-is") or _has("--entry"))
    return "-c" not in flags and "-no-link" not in flags and "-fno-code" not in flags \
        and (trigger or ("--make" in flags and not auto_excluded))


def _production_strip_inert(forwarded, *, _mhu_sole_auto_link=False):
    """Drop JVM-inert tokens the production door refuses (W299 note).

    Backpack forwarded argv is returned untouched (its door owns
    the grammar). Pair-flag values and ``+RTS`` brackets ride
    verbatim; ``-with-rtsopts`` strips only off link shapes.
    """
    forwarded = list(forwarded)
    if "--backpack" in forwarded:
        return forwarded
    # Link-shape test mirrors ``production_argv``'s ``link``: an
    # explicit ``-o``/``-main-is``/``--entry`` trigger, or the plain
    # ``--make`` auto-link lane (no retained compile-only
    # exclusions) -- never beside explicit ``-c``/``-fno-code``.
    # Plain shapes without a trigger are the door's synthesized
    # compile-only lane, so they strip like explicit ``-c``.  The
    # sole-unit MHU knob admits the same auto-link shape here so
    # ``-with-rtsopts`` rides onto that link lane instead of
    # stripping (mirroring ``production_argv`` exactly).
    link = _production_link_shape(
        forwarded, _mhu_sole_auto_link=_mhu_sole_auto_link)
    out, index = [], 0
    while index < len(forwarded):
        tok = forwarded[index]
        if tok == "-optc":
            index += 2
            continue
        if _is_optc_warning(tok) or tok in _PRODUCTION_STRIP_FLAGS:
            index += 1
            continue
        if tok == "-outputdir":
            index += 2
            continue
        if tok.startswith("-outputdir="):
            index += 1
            continue
        if not link and tok == "-with-rtsopts":
            index += 2
            continue
        if not link and tok.startswith("-with-rtsopts="):
            index += 1
            continue
        if tok == "+RTS":
            end = index + 1
            while end < len(forwarded) and forwarded[end - 1] != "-RTS":
                end += 1
            out.extend(forwarded[index:end])
            index = end
            continue
        if tok in _UNIT_PAIR_FLAGS and index + 1 < len(forwarded):
            # Claim HasArg/SepArg operands (unit-pair superset) so
            # a literal -i or a strip-flag operand is never
            # re-paired/-stripped as a flag in its own right; the
            # production door then refuses unadmitted spellings.
            out.extend([tok, forwarded[index + 1]])
            index += 2
            continue
        out.append(tok)
        index += 1
    return out


def _mhu_outer_flags(forwarded):
    """Outer flags of an MHU argv: ``-unit`` pairs and dummy targets go.

    Stock multi-unit mode parses each unit from the initial flags
    plus its unit file; leftover outer positionals are ignored
    (see Note [W294 hyphenated multiunit dummy targets]).
    """
    out, index = [], 0
    while index < len(forwarded):
        tok = forwarded[index]
        if tok == "-unit":
            index += 2
            continue
        if tok.startswith("-unit="):
            index += 1
            continue
        if tok == "+RTS":
            end = index + 1
            while end < len(forwarded) and forwarded[end - 1] != "-RTS":
                end += 1
            out.extend(forwarded[index:end])
            index = end
            continue
        if tok in _PRODUCTION_PAIR_FLAGS and index + 1 < len(forwarded):
            out.extend([tok, forwarded[index + 1]])
            index += 2
            continue
        if tok.startswith("-"):
            out.append(tok)
        index += 1
    return out


def _unit_file_tokens(spec):
    """Response tokens of one ``@<file>`` unit spec (fail closed)."""
    try:
        text = Path(spec[1:]).read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError, ValueError):
        raise AdapterError(f"cannot read unit file {spec!r}")
    try:
        return shlex.split(text)
    except ValueError:
        raise AdapterError(f"malformed unit file {spec!r}")


def _expand_unit_tokens(tokens, depth=0):
    """Flatten one unit's tokens; see ``_expand_unit_tokens_marked``."""
    return _expand_unit_tokens_marked(tokens, depth)[0]


def _expand_unit_tokens_marked(tokens, depth=0):
    """Flatten one unit's response-file tokens, upstream ``-i`` here.

    Pinned GHC registers ``-i`` as ``OptPrefix``: a bare ``-i``
    resets the import path and never consumes the next token, so
    in a unit file it emits nothing and removes every earlier
    explicit ``-i`` entry of this unit (glued tokens and
    path-list elements, including ones from an already-expanded
    nested ``@file`` -- the stream is flattened before flags are
    read).  A glued ``-i<pathlist>`` appends its
    ``splitPathList`` elements in order (empty element = ``.``),
    emitted as one glued token per element so the production
    door's ``-working-dir`` guards validate each element.  The
    returned ``had_reset`` records a bare ``-i`` outside ``+RTS``
    (nested ``@file`` resets included) so the caller can give
    this unit's roots pinned cwd-first ``guessTargetId``
    priority privately -- never by emitting a synthetic ``-i.``
    token, which would leak into dependency search.  HasArg/
    SepArg operands (``_UNIT_PAIR_FLAGS``) ride verbatim and are
    never re-read as resets; ``+RTS`` payload rides verbatim.
    """
    out: list = []
    include_positions: set = set()
    in_rts = False
    had_reset = False

    def emit(toks, level):
        nonlocal in_rts, had_reset
        if level > 8:
            raise AdapterError("unit response-file nesting too deep")
        index = 0
        while index < len(toks):
            tok = toks[index]
            if in_rts:
                out.append(tok)
                if tok == "-RTS":
                    in_rts = False
                index += 1
                continue
            if tok == "+RTS":
                in_rts = True
                out.append(tok)
                index += 1
                continue
            if tok == "-i":
                had_reset = True
                if include_positions:
                    out[:] = [t for pos, t in enumerate(out)
                              if pos not in include_positions]
                    include_positions.clear()
                index += 1
                continue
            if tok in _UNIT_PAIR_FLAGS and index + 1 < len(toks):
                out.extend([tok, toks[index + 1]])
                index += 2
                continue
            if isinstance(tok, str) and tok.endswith("=") \
                    and tok[:-1] in _UNIT_I_GLUED_PREFIXES \
                    and index + 1 < len(toks):
                # HasArg with an empty =-payload (``-flag=``):
                # pinned CmdLine rest_no_eq is empty, so the flag
                # claims the next token as its separate argument
                # -- including a literal -i, never a reset.
                out.extend([tok, toks[index + 1]])
                index += 2
                continue
            if tok in _UNIT_I_NOARG_FLAGS \
                    or (isinstance(tok, str) and (
                        tok.startswith(_UNIT_I_GLUED_PREFIXES)
                        or tok.startswith("-instantiated-with="))):
                out.append(tok)
                index += 1
                continue
            if isinstance(tok, str) and tok.startswith("-i") \
                    and len(tok) > 2:
                for elem in tok[2:].split(":"):
                    include_positions.add(len(out))
                    out.append("-i" + (elem or "."))
                index += 1
                continue
            if isinstance(tok, str) and tok.startswith("@") \
                    and len(tok) > 1:
                emit(_unit_file_tokens(tok), level + 1)
                index += 1
                continue
            out.append(tok)
            index += 1

    emit(tokens, depth)
    return out, had_reset


def _unit_id_of(tokens):
    """Home unit id of a unit: last ``-this-unit-id``, else ``main``."""
    uid, index = None, 0
    while index < len(tokens):
        tok = tokens[index]
        if tok == "-this-unit-id" and index + 1 < len(tokens):
            uid = tokens[index + 1]
            index += 2
            continue
        if tok.startswith("-this-unit-id="):
            uid = tok[len("-this-unit-id="):]
        index += 1
    if uid is None:
        return "main"
    if len(uid) >= 2 and uid[0] == uid[-1] and uid[0] in "\"'":
        uid = uid[1:-1]
    return uid


def _find_unit_cycle(ids, deps):
    """First dependency cycle (argv-order DFS), else None."""
    state, stack = {}, []

    def visit(uid):
        state[uid] = 1
        stack.append(uid)
        for dep in deps.get(uid, []):
            if dep not in state:
                found = visit(dep)
                if found is not None:
                    return found
            elif state[dep] == 1:
                return stack[stack.index(dep):]
        stack.pop()
        state[uid] = 2
        return None

    for uid in ids:
        if uid not in state:
            found = visit(uid)
            if found is not None:
                return found
    return None


def _mhu_sole_auto_link_candidate(argv_u) -> bool:
    """True iff one flattened sole-unit argv may take auto-link.

    Pair-claimed flag positions only, so an operand spelled like a
    selector never counts.  Requires an explicit ``--make`` lane
    with a home-unit identity flag (``-this-unit-id`` and/or
    ``-this-package-name``, pair or ``=`` spelling) and none of the
    retained exclusions: no ``-c``/``-no-link``/``-fno-code``/
    ``-no-hs-main``/``-reexported-module``/``-hidden-module``, no
    ``-o`` (pair or joined), no ``-odir``/``--odir``/``--out-dir``,
    no ``-main-is`` and no ``--entry``.  This mirrors pinned
    ``doMake`` over one unit: link mode unless compile-only was
    asked for, with the output named by the graph when it links.
    """
    flags = _production_flag_positions(argv_u)

    def _has(flag):
        return any(t == flag or t.startswith(flag + "=") for t in flags)

    if "--make" not in flags:
        return False
    if not (_has("-this-unit-id") or _has("-this-package-name")):
        return False
    if any(t == "-c" or t == "-fno-code" or t == "-no-hs-main"
           or t == "-no-link" or t.startswith("-no-link=")
           for t in flags):
        return False
    if _has("-reexported-module") or _has("-hidden-module") \
            or _has("-main-is") or _has("--entry") \
            or _has("-odir") or _has("--odir") or _has("--out-dir"):
        return False
    if any(t == "-o" or _is_joined_output_token(t)
           or (t.startswith("-odir") and len(t) > 5) for t in flags):
        return False
    return True


def _mhu_elaborate(forwarded, boot_jar):
    """Elaborate an MHU ``-unit`` lane for the production door.

    Mirrors pinned ``checkDuplicateUnits`` / ``checkUnitCycles``
    (``Driver/Session/Units.hs``): clashing home unit ids and unit
    dependency cycles raise :class:`GhcCliError` with GHC's exact
    bytes. Valid compile-only multi-unit lanes take the
    same-session graph door (one production invocation carrying
    every unit's frozen tokens; see Note [MHU compile-only
    same-session graph lane] below); sole-unit and link shapes keep
    the per-unit translation (all pre-validated before anything
    runs).  ``-working-dir``
    rides each unit's own translation (never stripped).  A
    ``-this-unit-id`` on a link shape admits only the sole-unit
    lane: with more than one unit the whole lane refuses before any
    per-unit translation runs, so no cross-unit substitution can
    link under another unit's identity.
    """
    specs, index = [], 0
    while index < len(forwarded):
        tok = forwarded[index]
        if tok == "-unit" and index + 1 < len(forwarded):
            specs.append(forwarded[index + 1])
            index += 2
            continue
        if tok.startswith("-unit="):
            specs.append(tok[len("-unit="):])
        index += 1
    if not specs:
        raise AdapterError("-unit lane needs at least one -unit value")
    units, resets = [], []
    for spec in specs:
        if spec.startswith("@"):
            toks, had_reset = _expand_unit_tokens_marked(
                _unit_file_tokens(spec))
            units.append(toks); resets.append(had_reset)
        else:
            units.append([]); resets.append(False)
    ids = [_unit_id_of(toks) if toks else spec for spec, toks in zip(specs, units)]
    id_set = set(ids)
    dup = {uid for uid in ids if ids.count(uid) > 1}
    if dup:
        lines = ["  - %s defined in %s" % (uid, spec)
                 for uid, spec in reversed(list(zip(ids, specs))) if uid in dup]
        raise GhcCliError("<command line>: Multiple units with the same "
                          "unit-id:\n" + "\n".join(lines))
    deps = {}
    for uid, toks in zip(ids, units):
        found = []
        for pos, tok in enumerate(toks):
            value = None
            if tok == "-package-id" and pos + 1 < len(toks):
                value = toks[pos + 1]
            elif tok.startswith("-package-id="):
                value = tok[len("-package-id="):]
            if value in id_set and value not in found:
                found.append(value)
        deps[uid] = found
    cycle = _find_unit_cycle(ids, deps)
    if cycle is not None:
        lines = ["  - %s depends on" % uid for uid in cycle[:-1]] + \
                ["  - %s" % cycle[-1]]
        raise GhcCliError("<command line>: Units form a dependency "
                          "cycle:\n" + "\n".join(lines))
    from unified_testsuite_argv import production_argv
    outer = _mhu_outer_flags(forwarded)
    argv_units = []
    for toks in units:
        if "--make" in outer or "-o" in outer or "-c" in outer:
            argv_units.append([*outer, *toks])
        else:
            argv_units.append(["--make", *outer, *toks])
    if len(argv_units) > 1:
        # Note [named108 sole-unit link admission]: production_argv
        # admits -this-unit-id on an explicit-output link because one
        # invocation is one home unit; across several units that
        # per-unit split would let one unit link under its own (or a
        # substituted) identity while siblings compile separately.
        # Refuse the whole lane here -- after the exact duplicate /
        # cycle diagnostics above, before any unit runs -- whenever a
        # multi-unit argv carries the identity on a link shape.
        # Compile-only multi-unit shapes keep their legacy lane.
        for argv_u in argv_units:
            positions = _production_flag_positions(argv_u)
            if any(t == "-this-unit-id"
                   or t.startswith("-this-unit-id=") for t in positions) \
                    and _production_link_shape(argv_u):
                raise AdapterError(
                    "-this-unit-id on an executable link lane needs a "
                    "sole home unit (multi-unit link lanes take no "
                    "home-unit identity)")
    # Note [MHU units take no -ignore-package]: admission is for
    # the regular compile-only lane only (T4806/T4806a); an MHU
    # unit (outer flags or unit-file tokens, pair-claimed so an
    # operand spelling never counts) refuses here even on a -c
    # outer shape, before any per-unit translation runs.
    for argv_u in argv_units:
        if "-ignore-package" in _production_flag_positions(argv_u):
            raise AdapterError(
                "-ignore-package needs the regular compile-only "
                "lane (-c/-fno-code); MHU unit lanes take no "
                "-ignore-package")
    # Note [MHU compile-only same-session graph lane]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # A multi-unit lane on no link shape (every unit excludes the
    # auto-link lane via its home-unit identity, or carries an
    # explicit -c) takes the single-graph production door: one
    # invocation whose frozen unit token groups GhcdMain collects
    # and MstgCapture hands to pinned ``initMulti`` in one session,
    # so progress, ordering and same-named modules are GHC's own.
    # A sole unit with CPP options needs initMulti too. Its -I and
    # -optP arguments are interpreted in that unit's -working-dir,
    # including for modules discovered later by downsweep. Flattening
    # into the ordinary --make argv loses that scope. Link shapes and
    # ordinary single-unit invocations retain their existing paths.
    unit_cpp = (len(units) == 1 and any(
        flag.startswith(("-I", "-optP"))
        for flag in _production_flag_positions(units[0])))
    if (len(argv_units) > 1 or unit_cpp) and not any(
            _production_link_shape(argv_u) for argv_u in argv_units):
        try:
            # Note [MHU bare -i reset on the same-session lane]:
            # expansion dropped each unit's bare ``-i`` (pinned
            # OptPrefix reset -- ``addImportPath ""`` clears every
            # import path, outer ones included) and already removed
            # the glued paths preceding it, so restoring one reset
            # at the head of the frozen group has exactly its
            # effect inside ``initMulti``, which parses the group
            # on the session's initial flags: the paths after the
            # reset still follow in order.  The legacy lane below
            # keeps its ``_mhug_cwd_first`` root priority instead,
            # and a unit with no reset rides unchanged.
            return [production_argv(
                _production_strip_inert(outer), boot_jar,
                _mhu_units=[(["-i", *_production_strip_inert(toks)]
                              if had_reset else
                              _production_strip_inert(toks))
                            for toks, had_reset in zip(units, resets)])]
        except ValueError as error:
            raise AdapterError(str(error)) from error
    # Note [MHU sole-unit auto-link entry selection]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # A sole frozen unit in --make link mode (no -c/-no-link/…)
    # carrying only home-unit identity exclusions
    # (``-this-unit-id``/``-this-package-name``) elaborates onto
    # the graph-selected auto-link lane instead of the synthesized
    # compile-only lane: pinned ``doMake`` over one unit links a
    # ``Main`` graph (output from the main source path, e.g. a
    # ``-working-dir p1 Main.hs`` unit linking ``p1/Main``) and
    # compiles entry-less graphs per-root without linking.  The
    # multi-unit identity refusal above and every other retained
    # exclusion keep their lanes; the knob is set only here, for
    # exactly one unit, after duplicate/cycle elaboration.
    sole_auto_link = (len(argv_units) == 1
                      and _mhu_sole_auto_link_candidate(argv_units[0]))
    translated = []
    for argv_u, had_reset in zip(argv_units, resets):
        try:
            translated.append(production_argv(
                _production_strip_inert(
                    argv_u, _mhu_sole_auto_link=sole_auto_link),
                boot_jar,
                _mhug_cwd_first=had_reset,
                _mhu_sole_auto_link=sole_auto_link))
        except ValueError as error:
            raise AdapterError(str(error)) from error
    return translated



def restore_no_link_make(argv: list[str], forwarded: list[str]) -> list[str]:
    """Re-attach ``--make`` for the no-link whole-graph lane.

    Note [Adapter entry-less make no-link lane]
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    ``compile_arguments`` swallows ``--make`` (its forwarded shape is
    pinned by several triads). That is right with ``-o`` (a real
    link) but wrong without it: ``--make`` with no ``-o`` is GHC's
    no-link compile (upstream ``multimod_compile`` / ``compile`` rows
    such as ``T3286``, ``T25206``, ``pkg02``), whose module graph may
    have no ``Main``. Arriving as a bare link-profile request it ran
    the CLI's default automatic worker-selection route, which refuses
    an entry-less set ("automatic worker selection needs an
    executable entry module"; that refusal is pinned by
    ``test_pixel_temurin_ambiguous_nonmain_triad`` and stays). The
    CLI already owns the right lane: ``--make`` without ``-o`` selects
    compile-only. So exactly that invocation gets the original
    ``--make`` token back, in front of the other flags. ``-c`` already
    selects compile-only, and ``-o`` keeps the link route, so neither
    changes. The adapter never passes ``--auto``.
    """
    # See Note [W271 response-file and unit-lane propagation]: ``--make``
    # may arrive via an expanded ``@<file>`` response word, and a
    # ``-unit @<file>`` lane is inherently a make lane (its targets live
    # in the unit files), so either restores the token here.
    try:
        expanded = _expand_response_args(list(argv))
    except AdapterError:
        expanded = list(argv)
    flags = _production_flag_positions(forwarded)
    if ('--make' in _production_flag_positions(expanded)
            or '-unit' in flags) \
            and '-c' not in flags \
            and not any(t == '-o' or _is_joined_output_token(t)
                        for t in flags):
        return ['--make', *forwarded]
    return forwarded


def compiler_environment(environ: Mapping[str, str],
                         target: InstalledTarget | NativeTarget) -> dict[str, str]:
    # Keep benign per-test variables, while reusing the maintained credential
    # deny rules. Also close JVM/native-loader/RTS injection and resource overrides.
    from agent_env import DEFAULT_DENY_PATTERNS, deliberately_excluded, matches_deny
    excluded = {'JAVA_TOOL_OPTIONS', 'JDK_JAVA_OPTIONS', '_JAVA_OPTIONS', 'JAVA_OPTIONS',
                'JDK_ALTERNATE_VM', 'JRE_HOME', '_JAVA_SR_SIGNUM', '_JAVA_LAUNCHER_DEBUG', 'CLASSPATH',
                'GHCRTS', 'GHC_PACKAGE_PATH', 'PYTHONPATH', 'PYTHONHOME', 'LD_PRELOAD',
                'LD_LIBRARY_PATH', 'GHC_JVM_PROFILE', 'GHC_JVM_HOME', 'JAVA_HOME',
                checked_c.BINDING_ENV, checked_c.INDEX_ENV}
    excluded |= BMSTG_ENVS
    credentials = {'NIX_CONFIG', 'NIX_REMOTE', 'NPM_TOKEN', 'CARGO_REGISTRY_TOKEN'}
    result = {k: v for k, v in environ.items()
              if not matches_deny(k, DEFAULT_DENY_PATTERNS) and not deliberately_excluded(k.upper())
              and k.upper() not in excluded and k.upper() not in credentials
              and not re.fullmatch(r'CARGO_REGISTRIES_.+_TOKEN', k.upper())
              and not k.upper().startswith(('DYLD_', 'LD_', 'GHC_JVM_TEST_',
                                            PIXEL_ENV_PREFIX))}
    extra = {'GHC_ENVIRONMENT': '-'}
    if not isinstance(target, NativeTarget):
        extra.update(GHC_JVM_HOME=str(target.prefix), JAVA_HOME=str(target.java_home))
    result.update(extra)
    return result


def compiler_exec(environ: Mapping[str, str], target: InstalledTarget | NativeTarget,
                  profile: Path) -> tuple[str, list[str]]:
    """Choose the existing sandbox route or exact leased native orchestration.

    The installed driver launches its own generated frontend/guest stages
    under their product-owned policies. Wrapping that trusted orchestration
    in the compiler trial profile would nest sandbox-exec and prevent those
    stages from applying their distinct policies. The lease marker is only a
    request; the caller must independently admit and supervise this process
    tree. In its absence preserve the historical single sandbox exec exactly.
    """
    lease = environ.get(LEASE_ENV)
    if lease is None:
        return SANDBOX, [SANDBOX, '-f', str(profile), str(target.compiler)]
    if lease != '1':
        raise AdapterError(f'{LEASE_ENV} must be exactly 1 when present')
    raw = environ.get(INSTALLED_COMMAND_ENV, '')
    if not raw or '\0' in raw or any(c in raw for c in '\r\n') or not Path(raw).is_absolute():
        raise AdapterError(f'{INSTALLED_COMMAND_ENV}: leased route needs an absolute executable path')
    try:
        configured = Path(raw).resolve(strict=True)
        selected = target.compiler.resolve(strict=True)
    except (OSError, RuntimeError) as error:
        raise AdapterError(f'{INSTALLED_COMMAND_ENV}: cannot resolve leased executable') from error
    if configured != selected or not configured.is_file() or not os.access(configured, os.X_OK):
        raise AdapterError(f'{INSTALLED_COMMAND_ENV}: leased executable differs from validated installed target')
    # Native orchestration is admitted by the outer controller. Preserve its
    # child policy construction and all generated-stage sandbox boundaries.
    return str(target.compiler), [str(target.compiler)]


def restore_python_signals() -> None:
    """Only subprocess restore_signals cases; preserve caller-custom handlers."""
    for name in ('SIGPIPE', 'SIGXFZ', 'SIGXFSZ'):
        number = getattr(signal, name, None)
        if number is not None and signal.getsignal(number) == signal.SIG_IGN:
            signal.signal(number, signal.SIG_DFL)


# Note [Adapter testsuite stderr normalization]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The installed CLI keeps its fixed failure wrapper on ITS stderr
# (pinned by ``tests/e2e/test_native_cli_frontend_checks.py``):
# ``source-to-jar refused: frontend failed: ProcExit <N>\n--- stderr ---\n``
# ahead of the raw frontend diagnostics, with a ``Compiling <File>.hs``
# progress line on stdout. Upstream ``testlib.simple_build`` compares the
# raw GHC error diagnostics against golden ``.stderr`` files, so the
# testsuite compiler seam strips exactly this chrome before the driver
# sees stderr. Exit code and every diagnostic byte pass through 100%
# intact (INV-TEST-003): only the anchored two-line wrapper prefix is
# removed, and only when it matches byte-exactly. Anything else --
# including a diagnostic that merely mentions the wrapper text -- passes
# through untouched. Stdout streams verbatim (the ``Compiling`` progress
# line is stdout, never part of the stderr golden comparison).
#
# Note [Adapter should-fail stderr unwrapping]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Live temurin-jar runs (job-1127: 2,888 ``should_fail`` stderr
# mismatches like ``ado002``) showed the frontend-failure envelope has
# THREE wrapper parts, not one: the anchored header above (the
# ``source-to-jar refused: `` prefix is absent on the bare
# ``renderOutcome`` spelling, so both spellings ride), then the raw GHC
# diagnostic, then the supervisor terminal marker the supervised
# capture appends to the frontend's own stderr
# (``supervisor: tool-terminal si_code si_status 1 <M>\n``), then the
# ``\n--- stdout ---\n<stdout>`` section ``renderOutcome`` always
# appends. The old seam stripped only the header, so the golden compare
# saw the supervisor marker plus the whole stdout section. The seam now
# cuts the body at the FIRST ``\n--- stdout ---\n`` marker (a genuine
# GHC diagnostic never contains that line; cutting at the first one
# keeps any such bytes in the frontend's own stdout out of the
# diagnostic) and drops exactly one TRAILING supervisor terminal line
# with a numeric status, returning the diagnostic byte-identical with
# no strip()/splitlines() anywhere (a leading ``\n`` from GHC stderr
# is preserved). Envelopes without the stdout section (the pinned
# no-stdout shape) still unwrap to every byte after the header.
# Only this exact frontend-failure shape unwraps: adapter refusals,
# usage text, and linker/compiler/internal errors
# (``source-to-jar refused: <anything-else>``, ``ghc-jvm-compiler:``,
# ``usage:``, ...) never match the anchored header and stay loud, and
# a non-numeric supervisor tail (``... si_status 1 zero``) is kept, not
# dropped, so foreign chrome fails closed in the golden compare.
_CLI_FAILURE_HEADER_RE = re.compile(
    rb"(?:source-to-jar refused: )?frontend failed: ProcExit [0-9]+\r?\n--- stderr ---\r?\n")

# Note [W275 JVM picked-up banner stripping]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# A host ``JAVA_TOOL_OPTIONS`` family export makes every JVM print
# ``Picked up JAVA_TOOL_OPTIONS: <value>`` (likewise
# ``JDK_JAVA_OPTIONS`` / ``_JAVA_OPTIONS``) to stderr before any
# program byte. That banner broke the anchored envelope unwrap
# above (the header no longer matched at offset 0), so should_fail
# goldens compared against banner-plus-envelope chrome. The seam
# now drops leading picked-up lines (possibly several, one per
# exported trap name) before the envelope match; a genuine GHC
# diagnostic can never begin with that exact JVM banner, so this
# removes no diagnostic byte (INV-TEST-003).
_PICKED_UP_RE = re.compile(
    rb"(?:Picked up (?:JAVA_TOOL_OPTIONS|JDK_JAVA_OPTIONS|_JAVA_OPTIONS):[^\r\n]*(?:\r?\n|\Z))+")


def _strip_picked_up(data: bytes) -> bytes:
    """Drop leading JVM ``Picked up *_OPTIONS:`` banner lines."""
    match = _PICKED_UP_RE.match(data)
    return data[match.end():] if match is not None else data

_STDOUT_SECTION_MARKER = b"\n--- stdout ---\n"

_SUPERVISOR_TRAILER_RE = re.compile(
    rb"supervisor: tool-terminal si_code si_status 1 [0-9]+\n?\Z")

# Note [Adapter compile-mode make-progress stderr silence]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Live Pixel (job-1676/job-1678): single-test compile rows (``pkg02``,
# ``T3286``, ...) fail ``stderr mismatch`` because the compiler prints
# GHC's own ``--make`` progress lines on success::
#
#     [1 of 2] Compiling T3286b ( T3286b.hs, .../T3286.jar.stage/c0/ghc/T3286b.o )
#     [2 of 2] Compiling T3286 ( T3286.hs, .../T3286.jar.stage/c0/ghc/T3286.o )
#
# Upstream expects zero stderr from a clean ``ghc -c``-style compile,
# and ``testlib`` merges the compiler stdout into ``.comp.stderr``
# for the golden compare -- so progress on EITHER stream fails the
# golden, whether the frontend wrote it to stdout (stock ``ghc``
# sends ``[N of M] Compiling`` to stdout unless redirected) or to
# stderr. ``-v0`` suppresses ``--make`` progress at the source, but
# the adapter must not rewrite quiet invocations into ``-v0`` (the
# forwarded argv shape is pinned by the entry-less/``-v0``/``-v1``
# triads). Instead the forwarding seam drops exactly these progress
# lines from BOTH streams when no explicit verbosity asked for them,
# preserving every other byte (warnings, errors, ``-ddump-*`` output,
# which never match the anchored ``[N of M]`` shape) per INV-TEST-003.
# An explicit ``-v1`` (or any ``-v<n>`` with ``n > 0``, last-wins
# like GHC) keeps every progress byte for the verbose goldens
# (``driver/T20030``) that pin them.
_MAKE_PROGRESS_RE = re.compile(
    rb"(?m)^\[\d+ of \d+\] (?:Compiling|Linking|Processing)\b[^\r\n]*\r?\n?")

_VERBOSE_LEVEL_RE = re.compile(r"-v[0-9]+")


def _verbosity_level(argv: list[str]) -> int | None:
    """Last explicit ``-v<n>`` level (bare ``-v`` is 1), like GHC; else None."""
    level: int | None = None
    for arg in argv:
        if arg == "-v":
            level = 1
        elif _VERBOSE_LEVEL_RE.fullmatch(arg) is not None:
            try:
                level = int(arg[2:])
            except ValueError:
                continue
    return level


# Note [W265 multimod --make progress is golden-pinned]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``testlib.simple_build`` merges compiler stdout into
# ``comp.stderr`` and ``normalise_errmsg`` never strips ``[N of M]``
# lines, so ``multimod_compile_fail`` goldens (``BadFamInstDecl``,
# ``Check06``, ``SafeLang12``) pin progress bytes literally. Stock
# ``ghc`` emits progress only under ``--make`` without ``-v0`` (and
# everywhere under ``-v>0``); single-file ``-c`` lanes and ``-v0``
# multimod success rows (``T3286``/``pkg02`` pass ``-v0`` in their
# ``all.T`` definitions) emit none. ``_keep_make_progress`` therefore
# keeps progress for ``--make`` unless the last verbosity is ``0``,
# and strips it in every other quiet case -- stock emission, not a
# new normaliser (INV-TEST-003: no golden or threshold is touched).
# Note [Back214 production Backpack progress is golden-pinned]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Stock ``ghc --backpack`` emits the same anchored ``Processing`` /
# ``Compiling`` progress as ``--make`` (the pinned ``doBackpack``
# lane writes it to stdout), and the backpack goldens pin those
# bytes literally -- but the translated production argv heads
# ``--backpack`` with neither ``--make`` nor ``-v``, so the quiet
# strip deleted them on both streams. The keep predicate therefore
# also recognises exactly the real production typecheck shape
# :func:`_is_production_backpack_typecheck`: the cold production
# argv ``main`` hands :func:`run_compiler_and_forward` is
# ``[sandbox, -f, profile, exe, --backpack, --target=jvm,
# --rts-abi=production, --boot-jar, <boot>, <stem>.bkp,
# -outputdir, <stem>.out, -fno-code, ...]`` (the
# ``unified_testsuite_argv.production_argv`` prefix), while the
# warm/direct route hands the same translated shape unprefixed
# (head ``--backpack``, or right after a bare compiler token).
# The pre-translation native forwarded shape (``-O0`` ahead of
# ``--backpack``, no production prefix tokens) and every
# misplaced, duplicated, stem-mismatched or trailing-positional
# variant never match and keep the default strip. This only
# stops stripping the compiler's own bytes: it synthesises
# nothing (:func:`_align_make_progress` still requires ``--make``,
# so no ``Linking`` line is ever generated here), and the last
# verbosity still wins (``-v0`` strips, ``-v>0`` keeps).
def _is_production_backpack_typecheck(argv: list[str]) -> bool:
    """True only for the exact translated production Backpack door.

    Anchored as in Note [Back214 production Backpack progress is
    golden-pinned]: ``--backpack`` at the head of the translated
    argv (warm/direct), right after a bare compiler token, or
    right after the cold sandbox prefix, followed by the exact
    ``--target=jvm --rts-abi=production --boot-jar <boot>
    <stem>.bkp -outputdir <stem>.out -fno-code`` sequence, with
    no mode/duplicate token or bare positional trailing it.
    """
    if not all(isinstance(arg, str) for arg in argv):
        return False
    if argv.count('--backpack') != 1:
        return False
    index = argv.index('--backpack')
    anchored = index == 0 or (
        index == 1 and bool(argv[0]) and not argv[0].startswith('-')) or (
        index == 4 and bool(argv[0]) and not argv[0].startswith('-')
        and argv[1] == '-f'
        and bool(argv[2]) and not argv[2].startswith('-')
        and bool(argv[3]) and not argv[3].startswith('-'))
    if not anchored or len(argv) < index + 9:
        return False
    if argv[index + 1:index + 4] != ['--target=jvm', '--rts-abi=production',
                                     '--boot-jar']:
        return False
    boot, recipe = argv[index + 4], argv[index + 5]
    if not boot or boot.startswith('-') \
            or any(c in boot for c in '\0\r\n\t'):
        return False
    stem = recipe[:-4] if recipe.endswith('.bkp') else ''
    if not stem or '/' in recipe or '\\' in recipe \
            or any(c in recipe for c in '\0\r\n \t'):
        return False
    if argv[index + 6] != '-outputdir' or argv[index + 7] != stem + '.out':
        return False
    # Concrete compile/run shapes carry no -fno-code (a bare -o pair
    # may follow the -outputdir pair instead); both are genuine
    # pinned-doBackpack progress, kept exactly as emitted.
    tail = index + 8
    seen_fno = seen_out = False
    while tail < len(argv):
        token = argv[tail]
        if token == '-package':
            if tail + 1 >= len(argv):
                return False
            tail += 2
            continue
        if token == '-fno-code' and not seen_fno and not seen_out:
            seen_fno = True
            tail += 1
            continue
        if token == '-o' and not seen_out and not seen_fno:
            if tail + 1 >= len(argv) or not argv[tail + 1] \
                    or '/' in argv[tail + 1] or '\\' in argv[tail + 1] \
                    or argv[tail + 1].startswith('-') \
                    or argv[tail + 1] in ('.', '..', recipe, stem + '.out') \
                    or argv[tail + 1].endswith('.bkp'):
                return False
            seen_out = True
            tail += 2
            continue
        if token in ('--make', '-c', '-o', '--backpack', '-fno-code',
                     '-outputdir') or not token.startswith('-'):
            return False
        tail += 1
    return True


def _keep_make_progress(argv: list[str]) -> bool:
    """True when stock GHC would emit ``[N of M]`` progress for ``argv``.

    Explicit ``-v>0`` (last-wins, bare ``-v`` counts) always keeps;
    under ``--make``, and under the exact production ``--backpack``
    typecheck shape (Note [Back214 production Backpack progress is
    golden-pinned]), progress is kept unless the last verbosity is
    ``0`` (absent counts as kept, matching stock emission);
    every other quiet shape (``-c``, link-only, ``-v0``, native or
    misplaced ``--backpack``) strips.
    """
    level = _verbosity_level(argv)
    if level is not None and level > 0:
        return True
    if '-c' in argv:
        # A bare -c gets a synthetic --make at the production door.
        # Explicit make graphs carry a verbosity level by this point.
        # See Note [Explicit make progress on compile-only graphs].
        return False
    return level != 0 and ('--make' in argv
                            or _is_production_backpack_typecheck(argv))


def strip_make_progress(data: bytes) -> bytes:
    """Drop ``[N of M] Compiling/Linking/Processing`` lines; identity otherwise.

    Removes whole lines anchored at ``^[N of M] Compiling``/
    ``Linking``/``Processing`` (including the line ending), leaving
    every other byte
    -- diagnostics, warnings, dumps -- byte-identical for the golden
    compare. Inputs without that anchored shape return byte-identical.
    """
    if b"[" not in data:
        return data
    return _MAKE_PROGRESS_RE.sub(b"", data)


def normalize_cli_stderr(data: bytes) -> bytes:
    """Strip the installed-CLI frontend-failure envelope; identity otherwise.

    Removes the anchored ``[source-to-jar refused: ]frontend failed:
    ProcExit <N>`` + ``--- stderr ---`` two-line header when present,
    then cuts the ``\\n--- stdout ---\\n<stdout>`` section and one
    trailing supervisor terminal line, returning the raw frontend
    diagnostics byte-identical. Any input without that exact byte
    header (clean compiles, adapter refusals, internal/linker/usage
    errors, genuine GHC output) returns byte-identical, save only
    leading JVM ``Picked up *_OPTIONS:`` banner lines (w275).
    """
    data = _strip_picked_up(data)
    match = _CLI_FAILURE_HEADER_RE.match(data)
    if match is None:
        return data
    body = data[match.end():]
    cut = body.find(_STDOUT_SECTION_MARKER)
    if cut != -1:
        body = body[:cut]
    trailer = _SUPERVISOR_TRAILER_RE.search(body)
    if trailer is not None:
        body = body[:trailer.start()]
    return body


# Note [W256 stderr/diagnostic passthrough]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Top Pixel ``should_fail`` stderr mismatches cluster on real-GHC
# diagnostic shapes (``File.hs:L:C:`` location lines, module-resolution
# sentences, the ``[-Wmissing-home-modules]`` tag, GHC CLI banners)
# whose bytes must reach the golden compare byte-identical with GHC's
# own exit status (1) -- never the wrapper's exit 2, never seam chrome
# (INV-TEST-001/003: genuine failures are never silenced, and no
# testlib, golden, threshold, or adapter pin is touched here). The
# classifiers live in :mod:`pixel_pkg_and_banner_compat` (w255-04:
# ``is_real_ghc_diagnostic`` / ``passthrough_stderr``); this seam only
# *wires* them into the forwarding path. :func:`forward_compiler_stderr`
# unwraps exactly the owned chrome (the frontend-failure envelope via
# :func:`normalize_cli_stderr`, quiet-mode ``[N of M]`` progress via
# :func:`strip_make_progress`) and returns genuine GHC bytes through
# the byte-identical identity, so a real diagnostic can never be
# stripped, rewritten, or remapped here. Exit status stays the
# compiler's own (see :func:`run_compiler_and_forward`); adapter
# refusals (:class:`AdapterError`, exit 2) and GHC CLI banners
# (:class:`GhcCliError`, exit 1) keep their own lanes unchanged.
# Note [W270 owned Java usage-banner translation]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The Java drivers historically answered unknown options with seam
# chrome (``jvm-unknown-java25-ghc-java: unknown option: X`` /
# ``unknown profiling option: X (want ...)`` plus the long lowercase
# ``usage:`` dump, and ``ghc-jvm-compiler: unknown option X`` plus the
# Main usage line), exit 2 -- bytes no ``should_fail`` golden can
# match (GHC: ``ghc: unrecognised flag: X`` + ``Usage:`` trailer,
# exit 1). The drivers now emit GHC's banner directly; this seam
# translates the same anchored owned shapes from older/worker jars
# and remaps exit 2 -> 1, so goldens compare byte-identical on every
# route. Only a whole blob starting with the owned banner line AND
# its own usage line translates: bare ``usage:`` chrome, internal
# ``ghc-jvm-compiler:`` errors, near-misses without the usage line,
# American spellings, and malformed ``-O`` tokens (GHC's
# malformed-integer wording, never unrecognised) pass through
# untouched, fail-closed (INV-TEST-001/003).
_JAVA_DRIVER_USAGE_RE = re.compile(
    rb"jvm-unknown-java25-ghc-java: unknown (?:profiling )?option: "
    rb"(\S+)(?: \(want [^\n]*)?\nusage: jvm-unknown-java25-ghc-java ")
_MAIN_USAGE_RE = re.compile(
    rb"ghc-jvm-compiler: unknown option (\S+)\nusage: ghcjvm\.compiler\.Main ")
_MALFORMED_OPT_RE = re.compile(rb"-O(?:[^0-9].*)?\Z")


def _java_usage_banner_flag(data: bytes) -> str | None:
    """Flag of an anchored owned Java usage banner, else None."""
    if not isinstance(data, bytes):
        raise TypeError('expected bytes, got %s' % (type(data).__name__,))
    match = _JAVA_DRIVER_USAGE_RE.match(data) or _MAIN_USAGE_RE.match(data)
    if match is None:
        return None
    flag = match.group(1)
    if not flag.startswith(b'-') or _MALFORMED_OPT_RE.match(flag):
        return None
    try:
        return flag.decode('utf-8')
    except UnicodeDecodeError:
        return None


def _forwarded_exit_code(rc: int, raw_stderr: bytes) -> int:
    """GHC exit 1 when an owned Java usage banner translated, else rc."""
    if rc == 2 and _java_usage_banner_flag(
            normalize_cli_stderr(raw_stderr)) is not None:
        return 1
    return rc


def forward_compiler_stderr(data: bytes, keep_progress: bool = False) -> bytes:
    """Forward one compiler stderr blob GHC-faithfully.

    Unwrap the owned frontend-failure envelope, drop quiet-mode
    ``[N of M] Compiling/Linking/Processing`` progress unless ``keep_progress``
    (explicit ``-v1`` and friends), and return genuine GHC
    diagnostics byte-identical via
    :func:`pixel_pkg_and_banner_compat.passthrough_stderr`
    (INV-TEST-001/003). Identity on every other input: only the
    anchored chrome above is ever removed.
    """
    body = normalize_cli_stderr(data)
    banner_flag = _java_usage_banner_flag(body)
    if banner_flag is not None:
        return (pkg_compat.unknown_flag_banner(banner_flag) + '\n').encode('utf-8')
    if not keep_progress:
        body = strip_make_progress(body)
    if pkg_compat.is_real_ghc_diagnostic(body):
        return pkg_compat.passthrough_stderr(body)
    return body


# Note [W269 make-progress link-step alignment]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Stock ``ghc --make`` counts the link step in the ``[N of M]``
# total whenever the root module is ``Main`` (executable target),
# names the root object's file after its source file, and prints
# ``[M of M] Linking <root>`` on a clean link. The installed CLI's
# compile-only ``--make`` lane prints
# module-count totals, ``Main.o`` for the root, and no link line;
# multimod goldens pin the stock shape literally, so those rows
# failed ``stderr mismatch`` on the totals/object bytes alone
# while every diagnostic already matched. :func:`_align_make_progress`
# rewrites exactly that shape on the kept-progress seam: object names
# on anchored ``Compiling`` lines are rewritten only for the two
# shapes this seam itself generated -- a bare basename object (the
# pre-existing rule: source basename stem, ``Main.o`` for
# ``Main.hs``), and the capture lane's hidden temporary
# ``.../ghc-capture-<random>/obj/<module>.o`` (``MstgCapture`` puts
# ``objectDir`` at ``<mkdtemp ghc-capture->/obj``), which rewrites to
# the source-derived ``<src>.o`` by suffix swap in place, directory
# included (``src-exe/Main.hs`` -> ``src-exe/Main.o``), never leaking
# the scratch path. Every other directory-carrying object -- a
# genuine user ``-outputdir`` path such as ``src-exe/Main.o``, or a
# lookalike under an arbitrary ``obj`` directory -- passes through
# byte-identical: relabelling paths this seam did not generate would
# falsify genuine compiler output. Residual: genuine
# directory-carrying progress from non-capture lanes is left intact
# even where a golden might expect it relabelled, and the capture
# shape is recognised from stream bytes only, so a foreign directory
# literally named ``ghc-capture-<x>`` with an ``obj`` child matches
# the same shape; backslash-separated spellings never match. Boot-
# file ``.o-boot`` spellings stay untouched too. A
# ``+1`` total when a ``Compiling Main`` line is present and no
# ``Linking`` line was emitted, and -- on exit 0 only -- the
# ``Linking`` line itself (after the diagnostics, where stock
# interleaves it in the merged stream). The synthesised ``Linking``
# line adds at most the line terminator it needs: a diagnostic's own
# trailing blank line is its whitespace and already separates the
# link step in stock (``ffi012``/``T23829_tardy`` goldens end
# ``...\\n\\n[N of N] Linking ...``), so no extra progress newline is
# generated there. Non-``Main`` roots, the
# ``-c``/``-fno-code`` compile-only lanes, quiet/verbose-without-
# ``--make`` shapes, and every non-progress byte stay identical.
_PROGRESS_LINE_RE = re.compile(
    rb"(?m)^\[(\d+) of (\d+)\] (Compiling|Linking|Processing)\b([^\r\n]*)")
_MAIN_PROGRESS_RE = re.compile(
    rb"(?m)^\[\d+ of (\d+)\] Compiling Main\b[^\r\n]*"
    rb"\(\s*([^,()\s]+),\s*([^()\s]+)\s*\)")
_PROGRESS_PAIR_RE = re.compile(rb"\(\s*([^,()\s]+),\s*([^()\s]+)\s*\)")
_CAPTURE_OBJ_RE = re.compile(rb"(?:^|/)ghc-capture-[^/]+/obj/[^/]+\.o$")
_MAIN_HIDDEN_PROGRESS_RE = re.compile(
    rb"(?m)^\[(\d+) of (\d+)\] Compiling Main[ \t]*(?:\r?\n|$)")


# Note [named-unit explicit-output hidden progress]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# A named-unit link under ``-fhide-source-paths`` (the MHU
# ``multipleHomeUnits_single3``/``single4`` shapes: ``c/C.hs -o
# ./c/C -this-unit-id c``) emits the bare ``[1 of 1] Compiling
# Main`` line, so the parenthesised rule above never fires and the
# explicit output is lost where upstream pins ``[1 of 2]`` then
# ``[2 of 2] Linking ./c/C``. The bridge below is narrower than the
# W269 lane: it fires only for that exact bare ``Main`` line (never
# ``Main.Sub``) on a ``-fhide-source-paths`` ``--make`` argv carrying
# one ``-this-unit-id``, exactly one explicit ``-o`` (pair or joined
# spelling), and no ``-c``/``-fno-code``/``-no-link``/
# ``-working-dir``/``--testsuite-auto-link``, and only after a
# successful run whose exact output value is really published as a
# regular file under the current directory -- the ``Linking`` line
# is never emitted before publication, on failure, or for the
# implicit auto-link lane, and it names the explicit ``-o`` value
# byte-for-byte rather than an object stem. Residual: a stale
# pre-existing file at that path is indistinguishable at this seam
# from this run's publication.
def _named_unit_explicit_output(argv):
    """The sole explicit ``-o`` value of a named-unit argv, else None.

    Pair operands and ``+RTS`` payloads are skipped exactly as
    :func:`_production_flag_positions` skips them, so an operand
    spelled like ``-o`` can neither supply nor duplicate the output.
    The refused ``-o=`` spelling excludes the lane outright.
    """
    outputs, named, index = [], False, 0
    tokens = list(argv)
    while index < len(tokens):
        tok = tokens[index]
        if tok == "+RTS":
            index += 1
            while index < len(tokens) and tokens[index] != "-RTS":
                index += 1
            index += 1
            continue
        if tok in _UNIT_PAIR_FLAGS or tok == "--entry":
            if tok == "-this-unit-id" and index + 1 < len(tokens):
                named = True
            if tok == "-o":
                if index + 1 >= len(tokens):
                    return None
                outputs.append(tokens[index + 1])
                index += 2
                continue
            index += 2
            continue
        if tok.startswith("-this-unit-id="):
            named = named or bool(tok[len("-this-unit-id="):])
        elif tok.startswith("-o="):
            return None
        elif _is_joined_output_token(tok):
            outputs.append(tok[2:])
        index += 1
    if not named or len(outputs) != 1:
        return None
    output = outputs[0]
    if not isinstance(output, str) or not output \
            or any(c in output for c in "\0\r\n"):
        return None
    return output


def _align_make_progress(out: bytes, err: bytes, argv: list[str],
                         succeeded: bool) -> tuple[bytes, bytes]:
    """Align kept ``--make`` progress to stock link-step shape.

    Identity unless ``argv`` is a link-forming ``--make`` lane
    (no ``-c``, no ``-fno-code``) and the kept progress carries a
    ``Compiling Main`` line without a ``Linking`` line. See the
    Note above; diagnostics in either blob pass byte-identical.
    The production auto-link lane (``--testsuite-auto-link``) is
    always identity: GHC itself emits the link step only after a
    successful publish, so no total is bumped and no ``Linking``
    line is fabricated here -- on failure least of all.  The bare
    ``Compiling Main`` hidden-paths named-unit shape bridges only
    under Note [named-unit explicit-output hidden progress].
    """
    if '--make' not in argv or '-c' in argv or '-fno-code' in argv \
            or '--testsuite-auto-link' in argv:
        return out, err
    blob = out + err
    main = _MAIN_PROGRESS_RE.search(blob)
    # See Note [named-unit explicit-output hidden progress]: the
    # bare-Main bridge joins the W269 lane only on a successful,
    # really-published explicit output; every other shape keeps the
    # parenthesised rule (or identity) exactly as before.
    hidden = None
    hidden_output = None
    if main is None and succeeded:
        positions = _production_flag_positions(argv)
        if "-fhide-source-paths" in positions \
                and "-c" not in positions and "-fno-code" not in positions \
                and not any(t == "-no-link" or t.startswith("-no-link=")
                            for t in positions) \
                and not any(t == "-working-dir"
                            or t.startswith("-working-dir=")
                            for t in positions):
            candidate = _named_unit_explicit_output(argv)
            if candidate is not None:
                try:
                    published = Path(candidate).is_file()
                except (OSError, ValueError):
                    published = False
                if published:
                    hidden_output = candidate
                    hidden = _MAIN_HIDDEN_PROGRESS_RE.search(blob)
    bump = (main is not None or hidden is not None) \
        and b"] Linking" not in blob

    def _stem(match):
        src, obj = match.group(1), match.group(2)
        if not src.endswith(b".hs") or not obj.endswith(b".o"):
            return match.group(0)
        if b"/" not in obj and b"\\" not in obj:
            repl = src.rsplit(b"/", 1)[-1][:-3] + b".o"
        elif b"\\" not in obj and _CAPTURE_OBJ_RE.search(obj):
            repl = src[:-3] + b".o"
        else:
            return match.group(0)
        whole = match.group(0)
        lead = b" " if whole.startswith(b"( ") else b""
        trail = b" " if whole.endswith(b" )") else b""
        return b"(" + lead + src + b", " + repl + trail + b")"

    def _fix(match):
        line = _PROGRESS_PAIR_RE.sub(_stem, match.group(0))
        if not bump:
            return line
        return (b"[" + match.group(1) + b" of "
                + str(int(match.group(2)) + 1).encode() + b"] "
                + line[line.index(b"] ") + 2:])

    out = _PROGRESS_LINE_RE.sub(_fix, out)
    err = _PROGRESS_LINE_RE.sub(_fix, err)
    if succeeded and bump:
        if main is not None:
            total = int(main.group(1)) + 1
            root = main.group(2).rsplit(b"/", 1)[-1][:-3]
        else:
            # Hidden named-unit lane: the link target is the exact
            # explicit ``-o`` value, never an object-derived stem.
            total = int(hidden.group(2)) + 1
            root = hidden_output.encode("utf-8", "surrogateescape")
        linking = (b"[%d of %d] Linking " % (total, total)) + root + b"\n"
        # Generated progress adds only a missing line terminator: the
        # diagnostic's own trailing blank (when present) is preserved
        # whitespace and already separates the link step, exactly as
        # in the stock ``ffi012``/``T23829_tardy`` goldens.
        def _append(blob: bytes) -> bytes:
            if not blob or blob.endswith(b"\n"):
                return blob + linking
            return blob + b"\n" + linking

        if _diag_first(err):
            # See Note [W277 depanal diagnostic-first merged order]:
            # the diagnostic precedes progress in the merged stream,
            # so the link step stays after progress on stdout.
            out = _append(out)
        elif err:
            err = _append(err)
        else:
            out = _append(out)
    return out, err


# Note [W277 depanal diagnostic-first merged order]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Stock ``ghc --make`` merges progress (stdout) and diagnostics
# (stderr) into ``comp.stderr`` in emission order. Diagnostics
# from the depanal phase (``Make.hs depanalE``:
# ``warnUnusedPackages``/``warnMissingHomeModules``/
# ``warnUnknownModules``, all ``<no location info>:`` shaped) are
# logged *before* the first ``[N of M] Compiling`` line, so
# ``UnusedPackages``/``MissingMod`` goldens open with the warning
# block. Compilation-phase diagnostics (``File.hs:L:C:`` errors
# and warnings) follow their module's progress line (the logger
# flushes stdout first; ``BadFamInstDecl``/``SplicesUsed``
# goldens). The seam captures the streams separately and used to
# write stdout first unconditionally, inverting the depanal
# shape. :func:`_diag_first` recognises exactly the anchored
# ``<no location info>:`` head (after any leading blank lines the
# frontend envelope leaves) carrying one of the four depanal
# diagnostic codes (``Codes.hs``: DriverMissingHomeModules 32850,
# DriverUnknownHiddenModules 38189, DriverUnknownReexportedModules
# 68286, DriverUnusedPackages 42258); the forwarding paths then
# write stderr first and :func:`_align_make_progress` keeps the
# synthesised ``Linking`` line after progress on stdout. Every
# other shape keeps the progress-first order byte-identical, and
# separately-captured streams are unaffected (write order only).
# W285: the Safe Haskell package-trust error (GHC-08674,
# ``checkPkgTrust`` during compilation) is also ``<no location
# info>:`` shaped but logged *after* progress (``Check08`` golden),
# so the bare prefix alone inverted it ahead of progress.
_NO_LOCATION_PREFIX = b"<no location info>:"
_DEPANAL_HEAD_RE = re.compile(
    rb"(?m)^<no location info>:[^\r\n]*\[GHC-(?:32850|38189|68286|42258)\]")


def _diag_first(err: bytes) -> bool:
    """True when ``err`` opens with a depanal ``<no location info>:`` head."""
    head = err.lstrip(b"\r\n")
    return head.startswith(_NO_LOCATION_PREFIX) and \
        _DEPANAL_HEAD_RE.match(head) is not None


# Note [Auto-link joined-stream ordered forwarding]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``testlib`` merges the compiler's streams for the
# tests whose goldens pin one ordered stream (``stderr=STDOUT``),
# so GHC's stdout progress and stderr diagnostics must reach the
# compare in emission order. Capturing separate pipes and
# concatenating them inverts alternating writes on the production
# ``--testsuite-auto-link`` cold route (DefaultImport07/08,
# SafeLang12, overloadedrecfldsfail06 shapes). When this process's
# stdout and stderr already name the same pipe or regular file
# (:func:`_stdout_stderr_joined`), that lane instead lets the real
# compiler write to a single pipe (``stderr=subprocess.STDOUT``)
# and forwards the merged bytes verbatim -- no stripping,
# alignment, or fabricated progress line, and exit/signal
# semantics unchanged. Distinct destinations, unusable stream
# objects, character devices such as /dev/null, and every
# non-auto-link argv keep the legacy separate-pipe route below
# byte for byte. The exact production Backpack shape
# (:func:`_is_production_backpack_typecheck`) rides the same
# merged forwarding: its goldens likewise pin stdout progress
# and stderr diagnostics in one emission-ordered stream, and
# ``main``'s production route reaches this function directly
# (the resident worker is never consulted there), so no warm
# route can serve that shape with reordered streams. Misplaced
# or non-production ``--backpack`` spellings never match the
# predicate and keep the legacy route byte for byte.
def _stdout_stderr_joined() -> bool:
    """True when stdout/stderr are the same pipe or regular file.

    Actual descriptors only: both streams must expose a usable
    ``fileno()``, both ``os.fstat`` results must be pipes or
    regular files (character devices, sockets and terminals are
    never "joined" here), and :func:`os.path.samestat` must prove
    one shared destination. Any missing/raising ``fileno`` or
    failed ``fstat`` fails closed to the separate-stream route.
    """
    try:
        out_fd = sys.stdout.fileno()
        err_fd = sys.stderr.fileno()
    except (AttributeError, OSError, TypeError, ValueError):
        return False
    if not isinstance(out_fd, int) or not isinstance(err_fd, int) \
            or out_fd < 0 or err_fd < 0:
        return False
    try:
        out_stat = os.fstat(out_fd)
        err_stat = os.fstat(err_fd)
    except OSError:
        return False
    if not (stat.S_ISFIFO(out_stat.st_mode) or stat.S_ISREG(out_stat.st_mode)):
        return False
    if not (stat.S_ISFIFO(err_stat.st_mode) or stat.S_ISREG(err_stat.st_mode)):
        return False
    return os.path.samestat(out_stat, err_stat)


# Note [Production quiet -c dump joined-stream order]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# A frontend dump (``-ddump-tc`` and siblings) rides stdout while a
# warning rides stderr, emitted first; goldens pin that merged
# emission order. The separate-pipe route below writes stdout
# first unconditionally (outside the depanal ``<no location info>:``
# exception), inverting warning-then-dump. No diagnostic-shape
# heuristic may reorder them: when the caller's own stdout/stderr
# are already joined, the exact cold unified production shape --
# sandbox prefix + ``--make --target=jvm --rts-abi=production
# --boot-jar <boot> ... -c ...`` with a supported stream dump flag
# and quiet verbosity (``_keep_make_progress`` false, so ``-v>0``
# stays legacy) -- instead rides the merged branch below on one
# pipe, preserving emission order exactly, with only the quiet
# ``[N of M]`` progress lines stripped (the same strip the
# separate route applies to that shape). Head/direct shapes, the
# legacy CLI wrapper route (never the cold sandbox prefix), and
# dump-free shapes keep the legacy route byte for byte; exit and
# signal semantics are the merged branch's own, unchanged.
_PRODUCTION_STREAM_DUMP_FLAGS = frozenset(
    _ORACLE_DUMP_FLAGS + _UNBOUNDED_DUMP_FLAGS
    + _FLAGS8_DUMP_FLAGS + _JSON_DUMP_FLAGS)

# Pure rendering switches beside a dump (``-dsuppress-uniques``,
# ``-fprint-typechecker-elaboration``, ...): no codegen, no package
# surface. The bare branch below strips them with the dumps before
# delegating to the pixel bare-tail predicate, which rejects every
# other ``-d``/``-f`` spelling itself.
_PRODUCTION_DISPLAY_FLAGS = frozenset(
    _OUTPUT_NORMALIZATION_FLAGS + _PRINT_TOGGLES)


def _is_production_quiet_c_dump(argv: list[str]) -> bool:
    """True only for the cold production quiet ``-c`` dump shape.

    Anchored on the cold sandbox prefix (``<sb> -f <profile>
    <compiler>``) followed by the exact translated production
    prefix ``--make --target=jvm --rts-abi=production --boot-jar
    <boot>``, or the bare one-shot prefix without the synthesized
    ``--make`` (``--target=jvm --rts-abi=production --boot-jar
    <boot>``) that ``185384c86`` yields for a plain single
    ``.hs``/``.lhs`` ``-c`` root, exactly one ``-c``, no
    ``-fno-code``/``--backpack``/``--testsuite-auto-link`` (those
    lanes keep their own merged semantics), quiet verbosity, and
    at least one supported stream dump flag in the tail. The bare
    branch strips supported stream dumps and known display-only
    switches (``-dsuppress-uniques``,
    ``-fprint-typechecker-elaboration``, ...), then delegates the
    remainder to :func:`_bare_c_oneshot_tail` -- the canonical
    predicate owns the single claimed ``.hs``/``.lhs`` root (so an
    ``-i`` operand is never a root and junk positionals refuse) and
    refuses identity/output flags, stray ``--make`` and
    file-redirect dump controls, so no second handwritten flag
    list is kept here. A dump/display token in a claimed operand
    slot is rejected by the same delegation: the probe pass
    neutralises each such token to the plain spelling ``-Wall``
    instead of deleting it, so the predicate's own claim/numeric
    checks still see (and refuse) it in operand position, while a
    free-standing occurrence validates as plain. The ``--make``
    branch keeps its old minimum argv length 12.
    """
    if not all(isinstance(arg, str) for arg in argv):
        return False
    if len(argv) < 11:
        return False
    if not argv[0] or argv[0].startswith('-') or argv[1] != '-f' \
            or not argv[2] or argv[2].startswith('-') \
            or not argv[3] or argv[3].startswith('-'):
        return False
    if argv.count('-c') != 1 or '-fno-code' in argv \
            or '--backpack' in argv or '--testsuite-auto-link' in argv:
        return False
    if _keep_make_progress(argv):
        return False
    if argv[4:8] == ['--make', '--target=jvm', '--rts-abi=production',
                     '--boot-jar']:
        if len(argv) < 12:
            return False
        boot = argv[8]
        if not boot or boot.startswith('-') \
                or any(c in boot for c in '\0\r\n\t'):
            return False
        return any(tok in _PRODUCTION_STREAM_DUMP_FLAGS
                   for tok in argv[9:])
    if argv[4:7] == ['--target=jvm', '--rts-abi=production',
                     '--boot-jar']:
        boot = argv[7]
        if not boot or boot.startswith('-') \
                or any(c in boot for c in '\0\r\n\t'):
            return False
        stripped: list[str] = []
        probe: list[str] = []
        has_dump = False
        for tok in argv[8:]:
            if tok in _PRODUCTION_STREAM_DUMP_FLAGS:
                has_dump = True
                probe.append('-Wall')
            elif tok in _PRODUCTION_DISPLAY_FLAGS:
                probe.append('-Wall')
            else:
                stripped.append(tok)
                probe.append(tok)
        if not has_dump:
            return False
        prefix = list(argv[4:8])
        return _bare_c_oneshot_tail(prefix + stripped) \
            and _bare_c_oneshot_tail(prefix + probe)
    return False


# Note [Unified Pixel warm-daemon seam]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The runner's managed warm pool (``scripts/pixel_daemon.py``, shared
# contract ``managed_pixel_pool`` / ``run_pixel_request``) serves the
# exact translated sandboxed production shape -- ``[SANDBOX, '-f',
# <profile>, <exe>, '--make', '--target=jvm', '--rts-abi=production',
# '--boot-jar', <jar>, ...]``, plus the bare ``-c`` one-shot shape
# without the synthesized ``--make`` (see ``_bare_c_oneshot_tail``;
# forwarded verbatim, never converted) -- from a private broker listener
# instead of a cold ``exe:ghc`` subprocess per test. This adapter is
# only the injection seam: :func:`_pixel_request_env` re-attaches the
# endpoint/timing keys from the adapter's own environ onto the
# sanitized compiler environment (cache fields included) for the two
# production dispatch sites in :func:`main` -- :func:`compiler_environment`
# strips every ``GHC_JVM_PIXEL_*`` key, so cold, legacy-daemon and
# resident-worker routes and the cold fallback below stay neutral and
# no stale endpoint leaks or recursively re-arms. ``run_pixel_request``
# returns ``None`` only when disabled/ineligible (never submitted:
# the cold subprocess below then runs unchanged on a pixel-stripped
# env); a returned ``CompletedProcess[bytes]`` is authoritative and is
# forwarded through the identical merged/split handling, exit-code
# and signal semantics as a cold result -- a submitted request is
# NEVER replayed cold. The broker re-binds argv/env/epoch itself;
# this seam adds no timing output to the measured streams (the
# private ``GHC_JVM_PIXEL_TIMING`` log is the sink) and fails closed:
# a malformed result raises ``AdapterError`` and a broker ``OSError``
# propagates to :func:`main`'s clean refusal, never a traceback or a
# second compile.
def _pixel_request_env(clean: dict[str, str],
                       environ: Mapping[str, str]) -> dict[str, str]:
    """Sanitized env plus the live pixel keys from ``environ``.

    Starts from ``clean`` minus every ``GHC_JVM_PIXEL_*`` key (stale
    values never survive), then re-attaches only the daemon opt-in,
    the runner-pinned endpoint and an absolute timing-log path.
    Returns a fresh dict; neither input is mutated.
    """
    result = {key: value for key, value in clean.items()
              if not key.upper().startswith(PIXEL_ENV_PREFIX)}
    for key in (PIXEL_DAEMON_ENV, PIXEL_ENDPOINT_ENV,
                'GHC_JVM_PIXEL_CLIENT_EPOCH'):
        raw = environ.get(key, '')
        if isinstance(raw, str) and raw:
            result[key] = raw
    timing = environ.get(PIXEL_TIMING_ENV, '')
    if isinstance(timing, str) and timing and Path(timing).is_absolute():
        result[PIXEL_TIMING_ENV] = timing
    return result


def _without_pixel_env(env: Mapping[str, str]) -> dict[str, str]:
    """Copy of ``env`` with every ``GHC_JVM_PIXEL_*`` key removed."""
    return {key: value for key, value in env.items()
            if not key.upper().startswith(PIXEL_ENV_PREFIX)}


def _bare_c_oneshot_tail(tail: list[str]) -> bool:
    """Use the same admission check before connecting and at the broker."""
    eligible = getattr(_load_pixel_daemon(), '_bare_c_oneshot_tail', None)
    return bool(callable(eligible) and eligible(tail))


def _is_pixel_production_argv(argv: list[str]) -> bool:
    """True only for the translated sandboxed production shape.

    Structural mirror of the dispatch in :func:`main` (sandbox prefix
    ``[SANDBOX, '-f', <profile>, <exe>]`` then the exact production
    prefix ``--make --target=jvm --rts-abi=production --boot-jar
    <jar>``, or the bare ``-c`` one-shot prefix without ``--make``
    -- see :func:`_bare_c_oneshot_tail`); the broker revalidates the
    bound executable, profile, boot jar and toolchain against its
    epoch before serving.
    """
    if not all(isinstance(arg, str) for arg in argv):
        return False
    if len(argv) < 9:
        return False
    if not argv[0] or argv[0].startswith('-') or argv[1] != '-f' \
            or not argv[2] or argv[2].startswith('-') \
            or not argv[3] or argv[3].startswith('-'):
        return False
    if argv[4:8] == ['--make', '--target=jvm', '--rts-abi=production',
                     '--boot-jar']:
        boot = argv[8]
        return bool(boot) and not boot.startswith('-') \
            and not any(c in boot for c in '\0\r\n\t')
    if len(argv) >= 10 \
            and argv[4:7] == ['--target=jvm', '--rts-abi=production',
                              '--boot-jar']:
        boot = argv[7]
        return bool(boot) and not boot.startswith('-') \
            and not any(c in boot for c in '\0\r\n\t') \
            and _bare_c_oneshot_tail(list(argv[4:]))
    return False


def _load_pixel_daemon():
    """The sibling ``pixel_daemon`` module, or None when unavailable.

    Plain import first (the runner/coordinator puts ``scripts/`` on
    the path and tests inject fakes through ``sys.modules``); the
    by-path fallback mirrors the top-level sibling loads for
    file-loaded adapters. An unavailable broker disables the seam
    (cold route), never an import traceback on a compile.
    """
    try:
        import pixel_daemon
        return pixel_daemon
    except ImportError:
        pass
    try:
        import importlib.util as _ilu
        _spec = _ilu.spec_from_file_location(
            'pixel_daemon', Path(__file__).resolve().parent
            / 'pixel_daemon.py')
        if _spec is None or _spec.loader is None:
            return None
        module = _ilu.module_from_spec(_spec)
        _spec.loader.exec_module(module)
        return module
    except Exception:
        return None


def _try_pixel_request(argv: list[str], env: dict[str, str],
                       merged: bool) -> subprocess.CompletedProcess | None:
    """One warm-pool request, or None when disabled/ineligible.

    ``None`` means the broker never submitted the request (disabled,
    ineligible argv/env, or no broker module), so the caller runs the
    cold subprocess exactly as before. A returned result is
    authoritative; broker ``OSError`` propagates (fail closed -- a
    submitted request is never replayed) and a malformed result
    raises ``AdapterError``.
    """
    if env.get(PIXEL_DAEMON_ENV) != '1':
        return None
    endpoint = env.get(PIXEL_ENDPOINT_ENV, '')
    if not isinstance(endpoint, str) or not endpoint:
        return None
    if not _is_pixel_production_argv(argv):
        return None
    module = _load_pixel_daemon()
    request = getattr(module, 'run_pixel_request', None) \
        if module is not None else None
    if not callable(request):
        return None
    result = request(list(argv), dict(env), bool(merged))
    if result is None:
        return None
    if not isinstance(result, subprocess.CompletedProcess) \
            or isinstance(result.returncode, bool) \
            or not isinstance(result.returncode, int) \
            or not isinstance(result.stdout, (bytes, bytearray)) \
            or not isinstance(result.stderr, (bytes, bytearray)):
        raise AdapterError('warm-daemon result is malformed')
    return subprocess.CompletedProcess(
        result.args, result.returncode,
        bytes(result.stdout), bytes(result.stderr))


def run_compiler_and_forward(argv: list[str], env: dict[str, str],
                             backpack_elaborate_stem=None) -> int:
    """Run the bound compiler, forward its output, preserve its exit.

    ``argv[0]`` is the bound executable (sandbox or leased route from
    :func:`compiler_exec`). Stdin is inherited; stdout is forwarded
    through :func:`strip_make_progress` and stderr through
    :func:`normalize_cli_stderr` plus :func:`strip_make_progress` so
    the fixed CLI wrapper and the quiet-mode ``[N of M]
    Compiling/Linking/Processing`` progress lines are stripped before the
    upstream driver compares against golden ``.stderr`` files (see
    Note [Adapter compile-mode make-progress stderr silence]).
    Progress is kept exactly where stock ``ghc`` emits it (``-v>0``,
    ``--make`` without ``-v0``, or the exact production
    ``--backpack`` typecheck shape without ``-v0``; see Notes
    [W265 multimod --make progress is golden-pinned] and
    [Back214 production Backpack progress is golden-pinned]) for the
    verbose/multimod/backpack goldens. The compiler's exit code is
    preserved exactly; a signal death re-raises the same signal on
    this process so the caller (driver/timeout) observes it exactly
    as with ``execve``.
    """
    # See Note [Auto-link joined-stream ordered forwarding]: the
    # production auto-link cold lane (``--testsuite-auto-link``
    # reaches this function only via the translated production
    # argv) and the exact production Backpack shape forward one
    # merged pipe verbatim when this process's own stdout/stderr
    # are already joined, preserving the compiler's emission
    # order. See Note [Production quiet -c dump joined-stream
    # order]: the exact cold production quiet ``-c`` dump shape
    # joins them, with only quiet progress stripped from the
    # merged bytes. Every other route is unchanged.
    quiet_c_dump = _is_production_quiet_c_dump(argv)
    if ('--testsuite-auto-link' in argv
            or _is_production_backpack_typecheck(argv)
            or quiet_c_dump) \
            and _stdout_stderr_joined():
        # See Note [Unified Pixel warm-daemon seam]: one warm-pool
        # request first; None (never submitted) keeps the cold merged
        # subprocess on a pixel-stripped env, a result is forwarded
        # exactly as the cold merged bytes below.
        merged = _try_pixel_request(argv, env, True)
        if merged is None:
            merged = subprocess.run(argv, stdin=sys.stdin,
                                    stdout=subprocess.PIPE,
                                    stderr=subprocess.STDOUT,
                                    env=_without_pixel_env(env),
                                    check=False)
        merged_out = merged.stdout
        if quiet_c_dump and merged_out:
            merged_out = strip_make_progress(merged_out)
        if merged_out:
            sys.stdout.buffer.write(merged_out)
            sys.stdout.buffer.flush()
        if merged.returncode < 0:
            signum = -merged.returncode
            if signum not in (getattr(signal, "SIGKILL", -1),
                              getattr(signal, "SIGSTOP", -1)):
                signal.signal(signum, signal.SIG_DFL)
                os.kill(os.getpid(), signum)
            return 128 + signum
        return merged.returncode
    # See Note [Unified Pixel warm-daemon seam]: the split-stream twin
    # of the merged attempt above; None keeps the cold subprocess on a
    # pixel-stripped env, a result flows through the identical
    # strip/forward/exit handling below with no replay.
    proc = _try_pixel_request(argv, env, False)
    if proc is None:
        proc = subprocess.run(argv, stdin=sys.stdin, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE,
                              env=_without_pixel_env(env), check=False)
    keep = _keep_make_progress(argv)
    out = proc.stdout if keep else strip_make_progress(proc.stdout)
    err = forward_compiler_stderr(proc.stderr, keep_progress=keep)
    if keep:
        out, err = _align_make_progress(out, err, argv,
                                        proc.returncode == 0)
    # See Note [W277 depanal diagnostic-first merged order]: a
    # depanal ``<no location info>:`` diagnostic precedes kept
    # progress in the merged stream; every other shape keeps
    # stdout first. Separately-captured streams see no change.
    if keep and out and _diag_first(err):
        sys.stderr.buffer.write(err)
        sys.stderr.buffer.flush()
        sys.stdout.buffer.write(out)
        sys.stdout.buffer.flush()
    else:
        sys.stdout.buffer.write(out)
        sys.stdout.buffer.flush()
        sys.stderr.buffer.write(err)
        sys.stderr.buffer.flush()
    if proc.returncode == 2:
        return _forwarded_exit_code(proc.returncode, proc.stderr)
    if proc.returncode < 0:
        signum = -proc.returncode
        # SIGKILL/SIGSTOP cannot be caught or reset via signal.signal (EINVAL).
        if signum not in (getattr(signal, "SIGKILL", -1),
                          getattr(signal, "SIGSTOP", -1)):
            signal.signal(signum, signal.SIG_DFL)
            os.kill(os.getpid(), signum)
        return 128 + signum
    return proc.returncode


# Pixel-flow opt-in for the installed compiler's embedded ghcd client
# (exported by scripts/pixel_remote_bootstrap.sh as 1/true/yes/on,
# trimmed, case-insensitive, mirroring ghc_daemon_lifecycle). The
# in-repo lifecycle contract only knows GHC_USE_DAEMON /
# GHC_JVM_USE_DAEMON; the adapter honors this key as the same opt-in
# so socket validation, the bounded readiness probe, and the cold
# fallback apply to the pixel flow too.
GHCD_USE_VARS = ("GHC_JVM_USE_GHCD",)

#: Daemon-client env keys the cold fallback strips beyond
#: ghc_daemon_lifecycle.DAEMON_ENV_VARS. Leaving the pixel opt-in set
#: would re-dial the broken socket inside the "cold" compile and wedge
#: it again, so the fallback removes it too (a fresh copy; the input
#: env is never mutated).
GHCD_EXTRA_STRIP_VARS = GHCD_USE_VARS

#: Opt-in diagnostic sink for the resident-daemon cold fallback.
#: Upstream ``runtests.py`` captures this process's stderr byte-for-byte
#: as the GHC compilation stderr and compares it against ``.stderr``
#: goldens, so the fallback MUST stay silent on stderr by default.
#: When ``GHC_TESTSUITE_ADAPTER_DIAG_LOG`` names a file, each fallback
#: appends one line there (best effort; a bad path never fails the
#: compile). ``GHC_TESTSUITE_ADAPTER_VERBOSE`` (1/true/yes/on) re-emits
#: the line on stderr for interactive debugging only. Both keys pass
#: through :func:`compiler_environment` untouched.
ADAPTER_DIAG_LOG_VARS = ("GHC_TESTSUITE_ADAPTER_DIAG_LOG",)
ADAPTER_VERBOSE_VARS = ("GHC_TESTSUITE_ADAPTER_VERBOSE",)

#: Per-process count of quiet cold fallbacks (see
#: :func:`_emit_daemon_fallback_diag`). The adapter is one shot per
#: compile, so this is almost always 0/1; the durable cross-compile
#: counter is the line count of the diag log file itself.
_DAEMON_FALLBACK_COUNT = 0


def _adapter_verbose(clean: dict[str, str]) -> bool:
    """True when the env opts into adapter stderr diagnostics."""
    for key in ADAPTER_VERBOSE_VARS:
        raw = clean.get(key, "")
        if isinstance(raw, str) and raw.strip().lower() in ("1", "true", "yes", "on"):
            return True
    return False


def _emit_daemon_fallback_diag(clean: dict[str, str], message: str) -> int:
    """Record a quiet daemon-to-cold fallback off the compiler streams.

    Never writes to stdout, and writes to stderr only under the
    ``GHC_TESTSUITE_ADAPTER_VERBOSE`` opt-in. Otherwise the message is
    appended to ``GHC_TESTSUITE_ADAPTER_DIAG_LOG`` when set (best
    effort: filesystem errors are swallowed so logging can never fail
    a compile). Returns the per-process fallback count. Genuine
    compiler diagnostics and real adapter failures still use stderr;
    only this non-fatal fallback stays quiet.
    """
    global _DAEMON_FALLBACK_COUNT
    _DAEMON_FALLBACK_COUNT += 1
    line = '%s (fallback #%d)\n' % (message, _DAEMON_FALLBACK_COUNT)
    for key in ADAPTER_DIAG_LOG_VARS:
        raw = clean.get(key, "")
        if isinstance(raw, str) and raw.strip():
            try:
                with open(raw.strip(), "a", encoding="utf-8") as handle:
                    handle.write(line)
            except (OSError, UnicodeError):
                pass
            break
    if _adapter_verbose(clean):
        sys.stderr.write(line)
        sys.stderr.flush()
    return _DAEMON_FALLBACK_COUNT


def _ghcd_client_requested(clean: dict[str, str]) -> bool:
    """True when the pixel flow opts into the embedded daemon client.

    Truthy values mirror ghc_daemon_lifecycle (1/true/yes/on, trimmed,
    case-insensitive); anything else (including unset) is cold.
    """
    for key in GHCD_USE_VARS:
        raw = clean.get(key, "")
        if isinstance(raw, str) and raw.strip().lower() in ("1", "true", "yes", "on"):
            return True
    return False


# Note [Adapter resident daemon routing]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The installed native compiler routes compiles through its
# persistent resident daemon by itself when the operator opts in
# (``GHC_USE_DAEMON``/``GHC_JVM_USE_DAEMON``, or the pixel flow's
# ``GHC_JVM_USE_GHCD``; socket ``GHC_DAEMON_SOCKET`` /
# ``GHC_JVM_DAEMON_SOCKET``; the binary auto-spawns the daemon under
# a spawn lock when the socket is cold). No compile argv changes at
# this seam: flags, oracle behavior, and goldens stay byte-identical
# (INV-TEST-001/003), and the compiler env already carries these keys
# through :func:`compiler_environment` untouched.
# :func:`maybe_route_via_daemon` only (1) fail-closed validates an
# explicitly pinned socket (relative paths and overlong paths refuse
# with exit 2 before any compile -- an overlong macOS sun_path would
# otherwise surface mid-run as bare ``[Errno 22] Invalid argument``
# or wedge the embedded client in its connect-retry wait until the
# driver kills the test, i.e. job-1584/job-1585), and (2) probes
# daemon readiness over the exact exec route on a bound (30 s); a
# dead or unreachable daemon falls back to the deterministic cold
# compile QUIETLY (no stdout/stderr bytes -- upstream compares the
# adapter stderr byte-for-byte against goldens, i.e. job-1669/job-1670;
# opt-in diag log / verbose gate only), stripping every daemon key
# including the pixel opt-in, never a hang and never altered artifacts.
# Epoch binding on socket reuse is the daemon's own gate
# (ghcd.serve refuses/takes over on fingerprint mismatch, INV-COMP-008);
# the adapter only probes liveness. Native-cross routes (stock GHC, no
# daemon client) never probe.
def maybe_route_via_daemon(clean: dict[str, str], prefix: list[str],
                           target: InstalledTarget | NativeTarget,
                           argv: list[str] | None = None) -> dict[str, str]:
    """Validate daemon env and fall back to cold compile when unavailable.

    Returns the env to exec the compiler with: ``clean`` unchanged
    when the daemon is disabled, unrequested, or answers the bounded
    readiness probe; a daemon-stripped copy (see
    ``ghc_daemon_lifecycle.strip_daemon_env``) recorded via the opt-in
    diag log / verbose gate (never on the compiler stream by default)
    when the daemon is enabled but unreachable, or when ``argv``
    carries a closure-backed ``-package`` unit (w274: such compiles
    never take the daemon either -- see the strip below). Invalid
    pinned sockets raise :class:`AdapterError` before any strip. Only
    jar routes probe; native routes pass through untouched. ``argv``
    is optional for legacy callers: None keeps the pre-w274 routing.
    """
    if not isinstance(target, InstalledTarget):
        return clean
    try:
        import ghc_daemon_lifecycle as _daemon
    except ImportError as error:
        if any(clean.get(key, "").strip()
               for key in ("GHC_USE_DAEMON", "GHC_JVM_USE_DAEMON", *GHCD_USE_VARS)):
            raise AdapterError(
                'resident daemon requested but ghc_daemon_lifecycle is '
                'unavailable: %s' % (error,)) from error
        return clean
    enabled = _daemon.daemon_enabled(clean)
    ghcd = _ghcd_client_requested(clean)
    if not enabled and not ghcd:
        return clean
    if enabled:
        problem = _daemon.validate_daemon_env(clean)
        if problem is not None:
            raise AdapterError('resident daemon misconfigured: %s' % (problem,))
    else:
        # Pixel-flow opt-in without the lifecycle keys: still fail
        # closed on an explicitly pinned socket before any compile.
        pinned = _daemon.explicit_socket(clean)
        if pinned is not None:
            problem = _daemon.validate_socket_path(pinned)
            if problem is not None:
                raise AdapterError('resident daemon misconfigured: %s' % (problem,))
    # Note [W274 closure-backed packages never take the daemon]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # Job-1792: GMapAssoc/GMapTop/tcrun021 still refused ``... from
    # unit containers-0.8, which is not in the program`` after w273
    # taught DriverPipeline to consume the extra closure. The w271
    # cold fallback only bypassed the resident worker; this helper ran
    # first and, on a healthy probe, left the daemon keys in ``clean``,
    # so the "cold" exec self-routed to ghcd. A long-lived daemon JVM
    # resolves the closure from its SPAWN env/properties -- per-request
    # closure env exists only for the resident worker (w272) -- so a
    # daemon spawned without (or with stale) ``GHC_JVM_EXTRA_CLOSURE_*``
    # bindings compiles with no closure documents and Admission refuses
    # exactly as quoted (the bootlib snapshot carries no containers).
    # Closure-backed compiles therefore strip the daemon keys here too
    # and take the genuinely cold native CLI, which honours this
    # compile's closure env. An unparseable package word strips rather
    # than raising: validated argv never reaches here, and the cold
    # path refuses loudly downstream either way.
    if argv is not None:
        try:
            backed = _closure_backed_package_units(list(argv))
        except AdapterError:
            backed = frozenset({'<unparseable -package>'})
        if backed:
            _emit_daemon_fallback_diag(
                clean,
                'ghc-testsuite compiler adapter: closure-backed -package '
                '%s compile takes the cold path (daemon resolves the '
                'closure from its spawn env, never this compile env)'
                % (','.join(sorted(backed)),))
            fallback = _daemon.strip_daemon_env(clean)
            for key in GHCD_EXTRA_STRIP_VARS:
                fallback.pop(key, None)
            return fallback
    if _daemon.probe_daemon(prefix, clean):
        return clean
    # Quiet cold fallback: upstream runtests.py captures this process's
    # stderr as the GHC compilation stderr and compares it byte-for-byte
    # against .stderr goldens, so NOTHING may be written to stderr here
    # (job-1669/job-1670: hundreds of simplCore stderr mismatches from
    # the old unconditional line). Diagnostics ride the opt-in diag log
    # / verbose gate (see _emit_daemon_fallback_diag) instead.
    # No per-invocation restart/revive is attempted by design: serving a
    # fresh daemon here would add up to SERVE_START_TIMEOUT_S per
    # compile and could take over an operator-pinned socket; daemon
    # ownership stays with the runner scope (ghc_daemon_lifecycle
    # ManagedDaemon / maybe_start_managed_daemon). The bounded probe
    # fails fast, so the intentionally-down case costs one quick probe.
    _emit_daemon_fallback_diag(
        clean,
        'ghc-testsuite compiler adapter: resident daemon unreachable; '
        'falling back to the cold compile')
    fallback = _daemon.strip_daemon_env(clean)
    for key in GHCD_EXTRA_STRIP_VARS:
        fallback.pop(key, None)
    return fallback


#: Resident worker entry point (see
#: ``jvm/compiler/src/ghcjvm/compiler/driver/ResidentSourceWorker.java``):
#: one JVM serves many consecutive compile requests over stdio JSONL, so
#: a campaign pays one cold start instead of one JVM per test.
RESIDENT_WORKER_MAIN = "ghcjvm.compiler.driver.ResidentSourceWorker"

#: Opt-in toggle for the resident worker route. Default OFF: unset (or
#: any non-truthy value) keeps the deterministic cold subprocess path
#: byte-identical. Set to ``1``/``true``/``yes``/``on`` (trimmed,
#: case-insensitive, mirroring ``ghc_daemon_lifecycle``) only where
#: the worker build serves the forwarded compile surface. An absolute
#: socket path value instead selects the persistent Unix-socket
#: worker the runner managed for the sweep (see Note [Adapter
#: resident worker route]): the path travels in this EXISTING
#: registered value, never a new ``GHC_JVM_*`` env name, so
#: ``audit_flag_sprawl`` inventories no new flag.
RESIDENT_WORKER_ENV = "GHC_JVM_RESIDENT_WORKER"

#: Unix-socket route bounds: the path bound mirrors
#: ``ghc_daemon_lifecycle.MAX_SOCKET_PATH_BYTES`` (macOS
#: ``sun_path``); the connect bound keeps a dead socket a fast
#: fallback instead of a hang, and the response slack mirrors the
#: warm pool's ``RESPONSE_SLACK_S`` past the request timeout.
RESIDENT_WORKER_SOCKET_MAX_BYTES = 104
RESIDENT_WORKER_SOCKET_CONNECT_TIMEOUT_S = 5.0
RESIDENT_WORKER_SOCKET_SLACK_S = 30.0
RESIDENT_WORKER_SOCKET_MAX_RESPONSE_BYTES = 64 * 1024 * 1024

#: Worker rc when the per-request bound fires (mirrors
#: ``testsuite_warm_worker.TIMEOUT_RC``; the worker halted itself,
#: so the compile did not happen and the caller falls back).
RESIDENT_WORKER_TIMEOUT_RC = 124

#: Explicit worker classpath (``os.pathsep``-separated jars/dirs) used
#: for the resident worker spawn. Required when the route is enabled;
#: discovery from the prefix is deliberately not guessed.
RESIDENT_WORKER_CLASSPATH_ENV = "GHC_JVM_WORKER_CLASSPATH"

#: Runner-JVM heap knob (shared name with the upstream runner's
#: ``RUNNER_JVM_HEAP_ENV`` there, so one setting governs both). The
#: default keeps large compiles inside a bounded heap instead of
#: OOM-killing on the JVM default; an explicit value must be a plain
#: ``-Xmx`` flag or the route refuses fail-closed.
RESIDENT_WORKER_HEAP_ENV = "GHC_JVM_RUNNER_HEAP"
RESIDENT_WORKER_HEAP_DEFAULT = "-Xmx4g"

#: Bound for one worker request (the worker answers ``rc 124`` and
#: halts itself at its own bound; this client-side bound only covers
#: scheduling jitter past it). Upstream driver timeouts own the kill
#: before this is ever reached in production.
RESIDENT_WORKER_TIMEOUT_MS = 600000

#: ``-Xmx`` heap shape the worker spawn accepts (mirrors the bench
#: harness shape: digits plus an optional single unit suffix).
_RESIDENT_WORKER_HEAP_RE = re.compile(r"-Xmx([0-9]+)([kKmMgGtT])?$")

#: ``-Xmx4g`` floor (w275, mirrors the target wrapper): the warm
#: resident worker is a test-runner JVM on both JDK lanes and may
#: never run under a smaller heap. A below-floor explicit knob
#: refuses fail-closed like a malformed one, never a silent clamp.
RESIDENT_WORKER_HEAP_FLOOR_BYTES = 4 * 1024 ** 3
_HEAP_UNIT_MULT = {None: 1, "k": 1024, "K": 1024, "m": 1024 ** 2,
                   "M": 1024 ** 2, "g": 1024 ** 3, "G": 1024 ** 3,
                   "t": 1024 ** 4, "T": 1024 ** 4}

#: Spawn-env keys the single-request worker pool inherits from the
#: compiler ``clean`` env (see Note [Adapter resident worker route]).
#: ``GHC_JVM_HOME`` / ``JAVA_HOME`` bind the install the worker
#: discovers (never ambient tools); the staged-packages key carries
#: this compile's pinned-unit staging, which :func:`main` sets in
#: ``clean`` after validation. Minimal on purpose: the pool serves
#: exactly one compile then closes, so spawn-time env IS this
#: compile's env -- ambient inheritance alone would compile under
#: stale or missing bindings.
_WORKER_SPAWN_ENV_KEYS: tuple[str, ...] = (
    "GHC_JVM_HOME", "JAVA_HOME", pkg_compat.STAGED_PACKAGES_ENV)

#: Testsuite-closure opt-in keys (existing registered names, set by
#: ``scripts/pixel.sh`` on jar lanes; see
#: ``scripts/build_testsuite_closure_jar.py``). They are this
#: compile's closure bindings, so the one-shot spawn inherits them
#: from ``clean`` exactly like the staged-packages key: dropping
#: them at spawn would silently compile under ambient (possibly
#: stale or missing) closure bindings. Closure-backed ``-package``
#: compiles never spawn at all (see Note [W271 closure-backed
#: packages never take the resident worker]); the keys ride for
#: every other compile whose program may reference closure modules.
EXTRA_CLOSURE_DOCS_ENV = "GHC_JVM_EXTRA_CLOSURE_DOCS_DIR"
EXTRA_CLOSURE_JAR_ENV = "GHC_JVM_EXTRA_CLOSURE_JAR"

# Note [W272 per-request closure env]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The Java driver (``SourceDriver``) and its resident worker now read
# the closure bindings: ``SourceDriver.resolveExtraClosure`` validates
# the pair per compile (half configurations and missing
# directory/archive refuse fail-closed naming the variable), and
# ``ResidentSourceWorker`` applies a request's ``"env"`` pair as
# scoped system properties, restored after that one compile and keyed
# on the exact ``(docs, jar)`` values so a changed or unset pair can
# never serve a previous request's documents. The adapter therefore
# carries this compile's pair on BOTH worker routes: the socket
# payload names both keys verbatim from ``clean`` (blank when
# closure-free, blocking the persistent worker's spawn environment),
# and the one-shot spawn env always names both keys (blank wins the
# merge onto the ambient env). The w271 cold fallback for
# closure-backed ``-package`` compiles is unchanged: it fires before
# either worker route, so those compiles still take the cold native
# CLI, which honours the same opt-in.
_WORKER_SPAWN_ENV_KEYS = _WORKER_SPAWN_ENV_KEYS + (
    EXTRA_CLOSURE_DOCS_ENV, EXTRA_CLOSURE_JAR_ENV)


def _resident_worker_enabled(clean: dict[str, str]) -> bool:
    """True when the env opts into the resident worker route."""
    raw = clean.get(RESIDENT_WORKER_ENV, "")
    return (isinstance(raw, str)
            and raw.strip().lower() in ("1", "true", "yes", "on"))


def _resident_worker_socket(clean: dict[str, str]) -> str | None:
    """Unix-socket path from the worker value, or None (one-shot/off).

    Only an absolute path selects the socket route; truthy
    shorthands stay on the one-shot stdio spawn and every other
    value keeps the legacy disabled semantics. An absolute but
    unusable path (embedded NUL/newline, over the ``sun_path``
    bound) is invalid explicit configuration and refuses
    fail-closed, mirroring the daemon socket validation.
    """
    raw = clean.get(RESIDENT_WORKER_ENV, "")
    if not isinstance(raw, str):
        return None
    value = raw.strip()
    if not value or value.lower() in ("1", "true", "yes", "on"):
        return None
    if not Path(value).is_absolute():
        return None
    if any(c in value for c in ("\0", "\r", "\n")):
        raise AdapterError(
            'resident worker misconfigured: socket path carries '
            'NUL/newline; refusing %r' % (value,))
    if len(value.encode("utf-8")) > RESIDENT_WORKER_SOCKET_MAX_BYTES:
        raise AdapterError(
            'resident worker misconfigured: socket path exceeds %d '
            'bytes: %r' % (RESIDENT_WORKER_SOCKET_MAX_BYTES, value))
    return value


class _SocketWorkerError(RuntimeError):
    """The Unix-socket worker could not serve (caller falls back)."""


def _run_via_resident_socket(sock_path: str, argv: list[str], cwd: str,
                             timeout_ms: int,
                             env: dict[str, str] | None = None,
                             ) -> tuple[int, str, str]:
    """Serve one compile over the live Unix socket; raise on no-serve.

    Speaks the resident worker's JSONL protocol directly (one
    request line, one response line, then close), so a warm
    persistent worker answers in ~1ms of transport instead of a
    fresh JVM spawn. Any transport, framing, or shape failure
    raises :class:`_SocketWorkerError` and the caller falls back;
    a served verdict -- including a failing compile's ``rc`` --
    returns verbatim and is never treated as a transport failure.
    """
    payload = {"id": 1, "argv": list(argv), "cwd": cwd,
               "timeout_ms": int(timeout_ms)}
    # Per-request closure bindings (see Note [W272 per-request
    # closure env]): only the two admitted keys ride, values taken
    # verbatim from this compile's ``clean`` env (blank when the
    # compile is closure-free, which the worker applies as an
    # explicit opt-out blocking its spawn environment). The pair
    # rides ALWAYS, even for legacy ``env=None`` callers: an absent
    # ``env`` object selects the worker's spawn-env fallback in Java,
    # so a persistent worker spawned under one test's closure export
    # would serve those documents to every later closure-free compile
    # (cross-test contamination). Explicit blanks re-key the worker
    # to no closure for this request. See Note [W276 socket recv and
    # explicit blank closure pair].
    source = env if isinstance(env, dict) else {}
    payload["env"] = {key: (source.get(key) if isinstance(source.get(key), str)
                            else "")
                      for key in (EXTRA_CLOSURE_DOCS_ENV,
                                  EXTRA_CLOSURE_JAR_ENV)}
    line = (json.dumps(payload, separators=(",", ":")) + "\n").encode("utf-8")
    wait_s = max(1.0, int(timeout_ms) / 1000.0
                 + RESIDENT_WORKER_SOCKET_SLACK_S)
    chunks: list[bytes] = []
    total = 0
    try:
        with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as conn:
            conn.settimeout(RESIDENT_WORKER_SOCKET_CONNECT_TIMEOUT_S)
            conn.connect(sock_path)
            conn.sendall(line)
            conn.settimeout(wait_s)
            # Note [W276 socket recv and explicit blank closure pair]:
            # the newline probe runs on the LATEST chunk only (joining
            # every chunk per recv was O(n^2) in response size -- a
            # multi-MiB diagnostic re-copied its whole prefix per
            # 64KiB recv). Chunks join exactly once, after EOF or the
            # response newline, so framing is unchanged.
            while True:
                chunk = conn.recv(65536)
                if not chunk:
                    break
                chunks.append(chunk)
                total += len(chunk)
                if total > RESIDENT_WORKER_SOCKET_MAX_RESPONSE_BYTES:
                    raise _SocketWorkerError("response exceeds the size bound")
                if b"\n" in chunk:
                    break
    except _SocketWorkerError:
        raise
    except (OSError, ValueError) as exc:
        raise _SocketWorkerError(
            "socket %r unreachable: %s" % (sock_path, exc)) from exc
    raw = b"".join(chunks)
    text_line = raw.split(b"\n", 1)[0]
    if not text_line.strip():
        raise _SocketWorkerError("socket closed without a response line")
    try:
        text = text_line.decode("utf-8", errors="strict")
        response = json.loads(text)
    except (UnicodeError, json.JSONDecodeError) as exc:
        raise _SocketWorkerError(
            "socket sent an unusable response: %s" % (exc,)) from exc
    if not isinstance(response, dict):
        raise _SocketWorkerError("socket response is not an object")
    rc = response.get("rc")
    stdout = response.get("stdout", "")
    stderr = response.get("stderr", "")
    if not isinstance(rc, int) or isinstance(rc, bool):
        raise _SocketWorkerError("socket rc is not an int: %r" % (rc,))
    if not isinstance(stdout, str) or not isinstance(stderr, str):
        raise _SocketWorkerError("socket stdio is not a string")
    return rc, stdout, stderr


def resident_worker_heap(clean: dict[str, str]) -> str:
    """Heap flag for the worker JVM (explicit value or ``-Xmx4g``).

    A blank/unset knob takes the deterministic default; an explicit
    value must be a plain ``-Xmx`` flag or the route refuses
    fail-closed rather than spawning an unbounded or corrupt JVM.
    """
    raw = clean.get(RESIDENT_WORKER_HEAP_ENV, "")
    if not isinstance(raw, str) or not raw.strip():
        return RESIDENT_WORKER_HEAP_DEFAULT
    flag = raw.strip()
    match = _RESIDENT_WORKER_HEAP_RE.fullmatch(flag)
    if match is None:
        raise AdapterError(
            'resident worker misconfigured: %s must be a plain -Xmx flag, got %r'
            % (RESIDENT_WORKER_HEAP_ENV, raw))
    nbytes = int(match.group(1)) * _HEAP_UNIT_MULT[match.group(2)]
    if nbytes < RESIDENT_WORKER_HEAP_FLOOR_BYTES:
        raise AdapterError(
            'resident worker misconfigured: %s=%r is below the -Xmx4g '
            'floor; refusing to spawn an under-heap worker JVM'
            % (RESIDENT_WORKER_HEAP_ENV, raw))
    return flag


def resident_worker_argv(clean: dict[str, str],
                         target: InstalledTarget | NativeTarget) -> list[str]:
    """Spawn argv for the resident worker JVM.

    Only jar (installed) routes serve the worker; native routes never
    spawn a JVM. The classpath knob is required and every entry must
    exist (fail closed on a misconfigured opt-in); the java comes
    from the bound target's recorded JDK, and the heap rides from
    :func:`resident_worker_heap` (``-Xmx4g`` by default) so large
    compiles stay bounded.
    """
    if not isinstance(target, InstalledTarget):
        raise AdapterError(
            'resident worker misconfigured: jar routes only')
    raw_cp = clean.get(RESIDENT_WORKER_CLASSPATH_ENV, "")
    if (not isinstance(raw_cp, str) or not raw_cp.strip()
            or "\0" in raw_cp or "\r" in raw_cp or "\n" in raw_cp):
        raise AdapterError(
            'resident worker misconfigured: %s must name the worker '
            'classpath' % (RESIDENT_WORKER_CLASSPATH_ENV,))
    entries = [entry for entry in raw_cp.strip().split(os.pathsep)
               if entry.strip()]
    if not entries:
        raise AdapterError(
            'resident worker misconfigured: %s must name the worker '
            'classpath' % (RESIDENT_WORKER_CLASSPATH_ENV,))
    for entry in entries:
        if not Path(entry).is_absolute():
            raise AdapterError(
                'resident worker misconfigured: classpath entry must be '
                'absolute, got %r' % (entry,))
        if not Path(entry).exists():
            raise AdapterError(
                'resident worker misconfigured: classpath entry does not '
                'exist: %r' % (entry,))
    java = target.java_home / "bin/java"
    if not java.is_file() or not os.access(java, os.X_OK):
        raise AdapterError(
            'resident worker misconfigured: recorded Java executable is '
            'unavailable')
    return [str(java), resident_worker_heap(clean),
            "-cp", os.pathsep.join(entries), RESIDENT_WORKER_MAIN]


# Note [Adapter resident worker route]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The one-shot adapter serves exactly one compile per process, so the
# worker pool below spans a single request: spawn the
# ``ResidentSourceWorker`` JVM, serve one compile over its stdio JSONL
# protocol, then close the pool (killing the worker) in ``finally`` --
# no orphan JVM ever survives the adapter, idle or otherwise. The
# opt-in (``GHC_JVM_RESIDENT_WORKER``) defaults OFF, so the cold
# subprocess path stays byte-identical unless the operator enables
# the route where the worker build serves the forwarded surface.
# Every worker-side failure (spawn refusal, wire corruption, timeout
# -- including a raw transport error outside the pool's own wrapper,
# such as a dead-pipe ``OSError`` from ``readline`` -- unusable
# response) falls back to the deterministic cold compile QUIETLY
# (same off-stream diag discipline as the daemon fallback: upstream
# compares adapter stderr byte-for-byte against goldens), so the
# route never hangs and never alters artifacts. The single-request
# pool spawns with this compile's bindings (install home, recorded
# JDK, staged pinned units from the ``clean`` env -- see
# ``_WORKER_SPAWN_ENV_KEYS``), merged onto the process env, so the
# worker never compiles under ambient-or-missing bindings while the
# cold path uses ``clean``. Only an invalid explicit configuration
# (non-jar route, bad classpath, bad heap flag, unavailable worker
# module) refuses fail-closed with ``AdapterError`` before any
# compile. Worker responses carry the exact ``(rc, stdout, stderr)``
# the cold run would have produced, so the same output normalization
# applies before forwarding.
# Unix-socket route: a path-like ``GHC_JVM_RESIDENT_WORKER`` value
# (the runner-managed persistent worker, see
# ``run_upstream_runtests.ManagedResidentWorker``) is tried first --
# one JSONL request over the live socket, ~1ms of transport with no
# JVM spawn. A served verdict forwards verbatim (compile errors are
# never swallowed or retried cold). Only no-serve outcomes fall
# back: unreachable socket, unusable response, or the worker's own
# timeout ``rc 124`` (its JVM halted) degrade first to the one-shot
# stdio spawn below and then to the cold compile, each quietly
# (off-stream diag, zero adapter stderr). In socket mode the
# one-shot fallback is best-effort: a missing warm module or an
# unconfigurable spawn also lands on the cold path instead of
# refusing, because the socket -- not the spawn -- was the
# configured route. Compiles carrying per-compile staged-package
# env never take the socket: a persistent worker's env is fixed at
# spawn time, while the one-shot spawn carries this compile's
# bindings (see ``_WORKER_SPAWN_ENV_KEYS``).
def maybe_run_via_resident_worker(argv: list[str], clean: dict[str, str],
                                  target: InstalledTarget | NativeTarget,
                                  ) -> tuple[int, str, str] | None:
    """Serve one compile through the resident worker, or None to go cold.

    Returns None when the route is disabled (cold path proceeds
    unchanged) or when the worker is unreachable/misbehaving (quiet
    cold fallback recorded off-stream). Raises :class:`AdapterError`
    only for invalid explicit configuration.
    """
    sock_path = _resident_worker_socket(clean)
    if sock_path is None and not _resident_worker_enabled(clean):
        return None
    if not isinstance(target, InstalledTarget):
        raise AdapterError(
            'resident worker misconfigured: jar routes only')
    # Direct callers also need the guard used by main. The Java worker
    # cannot serve a production archive, even with a pinned socket.
    driver = clean.get(BACKEND_DRIVER_ENV, "")
    if (target.production_boot_jar is not None
            or (isinstance(driver, str) and driver.strip() == PRODUCTION_DRIVER)):
        _emit_daemon_fallback_diag(
            clean,
            'ghc-testsuite compiler adapter: production exe-ghc '
            'compile takes the in-process path (legacy resident '
            'worker never serves the unified route)')
        return None
    # Note [W271 closure-backed packages never take the resident worker]
    # (see the set definition): a closure-backed ``-package`` compile
    # falls back cold quietly -- the worker program is boot docs plus
    # fresh docs and holds no closure modules, while the cold native
    # CLI honors the ``GHC_JVM_EXTRA_CLOSURE_*`` opt-in.
    backed = _closure_backed_package_units(argv)
    if backed:
        _emit_daemon_fallback_diag(
            clean,
            'ghc-testsuite compiler adapter: closure-backed -package '
            '%s compile takes the cold path (resident worker program '
            'has no closure documents)' % (','.join(sorted(backed)),))
        return None
    if sock_path is not None:
        staged = clean.get(pkg_compat.STAGED_PACKAGES_ENV, "")
        if isinstance(staged, str) and staged.strip():
            _emit_daemon_fallback_diag(
                clean,
                'ghc-testsuite compiler adapter: resident worker '
                'socket skipped for staged compile; falling back to '
                'the one-shot worker')
        else:
            try:
                served = _run_via_resident_socket(
                    sock_path, list(argv), os.getcwd(),
                    RESIDENT_WORKER_TIMEOUT_MS, clean)
            except _SocketWorkerError as exc:
                _emit_daemon_fallback_diag(
                    clean,
                    'ghc-testsuite compiler adapter: resident worker '
                    'socket unavailable; falling back to the one-shot '
                    'worker (%s)' % (exc,))
            else:
                if served[0] == RESIDENT_WORKER_TIMEOUT_RC:
                    _emit_daemon_fallback_diag(
                        clean,
                        'ghc-testsuite compiler adapter: resident '
                        'worker socket failed to serve; falling back '
                        'to the one-shot worker')
                else:
                    return served
    try:
        return _run_via_one_shot_worker(argv, clean, target,
                                        best_effort=sock_path is not None)
    except AdapterError:
        if sock_path is None:
            raise
        _emit_daemon_fallback_diag(
            clean,
            'ghc-testsuite compiler adapter: resident worker '
            'one-shot fallback unavailable; falling back to the '
            'cold compile')
        return None


def _run_via_one_shot_worker(argv: list[str], clean: dict[str, str],
                             target: InstalledTarget,
                             best_effort: bool = False,
                             ) -> tuple[int, str, str] | None:
    """One-shot stdio spawn body of :func:`maybe_run_via_resident_worker`.

    ``best_effort`` (socket route configured) converts an
    unavailable warm module into a quiet cold fallback instead of
    a fail-closed refusal; spawn-argv misconfiguration still
    raises :class:`AdapterError` for the caller to degrade.
    """
    try:
        import testsuite_warm_worker as _warm
    except ImportError as error:
        if best_effort:
            _emit_daemon_fallback_diag(
                clean,
                'ghc-testsuite compiler adapter: resident worker '
                'one-shot fallback unavailable; falling back to the '
                'cold compile (%s)' % (error,))
            return None
        raise AdapterError(
            'resident worker requested but testsuite_warm_worker is '
            'unavailable: %s' % (error,)) from error
    worker_argv = resident_worker_argv(clean, target)
    # The pool serves exactly one compile then closes, so the spawn
    # env carries this compile's bindings (install home, recorded
    # JDK, staged pinned units) merged onto the process env -- see
    # _WORKER_SPAWN_ENV_KEYS. Without them the worker would compile
    # under ambient (possibly missing or stale) bindings while the
    # cold path uses `clean`.
    worker_env = {key: clean[key] for key in _WORKER_SPAWN_ENV_KEYS
                  if isinstance(clean.get(key), str) and clean[key]}
    # Note [W272 per-request closure env]: the spawn env merges onto
    # the ambient process env, so a closure-free compile must still
    # name both closure keys (blank) or an ambient pixel export would
    # leak stale closure bindings into this compile. Blank values win
    # the merge and read as the explicit opt-out on the Java side.
    for key in (EXTRA_CLOSURE_DOCS_ENV, EXTRA_CLOSURE_JAR_ENV):
        value = clean.get(key)
        worker_env[key] = value if isinstance(value, str) else ""
    # Note [W275 warm-worker JAVA_TOOL_OPTIONS trap]: the pool merges
    # its env onto the ambient process env, and ``clean`` already
    # stripped the host ``JAVA_TOOL_OPTIONS`` family -- but the merge
    # source is ``os.environ``, not ``clean``, so a host export such
    # as ``JAVA_TOOL_OPTIONS=-Xmx512m`` would otherwise ride into the
    # worker JVM beside its floored ``-Xmx4g`` argv (and its banner
    # would ride the worker's stderr). Blank every trap name here so
    # the merge update neutralizes the ambient value on either JDK
    # lane; the cold path already strips them via
    # :func:`compiler_environment`.
    for key in ("JAVA_TOOL_OPTIONS", "JDK_JAVA_OPTIONS", "_JAVA_OPTIONS",
                "JAVA_OPTIONS"):
        worker_env[key] = ""
    try:
        pool = _warm.WarmCompilerPool(worker_argv=worker_argv,
                                      env=worker_env or None)
    except (_warm.WarmWorkerError, OSError, ValueError) as exc:
        _emit_daemon_fallback_diag(
            clean,
            'ghc-testsuite compiler adapter: resident worker unavailable; '
            'falling back to the cold compile (%s)' % (exc,))
        return None
    try:
        rc, out, err = pool.compile(list(argv), os.getcwd(),
                                    RESIDENT_WORKER_TIMEOUT_MS)
    except (_warm.WarmWorkerError, OSError, ValueError) as exc:
        # WarmWorkerError is the pool's own transport signal; raw
        # OSError/ValueError is the same wire failing outside the
        # pool's wrapper (e.g. a readline on a dead pipe) -- either
        # way no compile happened, so fall back cold quietly rather
        # than failing the test on transport. Invalid explicit
        # configuration already refused fail-closed above.
        _emit_daemon_fallback_diag(
            clean,
            'ghc-testsuite compiler adapter: resident worker unavailable; '
            'falling back to the cold compile (%s)' % (exc,))
        return None
    finally:
        pool.close()
    if rc is None or rc == _warm.TIMEOUT_RC:
        # ``None`` means no worker could serve; ``124`` means the
        # request hit the worker's own bound and the worker halted
        # itself (the supervisor contract respawns lazily). Either
        # way the compile did not happen: fall back cold rather than
        # reporting a verdict the compiler never produced.
        _emit_daemon_fallback_diag(
            clean,
            'ghc-testsuite compiler adapter: resident worker failed to '
            'serve; falling back to the cold compile')
        return None
    if not isinstance(out, str) or not isinstance(err, str):
        _emit_daemon_fallback_diag(
            clean,
            'ghc-testsuite compiler adapter: resident worker sent an '
            'unusable response; falling back to the cold compile')
        return None
    return rc, out, err


def forward_worker_result(result: tuple[int, str, str],
                          argv: list[str]) -> int:
    """Forward a served worker ``(rc, stdout, stderr)``; preserve exit.

    Applies the same output normalization as the cold path (progress
    stripping on both streams, CLI-envelope unwrapping on stderr) so
    goldens compare byte-identical whichever route served. Raw worker
    text is strict UTF-8 by protocol; undecodable bytes fail closed.
    """
    rc, out, err = result
    try:
        out_b = out.encode("utf-8", errors="strict")
        err_b = err.encode("utf-8", errors="strict")
    except UnicodeError as error:
        raise AdapterError(
            'resident worker sent non-UTF-8 output: %s' % (error,)) from error
    keep = _keep_make_progress(argv)
    if not keep:
        out_b = strip_make_progress(out_b)
    mapped_rc = _forwarded_exit_code(rc, err_b)
    err_b = forward_compiler_stderr(err_b, keep_progress=keep)
    # W285: the warm route must align kept --make progress exactly
    # like the cold route (see Note [W269 make-progress link-step
    # alignment]): link-step totals, source-stem objects, and the
    # synthesised Linking line. Without it the socket-served
    # multimod goldens (DefaultImport*, overloadedrecfldsfail04)
    # differed from the cold route on progress bytes alone.
    if keep:
        out_b, err_b = _align_make_progress(out_b, err_b, argv, rc == 0)
    # See Note [W277 depanal diagnostic-first merged order].
    if keep and out_b and _diag_first(err_b):
        sys.stderr.buffer.write(err_b)
        sys.stderr.buffer.flush()
        sys.stdout.buffer.write(out_b)
        sys.stdout.buffer.flush()
    else:
        sys.stdout.buffer.write(out_b)
        sys.stdout.buffer.flush()
        sys.stderr.buffer.write(err_b)
        sys.stderr.buffer.flush()
    return mapped_rc


def render_cli_error(error: BaseException) -> tuple[int, str]:
    """Exit code and exact stderr text for a refused invocation.

    A :class:`GhcCliError` renders GHC's own banner bytes verbatim
    with GHC's exit code 1 (no adapter prefix, so ``should_fail``
    goldens compare byte-identical); every other failure keeps the
    adapter's exit-2 ``ghc-testsuite compiler adapter: ...`` line.
    Pure mapping (no I/O): :func:`main` writes the text and returns
    the code.
    """
    if isinstance(error, GhcCliError):
        return 1, '%s\n' % (error,)
    if isinstance(error, pkg_compat.PackageRefusal):
        # Note [W262 PackageRefusal never tracebacks]: the compat
        # seam's refusal (``cannot satisfy -package ghc``) is a
        # plain ``ValueError``, not an ``AdapterError``; rendering
        # it here (and catching it in :func:`main`) keeps the
        # ~91 junit traceback rows as one clean adapter line.
        return 2, 'ghc-testsuite compiler adapter: %s\n' % (
            pkg_compat.single_line_refusal(error),)
    return 2, 'ghc-testsuite compiler adapter: %s\n' % (error,)


def main(argv: list[str] | None = None, environ: Mapping[str, str] | None = None) -> int:
    args = list(sys.argv[1:] if argv is None else argv)
    env = dict(os.environ if environ is None else environ)
    try:
        if not args:
            raise AdapterError('need a target query or .hs link invocation')
        target = load_target(env)
        if len(args) == 1 and args[0].startswith('--') and args[0] != '--make':
            if args[0] == '--print-libdir':
                # The JVM route has no GHC package database: keep refusing
                # rather than inventing one. The native-cross route answers
                # from the probed installed binary only.
                if isinstance(target, NativeTarget):
                    sys.stdout.write(target.libdir + '\n')
                    return 0
                raise AdapterError('unsupported target query %r; no host package/libdir fallback'
                                   % (args[0],))
            sys.stdout.write(query(args[0], target))
            return 0
        # W261 (see Note [W261 genuine boot packages resolved from
        # package-db/bootlib]): resolve genuine installed boot units
        # from the active evidence (env snapshot, bound target's
        # package.conf.d, validated bootlib index) and thread them
        # through validation, so ``-package ghc`` /
        # ``template-haskell`` / ``ghc-boot-th`` / ``ghc-internal``
        # ride instead of refusing as ``cannot satisfy`` downstream.
        evidence = installed_package_units(env, target)
        # See Note [W294 native-target Backpack shape]: only a bound
        # native GHC target (the real ``ghc`` binary, whose top level
        # owns Backpack elaboration) enables the gated shape; the
        # jar lane keeps the default lane refusal.
        production = isinstance(target, InstalledTarget) \
            and target.production_boot_jar is not None
        checked_c_out: dict = {}
        cmdline_diag_out: dict = {}
        forwarded = restore_no_link_make(
            args, compile_arguments(
                args, installed=evidence,
                backpack_lane=isinstance(target, NativeTarget),
                backpack_typecheck_lane=production,
                production_lane=production,
                backpack_elaborate_lane=production,
                cmdline_diag_out=cmdline_diag_out,
                # See Note [Adapter checked-C companion lane
                # (production)]: only the production route may validate
                # a .c companion; legacy/native keep its refusal.
                checked_c_environ=env if production else None,
                checked_c_out=checked_c_out))
        profile = _absolute(env.get(PROFILE_ENV, ''), PROFILE_ENV)
        if not profile.is_file():
            raise AdapterError('compiler sandbox profile is unavailable')
        # Existence is not profile admission. Root binds profile bytes and the
        # owned test root before launch. Exec preserves stdin/stdout/stderr,
        # exit and signal behavior; upstream timeout + outer guard own cleanup.
        clean = compiler_environment(env, target)
        # W254 pinned boot packages (see Note [W254 pinned
        # boot-package and CLI-banner compat]): record the forwarded
        # pinned units in the package-db env (sorted, colon-joined).
        # ``compile_arguments`` already refused every unpinned unit
        # above, so no new refusal can arise here; an empty unit list
        # simply clears the key. Renaming suffixes (see Note [Adapter
        # package renaming suffix]) strip to their bare units here:
        # staging records units, never modules. Blessed units (``ghc``,
        # ``template-haskell``, ...) resolve via the pinned frontend
        # directly and need no staging: only the pinned trio stages,
        # so a blessed ``-package`` word stages nothing instead of
        # refusing after validation.
        clean = pkg_compat.stage_package_env(
            [unit for unit in _staged_package_units(forwarded, evidence)
             if pkg_compat.is_pinned_package(unit)], clean,
            installed=evidence)
        restore_python_signals()
        if isinstance(target, InstalledTarget) and target.production_boot_jar is not None:
            # Explicit production route (see
            # :func:`load_production_target`): translate the already
            # validated forwarded argv for the unified ``exe:ghc``
            # surface and run the actual production compiler under
            # the sandbox profile. The legacy resident daemon and
            # warm worker are never consulted on this route. The
            # :func:`compiler_exec` result above is deliberately not
            # honoured here: an installed lease is never automatic
            # permission to waive the sandbox profile, so the
            # profile always wraps the actual production exe.
            # ``production_argv`` failures (ValueError) and a missing
            # translator module fail closed as adapter refusals --
            # never a traceback, never a legacy fallback.
            forwarded = _production_strip_inert(forwarded)
            sandbox_prefix = [SANDBOX, '-f', str(profile), str(target.compiler)]
            if '-unit' in forwarded:
                # See Note [W299 production-lane inert flags,
                # elaboration and MHU units]: clash/cycle units get
                # GHC's exact diagnostics; valid units translate
                # (all pre-validated) and run in argv order.
                try:
                    translated_units = _mhu_elaborate(
                        forwarded, target.production_boot_jar)
                except ImportError as error:
                    raise AdapterError(
                        'production argv translation unavailable: %s'
                        % (error,)) from error
                if cmdline_diag_out.get('cmdline_diag'):
                    sys.stderr.write(cmdline_diag_out['cmdline_diag'])
                    sys.stderr.flush()
                # See Note [Unified Pixel warm-daemon seam]: the
                # pixel keys ride only this production dispatch env;
                # the cold fallback inside strips them again.
                pixel_clean = _pixel_request_env(clean, env)
                for translated_unit in translated_units:
                    rc_unit = run_compiler_and_forward(
                        [*sandbox_prefix, *translated_unit], pixel_clean)
                    if rc_unit != 0:
                        return rc_unit
                return 0
            try:
                from unified_testsuite_argv import production_argv
                translated = production_argv(forwarded, target.production_boot_jar)
            except ImportError as error:
                raise AdapterError(
                    'production argv translation unavailable: %s' % (error,)) from error
            except ValueError as error:
                raise AdapterError(str(error)) from error
            if not isinstance(translated, (list, tuple)) \
                    or not all(isinstance(arg, str) for arg in translated):
                raise AdapterError(
                    'production argv translation returned non-string arguments')
            # Checked-C handoff (see Note [Adapter checked-C
            # companion lane (production)]): never emit a binding env
            # value. Only a validated companion appends its bare
            # basename once at the end of the translated argv and
            # sets the exact validated index path; the compiler
            # revalidates hashed .c+headers+image from that index
            # independently of this adapter. Ambient binding/index
            # were stripped in compiler_environment above and stay
            # stripped on every other recipe.
            clean.pop(checked_c.BINDING_ENV, None)
            # Private BMSTG cache (see bmstg_cache_env): ambient values
            # were stripped in compiler_environment; only the validated
            # adapter values reach the supported production lanes.
            clean.update(bmstg_cache_env(
                target.compiler_sha256, target.index_sha256,
                Path(clean['GHC_JVM_RTS_CLASSES']) if clean.get('GHC_JVM_RTS_CLASSES')
                else target.compiler.parent.parent / 'libexec/ghc-jvm/rts-classes',
                list(translated)))
            if checked_c_out.get('c_source') is not None:
                c_source, c_index = checked_c_out.get('c_source'), checked_c_out.get('index')
                if not isinstance(c_source, str) or not c_source \
                        or '/' in c_source or '\\' in c_source \
                        or not c_source.endswith('.c') \
                        or not isinstance(c_index, str) or not c_index:
                    raise AdapterError('checked-C companion handoff is malformed')
                translated = [*translated, c_source]
                clean[checked_c.INDEX_ENV] = c_index
            if cmdline_diag_out.get('cmdline_diag'):
                # See Note [W299 production-lane inert flags,
                # elaboration and MHU units]: warning-severity
                # unrecognised-warning diagnostics precede all
                # compiler output, exactly as stock emits them.
                sys.stderr.write(cmdline_diag_out['cmdline_diag'])
                sys.stderr.flush()
            # See Note [Unified Pixel warm-daemon seam]: built only
            # here, after the BMSTG cache and checked-C updates above,
            # so the warm request carries the complete sanitized env.
            return run_compiler_and_forward(
                [*sandbox_prefix, *translated],
                _pixel_request_env(clean, env))
        _, prefix = compiler_exec(env, target, profile)
        # Resident daemon route (see Note [Adapter resident daemon
        # routing] below): the installed native compiler self-routes
        # through its persistent daemon when the operator opts in, so
        # no compile argv changes here -- only the daemon env is
        # validated and, when the daemon is unavailable, stripped for
        # a deterministic cold fallback.
        clean = maybe_route_via_daemon(clean, prefix, target, forwarded)
        # Resident worker route (see Note [Adapter resident worker
        # route]): when the operator opts in, the forwarded compile
        # argv is served through the warm worker pool instead of the
        # cold subprocess; a disabled route or any worker-side failure
        # returns None and the cold path below runs unchanged.
        worked = maybe_run_via_resident_worker(forwarded, clean, target)
        if worked is not None:
            return forward_worker_result(worked, forwarded)
        # Run (not exec) so the fixed CLI failure wrapper is stripped
        # from stderr (see Note [Adapter testsuite stderr normalization])
        # before the upstream driver compares it against golden .stderr
        # files. Exit code and signal behavior are preserved by
        # run_compiler_and_forward.
        return run_compiler_and_forward([*prefix, *forwarded], clean)
    except (AdapterError, pkg_compat.PackageRefusal, OSError, UnicodeError, json.JSONDecodeError, RecursionError) as error:
        code, text = render_cli_error(error)
        sys.stderr.write(text)
        return code


def selected_way(argv: list[str]) -> str:
    """Read one --way token from driver argv (both spellings); default normal.

    Repeated or conflicting --way selections refuse rather than silently
    picking one; unknown tokens fail closed via parse_way.
    """
    seen: list[str] = []
    index = 0
    while index < len(argv):
        arg = argv[index]
        if arg == '--way':
            if index + 1 == len(argv):
                raise AdapterError('unsupported --way selection: missing way token')
            seen.append(argv[index + 1])
            index += 2
        elif arg.startswith('--way='):
            seen.append(arg[len('--way='):])
            index += 1
        else:
            index += 1
    if not seen:
        return 'normal'
    if any(way != seen[0] for way in seen[1:]):
        raise AdapterError('conflicting --way selections %r; pass exactly one way' % (seen,))
    return parse_way(seen[0])


def common_flags(namespace: dict, environ: Mapping[str, str], way: str = 'normal') -> list[str]:
    """Preserve order/repeats in one supplied channel, never expand it twice.

    mk/test.mk's ghc_compiler_always_flags is already TEST_HC_OPTS with
    EXTRA_HC_OPTS expanded. There is no safe token-deduplication rule: repeated
    options may be intentional. Mixed nonempty channels therefore refuse as
    ambiguous instead of silently dropping or repeating supplied options.
    The harness default flag follows the selected way (normal -O0, opt -O1,
    O2 -O2); per-test options still follow it in order.
    """
    supplied = namespace.get('ghc_compiler_always_flags', '')
    if not isinstance(supplied, str):
        raise AdapterError('ghc_compiler_always_flags must be a string')
    channels = [text for text in (supplied, environ.get('TEST_HC_OPTS', ''),
                                  environ.get('EXTRA_HC_OPTS', '')) if text.strip()]
    if len(channels) > 1:
        raise AdapterError('ambiguous expanded common flags; supply one of '
                           'ghc_compiler_always_flags, TEST_HC_OPTS or EXTRA_HC_OPTS exactly once')
    return [HARNESS_WAYS[parse_way(way)], *(shlex.split(channels[0]) if channels else [])]


def unlit_literate(content: str) -> str:
    """Strip literate markup, keeping line numbers stable.

    Exact mirror of ``PureSourceToJar.unlitLiterate`` (bird tracks lose
    their ``>`` marker; ``\\begin{code}`` blocks pass verbatim with
    blank delimiter lines; everything else blank; one output line per
    input line). Pure and deterministic: no I/O, no locale.
    """
    def _is_delim(tag: str, line: str) -> bool:
        stripped = line.lstrip()
        if not stripped.startswith(tag):
            return False
        rest = stripped[len(tag):].lstrip()
        return rest == '' or rest.startswith('%')

    out: list[str] = []
    inside = False
    for line in content.splitlines():
        if not inside and _is_delim('\\begin{code}', line):
            out.append('')
            inside = True
        elif inside and _is_delim('\\end{code}', line):
            out.append('')
            inside = False
        elif inside:
            out.append(line)
        elif line.startswith('> '):
            out.append(line[2:])
        elif line.startswith('>'):
            out.append(line[1:])
        else:
            out.append('')
    return ''.join(line + '\n' for line in out)


def unlit_for_lhs(is_lhs: bool, content: str) -> str:
    """Mirror of ``PureSourceToJar.unlitForLhs``: unlit iff literate."""
    return unlit_literate(content) if is_lhs else content


def _boot_source_ok(path: str, working_dir: str | None = None) -> bool:
    """True iff ``path`` exists as strict UTF-8 (boot43 lane).

    Fail-closed gate mirroring :func:`_lhs_source_ok`: missing,
    unreadable, or non-UTF-8 ``.hs-boot`` inputs refuse in the
    adapter instead of riding to the frontend.  Freshness of the
    paired ``.hi-boot`` is the pinned session's own check downstream.

    A relative ``path`` under an effective ``-working-dir`` resolves
    only there (pinned offset-once semantics: the frontend reads
    ``<working-dir>/<path>``); absolute paths are checked as-is.
    Callers pass the final effective directory after the full scan
    (see Note [Adapter .hs-boot gate uses the final working
    directory]), so a positional preceding the flag still resolves
    under it exactly once, with no invocation-directory fallback.
    The ``-working-dir`` word has already passed
    :func:`_is_working_dir_value` at the classifier, so this
    resolution can never escape the invocation directory.
    """
    if working_dir and not Path(path).is_absolute():
        candidates = [Path(working_dir) / path]
    else:
        candidates = [Path(path)]
    for candidate in candidates:
        try:
            candidate.read_text(encoding='utf-8')
        except (OSError, UnicodeDecodeError, ValueError):
            continue
        return True
    return False


def _lhs_source_ok(path: str) -> bool:
    """True iff ``path`` exists as strict UTF-8 and unlits deterministically.

    Fail-closed gate for the ``.lhs`` lane (see Note [W297 deterministic
    .lhs unlit lane]): missing, unreadable, or non-UTF-8 inputs refuse
    in the adapter instead of riding to the frontend. The downstream
    CLI re-applies the identical unlit in-process.
    """
    try:
        text = Path(path).read_text(encoding='utf-8')
    except (OSError, UnicodeDecodeError, ValueError):
        return False
    unlit_for_lhs(True, text)
    return True


def staged_libdir(target: InstalledTarget | NativeTarget) -> str:
    """The one valid staged ``config.libdir`` word for a bound target.

    Note [W297 staged libdir, only when validly staged]
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    Upstream ``all.T`` rows pass ``'"' + config.libdir + '"'`` as the
    sole run argument (ghc-api ``T6145``/``T9595``/``T11579``, hiefile
    ``T24544``, ...). ``configure_harness`` historically set ``''``
    unconditionally, so the target wrapper refused every such row
    with ``program arguments cannot contain an empty argument``
    (rc=2, ~33 tests in job-1881..1883) even on correctly installed
    staged prefixes. Populate the word only from a valid staged
    libdir: the probed ``LibDir`` for a native-cross target, or
    ``<prefix>/lib`` for an installed JVM target when its
    ``package.conf.d`` actually exists (the same roots
    :func:`_package_db_dirs` scans). Anything else -- empty,
    relative, quote/NUL-carrying, or unstaged -- stays ``''`` here,
    so the wrapper's empty-argument refusal remains the honest
    fail-closed outcome for genuinely unstaged setups. This invents
    no package database beyond the staged one: ``--print-libdir``
    keeps refusing on the JVM route.
    """
    if isinstance(target, NativeTarget):
        raw = target.libdir
    elif isinstance(target, InstalledTarget):
        if target.production_boot_jar is not None and target.ghc_libdir is not None:
            # Production: the libdir is the real pinned
            # ``GHC_JVM_GHC_LIBDIR`` bound by
            # :func:`load_production_target` (an existing directory),
            # not a prefix-relative guess; the tail checks below
            # still refuse quote/NUL/relative shapes.
            raw = str(target.ghc_libdir)
        else:
            raw = str(target.prefix / 'lib')
            if not (Path(raw) / 'package.conf.d').is_dir():
                return ''
    else:
        return ''
    if not raw or not Path(raw).is_absolute() \
            or any(c in raw for c in '\0\r\n"'):
        return ''
    return raw


def configure_harness(namespace: dict, adapter: Path, environ: Mapping[str, str],
                      argv: list[str]) -> None:
    """Configure official runtests.py; no compiler/SMP/way capability probes."""
    target = load_target(environ)
    config = namespace['config']
    way = selected_way(argv)
    flags = common_flags(namespace, environ, way)
    if isinstance(target, NativeTarget):
        config.platform, config.os, config.arch, config.wordsize = (
            target.platform, target.os_name, target.arch, target.wordsize)
        config.cross, config.exeext = False, ''
    else:
        config.platform, config.os, config.arch, config.wordsize = TARGET, 'java', 'jvm', '64'
        config.cross, config.exeext = True, ''
    config.local = False  # upstream tempfile uses caller-owned TMPDIR, not the source store
    config.stage = 0  # this adapter has no GHC build-stage classification
    for field in ('have_ncg', 'have_interp', 'have_llvm', 'ghc_with_threaded_rts',
                  'have_dynamic', 'have_profiling', 'have_profiling_dynamic',
                  'have_RTS_linker', 'supports_dynamic_hs', 'supports_dynamic_libs',
                  'ghc_dynamic', 'compiler_profiled', 'compiler_debugged', 'debug_rts',
                  'ghc_has_smp', 'target_has_smp', 'have_gdb', 'have_readelf',
                  'have_process', 'have_fast_bignum', 'in_tree_compiler',
                  'tables_next_to_code', 'leading_underscore'):
        setattr(config, field, False)
    if isinstance(target, NativeTarget):
        # The probed native compiler reports its own capabilities (see
        # Note [Native capabilities are probed, not tabled]); the JVM
        # route never owns any of them. have_llvm stays False (mirrors
        # run_upstream_runtests); profiling/dynamic/gdb/readelf lanes
        # stay off (unclaimed, never inferred from the probe).
        ways = target.rts_ways.split()
        config.have_ncg = target.have_ncg
        config.have_interp = target.have_interp
        config.have_RTS_linker = target.have_rts_linker
        config.unregisterised = target.unregisterised
        config.ghc_dynamic = target.ghc_dynamic
        config.compiler_profiled = target.compiler_profiled
        config.compiler_debugged = target.compiler_debugged
        config.debug_rts = 'debug' in ways
        config.ghc_with_threaded_rts = 'thr' in ways
        config.target_has_smp = target.target_has_smp
        config.tables_next_to_code = target.tables_next_to_code
        config.leading_underscore = target.leading_underscore
    config.have_vanilla = True  # unprofiled JVM mode; not native vanilla .a libraries
    config.libdir = staged_libdir(target)  # see Note [W297 staged libdir, only when validly staged]
    namespace.update(ghc_compiler_always_flags=shlex.join(flags),
                     ghc_with_native_codegen=config.have_ncg,
                     ghc_with_dynamic_rts=False,
                     windows=False, darwin=False)
    # Record the selected way, backend, and JDK vendor variant for matrix
    # attribution. Provenance only; no harness behavior branches on it.
    namespace['ghc_jvm_way'] = way
    if isinstance(target, NativeTarget):
        namespace['ghc_jvm_jdk_variant'] = ''
        namespace['ghc_jvm_backend'] = target.backend
    else:
        namespace['ghc_jvm_jdk_variant'] = target.jdk_variant
        namespace['ghc_jvm_backend'] = target.backend
    namespace['ghc_jvm_harness_variant'] = target.harness_variant
    upstream = PINNED_SOURCE / 'testsuite/config/ghc'
    raw = _read(upstream)
    if hashlib.sha256(raw).hexdigest() != GHC_CONFIG_SHA256:
        raise AdapterError('pinned upstream config/ghc hash mismatch')
    # Keep its way definitions/classes for unchanged all.T evaluation. Only
    # the selected way runs; unsupported explicit --way requests refused above.
    exec(compile(raw, str(upstream), 'exec'), namespace)
    # testlib.simple_build joins this list into a shell command without
    # quoting. Keep each supplied token intact until the adapter can refuse
    # it; a single '-O1 -O0' must never turn into two accepted options.
    config.compiler_always_flags = [shlex.quote(token) for token in flags]
    config.compile_ways, config.run_ways, config.cmdline_ways = [way], [way], [way]
    config.compiler = shlex.join([sys.executable, '-B', str(adapter.resolve(strict=True))])
    namespace['get_compiler_info'] = lambda: config  # never call upstream host probes
    namespace['ghc_jvm_installed_target'] = target


if __name__ == '__main__':
    raise SystemExit(main())
