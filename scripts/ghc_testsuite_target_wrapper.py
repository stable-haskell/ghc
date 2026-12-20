#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Exec the produced packaged target for the pinned upstream GHC testsuite.

Interface: ghc_testsuite_target_wrapper.py TARGET [PROGRAM_ARG ...]
GHC_JVM_TEST_COMPILER must name the selected installed native
bin/jvm-unknown-java25-ghc. Its libexec/ghc-jvm/jdk-home.txt alone selects
Java; neither PATH nor JAVA_HOME is a fallback. Extensionless -o targets work.
Explicit ``GHC_JVM_BACKEND_DRIVER=exe-ghc`` (the Goal 0037 production
route) selects the unified compiler instead: the test compiler
must then name ``<root>/stage1/ghc`` or a complete installed
``PREFIX/bin/ghc`` (shared strict validator), ``GHC_JVM_EXE`` must
resolve to that same binary, and ``JAVA_HOME`` alone selects Java, validated
exactly as the runner/adapter validate it (absolute home, executable
``bin/java``, exactly one Java-major-25 ``release`` version). The
legacy installed layout is never consulted on that route and a
failed production binding never falls back to it; any other driver
word refuses fail-closed (``java-compiler``/unset keep the legacy
record route above).
GHC_JVM_TEST_VARIANT, when set to a native-cross key (ghc-ng-*/temurin-ncg/
temurin-llvm), refuses here: native test executables run directly, never as
java -jar. ways (normal/opt/O2) need no run-time switch: the compile-time
optimization level is already baked into the packaged JAR.
The recorded JDK may be a Temurin 25 or a GraalVM 25 build: either
satisfies the Java-major-25 binding below, and the install record alone
selects which one backs a run. jdk_variant labels that choice for
reporting ('temurin', 'graal', otherwise 'host-jdk') and never admits
or refuses a JDK.

Cross-compiled native test executables (ELF for armv6/aarch64/riscv64/
s390x/x86_64, PE for Windows) that cannot run on the build host take a
second route through this same wrapper: the target file magic selects it
(``detect_target_kind``), the ELF ``e_machine``/PE machine header selects
the default emulator (``qemu-<arch>`` for ELF, ``wine``/``wine64`` for
PE), and ``GHC_TARGET_EMULATOR`` overrides it with an absolute emulator
path or a ``PATH`` name. The emulator is exec'd with the target and the
program arguments verbatim (the real guest RTS consumes ``+RTS`` itself,
so no translation; ``GHCRTS`` stays in force), inheriting
stdin/stdout/stderr so exit codes and streams carry the guest result
exactly. A missing, non-executable, or unknown-machine emulator refuses
fail-closed (INV-TEST-002/003): cross binaries are never executed
directly here.
GHC_JVM_TEST_RUNTIME_PROFILE must name an absolute caller-owned runtime.sb.
The current supported host is Darwin: exec sandbox-exec -f PROFILE Java
-Xmx4g -XX:ActiveProcessorCount=4 -jar TARGET once, with no unsandboxed
fallback or dynamically generated profile. GHC_JVM_RUNNER_HEAP (shared
with the compiler adapter's resident worker and the upstream runner)
overrides the -Xmx4g target heap; a blank/unset knob keeps the default
and a malformed or below-the-4g-floor value refuses fail-closed
instead of launching (w275 floor, either JDK lane).

Pinned GHC 2c2ebfa8a18a017f023d3681efc98e6731281abd, testlib.py
simple_run/runCmd: the driver prefixes this wrapper to the target command,
provides stdin (or EOF), captures stdout/stderr, and checks the exit status.
This boundary does not capture, decode, join or rewrite those streams/arguments.
execve preserves cwd, PID, process group and the eventual Java status/signal.

The packaged JarMain records/validates entry and runMainIO and uses the normal
explicit-stack/Loader/shutdown path. Reexec performs its existing genuine exec
for -Xrs. The adapter supplies the 4GiB default heap (overridable via
GHC_JVM_RUNNER_HEAP, malformed values refused) and four-processor test caps;
no user JVM options are accepted here. Profiling RTS controls are honored, not refused: ``+RTS -p`` arms the
headed ``.prof`` cost-centre report, ``+RTS -xc`` arms exception
backtraces, and ``-po PATH`` routes the report (all mapped onto
``-Dghcjvm.rts.*`` launch properties); ``-K<size>`` maps to
``-Dghcjvm.rts.stackLimit=<slots>`` (bytes ``// 8``);
``-xq<size>`` maps to
``-Dghcjvm.rts.allocLimitGrace=<block-rounded bytes>`` (the grace
counter reset in the dispatcher on each allocation-limit trip;
pinned ``decodeSize`` attached form only, bytes in
``[BLOCK_SIZE, HS_INT_MAX]`` rounded down to a 4096-byte block);
repeated ``-B`` tokens set ``-Dghcjvm.rts.ringBell=true`` once.
On the production packaged route only, a well-shaped
``-k<size>``/``-ki<size>`` initial-stack token is forwarded to
JarMain as a real flag (see ``_INITIAL_STACK_RE``); every other
route keeps refusing it.
``-N2`` is
acknowledged (SMP is inherent to the scheduler) and dropped, as are
the GC tuning hints
``-G<n>`` (generations) and ``-A<size>`` (allocation area): HotSpot
owns collection, so they carry no observable semantics here. The consumed bracket never
reaches the program, so ``getArgs`` parity with the oracle holds. Every
other effective RTS control -- heap-census flags (no ``.hp`` writer on
this target), heap limits (``-M``), statistics (``-t``/``-s``/``-S``/
``-T``), scheduler hints (``-C``), chunk controls (``-kc``/``-kb``),
malformed ``-K``, unknown ``-p...`` tokens, other ``-N`` shapes, stray
tokens, and eventlog controls (``-l<styles>``, no ``.eventlog``
writer) -- are refused, never silently removed or presented to
getArgs as if they had taken effect. GHCRTS tokens translate
exactly like a command-line bracket (pinned precedence:
GHCRTS first, the command line overrides it; the variable
itself still reaches the guest environment, as on the native
oracle), with the same refusals. Malformed pinned options the
native RTS rejects before running (``-T<junk>`` given an
argument, ``-H<size>`` outside ``decodeSize`` range, a bad
``--eventlog-flush-interval=<double>``) instead print the
native ``<prog>: ...`` banner and exit 1; a well-formed
``--eventlog-flush-interval=<double>`` is acknowledged and
dropped (no eventlog is enabled, so the interval is
unobservable here, like ``-G``/``-A``/``-N2``).
Bracket ends follow pinned ``rts/RtsFlags.c``: EOF implicitly ends a
bracket, ``--RTS`` ends RTS parsing for good, and ``--`` inside a
bracket ends it while passing through itself.
Markers after '--' are ordinary arguments in pinned rts/RtsFlags.c and
pass through unchanged. A packaged JAR carrying the exact
``META-INF/ghc-jvm-check-prim-bounds`` marker entry (baked by the
compiler only for ``-fcheck-prim-bounds`` builds and preserved by the
assembly allowlist) additionally launches with
``-Dghcjvm.checkPrimBounds=true``; marker-free JARs launch without it,
and a malformed marker refuses instead of running unchecked.

This is a development-harness adapter, not a supervisor or resource admission.
An outer owned lease/sandbox and upstream timeout must bound CPU/RSS, wall time,
processes, output and filesystem/network access. Static install/ZIP checks below
do not qualify executable Java, compiler/RTS provenance or runtime equivalence.
"""
from __future__ import annotations

from decimal import Decimal, InvalidOperation
import math
import os
from pathlib import Path
import re
import shutil
import signal
import sys
from typing import Mapping, Sequence
import zipfile

from agent_env import DEFAULT_DENY_PATTERNS, matches_deny

from pixel_pkg_and_banner_compat import (
    format_wrapper_refusal,
    wrapper_refusal_suffix,
)

# Shared strict exe-ghc layout validator (sibling file loaded by
# path; ``None`` only when absent, leaving the stage1 route alone
# and refusing every installed ``bin/ghc`` -- a copied standalone
# stage1 wrapper therefore stays usable without the sibling).
_shared_validated_exe_ghc = None
try:
    from unified_testsuite_argv import (
        validated_exe_ghc as _shared_validated_exe_ghc)
except ImportError:
    try:
        import importlib.util as _ilu
        _spec = _ilu.spec_from_file_location(
            "_g37_unified_testsuite_argv_w",
            Path(__file__).resolve().parent / "unified_testsuite_argv.py")
        if _spec is not None and _spec.loader is not None:
            _mod = _ilu.module_from_spec(_spec)
            _spec.loader.exec_module(_mod)
            _shared_validated_exe_ghc = _mod.validated_exe_ghc
    except Exception:  # pragma: no cover - stage1-only fallback
        _shared_validated_exe_ghc = None

COMPILER_ENV = "GHC_JVM_TEST_COMPILER"
COMPILER_NAME = "jvm-unknown-java25-ghc"
# Explicit production route (mirrors BACKEND_DRIVER_ENV/EXE_GHC_ENV in
# run_upstream_runtests.py and ghc_testsuite_compiler_adapter.py): only
# the exact word below selects the stage1 exe:ghc binding; see
# _resolve_exe_ghc_java.
BACKEND_DRIVER_ENV = "GHC_JVM_BACKEND_DRIVER"
BACKEND_DRIVER_EXE_GHC = "exe-ghc"
EXE_GHC_ENV = "GHC_JVM_EXE"
PROFILE_ENV = "GHC_JVM_TEST_RUNTIME_PROFILE"
VARIANT_ENV = "GHC_JVM_TEST_VARIANT"
# Caller-selected target emulator for the cross-native route: an absolute
# emulator path or a PATH name (e.g. qemu-arm). Unset selects the default
# from the target file magic below. Honored by the wrapper only, never by
# the compiler adapter; unknown/missing values refuse fail-closed.
EMULATOR_ENV = "GHC_TARGET_EMULATOR"
# Default emulator per ELF e_machine (see _elf_machine): armv6/armv7,
# aarch64, riscv64, s390x, plus the 32/64-bit x86 lanes. Machines outside
# this table refuse: inventing an emulator mapping would mis-execute.
ELF_MACHINE_EMULATORS = {
    3: "qemu-i386",
    20: "qemu-ppc",
    21: "qemu-ppc64",
    22: "qemu-s390x",
    40: "qemu-arm",
    62: "qemu-x86_64",
    183: "qemu-aarch64",
    243: "qemu-riscv64",
}
# Default emulator per PE machine (see _pe_machine): 64-bit images run
# under wine64, 32-bit i386 images under wine.
PE_MACHINE_EMULATORS = {
    0x014c: "wine",
    0x8664: "wine64",
    0xaa64: "wine64",
}
SANDBOX_EXEC = "/usr/bin/sandbox-exec"
# Native-cross variants run test executables directly and must never be
# routed through this JAR launcher (mirrors NATIVE_BACKEND_VARIANTS in
# scripts/ghc_testsuite_compiler_adapter.py; equality is pinned by the
# run-ways triad, not by import, to keep this launcher dependency-free).
NATIVE_BACKEND_VARIANTS = frozenset({"ghc-ng-ncg", "ghc-ng-llvm",
                                      "temurin-ncg", "temurin-llvm"})
INJECTION_NAMES = frozenset({
    "JAVA_HOME", "JRE_HOME", "CLASSPATH", "JAVA_TOOL_OPTIONS",
    "JDK_JAVA_OPTIONS", "_JAVA_OPTIONS", "JAVA_OPTIONS", "LD_PRELOAD",
    "LD_LIBRARY_PATH", "LD_AUDIT", "LD_DEBUG", "LD_DEBUG_OUTPUT",
    "LD_PROFILE", "LD_PROFILE_OUTPUT", "LD_ASSUME_KERNEL",
    "JDK_ALTERNATE_VM", "_JAVA_SR_SIGNUM", "_JAVA_LAUNCHER_DEBUG",
})
# agent_env's closed allowlist also excludes NIX_CONFIG/NIX_REMOTE: their
# values can carry access tokens/credentialed store URLs. Preserve that
# exclusion when retaining benign arbitrary test names here. Name common
# registry-token carriers not covered by DEFAULT_DENY_PATTERNS as well.
CREDENTIAL_NAMES = frozenset({"NIX_CONFIG", "NIX_REMOTE", "NPM_TOKEN", "CARGO_REGISTRY_TOKEN"})


class Refused(ValueError):
    """An unsupported target/setup, not an executed passing test."""


class RtsUsageError(Refused):
    """A malformed pinned RTS option (native RTS usage error).

    The native RTS ``errorBelch`` banner plus ``EXIT_FAILURE``
    (w304: ``-T<junk>``, out-of-range ``-H<size>``, bad
    ``--eventlog-flush-interval`` value) -- ``main`` prints
    ``<prog>: <message>`` and exits 1, never the exit-2
    UNSUPPORTED refusal reserved for well-formed controls this
    target cannot honor. Still a :class:`Refused` for callers
    that only distinguish refuse-vs-run."""


def _text(path: Path, limit: int) -> str:
    with path.open("rb") as stream:
        raw = stream.read(limit + 1)
    if len(raw) > limit:
        raise Refused(f"oversized install metadata: {path}")
    return raw.decode("utf-8", errors="strict")


def _executable(path: Path) -> None:
    if not path.is_file() or not os.access(path, os.X_OK):
        raise Refused(f"missing executable: {path}")


def _validated_java(jdk: Path) -> Path:
    """Executable ``bin/java`` under a JDK home declaring exactly Java 25.

    Shared by both routes so the production ``JAVA_HOME`` binding gets
    the identical fail-closed JDK gate as the legacy recorded home:
    one ``JAVA_VERSION`` line, strict major-25 grammar (see Note
    [Recorded JDK major is exactly 25 on both seams] in the legacy
    body of :func:`resolve_java`). No subprocess/version probe.
    """
    java = jdk / "bin/java"
    _executable(java)
    release = _text(jdk / "release", 65536)
    versions = [match.group(1) for line in release.splitlines()
                if (match := re.fullmatch(r'JAVA_VERSION="([^"\r\n]*)"', line))]
    strict = r"25(?:\.[0-9]+)*(?:\+[0-9A-Za-z.-]+)?"
    if len(versions) != 1 or not re.fullmatch(strict, versions[0]):
        raise Refused("installed JDK release must name exactly Java major 25")
    return java


def _native_compiler_executable(compiler: Path) -> None:
    """Require an executable native 64-bit binary (legacy magic gate)."""
    _executable(compiler)
    with compiler.open("rb") as stream:
        magic = stream.read(5)
    if not (magic[:4] in (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf")
            or magic == b"\x7fELF\x02"):
        raise Refused("selected compiler is not a native 64-bit executable")


def _resolve_exe_ghc_java(env: Mapping[str, str]) -> Path:
    """Production ``exe-ghc`` JDK binding; legacy layout never consulted.

    Mirrors the runner's ``validate_exe_ghc_route`` compiler identity
    and the adapter's ``load_production_target`` JDK binding:
    ``GHC_JVM_TEST_COMPILER`` must be an absolute executable native
    ``<root>/stage1/ghc`` or a complete installed
    ``PREFIX/bin/ghc`` (shared strict validator), ``GHC_JVM_EXE``
    must resolve to that same binary, any set installed companion
    env must match the prefix, and ``JAVA_HOME`` must be an
    absolute JDK home validated by :func:`_validated_java`. Every
    failure raises :class:`Refused` (no legacy ``jdk-home.txt``
    fallback is ever attempted here).
    """
    for key, label in ((COMPILER_ENV, "installed compiler path"),
                       (EXE_GHC_ENV, "the same stage1/ghc (or "
                                     "installed PREFIX/bin/ghc) as "
                                     f"{COMPILER_ENV}")):
        raw = env.get(key, "")
        if (not isinstance(raw, str) or not raw
                or any(c in raw for c in "\0\r\n")
                or not Path(raw).is_absolute()):
            raise Refused(f"{key} must name {label} as an absolute path")
    raw_compiler = env.get(COMPILER_ENV, "")
    if Path(raw_compiler).name != "ghc" \
            or Path(raw_compiler).parent.name not in ("stage1", "bin"):
        raise Refused(f"{COMPILER_ENV} must name installed stage1/ghc "
                      "or PREFIX/bin/ghc on the exe-ghc production route")
    lexical_kind = "stage1" if Path(raw_compiler).parent.name == "stage1" \
        else "installed"
    try:
        compiler = Path(raw_compiler).resolve(strict=True)
        exe = Path(env.get(EXE_GHC_ENV, "")).resolve(strict=True)
    except (OSError, RuntimeError) as exc:
        raise Refused(f"cannot resolve the exe-ghc production compiler: {exc}") from exc
    if exe != compiler:
        raise Refused(f"{EXE_GHC_ENV} must resolve to the same stage1/ghc "
                      f"(or installed PREFIX/bin/ghc) as {COMPILER_ENV}")
    _native_compiler_executable(compiler)
    # Shared strict validation (one helper, one layout hash): stage1
    # keeps its historical binding; PREFIX/bin/ghc only with the
    # complete validated layout, resolved kind agreeing with the
    # spelling, and set companions matching the prefix.  Without the
    # shared module only stage1 stands; installed always refuses.
    if _shared_validated_exe_ghc is None:
        if lexical_kind != "stage1" or compiler.parent.name != "stage1":
            raise Refused("installed PREFIX/bin/ghc needs the shared "
                          "layout validator (unified_testsuite_argv.py "
                          "beside the wrapper); refusing unverified exe")
    else:
        try:
            _shared_validated_exe_ghc(compiler, lexical_kind, env)
        except ValueError as exc:
            raise Refused(str(exc)) from exc
    raw_home = env.get("JAVA_HOME", "")
    if (not isinstance(raw_home, str) or not raw_home
            or any(c in raw_home for c in "\0\r\n")
            or not Path(raw_home).is_absolute()):
        raise Refused("JAVA_HOME must name one absolute JDK home "
                      "on the exe-ghc production route")
    try:
        jdk = Path(raw_home).resolve(strict=True)
    except (OSError, RuntimeError) as exc:
        raise Refused(f"cannot resolve JAVA_HOME: {exc}") from exc
    if not jdk.is_dir():
        raise Refused("JAVA_HOME must name one absolute JDK home "
                      "on the exe-ghc production route")
    return _validated_java(jdk)


def resolve_java(env: Mapping[str, str]) -> Path:
    """Read the selected JDK binding; no subprocess/version probe.

    Legacy route (driver unset/``java-compiler``): the installed
    record ``libexec/ghc-jvm/jdk-home.txt`` alone selects Java.
    Production route (exact ``GHC_JVM_BACKEND_DRIVER=exe-ghc``):
    :func:`_resolve_exe_ghc_java`. The recorded major must read
    exactly 25 on either seam, mirroring the compile seam (see Note
    [Recorded JDK major is exactly 25 on both seams] below). Any
    other driver word refuses fail-closed.
    """
    driver = env.get(BACKEND_DRIVER_ENV, "")
    if driver == BACKEND_DRIVER_EXE_GHC:
        return _resolve_exe_ghc_java(env)
    if driver not in ("", "java-compiler"):
        raise Refused(f"unsupported {BACKEND_DRIVER_ENV}: {driver!r}")
    raw = env.get(COMPILER_ENV, "")
    if not raw or "\0" in raw or not Path(raw).is_absolute():
        raise Refused(f"{COMPILER_ENV} must be an absolute installed compiler path")
    compiler = Path(raw).resolve(strict=True)
    if compiler.name != COMPILER_NAME or compiler.parent.name != "bin":
        raise Refused(f"{COMPILER_ENV} must name installed bin/{COMPILER_NAME}")
    _native_compiler_executable(compiler)
    record = compiler.parent.parent / "libexec/ghc-jvm/jdk-home.txt"
    home = _text(record, 8192).strip()
    if not home or any(c in home for c in "\0\r\n") or not Path(home).is_absolute():
        raise Refused("installed jdk-home.txt must contain one absolute JDK home")
    jdk = Path(home).resolve(strict=True)
    # Note [Recorded JDK major is exactly 25 on both seams]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # The version grammar in _validated_java mirrors the compiler
    # adapter's ``load_target`` check byte for byte: ``25`` with
    # optional numeric dotted parts and an optional ``+build``
    # suffix.  A looser spelling here (``25`` plus any dotted
    # suffix) accepted foreign evidence the adapter refuses --
    # ``25.1-ea``, ``25.0.foo`` -- so a run could launch under a JDK
    # the compile seam never admitted.  Both seams now refuse those
    # identically; real Temurin/GraalVM 25 releases (``25``,
    # ``25.0.3``, ``25.0.3+1``) still ride.
    return _validated_java(jdk)


def jdk_variant(release_text: str) -> str:
    """Label the recorded JDK backing a jar run: 'temurin', 'graal', else 'host-jdk'.

    Pure reporting over recorded release bytes. Temurin builds carry
    Eclipse Adoptium/Temurin implementor marks; GraalVM builds carry a
    GraalVM mark. Acceptance stays with resolve_java (recorded binding,
    executable java, exactly Java major 25); this label never admits or
    refuses a JDK.
    """
    implements = re.findall(r'^IMPLEMENTOR="([^"\r\n]*)"$', release_text, re.MULTILINE)
    versions = re.findall(r'^IMPLEMENTOR_VERSION="([^"\r\n]*)"$', release_text, re.MULTILINE)
    haystack = "\n".join(implements + versions)
    if "GraalVM" in haystack:
        return "graal"
    if "Temurin" in haystack or "Eclipse Adoptium" in haystack:
        return "temurin"
    return "host-jdk"


def check_variant_route(env: Mapping[str, str]) -> None:
    """Refuse native-cross variants: their binaries run directly, never here.

    Jar backends (and the legacy unset selection) proceed to the sandbox-exec
    java -jar route below. A native-cross selection reaching this launcher is
    a wiring error: executing a native test binary as ``java -jar`` would fail
    every test opaquely. Unknown non-empty selections refuse as well; only the
    adapter owns the full variant vocabulary, so this check stays a narrow
    never-wrap-native guard rather than a second registry.
    """
    variant = env.get(VARIANT_ENV, "")
    if not variant:
        return
    if variant in NATIVE_BACKEND_VARIANTS:
        raise Refused(
            "native-cross variant %r runs test executables directly "
            "without this JAR wrapper" % (variant,))
    if "\0" in variant or variant.startswith("-") or "/" in variant:
        raise Refused("unsupported harness variant %r" % (variant,))


def runtime_profile(env: Mapping[str, str]) -> str:
    if sys.platform != "darwin":
        raise Refused("only the declared Darwin sandbox-exec host route is supported")
    raw = env.get(PROFILE_ENV, "")
    if not raw or "\0" in raw or not Path(raw).is_absolute():
        raise Refused(f"{PROFILE_ENV} must name an absolute caller-owned runtime.sb")
    profile = Path(raw)
    if not profile.is_file() or profile.stat().st_uid != os.getuid():
        raise Refused("runtime sandbox profile must be a regular file owned by this uid")
    _executable(Path(SANDBOX_EXEC))
    # Existence/ownership is not admission. The outer controller must bind
    # these profile bytes and its allowed inputs before invoking the harness.
    return raw


#: Target-JVM heap knob (shared name with the compiler adapter's
#: ``RESIDENT_WORKER_HEAP_ENV`` and the upstream runner's
#: ``RUNNER_JVM_HEAP_ENV``, so one setting bounds every sub-JVM). The
#: default keeps large tests inside a bounded heap instead of
#: OOM-killing on the JVM default (job-1693: ``T13727k`` died on the
#: old ``-Xmx1g`` target cap); an explicit value must be a plain
#: ``-Xmx`` flag or the route refuses fail-closed.
TARGET_JVM_HEAP_ENV = "GHC_JVM_RUNNER_HEAP"
TARGET_JVM_HEAP_DEFAULT = "-Xmx4g"

#: ``-Xmx`` heap shape the target spawn accepts (mirrors the adapter and
#: bench-harness shape: digits plus an optional single unit suffix).
_TARGET_JVM_HEAP_RE = re.compile(r"-Xmx([0-9]+)([kKmMgGtT])?$")

#: ``-Xmx4g`` floor (w275): no test-runner JVM on either JDK lane
#: (Temurin or GraalVM, both driven through this one launcher) may run
#: under a smaller heap. An explicit knob below the floor is operator
#: misconfiguration and refuses fail-closed (the same class as a
#: malformed value), never a silent clamp: a sweep that asked for
#: ``-Xmx1g`` must hear about it instead of OOM-cascading per test.
TARGET_JVM_HEAP_FLOOR_BYTES = 4 * 1024 ** 3
_HEAP_UNIT_MULT = {None: 1, "k": 1024, "K": 1024, "m": 1024 ** 2,
                   "M": 1024 ** 2, "g": 1024 ** 3, "G": 1024 ** 3,
                   "t": 1024 ** 4, "T": 1024 ** 4}


def _heap_bytes(flag: str) -> int | None:
    """Byte size of a plain ``-Xmx`` flag, or None when malformed."""
    match = _TARGET_JVM_HEAP_RE.fullmatch(flag)
    if match is None:
        return None
    return int(match.group(1)) * _HEAP_UNIT_MULT[match.group(2)]


def target_heap(env: Mapping[str, str]) -> str:
    """Heap flag for the target JVM (explicit value or ``-Xmx4g``).

    A blank/unset knob takes the deterministic default; an explicit
    value must be a plain ``-Xmx`` flag at or above the ``-Xmx4g``
    floor or the route refuses fail-closed rather than spawning an
    unbounded, corrupt, or under-floor JVM. Pure and unit-testable:
    ``main`` splices the result between the launcher path and
    ``-XX:ActiveProcessorCount=4``.
    """
    raw = env.get(TARGET_JVM_HEAP_ENV, "")
    if not isinstance(raw, str) or not raw.strip():
        return TARGET_JVM_HEAP_DEFAULT
    flag = raw.strip()
    nbytes = _heap_bytes(flag)
    if nbytes is None:
        raise Refused(
            'target JVM misconfigured: %s must be a plain -Xmx flag, got %r'
            % (TARGET_JVM_HEAP_ENV, raw))
    if nbytes < TARGET_JVM_HEAP_FLOOR_BYTES:
        raise Refused(
            'target JVM misconfigured: %s=%r is below the -Xmx4g floor; '
            'refusing to launch an under-heap test JVM'
            % (TARGET_JVM_HEAP_ENV, raw))
    return flag


# In-JAR prim-bounds marker (Option A): the compiler bakes exactly this
# entry, with exactly these bytes, into the built JAR only when the
# compile carried GHC's ``-fcheck-prim-bounds`` (never on test names or
# new user flags), and the executable-assembly allowlist preserves it
# into the final ``java -jar`` target. JARs built without the flag carry
# no such entry. The wrapper maps the marker onto the pre-existing
# ``-Dghcjvm.checkPrimBounds=true`` runtime property at launch -- the
# RTS maps an out-of-bounds fault to exit 134 only under that property.
PRIM_BOUNDS_MARKER = "META-INF/ghc-jvm-check-prim-bounds"
PRIM_BOUNDS_MARKER_BYTES = b"check-prim-bounds\n"
PRIM_BOUNDS_PROPERTY = "-Dghcjvm.checkPrimBounds=true"

# Match JarMain's three LF-terminated ASCII fields. Bound the read by
# the longest header and 16 KiB payload before inspecting the bytes.
RTS_OPTIONS_MARKER = "META-INF/ghc-jvm-rts-options"
_RTS_OPTIONS_MAX_BYTES = len(b"GHCRTS1\nignoreAll\n\n") + 16384
_RTS_OPTIONS = re.compile(
    rb"GHCRTS1\n(all|some|none|ignore|ignoreAll)\n([\t -~]{0,16384})\n")


def _baked_rts_policy(jar: zipfile.ZipFile, count: int) -> str | None:
    if count == 0:
        return None
    if count != 1:
        raise Refused("duplicate baked RTS options marker; refusing")
    info = jar.getinfo(RTS_OPTIONS_MARKER)
    if info.file_size > _RTS_OPTIONS_MAX_BYTES:
        raise Refused("oversized baked RTS options entry; refusing")
    match = _RTS_OPTIONS.fullmatch(jar.read(info))
    if not match or (match[2] and not match[2].strip()):
        raise Refused("malformed baked RTS options entry; refusing")
    return match[1].decode("ascii")


# Note [B3 Jar-entry single pass]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Both JAR-entry gates below used ``names.count(...)`` — a full O(N)
# scan of the namelist per query — and the manifest gate recompiled
# its line-unfold pattern on every call.  The fold builds one
# ``name -> occurrences`` map per ``namelist()`` in a single pass and
# answers both the duplicate-marker and exactly-one-manifest checks
# by O(1) dict lookup; the unfold pattern is compiled once at module
# level.  Refusal strings, order, and ``KeyError``-absence handling
# are unchanged (a zero count still flows into ``getinfo``, whose
# ``KeyError`` maps to the same absence outcome as before).
_MANIFEST_FOLD_RE = re.compile(r"\r?\n ")


def _entry_counts(names: list[str]) -> dict[str, int]:
    """Count JAR entry-name occurrences in a single pass."""
    counts: dict[str, int] = {}
    for name in names:
        counts[name] = counts.get(name, 0) + 1
    return counts


# Note [W276 single-pass JAR scan]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``main`` used to open the target ZIP twice per run: ``check_target``
# parsed the central directory + manifest, then ``prim_bounds_jvm_opts``
# reopened it to recount names and probe the marker. Every run pays
# one process per test, so the second open was pure waste. ``_jar_scan``
# opens once and answers both gates; the ``want_*`` switches keep each
# public helper's exact refusal surface (``check_target`` never judged
# the marker, ``prim_bounds_jvm_opts`` never judged the manifest), and
# ``main`` asks for both in the single pass. Manifest states ride as
# tags so the oversized/undecodable/exactly-one refusals keep their
# original messages from ``check_target``.
_JAR_MANIFEST = "META-INF/MANIFEST.MF"


def _jar_scan(target: str, *, want_manifest: bool,
              want_marker: bool, want_baked_rts: bool = False,
              ) -> tuple[str | None, str, list[str], str | None]:
    """One ZIP open answering the manifest/prim-bounds/baked-RTS gates.

    Returns ``(manifest_text, manifest_state, marker_opts,
    baked_policy)`` where the state is
    ``ok``/``absent``/``oversized``/``undecodable`` (text is
    set only on ``ok``) and ``baked_policy`` is the validated locked policy or
    ``None`` when no baked marker is present (or not requested). A
    present-but-wrong marker raises :class:`Refused` only when the
    matching ``want_*`` gate is set; an unreadable ZIP refuses
    identically on either gate, as before.
    """
    try:
        with zipfile.ZipFile(target) as jar:
            counts = _entry_counts(jar.namelist())
            marker_opts: list[str] = []
            if want_marker:
                if counts.get(PRIM_BOUNDS_MARKER, 0) > 1:
                    raise Refused("duplicate check-prim-bounds marker; refusing")
                try:
                    info = jar.getinfo(PRIM_BOUNDS_MARKER)
                except KeyError:
                    info = None
                if info is not None:
                    if info.file_size != len(PRIM_BOUNDS_MARKER_BYTES):
                        raise Refused("check-prim-bounds marker has unexpected size; refusing")
                    if jar.read(info) != PRIM_BOUNDS_MARKER_BYTES:
                        raise Refused("check-prim-bounds marker has unexpected bytes; refusing")
                    marker_opts = [PRIM_BOUNDS_PROPERTY]
            baked_policy = (_baked_rts_policy(jar, counts.get(RTS_OPTIONS_MARKER, 0))
                            if want_baked_rts else None)
            text: str | None = None
            state = "absent"
            if want_manifest:
                if counts.get(_JAR_MANIFEST, 0) == 1:
                    info = jar.getinfo(_JAR_MANIFEST)
                    if info.file_size > 16384:
                        state = "oversized"
                    else:
                        try:
                            text = jar.read(info).decode("utf-8", errors="strict")
                            state = "ok"
                        except (OSError, RuntimeError, UnicodeError):
                            state = "undecodable"
            return text, state, marker_opts, baked_policy
    except Refused:
        raise
    except (OSError, KeyError, zipfile.BadZipFile, RuntimeError, UnicodeError) as exc:
        raise Refused("target is not a readable packaged JAR") from exc


def _require_manifest(text: str | None, state: str) -> None:
    """Manifest refusal mapping of :func:`check_target` (unchanged text)."""
    if state == "absent":
        raise Refused("target must have exactly one JAR manifest")
    if state == "oversized":
        raise Refused("oversized target JAR manifest")
    if state != "ok" or text is None:
        raise Refused("target is not a readable packaged JAR")
    # Only the main manifest section governs java -jar. Accept normal manifest
    # folding, but refuse duplicate launch attributes rather than pick one.
    attributes: dict[str, str] = {}
    unfolded = _MANIFEST_FOLD_RE.sub("", text).splitlines()
    for line in unfolded:
        if not line:
            break
        key, separator, value = line.partition(": ")
        if not separator or key.lower() in attributes:
            raise Refused("malformed or duplicate target JAR manifest attribute")
        attributes[key.lower()] = value
    if attributes.get("main-class") != "ghcjvm.rts.JarMain":
        raise Refused("target JAR must launch its recorded ghcjvm.rts.JarMain")
    if attributes.get("enable-native-access") != "ALL-UNNAMED":
        raise Refused("target JAR lacks the packaged native-access grant")


def prim_bounds_jvm_opts(target: str) -> list[str]:
    """Return the prim-bounds launch property for a packaged JAR target.

    ``[PRIM_BOUNDS_PROPERTY]`` when the target carries exactly one
    :data:`PRIM_BOUNDS_MARKER` entry with exactly
    :data:`PRIM_BOUNDS_MARKER_BYTES`; ``[]`` when the marker is absent
    (the ordinary marker-free lane). A present-but-wrong marker --
    wrong bytes, an oversized entry, or a duplicated marker name --
    raises :class:`Refused` instead of silently running the test
    unchecked (a ``should_fail`` bounds row would otherwise invert to a
    pass). Lookalike names (different case, suffixes, neighboring
    paths) are not the marker and are ignored.
    Pure and unit-testable: ``main`` splices the result between the
    fixed test caps and ``-jar``.
    """
    # See Note [W276 single-pass JAR scan].
    return _jar_scan(target, want_manifest=False, want_marker=True)[2]


def check_target(target: str) -> None:
    """Require this exact file's packaged entry, not an inferred sibling JAR."""
    if not target or "\0" in target or not Path(target).is_file():
        raise Refused("target must be the existing produced packaged JAR")
    # See Note [W276 single-pass JAR scan].
    text, state, _, _ = _jar_scan(target, want_manifest=True, want_marker=False)
    _require_manifest(text, state)


def detect_target_kind(target: str) -> str:
    """Classify the produced target by file magic: ``jar``, ``elf``, ``pe``.

    ``PK\\x03\\x04`` (ZIP) selects the packaged-JAR route (whose manifest
    ``check_target`` still validates); ``\\x7fELF`` selects the qemu route;
    ``MZ`` selects the wine route. Anything else -- missing files, shell
    scripts, empty or truncated images -- raises :class:`Refused`, never
    a guessed execution. A Backpack recipe (``.bkp``) misrouted here as
    the run target refuses with the ``backpack_compile`` lane named
    (see Note [Pixel P0 w255 backpack run target]) instead of the
    generic message: recipes elaborate per test, they never execute.
    """
    if not target or "\0" in target:
        raise Refused("target must be the existing produced test executable")
    try:
        with Path(target).open("rb") as stream:
            magic = stream.read(4)
    except (OSError, RuntimeError, UnicodeError) as exc:
        raise Refused(f"target is not a readable produced executable: {target}") from exc
    if magic[:2] == b"MZ":
        return "pe"
    if magic == b"\x7fELF":
        return "elf"
    if magic[:2] == b"PK":
        return "jar"
    # Note [Pixel P0 w255 backpack run target]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # File magic owns the route above: a real packaged JAR keeps the
    # ``jar`` lane whatever its file name.  Only the fallthrough --
    # no JAR/ELF/PE magic -- consults the name, and only for the
    # Backpack recipe suffix: a ``.bkp`` file is a
    # ``backpack_compile`` elaboration input, never a produced test
    # executable, so running it (directly or under an emulator)
    # would mis-execute guest text.  The lane-named refusal keeps the
    # existing :class:`Refused` shape (``UNSUPPORTED`` first line
    # plus the GHC ``Usage:`` trailer from
    # ``pixel_pkg_and_banner_compat``), so the verdict class is
    # unchanged -- only the diagnosis names the lane.
    if str(target).endswith(".bkp"):
        raise Refused("target is a Backpack recipe (.bkp), not a produced "
                      "test executable: backpack_compile elaborates one "
                      f"recipe per test, it never executes: {target}")
    raise Refused("target is neither a packaged JAR (PK) nor a "
                  f"cross-compiled ELF/PE executable: {target}")


def _elf_machine(target: str) -> int:
    """Read the ELF ``e_machine`` field honoring the image's own byte order.

    ``EI_DATA`` selects little/big-endian decoding of the ``e_machine``
    halfword at offset 18; unknown encodings and truncated headers raise
    :class:`Refused` instead of decoding garbage.
    """
    try:
        with Path(target).open("rb") as stream:
            head = stream.read(20)
    except (OSError, RuntimeError, UnicodeError) as exc:
        raise Refused(f"target is not a readable ELF executable: {target}") from exc
    if len(head) < 20 or head[:4] != b"\x7fELF":
        raise Refused(f"target is not a complete ELF executable: {target}")
    encoding = head[5]
    if encoding == 1:
        order = "little"
    elif encoding == 2:
        order = "big"
    else:
        raise Refused(f"unsupported ELF data encoding in target: {target}")
    return int.from_bytes(head[18:20], order)


def _pe_machine(target: str) -> int:
    """Read the PE machine field via the ``e_lfanew`` header offset.

    The ``MZ`` stub names the ``PE\\0\\0`` signature offset at byte 60;
    the machine halfword follows the signature. Out-of-range offsets,
    missing signatures, and truncated images raise :class:`Refused`.
    """
    try:
        with Path(target).open("rb") as stream:
            head = stream.read(4096)
    except (OSError, RuntimeError, UnicodeError) as exc:
        raise Refused(f"target is not a readable PE executable: {target}") from exc
    if len(head) < 64 or head[:2] != b"MZ":
        raise Refused(f"target is not a complete PE executable: {target}")
    offset = int.from_bytes(head[60:64], "little")
    if offset < 0 or offset + 6 > len(head):
        raise Refused(f"target has no readable PE signature: {target}")
    if head[offset:offset + 4] != b"PE\0\0":
        raise Refused(f"target has no PE signature: {target}")
    return int.from_bytes(head[offset + 4:offset + 6], "little")


def resolve_emulator(target: str, kind: str, env: Mapping[str, str]) -> str:
    """Select the cross-native emulator for an ELF/PE target (fail closed).

    An explicit ``GHC_TARGET_EMULATOR`` names an absolute emulator path
    (must be an executable file) or a ``PATH`` name (must resolve via
    ``shutil.which``). Unset selects the default from the image machine
    (``qemu-<arch>`` for ELF, ``wine``/``wine64`` for PE). Missing,
    non-executable, NUL-carrying, and unknown-machine selections raise
    :class:`Refused` with the missing binary, the target, and the env
    knob named: a cross binary is never executed directly or guessed.
    """
    raw = env.get(EMULATOR_ENV, "")
    if "\0" in raw:
        raise Refused(f"{EMULATOR_ENV} must not contain NUL")
    # Resolve PATH names against the caller-provided environment, never
    # the ambient one: the wrapper runs with a scrubbed child env.
    search_path = env.get("PATH")
    if raw:
        if Path(raw).is_absolute():
            if not Path(raw).is_file() or not os.access(raw, os.X_OK):
                raise Refused(f"{EMULATOR_ENV} names no executable emulator: {raw}")
            return raw
        found = shutil.which(raw, path=search_path)
        if found is None or not os.access(found, os.X_OK):
            raise Refused(f"{EMULATOR_ENV} emulator {raw!r} is not on PATH "
                          f"for target {target}")
        return found
    if kind == "elf":
        machine = _elf_machine(target)
        name = ELF_MACHINE_EMULATORS.get(machine)
    elif kind == "pe":
        machine = _pe_machine(target)
        name = PE_MACHINE_EMULATORS.get(machine)
    else:  # pragma: no cover - detect_target_kind owns the vocabulary
        raise Refused(f"no emulator route for target kind {kind!r}: {target}")
    if name is None:
        raise Refused(f"target {target} has an unsupported machine "
                      f"{machine} (kind {kind}); set {EMULATOR_ENV} to an "
                      "explicit emulator or rebuild for a supported target")
    found = shutil.which(name, path=search_path)
    if found is None or not os.access(found, os.X_OK):
        raise Refused(f"cross target {target} needs {name} on PATH "
                      f"(or set {EMULATOR_ENV}=<emulator>); refusing to "
                      "execute a cross binary directly")
    return found


def check_native_arguments(args: Sequence[str]) -> None:
    """Validate cross-native program arguments without RTS translation.

    The guest image carries a real GHC RTS, so ``+RTS`` brackets and
    ``GHCRTS`` stay in force verbatim (unlike the packaged-JAR route,
    which translates profiling controls). Only NUL bytes and
    non-UTF-8 arguments refuse here -- plus the empty argument,
    refused exactly like the JAR route (:func:`check_arguments`,
    Note [W273 empty run argument]): an empty word means the harness
    never staged the ghc-api libdir run argument, on either route.
    """
    for arg in args:
        if arg == "":
            raise Refused("program arguments cannot contain an empty "
                          "argument; refusing unstaged run setup")
        if "\0" in arg:
            raise Refused("program arguments cannot contain NUL")
        try:
            arg.encode("utf-8", errors="strict")
        except UnicodeError as exc:
            raise Refused("program arguments require the supported UTF-8 profile") from exc


def check_arguments(args: Sequence[str], env: Mapping[str, str]) -> None:
    # GHCRTS is no longer blanket-refused here (w304): main
    # translates its tokens via translate_ghcrts_args with the
    # pinned GHCRTS-before-command-line precedence, so a
    # supported token (-G7 in T12870g/h) runs and an unsupported
    # one still refuses fail-closed there.
    for arg in args:
        # Note [W273 empty run argument]: ghc-api rows (T9595) pass
        # the libdir as their sole run argument; an empty word means
        # the harness never staged it (``config.libdir == ''``), so
        # refuse the setup here instead of running the program with
        # a vacuous getArgs head it cannot diagnose.
        if arg == "":
            raise Refused("program arguments cannot contain an empty "
                          "argument; refusing unstaged run setup")
        if "\0" in arg:
            raise Refused("program arguments cannot contain NUL")
        try:
            arg.encode("utf-8", errors="strict")
        except UnicodeError as exc:
            raise Refused("program arguments require the supported UTF-8 profile") from exc


# Heap-census RTS controls have no JVM execution: the RTS writes headed
# ``.prof`` cost-centre reports (``-p``) and ``-xc`` backtraces for real,
# but performs no heap census (no ``.hp`` writer), so these shapes fail
# closed instead of running decoratively.
HEAP_CENSUS_RTS = frozenset({
    "-hb", "-hc", "-hd", "-hm", "-hr", "-hy", "-hT", "-hC", "-h",
})


# GC tuning hints with no observable JVM execution (pinned
# ``rts/RtsFlags.c``: ``case 'G'`` generations and ``case 'A'``
# allocation-area size, both parsed by ``decodeSize``). T15892 carries
# ``+RTS -G1 -A32k -RTS`` as pure GC pressure (a strictness/pointer
# stress test with ignored stdout); upstream itself omits nonmoving
# ways there because ``-G1`` is unsupported by that collector, i.e.
# the flag is flavor-dependent tuning, not asserted semantics. This
# target has no GHC C-RTS heap generations or allocation area to
# tune (HotSpot owns collection, as SMP is inherent for ``-N2``), so
# these shapes are acknowledged and dropped exactly like ``-N2``.
# Anything the test could observe stays refused: RTS statistics
# (``-T``/``-t``/``-s``/``-S``), heap census (no ``.hp`` writer),
# caps (``-M``), scheduler hints (``-C``), and chunk controls
# (``-kc``/``-kb``). The observable stack controls are ``-K<size>``
# via ``-Dghcjvm.rts.stackLimit`` (see ``_K_SIZE_RE``) and, on the
# production packaged route only, ``-k``/``-ki`` forwarded verbatim
# to JarMain (see ``_INITIAL_STACK_RE``).
_GC_GENERATIONS_RE = re.compile(r"-G[0-9]+")
_GC_ALLOC_AREA_RE = re.compile(r"-A[0-9]+[tTgGmMkKwWbB]?")

# Stack-limit grammar (pinned ``rts/RtsFlags.c`` ``decodeSize`` suffix
# class, restricted to the byte units GHC accepts for ``-K``): plain
# bytes plus one optional ``B/b/K/k/M/m/G/g/T/t`` unit. Word units
# (``-A``'s ``w/W``) are not ``-K`` bytes and refuse. Slots are 8-byte
# words like the unpackaged ``--stack-limit`` lane
# (``run_conformance.py`` ``stack_slots_from_runtime_flags``): bytes
# ``// 8``, clamped up to ``>= 1`` slot, refusing ``-K0`` (zero bytes)
# and anything above a JVM int of slots fail-closed. The production
# launcher handles the -K0 sentinel itself, without a slot conversion.
_K_SIZE_RE = re.compile(r"-K([0-9]+)([BbKkMmGgTt])?")
_K_MULT = {None: 1, "B": 1, "b": 1, "K": 1024, "k": 1024,
           "M": 1024 * 1024, "m": 1024 * 1024,
           "G": 1024 ** 3, "g": 1024 ** 3,
           "T": 1024 ** 4, "t": 1024 ** 4}
_K_MAX_SLOTS = 2 ** 31 - 1


# Initial-stack grammar forwarded to JarMain on the production
# packaged route only (``keep_rts_terminator``): pinned
# ``-k<size>``/``-ki<size>`` with the JarMain ``RtsFlags.decodeSize``
# shape -- decimal digits plus one optional ``w/W/k/K/m/M/g/G``
# unit. The wrapper converts nothing (no int(), no range check):
# the token rides verbatim as its own closed ``+RTS ... -RTS``
# bracket, and JarMain's parser owns both the digit grammar and
# the [8, 16 MiB] initial-byte range, refusing out-of-range or
# overflowing sizes fail-closed there. Non-matching ``-k*`` shapes
# (bare ``-k``/``-ki``, chunk controls ``-kc``/``-kb``, junk
# suffixes, negatives, fractions) never match and keep the refusal
# below on every route, production included. GHCRTS ``-k``/``-ki``
# on production is acknowledged and dropped here instead: the
# variable reaches JarMain untouched in the child env and is parsed
# env-before-argv there, so a command-line ``-k`` still wins.
_INITIAL_STACK_RE = re.compile(r"-k(?:i)?[0-9]+[wWkKmMgG]?")


def _k_flag_slots(flag: str) -> int:
    """Map one GHC ``-K<size>`` flag to explicit-stack slots (8-byte words)."""
    match = _K_SIZE_RE.fullmatch(flag)
    if match is None:
        raise Refused(f"effective {flag} control is unsupported "
                      "by the packaged runtime")
    nbytes = int(match.group(1)) * _K_MULT[match.group(2)]
    if nbytes <= 0:
        raise Refused(f"effective {flag} control is unsupported "
                      "by the packaged runtime")
    slots = nbytes // 8
    if slots < 1:
        slots = 1
    if slots > _K_MAX_SLOTS:
        raise Refused(f"effective {flag} control is unsupported "
                      "by the packaged runtime")
    return slots


# Allocation-limit grace grammar (pinned ``rts/RtsFlags.c`` case 'x'/'q':
# ``allocLimitGrace = decodeSize(rts_argv[arg], 3, BLOCK_SIZE, HS_INT_MAX)
# / BLOCK_SIZE``; ``rts/Schedule.c`` then resets the counter to
# ``grace * BLOCK_SIZE`` on each trip -- attached form only, no separate
# value token, bare ``-xq`` decodes 0 and fails the minimum). Pinned
# ``BLOCK_SIZE`` is ``1 << BLOCK_SHIFT`` = 4096 bytes (``Constants.h``
# ``BLOCK_SHIFT 12``) and ``HS_INT_MAX`` is ``INT64_MAX`` on the 64-bit
# model, so the decoded byte count must lie in [4096, 2**63 - 1] and the
# effective grace is that count rounded DOWN to a whole block. Byte
# units plus ``w/W`` (one 8-byte word, valid here unlike ``-K``).
# Integer spellings only: fractional native spellings (``strtod``)
# refuse fail-closed rather than rounding silently. The packaged
# ``JarMain`` preflight validates
# ``-Dghcjvm.rts.allocLimitGrace=<block-rounded bytes>`` eagerly
# (the ``-K`` lane) and passes it into the owning scheduler, whose
# immutable grace is the counter reset on each trip; unset keeps the
# pinned native default ((100*1024)/BLOCK_SIZE blocks = 100k) on
# that packaged lane only (embedded schedulers keep 300k).
# Wrapper-only lane: a direct ``java -jar ... +RTS -xq<size>`` still
# refuses in ``RtsFlags.parse`` (no ``-x`` case), unlike this mapping.
_XQ_SIZE_RE = re.compile(r"-xq([0-9]+)([BbKkMmGgTtWw])?")
_XQ_MULT = {None: 1, "B": 1, "b": 1, "K": 1024, "k": 1024,
            "M": 1024 * 1024, "m": 1024 * 1024,
            "G": 1024 ** 3, "g": 1024 ** 3,
            "T": 1024 ** 4, "t": 1024 ** 4, "W": 8, "w": 8}
_XQ_BLOCK_BYTES = 4096
_XQ_MAX_BYTES = 2 ** 63 - 1


def _xq_flag_bytes(flag: str) -> int:
    """Map one GHC ``-xq<size>`` flag to block-rounded grace bytes."""
    match = _XQ_SIZE_RE.fullmatch(flag)
    if match is None:
        raise Refused(f"effective {flag} control is unsupported "
                      "by the packaged runtime")
    # Precheck length before int(): a multi-thousand-digit token
    # would otherwise raise a bare ValueError (the interpreter digit
    # cap) instead of this lane's Refused. Leading zeros carry no
    # magnitude, so strip them before the length bound (2**63-1 has
    # 19 digits; more significant digits overflow deterministically).
    digits = match.group(1).lstrip("0")
    if len(digits) > 19:
        raise Refused(f"effective {flag} control is unsupported "
                      "by the packaged runtime")
    nbytes = int(digits or "0") * _XQ_MULT[match.group(2)]
    if nbytes < _XQ_BLOCK_BYTES or nbytes > _XQ_MAX_BYTES:
        raise Refused(f"effective {flag} control is unsupported "
                      "by the packaged runtime")
    return (nbytes // _XQ_BLOCK_BYTES) * _XQ_BLOCK_BYTES


# Note [W304 malformed -H and eventlog-flush-interval]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pinned ``case 'H'``: bare ``-H`` is the auto heap suggestion
# (valid native, unsupported here -> plain Refused below);
# ``-H<size>`` runs ``decodeSize(arg, 2, BLOCK_SIZE, HS_WORD_MAX)``
# -- ``strtod`` number, one optional unit from tTgGmMkKwWbB,
# truncated to a word, range [4096, 2**64-1] on the 64-bit
# model -- and any parse/range failure is a native usage error
# (exit 1, rtsflags001). A well-formed in-range ``-H`` stays an
# unsupported control (exit-2 Refused): HotSpot owns the heap.
# ``--eventlog-flush-interval=<double>`` (T20006) is OPTION_SAFE
# with ``parseDouble`` full-consumption; a bad value is the
# native "bad value for --eventlog-flush-interval" usage error,
# a good one only sets the flush cadence of an eventlog this
# target never enables (no ``-l`` writer), so it is dropped
# exactly like ``-G``/``-A``/``-N2``.
_H_NUM_RE = re.compile(
    r"(-?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][+-]?[0-9]+)?)(.*)", re.DOTALL)
_H_UNITS = {"t": 1024 ** 4, "g": 1024 ** 3, "m": 1024 ** 2,
            "k": 1024, "w": 8, "b": 1}
_H_MIN_BYTES = 4096
_H_MAX_BYTES = 2 ** 64 - 1
_EVENTLOG_FLUSH_RE = re.compile(
    r"--eventlog-flush-interval="
    r"([+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][+-]?[0-9]+)?)")

# Note [W430 T17720 invalid interval values]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pinned ``case 'i'/'C'/'V'``: an attached value runs ``parseDouble``
# (``strtod`` full consumption, surrounding blanks skipped, ``errno``
# checked); any failure is ``errorBelch("bad value for -i")`` (resp.
# ``-C``/``-V``) plus ``errorUsage`` -- exit 1 (T17720a/b/c). Bare
# ``-i``/``-C``/``-V`` carry no value and stay valid. A well-formed
# value keeps the existing wrapper policy below (exit-2 Refused):
# this note only reclassifies the malformed spelling, never accepts
# the control.
#
# Shared defined intersection (wrapper == Java RTS, W433): optional
# ASCII space (``strtod`` ``isspace`` set) around an optional sign
# and either a decimal float (``[eE]`` exponent) or a C hex float
# (``0x`` significand, ``[pP]`` binary exponent optional). Java-only
# suffixes (``f``/``F``/``d``/``D``) are trailing junk, never valid,
# and a non-zero mantissa that underflows to zero/subnormal is an
# ``ERANGE`` failure (``1e-999``), not a silent 0. This intersection
# is deliberately narrower than pinned ``strtod`` in one documented
# product respect: values must be finite and non-negative, so the
# ``strtod``-valid spellings ``inf``/``nan`` and negative intervals
# are still ``bad value`` usage errors here (existing policy).
_ASCII_SPACE = " \t\n\r\v\f"
_DEC_INTERVAL_RE = re.compile(
    r"[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][+-]?[0-9]+)?")
_HEX_INTERVAL_RE = re.compile(
    r"[+-]?0[xX]((?:[0-9a-fA-F]+(?:\.[0-9a-fA-F]*)?|\.[0-9a-fA-F]+))"
    r"(?:[pP][+-]?[0-9]+)?")
_MIN_NORMAL = 2.2250738585072014e-308  # DBL_MIN


def _pinned_interval_value(payload: str) -> float | None:
    """Shared-intersection interval value, or None if bad (W430)."""
    text = payload.strip(_ASCII_SPACE)
    if not text:
        return None
    hex_match = _HEX_INTERVAL_RE.fullmatch(text)
    if hex_match is not None:
        significand = hex_match.group(1)
        try:
            value = float.fromhex(text)
        except (OverflowError, ValueError):
            return None
        nonzero = any(c in "123456789abcdefABCDEF" for c in significand)
    elif _DEC_INTERVAL_RE.fullmatch(text) is not None:
        mantissa = re.split(r"[eE]", text, maxsplit=1)[0]
        nonzero = any(c in "123456789" for c in mantissa)
        value = float(text)
    else:
        return None
    if not math.isfinite(value) or value < 0.0:
        return None
    # ERANGE underflow: a non-zero mantissa must not collapse into
    # the zero/subnormal range (a zero mantissa stays exact 0).
    if nonzero and abs(value) < _MIN_NORMAL:
        return None
    return value


def _pinned_interval_ok(payload: str) -> bool:
    """True iff the shared intersection accepts ``payload`` (W430)."""
    return _pinned_interval_value(payload) is not None


def _h_usage_error(flag: str) -> RtsUsageError | None:
    """Native decodeSize usage error for ``-H<size>``, or None if valid."""
    payload = flag[2:]
    if not payload:
        return None  # bare -H: valid native auto suggestion
    match = _H_NUM_RE.fullmatch(payload)
    if match is None:
        return RtsUsageError(f"error in RTS option {flag}: "
                             f"unable to parse number '{payload}'")
    num, rest = match.group(1), match.group(2)
    if rest:
        unit = _H_UNITS.get(rest[0].lower())
        if unit is None:
            return RtsUsageError(f"error in RTS option {flag}: "
                                 f"unknown unit suffix '{rest[0]}'")
    else:
        unit = 1
    try:
        value = Decimal(num) * unit
    except InvalidOperation:
        return RtsUsageError(f"error in RTS option {flag}: "
                             f"unable to parse number '{payload}'")
    if value.adjusted() > 30:
        nbytes = _H_MAX_BYTES + 1
    else:
        nbytes = int(value)
    if value < 0 or nbytes < _H_MIN_BYTES or nbytes > _H_MAX_BYTES:
        return RtsUsageError(
            f"error in RTS option {flag}: size outside allowed range "
            f"({_H_MIN_BYTES} - {_H_MAX_BYTES})")
    return None


def translate_rts_args(args: Sequence[str], *,
                       keep_rts_terminator: bool = False,
                       initial_stack_env_lane: bool = False,
                       ) -> tuple[list[str], list[str]]:
    """Map ``+RTS ... -RTS`` profiling controls onto JVM launch options.

    Returns ``(jvm_opts, prog_args)``. ``-p``/``-prof`` arms
    ``-Dghcjvm.rts.prof=true``, ``-xc`` arms ``-Dghcjvm.rts.xc=true``,
    ``-po PATH``/``-poPATH`` routes ``-Dghcjvm.rts.profOutput=PATH``
    (empty paths fail closed), ``-K<size>`` maps to
    ``-Dghcjvm.rts.stackLimit=<slots>`` (``_K_SIZE_RE`` bytes ``// 8``,
    at least one slot; at most one ``-K`` per invocation),
    ``-xq<size>`` maps to ``-Dghcjvm.rts.allocLimitGrace=<bytes>``
    (``_XQ_SIZE_RE``; decoded bytes in ``[4096, 2**63 - 1]`` rounded
    down to a 4096-byte block, exactly the pinned
    ``decodeSize(..., BLOCK_SIZE, HS_INT_MAX) / BLOCK_SIZE`` grace;
    at most one ``-xq`` per invocation). On the production route
    (``keep_rts_terminator``) a well-shaped ``-k<size>``/
    ``-ki<size>`` token is instead re-emitted verbatim as its own
    closed bracket for JarMain's parser (see ``_INITIAL_STACK_RE``);
    repeated tokens forward in order and JarMain applies the last.
    With ``initial_stack_env_lane`` (production GHCRTS) a matching
    token is acknowledged and dropped, because JarMain parses the
    inherited variable itself. Repeated ``-B`` tokens set
    the GC bell once. ``-N2``
    is acknowledged-and-dropped (SMP is inherent to the scheduler), as
    are the GC tuning hints ``-G<n>``/``-A<size>`` (HotSpot owns
    collection; see the ``_GC_GENERATIONS_RE``/``_GC_ALLOC_AREA_RE``
    note above). The bracket itself never reaches the program, so
    ``getArgs`` parity with the oracle (which strips ``+RTS``) holds.
    Anything else effective inside a bracket -- heap-census flags,
    heap limits (``-M``), statistics (``-t``/``-s``/``-S``/``-T``),
    scheduler hints (``-C``), chunk controls (``-kc``/``-kb``), any
    ``-k``/``-ki`` off the production packaged route, malformed
    ``-K`` (``-K-1``, ``-Kfoo``, duplicate ``-K``), legacy ``-K0``,
    unknown ``-p...`` tokens, other ``-N`` shapes, or stray tokens,
    and eventlog controls (``-l``/``-l<styles>`` such as ``-ls``: no
    ``.eventlog`` writer on this target) -- raises :class:`Refused`
    (never silent, never a crash). Bracket shapes follow pinned
    ``rts/RtsFlags.c``: EOF implicitly ends a bracket (a lone
    ``+RTS`` is an empty bracket), a lone ``-RTS`` is consumed,
    ``--RTS`` ends RTS parsing for good, and ``--`` inside a bracket
    ends it while passing through itself. Markers after ``--`` are
    ordinary arguments and pass through unchanged. Pure and
    unit-testable.

    Keep the terminator when JarMain parses the remaining arguments
    again. Otherwise a literal +RTS after --RTS reopens the bracket.
    Only this route can pass a zero stack limit to its own RTS parser.
    """
    jvm_opts: list[str] = []
    prog_args: list[str] = []
    argv = list(args)
    i, n = 0, len(argv)
    seen_k = False
    seen_xq = False
    seen_bell = False
    while i < n:
        tok = argv[i]
        i += 1
        if tok == "--":
            prog_args.extend(argv[i - 1:])
            break
        if tok != "+RTS":
            if tok == "--RTS":
                # Final terminator: everything after is a program arg.
                if keep_rts_terminator:
                    prog_args.append(tok)
                prog_args.extend(argv[i:])
                break
            if tok == "-RTS":
                # Lone -RTS toggles out of RTS mode; GHC consumes it.
                continue
            prog_args.append(tok)
            continue
        end = i
        while end < n and argv[end] not in ("-RTS", "--RTS", "--"):
            end += 1
        # EOF implicitly ends the bracket (pinned RtsFlags.c): a lone
        # +RTS is simply an empty RTS run, never an error.
        j = i
        while j < end:
            r = argv[j]
            j += 1
            if r in ("-p", "-prof"):
                jvm_opts.append("-Dghcjvm.rts.prof=true")
            elif r == "-xc":
                jvm_opts.append("-Dghcjvm.rts.xc=true")
            elif r == "-po":
                if j >= end or not argv[j]:
                    raise Refused("-po needs a non-empty path")
                jvm_opts.append("-Dghcjvm.rts.profOutput=" + argv[j])
                j += 1
            elif r.startswith("-po") and len(r) > 3:
                jvm_opts.append("-Dghcjvm.rts.profOutput=" + r[3:])
            elif r == "-N2":
                continue
            elif _GC_GENERATIONS_RE.fullmatch(r) is not None:
                continue
            elif _GC_ALLOC_AREA_RE.fullmatch(r) is not None:
                continue
            elif _K_SIZE_RE.fullmatch(r) is not None:
                if seen_k:
                    raise Refused("duplicate -K stack limit in one "
                                  "invocation; refusing")
                seen_k = True
                if keep_rts_terminator and r == "-K0":
                    # Note [Zero stack limit in a packaged program]
                    # JarMain parses this bracket before getArgs. GHC uses
                    # zero for no user limit. A blank property overrides
                    # any GHCRTS -K value with Abi.DEFAULT_STACK_LIMIT,
                    # preserving the host safety ceiling. A literal slot
                    # count of zero would reject before RtsFlags.parse.
                    jvm_opts.append("-Dghcjvm.rts.stackLimit=")
                    prog_args.extend(("+RTS", r, "-RTS"))
                else:
                    jvm_opts.append("-Dghcjvm.rts.stackLimit=" + str(_k_flag_slots(r)))
            elif _XQ_SIZE_RE.fullmatch(r) is not None:
                if seen_xq:
                    raise Refused("duplicate -xq allocation-limit grace "
                                  "in one invocation; refusing")
                seen_xq = True
                jvm_opts.append("-Dghcjvm.rts.allocLimitGrace="
                                + str(_xq_flag_bytes(r)))
            elif len(r) > 2 and r[0] == "-" and r[1] in "iCV":
                # See Note [W430 T17720 invalid interval values]:
                # malformed attached interval is the native exit-1
                # usage error; a well-formed one keeps the exit-2
                # unsupported-control policy of the branches below.
                if not _pinned_interval_ok(r[2:]):
                    raise RtsUsageError(f"bad value for -{r[1]}")
                raise Refused(f"effective {r} control is unsupported "
                              "by the packaged runtime")
            elif r == "-B":
                if not seen_bell:
                    seen_bell = True
                    jvm_opts.append("-Dghcjvm.rts.ringBell=true")
            elif r.startswith(("-T", "-B")) and len(r) > 2:
                # Pinned check_rest (#9839) rejects attached arguments,
                # including -BB. Separate -B tokens are idempotent.
                raise RtsUsageError(
                    f"flag {r[:2]} given an argument when none was expected: "
                    f"{r}")
            elif r.startswith("--eventlog-flush-interval="):
                match = _EVENTLOG_FLUSH_RE.fullmatch(r)
                if match is None or not math.isfinite(float(match.group(1))):
                    raise RtsUsageError(
                        "bad value for --eventlog-flush-interval")
                continue
            elif r.startswith("-H"):
                # Malformed/out-of-range -H<size> is a native usage
                # error (rtsflags001); a valid heap suggestion is
                # unsupported here (HotSpot owns the heap).
                usage = _h_usage_error(r)
                if usage is not None:
                    raise usage
                raise Refused(f"effective {r} control is unsupported "
                              "by the packaged runtime")
            elif _INITIAL_STACK_RE.fullmatch(r) is not None \
                    and keep_rts_terminator:
                # Production packaged route only: forward the real
                # flag, closed, at this token's position, so JarMain
                # parses it in pinned order (launch properties, then
                # GHCRTS, then argv) and a retained --RTS later in
                # prog_args still terminates parsing for good. The
                # synthetic close keeps EOF/`--`-terminated brackets
                # safe. No size conversion happens here.
                prog_args.extend(("+RTS", r, "-RTS"))
            elif _INITIAL_STACK_RE.fullmatch(r) is not None \
                    and initial_stack_env_lane:
                # Production GHCRTS: JarMain parses the inherited
                # variable itself (env before argv), so acknowledge
                # the token here and emit nothing -- no property, no
                # escaped bracket, env untouched.
                continue
            elif (r == "-k" or r.startswith("-k")
                    or r == "-C" or r.startswith("-C")
                    or r.startswith("-M")
                    or r in ("-t", "-s", "-S", "-T")
                    or r.startswith(("-t", "-s", "-S", "-T"))):
                raise Refused(f"effective {r} control is unsupported "
                              "by the packaged runtime")
            elif r == "+RTS":
                continue
            elif r == "-l" or r.startswith("-l"):
                raise Refused(f"eventlog control {r} has no JVM execution "
                              "(no .eventlog writer on this target); refusing")
            elif r in HEAP_CENSUS_RTS or r.startswith("-h"):
                raise Refused(f"heap-census {r} has no JVM execution; "
                              "refusing")
            elif r.startswith("-p"):
                raise Refused(f"unknown profiling option: {r}")
            elif r.startswith("-N"):
                raise Refused(f"capability {r} is not a JVM capability "
                              "request; refusing")
            else:
                if not r.startswith("-"):
                    raise Refused(f"unexpected RTS argument: {r}; refusing")
                raise Refused(f"effective {r} control is unsupported "
                              "by the packaged runtime")
        if end >= n:
            break
        if argv[end] == "--RTS":
            if keep_rts_terminator:
                prog_args.append(argv[end])
            prog_args.extend(argv[end + 1:])
            break
        if argv[end] == "--":
            prog_args.extend(argv[end:])
            break
        i = end + 1
    return jvm_opts, prog_args


# Note [W304 GHCRTS precedence]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pinned ``procRtsOpts`` order: ``-with-rtsopts`` first, then
# GHCRTS, then the command line -- later sources override
# earlier ones token for token. This wrapper cannot see the
# baked ``-with-rtsopts`` mode (the packaged RTS owns it), so
# it translates GHCRTS exactly like a bracket and lets the
# command line override it per launch property
# (:func:`_merge_rts_opts`): T12870g's ``GHCRTS=-G7`` runs
# (``-G`` dropped like a bracket ``-G``) instead of the old
# blanket refusal, while ``GHCRTS=-T`` still refuses. Bracket
# markers inside GHCRTS refuse fail-closed rather than being
# reinterpreted as program arguments. The variable itself is
# NOT stripped from the child environment: on the native
# oracle the guest still observes it via ``getEnvironment``.


def translate_ghcrts_args(env: Mapping[str, str], *,
                          production: bool = False) -> list[str]:
    """Map GHCRTS tokens onto JVM launch options (see Note above).

    On production, a well-shaped ``-k``/``-ki`` token is acknowledged
    without an option: the variable itself reaches JarMain, whose
    parser owns it (see ``_INITIAL_STACK_RE``). Malformed shapes
    still refuse here, and every ``-k`` shape refuses off production.
    """
    raw = env.get("GHCRTS", "")
    if not isinstance(raw, str) or not raw.strip():
        return []
    tokens = raw.split()
    if any(tok in ("+RTS", "-RTS", "--RTS", "--") for tok in tokens):
        raise Refused("GHCRTS bracket markers are unsupported "
                      "by the packaged runtime; refusing")
    opts, prog_args = translate_rts_args(
        ["+RTS", *tokens, "-RTS"], initial_stack_env_lane=production)
    if prog_args:
        raise Refused("GHCRTS tokens escaped their bracket; refusing")
    return opts


def _merge_rts_opts(base: Sequence[str],
                    override: Sequence[str]) -> list[str]:
    """Override launch properties win over earlier-source ones.

    Same-property replacement (``-Dname=value`` keyed on the
    property name) implements the pinned later-source-wins
    precedence across GHCRTS and the command line; order of
    the surviving options is otherwise preserved.
    """
    override_keys = {opt.split("=", 1)[0] for opt in override}
    merged = [opt for opt in base
              if opt.split("=", 1)[0] not in override_keys]
    merged.extend(override)
    return merged


def _rts_opts_for_invocation(env: Mapping[str, str],
                             program_args: Sequence[str],
                             *,
                             baked_policy: str | None = None,
                             ) -> tuple[list[str], list[str]]:
    """Validate GHCRTS first, then the command-line bracket.

    Pinned ``setupRtsFlags`` calls ``procRtsOpts`` on GHCRTS
    before scanning the command line, so a GHCRTS error (usage
    exit 1 or refusal exit 2) wins over any command-line RTS
    error even when the command line would later override the
    same property. Translating in that order preserves both
    the error precedence and the later-source-wins merge.

    A restrictive linked policy
    (``none``/``some``/``ignore``/``ignoreAll``) opts out of
    wrapper translation entirely. JarMain needs the original argv
    and GHCRTS to enforce the linked policy, including refusal.
    """
    if baked_policy in ("none", "some", "ignore", "ignoreAll"):
        return [], list(program_args)
    if baked_policy not in (None, "all"):
        raise Refused(f"unknown baked rtsopts policy {baked_policy!r}; refusing")
    production = env.get(BACKEND_DRIVER_ENV, "") == BACKEND_DRIVER_EXE_GHC
    ghcrts_opts = translate_ghcrts_args(env, production=production)
    cmdline_opts, rest = translate_rts_args(
        program_args, keep_rts_terminator=production)
    return _merge_rts_opts(ghcrts_opts, cmdline_opts), rest


# Wrapper-only launch knobs consumed from the raw env before execve and
# never meaningful to the guest program: the cross emulator selection
# (already resolved into argv[0]) and the target heap override (already
# spliced into the java argv). The guest must not observe them
# (getEnvironment parity); benign per-test variables set for pre_cmd
# recipes and the test itself (TEST_HC_OPTS, TEST_HC, GHCRTS channel,
# GHC_JVM_TEST_COMPILER/RUNTIME_PROFILE/VARIANT harness records, ...)
# forward unchanged per the pinned shared-helper contract.
#
# Note [Checked-C env never reaches the guest as a binding]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``GHC_JVM_CHECKED_C_BINDING`` is compiler-only: the production
# adapter derives it from the validated pinned index for exactly one
# compile (see commit 80373f509) and no guest -- production JAR,
# legacy JAR, or emulated ELF/PE -- may ever observe it, whatever
# ambient/hostile spelling (any case) arrived in the wrapper env.
# It therefore rides :data:`HARNESS_ONLY_NAMES` on every route.
# ``GHC_JVM_TEST_C_INDEX`` is different: it is the Nix-provisioned
# companions index the production RTS reads only when the guest
# program explicitly compiled a checked ``ccall``, so it must reach
# the validated production JAR guest (and only that guest). Every
# other route -- legacy JAR, native-cross variant, emulator -- takes
# the default, which strips it; :func:`main` opts in only after the
# exe-ghc production binding validated. No argv flag is added and no
# library is loaded by either variable here.
CHECKED_C_BINDING_ENV = "GHC_JVM_CHECKED_C_BINDING"
TEST_C_INDEX_ENV = "GHC_JVM_TEST_C_INDEX"
HARNESS_ONLY_NAMES = frozenset({EMULATOR_ENV, TARGET_JVM_HEAP_ENV,
                                CHECKED_C_BINDING_ENV})


def child_environment(env: Mapping[str, str],
                      *, production_jar: bool = False) -> dict[str, str]:
    """Preserve benign per-test variables; strip credentials and VM injection.

    The compiler-only checked-C binding is stripped on every route
    (any case spelling). The checked-C index is forwarded only when
    ``production_jar`` is set by :func:`main` for the validated
    exe-ghc JAR route; the default (every other caller and route,
    including the emulator lane) strips it fail-closed.
    """
    return {key: value for key, value in env.items()
            if not matches_deny(key, DEFAULT_DENY_PATTERNS)
            and key.upper() not in INJECTION_NAMES
            and key.upper() not in CREDENTIAL_NAMES
            and key.upper() not in HARNESS_ONLY_NAMES
            and (production_jar or key.upper() != TEST_C_INDEX_ENV)
            and not re.fullmatch(r"CARGO_REGISTRIES_.+_TOKEN", key.upper())
            and not key.upper().startswith(("DYLD_", "LD_"))}


def restore_python_signals() -> None:
    """The three stdlib restore_signals cases; no forwarding or new handlers."""
    for name in ("SIGPIPE", "SIGXFZ", "SIGXFSZ"):
        number = getattr(signal, name, None)
        if number is not None and signal.getsignal(number) == signal.SIG_IGN:
            signal.signal(number, signal.SIG_DFL)


def main(argv: Sequence[str] | None = None,
         environ: Mapping[str, str] | None = None) -> int:
    args = list(sys.argv[1:] if argv is None else argv)
    env = dict(os.environ if environ is None else environ)
    prog_name = "ghc-testsuite-target"
    try:
        if not args:
            raise Refused("usage: ghc_testsuite_target_wrapper.py TARGET [PROGRAM_ARG ...]")
        target, *program_args = args
        # Native errorBelch prefix: the invoked program's basename
        # (goldens T9839_01/rtsflags001 carry no directory).
        prog_name = Path(target).name or target
        # The file magic owns the route: JAR images keep the sandboxed
        # java -jar launch below; ELF/PE images are cross-native test
        # binaries and run under their emulator. Native-matching binaries
        # never reach this wrapper (the runner emits no wrapper command
        # for them), so every ELF/PE target here is emulated, never
        # executed directly.
        kind = detect_target_kind(target)
        if kind == "jar":
            check_variant_route(env)
            check_arguments(program_args, env)
            # See Note [W276 single-pass JAR scan]. The linked policy
            # determines who parses RTS flags. Defer ZIP errors until
            # after argument, sandbox and Java checks as before.
            production = (
                env.get(BACKEND_DRIVER_ENV, "") == BACKEND_DRIVER_EXE_GHC)
            scan_error: Refused | None = None
            baked_policy: str | None = None
            _text: str | None = None
            _state = "absent"
            marker_opts: list[str] = []
            try:
                _text, _state, marker_opts, baked_policy = _jar_scan(
                    target, want_manifest=True, want_marker=True,
                    want_baked_rts=production)
            except Refused as exc:
                scan_error = exc
            rts_opts, program_args = _rts_opts_for_invocation(
                env, program_args, baked_policy=baked_policy)
            profile = runtime_profile(env)
            java = resolve_java(env)
            if scan_error is not None:
                raise scan_error
            _require_manifest(_text, _state)
            # See Note [Checked-C env never reaches the guest as a
            # binding]: only this validated production JAR route may
            # forward the checked-C index value (exact env spelling
            # preserved; the binding is stripped inside regardless).
            # resolve_java above already proved this exact driver
            # word, and check_variant_route already refused every
            # native-cross variant, so a hostile ambient driver word
            # cannot reach this opt-in without the real binding.
            clean = child_environment(
                env,
                production_jar=(
                    env.get(BACKEND_DRIVER_ENV, "") == BACKEND_DRIVER_EXE_GHC
                    and env.get(VARIANT_ENV, "") not in NATIVE_BACKEND_VARIANTS))
            restore_python_signals()
            # Inherit fd 0/1/2, cwd and process group. Never spawn, pipe,
            # wait, normalize a status, select an entry, or add program
            # flags. The test JVM caps precede -jar and cannot be
            # replaced by program args (the heap rides target_heap:
            # -Xmx4g by default, explicit GHC_JVM_RUNNER_HEAP when set,
            # malformed values refused by target_heap); translated
            # profiling properties ride between the caps and -jar, and
            # JarMain consumes any retained RTS controls.
            exec_path = SANDBOX_EXEC
            exec_argv = [SANDBOX_EXEC, "-f", profile, str(java), target_heap(env),
                         "-XX:ActiveProcessorCount=4", *rts_opts,
                         *marker_opts,
                         "-jar", target, *program_args]
        else:
            # Cross-native route: no variant routing (the magic above is
            # the authority), no sandbox-exec profile (a Darwin JAR
            # profile cannot admit a guest ELF/PE), no RTS translation
            # (the real guest RTS consumes +RTS/GHCRTS itself). The
            # emulator inherits fd 0/1/2, cwd and the process group, so
            # the guest exit code and streams propagate exactly.
            check_native_arguments(program_args)
            emulator = resolve_emulator(target, kind, env)
            # Default child_environment: neither checked-C variable
            # reaches an emulated guest, whatever the ambient env says.
            clean = child_environment(env)
            restore_python_signals()
            exec_path = emulator
            exec_argv = [emulator, target, *program_args]
        os.execve(exec_path, exec_argv, clean)
    except RtsUsageError as exc:
        # Native RTS usage error (w304): <prog>: banner, exit 1.
        # The guest never runs; no UNSUPPORTED line.
        print(f"{prog_name}: {exc}", file=sys.stderr, flush=True)
        return 1
    except (Refused, OSError, UnicodeError, ValueError) as exc:
        # See Note [W254 pkg and banner compat] in
        # pixel_pkg_and_banner_compat: the UNSUPPORTED first line stays
        # byte-identical (existing triads pin it); usage-shaped
        # refusals additionally carry GHC's own Usage: trailer.
        print(format_wrapper_refusal(exc), file=sys.stderr, flush=True)
        suffix = wrapper_refusal_suffix(str(exc))
        if suffix is not None:
            print(suffix, file=sys.stderr, flush=True)
        return 2
    raise RuntimeError("execve returned without replacing the process")


if __name__ == "__main__":
    raise SystemExit(main())
