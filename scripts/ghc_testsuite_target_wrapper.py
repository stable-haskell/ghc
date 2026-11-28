#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Exec the produced packaged target for the pinned upstream GHC testsuite.

Interface: ghc_testsuite_target_wrapper.py TARGET [PROGRAM_ARG ...]
GHC_JVM_TEST_COMPILER must name the selected installed native
bin/jvm-unknown-java25-ghc. Its libexec/ghc-jvm/jdk-home.txt alone selects
Java; neither PATH nor JAVA_HOME is a fallback. Extensionless -o targets work.
GHC_JVM_TEST_VARIANT, when set to a native-cross key (ghc-ng-*/temurin-ncg/
temurin-llvm), refuses here: native test executables run directly, never as
java -jar. ways (normal/opt/O2) need no run-time switch: the compile-time
optimization level is already baked into the packaged JAR.
The recorded JDK may be a Temurin 25 or a GraalVM 25 build: either
satisfies the Java-major-25 binding below, and the install record alone
selects which one backs a run. jdk_variant labels that choice for
reporting ('temurin', 'graal', otherwise 'host-jdk') and never admits
or refuses a JDK. Native cross targets need no JVM launch and stay
outside this wrapper by design.
GHC_JVM_TEST_RUNTIME_PROFILE must name an absolute caller-owned runtime.sb.
The current supported host is Darwin: exec sandbox-exec -f PROFILE Java
-Xmx1g -XX:ActiveProcessorCount=4 -jar TARGET once, with no unsandboxed
fallback or dynamically generated profile.

Pinned GHC 2c2ebfa8a18a017f023d3681efc98e6731281abd, testlib.py
simple_run/runCmd: the driver prefixes this wrapper to the target command,
provides stdin (or EOF), captures stdout/stderr, and checks the exit status.
This boundary does not capture, decode, join or rewrite those streams/arguments.
execve preserves cwd, PID, process group and the eventual Java status/signal.

The packaged JarMain records/validates entry and runMainIO and uses the normal
explicit-stack/Loader/shutdown path. Reexec performs its existing genuine exec
for -Xrs. The adapter supplies the fixed 1GiB heap and four-processor test caps;
no user JVM options are accepted here. Profiling RTS controls are honored, not refused: ``+RTS -p`` arms the
headed ``.prof`` cost-centre report, ``+RTS -xc`` arms exception
backtraces, and ``-po PATH`` routes the report (all mapped onto
``-Dghcjvm.rts.*`` launch properties); ``-N2`` is acknowledged (SMP is
inherent to the scheduler) and dropped. The consumed bracket never
reaches the program, so ``getArgs`` parity with the oracle holds. Every
other effective RTS control -- heap-census flags (no ``.hp`` writer on
this target), unknown ``-p...`` tokens, other ``-N`` shapes, stray
tokens, unterminated brackets -- and nonempty GHCRTS are refused, never
silently removed or presented to getArgs as if they had taken effect.
Markers after '--' are ordinary arguments in pinned rts/RtsFlags.c and
pass through unchanged.

This is a development-harness adapter, not a supervisor or resource admission.
An outer owned lease/sandbox and upstream timeout must bound CPU/RSS, wall time,
processes, output and filesystem/network access. Static install/ZIP checks below
do not qualify executable Java, compiler/RTS provenance or runtime equivalence.
"""
from __future__ import annotations

import os
from pathlib import Path
import re
import signal
import sys
from typing import Mapping, Sequence
import zipfile

from agent_env import DEFAULT_DENY_PATTERNS, matches_deny

COMPILER_ENV = "GHC_JVM_TEST_COMPILER"
COMPILER_NAME = "jvm-unknown-java25-ghc"
PROFILE_ENV = "GHC_JVM_TEST_RUNTIME_PROFILE"
VARIANT_ENV = "GHC_JVM_TEST_VARIANT"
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


def _text(path: Path, limit: int) -> str:
    with path.open("rb") as stream:
        raw = stream.read(limit + 1)
    if len(raw) > limit:
        raise Refused(f"oversized install metadata: {path}")
    return raw.decode("utf-8", errors="strict")


def _executable(path: Path) -> None:
    if not path.is_file() or not os.access(path, os.X_OK):
        raise Refused(f"missing executable: {path}")


def resolve_java(env: Mapping[str, str]) -> Path:
    """Read the selected install's JDK binding; no subprocess/version probe."""
    raw = env.get(COMPILER_ENV, "")
    if not raw or "\0" in raw or not Path(raw).is_absolute():
        raise Refused(f"{COMPILER_ENV} must be an absolute installed compiler path")
    compiler = Path(raw).resolve(strict=True)
    if compiler.name != COMPILER_NAME or compiler.parent.name != "bin":
        raise Refused(f"{COMPILER_ENV} must name installed bin/{COMPILER_NAME}")
    _executable(compiler)
    with compiler.open("rb") as stream:
        magic = stream.read(5)
    if not (magic[:4] in (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf")
            or magic == b"\x7fELF\x02"):
        raise Refused("selected compiler is not a native 64-bit executable")
    record = compiler.parent.parent / "libexec/ghc-jvm/jdk-home.txt"
    home = _text(record, 8192).strip()
    if not home or any(c in home for c in "\0\r\n") or not Path(home).is_absolute():
        raise Refused("installed jdk-home.txt must contain one absolute JDK home")
    jdk = Path(home).resolve(strict=True)
    java = jdk / "bin/java"
    _executable(java)
    release = _text(jdk / "release", 65536)
    versions = [match.group(1) for line in release.splitlines()
                if (match := re.fullmatch(r'JAVA_VERSION="([^"\r\n]*)"', line))]
    if len(versions) != 1 or not re.fullmatch(r"25(?:\.[^\"\r\n]+)?", versions[0]):
        raise Refused("installed JDK release must name exactly Java major 25")
    return java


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


def check_target(target: str) -> None:
    """Require this exact file's packaged entry, not an inferred sibling JAR."""
    if not target or "\0" in target or not Path(target).is_file():
        raise Refused("target must be the existing produced packaged JAR")
    try:
        with zipfile.ZipFile(target) as jar:
            names = jar.namelist()
            manifest = "META-INF/MANIFEST.MF"
            if names.count(manifest) != 1:
                raise Refused("target must have exactly one JAR manifest")
            info = jar.getinfo(manifest)
            if info.file_size > 16384:
                raise Refused("oversized target JAR manifest")
            text = jar.read(info).decode("utf-8", errors="strict")
    except (OSError, KeyError, zipfile.BadZipFile, RuntimeError, UnicodeError) as exc:
        raise Refused("target is not a readable packaged JAR") from exc
    # Only the main manifest section governs java -jar. Accept normal manifest
    # folding, but refuse duplicate launch attributes rather than pick one.
    attributes: dict[str, str] = {}
    unfolded = re.sub(r"\r?\n ", "", text).splitlines()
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


def check_arguments(args: Sequence[str], env: Mapping[str, str]) -> None:
    if env.get("GHCRTS", ""):
        raise Refused("nonempty GHCRTS is unsupported by the packaged runtime")
    for arg in args:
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


def translate_rts_args(args: Sequence[str]) -> tuple[list[str], list[str]]:
    """Map ``+RTS ... -RTS`` profiling controls onto JVM launch options.

    Returns ``(jvm_opts, prog_args)``. ``-p``/``-prof`` arms
    ``-Dghcjvm.rts.prof=true``, ``-xc`` arms ``-Dghcjvm.rts.xc=true``,
    ``-po PATH``/``-poPATH`` routes ``-Dghcjvm.rts.profOutput=PATH``
    (empty paths fail closed), and ``-N2`` is acknowledged-and-dropped
    (SMP is inherent to the scheduler). The bracket itself never reaches
    the program, so ``getArgs`` parity with the oracle (which strips
    ``+RTS``) holds. Anything else effective inside a bracket --
    heap-census flags, unknown ``-p...`` tokens, other ``-N`` shapes,
    stray tokens, or an unterminated bracket -- raises :class:`Refused`
    (never silent, never a crash). A lone ``-RTS`` outside a bracket
    likewise refuses. Markers after ``--`` are ordinary arguments in
    pinned ``rts/RtsFlags.c`` and pass through unchanged. Pure and
    unit-testable.
    """
    jvm_opts: list[str] = []
    prog_args: list[str] = []
    argv = list(args)
    i, n = 0, len(argv)
    while i < n:
        tok = argv[i]
        i += 1
        if tok == "--":
            prog_args.extend(argv[i - 1:])
            break
        if tok != "+RTS":
            if tok in ("-RTS", "--RTS"):
                raise Refused(f"effective {tok} control is unsupported "
                              "by the packaged runtime")
            prog_args.append(tok)
            continue
        end = i
        while end < n and argv[end] not in ("-RTS", "--"):
            end += 1
        if end >= n or argv[end] != "-RTS":
            raise Refused("unterminated +RTS bracket; refusing")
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
            elif r in HEAP_CENSUS_RTS or r.startswith("-h"):
                raise Refused(f"heap-census {r} has no JVM execution; "
                              "refusing")
            elif r.startswith("-p"):
                raise Refused(f"unknown profiling option: {r}")
            elif r.startswith("-N"):
                raise Refused(f"capability {r} is not a JVM capability "
                              "request; refusing")
            else:
                raise Refused(f"effective {r} control is unsupported "
                              "by the packaged runtime")
        i = end + 1
    return jvm_opts, prog_args


def child_environment(env: Mapping[str, str]) -> dict[str, str]:
    """Preserve benign per-test variables; strip credentials and VM injection."""
    return {key: value for key, value in env.items()
            if not matches_deny(key, DEFAULT_DENY_PATTERNS)
            and key.upper() not in INJECTION_NAMES
            and key.upper() not in CREDENTIAL_NAMES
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
    try:
        if not args:
            raise Refused("usage: ghc_testsuite_target_wrapper.py TARGET [PROGRAM_ARG ...]")
        target, *program_args = args
        check_variant_route(env)
        check_arguments(program_args, env)
        rts_opts, program_args = translate_rts_args(program_args)
        profile = runtime_profile(env)
        java = resolve_java(env)
        check_target(target)
        clean = child_environment(env)
        restore_python_signals()
        # Inherit fd 0/1/2, cwd and process group. Never spawn, pipe, wait,
        # normalize a status, select an entry, or add program flags. The fixed
        # test JVM caps precede -jar and cannot be replaced by program args;
        # translated profiling properties ride between the caps and -jar, and
        # the consumed +RTS bracket never reaches the program.
        os.execve(SANDBOX_EXEC,
                  [SANDBOX_EXEC, "-f", profile, str(java), "-Xmx1g",
                   "-XX:ActiveProcessorCount=4", *rts_opts,
                   "-jar", target, *program_args],
                  clean)
    except (Refused, OSError, UnicodeError, ValueError) as exc:
        print(f"ghc-testsuite-target-wrapper: UNSUPPORTED: {exc}", file=sys.stderr)
        return 2
    raise RuntimeError("execve returned without replacing the process")


if __name__ == "__main__":
    raise SystemExit(main())
