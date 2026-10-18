#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Exec the produced packaged target for the pinned upstream GHC testsuite.

Interface: ghc_testsuite_target_wrapper.py TARGET [PROGRAM_ARG ...]
GHC_JVM_TEST_COMPILER must name the selected installed native
bin/jvm-unknown-java25-ghc. Its libexec/ghc-jvm/jdk-home.txt alone selects
Java; neither PATH nor JAVA_HOME is a fallback. Extensionless -o targets work.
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
no user JVM options are accepted here. The current packaged path has no GHC RTS parser:
effective RTS controls and nonempty GHCRTS are refused, never silently removed
or presented to getArgs as if they had taken effect. Markers after '--' are
ordinary arguments in pinned rts/RtsFlags.c and pass through unchanged.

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
SANDBOX_EXEC = "/usr/bin/sandbox-exec"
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
    versions = [match.group(1) for line in _text(jdk / "release", 65536).splitlines()
                if (match := re.fullmatch(r'JAVA_VERSION="([^"\r\n]*)"', line))]
    if len(versions) != 1 or not re.fullmatch(r"25(?:\.[^\"\r\n]+)?", versions[0]):
        raise Refused("installed JDK release must name exactly Java major 25")
    return java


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
    for arg in args:
        if arg == "--":
            break
        if arg in ("+RTS", "-RTS", "--RTS"):
            raise Refused(f"effective {arg} control is unsupported by the packaged runtime")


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
        check_arguments(program_args, env)
        profile = runtime_profile(env)
        java = resolve_java(env)
        check_target(target)
        clean = child_environment(env)
        restore_python_signals()
        # Inherit fd 0/1/2, cwd and process group. Never spawn, pipe, wait,
        # normalize a status, select an entry, or add program flags. The fixed
        # test JVM caps precede -jar and cannot be replaced by program args.
        os.execve(SANDBOX_EXEC,
                  [SANDBOX_EXEC, "-f", profile, str(java), "-Xmx1g",
                   "-XX:ActiveProcessorCount=4", "-jar", target, *program_args],
                  clean)
    except (Refused, OSError, UnicodeError, ValueError) as exc:
        print(f"ghc-testsuite-target-wrapper: UNSUPPORTED: {exc}", file=sys.stderr)
        return 2
    raise RuntimeError("execve returned without replacing the process")


if __name__ == "__main__":
    raise SystemExit(main())
