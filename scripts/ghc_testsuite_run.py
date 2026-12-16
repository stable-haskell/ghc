#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Exec the pinned GHC harness in normal/opt/O2 ways with per-way defaults.

Run ONLY inside the existing admitted complete-tree resource controller:
  PINNED_PY -B scripts/ghc_testsuite_run.py --work-root ABS_EMPTY_OWNED_DIR
  PINNED_PY -B scripts/ghc_testsuite_run.py --work-root ABS_EMPTY_OWNED_DIR \
      --directory primops/should_run --only CmpInt16 --only CmpWord16 \
      --way O2 --target temurin-jar --threads 4

Required environment: GHC_JVM_TEST_COMPILER, GHC_JVM_TEST_COMPILER_PROFILE,
GHC_JVM_TEST_RUNTIME_PROFILE and GHC_JVM_NATIVE_PLAN_LEASED=1. The marker and
profile existence are prerequisites, NEVER evidence of actual admission.
The caller must bind all installed resources/tools/profile bytes and owned
paths, deny network, supervise the complete tree and enforce the existing
CPU60/RSS4GiB/process24/log32MiB/no-output120/600total+90cleanup-inside caps.
In particular compiler/native-oracle profiles need readable discovery cwd;
the compiler and guest profiles must cover the owned tmp/home paths below.

Ways: --way normal/opt/O2 selects the adapter default flag (-O0/-O1/-O2).
Targets: --target temurin-jar/graal-jar runs packaged JARs under the target
wrapper (both the --target-wrapper flag and the --config target_wrapper=
declaration, since the upstream driver wipes a bare --config declaration),
while ghc-ng-ncg/ghc-ng-llvm/temurin-ncg/temurin-llvm run native test
executables directly with no wrapper. The selection travels to the adapter
and wrapper via GHC_JVM_TEST_VARIANT. --threads (1..8, default 1) forwards
verbatim to the upstream driver.

This entry creates discovery/tmp/home, an unchanged upstream timeout copy
with only its pinned-Python shebang replaced, and run-request.json. It then
execs official runtests.py OUTSIDE the compiler/guest sandboxes. Without a
native lease request, the compiler adapter applies its caller-bound compiler
sandbox. With the exact leased installed native command, it execs trusted
orchestration directly under outer admission; generated stages retain their
product-owned policies. The target wrapper applies its guest sandbox once.
No pipeline, supervisor, native oracle, result normalizer or outcome counter
is implemented here. The harness exit/signal and raw streams pass through.

Default: cgrun003, normal, -O0, temurin-jar, 1 thread. Explicit
names/order/repeats go to --only; TEST_HC_OPTS/EXTRA_HC_OPTS stay present
for forwarding or explicit adapter refusal. No native common lint recipe or
package-db is claimed. Original all.T actions/options/goldens/normalizers
remain upstream-owned.
config.cleanup=False retains summary/JUnit/compiler/runtime/JAR artifacts
under work-root; the outer controller retains them before its own cleanup.
Upstream skip/failure/auxiliary/performance counters remain authoritative:
a requested name or setup skip is not an executed pass. In the first case,
the selected way executes and the extra upstream ways are skipped. The
separate 227-entry planning inventory is neither discovered accounting nor a
gate. Actual qualification of THIS maintained entry is UNRUN until leased.
"""
from __future__ import annotations

import argparse
from datetime import datetime, timezone
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import shlex
import stat
import subprocess
import sys
from dataclasses import dataclass
from types import ModuleType
from typing import Mapping, Sequence

PINNED_SOURCE = Path('/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source')
PINNED_REV = '2c2ebfa8a18a017f023d3681efc98e6731281abd'
PINNED_PYTHON = Path('/nix/store/5pfmiyh5lgmrmpw97xvhkrayazl79l2z-python3-3.12.14/bin/python3')
PYTHON_SHA256 = 'd5f14903a8b6e91546cb6928a1b92845ba30369ad37f87a7fd2297eefb457c44'
LEASE_SELECTOR = 'GHC_JVM_NATIVE_PLAN_LEASED'
# Note [Thin-entry helper pins track the checkout]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``plan_run`` binds every helper byte before any setup: a stale pin
# refuses the whole maintained entry (fail-closed), so each commit
# that changes a helper reconciles its pin here in the same commit
# (batch82 precedent). The config pin is unchanged; only the adapter
# pin moves here (sandbox/response-file lane), the other three ride.
HELPERS = {
    'scripts/ghc_testsuite_compiler_adapter.py': '575c03fa7367baadc7508024e1a9299f500a0386c35f932ff17630e66dddfdba',
    'scripts/ghc_testsuite_target_wrapper.py': '3351a424c3b5a2315acf5e3f26290ffe79d3efe839485d634fafe68958618cf3',
    'scripts/agent_env.py': '418a08836086a1900086d8a5bc62335aa51e0d36bee737139f9c3da7e7bd0d4c',
    'tests/ghc-testsuite/jvm-normal-config.py': '501bc4b99ffc6ea60adbb26e1c6fc40afaf91289b1055b015b7d3bb1d7a0ce65',
}
UPSTREAM = {
    'testsuite/driver/runtests.py': '213f99b423da6be1bee168e134ffdddd4e2185aef738d0b7240607ba8c670013',
    'testsuite/config/ghc': 'ebcd7e709f6efe0cf149d7fd36fa8a99f4aa3763fd3b28a4015b391c6582ed08',
    'testsuite/timeout/timeout.py': '937339b90141a3d0450ae4b86d49446c316f3a6d667693dee7d32431e5279d17',
    'testsuite/tests/codeGen/should_run/all.T': '27a623581b97cc2a8650293127ee76db78629b575c25d25b7a207b1e252b5352',
    'testsuite/tests/primops/should_run/all.T': 'fa26783a2e968ff3aaae431f99b5de9f9865863260ccb62461244526adccecac',
}
DIRECTORIES = ('codeGen/should_run', 'primops/should_run')


class Refused(ValueError):
    """Unsupported/missing setup; no test execution or pass is implied."""


@dataclass(frozen=True)
class RunPlan:
    work: Path
    discovery: Path
    source: Path
    timeout: bytes
    argv: tuple[str, ...]
    env: dict[str, str]
    bindings: dict[str, str]
    selected: tuple[str, ...]
    implementation: dict[str, str]
    installation: dict[str, str]
    way: str
    target: str
    threads: int
    default_flag: str
    wrapper_route: str


def sha_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open('rb') as stream:
        for block in iter(lambda: stream.read(1048576), b''):
            digest.update(block)
    return digest.hexdigest()


def implementation_state(repo: Path) -> dict[str, str]:
    """Bind the maintained invocation to its source commit and dirty source bytes."""
    try:
        head = subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=repo, text=True).strip()
        status = subprocess.check_output(['git', 'status', '--porcelain', '--untracked-files=all'], cwd=repo, text=True)
        relevant = []
        for line in status.splitlines():
            relative = line[3:]
            if relative.startswith(('scripts/ghc_testsuite_', 'tests/ghc-testsuite/',
                                    'jvm/compiler/', 'jvm/rts/',
                                    'frontend/', 'compiler/', 'native-hs/')):
                path = repo / relative
                relevant.append((relative, sha_file(path) if path.is_file() else 'UNKNOWN: dirty path is not a regular file'))
        payload = json.dumps({'head': head, 'workspace_status': status,
                              'relevant_dirty_files': relevant}, sort_keys=True).encode()
        return {'implementation_commit': head,
                'dirty_state': 'dirty' if status else 'clean',
                'source_fingerprint_sha256': hashlib.sha256(payload).hexdigest(),
                'dirty_source_files': json.dumps(relevant, sort_keys=True)}
    except (OSError, subprocess.CalledProcessError) as error:
        reason = f'UNKNOWN: cannot bind checkout state: {error}'
        return {'implementation_commit': reason, 'dirty_state': reason,
                'source_fingerprint_sha256': reason, 'dirty_source_files': '[]'}


def installation_state(target, environ: Mapping[str, str], repo: Path,
                       bindings: Mapping[str, str]) -> dict[str, str]:
    """Bind installed compiler inputs separately from the harness checkout."""
    if getattr(target, 'backend', 'jar') != 'jar':
        # Native-cross provenance: no JVM accepted-bindings manifest or JAR
        # components exist. Bind the probed compiler facts; every source
        # identity stays an honest UNKNOWN, never a pass.
        installed = {key: value for key, value in bindings.items()
                     if Path(key).is_absolute() and Path(key).is_relative_to(target.prefix)}
        return {'installed_implementation_commit': 'UNKNOWN: native-cross install carries no accepted source binding',
                'installed_source_tip': 'UNKNOWN: native-cross install carries no source tip',
                'accepted_bindings_path': '',
                'accepted_bindings_sha256': 'UNKNOWN: no JVM accepted-bindings manifest for native-cross',
                'dirty_state': 'UNKNOWN: install dirty state not retained',
                'prefix': str(target.prefix),
                'harness_variant': getattr(target, 'harness_variant', ''),
                'backend': getattr(target, 'backend', ''),
                'native_platform': getattr(target, 'platform', ''),
                'native_libdir': getattr(target, 'libdir', ''),
                'installed_component_bindings': {str(Path(key).relative_to(target.prefix)): value for key, value in installed.items()},
                'installed_components_sha256': hashlib.sha256(json.dumps(installed, sort_keys=True).encode()).hexdigest()}
    commit = 'UNKNOWN: no accepted installed source binding supplied'
    tip = 'UNKNOWN: no accepted manifest source tip'
    manifest_path = environ.get('GHC_JVM_TEST_ACCEPTED_BINDINGS', '')
    manifest_hash = 'UNKNOWN: accepted-bindings.json not retained for this invocation'
    dirty = 'UNKNOWN: install dirty state not retained'
    if manifest_path:
        path = Path(manifest_path)
        if path.is_file() and not path.is_symlink():
            try:
                manifest = json.loads(path.read_text())
                manifest_files = manifest.get('files', {})
                required = ('bin/jvm-unknown-java25-ghc-native', 'bin/jvm-unknown-java25-ghc',
                            'libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar', 'libexec/ghc-jvm/jvm/ghc-jvm-rts.jar',
                            'libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend', 'libexec/ghc-jvm/module-envelope',
                            'libexec/ghc-jvm/metadata-planner', 'libexec/ghc-jvm/supervisor',
                            'share/ghc-jvm/boot-archive.jar')
                actual = {str(Path(key).relative_to(target.prefix)): value for key, value in bindings.items()
                          if Path(key).is_absolute() and Path(key).is_relative_to(target.prefix)}
                components_match = all(
                    path in manifest_files and path in actual
                    and re.fullmatch(r'[0-9a-f]{64}', str(actual[path]))
                    and manifest_files[path] == actual[path] for path in required)
                if Path(manifest.get('prefix', '')).resolve() == target.prefix.resolve() and components_match:
                    tip = str(manifest.get('source_tip', tip))
                    manifest_hash = sha_file(path)
                    dirty = str(manifest.get('dirty_state', dirty))
                elif Path(manifest.get('prefix', '')).resolve() != target.prefix.resolve():
                    manifest_hash = 'UNKNOWN: accepted manifest prefix does not match selected target'
                else:
                    manifest_hash = 'UNKNOWN: accepted manifest component hashes do not match installed bytes'
            except (OSError, json.JSONDecodeError):
                manifest_hash = 'UNKNOWN: accepted manifest could not be read'
        else:
            manifest_hash = 'UNKNOWN: accepted manifest path is missing or a symlink'
    if not manifest_hash.startswith('UNKNOWN:'):
        try:
            commit = subprocess.check_output(['git', 'rev-parse', '--verify', tip + '^{commit}'], cwd=repo, text=True, stderr=subprocess.DEVNULL).strip()
        except (OSError, subprocess.CalledProcessError):
            commit = f'UNKNOWN: installed source tip cannot be resolved ({tip})'
    installed = {key: value for key, value in bindings.items()
                 if Path(key).is_absolute() and Path(key).is_relative_to(target.prefix)}
    relative_installed = {str(Path(key).relative_to(target.prefix)): value for key, value in installed.items()}
    return {'installed_implementation_commit': commit, 'installed_source_tip': tip,
            'accepted_bindings_path': str(Path(manifest_path).resolve()) if manifest_path else '',
            'accepted_bindings_sha256': manifest_hash, 'dirty_state': dirty,
            'prefix': str(target.prefix), 'installed_component_bindings': relative_installed,
            'installed_components_sha256': hashlib.sha256(json.dumps(installed, sort_keys=True).encode()).hexdigest()}


# Note [B3 Observed-command single pass]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The retained-command check located the adapter script with four
# scans (``tokens.count`` + ``tokens.index`` over the token list and
# ``command.count`` + ``command.index`` over the raw string).  The
# fold below locates it in one pass per view: a single enumeration
# records every adapter-equal token position, and two C-speed
# ``str.find`` probes (first hit, then any second non-overlapping
# hit) replace the ``count``/``index`` pair over the raw string.
# ``find``/``count`` agree on non-overlapping occurrences, so the
# missing/ambiguous refusal fires on exactly the same inputs, and the
# recorded ``first`` index is the same value ``command.index`` used to
# return.  The shell-operator token check likewise reuses one
# module-level compiled pattern instead of recompiling per token.
_SHELL_OPERATOR_RE = re.compile(r'[<>;&|()]+')


def observed_compiler_arguments(command: str, adapter: str) -> tuple[str, ...]:
    """Inspect one retained upstream printed command; never execute shell text.

    This is bounded to the printed compiler-command grammar, not a general
    shell parser or proof of execution. A sole trailing stdin redirect may
    have no displayed filename (upstream prints ``-O2< `` for stdin=None).
    Quoted/escaped angle brackets are never silently stripped; ambiguous
    shell syntax refuses. Callers retain their exact flag/order assertions.
    """
    if not isinstance(command, str) or not 0 < len(command) <= 65536 \
            or not isinstance(adapter, str) or not adapter \
            or any(c in command for c in '\0\r\n'):
        raise Refused('unsupported observed compiler command')
    lexer = shlex.shlex(command, posix=True, punctuation_chars='<>;&|()')
    lexer.whitespace_split = True
    lexer.commenters = ''
    tokens = list(lexer)
    # See Note [B3 Observed-command single pass]: one enumeration
    # replaces the ``count`` + ``index`` pair over the token list.
    adapter_positions = [i for i, tok in enumerate(tokens) if tok == adapter]
    # ... and two ``find`` probes replace ``command.count`` +
    # ``command.index`` over the raw string (same non-overlapping
    # occurrence semantics; ``first`` is the old ``index`` value).
    first = command.find(adapter)
    if len(adapter_positions) != 1 or first < 0 \
            or command.find(adapter, first + len(adapter)) != -1:
        raise Refused('missing/ambiguous observed adapter')
    arguments = tokens[adapter_positions[0] + 1:]
    # shlex removes quote provenance from a standalone quoted '<'. Confirm
    # actual unquoted punctuation before treating any token as redirection.
    angles, quote, escaped = [], None, False
    for index, char in enumerate(command):
        if escaped:
            escaped = False
        elif char == '\\' and quote != "'":
            escaped = True
        elif char in '$`' and quote != "'":
            raise Refused('shell expansion in observed command is unsupported')
        elif quote is not None:
            if char == quote:
                quote = None
        elif char in "'\"":
            quote = char
        elif char == '#':
            raise Refused('shell comments in observed command are unsupported')
        elif char in '*?[]{}~':
            raise Refused('shell word expansion in observed command is unsupported')
        elif char in '<>':
            angles.append((index, char))
    operators = [(i, token) for i, token in enumerate(arguments)
                 if _SHELL_OPERATOR_RE.fullmatch(token)]
    if not operators:
        if angles:
            raise Refused('redirection outside observed compiler arguments')
        return tuple(arguments)
    if len(operators) != 1 or operators[0][1] != '<' \
            or len(angles) != 1 or angles[0][1] != '<' \
            or angles[0][0] < first + len(adapter):
        raise Refused('unsupported/ambiguous observed shell operator')
    index = operators[0][0]
    target = arguments[index + 1:]
    if target and (len(target) != 1 or target[0].startswith('-')):
        raise Refused('unsupported observed input redirect')
    return tuple(arguments[:index])


def canonical_path(raw: str, label: str) -> Path:
    path = Path(raw)
    if not raw or not path.is_absolute() or any(c in raw for c in '\0\r\n"\\'):
        raise Refused(f'{label}: need a safe absolute canonical path')
    if path.resolve(strict=True) != path:
        raise Refused(f'{label}: symlink/noncanonical path refused')
    return path


def validate_threads(raw: object) -> int:
    """Accept one upstream driver thread count (1..8); refuse the rest."""
    if isinstance(raw, bool) or not isinstance(raw, int) or not 1 <= raw <= 8:
        raise Refused('--threads needs one integer 1..8')
    return raw


def scrub_python_env(env: dict[str, str]) -> dict[str, str]:
    """Drop every ``PYTHON*`` variable (any case) from the driver env.

    The official ``runtests.py`` process is execve'd with this env, so
    no ambient Python startup/module-injection variable may ride
    along: scrubbing only the exact-case ``PYTHONPATH``/``PYTHONHOME``
    left ``PYTHONSTARTUP``, ``PYTHONBREAKPOINT``, ``PYTHONINSPECT``
    and case variants in force.  ``GHCRTS`` is deliberately *not*
    scrubbed here: it is a semantic channel the target wrapper
    refuses downstream (jar route) or the guest RTS consumes
    (native route), never executed by this entry.
    """
    return {key: value for key, value in env.items()
            if not key.upper().startswith('PYTHON')}


def wrapper_channel_argv(use_wrapper: bool, python: Path, wrapper: Path) -> list[str]:
    """Driver argv fragment carrying the managed-target launcher, or [].

    Jar backends forward the identical wrapper command through BOTH the
    --target-wrapper flag (the effective channel: the upstream driver wipes
    a bare --config declaration) and the --config target_wrapper=
    declaration (the config-channel record). Native-cross variants carry
    neither: their test executables run directly.
    """
    if not use_wrapper:
        return []
    command = shlex.join([str(python), '-B', str(wrapper)])
    return ['--target-wrapper', command, '--config', 'target_wrapper=' + command]


def owned_empty_work(raw: str) -> Path:
    # Upstream embeds its derived testdir in double-quoted /bin/sh commands
    # and Python format strings. Canonical filesystem paths alone do not
    # prevent shell expansion or format placeholders at that later boundary.
    # Keep spaces (which the upstream suite tests), but no shell/format syntax.
    if re.fullmatch(r'[A-Za-z0-9 /._+-]+', raw) is None:
        raise Refused('--work-root contains unsupported upstream shell/format characters')
    work = canonical_path(raw, '--work-root')
    info = work.stat()
    if not stat.S_ISDIR(info.st_mode) or info.st_uid != os.geteuid() \
            or info.st_mode & 0o077 or any(work.iterdir()):
        raise Refused('--work-root must be an empty caller-owned private directory')
    return work


def bound_profile(raw: str, label: str, work: Path) -> Path:
    path = canonical_path(raw, label)
    if not path.is_file() or path.stat().st_uid != os.geteuid() or path.is_relative_to(work):
        raise Refused(f'{label}: need a caller-owned profile outside writable work-root')
    return path


def load_helper(path: Path, name: str) -> ModuleType:
    spec = importlib.util.spec_from_file_location(name, path)
    if spec is None or spec.loader is None:
        raise Refused(f'cannot load bound helper: {path}')
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def plan_run(args: argparse.Namespace, environ: Mapping[str, str],
             repo: Path | None = None) -> RunPlan:
    """Read-only validation/argv construction; no directory creation or exec."""
    if sys.platform != 'darwin' or environ.get(LEASE_SELECTOR) != '1':
        raise Refused('need Darwin and the existing admitted-controller prerequisite; marker is not proof')
    if args.directory not in DIRECTORIES:
        raise Refused('unsupported upstream discovery directory')
    if Path(sys.executable).resolve(strict=True) != PINNED_PYTHON.resolve(strict=True) \
            or sha_file(PINNED_PYTHON) != PYTHON_SHA256:
        raise Refused('run this entry with the exact pinned Python')
    work = owned_empty_work(args.work_root)
    compiler_profile = bound_profile(environ.get('GHC_JVM_TEST_COMPILER_PROFILE', ''),
                                     'GHC_JVM_TEST_COMPILER_PROFILE', work)
    runtime_profile = bound_profile(environ.get('GHC_JVM_TEST_RUNTIME_PROFILE', ''),
                                    'GHC_JVM_TEST_RUNTIME_PROFILE', work)
    root = (Path(__file__).resolve().parents[1] if repo is None else repo)
    bindings = {}
    for base, expected in ((root, HELPERS), (PINNED_SOURCE, UPSTREAM)):
        for relative, wanted in expected.items():
            path = base / relative
            if sha_file(path) != wanted:
                raise Refused(f'bound source/helper mismatch: {path}')
            bindings[str(path)] = wanted
    bindings[str(PINNED_PYTHON)] = PYTHON_SHA256
    # The checked wrapper imports this module by name. Bind that import as
    # well, rather than inheriting a different cached/PYTHONPATH module.
    load_helper(root / 'scripts/agent_env.py', 'agent_env')
    adapter = load_helper(root / 'scripts/ghc_testsuite_compiler_adapter.py', 'ghc_jvm_run_adapter')
    wrapper = load_helper(root / 'scripts/ghc_testsuite_target_wrapper.py', 'ghc_jvm_run_wrapper')
    if args.target not in adapter.HARNESS_VARIANTS:
        raise Refused('--target needs one harness variant: %s'
                      % ', '.join(sorted(adapter.HARNESS_VARIANTS)))
    way = adapter.parse_way(args.way)
    threads = validate_threads(args.threads)
    variant = args.target
    default_flag = adapter.HARNESS_WAYS[way]
    use_wrapper = adapter.needs_target_wrapper_for_variant(variant)
    wrapper_route = 'jar-wrapper' if use_wrapper else 'direct-native'
    # Bind the requested variant exactly: a caller-supplied variant variable
    # must never route the adapter at a different install than recorded.
    target = adapter.load_target({**environ, adapter.VARIANT_ENV: variant})
    if target.compiler.is_relative_to(work):
        raise Refused('installed compiler/resources must be outside writable work-root')
    selected = tuple(args.only or ['cgrun003'])
    if not all(re.fullmatch(r'[A-Za-z0-9][A-Za-z0-9_.-]*', name) for name in selected):
        raise Refused('--only requires an upstream test name, never a path or option')
    # No catalogue/text screen: unknown names, unsupported actions/options and
    # ways remain official harness failures/skips, never fabricated admission.
    source = PINNED_SOURCE / 'testsuite/tests' / args.directory
    discovery = work / 'discovery'
    config = root / 'tests/ghc-testsuite/jvm-normal-config.py'
    timeout = (PINNED_SOURCE / 'testsuite/timeout/timeout.py').read_bytes()
    timeout = ('#!' + str(PINNED_PYTHON) + '\n').encode('ascii') + timeout.split(b'\n', 1)[1]
    argv = [str(PINNED_PYTHON), '-B', '-u', str(PINNED_SOURCE / 'testsuite/driver/runtests.py'),
            '--top', str(PINNED_SOURCE / 'testsuite'), '--config-file', str(config),
            '--rootdir', 'cases', '--way', way, '--threads', str(threads)]
    for name in selected:
        argv += ['--only', name]
    # Note [Why both wrapper channels]: upstream testsuite/driver/runtests.py
    # applies --config via setattr but then unconditionally assigns
    # config.target_wrapper = args.target_wrapper (the flag defaults to
    # None), so a bare --config target_wrapper=... declaration is wiped
    # before any test runs. Jar backends therefore forward the identical
    # command through BOTH channels (see wrapper_channel_argv), exactly like
    # scripts/run_upstream_runtests.py. Native-cross variants carry neither.
    argv += wrapper_channel_argv(use_wrapper, PINNED_PYTHON,
                                 root / 'scripts/ghc_testsuite_target_wrapper.py')
    argv += ['--config', 'timeout_prog=' + str(work / 'timeout'),
             '-e', 'config.timeout=120', '-e', 'config.cleanup=False',
             '--summary-file', str(work / 'summary.txt'), '--junit', str(work / 'junit.xml'),
             '--metrics-file', str(work / 'metrics.txt'), '--verbose', '3']
    # Preserve semantic test channels (including GHCRTS for wrapper refusal),
    # while preventing Python startup/module injection into the official tool.
    clean = scrub_python_env(wrapper.child_environment(environ))
    clean.update(HOME=str(work / 'home'), TMPDIR=str(work / 'tmp'))
    clean['GHC_JVM_TEST_COMPILER'] = str(target.compiler)
    clean['GHC_JVM_TEST_COMPILER_PROFILE'] = str(compiler_profile)
    clean['GHC_JVM_TEST_RUNTIME_PROFILE'] = str(runtime_profile)
    clean[adapter.VARIANT_ENV] = variant
    if getattr(target, 'backend', 'jar') != 'jar':
        # Native-cross installs have no JVM boot index, JDK record, or JAR
        # components: bind the compiler/profile bytes plus the probed facts.
        for path in [compiler_profile, runtime_profile, target.compiler]:
            bindings[str(path)] = sha_file(path)
    else:
        for path in [compiler_profile, runtime_profile, target.compiler,
                     target.prefix / 'share/ghc-jvm/bootlib.index.json',
                     target.prefix / 'libexec/ghc-jvm/jdk-home.txt', target.java_home / 'release']:
            bindings[str(path)] = sha_file(path)
        for relative in ('bin/jvm-unknown-java25-ghc-native',
                         'libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar',
                         'libexec/ghc-jvm/jvm/ghc-jvm-rts.jar',
                         'libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend',
                         'libexec/ghc-jvm/module-envelope', 'libexec/ghc-jvm/metadata-planner',
                         'libexec/ghc-jvm/supervisor', 'share/ghc-jvm/boot-archive.jar'):
            path = target.prefix / relative
            bindings[str(path)] = sha_file(path) if path.is_file() else 'UNKNOWN: missing installed component ' + relative
    implementation = implementation_state(root)
    installation = installation_state(target, environ, root, bindings)
    return RunPlan(work, discovery, source, timeout, tuple(argv), clean, bindings, selected,
                   implementation, installation, way, variant, threads, default_flag,
                   wrapper_route)


def materialize(plan: RunPlan) -> None:
    """Create only the qualified empty owned subtree; retain everything."""
    # Refuse reuse/races before any setup. Exclusive mkdir/open below never
    # overwrite prior evidence. The caller controls access to this private root.
    owned_empty_work(str(plan.work))
    for path in [plan.discovery, plan.work / 'tmp', plan.work / 'home']:
        path.mkdir(mode=0o700)
    (plan.discovery / 'cases').symlink_to(plan.source, target_is_directory=True)
    with (plan.work / 'timeout').open('xb') as stream:
        stream.write(plan.timeout)
    (plan.work / 'timeout').chmod(0o700)
    profile_bindings = {
        'compiler': plan.bindings.get(plan.env['GHC_JVM_TEST_COMPILER_PROFILE'], 'UNKNOWN: compiler profile hash missing'),
        'runtime': plan.bindings.get(plan.env['GHC_JVM_TEST_RUNTIME_PROFILE'], 'UNKNOWN: runtime profile hash missing')}
    requested_flags = [plan.default_flag]
    for key in ('TEST_HC_OPTS', 'EXTRA_HC_OPTS'):
        requested_flags.extend(shlex.split(plan.env.get(key, '')))
    suite_name = str(plan.source.relative_to(PINNED_SOURCE / 'testsuite/tests'))
    selection_material = {'upstream_revision': PINNED_REV, 'suite': suite_name,
                          'tests': list(plan.selected), 'way': plan.way,
                          'target': plan.target, 'threads': plan.threads,
                          'wrapper_route': plan.wrapper_route,
                          'all_t_sha256': plan.bindings[str(plan.source / 'all.T')],
                          'profile_bindings': profile_bindings, 'requested_flags': requested_flags}
    selection_id = hashlib.sha256(json.dumps(selection_material, sort_keys=True).encode()).hexdigest() if all(
        re.fullmatch(r'[0-9a-f]{64}', value) for value in profile_bindings.values()) else 'UNKNOWN: profile bytes not fully bound'
    profile_bundle_sha = hashlib.sha256(json.dumps(profile_bindings, sort_keys=True).encode()).hexdigest() if all(
        re.fullmatch(r'[0-9a-f]{64}', value) for value in profile_bindings.values()) else 'UNKNOWN: profile bytes not bound'
    named_selection = {'name': 'ghc-testsuite:' + suite_name + ':' + ','.join(plan.selected) + ':' + plan.way + ':' + plan.target,
                       'id': selection_id, **selection_material,
                       'members': []}
    for name in plan.selected:
        member = {'test': name, 'way': plan.way, 'requested_flags': requested_flags,
                  'profile_content_sha256': profile_bundle_sha}
        member['id'] = hashlib.sha256(json.dumps({'selection_id': selection_id, **member}, sort_keys=True).encode()).hexdigest() if selection_id.startswith('UNKNOWN:') is False else selection_id
        named_selection['members'].append(member)
    request = {'request_only_not_outcome': True,
               'attempt_started_at_utc': datetime.now(timezone.utc).isoformat(),
               'ghc_source': str(PINNED_SOURCE),
               'ghc_revision': PINNED_REV,
               'recipe': ('JVM64/Java25' if plan.wrapper_route == 'jar-wrapper' else 'native-cross')
                         + ' ' + plan.target + ' ' + plan.way
                         + '; supplied common/per-test options preserved; actual argv authoritative',
               'adapter_default_optimization': plan.default_flag,
               'way': plan.way, 'target': plan.target, 'threads': plan.threads,
               'wrapper_route': plan.wrapper_route,
               'selected_requests': plan.selected, 'cwd': str(plan.discovery),
               'selected_directory': suite_name, 'upstream_all_t_sha256': plan.bindings[str(plan.source / 'all.T')],
               'implementation': plan.implementation,
               'installation_provenance': plan.installation,
               'installed_implementation_commit': plan.installation['installed_implementation_commit'],
               'installed_dirty_state': plan.installation['dirty_state'],
               'profile_bindings': profile_bindings,
               'named_selection': named_selection,
               'profile_paths': {'compiler': plan.env['GHC_JVM_TEST_COMPILER_PROFILE'],
                                 'runtime': plan.env['GHC_JVM_TEST_RUNTIME_PROFILE']},
               'requested_flags': requested_flags,
               'discovery_source': str(plan.source), 'argv': plan.argv,
               'source_tool_profile_sha256': plan.bindings,
               'timeout_sha256': hashlib.sha256(plan.timeout).hexdigest(),
               'admission': 'outer caller must prove; environment marker is not proof',
               'retention': 'cleanup=False; preserve summary/JUnit/raw outputs/JAR before outer cleanup',
               'accounting': 'official counters authoritative; skipped/unknown/auxiliary not passes'}
    with (plan.work / 'run-request.json').open('x', encoding='utf-8') as stream:
        json.dump(request, stream, indent=2)
        stream.write('\n')


WAY_CHOICES = ('normal', 'opt', 'O2')
TARGET_CHOICES = ('temurin-jar', 'graal-jar', 'ghc-ng-ncg', 'ghc-ng-llvm',
                  'temurin-ncg', 'temurin-llvm')


def parser() -> argparse.ArgumentParser:
    result = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    result.add_argument('--work-root', required=True, help='existing empty canonical private owned output directory')
    result.add_argument('--directory', choices=DIRECTORIES, default=DIRECTORIES[0])
    result.add_argument('--only', action='append', help='exact upstream test name; repeated requests preserved')
    result.add_argument('--way', choices=WAY_CHOICES, default='normal',
                        help='upstream way to run (default: normal; opt is -O1, O2 is -O2)')
    result.add_argument('--target', choices=TARGET_CHOICES, default='temurin-jar',
                        help='harness variant (default: temurin-jar; jar backends run under '
                             'the target wrapper, ghc-ng-*/temurin-ncg/temurin-llvm run native '
                             'test executables directly)')
    result.add_argument('--threads', type=int, default=1,
                        help='upstream driver threads 1..8 (default: 1)')
    return result


def main(argv: Sequence[str] | None = None, environ: Mapping[str, str] | None = None) -> int:
    args = parser().parse_args(argv)
    try:
        plan = plan_run(args, os.environ if environ is None else environ)
        materialize(plan)
        os.chdir(plan.discovery)
        # No subprocess/wait/status rewriting. Same process/FDs become the
        # trusted official controller, outside both child sandbox boundaries.
        os.execve(str(PINNED_PYTHON), list(plan.argv), plan.env)
        raise Refused('exec unexpectedly returned')
    except (Refused, OSError, ValueError) as error:
        print(f'ghc-testsuite-run: SETUP REFUSED: {error}', file=sys.stderr)
        return 2


if __name__ == '__main__':
    raise SystemExit(main())
