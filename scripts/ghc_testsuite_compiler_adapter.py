#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Thin compiler/config seam for the exact pinned upstream GHC harness.

Initial profile: JVM64/Java25, normal compile_and_run, compiler_always_flags
['-O0']. This is a target-specific recipe, NOT the native mk/test.mk lint
recipe. Supplied flags are never discarded: supported options are passed to
the installed native CLI; all others refuse before exec. --make denotes that
CLI's existing fresh whole-source/module load and link, not native object
generation. Exact -O0/-O1/-O2 preserve their order and repeats, so original
per-test options follow the explicit default -O0. O2 forwarding is source
support; activation requires the selected native cohort's original-source
native/JAR qualification. No O2 compatibility result is implied here.
Exact -v0 and -dcore-lint/-dstg-lint/-dcmm-lint reach the qualified native CLI
unchanged. The lint options check GHC's producer/oracle-native
stages; Cmm lint does not validate JVM lowering. -c, package queries, other
diagnostics and RTS flags remain unsupported. There is no quiet-output filter
or alternate compiler pipeline; the default recipe remains normal/-O0.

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

No executable is run by queries or configuration. Python here is a development
test tool and is not an installed production compilation dependency.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import shlex
import signal
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import Mapping

PINNED_SOURCE = Path('/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source')
PINNED_REV = '2c2ebfa8a18a017f023d3681efc98e6731281abd'
GHC_CONFIG_SHA256 = 'ebcd7e709f6efe0cf149d7fd36fa8a99f4aa3763fd3b28a4015b391c6582ed08'
COMPILER_ENV = 'GHC_JVM_TEST_COMPILER'
PROFILE_ENV = 'GHC_JVM_TEST_COMPILER_PROFILE'
LEASE_ENV = 'GHC_JVM_NATIVE_PLAN_LEASED'
INSTALLED_COMMAND_ENV = 'GHC_JVM_DEMO_CMD'
COMPILER_NAME = 'jvm-unknown-java25-ghc'
SANDBOX = '/usr/bin/sandbox-exec'
MAX_METADATA = 1048576
TARGET = 'jvm-unknown-java25'


class AdapterError(ValueError):
    """Unsupported invocation or missing/incompatible setup; never a pass."""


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


def load_target(environ: Mapping[str, str]) -> InstalledTarget:
    """Read-only structural/byte binding, not a runtime or install receipt."""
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
    return InstalledTarget(compiler, prefix, java_home, '9.14', _sha_file(compiler),
                           hashlib.sha256(raw).hexdigest(), versions[0],
                           vendor, variant)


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


def query(option: str, target: InstalledTarget) -> str:
    if option == '--numeric-version':
        return target.ghc_version + '\n'
    if option == '--version':
        return (f'GHC-JVM testsuite adapter, matching frontend GHC {target.ghc_version}; '
                f'target {TARGET}; initial normal/O0 recipe\n')
    if option == '--info':
        # GHC-style string pairs, deliberately not host ghc-config.hs output.
        fields = [('Project version', target.ghc_version), ('target platform string', TARGET),
                  ('target os string', 'java'), ('target arch string', 'jvm'),
                  ('target word size in bits', '64'), ('Have native code generator', 'NO'),
                  ('Have interpreter', 'NO'), ('target has RTS linker', 'NO'),
                  ('cross compiling', 'YES'), ('JSTG ABI', 'jstg-2.2-draft'),
                  ('JDK declared version', target.java_version),
                ('JDK implementor', target.jdk_vendor),
                ('JVM variant', target.jdk_variant),
                  ('Compiler SHA256', target.compiler_sha256),
                  ('Boot index SHA256', target.index_sha256),
                  ('Testsuite recipe', 'initial JVM normal -O0; not native lint recipe')]
        return '[' + ','.join('(' + json.dumps(k) + ',' + json.dumps(v) + ')'
                              for k, v in fields) + ']\n'
    raise AdapterError(f'unsupported target query {option!r}; no host package/libdir fallback')


def compile_arguments(argv: list[str]) -> list[str]:
    """Translate structural link mode only; never drop an explicit GHC flag.

    Exact spelling allowlist only: the four hiefile-cluster spellings
    (the typecheck-only spelling, the two IDE-info spellings, and the
    HIE-dump spelling) ride verbatim to the installed native CLI --
    the pinned real-GHC frontend validates them loudly (typecheck-only
    success with no documents, ``.hie`` files written and validated).
    Deliberately no generic namespace escape: spelling variants such
    as ``-dcore-lint=yes`` or ``-ddump-simpl`` still refuse here (see
    ``test_lint_spelling_variants_are_not_a_generic_ghc_argument_escape``),
    exactly like the pre-existing ``-dcore-lint``/``-v0`` exact entries.
    """
    forwarded, sources = [], []
    output, make_seen, opt_seen = None, False, False
    index = 0
    while index < len(argv):
        arg = argv[index]
        if arg == '--make':
            if make_seen:
                raise AdapterError('duplicate --make')
            make_seen = True  # native CLI always performs the real whole-source link
        elif arg == '-o':
            index += 1
            if output is not None or index == len(argv) or not argv[index] \
                    or argv[index].startswith('-'):
                raise AdapterError('need one nonempty -o output path')
            output = argv[index]
            forwarded.extend([arg, output])
        elif arg in ('-O0', '-O1', '-O2'):
            opt_seen = True
            forwarded.append(arg)  # preserve order: per-test levels follow default -O0
        elif arg in ('-v0', '-dcore-lint', '-dstg-lint', '-dcmm-lint'):
            forwarded.append(arg)  # exact native options, including order/repeats
        elif arg in ('-fno-code', '-fwrite-ide-info',
                     '-fvalidate-ide-info', '-ddump-hie'):
            forwarded.append(arg)  # exact hiefile spellings; real GHC validates
        elif arg.startswith('-'):
            raise AdapterError(f'unsupported compiler flag {arg!r}; not dropped or translated')
        elif arg.endswith('.hs') and not any(c in arg for c in '\0\r\n'):
            sources.append(arg)
            forwarded.append(arg)
        else:
            raise AdapterError(f'unsupported source/input {arg!r}; initial .hs link profile only')
        index += 1
    if len(sources) != 1 or output is None:
        raise AdapterError('initial link profile needs exactly one .hs source and explicit -o output')
    if any(c in output for c in '\0\r\n'):
        raise AdapterError('invalid output path')
    return forwarded if opt_seen else ['-O0', *forwarded]


def compiler_environment(environ: Mapping[str, str], target: InstalledTarget) -> dict[str, str]:
    # Keep benign per-test variables, while reusing the maintained credential
    # deny rules. Also close JVM/native-loader/RTS injection and resource overrides.
    from agent_env import DEFAULT_DENY_PATTERNS, deliberately_excluded, matches_deny
    excluded = {'JAVA_TOOL_OPTIONS', 'JDK_JAVA_OPTIONS', '_JAVA_OPTIONS', 'JAVA_OPTIONS',
                'JDK_ALTERNATE_VM', 'JRE_HOME', '_JAVA_SR_SIGNUM', '_JAVA_LAUNCHER_DEBUG', 'CLASSPATH',
                'GHCRTS', 'GHC_PACKAGE_PATH', 'PYTHONPATH', 'PYTHONHOME', 'LD_PRELOAD',
                'LD_LIBRARY_PATH', 'GHC_JVM_PROFILE', 'GHC_JVM_HOME', 'JAVA_HOME'}
    credentials = {'NIX_CONFIG', 'NIX_REMOTE', 'NPM_TOKEN', 'CARGO_REGISTRY_TOKEN'}
    result = {k: v for k, v in environ.items()
              if not matches_deny(k, DEFAULT_DENY_PATTERNS) and not deliberately_excluded(k.upper())
              and k.upper() not in excluded and k.upper() not in credentials
              and not re.fullmatch(r'CARGO_REGISTRIES_.+_TOKEN', k.upper())
              and not k.upper().startswith(('DYLD_', 'LD_', 'GHC_JVM_TEST_'))}
    result.update(GHC_JVM_HOME=str(target.prefix), JAVA_HOME=str(target.java_home),
                  GHC_ENVIRONMENT='-')
    return result


def compiler_exec(environ: Mapping[str, str], target: InstalledTarget,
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


def main(argv: list[str] | None = None, environ: Mapping[str, str] | None = None) -> int:
    args = list(sys.argv[1:] if argv is None else argv)
    env = dict(os.environ if environ is None else environ)
    try:
        if not args:
            raise AdapterError('need a target query or .hs link invocation')
        target = load_target(env)
        if len(args) == 1 and args[0].startswith('--') and args[0] != '--make':
            sys.stdout.write(query(args[0], target))
            return 0
        forwarded = compile_arguments(args)
        profile = _absolute(env.get(PROFILE_ENV, ''), PROFILE_ENV)
        if not profile.is_file():
            raise AdapterError('compiler sandbox profile is unavailable')
        # Existence is not profile admission. Root binds profile bytes and the
        # owned test root before launch. Exec preserves stdin/stdout/stderr,
        # exit and signal behavior; upstream timeout + outer guard own cleanup.
        clean = compiler_environment(env, target)
        executable, prefix = compiler_exec(env, target, profile)
        restore_python_signals()
        os.execve(executable, [*prefix, *forwarded], clean)
        raise AdapterError('exec unexpectedly returned')
    except (AdapterError, OSError, UnicodeError, json.JSONDecodeError, RecursionError) as error:
        print(f'ghc-testsuite compiler adapter: {error}', file=sys.stderr)
        return 2


def common_flags(namespace: dict, environ: Mapping[str, str]) -> list[str]:
    """Preserve order/repeats in one supplied channel, never expand it twice.

    mk/test.mk's ghc_compiler_always_flags is already TEST_HC_OPTS with
    EXTRA_HC_OPTS expanded. There is no safe token-deduplication rule: repeated
    options may be intentional. Mixed nonempty channels therefore refuse as
    ambiguous instead of silently dropping or repeating supplied options.
    """
    supplied = namespace.get('ghc_compiler_always_flags', '')
    if not isinstance(supplied, str):
        raise AdapterError('ghc_compiler_always_flags must be a string')
    channels = [text for text in (supplied, environ.get('TEST_HC_OPTS', ''),
                                  environ.get('EXTRA_HC_OPTS', '')) if text.strip()]
    if len(channels) > 1:
        raise AdapterError('ambiguous expanded common flags; supply one of '
                           'ghc_compiler_always_flags, TEST_HC_OPTS or EXTRA_HC_OPTS exactly once')
    return ['-O0', *(shlex.split(channels[0]) if channels else [])]


def configure_harness(namespace: dict, adapter: Path, environ: Mapping[str, str],
                      argv: list[str]) -> None:
    """Configure official runtests.py; no compiler/SMP/way capability probes."""
    target = load_target(environ)
    config = namespace['config']
    for index, arg in enumerate(argv):
        if arg == '--way' and (index + 1 == len(argv) or argv[index + 1] != 'normal') \
                or arg.startswith('--way=') and arg != '--way=normal':
            raise AdapterError('initial JVM harness configuration supports only --way=normal')
    flags = common_flags(namespace, environ)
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
    config.have_vanilla = True  # unprofiled JVM mode; not native vanilla .a libraries
    config.libdir = ''  # no invented GHC target package database/libdir
    namespace.update(ghc_compiler_always_flags=shlex.join(flags),
                     ghc_with_native_codegen=False, ghc_with_dynamic_rts=False,
                     windows=False, darwin=False)
    # Record the selected JVM vendor variant (temurin/graal/host-jdk) for
    # matrix attribution. Provenance only; no harness behavior branches on it.
    namespace['ghc_jvm_jdk_variant'] = target.jdk_variant
    upstream = PINNED_SOURCE / 'testsuite/config/ghc'
    raw = _read(upstream)
    if hashlib.sha256(raw).hexdigest() != GHC_CONFIG_SHA256:
        raise AdapterError('pinned upstream config/ghc hash mismatch')
    # Keep its way definitions/classes for unchanged all.T evaluation. Only
    # normal is selected; unsupported explicit --way requests refused above.
    exec(compile(raw, str(upstream), 'exec'), namespace)
    # testlib.simple_build joins this list into a shell command without
    # quoting. Keep each supplied token intact until the adapter can refuse
    # it; a single '-O1 -O0' must never turn into two accepted options.
    config.compiler_always_flags = [shlex.quote(token) for token in flags]
    config.compile_ways, config.run_ways, config.cmdline_ways = ['normal'], ['normal'], ['normal']
    config.compiler = shlex.join([sys.executable, '-B', str(adapter.resolve(strict=True))])
    namespace['get_compiler_info'] = lambda: config  # never call upstream host probes
    namespace['ghc_jvm_installed_target'] = target


if __name__ == '__main__':
    raise SystemExit(main())
