#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Official pinned cgrun003(normal), through the installed JVM compiler.

This is one selected declaration from the 227-declaration planning pool, not
227 executions. The unchanged all.T adds g1; --way normal executes normal and
reports g1 skipped. A setup skip is NOT qualification. The actual smoke remains
UNRUN until an existing admitted complete-tree controller runs this selector.
It compares the fresh program with upstream's protected 42-LF golden; it does
not claim a fresh native-GHC oracle, native-plan selection or broad compatibility.

The trusted official harness stays outside the guest sandbox. For the exact
leased installed native compiler, its adapter execs the trusted orchestration
binary directly under outer admission; generated frontend stages retain their
product-owned policies. The target wrapper still execs Java under its
caller-bound guest sandbox.
Required GHC_JVM_TEST_COMPILER, GHC_JVM_TEST_COMPILER_PROFILE and
GHC_JVM_TEST_RUNTIME_PROFILE select the same installation and immutable profiles.
GHC_JVM_NATIVE_PLAN_LEASED=1 is a prerequisite request, never admission proof.
The outer controller still owes fresh resources, one-heavy ownership, all owned
process groups (including upstream timeout's groups), caps and terminal cleanup.

Use the real upstream timeout.py SECONDS CMD protocol, with only its shebang
bound to pinned Python. Retain raw harness/compile/run streams, summary, JUnit,
original source and produced extensionless JAR before owned scratch cleanup,
including on RED. Never normalize program output or substitute GNU timeout,
host GHC capabilities, cached programs, manual workers or another compiler path.
"""
from __future__ import annotations

import ast
from datetime import datetime, timezone
import hashlib
import importlib.util
import json
import os
import re
import shlex
import shutil
import sys
import subprocess
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
PINNED_PYTHON = Path('/nix/store/5pfmiyh5lgmrmpw97xvhkrayazl79l2z-python3-3.12.14/bin/python3')
UPSTREAM = Path('/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite')
REVISION = '2c2ebfa8a18a017f023d3681efc98e6731281abd'
SELECTED, PLANNING_POOL = 'cgrun003', 227
HARNESS_WALL = 390
EXPECTED_STDOUT = b'42\n'
PROFILE_NAMES = ('GHC_JVM_TEST_COMPILER_PROFILE', 'GHC_JVM_TEST_RUNTIME_PROFILE')
OPTION_NAMES = ('TEST_HC_OPTS', 'EXTRA_HC_OPTS')
PINS = {
    'driver/runtests.py': '213f99b423da6be1bee168e134ffdddd4e2185aef738d0b7240607ba8c670013',
    'driver/testlib.py': 'ba83a689126863f477556fb9570852518af756204d71410ff875884960bcf5b6',
    'driver/testglobals.py': 'a229c78f29f9d76c17bf18093cb4412e08eefce71490461a1c87fb960c5b6f55',
    'driver/junit.py': 'e0c9d5ae84a864bd4bfb2c28b06a1f32f2e5e6c96bad8e44d270c95d27af4b07',
    'config/ghc': 'ebcd7e709f6efe0cf149d7fd36fa8a99f4aa3763fd3b28a4015b391c6582ed08',
    'timeout/timeout.py': '937339b90141a3d0450ae4b86d49446c316f3a6d667693dee7d32431e5279d17',
    'tests/codeGen/should_run/all.T': '27a623581b97cc2a8650293127ee76db78629b575c25d25b7a207b1e252b5352',
    'tests/codeGen/should_run/cgrun003.hs': '834eeb271912e92e4c018eb8d6e3467f93b497016878193ad8fec3db6224e02e',
    'tests/codeGen/should_run/cgrun003.stdout': '084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0',
}
ADAPTER_PATH = ROOT / 'scripts/ghc_testsuite_compiler_adapter.py'
CONFIG_PATH = ROOT / 'tests/ghc-testsuite/jvm-normal-config.py'
WRAPPER_PATH = ROOT / 'scripts/ghc_testsuite_target_wrapper.py'
ADAPTER_PINS = {
    ADAPTER_PATH: 'b6b6dcb6ab90f638f683d3de92206200226a045fac51c52b9beaa1d017cc9ff0',
    CONFIG_PATH: '501bc4b99ffc6ea60adbb26e1c6fc40afaf91289b1055b015b7d3bb1d7a0ce65',
    WRAPPER_PATH: '56b8a39a9e071baa9a85065d5fe48e3bb36cb680f69d112f3c5a4cffd6d2ffcc',
}


def _load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec and spec.loader
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


common = _load('native_helpers_for_official_smoke', ROOT / 'tests/e2e/test_native_fp_negate_pipeline.py')
adapter = _load('compiler_for_official_smoke', ADAPTER_PATH)
wrapper = _load('target_for_official_smoke', WRAPPER_PATH)
demo = common.demo


class SmokeFailure(ValueError):
    def __init__(self, phase, detail):
        self.phase = phase
        super().__init__(f'{phase}: {detail}')


def _safe_shell_path(path):
    """Upstream uses double-quoted cd plus cmd.format before /bin/sh -c."""
    value = str(path)
    if not Path(value).is_absolute() or not re.fullmatch(r'[A-Za-z0-9 /._+\-]+', value):
        raise SmokeFailure('setup', 'path is outside the upstream shell/format-safe grammar')
    return value


def _required(environ):
    marker = environ.get('GHC_JVM_NATIVE_PLAN_LEASED')
    if marker is None:
        raise unittest.SkipTest('NOT ACCEPTANCE: requires an existing admitted one-heavy controller')
    if marker != '1':
        raise SmokeFailure('setup', 'GHC_JVM_NATIVE_PLAN_LEASED must be exactly1; it is not admission proof')
    for key in ('GHC_JVM_TEST_COMPILER', *PROFILE_NAMES):
        if not environ.get(key):
            raise SmokeFailure('setup', f'missing caller-bound {key}')


def _profile(raw):
    path = Path(raw)
    if (not path.is_absolute() or path.is_symlink() or not path.is_file()
            or path.resolve(strict=True) != path or path.stat().st_uid != os.getuid()):
        raise SmokeFailure('setup', 'profile must be an absolute canonical caller-owned regular file')
    return path


def _ledger_provenance(environ, target, profiles, installed_files):
    """Bind future official evidence to harness source, profiles and installed inputs."""
    relevant = ('jvm/compiler', 'jvm/rts', 'frontend', 'compiler', 'scripts/ghc_testsuite_*',
                'tests/ghc-testsuite', 'tests/e2e/test_ghc_testsuite_*', 'native-hs')
    try:
        head = subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=ROOT, text=True).strip()
        status = subprocess.check_output(['git', 'status', '--porcelain', '--untracked-files=all'], cwd=ROOT, text=True)
        diff = subprocess.check_output(['git', 'diff', '--binary', 'HEAD', '--', *relevant], cwd=ROOT)
        untracked = subprocess.check_output(['git', 'ls-files', '--others', '--exclude-standard', '--', *relevant], cwd=ROOT, text=True).splitlines()
        untracked_hashes = {name: common._file_binding(ROOT / name)['sha256'] for name in untracked if (ROOT / name).is_file()}
        fingerprint = hashlib.sha256(json.dumps({'head': head, 'status': status,
            'diff_sha256': common._sha(diff), 'untracked': untracked_hashes}, sort_keys=True).encode()).hexdigest()
        harness = {'harness_source_commit': head, 'harness_dirty_state': 'dirty' if status else 'clean',
                   'harness_source_fingerprint': fingerprint, 'dirty_untracked_source_hashes': untracked_hashes}
    except (OSError, subprocess.CalledProcessError) as error:
        harness = {'harness_source_commit': f'UNKNOWN: git unavailable ({error})',
                   'harness_dirty_state': 'UNKNOWN: git unavailable',
                   'harness_source_fingerprint': 'UNKNOWN: source fingerprint unavailable'}
    source_tip = environ.get('GHC_JVM_TEST_INSTALL_SOURCE_COMMIT', '')
    accepted_path = environ.get('GHC_JVM_TEST_ACCEPTED_BINDINGS', '')
    manifest_sha = 'UNKNOWN: accepted install manifest not provided'
    install_commit = 'UNKNOWN: installed product source commit not provided'
    install_dirty = 'UNKNOWN: installed build-tree dirty state not retained'
    if accepted_path:
        manifest_path = Path(accepted_path)
        if manifest_path.is_file() and not manifest_path.is_symlink():
            manifest = json.loads(manifest_path.read_text())
            actual_installed = {str(k).removeprefix('installed:'): (v.get('sha256') if isinstance(v, dict) else v)
                                for k, v in installed_files.items() if str(k).startswith('installed:')}
            manifest_files = manifest.get('files', {})
            files_match = bool(actual_installed and actual_installed == manifest_files)
            if Path(manifest.get('prefix', '')).resolve() == target.prefix.resolve() and files_match:
                manifest_sha = common._sha(manifest_path.read_bytes())
                source_tip = manifest.get('source_tip', '')
                install_dirty = manifest.get('dirty_state', install_dirty)
                try:
                    install_commit = subprocess.check_output(['git', 'rev-parse', '--verify', str(source_tip) + '^{commit}'], cwd=ROOT, text=True, stderr=subprocess.DEVNULL).strip()
                except (OSError, subprocess.CalledProcessError):
                    install_commit = f'UNKNOWN: cannot resolve installed source tip {source_tip!r}'
            elif Path(manifest.get('prefix', '')).resolve() != target.prefix.resolve():
                manifest_sha = 'UNKNOWN: accepted manifest prefix does not match selected target'
            else:
                manifest_sha = 'UNKNOWN: accepted manifest hashes do not match captured installed files'
    install = {'installed_implementation_commit': install_commit, 'installed_source_tip': source_tip or 'UNKNOWN: no source tip',
               'accepted_bindings_path': str(Path(accepted_path).resolve()) if accepted_path else '',
               'accepted_bindings_sha256': manifest_sha, 'dirty_state': install_dirty,
               'prefix': str(target.prefix),
               'installed_component_bindings': {str(k).removeprefix('installed:'): (v.get('sha256') if isinstance(v, dict) else v)
                                                for k, v in installed_files.items() if str(k).startswith('installed:')},
               'installed_files_sha256': hashlib.sha256(json.dumps(installed_files, sort_keys=True).encode()).hexdigest()}
    profile_bindings = {'compiler': common._file_binding(profiles[0])['sha256'],
                        'runtime': common._file_binding(profiles[1])['sha256']}
    return {'captured_at_utc': datetime.now(timezone.utc).isoformat(),
            'harness': harness, 'installation': install,
            'profile_bindings': profile_bindings,
            'profile_paths': {'compiler': str(profiles[0]), 'runtime': str(profiles[1])}}


def _named_selection(name, suite, tests, all_t_sha256, profile_bindings, requested_flags, way='normal'):
    material = {'upstream_revision': REVISION, 'suite': suite, 'tests': list(tests), 'way': way,
                'all_t_sha256': all_t_sha256, 'profile_bindings': profile_bindings,
                'requested_flags': list(requested_flags)}
    if any(str(value).startswith('UNKNOWN:') for value in profile_bindings.values()):
        ident = 'UNKNOWN: profile content is not bound'
    else:
        ident = hashlib.sha256(json.dumps(material, sort_keys=True).encode()).hexdigest()
    profile_sha = hashlib.sha256(json.dumps(profile_bindings, sort_keys=True).encode()).hexdigest() if ident != 'UNKNOWN: profile content is not bound' else ident
    members = []
    for test in tests:
        member = {'test': test, 'way': way, 'requested_flags': list(requested_flags),
                  'profile_content_sha256': profile_sha}
        member['id'] = hashlib.sha256(json.dumps({'selection_id': ident, **member}, sort_keys=True).encode()).hexdigest() if not ident.startswith('UNKNOWN:') else ident
        members.append(member)
    return {'name': name, 'id': ident, **material,
            'profile_content_sha256': profile_sha, 'members': members}


def _check_pins(test):
    for name, expected in PINS.items():
        test.assertEqual(common._sha((UPSTREAM / name).read_bytes()), expected, name)
    for path, expected in ADAPTER_PINS.items():
        test.assertEqual(common._sha(path.read_bytes()), expected, str(path))
    source_dir = UPSTREAM / 'tests/codeGen/should_run'
    test.assertEqual(sorted(p.name for p in source_dir.glob(SELECTED + '.*')),
                     ['cgrun003.hs', 'cgrun003.stdout'], 'original auxiliary/stdin files changed')
    test.assertEqual((source_dir / 'cgrun003.stdout').read_bytes(), EXPECTED_STDOUT)


def _timeout_bytes(raw):
    first, separator, body = raw.partition(b'\n')
    if first != b'#!/usr/bin/env python' or not separator:
        raise SmokeFailure('setup', 'pinned upstream timeout shebang changed')
    return b'#!' + str(PINNED_PYTHON).encode('ascii') + b'\n' + body


def _argv(work):
    for path in (work, PINNED_PYTHON, ADAPTER_PATH, CONFIG_PATH, WRAPPER_PATH):
        _safe_shell_path(path)
    return [str(PINNED_PYTHON), '-B', '-u', str(UPSTREAM / 'driver/runtests.py'),
            '--top', str(UPSTREAM), '--config-file', str(CONFIG_PATH),
            '--rootdir', 'codeGen', '--only', SELECTED, '--way', 'normal', '--threads', '1',
            '--target-wrapper', shlex.join([str(PINNED_PYTHON), '-B', str(WRAPPER_PATH)]),
            '--config', 'timeout_prog=' + repr(str(work / 'timeout')),
            '-e', 'config.timeout=120', '-e', 'config.cleanup=False',
            '-e', 'config.verbose=3', '-e', 'config.supports_colors=False',
            '--summary-file', str(work / 'results/summary.txt'),
            '--junit', str(work / 'results/junit.xml')]


def _harness_env(environ, work, target, profiles):
    # Preserve supplied common-option channels exactly once. The adapter owns
    # their forwarding/refusal semantics; never remove lint/diagnostic options.
    env = demo.clean_env(tmpdir=work / 'tmp', homedir=work / 'home')
    env.update(GHC_JVM_TEST_COMPILER=str(target.compiler),
               GHC_JVM_TEST_COMPILER_PROFILE=str(profiles[0]),
               GHC_JVM_TEST_RUNTIME_PROFILE=str(profiles[1]),
               PYTHONDONTWRITEBYTECODE='1', PYTHONUNBUFFERED='1')
    for key in OPTION_NAMES:
        if key in environ:
            env[key] = environ[key]
    # This existing outer lease/configuration selects the trusted native
    # orchestration route. Never synthesize either value: the installed
    # adapter still validates the selected executable and the outer controller
    # remains responsible for admission and complete-tree supervision.
    for key in ('GHC_JVM_NATIVE_PLAN_LEASED', 'GHC_JVM_DEMO_CMD'):
        if key in environ:
            env[key] = environ[key]
    env.pop('GHCRTS', None)
    return env


SUMMARY = {
    'total tests, which gave rise to': 1, 'test cases, of which': 2, 'were skipped': 1,
    'had missing libraries': 0, 'expected passes': 1, 'expected failures': 0,
    'caused framework failures': 0, 'caused framework warnings': 0,
    'unexpected passes': 0, 'unexpected failures': 0, 'unexpected stat failures': 0, 'fragile tests': 0,
}


def _summary(raw):
    if len(raw) > 1048576:
        raise SmokeFailure('harness', 'oversized summary')
    text = raw.decode('utf-8', errors='strict')
    result = {}
    for label in SUMMARY:
        matches = re.findall(r'(?m)^\s*([0-9]+) ' + re.escape(label) + r'$', text)
        if len(matches) != 1:
            raise SmokeFailure('harness', 'missing/duplicate summary counter: ' + label)
        result[label] = int(matches[0])
    return result


def _junit(raw):
    if len(raw) > 1048576 or b'<!' in raw:
        raise SmokeFailure('harness', 'oversized/declaration-bearing JUnit')
    try:
        root = ET.fromstring(raw)
    except ET.ParseError as error:
        raise SmokeFailure('harness', 'malformed official JUnit') from error
    if root.tag != 'testsuites' or len(root) != 1 or root[0].tag != 'testsuite':
        raise SmokeFailure('harness', 'exactly one official JUnit suite required')
    suite = root[0]
    for key in ('tests', 'failures', 'errors'):
        if re.fullmatch(r'(?:0|[1-9][0-9]{0,9})', suite.get(key, '')) is None:
            raise SmokeFailure('harness', 'invalid official JUnit counter: ' + key)
    return suite


def _check_result(returncode, summary, junit, compile_output, stdout, stderr):
    def refuse(phase, detail):
        raise SmokeFailure(phase, f'{detail}; original harness status {returncode}')
    for data in (compile_output, stderr):
        if data and re.search(rb'(?m)^(?:ghc-testsuite compiler adapter:|ghc-testsuite-target-wrapper: UNSUPPORTED:)', data):
            refuse('unsupported', 'adapter refused supplied options/setup; see raw diagnostics')
    if summary is None or junit is None:
        refuse('incomplete-evidence', 'official summary/JUnit missing; no acceptance')
    counters = _summary(summary)
    suite = _junit(junit)
    if (counters['caused framework failures'] or counters['caused framework warnings']
            or suite.get('errors') != '0' or list(suite.iter('error'))):
        refuse('harness/setup', 'official framework failure/warning/error')
    if (suite.get('tests') != '1' or len(suite) != 1 or suite[0].tag != 'testcase'
            or suite[0].get('classname') != 'normal' or suite[0].get('name') != 'cgrun003(normal)'):
        refuse('incomplete-evidence', 'missing/extra/wrong-way normal result')
    failures = list(suite[0])
    if failures:
        failed_counts = dict(SUMMARY, **{'expected passes': 0, 'unexpected failures': 1})
        if (returncode != 1 or counters != failed_counts or suite.get('failures') != '1'
                or len(failures) != 1 or failures[0].tag != 'failure'
                or failures[0].get('type') != 'unexpected failure'):
            refuse('incomplete-evidence', 'inconsistent or unsupported official failure record')
        # Pinned testlib.simple_build returns this exact reason; simple_run
        # returns bad stdout/stderr or format_bad_exit_code_message(). JUnit
        # preserves tr.reason in message. Do not infer a phase from CLI prose.
        reason = failures[0].get('message', '')
        if reason == 'exit code non-0':
            if compile_output is not None and stdout is None and stderr is None:
                refuse('compile', 'official simple_build failure')
        elif (reason in ('bad stdout', 'bad stderr')
              or re.fullmatch(r'bad exit code \((?:0|[1-9][0-9]*|-[1-9][0-9]*)\)', reason)
              or reason == 'bad exit code (99): test timeout'):
            if compile_output is not None and stdout is not None and stderr is not None:
                refuse('runtime-or-differential', 'official simple_run failure: ' + reason)
        refuse('incomplete-evidence', 'unrecognized reason or missing/contradictory phase artifacts')
    if compile_output is None or stdout is None or stderr is None:
        refuse('incomplete-evidence', 'fresh compile/run artifacts incomplete')
    if returncode != 0 or counters != SUMMARY or suite.get('failures') != '0':
        refuse('harness', 'status/counters disagree with the passing normal result')
    if stdout != EXPECTED_STDOUT or stderr != b'':
        refuse('runtime-or-differential', 'raw stdout/stderr differs from protected upstream oracle')
    return {'selected_declarations': 1, 'candidate_ways': 2, 'normal_expected_passes': 1,
            'g1_skips': 1, 'planning_pool_declarations': PLANNING_POOL,
            'planning_pool_is_not_an_execution_count': True, 'harness_returncode': returncode,
            'stdout_sha256': common._sha(stdout), 'stderr_bytes': 0}


def _unique_output(work, filename):
    matches = list((work / 'tmp').rglob(filename))
    if len(matches) != 1:
        raise SmokeFailure('compile-or-invocation', f'expected one {filename}, got {len(matches)}')
    path = matches[0]
    if path.is_symlink() or not path.is_file() or not path.resolve(strict=True).is_relative_to(work / 'tmp'):
        raise SmokeFailure('harness', 'produced artifact is not an owned regular file: ' + filename)
    return path


def _report_path(work, filename):
    path = work / 'results' / filename
    try:
        path.lstat()
    except FileNotFoundError:
        return None
    if (path.is_symlink() or not path.is_file() or path.resolve(strict=True) != path
            or not path.resolve(strict=True).is_relative_to(work / 'results')):
        raise SmokeFailure('harness/setup', 'report must be a canonical owned regular file: ' + filename)
    return path


def _read_report(work, filename):
    path = _report_path(work, filename)
    return path.read_bytes() if path is not None else None


def _retain(work, log):
    """Only produced raw names; upstream's golden .stdout symlink is not a log."""
    retained = {}
    for name in ('cgrun003.comp.stderr', 'cgrun003.run.stdout', 'cgrun003.run.stderr', 'cgrun003'):
        paths = list((work / 'tmp').rglob(name))
        retained[name] = []
        for index, path in enumerate(paths):
            if path.is_symlink() or not path.is_file() or not path.resolve().is_relative_to(work / 'tmp'):
                raise SmokeFailure('harness', 'unsafe produced artifact during retention: ' + str(path))
            dest = log / f'retained-{index}-{name}'
            shutil.copy2(path, dest)
            retained[name].append(common._file_binding(dest))
    for name in ('summary.txt', 'junit.xml'):
        path = _report_path(work, name)
        retained[name] = None
        if path is not None:
            shutil.copy2(path, log / name)
            retained[name] = common._file_binding(log / name)
    (log / 'retained-artifacts.json').write_text(json.dumps(retained, indent=2) + '\n')


def _retain_preserving_failure(work, log, primary):
    try:
        _retain(work, log)
    except BaseException as error:
        if primary is None:
            raise
        primary.add_note('Additional artifact retention failure: ' + repr(error))


class GhcTestsuiteOfficialSmoke(unittest.TestCase):
    def test_cgrun003_normal(self):
        _required(os.environ)  # No filesystem setup or child on absent admission.
        _check_pins(self)
        self.assertEqual(Path(sys.executable).resolve(), PINNED_PYTHON.resolve())
        target = adapter.load_target(os.environ)
        profiles = tuple(_profile(os.environ[name]) for name in PROFILE_NAMES)
        self.assertEqual(wrapper.resolve_java(os.environ).resolve(), (target.java_home / 'bin/java').resolve())
        self.assertEqual(Path(wrapper.runtime_profile(os.environ)).resolve(), profiles[1])
        log = demo.case_log(self)
        work = demo.fresh_work(self, 'official-cgrun003-')
        _safe_shell_path(work)
        for name in ('discovery', 'tmp', 'home', 'results'):
            (work / name).mkdir()
        (work / 'discovery/codeGen').symlink_to(UPSTREAM / 'tests/codeGen/should_run', target_is_directory=True)
        timeout = work / 'timeout'
        timeout.write_bytes(_timeout_bytes((UPSTREAM / 'timeout/timeout.py').read_bytes()))
        timeout.chmod(0o700)
        argv = _argv(work)
        env = _harness_env(os.environ, work, target, profiles)
        files = {'test': Path(__file__), 'python': PINNED_PYTHON, 'timeout_copy': timeout,
                 'compiler_profile': profiles[0], 'runtime_profile': profiles[1],
                 'adapter': ADAPTER_PATH, 'config': CONFIG_PATH, 'wrapper': WRAPPER_PATH,
                 'generic_helper': Path(common.__file__), 'demo_helper': Path(demo.__file__),
                 'procgroup_helper': ROOT / 'scripts/procgroup.py', 'env_helper': ROOT / 'scripts/agent_env.py',
                 'java': target.java_home / 'bin/java', 'jdk_release': target.java_home / 'release',
                 'upstream_license': UPSTREAM.parent / 'LICENSE'}
        files.update({'upstream:' + name: UPSTREAM / name for name in PINS})
        files.update({'driver:' + p.name: p for p in (UPSTREAM / 'driver').glob('*.py')})
        files.update({'installed:' + str(p.relative_to(target.prefix)): p
                      for p in target.prefix.rglob('*') if p.is_file()})
        bindings = {name: common._file_binding(path) for name, path in files.items()}
        provenance = _ledger_provenance(os.environ, target, profiles,
                    {k: v for k, v in bindings.items() if k.startswith('installed:')})
        requested_flags = ['-O0']
        common_option_channels = {name: env[name] for name in OPTION_NAMES if name in env}
        for value in common_option_channels.values():
            requested_flags.extend(shlex.split(value))
        selection = _named_selection('ghc-testsuite:cgrun003:normal', 'codeGen/should_run',
                                     [SELECTED], PINS['tests/codeGen/should_run/all.T'],
                                     provenance['profile_bindings'], requested_flags)
        (log / 'inputs.json').write_text(json.dumps({'attempt_started_at_utc': provenance['captured_at_utc'],
            'files': bindings, 'argv': argv,
            'cwd': str(work / 'discovery'), 'upstream_revision': REVISION,
            'selected_declarations': [SELECTED], 'selected_case': SELECTED,
            'selected_directory': 'codeGen/should_run',
            'upstream_all_t_sha256': PINS['tests/codeGen/should_run/all.T'],
            'implementation_provenance': provenance['harness'],
            'installation_provenance': provenance['installation'],
            'profile_bindings': provenance['profile_bindings'], 'profile_paths': provenance['profile_paths'],
            'named_selection': selection,
            'planning_pool_declarations': PLANNING_POOL,
            'planning_pool_is_not_an_execution_count': True, 'cpu_seconds': 60,
            'outer_harness_wall_seconds': HARNESS_WALL, 'upstream_timeout_seconds': 120,
            'common_option_channels': common_option_channels, 'requested_flags': requested_flags,
            'terminal_cleanup_required': True}, indent=2) + '\n')
        # Retain source/golden independently before compilation and on any RED.
        for suffix in ('hs', 'stdout'):
            shutil.copy2(UPSTREAM / ('tests/codeGen/should_run/cgrun003.' + suffix), log / ('original.' + suffix))
        shutil.copy2(UPSTREAM.parent / 'LICENSE', log / 'upstream.LICENSE')
        primary = None
        try:
            process = demo.run_child(self, log, 'official-harness', common._limited(argv),
                                     work / 'discovery', HARNESS_WALL, env, tee_output=True)
            outputs = {}
            for name in ('cgrun003.comp.stderr', 'cgrun003.run.stdout', 'cgrun003.run.stderr'):
                try:
                    outputs[name] = _unique_output(work, name).read_bytes()
                except SmokeFailure:
                    outputs[name] = None
            outcome = _check_result(process.returncode,
                _read_report(work, 'summary.txt'), _read_report(work, 'junit.xml'),
                outputs['cgrun003.comp.stderr'], outputs['cgrun003.run.stdout'], outputs['cgrun003.run.stderr'])
            jar = _unique_output(work, SELECTED)
            wrapper.check_target(str(jar))
            # Upstream's fresh source may be a link to the exact immutable
            # original; generated JAR/raw artifacts above must be regular files.
            sources = list((work / 'tmp').rglob('cgrun003.hs'))
            self.assertEqual(len(sources), 1)
            self.assertEqual(sources[0].read_bytes(), (UPSTREAM / 'tests/codeGen/should_run/cgrun003.hs').read_bytes())
            assets = [p for p in (work / 'tmp').rglob('*') if p.name.startswith(demo.NATIVE_DIR_STEM)]
            self.assertEqual(assets, [], 'owned extracted native assets remain after harness')
            common._assert_file_bindings(self, bindings)
            outcome.update(jar_sha256=common._sha(jar.read_bytes()),
                           claim='ONE official normal-way golden differential; external terminal still required',
                           fresh_native_ghc_oracle=False, native_plan_selection_claim=False)
            (log / 'outcome.json').write_text(json.dumps(outcome, indent=2) + '\n')
        except BaseException as error:
            primary = error
            (log / 'failure.json').write_text(json.dumps({'phase': getattr(error, 'phase', 'harness-or-assertion'),
                'error': repr(error), 'claim': 'NOT ACCEPTANCE; original streams/status retained'}, indent=2) + '\n')
            raise
        finally:
            _retain_preserving_failure(work, log, primary)


class OfficialSmokeControls(unittest.TestCase):
    """In-memory/source controls; no subprocess, sandbox, host probe or writes."""
    summary = '\n'.join(f'{value:8} {name}' for name, value in SUMMARY.items()).encode() + b'\n'
    junit = b'<testsuites><testsuite tests="1" failures="0" errors="0"><testcase name="cgrun003(normal)" classname="normal" /></testsuite></testsuites>'

    def result(self, **changes):
        values = dict(returncode=0, summary=self.summary, junit=self.junit,
                      compile_output=b'Compiling cgrun003.hs\nLinking cgrun003\n', stdout=EXPECTED_STDOUT, stderr=b'')
        values.update(changes)
        return _check_result(**values)

    def failed(self, reason, *, framework=False, **changes):
        """Pinned junit.py preserves the official failure reason/error kind."""
        root = ET.fromstring(self.junit)
        suite = root[0]
        suite.set('errors' if framework else 'failures', '1')
        ET.SubElement(suite[0], 'error' if framework else 'failure',
                      type='framework failure' if framework else 'unexpected failure', message=reason)
        counters = dict(SUMMARY)
        counters['expected passes'] = 0
        counters['caused framework failures' if framework else 'unexpected failures'] = 1
        summary = '\n'.join(f'{value:8} {name}' for name, value in counters.items()).encode() + b'\n'
        return self.result(returncode=1, summary=summary, junit=ET.tostring(root), **changes)

    def test_exact_pinned_original_action_source_golden_and_adapters(self):
        _check_pins(self)
        declaration = "test('cgrun003', normal, compile_and_run, [''])"
        self.assertIn(declaration, (UPSTREAM / 'tests/codeGen/should_run/all.T').read_text())
        self.assertEqual(adapter.PINNED_REV, REVISION)
        self.assertEqual(adapter.PROFILE_ENV, PROFILE_NAMES[0])
        self.assertEqual(wrapper.PROFILE_ENV, PROFILE_NAMES[1])

    def test_official_argv_and_one_cmd_string_target_wrapper(self):
        argv = _argv(Path('/owned/test spaces'))
        for flag, value in (('--rootdir', 'codeGen'), ('--only', 'cgrun003'), ('--way', 'normal'), ('--threads', '1')):
            self.assertEqual(argv[argv.index(flag) + 1], value)
            self.assertEqual(argv.count(flag), 1)
        self.assertEqual(shlex.split(argv[argv.index('--target-wrapper') + 1]),
                         [str(PINNED_PYTHON), '-B', str(WRAPPER_PATH)])
        self.assertIn('timeout_prog=' + repr('/owned/test spaces/timeout'), argv)
        self.assertIn('config.cleanup=False', argv)
        self.assertNotIn('--accept', argv)

    def test_shell_format_paths_refuse_before_children(self):
        self.assertEqual(_safe_shell_path('/owned/space path._+-/test'), '/owned/space path._+-/test')
        for value in ('relative', '/owned/$(true)', '/owned/`true`', '/owned/{x}', '/owned/"x',
                      "/owned/'x", '/owned/\\x', '/owned/\tx', '/owned/\nx', '/owned/\x7fx'):
            with self.subTest(value=value), self.assertRaises(SmokeFailure):
                _argv(Path(value))

    def test_timeout_is_exact_upstream_seconds_cmd_tool(self):
        raw = (UPSTREAM / 'timeout/timeout.py').read_bytes()
        bound = _timeout_bytes(raw)
        self.assertEqual(bound.split(b'\n', 1)[1], raw.split(b'\n', 1)[1])
        self.assertEqual(bound.split(b'\n', 1)[0], b'#!' + str(PINNED_PYTHON).encode())
        self.assertIn(b'cmd = sys.argv[2]', bound)
        self.assertIn(b"os.execvp('/bin/sh', ['/bin/sh', '-c', cmd])", bound)
        with self.assertRaises(SmokeFailure):
            _timeout_bytes(b'#!/bin/sh\nexec timeout "$@"\n')

    def test_pass_denominators_are_not_227_executions(self):
        value = self.result()
        self.assertEqual((value['selected_declarations'], value['candidate_ways'], value['normal_expected_passes'], value['g1_skips']), (1, 2, 1, 1))
        self.assertEqual(value['planning_pool_declarations'], 227)
        self.assertTrue(value['planning_pool_is_not_an_execution_count'])

    def test_setup_skip_and_malformed_bound_inputs_are_not_passes(self):
        with self.assertRaises(unittest.SkipTest):
            _required({})
        for env in ({'GHC_JVM_NATIVE_PLAN_LEASED': 'true'}, {'GHC_JVM_NATIVE_PLAN_LEASED': '1'}):
            with self.assertRaises(SmokeFailure):
                _required(env)
        with mock.patch.dict(os.environ, {}, clear=True), mock.patch.object(demo, 'run_child') as child:
            with self.assertRaises(unittest.SkipTest):
                GhcTestsuiteOfficialSmoke('test_cgrun003_normal').test_cgrun003_normal()
            child.assert_not_called()

    def test_unsupported_and_compile_failures_have_distinct_phase(self):
        for diagnostic in (b'ghc-testsuite compiler adapter: unsupported compiler flag\n',
                           b'ghc-testsuite-target-wrapper: UNSUPPORTED: +RTS\n'):
            with self.assertRaises(SmokeFailure) as failure:
                self.result(returncode=1, compile_output=diagnostic)
            self.assertEqual(failure.exception.phase, 'unsupported')
        with self.assertRaises(SmokeFailure) as failure:
            self.failed('exit code non-0', stdout=None, stderr=None, compile_output=b'syntax error\n')
        self.assertEqual(failure.exception.phase, 'compile')
        self.assertIn('original harness status 1', str(failure.exception))
        with self.assertRaises(SmokeFailure) as failure:
            self.result(returncode=1, stdout=None, stderr=None)
        self.assertEqual(failure.exception.phase, 'incomplete-evidence')

    def test_official_rc1_runtime_exit_and_differential_vs_framework_signals(self):
        for reason, changes in (('bad stdout', {'stdout': b'43\n'}),
                                ('bad stderr', {'stderr': b'warning\n'}),
                                ('bad exit code (139)', {}), ('bad exit code (99): test timeout', {})):
            with self.subTest(reason=reason), self.assertRaises(SmokeFailure) as failure:
                self.failed(reason, **changes)
            self.assertEqual(failure.exception.phase, 'runtime-or-differential')
            self.assertIn('original harness status 1', str(failure.exception))
        with self.assertRaises(SmokeFailure) as failure:
            self.failed('exception while scanning all.T', framework=True,
                        compile_output=None, stdout=None, stderr=None)
        self.assertEqual(failure.exception.phase, 'harness/setup')
        for reason, changes in (('bad stdout', {'stdout': None}),
                                ('exit code non-0', {}), ('unknown reason', {})):
            with self.subTest(reason=reason), self.assertRaises(SmokeFailure) as failure:
                self.failed(reason, **changes)
            self.assertEqual(failure.exception.phase, 'incomplete-evidence')
        source = (UPSTREAM / 'driver/testlib.py').read_text()
        for exact in ("return failBecause('exit code non-0'", "return failBecause('bad stdout'",
                      "return failBecause('bad stderr'", "return 'bad exit code (%d)' % exit_code"):
            self.assertIn(exact, source)

    def test_missing_summary_duplicate_counters_and_nonpassing_counts_refuse(self):
        for changes in ({'summary': None}, {'junit': None}, {'returncode': -15},
                        {'summary': self.summary + b'1 expected passes\n'},
                        {'summary': self.summary.replace(b'1 expected passes', b'0 expected passes')},
                        {'summary': self.summary.replace(b'1 were skipped', b'2 were skipped')},
                        {'summary': self.summary.replace(b'0 caused framework failures', b'1 caused framework failures')}):
            with self.subTest(changes=changes), self.assertRaises(SmokeFailure):
                self.result(**changes)

    def test_junit_extra_failed_skipped_wrong_way_or_no_case_refuse(self):
        for raw in (self.junit.replace(b'failures="0"', b'failures="1"'),
                    self.junit.replace(b'classname="normal"', b'classname="g1"'),
                    self.junit.replace(b' />', b'><skipped /></testcase>'),
                    self.junit.replace(b'</testsuite>', b'<testcase name="extra" /></testsuite>'),
                    b'<testsuites/>', b'<!DOCTYPE x><testsuites/>', b'not XML'):
            with self.subTest(raw=raw), self.assertRaises(SmokeFailure):
                self.result(junit=raw)

    def test_raw_program_outputs_have_no_normalization_or_status_rewrite(self):
        for stdout, stderr in ((b'42\r\n', b''), (b'42', b''), (b'042\n', b''), (b'42\n\n', b''),
                               (b'42\n', b'warning\n'), (b'43\n', b'')):
            with self.subTest(stdout=stdout), self.assertRaises(SmokeFailure):
                self.result(stdout=stdout, stderr=stderr)

    def test_retention_names_exclude_upstream_golden_stdout(self):
        code = ast.parse(Path(__file__).read_text())
        fn = next(n for n in code.body if isinstance(n, ast.FunctionDef) and n.name == '_retain')
        loop = next(n for n in fn.body if isinstance(n, ast.For))
        self.assertEqual(ast.literal_eval(loop.iter),
                         ('cgrun003.comp.stderr', 'cgrun003.run.stdout', 'cgrun003.run.stderr', 'cgrun003'))
        self.assertNotIn('cgrun003.stdout', ast.literal_eval(loop.iter))

    def test_common_option_channels_are_preserved_for_ordered_adapter_forwarding(self):
        environment = {'TEST_HC_OPTS': "-O1 -dcore-lint", 'EXTRA_HC_OPTS': '-O0',
                       'GHC_JVM_NATIVE_PLAN_LEASED': '1',
                       'GHC_JVM_DEMO_CMD': '/installed/bin/jvm-unknown-java25-ghc',
                       'JAVA_HOME': '/ambient', 'GHC_JVM_HOME': '/other', 'NPM_TOKEN': 'fake-only'}
        target = mock.Mock(compiler=Path('/installed/bin/jvm-unknown-java25-ghc'))
        profiles = (Path('/owned/compiler.sb'), Path('/owned/runtime.sb'))
        with mock.patch.object(demo, 'clean_env', return_value={'HOME': '/owned/home', 'TMPDIR': '/owned/tmp'}):
            env = _harness_env(environment, Path('/owned'), target, profiles)
        self.assertEqual([env[k] for k in OPTION_NAMES], [environment[k] for k in OPTION_NAMES])
        self.assertEqual(env['GHC_JVM_TEST_COMPILER'], str(target.compiler))
        self.assertEqual([env[k] for k in PROFILE_NAMES], list(map(str, profiles)))
        self.assertEqual(env['GHC_JVM_NATIVE_PLAN_LEASED'], '1')
        self.assertEqual(env['GHC_JVM_DEMO_CMD'], environment['GHC_JVM_DEMO_CMD'])
        for key in ('JAVA_HOME', 'GHC_JVM_HOME', 'NPM_TOKEN'):
            self.assertNotIn(key, env)
        with self.assertRaises(adapter.AdapterError):
            adapter.common_flags({}, env)  # Ambiguous channels are never deduplicated.
        forwarded = ['-O0', '-v0', '-dcore-lint', 'cgrun003.hs', '-o', 'cgrun003',
                     '-dstg-lint', '-dcmm-lint']
        self.assertEqual(adapter.compile_arguments(list(forwarded)), forwarded)
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(['-O0', '-dcore-lint=yes', 'cgrun003.hs', '-o', 'cgrun003'])

    def test_harness_env_does_not_synthesize_native_lease_or_target(self):
        target = mock.Mock(compiler=Path('/installed/bin/jvm-unknown-java25-ghc'))
        profiles = (Path('/owned/compiler.sb'), Path('/owned/runtime.sb'))
        with mock.patch.object(demo, 'clean_env', return_value={'HOME': '/owned/home', 'TMPDIR': '/owned/tmp'}):
            env = _harness_env({}, Path('/owned'), target, profiles)
        self.assertNotIn('GHC_JVM_NATIVE_PLAN_LEASED', env)
        self.assertNotIn('GHC_JVM_DEMO_CMD', env)
        for values in ({'GHC_JVM_NATIVE_PLAN_LEASED': 'maybe'},
                       {'GHC_JVM_DEMO_CMD': '/caller/path'}):
            with mock.patch.object(demo, 'clean_env', return_value={}):
                forwarded = _harness_env(values, Path('/owned'), target, profiles)
            for key, value in values.items():
                self.assertEqual(forwarded[key], value)

    def test_produced_artifact_lookup_refuses_missing_duplicate_link_and_escape(self):
        work, path = Path('/owned'), Path('/owned/tmp/test/cgrun003.run.stdout')
        for matches in ([], [path, path]):
            with mock.patch.object(Path, 'rglob', return_value=matches), self.assertRaises(SmokeFailure):
                _unique_output(work, path.name)
        with mock.patch.object(Path, 'rglob', return_value=[path]), \
                mock.patch.object(Path, 'is_symlink', return_value=True), self.assertRaises(SmokeFailure):
            _unique_output(work, path.name)
        with mock.patch.object(Path, 'rglob', return_value=[path]), \
                mock.patch.object(Path, 'is_symlink', return_value=False), \
                mock.patch.object(Path, 'is_file', return_value=True), \
                mock.patch.object(Path, 'resolve', lambda p, **kw: p):
            self.assertEqual(_unique_output(work, path.name), path)
            with mock.patch.object(Path, 'rglob', return_value=[Path('/outside/cgrun003.run.stdout')]), self.assertRaises(SmokeFailure):
                _unique_output(work, path.name)

    def test_retention_error_never_masks_prior_harness_failure(self):
        original = SmokeFailure('harness', 'original status -15')
        for error in (OSError('retention refused'), SmokeFailure('harness/setup', 'report symlink refused')):
            with mock.patch(__name__ + '._retain', side_effect=error):
                _retain_preserving_failure(Path('/owned'), Path('/logs'), original)
                self.assertIn(str(error), original.__notes__[-1])
                with self.assertRaises(type(error)):
                    _retain_preserving_failure(Path('/owned'), Path('/logs'), None)
        self.assertEqual(original.phase, 'harness')

    def test_summary_junit_paths_refuse_links_directories_parent_escape_before_read_or_copy(self):
        work = Path('/owned')
        for name in ('summary.txt', 'junit.xml'):
            with mock.patch.object(Path, 'lstat', side_effect=FileNotFoundError), \
                    mock.patch.object(Path, 'read_bytes') as read:
                self.assertIsNone(_read_report(work, name))
                read.assert_not_called()
            for symlink, regular, escaped in ((True, True, False), (False, False, False), (False, True, True)):
                with mock.patch.object(Path, 'lstat', return_value=object()), \
                        mock.patch.object(Path, 'is_symlink', return_value=symlink), \
                        mock.patch.object(Path, 'is_file', return_value=regular), \
                        mock.patch.object(Path, 'resolve', lambda p, **kw: Path('/outside/report') if escaped else p), \
                        mock.patch.object(Path, 'read_bytes') as read, \
                        mock.patch.object(Path, 'rglob', return_value=[]), \
                        mock.patch.object(shutil, 'copy2') as copy_file:
                    with self.assertRaises(SmokeFailure):
                        _read_report(work, name)
                    with self.assertRaises(SmokeFailure):
                        _retain(work, Path('/logs'))
                    read.assert_not_called()
                    copy_file.assert_not_called()
            with mock.patch.object(Path, 'lstat', return_value=object()), \
                    mock.patch.object(Path, 'is_symlink', return_value=False), \
                    mock.patch.object(Path, 'is_file', return_value=True), \
                    mock.patch.object(Path, 'resolve', lambda p, **kw: p), \
                    mock.patch.object(Path, 'read_bytes', return_value=b'raw report') as read:
                self.assertEqual(_read_report(work, name), b'raw report')
                read.assert_called_once()

    def test_harness_uses_real_existing_bounded_child_once_outside_sandbox(self):
        code = ast.parse(Path(__file__).read_text())
        cls = next(n for n in code.body if isinstance(n, ast.ClassDef) and n.name == 'GhcTestsuiteOfficialSmoke')
        calls = [n for n in ast.walk(cls) if isinstance(n, ast.Call) and isinstance(n.func, ast.Attribute)
                 and isinstance(n.func.value, ast.Name) and n.func.value.id == 'demo' and n.func.attr == 'run_child']
        self.assertEqual(len(calls), 1)
        self.assertEqual(ast.unparse(calls[0].args[3]), 'common._limited(argv)')
        self.assertEqual(ast.unparse(calls[0].args[5]), 'HARNESS_WALL')
        self.assertTrue(next(k.value.value for k in calls[0].keywords if k.arg == 'tee_output'))
        self.assertIs(demo.run_child, common.demo.run_child)


class LedgerProvenanceControls(unittest.TestCase):
    def test_harness_and_manifest_hashes_are_captured(self):
        import tempfile
        from types import SimpleNamespace
        with tempfile.TemporaryDirectory() as raw:
            root = Path(raw)
            compiler_profile = root / 'compiler.sb'; compiler_profile.write_bytes(b'compiler profile')
            runtime_profile = root / 'runtime.sb'; runtime_profile.write_bytes(b'runtime profile')
            tip = subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=ROOT, text=True).strip()
            components = {name: 'a' * 64 for name in (
                'bin/jvm-unknown-java25-ghc', 'bin/jvm-unknown-java25-ghc-native',
                'libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar', 'libexec/ghc-jvm/jvm/ghc-jvm-rts.jar',
                'libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend', 'libexec/ghc-jvm/module-envelope',
                'libexec/ghc-jvm/metadata-planner', 'libexec/ghc-jvm/supervisor',
                'share/ghc-jvm/boot-archive.jar')}
            manifest = root / 'accepted.json'
            manifest.write_text(json.dumps({'prefix': str(root), 'source_tip': tip, 'files': components}))
            result = _ledger_provenance({'GHC_JVM_TEST_ACCEPTED_BINDINGS': str(manifest)},
                SimpleNamespace(prefix=root), (compiler_profile, runtime_profile),
                {'installed:' + name: {'sha256': digest} for name, digest in components.items()})
            self.assertEqual(len(result['harness']['harness_source_fingerprint']), 64)
            self.assertEqual(result['installation']['installed_implementation_commit'], tip)
            self.assertEqual(result['installation']['accepted_bindings_sha256'], common._sha(manifest.read_bytes()))
            self.assertEqual(result['profile_bindings']['compiler'], common._sha(compiler_profile.read_bytes()))
            self.assertTrue(result['captured_at_utc'].endswith('+00:00'))


if __name__ == '__main__':
    unittest.main()
