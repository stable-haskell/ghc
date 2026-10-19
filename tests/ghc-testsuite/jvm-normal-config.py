# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Official pinned runtests.py --config-file; initial JVM normal/O0 recipe.

Example (under the admitted existing outer controller, never a bare run;
cwd is owned discovery with relative codeGen pointing at the exact source):
  PY -B PINNED/testsuite/driver/runtests.py --top PINNED/testsuite \
    --config-file REPO/tests/ghc-testsuite/jvm-normal-config.py \
    --rootdir codeGen --only cgrun003 --way normal --threads 1 \
    --target-wrapper QUALIFIED_WRAPPER --config timeout_prog=QUALIFIED_TIMEOUT \
    -e config.timeout=120 --summary-file OWNED/summary.txt

Required compiler and compiler/runtime profiles are caller-bound; see adapter.
The upstream timeout tool and owned TMPDIR are also caller setup; the pinned
driver has no --testdir argument. Its absolute --rootdir escapes its tempfile
prefix, so use relative discovery with config.local=False as configured here.
No GHC/native common lint recipe, package database, profiling, interpreter or
other way support is claimed. All original .T actions/outputs/normalizers stay
upstream-owned. Supplied TEST_HC_OPTS/EXTRA_HC_OPTS and -e common flags remain
present and either reach the supported CLI unchanged or refuse explicitly.
Mixed nonempty common-flag channels refuse because Make may already have
expanded the environment options into its namespace value; no guessing or
token deduplication is used.
"""
import importlib.util as _jvm_importlib
from pathlib import Path as _JvmPath
import sys as _jvm_sys

# runtests.py execs config text without changing __file__. Recover only this
# explicitly supplied config argument, rather than guessing cwd/repo/PATH.
_jvm_configs = []
for _jvm_i, _jvm_arg in enumerate(_jvm_sys.argv[1:], 1):
    if _jvm_arg == '--config-file' and _jvm_i + 1 < len(_jvm_sys.argv):
        _jvm_configs.append(_jvm_sys.argv[_jvm_i + 1])
    elif _jvm_arg.startswith('--config-file='):
        _jvm_configs.append(_jvm_arg.split('=', 1)[1])
_jvm_own = [_JvmPath(p).resolve(strict=True) for p in _jvm_configs
            if _JvmPath(p).name == 'jvm-normal-config.py']
if len(_jvm_own) != 1:
    raise ValueError('need exactly one explicit jvm-normal-config.py configuration')
_jvm_adapter = _jvm_own[0].parents[2] / 'scripts/ghc_testsuite_compiler_adapter.py'
_jvm_spec = _jvm_importlib.spec_from_file_location('ghc_jvm_testsuite_adapter', _jvm_adapter)
if _jvm_spec is None or _jvm_spec.loader is None:
    raise ValueError('cannot load compiler adapter from the selected configuration tree')
_jvm_module = _jvm_importlib.module_from_spec(_jvm_spec)
_jvm_sys.modules[_jvm_spec.name] = _jvm_module
_jvm_spec.loader.exec_module(_jvm_module)
_jvm_module.configure_harness(globals(), _jvm_adapter, _jvm_module.os.environ, _jvm_sys.argv)
