# SPDX-License-Identifier: Apache-2.0
"""Stock ``runtests.py`` fast config: warm-JVM ``$HC`` loopback (Phase 28).

Usage (only via ``scripts/run_stock_ghc_testsuite.py``, never bare; the
current directory is owned ``discovery/`` with relative suite links, and
``GHC_JVM_STOCK_CONFIG`` names the daemon/toolchain JSON)::

  PY -B PINNED/testsuite/driver/runtests.py --top PINNED/testsuite \
    --config-file REPO/tests/ghc-testsuite/jvm-fast-config.py \
    --rootdir codeGen/should_run --way normal --threads 8 \
    --config timeout_prog=OWNED/timeout \
    -e config.timeout=35 --summary-file OWNED/summary.txt \
    --junit OWNED/junit.xml

``config.compiler`` is ``scripts/ghc_testsuite_hc_wrapper.py`` (run under the
same interpreter), which compiles each test through ``ghc-jvm-frontend``
plus the warm ``UpstreamTestsuiteBatchDriver`` TCP daemon and links a
sandboxed executable program. ``config.target_wrapper`` stays ``""``: that
is not ``None``, so ``needsTargetWrapper()`` is true and ``makefile_test`` /
``run_command`` / ``ghci_script`` are skipped by ``testlib.py``, while
``simple_run`` executes ``./<prog>`` directly. All original ``.T``
actions, outputs, and normalizers stay upstream-owned; no GHC/native common
lint recipe, package database, profiling, interpreter, or other way support
is claimed.
"""
import hashlib as _jvm_hashlib
import sys as _jvm_sys
from pathlib import Path as _JvmPath

# runtests.py execs config text without changing __file__ (it still names
# runtests.py itself). Recover only this explicitly supplied config argument,
# rather than guessing cwd/repo/PATH.
_jvm_configs = []
for _jvm_i, _jvm_arg in enumerate(_jvm_sys.argv[1:], 1):
    if _jvm_arg == "--config-file" and _jvm_i + 1 < len(_jvm_sys.argv):
        _jvm_configs.append(_jvm_sys.argv[_jvm_i + 1])
    elif _jvm_arg.startswith("--config-file="):
        _jvm_configs.append(_jvm_arg.split("=", 1)[1])
_jvm_own = [_JvmPath(p).resolve(strict=True) for p in _jvm_configs
            if _JvmPath(p).name == "jvm-fast-config.py"]
if len(_jvm_own) != 1:
    raise ValueError("need exactly one explicit jvm-fast-config.py configuration")
_jvm_repo = _jvm_own[0].parents[2]

_jvm_pinned = _JvmPath(
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
_jvm_ghc = _jvm_pinned / "testsuite/config/ghc"
_jvm_want = "ebcd7e709f6efe0cf149d7fd36fa8a99f4aa3763fd3b28a4015b391c6582ed08"
_jvm_raw = _jvm_ghc.read_bytes()
if _jvm_hashlib.sha256(_jvm_raw).hexdigest() != _jvm_want:
    raise ValueError("pinned upstream config/ghc hash mismatch")

# The upstream file reads these build-system variables first (normally
# supplied by make via -e; the JVM loopback has neither).
ghc_compiler_always_flags = (
    "-O0 -fno-dump-with-ways -no-user-package-db "
    "-fno-warn-missed-specialisations -fshow-warning-groups "
    "-fdiagnostics-color=never -fno-diagnostics-show-caret "
    "-fprint-error-index-links=never -Werror=compat -dno-debug-output")
ghc_with_native_codegen = False
ghc_with_dynamic_rts = False
exec(compile(_jvm_raw.decode("utf-8"), str(_jvm_ghc), "exec"))

# Standard GHC testsuite/mk/test.mk compiler_always_flags for this recipe.
config.compiler_always_flags = [
    "-O0",
    "-fno-dump-with-ways",
    "-no-user-package-db",
    "-fno-warn-missed-specialisations",
    "-fshow-warning-groups",
    "-fdiagnostics-color=never",
    "-fno-diagnostics-show-caret",
    "-fprint-error-index-links=never",
    "-Werror=compat",
    "-dno-debug-output",
]

_jvm_native_hc = _jvm_repo / ".build/native-cli/bin/jvm-unknown-java25-ghc"
config.compiler = (
    str(_jvm_native_hc) if _jvm_native_hc.is_file() else (
        _jvm_sys.executable + " -B "
        + str(_jvm_repo / "scripts/ghc_testsuite_hc_wrapper.py")))
# Static unprofiled toolchain (the profiling/dynamic branches of upstream
# config/ghc's get_compiler_info never run here). Only ghci-way pre_cmd
# strings read these, and those tests are skipped under --way normal, but
# the attributes must exist when upstream .T files are collected
# (overloadedrecflds/should_run reads ghc_th_way_flags at parse time).
config.ghci_way_flags = "-static"
config.ghc_th_way_flags = "-static"
config.target_wrapper = ""
# Upstream tempfile use (caller-owned TMPDIR, not the read-only symlinked
# discovery tree); make normally supplies this bit of build-system state.
config.local = False
config.platform = "jvm-unknown-java25"
config.os = "java"
config.arch = "jvm"
config.wordsize = "64"
config.compile_ways = ["normal"]
config.run_ways = ["normal"]
config.cmdline_ways = ["normal"]


def get_compiler_info():
    return config
