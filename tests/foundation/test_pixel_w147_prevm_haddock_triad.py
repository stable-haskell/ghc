# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Wave-1
``testsuite-pixel`` cluster (``ado:ado004`` plus the 54-row
``haddock/should_compile_flag_haddock`` family) at the owned
harness seam.

Measured failure signature (``docs/reports/testsuite-pixel-normal.json``,
jar lanes): the compile exits 0 but the actual ``comp.stderr`` is
empty, while the goldens expect dump output -- the full
``-ddump-types`` dump for ``ado004`` (via its ``OPTIONS_GHC``
pragma, ending in the ``Dependent modules`` / ``Dependent packages``
footer) and the ``-ddump-parsed`` / ``-ddump-parsed-ast`` dump for
every ``haddock/should_compile_flag_haddock`` row (via per-test
``-haddock -Winvalid-haddock`` plus the dump flag). Older runs also
show the adapter refusing ``-c`` and the installed CLI refusing
``-ddump-parsed``; the current adapter forwards every one of these
tokens (verified in-process), and the CLI forwards ``-d``/``-f``/
``-W``/``-X`` tokens to the real-GHC frontend verbatim. The missing
bytes therefore vanish downstream of this seam (frontend dump
emission in the installed compiler); that inference is labeled as
such and is NOT fixed here.

Defect fixed here (measured, not presumed): the maintained thin
entry ``scripts/ghc_testsuite_run.py`` unconditionally refuses at
HEAD -- three of its four ``HELPERS`` pins no longer match the
checkout (the B3 perf lanes changed the adapter, the wrapper, and
``agent_env`` without reconciling pins, breaking the batch82
precedent of reconciling them in the changing commit). So ``plan_run``
raises ``bound source/helper mismatch`` before any binding, and the
cluster's exact driver shapes cannot be exercised through the
maintained entry at all. The fix reconciles the three pins to the
current bytes; no flag, route, or refusal behavior changes.

Scope (``INV-TEST-001..003``): only ``scripts/ghc_testsuite_run.py``
pins plus this test file change. No upstream ``.T`` file, golden,
threshold, or normalizer is touched; no test-name or suite
special-casing exists anywhere in the seam (the concrete shapes
below are test *data*, never source branches). The pixel dump-byte
failures themselves need a downstream frontend fix plus a
fresh-install re-run, not this commit.

See Note [Thin-entry helper pins track the checkout] in
``scripts/ghc_testsuite_run.py``.
"""

from __future__ import annotations

import hashlib
import os
import shlex
import stat
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_run as runentry
import ghc_testsuite_target_wrapper as wrapper


ADAPTER = str(SCRIPTS / "ghc_testsuite_compiler_adapter.py")
PYTHON = str(runentry.PINNED_PYTHON)

# Exact driver ``compile``-action argv tails for the cluster (after
# testlib shell splitting, before the adapter): ``-c`` link lane,
# the normal-way default flag, the upstream diagnostic baseline, and
# the per-test extra flags. ``ado004`` carries ``-ddump-types`` via
# its own ``OPTIONS_GHC`` pragma, so its argv carries no dump flag;
# every haddock-flag row carries ``-haddock -Winvalid-haddock`` plus
# its dump spelling. The ``--make`` / ``-v1`` / ``-dppr-cols`` rows
# are the pre-VM verbosity and rendering boundary of the same seam.
CLUSTER_COMMANDS: dict[str, tuple[str, ...]] = {
    "ado004": ("-c", "ado004.hs", "-O0",
               "-dcore-lint", "-dstg-lint", "-dcmm-lint",
               "-fno-dump-with-ways", "-no-user-package-db", "-rtsopts"),
    "haddockA001": ("-c", "haddockA001.hs", "-O0",
                    "-haddock", "-Winvalid-haddock", "-ddump-parsed"),
    "haddockT17544": ("-c", "T17544.hs", "-O0",
                      "-haddock", "-Winvalid-haddock", "-ddump-parsed-ast"),
    "haddockA026": ("-c", "haddockA026.hs", "-O0",
                    "-haddock", "-Winvalid-haddock", "-ddump-parsed",
                    "-XRankNTypes"),
    "haddockExtraDocs": ("-c", "haddockExtraDocs.hs", "-O0",
                         "-haddock", "-Winvalid-haddock"),
    "multimod-v1": ("--make", "-o", "T26615", "T26615", "-O",
                    "-v1", "-fspec-constr", "-ddump-simpl",
                    "-dsuppress-uniques"),
    "dppr-cols": ("-c", "T21755.hs", "-O0",
                  "-fno-worker-wrapper", "-ddump-simpl",
                  "-dppr-cols=99999", "-dsuppress-uniques"),
}


def retained_command(tail: tuple[str, ...]) -> str:
    """One retained upstream printed command for the owned parser."""
    return ("cd /tmp/cluster-run && "
            + shlex.join([PYTHON, "-B", ADAPTER, *tail]))


class HelperPinRegressionTests(unittest.TestCase):
    """Regression leg: the thin entry must bind its helpers."""

    def test_helper_pins_match_checkout_bytes(self) -> None:
        # Failing-first reproducer: at the pre-fix HEAD three pins
        # mismatch, so plan_run refuses every invocation -- including
        # the cluster shapes -- with "bound source/helper mismatch".
        # The same sha_file the entry gates on is used here, so this
        # cannot drift from the gate it pins.
        for relative, wanted in runentry.HELPERS.items():
            with self.subTest(helper=relative):
                self.assertEqual(runentry.sha_file(ROOT / relative),
                                 wanted)

    def test_upstream_pins_still_match(self) -> None:
        # The pinned upstream side of the same gate must keep
        # matching: the fix reconciles helper pins only and must not
        # disturb the upstream binding.
        for relative, wanted in runentry.UPSTREAM.items():
            with self.subTest(upstream=relative):
                self.assertEqual(
                    runentry.sha_file(runentry.PINNED_SOURCE / relative),
                    wanted)

    @unittest.skipUnless(sys.platform == "darwin", "thin entry is Darwin-only")
    @unittest.skipUnless(runentry.PINNED_SOURCE.is_dir(),
                         "pinned GHC source absent here")
    @unittest.skipUnless(runentry.PINNED_PYTHON.is_file(),
                         "pinned Python absent here")
    def test_plan_run_clears_the_binding_gate(self) -> None:
        # Behavioral leg through the real plan_run: with the pins
        # stale it raises exactly the helper-mismatch refusal; with
        # the pins reconciled it proceeds past binding (and then
        # refuses later at install probing, which needs no install
        # here -- any refusal *other* than the helper mismatch is
        # the pass criterion).
        with tempfile.TemporaryDirectory(prefix="w147-prevm-") as raw:
            # Resolve the scratch root first: on macOS $TMPDIR may
            # name a symlinked path (/tmp -> /private/tmp) and the
            # entry requires canonical paths throughout.
            tmp = str(Path(raw).resolve())
            work = Path(tmp) / "work"
            work.mkdir(mode=0o700)
            assert stat.S_IMODE(work.stat().st_mode) & 0o077 == 0
            compiler_profile = Path(tmp) / "compiler.sb"
            runtime_profile = Path(tmp) / "runtime.sb"
            compiler_profile.write_text("compiler-profile-bytes\n")
            runtime_profile.write_text("runtime-profile-bytes\n")
            args = runentry.parser().parse_args(
                ["--work-root", str(work),
                 "--directory", "codeGen/should_run",
                 "--only", "cgrun003"])
            environ = {
                "GHC_JVM_NATIVE_PLAN_LEASED": "1",
                # No installed compiler here on purpose: binding must
                # pass (or fail) before install probing matters.
                "GHC_JVM_TEST_COMPILER": "/nonexistent/bin/compiler",
                "GHC_JVM_TEST_COMPILER_PROFILE": str(compiler_profile),
                "GHC_JVM_TEST_RUNTIME_PROFILE": str(runtime_profile),
            }
            with mock.patch.object(sys, "executable", PYTHON):
                with self.assertRaises(Exception) as ctx:
                    runentry.plan_run(args, environ)
        self.assertNotIn("bound source/helper mismatch", str(ctx.exception))


class ClusterShapePositiveTests(unittest.TestCase):
    """Positive (+) leg: the owned seam round-trips cluster shapes."""

    def test_cluster_commands_parse_byte_exact(self) -> None:
        # The ledger attributes these exact pixel failures through
        # this owned parser; every token -- including -haddock, the
        # -ddump-* spellings, -v1, and -dppr-cols payloads -- must
        # survive verbatim, in order, with no rewrite or drop.
        for name, tail in CLUSTER_COMMANDS.items():
            with self.subTest(shape=name):
                self.assertEqual(
                    runentry.observed_compiler_arguments(
                        retained_command(tail), ADAPTER), tail)

    def test_harness_env_channels_preserved(self) -> None:
        # The driver env the entry builds (shared child_environment
        # helper, also used by the wrapper launch) must carry the
        # channels the cluster compiles need: the common-flag
        # channels, the selected compiler record, and ordinary
        # locale/path entries, byte-identical.
        env = {"PATH": "/usr/bin:/bin", "HOME": "/tmp/home",
               "LANG": "en_US.UTF-8", "LC_ALL": "en_US.UTF-8",
               "TEST_HC_OPTS": "-O0 -dcore-lint",
               "EXTRA_HC_OPTS": "-haddock",
               "GHC_JVM_TEST_COMPILER": "/install/bin/compiler"}
        clean = wrapper.child_environment(env)
        for key, value in env.items():
            with self.subTest(channel=key):
                self.assertEqual(clean[key], value)

    def test_wrapper_dual_channel_fragment_stable(self) -> None:
        # The jar-backend driver fragment keeps carrying the wrapper
        # command through both channels (effective flag plus config
        # record); the cluster's compile rows configure through this
        # exact fragment shape.
        fragment = runentry.wrapper_channel_argv(
            True, runentry.PINNED_PYTHON,
            SCRIPTS / "ghc_testsuite_target_wrapper.py")
        self.assertEqual(len(fragment), 4)
        self.assertEqual(fragment[0], "--target-wrapper")
        self.assertEqual(fragment[2], "--config")
        self.assertTrue(fragment[3].startswith("target_wrapper="))
        self.assertIn("ghc_testsuite_target_wrapper.py", fragment[1])
        self.assertIn("ghc_testsuite_target_wrapper.py", fragment[3])


class FailClosedNegativeTests(unittest.TestCase):
    """Negative (-) leg: corrupt shapes and bytes still refuse."""

    def test_malformed_retained_commands_refuse(self) -> None:
        good = retained_command(CLUSTER_COMMANDS["haddockA001"])
        cases: list[str] = [
            good.replace(ADAPTER, ADAPTER + " ", 1) + " " + ADAPTER,
            good + "; echo pwned",
            good + " | tee out",
            good + " && echo pwned",
            good + " $EXTRA",
            good + " `id`",
            good + " # comment",
            good + " < in.txt extra",
            "x" * 65537,
            good + "\0",
        ]
        for index, command in enumerate(cases):
            with self.subTest(case=index):
                with self.assertRaises(ValueError):
                    runentry.observed_compiler_arguments(command, ADAPTER)

    def test_tampered_helper_bytes_fail_the_pin(self) -> None:
        # The gate the fix re-binds must still bite: one flipped
        # byte anywhere in a helper no longer matches its pin, so a
        # silently substituted helper can never ride as the bound one.
        for relative, wanted in runentry.HELPERS.items():
            with self.subTest(helper=relative):
                raw = (ROOT / relative).read_bytes()
                self.assertEqual(hashlib.sha256(raw).hexdigest(), wanted)
                tampered = raw[:-1] + (b"\x00" if raw[-1:] != b"\x00" else b"\x01")
                self.assertNotEqual(
                    hashlib.sha256(tampered).hexdigest(), wanted)

    def test_injection_and_credential_env_stripped(self) -> None:
        # Fail-closed direction of the shared env helper: VM
        # injection and credential carriers never reach the driver
        # or the launched target, however cased.
        env = {"JAVA_TOOL_OPTIONS": "-Xmx9g",
               "java_tool_options": "-Xmx9g",
               "LD_PRELOAD": "/tmp/evil.so",
               "NIX_REMOTE": "daemon",
               "NPM_TOKEN": "secret",
               "CARGO_REGISTRIES_X_TOKEN": "secret",
               "DYLD_INSERT_LIBRARIES": "/tmp/evil.dylib"}
        clean = wrapper.child_environment(env)
        for key in env:
            with self.subTest(channel=key):
                self.assertNotIn(key, clean)

    def test_wrapper_runtime_refusals_unchanged(self) -> None:
        # The wrapper's runtime fail-closed surface is untouched by
        # the pin fix: nonempty GHCRTS and NUL program args still
        # refuse instead of launching.
        with self.assertRaises(wrapper.Refused):
            wrapper.check_arguments(["prog"], {"GHCRTS": "-H64m"})
        with self.assertRaises(wrapper.Refused):
            wrapper.check_arguments(["pro\0g"], {})


if __name__ == "__main__":
    unittest.main()
