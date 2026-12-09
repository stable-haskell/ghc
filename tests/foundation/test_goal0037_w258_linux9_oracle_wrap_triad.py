#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""w258-09: Linux-sandbox oracle wrap probe triad (Goal 0037).

``nix build -L .#native-ghc`` on ``x86_64-linux-9`` failed in stage1 with::

    Warning: cannot determine version of .../e4-bootstrap-ghc/bin/ghc : ""
    Error: [Cabal-1008] The program 'ghc' version >=7.0.1 is required ...

Root cause: the ``e4-bootstrap-ghc/bin/ghc`` wrap script execs
``nix/optp_out_stable.py`` for EVERY invocation, including pure-query
probes (``--numeric-version`` / ``--print-libdir`` / ``--abi-hash``).
``main()`` unconditionally ran the Paths placeholder and the tool-Paths
normalize step before execing the real GHC. The normalize step resolves
the drv-declared out by globbing ``/nix/store/*-oracle*.drv`` -- a glob
that is always empty inside the Linux Nix sandbox (verified live:
``GLOB_EMPTY``), while Darwin (no sandbox) sees the current ``.drv``.
Resolution raised ``ValueError``, which ``main()`` does not catch (only
``OptPOutStableError``), so the probe died with an uncaught traceback,
EMPTY stdout, and a nonzero exit -- exactly the Cabal symptom. The same
unguarded resolution killed every non-tool compile in the sandbox too,
since it ran before collection.

Fix (``nix/optp_out_stable.py``, ``nix/tool_paths_out_normalize.py``):

* pure-query probes skip both file-mutating steps (queries never compile
  and never read ``Paths_*.hs`` inputs);
* ``normalize_tool_paths_hs_to_declared_out`` collects first and returns
  ``[]`` when no tool ``Paths_*.hs`` inputs exist (no resolution needed);
* when tool inputs exist but the declared out is unresolvable, inputs
  are left byte-identical instead of crashing (normal sandbox builds
  have live == declared, so the rewrite would be identity; a
  ``--check`` mismatch still surfaces loudly at output comparison).

The ``resolve_declared_out*`` fail-closed layer is unchanged.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: ``--numeric-version`` / ``--print-libdir`` probes through
  the real helper subprocess with an unresolvable oracle ``out``
  (sandbox shape) exit 0 with the version on stdout and no traceback
  (failed before the fix: nonzero exit, empty stdout, ``ValueError``).
* positive (+): non-tool compiles skip resolution; tool ``Paths`` files
  stay byte-identical when unresolvable; bootstrap ``-j1`` coercion and
  query ``passthrough`` transform semantics are unchanged.
* negative (-): mixed query+source and unknown ``--print-*`` are not
  pure queries; the resolve layer still refuses unmatched outs; unknown
  helper flags still fail closed with rc 2.
"""

from __future__ import annotations

import importlib.util
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OPTP = ROOT / "nix" / "optp_out_stable.py"
NORMALIZE = ROOT / "nix" / "tool_paths_out_normalize.py"
PLACEHOLDER = ROOT / "nix" / "paths_out_placeholder.py"
ORACLE = "ghc-jvm-native-oracle-9.14"
# Well-formed oracle store path matching no real .drv (sandbox shape:
# the Linux sandbox glob finds zero oracle .drvs, so ANY live out is
# unresolvable there; 'a' * 32 is equally unmatched where drvs exist).
SANDBOX_OUT = "/nix/store/" + "a" * 32 + "-" + ORACLE


def load_mod(path, name):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class OracleWrapSandboxProbeTests(unittest.TestCase):
    """Regression: pure-query probes survive unresolvable drv discovery."""

    def _run_helper_probe(self, user_argv):
        """Run the REAL helper file as a subprocess (production exec shape).

        Returns (rc, stdout, stderr). Caller asserts the Cabal-visible
        contract: rc 0 and non-empty stdout.
        """
        with tempfile.TemporaryDirectory(prefix="w258-q-") as td:
            tdp = Path(td)
            fake = tdp / "fake-ghc"
            # NOTE: the wrap contract (pinned by
            # test_fake_ghc_records_original_optp_no_shadow) prefixes host
            # queries with -fobject-determinism, so match any argv slot.
            fake.write_text(
                "#!/bin/sh\n"
                'for a in "$@"; do\n'
                '  if [ "$a" = "--numeric-version" ]; then echo "9.8.4"; exit 0; fi\n'
                '  if [ "$a" = "--print-libdir" ]; then echo "/fake/lib"; exit 0; fi\n'
                "done\n"
                'echo "unexpected: $@" >&2; exit 3\n',
                encoding="utf-8",
            )
            fake.chmod(0o755)
            env = dict(os.environ)
            env["out"] = SANDBOX_OUT
            env.pop("GHC_JVM_ORACLE_DRV", None)
            env["GHC_JVM_PATHS_OUT_PLACEHOLDER"] = str(PLACEHOLDER)
            env["GHC_JVM_TOOL_PATHS_NORMALIZE"] = str(NORMALIZE)
            proc = subprocess.run(
                [
                    sys.executable,
                    str(OPTP),
                    "--real-ghc",
                    str(fake),
                    "--out",
                    SANDBOX_OUT,
                    "--",
                    *user_argv,
                ],
                cwd=str(tdp),
                env=env,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
            )
            return proc.returncode, proc.stdout, proc.stderr

    def test_regression_numeric_version_probe(self) -> None:
        rc, out, err = self._run_helper_probe(["--numeric-version"])
        self.assertNotIn(b"Traceback", err)
        self.assertEqual(rc, 0)
        self.assertEqual(out, b"9.8.4\n")

    def test_regression_print_libdir_probe(self) -> None:
        rc, out, err = self._run_helper_probe(["--print-libdir"])
        self.assertNotIn(b"Traceback", err)
        self.assertEqual(rc, 0)
        self.assertEqual(out, b"/fake/lib\n")


class OracleWrapPositiveTests(unittest.TestCase):
    """Positive (+): sandbox-safe behavior and preserved compile semantics."""

    def test_positive_non_tool_compile_skips_resolution(self) -> None:
        mod = load_mod(NORMALIZE, "w258_tool_paths_out_normalize")
        old_out, old_drv = os.environ.get("out"), os.environ.pop(
            "GHC_JVM_ORACLE_DRV", None
        )
        try:
            os.environ["out"] = SANDBOX_OUT
            with tempfile.TemporaryDirectory(prefix="w258-nt-") as td:
                argv = ["--make", "-O2", "Main.hs"]
                self.assertEqual(
                    mod.normalize_tool_paths_hs_to_declared_out(argv, td), []
                )
        finally:
            if old_drv is not None:
                os.environ["GHC_JVM_ORACLE_DRV"] = old_drv
            if old_out is None:
                os.environ.pop("out", None)
            else:
                os.environ["out"] = old_out

    def test_positive_tool_paths_left_byte_identical_when_unresolvable(
        self,
    ) -> None:
        mod = load_mod(NORMALIZE, "w258_tool_paths_out_normalize2")
        old_out, old_drv = os.environ.get("out"), os.environ.pop(
            "GHC_JVM_ORACLE_DRV", None
        )
        try:
            os.environ["out"] = SANDBOX_OUT
            with tempfile.TemporaryDirectory(prefix="w258-tp-") as td:
                hs = Path(td) / "Paths_hsc2hs.hs"
                body = (
                    "module Paths_hsc2hs where\n"
                    'libdir = "' + SANDBOX_OUT + '/lib"\n'
                ).encode("utf-8")
                hs.write_bytes(body)
                argv = ["--make", str(hs)]
                self.assertEqual(
                    mod.normalize_tool_paths_hs_to_declared_out(argv, td), []
                )
                self.assertEqual(hs.read_bytes(), body)
        finally:
            if old_drv is not None:
                os.environ["GHC_JVM_ORACLE_DRV"] = old_drv
            if old_out is None:
                os.environ.pop("out", None)
            else:
                os.environ["out"] = old_out

    def test_positive_bootstrap_compile_still_coerces_j1(self) -> None:
        optp = load_mod(OPTP, "w258_optp_out_stable_pos")
        with tempfile.TemporaryDirectory(prefix="w258-c3-") as td:
            (Path(td) / "X.hs").write_text("module X where\n", encoding="utf-8")
            args, _, _ = optp.ghc_argv_after_transform(
                ["--make", "-j8", "X.hs"],
                SANDBOX_OUT,
                td,
                had_response_file=False,
                created=[],
                inject_object_determinism=False,
            )
        self.assertNotIn("-j8", args)
        self.assertIn("-j1", args)
        self.assertNotIn(optp.OBJDET, args)

    def test_positive_query_transform_still_passthrough(self) -> None:
        optp = load_mod(OPTP, "w258_optp_out_stable_pos2")
        with tempfile.TemporaryDirectory(prefix="w258-pt-") as td:
            out = str(Path(td) / "out")
            os.makedirs(out)
            result = optp.transform(["--numeric-version"], out, td)
        self.assertTrue(result.passthrough)
        self.assertEqual(result.argv, ["--numeric-version"])
        self.assertEqual(result.created, [])


class OracleWrapNegativeTests(unittest.TestCase):
    """Negative (-): fail-closed boundaries around the query skip."""

    def test_negative_mixed_query_plus_source_not_passthrough(self) -> None:
        optp = load_mod(OPTP, "w258_optp_out_stable_neg")
        self.assertFalse(
            optp.is_pure_query_passthrough(["--numeric-version", "Dummy.hs"])
        )
        self.assertFalse(
            optp.is_pure_query_passthrough(["--print-libdir", "-c"])
        )

    def test_negative_unknown_print_not_passthrough(self) -> None:
        optp = load_mod(OPTP, "w258_optp_out_stable_neg2")
        self.assertFalse(
            optp.is_pure_query_passthrough(["--print-global-package-db"])
        )
        self.assertFalse(optp.is_pure_query_passthrough(["--info"]))

    def test_negative_resolve_layer_still_refuses_unmatched_out(self) -> None:
        mod = load_mod(NORMALIZE, "w258_tool_paths_out_normalize_neg")
        old_out, old_drv = os.environ.get("out"), os.environ.pop(
            "GHC_JVM_ORACLE_DRV", None
        )
        try:
            os.environ["out"] = SANDBOX_OUT
            with self.assertRaises(ValueError):
                mod.resolve_declared_out(None)
        finally:
            if old_drv is not None:
                os.environ["GHC_JVM_ORACLE_DRV"] = old_drv
            if old_out is None:
                os.environ.pop("out", None)
            else:
                os.environ["out"] = old_out

    def test_negative_unknown_helper_flag_fails_closed(self) -> None:
        optp = load_mod(OPTP, "w258_optp_out_stable_neg3")
        with tempfile.TemporaryDirectory(prefix="w258-hf-") as td:
            old = os.getcwd()
            os.chdir(td)
            try:
                rc = optp.main(["--bogus-flag"])
            finally:
                os.chdir(old)
        self.assertEqual(rc, 2)


if __name__ == "__main__":
    unittest.main()
