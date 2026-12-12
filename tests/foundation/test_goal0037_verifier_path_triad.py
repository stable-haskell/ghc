# SPDX-License-Identifier: Apache-2.0
"""Exercise the exact systemd command without starting an unconfined checker."""
from pathlib import Path
from unittest import TestCase
from unittest.mock import patch

from scripts import check_goal0037_libraries as checks


class LinuxVerifiers(TestCase):
    checker = Path("/build/G37LibLlvmNumIntCheck")

    def test_regression_systemd_does_not_inherit_nix_shell(self):
        folder = "/nix/store/example-llvm-21/bin"
        with patch.object(checks.sys, "platform", "linux"), \
                patch.object(checks.shutil, "which", side_effect=lambda x: folder + "/" + x), \
                patch.object(Path, "resolve", autospec=True, side_effect=lambda p, **kw: p), \
                patch.object(checks.subprocess, "run") as invoke:
            checks.run_check(self.checker)
        command = invoke.call_args.args[0]
        self.assertIn("--setenv=PATH=" + folder, command)
        self.assertIn("PrivateNetwork=yes", command)
        self.assertIn("ProtectSystem=strict", command)
        self.assertEqual(command[-2:], ["--", str(self.checker)])

    def test_positive_unrelated_checker_has_no_path_override(self):
        with patch.object(checks.shutil, "which") as find:
            self.assertEqual(checks.linux_verifiers("JvmProductionPartappCheck"), [])
            find.assert_not_called()

    def test_negative_missing_unpinned_and_mixed_tools(self):
        opt = "/nix/store/example-llvm-21/bin/opt"
        for pair in ([opt, None], ["/usr/bin/opt"], [opt, "/nix/store/other/bin/llvm-bcanalyzer"]):
            with self.subTest(pair=pair), patch.object(checks.shutil, "which", side_effect=pair), \
                    patch.object(Path, "resolve", autospec=True, side_effect=lambda p, **kw: p), \
                    self.assertRaises(SystemExit):
                checks.linux_verifiers(self.checker.name)
