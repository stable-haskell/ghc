#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W0.3: BUILD_ROOT layout, atomic module builds, gate composition, ready→report.

Failing-first against the shared wipe `rm -rf .build/jvm`, against a
`ready` that stops at the first `check` failure, and against a relative
BUILD_ROOT reaching ghc_jvm tool paths (B3-1).
"""
from __future__ import annotations

import importlib.util
import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MAKEFILE = ROOT / "Makefile"


def _makefile() -> str:
    return MAKEFILE.read_text(encoding="utf-8")


def _recipe(target: str) -> str:
    lines = _makefile().splitlines()
    for i, line in enumerate(lines):
        if re.match(rf"^{re.escape(target)}:", line):
            body: list[str] = []
            for rest in lines[i + 1 :]:
                if not rest.startswith("\t") and not (body and body[-1].endswith("\\")):
                    break
                body.append(rest)
            return "\n".join(body)
    raise AssertionError(f"no target {target}")


def _prereqs(target: str) -> list[str]:
    text = _makefile()
    m = re.search(rf"^{re.escape(target)}:([^#\n]*)", text, re.M)
    if m is None:
        raise AssertionError(f"no target {target}")
    return m.group(1).split()


def _load_ghc_jvm(env_build_root: str | None):
    """Load ghc_jvm.py under a controlled BUILD_ROOT env (fresh module each time)."""
    path = ROOT / "scripts" / "ghc_jvm.py"
    env_before = os.environ.get("BUILD_ROOT")
    try:
        if env_build_root is None:
            os.environ.pop("BUILD_ROOT", None)
        else:
            os.environ["BUILD_ROOT"] = env_build_root
        spec = importlib.util.spec_from_file_location(
            f"ghc_jvm_under_test_{env_build_root!r}", path
        )
        assert spec is not None and spec.loader is not None
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        return mod
    finally:
        if env_before is None:
            os.environ.pop("BUILD_ROOT", None)
        else:
            os.environ["BUILD_ROOT"] = env_before


class BuildRootLayoutTests(unittest.TestCase):
    def test_build_root_defaults_relative_then_abspath(self) -> None:
        text = _makefile()
        self.assertRegex(text, r"(?m)^BUILD_ROOT\s*\?=\s*\.build\s*$")
        # (?m) must lead the pattern: Python 3.11+ rejects mid-alternation
        # global flags (B3R-1). Makefile uses $(abspath $(BUILD_ROOT)).
        self.assertRegex(
            text,
            r"(?m)^override BUILD_ROOT\s*:=\s*\$\(abspath \$\(BUILD_ROOT\)\)\s*$",
        )

    def test_makefile_exports_absolute_build_root(self) -> None:
        """`make` must print an absolute BUILD_ROOT even when defaulted."""
        import subprocess

        with tempfile.TemporaryDirectory(prefix="w0.3-make-br-") as td:
            probe = Path(td) / "probe.mk"
            # Include the real Makefile so BUILD_ROOT override applies; BSD and
            # GNU make both accept a second -f for the probe recipe.
            probe.write_text(
                f'include {MAKEFILE.as_posix()}\n'
                '__br:\n'
                '\t@printf "%s\\n" "$(BUILD_ROOT)"\n',
                encoding="utf-8",
            )
            r = subprocess.run(
                ["make", "--no-print-directory", "-f", str(probe), "__br"],
                cwd=str(ROOT),
                capture_output=True,
                text=True,
            )
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        printed = r.stdout.strip().splitlines()[-1]
        self.assertTrue(
            Path(printed).is_absolute(),
            f"BUILD_ROOT from make must be absolute, got {printed!r}",
        )
        self.assertTrue(
            printed.endswith(".build") or printed.endswith("/.build"),
            printed,
        )

    def test_ghc_jvm_resolves_relative_build_root_to_absolute(self) -> None:
        """Negative scenario from B3-1: BUILD_ROOT=.build must still be absolute."""
        mod = _load_ghc_jvm(".build")
        self.assertTrue(mod.FRONTEND.is_absolute(), mod.FRONTEND)
        self.assertTrue(str(mod.FRONTEND).startswith(str(ROOT)))
        self.assertIn(".build", str(mod.FRONTEND))

    def test_ghc_jvm_unset_build_root_is_absolute(self) -> None:
        mod = _load_ghc_jvm(None)
        self.assertTrue(mod.FRONTEND.is_absolute())
        self.assertTrue(str(mod.FRONTEND).startswith(str(ROOT)))

    def test_ghc_jvm_absolute_build_root_honoured(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w0.3-br-") as td:
            abs_root = str(Path(td).resolve())
            mod = _load_ghc_jvm(abs_root)
            self.assertEqual(mod.FRONTEND, Path(abs_root) / "frontend" / "bin" / "ghc-jvm-frontend")

    def test_worktree_build_root_cannot_enter_another_checkout(self) -> None:
        """A WP that inherits the main checkout's BUILD_ROOT is refused."""
        sys_path = str(ROOT / "scripts")
        if sys_path not in sys.path:
            sys.path.insert(0, sys_path)
        import build_root_guard

        with tempfile.TemporaryDirectory(prefix="w0.3-main-") as main_td:
            main = Path(main_td).resolve()
            leaked = main / ".build"
            with tempfile.TemporaryDirectory(prefix="w0.3-wp-") as wp_td:
                wp = Path(wp_td).resolve()
                self.assertEqual(
                    build_root_guard.foreign_checkout(leaked, wp, [main]),
                    main,
                )
                self.assertIsNone(
                    build_root_guard.foreign_checkout(wp / ".build", wp, [main])
                )
                scratch = Path(tempfile.mkdtemp(prefix="w0.3-scratch-"))
                try:
                    self.assertIsNone(
                        build_root_guard.foreign_checkout(scratch, wp, [main])
                    )
                finally:
                    scratch.rmdir()
            self.assertIsNone(
                build_root_guard.foreign_checkout(leaked, main, [wp])
            )
            nested = main / ".worktrees" / "wp"
            self.assertIsNone(
                build_root_guard.foreign_checkout(nested / ".build", nested, [main]),
                "a nested worktree may use its own .build",
            )
            self.assertEqual(
                build_root_guard.foreign_checkout(main / ".build", nested, [main]),
                main,
            )

    def test_git_silence_refuses_build_root(self) -> None:
        """Fail closed when git cannot list worktrees."""
        sys_path = str(ROOT / "scripts")
        if sys_path not in sys.path:
            sys.path.insert(0, sys_path)
        import build_root_guard

        with tempfile.TemporaryDirectory(prefix="w0.3-nogit-") as td:
            with self.assertRaises(SystemExit) as raised:
                build_root_guard.other_worktrees(Path(td))
            self.assertIn("REFUSE", str(raised.exception))

    def test_jvm_recipe_does_not_wipe_shared_build_tree(self) -> None:
        """Negative: the historical shared wipe must not remain."""
        body = _recipe("jvm")
        self.assertNotIn("rm -rf .build/jvm", body)
        self.assertNotIn("rm -rf $(BUILD_ROOT)/jvm\n", body)
        self.assertNotIn("rm -rf $(BUILD_ROOT)/jvm ", body)

    def test_module_build_targets_exist(self) -> None:
        text = _makefile()
        for name in (
            "rts-build",
            "rts-build-fast",
            "compiler-build",
            "compiler-build-fast",
            "frontend-build",
            "check-rts",
            "check-compiler",
            "check-jstg",
            "check-frontend",
            "check-infra",
            "check-records",
        ):
            self.assertRegex(text, rf"(?m)^{re.escape(name)}:", msg=f"missing {name}")

    def test_gate_units_union_equals_check_leaves(self) -> None:
        """B3-5: compute the union of gate-* prereqs and compare to check."""
        text = _makefile()
        gate_names = re.findall(r"(?m)^(gate-[a-z0-9-]+):", text)
        self.assertTrue(gate_names, "no gate-* targets")
        # Exclude check-* aliases; only gate-* contribute to the union.
        union: set[str] = set()
        for gate in gate_names:
            for leaf in _prereqs(gate):
                # Skip recursive gate aliases if any.
                if leaf.startswith("gate-"):
                    continue
                union.add(leaf)
        check_line = re.search(r"(?m)^check:([^\n#]*)", text)
        self.assertIsNotNone(check_line)
        check_leaves = set(check_line.group(1).split())
        self.assertEqual(
            sorted(union - check_leaves),
            [],
            f"gate-* leaves not in check: {sorted(union - check_leaves)}",
        )
        self.assertEqual(
            sorted(check_leaves - union),
            [],
            f"check leaves in no gate-* (orphan): {sorted(check_leaves - union)}",
        )
        self.assertIn("backend-tests", union)

    def test_ready_depends_on_check_report_not_fail_fast_check(self) -> None:
        prereqs = _prereqs("ready")
        self.assertIn("check-report", prereqs)
        self.assertNotIn("check", prereqs)

    def test_ready_wires_conformance_mutation_check_not_fast_check(self) -> None:
        """W1.GOV-CM-ready: committed mutants keep running under make ready.

        Operator (W1.11-r2 review): wire conformance-mutation-check into ready
        (builds jars) — not into the fast check / CHECKS leaf set.
        """
        prereqs = _prereqs("ready")
        self.assertIn(
            "conformance-mutation-check",
            prereqs,
            "make ready must run conformance-mutation-check so committed "
            "conformance/mutants/** keep killing",
        )
        self.assertIn(
            "manifest-fresh-check",
            prereqs,
            "make ready must refuse content commits after the last MANIFEST refresh",
        )
        lines = _makefile().splitlines()
        checks_tokens: list[str] = []
        for i, line in enumerate(lines):
            if not line.startswith("CHECKS :="):
                continue
            blob = line.split(":=", 1)[1]
            j = i
            while blob.rstrip().endswith("\\"):
                j += 1
                blob = blob.rstrip()[:-1] + " " + lines[j]
            checks_tokens = blob.split()
            break
        self.assertTrue(checks_tokens, "CHECKS := not found")
        self.assertNotIn(
            "conformance-mutation-check",
            checks_tokens,
            "conformance-mutation-check must stay out of CHECKS (not fast path)",
        )
        check_line = re.search(r"(?m)^check: ([^#\n]+)", _makefile())
        self.assertIsNotNone(check_line)
        self.assertNotIn(
            "conformance-mutation-check",
            check_line.group(1).split(),
            "conformance-mutation-check must stay out of check: (not fast path)",
        )
        self.assertNotIn(
            "manifest-fresh-check",
            check_line.group(1).split(),
            "PG-1: live manifest freshness is ready-only, not make check",
        )
        self.assertNotIn(
            "manifest-fresh-check",
            checks_tokens,
            "PG-1: manifest-fresh-check must stay out of CHECKS",
        )

    def test_worktree_bootstrap_and_wp_next_targets_exist(self) -> None:
        text = _makefile()
        self.assertRegex(text, r"(?m)^worktree-bootstrap:")
        self.assertRegex(text, r"(?m)^wp-next:")
        # B3-8: no state/leases wiring in this tip.
        self.assertNotRegex(text, r"(?m)^gate-lease-")

    def test_wave0_suite_check_targets_exist(self) -> None:
        text = _makefile()
        for name in (
            "bench-check",
            "primops-check",
            "conformance-check",
            "jstg-reader-check",
        ):
            self.assertRegex(text, rf"(?m)^{re.escape(name)}:", msg=f"missing {name}")


class AtomicReplaceDirTests(unittest.TestCase):
    def test_staging_uses_mkdtemp_not_fixed_building_name(self) -> None:
        src = (ROOT / "scripts" / "jvm_module_build_fast.py").read_text(encoding="utf-8")
        self.assertIn("mkdtemp", src)
        self.assertNotIn('final.name + ".building"', src)
        self.assertIn("mkstemp", src)
        self.assertNotIn('.jar.tmp"', src)
        self.assertNotIn("with_suffix(\".jar.tmp\")", src)
        install = (ROOT / "scripts" / "jvm_module_install_nix.py").read_text(encoding="utf-8")
        self.assertIn("mkdtemp", install)
        self.assertIn("mkstemp", install)
        self.assertNotIn('final.name + ".building"', install)
        self.assertNotIn("with_suffix(\".jar.tmp\")", install)

    def test_install_nix_loud_offline_fallback_contract(self) -> None:
        """GATE attempt 3 / option (c): offline unrealisable → LOUD *-fast."""
        install = (ROOT / "scripts" / "jvm_module_install_nix.py").read_text(
            encoding="utf-8"
        )
        self.assertIn("--offline", install)
        self.assertIn('"--max-jobs"', install)
        self.assertIn('"0"', install)
        self.assertIn("W0.3 STOPGAP", install)
        self.assertIn("jvm_module_build_fast.py", install)
        self.assertIn("W0.3-NIX-OFFLINE-FALLBACK-", install)
        self.assertIn("CalledProcessError", install)
        self.assertIn("FileNotFoundError", install)
        # Must not invite source builds of unrealised stdenv (GATE attempt 4 hang).
        self.assertNotRegex(install, r'"--max-jobs",\s*\n\s*"1"')
    def test_install_nix_falls_back_when_nix_build_fails(self) -> None:
        """Failing-first: a failed offline nix build must invoke *-fast + marker."""
        import importlib.util
        import io
        from unittest import mock

        path = ROOT / "scripts" / "jvm_module_install_nix.py"
        spec = importlib.util.spec_from_file_location("jvm_module_install_nix_ut", path)
        assert spec is not None and spec.loader is not None
        mod = importlib.util.module_from_spec(spec)
        with tempfile.TemporaryDirectory(prefix="w03-fallback-") as td:
            env_before = os.environ.get("BUILD_ROOT")
            os.environ["BUILD_ROOT"] = td
            try:
                spec.loader.exec_module(mod)

                def boom(*_a, **_k):
                    raise subprocess.CalledProcessError(1, ["nix", "build"])

                fast_calls: list[list[str]] = []

                def fake_run(cmd, *a, **k):
                    if cmd and Path(str(cmd[0])).name.startswith("python") and len(cmd) >= 3:
                        if "jvm_module_build_fast" in str(cmd[1]):
                            fast_calls.append(list(cmd))
                            # Pretend fast builder succeeded without compiling.
                            return mock.Mock(returncode=0)
                    if (
                        cmd
                        and len(cmd) >= 4
                        and Path(str(cmd[0])).name == "git"
                        and "worktree" in cmd
                        and "list" in cmd
                    ):
                        root = str(ROOT.resolve())
                        return mock.Mock(
                            returncode=0,
                            stdout=f"worktree {root}\nHEAD abc\nbranch refs/heads/master\n",
                            stderr="",
                        )
                    raise AssertionError(f"unexpected subprocess.run: {cmd!r}")

                buf = io.StringIO()
                with mock.patch.object(mod, "nix_build", side_effect=boom):
                    with mock.patch.object(mod.subprocess, "run", side_effect=fake_run):
                        with mock.patch.object(mod.sys, "stdout", buf):
                            with mock.patch.object(mod.sys, "stderr", buf):
                                rc = mod.main(["rts"])
                self.assertEqual(rc, 0)
                self.assertEqual(len(fast_calls), 1)
                self.assertEqual(fast_calls[0][-1], "rts")
                marker = Path(td) / "W0.3-NIX-OFFLINE-FALLBACK-ghc-jvm-rts.txt"
                self.assertTrue(marker.is_file(), marker)
                self.assertIn("W0.3 STOPGAP", buf.getvalue())
            finally:
                if env_before is None:
                    os.environ.pop("BUILD_ROOT", None)
                else:
                    os.environ["BUILD_ROOT"] = env_before

    def test_compiler_test_runs_compiler_abi_check_not_test_f(self) -> None:
        """B3R-4 / B3-11: compiler-test must run CompilerAbiCheck."""
        body = _recipe("compiler-test")
        self.assertIn("CompilerAbiCheck", body)
        self.assertNotIn("test -f", body)
        self.assertIn("compiler-test-build", body)
        text = _makefile()
        self.assertRegex(text, r"(?m)^rts-iface-check:")
        self.assertIn("RtsIfaceCheck", _recipe("rts-iface-check"))
        check_line = re.search(r"(?m)^check:([^\n#]*)", text)
        self.assertIsNotNone(check_line)
        leaves = check_line.group(1).split()
        self.assertIn("rts-iface-check", leaves)
        self.assertIn("compiler-test", leaves)

    def test_suite_leaves_are_unguarded(self) -> None:
        """B3R-3: no fail-open `if [ -d tests/... ]` on suite leaves."""
        for name in (
            "bench-check",
            "primops-check",
            "conformance-check",
            "jstg-reader-check",
        ):
            body = _recipe(name)
            self.assertNotIn("if [ -d tests/", body, name)
            self.assertNotIn("absent", body, name)


if __name__ == "__main__":
    unittest.main()
