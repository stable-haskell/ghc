# SPDX-License-Identifier: Apache-2.0
"""`scripts/run_spike_gates.py` is what makes a green `make ready` mean the
spikes passed. It had NO test, and was hardened twice on manual probes alone.

Two defects it has actually shipped, both of which these tests guard:

  * it printed "spikes: all gates passed" and exited 0 when NO SPIKE RAN -- a
    spike directory without a Makefile returned 0 silently, and an unknown
    `--only` selected nothing and also returned 0;
  * it DISCOVERED each spike's gate target by taking the first of
    check/verify/test present, so adding a `check:` alias to a spike would
    silently drop the sub-targets its real gate runs.

These are structural assertions over the module, not a full gate run: invoking
the real thing compiles six spikes and takes minutes, which is why the earlier
end-to-end control lived in the supervisor's hands rather than in this suite.
"""
from __future__ import annotations

import importlib.util
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def load(name: str, rel: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / rel)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


class RunSpikeGatesTests(unittest.TestCase):
    def setUp(self):
        self.mod = load("rsg", "scripts/run_spike_gates.py")
        self.cmp = load("csa", "scripts/compare_spike_artifacts.py")

    def test_every_tracked_spike_has_a_named_gate_target(self):
        """A spike whose gate is not NAMED would have its target guessed."""
        missing = sorted(set(self.cmp.TRACKED) - set(self.mod.GATE_TARGET))
        self.assertEqual(missing, [], "these spikes would fall back to guessing")

    def test_reachability_gate_is_verify_not_check(self):
        """`verify` carries negative, crosscheck, crosscheck-control and mutants.

        A `check:` alias in that Makefile would have been selected by the old
        discovery logic, dropping all four with nothing able to notice: the
        artifact those targets guard records nothing about the R7 controls.
        """
        self.assertEqual(self.mod.GATE_TARGET.get("reachability"), "verify")

    def test_gate_target_refuses_an_unnamed_spike(self):
        with self.assertRaises(SystemExit) as ctx:
            self.mod.gate_target("not-a-real-spike", ROOT / "Makefile")
        self.assertIn("NO NAMED GATE TARGET", str(ctx.exception))

    def test_gate_target_refuses_when_the_named_target_is_absent(self):
        """Naming a target the Makefile does not declare must fail loudly."""
        with self.assertRaises(SystemExit) as ctx:
            # spikes/stack declares `check`; ROOT/Makefile does not declare it
            # in the form the checker looks for at line start with that name.
            self.mod.gate_target("reachability", ROOT / "spikes" / "stack" / "Makefile")
        self.assertIn("MISSING GATE TARGET", str(ctx.exception))

    def test_runner_clears_its_scratch_tree(self):
        """A spike that stops emitting an artifact must not pass on a stale copy."""
        src = (ROOT / "scripts" / "run_spike_gates.py").read_text(encoding="utf-8")
        self.assertIn("shutil.rmtree", src,
                      "the scratch tree must be removed before each run")

    def test_missing_makefile_is_a_failure_not_a_silent_zero(self):
        src = (ROOT / "scripts" / "run_spike_gates.py").read_text(encoding="utf-8")
        self.assertIn("NO MAKEFILE", src)
        self.assertNotIn("if not makefile.is_file():\n        return 0", src,
                         "a spike without a Makefile must not return success")

    def test_runner_asserts_the_tracked_spikes_actually_ran(self):
        src = (ROOT / "scripts" / "run_spike_gates.py").read_text(encoding="utf-8")
        self.assertIn("SPIKES NOT RUN", src,
                      "reporting a pass requires knowing the spikes ran")

    def test_runner_uses_procgroup_and_sanitized_env(self):
        """IN-2 / IF-7: child env from spike_env must not carry credentials."""
        import os
        import subprocess
        import sys
        import tempfile

        with tempfile.TemporaryDirectory() as td:
            dest = Path(td) / "art"
            dest.mkdir()
            # Poison the parent process environment; spike_env must strip it.
            poisoned = dict(os.environ)
            poisoned["GITHUB_TOKEN"] = "should-not-reach-child"
            poisoned["SSH_AUTH_SOCK"] = "/tmp/fake-agent.sock"
            old = dict(os.environ)
            try:
                os.environ.clear()
                os.environ.update(poisoned)
                env = self.mod.spike_env(dest)
            finally:
                os.environ.clear()
                os.environ.update(old)
            self.assertNotIn("GITHUB_TOKEN", env)
            self.assertNotIn("SSH_AUTH_SOCK", env)
            self.assertEqual(env.get("SPIKE_ARTIFACT_DIR"), str(dest.resolve()))
            # Observe the env a real child receives (not a source-text grep).
            probe = (
                "import os, sys\n"
                "bad = [k for k in ('GITHUB_TOKEN', 'SSH_AUTH_SOCK') if k in os.environ]\n"
                "sys.exit(0 if not bad else 1)\n"
            )
            r = subprocess.run(
                [sys.executable, "-c", probe],
                env=env,
                capture_output=True,
                text=True,
                timeout=30,
            )
            self.assertEqual(
                r.returncode,
                0,
                f"child saw credentials: stdout={r.stdout!r} stderr={r.stderr!r}",
            )
            # run_one must go through procgroup (timeout path covered separately).
            src = (ROOT / "scripts" / "run_spike_gates.py").read_text(encoding="utf-8")
            self.assertIn("procgroup", src)
            self.assertNotIn("os.environ.copy()", src)
            self.assertNotIn("subprocess.run(cmd", src)

    def test_sleeping_spike_fails_the_timeout(self):
        import tempfile

        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            spike = root / "spikes" / "classfile"
            spike.mkdir(parents=True)
            (spike / "Makefile").write_text(
                "check:\n\tsleep 30\n", encoding="utf-8"
            )
            # Pretend classfile is tracked so GATE_TARGET applies; compare skipped
            # because TRACKED may not list our temp tree — run_one only compares
            # when name is in TRACKED, which classfile is.
            scratch = root / "scratch"
            # Point the module's compare at a stub that says classfile is untracked
            # so we only exercise the timeout path.
            code = self.mod.run_one(root, spike, scratch, timeout=1)
            self.assertEqual(code, 124)

    def test_spike_child_cc_matches_parent_and_frozen_toolchain(self):
        """I4-1: spike_env must keep the dev-shell compiler identity.

        ``spikes/ffi/Makefile`` uses ``CC ?= clang``. GNU make's built-in
        ``CC`` has origin ``default``, so ``?=`` does not assign when ``CC``
        is unset and the recipe records ``command -v cc``. The frozen
        ``toolchain.txt`` records ``.../bin/clang``. ``compare_spike_artifacts``
        normalises only the store hash, so ``bin/cc`` and ``bin/clang``
        compare unequal and ``make ready`` stops at ffi.
        """
        import os
        import re
        import subprocess
        import tempfile

        parent_cc = os.environ.get("CC")
        self.assertTrue(parent_cc, "this test must run inside the dev shell, which exports CC")
        parent = subprocess.run(
            ["bash", "-c", 'command -v "$CC"'],
            capture_output=True,
            text=True,
            timeout=30,
            check=False,
        )
        self.assertEqual(parent.returncode, 0, parent.stderr)
        parent_path = parent.stdout.strip()
        self.assertTrue(parent_path.endswith("/clang"), parent_path)

        with tempfile.TemporaryDirectory() as td:
            dest = Path(td) / "art"
            dest.mkdir()
            env = self.mod.spike_env(dest)
        self.assertEqual(
            env.get("CC"),
            parent_cc,
            "spike_env dropped CC; ffi would record command -v cc",
        )
        if os.environ.get("CXX"):
            self.assertEqual(env.get("CXX"), os.environ["CXX"])
        child = subprocess.run(
            ["bash", "-c", 'command -v "$CC"'],
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
            check=False,
        )
        self.assertEqual(child.returncode, 0, child.stderr)
        self.assertEqual(child.stdout.strip(), parent_path)

        # spikes/ffi/Makefile:9 `CC ?= clang` does not override an environment
        # CC, and does not override make's built-in `cc` either. The path the
        # recipe writes is `command -v` of whichever of those is in force.
        cc_for_make = env.get("CC") or "cc"
        recorded = subprocess.run(
            ["bash", "-c", 'command -v "$CC_FOR_MAKE"'],
            env={**env, "CC_FOR_MAKE": cc_for_make},
            capture_output=True,
            text=True,
            timeout=30,
            check=False,
        )
        self.assertEqual(recorded.returncode, 0, recorded.stderr)
        frozen = (ROOT / "spikes" / "ffi" / "results" / "toolchain.txt").read_text(
            encoding="utf-8"
        )
        match = re.search(r"(?m)^cc_resolved_path\s+=\s+(\S+)", frozen)
        self.assertIsNotNone(match, "frozen toolchain.txt has no cc_resolved_path")
        self.assertEqual(
            self.cmp.nix_norm(recorded.stdout.strip()),
            self.cmp.nix_norm(match.group(1)),
        )


if __name__ == "__main__":
    unittest.main()
