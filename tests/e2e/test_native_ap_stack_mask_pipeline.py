# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native/JVM AP_STACK mask observations, without a desired-mask golden.

The maintained fixture checks genuine MVar parking, cancellation, non-replay
and sharing. Native -O0/-O1 stdout supplies the mask oracle; disagreement fails
before installed compilation. Both copied-only JAR launches must match those
exact bytes. Reused helpers own compiler/runtime limits, sandboxes and cleanup.

Admitted selector (missing lease/profile/install fails, never passes as a skip):
  python3 -B -m unittest \
    test_native_ap_stack_mask_pipeline.NativeApStackMaskPipeline.test_mask_resume -v

Compilation, native/JVM execution and actual observation tuples are UNRUN.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import re
import shutil
import sys
import unittest
import uuid
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


basics = _load("installed_cli_basics_for_ap_stack_mask",
               ROOT / "tests/e2e/test_native_installed_cli_basics.py")
common = basics.common
demo, plan_mvp, jvm_sandbox = basics.demo, basics.plan_mvp, common.jvm_sandbox
FIXTURE = ROOT / "tests/e2e/fixtures/ap_stack_mask_resume/Main.hs"
FIXTURE_SHA256 = "354cb5ee3245846af4ec5f3acb3024d67d1a7350bca5ba5121b9e5749048ef80"
MODES = (("UnmaskedResume", 101, "Unmasked"),
         ("UninterruptibleResume", 202, "MaskedUninterruptible"))
GUARDS = (
    "reached BlockedOnMVar before cancellation",
    "caught ThreadKilled outside UPDATE",
    "interrupted after prefix and before suffix",
    "entered chosen resumer mask",
    "resumed same thunk without prefix replay",
    "later force shares result and IO suffix",
)
MASK = rb"(Unmasked|MaskedInterruptible|MaskedUninterruptible)"


def _observations(test: unittest.TestCase, label: str, stdout: bytes) -> list[dict]:
    """Validate the closed source format, retaining every observed mask byte."""
    test.assertIsInstance(stdout, bytes)
    lines = stdout.splitlines(keepends=True)
    test.assertEqual(len(lines), 16, f"{label}: expected twelve guards and four observations")
    observed = []
    for index, (mode, token, before) in enumerate(MODES):
        start = index * 8
        test.assertEqual(lines[start:start + 6],
                         [f"ok {mode} {guard}\n".encode("ascii") for guard in GUARDS],
                         f"{label}: fixture setup/non-replay/sharing failed for {mode}")
        test.assertEqual(lines[start + 6],
                         f"{mode} initial-inner-mask=Just MaskedInterruptible\n".encode("ascii"))
        pattern = (re.escape(f"{mode} before={before} result=Observation {token} ".encode("ascii"))
                   + MASK + rb" " + MASK + rb" after=" + MASK + rb" outside=" + MASK + rb"\n")
        match = re.fullmatch(pattern, lines[start + 7])
        test.assertIsNotNone(match, f"{label}: malformed mask observation: {lines[start + 7]!r}")
        assert match is not None
        observed.append({"mode": mode, "token": token, "before": before,
                         "body": match[1].decode("ascii"),
                         "after_inner": match[2].decode("ascii"),
                         "caller_after": match[3].decode("ascii"),
                         "outside": match[4].decode("ascii")})
    return observed


class NativeApStackMaskPipeline(unittest.TestCase):
    def test_mask_resume(self) -> None:
        self.assertTrue(FIXTURE.is_file(), f"missing maintained fixture: {FIXTURE}")
        source = FIXTURE.read_bytes()
        self.assertEqual(hashlib.sha256(source).hexdigest(), FIXTURE_SHA256,
                         "the independently reviewed AP_STACK mask fixture changed")
        try:
            pro = basics._prologue(self, "ap-stack-mask")
        except unittest.SkipTest as exc:
            self.fail(f"acceptance prerequisites missing; refusing skip: {exc}")

        names = ("native-o0", "native-o1", "installed", "copy", "run",
                 "native-o0-tmp", "native-o0-home", "native-o1-tmp", "native-o1-home")
        work = {name: demo.fresh_work(self, "ap-stack-mask-" + name + "-") for name in names}
        for name in ("native-o0", "native-o1", "installed"):
            (work[name] / "Main.hs").write_bytes(source)
            self.assertEqual((work[name] / "Main.hs").read_bytes(), source)
        self.assertEqual(list(work["copy"].iterdir()), [])
        self.assertEqual(list(work["run"].iterdir()), [])
        native_envs = {level: basics._sealed_env(self, work[f"native-{level}-tmp"],
                                                work[f"native-{level}-home"])
                       for level in ("o0", "o1")}
        for env in (*native_envs.values(), pro.env):
            self.assertNotIn("GHCRTS", env)
        bins = {level: work[f"native-{level}"] / "ap-stack-mask" for level in ("o0", "o1")}
        jar = work["installed"] / "ApStackMask.jar"
        copied = work["copy"] / ("ApStackMask-" + uuid.uuid4().hex + ".jar")
        commands = {
            "native_o0_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                                  "-O0", "-rtsopts", "Main.hs", "-o", str(bins["o0"])],
            "native_o1_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                                  "-O1", "-rtsopts", "Main.hs", "-o", str(bins["o1"])],
            "installed_compile": [str(pro.cli), "+RTS", "-M384m", "-RTS",
                                  "-O1", "Main.hs", "-o", str(jar)],
            "native_o0_run": [str(bins["o0"]), "+RTS", "-M384m", "-RTS"],
            "native_o1_run": [str(bins["o1"]), "+RTS", "-M384m", "-RTS"],
            "java_run_1": [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
            "java_run_2": [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
        }
        files = {
            "acceptance_test": Path(__file__), "installed_cli_basics": Path(basics.__file__),
            "generic_e2e_helpers": Path(common.__file__),
            "tree_helpers": Path(common.tree_helpers.__file__),
            "canonical_helper": Path(common.canonical.__file__),
            "shared_helpers": Path(common.shared.__file__),
            "demo_helper": Path(demo.__file__), "plan_admission_helper": Path(plan_mvp.__file__),
            "sandbox_helper": Path(jvm_sandbox.__file__),
            "procgroup_helper": ROOT / "scripts/procgroup.py",
            "environment_helper": ROOT / "scripts/agent_env.py",
            "fixture": FIXTURE, "compiler_profile": pro.profile,
            "native_ghc": basics.PINNED_GHC, "installed_native_cli": pro.cli,
            "installed_java": pro.java, "installed_jdk_record": pro.jdk_record,
            "installed_jdk_release": pro.jdk_release,
            **{name + "_source": work[name] / "Main.hs"
               for name in ("native-o0", "native-o1", "installed")},
        }
        bindings = {name: common._file_binding(path) for name, path in files.items()}
        (pro.logdir / "inputs.json").write_text(json.dumps({
            "files": bindings, "commands": commands, "fixture_sha256": FIXTURE_SHA256,
            "oracle": "fresh pinned native -O0 and -O1 stdout; masks are never normalized",
            "compile_flags": "ordinary -O0/-O1 source; native-only -rtsopts enables heap bound",
            "installed_selection": "ordinary source compile; no forced worker/plan",
            "jar_copy_rule": "only the fresh compiled jar is copied; unrelated empty run cwd",
            "outer_admission": "existing bound controller/lease/profile/resource supervision required",
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")

        native_stdout = {}
        native_observations = {}
        native_artifacts = {}
        for level in ("o0", "o1"):
            compiled = common._run_compiler(
                self, pro.logdir, f"native-{level}-compile", commands[f"native_{level}_compile"],
                work[f"native-{level}"], common.COMPILE_TIMEOUT, native_envs[level], pro.profile)
            demo.retain_build(pro.logdir, f"native-{level}",
                              work[f"native-{level}"] / "Main.hs", bins[level])
            self.assertEqual(compiled.returncode, 0, f"native -{level.upper()} compile failed: {pro.logdir}")
            self.assertTrue(bins[level].is_file(), f"fresh native binary missing: {level}")
            native_artifacts[level] = common._file_binding(bins[level])
            run_log = pro.logdir / f"native-{level}-run"
            run_log.mkdir()
            result = common._run_native_oracle(self, run_log, commands[f"native_{level}_run"],
                                               bins[level], work[f"native-{level}-home"])
            self.assertIsNone(result.ended, f"native -{level.upper()}: {result.ended}")
            self.assertEqual(result.status, 0, f"native -{level.upper()} failed: {pro.logdir}")
            self.assertEqual(result.stderr, b"", f"native -{level.upper()} stderr: {result.stderr!r}")
            native_observations[level] = _observations(self, f"native -{level.upper()}", result.stdout)
            native_stdout[level] = result.stdout
        self.assertEqual(native_stdout["o0"], native_stdout["o1"],
                         "native -O0/-O1 observations disagree; no mask normalization permitted")
        (pro.logdir / "native-observations.json").write_text(json.dumps(
            native_observations, sort_keys=True, indent=2) + "\n", encoding="utf-8")

        compiled = basics._compile(self, pro, "installed-compile",
                                  commands["installed_compile"], work["installed"])
        demo.retain_build(pro.logdir, "installed", work["installed"] / "Main.hs", jar)
        self.assertEqual(compiled.returncode, 0, f"installed source compile failed: {pro.logdir}")
        self.assertTrue(jar.is_file(), f"fresh installed JAR missing: {pro.logdir}")
        self.assertFalse(copied.is_relative_to(pro.cli.parent.parent))
        shutil.copy2(jar, copied)
        jar_sha = hashlib.sha256(jar.read_bytes()).hexdigest()
        self.assertEqual(hashlib.sha256(copied.read_bytes()).hexdigest(), jar_sha)
        self.assertEqual(list(work["copy"].iterdir()), [copied])
        outputs = []
        profiles = {}
        for number in (1, 2):
            before_tmp, before_home = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
            result = basics._run_jar(self, pro, f"jar-run-{number}",
                                     commands[f"java_run_{number}"], work["run"])
            self.assertEqual(result.returncode, 0, f"copied JAR run {number} failed: {pro.logdir}")
            self.assertEqual(result.stderr, b"", f"copied JAR run {number} stderr={result.stderr!r}")
            _observations(self, f"copied JAR run {number}", result.stdout)
            for level in ("o0", "o1"):
                self.assertEqual(result.stdout, native_stdout[level],
                                 f"copied JAR run {number} differs from native -{level.upper()}")
            outputs.append(result.stdout)
            profiles[str(number)] = common._file_binding(pro.logdir / f"jar-run-{number}.sb")
            self.assertEqual(demo.snapshot_tree(pro.tmp), before_tmp, "runtime left TMPDIR residue")
            self.assertEqual(demo.snapshot_tree(pro.home), before_home, "runtime left HOME residue")
        self.assertEqual(outputs[0], outputs[1])
        self.assertEqual(list(work["run"].iterdir()), [], "runtime changed unrelated run cwd")
        self.assertEqual(list(work["copy"].iterdir()), [copied])
        self.assertEqual(hashlib.sha256(copied.read_bytes()).hexdigest(), jar_sha)
        self.assertEqual(hashlib.sha256(jar.read_bytes()).hexdigest(), jar_sha)
        common._assert_file_bindings(self, bindings)
        common._assert_file_bindings(self, native_artifacts)
        (pro.logdir / "result.json").write_text(json.dumps({
            "jar_sha256": jar_sha, "runtime_profiles": profiles,
            "stdout_sha256": hashlib.sha256(outputs[0]).hexdigest(),
            "native_executables": native_artifacts,
            "native_observations": native_observations, "copied_jar_launches": 2,
            "mask_policy": "observed native bytes; no desired mask tuple asserted",
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")


if __name__ == "__main__":
    unittest.main()
