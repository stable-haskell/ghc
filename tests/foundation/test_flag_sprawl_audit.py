# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Unit and live-repo tests for the flag-sprawl audit (TODO.md lines 513-516).

Covers Java/Haskell/Python/shell/Makefile extraction patterns, dead-flag vs
test-only vs hot-path classification, ``--check`` drift detection, ``--write``
determinism, and a live-repo ``--check`` green run.

Fixture repositories use a small shared synthetic vocabulary
(``ghcjvm.fixture.*``, ``GHC_JVM_FIXTURE_*``) so the audit's own test source
adds only a handful of clearly test-only rows to the live registry.
"""

import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    import sys as _sys

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    _sys.modules[name] = mod  # dataclasses need a registered module on py3.9
    spec.loader.exec_module(mod)
    return mod


audit = _load("audit_flag_sprawl")

ALPHA = "ghcjvm.fixture.alpha"
BETA = "ghcjvm.fixture.beta"
GAMMA = "ghcjvm.fixture.gamma"
ENV_A = "GHC_JVM_FIXTURE_A"
ENV_B = "GHC_JVM_FIXTURE_B"
ENV_C = "GHC_JVM_FIXTURE_C"


def write_tree(root: Path, files: dict) -> None:
    for rel, content in files.items():
        path = root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")


def scan_files(files: dict):
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        write_tree(root, files)
        return audit.scan_root(root)


def occ_index(flags):
    """{(kind, name): {role: [(path, line)]}} for assertions."""
    out = {}
    for (kind, name), flag in flags.items():
        roles = {}
        for o in flag.occurrences:
            roles.setdefault(o.role, []).append((o.path, o.line))
        out[(kind, name)] = roles
    return out


class ExtractionTest(unittest.TestCase):
    def test_java_getboolean_is_prod_read_with_false_default(self):
        flags = scan_files(
            {"jvm/rts/src/ghcjvm/rts/Fixture.java": f"boolean v = Boolean.getBoolean(\"{ALPHA}\");\n"}
        )
        idx = occ_index(flags)
        self.assertIn(("sysprop", ALPHA), idx)
        self.assertEqual(len(idx[("sysprop", ALPHA)]["read"]), 1)
        path, line = idx[("sysprop", ALPHA)]["read"][0]
        self.assertEqual((path, line), ("jvm/rts/src/ghcjvm/rts/Fixture.java", 1))
        entries = audit.build_inventory(flags)
        by_name = {e.name: e for e in entries if e.kind == "sysprop"}
        self.assertEqual(by_name[ALPHA].default, "false")
        self.assertEqual(by_name[ALPHA].prod_reads, 1)

    def test_java_getproperty_two_arg_default(self):
        flags = scan_files(
            {"jvm/rts/src/ghcjvm/rts/Fixture.java": f'String v = System.getProperty("{BETA}", "true");\n'}
        )
        entries = audit.build_inventory(flags)
        by_name = {e.name: e for e in entries if e.kind == "sysprop"}
        self.assertEqual(by_name[BETA].default, "true")

    def test_java_parse_boolean_form(self):
        flags = scan_files(
            {
                "jvm/rts/src/ghcjvm/rts/Fixture.java": (
                    f"boolean v = Boolean.parseBoolean(System.getProperty(\"{GAMMA}\", \"true\"));\n"
                )
            }
        )
        idx = occ_index(flags)
        self.assertIn(("sysprop", GAMMA), idx)
        self.assertIn("read", idx[("sysprop", GAMMA)])

    def test_java_getinteger_default(self):
        flags = scan_files(
            {"jvm/rts/src/ghcjvm/rts/Fixture.java": f'int n = Integer.getInteger("{GAMMA}", 24);\n'}
        )
        entries = audit.build_inventory(flags)
        by_name = {e.name: e for e in entries if e.kind == "sysprop"}
        self.assertEqual(by_name[GAMMA].default, "24")

    def test_cli_override_with_value_in_scripts(self):
        flags = scan_files({"scripts/fixture_run.sh": f"java -D{ALPHA}=true -jar app.jar\n"})
        idx = occ_index(flags)
        self.assertIn("override", idx[("sysprop", ALPHA)])
        entries = audit.build_inventory(flags)
        by_name = {e.name: e for e in entries if e.kind == "sysprop"}
        # scripts/ is production side, override from scripts counts too
        self.assertGreaterEqual(by_name[ALPHA].override_refs, 1)

    def test_bare_literal_constant_def_is_mention(self):
        flags = scan_files(
            {"jvm/rts/src/ghcjvm/rts/Fixture.java": f'static final String P = "{BETA}";\n'}
        )
        idx = occ_index(flags)
        self.assertIn("mention", idx[("sysprop", BETA)])

    def test_class_name_string_is_not_a_flag(self):
        flags = scan_files(
            {
                "jvm/rts/test/ghcjvm/rts/FixtureCheck.java": (
                    'String c = "ghcjvm.compiler.FixtureWidget";\n'
                    'Object o = Class.forName("ghcjvm.rts.FixtureThing");\n'
                )
            }
        )
        names = [name for (kind, name) in flags if kind == "sysprop"]
        self.assertNotIn("ghcjvm.compiler.FixtureWidget", names)
        self.assertNotIn("ghcjvm.rts.FixtureThing", names)

    def test_uppercase_segment_never_a_property(self):
        self.assertFalse(audit._is_property_name("ghcjvm.compiler.Foo"))
        self.assertTrue(audit._is_property_name(ALPHA))
        self.assertTrue(audit._is_property_name("ghcjvm.fixture.deepCamelCase"))
        self.assertFalse(audit._is_property_name("ghcjvm"))
        self.assertFalse(audit._is_property_name("ghcjvm.codegen."))

    def test_env_lookupenv_haskell_is_prod_read(self):
        flags = scan_files(
            {"native-hs/fixture/Fixture.hs": f'  mCfg <- lookupEnv "{ENV_A}"\n'}
        )
        idx = occ_index(flags)
        self.assertIn(("env", ENV_A), idx)
        self.assertIn("read", idx[("env", ENV_A)])

    def test_env_system_getenv_java(self):
        flags = scan_files(
            {"jvm/rts/src/ghcjvm/rts/Fixture.java": f'String h = System.getenv("{ENV_A}");\n'}
        )
        idx = occ_index(flags)
        self.assertIn("read", idx[("env", ENV_A)])

    def test_env_os_environ_python_with_default(self):
        flags = scan_files(
            {"scripts/fixture_probe.py": f'import os\nv = os.environ.get("{ENV_B}", "dflt")\n'}
        )
        entries = audit.build_inventory(flags)
        by_name = {e.name: e for e in entries if e.kind == "env"}
        self.assertIn("read", occ_index(flags)[("env", ENV_B)])
        self.assertEqual(by_name[ENV_B].default, "dflt")

    def test_env_shell_ref_is_mention(self):
        flags = scan_files({"scripts/fixture_run.sh": f'echo "home=${{{ENV_C}}}"\n'})
        idx = occ_index(flags)
        self.assertIn(("env", ENV_C), idx)

    def test_env_export_is_set(self):
        flags = scan_files({"scripts/fixture_run.sh": f"export {ENV_C}=1\n"})
        idx = occ_index(flags)
        self.assertIn("set", idx[("env", ENV_C)])

    def test_env_dynamic_prefix_skipped(self):
        flags = scan_files({"scripts/fixture_run.sh": "echo ${GHC_JVM_FIXTURE_}\n"})
        self.assertNotIn(("env", "GHC_JVM_FIXTURE_"), flags)

    def test_compiler_fjvm_target_with_value(self):
        flags = scan_files({"native-hs/fixture/Fixture.hs": '      | "-fjvm-target=" `isPrefixOf` arg =\n'})
        idx = occ_index(flags)
        self.assertIn(("compiler-flag", "-fjvm-target"), idx)

    def test_compiler_fclr_main_value(self):
        flags = scan_files({"tests/fixture_cli.py": 'args = ["-fclr-main=Acme.App"]\n'})
        entries = audit.build_inventory(flags)
        by_name = {e.name: e for e in entries if e.kind == "compiler-flag"}
        self.assertIn("Acme.App", by_name["-fclr-main"].values_seen)

    def test_compiler_link_mode_values_merged(self):
        flags = scan_files(
            {
                "jvm/compiler/test/ghcjvm/compiler/FixtureCheck.java": (
                    '"--link-mode=cas-condy", "--link-mode=aot"\n'
                )
            }
        )
        entries = audit.build_inventory(flags)
        by_name = {e.name: e for e in entries if e.kind == "compiler-flag"}
        self.assertEqual(by_name["--link-mode"].test_refs, 1)
        self.assertIn("cas-condy", by_name["--link-mode"].values_seen)
        self.assertIn("aot", by_name["--link-mode"].values_seen)

    def test_compiler_dmstg_lint(self):
        flags = scan_files({"native-hs/fixture/Fixture.hs": "  runWith [\"-dmstg-lint\"]\n"})
        self.assertIn(("compiler-flag", "-dmstg-lint"), occ_index(flags))

    def test_excluded_dirs_are_skipped(self):
        flags = scan_files(
            {
                "jvm/rts/src/.build/Ghost.java": f'boolean v = Boolean.getBoolean("{ALPHA}");\n',
                "tests/oracle/ghost.py": f'x = "-D{ALPHA}=true"\n',
                "scripts/target/ghost.sh": f'echo "-D{ALPHA}=1"\n',
                "native-hs/dist-foo/Ghost.hs": f'm = lookupEnv "{ENV_A}"\n',
            }
        )
        self.assertNotIn(("sysprop", ALPHA), flags)
        self.assertNotIn(("env", ENV_A), flags)


class ClassificationTest(unittest.TestCase):
    def _flag(self, kind, name, prod=True):
        occs = []
        if prod:
            occs.append(audit.Occurrence("jvm/rts/src/ghcjvm/rts/F.java", 1, "read", True, "get"))
        else:
            occs.append(audit.Occurrence("tests/fixture_t.py", 1, "read", True, "get"))
        return audit.Flag(kind=kind, name=name, occurrences=occs)

    def test_keep_user_curated_driver_flag(self):
        bucket, _ = audit.classify(self._flag("compiler-flag", "-fjvm-target"))
        self.assertEqual(bucket, "keep-user")

    def test_keep_user_safety_contract(self):
        bucket, rationale = audit.classify(self._flag("sysprop", "ghcjvm.allowUserFfi"))
        self.assertEqual(bucket, "keep-user")
        self.assertIn("allowlist", rationale)

    def test_keep_diagnostic_heuristic(self):
        bucket, _ = audit.classify(self._flag("sysprop", "ghcjvm.fixture.traceFoo"))
        self.assertEqual(bucket, "keep-diagnostic")

    def test_retire_dead_when_test_only(self):
        bucket, rationale = audit.classify(
            self._flag("sysprop", "ghcjvm.fixture.ghost", prod=False)
        )
        self.assertEqual(bucket, "retire-dead")
        self.assertIn("production", rationale)

    def test_retire_dead_for_prefix_placeholder(self):
        flag = audit.Flag(
            kind="sysprop",
            name="ghcjvm.fixture",
            occurrences=[
                audit.Occurrence("scripts/fixture_run.sh", 3, "override", False, "-Dflag")
            ],
        )
        bucket, _ = audit.classify(flag)
        self.assertEqual(bucket, "retire-dead")

    def test_retire_commit_default_for_experimental_wave_switch(self):
        bucket, rationale = audit.classify(self._flag("sysprop", "ghcjvm.fixture.waveX"))
        self.assertEqual(bucket, "retire-commit-default")
        self.assertIn("commit", rationale)

    def test_env_with_prod_readers_never_retire_commit_default(self):
        bucket, _ = audit.classify(self._flag("env", ENV_A))
        self.assertIn(bucket, ("keep-user", "keep-diagnostic"))


class CheckWriteTest(unittest.TestCase):
    def _fixture_repo(self, tmp, extra=None):
        files = {
            "jvm/rts/src/ghcjvm/rts/Fixture.java": (
                f'boolean a = Boolean.getBoolean("{ALPHA}");\n'
                f'String b = System.getProperty("{BETA}", "dflt");\n'
            ),
            "tests/test_fixture_probe.py": f'import os\nv = os.environ.get("{ENV_A}")\n',
            "Makefile": f"run:\n\techo {ENV_A}\n",
        }
        files.update(extra or {})
        write_tree(Path(tmp), files)
        return Path(tmp)

    def test_check_detects_unregistered_secret_flag(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = self._fixture_repo(tmp)
            reg = Path(tmp) / "registry.json"
            rep = Path(tmp) / "report.md"
            self.assertEqual(audit.cmd_write(root, reg, rep), 0)
            before = json.loads(reg.read_text(encoding="utf-8"))
            self.assertNotIn("ghcjvm.secretNewFlag", [f["name"] for f in before["flags"]])
            with open(root / "jvm/rts/src/ghcjvm/rts/Fixture.java", "a", encoding="utf-8") as fh:
                fh.write('boolean s = Boolean.getBoolean("ghcjvm.secretNewFlag");\n')
            self.assertEqual(audit.cmd_check(root, reg), 1)

    def test_check_passes_when_in_sync(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = self._fixture_repo(tmp)
            reg = Path(tmp) / "registry.json"
            rep = Path(tmp) / "report.md"
            self.assertEqual(audit.cmd_write(root, reg, rep), 0)
            self.assertEqual(audit.cmd_check(root, reg), 0)

    def test_write_is_deterministic(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = self._fixture_repo(
                tmp, {"scripts/extra_probe.py": f'x = "-D{ALPHA}=true"\n'}
            )
            reg1, rep1 = Path(tmp) / "r1.json", Path(tmp) / "r1.md"
            reg2, rep2 = Path(tmp) / "r2.json", Path(tmp) / "r2.md"
            self.assertEqual(audit.cmd_write(root, reg1, rep1), 0)
            self.assertEqual(audit.cmd_write(root, reg2, rep2), 0)
            self.assertEqual(reg1.read_bytes(), reg2.read_bytes())
            self.assertEqual(rep1.read_bytes(), rep2.read_bytes())

    def test_live_repo_check_passes(self):
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stdout + proc.stderr)
        self.assertIn("--check OK", proc.stdout)


if __name__ == "__main__":
    unittest.main()
