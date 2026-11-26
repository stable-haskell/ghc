# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Unit and live-repo tests for the flag-sprawl audit (TODO.md lines 513-516).

Covers Java/Haskell/Python/shell/Makefile extraction patterns (including
``static final String`` property-constant indirection), dead-flag vs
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

    def test_keep_diagnostic_prof_output_report_path(self):
        """Regression: the Slice-3 ``-po`` report path keeps its
        diagnostic bucket (fails as ``retire-commit-default`` before
        the curated registration). Fragment-built name per this
        module's convention, so this test adds no registry rows."""
        name = "ghcjvm.rts." + "profOutput"
        bucket, rationale = audit.classify(self._flag("sysprop", name))
        self.assertEqual(bucket, "keep-diagnostic")
        self.assertIn("profiling", rationale)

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

class NamespacePrefixExclusionTriadTest(unittest.TestCase):
    """INV-QUAL-007 triad: trailing-dot namespace prefixes are not flags.

    Defect: Java package/class prefixes (``startsWith("ghcjvm.gen.")``,
    ``Class.forName("ghcjvm.compiler." + cls)``) and script prefix
    placeholders (``-Dghcjvm.codegen.`` tuples, ``-Dghcjvm.opt.*`` doc
    globs) were inventoried as phantom ``retire-dead`` flags
    (``ghcjvm.gen``, ``ghcjvm.codegen``, ``ghcjvm.compiler``,
    ``ghcjvm.loader``, ``ghcjvm.opt``, ``ghcjvm.rts``).

    regression leg: a tree replicating those exact shapes inventories
    zero stem flags.
    positive (+) leg: real leaf toggles sharing those files/lines are
    still detected with exact roles and counts (no weakening).
    negative (-) leg: malformed/adversarial prefix-adjacent inputs
    (bare ``ghcjvm.``, EOL-truncated ``-D``, uppercase segments, doc
    globs, ``+ leaf`` concatenation) are excluded fail-closed with no
    crash and no suppression of neighboring real flags.
    """

    # Fragment-built vocabulary: the raw file text below must contribute zero
    # live-registry rows itself (only inexact trailing-dot literals and
    # {PLACEHOLDERS}, never an exact leaf literal), matching the existing
    # fixture-vocabulary convention of this module.
    _FIX = "ghcjvm.fixture."
    _GEN = _FIX + "gen"
    _COMP = _FIX + "comp"
    _FRTS = _FIX + "rts"
    _CODEGEN = _FIX + "codegen"
    _LOADER = _FIX + "loader"
    _OPT = _FIX + "opt"
    _LEAF = _FIX + "leaf"

    STEMS = (
        _FIX[:-1],
        _GEN,
        _CODEGEN,
        _COMP,
        _LOADER,
        _FRTS,
    )

    LEAF = _LEAF

    PREFIX_TREE = {
        "jvm/rts/src/ghcjvm/rts/FixturePrefix.java": (
            f"boolean r = cls.startsWith(\"{_GEN}.\");\n"
            f"Object o = Class.forName(\"{_COMP}.\" + simple);\n"
            f"ClassDesc cd = ClassDesc.of(\"{_FRTS}.\" + cn);\n"
            f"boolean t = Boolean.getBoolean(\"{_LEAF}\");\n"
        ),
        "native-hs/fixture/FixturePrefix.hs": (
            "checkRtsClass cls =\n"
            f"  unless (cls == owner || \"{_FRTS}.\" `isPrefixOf` cls)\n"
            "    (Left \"outside\")\n"
        ),
        "scripts/fixture_prefix.py": (
            "PREFIXES = (\n"
            f"    \"{_CODEGEN}.\", \"{_LOADER}.\",\n"
            ")\n"
            f'"""Feed ``-D{_CODEGEN}.*`` into the driver."""\n'
            f"args = ['-D{_LEAF}=true']\n"
        ),
        "scripts/fixture_prefix_run.sh": (
            f"if tok.startswith((\"-D{_CODEGEN}.\", \"-D{_FRTS}.\")); then\n"
            f"  echo \"-D{_LEAF}=true\"\n"
            "fi\n"
        ),
    }

    def test_regression_prefix_shapes_inventory_no_stem(self):
        flags = scan_files(dict(self.PREFIX_TREE))
        names = {name for (kind, name) in flags if kind == "sysprop"}
        for stem in self.STEMS:
            self.assertNotIn(stem, names)

    def test_positive_leaf_flags_beside_prefixes_still_detected(self):
        flags = scan_files(dict(self.PREFIX_TREE))
        idx = occ_index(flags)
        self.assertIn(("sysprop", self.LEAF), idx)
        roles = idx[("sysprop", self.LEAF)]
        self.assertIn("read", roles)
        self.assertIn("override", roles)
        entries = audit.build_inventory(flags)
        by_name = {e.name: e for e in entries if e.kind == "sysprop"}
        self.assertEqual(by_name[self.LEAF].prod_reads, 1)
        self.assertGreaterEqual(by_name[self.LEAF].override_refs, 1)

    def test_negative_malformed_prefixes_fail_closed(self):
        flags = scan_files(
            {
                "jvm/rts/src/ghcjvm/rts/FixturePrefixEvil.java": (
                    'String a = "ghcjvm.";\n'
                    f'String b = "{self._CODEGEN}." + leaf;\n'
                    'String c = "GHCJVM.FIXTURE.";\n'
                    'String d = "ghcjvm.Fixture.Leaf";\n'
                    f'boolean t = Boolean.getBoolean("{self._LEAF}");\n'
                ),
                "scripts/fixture_prefix_evil.sh": (
                    f"java -D{self._CODEGEN}. -jar app.jar\n"
                    f'echo "-D{self._OPT}.{{leaf}}=true"\n'
                    f"java -D{self._LEAF}=false -jar app.jar\n"
                ),
            }
        )
        names = {name for (kind, name) in flags if kind == "sysprop"}
        for stem in ("ghcjvm", self._CODEGEN, self._OPT):
            self.assertNotIn(stem, names)
        # The neighboring real leaf survives the adversarial neighbors.
        self.assertIn(("sysprop", self.LEAF), flags)
        entries = audit.build_inventory(flags)
        by_name = {e.name: e for e in entries if e.kind == "sysprop"}
        self.assertEqual(by_name[self.LEAF].prod_reads, 1)

    def test_live_repo_check_passes(self):
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"), "--check"],
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stdout + proc.stderr)
        self.assertIn("--check OK", proc.stdout)


class MentionOnlyPhantomTriadTest(unittest.TestCase):
    """INV-QUAL-007 triad: mention-only engine/package literals are not switches.

    Defect: the ``ghcjvm.validator`` engine ID (``Validator.ENGINE_ID`` plus
    boot-CLI contract strings) was inventoried as a ``retire-commit-default``
    flag although no ``System.getProperty``/``getBoolean`` read and no ``-D``
    override exists anywhere: there is no lookup or branch to commit.

    regression leg: a synthetic tree replicating that exact shape (bare
    literal in prod-side sources, zero reads, zero overrides) classifies
    ``retire-dead`` with the phantom rationale, and the live registry row
    for the real engine ID sits in ``retire-dead`` (not
    ``retire-commit-default``).
    positive (+) leg: a real leaf toggle beside the phantom (one prod read
    plus one ``-D`` override) still lands in ``retire-commit-default`` with
    exact roles and counts (no weakening).
    negative (-) leg: mention-only inputs that gain an override stay
    committable, ``env`` mention-only names keep their bucket (the rule is
    ``sysprop``-scoped), and malformed literals (uppercase segments,
    trailing dot) stay excluded with no crash.
    """

    # Fragment-built vocabulary (same convention as above): concatenations
    # never form an exact leaf literal on one source line, so this module
    # contributes zero live-registry rows itself.
    _FIX = "ghcjvm.fixture."
    _PHANTOM = _FIX + "phantomEngine"
    _LEAF = _FIX + "phantomLeaf"
    _ENV = "GHC_JVM_FIXTURE_" + "PHANTOM"

    PHANTOM_TREE = {
        "jvm/validator/src/ghcjvm/validator/FixtureEngine.java": (
            "package ghcjvm.fixture;\n"
            f'  public static final String ENGINE_ID = "{_FIX + "phantomEngine"}";\n'
        ),
        "native-hs/boot/FixtureEngine.hs": (
            "module FixtureEngine where\n"
            f'engineId = "{_FIX + "phantomEngine"}"\n'
        ),
        "jvm/rts/src/ghcjvm/rts/FixtureLeaf.java": (
            f'boolean v = Boolean.getBoolean("{_FIX + "phantomLeaf"}");\n'
        ),
        "scripts/fixture_phantom_run.sh": (
            f'java "-D{_FIX + "phantomLeaf"}=true" -jar app.jar\n'
            f'echo "home=${{{_ENV}}}"\n'
        ),
    }

    def test_regression_phantom_classifies_retire_dead(self):
        flags = scan_files(dict(self.PHANTOM_TREE))
        entries = audit.build_inventory(flags)
        by_name = {e.name: e for e in entries if e.kind == "sysprop"}
        self.assertIn(self._PHANTOM, by_name)
        self.assertEqual(by_name[self._PHANTOM].bucket, "retire-dead")
        self.assertIn("phantom", by_name[self._PHANTOM].rationale)
        reg = json.loads(
            (REPO / "docs/reports/flag-sprawl-registry.json").read_text(encoding="utf-8")
        )
        live = {f["name"]: f for f in reg["flags"]}
        self.assertIn("ghcjvm.validator", live)
        self.assertEqual(live["ghcjvm.validator"]["bucket"], "retire-dead")

    def test_positive_leaf_beside_phantom_stays_commit_default(self):
        flags = scan_files(dict(self.PHANTOM_TREE))
        idx = occ_index(flags)
        self.assertIn("read", idx[("sysprop", self._LEAF)])
        self.assertIn("override", idx[("sysprop", self._LEAF)])
        entries = audit.build_inventory(flags)
        by_name = {e.name: e for e in entries if e.kind == "sysprop"}
        self.assertEqual(by_name[self._LEAF].bucket, "retire-commit-default")
        self.assertEqual(by_name[self._LEAF].prod_reads, 1)
        self.assertGreaterEqual(by_name[self._LEAF].override_refs, 1)

    def test_negative_override_keeps_commit_default_and_env_untouched(self):
        flags = scan_files(
            {
                "jvm/rts/src/ghcjvm/rts/FixturePhantomOverridden.java": (
                    f'static final String P = "{self._PHANTOM}";\n'
                ),
                "scripts/fixture_phantom_extra.sh": (
                    f'java "-D{self._PHANTOM}=true" -jar app.jar\n'
                ),
                "scripts/fixture_phantom_env.sh": f'echo "home=${{{self._ENV}}}"\n',
            }
        )
        entries = audit.build_inventory(flags)
        by_kind_name = {(e.kind, e.name): e for e in entries}
        # A mention that gains a real -D override stays committable.
        self.assertEqual(
            by_kind_name[("sysprop", self._PHANTOM)].bucket, "retire-commit-default"
        )
        # The rule is sysprop-scoped: env mention-only names keep their bucket.
        env_entry = by_kind_name[("env", self._ENV)]
        self.assertIn(env_entry.bucket, ("keep-user", "keep-diagnostic", "retire-dead"))
        # Malformed literals stay excluded with no crash.
        evil = scan_files(
            {
                "jvm/rts/src/ghcjvm/rts/FixturePhantomEvil.java": (
                    'String c = "ghcjvm.Fixture.Phantom";\n'
                    f'String d = "{self._FIX}";\n'
                ),
            }
        )
        evil_names = {name for (kind, name) in evil if kind == "sysprop"}
        self.assertNotIn("ghcjvm.Fixture.Phantom", evil_names)
        self.assertNotIn(self._FIX[:-1], evil_names)


class PropertyConstantTriadTest(unittest.TestCase):
    """INV-QUAL-007 triad: indirect reads/writes via ``static final`` constants.

    Defect: flags read only through a ``static final String <IDENT> =
    "ghcjvm..."`` field (same-file ``PROPERTY`` or class-qualified
    ``ClassName.PROPERTY``) reported ``0`` production readers and ``0`` test
    references — live case: the codegen refusal-histogram path flag (prod
    reads via ``System.getProperty(PROPERTY)``, test setup via a qualified
    ``PROPERTY`` reference). Direct-literal flags such as the
    import-bootstrap-force flag were unaffected and must not double count
    once resolution lands.

    regression leg: a synthetic tree replicating the exact indirect shape
    (constant def, unqualified + qualified reads, set/clear/remove,
    ``"-D" + CONST``) is counted exactly; the live repo shows nonzero
    production and test references for the real indirect flag while the
    direct-literal flag keeps its single production read.
    positive (+) leg: valid general inputs across the repaired path —
    unqualified reads with defaults, qualified reads, every override form,
    same-``PROPERTY``-name disambiguation across classes, and exact metric
    accuracy (reads/mentions/test/override counts plus default extraction).
    negative (-) leg: non-constant fields, unknown identifiers, unqualified
    names with no same-file definition, non-``ghcjvm`` values,
    uppercase-segment values, and trailing-dot stems all fail closed with
    zero reads and no crash.
    """

    # Fragment-built vocabulary (same convention as above): concatenations
    # never form an exact leaf literal on one source line, so this module
    # contributes zero live-registry rows itself.
    _FIX = "ghcjvm.fixture."
    _LEAF = _FIX + "constLeaf"
    _OTHER = _FIX + "constOther"
    _HIST_A = _FIX + "constHistA"
    _HIST_B = _FIX + "constHistB"
    _NEG = _FIX + "constNeg"
    _NONPROP = "com.example." + "NotAProp"
    _UP = "ghcjvm." + "Fixture.Widget"
    _HIST_LEAF = "ghcjvm.codegen." + "refusalHistogram"
    _IMP_LEAF = "ghcjvm.codegen." + "importBootstrapForce"

    INDIRECT_TREE = {
        "jvm/rts/src/fixture/rts/FixtureConst.java": (
            "package fixture;\n"
            "final class FixtureConst {\n"
            f'  static final String INDIRECT_PROP = "{_LEAF}";\n'
            f'  static final String OTHER_PROP = "{_OTHER}";\n'
            "  static boolean readIt() { return Boolean.getBoolean(INDIRECT_PROP); }\n"
            '  static String readOther() { return System.getProperty(OTHER_PROP, "dflt"); }\n'
            "}\n"
        ),
        "jvm/rts/test/fixture/rts/FixtureConstCheck.java": (
            "package fixture;\n"
            "final class FixtureConstCheck {\n"
            "  void t() {\n"
            '    System.setProperty(FixtureConst.INDIRECT_PROP, "true");\n'
            "    String v = System.getProperty(FixtureConst.INDIRECT_PROP);\n"
            "    System.clearProperty(FixtureConst.INDIRECT_PROP);\n"
            "    System.getProperties().remove(FixtureConst.INDIRECT_PROP);\n"
            '    java.util.List<String> cmd = java.util.List.of("-D" + FixtureConst.INDIRECT_PROP + "=1");\n'
            "    String key = FixtureConst.OTHER_PROP;\n"
            "  }\n"
            "}\n"
        ),
        "jvm/compiler/src/fixture/opt/FixtureHistA.java": (
            "package fixture;\n"
            "final class FixtureHistA {\n"
            f'  static final String PROPERTY = "{_HIST_A}";\n'
            "  static String readIt() { return System.getProperty(PROPERTY); }\n"
            "}\n"
        ),
        "jvm/compiler/src/fixture/opt/FixtureHistB.java": (
            "package fixture;\n"
            "final class FixtureHistB {\n"
            f'  static final String PROPERTY = "{_HIST_B}";\n'
            "  static String readIt() { return System.getProperty(FixtureHistB.PROPERTY); }\n"
            "}\n"
        ),
        "jvm/compiler/test/fixture/opt/FixtureHistCheck.java": (
            "package fixture;\n"
            "final class FixtureHistCheck {\n"
            "  void t() {\n"
            "    String v = System.getProperty(FixtureHistA.PROPERTY);\n"
            "    String w = FixtureHistB.PROPERTY;\n"
            "  }\n"
            "}\n"
        ),
    }

    NEGATIVE_TREE = {
        "jvm/rts/src/fixture/rts/FixtureNeg.java": (
            "package fixture;\n"
            "final class FixtureNeg {\n"
            f'  String dynamicField = "{_NEG}";\n'
            "  static String readParam(String p) { return System.getProperty(p); }\n"
            "  static String readBare() { return System.getProperty(PROPERTY); }\n"
            f'  static final String WIDGET = "{_UP}";\n'
            f'  static final String NS = "{_FIX}";\n'
            "}\n"
        ),
        "jvm/rts/test/fixture/rts/FixtureNegCheck.java": (
            "package fixture;\n"
            "final class FixtureNegCheck {\n"
            f'  static final String NOT_A_FLAG = "{_NONPROP}";\n'
            "  void t() { System.getProperty(NOT_A_FLAG); }\n"
            "}\n"
        ),
    }

    def test_regression_indirect_tree_counts_exactly(self):
        flags = scan_files(dict(self.INDIRECT_TREE))
        idx = occ_index(flags)
        entries = audit.build_inventory(flags)
        by_name = {(e.kind, e.name): e for e in entries}
        leaf = by_name[("sysprop", self._LEAF)]
        # Prod: constant def (mention) + one unqualified getBoolean read.
        self.assertEqual(leaf.prod_reads, 1)
        self.assertEqual(leaf.prod_mentions, 1)
        # Test: getProperty read + set/clear/remove/"-D"+const overrides.
        self.assertEqual(leaf.test_refs, 5)
        self.assertEqual(leaf.override_refs, 4)
        self.assertEqual(leaf.default, "false")
        self.assertEqual(leaf.bucket, "retire-commit-default")
        roles = idx[("sysprop", self._LEAF)]
        self.assertIn("read", roles)
        self.assertIn("override", roles)
        self.assertIn("mention", roles)

    def test_regression_live_indirect_flag_has_readers(self):
        flags = audit.scan_root(REPO)
        entries = audit.build_inventory(flags)
        by_name = {(e.kind, e.name): e for e in entries}
        hist = by_name[("sysprop", self._HIST_LEAF)]
        # The defect: these were 0 production reads / 0 test refs.
        self.assertGreaterEqual(hist.prod_reads, 2)
        self.assertGreaterEqual(hist.test_refs, 2)
        self.assertGreaterEqual(hist.override_refs, 1)
        self.assertIn(
            "jvm/compiler/src/ghcjvm/compiler/RefusalHistogram.java",
            {d["file"] for d in hist.defining},
        )
        # The direct-literal flag keeps exactly one production read: the
        # constant pass must not duplicate or disturb literal accounting.
        imp = by_name[("sysprop", self._IMP_LEAF)]
        self.assertEqual(imp.prod_reads, 1)
        self.assertGreaterEqual(imp.test_refs, 1)

    def test_positive_defaults_qualified_and_disambiguated(self):
        flags = scan_files(dict(self.INDIRECT_TREE))
        entries = audit.build_inventory(flags)
        by_name = {(e.kind, e.name): e for e in entries}
        other = by_name[("sysprop", self._OTHER)]
        self.assertEqual(other.prod_reads, 1)
        self.assertEqual(other.test_refs, 1)
        self.assertEqual(other.default, "dflt")
        hist_a = by_name[("sysprop", self._HIST_A)]
        hist_b = by_name[("sysprop", self._HIST_B)]
        # Same simple name PROPERTY in two files resolves per qualifier.
        self.assertEqual(hist_a.prod_reads, 1)
        self.assertEqual(hist_a.test_refs, 1)
        self.assertEqual(hist_b.prod_reads, 1)
        self.assertEqual(hist_b.test_refs, 1)
        files_a = {o.path for o in flags[("sysprop", self._HIST_A)].occurrences}
        files_b = {o.path for o in flags[("sysprop", self._HIST_B)].occurrences}
        self.assertIn("jvm/compiler/src/fixture/opt/FixtureHistA.java", files_a)
        self.assertIn("jvm/compiler/src/fixture/opt/FixtureHistB.java", files_b)
        self.assertNotIn("jvm/compiler/src/fixture/opt/FixtureHistB.java", files_a)
        self.assertNotIn("jvm/compiler/src/fixture/opt/FixtureHistA.java", files_b)

    def test_negative_non_constants_fail_closed(self):
        flags = scan_files(dict(self.NEGATIVE_TREE))
        names = {name for (kind, name) in flags if kind == "sysprop"}
        # The dynamic field, parameter, undefined name, non-ghcjvm value,
        # uppercase value, and trailing-dot stem contribute no flag at all:
        # only the dynamic field's own literal mention survives.
        self.assertEqual(set(flags), {("sysprop", self._NEG)})
        entries = audit.build_inventory(flags)
        by_name = {(e.kind, e.name): e for e in entries}
        neg = by_name[("sysprop", self._NEG)]
        self.assertEqual(neg.prod_reads, 0)
        self.assertEqual(neg.prod_mentions, 1)
        self.assertEqual(neg.test_refs, 0)
        self.assertEqual(
            [(o.path, o.line) for o in flags[("sysprop", self._NEG)].occurrences],
            [("jvm/rts/src/fixture/rts/FixtureNeg.java", 3)],
        )
        self.assertNotIn("com.example.NotAProp", names)
        self.assertNotIn(self._FIX[:-1], names)


if __name__ == "__main__":
    unittest.main()
