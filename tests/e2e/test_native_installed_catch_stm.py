# SPDX-License-Identifier: Apache-2.0
"""Native-installed catchSTM acceptance: installed CLI -> copied `java -jar`.

Prep-only, UNRUN until Root's leased qualification window runs it: this
file was written source-only (no compiler, JVM, sandbox, or probe runs).

Legs (all real execution when enabled; every heavy leg SKIPS LOUDLY
without its admitted-controller env, and a skip is NOT acceptance):

  catch  fresh catch-stm fixtures outside the checkout -> pinned native
      GHC oracle first (byte-identical CatchStmNativeMain.hs copied as
      Main.hs beside CatchStmEntry.hs) -> admitted native-installed
      `jvm-unknown-java25-ghc` compile -> ONLY the jar copied elsewhere
      (twice, each into its own jar-only dir) -> clean-env `java -jar`
      with the install's recorded JDK: exact 70B oracle stdout, empty
      stderr, rc 0, twice. Enabled by the admitted-controller triple
      (GHC_JVM_NATIVE_PLAN_LEASED=1, GHC_JVM_DEMO_CMD=absolute native
      CLI, GHC_JVM_TEST_COMPILER_PROFILE=absolute profile) via the
      maintained `cli_basics._prologue` gate; the native oracle uses
      the sealed qualified tool binding (`oracle_tools`, pinned
      GHC9.14 libiconv/otool) with the caller-bound compiler profile.
      The installed route is the ordinary native driver/backend CLI
      (native magic gated before any child); no `ghc_jvm.py`/Python
      production route is consulted or silently substituted. A known
      native backend source gap stays compile-FAIL/BLOCKED with the
      actual captured source evidence, never a PASS.
  ref    NATIVE-REFERENCE-ONLY selectors (O1 and O0): the same
      byte-identical fixtures freshly compile under pinned GHC and the
      binary prints the exact 70B; empty stderr, exit 0, owned cleanup.
      REFERENCE qualification only: a pass says the pinned native
      oracle reproduces the four rows. It is NOT a JVM/Haskell-backend
      PASS and never replaces the full installed-CLI + two-copied-JAR
      leg above.

Oracle (protected, byte-identical fixtures, never reinvented):
  tests/primops/fixtures/catch-stm/{CatchStmEntry.hs,CatchStmNativeMain.hs,expected.txt}
  four rows: nested success merge (707), thrown child-write discard
  (4200), handler writes (4207), retry bypass (11). Native recipe is
  the pinned default non-threaded 64-bit build at -O1 (full leg and
  O1 reference) and -O0 (O0 reference); no -threaded/-eventlog.
  Installed compile is -O1 (plain `java -jar`, no added JVM options;
  the shipped Reexec default supplies -Xmx1g).

Metadata: the built jar must carry META-INF/ghcjvm/entry.json equal
to the compiler-recorded Main/main IO entry, a JarMain manifest, and
at least one .link.json whose bindings contain the recorded root and
reach a runMainIO application. Both copied-JAR runs must match the
fresh native bytes exactly with empty runtime stderr and owned
tmp/home/native-asset cleanup. The stable fd1 install
(/private/tmp/jvm-ghc-install-0029-public-info) may be the tested
prefix without claiming it passed on a newer Root HEAD.

Infrastructure reuses the maintained native scaffolding only
(cli_basics/fp_negate/oracle_tools/demo/sandbox/procgroup/agent_env);
this file defines no child-running helpers and no second compiler
pipeline. Python test tooling/oracles are permitted; the installed
production route is never Python-backed.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load_helper(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


cli_basics = _load_helper(
    "cli_basics_for_native_catch_stm",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py",
)
fp_negate = _load_helper(
    "fp_negate_for_native_catch_stm",
    ROOT / "tests/e2e/test_native_fp_negate_pipeline.py",
)
oracle_tools = _load_helper(
    "native_oracle_tools_for_catch_stm",
    ROOT / "tests/e2e/native_oracle_tools.py",
)
native_demo = cli_basics.demo

FIXTURES = ROOT / "tests" / "primops" / "fixtures" / "catch-stm"
SOURCE_SHA256 = {
    "CatchStmEntry.hs": "4dd589cae208d8171b3433bf5f71e7c455c8adf7ccb2f3dfe697cd4f74881721",
    "CatchStmNativeMain.hs": "b3c8b0e4ad3de882b9e8b0f2f5c62926da30243a27cb9f0300d1bf18763ebfb5",
    "expected.txt": "49e48bd98257bb0404dc6fb0d1dd0b6901a943c8a8ff033a59829046665d887c",
}
CATCH_OUT = b"success 707\nhandler-discards 4200\nhandler-writes 4207\nretry-bypass 11\n"
assert len(CATCH_OUT) == 70
ENTRY_PATH = "META-INF/ghcjvm/entry.json"
ENTRY_ID = {"entity": "binding", "unit": "main", "module": ":Main", "name": "main", "ns": "v"}
EXPECTED_ENTRY = {"declaring_module": "Main", "entry": ENTRY_ID, "io": True, "schema": 1}


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _fixture_bytes(name: str) -> bytes:
    path = FIXTURES / name
    assert path.is_file(), f"missing original fixture {path}; no cached substitute"
    data = path.read_bytes()
    assert _sha(data) == SOURCE_SHA256[name], f"committed original {name} changed"
    return data


def _install_fixture_pair(test: unittest.TestCase, work: Path) -> tuple[Path, Path, bytes]:
    entry = _fixture_bytes("CatchStmEntry.hs")
    native_main = _fixture_bytes("CatchStmNativeMain.hs")
    oracle = _fixture_bytes("expected.txt")
    test.assertEqual(oracle, CATCH_OUT)
    main = work / "Main.hs"
    sibling = work / "CatchStmEntry.hs"
    main.write_bytes(native_main)
    sibling.write_bytes(entry)
    test.assertEqual(main.read_bytes(), native_main)
    test.assertEqual(sibling.read_bytes(), entry)
    test.assertEqual(_sha(main.read_bytes()), SOURCE_SHA256["CatchStmNativeMain.hs"])
    test.assertEqual(_sha(sibling.read_bytes()), SOURCE_SHA256["CatchStmEntry.hs"])
    return main, sibling, oracle


def _check_jar_metadata(test: unittest.TestCase, jar: Path, log: Path) -> None:
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        test.assertEqual(names.count(ENTRY_PATH), 1, "missing/duplicate recorded IO entry")
        raw = archive.read(ENTRY_PATH)
        entry = json.loads(raw)
        (log / "compiler.entry.json").write_bytes(raw)
        test.assertEqual(entry, EXPECTED_ENTRY, "compiler-recorded IO entry differs")
        manifest = archive.read("META-INF/MANIFEST.MF")
        (log / "manifest.mf").write_bytes(manifest)
        test.assertIn(b"Main-Class: ghcjvm.rts.JarMain", manifest)
        link_names = [name for name in names if name.endswith(".link.json")]
        test.assertTrue(link_names, "no compiler link manifest in jar")
        bindings: dict[str, dict] = {}
        for name in link_names:
            payload = archive.read(name)
            dest = log / "link-manifests" / name.replace("/", "__")
            dest.parent.mkdir(parents=True, exist_ok=True)
            dest.write_bytes(payload)
            manifest_doc = json.loads(payload)
            for binding in manifest_doc["bindings"]:
                bindings[json.dumps(binding["id"], sort_keys=True)] = binding
        test.assertIn(json.dumps(ENTRY_ID, sort_keys=True), bindings,
                      "compiler-recorded root missing from link bindings")
        pending, seen, wrapped = [ENTRY_ID], set(), False
        while pending:
            ident = pending.pop()
            identity = json.dumps(ident, sort_keys=True)
            if identity in seen:
                continue
            seen.add(identity)
            test.assertLessEqual(len(seen), 65537)
            if (ident.get("module") in ("GHC.Internal.TopHandler", "GHC.TopHandler")
                    and ident.get("name", "").startswith("runMainIO")):
                wrapped = True
            if identity in bindings:
                pending.extend(bindings[identity]["refs"])
        test.assertTrue(wrapped, "compiler-recorded root must retain runMainIO")


class NativeInstalledCatchStm(unittest.TestCase):
    """Native GHC oracle first, then installed CLI and copied-only JARs."""

    maxDiff = 4096

    def test_catch_stm_native_first_installed_cli_copied_jar_twice(self) -> None:
        oracle = _fixture_bytes("expected.txt")
        self.assertEqual(oracle, CATCH_OUT)
        self.assertEqual(len(oracle), 70)

        pro = cli_basics._prologue(self, "catch-stm-native-first")
        log = pro.logdir
        work = {
            name: native_demo.fresh_work(self, f"catch-stm-native-first-{name}-")
            for name in ("native", "installed", "native-tmp", "native-home",
                         "jar-run-1", "jar-run-2")
        }
        native_main, native_sibling, _ = _install_fixture_pair(self, work["native"])
        installed_main, installed_sibling, _ = _install_fixture_pair(self, work["installed"])

        native_env, native_tool_record = oracle_tools.sealed_native_env_with_tools(
            self, pro.cli, work["native-tmp"], work["native-home"])
        self.assertNotIn("GHCRTS", native_env)
        if "frontend_tools_text" in native_tool_record:
            self.assertTrue(
                native_env["PATH"].startswith(native_tool_record["frontend_tools_text"]),
                "recorded frontend tools must lead native PATH")
        else:
            self.assertEqual(native_tool_record["frontend_tools"],
                             "absent (generated sandbox/notools fallback)")
        installed_env = pro.env
        installed_env.pop("GHCRTS", None)
        self.assertNotIn("GHCRTS", installed_env)

        self.assertTrue(fp_negate.PINNED_GHC.is_file(), "pinned native GHC is missing")
        native_ghc_sha256 = _sha(fp_negate.PINNED_GHC.read_bytes())
        self.assertEqual(native_ghc_sha256, fp_negate.PINNED_GHC_SHA256,
                         "pinned native GHC changed")

        native_bin = work["native"] / "catch-stm-native"
        jar = work["installed"] / "CatchStm.jar"
        copied_1 = work["jar-run-1"] / "CatchStm.jar"
        copied_2 = work["jar-run-2"] / "CatchStm.jar"
        commands = {
            "native_compile": [
                str(fp_negate.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                "-O1", "-rtsopts", "--make", "-fforce-recomp",
                "-outputdir", str(work["native"] / "ghc-out"),
                "Main.hs", "CatchStmEntry.hs", "-o", str(native_bin),
            ],
            "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
            "installed_compile": [
                str(pro.cli), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs",
                "-o", str(jar),
            ],
            "java_run_1": [str(pro.java), "-jar", str(copied_1)],
            "java_run_2": [str(pro.java), "-jar", str(copied_2)],
        }
        files = cli_basics._stable_files(pro)
        files.update({
            "test": Path(__file__),
            "fixture_entry": FIXTURES / "CatchStmEntry.hs",
            "fixture_main": FIXTURES / "CatchStmNativeMain.hs",
            "fixture_oracle": FIXTURES / "expected.txt",
            "native_oracle_pipeline": Path(fp_negate.__file__),
            "installed_cli_pipeline": Path(cli_basics.__file__),
            "native_oracle_tools": Path(oracle_tools.__file__),
            "native_tool_binding_source": Path(oracle_tools.LIFECYCLE_QUALIFIED_FILE),
            "demo_helpers": Path(native_demo.__file__),
            "native_oracle_sandbox": ROOT / "scripts/jvm_sandbox.py",
            "process_group_helper": ROOT / "scripts/procgroup.py",
            "environment_helper": ROOT / "scripts/agent_env.py",
            "native_source": native_main,
            "native_sibling": native_sibling,
            "installed_source": installed_main,
            "installed_sibling": installed_sibling,
            "native_ghc": fp_negate.PINNED_GHC,
        })
        tools_record_path = Path(str(native_tool_record.get("frontend_tools_record", "")))
        if tools_record_path.is_file():
            files["native_frontend_tools_record"] = tools_record_path
        bindings = cli_basics._record_inputs(self, log, files=files, commands=commands)
        (log / "native-tool-record.json").write_text(
            json.dumps(native_tool_record, sort_keys=True, indent=2, default=str)
            + "\n", encoding="utf-8")

        native_compile = fp_negate._run_compiler(
            self, log, "native-compile", commands["native_compile"],
            work["native"], fp_negate.COMPILE_TIMEOUT, native_env, pro.profile,
        )
        native_demo.retain_build(log, "native", native_main, native_sibling, native_bin)
        self.assertEqual(native_compile.returncode, 0,
                         f"fresh pinned native GHC compile failed\nlog: {log}")
        self.assertTrue(native_bin.is_file(), "native oracle executable was not produced")
        native_binary_sha256 = _sha(native_bin.read_bytes())
        native = fp_negate._run_native_oracle(
            self, log, commands["native_run"], native_bin, work["native-home"])
        self.assertIsNone(native.ended, f"native run ended: {native.ended}\nlog: {log}")
        self.assertEqual((native.status, native.stdout, native.stderr),
                         (0, CATCH_OUT, b""),
                         f"pinned native catchSTM oracle differs\nlog: {log}")
        self.assertEqual(native.stdout, oracle)
        self.assertEqual(_sha(native_bin.read_bytes()), native_binary_sha256,
                         "native oracle binary changed during execution")
        (log / "native-oracle.json").write_text(json.dumps({
            "fixture_sha256": SOURCE_SHA256,
            "native_ghc_sha256": native_ghc_sha256,
            "native_binary_sha256_before_run": native_binary_sha256,
            "native_binary_sha256_after_run": _sha(native_bin.read_bytes()),
            "status": native.status,
            "stdout_sha256": _sha(native.stdout),
            "stderr_sha256": _sha(native.stderr),
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")

        installed = cli_basics._compile(
            self, pro, "installed-compile", commands["installed_compile"],
            work["installed"],
        )
        native_demo.retain_build(log, "installed", installed_main, installed_sibling, jar)
        self.assertEqual(installed.returncode, 0,
                         f"installed native compiler failed\nlog: {log}")
        self.assertTrue(jar.is_file(), "installed compiler did not produce CatchStm.jar")
        _check_jar_metadata(self, jar, log)

        cli_basics._place_only_jar(self, pro, jar, copied_1)
        cli_basics._place_only_jar(self, pro, jar, copied_2)
        for index, copied in enumerate((copied_1, copied_2), start=1):
            self.assertEqual(list(copied.parent.iterdir()), [copied],
                             "copied-JAR directory must contain only CatchStm.jar")
            before_tmp = native_demo.snapshot_tree(pro.tmp)
            before_home = native_demo.snapshot_tree(pro.home)
            run = cli_basics._run_jar(
                self, pro, f"copied-jar-{index}", commands[f"java_run_{index}"],
                copied.parent,
            )
            self.assertEqual((run.returncode, run.stdout, run.stderr),
                             (0, native.stdout, b""),
                             f"copied JAR {index} differs from native oracle\nlog: {log}")
            self.assertEqual(run.stdout, CATCH_OUT)
            self.assertEqual(run.stdout, oracle)
            fp_negate.shared._check_process_probe(
                self, copied.name, copied.parent, installed_env)
            self.assertEqual(list(copied.parent.iterdir()), [copied],
                             "copied-JAR run left extra files")
            tmp_delta = native_demo.without_jvm_admin(
                native_demo.snapshot_tree(pro.tmp) - before_tmp)
            home_delta = sorted(native_demo.snapshot_tree(pro.home) - before_home)
            self.assertEqual((tmp_delta, home_delta), ([], []),
                             f"copied-JAR run {index} left temp/home files")

        native_assets = sorted(
            path for path in native_demo.snapshot_tree(pro.tmp)
            if Path(path).name.startswith(native_demo.NATIVE_DIR_STEM)
        )
        self.assertEqual(native_assets, [],
                         f"JVM run left extracted native assets: {native_assets}")
        cli_basics._assert_file_bindings(self, bindings)


class CatchStmNativeReferenceOnly(unittest.TestCase):
    """NATIVE-REFERENCE-ONLY selectors: pinned GHC oracle on both opts.

    Freshly compiles the byte-identical fixtures under the exact pinned
    GHC/toolchain (same qualified tool binding, same caller-bound
    compiler profile, non-threaded ``-O1``/``-O0`` + ``-rtsopts``
    recipe) and runs the binary to the exact 70B oracle stdout, empty
    stderr, exit 0, with owned cleanup.

    REFERENCE qualification only: a pass says the pinned native oracle
    reproduces the four rows on this source. It is NOT a
    JVM/Haskell-backend PASS and never replaces the full
    installed-CLI + two-copied-JAR acceptance above.
    """

    maxDiff = 4096

    def _reference(self, opt: str) -> None:
        oracle = _fixture_bytes("expected.txt")
        self.assertEqual(oracle, CATCH_OUT)
        pro = cli_basics._prologue(self, f"catch-stm-reference-only-{opt}")
        log = pro.logdir
        work = {
            name: native_demo.fresh_work(self, f"catch-stm-ref-only-{opt}-{name}-")
            for name in ("native", "native-tmp", "native-home")
        }
        native_main, native_sibling, _ = _install_fixture_pair(self, work["native"])

        native_env, native_tool_record = oracle_tools.sealed_native_env_with_tools(
            self, pro.cli, work["native-tmp"], work["native-home"])
        self.assertNotIn("GHCRTS", native_env)
        if "frontend_tools_text" in native_tool_record:
            self.assertTrue(
                native_env["PATH"].startswith(native_tool_record["frontend_tools_text"]),
                "recorded frontend tools must lead native PATH")
        else:
            self.assertEqual(native_tool_record["frontend_tools"],
                             "absent (generated sandbox/notools fallback)")

        self.assertTrue(fp_negate.PINNED_GHC.is_file(), "pinned native GHC is missing")
        native_ghc_sha256 = _sha(fp_negate.PINNED_GHC.read_bytes())
        self.assertEqual(native_ghc_sha256, fp_negate.PINNED_GHC_SHA256,
                         "pinned native GHC changed")

        native_bin = work["native"] / "catch-stm-native"
        commands = {
            "native_compile": [
                str(fp_negate.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                opt, "-rtsopts", "--make", "-fforce-recomp",
                "-outputdir", str(work["native"] / "ghc-out"),
                "Main.hs", "CatchStmEntry.hs", "-o", str(native_bin),
            ],
            "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        }
        files = cli_basics._stable_files(pro)
        files.update({
            "test": Path(__file__),
            "fixture_entry": FIXTURES / "CatchStmEntry.hs",
            "fixture_main": FIXTURES / "CatchStmNativeMain.hs",
            "fixture_oracle": FIXTURES / "expected.txt",
            "native_oracle_pipeline": Path(fp_negate.__file__),
            "installed_cli_pipeline": Path(cli_basics.__file__),
            "native_oracle_tools": Path(oracle_tools.__file__),
            "native_tool_binding_source": Path(oracle_tools.LIFECYCLE_QUALIFIED_FILE),
            "demo_helpers": Path(native_demo.__file__),
            "native_oracle_sandbox": ROOT / "scripts/jvm_sandbox.py",
            "process_group_helper": ROOT / "scripts/procgroup.py",
            "environment_helper": ROOT / "scripts/agent_env.py",
            "native_source": native_main,
            "native_sibling": native_sibling,
            "native_ghc": fp_negate.PINNED_GHC,
        })
        tools_record_path = Path(str(native_tool_record.get("frontend_tools_record", "")))
        if tools_record_path.is_file():
            files["native_frontend_tools_record"] = tools_record_path
        bindings = cli_basics._record_inputs(self, log, files=files, commands=commands)
        (log / "native-tool-record.json").write_text(
            json.dumps(native_tool_record, sort_keys=True, indent=2, default=str)
            + "\n", encoding="utf-8")

        native_compile = fp_negate._run_compiler(
            self, log, "native-compile", commands["native_compile"],
            work["native"], fp_negate.COMPILE_TIMEOUT, native_env, pro.profile,
        )
        native_demo.retain_build(log, "native", native_main, native_sibling, native_bin)
        self.assertEqual(native_compile.returncode, 0,
                         f"fresh pinned native GHC compile failed\nlog: {log}")
        self.assertTrue(native_bin.is_file(), "native oracle executable was not produced")
        native_binary_sha256 = _sha(native_bin.read_bytes())
        native = fp_negate._run_native_oracle(
            self, log, commands["native_run"], native_bin, work["native-home"])
        self.assertIsNone(native.ended, f"native run ended: {native.ended}\nlog: {log}")
        self.assertEqual((native.status, native.stdout, native.stderr),
                         (0, CATCH_OUT, b""),
                         f"pinned native catchSTM oracle differs\nlog: {log}")
        self.assertEqual(native.stdout, oracle)
        self.assertEqual(len(native.stdout), 70)
        self.assertEqual(_sha(native_bin.read_bytes()), native_binary_sha256,
                         "native oracle binary changed during execution")
        (log / "native-oracle.json").write_text(json.dumps({
            "selector": f"native-reference-only-{opt}",
            "fixture_sha256": SOURCE_SHA256,
            "native_ghc_sha256": native_ghc_sha256,
            "native_binary_sha256_before_run": native_binary_sha256,
            "native_binary_sha256_after_run": _sha(native_bin.read_bytes()),
            "status": native.status,
            "stdout_sha256": _sha(native.stdout),
            "stderr_sha256": _sha(native.stderr),
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
        cli_basics._assert_file_bindings(self, bindings)

    def test_catch_stm_native_reference_only_O1(self) -> None:
        self._reference("-O1")

    def test_catch_stm_native_reference_only_O0(self) -> None:
        self._reference("-O0")


class CatchStmNativeOracleControls(unittest.TestCase):
    """Fast source-only controls. No compiler, JVM, sandbox, or probe runs."""

    def _scratch(self) -> Path:
        path = Path(tempfile.mkdtemp(prefix="catch-stm-oracle-controls-"))
        self.addCleanup(shutil.rmtree, path, True)
        return path

    def _fake_prefix_cli(self, root: Path) -> tuple[Path, Path]:
        prefix = root / "fakeprefix"
        cli = prefix / "bin" / "jvm-unknown-java25-ghc"
        cli.parent.mkdir(parents=True, exist_ok=True)
        cli.write_bytes(b"\xcf\xfa\xed\xfe" + b"\x00" * 64)
        record = prefix / "libexec" / "ghc-jvm" / "frontend-tools-path.txt"
        return cli, record

    def test_pins_intact(self) -> None:
        self.assertEqual(
            SOURCE_SHA256["CatchStmNativeMain.hs"],
            "b3c8b0e4ad3de882b9e8b0f2f5c62926da30243a27cb9f0300d1bf18763ebfb5")
        self.assertEqual(
            SOURCE_SHA256["CatchStmEntry.hs"],
            "4dd589cae208d8171b3433bf5f71e7c455c8adf7ccb2f3dfe697cd4f74881721")
        self.assertEqual(
            SOURCE_SHA256["expected.txt"],
            "49e48bd98257bb0404dc6fb0d1dd0b6901a943c8a8ff033a59829046665d887c")
        for name in ("CatchStmEntry.hs", "CatchStmNativeMain.hs", "expected.txt"):
            path = FIXTURES / name
            self.assertTrue(path.is_file(), f"protected fixture missing: {path}")
            data = _fixture_bytes(name)
            self.assertEqual(data, path.read_bytes())
            self.assertEqual(_sha(data), SOURCE_SHA256[name])
            self.assertTrue(len(data) > 0, f"protected fixture empty: {name}")
        oracle = _fixture_bytes("expected.txt")
        self.assertEqual(oracle, CATCH_OUT)
        self.assertEqual(oracle, b"success 707\nhandler-discards 4200\nhandler-writes 4207\nretry-bypass 11\n")
        self.assertEqual(len(CATCH_OUT), 70)
        self.assertEqual(len(oracle), 70)
        self.assertEqual(EXPECTED_ENTRY,
                         {"declaring_module": "Main", "entry": ENTRY_ID,
                          "io": True, "schema": 1})

    def test_declared_native_recipe_preserved(self) -> None:
        import ast as _ast
        text = Path(__file__).read_text(encoding="utf-8")
        tree = _ast.parse(text)
        heavy = next(node for node in tree.body if isinstance(node, _ast.ClassDef)
                     and node.name == "NativeInstalledCatchStm")
        segment = _ast.get_source_segment(text, heavy) or ""
        for marker in ('"-O1"', '"-rtsopts"', '"--make"', '"-fforce-recomp"',
                       '"Main.hs"', '"CatchStmEntry.hs"', '"-o"',
                       '"+RTS"', '"-M384m"', '"-RTS"',
                       "sealed_native_env_with_tools",
                       "native-first", "copied-jar-",
                       "_place_only_jar", "_run_jar"):
            self.assertIn(marker, segment)
        for banned in ('"-threaded"', '"-eventlog"', "ghc_jvm.py",
                       "GHC_JVM_CATCH_STM_", "clean_env(tmpdir="):
            self.assertNotIn(banned, segment)

    def test_full_leg_still_demands_installed_and_two_jars(self) -> None:
        import ast as _ast
        text = Path(__file__).read_text(encoding="utf-8")
        tree = _ast.parse(text)
        heavy = next(node for node in tree.body if isinstance(node, _ast.ClassDef)
                     and node.name == "NativeInstalledCatchStm")
        method = next(node for node in heavy.body if isinstance(node, _ast.FunctionDef)
                      and node.name == "test_catch_stm_native_first_installed_cli_copied_jar_twice")
        segment = _ast.get_source_segment(text, method) or ""
        for marker in ("installed_compile", "java_run_1", "java_run_2",
                       "copied-jar-", 'commands[f"java_run_{index}"]',
                       "cli_basics._compile", "cli_basics._run_jar",
                       "cli_basics._place_only_jar",
                       "fp_negate._run_compiler", "fp_negate._run_native_oracle",
                       "_check_jar_metadata", "CATCH_OUT"):
            self.assertIn(marker, segment)

    def test_native_only_selectors_claim_reference_not_backend(self) -> None:
        import ast as _ast
        text = Path(__file__).read_text(encoding="utf-8")
        tree = _ast.parse(text)
        cls = next(node for node in tree.body if isinstance(node, _ast.ClassDef)
                   and node.name == "CatchStmNativeReferenceOnly")
        self.assertIn("REFERENCE", _ast.get_docstring(cls) or "")
        for name in ("test_catch_stm_native_reference_only_O1",
                     "test_catch_stm_native_reference_only_O0"):
            method = next(node for node in cls.body if isinstance(node, _ast.FunctionDef)
                          and node.name == name)
            segment = _ast.get_source_segment(text, method) or ""
            self.assertIn("self._reference(", segment)
        helper = next(node for node in cls.body if isinstance(node, _ast.FunctionDef)
                      and node.name == "_reference")
        segment = _ast.get_source_segment(text, helper) or ""
        for marker in ("sealed_native_env_with_tools",
                       "fp_negate._run_compiler", "fp_negate._run_native_oracle",
                       '"-rtsopts"', "CATCH_OUT, b",
                       "cli_basics._record_inputs",
                       "cli_basics._assert_file_bindings"):
            self.assertIn(marker, segment)
        for banned in ("installed_compile", "java_run_", "_run_jar",
                       "_place_only_jar", "_check_jar_metadata", "CatchStm.jar"):
            self.assertNotIn(banned, segment)

    def test_python_wrapper_cli_refused_before_children(self) -> None:
        root = self._scratch()
        logdir = root / "log"
        logdir.mkdir()
        wrapper = root / "fake-cli-python"
        wrapper.write_bytes(b"#!/usr/bin/env python3\nprint('not native')\n")
        wrapper.chmod(0o755)
        with self.assertRaises(AssertionError):
            cli_basics._assert_native_cli(self, str(wrapper), logdir)
        self.assertFalse((logdir / "cli.provenance.txt").exists(),
                         "refused wrapper must leave no provenance record")

    def test_tool_setup_falls_back_without_record(self) -> None:
        root = self._scratch()
        cli, _record = self._fake_prefix_cli(root)
        tmp = root / "tmp"
        home = root / "home"
        tmp.mkdir()
        home.mkdir()
        env, record = oracle_tools.sealed_native_env_with_tools(self, cli, tmp, home)
        self.assertNotIn("GHCRTS", env)
        self.assertEqual(record["frontend_tools"],
                         "absent (generated sandbox/notools fallback)")
        self.assertNotIn("NIX_LDFLAGS_arm64_apple_darwin", env)

    def test_tool_setup_refuses_empty_record(self) -> None:
        root = self._scratch()
        cli, record = self._fake_prefix_cli(root)
        record.parent.mkdir(parents=True, exist_ok=True)
        record.write_text("   \n", encoding="utf-8")
        tmp = root / "tmp"
        home = root / "home"
        tmp.mkdir()
        home.mkdir()
        with self.assertRaises(AssertionError):
            oracle_tools.sealed_native_env_with_tools(self, cli, tmp, home)

    def test_tool_setup_refuses_relative_entry(self) -> None:
        root = self._scratch()
        cli, record = self._fake_prefix_cli(root)
        record.parent.mkdir(parents=True, exist_ok=True)
        record.write_text("relative/tools/bin\n", encoding="utf-8")
        tmp = root / "tmp"
        home = root / "home"
        tmp.mkdir()
        home.mkdir()
        with self.assertRaises(AssertionError):
            oracle_tools.sealed_native_env_with_tools(self, cli, tmp, home)

    def test_tool_setup_refuses_missing_tool_dir(self) -> None:
        root = self._scratch()
        cli, record = self._fake_prefix_cli(root)
        record.parent.mkdir(parents=True, exist_ok=True)
        record.write_text("/nonexistent-jvm-ghc-tools-bin\n", encoding="utf-8")
        tmp = root / "tmp"
        home = root / "home"
        tmp.mkdir()
        home.mkdir()
        with self.assertRaises(AssertionError):
            oracle_tools.sealed_native_env_with_tools(self, cli, tmp, home)


if __name__ == "__main__":
    unittest.main()
