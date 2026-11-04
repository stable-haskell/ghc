# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Run public installer recipes on tiny owned resource fixtures.

The commands, frontend and clang are version-only scripts, not compiled
Haskell tools. The existing public runtime-root recorder is the sole mocked
Make dependency: its Nix seed/query contract has separate maintained tests.
The prebuilt planner is fixture data whose execution always fails the check.
No GHC, Java, frontend compilation, Nix query or installation outside the
temporary directory runs here. This tests installer composition, not compiler
qualification. An explicit candidate Makefile supports disjoint author checks.
"""
from __future__ import annotations

import hashlib
import json
import os
from pathlib import Path
import shlex
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
MAKEFILE_ENV = "GHC_JVM_INSTALL_LAYOUT_MAKEFILE"
LEGACY_HELPERS = ("ghc_jvm.py", "procgroup.py", "agent_env.py",
                  "demo_bootlib_index.py", "prune_executable_metadata.py")
LEGACY_MODULES = ("__init__.py", "__main__.py", "canonical.py", "finding.py",
                  "header.py", "validate.py", "make_fixtures.py")


class NativeInstallResourceLayout(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="native-install-layout-")
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name).resolve(strict=True)
        self.root.chmod(0o700)
        self.stage = self.root / "stage"
        self.stage.mkdir()
        self.build = self.stage / "build"
        self.prefix = self.root / "installed"
        self.make = shutil.which("make")
        self.assertIsNotNone(self.make, "the provisioned make is required")
        makefile = Path(os.environ.get(MAKEFILE_ENV, str(ROOT / "Makefile"))).resolve(strict=True)
        self.assertTrue(makefile.is_file())
        self.native_calls = self.root / "native-version-calls"
        self.legacy_calls = self.root / "legacy-version-calls"
        self.runtime_calls = self.root / "runtime-root-calls"
        self.build_calls = self.root / "validator-build-calls"
        self.planner_calls = self.root / "unexpected-planner-calls"
        # Submakes read this same fixture Makefile. Neither public installer
        # recipe nor the new private resource-copy target is overridden.
        self.write("Makefile", f"include {makefile}\n"
                   "install-tool-runtime-roots:\n"
                   f"\t@\"$(PYTHON)\" {shlex.quote(str(self.stage / 'record-roots.py'))} \"$(PREFIX)\"\n")
        self.write("record-roots.py", "import pathlib, sys\n"
                   f"marker = pathlib.Path({str(self.runtime_calls)!r})\n"
                   "with marker.open('a') as stream: stream.write(sys.argv[1] + '\\n')\n"
                   "lib = pathlib.Path(sys.argv[1]) / 'libexec/ghc-jvm'\n"
                   "for name in ('jdk-home.txt', 'frontend-producer-seeds.txt', 'supervisor-path.txt'):\n"
                   "    assert (lib / name).is_file(), name\n"
                   "for name in ('tool-runtime-read-roots.txt', 'tool-runtime-read-seeds.txt'):\n"
                   "    (lib / name).write_text('/nix/store/00000000000000000000000000000000-fixture-runtime\\n')\n")
        self.write("scripts/jvm_module_build_fast.py", "import pathlib, sys\n"
                   "assert sys.argv[1:] == ['validator'], sys.argv\n"
                   f"pathlib.Path({str(self.build_calls)!r}).write_text('validator fixture only\\n')\n")
        self.native = self.version_tool("tools/native-cli", "native", self.native_calls)
        self.supervisor = self.version_tool("tools/supervisor", "supervisor")
        self.planner = self.write("tools/metadata-planner", f"#!{sys.executable}\n"
                                  "from pathlib import Path\n"
                                  f"Path({str(self.planner_calls)!r}).write_text('unexpected execution\\n')\n"
                                  "raise SystemExit('fixture planner must never execute')\n", 0o755)
        frontend = self.version_tool("build/frontend/bin/ghc-jvm-frontend", "frontend")
        self.version_tool("tools/frontend-tools/clang", "clang")
        self.version_tool("tools/jdk/bin/java", "java")
        self.write("build/frontend/lib/settings", b"fixture frontend settings\n")
        self.write("schemas/jstg-v2.schema.json", b'{"fixture":"schema"}\n')
        for name in ("ghc-jvm-compiler.jar", "ghc-jvm-rts.jar", "ghc-jvm-validator.jar"):
            self.write("build/jvm/" + name, ("fixture " + name + "\n").encode())
        self.write("build/jvm/rts/fixture/Rts.class", b"fixture RTS class\n")
        self.write("build/deps/bcprov-jdk18on-1.83.jar", b"fixture provider\n")
        self.write("build/demo-stage/nativedir/native.json", b'{"fixture":"native"}\n')
        self.write("build/demo-stage/nativedir/native/fixture.dylib", b"fixture native payload\n")
        self.write("build/demo-stage/licenses/fixture/LICENSE", b"fixture license\n")
        doc = b'{"fixture":"boot document"}\n'
        self.write("build/demo-bootlib/docs/Boot.jstg.json", doc)
        index = json.dumps({"schema": 1, "profile": {
            "frontend": str(frontend), "frontend_sha256": self.sha(frontend),
            "ghc_version": "9.14", "jstg_abi": "jstg-2.2-draft"},
            "docs": [{"path": "docs/Boot.jstg.json", "sha256": hashlib.sha256(doc).hexdigest()}]}).encode()
        self.write("build/demo-bootlib/bootlib.index.json", index)
        self.write("build/demo-bootlib/validation-receipt.json", json.dumps({
            "schema": 1, "index_sha256": hashlib.sha256(index).hexdigest()}).encode())
        self.write("build/demo-bootlib/provenance.txt", b"fixture resource provenance\n")
        for name, value in (("jdk-home.txt", self.stage / "tools/jdk"),
                            ("frontend-tools-path.txt", self.stage / "tools/frontend-tools")):
            self.write("build/demo-bootlib/" + name, str(value) + "\n")
        self.write("build/demo-bootlib/frontend-producer-seeds.txt",
                   f"frontend {self.sha(frontend)}\n/nix/store/00000000000000000000000000000000-fixture-producer\n")
        self.write("build/demo-bootlib/validator-pythonpath.txt", b"fixture Python path\n")
        legacy = self.version_source("legacy", self.legacy_calls)
        self.write("scripts/jvm_unknown_java25_ghc.py", legacy, 0o755)
        for name in LEGACY_HELPERS:
            self.write("scripts/" + name, ("# fixture " + name + "\n").encode())
        for name in LEGACY_MODULES:
            self.write("jstg2/" + name, ("# fixture " + name + "\n").encode())

    def write(self, relative, data, mode=0o644):
        path = self.stage / relative
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data.encode() if isinstance(data, str) else data)
        path.chmod(mode)
        return path

    @staticmethod
    def sha(path):
        return hashlib.sha256(path.read_bytes()).hexdigest()

    @staticmethod
    def version_source(label, marker=None):
        # install-demo rewrites this shebang to its bound Python interpreter.
        return (f"#!{sys.executable}\nimport pathlib, sys\n"
                "assert sys.argv[1:] == ['--version'], sys.argv\n"
                + (f"with pathlib.Path({str(marker)!r}).open('a') as stream: stream.write('version\\n')\n"
                   if marker else "")
                + f"print('fixture {label} version')\n")

    def version_tool(self, relative, label, marker=None):
        # These are deliberately scripts: success never means a native binary
        # or executable Haskell was tested by this installer fixture.
        return self.write(relative, self.version_source(label, marker), 0o755)

    def install(self, target):
        env = {"PATH": os.pathsep.join(dict.fromkeys((
            str(Path(self.make).parent), str(Path(shutil.which("sha256sum") or "").parent),
            "/usr/bin", "/bin"))), "HOME": str(self.root), "TMPDIR": str(self.root),
            "LC_ALL": "C", "PYTHONDONTWRITEBYTECODE": "1"}
        result = subprocess.run([self.make, "-j1", target, f"PREFIX={self.prefix}",
                                 f"BUILD_ROOT={self.build}", f"PYTHON={sys.executable}",
                                 f"NATIVE_JAR_BIN={self.native}", f"SUPERVISOR_BIN={self.supervisor}",
                                 f"NATIVE_METADATA_PLANNER_BIN={self.planner}"],
                                cwd=self.stage, env=env, capture_output=True, timeout=10)
        self.assertFalse(self.planner_calls.exists(), "installer must not execute the planner fixture")
        return result

    def assert_resources(self):
        lib = self.prefix / "libexec/ghc-jvm"
        pairs = {"schemas/jstg-v2.schema.json": "schemas/jstg-v2.schema.json",
                 "frontend/bin/ghc-jvm-frontend": "build/frontend/bin/ghc-jvm-frontend",
                 "frontend/lib/settings": "build/frontend/lib/settings",
                 "jvm/rts/fixture/Rts.class": "build/jvm/rts/fixture/Rts.class",
                 "deps/bcprov-jdk18on-1.83.jar": "build/deps/bcprov-jdk18on-1.83.jar",
                 "native/native.json": "build/demo-stage/nativedir/native.json",
                 "native/native/fixture.dylib": "build/demo-stage/nativedir/native/fixture.dylib",
                 "licenses/fixture/LICENSE": "build/demo-stage/licenses/fixture/LICENSE"}
        pairs.update({"jvm/" + name: "build/jvm/" + name for name in
                      ("ghc-jvm-compiler.jar", "ghc-jvm-rts.jar", "ghc-jvm-validator.jar")})
        pairs.update({name: "build/demo-bootlib/" + name for name in
                      ("jdk-home.txt", "frontend-tools-path.txt", "frontend-producer-seeds.txt")})
        for installed, original in pairs.items():
            self.assertEqual((lib / installed).read_bytes(), (self.stage / original).read_bytes(), installed)
        share = self.prefix / "share/ghc-jvm"
        for name in ("docs/Boot.jstg.json", "bootlib.index.json", "validation-receipt.json"):
            self.assertEqual((share / name).read_bytes(), (self.build / "demo-bootlib" / name).read_bytes(), name)
        self.assertTrue((share / "provenance.txt").read_bytes().startswith(b"fixture resource provenance\n"))
        receipt = json.loads((share / "validation-receipt.json").read_bytes())
        self.assertEqual(receipt["index_sha256"], self.sha(share / "bootlib.index.json"))

    def assert_native_layout(self):
        self.assert_resources()
        for name in ("jvm-unknown-java25-ghc", "jvm-unknown-java25-ghc-native"):
            installed = self.prefix / "bin" / name
            self.assertEqual(installed.read_bytes(), self.native.read_bytes(), name)
            self.assertTrue(os.access(installed, os.X_OK), name)
        lib = self.prefix / "libexec/ghc-jvm"
        self.assertEqual((lib / "supervisor").read_bytes(), self.supervisor.read_bytes())
        installed_planner = lib / "metadata-planner"
        self.assertEqual(installed_planner.read_bytes(), self.planner.read_bytes())
        self.assertEqual(stat.S_IMODE(installed_planner.stat().st_mode), 0o555)
        self.assertEqual((lib / "metadata-planner.sha256").read_bytes(),
                         (self.sha(installed_planner) + "\n").encode("ascii"))
        self.assertEqual((lib / "supervisor-path.txt").read_text().strip(), str(lib / "supervisor"))
        self.assertTrue((lib / "sha256sum-path.txt").read_text().strip().startswith("/nix/store/"))
        self.assertTrue(self.runtime_calls.is_file(), "runtime-root dependency must run")
        for name in ("tool-runtime-read-roots.txt", "tool-runtime-read-seeds.txt"):
            self.assertEqual((lib / name).read_text(), "/nix/store/00000000000000000000000000000000-fixture-runtime\n")
        self.assertFalse(list(lib.rglob("*.py")), "unused legacy Python helpers must not ship")
        self.assertFalse((lib / "jstg2").exists())
        self.assertFalse((lib / "validator-pythonpath.txt").exists())
        self.assertTrue(self.native_calls.is_file())
        self.assertFalse(self.legacy_calls.exists(), "native installation must not run the legacy launcher")

    def test_native_command_installs_complete_layout_without_python_assets(self):
        result = self.install("install-native-command")
        self.assertEqual(result.returncode, 0, (result.stdout, result.stderr))
        self.assert_native_layout()

    def test_native_command_does_not_require_legacy_python_inputs(self):
        for path in [self.stage / "scripts/jvm_unknown_java25_ghc.py",
                     *(self.stage / "scripts" / name for name in LEGACY_HELPERS),
                     self.build / "demo-bootlib/validator-pythonpath.txt"]:
            path.unlink()
        shutil.rmtree(self.stage / "jstg2")
        result = self.install("install-native-command")
        self.assertEqual(result.returncode, 0, (result.stdout, result.stderr))
        self.assert_native_layout()

    def test_missing_required_resource_refuses(self):
        for name in ("bootlib.index.json", "validation-receipt.json", "frontend-producer-seeds.txt"):
            with self.subTest(missing=name):
                path = self.build / "demo-bootlib" / name
                before = path.read_bytes()
                path.unlink()
                self.prefix = self.root / ("missing-" + name)
                try:
                    result = self.install("install-native-command")
                    self.assertNotEqual(result.returncode, 0, result.stdout)
                    self.assertTrue(result.stderr, "missing resources need a diagnostic")
                    self.assertFalse(self.native_calls.exists(), "native installation must not proceed")
                    self.assertFalse(self.runtime_calls.exists())
                finally:
                    path.write_bytes(before)

    def test_native_command_refuses_existing_prefix_without_changing_it(self):
        self.prefix.mkdir()
        sentinel = self.prefix / "caller-data"
        sentinel.write_bytes(b"preserve existing prefix\n")
        result = self.install("install-native-command")
        self.assertNotEqual(result.returncode, 0, result.stdout)
        self.assertEqual(list(self.prefix.iterdir()), [sentinel])
        self.assertEqual(sentinel.read_bytes(), b"preserve existing prefix\n")
        self.assertFalse(self.native_calls.exists())
        self.assertFalse(self.legacy_calls.exists())
        self.assertFalse(self.runtime_calls.exists())

    def test_explicit_legacy_install_preserves_python_launcher_and_assets(self):
        result = self.install("install-demo")
        self.assertEqual(result.returncode, 0, (result.stdout, result.stderr))
        self.assert_resources()
        legacy = self.prefix / "bin/jvm-unknown-java25-ghc-legacy-py"
        self.assertTrue(legacy.read_bytes().startswith(("#!" + sys.executable + "\n").encode()))
        self.assertTrue(os.access(legacy, os.X_OK))
        self.assertTrue(self.legacy_calls.is_file())
        # This mock stage ships no scripts/jvm_java_toolchain.sh, so the
        # conditional install-demo copy skips bin/jvm-unknown-java25-ghc.
        self.assertFalse((self.stage / "scripts/jvm_java_toolchain.sh").exists())
        self.assertFalse((self.prefix / "bin/jvm-unknown-java25-ghc").exists())

    def test_install_demo_installs_java_launcher_when_toolchain_present(self):
        toolchain = self.write("scripts/jvm_java_toolchain.sh",
                               "#!/bin/sh\n"
                               "if [ \"$1\" = \"--version\" ]; then echo 'fixture java launcher version'; exit 0; fi\n"
                               "exit 1\n", 0o755)
        self.prefix = self.root / "installed-java"
        result = self.install("install-demo")
        self.assertEqual(result.returncode, 0, (result.stdout, result.stderr))
        command = self.prefix / "bin/jvm-unknown-java25-ghc"
        self.assertEqual(command.read_bytes(), toolchain.read_bytes())
        self.assertTrue(os.access(command, os.X_OK))
        legacy = self.prefix / "bin/jvm-unknown-java25-ghc-legacy-py"
        self.assertTrue(legacy.read_bytes().startswith(("#!" + sys.executable + "\n").encode()))
        self.assertTrue(os.access(legacy, os.X_OK))
        self.assertTrue(self.legacy_calls.is_file())
        lib = self.prefix / "libexec/ghc-jvm"
        for name in LEGACY_HELPERS:
            self.assertEqual((lib / name).read_bytes(), (self.stage / "scripts" / name).read_bytes())
        for name in LEGACY_MODULES:
            self.assertEqual((lib / "jstg2" / name).read_bytes(), (self.stage / "jstg2" / name).read_bytes())
        self.assertEqual((lib / "validator-pythonpath.txt").read_bytes(),
                         (self.build / "demo-bootlib/validator-pythonpath.txt").read_bytes())
        self.assertFalse(self.native_calls.exists())
        self.assertFalse(self.runtime_calls.exists())


if __name__ == "__main__":
    unittest.main()
