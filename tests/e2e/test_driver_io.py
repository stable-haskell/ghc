# SPDX-License-Identifier: Apache-2.0
"""Driver entry-mode regression and protocol boundaries, without tool builds.

The subprocess stand-ins enforce the launcher's two public command shapes:
integer entries require a decimal argument; IO entries forbid that argument.
They also reject an entry whose recorded shape does not match the selected
mode. These are driver checks, not evidence of Haskell compilation or IO.
"""
from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from agent_env import sanitize_env  # noqa: E402
import procgroup  # noqa: E402

TIMEOUT = 30
IO_SOURCE = "module Main where\nmain :: IO ()\nmain = return ()\n"
INTEGER_SOURCE = "{-# LANGUAGE MagicHash #-}\nmodule IntMain where\nimport GHC.Exts\nentry :: Int# -> Int#\nentry n = n\n"

# Read the shape exported by the frontend stand-in, emit it as the program
# artifact, then check it against the independent launcher command contract.
JAVA_STUB = '''import json
import sys
from pathlib import Path

args = sys.argv[1:]
if "ghcjvm.compiler.Main" in args:
    jar = Path(args[args.index("--jar") + 1])
    doc = Path(args[-1])
    jar.write_text(doc.read_text())
    Path(str(jar) + ".tmp").write_text("compiler scratch")
    sys.exit(0)

args = args[args.index("ghcjvm.rts.Main") + 1:]
io = False
link_only = False
while args and args[0].startswith("--"):
    option = args.pop(0)
    if option == "--io":
        io = True
    elif option == "--link-only":
        link_only = True
    elif option != "--stats":
        print("unknown launcher option " + option, file=sys.stderr)
        sys.exit(2)
if len(args) != (2 if io else 3):
    print("expected PROGRAM.jar Module.main" if io else "expected PROGRAM.jar Module.entry N", file=sys.stderr)
    sys.exit(2)
if not io:
    try:
        int(args[2])
    except ValueError:
        print("N must be a decimal Int#", file=sys.stderr)
        sys.exit(2)
shape = json.loads(Path(args[0]).read_text())
mode = "io" if io else "integer"
if shape["mode"] != mode or shape["entry"] != args[1]:
    print("ghc-jvm: link refused: entry shape does not match " + mode, file=sys.stderr)
    sys.exit(3)
if not link_only:
    print("IO bytes" if io else args[2])
sys.exit(0)
'''

FRONTEND_STUB = '''import json
import sys
from pathlib import Path

args = sys.argv[1:]
out = Path(args[args.index("--jstg-out") + 1])
out.mkdir(parents=True)
source = Path(args[-1]).read_text()
io = "main :: IO ()" in source
(out / "Entry.jstg.json").write_text(json.dumps({
    "mode": "io" if io else "integer",
    "entry": "Main.main" if io else "IntMain.entry",
}))
'''

# Only the fake Java executable runs here. Production sandbox behavior is
# covered by the existing sandbox suites; this seam checks run's forwarding.
SANDBOX_STUB = '''import subprocess
from types import SimpleNamespace

class UnsafePath(Exception):
    pass

def launch(argv, *, timeout, **controls):
    result = subprocess.run(argv, capture_output=True, timeout=timeout)
    return SimpleNamespace(stdout=result.stdout, stderr=result.stderr,
                           status=result.returncode, ended="exited", fatal_error_report=None)
'''


class DriverIo(unittest.TestCase):
    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory()
        self.addCleanup(self.work.cleanup)
        self.base = Path(self.work.name)
        root = self.base / "root"
        scripts = root / "scripts"
        scripts.mkdir(parents=True)
        for name in ("ghc_jvm.py", "procgroup.py", "build_root_guard.py", "agent_env.py"):
            shutil.copy(ROOT / "scripts" / name, scripts / name)
        (scripts / "jvm_sandbox.py").write_text(SANDBOX_STUB, encoding="utf-8")
        self.env = sanitize_env()
        self.env.pop("BUILD_ROOT", None)
        subprocess.run(["git", "init", "-q", "--initial-branch=master", str(root)],
                       env=self.env, check=True, timeout=TIMEOUT)
        validator = root / "jstg2"
        validator.mkdir()
        (validator / "__init__.py").write_text("", encoding="utf-8")
        (validator / "__main__.py").write_text("import json, sys\nfor p in sys.argv[1:]:\n    json.load(open(p))\n", encoding="utf-8")
        jars = root / ".build" / "jvm"
        jars.mkdir(parents=True)
        for name in ("ghc-jvm-compiler.jar", "ghc-jvm-rts.jar"):
            (jars / name).write_bytes(b"")
        frontend = root / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
        java = self.base / "jdk" / "bin" / "java"
        for path, body in ((frontend, FRONTEND_STUB), (java, JAVA_STUB)):
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(f"#!{sys.executable}\n" + body, encoding="utf-8")
            path.chmod(0o755)
        self.env["JAVA_HOME"] = str(java.parent.parent)
        self.driver = scripts / "ghc_jvm.py"
        self.out = self.base / "out"
        self.source = self.base / "Entry.hs"

    def invoke(self, *args: str) -> subprocess.CompletedProcess:
        return procgroup.run([sys.executable, str(self.driver), *args], cwd=self.base,
                             env=self.env, timeout=TIMEOUT)

    def build(self, source: str, entry: str, *options: str) -> subprocess.CompletedProcess:
        self.source.write_text(source, encoding="utf-8")
        return self.invoke("build", *options, "--out", str(self.out), "--entry", entry,
                           "--timeout", "10", str(self.source))

    def assert_no_partial_jar(self) -> None:
        for name in ("program.jar", "program.jar.building", "program.jar.building.tmp"):
            self.assertFalse((self.out / name).exists(), name)

    def test_build_io_links_without_an_integer_argument(self) -> None:
        result = self.build(IO_SOURCE, "Main.main", "--io")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue((self.out / "program.jar").is_file())
        self.assertFalse((self.out / "program.jar.building").exists())

    def test_default_build_preserves_the_integer_contract(self) -> None:
        result = self.build(INTEGER_SOURCE, "IntMain.entry")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue((self.out / "program.jar").is_file())

    def test_default_build_refuses_an_io_entry_and_removes_partial_jars(self) -> None:
        result = self.build(IO_SOURCE, "Main.main")
        self.assertEqual(result.returncode, 5, result.stderr)
        self.assertIn("entry shape does not match integer", result.stderr)
        self.assert_no_partial_jar()

    def test_io_build_refuses_an_integer_entry_and_removes_partial_jars(self) -> None:
        result = self.build(INTEGER_SOURCE, "IntMain.entry", "--io")
        self.assertEqual(result.returncode, 5, result.stderr)
        self.assertIn("entry shape does not match io", result.stderr)
        self.assert_no_partial_jar()

    def test_run_forwards_io_and_jvm_options_without_an_integer_argument(self) -> None:
        jar = self.base / "io.jar"
        jar.write_text('{"mode":"io","entry":"Main.main"}', encoding="utf-8")
        result = self.invoke("run", "--jvm", "-Xss256k", "--io", "--stats", "io.jar", "Main.main")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "IO bytes\n")

    def test_run_io_keeps_the_launchers_extra_argument_usage_error(self) -> None:
        jar = self.base / "io.jar"
        jar.write_text('{"mode":"io","entry":"Main.main"}', encoding="utf-8")
        result = self.invoke("run", "--io", "io.jar", "Main.main", "0")
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertIn("expected PROGRAM.jar Module.main", result.stderr)
        self.assertNotIn("Traceback", result.stderr)

    def test_default_run_preserves_the_integer_argument(self) -> None:
        jar = self.base / "integer.jar"
        jar.write_text('{"mode":"integer","entry":"IntMain.entry"}', encoding="utf-8")
        result = self.invoke("run", "integer.jar", "IntMain.entry", "42")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "42\n")


if __name__ == "__main__":
    unittest.main()
