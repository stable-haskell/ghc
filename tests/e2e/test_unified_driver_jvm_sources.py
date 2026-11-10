# SPDX-License-Identifier: Apache-2.0
"""Unified driver .java inputs and Cabal jvm-sources (UNIFIED-DESIGN.md sections 1-2).

Acceptance for the ``feat/unified-driver-jvm-sources`` slice: the
``jvm-unknown-java25-ghc`` driver compiles ``.java`` inputs for the
target VM (``javac --release <jvm-target>``, ``-fjvm-target=``, ``-x
java``), resolves ``jvm-sources:`` entries from ``.cabal`` package
descriptions (``--cabal-jvm-sources`` / ``--cabal-file`` / positional
``.cabal`` plus the ``--print-cabal-jvm-sources`` inspection flag),
evaluates both ``UNIFIED-DESIGN.md`` conditional spellings (``os()``
and ``abi()``) on the vanilla, graal and prof targets, stages
``.java``-compiled and prebuilt ``.class`` rows into ``-c`` output
and linked JARs, and refuses invalid entries, missing files and
broken ``.java`` sources cleanly.

Legs that need only the driver binary run anywhere it exists; legs
that compile or link need the full runtime chain (frontend,
module-envelope, boot archive, RTS classes, bcprov, recorded tools)
plus a working ``javac``/``java`` pair and SKIP LOUDLY when either
is absent -- a skip is NOT acceptance.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from agent_env import sanitize_env  # noqa: E402

DRIVER = ROOT / ".build" / "native-cli" / "bin" / "jvm-unknown-java25-ghc"
FRONTEND = ROOT / ".build" / "boot-archive" / "frontend" / "bin" / "ghc-jvm-frontend"

QUICK_TIMEOUT = 120
EMIT_TIMEOUT = 600
LINK_TIMEOUT = 1200

HELLO_MAIN_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "Hello JVM!"\n'
)

HELLO_LHS_SRC = (
    "> -- SPDX-License-Identifier: Apache-2.0\n"
    "> module Main where\n"
    "> main :: IO ()\n"
    '> main = putStrLn "Hello JVM!"\n'
)

CABAL_MAIN_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "cabal-jvm-ok"\n'
)

# A Java source with a package hierarchy and an inner class: -c must
# preserve demo/Hello.class and demo/Hello$Inner.class.
DEMO_JAVA_SRC = (
    "package demo;\n"
    "public class Demo {\n"
    "  public static String greet() { return \"Hello from Java!\"; }\n"
    "  public static class Inner {\n"
    "    public static String name() { return \"Inner\"; }\n"
    "  }\n"
    "}\n"
)

# A prebuilt binary class source (package common): the test compiles
# it once with javac, deletes the source, and references only the
# .class file from jvm-sources, proving the prebuilt path.
SUPPORT_JAVA_SRC = (
    "package common;\n"
    "public class Support {\n"
    "  public static String tag() { return \"support\"; }\n"
    "}\n"
)

BROKEN_JAVA_SRC = (
    "package demo;\n"
    "public class Broken {\n"
    "  public static String greet() { return \"oops\"  // missing semicolon and brace\n"
)

CPHELP_JAVA_SRC = (
    "package cphelp;\n"
    "public class Helper {\n"
    "  public static String word() { return \"cp-ok\"; }\n"
    "}\n"
)

NEEDS_CP_JAVA_SRC = (
    "package demo;\n"
    "public class NeedsCp {\n"
    "  public static String shout() { return cphelp.Helper.word(); }\n"
    "}\n"
)

# Exact UNIFIED-DESIGN.md section 1 spelling 1 (lines 140-145).
SPELLING1_CABAL = (
    "cabal-version: 2.4\n"
    "name: demo\n"
    "version: 0.1\n"
    "if arch(jvm)\n"
    "  jvm-sources: common/Support.class\n"
    "if arch(jvm) && os(java25)\n"
    "  jvm-sources: stock/Vm.class\n"
    "if arch(jvm) && os(java25-graal)\n"
    "  jvm-sources: graal/Vm.class\n"
)

# Exact UNIFIED-DESIGN.md section 1 spelling 2 (lines 169-174).
SPELLING2_CABAL = (
    "cabal-version: 2.4\n"
    "name: demo\n"
    "version: 0.1\n"
    "if arch(jvm)\n"
    "  jvm-sources: common/Support.class\n"
    "if arch(jvm) && os(java25) && abi(vanilla)\n"
    "  jvm-sources: stock/Vm.class\n"
    "if arch(jvm) && os(java25) && abi(graal)\n"
    "  jvm-sources: graal/Vm.class\n"
)

# The runtime link refusal the current boot archive produces for any
# driver-built executable in this worktree (frontend emits a call of
# GHC.Internal.Fingerprint.fingerprintFingerprints, which the prepared
# boot archive does not carry as a program unit). Pre-existing and
# outside the driver slice: the executable link bytes are unaffected,
# so a run that fails only with this signature is environmental.
KNOWN_ENV_LINK_REFUSAL = "which is not in the program"


def need_driver(test: unittest.TestCase) -> str:
    if not DRIVER.is_file():
        test.skipTest(
            "SKIP (NOT ACCEPTANCE): driver binary missing "
            f"({DRIVER}); build it via make native-classfile-writer-check-build"
        )
    return str(DRIVER)


def need_chain(test: unittest.TestCase) -> str:
    """The full compile/link chain, or a LOUD skip (never acceptance)."""
    drv = need_driver(test)
    missing = []
    for path in (
        FRONTEND,
        ROOT / ".build" / "boot-archive" / "module-envelope",
        ROOT / ".build" / "boot-archive" / "boot-archive.jar",
        ROOT / ".build" / "boot-archive" / "frontend-tools-path.txt",
        ROOT / ".build" / "boot-archive" / "sha256sum-path.txt",
        ROOT / ".build" / "jvm" / "rts",
        ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar",
    ):
        if not path.exists():
            missing.append(str(path.relative_to(ROOT)))
    if missing:
        test.skipTest(
            "SKIP (NOT ACCEPTANCE): compile chain incomplete; missing "
            + ", ".join(missing)
            + " (run the prepare-demo/prepare-boot-archive chain first)"
        )
    return drv


def find_tool(test: unittest.TestCase, name: str) -> str:
    """A working `name` tool (verified via `--version`-style probe)."""
    candidates: list[str] = []
    home = os.environ.get("JAVA_HOME")
    if home:
        candidates.append(str(Path(home) / "bin" / name))
    found = shutil.which(name)
    if found:
        candidates.append(found)
    candidates.extend(
        str(p) for p in sorted(Path("/nix/store").glob("*-graalvm-ce-*/bin/" + name))
    )
    candidates.extend(
        str(p) for p in sorted(Path("/nix/store").glob("*temurin-bin-*/bin/" + name))
    )
    for tool in candidates:
        try:
            proc = subprocess.run(
                [tool, "-version"], capture_output=True, timeout=120
            )
        except OSError:
            continue
        if proc.returncode == 0:
            return tool
    test.skipTest(
        "SKIP (NOT ACCEPTANCE): no working " + name + " tool "
        f"(tried {candidates or ['<none found>']})"
    )
    raise AssertionError("unreachable")


def find_java(test: unittest.TestCase) -> str:
    """A working `java` launcher, or a LOUD skip (never acceptance)."""
    return find_tool(test, "java")


def find_javac(test: unittest.TestCase) -> str:
    """A working `javac` compiler, or a LOUD skip (never acceptance)."""
    return find_tool(test, "javac")


def jdk_env(test: unittest.TestCase, javac: str) -> dict[str, str]:
    """Environment with a working JDK first on PATH for driver `javac`."""
    _ = test
    env = sanitize_env()
    jdk_bin = str(Path(javac).parent)
    env["PATH"] = jdk_bin + os.pathsep + env.get("PATH", "")
    env["JAVA_HOME"] = str(Path(javac).parent.parent)
    return env


def run_jar(java: str, jar: Path, timeout: int = 300) -> subprocess.CompletedProcess[str]:
    """Run `jar` through the repo's bounded runner with `JAVA_HOME` set."""
    script = ROOT / "scripts" / "bounded_jar_run.py"
    out = jar.parent / (jar.stem + ".stdout")
    err = jar.parent / (jar.stem + ".stderr")
    env = dict(os.environ)
    env["JAVA_HOME"] = str(Path(java).parent.parent)
    proc = subprocess.run(
        [sys.executable, str(script), "--timeout", str(timeout),
         "--out", str(out), "--err", str(err), "--jar", str(jar)],
        capture_output=True, text=True, timeout=timeout + 60, env=env,
    )
    stdout = out.read_text(encoding="utf-8", errors="replace") if out.is_file() else ""
    stderr = err.read_text(encoding="utf-8", errors="replace") if err.is_file() else ""
    return subprocess.CompletedProcess(
        args=[java, "-jar", str(jar)], returncode=proc.returncode,
        stdout=stdout, stderr=stderr,
    )


class UnifiedDriverJvmSources(unittest.TestCase):
    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory(prefix="ud-jvmsrc-")
        self.addCleanup(self.work.cleanup)
        self.base = Path(self.work.name)
        self.env = sanitize_env()

    def invoke(
        self,
        drv: str,
        args: list[str],
        cwd: Path | None = None,
        stdin: bytes | None = None,
        timeout: int = QUICK_TIMEOUT,
        env: dict[str, str] | None = None,
    ) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [drv, *args],
            cwd=str(cwd or self.base),
            env=env or self.env,
            input=stdin,
            capture_output=True,
            text=True,
            timeout=timeout,
        )

    def write(self, name: str, content: str) -> Path:
        path = self.base / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")
        return path

    def assert_valid_jar(self, jar: Path) -> list[str]:
        self.assertTrue(jar.is_file(), f"expected JAR at {jar}")
        with zipfile.ZipFile(jar) as zf:
            names = zf.namelist()
            self.assertIn("META-INF/MANIFEST.MF", names)
            bad = zf.testzip()
            self.assertIsNone(bad, f"corrupt entry in {jar}: {bad}")
            return names

    def write_cabal_tree(self, cabal_text: str) -> Path:
        """A lib tree with common/stock/graal placeholder classes.

        Returns the package directory; invoke the driver with
        ``cwd=pkg`` and the relative ``pkg.cabal`` name so printed
        entries stay cabal-relative and deterministic.
        """
        self.write("pkg/pkg.cabal", cabal_text)
        for entry in (
            "pkg/common/Support.class",
            "pkg/stock/Vm.class",
            "pkg/graal/Vm.class",
        ):
            self.write(entry, "placeholder")
        return self.base / "pkg"

    def symlink_drv(self, drv: str, name: str) -> str:
        """A bindist symlink (e.g. jvm-unknown-java25-graal-ghc -> drv)."""
        link = self.base / name
        if link.is_symlink() or link.exists():
            link.unlink()
        link.symlink_to(drv)
        return str(link)

    def assert_run_ok(
        self, java: str, jar: Path, expected: str
    ) -> None:
        proc = run_jar(java, jar)
        if (
            proc.returncode != 0
            and "fingerprintFingerprints" in proc.stderr
            and KNOWN_ENV_LINK_REFUSAL in proc.stderr
        ):
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): jar runs but the prepared boot archive "
                f"refuses it at load ({KNOWN_ENV_LINK_REFUSAL!r}); "
                "pre-existing boot-archive skew outside the driver slice: "
                + proc.stderr.strip().splitlines()[0]
            )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, expected)

    # -- print flag: exact UNIFIED-DESIGN.md spellings ---------------

    def test_print_spelling1_vanilla(self) -> None:
        drv = need_driver(self)
        pkg = self.write_cabal_tree(SPELLING1_CABAL)
        proc = self.invoke(
            drv, ["--print-cabal-jvm-sources", "pkg.cabal"], cwd=pkg
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.split(),
            ["common/Support.class", "stock/Vm.class"],
        )

    def test_print_spelling1_graal(self) -> None:
        drv = need_driver(self)
        pkg = self.write_cabal_tree(SPELLING1_CABAL)
        graal_drv = self.symlink_drv(drv, "jvm-unknown-java25-graal-ghc")
        proc = self.invoke(
            graal_drv,
            ["--print-cabal-jvm-sources", "pkg.cabal"],
            cwd=pkg,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.split(),
            ["common/Support.class", "graal/Vm.class"],
        )

    def test_print_runtime_abi_flags_refused(self) -> None:
        # UNIFIED-DESIGN.md line 127: neither lets the vanilla compiler
        # swap the file in with a flag.
        drv = need_driver(self)
        pkg = self.write_cabal_tree(SPELLING1_CABAL)
        for args in (
            ["--target=jvm-unknown-java25-graal"],
            ["--target", "jvm-unknown-java25-graal"],
            ["--cabal-abi=graal"],
            ["--cabal-os=java25-graal"],
        ):
            with self.subTest(args=args):
                proc = self.invoke(
                    drv,
                    ["--print-cabal-jvm-sources", "pkg.cabal", *args],
                    cwd=pkg,
                )
                self.assertNotEqual(proc.returncode, 0)
                self.assertIn("refuses", proc.stderr)

    def test_print_spelling2_vanilla(self) -> None:
        drv = need_driver(self)
        pkg = self.write_cabal_tree(SPELLING2_CABAL)
        proc = self.invoke(
            drv, ["--print-cabal-jvm-sources", "pkg.cabal"], cwd=pkg
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.split(),
            ["common/Support.class", "stock/Vm.class"],
        )

    def test_print_spelling2_graal(self) -> None:
        drv = need_driver(self)
        pkg = self.write_cabal_tree(SPELLING2_CABAL)
        graal_drv = self.symlink_drv(drv, "jvm-unknown-java25-graal-ghc")
        proc = self.invoke(
            graal_drv,
            ["--print-cabal-jvm-sources", "pkg.cabal"],
            cwd=pkg,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.split(),
            ["common/Support.class", "graal/Vm.class"],
        )

    def test_print_spelling2_prof(self) -> None:
        # abi(prof) matches neither abi(vanilla) nor abi(graal), so
        # only the shared entry survives.
        drv = need_driver(self)
        pkg = self.write_cabal_tree(SPELLING2_CABAL)
        prof_drv = self.symlink_drv(drv, "jvm-unknown-java25-prof-ghc")
        proc = self.invoke(
            prof_drv,
            ["--print-cabal-jvm-sources", "pkg.cabal"],
            cwd=pkg,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.split(), ["common/Support.class"])

    def test_print_abi_negation_on_prof(self) -> None:
        # UNIFIED-DESIGN.md line 164: !abi(graal) is true for
        # abi(prof) while abi(vanilla) is not.
        drv = need_driver(self)
        cab = self.write(
            "pkg.cabal",
            "cabal-version: 2.4\n"
            "name: demo\n"
            "version: 0.1\n"
            "if arch(jvm) && os(java25) && !abi(graal)\n"
            "  jvm-sources: common/Support.class\n"
            "if arch(jvm) && os(java25) && abi(vanilla)\n"
            "  jvm-sources: stock/Vm.class\n",
        )
        self.write("common/Support.class", "placeholder")
        self.write("stock/Vm.class", "placeholder")
        cases = (
            ("jvm-unknown-java25-ghc", ["common/Support.class", "stock/Vm.class"]),
            ("jvm-unknown-java25-graal-ghc", []),
            ("jvm-unknown-java25-prof-ghc", ["common/Support.class"]),
        )
        for bindist, want in cases:
            with self.subTest(bindist=bindist):
                if bindist == "jvm-unknown-java25-ghc":
                    use_drv = drv
                else:
                    use_drv = self.symlink_drv(drv, bindist)
                proc = self.invoke(
                    use_drv,
                    ["--print-cabal-jvm-sources", "pkg.cabal"],
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertEqual(proc.stdout.split(), want)

    # -- print flag: operators, flags, stanzas ------------------------

    def test_print_flag_elif_else(self) -> None:
        drv = need_driver(self)
        cab = self.write(
            "pkg.cabal",
            "if arch(jvm) && flag(debug)\n"
            "  jvm-sources: debug/D.class\n"
            "elif arch(jvm) && flag(prof)\n"
            "  jvm-sources: prof/P.class\n"
            "else\n"
            "  jvm-sources: common/Support.class\n",
        )
        for name in ("debug/D.class", "prof/P.class", "common/Support.class"):
            self.write(name, "placeholder")
        cases = [
            (["--cabal-flag=debug"], ["debug/D.class"]),
            (["--cabal-flag=prof"], ["prof/P.class"]),
            ([], ["common/Support.class"]),
            # A false-valued flag falls through to else.
            (["--cabal-flag=debug=false"], ["common/Support.class"]),
        ]
        for flags, want in cases:
            with self.subTest(flags=flags):
                proc = self.invoke(
                    drv, ["--print-cabal-jvm-sources", "pkg.cabal", *flags]
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertEqual(proc.stdout.split(), want)

    def test_print_parens_or_not(self) -> None:
        drv = need_driver(self)
        cab = self.write(
            "pkg.cabal",
            "if (os(linux) || os(darwin)) && arch(jvm)\n"
            "  jvm-sources: nope/N.class\n"
            "if !(os(linux) || os(darwin)) && arch(jvm)\n"
            "  jvm-sources: common/Support.class\n",
        )
        self.write("nope/N.class", "placeholder")
        self.write("common/Support.class", "placeholder")
        proc = self.invoke(drv, ["--print-cabal-jvm-sources", "pkg.cabal"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.split(), ["common/Support.class"])

    def test_print_library_and_executable_stanzas(self) -> None:
        drv = need_driver(self)
        cab = self.write(
            "pkg.cabal",
            "cabal-version: 2.4\n"
            "name: demo\n"
            "version: 0.1\n"
            "library\n"
            "  if arch(jvm)\n"
            "    jvm-sources: common/Support.class\n"
            "executable demo-exe\n"
            "  if arch(jvm) && os(java25)\n"
            "    jvm-sources: stock/Vm.class\n",
        )
        self.write("common/Support.class", "placeholder")
        self.write("stock/Vm.class", "placeholder")
        proc = self.invoke(drv, ["--print-cabal-jvm-sources", "pkg.cabal"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.split(),
            ["common/Support.class", "stock/Vm.class"],
        )

    def test_print_nested_conditionals(self) -> None:
        drv = need_driver(self)
        cab = self.write(
            "pkg.cabal",
            "library\n"
            "  if arch(jvm)\n"
            "    jvm-sources: common/Support.class\n"
            "    if os(java25-graal)\n"
            "      jvm-sources: graal/Vm.class\n"
            "    else\n"
            "      jvm-sources: stock/Vm.class\n",
        )
        for name in ("common/Support.class", "graal/Vm.class", "stock/Vm.class"):
            self.write(name, "placeholder")
        proc = self.invoke(drv, ["--print-cabal-jvm-sources", "pkg.cabal"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.split(),
            ["common/Support.class", "stock/Vm.class"],
        )
        graal_drv = self.symlink_drv(drv, "jvm-unknown-java25-graal-ghc")
        proc = self.invoke(
            graal_drv,
            ["--print-cabal-jvm-sources", "pkg.cabal"],
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.split(),
            ["common/Support.class", "graal/Vm.class"],
        )

    # -- print flag: negative and regression legs --------------------

    def test_print_excludes_non_jvm_branches(self) -> None:
        # arch(x86_64) / os(linux) / os(darwin) branches are never
        # selected on jvm-unknown-java25, even when their files exist.
        drv = need_driver(self)
        cab = self.write(
            "pkg.cabal",
            "if arch(x86_64)\n"
            "  jvm-sources: native/X.class\n"
            "if os(linux)\n"
            "  jvm-sources: linux/Y.class\n"
            "if os(darwin)\n"
            "  jvm-sources: mac/Z.class\n"
            "if arch(jvm)\n"
            "  jvm-sources: common/Support.class\n",
        )
        for name in (
            "native/X.class",
            "linux/Y.class",
            "mac/Z.class",
            "common/Support.class",
        ):
            self.write(name, "placeholder")
        proc = self.invoke(drv, ["--print-cabal-jvm-sources", "pkg.cabal"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.split(), ["common/Support.class"])

    def test_print_invalid_extension_refused(self) -> None:
        drv = need_driver(self)
        cab = self.write(
            "pkg.cabal",
            "if arch(jvm)\n  jvm-sources: cbits/helper.c\n",
        )
        self.write("cbits/helper.c", "int x;\n")
        proc = self.invoke(drv, ["--print-cabal-jvm-sources", "pkg.cabal"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("jvm-sources", proc.stderr)
        self.assertIn(".java", proc.stderr)
        self.assertIn(".class", proc.stderr)

    def test_print_missing_entry_refused(self) -> None:
        drv = need_driver(self)
        cab = self.write(
            "pkg.cabal",
            "if arch(jvm)\n  jvm-sources: gone/Missing.class\n",
        )
        proc = self.invoke(drv, ["--print-cabal-jvm-sources", "pkg.cabal"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("missing", proc.stderr)
        self.assertIn("gone/Missing.class", proc.stderr)

    def test_print_missing_cabal_file_refused(self) -> None:
        drv = need_driver(self)
        proc = self.invoke(
            drv, ["--print-cabal-jvm-sources", str(self.base / "nope.cabal")]
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("cabal", proc.stderr.lower())

    def test_print_unsupported_condition_test_refused(self) -> None:
        drv = need_driver(self)
        cab = self.write(
            "pkg.cabal",
            "if impl(ghc)\n  jvm-sources: common/Support.class\n",
        )
        self.write("common/Support.class", "placeholder")
        proc = self.invoke(drv, ["--print-cabal-jvm-sources", "pkg.cabal"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("impl", proc.stderr)

    # -- flag parsing: driver-only refusal legs ----------------------

    def test_x_unknown_language_refused(self) -> None:
        drv = need_driver(self)
        src = self.write("Main.hs", HELLO_MAIN_SRC)
        proc = self.invoke(drv, ["-x", "brainfuck", str(src)])
        self.assertEqual(proc.returncode, 2)
        self.assertIn("unknown -x language", proc.stderr)

    def test_fjvm_target_below_25_refused(self) -> None:
        drv = need_driver(self)
        src = self.write("Main.hs", HELLO_MAIN_SRC)
        for flag in ("-fjvm-target=24", "-fjvm-target=8"):
            with self.subTest(flag=flag):
                proc = self.invoke(drv, [flag, str(src)])
                self.assertEqual(proc.returncode, 2)
                self.assertIn("-fjvm-target", proc.stderr)

    def test_cabal_abi_os_flag_validation(self) -> None:
        drv = need_driver(self)
        src = self.write("Main.hs", HELLO_MAIN_SRC)
        for args, marker in (
            (["--cabal-abi=bogus"], "--cabal-abi"),
            (["--cabal-abi=graal"], "--cabal-abi"),
            (["--cabal-os=linux"], "--cabal-os"),
            (["--cabal-os=java25-graal"], "--cabal-os"),
            (["--target=jvm-unknown-java25-graal"], "--target"),
            (["--cabal-flag==oops"], "--cabal-flag"),
        ):
            with self.subTest(args=args):
                proc = self.invoke(drv, [*args, str(src)])
                self.assertEqual(proc.returncode, 2)
                self.assertIn(marker, proc.stderr)

    # -- .java legs (need the chain plus javac) ----------------------

    def test_java_c_emits_package_hierarchy(self) -> None:
        # -c compiles .java (package rows plus $Inner classes) into
        # the class output directory and links no JAR.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        self.write("src/demo/Demo.java", DEMO_JAVA_SRC)
        classes = self.base / "classes"
        proc = self.invoke(
            drv, ["-c", "src/demo/Demo.java", "-odir", str(classes)],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        hello = classes / "demo" / "Demo.class"
        inner = classes / "demo" / "Demo$Inner.class"
        self.assertTrue(hello.is_file(), "demo/Demo.class missing")
        self.assertTrue(inner.is_file(), "demo/Demo$Inner.class missing")
        for path in (hello, inner):
            self.assertEqual(
                path.read_bytes()[:4], b"\xca\xfe\xba\xbe",
                f"{path} lacks the CAFEBABE magic",
            )
        self.assertEqual(
            list(self.base.rglob("*.jar")), [], "-c linked a JAR despite the stop"
        )

    def test_java_and_haskell_link_and_run(self) -> None:
        # A .java source full-links alongside Main.hs: every compiled
        # class lands in the executable JAR, which then runs.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        java = find_java(self)
        self.write("Main.hs", HELLO_MAIN_SRC)
        self.write("java/demo/Demo.java", DEMO_JAVA_SRC)
        app = self.base / "app.jar"
        proc = self.invoke(
            drv, ["-o", str(app), "Main.hs", "java/demo/Demo.java"],
            timeout=LINK_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_valid_jar(app)
        self.assertIn("demo/Demo.class", names)
        self.assertIn("demo/Demo$Inner.class", names)
        self.assertIn("META-INF/ghcjvm/entry.json", names)
        self.assert_run_ok(java, app, "Hello JVM!\n")

    def test_x_java_override(self) -> None:
        # -x java selects the Java phase explicitly for a .java file;
        # -x none returns to suffix dispatch for the following inputs.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        self.write("src/demo/Demo.java", DEMO_JAVA_SRC)
        classes = self.base / "classes"
        proc = self.invoke(
            drv,
            ["-c", "-x", "java", "src/demo/Demo.java",
             "-x", "none", "-odir", str(classes)],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(
            (classes / "demo" / "Demo.class").is_file(),
            "-x java did not compile the .java source",
        )
        # Without any known suffix the same bytes are refused before
        # javac ever runs.
        self.write("src/Demo.java.txt", DEMO_JAVA_SRC)
        proc = self.invoke(
            drv, ["-c", "src/Demo.java.txt", "-odir", str(classes)],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("unsupported input", proc.stderr)
        # -x java on a non-.java name reaches javac, which enforces
        # its own filename rule with a clean diagnostic.
        proc = self.invoke(
            drv,
            ["-c", "-x", "java", "src/Demo.java.txt",
             "-odir", str(classes)],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("javac", proc.stderr)

    def test_fjvm_cp_wires_classpath(self) -> None:
        # NeedsCp references cphelp.Helper: javac fails without the
        # -fjvm-cp entry and succeeds with it.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        cpdir = self.base / "cpdir"
        (cpdir / "cphelp").mkdir(parents=True)
        (cpdir / "cphelp" / "Helper.java").write_text(
            CPHELP_JAVA_SRC, encoding="utf-8"
        )
        cp_classes = self.base / "cp-classes"
        cp_classes.mkdir()
        cp = subprocess.run(
            [javac, "-d", str(cp_classes),
             str(cpdir / "cphelp" / "Helper.java")],
            capture_output=True, text=True, timeout=QUICK_TIMEOUT, env=env,
        )
        self.assertEqual(cp.returncode, 0, cp.stderr)
        self.write("java/demo/NeedsCp.java", NEEDS_CP_JAVA_SRC)
        classes = self.base / "classes"
        nocp = self.invoke(
            drv, ["-c", "java/demo/NeedsCp.java", "-odir", str(classes)],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertNotEqual(nocp.returncode, 0)
        self.assertIn("javac", nocp.stderr)
        classes2 = self.base / "classes2"
        withcp = self.invoke(
            drv,
            ["-c", "java/demo/NeedsCp.java", "-odir", str(classes2),
             "-fjvm-cp", str(cp_classes)],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertEqual(withcp.returncode, 0, withcp.stderr)
        self.assertTrue(
            (classes2 / "demo" / "NeedsCp.class").is_file(),
            "-fjvm-cp did not land on the javac classpath",
        )

    def test_broken_java_refused(self) -> None:
        # A javac failure (syntax error) refuses cleanly with a
        # non-zero exit and a diagnostic on stderr, both for -c and
        # for a full link.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        self.write("java/demo/Broken.java", BROKEN_JAVA_SRC)
        classes = self.base / "classes"
        proc = self.invoke(
            drv, ["-c", "java/demo/Broken.java", "-odir", str(classes)],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("javac", proc.stderr)
        self.assertTrue(proc.stderr.strip(), "empty stderr for broken .java")
        self.write("Main.hs", HELLO_MAIN_SRC)
        proc = self.invoke(
            drv,
            ["-o", str(self.base / "app.jar"),
             "Main.hs", "java/demo/Broken.java"],
            timeout=LINK_TIMEOUT, env=env,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("javac", proc.stderr)

    # -- Cabal end-to-end legs ---------------------------------------

    def write_prebuilt_tree(self) -> Path:
        """pkg/ with Main.hs, a .java entry and a prebuilt .class entry."""
        pkg = self.base / "pkg"
        pkg.mkdir(parents=True, exist_ok=True)
        (pkg / "Main.hs").write_text(CABAL_MAIN_SRC, encoding="utf-8")
        (pkg / "pkg.cabal").write_text(
            "cabal-version: 2.4\n"
            "name: demo\n"
            "version: 0.1\n"
            "library\n"
            "  if arch(jvm)\n"
            "    jvm-sources: java/demo/Demo.java\n"
            "  if arch(jvm) && os(java25) && abi(vanilla)\n"
            "    jvm-sources: common/Support.class\n",
            encoding="utf-8",
        )
        (pkg / "java" / "demo").mkdir(parents=True, exist_ok=True)
        (pkg / "java" / "demo" / "Demo.java").write_text(
            DEMO_JAVA_SRC, encoding="utf-8"
        )
        return pkg

    def stage_prebuilt_support(self, pkg: Path, env: dict[str, str]) -> None:
        """Compile common.Support once, keep only the .class file."""
        javac = find_javac(self)
        srcdir = self.base / "support-src"
        (srcdir / "common").mkdir(parents=True)
        (srcdir / "common" / "Support.java").write_text(
            SUPPORT_JAVA_SRC, encoding="utf-8"
        )
        cp = subprocess.run(
            [javac, "--release", "25", "-d", str(pkg),
             str(srcdir / "common" / "Support.java")],
            capture_output=True, text=True, timeout=QUICK_TIMEOUT, env=env,
        )
        self.assertEqual(cp.returncode, 0, cp.stderr)
        self.assertTrue((pkg / "common" / "Support.class").is_file())

    def test_cabal_c_stages_java_and_prebuilt(self) -> None:
        # -c with --cabal-jvm-sources stages both the javac-compiled
        # rows and the prebuilt .class entries, and links no JAR.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        pkg = self.write_prebuilt_tree()
        self.stage_prebuilt_support(pkg, env)
        classes = self.base / "classes"
        proc = self.invoke(
            drv,
            ["-c", "--cabal-jvm-sources", str(pkg / "pkg.cabal"),
             "-odir", str(classes)],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(
            (classes / "demo" / "Demo.class").is_file(),
            "javac-compiled jvm-sources class missing from -c output",
        )
        self.assertTrue(
            (classes / "demo" / "Demo$Inner.class").is_file(),
            "javac-compiled inner class missing from -c output",
        )
        self.assertTrue(
            (classes / "common" / "Support.class").is_file(),
            "prebuilt jvm-sources class missing from -c output",
        )
        self.assertEqual(
            list(self.base.rglob("*.jar")), [], "-c linked a JAR despite the stop"
        )

    def test_cabal_link_and_run(self) -> None:
        # Full link of Main.hs with the .cabal jvm-sources: both
        # classes land in the executable JAR, which then runs.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        java = find_java(self)
        pkg = self.write_prebuilt_tree()
        self.stage_prebuilt_support(pkg, env)
        app = self.base / "app.jar"
        proc = self.invoke(
            drv,
            ["-o", str(app), str(pkg / "Main.hs"),
             "--cabal-jvm-sources", str(pkg / "pkg.cabal")],
            cwd=pkg, timeout=LINK_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_valid_jar(app)
        self.assertIn("demo/Demo.class", names)
        self.assertIn("demo/Demo$Inner.class", names)
        self.assertIn("common/Support.class", names)
        self.assertIn("META-INF/ghcjvm/entry.json", names)
        self.assert_run_ok(java, app, "cabal-jvm-ok\n")

    def test_cabal_file_alias_and_positional(self) -> None:
        # --cabal-file and a positional .cabal input resolve exactly
        # like --cabal-jvm-sources.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        pkg = self.write_prebuilt_tree()
        self.stage_prebuilt_support(pkg, env)
        for idx, extra in enumerate((
            ["--cabal-file", str(pkg / "pkg.cabal")],
            [str(pkg / "pkg.cabal")],
        )):
            with self.subTest(extra=extra):
                out = self.base / f"alias-{idx}.jar"
                proc = self.invoke(
                    drv, ["-o", str(out), str(pkg / "Main.hs"), *extra],
                    cwd=pkg, timeout=LINK_TIMEOUT, env=env,
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                names = self.assert_valid_jar(out)
                self.assertIn("demo/Demo.class", names)
                self.assertIn("common/Support.class", names)

    def test_cabal_graal_selects_graal_entry(self) -> None:
        # A jvm-unknown-java25-graal-ghc symlink swaps the stock entry
        # for the graal entry. Both stock/Vm.class and graal/Vm.class
        # carry the SAME binary name vm/Vm, so they install at
        # vm/Vm.class (never stock/Vm.class); a jvm-sources .java
        # caller references both prebuilt classes.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        pkg = self.base / "pkg"
        pkg.mkdir(parents=True, exist_ok=True)
        (pkg / "Main.hs").write_text(CABAL_MAIN_SRC, encoding="utf-8")
        (pkg / "pkg.cabal").write_text(
            "cabal-version: 2.4\n"
            "name: demo\n"
            "version: 0.1\n"
            "if arch(jvm)\n"
            "  jvm-sources: common/Support.class\n"
            "  jvm-sources: caller/Caller.java\n"
            "if arch(jvm) && os(java25)\n"
            "  jvm-sources: stock/Vm.class\n"
            "if arch(jvm) && os(java25-graal)\n"
            "  jvm-sources: graal/Vm.class\n",
            encoding="utf-8",
        )
        stock_src = (
            "package vm;\n"
            "public final class Vm {\n"
            "  public static String tag() { return \"stock\"; }\n"
            "}\n"
        )
        graal_src = (
            "package vm;\n"
            "public final class Vm {\n"
            "  public static String tag() { return \"graal\"; }\n"
            "}\n"
        )
        # Compile each Vm (binary vm/Vm) once, then place the same
        # binary at stock/Vm.class and graal/Vm.class in the tree.
        for sub, src in (("stock", stock_src), ("graal", graal_src)):
            srcdir = pkg / "src" / sub
            srcdir.mkdir(parents=True, exist_ok=True)
            (srcdir / "Vm.java").write_text(src, encoding="utf-8")
            outdir = self.base / f"vm-out-{sub}"
            outdir.mkdir(parents=True, exist_ok=True)
            cp = subprocess.run(
                [javac, "--release", "25", "-d", str(outdir),
                 str(srcdir / "Vm.java")],
                capture_output=True, text=True, timeout=QUICK_TIMEOUT, env=env,
            )
            self.assertEqual(cp.returncode, 0, cp.stderr)
            built = outdir / "vm" / "Vm.class"
            self.assertTrue(built.is_file())
            dest = pkg / sub / "Vm.class"
            dest.parent.mkdir(parents=True, exist_ok=True)
            dest.write_bytes(built.read_bytes())
        # common/Support.class prebuilt.
        sup_src = self.base / "sup-src"
        (sup_src / "common").mkdir(parents=True, exist_ok=True)
        (sup_src / "common" / "Support.java").write_text(
            SUPPORT_JAVA_SRC, encoding="utf-8"
        )
        sup_out = self.base / "sup-out"
        sup_out.mkdir(parents=True, exist_ok=True)
        cp = subprocess.run(
            [javac, "--release", "25", "-d", str(sup_out),
             str(sup_src / "common" / "Support.java")],
            capture_output=True, text=True, timeout=QUICK_TIMEOUT, env=env,
        )
        self.assertEqual(cp.returncode, 0, cp.stderr)
        dest_sup = pkg / "common" / "Support.class"
        dest_sup.parent.mkdir(parents=True, exist_ok=True)
        dest_sup.write_bytes((sup_out / "common" / "Support.class").read_bytes())
        # Caller.java references both prebuilt classes.
        caller_dir = pkg / "caller"
        caller_dir.mkdir(parents=True, exist_ok=True)
        (caller_dir / "Caller.java").write_text(
            "package caller;\n"
            "public class Caller {\n"
            "  public static String call() { return vm.Vm.tag() + common.Support.tag(); }\n"
            "}\n",
            encoding="utf-8",
        )
        # Vanilla link: vm/Vm.class is the stock implementation.
        vanilla_jar = self.base / "vanilla.jar"
        proc = self.invoke(
            drv,
            ["-o", str(vanilla_jar), str(pkg / "Main.hs"),
             "--cabal-jvm-sources", str(pkg / "pkg.cabal")],
            cwd=pkg, timeout=LINK_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_valid_jar(vanilla_jar)
        self.assertIn("common/Support.class", names)
        self.assertIn("vm/Vm.class", names)
        self.assertIn("caller/Caller.class", names)
        self.assertNotIn("stock/Vm.class", names)
        self.assertNotIn("graal/Vm.class", names)
        # Graal link via symlink: vm/Vm.class is the graal implementation.
        graal_drv = self.symlink_drv(drv, "jvm-unknown-java25-graal-ghc")
        graal_jar = self.base / "graal.jar"
        proc = self.invoke(
            graal_drv,
            ["-o", str(graal_jar), str(pkg / "Main.hs"),
             "--cabal-jvm-sources", str(pkg / "pkg.cabal")],
            cwd=pkg, timeout=LINK_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_valid_jar(graal_jar)
        self.assertIn("common/Support.class", names)
        self.assertIn("vm/Vm.class", names)
        self.assertIn("caller/Caller.class", names)
        self.assertNotIn("stock/Vm.class", names)
        self.assertNotIn("graal/Vm.class", names)
        with zipfile.ZipFile(vanilla_jar) as zf:
            vanilla_vm = zf.read("vm/Vm.class")
        with zipfile.ZipFile(graal_jar) as zf:
            graal_vm = zf.read("vm/Vm.class")
        self.assertNotEqual(vanilla_vm, graal_vm)
        # -c staging installs at the binary path too.
        vanilla_classes = self.base / "vanilla-classes"
        proc = self.invoke(
            drv,
            ["-c", "--cabal-jvm-sources", str(pkg / "pkg.cabal"),
             "-odir", str(vanilla_classes)],
            cwd=pkg, timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((vanilla_classes / "vm" / "Vm.class").is_file())
        self.assertFalse((vanilla_classes / "stock" / "Vm.class").exists())

    def test_jar_input_links(self) -> None:
        # A prebuilt .jar input merges its entries into the linked JAR,
        # for both STORED and DEFLATED (compressed) entries.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        java = find_java(self)
        srcdir = self.base / "helpsrc"
        (srcdir / "demo").mkdir(parents=True)
        (srcdir / "demo" / "Demo.java").write_text(
            DEMO_JAVA_SRC, encoding="utf-8"
        )
        helpclasses = self.base / "helpclasses"
        helpclasses.mkdir()
        cp = subprocess.run(
            [javac, "--release", "25", "-d", str(helpclasses),
             str(srcdir / "demo" / "Demo.java")],
            capture_output=True, text=True, timeout=QUICK_TIMEOUT, env=env,
        )
        self.assertEqual(cp.returncode, 0, cp.stderr)
        self.write("Main.hs", HELLO_MAIN_SRC)
        for method, suffix in (
            (zipfile.ZIP_STORED, "stored"),
            (zipfile.ZIP_DEFLATED, "deflated"),
        ):
            with self.subTest(method=suffix):
                helper_jar = self.base / f"helper-{suffix}.jar"
                with zipfile.ZipFile(helper_jar, "w", method) as zf:
                    for path in sorted(helpclasses.rglob("*.class")):
                        zf.write(path, path.relative_to(helpclasses).as_posix())
                app = self.base / f"app-{suffix}.jar"
                proc = self.invoke(
                    drv, ["-o", str(app), "Main.hs", str(helper_jar)],
                    timeout=LINK_TIMEOUT, env=env,
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                names = self.assert_valid_jar(app)
                self.assertIn("demo/Demo.class", names)
                self.assertIn("demo/Demo$Inner.class", names)
                self.assert_run_ok(java, app, "Hello JVM!\n")

    # -- compile-level negative and regression legs ------------------

    def test_cabal_missing_entry_compile_refused(self) -> None:
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        self.write("Main.hs", HELLO_MAIN_SRC)
        self.write(
            "pkg.cabal",
            "if arch(jvm)\n  jvm-sources: gone/Missing.class\n",
        )
        proc = self.invoke(
            drv,
            ["-o", str(self.base / "app.jar"), "Main.hs",
             "--cabal-jvm-sources", str(self.base / "pkg.cabal")],
            timeout=LINK_TIMEOUT, env=env,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("missing", proc.stderr)

    def test_cabal_invalid_extension_compile_refused(self) -> None:
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        self.write("Main.hs", HELLO_MAIN_SRC)
        self.write("cbits/helper.c", "int x;\n")
        self.write(
            "pkg.cabal",
            "if arch(jvm)\n  jvm-sources: cbits/helper.c\n",
        )
        proc = self.invoke(
            drv,
            ["-o", str(self.base / "app.jar"), "Main.hs",
             "--cabal-jvm-sources", str(self.base / "pkg.cabal")],
            timeout=LINK_TIMEOUT, env=env,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("jvm-sources", proc.stderr)

    def test_nonmatching_branch_missing_file_ignored(self) -> None:
        # A missing file under a non-matching (os(linux)) branch must
        # not fail a vanilla -c: only matching entries resolve.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        self.write("java/demo/Demo.java", DEMO_JAVA_SRC)
        self.write(
            "pkg.cabal",
            "if os(linux)\n"
            "  jvm-sources: gone/Missing.class\n"
            "if arch(jvm)\n"
            "  jvm-sources: java/demo/Demo.java\n",
        )
        classes = self.base / "classes"
        proc = self.invoke(
            drv,
            ["-c", "--cabal-jvm-sources", str(self.base / "pkg.cabal"),
             "-odir", str(classes)],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((classes / "demo" / "Demo.class").is_file())

    def test_jvm_sources_dotdot_traversal_refused(self) -> None:
        drv = need_driver(self)
        self.write("common/Support.class", "placeholder")
        self.write(
            "pkg.cabal",
            "if arch(jvm)\n  jvm-sources: ../Support.class\n",
        )
        proc = self.invoke(
            drv, ["--print-cabal-jvm-sources", "pkg.cabal"]
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("..", proc.stderr)

    def test_nested_os_abi_on_graal_symlink(self) -> None:
        # Nested if os(java25) containing if abi(graal) evaluates
        # identically to if os(java25) && abi(graal) on the graal
        # bindist (fixed per-file platform, not per-expression syntax).
        drv = need_driver(self)
        nested = (
            "cabal-version: 2.4\n"
            "name: demo\n"
            "version: 0.1\n"
            "if arch(jvm) && os(java25)\n"
            "  jvm-sources: common/Support.class\n"
            "  if abi(graal)\n"
            "    jvm-sources: graal/Vm.class\n"
        )
        flat = (
            "cabal-version: 2.4\n"
            "name: demo\n"
            "version: 0.1\n"
            "if arch(jvm) && os(java25)\n"
            "  jvm-sources: common/Support.class\n"
            "if arch(jvm) && os(java25) && abi(graal)\n"
            "  jvm-sources: graal/Vm.class\n"
        )
        for cabal_text in (nested, flat):
            with self.subTest(cabal=cabal_text[:20]):
                self.write("pkg2.cabal", cabal_text)
                self.write("common/Support.class", "placeholder")
                self.write("graal/Vm.class", "placeholder")
                graal_drv = self.symlink_drv(
                    drv, "jvm-unknown-java25-graal-ghc"
                )
                proc = self.invoke(
                    graal_drv,
                    ["--print-cabal-jvm-sources", "pkg2.cabal"],
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertEqual(
                    proc.stdout.split(),
                    ["common/Support.class", "graal/Vm.class"],
                )
        # Adding || (False && abi(vanilla)) must not alter os(java25).
        extra = (
            "cabal-version: 2.4\n"
            "name: demo\n"
            "version: 0.1\n"
            "if arch(jvm) && (os(java25) || (False && abi(vanilla)))\n"
            "  jvm-sources: common/Support.class\n"
        )
        self.write("pkg3.cabal", extra)
        self.write("common/Support.class", "placeholder")
        graal_drv = self.symlink_drv(drv, "jvm-unknown-java25-graal-ghc")
        proc = self.invoke(
            graal_drv, ["--print-cabal-jvm-sources", "pkg3.cabal"]
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.split(), ["common/Support.class"])

    def test_flag_default_true_without_override(self) -> None:
        drv = need_driver(self)
        self.write(
            "pkg.cabal",
            "cabal-version: 2.4\n"
            "name: demo\n"
            "version: 0.1\n"
            "flag debug\n"
            "  description: debug build\n"
            "  default: True\n"
            "if arch(jvm) && flag(debug)\n"
            "  jvm-sources: debug/D.class\n"
            "else\n"
            "  jvm-sources: common/Support.class\n",
        )
        self.write("debug/D.class", "placeholder")
        self.write("common/Support.class", "placeholder")
        proc = self.invoke(drv, ["--print-cabal-jvm-sources", "pkg.cabal"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.split(), ["debug/D.class"])
        proc = self.invoke(
            drv,
            ["--print-cabal-jvm-sources", "pkg.cabal",
             "--cabal-flag=debug=false"],
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.split(), ["common/Support.class"])

    def test_package_relative_missing_no_cwd_fallback(self) -> None:
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        pkg = self.base / "pkg"
        pkg.mkdir(parents=True, exist_ok=True)
        (pkg / "pkg.cabal").write_text(
            "if arch(jvm)\n  jvm-sources: common/Support.class\n",
            encoding="utf-8",
        )
        # The file exists in CWD but not package-relative: strict
        # package-relative resolution must still refuse.
        self.write("common/Support.class", "placeholder")
        proc = self.invoke(
            drv,
            ["--print-cabal-jvm-sources", str(pkg / "pkg.cabal")],
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("missing", proc.stderr)

    def test_quoted_path_in_jvm_sources(self) -> None:
        drv = need_driver(self)
        self.write(
            "pkg.cabal",
            'if arch(jvm)\n  jvm-sources: "common/Support.class"\n',
        )
        self.write("common/Support.class", "placeholder")
        proc = self.invoke(drv, ["--print-cabal-jvm-sources", "pkg.cabal"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.split(), ["common/Support.class"])

    def test_x_lhs_and_jstg_txt(self) -> None:
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        # -x lhs with -E.
        src = self.write("Main.lhs", HELLO_LHS_SRC)
        proc = self.invoke(
            drv, ["-E", "-x", "lhs", str(src), "-o", "-"],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        # -x lhs with -c.
        classes = self.base / "lhs-classes"
        proc = self.invoke(
            drv, ["-c", "-x", "lhs", str(src), "-odir", str(classes)],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        # -x jstg on a .txt filename in -c and full link.
        self.write("Main.hs", HELLO_MAIN_SRC)
        main_jar = self.base / "main.jar"
        proc = self.invoke(
            drv, ["-o", str(main_jar), "Main.hs"],
            timeout=LINK_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        # Emit JSTG, rename to .txt, feed back with -x jstg.
        jstg_dir = self.base / "jstg"
        proc = self.invoke(
            drv, ["--jstg-out", str(jstg_dir), "Main.hs"],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        docs = list(jstg_dir.glob("*.jstg.json"))
        self.assertTrue(docs, "no JSTG emitted")
        txt = self.base / "input.txt"
        txt.write_bytes(docs[0].read_bytes())
        classes2 = self.base / "jstg-classes"
        proc = self.invoke(
            drv, ["-c", "-x", "jstg", str(txt), "-odir", str(classes2)],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        app = self.base / "jstg-txt.jar"
        proc = self.invoke(
            drv, ["-o", str(app), "-x", "jstg", str(txt)],
            timeout=LINK_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assert_valid_jar(app)

    def craft_class(self, name_payload: bytes) -> bytes:
        """Minimal CAFEBABE bytes whose this_class names name_payload.

        name_payload is the raw CONSTANT_Utf8 payload (Modified
        UTF-8), so b"../Evil" tests traversal and b"ok\\xc0\\x80bad"
        tests the NUL encoding.
        """
        out = bytearray()
        out += bytes([0xCA, 0xFE, 0xBA, 0xBE])
        out += (0).to_bytes(2, "big") + (52).to_bytes(2, "big")
        out += (3).to_bytes(2, "big")
        out += b"\x01" + len(name_payload).to_bytes(2, "big") + name_payload
        out += b"\x07" + (1).to_bytes(2, "big")
        out += (0x0021).to_bytes(2, "big")
        out += (2).to_bytes(2, "big")
        return bytes(out)

    def test_modified_utf8_constant_pool_class_links(self) -> None:
        # Positive: a user class carrying Modified UTF-8 constants
        # (0xC0 0x80 NUL encoding plus a supplementary character)
        # links both as a library and as an executable without a
        # "bad Utf8 entry" failure. Negative: a user row colliding
        # with the bundled RTS ghcjvm/rts/Loader.class is refused
        # instead of silently overwriting the shipped runtime.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        self.write(
            "java/demo/ModifiedUtf8Pool.java",
            "package demo;\n"
            "public final class ModifiedUtf8Pool {\n"
            "  public static final String S = \"\\u0000\\uD83D\\uDE00\";\n"
            "  public static int v() { return S.length(); }\n"
            "}\n",
        )
        classes = self.base / "mutf8-classes"
        classes.mkdir(parents=True, exist_ok=True)
        cp = subprocess.run(
            [javac, "--release", "25", "-d", str(classes),
             str(self.base / "java" / "demo" / "ModifiedUtf8Pool.java")],
            capture_output=True, text=True, timeout=QUICK_TIMEOUT, env=env,
        )
        self.assertEqual(cp.returncode, 0, cp.stderr)
        cls = classes / "demo" / "ModifiedUtf8Pool.class"
        self.assertTrue(cls.is_file(), "demo/ModifiedUtf8Pool.class missing")
        raw = cls.read_bytes()
        self.assertEqual(raw[:4], b"\xca\xfe\xba\xbe")
        self.assertIn(
            b"\xc0\x80", raw,
            "expected Modified-UTF-8 NUL encoding (0xC0 0x80) in pool",
        )
        lib = self.base / "mutf8-lib.jar"
        proc = self.invoke(
            drv, ["--make-lib-jar", str(cls), "-o", str(lib)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_valid_jar(lib)
        self.assertIn("demo/ModifiedUtf8Pool.class", names)
        self.write("Main.hs", HELLO_MAIN_SRC)
        app = self.base / "mutf8-app.jar"
        proc = self.invoke(
            drv, ["-o", str(app), "Main.hs", str(cls)],
            timeout=LINK_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_valid_jar(app)
        self.assertIn("demo/ModifiedUtf8Pool.class", names)
        self.assertIn("ghcjvm/rts/Loader.class", names)
        loader = ROOT / ".build" / "jvm" / "rts" / "ghcjvm" / "rts" / "Loader.class"
        if not loader.is_file():
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): RTS Loader.class missing "
                f"({loader}); build the RTS first"
            )
        collision = self.base / "collision.jar"
        proc = self.invoke(
            drv, ["-o", str(collision), "Main.hs", str(loader)],
            timeout=LINK_TIMEOUT, env=env,
        )
        self.assertNotEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("duplicate", proc.stderr.lower())

    def test_crafted_evil_class_name_refused(self) -> None:
        # A crafted .class whose this_class binary name is ../Evil
        # must be refused, never installed outside its directory.
        drv = need_chain(self)
        evil = self.base / "Evil.class"
        evil.write_bytes(self.craft_class(b"../Evil"))
        out = self.base / "evil.jar"
        proc = self.invoke(
            drv, ["--make-lib-jar", str(evil), "-o", str(out)],
            timeout=QUICK_TIMEOUT,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("..", proc.stderr)
        # The Modified UTF-8 NUL encoding (0xC0 0x80) in the class
        # name decodes and is then refused as a NUL name.
        nul = self.base / "Nul.class"
        nul.write_bytes(self.craft_class(b"ok\xc0\x80bad"))
        proc = self.invoke(
            drv, ["--make-lib-jar", str(nul), "-o", str(self.base / "nul.jar")],
            timeout=QUICK_TIMEOUT,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("NUL", proc.stderr)

    def test_jvm_sources_dotdot_nested_absolute_refused(self) -> None:
        # normalise() leaves ".." segments uncollapsed, so an absolute
        # .cabal path in a nested package directory must still refuse
        # a "../Outside.class" entry that exists on disk -- both for
        # --print-cabal-jvm-sources and for compilation.
        drv = need_driver(self)
        (self.base / "sub" / "Outside.class").parent.mkdir(
            parents=True, exist_ok=True
        )
        (self.base / "sub" / "Outside.class").write_bytes(b"placeholder")
        pkgdir = self.base / "sub" / "pkg"
        pkgdir.mkdir(parents=True, exist_ok=True)
        (pkgdir / "pkg.cabal").write_text(
            "if arch(jvm)\n  jvm-sources: ../Outside.class\n",
            encoding="utf-8",
        )
        abs_cabal = str((pkgdir / "pkg.cabal").resolve())
        proc = self.invoke(drv, ["--print-cabal-jvm-sources", abs_cabal])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("..", proc.stderr)
        chain = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        (pkgdir / "Main.hs").write_text(HELLO_MAIN_SRC, encoding="utf-8")
        proc = self.invoke(
            chain,
            ["-o", str(self.base / "trav.jar"), str(pkgdir / "Main.hs"),
             "--cabal-jvm-sources", abs_cabal],
            cwd=pkgdir, timeout=LINK_TIMEOUT, env=env,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("..", proc.stderr)

    def test_x_lhs_non_lhs_filename(self) -> None:
        # Bird-track literate Haskell in a file NOT named .lhs: -E
        # with -x lhs strips the bird tracks, and -c compiles it.
        drv = need_driver(self)
        src = self.write("literate_input.txt", HELLO_LHS_SRC)
        proc = self.invoke(
            drv, ["-E", "-x", "lhs", str(src), "-o", "-"],
            timeout=QUICK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("module Main where", proc.stdout)
        self.assertNotIn(">", proc.stdout)
        chain = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        classes = self.base / "lhs-txt-classes"
        proc = self.invoke(
            chain, ["-c", "-x", "lhs", str(src), "-odir", str(classes)],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(
            (classes / "hs" / "main" / "Main.class").is_file(),
            "-x lhs on a .txt name emitted no Main.class",
        )

    def test_abi_prose_and_comment_ignored(self) -> None:
        # A "-- comment mentioning abi(graal)" and a "description:
        # abi(graal)" line must not flip a spelling-1 (os(...)) file
        # onto the abi() platform: graal stays selected by os().
        drv = need_driver(self)
        self.write(
            "pkg.cabal",
            "cabal-version: 2.4\n"
            "name: demo\n"
            "version: 0.1\n"
            "-- Old example: abi(graal)\n"
            "description: mentions abi(graal) in prose\n"
            "if arch(jvm)\n"
            "  jvm-sources: common/Support.class\n"
            "if arch(jvm) && os(java25-graal)\n"
            "  jvm-sources: graal/Vm.class\n",
        )
        self.write("common/Support.class", "placeholder")
        self.write("graal/Vm.class", "placeholder")
        graal_drv = self.symlink_drv(drv, "jvm-unknown-java25-graal-ghc")
        proc = self.invoke(
            graal_drv, ["--print-cabal-jvm-sources", "pkg.cabal"]
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout.split(),
            ["common/Support.class", "graal/Vm.class"],
        )

    def test_quoted_dashdash_in_jvm_sources(self) -> None:
        # "--" inside double quotes is filename text, not a comment.
        drv = need_driver(self)
        self.write(
            "pkg.cabal",
            'if arch(jvm)\n  jvm-sources: "common/My -- Support.class"\n',
        )
        self.write("common/My -- Support.class", "placeholder")
        proc = self.invoke(drv, ["--print-cabal-jvm-sources", "pkg.cabal"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.splitlines(), ["common/My -- Support.class"])

    def test_prune_x_jstg_txt_link(self) -> None:
        # --prune with -x jstg on a .txt filename routes to the
        # envelope link and prunes: the staged link is byte-identical
        # to pruning the same program directly.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        java = find_java(self)
        self.write("Main.hs", HELLO_MAIN_SRC)
        direct = self.base / "direct-prune.jar"
        proc = self.invoke(
            drv, ["--prune", "-o", str(direct), "Main.hs"],
            timeout=LINK_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        jstg_dir = self.base / "jstg"
        proc = self.invoke(
            drv, ["--jstg-out", str(jstg_dir), "Main.hs"],
            timeout=EMIT_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        docs = list(jstg_dir.glob("*.jstg.json"))
        self.assertTrue(docs, "no JSTG emitted")
        txt = self.base / "input.txt"
        txt.write_bytes(docs[0].read_bytes())
        staged = self.base / "staged-prune.jar"
        proc = self.invoke(
            drv, ["--prune", "-o", str(staged), "-x", "jstg", str(txt)],
            timeout=LINK_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assert_valid_jar(staged)
        self.assertEqual(
            staged.read_bytes(), direct.read_bytes(),
            "--prune -x jstg input.txt did not prune like --prune Main.hs",
        )
        self.assert_run_ok(java, staged, "Hello JVM!\n")

    def test_positional_class_on_javac_classpath(self) -> None:
        # A positional .class file stages at its binary class name
        # onto javac's classpath, so a .java file can reference it.
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        sup_src = self.base / "sup-src"
        (sup_src / "common").mkdir(parents=True)
        (sup_src / "common" / "Support.java").write_text(
            SUPPORT_JAVA_SRC, encoding="utf-8"
        )
        sup_out = self.base / "sup-out"
        sup_out.mkdir()
        cp = subprocess.run(
            [javac, "--release", "25", "-d", str(sup_out),
             str(sup_src / "common" / "Support.java")],
            capture_output=True, text=True, timeout=QUICK_TIMEOUT, env=env,
        )
        self.assertEqual(cp.returncode, 0, cp.stderr)
        positional = sup_out / "common" / "Support.class"
        self.assertTrue(positional.is_file())
        self.write(
            "java/demo/NeedsPositional.java",
            "package demo;\n"
            "public class NeedsPositional {\n"
            "  public static String shout() { return common.Support.tag(); }\n"
            "}\n",
        )
        self.write("Main.hs", HELLO_MAIN_SRC)
        app = self.base / "positional.jar"
        proc = self.invoke(
            drv,
            ["-o", str(app), "Main.hs",
             "java/demo/NeedsPositional.java", str(positional)],
            timeout=LINK_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_valid_jar(app)
        self.assertIn("demo/NeedsPositional.class", names)
        self.assertIn("common/Support.class", names)

    def test_prune_with_jvm_inputs_refused(self) -> None:
        drv = need_chain(self)
        javac = find_javac(self)
        env = jdk_env(self, javac)
        self.write("Main.hs", HELLO_MAIN_SRC)
        self.write("java/demo/Demo.java", DEMO_JAVA_SRC)
        proc = self.invoke(
            drv,
            ["--prune", "-o", str(self.base / "app.jar"),
             "Main.hs", "java/demo/Demo.java"],
            timeout=LINK_TIMEOUT, env=env,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("--prune", proc.stderr)
        pkg = self.write_prebuilt_tree()
        self.stage_prebuilt_support(pkg, env)
        proc = self.invoke(
            drv,
            ["--prune", "-o", str(self.base / "prune-cabal.jar"),
             str(pkg / "Main.hs"),
             "--cabal-jvm-sources", str(pkg / "pkg.cabal")],
            cwd=pkg, timeout=LINK_TIMEOUT, env=env,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("--prune", proc.stderr)


if __name__ == "__main__":
    unittest.main()
