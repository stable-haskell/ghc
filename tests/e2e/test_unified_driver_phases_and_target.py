# SPDX-License-Identifier: Apache-2.0
"""Unified driver phases and target identity (UNIFIED-DESIGN.md sections 1-3).

Acceptance for the ``feat/unified-driver-phases-and-target`` slice: the
``jvm-unknown-java25-ghc`` driver reports the section 1 target identity,
refuses ``-prof``/``-C``/``-S`` as section 1/3 require, stops after
preprocessing (``-E``) with the ``jvm_HOST_ARCH``/``java25_HOST_OS``
predicates, stops after ``.class`` emission (``-c``) before ``JarLink``,
links ``.class`` inputs starting at ``JarLink``, keeps the section 3
``--jstg-out``/``-ddump-jstg`` behavior, and links library JARs with no
entry point.

Legs that need only the driver binary run anywhere it exists; legs that
compile or link need the full runtime chain (frontend, module-envelope,
boot archive, RTS classes, bcprov, recorded tools) and SKIP LOUDLY when
it is absent -- a skip is NOT acceptance.
"""
from __future__ import annotations

import ast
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

HELLO_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "Hello JVM!"\n'
)

CPP_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "{-# LANGUAGE CPP #-}\n"
    "module Main where\n"
    "main :: IO ()\n"
    "main =\n"
    "#if defined(jvm_HOST_ARCH) && defined(java25_HOST_OS) && !defined(jvm_HOST_OS)\n"
    '  putStrLn "jvm-target"\n'
    "#else\n"
    '  putStrLn "other-target"\n'
    "#endif\n"
)

LIB_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "{-# LANGUAGE MagicHash #-}\n"
    "module Helper where\n"
    "import GHC.Exts\n"
    "helper :: Int# -> Int#\n"
    "helper n = n +# 1#\n"
)

LHS_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "> {-# LANGUAGE CPP #-}\n"
    "> module Main where\n"
    "> main :: IO ()\n"
    "> main =\n"
    "> #if defined(jvm_HOST_ARCH) && defined(java25_HOST_OS) && !defined(jvm_HOST_OS)\n"
    '>   putStrLn "lhs-jvm"\n'
    "> #else\n"
    '>   putStrLn "lhs-other"\n'
    "> #endif\n"
)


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


class UnifiedDriverPhasesAndTarget(unittest.TestCase):
    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory(prefix="ud-phases-")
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
    ) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [drv, *args],
            cwd=str(cwd or self.base),
            env=self.env,
            input=stdin,
            capture_output=True,
            text=True,
            timeout=timeout,
        )

    def write(self, name: str, content: str) -> Path:
        path = self.base / name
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

    # -- section 1: target identity -----------------------------------

    def test_info_reports_target_identity_and_vanilla_abi(self) -> None:
        drv = need_chain(self)
        proc = self.invoke(drv, ["--info"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        fields = dict(ast.literal_eval(proc.stdout))
        # UNIFIED-DESIGN.md section 1 target identity.
        self.assertEqual(fields.get("Target platform"), "jvm-unknown-java25")
        self.assertEqual(fields.get("Target arch"), "ArchJVM")
        self.assertEqual(fields.get("Target OS"), "OSJava25")
        self.assertEqual(fields.get("Target word size"), "8")
        self.assertIn("vanilla", (fields.get("ABI"), fields.get("abi")))
        # Pre-existing keys stay intact.
        self.assertEqual(fields.get("target platform string"), "jvm-unknown-java25")
        self.assertEqual(fields.get("Project version"), "9.14")
        self.assertEqual(fields.get("target word size in bits"), "64")
        self.assertEqual(fields.get("Have native code generator"), "NO")
        self.assertEqual(fields.get("cross compiling"), "YES")

    def test_prof_refused_names_prof_bindist(self) -> None:
        drv = need_driver(self)
        src = self.write("Main.hs", HELLO_SRC)
        proc = self.invoke(drv, ["-prof", str(src)])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("jvm-unknown-java25-prof-ghc", proc.stderr)

    def test_C_and_S_refused_as_missing_phases(self) -> None:
        drv = need_driver(self)
        src = self.write("Main.hs", HELLO_SRC)
        for flag in ("-C", "-S"):
            with self.subTest(flag=flag):
                proc = self.invoke(drv, [flag, str(src)])
                self.assertNotEqual(proc.returncode, 0)
                self.assertIn(
                    "target jvm-unknown-java25 has no C (-C) or assembly (-S) phase",
                    proc.stderr,
                )

    # -- section 3: -E preprocessing stop ------------------------------

    def test_E_stops_after_preprocessing_with_target_cpp(self) -> None:
        drv = need_chain(self)
        src = self.write("Cpp.hs", CPP_SRC)
        out = self.base / "Cpp.hspp"
        proc = self.invoke(drv, ["-E", "-cpp", "-o", str(out), str(src)])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(out.is_file())
        text = out.read_text(encoding="utf-8")
        self.assertIn("jvm-target", text)
        self.assertNotIn("other-target", text)
        # A preprocessing stop produces no JSTG and no JAR.
        leftovers = sorted(
            p.name
            for p in self.base.iterdir()
            if p.suffix in (".jar", ".json") or p.name.endswith(".jstg.json")
        )
        self.assertEqual(leftovers, [], f"-E leaked phase products: {leftovers}")

    def test_frontend_sees_target_cpp_predicates(self) -> None:
        # The JSTG document carries the string literal the frontend's
        # own CPP selected, proving -Djvm_HOST_ARCH=1 and
        # -Djava25_HOST_OS=1 reach ghc-jvm-frontend (and that
        # -Djvm_HOST_OS is absent there too).
        drv = need_chain(self)
        src = self.write("Cpp.hs", CPP_SRC)
        jstg_dir = self.base / "cppjstg"
        proc = self.invoke(
            drv, ["--jstg-out", str(jstg_dir), str(src)], timeout=EMIT_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        doc = jstg_dir / "Main.jstg.json"
        self.assertTrue(doc.is_file())
        text = doc.read_text(encoding="utf-8")
        # String literals travel hex-encoded in the JSTG "bytes" field.
        self.assertIn("6a766d2d746172676574", text)  # "jvm-target"
        self.assertNotIn("6f746865722d746172676574", text)  # "other-target"

    def test_lhs_preprocessing_stop_and_full_compile(self) -> None:
        drv = need_chain(self)
        src = self.write("Lit.lhs", LHS_SRC)
        out = self.base / "Lit.hspp"
        proc = self.invoke(drv, ["-E", "-cpp", "-o", str(out), str(src)])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        text = out.read_text(encoding="utf-8")
        self.assertIn("lhs-jvm", text)
        self.assertNotIn("lhs-other", text)
        jar = self.base / "lit.jar"
        proc = self.invoke(drv, ["-o", str(jar), str(src)], timeout=LINK_TIMEOUT)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_valid_jar(jar)
        self.assertIn("META-INF/ghcjvm/entry.json", names)

    def test_E_defaults_to_hspp_beside_input(self) -> None:
        drv = need_chain(self)
        src = self.write("Cpp2.hs", CPP_SRC)
        proc = self.invoke(drv, ["-E", "-cpp", str(src)])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        hspp = self.base / "Cpp2.hspp"
        self.assertTrue(hspp.is_file())
        text = hspp.read_text(encoding="utf-8")
        self.assertIn("jvm-target", text)
        self.assertNotIn("other-target", text)

    # -- section 2/3: -c stop, then .class inputs to JarLink ------------

    def test_c_then_class_link_round_trip(self) -> None:
        drv = need_chain(self)
        src = self.write("Hello.hs", HELLO_SRC)
        jstg_dir = self.base / "jstg"
        proc = self.invoke(
            drv, ["--jstg-out", str(jstg_dir), str(src)], timeout=EMIT_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        doc = jstg_dir / "Main.jstg.json"
        self.assertTrue(doc.is_file())

        classes = self.base / "classes"
        proc = self.invoke(
            drv, ["-c", str(doc), "-odir", str(classes)], timeout=EMIT_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        class_files = sorted(classes.rglob("*.class"))
        self.assertTrue(class_files, "no .class files emitted by -c")
        self.assertTrue(
            list(classes.rglob("*.link.json")), "no .link.json emitted by -c"
        )
        self.assertEqual(
            list(self.base.rglob("*.jar")), [], "-c linked a JAR despite the stop"
        )

        # Explicit .class/.link.json/entry.json inputs link an executable JAR.
        rows = sorted(classes.rglob("*.class")) + sorted(
            classes.rglob("*.link.json")
        )
        entry = classes / "META-INF" / "ghcjvm" / "entry.json"
        if entry.is_file():
            rows.append(entry)
        hello_jar = self.base / "hello.jar"
        proc = self.invoke(
            drv, [*[str(p) for p in rows], "-o", str(hello_jar)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_valid_jar(hello_jar)
        self.assertIn("META-INF/ghcjvm/entry.json", names)
        manifest = zipfile.ZipFile(hello_jar).read("META-INF/MANIFEST.MF").decode()
        self.assertIn("Main-Class", manifest)

        # A directory of -c products links the identical JAR.
        hello2_jar = self.base / "hello2.jar"
        proc = self.invoke(
            drv, [str(classes), "-o", str(hello2_jar)], timeout=LINK_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assert_valid_jar(hello2_jar)
        self.assertEqual(
            hello_jar.read_bytes(),
            hello2_jar.read_bytes(),
            "directory and explicit .class inputs link different JARs",
        )

    # -- section 3: --jstg-out stop/continue and -ddump-jstg -----------

    def test_jstg_out_stop_continue_and_ddump(self) -> None:
        drv = need_chain(self)
        src = self.write("Hello.hs", HELLO_SRC)

        # Stop without -o: documents only, no JAR.
        stop_dir = self.base / "stop"
        proc = self.invoke(
            drv, ["--jstg-out", str(stop_dir), str(src)], timeout=EMIT_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((stop_dir / "Main.jstg.json").is_file())
        self.assertEqual(
            list(self.base.rglob("*.jar")), [], "--jstg-out without -o linked a JAR"
        )

        # Continue with -o: documents plus the JAR.
        cont_dir = self.base / "cont"
        cont_jar = self.base / "cont.jar"
        proc = self.invoke(
            drv,
            ["--jstg-out", str(cont_dir), "-o", str(cont_jar), str(src)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((cont_dir / "Main.jstg.json").is_file())
        names = self.assert_valid_jar(cont_jar)
        self.assertIn("META-INF/ghcjvm/entry.json", names)

        # -ddump-jstg: dump beside the output and continue through the JAR.
        dump_jar = self.base / "dump" / "dump.jar"
        proc = self.invoke(
            drv, ["-ddump-jstg", "-o", str(dump_jar), str(src)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((dump_jar.parent / "Main.jstg.json").is_file())
        self.assert_valid_jar(dump_jar)

    # -- section 2: library JARs ----------------------------------------

    def test_make_lib_jar_links_library_without_entry_point(self) -> None:
        drv = need_chain(self)
        self.write("Helper.hs", LIB_SRC)
        src = self.write("Main.hs", HELLO_SRC)
        lib_jar = self.base / "helper.jar"
        proc = self.invoke(
            drv, ["--make-lib-jar", "-o", str(lib_jar), "Helper.hs", str(src)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_valid_jar(lib_jar)
        self.assertNotIn("META-INF/ghcjvm/entry.json", names)
        manifest = zipfile.ZipFile(lib_jar).read("META-INF/MANIFEST.MF").decode()
        self.assertNotIn("Main-Class", manifest)
        classes = [n for n in names if n.endswith(".class")]
        self.assertTrue(
            any("Helper" in n for n in classes),
            f"library JAR has no Helper class: {classes}",
        )
        self.assertTrue(
            any("Main" in n for n in classes),
            f"library JAR has no Main class: {classes}",
        )

    def test_make_lib_jar_without_main_reports_producer_seam(self) -> None:
        # Entry-less module sets have no envelope producer yet: the
        # module-envelope collection refuses them ("join without entry
        # on a later seam") and the driver surfaces that diagnostic
        # instead of linking.
        drv = need_chain(self)
        src = self.write("Helper.hs", LIB_SRC)
        proc = self.invoke(
            drv, ["--make-lib-jar", "-o", str(self.base / "nolib.jar"), str(src)],
            timeout=LINK_TIMEOUT,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("recorded program entry", proc.stderr)
        self.assertFalse((self.base / "nolib.jar").exists())

    def test_prune_refusals_for_library_and_class_inputs(self) -> None:
        drv = need_chain(self)
        src = self.write("Helper.hs", LIB_SRC)
        proc = self.invoke(
            drv, ["--make-lib-jar", "--prune", "-o", str(self.base / "x.jar"), str(src)]
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("library JARs link unpruned", proc.stderr)
        proc = self.invoke(
            drv, ["--prune", "-o", str(self.base / "y.jar"), "Missing.class"]
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("pruning plans from envelopes only", proc.stderr)

    def test_default_mode_still_refuses_modules_without_main(self) -> None:
        drv = need_chain(self)
        src = self.write("Helper.hs", LIB_SRC)
        proc = self.invoke(
            drv, ["-o", str(self.base / "nolib.jar"), str(src)],
            timeout=LINK_TIMEOUT,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("entry module Main is missing", proc.stderr)
        self.assertFalse((self.base / "nolib.jar").exists())

    def test_class_inputs_without_main_link_library_jar(self) -> None:
        # The Helper rows come from a -c run over Helper+Main (entry-less
        # sets have no envelope producer yet); linking the Helper rows
        # alone with --make-lib-jar needs no entry point.
        drv = need_chain(self)
        self.write("Helper.hs", LIB_SRC)
        self.write("Main.hs", HELLO_SRC)
        classes = self.base / "libclasses"
        proc = self.invoke(
            drv, ["-c", "Helper.hs", "Main.hs", "-odir", str(classes)],
            timeout=EMIT_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        helper_class = sorted(classes.rglob("*Helper.class"))
        helper_link = sorted(classes.rglob("*Helper.link.json"))
        self.assertTrue(helper_class, "no Helper .class emitted by -c")
        self.assertTrue(helper_link, "no Helper .link.json emitted by -c")

        lib_jar = self.base / "libclasses.jar"
        proc = self.invoke(
            drv,
            [*[str(p) for p in helper_class + helper_link],
             "--make-lib-jar", "-o", str(lib_jar)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_valid_jar(lib_jar)
        self.assertNotIn("META-INF/ghcjvm/entry.json", names)
        self.assertTrue(
            any("Helper" in n for n in names), f"no Helper rows linked: {names}"
        )

        # The same rows without --make-lib-jar refuse: no entry record.
        exe_jar = self.base / "noentry.jar"
        proc = self.invoke(
            drv,
            [*[str(p) for p in helper_class + helper_link], "-o", str(exe_jar)],
            timeout=LINK_TIMEOUT,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("no entry point", proc.stderr)
        self.assertFalse(exe_jar.exists())


if __name__ == "__main__":
    unittest.main()
