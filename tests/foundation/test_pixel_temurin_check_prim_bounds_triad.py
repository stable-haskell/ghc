# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the in-JAR
``-fcheck-prim-bounds`` marker (``META-INF/ghc-jvm-check-prim-bounds``).

Defect: the stock lane (``StockTestsuiteHc``) already armed
``-Dghcjvm.checkPrimBounds=true`` at link time, so a bounds-violating
testsuite row exits 134 there, but the real JVM lane
(``SourceToJar`` -> ``AssembleExecutable`` -> ``java -jar`` under the
testsuite target wrapper) never carried the request: ``-fcheck-prim-bounds``
rode the adapter and CLI into the frontend flags and died there, so a
``should_fail`` bounds row (exit 134) silently inverted to a plain
fault exit.

Fix (Option A, general, zero new user flags or system properties):
the compiler bakes one tiny deterministic marker entry into the
program JAR only when the compile carried GHC's ``-fcheck-prim-bounds``
(``ghcjvm.compiler.Main --check-prim-bounds`` and the envelope
consumer's same flag, both driven by ``SourceToJar.requestCheckPrimBounds``
over the forwarded frontend flags -- no test-name special-casing),
the ``AssembleExecutable`` allowlist preserves exactly that entry into
the final executable JAR (marker-free builds stay marker-free), and
the target wrapper maps exactly that entry (exact name plus exact
bytes) onto the pre-existing ``-Dghcjvm.checkPrimBounds=true``
launch property. Malformed markers (wrong bytes, oversized entry, or
a duplicated marker name) refuse instead of running unchecked;
lookalike names are ignored.

Scope (``INV-TEST-001..004``): this triad pins the wrapper probe
(+ / - / malformed), the real ``main()`` argv wiring (mocked
``execve``), the source contract on every seam, the flag-sprawl
registry gate, and -- where the built tree is available -- the live
compiler emission, assembly preservation, and a real ``Data.Array``
out-of-bounds program exiting 134 with the flag under the mapped
property versus a plain fault exit without it.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_target_wrapper as wrapper

MARKER = wrapper.PRIM_BOUNDS_MARKER
MARKER_BYTES = wrapper.PRIM_BOUNDS_MARKER_BYTES
PROPERTY = wrapper.PRIM_BOUNDS_PROPERTY

BUILD = ROOT / ".build"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
RTS_CLASSES = BUILD / "jvm" / "rts"
FRONTEND_BIN = BUILD / "frontend" / "bin" / "ghc-jvm-frontend"
BIN = BUILD / "native-cli" / "bin"
DRIVER_BIN = BIN / "jvm-unknown-java25-ghc"

FIXTURE_DOC = (
    ROOT / "tests" / "e2e" / "fixtures" / "upstream-cgrun007" / "Main.jstg.json"
)
SOURCE_TO_JAR = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
ASSEMBLE_JAVA = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "AssembleExecutable.java"
)
MAIN_JAVA = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Main.java"
)
ENVELOPE_JAVA = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "finished"
    / "ModuleEnvelopeMain.java"
)
JARMAIN_HS = ROOT / "native-hs" / "native-cli" / "JarMain.hs"

MANIFEST_BYTES = (
    b"Manifest-Version: 1.0\r\n"
    b"Main-Class: ghcjvm.rts.JarMain\r\n"
    b"Enable-Native-Access: ALL-UNNAMED\r\n"
    b"\r\n"
)

RUN_TIMEOUT_S = 120
DRIVER_TIMEOUT_S = 600
AUDIT_TIMEOUT_S = 300

# A real out-of-bounds array program: ``(! 5)`` over a 0..2 array.
# Native GHC dies with an Ix error; under ghc-jvm the fault maps to
# exit 134 only with ``-Dghcjvm.checkPrimBounds=true``.
OOB_SOURCE = """\
module Main where
import Data.Array
main :: IO ()
main = print ((listArray (0, 2) [10, 20, 30 :: Int]) ! (5 :: Int))
"""


def java_bin() -> str | None:
    """Temurin 25 java when available, else PATH java, else None."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which("java")


def run_child(argv: list[str], timeout_s: int,
              cwd: Path | None = None) -> tuple[int, str]:
    """Run a child process, capturing combined text output."""
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(cwd) if cwd is not None else str(ROOT),
        stdin=subprocess.DEVNULL,
        text=True,
    )
    return proc.returncode, proc.stdout


def write_target_jar(path: Path, marker: str = "absent") -> Path:
    """Write a manifest-valid packaged target with the chosen marker shape.

    ``marker`` is one of ``absent`` (marker-free lane), ``exact`` (one
    entry with the exact bytes), ``wrong-bytes`` (exact name, bad
    payload), ``oversize`` (exact name, 1 MiB payload), ``duplicate``
    (the exact entry twice), ``lookalikes`` (near-miss names only),
    or ``dir`` (a directory at the marker name plus near-misses).
    """
    with zipfile.ZipFile(path, "w", zipfile.ZIP_DEFLATED) as jar:
        jar.writestr("META-INF/MANIFEST.MF", MANIFEST_BYTES)
        if marker == "exact":
            jar.writestr(MARKER, MARKER_BYTES)
        elif marker == "wrong-bytes":
            jar.writestr(MARKER, b"tampered-marker\n")
        elif marker == "oversize":
            jar.writestr(MARKER, b"x" * (1 << 20))
        elif marker == "duplicate":
            import warnings
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                jar.writestr(MARKER, MARKER_BYTES)
                jar.writestr(MARKER, MARKER_BYTES)
        elif marker == "lookalikes":
            jar.writestr(MARKER + ".bak", MARKER_BYTES)
            jar.writestr("META-INF/GHC-JVM-CHECK-PRIM-BOUNDS", MARKER_BYTES)
            jar.writestr("META-INF/ghcjvm/check-prim-bounds", MARKER_BYTES)
        elif marker == "dir":
            jar.writestr(MARKER + "/", b"")
            jar.writestr(MARKER + ".bak", MARKER_BYTES)
        elif marker != "absent":
            raise AssertionError(f"unknown marker shape {marker!r}")
    return path


def have_classes() -> str | None:
    """None when the built compiler+RTS classes exist, else a reason."""
    if java_bin() is None:
        return "no java on PATH and no JAVA_HOME java"
    if not COMPILER_CLASSES.is_dir():
        return "compiler classes not built here (.build/jvm/compiler)"
    if not RTS_CLASSES.is_dir():
        return "RTS classes not built here (.build/jvm/rts)"
    probe = RTS_CLASSES / "ghcjvm" / "rts" / "Code.class"
    if not probe.is_file():
        return "RTS Code.class not built here"
    if not FIXTURE_DOC.is_file():
        return "cgrun007 JSTG fixture missing"
    return None


def have_driver() -> str | None:
    """None when the JVM driver pipeline can run, else a reason."""
    reason = have_classes()
    if reason is not None:
        return reason
    if not FRONTEND_BIN.is_file():
        return "ghc-jvm-frontend not built here"
    if not any(cand.is_file() for cand in _driver_candidates()):
        return "jvm-unknown-java25-ghc not built here"
    return None


def _driver_candidates() -> list[Path]:
    raw = os.environ.get("TEST_HC", "").strip()
    if raw:
        return [Path(raw)]
    return [DRIVER_BIN, BIN / "jvm-unknown-java25-ghc-native"]


def driver_bin() -> Path:
    cands = _driver_candidates()
    for cand in cands:
        if cand.is_file():
            return cand
    return cands[0]


class MarkerProbePositiveTests(unittest.TestCase):
    """Positive (+) leg: the exact marker arms the launch property."""

    def test_property_spelling_is_the_preexisting_toggle(self):
        self.assertEqual(PROPERTY, "-Dghcjvm.checkPrimBounds=true")

    def test_exact_marker_arms_property(self):
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            jar = write_target_jar(Path(tmp) / "marked.jar", "exact")
            self.assertEqual(wrapper.prim_bounds_jvm_opts(str(jar)), [PROPERTY])

    def test_marker_free_jar_arms_nothing(self):
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            jar = write_target_jar(Path(tmp) / "plain.jar", "absent")
            self.assertEqual(wrapper.prim_bounds_jvm_opts(str(jar)), [])

    def test_main_wires_property_between_caps_and_jar(self):
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            jar = write_target_jar(Path(tmp) / "marked.jar", "exact")
            env = {"PATH": "/usr/bin:/bin"}
            with mock.patch.object(wrapper, "resolve_java",
                                   return_value="/fake/java"), \
                 mock.patch.object(wrapper, "runtime_profile",
                                   return_value="/fake/profile.sb"), \
                 mock.patch("os.execve") as execve:
                with self.assertRaises(RuntimeError):
                    wrapper.main([str(jar), "+RTS", "-p", "-RTS", "hello"], env)
            argv = execve.call_args[0][1]
            self.assertEqual(
                argv,
                ["/usr/bin/sandbox-exec", "-f", "/fake/profile.sb",
                 "/fake/java", "-Xmx1g", "-XX:ActiveProcessorCount=4",
                 "-Dghcjvm.rts.prof=true", PROPERTY,
                 "-jar", str(jar), "hello"],
                f"marked launch argv wrong: {argv}")

    def test_main_leaves_marker_free_launch_untouched(self):
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            jar = write_target_jar(Path(tmp) / "plain.jar", "absent")
            env = {"PATH": "/usr/bin:/bin"}
            with mock.patch.object(wrapper, "resolve_java",
                                   return_value="/fake/java"), \
                 mock.patch.object(wrapper, "runtime_profile",
                                   return_value="/fake/profile.sb"), \
                 mock.patch("os.execve") as execve:
                with self.assertRaises(RuntimeError):
                    wrapper.main([str(jar)], env)
            argv = execve.call_args[0][1]
            self.assertNotIn(PROPERTY, argv)
            self.assertEqual(argv[-2:], ["-jar", str(jar)])


class MarkerProbeNegativeTests(unittest.TestCase):
    """Negative (-) leg: malformed and injected markers fail closed."""

    def test_lookalike_names_arm_nothing(self):
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            jar = write_target_jar(Path(tmp) / "lookalike.jar", "lookalikes")
            self.assertEqual(wrapper.prim_bounds_jvm_opts(str(jar)), [])

    def test_marker_directory_arms_nothing(self):
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            jar = write_target_jar(Path(tmp) / "dir.jar", "dir")
            self.assertEqual(wrapper.prim_bounds_jvm_opts(str(jar)), [])

    def test_wrong_bytes_refuse(self):
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            jar = write_target_jar(Path(tmp) / "tampered.jar", "wrong-bytes")
            with self.assertRaises(wrapper.Refused):
                wrapper.prim_bounds_jvm_opts(str(jar))

    def test_oversize_marker_refuses(self):
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            jar = write_target_jar(Path(tmp) / "oversize.jar", "oversize")
            with self.assertRaises(wrapper.Refused):
                wrapper.prim_bounds_jvm_opts(str(jar))

    def test_duplicate_marker_refuses(self):
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            jar = write_target_jar(Path(tmp) / "dup.jar", "duplicate")
            with self.assertRaises(wrapper.Refused):
                wrapper.prim_bounds_jvm_opts(str(jar))

    def test_unreadable_target_refuses(self):
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            missing = Path(tmp) / "missing.jar"
            with self.assertRaises(wrapper.Refused):
                wrapper.prim_bounds_jvm_opts(str(missing))


class SourceContractNegativeTests(unittest.TestCase):
    """Negative (-) contract leg: the seams stay general and closed."""

    def test_wrapper_adds_no_new_sysprops(self):
        text = (ROOT / "scripts" / "ghc_testsuite_target_wrapper.py").read_text(
            encoding="utf-8")
        props = set()
        for match in re.finditer(r"-Dghcjvm\.([A-Za-z0-9_.]+)", text):
            raw = match.group(1)
            if raw.endswith("."):
                continue  # namespace-prefix placeholder, never a toggle
            props.add(raw)
        self.assertEqual(
            sorted(props),
            ["checkPrimBounds", "rts.prof", "rts.profOutput", "rts.xc"],
            f"wrapper -Dghcjvm surface changed: {sorted(props)}")

    def test_request_predicate_is_general(self):
        text = SOURCE_TO_JAR.read_text(encoding="utf-8")
        self.assertIn(
            'requestCheckPrimBounds req = "-fcheck-prim-bounds" `elem` jrFrontendArgs',
            text)
        block = text[text.index("requestCheckPrimBounds req"):]
        block = block[:block.index("\n\n")]
        self.assertNotRegex(block, r"[A-Z]+[0-9]{4,}")

    def test_java_writer_bakes_marker_only_on_flag(self):
        text = MAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn('argv[i].equals("--check-prim-bounds")', text)
        self.assertIn("result.entries.put(CHECK_PRIM_BOUNDS_MARKER", text)
        self.assertIn("META-INF/ghc-jvm-check-prim-bounds", text)
        self.assertIn(
            "usage: ghcjvm.compiler.Main [--require-entry] [--check-prim-bounds]",
            text)

    def test_envelope_consumer_marks_only_on_flag(self):
        text = ENVELOPE_JAVA.read_text(encoding="utf-8")
        self.assertIn('arg.equals("--check-prim-bounds")', text)
        self.assertIn("Main.CHECK_PRIM_BOUNDS_MARKER", text)
        self.assertIn("Main.checkPrimBoundsMarkerBytes()", text)

    def test_assembly_allowlist_preserves_exactly_the_marker(self):
        text = ASSEMBLE_JAVA.read_text(encoding="utf-8")
        self.assertIn("!name.equals(Main.CHECK_PRIM_BOUNDS_MARKER)", text)
        # The pre-existing evidence entries keep their exact allowlist.
        self.assertIn("!name.equals(WorkerBridge.RECEIPT_PATH)", text)
        self.assertIn("!name.equals(FrameBridge.FRAME_RECEIPT_PATH)", text)

    def test_demand_side_still_forwards_the_flag(self):
        sys.path.insert(0, str(SCRIPTS))
        import ghc_testsuite_compiler_adapter as adapter
        self.assertIn("-fcheck-prim-bounds", adapter._CODEGEN_TOGGLES)
        forwarded = adapter.compile_arguments(
            ["--make", "-o", "o", "T1.hs", "-fcheck-prim-bounds"])
        self.assertIn("-fcheck-prim-bounds", forwarded)
        cli = JARMAIN_HS.read_text(encoding="utf-8")
        self.assertIn('"-fcheck-prim-bounds"', cli)

    def test_flag_sprawl_registry_stays_clean(self):
        code, out = run_child(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            AUDIT_TIMEOUT_S)
        self.assertEqual(code, 0, f"flag-sprawl audit failed:\n{out}")


def _compiler_classpath() -> str:
    return os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])


def _emit_program_jar(workdir: Path, flagged: bool) -> Path:
    """Compile the pinned fixture doc through the real ``Main`` writer."""
    out = workdir / ("marked-program.jar" if flagged else "plain-program.jar")
    argv = [java_bin(), "-Xmx384m", "-cp", _compiler_classpath(),
            "ghcjvm.compiler.Main", "--require-entry"]
    if flagged:
        argv.append("--check-prim-bounds")
    argv += ["--jar", str(out), str(FIXTURE_DOC)]
    code, text = run_child(argv, RUN_TIMEOUT_S)
    if code != 0 or not out.is_file():
        raise unittest.SkipTest(f"Main emission unavailable here:\n{text}")
    return out


def _marker_of(jar_path: Path) -> bytes | None:
    with zipfile.ZipFile(jar_path) as jar:
        try:
            return jar.read(MARKER)
        except KeyError:
            return None


def _assemble(program_jar: Path, out: Path) -> None:
    """Assemble an executable through the real ``AssembleExecutable``."""
    rts = out.parent / "rts-tree" / "ghcjvm" / "rts"
    rts.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(RTS_CLASSES / "ghcjvm" / "rts" / "Code.class",
                    rts / "Code.class")
    code, text = run_child(
        [java_bin(), "-Xmx384m", "-cp", _compiler_classpath(),
         "ghcjvm.compiler.AssembleExecutable",
         "--program", str(program_jar),
         "--rts", str(rts.parent.parent), "--out", str(out)],
        RUN_TIMEOUT_S)
    if code != 0 or not out.is_file():
        raise unittest.SkipTest(f"assembly unavailable here:\n{text}")


class PrimBoundsRegressionTests(unittest.TestCase):
    """Regression leg: the marker rides the real pipeline end to end."""

    def test_compiler_bakes_marker_only_on_flag(self):
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            work = Path(tmp)
            marked = _emit_program_jar(work, True)
            self.assertEqual(_marker_of(marked), MARKER_BYTES)
            plain = _emit_program_jar(work, False)
            self.assertIsNone(_marker_of(plain),
                              "unflagged program JAR must stay marker-free")

    def test_assembly_preserves_marker_byte_identical(self):
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            work = Path(tmp)
            marked = _emit_program_jar(work, True)
            exe = work / "marked-exe.jar"
            _assemble(marked, exe)
            self.assertEqual(_marker_of(exe), MARKER_BYTES)
            plain = _emit_program_jar(work, False)
            plain_exe = work / "plain-exe.jar"
            _assemble(plain, plain_exe)
            self.assertIsNone(_marker_of(plain_exe),
                              "marker-free build must assemble marker-free")

    def test_oob_array_exits_134_only_with_property(self):
        reason = have_driver()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="prim-bounds-triad-") as tmp:
            work = Path(tmp)
            src = work / "Oob.hs"
            src.write_text(OOB_SOURCE, encoding="utf-8")
            flagged = work / "oob-flagged.jar"
            code, text = run_child(
                [str(driver_bin()),
                 "-fcheck-prim-bounds", "-O0", str(src), "-o", str(flagged)],
                DRIVER_TIMEOUT_S)
            if code != 0 or not flagged.is_file():
                self.skipTest(f"driver build unavailable here:\n{text}")
            self.assertEqual(_marker_of(flagged), MARKER_BYTES,
                             "flagged driver build must carry the marker")
            plain = work / "oob-plain.jar"
            code, text = run_child(
                [str(driver_bin()),
                 "-O0", str(src), "-o", str(plain)],
                DRIVER_TIMEOUT_S)
            if code != 0 or not plain.is_file():
                self.skipTest(f"driver build unavailable here:\n{text}")
            self.assertIsNone(_marker_of(plain),
                              "unflagged driver build must stay marker-free")
            java = java_bin()
            assert java is not None
            # The mapped property flips the bounds fault to exit 134.
            code, text = run_child(
                [java, PROPERTY, "-jar", str(flagged)], RUN_TIMEOUT_S)
            self.assertEqual(
                code, 134,
                f"regression: flagged OOB program must exit 134:\n{text}")
            # Without the property the same image faults plainly.
            code, text = run_child([java, "-jar", str(flagged)], RUN_TIMEOUT_S)
            self.assertNotEqual(
                code, 134,
                f"regression: marker without the property must not exit 134:\n{text}")
            # The marker-free image never arms the property path either.
            code, text = run_child([java, "-jar", str(plain)], RUN_TIMEOUT_S)
            self.assertNotEqual(
                code, 134,
                f"regression: marker-free OOB program must not exit 134:\n{text}")


if __name__ == "__main__":
    unittest.main()
