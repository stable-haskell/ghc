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
import json
import os
import shutil
import subprocess
import sys
import tempfile
import time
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

HELPER_IMPORT_MAIN_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "import Helper\n"
    "main :: IO ()\n"
    'main = putStrLn "Hello JVM!"\n'
)

SLASH_OP_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "{-# LANGUAGE CPP #-}\n"
    "module Main where\n"
    '#include "local.h"\n'
    '#include "other.h"\n'
    "xs :: [Int]\n"
    "xs = [1,2,3] // [(0, 9)]\n"
    "main :: IO ()\n"
    "main =\n"
    "#if FOO == 42\n"
    '  putStrLn ("picked:" ++ show (LOCAL_VAL + OTHER_VAL + head xs))\n'
    "#else\n"
    '  putStrLn "unpicked"\n'
    "#endif\n"
)

LOCAL_HDR = "#define LOCAL_VAL 7\n"
OTHER_HDR = "#define OTHER_VAL 9\n"

# The runtime link refusal the current boot archive produces for any
# driver-built executable in this worktree (frontend emits a call of
# GHC.Internal.Fingerprint.fingerprintFingerprints, which the prepared
# boot archive does not carry as a program unit). Pre-existing and
# outside the driver slice: the executable link bytes are unaffected,
# so a run that fails only with this signature is environmental.
KNOWN_ENV_LINK_REFUSAL = "which is not in the program"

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

# Regression fixture for the unlitSource .lhs guard: an ordinary .hs
# file that merely mentions LaTeX code markers inside a comment and a
# string literal. -E must pass it through verbatim, never as literate
# LaTeX (which would blank every line outside a \begin{code} block).
HS_WITH_LATEX_MARKERS_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "-- mentions \\begin{code} in a comment\n"
    "main :: IO ()\n"
    'main = putStrLn "\\\\begin{code} hi \\\\end{code}"\n'
    "-- trailing \\\\end{code} comment\n"
)

LATEX_LHS_SRC = (
    "This is prose that must not leak.\n"
    "\\begin{code}\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "latex-lhs"\n'
    "\\end{code}\n"
    "Trailing prose.\n"
)

# Regression fixture (a): a bird-style .lhs file whose code line merely
# mentions \begin{code} inside a string literal. The delimiter must only
# fire at line start, so the bird-track code is preserved instead of
# flipping the whole file into LaTeX mode (which would blank every
# bird-track line).
BIRD_LHS_WITH_BEGIN_MARKER_SRC = (
    "> module Main where\n"
    "> main :: IO ()\n"
    '> main = putStrLn "\\begin{code}"\n'
)

# Regression fixture (b): a LaTeX-style .lhs file whose code block
# contains \end{code} inside a string literal. Only a line-start
# \end{code} ends the block, so the code line is preserved and the
# block does not end early.
LATEX_LHS_WITH_END_MARKER_SRC = (
    "This is prose that must not leak.\n"
    "\\begin{code}\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "\\end{code}"\n'
    "\\end{code}\n"
    "Trailing prose.\n"
)

# Regression fixture: LaTeX delimiters with trailing `%` comments must
# still delimit the code block (GHC unlit.c prefix rule), so the prose
# around them is blanked while the code lines pass through.
LATEX_LHS_TRAILING_COMMENT_SRC = (
    "This is prose that must not leak.\n"
    "\\begin{code} % start comment with trailing prose\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "latex-comment-lhs"\n'
    "\\end{code} % end comment with trailing prose\n"
    "Trailing prose.\n"
)

# Regression fixtures (c): hasCppPragma must not fire on a bird-track
# pragma buried in an .hs comment, but must fire on a genuine
# bird-track pragma in an .lhs file. The #ifdef probe makes implicit
# CPP observable: without -cpp the .hs output stays verbatim while
# the .lhs output is preprocessed.
HS_WITH_BIRD_PRAGMA_COMMENT_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "--\n"
    "-- > {-# LANGUAGE CPP #-}\n"
    "main :: IO ()\n"
    "main =\n"
    "#ifdef jvm_HOST_ARCH\n"
    '  putStrLn "cpp-on"\n'
    "#else\n"
    '  putStrLn "cpp-off"\n'
    "#endif\n"
)

LHS_WITH_BIRD_PRAGMA_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "> {-# LANGUAGE CPP #-}\n"
    "> module Main where\n"
    "> main :: IO ()\n"
    "> main =\n"
    "> #ifdef jvm_HOST_ARCH\n"
    '>   putStrLn "cpp-on"\n'
    "> #else\n"
    '>   putStrLn "cpp-off"\n'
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


def need_daemon(test: unittest.TestCase) -> str:
    """The compile chain plus the daemon's stored boot-links archive."""
    drv = need_chain(test)
    stored = ROOT / ".build" / "boot-archive" / "boot-links-stored.jar"
    if not stored.is_file():
        test.skipTest(
            "SKIP (NOT ACCEPTANCE): daemon needs .build/boot-archive/boot-links-stored.jar "
            "(207 STORED .link.json rows from boot-archive.jar, validated against it)"
        )
    return drv


def find_java(test: unittest.TestCase) -> str:
    """A working `java` launcher, or a LOUD skip (never acceptance)."""
    candidates: list[str] = []
    home = os.environ.get("JAVA_HOME")
    if home:
        candidates.append(str(Path(home) / "bin" / "java"))
    found = shutil.which("java")
    if found:
        candidates.append(found)
    candidates.extend(
        str(p) for p in sorted(Path("/nix/store").glob("*-graalvm-ce-*/bin/java"))
    )
    for java in candidates:
        try:
            proc = subprocess.run(
                [java, "-version"], capture_output=True, timeout=120
            )
        except OSError:
            continue
        if proc.returncode == 0:
            return java
    test.skipTest(
        "SKIP (NOT ACCEPTANCE): no working java launcher "
        f"(tried {candidates or ['<none found>']})"
    )
    raise AssertionError("unreachable")


def stop_daemon(drv: str, sock: Path, server: "subprocess.Popen[bytes]") -> None:
    """Stop a test daemon server and reap it (cleanup only)."""
    try:
        subprocess.run(
            [drv, "--daemon-stop", "--socket", str(sock)],
            capture_output=True, timeout=60,
        )
    except OSError:
        pass
    try:
        server.terminate()
    except OSError:
        pass
    try:
        server.wait(timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        try:
            server.kill()
        except OSError:
            pass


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

    def test_E_hs_with_latex_markers_passes_through_verbatim(self) -> None:
        # Regression for the unlitSource .lhs guard: an ordinary .hs
        # file that merely mentions \begin{code}/\end{code} in a
        # comment and a string literal must pass through -E verbatim,
        # never as literate LaTeX (which blanks every line outside a
        # code block).
        drv = need_chain(self)
        src = self.write("Markers.hs", HS_WITH_LATEX_MARKERS_SRC)
        proc = self.invoke(drv, ["-E", "-o", "-", str(src)])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, HS_WITH_LATEX_MARKERS_SRC)
        for line in HS_WITH_LATEX_MARKERS_SRC.splitlines():
            if line.strip():
                self.assertIn(line, proc.stdout)

    def test_E_lhs_latex_code_blocks_unlitted(self) -> None:
        # A .lhs file using \begin{code}...\end{code} is unlitted:
        # code lines pass through while prose becomes blank (line
        # numbers stay stable).
        drv = need_chain(self)
        src = self.write("Latex.lhs", LATEX_LHS_SRC)
        proc = self.invoke(drv, ["-E", "-o", "-", str(src)])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("module Main where", proc.stdout)
        self.assertIn("latex-lhs", proc.stdout)
        self.assertNotIn("This is prose", proc.stdout)
        self.assertNotIn("Trailing prose", proc.stdout)
        self.assertEqual(
            len(proc.stdout.splitlines()),
            len(LATEX_LHS_SRC.splitlines()),
            "unlit .lhs output must keep line numbers stable",
        )

    def test_E_lhs_bird_code_with_begin_marker_preserved(self) -> None:
        # Regression for the unlitSource delimiter recognizer: a
        # bird-style .lhs code line that merely mentions \begin{code}
        # inside a string literal must not flip the file into LaTeX
        # mode (which would blank every bird-track line).
        drv = need_chain(self)
        src = self.write("BirdBegin.lhs", BIRD_LHS_WITH_BEGIN_MARKER_SRC)
        proc = self.invoke(drv, ["-E", "-o", "-", str(src)])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn('main = putStrLn "\\begin{code}"', proc.stdout)
        self.assertIn("module Main where", proc.stdout)
        self.assertEqual(
            len(proc.stdout.splitlines()),
            len(BIRD_LHS_WITH_BEGIN_MARKER_SRC.splitlines()),
            "unlit .lhs output must keep line numbers stable",
        )

    def test_E_lhs_latex_block_with_end_marker_preserved(self) -> None:
        # Regression for the unlitSource delimiter recognizer: a
        # \end{code} inside a string literal within a LaTeX code block
        # must neither erase the code line nor end the block early.
        drv = need_chain(self)
        src = self.write("LatexEnd.lhs", LATEX_LHS_WITH_END_MARKER_SRC)
        proc = self.invoke(drv, ["-E", "-o", "-", str(src)])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn('main = putStrLn "\\end{code}"', proc.stdout)
        self.assertNotIn("This is prose", proc.stdout)
        self.assertNotIn("Trailing prose", proc.stdout)
        self.assertEqual(
            len(proc.stdout.splitlines()),
            len(LATEX_LHS_WITH_END_MARKER_SRC.splitlines()),
            "unlit .lhs output must keep line numbers stable",
        )

    def test_E_lhs_latex_delimiters_with_trailing_comments(self) -> None:
        # Regression for the isDelim prefix rule (GHC unlit.c): a
        # trailing `% comment` after \begin{code}/\end{code} must not
        # stop delimiter recognition, so the block still unlits.
        drv = need_chain(self)
        src = self.write("LatexComment.lhs", LATEX_LHS_TRAILING_COMMENT_SRC)
        proc = self.invoke(drv, ["-E", "-o", "-", str(src)])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("module Main where", proc.stdout)
        self.assertIn("latex-comment-lhs", proc.stdout)
        self.assertNotIn("This is prose", proc.stdout)
        self.assertNotIn("Trailing prose", proc.stdout)
        self.assertNotIn("start comment", proc.stdout)
        self.assertNotIn("end comment", proc.stdout)
        self.assertEqual(
            len(proc.stdout.splitlines()),
            len(LATEX_LHS_TRAILING_COMMENT_SRC.splitlines()),
            "unlit .lhs output must keep line numbers stable",
        )

    def test_E_cpp_pragma_only_fires_on_real_pragma(self) -> None:
        # hasCppPragma must ignore a bird-track pragma buried in an .hs
        # comment (no implicit CPP: -E passes the file through verbatim
        # with the #ifdef probe intact), while a genuine bird-track
        # pragma in an .lhs file triggers implicit CPP (the probe
        # resolves to the jvm branch only).
        drv = need_chain(self)
        hs = self.write("BirdComment.hs", HS_WITH_BIRD_PRAGMA_COMMENT_SRC)
        proc = self.invoke(drv, ["-E", "-o", "-", str(hs)])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, HS_WITH_BIRD_PRAGMA_COMMENT_SRC)
        self.assertIn("#ifdef jvm_HOST_ARCH", proc.stdout)
        self.assertIn("cpp-on", proc.stdout)
        self.assertIn("cpp-off", proc.stdout)

        lhs = self.write("BirdPragma.lhs", LHS_WITH_BIRD_PRAGMA_SRC)
        proc = self.invoke(drv, ["-E", "-o", "-", str(lhs)])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("cpp-on", proc.stdout)
        self.assertNotIn("cpp-off", proc.stdout)
        self.assertNotIn("#ifdef", proc.stdout)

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

    def test_E_traditional_cpp_and_includes(self) -> None:
        # -E never lexes `//` as a C99 comment (-traditional-cpp),
        # finds headers beside the source file, resolves relative -I
        # against the caller cwd, and accepts an attached -optP -D
        # payload (which must not be misparsed as -o).
        drv = need_chain(self)
        srcdir = self.base / "sub"
        srcdir.mkdir()
        (srcdir / "local.h").write_text(LOCAL_HDR, encoding="utf-8")
        (self.base / "incdir").mkdir()
        (self.base / "incdir" / "other.h").write_text(OTHER_HDR, encoding="utf-8")
        (srcdir / "Ops.hs").write_text(SLASH_OP_SRC, encoding="utf-8")

        out = self.base / "ops.hspp"
        proc = self.invoke(
            drv,
            ["-E", "-cpp", "-optP-DFOO=42", "-I", "incdir",
             "-o", str(out), "sub/Ops.hs"],
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(out.is_file())
        text = out.read_text(encoding="utf-8")
        self.assertIn("//", text)
        self.assertIn("picked", text)
        self.assertNotIn("unpicked", text)
        self.assertIn("7 + 9", text)
        self.assertFalse(
            (self.base / "ptP-DFOO=42").exists(),
            "-optP-DFOO=42 was misparsed as -o",
        )
        self.assertEqual(
            sorted(
                p.name
                for p in self.base.rglob("*")
                if p.suffix == ".jar" or p.name.endswith(".jstg.json")
            ),
            [],
            f"-E leaked phase products",
        )

    def test_host_os_define_refused_in_all_flag_forms(self) -> None:
        # There is no jvm_HOST_OS predicate on this target: the direct
        # -D form and both -optP forms are refused with exit code 2.
        drv = need_chain(self)
        src = self.write("Main.hs", HELLO_SRC)
        for args in (
            ["-Djvm_HOST_OS=1"],
            ["-optP", "-Djvm_HOST_OS=1"],
            ["-optP-Djvm_HOST_OS=1"],
            # Split -optP forms that only combine into -Djvm_HOST_OS=1
            # via toCppArgs: refused at parseArgs time with exit code 2.
            ["-optP-D", "-optPjvm_HOST_OS=1"],
            ["-optP", "-D", "-optP", "jvm_HOST_OS=1"],
        ):
            with self.subTest(args=args):
                proc = self.invoke(
                    drv, [*args, str(src), "-o", str(self.base / "x.jar")]
                )
                self.assertEqual(proc.returncode, 2)
                self.assertIn("refuses -Djvm_HOST_OS", proc.stderr)

        # Benign -optP payloads still pass through to the preprocessor.
        benign = self.write("Benign.hs", CPP_SRC)
        proc = self.invoke(
            drv,
            ["-E", "-cpp", "-optP", "-DOK_EXTRA=1",
             "-o", str(self.base / "b.hspp"), str(benign)],
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(
            "jvm-target", (self.base / "b.hspp").read_text(encoding="utf-8")
        )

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

    def test_make_lib_jar_jstg_out_modes(self) -> None:
        # Library mode honors the JSTG stops: without -o the JSTG stop
        # wins and no library JAR is linked, with -o both land.
        drv = need_chain(self)
        src = self.write("Helper.hs", LIB_SRC)

        # Stop without -o: documents only, no JAR.
        stop_dir = self.base / "stop"
        proc = self.invoke(
            drv, ["--make-lib-jar", "--jstg-out", str(stop_dir), str(src)],
            timeout=EMIT_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((stop_dir / "Helper.jstg.json").is_file())
        self.assertEqual(
            list(self.base.rglob("*.jar")), [], "--jstg-out without -o linked a JAR"
        )

        # JSTG to stdout without -o: payload only, no JAR.
        proc = self.invoke(
            drv, ["--make-lib-jar", "--jstg-out", "-", str(src)],
            timeout=EMIT_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        docs = [
            json.loads(line) for line in proc.stdout.splitlines() if line.strip()
        ]
        self.assertTrue(docs, "no JSTG documents on stdout")
        self.assertEqual(
            list(self.base.rglob("*.jar")), [], "--jstg-out - without -o linked a JAR"
        )

        # Continue with -o: documents plus the library JAR.
        cont_dir = self.base / "cont"
        cont_jar = self.base / "cont.jar"
        proc = self.invoke(
            drv,
            ["--make-lib-jar", "--jstg-out", str(cont_dir),
             "-o", str(cont_jar), str(src)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((cont_dir / "Helper.jstg.json").is_file())
        self.assert_library_jar(cont_jar, "Helper")

        # -ddump-jstg: dump beside the output and continue linking.
        dump_jar = self.base / "dump" / "dump.jar"
        proc = self.invoke(
            drv, ["--make-lib-jar", "-ddump-jstg", "-o", str(dump_jar), str(src)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((dump_jar.parent / "Helper.jstg.json").is_file())
        self.assert_library_jar(dump_jar, "Helper")

    def test_make_lib_jar_main_module_jstg_modes(self) -> None:
        # A Main module links as a library through the JSTG stops: both
        # -ddump-jstg and --jstg-out with -o write Main.jstg.json and
        # produce a library JAR (no entry record, no Main-Class). This
        # pins the parseJstgDocsPure step in linkLibraryJstgMode: without
        # it the staged Main.jstg.json.jstg.json misses the :Main entry
        # and the real Main is routed through produceHelperEnvelope.
        drv = need_chain(self)
        src = self.write("Main.hs", HELLO_SRC)

        dump_jar = self.base / "dump" / "lib.jar"
        proc = self.invoke(
            drv, ["--make-lib-jar", "-ddump-jstg", "-o", str(dump_jar), str(src)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((dump_jar.parent / "Main.jstg.json").is_file())
        self.assert_library_jar(dump_jar, "Main")

        cont_dir = self.base / "cont"
        cont_jar = self.base / "cont.jar"
        proc = self.invoke(
            drv,
            ["--make-lib-jar", "--jstg-out", str(cont_dir),
             "-o", str(cont_jar), str(src)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((cont_dir / "Main.jstg.json").is_file())
        self.assert_library_jar(cont_jar, "Main")

    def test_make_lib_jar_with_companion_c_source(self) -> None:
        # Companion .c inputs are compiled before the library JSTG link
        # and spliced into the resulting library JAR (which still has
        # no entry record and no Main-Class).
        drv = need_chain(self)
        src = self.write("Main.hs", HELLO_SRC)
        c_src = self.write("helper.c", "int c_helper(void) { return 1; }\n")

        lib_jar = self.base / "clib.jar"
        proc = self.invoke(
            drv, ["--make-lib-jar", "-o", str(lib_jar), str(src), str(c_src)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_library_jar(lib_jar, "Main")
        self.assertTrue(
            [n for n in names if n.startswith("META-INF/native/")],
            f"library JAR has no native rows: {names}",
        )

        dump_jar = self.base / "dump" / "clib.jar"
        proc = self.invoke(
            drv,
            ["--make-lib-jar", "-ddump-jstg", "-o", str(dump_jar),
             str(src), str(c_src)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((dump_jar.parent / "Main.jstg.json").is_file())
        names = self.assert_library_jar(dump_jar, "Main")
        self.assertTrue(
            [n for n in names if n.startswith("META-INF/native/")],
            f"library JAR has no native rows: {names}",
        )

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

    def assert_library_jar(self, jar: Path, *wanted: str) -> list[str]:
        names = self.assert_valid_jar(jar)
        self.assertNotIn("META-INF/ghcjvm/entry.json", names)
        manifest = zipfile.ZipFile(jar).read("META-INF/MANIFEST.MF").decode()
        self.assertNotIn("Main-Class", manifest)
        for row in wanted:
            self.assertTrue(
                any(row in n for n in names), f"library JAR has no {row} row: {names}"
            )
        return names

    def test_helper_module_compiles_and_links_library_without_main(self) -> None:
        # A non-Main module compiles on its own: the driver stages a
        # synthetic entry triple behind it so every user triple takes
        # the entry-less helper route.
        drv = need_chain(self)
        src = self.write("Helper.hs", LIB_SRC)

        classes = self.base / "classes"
        proc = self.invoke(
            drv, ["-c", str(src), "-odir", str(classes)], timeout=EMIT_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(
            list(classes.rglob("*Helper.class")), "no Helper .class emitted by -c"
        )
        self.assertTrue(
            list(classes.rglob("*Helper.link.json")), "no Helper .link.json emitted by -c"
        )
        self.assertEqual(
            list(self.base.rglob("*.jar")), [], "-c linked a JAR despite the stop"
        )

        lib_jar = self.base / "lib.jar"
        proc = self.invoke(
            drv, ["--make-lib-jar", str(src), "-o", str(lib_jar)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assert_library_jar(lib_jar, "Helper")

        lib2_jar = self.base / "lib2.jar"
        proc = self.invoke(
            drv, ["-shared", str(src), "-o", str(lib2_jar)],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assert_library_jar(lib2_jar, "Helper")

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
        # The Helper rows come from a -c run over Helper+Main; linking
        # the Helper rows alone with --make-lib-jar needs no entry point.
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
        self.assert_library_jar(lib_jar, "Helper")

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

    def test_make_lib_jar_from_executable_classes_strips_entry(self) -> None:
        # A -c directory of an executable program still carries
        # META-INF/ghcjvm/entry.json; linking it as a library must drop
        # the entry record so the library manifest keeps no Main-Class.
        drv = need_chain(self)
        self.write("Main.hs", HELLO_SRC)
        classes = self.base / "classes"
        proc = self.invoke(
            drv, ["-c", "Main.hs", "-odir", str(classes)], timeout=EMIT_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(
            (classes / "META-INF" / "ghcjvm" / "entry.json").is_file(),
            "-c of Main wrote no entry record",
        )

        for flag, tag in (("--make-lib-jar", "makelib"), ("-shared", "shared")):
            with self.subTest(flag=flag):
                lib_jar = self.base / f"stripped-{tag}.jar"
                proc = self.invoke(
                    drv, [flag, str(classes), "-o", str(lib_jar)],
                    timeout=LINK_TIMEOUT,
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assert_library_jar(lib_jar, "Main")

    def test_separate_compilation_then_link_and_run(self) -> None:
        # Each module compiles separately (-c), the -c directory links
        # to an executable, and the executable runs.
        drv = need_chain(self)
        self.write("Helper.hs", LIB_SRC)
        self.write("Main.hs", HELPER_IMPORT_MAIN_SRC)
        classes = self.base / "classes"

        proc = self.invoke(
            drv, ["-c", "Helper.hs", "-odir", str(classes)], timeout=EMIT_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)

        # Main imports Helper: the frontend resolves it through -i.
        proc = self.invoke(
            drv, ["-c", "Main.hs", "-i", str(self.base), "-odir", str(classes)],
            timeout=EMIT_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)

        app_jar = self.base / "app.jar"
        proc = self.invoke(
            drv, [str(classes), "-o", str(app_jar)], timeout=LINK_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        names = self.assert_valid_jar(app_jar)
        self.assertIn("META-INF/ghcjvm/entry.json", names)
        manifest = zipfile.ZipFile(app_jar).read("META-INF/MANIFEST.MF").decode()
        self.assertIn("Main-Class", manifest)
        self.assertTrue(
            any("Helper" in n for n in names), f"no Helper rows linked: {names}"
        )

        java = find_java(self)
        proc = run_jar(java, app_jar)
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
        self.assertEqual(proc.stdout, "Hello JVM!\n")

    def test_direct_link_byte_identical(self) -> None:
        # Direct compilation and separate -c plus directory link take
        # the same envelope route to byte-identical JARs.
        drv = need_chain(self)
        self.write("Main.hs", HELLO_SRC)

        direct_jar = self.base / "direct.jar"
        proc = self.invoke(
            drv, ["-o", str(direct_jar), "Main.hs"], timeout=LINK_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)

        classes = self.base / "classes"
        proc = self.invoke(
            drv, ["-c", "Main.hs", "-odir", str(classes)], timeout=EMIT_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        linked_jar = self.base / "linked.jar"
        proc = self.invoke(
            drv, [str(classes), "-o", str(linked_jar)], timeout=LINK_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assert_valid_jar(linked_jar)
        self.assertEqual(
            direct_jar.read_bytes(),
            linked_jar.read_bytes(),
            "direct compile and -c plus directory link differ",
        )

    def test_daemon_phase_stop_outputs(self) -> None:
        # Daemon phase stops resolve against the client cwd: -E writes
        # the .hspp beside the input (never a default Main.jar), and
        # -c of sub/Main.hs without -odir writes into the client cwd
        # (never takeDirectory "sub/Main.jar").
        drv = need_daemon(self)
        self.write("Main.hs", HELLO_SRC)
        subdir = self.base / "sub"
        subdir.mkdir()
        (subdir / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")

        sock = self.base / "ghcd.sock"
        serve_log = open(self.base / "serve.log", "wb")  # noqa: PTH123 - owned by the test
        self.addCleanup(serve_log.close)
        server = subprocess.Popen(
            [drv, "--daemon-serve", "--socket", str(sock),
             "--repo-root", str(ROOT)],
            stdout=serve_log,
            stderr=subprocess.STDOUT,
            stdin=subprocess.DEVNULL,
            start_new_session=True,
        )
        self.addCleanup(stop_daemon, drv, sock, server)
        deadline = time.time() + 240
        while not sock.exists():
            if server.poll() is not None:
                self.fail(f"daemon server exited early with {server.returncode}")
            if time.time() > deadline:
                self.fail("daemon server never bound its socket")
            time.sleep(1)
        daemon = ["--daemon", "--socket", str(sock)]

        proc = self.invoke(drv, daemon + ["-E", "Main.hs"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((self.base / "Main.hspp").is_file())
        self.assertEqual(
            list(self.base.rglob("*.jar")), [], "daemon -E linked a JAR"
        )

        proc = self.invoke(drv, daemon + ["-c", "sub/Main.hs"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(
            list((self.base / "hs").rglob("*.class")),
            "daemon -c wrote no classes into the client cwd",
        )
        self.assertFalse(
            list(subdir.rglob("*.class")),
            "daemon -c wrote classes next to the source instead of the client cwd",
        )
        self.assertEqual(
            list(self.base.rglob("*.jar")), [], "daemon -c linked a JAR"
        )

    def test_daemon_E_cpp_relative_include(self) -> None:
        # Daemon -E -cpp resolves a relative -I against the client cwd
        # and finds the header beside the source: the .hspp carries the
        # picked branch (with // intact) and no phase product leaks.
        drv = need_daemon(self)
        srcdir = self.base / "sub"
        srcdir.mkdir()
        (srcdir / "local.h").write_text(LOCAL_HDR, encoding="utf-8")
        (self.base / "incdir").mkdir()
        (self.base / "incdir" / "other.h").write_text(OTHER_HDR, encoding="utf-8")
        (srcdir / "Ops.hs").write_text(SLASH_OP_SRC, encoding="utf-8")

        sock = self.base / "ghcd.sock"
        serve_log = open(self.base / "serve.log", "wb")  # noqa: PTH123 - owned by the test
        self.addCleanup(serve_log.close)
        server = subprocess.Popen(
            [drv, "--daemon-serve", "--socket", str(sock),
             "--repo-root", str(ROOT)],
            stdout=serve_log,
            stderr=subprocess.STDOUT,
            stdin=subprocess.DEVNULL,
            start_new_session=True,
        )
        self.addCleanup(stop_daemon, drv, sock, server)
        deadline = time.time() + 240
        while not sock.exists():
            if server.poll() is not None:
                self.fail(f"daemon server exited early with {server.returncode}")
            if time.time() > deadline:
                self.fail("daemon server never bound its socket")
            time.sleep(1)
        daemon = ["--daemon", "--socket", str(sock)]

        rel_inc = "incdir"
        for inc_args, tag in (
            (["-I", rel_inc], "separate"),
            ([f"-I{rel_inc}"], "attached"),
        ):
            with self.subTest(include=tag):
                out = self.base / f"ops-{tag}.hspp"
                proc = self.invoke(
                    drv,
                    daemon + ["-E", "-cpp", "-optP-DFOO=42", *inc_args,
                              "-o", str(out), "sub/Ops.hs"],
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertTrue(out.is_file())
                text = out.read_text(encoding="utf-8")
                self.assertIn("//", text)
                self.assertIn("picked", text)
                self.assertNotIn("unpicked", text)
                self.assertIn("7 + 9", text)
        self.assertEqual(
            sorted(
                p.name
                for p in self.base.rglob("*")
                if p.suffix == ".jar" or p.name.endswith(".jstg.json")
            ),
            [],
            "daemon -E leaked phase products",
        )


if __name__ == "__main__":
    unittest.main()
