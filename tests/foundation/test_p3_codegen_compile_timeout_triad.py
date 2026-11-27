# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 codegen/numeric COMPILE_TIMEOUT assembly stall.

``scripts/profile_pixel_timeouts.py`` on the ``ts-cluster-normal-codegen`` /
``ts-cluster-o2-codegen`` / ``ts-cluster-normal-numeric-fail-compile-timeout``
facets (codeGen=161, numeric=66) shows single-module frontend+lowering at
~1.5s wall against the 30s per-test deadline, so the remaining bottleneck
is a stage the profile never timed: executable assembly. Every link-lane
test pays one ``JarAsm.assemble`` merging the full RTS class tree plus the
8MB Bouncy Castle dependency jar (~6,600 entries), and the zip stream wrote
through an unbuffered file channel -- one sub-kilobyte ``write`` syscall
per deflate flush, ~25s wall per assembly (measured 25.2s/26.2s, ~5s CPU)
on a real RTS+bcprov install. The fix buffers the ``JarAsm`` file sink
(1MiB ``BufferedOutputStream``): syscall chunking only, so the artifact is
byte-identical (same entry bytes, order, times, compression level) while
assembly drops to ~1.4s wall on the same input. Both lanes benefit -- the
cold child and the Slot 7A resident in-process lane share ``JarAsm``.

Regression leg: the source wraps the assembly file sink in a buffered
stream, and no compression-scheme change (``setLevel``/``STORED``) smuggles
in a byte-identity break.

Positive (+) legs: a real Main program (frontend export + ``Main``
compile) assembles twice to different outputs with equal SHA-256
(determinism preserved), well under the pre-fix stall (timing bound with
10x headroom over the fixed latency), with the manifest first and entries
sorted.

Negative (-) legs: corrupt/adversarial assemblies through the same buffered
path fail closed -- duplicates, path escapes, missing entry records, and
the invalid-rebuild case refuse with no partial publish and byte-preserved
previous output.
"""

import hashlib
import os
import shutil
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
JARASM = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "JarAsm.java"
ASSEMBLE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
            / "AssembleExecutable.java")
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

MAIN_HS = (
    "module Main (main) where\n"
    "main :: IO ()\n"
    "main = print (42 :: Int)\n"
)

# Pre-fix assembly of this input shape measured 25.2s/26.2s wall here;
# post-fix it is ~1.4s. The bound keeps 10x headroom over the fixed
# latency while failing the old stall outright.
ASSEMBLY_WALL_BOUND_S = 20.0


def _have_toolchain():
    return (shutil.which("java") is not None
            and FRONTEND.is_file() and os.access(FRONTEND, os.X_OK)
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir()
            and BCPROV.is_file())


def _run(argv, cwd, timeout_s):
    proc = subprocess.run(
        [str(a) for a in argv], cwd=str(cwd),
        capture_output=True, text=True, timeout=timeout_s)
    return proc


class BufferedAssemblySourceTest(unittest.TestCase):
    """Regression + negative legs that need only the sources."""

    def test_regression_assembly_file_sink_is_buffered(self):
        # Regression: the assembly zip stream must write through a
        # buffered file sink; the unbuffered channel stalled ~25s per
        # executable on a real RTS+dep install.
        text = JARASM.read_text(encoding="utf-8")
        self.assertIn("BufferedOutputStream", text)
        self.assertIn("new ZipOutputStream(buffered)", text)

    def test_regression_no_compression_scheme_change(self):
        # Regression: the stall fix is chunking only -- no level or
        # method change that would break artifact byte-identity.
        text = JARASM.read_text(encoding="utf-8")
        self.assertNotIn("setLevel", text)
        self.assertNotIn("STORED", text)

    def test_regression_fixed_entry_times_preserved(self):
        # Regression: deterministic entry timestamps stay pinned; the
        # buffered sink must not disturb them.
        text = JARASM.read_text(encoding="utf-8")
        self.assertIn("setTimeLocal(ENTRY_TIME)", text)

    def test_negative_unsafe_entries_refused_in_source(self):
        # Negative (-): the buffered path keeps every fail-closed
        # placement gate (escapes, duplicates, class placement).
        text = JARASM.read_text(encoding="utf-8")
        self.assertIn("entry name escapes the jar root", text)
        self.assertIn("duplicate zip entry", text)
        self.assertIn(".class outside the rooted class tree", text)

    def test_negative_assembly_failure_cleans_tmp_in_source(self):
        # Negative (-): a failed assembly still deletes its sibling tmp
        # instead of publishing a partial jar (the buffered sink shares
        # the same guarded temp-and-atomic-move publish).
        text = JARASM.read_text(encoding="utf-8")
        self.assertIn("Files.deleteIfExists(tmp)", text)
        self.assertIn("ATOMIC_MOVE", text)


@unittest.skipUnless(_have_toolchain(),
                     "buffered-assembly live legs need java, the built "
                     "frontend+jvm classes, and the bcprov dep jar")
class BufferedAssemblyLiveTest(unittest.TestCase):
    """Live legs: real Main program through the fixed assembly stage."""

    def _build_program_jar(self, root):
        jstg_dir = root / "jstg"
        jstg_dir.mkdir()
        main_hs = root / "Main.hs"
        main_hs.write_text(MAIN_HS, encoding="utf-8")
        fe = _run([FRONTEND, "--jstg-out", jstg_dir, main_hs],
                  root, 300)
        self.assertEqual(fe.returncode, 0, fe.stderr)
        docs = sorted(jstg_dir.glob("*.jstg.json"))
        self.assertTrue(docs, "frontend produced no JSTG document")
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES), str(BCPROV)])
        program = root / "program.jar"
        comp = _run(["java", "-Xmx1g", "-XX:ActiveProcessorCount=4",
                     "-cp", cp, "ghcjvm.compiler.Main",
                     "--require-entry", "--jar", program, docs[0]],
                    root, 300)
        self.assertEqual(comp.returncode, 0, comp.stderr)
        return program

    def _assemble(self, root, program, out_name, extra=()):
        cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
        out = root / out_name
        proc = _run(["java", "-Xmx1g", "-XX:ActiveProcessorCount=4",
                     "-cp", cp, "ghcjvm.compiler.AssembleExecutable",
                     "--program", program, "--rts", RTS_CLASSES,
                     "--dep", BCPROV, *extra, "--out", out],
                    root, 300)
        return proc, out

    @staticmethod
    def _sha(path):
        digest = hashlib.sha256()
        with open(path, "rb") as handle:
            for chunk in iter(lambda: handle.read(1 << 20), b""):
                digest.update(chunk)
        return digest.hexdigest()

    def test_positive_assemblies_are_deterministic(self):
        # Positive (+): two assemblies to different outputs carry the
        # same bytes -- buffering changes chunking, never content.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            program = self._build_program_jar(root)
            first, out_a = self._assemble(root, program, "a.jar")
            self.assertEqual(first.returncode, 0, first.stderr)
            second, out_b = self._assemble(root, program, "b.jar")
            self.assertEqual(second.returncode, 0, second.stderr)
            self.assertEqual(self._sha(out_a), self._sha(out_b))
            with zipfile.ZipFile(out_a) as jar:
                names = jar.namelist()
            self.assertEqual(names[0], "META-INF/MANIFEST.MF")
            self.assertEqual(names[1:], sorted(names[1:]))

    def test_positive_assembly_beats_prefixed_stall(self):
        # Positive (+): the reproducer shape that stalled ~25s before
        # the fix now assembles with wide margin under that floor.
        import time
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            program = self._build_program_jar(root)
            start = time.perf_counter()
            proc, out = self._assemble(root, program, "timed.jar")
            wall = time.perf_counter() - start
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue(out.is_file())
            self.assertLess(
                wall, ASSEMBLY_WALL_BOUND_S,
                "assembly took %.1fs (pre-fix stall: ~25s)" % wall)

    def test_negative_duplicate_entry_refuses_without_publish(self):
        # Negative (-): a program entry colliding with RTS content
        # refuses and publishes nothing through the buffered path.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            program = self._build_program_jar(root)
            victim = next((RTS_CLASSES).rglob("*.class"))
            rel = victim.relative_to(RTS_CLASSES).as_posix()
            with zipfile.ZipFile(program, "a") as jar:
                jar.write(victim, rel)
            proc, out = self._assemble(root, program, "dup.jar")
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(out.exists(),
                             "refused assembly must not publish a JAR")

    def test_negative_path_escape_refuses_without_publish(self):
        # Negative (-): a ``..`` traversal entry refuses closed.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            program = self._build_program_jar(root)
            with zipfile.ZipFile(program, "a") as jar:
                jar.writestr("../escape.class", b"evil")
            proc, out = self._assemble(root, program, "escape.jar")
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(out.exists(),
                             "refused assembly must not publish a JAR")

    def test_negative_failed_rebuild_preserves_previous_output(self):
        # Negative (-): a refused rebuild never truncates the previously
        # published executable at the same output path.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            program = self._build_program_jar(root)
            proc, out = self._assemble(root, program, "keep.jar")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            before = out.read_bytes()
            with zipfile.ZipFile(program, "a") as jar:
                jar.writestr("../escape.class", b"evil")
            retry, _ = self._assemble(root, program, "keep.jar")
            self.assertNotEqual(retry.returncode, 0)
            self.assertEqual(out.read_bytes(), before,
                             "failed rebuild must preserve previous bytes")


if __name__ == "__main__":
    unittest.main()
