# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w262 Linux-9 stratified perf unblock.

Owned scope (exactly these three files, nothing else):

    scripts/run_linux9_stratified_perf.py
    nix/native-ghc.nix
    tests/foundation/test_perf_w262_linux9_jar_llvm_cmd_triad.py (this file)

Live defects (job-1710 on ``x86_64-linux-9``, ``.build/linux9/
stratified_perf.json``):

1. ``temurin-jar`` / ``graal-jar`` (78 cells) failed with
   ``canonical-multibackend-compile: unknown --target: jvm (want
   clr|wasmgc|llvm-pb)``. The runner auto-discovered the in-tree
   ``canonical-multibackend-compile`` and unconditionally invoked it
   with ``--target jvm``, which that binary does not support. Jar
   variants must resolve a real ghc-style JAR compiler
   (``LINUX9_JAR_COMPILER`` / ``--jar-compiler`` /
   ``.build/install/bin/jvm-unknown-java25-ghc`` /
   ``.build/native-cli/bin/jvm-unknown-java25-ghc[-native]`` / PATH)
   invoked with ghc-style args (``-O2``, ``-i<harness>``, ``-o
   <out>.jar``), or report an honest ``unsupported-canonical-gap`` --
   never 78 spurious ``--target jvm`` compile errors.
2. ``ghc-ng-llvm`` (39 cells) failed with ``<oracle>/lib/llvm-
   targets: openFile: does not exist``. The ``native-ghc`` oracle
   derivation never installed ``llvm-targets`` (or ``llvm-passes``)
   into ``$out/lib`` alongside ``settings``, and the runner never
   preflighted the LLVM toolchain. The derivation now copies both
   files from the pinned GHC source (failing the build closed when
   absent, ``active-repositories: :none`` untouched) and the runner
   classifies a missing ``llvm-targets``/``llc``/``opt`` as an
   honest gap naming the missing piece.

Triad layout (INV-QUAL-007):

* regression: ``resolve_jar_cmd`` with the canonical multibackend
  compiler (and a bare CMC ``LINUX9_JAR_COMPILE`` hook) emitted
  ``--target jvm`` failing-first; ``nix/native-ghc.nix`` installed
  no ``llvm-targets``.
* positive (+): a fake ghc-style jar compiler pairs end-to-end
  (ghc-style argv, ``.jar`` out, no ``--target``); template hooks
  and in-tree/PATH discovery resolve; with ``llvm-targets`` plus
  ``llc``/``opt`` present the LLVM variant pairs; the nix install
  copies both LLVM files and stays offline.
* negative (-): CMC-as-jar-compiler gaps instead of erroring;
  set-but-unresolvable jar compilers refuse (exit 2); unknown
  variants raise; missing ``llvm-targets``/``llc``/``opt`` classify
  as honest gaps with no fabricated ratio.
"""

from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
import unittest
import unittest.mock
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_linux9_stratified_perf as runner  # noqa: E402

RUNNER = SCRIPTS / "run_linux9_stratified_perf.py"
NATIVE_GHC_NIX = ROOT / "nix" / "native-ghc.nix"
CMC_PATH = (ROOT / ".build" / "native-cli" / "bin"
            / "canonical-multibackend-compile")

STANDALONE_HS = """module Main (main) where

import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  let n = case args of
        (x : _) -> read x :: Int
        [] -> 10
  print (sum [1 .. n] * 2)
"""

# Fake ghc: --version / --print-libdir, else write a seed-varying
# executable shell program to -o. No real GHC required (no skips).
FAKE_GHC = r'''#!/usr/bin/env python3
import os, sys
from pathlib import Path
argv = sys.argv[1:]
if "--print-libdir" in argv:
    print(os.environ.get("FAKE_LIBDIR", ""))
    sys.exit(0)
if argv == ["--version"] or "--version" in argv:
    print("The Glorious Glasgow Haskell Compilation System, "
          "version 9.14.1")
    sys.exit(0)
out = argv[argv.index("-o") + 1]
Path(out).write_text(
    "#!/bin/sh\nn=${1:-0}; echo $(( (n + 1) * 10 ))\n")
Path(out).chmod(0o755)
'''

# Fake ghc-style JAR compiler: records argv, writes the same
# seed-varying program (as a .jar-path shell script) to -o.
FAKE_JAR_COMPILER = r'''#!/usr/bin/env python3
import json, sys
from pathlib import Path
argv = sys.argv[1:]
out = argv[argv.index("-o") + 1]
Path(out + ".argv.json").write_text(json.dumps({"argv": argv}))
Path(out).write_text(
    "#!/bin/sh\nn=${1:-0}; echo $(( (n + 1) * 10 ))\n")
Path(out).chmod(0o755)
'''

# Fake java: `java -jar PROG args...` -> exec PROG args...
FAKE_JAVA = r'''#!/bin/sh
shift
exec "$@"
'''


def _clean_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    env = dict(os.environ)
    for key in (runner.JAR_COMPILE_ENV, runner.COMPILER_ENV,
                getattr(runner, "JAR_COMPILER_ENV", "LINUX9_JAR_COMPILER"),
                "FAKE_LIBDIR"):
        env.pop(key, None)
    if extra:
        env.update(extra)
    return env


def _run_cli(*argv: str, env_extra: dict[str, str] | None = None,
             ) -> subprocess.CompletedProcess:
    return subprocess.run([sys.executable, str(RUNNER), *argv],
                          capture_output=True, text=True, timeout=300,
                          cwd=str(ROOT), env=_clean_env(env_extra))


def _write_exe(path: Path, text: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    path.chmod(0o755)
    return path


def _standalone_suite(root: Path) -> Path:
    suite = root / "suite"
    bench = suite / "tier1" / "ssum"
    bench.mkdir(parents=True, exist_ok=True)
    (bench / "Main.hs").write_text(STANDALONE_HS, encoding="utf-8")
    (bench / "bench.json").write_text(json.dumps({
        "id": "ssum", "tier": 1, "source": "Main.hs",
        "variants": ["default"], "parameters": {}}), encoding="utf-8")
    return suite


def _base_cli(suite: Path, out: Path, ghc: Path,
              java: Path) -> list[str]:
    return ["--suite", str(suite), "--tiers", "tier1",
            "--ghc", str(ghc), "--java", str(java),
            "--platform", "x86_64-linux",
            "--allow-foreign-platform", "--out", str(out)]


def _fake_tools(root: Path) -> tuple[Path, Path, Path]:
    ghc = _write_exe(root / "bin" / "ghc", FAKE_GHC)
    jar = _write_exe(root / "bin" / "jvm-unknown-java25-ghc",
                     FAKE_JAR_COMPILER)
    java = _write_exe(root / "bin" / "java", FAKE_JAVA)
    return ghc, jar, java


def _cell(receipt: dict) -> dict:
    return receipt["cells"][0]


class RegressionTests(unittest.TestCase):
    def test_cmc_compiler_never_emits_target_jvm(self) -> None:
        """Regression (job-1710): CMC + jar variant must not emit
        ``--target jvm`` -- it gaps (None) instead."""
        cmd = runner.resolve_jar_cmd(
            "temurin-jar", Path("Main.hs"), Path("prog.jar"),
            compiler=str(CMC_PATH),
            harness_dir=Path("benchmarks/harness"))
        self.assertIsNone(cmd)

    def test_bare_cmc_hook_never_expands_to_target_jvm(self) -> None:
        """Regression: a bare CMC LINUX9_JAR_COMPILE hook expanded
        to the canonical --target jvm invocation; now it gaps."""
        hook = f"{CMC_PATH}"
        with unittest.mock.patch.dict(os.environ,
                                      {runner.JAR_COMPILE_ENV: hook}):
            cmd = runner.resolve_jar_cmd(
                "graal-jar", Path("Main.hs"), Path("prog.jar"))
        self.assertIsNone(cmd)

    def test_nix_installs_llvm_targets(self) -> None:
        """Regression (job-1710): native-ghc oracle shipped no
        ``$out/lib/llvm-targets``; -fllvm died openFile ENOENT."""
        text = NATIVE_GHC_NIX.read_text(encoding="utf-8")
        self.assertIn("llvm-targets", text)
        self.assertIn("$out/lib", text)

    def test_llvm_gap_helper_exists_and_names_missing_file(self) -> None:
        """Regression: missing llvm-targets surfaced as a raw ghc
        compile error, never an honest named gap."""
        helper = getattr(runner, "llvm_toolchain_gap", None)
        self.assertIsNotNone(helper)
        assert helper is not None
        with tempfile.TemporaryDirectory(prefix="w262-reg-") as tmp:
            libdir = Path(tmp) / "lib"
            libdir.mkdir()
            (libdir / "settings").write_text("[]\n", encoding="utf-8")
            note = helper("ghc-ng-llvm", "ghc", str(libdir))
        self.assertIsNotNone(note)
        assert note is not None
        self.assertIn("llvm-targets", note)


class PositiveTests(unittest.TestCase):
    def test_ghc_style_jar_cmd_shape(self) -> None:
        """Positive: jar compiler argv is ghc-style, no --target."""
        cmd = runner.resolve_jar_cmd(
            "temurin-jar", Path("bench/Main.hs"),
            Path("prog.jar"),
            jar_compiler="/opt/jdk/bin/jvm-unknown-java25-ghc",
            harness_dir=Path("benchmarks/harness"))
        assert cmd is not None
        self.assertEqual(cmd[0], "/opt/jdk/bin/jvm-unknown-java25-ghc")
        self.assertIn("-O2", cmd)
        self.assertIn("-ibenchmarks/harness", cmd)
        self.assertIn("bench/Main.hs", cmd)
        self.assertEqual(cmd[cmd.index("-o") + 1], "prog.jar")
        self.assertNotIn("--target", cmd)
        self.assertNotIn("jvm", cmd[cmd.index("-o") - 1:])

    def test_jar_compiler_discovered_in_tree(self) -> None:
        """Positive: .build/install/bin + native-cli locations."""
        with tempfile.TemporaryDirectory(prefix="w262-pos-") as tmp:
            fake_root = Path(tmp)
            jar = _write_exe(
                fake_root / ".build" / "install" / "bin"
                / "jvm-unknown-java25-ghc", FAKE_JAR_COMPILER)
            with unittest.mock.patch.object(runner, "DRIVER_DIR",
                                            fake_root / "scripts"):
                found = runner.discover_jar_compiler()
            self.assertEqual(found, str(jar))

    def test_jar_compiler_discovered_via_env(self) -> None:
        """Positive: LINUX9_JAR_COMPILER env wins over in-tree."""
        with tempfile.TemporaryDirectory(prefix="w262-pos-") as tmp:
            jar = _write_exe(Path(tmp) / "jvm-unknown-java25-ghc",
                             FAKE_JAR_COMPILER)
            with unittest.mock.patch.dict(
                    os.environ,
                    {runner.JAR_COMPILER_ENV: str(jar)}):
                self.assertEqual(runner.discover_jar_compiler(),
                                 str(jar))

    def test_template_hook_still_honored_verbatim(self) -> None:
        """Positive: explicit LINUX9_JAR_COMPILE template passes
        through with {src}/{out} substituted, untouched."""
        hook = "my-jar-ghc -O2 {src} -o {out}"
        with unittest.mock.patch.dict(os.environ,
                                      {runner.JAR_COMPILE_ENV: hook}):
            cmd = runner.resolve_jar_cmd(
                "graal-jar", Path("Main.hs"), Path("prog.jar"))
        self.assertEqual(cmd, ["my-jar-ghc", "-O2", "Main.hs",
                               "-o", "prog.jar"])

    def test_fake_jar_compiler_pairs_end_to_end(self) -> None:
        """Positive: temurin-jar pairs via a real ghc-style fake
        jar compiler; receipt records -o *.jar and no --target."""
        with tempfile.TemporaryDirectory(prefix="w262-pos-") as tmp:
            root = Path(tmp)
            ghc, jar, java = _fake_tools(root)
            out = root / "receipt.json"
            proc = _run_cli(
                *_base_cli(_standalone_suite(root), out, ghc, java),
                "--variants", "temurin-jar",
                "--jar-compiler", str(jar))
            self.assertEqual(proc.returncode, 0,
                             f"{proc.stdout}\n{proc.stderr}")
            receipt = json.loads(out.read_text(encoding="utf-8"))
            cell = _cell(receipt)
            self.assertEqual(cell["status"], "paired", cell.get("note"))
            self.assertIsNotNone(cell["ratio_target_over_native"])
            target_cmd = cell["target_cmd"]
            self.assertEqual(target_cmd[0], str(jar))
            self.assertNotIn("--target", target_cmd)
            jar_out = target_cmd[target_cmd.index("-o") + 1]
            self.assertTrue(jar_out.endswith(".jar"), jar_out)
            self.assertEqual(receipt["toolchain"]["jar_compiler"],
                             str(jar))

    def test_llvm_variant_pairs_when_toolchain_present(self) -> None:
        """Positive: llvm-targets + llc/opt present -> no gap."""
        with tempfile.TemporaryDirectory(prefix="w262-pos-") as tmp:
            root = Path(tmp)
            ghc, _jar, java = _fake_tools(root)
            libdir = root / "lib"
            libdir.mkdir()
            (libdir / "llvm-targets").write_text("[]\n",
                                                 encoding="utf-8")
            (libdir / "settings").write_text("[]\n", encoding="utf-8")
            for tool in ("llc", "opt"):
                _write_exe(root / "bin" / tool, "#!/bin/sh\nexit 0\n")
            out = root / "receipt.json"
            env = {"FAKE_LIBDIR": str(libdir),
                   "PATH": str(root / "bin") + os.pathsep
                           + os.environ.get("PATH", "")}
            proc = _run_cli(
                *_base_cli(_standalone_suite(root), out, ghc, java),
                "--variants", "ghc-ng-llvm", env_extra=env)
            self.assertEqual(proc.returncode, 0,
                             f"{proc.stdout}\n{proc.stderr}")
            cell = _cell(json.loads(out.read_text(encoding="utf-8")))
            self.assertEqual(cell["status"], "paired",
                             cell.get("note"))

    def test_nix_stays_offline_and_copies_llvm_passes(self) -> None:
        """Positive: offline cabal config kept; both LLVM files
        installed into $out/lib by the installPhase."""
        text = NATIVE_GHC_NIX.read_text(encoding="utf-8")
        self.assertIn("active-repositories: :none", text)
        self.assertIn("llvm-passes", text)
        install = text[text.index("installPhase"):]
        self.assertIn("llvm-targets", install)
        self.assertIn("llvm-passes", install)


class NegativeTests(unittest.TestCase):
    def test_unresolvable_jar_compiler_env_refused(self) -> None:
        """Negative: set-but-unresolvable LINUX9_JAR_COMPILER
        raises (never silently falls through to a gap/pair)."""
        with tempfile.TemporaryDirectory(prefix="w262-neg-") as tmp:
            with unittest.mock.patch.dict(
                    os.environ,
                    {runner.JAR_COMPILER_ENV:
                     str(Path(tmp) / "no-such-jvm-ghc")}):
                with self.assertRaises(ValueError):
                    runner.discover_jar_compiler()

    def test_unresolvable_jar_compiler_cli_refused(self) -> None:
        """Negative: --jar-compiler naming nothing exits 2 and
        writes no receipt."""
        with tempfile.TemporaryDirectory(prefix="w262-neg-") as tmp:
            out = Path(tmp) / "receipt.json"
            proc = _run_cli("--variants", "temurin-jar",
                            "--tiers", "tier1", "--dry-run",
                            "--platform", "x86_64-linux",
                            "--jar-compiler",
                            str(Path(tmp) / "no-such-jvm-ghc"))
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertIn("jar compiler", proc.stderr)

    def test_unknown_variant_jar_cmd_refused(self) -> None:
        """Negative: unknown variant raises instead of inventing
        a --target spelling."""
        with self.assertRaises(ValueError):
            runner.resolve_jar_cmd("bogus-jar", Path("Main.hs"),
                                   Path("prog.jar"),
                                   jar_compiler="/bin/jvm-unknown-java25-ghc")

    def test_missing_llvm_targets_classifies_gap_e2e(self) -> None:
        """Negative: ghc-ng-llvm without llvm-targets is an honest
        gap naming the file -- not a compile_error, no ratio."""
        with tempfile.TemporaryDirectory(prefix="w262-neg-") as tmp:
            root = Path(tmp)
            ghc, _jar, java = _fake_tools(root)
            libdir = root / "lib"
            libdir.mkdir()
            (libdir / "settings").write_text("[]\n", encoding="utf-8")
            out = root / "receipt.json"
            env = {"FAKE_LIBDIR": str(libdir),
                   "PATH": str(root / "bin") + os.pathsep
                           + os.environ.get("PATH", "")}
            proc = _run_cli(
                *_base_cli(_standalone_suite(root), out, ghc, java),
                "--variants", "ghc-ng-llvm", env_extra=env)
            self.assertEqual(proc.returncode, 0,
                             f"{proc.stdout}\n{proc.stderr}")
            receipt = json.loads(out.read_text(encoding="utf-8"))
            cell = _cell(receipt)
            self.assertEqual(cell["status"],
                             "unsupported-canonical-gap")
            self.assertIn("llvm-targets", cell["note"])
            self.assertIsNone(cell["ratio_target_over_native"])
            self.assertEqual(
                receipt["counts"]["verdict_counts"]["compile_error"],
                0)

    def test_missing_llc_classifies_gap(self) -> None:
        """Negative: llvm-targets present but llc absent -> gap
        naming llc."""
        with tempfile.TemporaryDirectory(prefix="w262-neg-") as tmp:
            root = Path(tmp)
            libdir = root / "lib"
            libdir.mkdir()
            (libdir / "llvm-targets").write_text("[]\n",
                                                 encoding="utf-8")
            empty_bin = root / "empty-bin"
            empty_bin.mkdir()
            with unittest.mock.patch.dict(os.environ,
                                          {"PATH": str(empty_bin)}):
                note = runner.llvm_toolchain_gap(
                    "ghc-ng-llvm", "ghc", str(libdir))
            self.assertIsNotNone(note)
            assert note is not None
            self.assertIn("llc", note)

    def test_no_jar_toolchain_is_gap_never_target_jvm(self) -> None:
        """Negative: with no jar compiler resolvable the cell is
        an honest gap and no recorded argv mentions --target."""
        with tempfile.TemporaryDirectory(prefix="w262-neg-") as tmp:
            root = Path(tmp)
            ghc, _jar, java = _fake_tools(root)
            out = root / "receipt.json"
            proc = _run_cli(
                *_base_cli(_standalone_suite(root), out, ghc, java),
                "--variants", "graal-jar")
            self.assertEqual(proc.returncode, 0,
                             f"{proc.stdout}\n{proc.stderr}")
            receipt = json.loads(out.read_text(encoding="utf-8"))
            cell = _cell(receipt)
            if receipt["toolchain"].get("jar_compiler") is None \
                    and "target_cmd" not in cell:
                self.assertEqual(cell["status"],
                                 "unsupported-canonical-gap")
                self.assertIsNone(cell["ratio_target_over_native"])
            if "target_cmd" in cell:
                self.assertNotIn("--target", cell["target_cmd"])

    def test_llvm_assembler_override_rewrites_llvm_as(self) -> None:
        """Regression (job-1714): rewrite LLVM llvm-as command to -pgmlas cc."""
        with tempfile.TemporaryDirectory(prefix="w263-llvmas-") as tmp:
            lib = Path(tmp)
            (lib / "settings").write_text('("LLVM llvm-as command","llvm-as")\n', encoding="utf-8")
            cmd = runner.resolve_ghc_native_cmd(
                "ghc-ng-llvm", "ghc", Path("Main.hs"), Path("out"), libdir=str(lib))
            self.assertIn("-pgmlas", cmd)
            stock_cmd = runner.resolve_ghc_native_cmd(
                "stock", "ghc", Path("Main.hs"), Path("out"), libdir=str(lib))
            self.assertNotIn("-pgmlas", stock_cmd)


if __name__ == "__main__":
    unittest.main()
