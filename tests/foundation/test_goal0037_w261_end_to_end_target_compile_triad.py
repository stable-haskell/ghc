#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 Phase H (w261): end-to-end ``--backend`` target compile.

``unified-ghc --backend=<ncg|llvm|jvm|clr|wasmgc> -c <file.hs> -o <out>``
now compiles in-process inside the single unified executable
(INV-COMP-007): ``GHC.Driver.UnifiedCli`` classifies the exact
backend-compile shape, ``GHC.Driver.Backend.TargetRouting`` agrees the
backend spelling with its canonical (or ``--target``-supplied) triple
and frontend profile, ``GHC.Driver.InProcFrontend`` runs the real
parse/desugar/STG(/MSTG) pipeline, and
``GHC.Driver.UnifiedCasLinker`` stores the object bytes under a
deterministic epoch-bound CAS key verified by ``casGet`` and
``linkAndVerify`` before the ``-o`` file is written. No ``ghcd``
subprocess and no Python are involved (INV-COMP-006): every positive
leg runs with an unusable driver (no ``ghc`` on PATH,
``UNIFIED_GHC_REAL_GHC`` pointing at a nonexistent path), so a
forwarded compile would fail closed where these legs succeed.
Unsupported backends/triples and missing inputs fail closed on stderr
with zero stdout bytes and no output file.

INV-QUAL-007 triad mapping:

* regression: before this slice a ``--backend=<leg>`` compile argv was
  an unclassified passthrough (dead without a driver, and the real
  driver knows no such leg) or a bare dispatch render that ignored
  ``-c``/``-o`` entirely; the classification, request parser, serving
  path, and routing helpers below were absent. The static legs fail
  on the pre-slice tree and pass after it; the passthrough and
  ``--backend <leg>`` dispatch surfaces are pinned unchanged.
* positive (+): all five legs compile end-to-end with no driver
  available (managed legs carry canonical MSTG 3.0 payloads, the NCG
  leg carries STG payload bytes under its routed assembly flavor);
  attached ``-o<path>`` and reordered operands work; output bytes are
  deterministic per leg/source, differ across legs and sources, and
  the JVM leg's ``cas-key``/``cas-epoch`` recompute independently
  from ``hashlib.sha256`` over the documented byte contract.
* negative (-): unknown/empty/duplicate backends, missing ``-c``,
  missing ``-o``, missing source file, non-``.hs`` source, surplus
  operands, unknown flags, malformed triples, unsupported leg
  architectures, the NCG leg under a non-assembly triple, frontend
  refusals (unbound variable), and unwritable output paths all fail
  closed (nonzero exit, diagnostic on stderr, zero stdout bytes, no
  output file created).

History searches are never used. No Java is compiled here, so the
shared ``_jvm_test_cache`` helper is not needed.
"""

from __future__ import annotations

import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLI_SRC = ROOT / "native-hs/unified-ghc/src/GHC/Driver/UnifiedCli.hs"
ROUTING_SRC = (
    ROOT
    / "native-hs/unified-ghc-targets/src/GHC/Driver/Backend/TargetRouting.hs"
)
BUILD_DIR = ROOT / ".build" / "goal0037"
STAGE2_BIN = BUILD_DIR / "stage2" / "unified-ghc"
PROBE_TIMEOUT = 60

# An unusable driver on purpose: any leg that forwards to the real
# GHC (or spawns ghcd) fails closed under this environment, while the
# in-process backend-compile path must succeed (INV-COMP-006/007).
NO_DRIVER_ENV = {
    "PATH": "/nonexistent-goal0037-w261-dir",
    "UNIFIED_GHC_REAL_GHC": "/nonexistent-goal0037-w261/ghc",
}

HELLO_SRC = "module Hello where\nanswer = 42\nid x = x\n"
OTHER_SRC = "module Other where\nvalue = 7\n"
UNBOUND_SRC = "module Bad where\nf x = y\n"

HELLO_MSTG_BINDS = [
    "bind answer/0 = Lit(42)",
    "bind id/1 = \\x -> x",
]

# leg -> (canonical triple, object format, linker hook, frontend target)
LEG_CONTRACT = {
    "jvm": ("jvm-unknown-java25", "class", "jar", "jvm25"),
    "clr": ("clr-unknown-clr10", "il", "ilasm", "clr10"),
    "llvm": ("aarch64-apple-darwin", "bc", "llvm-link", "llvm-phase-b"),
    "wasmgc": ("wasm32-unknown-wasmgc", "wasm", "wasm-ld", "wasmgc"),
}

SEE_NOTE_RE = re.compile(r"See Note \[([^\]]+)\]")
NOTE_RE = re.compile(r"(?m)^-- Note \[([^\]]+)\]")


def stage2_or_skip(testcase: unittest.TestCase) -> Path:
    if not (STAGE2_BIN.exists() and os.access(STAGE2_BIN, os.X_OK)):
        testcase.skipTest(f"stage-2 unified-ghc binary absent: {STAGE2_BIN}")
    return STAGE2_BIN


def run_binary(
    args: list[str],
    cwd: Path,
) -> subprocess.CompletedProcess:
    binary = STAGE2_BIN
    run_env = dict(os.environ)
    run_env.update(NO_DRIVER_ENV)
    return subprocess.run(
        [str(binary), *args],
        capture_output=True,
        timeout=PROBE_TIMEOUT,
        env=run_env,
        cwd=str(cwd),
    )


def sha256_hex(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def expected_jvm_receipt() -> tuple[str, str, str]:
    """Independent oracle for the JVM leg's object + CAS receipt.

    Recomputes, from the documented byte contract alone, the exact
    stored content (routed-lowering render + canonical MSTG 3.0
    render), the epoch fingerprint, and the CAS key.
    """
    content = (
        "routed-target-version: 1\n"
        "leg: jvm\n"
        "triple: jvm-unknown-java25\n"
        "object-format: class\n"
        "linker-hook: jar\n"
        "mstg-version: 3.0\n"
        "mstg-target: jvm25\n"
        "mstg-module: Hello\n"
        "mstg-binds: 2\n"
        "bind answer/0 = Lit(42)\n"
        "bind id/1 = \\x -> x\n"
    )
    compiler = sha256_hex("unified-ghc-compile compiler jvm")
    rts = sha256_hex("unified-ghc-compile rts jvm jvm-unknown-java25")
    codegen = sha256_hex("unified-ghc-compile codegen jvm")
    material = (
        f"compiler={compiler}\n"
        f"rts={rts}\n"
        f"codegen={codegen}\n"
        "cas-schema=cas-schema-1\n"
    )
    epoch_fp = sha256_hex(material)
    key_material = (
        "cas-key/1\n"
        f"epoch={epoch_fp}\n"
        "unit-id: Hello\n"
        "content:\n"
        + content
    )
    return content, epoch_fp, sha256_hex(key_material)


class CompileBase(unittest.TestCase):
    """Shared scratch tree with the canonical probe sources."""

    tmpdir: tempfile.TemporaryDirectory | None = None
    work: Path

    @classmethod
    def setUpClass(cls) -> None:
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="w261-compile-")
        cls.work = Path(cls.tmpdir.name)
        (cls.work / "Hello.hs").write_text(HELLO_SRC, encoding="utf-8")
        (cls.work / "Other.hs").write_text(OTHER_SRC, encoding="utf-8")
        (cls.work / "Bad.hs").write_text(UNBOUND_SRC, encoding="utf-8")
        (cls.work / "Notes.txt").write_text(HELLO_SRC, encoding="utf-8")

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()
            cls.tmpdir = None

    def compile_ok(self, args: list[str], out_name: str) -> tuple[Path, str]:
        stage2_or_skip(self)
        out = self.work / out_name
        if out.exists():
            out.unlink()
        proc = run_binary(args, self.work)
        self.assertEqual(
            proc.returncode, 0,
            f"compile refused: stdout={proc.stdout!r} "
            f"stderr={proc.stderr!r}",
        )
        self.assertEqual(proc.stdout, b"")
        self.assertTrue(out.is_file(), f"no output file: {out}")
        return out, out.read_text(encoding="utf-8")

    def compile_bad(
        self,
        args: list[str],
        out: Path,
        needle: str | None = None,
    ) -> subprocess.CompletedProcess:
        stage2_or_skip(self)
        if out.exists():
            out.unlink()
        proc = run_binary(args, self.work)
        self.assertNotEqual(
            proc.returncode, 0,
            f"compile unexpectedly succeeded: {proc.stdout!r}",
        )
        self.assertEqual(proc.stdout, b"")
        self.assertNotEqual(proc.stderr, b"")
        self.assertFalse(out.exists(), f"output leaked on refusal: {out}")
        if needle is not None:
            self.assertIn(needle, proc.stderr.decode("utf-8", "replace"))
        return proc


class StaticRegressionTest(unittest.TestCase):
    """Regression: the pre-slice tree lacks the backend-compile path."""

    def test_cli_carries_backend_compile_surface(self) -> None:
        text = CLI_SRC.read_text(encoding="utf-8")
        header = text.split(") where")[0]
        for name in (
            "UnifiedMode (..)",
            "BackendCompileRequest (..)",
            "parseBackendCompileArgs",
            "serveBackendCompile",
        ):
            with self.subTest(export=name):
                self.assertIn(name, header)
        # Locally defined surface: data declarations and signatures.
        for name in (
            "BackendCompileRequest",
            "parseBackendCompileArgs",
            "serveBackendCompile",
        ):
            with self.subTest(defined=name):
                self.assertRegex(
                    text,
                    r"(?m)^(data\s+%s\b|%s\s*::)"
                    % (re.escape(name), re.escape(name)),
                )
        self.assertRegex(
            text, r"(?m)^\s*\|\s*UnifiedBackendCompile\b"
        )
        # Linked-in machinery is actually invoked on the compile path.
        serve_region = text.split("serveBackendCompile ::", 1)[1]
        for name in (
            "routeBackendCompile",
            "runInProcFrontend",
            "casPut",
            "casGet",
            "linkAndVerify",
        ):
            with self.subTest(invoked=name):
                self.assertIn(name, serve_region)

    def test_routing_carries_backend_compile_helpers(self) -> None:
        text = ROUTING_SRC.read_text(encoding="utf-8")
        header = text.split(") where")[0]
        for name in (
            "routingCompileTriple",
            "routingFrontendTarget",
            "routeBackendCompile",
        ):
            with self.subTest(symbol=name):
                self.assertIn(name, header)
                self.assertIn(name + " ::", text)

    def test_phase_h_note_cross_references_resolve(self) -> None:
        # Notes resolve across the pair: the CLI references the
        # routing note owned by TargetRouting and vice versa.
        defined: set[str] = set()
        for path in (CLI_SRC, ROUTING_SRC):
            defined |= set(NOTE_RE.findall(path.read_text(encoding="utf-8")))
        for path in (CLI_SRC, ROUTING_SRC):
            text = path.read_text(encoding="utf-8")
            for ref in SEE_NOTE_RE.findall(text):
                with self.subTest(file=path.name, note=ref):
                    self.assertIn(ref, defined)
        self.assertIn(
            "Note [Phase H end-to-end backend compile]",
            CLI_SRC.read_text(encoding="utf-8"),
        )

    def test_no_history_search_tokens(self) -> None:
        this_file = Path(__file__).read_text(encoding="utf-8")
        self.assertNotIn("git log" + " -S", this_file)

    def test_strict_flags_cover_owned_modules(self) -> None:
        for cabal in (
            ROOT / "native-hs/unified-ghc/unified-ghc.cabal",
            ROOT
            / "native-hs/unified-ghc-targets/unified-ghc-targets.cabal",
        ):
            text = cabal.read_text(encoding="utf-8")
            for flag in ("-Wall", "-Werror", "-Wmissing-export-lists"):
                with self.subTest(cabal=cabal.name, flag=flag):
                    self.assertIn(flag, text)


class PositiveCompileTest(CompileBase):
    """Positive (+): every leg compiles in-process, no driver needed."""

    def test_managed_legs_compile_end_to_end(self) -> None:
        for leg, (triple, objfmt, hook, target) in LEG_CONTRACT.items():
            with self.subTest(leg=leg):
                out_name = f"hello-{leg}.out"
                _path, text = self.compile_ok(
                    [f"--backend={leg}", "-c", "Hello.hs", "-o", out_name],
                    out_name,
                )
                self.assertIn("routed-target-version: 1\n", text)
                self.assertIn(f"leg: {leg}\n", text)
                self.assertIn(f"triple: {triple}\n", text)
                self.assertIn(f"object-format: {objfmt}\n", text)
                self.assertIn(f"linker-hook: {hook}\n", text)
                self.assertIn("mstg-version: 3.0\n", text)
                self.assertIn(f"mstg-target: {target}\n", text)
                self.assertIn("mstg-module: Hello\n", text)
                self.assertIn("mstg-binds: 2\n", text)
                for bind in HELLO_MSTG_BINDS:
                    self.assertIn(bind + "\n", text)
                self.assertRegex(text, r"(?m)^cas-key: [0-9a-f]{64}$")
                self.assertRegex(text, r"(?m)^cas-epoch: [0-9a-f]{64}$")

    def test_ncg_leg_compiles_stg_end_to_end(self) -> None:
        _path, text = self.compile_ok(
            ["--backend=ncg", "-c", "Hello.hs", "-o", "hello-ncg.out"],
            "hello-ncg.out",
        )
        self.assertIn("leg: ncg\n", text)
        self.assertIn("triple: aarch64-apple-darwin\n", text)
        self.assertIn("object-format: o\n", text)
        self.assertIn("linker-hook: cc\n", text)
        self.assertIn("ncg-flavor: macho-aapcs64\n", text)
        self.assertIn("stg-module: Hello\n", text)
        self.assertIn("stg-binds: 2\n", text)
        self.assertIn("bind answer/0 = Lit(42)\n", text)
        self.assertRegex(text, r"(?m)^cas-key: [0-9a-f]{64}$")
        self.assertRegex(text, r"(?m)^cas-epoch: [0-9a-f]{64}$")

    def test_attached_output_and_reordered_operands(self) -> None:
        _path, text = self.compile_ok(
            ["-c", "Hello.hs", "--backend=jvm", "-oattached.out"],
            "attached.out",
        )
        self.assertIn("leg: jvm\n", text)
        self.assertIn("mstg-module: Hello\n", text)

    def test_space_backend_spelling_compiles(self) -> None:
        _path, text = self.compile_ok(
            ["-c", "Hello.hs", "--backend", "clr", "-o", "spaced.out"],
            "spaced.out",
        )
        self.assertIn("leg: clr\n", text)
        self.assertIn("mstg-target: clr10\n", text)

    def test_explicit_supported_triple_compiles(self) -> None:
        _path, text = self.compile_ok(
            [
                "--backend=ncg",
                "--target=x86_64-unknown-linux",
                "-c",
                "Hello.hs",
                "-o",
                "hello-ncg-linux.out",
            ],
            "hello-ncg-linux.out",
        )
        self.assertIn("triple: x86_64-unknown-linux\n", text)
        self.assertIn("ncg-flavor: elf-sysv\n", text)

    def test_output_is_deterministic_and_content_addressed(self) -> None:
        _p1, first = self.compile_ok(
            ["--backend=jvm", "-c", "Hello.hs", "-o", "det1.out"], "det1.out"
        )
        _p2, second = self.compile_ok(
            ["--backend=jvm", "-c", "Hello.hs", "-o", "det2.out"], "det2.out"
        )
        self.assertEqual(first, second)
        _p3, other_backend = self.compile_ok(
            ["--backend=clr", "-c", "Hello.hs", "-o", "det3.out"], "det3.out"
        )
        self.assertNotEqual(first, other_backend)
        _p4, other_source = self.compile_ok(
            ["--backend=jvm", "-c", "Other.hs", "-o", "det4.out"], "det4.out"
        )
        self.assertNotEqual(first, other_source)
        self.assertIn("mstg-module: Other\n", other_source)

    def test_jvm_cas_receipt_recomputes_from_hashlib(self) -> None:
        _path, text = self.compile_ok(
            ["--backend=jvm", "-c", "Hello.hs", "-o", "oracle.out"],
            "oracle.out",
        )
        content, epoch_fp, key = expected_jvm_receipt()
        self.assertEqual(
            text,
            content + f"cas-key: {key}\n" + f"cas-epoch: {epoch_fp}\n",
        )


class NegativeCompileTest(CompileBase):
    """Negative (-): refusals fail closed, no output file leaks."""

    def test_unknown_backend_refused(self) -> None:
        self.compile_bad(
            ["--backend=bogus", "-c", "Hello.hs", "-o", "neg1.out"],
            self.work / "neg1.out",
        )

    def test_empty_backend_refused(self) -> None:
        self.compile_bad(
            ["--backend=", "-c", "Hello.hs", "-o", "neg2.out"],
            self.work / "neg2.out",
        )

    def test_duplicate_backend_refused(self) -> None:
        self.compile_bad(
            [
                "--backend=jvm", "--backend=clr",
                "-c", "Hello.hs", "-o", "neg3.out",
            ],
            self.work / "neg3.out",
        )

    def test_missing_compile_flag_refused(self) -> None:
        self.compile_bad(
            ["--backend=jvm", "Hello.hs", "-o", "neg4.out"],
            self.work / "neg4.out",
            needle="-c",
        )

    def test_missing_output_refused(self) -> None:
        self.compile_bad(
            ["--backend=jvm", "-c", "Hello.hs"],
            self.work / "neg5.out",
            needle="-o",
        )

    def test_missing_source_file_refused(self) -> None:
        self.compile_bad(
            ["--backend=jvm", "-c", "Absent.hs", "-o", "neg6.out"],
            self.work / "neg6.out",
        )

    def test_non_hs_source_refused(self) -> None:
        self.compile_bad(
            ["--backend=jvm", "-c", "Notes.txt", "-o", "neg7.out"],
            self.work / "neg7.out",
        )

    def test_surplus_source_refused(self) -> None:
        self.compile_bad(
            [
                "--backend=jvm", "-c", "Hello.hs", "Other.hs",
                "-o", "neg8.out",
            ],
            self.work / "neg8.out",
        )

    def test_unknown_flag_refused(self) -> None:
        self.compile_bad(
            [
                "--backend=jvm", "-c", "Hello.hs", "-o", "neg9.out",
                "--frobnicate",
            ],
            self.work / "neg9.out",
        )

    def test_malformed_triple_refused(self) -> None:
        self.compile_bad(
            [
                "--backend=jvm", "--target=bogus",
                "-c", "Hello.hs", "-o", "neg10.out",
            ],
            self.work / "neg10.out",
        )

    def test_unsupported_arch_refused(self) -> None:
        self.compile_bad(
            [
                "--backend=llvm", "--target=riscv64-unknown-linux",
                "-c", "Hello.hs", "-o", "neg11.out",
            ],
            self.work / "neg11.out",
        )

    def test_ncg_foreign_triple_refused(self) -> None:
        self.compile_bad(
            [
                "--backend=ncg", "--target=x86_64-pc-windows",
                "-c", "Hello.hs", "-o", "neg12.out",
            ],
            self.work / "neg12.out",
        )

    def test_frontend_refusal_fails_closed(self) -> None:
        self.compile_bad(
            ["--backend=jvm", "-c", "Bad.hs", "-o", "neg13.out"],
            self.work / "neg13.out",
            needle="desugar",
        )

    def test_unwritable_output_refused(self) -> None:
        proc = run_binary(
            [
                "--backend=jvm", "-c", "Hello.hs",
                "-o", "no-such-dir-xyz/out.bin",
            ],
            self.work,
        )
        stage2_or_skip(self)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertNotEqual(proc.stderr, b"")


class PassthroughRegressionTest(CompileBase):
    """Regression: pre-existing surfaces keep their exact meanings."""

    def test_plain_compile_still_forwards(self) -> None:
        stage2_or_skip(self)
        proc = run_binary(["-c", "Hello.hs"], self.work)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"Haskell driver", proc.stderr)

    def test_compile_inproc_still_serves_in_process(self) -> None:
        stage2_or_skip(self)
        proc = run_binary(["--compile-inproc", "Hello.hs"], self.work)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(b"mstg-module: Hello", proc.stdout)

    def test_bare_backend_dispatch_still_renders(self) -> None:
        stage2_or_skip(self)
        proc = run_binary(["--backend", "jvm"], self.work)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotEqual(proc.stdout, b"")

    def test_no_python_or_ghcd_spelling_on_compile_path(self) -> None:
        text = CLI_SRC.read_text(encoding="utf-8")
        serve_region = text.split("serveBackendCompile ::", 1)[1]
        # The serving path must not forward or shell out; success with
        # no driver available (positive legs) is the behavioral proof,
        # this leg pins the source-level absence of forwarding calls.
        self.assertNotIn("forwardToGhc", serve_region)
        self.assertNotIn("rawSystem", serve_region)


if __name__ == "__main__":
    unittest.main()



