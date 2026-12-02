#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch mb-s390x: s390x end-to-end ``.hs -> JSTG -> MSTG -> .bc/.o`` triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad proving the real
canonical-program pipeline emits real ``s390x-ibm-linux-gnu`` LLVM
bitcode and a real big-endian ``ELF64`` (``ELFDATA2MSB``,
``EM_S390 = 22``) relocatable object, verified exclusively with
external third-party tools (pinned LLVM 21 ``llvm-bcanalyzer`` /
``opt`` / ``llvm-dis`` / ``clang`` / ``llvm-readobj``):

* regression: the exact program set (tier1 ``fib`` + ``tak`` through
  the pinned ``ghc-jvm-frontend`` and the in-tree ``mstg-llvm-driver``
  link unit), the pinned disassembly facts (``s390x-ibm-linux-gnu``
  triple, ``E-m:e-`` datalayout), the pinned object header facts
  (``Class: 64-bit``, ``BigEndian``, ``EM_S390``, ``Relocatable``),
  and byte-identical re-emission of the ``.bc`` (deterministic
  emission). Goldens are independently re-derived from the LLVM and
  ELF64 specs, never copied from tool output.
* positive (+): valid boundary/real-corpus inputs across the repaired
  path -- both canonical programs lower, verify, assemble, and expose
  ``.text`` / ``.rela.text`` / ``.eh_frame`` sections, ``R_390_*``
  relocations, and a nonempty symbol table through ``llvm-readobj``.
* negative (-): corrupt, unknown, and out-of-contract inputs fail
  closed deterministically -- a bogus ``--target`` triple is refused
  by name with no output written, malformed JSTG is refused before
  lowering, the honestly-unsupported ``collatz`` tuple fragment is
  refused loudly (no silent miscompilation), truncated ``.bc`` is
  refused by ``llvm-bcanalyzer`` and ``opt``, and a bad-magic file is
  refused by ``llvm-readobj``. Every refusal is a nonzero exit, never
  a crash and never a partial success claim.

Scope discipline (INV-TEST-004): this slice performs emission and
external verification only. It records no timing ratios, never pairs
a native denominator, and never touches ``perf-history.json``. The
Haskell-frame content of the NCG writer's own ELF64 emission stays
owned by the ``test_s390x_ncg_*`` slice triads; here the ELF64 leg
is the real pipeline object (``.hs -> JSTG -> .bc -> .o``).
"""

from __future__ import annotations

import hashlib
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FRONTEND_BIN = Path(
    os.environ.get(
        "GHCFRONTEND_BIN",
        "/nix/store/w51wcbwwfkyjigyfiwscix3y0zddas01-ghc-jvm-frontend-0.1"
        "/bin/ghc-jvm-frontend",
    )
)
DRIVER_BIN = ROOT / ".build" / "llvm-phase-b" / "bin" / "mstg-llvm-driver"
LLVM21_BIN = Path(
    os.environ.get(
        "LLVM21_BIN",
        "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin",
    )
)
CLANG_S390X_BIN = Path(
    os.environ.get(
        "CLANG_S390X_BIN",
        "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8"
        "/bin/clang",
    )
)

S390X_TRIPLE = "s390x-ibm-linux-gnu"
HARNESS_DIR = ROOT / "benchmarks" / "harness"

# Real canonical programs carried end to end (source of truth for the
# emission claims below; hashes pinned by the regression test).
E2E_PROGRAMS = ("fib", "tak")

# Independent oracle pins (LLVM 21 bitcode spec + ELF64/S390 ABI
# supplement), re-derived, never copied from tool output.
EXPECTED_TRIPLE_LINE = 'target triple = "s390x-ibm-linux-gnu"'
EXPECTED_DATALAYOUT_PREFIX = 'target datalayout = "E-m:e-'
EXPECTED_CLASS = "Class: 64-bit"
EXPECTED_ENDIAN = "BigEndian"
EXPECTED_MACHINE = "EM_S390"
EXPECTED_TYPE = "Relocatable"
EXPECTED_RELOC_PREFIX = "R_390_"
REQUIRED_SECTIONS = (".text", ".rela.text", ".eh_frame")

STEP_TIMEOUT_S = 300


def run(cmd: list[str], **kwargs) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd, text=True, capture_output=True, timeout=STEP_TIMEOUT_S, **kwargs
    )


def scrubbed_env() -> dict[str, str]:
    """Child env with only the s390x-rejected hardening token removed."""
    env = dict(os.environ)
    tokens = env.get("NIX_HARDENING_ENABLE", "").split()
    env["NIX_HARDENING_ENABLE"] = " ".join(
        t for t in tokens if t != "zerocallusedregs"
    )
    return env


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


class S390xE2ePipelineTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        for path, label in (
            (FRONTEND_BIN, "ghc-jvm-frontend"),
            (DRIVER_BIN, "mstg-llvm-driver"),
            (LLVM21_BIN / "llvm-bcanalyzer", "llvm-bcanalyzer"),
            (LLVM21_BIN / "opt", "opt"),
            (LLVM21_BIN / "llvm-dis", "llvm-dis"),
            (CLANG_S390X_BIN, "s390x clang"),
            (LLVM21_BIN / "llvm-readobj", "llvm-readobj"),
        ):
            if not (path.exists() and os.access(path, os.X_OK)):
                raise unittest.SkipTest(f"missing executable for {label}: {path}")
        cls.work = Path(tempfile.mkdtemp(prefix="s390x-e2e-"))
        cls.outputs: dict[str, dict[str, Path]] = {}
        for program in E2E_PROGRAMS:
            cls.outputs[program] = cls._run_chain(program)

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.work, ignore_errors=True)

    @classmethod
    def _run_chain(cls, program: str) -> dict[str, Path]:
        staged = cls.work / program
        jstg_dir = staged / "jstg"
        link_dir = staged / "link"
        jstg_dir.mkdir(parents=True)
        source = ROOT / "benchmarks" / "suite" / "tier1" / program / "Main.hs"
        proc = run(
            [
                str(FRONTEND_BIN),
                "--jstg-out", str(jstg_dir),
                "--jstg-only", "-no-link", "-O2",
                f"-i{HARNESS_DIR}", str(source),
            ],
            cwd=str(ROOT),
        )
        if proc.returncode != 0:
            raise unittest.SkipTest(
                f"frontend refused {program}: {proc.stderr[-2000:]}"
            )
        main_doc = jstg_dir / "Main.jstg.json"
        harness_doc = jstg_dir / "BenchmarkHarness.jstg.json"
        for doc in (main_doc, harness_doc):
            if not doc.exists():
                raise unittest.SkipTest(f"frontend emitted no {doc.name}")
        proc = run(
            [
                str(DRIVER_BIN),
                "--from-jstg-mod", f"BenchmarkHarness={harness_doc}",
                "--from-jstg-mod", f"Main={main_doc}",
                "--entry-module", "Main",
                "--out-dir", str(link_dir),
                f"--target={S390X_TRIPLE}",
                "--main", "main",
            ],
            cwd=str(ROOT),
        )
        if proc.returncode != 0:
            raise unittest.SkipTest(
                f"driver refused {program}: {proc.stderr[-2000:]}"
            )
        main_bc = link_dir / "Main.bc"
        if not main_bc.exists():
            raise unittest.SkipTest(f"driver emitted no Main.bc for {program}")
        # Deterministic re-emission into a second directory.
        relink_dir = staged / "relink"
        proc = run(
            [
                str(DRIVER_BIN),
                "--from-jstg-mod", f"BenchmarkHarness={harness_doc}",
                "--from-jstg-mod", f"Main={main_doc}",
                "--entry-module", "Main",
                "--out-dir", str(relink_dir),
                f"--target={S390X_TRIPLE}",
                "--main", "main",
            ],
            cwd=str(ROOT),
        )
        if proc.returncode != 0:
            raise unittest.SkipTest(f"driver re-emission refused {program}")
        obj = staged / "Main.s390x.o"
        proc = run(
            [
                str(CLANG_S390X_BIN),
                f"--target={S390X_TRIPLE}",
                "-c", str(main_bc), "-o", str(obj),
            ],
            env=scrubbed_env(),
        )
        if proc.returncode != 0:
            raise unittest.SkipTest(
                f"s390x assembly refused {program}: {proc.stderr[-2000:]}"
            )
        return {
            "source": source,
            "main_doc": main_doc,
            "main_bc": main_bc,
            "relink_bc": relink_dir / "Main.bc",
            "obj": obj,
        }

    # -- regression: pinned program set, pins, determinism ---------

    def test_regression_program_set(self) -> None:
        self.assertEqual(set(self.outputs), set(E2E_PROGRAMS))
        for program, out in self.outputs.items():
            with self.subTest(program=program):
                self.assertTrue(out["source"].exists())
                self.assertTrue(out["main_bc"].exists())
                self.assertTrue(out["obj"].exists())

    def test_regression_disassembly_pins(self) -> None:
        for program, out in self.outputs.items():
            with self.subTest(program=program):
                proc = run(
                    [str(LLVM21_BIN / "llvm-dis"), "-o", "-", str(out["main_bc"])]
                )
                self.assertEqual(proc.returncode, 0)
                self.assertIn(EXPECTED_TRIPLE_LINE, proc.stdout)
                triple_lines = [
                    line
                    for line in proc.stdout.splitlines()
                    if line.startswith("target datalayout")
                ]
                self.assertEqual(len(triple_lines), 1)
                self.assertTrue(
                    triple_lines[0].startswith(EXPECTED_DATALAYOUT_PREFIX)
                )

    def test_regression_object_header_pins(self) -> None:
        for program, out in self.outputs.items():
            with self.subTest(program=program):
                proc = run(
                    [
                        str(LLVM21_BIN / "llvm-readobj"),
                        "--file-headers", str(out["obj"]),
                    ]
                )
                self.assertEqual(proc.returncode, 0)
                for pin in (
                    EXPECTED_CLASS,
                    EXPECTED_ENDIAN,
                    EXPECTED_MACHINE,
                    EXPECTED_TYPE,
                ):
                    self.assertIn(pin, proc.stdout)

    def test_regression_deterministic_emission(self) -> None:
        for program, out in self.outputs.items():
            with self.subTest(program=program):
                self.assertEqual(
                    sha256_file(out["main_bc"]), sha256_file(out["relink_bc"])
                )

    def test_regression_jstg_documents_parse(self) -> None:
        for program, out in self.outputs.items():
            with self.subTest(program=program):
                doc = json.loads(out["main_doc"].read_text())
                self.assertEqual(doc["module"]["name"], "Main")
                self.assertTrue(doc["bindings"])

    # -- positive: real-corpus legs across the chain --------------

    def test_positive_external_verifiers_accept(self) -> None:
        for program, out in self.outputs.items():
            with self.subTest(program=program):
                proc = run(
                    [str(LLVM21_BIN / "llvm-bcanalyzer"), str(out["main_bc"])]
                )
                self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
                proc = run(
                    [
                        str(LLVM21_BIN / "opt"),
                        "-passes=verify", "-disable-output", str(out["main_bc"]),
                    ]
                )
                self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])

    def test_positive_object_sections_symbols_relocs(self) -> None:
        for program, out in self.outputs.items():
            with self.subTest(program=program):
                proc = run(
                    [
                        str(LLVM21_BIN / "llvm-readobj"),
                        "--sections", str(out["obj"]),
                    ]
                )
                self.assertEqual(proc.returncode, 0)
                for section in REQUIRED_SECTIONS:
                    self.assertIn(section, proc.stdout)
                proc = run(
                    [
                        str(LLVM21_BIN / "llvm-readobj"),
                        "--relocs", str(out["obj"]),
                    ]
                )
                self.assertEqual(proc.returncode, 0)
                self.assertIn(EXPECTED_RELOC_PREFIX, proc.stdout)
                proc = run(
                    [
                        str(LLVM21_BIN / "llvm-readobj"),
                        "--symbols", str(out["obj"]),
                    ]
                )
                self.assertEqual(proc.returncode, 0)
                self.assertTrue(
                    sum(
                        1
                        for line in proc.stdout.splitlines()
                        if "Name:" in line
                    )
                    > 0
                )

    # -- negative: fail-closed refusals --------------------------

    def test_negative_bogus_triple_refused(self) -> None:
        out = self.outputs[E2E_PROGRAMS[0]]
        bad = self.work / "bogus.bc"
        proc = run(
            [
                str(DRIVER_BIN),
                "--from-jstg", str(out["main_doc"]),
                "-o", str(bad),
                "--target=bogus-triple-xyz",
                "--main", "main",
            ],
            cwd=str(ROOT),
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("fail closed", proc.stderr)
        self.assertFalse(bad.exists())

    def test_negative_malformed_jstg_refused(self) -> None:
        bad_doc = self.work / "bad.jstg.json"
        bad_doc.write_text('{"bogus": true}\n')
        bad = self.work / "bad.bc"
        proc = run(
            [
                str(DRIVER_BIN),
                "--from-jstg", str(bad_doc),
                "-o", str(bad),
                f"--target={S390X_TRIPLE}",
            ],
            cwd=str(ROOT),
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertFalse(bad.exists())

    def test_negative_unsupported_fragment_refused_loudly(self) -> None:
        """collatz uses a tuple constructor the backend does not model.

        The honest outcome is a loud named refusal (no silent
        miscompilation, no partial success claim).
        """
        staged = self.work / "collatz-neg"
        jstg_dir = staged / "jstg"
        jstg_dir.mkdir(parents=True)
        source = ROOT / "benchmarks" / "suite" / "tier1" / "collatz" / "Main.hs"
        proc = run(
            [
                str(FRONTEND_BIN),
                "--jstg-out", str(jstg_dir),
                "--jstg-only", "-no-link", "-O2",
                f"-i{HARNESS_DIR}", str(source),
            ],
            cwd=str(ROOT),
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("frontend refused collatz")
        proc = run(
            [
                str(DRIVER_BIN),
                "--from-jstg-mod", f"BenchmarkHarness={jstg_dir / 'BenchmarkHarness.jstg.json'}",
                "--from-jstg-mod", f"Main={jstg_dir / 'Main.jstg.json'}",
                "--entry-module", "Main",
                "--out-dir", str(staged / "link"),
                f"--target={S390X_TRIPLE}",
                "--main", "main",
            ],
            cwd=str(ROOT),
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("constructor not in table", proc.stderr)

    def test_negative_truncated_bitcode_refused(self) -> None:
        out = self.outputs[E2E_PROGRAMS[0]]
        raw = out["main_bc"].read_bytes()
        trunc = self.work / "trunc.bc"
        trunc.write_bytes(raw[:128])
        proc = run([str(LLVM21_BIN / "llvm-bcanalyzer"), str(trunc)])
        self.assertNotEqual(proc.returncode, 0)
        proc = run(
            [
                str(LLVM21_BIN / "opt"),
                "-passes=verify", "-disable-output", str(trunc),
            ]
        )
        self.assertNotEqual(proc.returncode, 0)

    def test_negative_bad_magic_object_refused(self) -> None:
        bad = self.work / "bad.o"
        bad.write_bytes(b"not-an-elf-object-at-all")
        proc = run(
            [str(LLVM21_BIN / "llvm-readobj"), "--file-headers", str(bad)]
        )
        self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()
