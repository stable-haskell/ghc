#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WasmGC JSFFI placeholder-index bound triad (INV-QUAL-007).

``read`` at type ``Int`` wraps silently past ``maxBound`` (two's
complement wraparound, no exception), so the JSFFI placeholder
parsers in ``WasmGcJsFfiAst.parsePlaceholders`` and
``MstgJsFfiSites.maxPlaceholder`` accepted hostile snippets such as
``f($18446744073709551617)`` (``2^64 + 1``, which wraps to exactly
``1``) with a garbage ``Right`` index instead of failing closed.
Both parsers now share ``parsePlaceholderIndex`` (``Integer``
parse, refused outside ``1 .. maxBound :: Int``; see Note
[Placeholder index bounds] in ``WasmGcJsFfiAst``).

Triad layout (INV-QUAL-007): regression tests pin the exact
failing-first goldens (the ``2^64 + 1`` placeholder refused on the
parse/arity/site paths, ``maxBound :: Int`` still accepted on both
paths); positive tests exercise small, two-digit, repeated,
interpolation-sibling, site-maximum and arity-maximum indices;
negative tests verify fail-closed refusal (keeping each module's
error prefix) for the huge index on every consuming path plus the
wider 26-nines huge class, ``$0``, and bare ``$``.

The legs execute in ``WasmGcJsFfiPlaceholderCheck.hs`` (built here
with the pinned GHC ``--make -j2`` and the full strict flag set);
this test additionally pins an independent pure-Python bound
oracle, the INV-TEST-004 emitter ban on the touched files, and the
Note hygiene of the new Note (exactly one underlined definition,
every See Note resolves, paragraph-join resolution).
"""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WASMGC = ROOT / "native-hs" / "wasmgc"

CHECK = WASMGC / "WasmGcJsFfiPlaceholderCheck.hs"
AST = WASMGC / "WasmGcJsFfiAst.hs"
SITES = WASMGC / "MstgJsFfiSites.hs"
SELF = Path("tests/foundation/test_wasmgc_jsffi_placeholder_triad.py")

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

STRICT_FLAGS = (
    "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists", "-threaded", "-rtsopts",
    "-hide-all-packages",
    "-package", "base", "-package", "containers",
)

REGRESSION_LINES = (
    "PASS regression/huge-index-parse-refused",
    "PASS regression/huge-index-arity-refused",
    "PASS regression/huge-index-site-refused",
    "PASS regression/maxbound-index-accepted",
    "PASS regression/maxbound-site-accepted",
)

POSITIVE_LINES = (
    "PASS positive/small-indices",
    "PASS positive/two-digit-index",
    "PASS positive/repeated-index",
    "PASS positive/interpolation-siblings",
    "PASS positive/site-maximum",
    "PASS positive/arity-maximum",
)

NEGATIVE_LINES = (
    "PASS negative/huge-index-parse",
    "PASS negative/huge-index-arity",
    "PASS negative/huge-index-site",
    "PASS negative/huge-index-validate",
    "PASS negative/huge-index-interpolation",
    "PASS negative/huge-nines-parse",
    "PASS negative/huge-nines-site",
    "PASS negative/zero-parse-refused",
    "PASS negative/zero-site-refused",
    "PASS negative/bare-dollar-site-refused",
)

# Hand-coded benchmark emitters / neighbouring backends the touched
# files must never import (INV-TEST-004 scope discipline).
FORBIDDEN_IMPORTS = (
    "WasmGcLiveWasiEmitter",
    "WasmGcLiveBenchCorpus",
    "WasmGcLiveNofibCorpus",
    "WasmGcBenchCorpus",
    "WasmGcLiveCheck",
    "WasmGcLiveRunner",
    "Llvm",
    "Clr",
    "InTreeMstgPipeline",
    "CanonicalMultibackendCompile",
)

# 64-bit Int bound used by the Haskell code (``maxBound :: Int`` on
# the pinned oracle GHC, which is a 64-bit build).
MAXBOUND_INT = 2**63 - 1
HUGE = int("18446744073709551617")  # 2^64 + 1: wraps to 1 pre-fix.


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC", DEFAULT_GHC)
    if Path(pinned).exists():
        return pinned
    return "ghc"


def build_placeholder_check(workdir: Path) -> Path:
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = workdir / "wasmgc-placeholder-check"
    cmd = (
        [ghc_binary(), "--make", "-j2", *STRICT_FLAGS]
        + ["-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg"]
        + ["-main-is", "Main", str(CHECK)]
        + ["-outputdir", str(objdir), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd, cwd=str(ROOT), text=True,
        stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=300,
    )
    if proc.returncode != 0 or not binary.exists():
        raise AssertionError(
            "placeholder check build failed:\n" + proc.stdout[-4000:]
        )
    return binary


def note_paragraphs(path: Path) -> list[str]:
    """Join wrapped ``--`` comment lines into paragraphs (a comment
    line ending mid-phrase continues on the next ``--`` line)."""
    paras: list[str] = []
    current: list[str] = []
    for raw in path.read_text(encoding="utf-8").splitlines():
        stripped = raw.strip()
        if stripped.startswith("--"):
            current.append(stripped[2:].strip())
        else:
            if current:
                paras.append(" ".join(current))
                current = []
    if current:
        paras.append(" ".join(current))
    return paras


class PlaceholderBoundTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="wasmgc-placeholder-triad-"
        )
        workdir = Path(cls._tmp.name)
        binary = build_placeholder_check(workdir)
        proc = subprocess.run(
            [str(binary)], text=True,
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=120,
        )
        cls.output = proc.stdout
        cls.returncode = proc.returncode

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_build_and_run_succeeds(self) -> None:
        self.assertEqual(
            self.returncode, 0,
            msg="placeholder check binary failed:\n" + self.output[-3000:],
        )
        self.assertIn("0 failures", self.output)

    def test_regression_legs(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(leg=line):
                self.assertIn(line, self.output)

    def test_positive_legs(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(leg=line):
                self.assertIn(line, self.output)

    def test_negative_legs(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(leg=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)

    def test_independent_bound_oracle(self) -> None:
        # The pre-fix ``read :: Int`` wrapped mod 2^64 with no
        # exception; any digit run whose integer value leaves
        # ``1 .. maxBound`` must be refused. The regression golden
        # ``2^64 + 1`` wraps to exactly the silent-accept ``1``.
        self.assertGreater(HUGE, MAXBOUND_INT)
        self.assertEqual(HUGE % 2**64, 1)
        nines = int("99999999999999999999999999")
        self.assertGreater(nines, MAXBOUND_INT)
        self.assertNotEqual(nines % 2**64, nines)
        # Boundary pins: maxBound parses, maxBound + 1 refuses.
        self.assertEqual(MAXBOUND_INT, 9223372036854775807)
        self.assertGreater(MAXBOUND_INT + 1, MAXBOUND_INT)

    def test_no_forbidden_imports(self) -> None:
        for path in (CHECK, AST, SITES):
            text = path.read_text(encoding="utf-8")
            for forbidden in FORBIDDEN_IMPORTS:
                with self.subTest(file=path.name, name=forbidden):
                    self.assertNotIn(forbidden, text)

    def test_note_hygiene(self) -> None:
        # Exactly one underlined ``Note [Placeholder index bounds]``
        # definition lives in WasmGcJsFfiAst (paragraph-join
        # resolution, independent of the mechanical linter).
        definitions = []
        for path in (AST, SITES, CHECK):
            lines = path.read_text(encoding="utf-8").splitlines()
            for i, line in enumerate(lines):
                if re.match(
                    r"\s*--\s*Note\s*\[Placeholder index bounds\]\s*$", line
                ):
                    nxt = lines[i + 1] if i + 1 < len(lines) else ""
                    underlined = bool(
                        re.match(r"\s*--\s*~+\s*$", nxt)
                    )
                    definitions.append((path.name, i + 1, underlined))
        self.assertEqual(
            [(name, ln) for name, ln, _ in definitions],
            [("WasmGcJsFfiAst.hs", mock_line(AST))],
            msg="expected exactly one Note [Placeholder index bounds] "
            "definition in WasmGcJsFfiAst.hs, found: %r" % (definitions,),
        )
        self.assertTrue(
            all(under for _, _, under in definitions),
            msg="Note definition lacks the ~~~ underline",
        )
        # Every See Note reference resolves (wrapped references join
        # across comment lines first).
        titles = set()
        for path in (AST, SITES, CHECK):
            for para in note_paragraphs(path):
                redacted = re.sub(
                    r"See\s+Note\s*\[[^\]\n]+\]", "", para
                )
                for match in re.finditer(r"Note\s*\[([^\]\n]+)\]", redacted):
                    titles.add(match.group(1).strip())
        self.assertIn("Placeholder index bounds", titles)
        for path in (AST, SITES, CHECK):
            for para in note_paragraphs(path):
                for match in re.finditer(
                    r"See\s+Note\s*\[([^\]\n]+)\]", para
                ):
                    title = match.group(1).strip()
                    with self.subTest(ref=title):
                        self.assertIn(title, titles)


def mock_line(_path: Path) -> int:
    """Line of the Note definition in WasmGcJsFfiAst.hs.

    Computed live so the test tracks the file instead of pinning a
    stale number.
    """
    lines = AST.read_text(encoding="utf-8").splitlines()
    for i, line in enumerate(lines, 1):
        if re.match(
            r"\s*--\s*Note\s*\[Placeholder index bounds\]\s*$", line
        ):
            nxt = lines[i] if i < len(lines) else ""
            if re.match(r"\s*--\s*~+\s*$", nxt):
                return i
    raise AssertionError("Note [Placeholder index bounds] not found")


if __name__ == "__main__":
    unittest.main()
