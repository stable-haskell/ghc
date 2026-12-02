# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the bench-suite -Wall -Werror/partial audit remedies.

Scope: every ``benchmarks/suite/tier*/*/Main.hs`` except
``tier2/bignum-arith-show`` (modified on master, out of lane scope).

Defects (all reproduced locally with the campaign-native compile shape
``ghc -O1 -rtsopts -Wall -Werror`` plus the exact ``-i`` roots from
``run_native_vs_jvm_bench.harness_include_dirs``):

* ``addr-scan-copy`` failed ``-Werror``: the ``prepare`` lets shadowed the
  ``where``-clause bindings (``-Wname-shadowing``) and left ``bytes``
  unused (``-Wunused-local-binds``).
* ``bytearray-compare-copy`` / ``carry-overflow`` / ``atomic-primops-cas``
  imported ``GHC.Int (Int (I#))`` (and ``GHC.Word (Word (W#))``) already
  re-exported by ``GHC.Exts`` (``-Wunused-imports``); ``exception`` /
  ``mvar`` / ``stm`` / ``thread-ring`` carried unused ``Control.Monad``
  names.
* ``integer-divmod`` bound ``span``, shadowing ``Prelude.span``.
* ``word-bitops`` used partial ``tail`` and ``thread-ring`` used partial
  ``head`` on a param-sized list (``-Wx-partial``); ``--threads=0``
  additionally crashed with ``Prelude.head: empty list`` instead of a
  named fail-closed error.
* Every other family parsed numeric params with ``maybe def read
  (lookup ...)``: ``read`` needs the ``ReadP`` machine, which the
  portable backend surface (see ``BenchmarkHarness``) does not provide.
  Kernels must use ``parseParam`` (``parseDec``), which agrees with
  ``read`` on all valid runner argv (plain non-negative decimals).

Fix: minimal warning/partial remedies plus the systematic
``read`` -> ``parseParam`` migration. No kernel algorithm changed; the
canonical ``.hs`` files stay shared by native and JVM pipelines
(INV-TEST-004). Verified byte-identical stdout/checksum on 37 small
canaries (all variants/subvariants) before vs after the fix.

INV-QUAL-007 triad mapping (all legs in this module):

* regression: source-shape pins that fail on the pre-fix tree (no
  ``read``-on-params, no flagged partial/import/shadow sites, the
  ``thread-ring`` guard text present) plus the live ``--threads=0``
  leg, whose ``threads must be >= 1`` stderr fails on the pre-fix
  ``Prelude.head`` crash.
* positive (+): the full ``-Wall -Werror`` build of every in-scope
  ``Main.hs`` passes; small canaries exit 0 with result/checksum lines
  and repeat byte-identically.
* negative (-): malformed numeric params (``--starts=abc``,
  ``--words=12x``) and ``--threads=0`` fail closed: nonzero exit,
  zero result/checksum lines on stdout, bounded time, no hang.
"""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SUITE = ROOT / "benchmarks" / "suite"
HARNESS = ROOT / "benchmarks" / "harness"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import run_native_vs_jvm_bench as runner  # noqa: E402

EXCLUDED_IDS = frozenset({"bignum-arith-show"})
WALL_WERROR_FLAGS = ["-O1", "-rtsopts", "-Wall", "-Werror"]
BUILD_TIMEOUT_S = 240.0
RUN_TIMEOUT_S = 120.0

# (family id, extra argv for the small canary runs below)
CANARY_PARAMS: dict[str, list[str]] = {
    "collatz": ["--starts=100"],
    "addr-scan-copy": ["--bytes=4096", "--rounds=2"],
    "word-bitops": ["--words=1000", "--variant=direct"],
    "thread-ring": ["--threads=4", "--hops=1000"],
}


def in_scope_mains() -> list[tuple[str, Path]]:
    """(family id, Main.hs) for every tier*/*/Main.hs except exclusions."""
    found: list[tuple[str, Path]] = []
    for main in sorted(SUITE.glob("tier*/*/Main.hs")):
        family = main.parent.name
        if family in EXCLUDED_IDS:
            continue
        found.append((family, main))
    return found


def resolve_ghc() -> str:
    """Native GHC for the audit build: PATH, PINNED_GHC, then pinned Nix."""
    for candidate in (os.environ.get("PINNED_GHC"), "ghc"):
        if candidate:
            found = shutil.which(candidate) if candidate == "ghc" else candidate
            if candidate != "ghc" and not Path(candidate).exists():
                continue
            if found:
                return found
    pinned = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if Path(pinned).exists():
        return pinned
    raise unittest.SkipTest("no native GHC available for the -Werror sweep")


def family_include_dirs(family: str) -> list[str]:
    """Exact ``-i`` roots the campaign runner uses for this family."""
    return [f"-i{inc}" for inc in runner.harness_include_dirs({"id": family})]


class BenchSuiteWallWerrorTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = resolve_ghc()
        cls.cells = in_scope_mains()
        if not cls.cells:
            raise unittest.SkipTest("no in-scope bench Main.hs files found")
        cls.tmp = tempfile.TemporaryDirectory(prefix="bench-wall-werror-")
        cls.bindir = Path(cls.tmp.name) / "bin"
        cls.bindir.mkdir(parents=True, exist_ok=True)
        cls.objdir = Path(cls.tmp.name) / "obj"
        cls.objdir.mkdir(parents=True, exist_ok=True)
        cls.binaries: dict[str, Path] = {}
        cls.build_failures: dict[str, str] = {}
        cls.skipped_cells: dict[str, str] = {}
        for family, main in cls.cells:
            include_dirs = family_include_dirs(family)
            missing = [
                inc for inc in include_dirs if not Path(inc[2:]).is_dir()
            ]
            if missing:
                # Environmental: the campaign -i root is absent from this
                # (sparse) checkout. Skipped, never counted as a pass.
                cls.skipped_cells[family] = (
                    "missing include root(s): " + ", ".join(missing)
                )
                continue
            out = cls.bindir / family
            argv = (
                [cls.ghc, "--make", "-j2", *WALL_WERROR_FLAGS]
                + include_dirs
                + [
                    "-outputdir",
                    str(cls.objdir / family),
                    "-o",
                    str(out),
                    str(main),
                ]
                + [str(c) for c in sorted(main.parent.glob("*.c"))]
            )
            try:
                proc = subprocess.run(
                    argv,
                    cwd=str(ROOT),
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    timeout=BUILD_TIMEOUT_S,
                    check=False,
                    text=True,
                )
            except subprocess.TimeoutExpired as exc:
                cls.build_failures[family] = f"build timed out: {exc}"
                continue
            if proc.returncode != 0:
                cls.build_failures[family] = proc.stderr[-2000:]
            else:
                cls.binaries[family] = out

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    # -- regression legs (fail on the pre-fix tree) --------------------

    def test_regression_no_read_on_params(self) -> None:
        """No ``maybe def read (lookup ...)`` numeric param parsing remains."""
        offenders = []
        for family, main in self.cells:
            text = main.read_text(encoding="utf-8")
            if re.search(r"maybe\s+\S.*\bread\b\s*\(\s*lookup", text):
                offenders.append(family)
        self.assertEqual(
            offenders, [], f"unguarded Prelude.read on params: {offenders}"
        )

    def test_regression_flagged_sites_repaired(self) -> None:
        """Each pre-fix -Werror/partial site now carries the repaired shape."""
        by_family = {family: main for family, main in self.cells}

        def text_of(family: str) -> str:
            return by_family[family].read_text(encoding="utf-8")

        addr = text_of("addr-scan-copy")
        self.assertNotIn(">>= \\c -> pure c", addr)
        self.assertNotRegex(addr, r"(?m)^\s+let bytes = paramBytes")
        for family in (
            "bytearray-compare-copy",
            "carry-overflow",
            "atomic-primops-cas",
        ):
            self.assertNotIn("import GHC.Int", text_of(family), family)
        self.assertNotIn("import GHC.Word", text_of("carry-overflow"))
        self.assertNotIn(
            "import Control.Monad", text_of("exception-catch-unwind")
        )
        self.assertNotIn("import Control.Monad", text_of("mvar-pingpong"))
        self.assertNotIn("replicateM_", text_of("stm-contended-bank"))
        self.assertNotIn("replicateM_", text_of("thread-ring"))
        divmod = text_of("integer-divmod")
        self.assertNotRegex(divmod, r"(?m)^\s*span\s*=")
        self.assertIn("range = 2 * mag + 1", divmod)
        bitops = text_of("word-bitops")
        self.assertNotIn("tail (iterate", bitops)
        self.assertIn("drop 1 (iterate", bitops)
        ring = text_of("thread-ring")
        self.assertNotIn("head ring", ring)
        self.assertEqual(ring.count("threads must be >= 1"), 2)

    def test_regression_zero_threads_clean_error(self) -> None:
        """``--threads=0`` names the guard; pre-fix it crashed in head."""
        binary = self.binaries.get("thread-ring")
        self.assertIsNotNone(binary, "thread-ring must build warning-clean")
        assert binary is not None
        proc = subprocess.run(
            [
                str(binary),
                "--warmup=0",
                "--iterations=1",
                "--seed=1",
                "--threads=0",
                "--hops=10",
            ],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=RUN_TIMEOUT_S,
            check=False,
            text=True,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("threads must be >= 1", proc.stderr)
        self.assertNotIn("Prelude.head", proc.stderr)

    # -- positive legs ---------------------------------------------------

    def test_positive_wall_werror_build_all(self) -> None:
        """Every in-scope Main.hs builds under -O1 -rtsopts -Wall -Werror."""
        self.assertEqual(
            self.build_failures,
            {},
            "warning-clean builds failed: "
            + json.dumps(self.build_failures, indent=2)[:4000],
        )
        # Only a missing checkout include root may skip a cell (currently
        # just json-parse-render in sparse worktrees); skips are reported,
        # never silently counted as built.
        self.assertEqual(
            set(self.skipped_cells),
            set(dict(self.cells)) - set(self.binaries),
        )
        for family, reason in self.skipped_cells.items():
            self.assertEqual(family, "json-parse-render", reason)
            self.assertIn("missing include root", reason)
        self.assertEqual(
            len(self.binaries) + len(self.skipped_cells), len(self.cells)
        )

    def test_positive_canary_stdout_stable(self) -> None:
        """Small canaries exit 0 with result lines, repeat byte-identically."""
        for family, extra in CANARY_PARAMS.items():
            with self.subTest(family=family):
                binary = self.binaries.get(family)
                self.assertIsNotNone(binary, f"{family} must build")
                assert binary is not None
                argv = [
                    str(binary),
                    "--warmup=0",
                    "--iterations=2",
                    "--seed=1",
                    *extra,
                ]
                first = subprocess.run(
                    argv,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    timeout=RUN_TIMEOUT_S,
                    check=False,
                    text=True,
                )
                second = subprocess.run(
                    argv,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    timeout=RUN_TIMEOUT_S,
                    check=False,
                    text=True,
                )
                self.assertEqual(first.returncode, 0, first.stderr[-1000:])
                self.assertEqual(first.stdout, second.stdout)
                lines = first.stdout.splitlines()
                results = [ln for ln in lines if re.fullmatch(r"-?\d+ -?\d+", ln)]
                self.assertEqual(len(results), 2, first.stdout[-500:])
                self.assertTrue(
                    any(ln.startswith("checksum ") for ln in lines),
                    first.stdout[-500:],
                )

    # -- negative legs (fail closed, never hang) --------------------------

    def _assert_fails_closed(
        self, family: str, extra: list[str], *, needle: str
    ) -> None:
        binary = self.binaries.get(family)
        self.assertIsNotNone(binary, f"{family} must build")
        assert binary is not None
        try:
            proc = subprocess.run(
                [
                    str(binary),
                    "--warmup=0",
                    "--iterations=1",
                    "--seed=1",
                    *extra,
                ],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=RUN_TIMEOUT_S,
                check=False,
                text=True,
            )
        except subprocess.TimeoutExpired:
            self.fail(f"{family} {extra}: hung instead of failing closed")
            raise
        self.assertNotEqual(proc.returncode, 0, f"{family} {extra}")
        self.assertIn(needle, proc.stderr)
        for line in proc.stdout.splitlines():
            self.assertFalse(
                re.fullmatch(r"-?\d+ -?\d+", line) is not None,
                f"result line on stdout for refused input: {line!r}",
            )
            self.assertFalse(line.startswith("checksum "))

    def test_negative_malformed_param_fails_closed(self) -> None:
        """Non-digit numeric params exit nonzero with no result lines."""
        self._assert_fails_closed(
            "collatz", ["--starts=abc"], needle="non-digit"
        )

    def test_negative_migrated_family_malformed_fails_closed(self) -> None:
        """A migrated tier-2 param refuses trailing junk deterministically."""
        self._assert_fails_closed(
            "word-bitops", ["--words=12x"], needle="non-digit"
        )

    def test_negative_zero_threads_fails_closed_fast(self) -> None:
        """Degenerate ``--threads=0`` is refused, never run or hung."""
        self._assert_fails_closed(
            "thread-ring",
            ["--threads=0", "--hops=10"],
            needle="threads must be >= 1",
        )


if __name__ == "__main__":
    unittest.main()
