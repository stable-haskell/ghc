#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w222 driver capture/demo totality (Goal 0037 / INV-QUAL-004).

Owned paths only:

* ``native-hs/driver/CaptureCheck.hs``
* ``native-hs/driver/DemoHighlightsBuilder.hs``

Slice: eliminate every partial Prelude call (``head``, ``tail``,
``init``, ``last``, ``fromJust``, ``read``, ``!!``) and every bare
``foldl'`` in real code, replacing each with a safe total helper
(``listToMaybe``/``uncons``/``readMaybe``/safe indexing/explicit
pattern match), preserving existing comments/``Note [...]`` blocks
and exact semantics.

Audit outcome: neither owned file carries a partial call or a bare
fold in real code (the ``read``/``!!`` texts that remain live only
inside comments and emitted-driver string literals, which the scan
strips first). The strict compile did fail first, on exactly one
``-Widentities`` defect: ``threadWaitRead (fromIntegral readyR)``
(``fromIntegral :: Fd -> Fd``, droppable) in ``CaptureCheck.hs``.
The fix drops the identity conversion; semantics are byte-identical.

INV-QUAL-007 triad mapping:

* regression: the exact pre-fix line (``threadWaitRead
  (fromIntegral readyR)``) reintroduced into a temp copy fails the
  strict gate with a ``-Widentities`` error, while the working tree
  carries the fixed line and passes; the source scan pins the exact
  partial-operator absence.
* positive (+): valid boundary inputs across the repaired/audited
  path behave exactly as before -- ``jsonString``/``cbitsPlan``/
  ``sliceWorkDir`` goldens plus ``countDocs``/``verifyTarballPin``
  fail-closed values, all through a strict-built live probe.
* negative (-): empty/invalid boundary inputs fail closed
  deterministically -- empty driver text, empty cbits list, missing
  docs dir (``0``), unreadable tarball (``Left``) -- exit code 0,
  no exceptions, no partial crashes.
* audit: the lint oracle reports zero ``partial`` findings on both
  owned files, the four ``See Note [B3 ...]`` references are
  preserved, and zero ``.hi``/``.o`` artefacts leak under
  ``native-hs/``.

The gate compiles both owned files with the exact task flag set
(``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints``)
on GHC 9.8.4 (when present in ``/nix/store``) and GHC 9.14, with
``-outputdir``/``-hidir``/``-odir`` inside a tempdir.
"""

from __future__ import annotations

import glob as _glob
import json
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
JSTG = ROOT / "native-hs" / "jstg"
CHECK = DRIVER / "CaptureCheck.hs"
BUILDER = DRIVER / "DemoHighlightsBuilder.hs"
LINT = ROOT / "scripts" / "lint_ghc_quality.py"

OWNED = (CHECK, BUILDER)

STRICT_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
)

# Partial Prelude uses: head/tail/init/last/fromJust, bare read, (!!).
PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
    r"!!"
)

# Bare (unqualified) strict left folds; the slice's lazy `foldl`
# accumulators are total and out of scope, so only `foldl'` fails.
BARE_FOLDL = re.compile(r"(?<![\w'.])foldl'(?![\w'])")

# The exact pre-fix defect line and its total replacement.
PREFIX_LINE = "threadWaitRead (fromIntegral readyR)"
FIXED_LINE = "threadWaitRead readyR"


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _versioned_ghc(prefix: str) -> str | None:
    """First ``/nix/store`` (or PATH) ghc reporting ``prefix``, else None."""
    candidates: list[str] = []
    path_ghc = shutil.which("ghc")
    if path_ghc is not None:
        candidates.append(path_ghc)
    candidates.extend(
        sorted(_glob.glob("/nix/store/*ghc*/bin/ghc"))
        + sorted(_glob.glob("/nix/store/*ghc-jvm-native-oracle-*/bin/ghc"))
    )
    seen: set[str] = set()
    for cand in candidates:
        if cand in seen:
            continue
        seen.add(cand)
        try:
            proc = subprocess.run(
                [cand, "--numeric-version"],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=60,
            )
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and proc.stdout.decode().strip().startswith(
            prefix
        ):
            return cand
    return None


def _ghc984() -> str | None:
    return _versioned_ghc("9.8.4")


def _ghc914() -> str | None:
    return _versioned_ghc("9.14")


def _strict_compile(ghc: str, tmp: Path, sources: list[Path]) -> subprocess.CompletedProcess[str]:
    """Strict ``-fno-code`` gate over the owned files; tempdir outputs."""
    cmd = [
        ghc,
        "--make",
        "-fno-code",
        *STRICT_FLAGS,
        "-outputdir",
        str(tmp),
        "-hidir",
        str(tmp),
        "-odir",
        str(tmp),
        "-i" + str(DRIVER),
        "-i" + str(JSTG),
        *[str(s) for s in sources],
    ]
    return subprocess.run(
        cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=280,
        cwd=str(ROOT),
        text=True,
    )


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _on_linux() -> bool:
    return sys.platform.startswith("linux")


PROBE_BUILDER_HS = r"""module Main (main) where

import DemoHighlightsBuilder
import DemoHighlightsCatalog

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

probeSpec :: SliceSpec
probeSpec = SliceSpec
  { ssName = "probe-slice"
  , ssApp = AppPandoc
  , ssUnitId = "probe-1.0"
  , ssDriver = ""
  , ssSrcDirs = []
  , ssTargets = []
  , ssFlags = []
  , ssNativePkgs = []
  , ssBootPkgs = []
  , ssGenModules = []
  }

isLeft :: Either String Integer -> Bool
isLeft (Left _) = True
isLeft _ = False

main :: IO ()
main = do
  -- positive: valid boundary goldens across the audited path
  check "jsonString-empty" (jsonString "" == "\"\"")
  check "jsonString-quote" (jsonString "a\"b" == "\"a\\\"b\"")
  check "jsonString-backslash" (jsonString "a\\b" == "\"a\\\\b\"")
  check "jsonString-ctrl" (jsonString "a\x01" == "\"a\\u0001\"")
  check "jsonString-nul" (jsonString "\x00" == "\"\\u0000\"")
  check "jsonString-plain" (jsonString "ok" == "\"ok\"")
  check "cbitsPlan-basic"
    (cbitsPlan "foo.bar" ["a.c"]
      == ["cc -O2 -fPIC -shared -o libfoo-bar-CBITS.dylib a.c"])
  check "sliceWorkDir" (sliceWorkDir "/s" probeSpec == "/s/slices/probe-slice")
  check "driverFile" (driverFile == "Main.hs")
  check "driverEntry" (driverEntry == "Main.main")
  -- negative: empty/invalid boundaries fail closed, exit 0
  check "cbitsPlan-empty" (cbitsPlan "foo.bar" [] == [])
  missing <- countDocs "/nonexistent-w222-docs-dir"
  check "countDocs-missing" (missing == 0)
  pin <- verifyTarballPin "/nonexistent-w222-tarball.tgz" "deadbeef"
  check "verifyTarballPin-missing" (isLeft pin)
"""

EXPECTED_BUILDER_LINES = [
    "jsonString-empty=OK",
    "jsonString-quote=OK",
    "jsonString-backslash=OK",
    "jsonString-ctrl=OK",
    "jsonString-nul=OK",
    "jsonString-plain=OK",
    "cbitsPlan-basic=OK",
    "sliceWorkDir=OK",
    "driverFile=OK",
    "driverEntry=OK",
    "cbitsPlan-empty=OK",
    "countDocs-missing=OK",
    "verifyTarballPin-missing=OK",
]


def _build_and_run(tmp: Path, name: str, src: str) -> list[str]:
    """Compile a probe strict-clean (tempdir outputs) and run it."""
    ghc = _ghc914()
    if ghc is None:
        raise unittest.SkipTest("no GHC 9.14 available for probe build")
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    binary = tmp / name
    cmd = [
        ghc,
        "--make",
        "-O1",
        *STRICT_FLAGS,
        "-outputdir",
        str(tmp),
        "-hidir",
        str(tmp),
        "-odir",
        str(tmp),
        "-i" + str(DRIVER),
        "-i" + str(JSTG),
    ]
    if _on_linux():
        cmd.append("-optl-lcrypto")
    cmd += [str(probe), "-o", str(binary)]
    proc = subprocess.run(
        cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=280,
        cwd=str(ROOT),
        text=True,
    )
    if proc.returncode != 0:
        raise AssertionError(
            "probe %s failed to build strict-clean:\n%s"
            % (name, proc.stderr[-4000:])
        )
    run = subprocess.run(
        [str(binary)],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
        text=True,
    )
    if run.returncode != 0:
        raise AssertionError(
            "probe %s exited %d (exception, not a refusal):\n%s"
            % (name, run.returncode, run.stderr[-2000:])
        )
    return run.stdout.splitlines()


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        for path in OWNED:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in (
            (CHECK, "Main"),
            (BUILDER, "DemoHighlightsBuilder"),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))

    def test_note_references_preserved(self) -> None:
        text = BUILDER.read_text(encoding="utf-8")
        self.assertEqual(
            text.count("See Note [B3 Native Driver Remaining Perf]"),
            4,
            "existing Note references must be preserved",
        )


class SourceAudit(unittest.TestCase):
    def test_zero_partial_uses(self) -> None:
        for path in OWNED:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [], "partial Prelude call in " + path.name
            )

    def test_no_bare_folds(self) -> None:
        for path in OWNED:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                BARE_FOLDL.findall(clean), [], "bare fold in " + path.name
            )

    def test_lint_oracle_zero_partials(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w222-lint-") as tmp:
            out = Path(tmp) / "lint.json"
            proc = subprocess.run(
                [sys.executable, str(LINT), "--json", str(out), *[str(p) for p in OWNED]],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=180,
                cwd=str(ROOT),
                text=True,
            )
            self.assertEqual(proc.returncode, 0, "lint oracle failed: " + proc.stderr[-2000:])
            payload = json.loads(out.read_text(encoding="utf-8"))
        partials = [f for f in payload["findings"] if f["rule"] == "partial"]
        self.assertEqual(partials, [])


class RegressionIdentitiesDefect(unittest.TestCase):
    def test_working_tree_carries_fixed_line(self) -> None:
        text = CHECK.read_text(encoding="utf-8")
        self.assertIn(FIXED_LINE, text)
        self.assertNotIn(PREFIX_LINE, text)

    def test_pre_fix_line_fails_strict_gate(self) -> None:
        """Failing-first reproducer: the exact pre-fix identity
        ``fromIntegral`` fails ``-Widentities`` under the task flags."""
        ghc = _ghc914()
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.14 available")
        with tempfile.TemporaryDirectory(prefix="w222-regress-") as raw:
            tmp = Path(raw)
            srcdir = tmp / "src"
            srcdir.mkdir()
            buggy = srcdir / "Main.hs"
            src = CHECK.read_text(encoding="utf-8")
            self.assertIn(FIXED_LINE, src)
            buggy.write_text(src.replace(FIXED_LINE, PREFIX_LINE), encoding="utf-8")
            self.assertNotIn(FIXED_LINE, buggy.read_text(encoding="utf-8"))
            proc = _strict_compile(ghc, tmp, [buggy])
        self.assertNotEqual(
            proc.returncode, 0, "pre-fix line unexpectedly passes the strict gate"
        )
        self.assertIn("identities", proc.stderr.lower())


class StrictCompile(unittest.TestCase):
    def test_strict_clean_ghc914(self) -> None:
        ghc = _ghc914()
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.14 available")
        with tempfile.TemporaryDirectory(prefix="w222-strict914-") as raw:
            proc = _strict_compile(ghc, Path(raw), list(OWNED))
        self.assertEqual(
            proc.returncode, 0, "strict compile failed on GHC 9.14:\n" + proc.stderr[-4000:]
        )

    def test_strict_clean_ghc984(self) -> None:
        ghc = _ghc984()
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.8.4 in /nix/store")
        with tempfile.TemporaryDirectory(prefix="w222-strict984-") as raw:
            proc = _strict_compile(ghc, Path(raw), list(OWNED))
        self.assertEqual(
            proc.returncode, 0, "strict compile failed on GHC 9.8.4:\n" + proc.stderr[-4000:]
        )


class LiveProbes(unittest.TestCase):
    def test_builder_goldens_and_refusals(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w222-probe-") as raw:
            lines = _build_and_run(Path(raw), "ProbeBuilder", PROBE_BUILDER_HS)
        self.assertEqual(lines, EXPECTED_BUILDER_LINES, "builder probe output drift")


class ArtifactsClean(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()
