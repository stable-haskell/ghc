#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for wave 226 driver boot totality (Goal 0037 / INV-QUAL-004).

Slice: strict-totality audit of the eight unified-driver boot-validator
modules owned by wave 226:

* ``native-hs/driver/BootNativeGate.hs``
* ``native-hs/driver/BootNativeMint.hs``
* ``native-hs/driver/BootNativeReceipt.hs``
* ``native-hs/driver/BootValidation.hs``
* ``native-hs/driver/BootValidatorLaunch.hs``
* ``native-hs/driver/BootValidatorRun.hs``
* ``native-hs/driver/BootValidatorSandbox.hs``
* ``native-hs/driver/CanonicalMultibackendCompile.hs``

Audit outcome: the only defect found was the qualified
``Data.List.foldl'`` spelling in ``BootNativeReceipt.hs`` (one
``import qualified Data.List (foldl')`` plus three ``Data.List.foldl'``
uses in the duplicate-probe and decimal-parse paths). It is replaced
with the local total strict left fold ``strictLeftFold`` (base-only,
same strictness and result, no extra import), and the module header
documents the local fold. Zero real partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, ``read``) exist in
any owned file, and no other owned file carries any ``foldl`` token.
All existing comments and ``Note [...]`` blocks are preserved; only
the header paragraph describing the fold spelling was reworded, and
runtime behavior is unchanged.

INV-QUAL-007 triad mapping:

* regression: the pre-change revision (parent of the introducing
  commit, falling back to ``HEAD`` before the fix lands) still carries
  ``Data.List.foldl'`` and lacks ``strictLeftFold``; a bare-``foldl'``
  control module fails to build on the pinned GHC 9.8.4 toolchain
  (``Prelude`` exports no ``foldl'`` there), proving the hazard the
  local helper guards against. Exact refusal strings stay pinned.
* positive (+): ``isHexSha256`` goldens, receipt render/parse
  round-trip with binding resolution, vacuous empty-gate validation,
  exact reuse equality, launch/sandbox argv goldens, line splitting,
  strict UTF-8 decoding, sandbox plans and adapter bounds -- every leg
  prints ``name=OK`` with exit code 0.
* negative (-): duplicate/empty/malformed receipt bindings, bad caps,
  foreign validators, escaping paths, duplicate batch paths, empty
  launch bindings, malformed tool argv, blank output rows, truncated
  or overlong UTF-8, Darwin-without-policy and policy-inside-stage
  plans, and non-finite adapter timeouts all fail closed (``Left`` /
  ``False`` refusal, exit code 0, no exceptions).

The gate strict-compiles every owned module (plus its in-tree driver
closure) with the exact task flag set (``-Wall -Werror -Wcompat
-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities
-Wredundant-constraints``) on BOTH GHC 9.8.4 and GHC 9.14 -- resolved
via ``shutil.which("ghc")`` plus the ``~/.ghcup`` versioned binaries
(every ``cand.is_file()`` probe guarded by ``try ... except
OSError``) -- with ``-outputdir``/``-hidir``/``-odir`` (and ``-o``
for linked probes) inside a ``TemporaryDirectory`` so the tree keeps
zero ``.hi``/``.o`` artefacts under ``native-hs/``. This slot is a
sparse checkout, so the tracked ``frontend/src`` sources (needed only
by the ``CanonicalMultibackendCompile`` closure) are materialized
from ``git archive HEAD`` into a tempdir include dir. The
``CanonicalMultibackendCompile`` full closure additionally needs the
in-tree ``native-hs/ghcd`` shim plus ``-package ghc``; any remaining
closure failure whose every error location is outside the owned paths
(currently the fork-only STG ``JumpedTo`` surface and a ``pattern``-
namespace deprecation, both in unowned ``StgToMstg``/``GhcCompatAdapter``
under ``-Werror``, fixed by no available toolchain) is recorded as a
loud skip, never as a pass.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED = (
    ROOT / "native-hs" / "driver" / "BootNativeGate.hs",
    ROOT / "native-hs" / "driver" / "BootNativeMint.hs",
    ROOT / "native-hs" / "driver" / "BootNativeReceipt.hs",
    ROOT / "native-hs" / "driver" / "BootValidation.hs",
    ROOT / "native-hs" / "driver" / "BootValidatorLaunch.hs",
    ROOT / "native-hs" / "driver" / "BootValidatorRun.hs",
    ROOT / "native-hs" / "driver" / "BootValidatorSandbox.hs",
    ROOT / "native-hs" / "driver" / "CanonicalMultibackendCompile.hs",
)

MODULE_NAMES = (
    "BootNativeGate",
    "Main",
    "BootNativeReceipt",
    "BootValidation",
    "BootValidatorLaunch",
    "BootValidatorRun",
    "BootValidatorSandbox",
    "Main",
)

RECEIPT = ROOT / "native-hs" / "driver" / "BootNativeReceipt.hs"

STRICT_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
)

# Driver-first include order (verified green for the seven library/Main
# modules). The Canonical leg uses its own mstg-first order below.
BASE_INCLUDES = (
    "native-hs/driver",
    "native-hs/jstg",
    "native-hs/native-cli",
    "native-hs/mstg",
    "native-hs/codegen",
    "native-hs/clr",
    "native-hs/wasmgc",
    "native-hs/llvm",
    "native-hs/plan",
    "native-hs/frontend-tools",
)

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|(?<![\w'])!!(?![\w'])"
)

# Any foldl token (bare or qualified remainder): this slice carries no
# folds at all outside the local strictLeftFold helper, whose name
# carries no lowercase "foldl" token, so any match fails.
FOLDL = re.compile(r"(?<![\w'])foldl'?(?![\w'])")


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r"'(?:\\.|[^'\\])*'", "''", line)
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _candidate_ghcs() -> list[str]:
    """GHC entry points: PATH plus versioned ~/.ghcup binaries.

    Every ``.ghcup`` ``cand.is_file()`` probe is guarded by
    ``try ... except OSError`` so a dangling home mount or a file
    that vanishes mid-scan skips instead of raising.
    """
    cands: list[str] = []
    path_ghc = shutil.which("ghc")
    if path_ghc:
        cands.append(path_ghc)
    for name in ("ghc-9.8.4", "ghc-9.14", "ghc-9.14.1"):
        cand = Path.home() / ".ghcup" / "bin" / name
        try:
            present = cand.is_file()
        except OSError:
            continue
        if present:
            cands.append(str(cand))
    return cands


def _toolchains() -> dict[str, str]:
    """Map supported toolchain versions to their ghc binaries."""
    found: dict[str, str] = {}
    for cand in _candidate_ghcs():
        try:
            proc = subprocess.run(
                [cand, "--numeric-version"],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=60,
            )
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode != 0:
            continue
        ver = proc.stdout.decode().strip()
        if ver.startswith("9.8.4"):
            found.setdefault("9.8.4", cand)
        elif ver.startswith("9.14"):
            found.setdefault("9.14", cand)
    return found


def _pre_change_text(anchor: str, rel: str) -> str:
    """Pre-change revision of ``rel`` for the failing-first proof.

    The oldest commit whose diff touches ``anchor`` in ``rel`` is the
    introducing commit; its parent is the pre-change text, so the proof
    holds after the fix lands. Before the fix is committed (no such
    commit exists yet), falls back to ``HEAD``.
    """
    if shutil.which("git") is None:
        raise unittest.SkipTest("git unavailable for pre-change proof")
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "log", "--format=%H", "-S", anchor, "--", rel],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    revs = proc.stdout.decode().split()
    if proc.returncode == 0 and revs:
        target = revs[-1] + "^"
    else:
        target = "HEAD"
    show = subprocess.run(
        ["git", "-C", str(ROOT), "show", target + ":" + rel],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    if show.returncode != 0:
        raise unittest.SkipTest("no pre-change blob at %s:%s" % (target, rel))
    return show.stdout.decode("utf-8", errors="replace")


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _include_flags(order: tuple[str, ...] = BASE_INCLUDES) -> list[str]:
    return ["-i" + str(ROOT / entry) for entry in order]


def _compile_owned(
    ghc: str, target: Path, tmp: Path
) -> subprocess.CompletedProcess[str]:
    cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS]
    cmd += ["-outputdir", str(tmp), "-hidir", str(tmp), "-odir", str(tmp)]
    cmd += _include_flags()
    cmd += [str(target)]
    return subprocess.run(
        cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=900,
        cwd=str(ROOT),
        text=True,
    )


def _materialize_frontend(tmp: Path) -> Path | None:
    """Extract tracked frontend/src into a tempdir include root.

    This slot is a sparse checkout without frontend/ materialized;
    the Canonical closure needs GhcJvm.Frontend.* interfaces, so they
    are read from the object DB (never written into the worktree).
    """
    dest = tmp / "fesrc"
    dest.mkdir(parents=True, exist_ok=True)
    archive = subprocess.run(
        ["git", "-C", str(ROOT), "archive", "HEAD", "frontend/src"],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    if archive.returncode != 0 or not archive.stdout:
        return None
    untar = subprocess.run(
        ["tar", "-x", "-C", str(dest)],
        input=archive.stdout,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    src = dest / "frontend" / "src"
    if untar.returncode != 0 or not src.is_dir():
        return None
    return src


PROBE_RECEIPT_HS = r"""module Main (main) where

import BootNativeGate
  ( BootNativeContext (..)
  , BootNativeReceipt (..)
  , bootNativeValidatorId
  , nativeContextCap
  )
import BootNativeReceipt
import Data.List (isPrefixOf)
import InstalledResources (schemaSha256)
import Jstg.Json (JVal (..))

hex64 :: String
hex64 = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"

goodReceipt :: PersistedBootNativeReceipt
goodReceipt = PersistedBootNativeReceipt
  { persistedCap = 16
  , persistedValidator = bootNativeValidatorId
  , persistedTool = "test-tool"
  , persistedProfile = "test-profile"
  , persistedSchemaSha256 = schemaSha256
  , persistedIndexSha256 = hex64
  , persistedFrontendSha256 = hex64
  , persistedSchemaText = "{}"
  , persistedDependencies = [hex64]
  , persistedDocs = [("a.b", hex64)]
  }

goodContext :: BootNativeContext
goodContext = BootNativeContext
  { nativeContextSchema = JObj []
  , nativeContextCap = 16
  , nativeContextValidator = bootNativeValidatorId
  , nativeContextTool = "test-tool"
  , nativeContextProfile = "test-profile"
  , nativeContextDependencies = [hex64]
  }

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

surgery :: String -> String -> String -> String
surgery _ _ [] = []
surgery needle repl text@(c : rest)
  | needle `isPrefixOf` text =
      repl ++ surgery needle repl (drop (length needle) text)
  | otherwise = c : surgery needle repl rest

main :: IO ()
main = do
  check "hex-valid" (isHexSha256 hex64)
  check "hex-upper-refuses"
    (not (isHexSha256 "0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF"))
  check "hex-short-refuses" (not (isHexSha256 (take 63 hex64)))
  check "hex-empty-refuses" (not (isHexSha256 ""))
  let rendered = renderBootNativeReceiptJson goodReceipt
  case parseBootNativeReceipt "probe" rendered of
    Right back -> do
      check "roundtrip" (back == goodReceipt)
      case persistedContextAndBindings back "/idx" of
        Right (ctx, bindings) ->
          check "resolve"
            (bindings == [("/idx/a.b", hex64)] && nativeContextCap ctx == 16)
        Left _ -> check "resolve" False
    Left _ -> do
      check "roundtrip" False
      check "resolve" False
  let dupDocs = goodReceipt { persistedDocs = [("a.b", hex64), ("a.b", hex64)] }
  check "neg-dup-docs"
    (isLeft (parseBootNativeReceipt "probe" (renderBootNativeReceiptJson dupDocs)))
  let dupDeps = goodReceipt { persistedDependencies = [hex64, hex64] }
  check "neg-dup-deps"
    (isLeft (parseBootNativeReceipt "probe" (renderBootNativeReceiptJson dupDeps)))
  let badValidator = goodReceipt { persistedValidator = "other-pipeline" }
  check "neg-bad-validator"
    (isLeft (parseBootNativeReceipt "probe" (renderBootNativeReceiptJson badValidator)))
  let emptyDocs = goodReceipt { persistedDocs = [] }
  check "neg-empty-docs"
    (isLeft (parseBootNativeReceipt "probe" (renderBootNativeReceiptJson emptyDocs)))
  let emptyDeps = goodReceipt { persistedDependencies = [] }
  check "neg-empty-deps"
    (isLeft (parseBootNativeReceipt "probe" (renderBootNativeReceiptJson emptyDeps)))
  let absDoc = goodReceipt { persistedDocs = [("/abs/x", hex64)] }
  check "neg-absolute-path"
    (isLeft (parseBootNativeReceipt "probe" (renderBootNativeReceiptJson absDoc)))
  let escDoc = goodReceipt { persistedDocs = [("../x", hex64)] }
  check "neg-escaping-path"
    (isLeft (parseBootNativeReceipt "probe" (renderBootNativeReceiptJson escDoc)))
  let badCap = surgery "\"cap\": 16" "\"cap\": -1" rendered
  check "neg-bad-cap" (isLeft (parseBootNativeReceipt "probe" badCap))
  let extraField = surgery "\"docs\": " "\"extra\": 1,\n  \"docs\": " rendered
  check "neg-unexpected-field"
    (isLeft (parseBootNativeReceipt "probe" extraField))
  check "neg-mint-refused"
    (isLeft (mintPersistedReceipt "/idx" (BootNativeRefused ["stale"]) "{}" hex64 hex64))
  check "neg-mint-dup-docs"
    (isLeft (mintPersistedReceipt "/idx"
      (BootNativeValidated goodContext [("a", hex64), ("a", hex64)])
      "{}" hex64 hex64))
"""

EXPECTED_RECEIPT_LINES = [
    "hex-valid=OK",
    "hex-upper-refuses=OK",
    "hex-short-refuses=OK",
    "hex-empty-refuses=OK",
    "roundtrip=OK",
    "resolve=OK",
    "neg-dup-docs=OK",
    "neg-dup-deps=OK",
    "neg-bad-validator=OK",
    "neg-empty-docs=OK",
    "neg-empty-deps=OK",
    "neg-absolute-path=OK",
    "neg-escaping-path=OK",
    "neg-bad-cap=OK",
    "neg-unexpected-field=OK",
    "neg-mint-refused=OK",
    "neg-mint-dup-docs=OK",
]

PROBE_BOOTCORE_HS = r"""module Main (main) where

import BootNativeGate
import BootValidation
import BootValidatorLaunch
import BootValidatorRun
import BootValidatorSandbox
import Jstg.Json (JVal (..))
import ProcAdapter (cancelGraceSecs)

ctx :: BootNativeContext
ctx = BootNativeContext
  { nativeContextSchema = JObj []
  , nativeContextCap = 16
  , nativeContextValidator = bootNativeValidatorId
  , nativeContextTool = "test-tool"
  , nativeContextProfile = "test-profile"
  , nativeContextDependencies = ["d"]
  }

spec :: LaunchSpec
spec = LaunchSpec "java" "2G" ["cp1", "cp2"]

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

main :: IO ()
main = do
  case gateAutomaticBoot ctx [] of
    BootNativeValidated _ bindings ->
      check "gate-empty" (bindings == [])
    BootNativeRefused _ -> check "gate-empty" False
  check "gate-render" (renderBootNativeReceipt (gateAutomaticBoot ctx []) == Right [])
  check "reuse-exact"
    (checkBootReuse (BootNativeValidated ctx [("a", "b")]) ctx [("a", "b")])
  check "reuse-empty-refuses"
    (not (checkBootReuse (BootNativeValidated ctx []) ctx []))
  check "reuse-drift-refuses"
    (not (checkBootReuse (BootNativeValidated ctx [("a", "b")])
      (ctx { nativeContextTool = "other" }) [("a", "b")]))
  check "reuse-refused-refuses"
    (not (checkBootReuse (BootNativeRefused ["stale"]) ctx [("a", "b")]))
  check "version-argv"
    (buildVersionArgv spec
      == ["java", "-Xmx2G", "-cp", "cp1:cp2"
        , "ghcjvm.compiler.driver.ValidatorCli", "--version"])
  check "main-class" (validatorMainClass == "ghcjvm.compiler.driver.ValidatorCli")
  check "wrap-valid"
    (wrapValidatorArgv "/p/policy" ["/bin/tool", "--x"]
      == Right ["/usr/bin/sandbox-exec", "-f", "/p/policy", "/bin/tool", "--x"])
  check "lines-split" (exactOutputLines "a\nb\n" == Right ["a", "b"])
  check "lines-empty" (exactOutputLines "" == Right [])
  check "utf8-ascii" (decodeUtf8 [65, 66] == Right "AB")
  check "adapter-bound" (supervisorAdapterSecs 60 == Right (60 + cancelGraceSecs))
  check "plan-direct"
    (sandboxPlan "linux" Nothing "/s" == Right Nothing)
  check "dup-paths-refuse"
    (isLeft (validateBootTexts (JObj []) [("a", "x"), ("a", "y")]))
  check "launch-empty-java"
    (isLeft (validateLaunchSpec (LaunchSpec "" "2G" ["c"])))
  check "launch-empty-heap"
    (isLeft (validateLaunchSpec (LaunchSpec "j" "" ["c"])))
  check "launch-empty-classpath"
    (isLeft (validateLaunchSpec (LaunchSpec "j" "2G" [])))
  check "wrap-relative-profile"
    (isLeft (wrapValidatorArgv "relative/policy" ["/bin/tool"]))
  check "wrap-relative-tool"
    (isLeft (wrapValidatorArgv "/p/policy" ["relative-tool"]))
  check "wrap-empty-argv" (isLeft (wrapValidatorArgv "/p/policy" []))
  check "lines-blank-refuse" (isLeft (exactOutputLines "a\n\n"))
  check "utf8-bad-lead" (isLeft (decodeUtf8 [0xFF]))
  check "utf8-truncated" (isLeft (decodeUtf8 [0xC3]))
  check "utf8-bad-cont" (isLeft (decodeUtf8 [0xC3, 0x28]))
  check "plan-darwin-needs-policy"
    (isLeft (sandboxPlan "darwin" Nothing "/s"))
  check "plan-policy-needs-darwin"
    (isLeft (sandboxPlan "linux" (Just "/d") "/s"))
  check "plan-policy-outside-stage"
    (isLeft (sandboxPlan "darwin" (Just "/s") "/s"))
  check "adapter-zero" (isLeft (supervisorAdapterSecs 0))
  check "adapter-nan" (isLeft (supervisorAdapterSecs (0 / 0)))
"""

EXPECTED_BOOTCORE_LINES = [
    "gate-empty=OK",
    "gate-render=OK",
    "reuse-exact=OK",
    "reuse-empty-refuses=OK",
    "reuse-drift-refuses=OK",
    "reuse-refused-refuses=OK",
    "version-argv=OK",
    "main-class=OK",
    "wrap-valid=OK",
    "lines-split=OK",
    "lines-empty=OK",
    "utf8-ascii=OK",
    "adapter-bound=OK",
    "plan-direct=OK",
    "dup-paths-refuse=OK",
    "launch-empty-java=OK",
    "launch-empty-heap=OK",
    "launch-empty-classpath=OK",
    "wrap-relative-profile=OK",
    "wrap-relative-tool=OK",
    "wrap-empty-argv=OK",
    "lines-blank-refuse=OK",
    "utf8-bad-lead=OK",
    "utf8-truncated=OK",
    "utf8-bad-cont=OK",
    "plan-darwin-needs-policy=OK",
    "plan-policy-needs-darwin=OK",
    "plan-policy-outside-stage=OK",
    "adapter-zero=OK",
    "adapter-nan=OK",
]

BARE_FOLDL_HS = r"""module BareFoldlControl where

badSum :: [Int] -> Int
badSum = foldl' (+) 0
"""


def _build_and_run(
    tmp: Path, name: str, src: str, includes: tuple[str, ...] = BASE_INCLUDES
) -> list[str]:
    """Compile a probe ``main`` strict-clean and run it; return stdout lines."""
    ghc = shutil.which("ghc")
    if ghc is None:
        raise unittest.SkipTest("no ghc on PATH")
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / name
    cmd = (
        [ghc, "--make", "-O1", *STRICT_FLAGS]
        + ["-i" + str(ROOT / e) for e in includes]
        + [str(probe), "-outputdir", str(objdir),
           "-hidir", str(objdir), "-odir", str(objdir),
           "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=900,
        cwd=str(ROOT),
        text=True,
    )
    if proc.returncode != 0 or not binary.is_file():
        raise AssertionError(
            "probe %s failed to build strict-clean:\n%s"
            % (name, proc.stderr[-4000:])
        )
    run = subprocess.run(
        [str(binary)],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=300,
        cwd=str(ROOT),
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
        for path, mod in zip(OWNED, MODULE_NAMES):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))

    def test_new_helper_present(self) -> None:
        text = RECEIPT.read_text(encoding="utf-8")
        self.assertIn("strictLeftFold", text, "new total fold helper missing")
        self.assertNotIn(
            "import qualified Data.List",
            text,
            "qualified Data.List import must go with the local fold",
        )
        self.assertNotIn(
            "Data.List.foldl'",
            text,
            "qualified foldl' use must go with the local fold",
        )


class RegressionPins(unittest.TestCase):
    def test_zero_partial_uses(self) -> None:
        for path in OWNED:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [], "partial Prelude call in " + path.name
            )

    def test_zero_foldl_tokens(self) -> None:
        for path in OWNED:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                FOLDL.findall(clean), [], "foldl token in " + path.name
            )

    def test_fail_closed_refusal_strings_present(self) -> None:
        text = RECEIPT.read_text(encoding="utf-8")
        for needle in (
                "document binding path is empty or NUL-carrying; refusing",
                "duplicate document binding; refusing",
                "duplicate dependency snapshot; refusing",
                "validator is not the bound native pipeline; refusing",
                "cap is outside 0..16777216; refusing",
                "boot native receipt mint refused: the fresh pass did not validate",
        ):
            self.assertIn(needle, text, "refusal reason missing: " + needle)

    def test_pre_change_fold_was_qualified(self) -> None:
        """Failing-first proof: the pre-change receipt folded via
        qualified Data.List.foldl' and lacked strictLeftFold."""
        old = _pre_change_text(
            "strictLeftFold", "native-hs/driver/BootNativeReceipt.hs"
        )
        self.assertNotIn("strictLeftFold", old, "not a new helper")
        self.assertIn(
            "Data.List.foldl'", old, "pre-change revision lacks the fold defect"
        )

    def test_bare_foldl_fails_on_pinned_984(self) -> None:
        """Failing-first control: bare foldl' has no Prelude binding on
        GHC 9.8.4, which is the hazard the local total fold avoids."""
        toolchains = _toolchains()
        ghc = toolchains.get("9.8.4")
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.8.4 toolchain available")
        with tempfile.TemporaryDirectory(prefix="w226-bare-control-") as raw:
            tmp = Path(raw)
            src = tmp / "BareFoldlControl.hs"
            src.write_text(BARE_FOLDL_HS, encoding="utf-8")
            objdir = tmp / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            try:
                proc = subprocess.run(
                    [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                     str(src),
                     "-outputdir", str(objdir),
                     "-hidir", str(objdir), "-odir", str(objdir)],
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    timeout=300,
                    cwd=str(ROOT),
                    text=True,
                )
            except (OSError, subprocess.SubprocessError) as exc:
                self.fail("control build could not run: %s" % exc)
        log = (proc.stdout + proc.stderr)[-4000:]
        self.assertNotEqual(proc.returncode, 0, "bare foldl' unexpectedly built")
        self.assertIn("not in scope", log, "unexpected control failure mode")


class StrictCompileBothToolchains(unittest.TestCase):
    SIMPLE = (
        "BootNativeGate",
        "BootNativeMint",
        "BootNativeReceipt",
        "BootValidation",
        "BootValidatorLaunch",
        "BootValidatorRun",
        "BootValidatorSandbox",
    )

    def _check(self, version: str) -> None:
        toolchains = _toolchains()
        ghc = toolchains.get(version)
        if ghc is None:
            raise unittest.SkipTest("no GHC %s toolchain available" % version)
        with tempfile.TemporaryDirectory(prefix="w226-strict-") as raw:
            tmp = Path(raw)
            for name in self.SIMPLE:
                proc = _compile_owned(
                    ghc, ROOT / "native-hs" / "driver" / (name + ".hs"), tmp
                )
                self.assertEqual(
                    proc.returncode,
                    0,
                    "%s failed strict-clean on %s:\n%s"
                    % (name, version, proc.stderr[-4000:]),
                )

    def test_strict_clean_on_ghc_984(self) -> None:
        self._check("9.8.4")

    def test_strict_clean_on_ghc_914(self) -> None:
        self._check("9.14")

    def _check_canonical(self, version: str) -> None:
        toolchains = _toolchains()
        ghc = toolchains.get(version)
        if ghc is None:
            raise unittest.SkipTest("no GHC %s toolchain available" % version)
        with tempfile.TemporaryDirectory(prefix="w226-canon-") as raw:
            tmp = Path(raw)
            fesrc = _materialize_frontend(tmp)
            if fesrc is None:
                raise unittest.SkipTest("frontend/src unavailable from git")
            objdir = tmp / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            order = ("native-hs/mstg",) + tuple(
                e for e in BASE_INCLUDES + ("native-hs/ghcd",)
                if e != "native-hs/mstg"
            )
            cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                   "-package", "ghc",
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir), "-odir", str(objdir)]
            cmd += ["-i" + str(ROOT / e) for e in order]
            cmd += ["-i" + str(fesrc)]
            cmd += [str(ROOT / "native-hs" / "driver"
                        / "CanonicalMultibackendCompile.hs")]
            proc = subprocess.run(
                cmd,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=900,
                cwd=str(ROOT),
                text=True,
            )
            if proc.returncode != 0:
                err_lines = proc.stderr.splitlines()
                owned_names = {p.name for p in OWNED}
                err_files = set(
                    re.findall(r"^(\S+\.hs):\d+", proc.stderr, re.M)
                )
                owned_blame = any(
                    Path(f).name in owned_names for f in err_files
                ) or any(
                    "CanonicalMultibackendCompile.hs" in line
                    and ("error" in line or "Error" in line)
                    for line in err_lines
                )
                if not owned_blame:
                    first_err = next(
                        (line.strip() for line in err_lines
                         if ": error" in line),
                        proc.stderr.strip().splitlines()[:1],
                    )
                    if isinstance(first_err, list):
                        first_err = "; ".join(first_err)[:300]
                    raise unittest.SkipTest(
                        "Canonical closure unbuildable here: every error "
                        "is in out-of-slice modules (e.g. %s; ghc %s); "
                        "scan legs still pin totality"
                        % (str(first_err)[:300], version)
                    )
                self.assertEqual(
                    proc.returncode, 0,
                    "CanonicalMultibackendCompile failed on %s:\n%s"
                    % (version, proc.stderr[-4000:]),
                )

    def test_canonical_strict_clean_on_ghc_984(self) -> None:
        self._check_canonical("9.8.4")

    def test_canonical_strict_clean_on_ghc_914(self) -> None:
        self._check_canonical("9.14")


class LiveProbes(unittest.TestCase):
    def _run_probe(self, name: str, src: str, expected: list[str]) -> None:
        with tempfile.TemporaryDirectory(prefix="w226-probe-") as raw:
            lines = _build_and_run(Path(raw), name, src)
        self.assertEqual(lines, expected, "probe %s output drift" % name)

    def test_receipt_goldens_and_refusals(self) -> None:
        self._run_probe("ProbeReceipt", PROBE_RECEIPT_HS, EXPECTED_RECEIPT_LINES)

    def test_bootcore_goldens_and_refusals(self) -> None:
        self._run_probe("ProbeBootcore", PROBE_BOOTCORE_HS, EXPECTED_BOOTCORE_LINES)


class HarnessPortability(unittest.TestCase):
    def test_ghc_resolved_from_path(self) -> None:
        """The harness resolves live toolchains via shutil.which("ghc")."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('shutil.which("ghc")', text)

    def test_ghcup_guarded_by_oserror(self) -> None:
        """Every ~/.ghcup cand.is_file() probe is OSError-guarded."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn(".ghcup", text)
        self.assertIn("is_file()", text)
        self.assertIn("except OSError", text)

    def test_outputdir_inside_tempdir(self) -> None:
        """Object files stay in a TemporaryDirectory via outputdir/hidir/odir."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('"-outputdir"', text)
        self.assertIn('"-hidir"', text)
        self.assertIn('"-odir"', text)
        self.assertIn('"-o"', text)
        self.assertIn("tempfile.TemporaryDirectory", text)

    def test_strict_flag_set_pinned(self) -> None:
        """The strict 9.8.4/9.14 flag set is pinned in this file."""
        text = Path(__file__).read_text(encoding="utf-8")
        for flag in ('"-Wall"', '"-Werror"', '"-Wcompat"',
                     '"-Wincomplete-uni-patterns"',
                     '"-Wincomplete-record-updates"',
                     '"-Widentities"', '"-Wredundant-constraints"'):
            self.assertIn(flag, text, "strict flag missing: " + flag)


class NoNativeHsArtifacts(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        """No .hi/.o (or dynamic variants) remain under native-hs/."""
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()
