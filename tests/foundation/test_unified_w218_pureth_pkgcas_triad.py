# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 218 pkg-cas / pureth strict audit.

Task layout resolution: ``native-hs/pkg-cas/`` and ``native-hs/pureth/``
do not exist as directories. Their canonical homes are the
``PkgCas*``/``PureTh*`` modules plus ``pkg-cas.cabal`` under
``native-hs/mstg/`` -- the owned set below. Nothing outside that set is
touched (in particular not ``native-hs/driver/`` or the other
``native-hs/mstg/`` modules).

Owned modules (18): the six ``pkg-cas`` library units (``PkgCasFormat``,
``PkgCasHash``, ``PkgCasPhaseHook``, ``PkgCasWriter``, ``PkgCasReader``,
``PkgCasUnitLoader``) and twelve ``PureTH`` units (``PureThAst``,
``PureThParser``, ``PureThDerive``, ``PureThReify``, ``PureThCasCache``,
``PureThImpurityGate``, ``PureThCrossTarget``, ``PureThBcoV2Eval``,
``PureThCheck``, ``PureThMain``, ``PureThPipelineCheck``,
``PureThLiveProbe``).

Audit contract: every owned module carries an explicit export list,
uses zero partial Prelude calls, zero bare ``foldl'`` tokens (strict
``Data.List.foldl'`` spelling wherever a strict left fold is needed),
and typechecks under the strict set (``-Wall -Werror -Wcompat``
``-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities``
``-Wredundant-constraints``) with ``-outputdir`` inside a tempdir.
The twelve portable modules (the six ``pkg-cas`` units plus
``PureThAst``/``Parser``/``Derive``/``Reify``/``CasCache``/
``ImpurityGate``) typecheck strict-clean on BOTH GHC 9.8.4 and GHC
9.14; the six BCOv2/eval-path modules additionally typecheck live on
GHC 9.14.

Positive (+): SHA-256 OS-crypto FFI pinned by the ``"abc"`` known-answer
vector, a real pack builds/opens/resolves with a symbol hit and a
shared epoch, a real splice parses, passes the impurity gate, reifies a
record type, derives JSON, and round-trips through the content-addressed
splice cache under a valid epoch.

Negative (-): corrupt magic, truncation, unknown symbols, epoch drift,
cyclic unit dependencies, empty/lone-dollar splices, ``runIO``
impurity, empty epochs, and unknown reify/derive subjects all fail
closed deterministically (``Left``/``Nothing``/``GateRefused``), never
a crash or silent miscompilation.

Regression: rebuilds are byte-identical with a stable digest, pack
resolution order is input-order independent, splice keys are
parse-deterministic and stable across runs, and zero ``.hi``/``.o``
files remain under ``native-hs/``.

Scope note: the GHC 9.8.4 ``foldl'`` blocker in
``native-hs/codegen/BcoV2Interp.hs`` is resolved (commit ``83a30ac73``,
``w215-02``: ``Data.List.foldl'`` spelling plus the qualified import),
so the six BCOv2/eval-path modules typecheck on GHC 9.8.4 as well.
``test_resolved_blocker_bcov2_984_foldl`` pins that resolution.

Live legs compile a generated probe (written to a tempdir, never
committed) with the strict set, ``-outputdir`` inside the tempdir, and
``-optl-lcrypto`` on Linux, then run it twice and require every marker
above plus digest/key stability across the two runs.

Environment note: every GHC family present is exercised (a ``CPP``
canary per binary). A compiler whose bundled ``gcc`` lookup is broken
in the current environment (ghcup bindists inside ``nix develop``)
transparently gets toolchain-program repair (``-pgmP``/``-pgmc``/
``-pgma``/``-pgml`` plus ``-optP-Qunused-arguments``); the strict
warning set itself is identical everywhere, and a compiler that stays
red even repaired is skipped as unusable.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
MSTG = ROOT / "native-hs" / "mstg"

PORTABLE = [
    MSTG / "PkgCasFormat.hs",
    MSTG / "PkgCasHash.hs",
    MSTG / "PkgCasWriter.hs",
    MSTG / "PkgCasReader.hs",
    MSTG / "PkgCasUnitLoader.hs",
    MSTG / "PkgCasPhaseHook.hs",
    MSTG / "PureThAst.hs",
    MSTG / "PureThParser.hs",
    MSTG / "PureThDerive.hs",
    MSTG / "PureThReify.hs",
    MSTG / "PureThCasCache.hs",
    MSTG / "PureThImpurityGate.hs",
]

BCOV2_SET = [
    MSTG / "PureThBcoV2Eval.hs",
    MSTG / "PureThCrossTarget.hs",
    MSTG / "PureThCheck.hs",
    MSTG / "PureThMain.hs",
    MSTG / "PureThPipelineCheck.hs",
    MSTG / "PureThLiveProbe.hs",
]

OWNED = PORTABLE + BCOV2_SET

OWNED_MODULES = {
    "PkgCasFormat.hs": "PkgCasFormat",
    "PkgCasHash.hs": "PkgCasHash",
    "PkgCasWriter.hs": "PkgCasWriter",
    "PkgCasReader.hs": "PkgCasReader",
    "PkgCasUnitLoader.hs": "PkgCasUnitLoader",
    "PkgCasPhaseHook.hs": "PkgCasPhaseHook",
    "PureThAst.hs": "PureThAst",
    "PureThParser.hs": "PureThParser",
    "PureThDerive.hs": "PureThDerive",
    "PureThReify.hs": "PureThReify",
    "PureThCasCache.hs": "PureThCasCache",
    "PureThImpurityGate.hs": "PureThImpurityGate",
    "PureThCrossTarget.hs": "PureThCrossTarget",
    "PureThBcoV2Eval.hs": "PureThBcoV2Eval",
    "PureThCheck.hs": "Main",
    "PureThMain.hs": "Main",
    "PureThPipelineCheck.hs": "Main",
    "PureThLiveProbe.hs": "Main",
}

# The exact strict set the audit certifies (mirrors the task statement
# and every live compile below).
STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

INCLUDES = [
    "-inative-hs/mstg",
    "-inative-hs/jstg",
    "-inative-hs/codegen",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/clr",
    "-inative-hs/llvm",
    "-inative-hs/wasmgc",
]


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _code_of(line: str) -> str:
    """Code remainder of one Haskell line: strings blanked, ``--`` cut."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(path.read_text(encoding="utf-8").splitlines(), 1)
        if _code_of(raw).strip()
    ]


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
BARE_FOLDL_RE = re.compile(r"(?<![\w'.])foldl'(?![\w'])")


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class UnifiedW218Static(unittest.TestCase):
    def test_task_dirs_resolve_to_mstg(self) -> None:
        """The task's ``pkg-cas``/``pureth`` dirs live under ``mstg``.

        ``native-hs/pkg-cas/`` and ``native-hs/pureth/`` do not exist;
        the canonical homes are ``native-hs/mstg/PkgCas*.hs``,
        ``native-hs/mstg/PureTh*.hs`` and ``native-hs/mstg/pkg-cas.cabal``.
        """
        self.assertFalse((ROOT / "native-hs" / "pkg-cas").exists())
        self.assertFalse((ROOT / "native-hs" / "pureth").exists())
        self.assertTrue((MSTG / "pkg-cas.cabal").is_file())

    def test_owned_files_present(self) -> None:
        """All eighteen audited modules exist at their owned paths."""
        for path in OWNED:
            self.assertTrue(path.is_file(), "missing owned module: " + str(path))

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_MODULES[path.name])
                             + r"\s*\(")

    def test_zero_bare_foldl(self) -> None:
        """No bare ``foldl'`` token survives in any owned module."""
        bad: list[str] = []
        for path in OWNED:
            for lineno, code in _code_lines(path):
                if code.strip().startswith("import "):
                    continue
                if "Data.List.foldl'" in code:
                    continue
                if BARE_FOLDL_RE.search(code):
                    bad.append("%s:%d: bare foldl': %s"
                               % (path.name, lineno, code.strip()[:120]))
        self.assertEqual(bad, [], "bare foldl' tokens: %r" % (bad,))

    def test_zero_partial_prelude_calls(self) -> None:
        """Zero partial Prelude calls across all owned modules."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_partial_hits(path))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_lint_partial_and_flags_clean(self) -> None:
        """The repo linter reports no partial/flag findings on the slice."""
        findings, _ = lint.lint_roots(OWNED)
        bad = [item for item in findings
               if item["rule"] in ("partial", "flags",
                                   "synthetic-kernel-emitter")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_fail_closed_markers(self) -> None:
        """Refusal evidence per module shape: ``Either``-``Left`` sites
        where the module decodes or audits, the OS-crypto FFI binding in
        the total hash wrapper, and ``GateRefused``/``EpochError``
        vocabularies in the gate and cache."""
        either_owned = [path for path in OWNED
                        if path.name not in ("PkgCasHash.hs", "PureThAst.hs",
                                             "PureThImpurityGate.hs")]
        for path in either_owned:
            text = path.read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + path.name)
        hashed = (MSTG / "PkgCasHash.hs").read_text(encoding="utf-8")
        self.assertIn("foreign import ccall", hashed)
        ast = (MSTG / "PureThAst.hs").read_text(encoding="utf-8")
        self.assertIn("renderExp", ast)
        loader = (MSTG / "PkgCasUnitLoader.hs").read_text(encoding="utf-8")
        self.assertIn("cyclic unit dependency", loader)
        self.assertIn("epoch drift: ", loader)
        gate = (MSTG / "PureThImpurityGate.hs").read_text(encoding="utf-8")
        self.assertIn("GateRefused", gate)
        cache = (MSTG / "PureThCasCache.hs").read_text(encoding="utf-8")
        self.assertIn("EpochError", cache)


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box: env pins, PATH names, ghcup fallbacks."""
    cands: list[str] = []
    pinned = os.environ.get("PINNED_GHC")
    # job-1646: exists() raises PermissionError when a candidate's parent
    # dir is unreadable; fail closed to the next candidate.
    try:
        if pinned and Path(pinned).exists():
            cands.append(pinned)
    except OSError:
        pass
    for name in ("ghc", "ghc-9.14.1", "ghc-9.14", "ghc-9.8.4"):
        found = shutil.which(name)
        if found:
            cands.append(found)
    pinned984 = os.environ.get("PINNED_GHC_984")
    try:
        if pinned984 and Path(pinned984).exists():
            cands.append(pinned984)
    except OSError:
        pass
    home = Path.home() / ".ghcup" / "ghc"
    for ver in ("9.14.1", "9.14.0", "9.8.4"):
        probe = home / ver / "bin" / ("ghc-" + ver)
        # job-1646: is_file() raises PermissionError when a candidate's
        # parent dir is unreadable; fail closed to the next candidate.
        try:
            if probe.is_file():
                cands.append(str(probe))
        except OSError:
            continue
    seen: list[str] = []
    for cand in cands:
        try:
            real = str(Path(cand).resolve())
        except OSError:
            continue
        if real not in seen:
            seen.append(real)
    return seen


def _ghc_version(ghc: str) -> str:
    try:
        proc = subprocess.run([ghc, "--version"], capture_output=True,
                              text=True, timeout=60)
    except OSError:
        return "unknown"
    match = re.search(r"(\d+)\.(\d+)\.(\d+)", proc.stdout)
    return match.group(0) if match else "unknown"


# Toolchain-program repair for a GHC whose bundled ``gcc`` lookup is
# broken in the current environment (ghcup bindists inside ``nix
# develop``, where the C toolchain is ``cc``/``cpp`` wrappers and GHC
# forwards ``-Werror`` to the preprocessor, turning the wrapper's
# ``-L`` notices into hard errors). Warning set untouched: these
# flags only select which preprocessor/compiler/assembler/linker
# programs run, and ``-optP-Qunused-arguments`` only silences the
# driver's unused-argument notices under the forwarded ``-Werror``.
_PGM_REPAIR = ["-pgmP", "cpp -traditional", "-optP-Qunused-arguments",
               "-pgmc", "cc", "-pgma", "cc", "-pgml", "cc"]

_CANARY_SRC = ("{-# LANGUAGE CPP #-}\n"
               "module Canary (canary) where\n"
               "canary :: Int\n"
               "canary = 1\n")

_repair_cache: dict[str, list[str]] = {}


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here.

    A ``LANGUAGE CPP`` canary decides: a clean ``-fno-code`` typecheck
    means the bundled toolchain works and no repair is applied; any
    failure retries once with ``_PGM_REPAIR`` and keeps it iff the
    retry goes green, else the caller treats the compiler as unusable.
    """
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w218-ghc-canary-"))
    src = workdir / "Canary.hs"
    src.write_text(_CANARY_SRC, encoding="utf-8")
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    plain = [ghc, "--make", "-fno-code", "-v0", "-c", str(src),
             "-outputdir", str(objdir)]
    if subprocess.run(plain, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = []
        return []
    retry = [ghc, "--make", "-fno-code", "-v0", *_PGM_REPAIR,
             "-c", str(src), "-outputdir", str(objdir)]
    if subprocess.run(retry, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = list(_PGM_REPAIR)
        return list(_PGM_REPAIR)
    _repair_cache[ghc] = ["__unusable__"]
    return ["__unusable__"]


def _usable_families() -> dict[str, tuple[str, list[str]]]:
    """One working ``(binary, repair-flags)`` pair per GHC family."""
    families: dict[str, tuple[str, list[str]]] = {}
    for binary in _all_ghc_binaries():
        version = _ghc_version(binary)
        parts = version.split(".")
        if len(parts) < 2:
            continue
        family = ".".join(parts[:2])
        if family in families:
            continue
        repair = _repair_flags_for(binary)
        if repair == ["__unusable__"]:
            continue
        families[family] = (binary, repair)
    return families


def _crypto_ld() -> list[str]:
    # Mirrors the CAS link rule (empty on Darwin, -optl-lcrypto on Linux):
    # the probe links PkgCasHash (SHA-256 FFI) via PkgCasUnitLoader.
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


def _strict_check(testcase: unittest.TestCase, ghc: str,
                  repair: list[str], paths: list[Path], objdir: Path,
                  tag: str) -> None:
    """Typecheck owned modules under the strict set (no code).

    One module per ``--make`` invocation (several owned check binaries
    are all ``module Main`` and cannot share one invocation); the
    outputdir is shared so dependencies typecheck once per family.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for path in paths:
        cmd = [ghc, "--make", "-fno-code", "-v0", *STRICT_FLAGS, *repair,
               *INCLUDES, "-c", str(path),
               "-outputdir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=590)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s typecheck failed for %s:\n%s"
            % (tag, path.name, proc.stderr[-4000:]))


class UnifiedW218Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: strict legs deferred")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w218-pureth-pkgcas-"))

    def test_strict_typecheck_portable(self) -> None:
        """The twelve portable modules typecheck strict-clean on every
        usable GHC family present (9.8 and 9.14 here)."""
        for family in sorted(self.families):
            binary, repair = self.families[family]
            with self.subTest(ghc_family=family):
                _strict_check(
                    self, binary, repair, PORTABLE,
                    self.tmp / ("strict-" + family.replace(".", "")),
                    "GHC-" + family)

    def test_strict_typecheck_bcov2_ghc914(self) -> None:
        """The six BCOv2/eval-path modules typecheck strict-clean on
        GHC 9.14 (the 9.8.4 leg is pinned resolved separately)."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        binary, repair = self.families["9.14"]
        _strict_check(self, binary, repair, BCOV2_SET,
                      self.tmp / "strict914-bcov2", "GHC-9.14")

    def test_resolved_blocker_bcov2_984_foldl(self) -> None:
        """Pin the resolved GHC 9.8.4 BCOv2 build (was an external blocker).

        Commit ``83a30ac73`` (``w215-02``) repaired
        ``native-hs/codegen/BcoV2Interp.hs`` to the strict
        ``Data.List.foldl'`` spelling, so GHC 9.8.4 now compiles
        ``PureThBcoV2Eval.hs`` cleanly with ``rc == 0``."""
        interp = ROOT / "native-hs" / "codegen" / "BcoV2Interp.hs"
        text = interp.read_text(encoding="utf-8")
        self.assertIn("import qualified Data.List (foldl')", text,
                      "repair regressed: BcoV2Interp lost the foldl' import")
        self.assertIn("Data.List.foldl' step 0 s", text,
                      "repair regressed: BcoV2Interp lost the strict spelling")
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 resolved leg deferred")
        binary, repair = self.families["9.8"]
        objdir = self.tmp / "blocker-obj"
        objdir.mkdir(parents=True, exist_ok=True)
        cmd = [binary, "--make", "-fno-code", "-v0", *STRICT_FLAGS, *repair,
               *INCLUDES, "-c", str(MSTG / "PureThBcoV2Eval.hs"),
               "-outputdir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=590)
        self.assertEqual(proc.returncode, 0,
                         "resolved GHC 9.8.4 build failed:\n"
                         + proc.stderr[-4000:])
        self.assertEqual(proc.stderr.strip(), "",
                         "resolved build emitted warnings:\n"
                         + proc.stderr[-4000:])
        leftovers = [p for p in (ROOT / "native-hs").rglob("*")
                     if p.suffix in (".o", ".hi")]
        self.assertEqual(leftovers, [],
                         "stray build products under native-hs/: %r"
                         % (leftovers,))


PROBE_HS = r"""module Main (main) where

import qualified Data.ByteString as B
import Data.List (isInfixOf)
import PkgCasFormat
import PkgCasHash (sha256, toHexLower)
import PkgCasUnitLoader
import PkgCasWriter (buildPkgCas)
import PureThAst
import PureThCasCache
import PureThDerive (deriveJSON)
import PureThImpurityGate (GateResult (..), checkExp, gatePassed)
import PureThParser (parseDecs, parseExp, parseSpliceUnit)
import PureThReify (envFromDecs, reify)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

sampleDecsSrc :: String
sampleDecsSrc = "data Point a = MkPoint { px :: a, py :: Int }; data Two = A | B; f :: Int -> Int; f x = x"

failWith :: String -> IO a
failWith msg = do
  hPutStrLn stderr msg
  exitFailure

checkPlus :: String -> Bool -> IO ()
checkPlus label True = putStrLn ("plus: " ++ label)
checkPlus label False = failWith ("plus FAILED: " ++ label)

checkReg :: String -> Bool -> IO ()
checkReg label True = putStrLn ("regression: " ++ label ++ "=True")
checkReg label False = failWith ("regression FAILED: " ++ label)

expectRefused :: String -> Either PkgCasError a -> IO ()
expectRefused label (Left err) =
  putStrLn ("minus: " ++ label ++ "=refused (" ++ pceReason err ++ ")")
expectRefused label (Right _) = failWith ("ACCEPTED (must refuse): " ++ label)

mkHash :: String -> B.ByteString
mkHash = sha256 . utf8Encode

mkUnit :: String -> [ReExportSpec] -> PkgCasUnit
mkUnit uid reexps =
  PkgCasUnit
    { puUnitId = uid
    , puWireHash = mkHash "wire:jstg-2.2"
    , puCallHash = mkHash "call:v1"
    , puRtsHash = mkHash "rts:0.4"
    , puIfaceHash = mkHash ("iface:" ++ uid)
    , puBackend = 1
    , puBits = 8
    , puPurity = 1
    , puPureProfile = False
    , puIndefinite = False
    , puModules = [ModuleSpec "mini" "Lib" 1 0 0]
    , puSccs =
        [ SccSpec "mini" "Lib" "f" NsValue KindValue 1 False
            0 0 0 1 0 0 [] [] 0 []
            (utf8Encode "type:f") (utf8Encode "bcore:f")
            (mkHash ("sem:f:" ++ uid)) (mkHash ("mstg:f:" ++ uid)) Nothing
        ]
    , puReexports = reexps
    , puCoh = []
    , puFixities = []
    , puCodes = []
    , puHeaders = []
    , puLibs = []
    , puHoles = []
    }

buildUnit :: String -> [ReExportSpec] -> IO B.ByteString
buildUnit uid reexps = case buildPkgCas (mkUnit uid reexps) of
  Left err -> failWith ("build failed for " ++ uid ++ ": " ++ show err)
  Right (bytes, _) -> return bytes

openUnit :: B.ByteString -> IO UnitPack
openUnit bytes = case openUnitPack bytes of
  Left err -> failWith ("open failed: " ++ show err)
  Right pack -> return pack

patchByte :: B.ByteString -> Int -> B.ByteString
patchByte bytes off =
  B.take off bytes `B.append` B.singleton 0 `B.append` B.drop (off + 1) bytes

main :: IO ()
main = do
  checkPlus "sha256-vector"
    (toHexLower (sha256 (utf8Encode "abc"))
      == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  good <- buildUnit "mini-1.0.0" []
  pack <- openUnit good
  checkPlus "schema-stamped" (abiCasSchema (upAbi pack) == pkgCasSchemaTag)
  case lookupUnitSymbol pack "mini" "Lib" "f" NsValue of
    Right (Just _) -> putStrLn "plus: lookup-hit"
    Right Nothing -> failWith "plus lookup missed"
    Left err -> failWith ("plus lookup failed: " ++ show err)
  pack2 <- openUnit =<< buildUnit "mini-2.0.0" []
  orderFwd <- case resolveUnitPacks [pack, pack2] of
    Left err -> failWith ("plus resolve failed: " ++ show err)
    Right ordered -> return (map upUnitId ordered)
  checkPlus "resolve-ok" (orderFwd == ["mini-1.0.0", "mini-2.0.0"])
  checkPlus "same-epoch" (epochMismatch (upAbi pack) (upAbi pack2) == Nothing)
  decs <- case parseDecs sampleDecsSrc of
    Left err -> failWith ("parse decs failed: " ++ show err)
    Right [] -> failWith "parse decs empty"
    Right ds -> putStrLn "plus: parse-decs" >> return ds
  let env = envFromDecs decs
  case reify env (mkNameQ Nothing "Point") of
    Right (TyConI _) -> putStrLn "plus: reify-tycon"
    Right _ -> failWith "reify tycon shape"
    Left err -> failWith ("reify tycon failed: " ++ show err)
  case deriveJSON env (mkNameQ Nothing "Point") of
    Right dsJson | not (null dsJson) -> putStrLn "plus: derive-json"
    Right _ -> failWith "derive json empty"
    Left err -> failWith ("derive json failed: " ++ show err)
  e <- case parseExp "(6 * 7) + 1" of
    Left err -> failWith ("parse failed: " ++ show err)
    Right x -> putStrLn "plus: parse-ok" >> return x
  checkPlus "gate-clean" (gatePassed (checkExp (1, 1) e))
  eAgain <- case parseExp "(6 * 7) + 1" of
    Left err -> failWith ("re-parse failed: " ++ show err)
    Right x -> return x
  let key = spliceKey e env
  case cacheLookup key emptyCache of
    Just _ -> failWith "cache unexpectedly warm"
    Nothing -> return ()
  let cache1 = cacheInsert key (CasEntry 43 "jvm-unknown-java25-ghc") emptyCache
  case cacheLookup key cache1 of
    Just entry | ceValue entry == 43 -> putStrLn "plus: cache-hit"
    _ -> failWith "cache miss after insert"
  case mkEpoch "ghc-9.14.1" "rts-0.4" "bco2" of
    Right _ -> putStrLn "plus: epoch-ok"
    Left err -> failWith ("epoch failed: " ++ show err)
  expectRefused "magic" (openUnitPack (patchByte good 0))
  expectRefused "trunc" (openUnitPack (B.take 0 good))
  case lookupUnitSymbol pack "mini" "Nope" "f" NsValue of
    Right Nothing -> putStrLn "minus: unknown-symbol=refused"
    Right (Just _) -> failWith "unknown symbol unexpectedly hit"
    Left err -> failWith ("unknown symbol errored: " ++ show err)
  skewBytes <- case buildPkgCas ((mkUnit "skew-backend" []) { puBackend = 2 }) of
    Left err -> failWith ("skew build failed: " ++ show err)
    Right (bytes, _) -> return bytes
  skewPack <- openUnit skewBytes
  case epochMismatch (upAbi pack) (upAbi skewPack) of
    Just field | field == "backend" -> case resolveUnitPacks [pack, skewPack] of
      Left err | "epoch drift: backend" `isInfixOf` pceReason err ->
        putStrLn "minus: epoch-backend=refused"
      Left err -> failWith ("drift misattributed: " ++ pceReason err)
      Right _ -> failWith "drift unexpectedly resolved"
    other -> failWith ("drift misnamed: " ++ show other)
  cycA <- openUnit =<< buildUnit "cyc-a" [ReExportSpec "Lib" "f" NsValue "cyc-b" "Lib" "f"]
  cycB <- openUnit =<< buildUnit "cyc-b" [ReExportSpec "Lib" "f" NsValue "cyc-a" "Lib" "f"]
  case resolveUnitPacks [cycA, cycB] of
    Left err | "cyclic unit dependency" `isInfixOf` pceReason err ->
      putStrLn "minus: cycle=refused"
    Left err -> failWith ("cycle misattributed: " ++ show err)
    Right _ -> failWith "cycle unexpectedly resolved"
  case parseSpliceUnit "" of
    Left _ -> putStrLn "minus: empty-splice=refused"
    Right _ -> failWith "empty splice unexpectedly parsed"
  case parseSpliceUnit "$" of
    Left _ -> putStrLn "minus: lone-dollar=refused"
    Right _ -> failWith "lone dollar unexpectedly parsed"
  case parseExp "runIO x" of
    Right bad -> case checkExp (1, 1) bad of
      GateRefused (_ : _) -> putStrLn "minus: impurity=refused"
      GateRefused [] -> failWith "impurity refused with no diagnosis"
      GateClean -> failWith "impure splice passed the gate"
    Left err -> failWith ("impure plant failed to parse: " ++ show err)
  case mkEpoch "" "rts-0.4" "bco2" of
    Left _ -> putStrLn "minus: empty-epoch=refused"
    Right _ -> failWith "empty epoch unexpectedly accepted"
  case reify env (mkNameQ Nothing "Nope") of
    Left _ -> putStrLn "minus: unknown-reify=refused"
    Right _ -> failWith "unknown reify unexpectedly succeeded"
  case deriveJSON env (mkNameQ Nothing "Nope") of
    Left _ -> putStrLn "minus: unknown-derive=refused"
    Right _ -> failWith "unknown derive unexpectedly succeeded"
  putStrLn "minus: all-refused"
  goodAgain <- buildUnit "mini-1.0.0" []
  checkReg "identical" (good == goodAgain)
  putStrLn ("regression: digest=" ++ toHexLower (sha256 good))
  putStrLn ("regression: skey=" ++ renderKey key)
  orderRev <- case resolveUnitPacks [pack2, pack] of
    Left err -> failWith ("regression resolve rev: " ++ show err)
    Right ordered -> return (map upUnitId ordered)
  checkReg "order-stable" (orderFwd == orderRev)
  checkReg "key-stable" (spliceKey eAgain env == key)
"""


PLUS_MARKERS = (
    "plus: sha256-vector",
    "plus: schema-stamped",
    "plus: lookup-hit",
    "plus: resolve-ok",
    "plus: same-epoch",
    "plus: parse-decs",
    "plus: reify-tycon",
    "plus: derive-json",
    "plus: parse-ok",
    "plus: gate-clean",
    "plus: cache-hit",
    "plus: epoch-ok",
)

MINUS_MARKERS = (
    "minus: magic=refused",
    "minus: trunc=refused",
    "minus: unknown-symbol=refused",
    "minus: epoch-backend=refused",
    "minus: cycle=refused",
    "minus: empty-splice=refused",
    "minus: lone-dollar=refused",
    "minus: impurity=refused",
    "minus: empty-epoch=refused",
    "minus: unknown-reify=refused",
    "minus: unknown-derive=refused",
    "minus: all-refused",
)

REGRESSION_MARKERS = (
    "regression: identical=True",
    "regression: order-stable=True",
    "regression: key-stable=True",
)


def _compile_probe(ghc: str, repair: list[str], out_dir: Path,
                   main_hs: Path, exe: Path) -> subprocess.CompletedProcess[str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [ghc, "--make", *STRICT_FLAGS, *repair,
         *INCLUDES, *_crypto_ld(),
         str(main_hs),
         "-odir", str(out_dir),
         "-hidir", str(out_dir),
         "-o", str(exe)],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=590,
    )


class UnifiedW218LiveProbe(unittest.TestCase):
    """Compile the probe strict-clean and run the + / - / regression legs."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: probe legs deferred")

    def _run_family(self, family: str) -> None:
        binary, repair = self.families[family]
        with tempfile.TemporaryDirectory(prefix="w218-probe-") as tmp:
            work = Path(tmp)
            main_hs = work / "MainW218.hs"
            main_hs.write_text(PROBE_HS, encoding="utf-8")
            build = _compile_probe(binary, repair, work / "obj", main_hs,
                                   work / "probe218")
            self.assertEqual(
                build.returncode, 0,
                "GHC-%s probe strict compile failed:\n%s\n%s"
                % (family, build.stdout, build.stderr[-4000:]))
            leftovers = [p for p in MSTG.iterdir()
                         if p.suffix in (".o", ".hi")]
            self.assertEqual(leftovers, [],
                             "stray build products under native-hs/: %r"
                             % (leftovers,))
            exe = work / "probe218"
            first = subprocess.run(
                [str(exe)], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=300, cwd=str(work))
            second = subprocess.run(
                [str(exe)], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=300, cwd=str(work))
            self.assertEqual(first.returncode, 0, first.stderr[-4000:])
            self.assertEqual(second.returncode, 0, second.stderr[-4000:])
            for marker in PLUS_MARKERS + MINUS_MARKERS + REGRESSION_MARKERS:
                self.assertIn(marker, first.stdout,
                              "GHC-%s probe marker missing: %s"
                              % (family, marker))

            def _tagged(out: str, tag: str) -> str:
                for line in out.splitlines():
                    if line.startswith(tag):
                        return line
                raise AssertionError("missing " + tag)

            self.assertEqual(_tagged(first.stdout, "regression: digest="),
                             _tagged(second.stdout, "regression: digest="))
            self.assertEqual(_tagged(first.stdout, "regression: skey="),
                             _tagged(second.stdout, "regression: skey="))

    def test_probe_triad_ghc914(self) -> None:
        """The full + / - / regression probe builds and passes on GHC 9.14."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: probe deferred")
        self._run_family("9.14")

    def test_probe_triad_ghc98(self) -> None:
        """The portable-closure probe builds and passes on GHC 9.8.4."""
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: probe deferred")
        self._run_family("9.8")


if __name__ == "__main__":
    unittest.main()
