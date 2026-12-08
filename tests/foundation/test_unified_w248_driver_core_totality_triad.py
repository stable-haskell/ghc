#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 248 lane 02 triad: strict totality of the unified driver core slice.

Owned ``native-hs/driver/`` files only:

* ``DriverSlice.hs``
* ``InTreeMstgPipeline.hs``
* ``PruneCore.hs``
* ``PureJvmWorkloadCorpus.hs``
* ``SourceToJar.hs``
* ``StackageBuilder.hs``
* ``StackageTestRunner.hs``
* ``UnifiedBackend.hs``
* ``UnifiedCli.hs``

Defects (fixed in this slice, INV-QUAL-004):

* six modules folded with bare ``foldl'`` (even qualified
  ``Data.List.foldl'``): ``InTreeMstgPipeline.mstgInputBytes``,
  ``PruneCore.refTableOf``/``canonicalPath``, the
  ``StackageTestRunner`` framework-summary scan and decimal fold,
  ``UnifiedBackend.hasNoCodeFlag``/``checkDuplicateBackendFlags`` and
  ``UnifiedCli.hasDaemonToken`` -- every fold is now an explicit
  strict tail-recursive helper (``seq``-forced, no ``BangPatterns``
  pragma needed);
* ``PruneCore`` decided two metadata constructors through one silent
  ``_ ->`` wildcard on ``EntryKind`` -- ``MetadataBinding`` and
  ``MetadataStaticDef`` now match explicitly;
* ``DriverSlice``/``StackageBuilder``/``SourceToJar`` caught file I/O
  through broad ``SomeException`` -- every ``try`` is narrowed to
  ``IOException`` (``SourceToJar.isAsync`` is now the total
  ``IOException -> Bool`` refusal witness: async cancels propagate
  uncaught, only sync failures become ``JarPublish``).

``PureJvmWorkloadCorpus`` was already total (its ``catch#``/``tail``
tokens live inside workload source strings, never in code).

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/``foldr1``/``!!``/
  partial-Prelude/``SomeException`` tokens (comments and string
  literals stripped first), no ``Data.List (foldl')`` import, new
  strict-helper spellings present, ``Note`` blocks preserved, every
  owned module warning-clean under one shared ``-outputdir`` per GHC
  leg inside ``/tmp`` (``/tmp/w248-02-obj-984``,
  ``/tmp/w248-02-obj-914``) with ``-O1 -Wall -Werror -Wcompat
  -Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities
  -Wredundant-constraints`` plus ``-optl-lcrypto`` on non-darwin when
  the probe links ``MstgCasHasher``, and zero leaked ``*.hi``/``*.o``/
  ``*.dyn_hi``/``*.dyn_o`` under ``native-hs/`` + ``tests/``;
* positive (+): an executable probe linked against the REAL driver
  functions (parse/discover/publish-order, reachability/prune,
  corpus lookup, backend selection/validation, strict CLI
  classification/planning, framework-summary parsing/comparison,
  MSTG leg verification/emission/linking, wave-builder pure
  selectors, source-to-JAR admission/bracket checks) passes on GHC
  9.8.4 (required) and GHC 9.14.1, with Python mirrors agreeing on
  the rewritten helpers;
* negative (-): mirrors refuse malformed inputs fail-closed, the
  detector fixtures prove bare-``foldl'``/lazy-``foldl``/``!!``/
  partial/``SomeException`` spellings are caught while total
  spellings and noise are accepted, and the ``.ghcup``/``/nix/store``
  guards fail closed on ``OSError``.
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
DRIVER = ROOT / "native-hs" / "driver"

OWNED = [
    "DriverSlice.hs",
    "InTreeMstgPipeline.hs",
    "PruneCore.hs",
    "PureJvmWorkloadCorpus.hs",
    "SourceToJar.hs",
    "StackageBuilder.hs",
    "StackageTestRunner.hs",
    "UnifiedBackend.hs",
    "UnifiedCli.hs",
]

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
    "-inative-hs/driver",
    "-inative-hs/ghcd",
    "-inative-hs/jstg",
    "-inative-hs/plan",
    "-inative-hs/mstg",
    "-inative-hs/native-cli",
    "-inative-hs/frontend-tools",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/llvm",
    "-inative-hs/clr",
    "-inative-hs/wasmgc",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial right fold: foldr1 throws on [].
FOLDR1_RE = re.compile(r"(?<![\w.'])foldr1\b")
# Partial Prelude tokens (word-shaped; readIORef/readFile never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|maximum|minimum|fromJust|undefined)\b"
    r"|(?<![\w'])read\b"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _code(name: str) -> str:
    return (DRIVER / name).read_text(encoding="utf-8")


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if "import qualified Data.List (foldl')" not in line
        and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _foldr1_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if FOLDR1_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _some_exception_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "SomeException" in line]


def _safe_isfile(path: Path) -> bool:
    """Guarded is_file: every .ghcup//nix/store probe fails closed."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    """Guarded is_dir: every .ghcup//nix/store probe fails closed."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_glob(base: str, pattern: str) -> list[Path]:
    """Guarded glob: every /nix/store probe fails closed on OSError."""
    try:
        return sorted(Path(base).glob(pattern))
    except OSError:
        return []


def _safe_exists(path: Path) -> bool:
    """Guarded exists: every shim/artifact probe fails closed on OSError."""
    try:
        return path.exists()
    except OSError:
        return False


def _safe_islink(path: Path) -> bool:
    """Guarded is_symlink: every shim probe fails closed on OSError."""
    try:
        return path.is_symlink()
    except OSError:
        return False


def _version_of(ghc: str) -> str | None:
    try:
        proc = subprocess.run(
            [ghc, "--numeric-version"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=120,
        )
    except OSError:
        return None
    except subprocess.SubprocessError:
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.strip()


def _first_ghc(candidates: list[str], prefix: str) -> str | None:
    for cand in candidates:
        if not cand:
            continue
        if not _safe_isfile(Path(cand)):
            continue
        version = _version_of(cand)
        if version is not None and version.startswith(prefix):
            return cand
    return None


def find_ghc984() -> str | None:
    """Locate GHC 9.8.4; None when unavailable here (required gate)."""
    cands: list[str] = [os.environ.get("PINNED_GHC984", "")]
    home = Path.home()
    cands.append(str(home / ".ghcup" / "ghc" / "9.8.4" / "bin" / "ghc"))
    cands.append(str(home / ".ghcup" / "bin" / "ghc-9.8.4"))
    cands.extend(str(p) for p in _safe_glob("/nix/store", "*ghc-9.8.4*/bin/ghc"))
    for tool in ("ghc-9.8.4", "ghc-9.8"):
        found = shutil.which(tool)
        if found:
            cands.append(found)
    return _first_ghc(cands, "9.8.4")


def find_ghc914() -> str | None:
    """Locate GHC 9.14.1; None when unavailable here."""
    cands: list[str] = [os.environ.get("PINNED_GHC914", "")]
    home = Path.home()
    cands.append(str(home / ".ghcup" / "ghc" / "9.14.1" / "bin" / "ghc"))
    cands.append(str(home / ".ghcup" / "bin" / "ghc-9.14.1"))
    cands.append(str(home / ".ghcup" / "bin" / "ghc-9.14"))
    cands.extend(str(p) for p in _safe_glob("/nix/store", "*ghc-9.14*/bin/ghc"))
    for tool in ("ghc-9.14.1", "ghc-9.14"):
        found = shutil.which(tool)
        if found:
            cands.append(found)
    return _first_ghc(cands, "9.14.1")


def require_ghc984(test: unittest.TestCase) -> str:
    """GHC 9.8.4 is REQUIRED: fail closed when missing."""
    ghc = find_ghc984()
    test.assertIsNotNone(ghc, "GHC 9.8.4 is required but unavailable")
    assert ghc is not None
    return ghc


def require_ghc914(test: unittest.TestCase) -> str:
    """GHC 9.14.1 leg: run when found; skip only on non-darwin.

    On darwin a missing 9.14.1 is a hard failure (fail closed).
    """
    ghc = find_ghc914()
    if ghc is None:
        if sys.platform == "darwin":
            test.fail("GHC 9.14.1 is required on darwin but unavailable")
        test.skipTest("GHC 9.14.1 unavailable")
    assert ghc is not None
    return ghc


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


_GCC_BROKEN: bool | None = None


def _gcc_broken() -> bool:
    """True when the PATH `gcc` cannot run (nix-develop xcrun shadow)."""
    global _GCC_BROKEN
    if _GCC_BROKEN is None:
        try:
            probe = subprocess.run(
                ["gcc", "--version"],
                stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT,
                text=True,
                timeout=60,
            )
            _GCC_BROKEN = probe.returncode != 0 or "not found" in probe.stdout
        except OSError:
            _GCC_BROKEN = True
    return _GCC_BROKEN


def _pgmc_flags() -> list[str]:
    """`-pgmc clang` when a clang is on PATH (GHC codegen C driver)."""
    if shutil.which("clang") is not None:
        return ["-pgmc", "clang"]
    return []


def _gcc_shim_env(outdir: str) -> dict[str, str] | None:
    """Prepend a `gcc -> clang` shim dir to PATH when PATH gcc is broken.

    Under `nix develop` on macOS the sandbox PATH shadows Apple
    `xcrun`, so every GHC phase shelling out to `gcc` fails; the shim
    keeps `~/.ghcup/bin/ghc-*` working inside or outside `nix develop`.
    """
    if not _gcc_broken():
        return None
    shim = Path(outdir) / "bintools"
    try:
        shim.mkdir(exist_ok=True)
    except OSError:
        return None
    link = shim / "gcc"
    try:
        if not _safe_islink(link):
            if _safe_exists(link):
                link.unlink()
            link.symlink_to(shutil.which("clang") or "clang")
    except OSError:
        return None
    env = dict(os.environ)
    env["PATH"] = str(shim) + os.pathsep + env.get("PATH", "")
    return env


SHARED_OBJDIR_984 = "/tmp/w248-02-obj-984"
SHARED_OBJDIR_914 = "/tmp/w248-02-obj-914"


def _shared_outdir(ghc: str, workdir: str) -> str:
    """Shared `-outputdir` inside /tmp keyed by GHC leg.

    One stable dir per leg keeps rebuilds incremental and keeps all
    GHC artifacts out of the repo (the stray scan stays clean).
    Unknown versions fall back to a per-run dir under `workdir`.
    """
    try:
        version = _version_of(ghc) or ""
    except OSError:
        version = ""
    if version.startswith("9.8.4"):
        outdir = SHARED_OBJDIR_984
    elif version.startswith("9.14.1"):
        outdir = SHARED_OBJDIR_914
    else:
        outdir = str(Path(workdir) / "obj")
    try:
        os.makedirs(outdir, exist_ok=True)
    except OSError:
        outdir = str(Path(workdir) / "obj")
        os.makedirs(outdir, exist_ok=True)
    return outdir


def _cas_link_flags() -> list[str]:
    """Extra link flags when the probe links `MstgCasHasher` off-darwin.

    macOS links CommonCrypto via libSystem (no extra flag); on Linux
    (and other non-darwin hosts) CAS/OpenSSL participation needs an
    explicit `-optl-lcrypto`. The owned w248 slice links no CAS
    module, so this is empty here -- the branch stays so a future CAS
    import fails closed instead of silently under-linking on Linux.
    """
    if sys.platform == "darwin":
        return []
    for name in OWNED:
        try:
            src = _code(name)
        except OSError:
            continue
        if "MstgCasHasher" in strip_noise(src):
            return ["-optl-lcrypto"]
    if "MstgCasHasher" in PROBE_SRC:
        return ["-optl-lcrypto"]
    return []


def build_probe(ghc: str, workdir: str) -> subprocess.CompletedProcess[str]:
    """Compile AND link the executable probe with ONE shared -outputdir.

    The single `--make` over the probe root compiles every owned
    module (all nine are imported) with the full strict gate, so a
    zero-exit build is the warning-clean proof for the whole slice.
    The `-outputdir` is the shared per-leg dir inside /tmp.
    """
    src = Path(workdir) / "W248Probe.hs"
    src.write_text(PROBE_SRC, encoding="utf-8")
    # ONE shared -outputdir per GHC leg (-hidir/-odir agree).
    outdir = _shared_outdir(ghc, workdir)
    exe = str(Path(workdir) / "w248probe")
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *_pgmc_flags(), *INCLUDES,
        *_cas_link_flags(),
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-o", exe, str(src),
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=1500,
        env=_gcc_shim_env(outdir),
    )


PROBE_SRC = r"""
module Main (main) where

import qualified DriverSlice as D
import GHC.Driver.Daemon (DaemonMode (..))
import qualified InTreeMstgPipeline as M
import qualified Jstg.Json as Json
import qualified PruneCore as P
import qualified PureJvmWorkloadCorpus as W
import qualified SourceToJar as J
import qualified StackageBuilder as S
import StackageCabalParser (RawStanza (..))
import qualified StackageTestRunner as T
import SupervisedCapture (CaptureCaps (..))
import qualified UnifiedBackend as B
import qualified UnifiedCli as C
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PROBE-PASS " else "PROBE-FAIL ") ++ label)
  pure ok

isLeftE :: Either a b -> Bool
isLeftE (Left _) = True
isLeftE (Right _) = False

sampleTwo :: [M.MstgInput]
sampleTwo = [M.MstgInput "LibA" ["f", "g"], M.MstgInput "Main" ["main"]]

jvmArtifact :: M.LegArtifact
jvmArtifact =
  M.LegArtifact B.BackendJvm ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14

mkReq :: J.JarRequest
mkReq = J.JarRequest
  { J.jrHome = Nothing
  , J.jrDigestProvider = Nothing
  , J.jrSchema = Json.JNull
  , J.jrMaxJstgBytes = 1000000
  , J.jrSupervisor = "/bin/true"
  , J.jrTimeoutSecs = 60
  , J.jrCpuSecs = 60
  , J.jrCaps = CaptureCaps 1000000 1000000 1000000 1000000
  , J.jrSource = "/tmp/A.hs"
  , J.jrSourceDisplay = "A.hs"
  , J.jrDriverCwd = "/tmp"
  , J.jrOutput = "/tmp/out.jar"
  , J.jrOpt = "-O1"
  , J.jrFrontendChecks = []
  , J.jrPrune = False
  , J.jrSaveMainJstg = Nothing
  , J.jrCompileOnly = False
  , J.jrExtraSources = []
  , J.jrFrontendArgs = []
  , J.jrOutputDir = Nothing
  , J.jrHidir = Nothing
  , J.jrOdir = Nothing
  , J.jrHiedir = Nothing
  , J.jrOutputExplicit = False
  }

compileReqOf :: [String] -> Maybe D.CompileRequest
compileReqOf argv = case D.parseArgs argv of
  Right (D.Compile req) -> Just req
  _ -> Nothing

main :: IO ()
main = do
  results <- sequence
    [ check "ds-help" (D.parseArgs ["--help"] == Right D.ShowHelp)
    , check "ds-version" (D.parseArgs ["--version"] == Right D.ShowVersion)
    , check "ds-compile-src" (maybe False ((== "Foo.hs") . D.crSource) (compileReqOf ["Foo.hs"]))
    , check "ds-compile-defaults" (maybe False (\r -> D.crOutput r == D.defaultOutputJar && D.crOptLevel r == D.OptO1) (compileReqOf ["Foo.hs"]))
    , check "ds-mutexcl" (D.parseArgs ["-O0", "-O1", "A.hs"] == Left D.MutuallyExclusiveOpt)
    , check "ds-missing" (D.parseArgs [] == Left D.MissingSource)
    , check "ds-toomany" (D.parseArgs ["A.hs", "B.hs"] == Left (D.TooManySources ["A.hs", "B.hs"]))
    , check "ds-nonhs" (D.parseArgs ["A.txt"] == Left (D.NonHsSource "A.txt"))
    , check "ds-exitcode" (D.parseErrorExitCode (D.UnknownOption "x") == 2)
    , check "ds-render" (D.renderParseError D.MissingSource == D.progName ++ ": need one existing .hs file")
    , check "ds-hssuffix" (D.hasHsSuffix "A.hs" && not (D.hasHsSuffix "A.hsx") && not (D.hasHsSuffix ".hs"))
    , check "ds-breakslash" (D.breakLastSlash "a/b" == Just ("a", "b") && D.breakLastSlash "abc" == Nothing)
    , check "ds-droptrail" (D.dropTrailingSlash "a/b//" == "a/b" && D.dropTrailingSlash "/" == "/" && D.dropTrailingSlash "" == "")
    , check "ds-home" (D.resolveInstallHome (Just "/h") (Just "e") "p" == Right "/h"
        && D.resolveInstallHome Nothing (Just "e") "p" == Right "e"
        && isLeftE (D.resolveInstallHome Nothing Nothing ""))
    , check "ds-tools" (D.toolCompilerJar (D.installToolsFor "/h") == "/h/libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar"
        && D.toolBootlibIndex (D.installToolsFor "/h/") == "/h/share/ghc-jvm/bootlib.index.json")
    , check "ds-publish" (D.publishOrderOk [D.EvAssembled, D.EvValidated, D.EvPublished]
        && not (D.publishOrderOk [D.EvPublished])
        && not (D.publishOrderOk [D.EvAssembled, D.EvPublished]))
    , check "ds-visible" (D.resolveVisibleArtifact (Just "old") "new" True == Just "new"
        && D.resolveVisibleArtifact (Just "old") "new" False == Just "old")
    , check "ds-staging" (D.stagingDirFor "out/Main.jar" "u1" == "out/Main.jar.staging-u1")
    , check "ds-building" (D.buildingPathFor "stage/" == "stage/out.jar")
    , check "ds-discover-help" (D.discoverResources D.ShowHelp == Right Nothing)
    , check "ds-discover-refuse" (maybe False (\r -> isLeftE (D.discoverResources (D.Compile r))) (compileReqOf ["A.hs"])
        && D.refusalExitCode (D.ResourceDiscoveryUnimplemented "x") == 2)
    , check "pc-empty-roots" (P.reachableSet (P.Roots []) [] [] == Left P.RefusalEmptyRoots)
    , check "pc-linear" (P.reachableSet (P.Roots ["a"]) [("a", ["b"]), ("b", [])] [("b", [])] == Right ["a", "b"])
    , check "pc-missing" (P.reachableSet (P.Roots ["a"]) [("a", ["b"])] [] == Left (P.RefusalMissingRef "b"))
    , check "pc-ident-same" (P.checkIdentity "a" "a" [] == Left (P.RefusalAliasIdentity "a"))
    , check "pc-ident-diff" (P.checkIdentity "a" "b" [] == Right ())
    , check "pc-crc-ok" (P.checkCrcs [(P.Entry "e" P.Payload 1 0 False, P.CrcOk)] == Right ())
    , check "pc-crc-bad" (P.checkCrcs [(P.Entry "e" P.Payload 1 0 False, P.CrcMismatch)] == Left (P.RefusalBadCrc ["e"]))
    , check "pc-render" (P.renderRefusal P.RefusalEmptyRoots == "metadata-prune: refused: empty roots")
    , check "pc-bound" (P.maxReachEntries == 1000000)
    , check "pc-prune" (P.pruneDecision "s" "d" [] (P.Roots ["r"]) [("r", [])] []
        [(P.Entry "r" P.MetadataBinding 10 0 False, P.CrcOk)
        , (P.Entry "zzz" P.MetadataBinding 10 0 False, P.CrcOk)
        , (P.Entry "p.class" P.Payload 10 0 False, P.CrcOk)]
        == Right [P.Decision "r" True "root-member"
          , P.Decision "zzz" False "unreachable-from-roots"
          , P.Decision "p.class" True "payload-byte-identical"])
    , check "wc-fib" (case W.lookupWorkload "fib" of
        Just w -> W.wExpect w == "75025\n" && W.wMainModule w == "Main"
        Nothing -> False)
    , check "wc-unknown" (W.lookupWorkload "no-such-workload" == Nothing)
    , check "wc-names" ("fib" `elem` W.workloadNames && "tak" `elem` W.workloadNames)
    , check "wc-size" (length W.allWorkloads == 63)
    , check "wc-sources" (case W.lookupWorkload "fib" of
        Just w -> length (W.workloadSources w) == 1
        Nothing -> False)
    , check "ub-default" (B.selectBackend [] == Right B.defaultBackend && B.defaultBackend == B.BackendJvm)
    , check "ub-flag" (B.parseBackendFlag "-fjvm" == Just B.BackendJvm && B.parseBackendFlag "-O2" == Nothing)
    , check "ub-conflict" (B.selectBackend ["-fjvm", "-fllvm"] == Left "conflicting backends: -fjvm and -fllvm")
    , check "ub-idem" (B.selectBackend ["-fjvm", "-fjvm"] == Right B.BackendJvm)
    , check "ub-nocode" (B.hasNoCodeFlag ["-fno-code"] && not (B.hasNoCodeFlag []))
    , check "ub-validate-refuse" (isLeftE (B.validateBackendSelection B.BackendJvm ["-fno-code", "-fjvm"]))
    , check "ub-validate-ok" (B.validateBackendSelection B.BackendJvm ["-fno-code", "Foo.hs"] == Right B.BackendJvm)
    , check "ub-emit" (B.emissionCapabilityOf B.BackendJvm == B.CapJvmBytecode
        && B.backendCapabilityName B.CapJvmBytecode == "jvm-bytecode")
    , check "ub-target" (B.backendTargetSpelling B.BackendJvm == "jvm25"
        && B.checkBackendTargetAgreement B.BackendJvm "jvm25" == Right ()
        && isLeftE (B.checkBackendTargetAgreement B.BackendJvm "clr10"))
    , check "ub-dupflags" (isLeftE (B.checkDuplicateBackendFlags ["-fjvm", "-fllvm"])
        && B.checkDuplicateBackendFlags ["-fjvm", "-fjvm"] == Right ()
        && B.checkDuplicateBackendFlags [] == Right ())
    , check "ub-describe" (B.describeDriverSelection ["-fjvm", "Foo.hs"] == "plan: compile -fjvm (JVM bytecode in .jar) [jvm-bytecode]")
    , check "ub-names" (B.backendName B.BackendClr == "clr" && B.backendFlag B.BackendWasmGc == "-fwasmgc")
    , check "uc-daemon" (C.classifyUnifiedArgs ["--version"] == C.RunDaemon DaemonVersion)
    , check "uc-compiler" (C.classifyUnifiedArgs ["Foo.hs"] == C.RunCompiler ["Foo.hs"])
    , check "uc-mixed" (isLeftE (C.classifyUnifiedEither ["--lsp", "--dap"]))
    , check "uc-job" (case C.compilerJobOf ["-fclr", "Foo.hs"] of
        Right job -> C.cjBackend job == B.BackendClr
        Left _ -> False)
    , check "uc-job-conflict" (isLeftE (C.compilerJobOf ["-fjvm", "-fllvm"]))
    , check "uc-route" (C.routeUnifiedDriver ["--health"] == C.ServeDaemon DaemonHealth)
    , check "uc-refusal" (C.driverRefusal (C.RefuseDriver "x") == Just "x"
        && C.driverRefusal (C.ServeDaemon DaemonHealth) == Nothing)
    , check "uc-plan" (C.planUnifiedDriver ["--health"] == Right (C.PlanServeDaemon DaemonHealth))
    , check "uc-legs-empty" (C.planUnifiedLegs [] == Left "bundle: no legs"
        && C.planUnifiedLegs [[]] == Left "bundle: empty leg")
    , check "uc-render" (C.renderDriverPlan (C.PlanServeDaemon DaemonVersion) == "serve version in-process")
    , check "uc-target" (C.validateCompileTarget ["--make", "Foo.hs"] == Right B.BackendJvm
        && isLeftE (C.validateCompileTarget ["--version"]))
    , check "uc-servemode" (C.renderServeMode (DaemonMcp ["A.hs"]) == "mcp --seed A.hs")
    , check "uc-tokens" (C.hasDaemonToken ["--seed", "x"] && not (C.hasDaemonToken ["Foo.hs"]))
    , check "tr-quickcheck" (T.parseFrameworkSummary 0 "+++ OK, passed 100 tests\n" == T.SumQuickCheck 100)
    , check "tr-tasty" (T.parseFrameworkSummary 0 "All 5 tests passed\n" == T.SumTasty 5)
    , check "tr-hspec" (T.parseFrameworkSummary 1 "7 examples, 0 failures\n" == T.SumHspec 7 0)
    , check "tr-hunit" (T.parseFrameworkSummary 2 "Cases: 10 Tried: 10 Errors: 0 Failures: 0\n" == T.SumHUnit 10 10 0)
    , check "tr-exitonly" (T.parseFrameworkSummary 7 "nothing here" == T.SumExitOnly 7)
    , check "tr-normalize" (T.normalizeOutput "took 12.5ms in /tmp/x seed=42" == "took <time> in <path> <seed>")
    , check "tr-exact" (T.compareLegs (Just (T.LegResult 0 False "ok" "" (T.SumExitOnly 0))) (Just (T.LegResult 0 False "ok" "" (T.SumExitOnly 0))) == T.DiffPassExact)
    , check "tr-timeout" (T.compareLegs (Just (T.LegResult 0 True "" "" (T.SumExitOnly 0))) (Just (T.LegResult 0 False "" "" (T.SumExitOnly 0))) == T.DiffTimeout)
    , check "tr-nub" (T.nubOrd [1, 2, 1, 3] == [1, 2, 3 :: Int])
    , check "tr-label" (T.verdictLabel T.DiffPassExact == "pass-exact")
    , check "m-leg" (M.verifyMstgForLeg B.BackendJvm sampleTwo == Right jvmArtifact)
    , check "m-leg-empty" (M.verifyMstgForLeg B.BackendJvm [] == Left "mstg: no input modules")
    , check "m-render" (M.renderLegArtifact jvmArtifact == "leg: -fjvm [jvm-bytecode] modules=2 decls=3 bytes=14 (JVM bytecode in .jar)")
    , check "m-exec" (M.executionOf (C.PlanServeDaemon DaemonVersion) == M.ExecuteProbe DaemonVersion)
    , check "m-describe" (M.describeDriverExecution ["--health"] == "exec: probe health in-process")
    , check "m-selfcheck" (all M.sciPassed M.driverSelfCheck)
    , check "m-mstgcheck" (all M.sciPassed M.mstgLegSelfCheck)
    , check "m-emitcheck" (all M.sciPassed M.driverEmitSelfCheck)
    , check "m-linkcheck" (all M.sciPassed M.driverLinkSelfCheck)
    , check "m-assemblecheck" (all M.sciPassed M.driverAssembleSelfCheck)
    , check "m-linkname" (M.linkPackageName B.BackendJvm ["LibA", "Main"] ["Prelude"] == "target-jvm-2m1b.jar")
    , check "m-manifest" (M.verifyLinkManifest sampleTwo [("Main", ["Prelude"])] ["Prelude"] == Right ["LibA", "Main"])
    , check "m-diag" (M.renderDriverDiag (M.asDriverDiag "mstg" "boom") == "mstg: error: boom")
    , check "sb-pkgflags" (S.packageFlags ["base", "base", "text"] == ["-package", "base", "-package", "text"])
    , check "sb-installed" (S.installedBootLibs [("base", "1")] == ["base"] && S.installedBootLibs [] == [])
    , check "sb-bootlibs" ("base" `elem` S.bootOracleLibs && S.jvmFromSourceBootLibs == ["pretty", "parsec"] && "text" `elem` S.jvmPreemittedBootLibs)
    , check "sb-linkflags" (take 2 S.linkPackageFlags == ["-package", "array"])
    , check "sb-docmod" (S.docModuleOf "binary-0.8.9.3_Data.Binary.jstg.json" == "Data.Binary" && S.docModuleOf "Main.jstg.json" == "Main")
    , check "sb-sanitized" (S.sanitizedGhcOptions (RawStanza "library" "" [("ghc-options", ["-O2 -Werror"])]) == ["-O2"])
    , check "sb-exts" (S.stanzaExtensions (RawStanza "library" "" [("default-extensions", ["GADTs"]), ("other-extensions", ["Trustworthy"])]) == ["-XGADTs"])
    , check "sb-ghci" (S.ghciLoadOpts (S.LinkEnv [] [] [] ["-framework", "Cocoa", "-lfoo", "-O2"] [] [] Nothing [] []) == ["-framework", "Cocoa", "-lfoo"])
    , check "sb-split" (S.splitBucket "a: b" == ("a", "b"))
    , check "sj-notiming" (J.noTiming `seq` True)
    , check "sj-entrydoc" (J.entryDocFile "/j" == "/j/Main.jstg.json" && J.entryDocForModule "/j" "Main" == "/j/Main.jstg.json")
    , check "sj-helper" (J.helperSourceFor "/src/Main.hs" "LibA" == "/src/LibA.hs")
    , check "sj-isasync" (not (J.isAsync (userError "boom")))
    , check "sj-mkjar-ok" (case J.mkJarSuccess "o.jar" 22 10 ["ghc"] ["asm"] Nothing Nothing Nothing Nothing Nothing Nothing Nothing of
        Right s -> J.jsOutput s == "o.jar"
        Left _ -> False)
    , check "sj-mkjar-refuse" (isLeftE (J.mkJarSuccess "o.jar" 22 10 ["ghc"] ["asm"] (Just ["wrap", "ghc"]) (Just ["asm"]) (Just ["env"]) Nothing (Just ["run", "env"]) Nothing Nothing))
    , check "sj-usage" (J.checkUsage mkReq == Right ()
        && isLeftE (J.checkUsage (mkReq { J.jrOpt = "-O9" }))
        && isLeftE (J.checkUsage (mkReq { J.jrPrune = True })))
    , check "sj-rts-ok" (J.checkRtsBracket ["+RTS", "-N2", "-RTS"] == Right ())
    , check "sj-rts-refuse" (isLeftE (J.checkRtsBracket ["+RTS", "bad\0word", "-RTS"]))
    , check "sj-rts-payload" (J.rtsBracketPayloads ["+RTS", "-N2", "-RTS"] == [["-N2"]])
    , check "sj-admission" (J.checkAssemblyAdmission "o.jar" 22 10 ["c"] ["a"] == Right ()
        && isLeftE (J.checkAssemblyAdmission "" 22 10 [] []))
    ]
  let passed = length (filter id results)
      total = length results
  putStrLn ("probe: " ++ show passed ++ "/" ++ show total ++ " ok")
  if and results then exitSuccess else hPutStrLn stderr "probe failed" >> exitFailure

"""


# ---------------------------------------------------------------------------
# Python mirrors of the rewritten total helpers (agreement oracles).
# ---------------------------------------------------------------------------

def mirror_has_hs_suffix(src: str) -> bool:
    """Mirror of DriverSlice.hasHsSuffix: length check plus last-3 bytes."""
    return len(src) > 3 and src[-3:] == ".hs"


def mirror_publish_order_ok(events: list[str]) -> bool:
    """Mirror of DriverSlice.publishOrderOk: attested-before-publish."""
    attested = False
    for ev in events:
        if ev == "assembled":
            attested = False
        elif ev == "validated":
            attested = True
        elif ev == "published":
            if not attested:
                return False
        elif ev == "failed":
            attested = False
        else:
            raise ValueError("unknown event: " + ev)
    return True


def mirror_last_wins(pairs: list[tuple[str, list[str]]]) -> dict[str, list[str]]:
    """Mirror of PruneCore.refTableOf: last-match wins."""
    table: dict[str, list[str]] = {}
    for key, value in pairs:
        table[key] = value
    return table


def mirror_strict_decimal(ds: str) -> int:
    """Mirror of the StackageTestRunner decimal fold."""
    acc = 0
    for ch in ds:
        acc = acc * 10 + (ord(ch) - ord("0"))
    return acc


def mirror_mstg_bytes(inputs: list[tuple[str, list[str]]]) -> int:
    """Mirror of InTreeMstgPipeline.mstgInputBytes."""
    total = 0
    for mod, decls in inputs:
        sub = 0
        for decl in decls:
            sub += len(decl)
        total += len(mod) + sub
    return total


# ---------------------------------------------------------------------------
# Wildcard pin: bare `_ ->` may only cover infinite/Maybe/Either shapes.
# ---------------------------------------------------------------------------

BASE_CTORS = frozenset({
    "True", "False", "Just", "Nothing", "Left", "Right",
    "ExitSuccess", "ExitFailure", "LT", "EQ", "GT",
})

_CASE_RE = re.compile(r"^\s*case\b.*\bof\s*$")


def _branch_head(line: str) -> str:
    return line.split("->", 1)[0].strip()


def _bare_wildcard_violations(raw: str) -> list[str]:
    """Bare `_ ->` branches whose case also matches an own-ADT constructor.

    A bare wildcard beside `Just`/`Left`/`[]`/`(a, b)`/literals/guards
    is pinned intentional (infinite/Maybe/Either/list/tuple scrutinee);
    a bare wildcard beside an uppercase constructor outside BASE_CTORS
    would silently swallow an extensible sum (the EntryKind,
    PipelineFailure, ProcOutcome and ReuseDecision shapes this slice
    made explicit) and fails closed here.
    """
    lines = strip_noise(raw).splitlines()
    violations: list[str] = []
    i = 0
    while i < len(lines):
        if _CASE_RE.match(lines[i]):
            indent = len(lines[i]) - len(lines[i].lstrip())
            branches: list[str] = []
            j = i + 1
            while j < len(lines):
                nxt = lines[j]
                if nxt.strip() == "":
                    break
                cur = len(nxt) - len(nxt.lstrip())
                if cur <= indent:
                    break
                if "->" in nxt:
                    branches.append(_branch_head(nxt))
                j += 1
            has_bare = any(b == "_" for b in branches)
            if has_bare:
                for b in branches:
                    first = b.split()[0] if b.split() else ""
                    if first[:1].isupper() and first not in BASE_CTORS:
                        violations.append(
                            "own-ADT wildcard: sibling %r beside `_ ->`" % first
                        )
            i = j
        else:
            i += 1
    return violations


def _catch_lines_ok(raw: str) -> list[str]:
    """Every `catch` use is the import or an IOException-narrowed handler."""
    bad = []
    for line in strip_noise(raw).splitlines():
        s = line.strip()
        if "catch" not in s:
            continue
        if s.startswith("import ") or s in (", catch", "catch"):
            continue
        if ("IOException" in s or "ignoreIO" in s or "ignoreOwned" in s
                or "existsTrue" in s or "ioLeft" in s):
            continue
        bad.append(s)
    return bad


STRAY_SUFFIXES = (".hi", ".o", ".dyn_hi", ".dyn_o")
STRAY_DIRS = ("native-hs", "tests")


def _stray_artifacts() -> list[str]:
    """Stray GHC artifacts under native-hs/ + tests/ ONLY.

    The scan never walks the repo root: only the two owned trees are
    admitted, and every directory probe fails closed on OSError.
    """
    found: list[str] = []
    for base in STRAY_DIRS:
        for suffix in STRAY_SUFFIXES:
            for path in _safe_glob(str(ROOT / base), "**/*" + suffix):
                found.append(str(path))
    return sorted(found)


class StrictCompilationTests(unittest.TestCase):
    def test_ghc984_present_with_expected_version(self) -> None:
        ghc = require_ghc984(self)
        self.assertTrue(
            ghc_version(ghc).startswith("9.8.4"),
            "9.8.4 gate ran on %s" % ghc_version(ghc),
        )

    def test_ghc914_present_on_darwin(self) -> None:
        # Fail-closed darwin rule: a missing 9.14.1 on darwin is an
        # error, never a silent skip.
        if sys.platform == "darwin":
            self.assertIsNotNone(
                find_ghc914(),
                "GHC 9.14.1 is required on darwin but unavailable",
            )

    def test_probe_builds_strict_984(self) -> None:
        # The single --make over the probe root compiles every owned
        # module with the full strict gate: zero exit is the
        # warning-clean proof for the whole slice on GHC 9.8.4.
        ghc = require_ghc984(self)
        with tempfile.TemporaryDirectory(prefix="w248-strict-984-", dir="/tmp") as work:
            proc = build_probe(ghc, work)
            self.assertEqual(
                proc.returncode, 0,
                "strict probe build failed on GHC 9.8.4:\n%s"
                % proc.stderr[-4000:],
            )

    def test_probe_builds_strict_914(self) -> None:
        ghc = require_ghc914(self)
        with tempfile.TemporaryDirectory(prefix="w248-strict-914-", dir="/tmp") as work:
            proc = build_probe(ghc, work)
            self.assertEqual(
                proc.returncode, 0,
                "strict probe build failed on GHC 9.14.1:\n%s"
                % proc.stderr[-4000:],
            )

    def test_strict_flags_fire_on_bad_fixture(self) -> None:
        # The gate has teeth: an incomplete pattern match fails under
        # the same STRICT_FLAGS (proves -Werror enforcement).
        ghc = require_ghc984(self)
        with tempfile.TemporaryDirectory(prefix="w248-flags-", dir="/tmp") as work:
            bad = Path(work) / "BadFixture.hs"
            bad.write_text(
                "module BadFixture (f) where\nf :: Maybe Int -> Int\nf (Just n) = n\n",
                encoding="utf-8",
            )
            outdir = str(Path(work) / "obj")
            os.makedirs(outdir, exist_ok=True)
            proc = subprocess.run(
                [ghc, "--make", *STRICT_FLAGS, *_pgmc_flags(),
                 "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
                 str(bad)],
                cwd=str(ROOT),
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=900,
                env=_gcc_shim_env(outdir),
            )
            self.assertNotEqual(proc.returncode, 0,
                                "strict flags failed to fire on bad fixture")

    def test_no_hi_o_under_owned_trees(self) -> None:
        self.assertEqual(_stray_artifacts(), [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(name)), [],
                             "bare foldl' in %s" % name)

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [],
                             "lazy foldl in %s" % name)

    def test_zero_foldr1(self) -> None:
        for name in OWNED:
            self.assertEqual(_foldr1_hits(_code(name)), [],
                             "partial foldr1 in %s" % name)

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [],
                             "(!!) in %s" % name)

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [],
                             "partial Prelude call in %s" % name)

    def test_zero_some_exception(self) -> None:
        for name in OWNED:
            self.assertEqual(_some_exception_hits(_code(name)), [],
                             "SomeException in %s" % name)

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_catch_narrowed_to_ioexception(self) -> None:
        for name in OWNED:
            self.assertEqual(_catch_lines_ok(_code(name)), [],
                             "unnarrowed catch in %s" % name)

    def test_wildcards_pinned_to_total_shapes(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_wildcard_violations(_code(name)), [],
                             "own-ADT wildcard in %s" % name)

    def test_strict_helpers_present(self) -> None:
        needles = {
            "PruneCore.hs": ["goInsertAll", "insertFresh", "metadataVerdict"],
            "InTreeMstgPipeline.hs": ["goInputs", "goLens"],
            "StackageTestRunner.hs": ["goSummaries", "goDigits"],
            "UnifiedBackend.hs": ["goFlag", "goSpelled"],
            "UnifiedCli.hs": ["goToken"],
            "SourceToJar.hs": ["isAsync :: IOException -> Bool",
                               "tryIO :: IO a -> IO (Either IOException a)"],
        }
        for name, wants in needles.items():
            raw = _code(name)
            for needle in wants:
                self.assertIn(needle, raw,
                              "missing strict helper %s in %s" % (needle, name))

    def test_entrykind_is_explicit(self) -> None:
        raw = _code("PruneCore.hs")
        self.assertIn("MetadataBinding -> metadataVerdict", raw)
        self.assertIn("MetadataStaticDef -> metadataVerdict", raw)

    def test_proc_outcome_is_explicit(self) -> None:
        raw = strip_noise(_code("SourceToJar.hs"))
        for needle in ("ProcExit _ -> pure (Left (FrontendFailed captured))",
                       "ProcTimeout -> pure (Left (FrontendFailed captured))",
                       "ProcKilled _ -> pure (Left (FrontendFailed captured))",
                       "ProcRefused _ -> pure (Left (FrontendFailed captured))"):
            self.assertIn(needle, raw, "missing explicit ProcOutcome branch")

    def test_pipeline_failure_is_explicit(self) -> None:
        raw = strip_noise(_code("SourceToJar.hs"))
        for ctor in ("DiscoveryFailed _", "IntegrityFailed _",
                     "AdmissionFailed _", "ToolUnbound _ _",
                     "JstgNotFresh _ _", "FrontendFailed _",
                     "ValidationFailed _ _", "PublishFailed _ _"):
            self.assertIn(ctor, raw,
                          "missing explicit PipelineFailure branch " + ctor)

    def test_reuse_decision_is_explicit(self) -> None:
        raw = strip_noise(_code("SourceToJar.hs"))
        self.assertIn("BootReuseAbsent -> pure ()", raw)
        self.assertIn("BootReuseAccepted _ -> pure ()", raw)

    def test_used_binding_wildcard_pinned(self) -> None:
        # `proc ->` on ProcOutcome is intentional: the binder is used in
        # the diagnostic (`show proc`), so future constructors render
        # rather than vanish.
        raw = strip_noise(_code("SourceToJar.hs"))
        self.assertIn("show proc", raw)

    def test_notes_preserved(self) -> None:
        pins = {
            "DriverSlice.hs": ["Note [B3 Driver Sub-B3 Slice Perf]"],
            "InTreeMstgPipeline.hs": [
                "Note [Unified driver in-process execution]",
                "Note [Unified driver MSTG leg verification]",
                "Note [Unified driver checked emission]",
                "Note [Unified driver target linking]",
                "Note [Unified driver target assembly]",
            ],
            "PureJvmWorkloadCorpus.hs": ["Note [B3 Stackage Driver Perf]"],
            "SourceToJar.hs": [
                "Note [JarSuccess assembly admission]",
                "Note [RTS bracket forwarding]",
                "Note [Symlinked entry source readable roots]",
                "Note [B3 Native Driver Boot Perf]",
            ],
            "StackageBuilder.hs": [
                "Note [B3 Native Driver Boot Perf]",
                "Note [Internal sublibraries share one build unit]",
            ],
            "StackageTestRunner.hs": [
                "Note [B3 Stackage Driver Perf]",
                "Note [B20 Partial Function Elimination]",
            ],
            "UnifiedBackend.hs": [
                "Note [Unified backend stubs]",
                "Note [W199 Backend Target Binding]",
            ],
            "UnifiedCli.hs": [
                "Note [Unified GHC dispatch]",
                "Note [Unified backend handoff]",
                "Note [Unified driver end-to-end]",
                "Note [Unified driver leg plans]",
                "Note [W199 Unified CLI Hardening]",
            ],
        }
        for name, needles in pins.items():
            raw = _code(name)
            for needle in needles:
                self.assertIn(needle, raw, "lost note in %s: %s" % (name, needle))


class PositiveTests(unittest.TestCase):
    def test_mirror_suffix_agrees_on_valid_inputs(self) -> None:
        self.assertTrue(mirror_has_hs_suffix("Main.hs"))
        self.assertFalse(mirror_has_hs_suffix("a.bhs"))
        self.assertFalse(mirror_has_hs_suffix("Main.hsx"))
        self.assertFalse(mirror_has_hs_suffix(".hs"))
        self.assertFalse(mirror_has_hs_suffix(""))

    def test_mirror_publish_order_agrees(self) -> None:
        self.assertTrue(mirror_publish_order_ok(["assembled", "validated", "published"]))
        self.assertFalse(mirror_publish_order_ok(["published"]))
        self.assertFalse(mirror_publish_order_ok(["assembled", "published"]))
        self.assertTrue(mirror_publish_order_ok(["assembled", "validated", "published", "failed"]))

    def test_mirror_last_wins_agrees(self) -> None:
        self.assertEqual(mirror_last_wins([("a", ["x"]), ("a", ["y"])]), {"a": ["y"]})
        self.assertEqual(mirror_last_wins([]), {})

    def test_mirror_decimal_agrees(self) -> None:
        self.assertEqual(mirror_strict_decimal("0"), 0)
        self.assertEqual(mirror_strict_decimal("2147483647"), 2147483647)
        self.assertEqual(mirror_strict_decimal("100"), 100)

    def test_mirror_mstg_bytes_agrees(self) -> None:
        self.assertEqual(mirror_mstg_bytes([("LibA", ["f", "g"]), ("Main", ["main"])]), 14)
        self.assertEqual(mirror_mstg_bytes([]), 0)

    def _run_probe(self, ghc: str, tag: str) -> None:
        with tempfile.TemporaryDirectory(prefix="w248-exec-probe-%s-" % tag, dir="/tmp") as tmp:
            proc = build_probe(ghc, tmp)
            self.assertEqual(proc.returncode, 0,
                             "probe build failed on GHC %s:\n%s" % (tag, proc.stderr[-4000:]))
            run = subprocess.run([str(Path(tmp) / "w248probe")],
                                 stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                 text=True, timeout=600)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            match = re.search(r"probe: (\d+)/(\d+) ok", run.stdout)
            self.assertIsNotNone(match, "probe receipt missing:\n%s" % run.stdout[-2000:])
            assert match is not None
            passed, total = int(match.group(1)), int(match.group(2))
            self.assertEqual(passed, total, "probe short: %s" % run.stdout[-2000:])
            lines = [ln for ln in run.stdout.splitlines() if ln.startswith("PROBE-PASS ")]
            self.assertEqual(len(lines), total,
                             "too few PROBE-PASS lines on GHC %s" % tag)
            self.assertGreater(total, 0)

    def test_probe_executes_984(self) -> None:
        self._run_probe(require_ghc984(self), "9.8.4")

    def test_probe_executes_914(self) -> None:
        self._run_probe(require_ghc914(self), "9.14")


class NegativeTests(unittest.TestCase):
    def test_mirror_suffix_refuses(self) -> None:
        for bad in ("Main.hsx", ".hs", "", "hs", "Main.HS"):
            self.assertFalse(mirror_has_hs_suffix(bad), bad)

    def test_mirror_publish_order_refuses(self) -> None:
        self.assertFalse(mirror_publish_order_ok(["validated", "assembled", "published"]))
        with self.assertRaises(ValueError):
            mirror_publish_order_ok(["bogus-event"])

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = maximum xs",
            "y = minimum xs",
            "y = fromJust m",
            "n = read s",
            "u = undefined",
            "f = foldr1 (+) xs",
        ):
            if snippet.startswith("f = foldr1"):
                self.assertTrue(_foldr1_hits(snippet), snippet)
            else:
                self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_refuses_some_exception_fixture(self) -> None:
        self.assertTrue(_some_exception_hits("x :: Either SomeException Int"))
        self.assertEqual(_some_exception_hits("x :: Either IOException Int"), [])

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "k = readMaybe s",
            "g = uncons xs",
            "u = unsnoc xs",
            "e = goSummaries acc ls",
            "v = insertFresh seen fresh",
            "t = metadataVerdict entry",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)
            self.assertEqual(_bare_foldl_hits(snippet), [], snippet)
            self.assertEqual(_lazy_foldl_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits('x = SAtom "tail"'), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_partial_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(_bare_foldl_hits("-- x = foldl' (+) 0 xs"), [])
        self.assertEqual(_some_exception_hits("-- Either SomeException Int"), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])

    def test_detector_flags_own_adt_wildcard(self) -> None:
        bad = ("case failure of\n"
               "  JstgUnreadable path _ -> discover failure\n"
               "  _ -> return (Left failure)\n")
        self.assertTrue(_bare_wildcard_violations(bad), bad)
        ok = ("case prExit r of\n"
              "  ExitSuccess -> return cmd\n"
              "  _ -> return other\n")
        self.assertEqual(_bare_wildcard_violations(ok), [])

    def test_guards_fail_closed_on_oserror(self) -> None:
        self.assertFalse(_safe_isfile(Path("/nonexistent-w248-guard")))
        self.assertFalse(_safe_isdir(Path("/nonexistent-w248-guard")))
        # ENAMETOOLONG raises OSError from is_file/is_dir: the guards
        # answer False instead of raising.
        self.assertFalse(_safe_isfile(Path("/" + "x" * 5000)))
        self.assertFalse(_safe_isdir(Path("/" + "x" * 5000)))
        # Unreadable /nix/store shapes fail closed through the same guards.
        cands = _safe_glob("/nix/store", "*ghc-9.99*/bin/ghc")
        self.assertEqual(
            [c for c in cands if _safe_isfile(c)], [],
            "unexpected ghc-9.99 candidates under /nix/store",
        )

    def test_zero_hi_o(self) -> None:
        self.assertEqual(_stray_artifacts(), [])

    def test_stray_scan_covers_owned_trees_only(self) -> None:
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('STRAY_DIRS = ("native-hs", "tests")', text)
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            self.assertIn(suffix, text)

    def test_harness_pins_crypto_flag(self) -> None:
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('"-optl-lcrypto"', text,
                      "harness must pass -optl-lcrypto when linking CAS on Linux")
        self.assertIn('sys.platform', text)

    def test_no_bare_isfile_or_glob(self) -> None:
        # Every filesystem probe lives inside a `def _safe_*` guard that
        # fails closed on OSError; nowhere else may probe the disk.
        # (Tokens are split so this check does not match itself.)
        text = Path(__file__).read_text(encoding="utf-8")
        dots = (".",)
        tokens = [d + t for d in dots
                  for t in ("is_file()", "is_dir()", "glob(", "rglob(",
                            "exists()", "is_symlink()")]
        in_guard = False
        for line in text.splitlines():
            s = line.strip()
            if s.startswith("def "):
                in_guard = s.startswith("def _safe_")
                continue
            if in_guard:
                continue
            for token in tokens:
                self.assertNotIn(token, line,
                                 "bare %s outside a _safe_* guard" % token)


if __name__ == "__main__":
    unittest.main()
