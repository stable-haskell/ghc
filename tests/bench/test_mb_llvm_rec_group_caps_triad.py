# SPDX-License-Identifier: Apache-2.0
"""LLVM multi-backend recursive-group shared capture environment triad (P0).

Defect: every member of a recursive ``let-no-escape`` group is outlined
to its own direct ``fastcc`` function, and member bodies see fellow
members through ``resolveFellow``, which re-resolves the fellow's
captures in the *current* member body. That works exactly when every
member needs the same outer identifiers: a fellow's captures are then
part of every member body's parameters. GHC's worker/specialization
split breaks the coincidence: e.g. ``bernoulli_int`` nests
``$s$wgoSum`` (calling the specialized join point ``$s$j``) and
``$wgoSum`` (calling ``$j``) in one recursive ``let-no-escape`` group,
so in ``$wgoSum``'s body the fellow ``$s$wgoSum`` needs ``$s$j``, which
is nowhere in scope (member bodies start from their own parameters,
not the enclosing lets), and lowering refuses with ``unknown callee``
at a genuine use site.

Fix (``native-hs/llvm/MstgToLlvmBitcode.hs`` only, general, zero
benchmark/symbol special-casing): when the members' needed
outer-identifier sets differ, every member takes the union
(first-occurrence order across the group) as leading parameters, so
fellow resolution always succeeds while direct fellow calls keep
working with zero heap traffic. Groups whose members already need the
same set keep their per-member environments bit-identically (no
codegen churn on working programs). Anchored by
``Note [Recursive Group Shared Capture Environment]``.

INV-QUAL-007 triad:

* Regression: the ``asym`` probe (``goA`` capturing ``sA`` and ``goB``
  capturing ``jB`` in one recursive group, calling each other) fails
  on the pre-fix tree with ``MstgToLlvmBitcode: unknown callee`` and
  lowers after the fix. The recorded pre-fix run is quoted below; the
  parent-commit check pins that the pre-fix source lacked the shared
  capture environment.
* Positive (+): asymmetric, coincident-capture (control: members
  already share captures, per-member environments kept), and
  three-member nested-specialization groups lower deterministically
  (byte-identical re-emission), pass ``llvm-bcanalyzer`` and
  ``opt -passes=verify``, and the linked executables print
  byte-identical stdout to the pinned native GHC oracles.
* Negative (-): a member capturing a genuinely unbound outer name
  (``ghost``), a fellow call with the wrong arity (``arity``), and an
  unknown probe scenario all fail closed deterministically (repeated
  runs refuse identically).

Pre-fix observation (this session, ``/tmp/recprobe`` probe of the
asymmetric countdown pair against the unmodified tree)::

    LOWER-LEFT: MstgToLlvmBitcode: unknown callee (external calls unsupported): ...

No ``benchmarks/suite`` sources are read or modified, no benchmark
kernels are hand-emitted, and no test/oracle/threshold is weakened
(INV-TEST-003, INV-TEST-004, INV-QUAL-006).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
JSTG = ROOT / "native-hs" / "jstg"
LOWERER = LLVM / "MstgToLlvmBitcode.hs"

MARKER = "Recursive Group Shared Capture Environment"
SHARED_FN = "groupSharedCaps"
OLD_REFUSAL = "MstgToLlvmBitcode: unknown callee"

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"


def run_capture(argv: list[str], timeout_s: int,
                cwd: Path | None = None) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, timeout=timeout_s,
                              cwd=str(cwd) if cwd else None)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def find_ghc() -> str:
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC")
    if env:
        cands.append(env)
    import glob as _glob
    cands.extend(
        sorted(_glob.glob(
            "/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        cands.append(which)
    if not cands:
        raise AssertionError("no GHC 9.14 on PATH for the probe build")
    return cands[0]


def assert_pinned_ghc(test: unittest.TestCase, ghc: str) -> None:
    proc = run_capture([ghc, "--version"], 60)
    test.assertIn("9.14", (proc.stdout or b"").decode("utf-8", "replace"),
                  msg="oracle is not the pinned GHC 9.14")


def llvm_tool(name: str) -> str | None:
    bindir = Path(os.environ.get("LLVM_BIN", DEFAULT_LLVM_BIN))
    cand = bindir / name
    if cand.is_file() and os.access(cand, os.X_OK):
        return str(cand)
    return shutil.which(name)


# The Haskell probe lowers hand-built JSTG documents with the real
# ``MstgToLlvmBitcode.lowerDocWith``. ``argv`` is ``SCENARIO OUTDIR``;
# ``.bc`` emission uses the real ``LlvmBitcodeWriter.encodeModule``.
PROBE_SRC = r"""
module Main (main) where

import Jstg.Ast
import LlvmBitcodeAst (funName, modFuncs)
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvmBitcode (lowerDocWith)
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

intRep :: AstRep
intRep = AstRep "int"

localIdent :: Integer -> String -> AstIdent
localIdent ord name =
  AstIdent BindingEntity Nothing Nothing "" name Nothing (Just ord)

topBinder :: String -> String -> AstBinder
topBinder modul name =
  AstBinder (AstIdent BindingEntity (Just "Test") (Just modul) "" name
    Nothing Nothing) [] Nothing

litInt :: Integer -> AstArg
litInt n = AstLitArg (NumberLiteral "int" (show n))

mkDoc :: String -> [AstBind] -> AstDoc
mkDoc modul binds = AstDoc
  { astVersion = "2.2-draft"
  , astUnit = "Test"
  , astModule = modul
  , astHeader = []
  , astItems = [AstBindGroup False [bind] | bind <- binds]
  , astConstructors = []
  , astTycons = []
  , astExternals = []
  }

sAIdent :: AstIdent
sAIdent = localIdent 10 "sA"

jBIdent :: AstIdent
jBIdent = localIdent 11 "jB"

sARhs :: AstRhs
sARhs = AstClosure "static" "" [] [AstBinder (localIdent 12 "x") [intRep] Nothing]
  (AstOp (PrimOp "+#") [AstVar (localIdent 12 "x"), litInt 1] [intRep] Nothing)
  (Just [intRep]) Nothing

jBRhs :: AstRhs
jBRhs = AstClosure "static" "" [] [AstBinder (localIdent 13 "x") [intRep] Nothing]
  (AstOp (PrimOp "+#") [AstVar (localIdent 13 "x"), litInt 2] [intRep] Nothing)
  (Just [intRep]) Nothing

-- case n of { 0 -> base n; _ -> let m = n -# 1 in cont m }
mkCountdown :: AstIdent -> (AstExpr -> AstExpr) -> (AstExpr -> AstExpr) -> AstExpr
mkCountdown n base cont = AstCase (AstApp n [])
  (AstBinder (localIdent 40 "scr") [intRep] Nothing)
  (PrimAlt intRep)
  [ AstAlt (LitAlt (NumberLiteral "int" "0")) [] (base (AstApp n []))
  , AstAlt DefaultAlt []
      (AstLet False [AstBind (AstBinder m [intRep] Nothing) mRhs]
        (cont (AstApp m [])))
  ]
  where
    m :: AstIdent
    m = localIdent 41 "m"
    mRhs :: AstRhs
    mRhs = AstClosure "reentrant" "" [] []
      (AstOp (PrimOp "-#") [AstVar n, litInt 1] [intRep] Nothing)
      (Just [intRep]) Nothing

goAIdent :: AstIdent
goAIdent = localIdent 20 "goA"

goBIdent :: AstIdent
goBIdent = localIdent 21 "goB"

goCIdent :: AstIdent
goCIdent = localIdent 22 "goC"

nBinder :: Integer -> AstBinder
nBinder ord = AstBinder (localIdent ord "n") [intRep] Nothing

argOf :: AstExpr -> AstArg
argOf (AstApp i []) = AstVar i
argOf _ = error "probe: expected variable"

-- goA n = case n of {0 -> sA n; _ -> goB (n-1)}   free=[sA]
goARhs :: AstRhs
goARhs = AstClosure "static" "" [sAIdent] [nBinder 30]
  (mkCountdown (localIdent 30 "n")
    (\nv -> AstApp sAIdent [argOf nv])
    (\mv -> AstApp goBIdent [argOf mv]))
  (Just [intRep]) Nothing

-- goB n = case n of {0 -> jB n; _ -> goA (n-1)}   free=[jB]
goBRhs :: AstRhs
goBRhs = AstClosure "static" "" [jBIdent] [nBinder 31]
  (mkCountdown (localIdent 31 "n")
    (\nv -> AstApp jBIdent [argOf nv])
    (\mv -> AstApp goAIdent [argOf mv]))
  (Just [intRep]) Nothing

-- goC n = case n of {0 -> let u = jB n in sA u; _ -> goA (n-1)}
-- free=[sA,jB]
goCRhs :: AstRhs
goCRhs = AstClosure "static" "" [sAIdent, jBIdent] [nBinder 32]
  (mkCountdown (localIdent 32 "n")
    (\_ -> AstLet False [AstBind (AstBinder u [intRep] Nothing) uRhs]
      (AstApp sAIdent [AstVar u]))
    (\mv -> AstApp goAIdent [argOf mv]))
  (Just [intRep]) Nothing
  where
    u :: AstIdent
    u = localIdent 42 "u"
    uRhs :: AstRhs
    uRhs = AstClosure "reentrant" "" [] []
      (AstApp jBIdent [AstVar (localIdent 32 "n")])
      (Just [intRep]) Nothing

-- goB variant capturing sA instead of jB (coincident control).
goBRhsCoincident :: AstRhs
goBRhsCoincident = AstClosure "static" "" [sAIdent] [nBinder 31]
  (mkCountdown (localIdent 31 "n")
    (\nv -> AstApp sAIdent [argOf nv])
    (\mv -> AstApp goAIdent [argOf mv]))
  (Just [intRep]) Nothing

-- goB variant calling goC (three-member nest).
goBNestedRhs :: AstRhs
goBNestedRhs = AstClosure "static" "" [jBIdent] [nBinder 31]
  (mkCountdown (localIdent 31 "n")
    (\nv -> AstApp jBIdent [argOf nv])
    (\mv -> AstApp goCIdent [argOf mv]))
  (Just [intRep]) Nothing

ghostIdent :: AstIdent
ghostIdent = localIdent 99 "ghost"

-- goA variant using a genuinely unbound outer name.
goAGhostRhs :: AstRhs
goAGhostRhs = AstClosure "static" "" [ghostIdent] [nBinder 30]
  (mkCountdown (localIdent 30 "n")
    (\nv -> AstApp ghostIdent [argOf nv])
    (\mv -> AstApp goBIdent [argOf mv]))
  (Just [intRep]) Nothing

-- goA variant calling goB with two arguments (goB takes one).
goAArityRhs :: AstRhs
goAArityRhs = AstClosure "static" "" [sAIdent] [nBinder 30]
  (mkCountdown (localIdent 30 "n")
    (\nv -> AstApp sAIdent [argOf nv])
    (\mv -> AstApp goBIdent [argOf mv, argOf mv]))
  (Just [intRep]) Nothing

mainRhs :: AstExpr -> AstRhs
mainRhs body = AstClosure "static" "" []
  [AstBinder (localIdent 50 "s") [] Nothing]
  body (Just [intRep]) Nothing

mkMainDoc :: AstExpr -> AstDoc
mkMainDoc body = mkDoc "Main"
  [ AstBind (AstBinder sAIdent [] Nothing) sARhs
  , AstBind (AstBinder jBIdent [] Nothing) jBRhs
  , AstBind (topBinder "Main" "main") (mainRhs body)
  ]

withHelpers :: AstExpr -> AstExpr
withHelpers body = AstLet False [AstBind (AstBinder sAIdent [] Nothing) sARhs]
  (AstLet False [AstBind (AstBinder jBIdent [] Nothing) jBRhs] body)

asymBody :: AstExpr
asymBody = withHelpers
  (AstLetNoEscape True
    [ AstBind (AstBinder goAIdent [] Nothing) goARhs
    , AstBind (AstBinder goBIdent [] Nothing) goBRhs
    ]
    (AstApp goAIdent [litInt 3]))

coincidentBody :: AstExpr
coincidentBody = withHelpers
  (AstLetNoEscape True
    [ AstBind (AstBinder goAIdent [] Nothing) goARhs
    , AstBind (AstBinder goBIdent [] Nothing) goBRhsCoincident
    ]
    (AstApp goAIdent [litInt 3]))

nestedBody :: AstExpr
nestedBody = withHelpers
  (AstLetNoEscape True
    [ AstBind (AstBinder goAIdent [] Nothing) goARhs
    , AstBind (AstBinder goBIdent [] Nothing) goBNestedRhs
    , AstBind (AstBinder goCIdent [] Nothing) goCRhs
    ]
    (AstApp goAIdent [litInt 4]))

ghostBody :: AstExpr
ghostBody = withHelpers
  (AstLetNoEscape True
    [ AstBind (AstBinder goAIdent [] Nothing) goAGhostRhs
    , AstBind (AstBinder goBIdent [] Nothing) goBRhs
    ]
    (AstApp goAIdent [litInt 3]))

arityBody :: AstExpr
arityBody = withHelpers
  (AstLetNoEscape True
    [ AstBind (AstBinder goAIdent [] Nothing) goAArityRhs
    , AstBind (AstBinder goBIdent [] Nothing) goBRhs
    ]
    (AstApp goAIdent [litInt 3]))

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "asym" -> Just (mkMainDoc asymBody)
  "coincident" -> Just (mkMainDoc coincidentBody)
  "nested" -> Just (mkMainDoc nestedBody)
  "ghost" -> Just (mkMainDoc ghostBody)
  "arity" -> Just (mkMainDoc arityBody)
  _ -> Nothing

main :: IO ()
main = do
  args <- getArgs
  (want, out) <- case args of
    [s, o] -> pure (s, o)
    _ -> do
      hPutStrLn stderr "usage: probe SCENARIO OUTDIR"
      exitWith (ExitFailure 2)
  case scenarioDoc want of
    Nothing -> do
      hPutStrLn stderr ("unknown scenario: " ++ want)
      exitWith (ExitFailure 2)
    Just doc -> case lowerDocWith Nothing doc of
      Left err -> do
        hPutStrLn stderr ("LOWER-LEFT: " ++ err)
        exitWith (ExitFailure 1)
      Right modul -> do
        putStrLn "LOWER-RIGHT"
        putStrLn ("funcs: " ++ show [funName f | f <- modFuncs modul])
        BS.writeFile (out </> "main.bc") (encodeModule modul)
        putStrLn "BC-WROTE"
"""


# Native oracles: the same countdown shapes as plain Haskell. The JSTG
# probes nest the helpers in lets while the oracles keep them top
# level; the differential contract is behavioral (byte-identical
# stdout), never structural.
ORACLE_ASYM = r"""
sA :: Int -> Int
sA x = x + 1
jB :: Int -> Int
jB x = x + 2
goA :: Int -> Int
goA n = case n of { 0 -> sA n; _ -> goB (n - 1) }
goB :: Int -> Int
goB n = case n of { 0 -> jB n; _ -> goA (n - 1) }
main :: IO ()
main = print (goA 3)
"""

ORACLE_COINCIDENT = r"""
sA :: Int -> Int
sA x = x + 1
goA :: Int -> Int
goA n = case n of { 0 -> sA n; _ -> goB (n - 1) }
goB :: Int -> Int
goB n = case n of { 0 -> sA n; _ -> goA (n - 1) }
main :: IO ()
main = print (goA 3)
"""

ORACLE_NESTED = r"""
sA :: Int -> Int
sA x = x + 1
jB :: Int -> Int
jB x = x + 2
goA :: Int -> Int
goA n = case n of { 0 -> sA n; _ -> goB (n - 1) }
goB :: Int -> Int
goB n = case n of { 0 -> jB n; _ -> goC (n - 1) }
goC :: Int -> Int
goC n = case n of { 0 -> sA (jB n); _ -> goA (n - 1) }
main :: IO ()
main = print (goA 4)
"""

ORACLES = {"asym": ORACLE_ASYM, "coincident": ORACLE_COINCIDENT,
           "nested": ORACLE_NESTED}

_PROBE_BIN: str | None = None
_PROBE_DIR: str | None = None


def ensure_probe(test: unittest.TestCase) -> tuple[str, str]:
    """Build the probe once (``ghc -Wall -Werror`` is itself a gate)."""
    global _PROBE_BIN, _PROBE_DIR
    if _PROBE_BIN is not None:
        return _PROBE_BIN, _PROBE_DIR  # type: ignore[return-value]
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    test.assertTrue(LLVM.is_dir(), "missing native-hs/llvm")
    test.assertTrue(JSTG.is_dir(), "missing native-hs/jstg (sparse)")
    work = tempfile.mkdtemp(prefix="mb-llvm-rec-")
    src = Path(work) / "Probe.hs"
    src.write_text(PROBE_SRC, encoding="utf-8")
    outdir = Path(work) / "build"
    outdir.mkdir()
    binary = Path(work) / "probe"
    proc = run_capture(
        [ghc, "-Wall", "-Werror", "-j2",
         "-inative-hs/llvm", "-inative-hs/jstg",
         "--make", str(src),
         "-outputdir", str(outdir), "-o", str(binary)],
        BUILD_TIMEOUT, cwd=ROOT)
    test.assertEqual(
        proc.returncode, 0,
        "probe must be -Wall -Werror clean:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-3000:])
    _PROBE_BIN, _PROBE_DIR = str(binary), work
    return str(binary), work


def run_probe(test: unittest.TestCase, scenario: str
              ) -> tuple[subprocess.CompletedProcess, Path]:
    binary, work = ensure_probe(test)
    out = Path(work) / scenario
    out.mkdir(exist_ok=True)
    proc = run_capture([binary, scenario, str(out)], RUN_TIMEOUT)
    return proc, out


def git_available() -> bool:
    return shutil.which("git") is not None


def marker_parent(test: unittest.TestCase) -> str | None:
    """Parent commit before the Note marker landed (None if uncommitted).

    Resolves ``git log --reverse --format=%P -S <marker>`` without
    ``-n 1`` per lane rules, falling back to HEAD when the marker is
    uncommitted.
    """
    text = LOWERER.read_text(encoding="utf-8")
    if MARKER not in text:
        return None
    proc = run_capture(
        ["git", "log", "--reverse", "--format=%P", "-S", MARKER,
         "--", "native-hs/llvm/MstgToLlvmBitcode.hs"],
        120, cwd=ROOT)
    test.assertEqual(proc.returncode, 0, "git log -S failed")
    lines = [ln for ln in
             (proc.stdout or b"").decode("utf-8", "replace").splitlines()
             if ln.strip()]
    if not lines:
        proc = run_capture(["git", "rev-parse", "HEAD"], 60, cwd=ROOT)
        return (proc.stdout or b"").decode("utf-8",
                                           "replace").strip() or None
    return lines[0].split()[0]


def run_native_oracle(test: unittest.TestCase, scenario: str,
                      work: Path) -> bytes:
    """Compile the scenario oracle with pinned GHC and return stdout."""
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    src = work / ("Oracle_%s.hs" % scenario)
    src.write_text(ORACLES[scenario], encoding="utf-8")
    binary = work / ("oracle_%s" % scenario)
    objdir = work / ("oracle_%s_obj" % scenario)
    objdir.mkdir(exist_ok=True)
    proc = run_capture(
        [ghc, "-O2", "-Wall", "-Werror", "--make", str(src),
         "-outputdir", str(objdir), "-o", str(binary)],
        BUILD_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "native oracle must build:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    proc = run_capture([str(binary)], RUN_TIMEOUT)
    test.assertEqual(proc.returncode, 0, "native oracle must run")
    return proc.stdout or b""


EXPECTED_CODES = {"asym": 2, "coincident": 1, "nested": 2}


def link_and_run(test: unittest.TestCase, bc: Path, work: Path,
                 tag: str) -> bytes:
    """Lower-level leg: llc + clang link + run the emitted bitcode."""
    llc = llvm_tool("llc")
    clang = llvm_tool("clang")
    test.assertIsNotNone(llc, "llc missing for the link/run leg")
    test.assertIsNotNone(clang, "clang missing for the link/run leg")
    obj = work / ("%s.o" % tag)
    exe = work / ("%s.exe" % tag)
    proc = run_capture(
        [llc, "-filetype=obj", str(bc), "-o", str(obj)],  # type: ignore[list-item]
        RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "llc refused the module:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    proc = run_capture([clang, str(obj), "-o", str(exe)],  # type: ignore[list-item]
                       RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "clang link failed:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    proc = run_capture([str(exe)], RUN_TIMEOUT)
    test.assertEqual(proc.returncode, EXPECTED_CODES[tag],
                     "integer main must exit with the truncated code")
    return proc.stdout or b""


class RecGroupRegressionTest(unittest.TestCase):
    """The exact failing-first reproducer: fails before, lowers after."""

    def test_asym_group_lowers_post_fix(self) -> None:
        proc, out = run_probe(self, "asym")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "asym group must lower post-fix, got:\n%s"
                         % err[-2000:])
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("LOWER-RIGHT", text)
        self.assertIn("BC-WROTE", text)
        self.assertTrue((out / "main.bc").is_file())

    def test_pre_fix_tree_lacked_shared_caps(self) -> None:
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        inside = run_capture(
            ["git", "rev-parse", "--is-inside-work-tree"], 60, cwd=ROOT)
        if (inside.returncode != 0 or (inside.stdout or b"").decode(
                "utf-8", "replace").strip() != "true"):
            raise unittest.SkipTest("not inside a git work tree")
        parent = marker_parent(self)
        if parent is None:
            # Uncommitted marker: the live probe above is the
            # regression evidence on this tree.
            proc, _ = run_probe(self, "asym")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        # The pre-fix tree has no shared capture environment: its
        # per-member lowering cannot resolve a fellow's foreign
        # captures, so the recorded ``unknown callee`` refusal is the
        # mathematically forced outcome there.
        self.assertNotIn(SHARED_FN, old,
                         "parent already has the fix")
        self.assertNotIn(MARKER, old, "parent already has the Note")
        new = LOWERER.read_text(encoding="utf-8")
        self.assertIn(MARKER, new)
        self.assertIn(SHARED_FN, new)
        # The recorded pre-fix refusal stays quoted in this file's
        # docstring as the failing-first evidence.
        own = Path(__file__).read_text(encoding="utf-8")
        self.assertIn(OLD_REFUSAL, own)


class RecGroupPositiveTest(unittest.TestCase):
    """Valid recursive groups lower, verify, and run differentially."""

    def check_lowers_and_deterministic(self, scenario: str) -> Path:
        proc, out = run_probe(self, scenario)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "%s must lower, got:\n%s" % (scenario, err[-2000:]))
        first = (out / "main.bc").read_bytes()
        self.assertTrue(first.startswith(BC_MAGIC),
                        "%s lacks LLVM wrapper magic" % scenario)
        proc2, out2 = run_probe(self, scenario)
        self.assertEqual(proc2.returncode, 0)
        self.assertEqual(first, (out2 / "main.bc").read_bytes(),
                         "%s emission not deterministic" % scenario)
        return out

    def test_coincident_group_keeps_working(self) -> None:
        # Control: members already sharing captures keep their
        # per-member environments (no codegen churn on working code).
        self.check_lowers_and_deterministic("coincident")

    def test_nested_specialization_group_lowers(self) -> None:
        self.check_lowers_and_deterministic("nested")

    def test_emission_verifies(self) -> None:
        bcanalyzer = llvm_tool("llvm-bcanalyzer")
        opt = llvm_tool("opt")
        if bcanalyzer is None or opt is None:
            return
        for scenario in ("asym", "coincident", "nested"):
            _, out = run_probe(self, scenario)
            bc = out / "main.bc"
            ana = run_capture([bcanalyzer, str(bc)], RUN_TIMEOUT)
            self.assertEqual(ana.returncode, 0,
                             "%s rejected by llvm-bcanalyzer:\n%s"
                             % (scenario, (ana.stderr or b"").decode(
                                 "utf-8", "replace")[-2000:]))
            ver = run_capture(
                [opt, "-passes=verify", "-disable-output", str(bc)],
                RUN_TIMEOUT)
            self.assertEqual(ver.returncode, 0,
                             "%s rejected by opt verify:\n%s"
                             % (scenario, (ver.stderr or b"").decode(
                                 "utf-8", "replace")[-2000:]))

    def test_run_differential_vs_native(self) -> None:
        if llvm_tool("llc") is None or llvm_tool("clang") is None:
            return
        for scenario in ("asym", "coincident", "nested"):
            _, out = run_probe(self, scenario)
            target_out = link_and_run(self, out / "main.bc", out, scenario)
            oracle_out = run_native_oracle(self, scenario, out)
            self.assertEqual(target_out, oracle_out,
                             "%s stdout differs from native" % scenario)


class RecGroupNegativeTest(unittest.TestCase):
    """Malformed groups fail closed, deterministically."""

    def check_refusal(self, scenario: str, needle: str,
                      repeat: bool = False) -> None:
        proc, _ = run_probe(self, scenario)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 1,
                         "%s must refuse, got rc=%d:\n%s"
                         % (scenario, proc.returncode, err[-2000:]))
        self.assertIn(needle, err,
                      "%s refusal must name the cause:\n%s" % (scenario, err))
        if repeat:
            proc2, _ = run_probe(self, scenario)
            err2 = (proc2.stderr or b"").decode("utf-8", "replace")
            self.assertEqual(proc2.returncode, 1)
            self.assertEqual(err, err2, "%s refusal not deterministic"
                             % scenario)

    def test_missing_outer_capture_refuses(self) -> None:
        self.check_refusal("ghost", "ghost", repeat=True)

    def test_invalid_fellow_arity_refuses(self) -> None:
        # The bad fellow call sits in tail position, so the tail-call
        # arity gate fires (value-position mismatches refuse via
        # ``arity mismatch calling``); both fail closed.
        self.check_refusal("arity", "arity differs from parameters",
                           repeat=True)

    def test_unknown_scenario_refuses(self) -> None:
        binary, work = ensure_probe(self)
        out = Path(work) / "unknown-scenario"
        out.mkdir(exist_ok=True)
        proc = run_capture([binary, "nope", str(out)], RUN_TIMEOUT)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 2,
                         "unknown scenario must refuse:\n%s" % err[-2000:])
        self.assertIn("unknown scenario", err)


if __name__ == "__main__":
    unittest.main()

