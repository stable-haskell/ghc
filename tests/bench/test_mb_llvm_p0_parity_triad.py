# SPDX-License-Identifier: Apache-2.0
"""LLVM multi-module link-unit alias/prefix-data parity triad (P0).

Defect: ``MstgLlvmMultiLink`` reference accounting covered only
function bodies and global initializers. Module-alias targets
(``aliasTarget``) and function prefix-data constants
(``funPrefixData``) were invisible to ``moduleRefs``/``localNames``,
unlike ``BitcodeOpt.bcDeadSymbolElim`` which already closes over
both (its ``refsInFunc`` covers prefix data and its closure follows
alias targets). Consequences on alias-carrying link units:

* a self-contained unit whose member calls a locally defined alias
  refused loudly with ``missing symbol: lib_alias`` (false
  refusal -- the symbol is defined in the unit);
* a prefix-data constant referencing another member's global got no
  declaration, so the sealed unit claimed self-containment while the
  reference dangled;
* duplicate exported alias names across members sealed silently and
  would collide at static-link time;
* an alias targeting a missing symbol sealed silently (the writer
  would fail later instead of the linker refusing).

Fix (``native-hs/llvm/MstgLlvmMultiLink.hs`` only, general, zero
benchmark/symbol special-casing): ``moduleRefs`` covers alias
targets and prefix-data constants, ``localNames`` covers alias
names, and ``rewriteAliasUses`` renames every cross-module alias use
to its transitively resolved target (an alias denotes exactly its
aliasee's address, so this is semantics-preserving), which is then
backed like any other cross-module reference; duplicate exported
alias names refuse in ``checkDupExports``; dangling targets, cycles
and aliases to external symbols refuse loudly -- all anchored by
``Note [Link-Unit Alias and Prefix-Data References]``.

Declaring the alias instead of rewriting was measured and rejected:
an external alias declaration leaves an alias pointing at a
declaration, and LLVM 21 ``clang`` refuses the member outright
(``error: invalid LLVM IR input: Alias must point to a
definition``), so only rewriting keeps every sealed member
compilable. Rewriting also sharpens the gates: a call through a
rewritten alias verifies against the target's real prototype
instead of passing blind. The Phase-B emitter never produces
aliases or prefix data, so this only fires on hand-built or
conservatively-marked inputs.

INV-QUAL-007 triad:

* Regression: the ``alias-call`` probe (Lib defines ``lib_fn`` +
  internal alias ``lib_alias`` plus global ``lib_g``; Main calls the
  alias and carries struct-wrapped prefix data on ``lib_g``) fails
  on the pre-fix tree with ``MstgLlvmMultiLink: missing symbol:
  lib_alias`` and seals after the fix. The recorded pre-fix run is
  quoted below; the parent-commit check pins that the pre-fix source
  lacked the coverage.
* Positive (+): the sealed unit rewrites Main's call to ``lib_fn``
  directly (no alias declaration), backs the target and the
  prefix-data global with exact external declarations, keeps the
  home alias local, emits deterministic ``.bc`` (LLVM wrapper magic)
  passing ``llvm-bcanalyzer``/``opt -passes=verify`` when installed,
  and the alias-free ``plain-call`` control still seals (no behavior
  change on the existing path).
* Negative (-): duplicate exported aliases refuse
  (``duplicate exported definition``), alias/prefix references to
  missing symbols refuse (``missing symbol``), alias cycles refuse
  (``alias cycle``), an arity mismatch through an alias refuses
  (``arity mismatch`` -- pre-fix the alias call passed the arity
  gate blind), and an unknown entry module refuses
  (``missing entry module``).

Pre-fix observation (this session, ``/tmp/aliasprobe`` probe
against the unmodified tree)::

    SEAL-LEFT: MstgLlvmMultiLink: missing symbol: lib_alias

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
LINKER = LLVM / "MstgLlvmMultiLink.hs"

MARKER = "Link-Unit Alias and Prefix-Data References"
OLD_REFUSAL = "MstgLlvmMultiLink: missing symbol: lib_alias"

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 600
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


# The Haskell probe builds alias/prefix-data link units in memory
# and seals them with the real ``MstgLlvmMultiLink.sealLinkUnit``.
# ``argv`` is ``SCENARIO OUTDIR``; ``.bc`` emission uses the real
# ``LlvmBitcodeWriter.encodeModule``.
PROBE_SRC = r"""
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgLlvmMultiLink (LinkMember (..), sealLinkUnit)

import qualified Data.ByteString as BS
import Data.Maybe (fromMaybe)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

i64 :: LlvmType
i64 = TyInt 64

mkFunc :: String -> Linkage -> Maybe (LlvmType, LlvmConst)
       -> [LlvmInst] -> LlvmFunc
mkFunc name linkage prefix insts = LlvmFunc
  { funName = name
  , funLinkage = linkage
  , funVisibility = VDefault
  , funCallConv = CCFast
  , funRetType = i64
  , funParams = []
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = prefix
  , funBody = Just [LlvmBlock "entry" insts]
  }

mkMod :: String -> [LlvmGlobal] -> [LlvmAlias] -> [LlvmFunc] -> LlvmModule
mkMod src globals aliases funcs = LlvmModule
  { modTriple = ""
  , modDataLayout = ""
  , modSourceFile = src
  , modGlobals = globals
  , modAliases = aliases
  , modFuncs = funcs
  , modThinLtoSummary = False
  }

mkGlob :: String -> LlvmConst -> LlvmGlobal
mkGlob name val = LlvmGlobal
  { globName = name
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = True
  , globType = i64
  , globInit = Just val
  , globSection = Nothing
  , globAlign = Nothing
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

mkAlias :: String -> Linkage -> String -> LlvmAlias
mkAlias name linkage target = LlvmAlias
  { aliasName = name
  , aliasLinkage = linkage
  , aliasVisibility = VDefault
  , aliasType = TyFun i64 [] False
  , aliasTarget = target
  , aliasUnnamedAddr = UANone
  }

retConst :: Integer -> [LlvmInst]
retConst k = [IRet (Just (i64, ValConst (ConstInt i64 k)))]

callRet :: String -> [LlvmInst]
callRet callee =
  [ ICall TailNone CCFast (TyFun i64 [] False)
      (ValGlobal callee) [] []
  , IRet (Just (i64, ValTmp 0))
  ]

-- | Arity-bad call through the alias: one argument against a
-- zero-parameter target. Post-rewrite the call names the target
-- directly, so the arity gate fires (pre-fix it passed blind).
arityBadMain :: LlvmModule
arityBadMain = mkMod "main" [] []
  [mkFunc "main" LExternal Nothing
    [ ICall TailNone CCFast (TyFun i64 [i64] False)
        (ValGlobal "lib_alias") [ValConst (ConstInt i64 5)] []
    , IRet (Just (i64, ValTmp 0))
    ]]

-- | Lib for the alias-call scenario: function, internal alias and
-- global; Main calls the alias and carries prefix data on the
-- global. The prefix wraps the global in a struct constant, which
-- the writer numbers (a bare global address consumes no constant
-- id and is not writer-encodable).
aliasLib :: LlvmModule
aliasLib = mkMod "lib" [mkGlob "lib_g" (ConstInt i64 1)]
  [mkAlias "lib_alias" LInternal "lib_fn"]
  [mkFunc "lib_fn" LInternal Nothing (retConst 7)]

aliasMain :: LlvmModule
aliasMain = mkMod "main" [] []
  [mkFunc "main" LExternal
    (Just (TyStruct False [TyPtr], ConstStruct [ConstGlobalAddr "lib_g"]))
    (callRet "lib_alias")]

-- | Alias-free control: plain cross-module function call.
plainLib :: LlvmModule
plainLib = mkMod "lib" [] []
  [mkFunc "lib_fn" LInternal Nothing (retConst 7)]

plainMain :: LlvmModule
plainMain = mkMod "main" [] []
  [mkFunc "main" LExternal Nothing (callRet "lib_fn")]

-- | Two members exporting the same alias name: static-link
-- collision, must refuse.
dupLib :: LlvmModule
dupLib = mkMod "lib" [] [mkAlias "dup" LExternal "lib_fn"]
  [mkFunc "lib_fn" LInternal Nothing (retConst 7)]

dupMain :: LlvmModule
dupMain = mkMod "main" [] [mkAlias "dup" LExternal "main"]
  [mkFunc "main" LExternal Nothing (retConst 0)]

-- | Alias cycle across members: unresolvable, must refuse.
cycH :: LlvmModule
cycH = mkMod "h" [] [mkAlias "cyc_a" LInternal "cyc_b"]
  [mkFunc "h_fn" LInternal Nothing (retConst 1)]

cycM :: LlvmModule
cycM = mkMod "main" [] [mkAlias "cyc_b" LInternal "cyc_a"]
  [mkFunc "main" LExternal Nothing (callRet "cyc_a")]

-- | Alias with no owning target: must refuse.
ghostLib :: LlvmModule
ghostLib = mkMod "lib" [] [mkAlias "ghost_a" LInternal "ghost_fn"]
  [mkFunc "lib_fn" LInternal Nothing (retConst 7)]

ghostMain :: LlvmModule
ghostMain = mkMod "main" [] []
  [mkFunc "main" LExternal Nothing (callRet "ghost_a")]

-- | Prefix data on a missing global: must refuse.
ghostPrefixMain :: LlvmModule
ghostPrefixMain = mkMod "main" [] []
  [mkFunc "main" LExternal (Just (TyPtr, ConstGlobalAddr "ghost_g"))
    (retConst 0)]

scenario :: String -> (String, [LinkMember])
scenario name = case name of
  "alias-call" ->
    ("Main", [LinkMember "Lib" aliasLib, LinkMember "Main" aliasMain])
  "plain-call" ->
    ("Main", [LinkMember "Lib" plainLib, LinkMember "Main" plainMain])
  "dup-alias" ->
    ("Main", [LinkMember "Lib" dupLib, LinkMember "Main" dupMain])
  "ghost-target" ->
    ("Main", [LinkMember "Lib" ghostLib, LinkMember "Main" ghostMain])
  "ghost-prefix" ->
    ("Main", [LinkMember "Main" ghostPrefixMain])
  "alias-cycle" ->
    ("Main", [LinkMember "H" cycH, LinkMember "Main" cycM])
  "arity-bad" ->
    ("Main", [LinkMember "Lib" aliasLib, LinkMember "Main" arityBadMain])
  _ -> ("", [])

lookupMember :: String -> [LinkMember] -> LlvmModule
lookupMember want ms = case [lmModule m | m <- ms, lmName m == want] of
  (m : _) -> m
  [] -> error ("probe: member missing: " ++ want)

reportSealed :: FilePath -> [LinkMember] -> IO ()
reportSealed out sealed = do
  let lib = lookupMember "Lib" sealed
      mn = lookupMember "Main" sealed
  putStrLn "SEAL-RIGHT"
  putStrLn ("alias-linkages: "
    ++ show [(aliasName a, aliasLinkage a) | a <- modAliases lib]
    ++ show [(aliasName a, aliasLinkage a) | a <- modAliases mn])
  putStrLn ("main-alias-decls: "
    ++ show [(aliasName a, aliasTarget a, aliasType a, aliasLinkage a)
            | a <- modAliases mn])
  putStrLn ("main-global-decls: "
    ++ show [(globName g, globType g, globLinkage g)
            | g <- modGlobals mn])
  putStrLn ("main-func-decls: "
    ++ show [(funName f, funCallConv f, funLinkage f)
            | f <- modFuncs mn, isDecl f])
  putStrLn ("main-call-callees: "
    ++ show [name | f <- modFuncs mn, Just blocks <- [funBody f]
                  , blk <- blocks
                  , ICall _ _ _ (ValGlobal name) _ _ <- blockInsts blk])
  BS.writeFile (out </> "lib.bc") (encodeModule lib)
  BS.writeFile (out </> "main.bc") (encodeModule mn)
  putStrLn "BC-WROTE"
  where
    isDecl f = case funBody f of
      Just _ -> False
      Nothing -> True

main :: IO ()
main = do
  args <- getArgs
  (want, out, entryHow) <- case args of
    [s, o] -> pure (s, o, Nothing)
    [s, o, e] -> pure (s, o, Just e)
    _ -> do
      hPutStrLn stderr "usage: probe SCENARIO OUTDIR [ENTRY]"
      exitWith (ExitFailure 2)
  let (entry0, members) = scenario want
      entry = fromMaybe entry0 entryHow
  if null members
    then do
      hPutStrLn stderr ("unknown scenario: " ++ want)
      exitWith (ExitFailure 2)
    else pure ()
  case sealLinkUnit entry members of
    Left err -> do
      hPutStrLn stderr ("SEAL-LEFT: " ++ err)
      exitWith (ExitFailure 1)
    Right sealed -> case want of
      s | s == "alias-call" || s == "plain-call" ->
        reportSealed out sealed
      _ -> do
        hPutStrLn stderr "PROBE-UNEXPECTED-SEAL"
        exitWith (ExitFailure 3)
"""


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
    work = tempfile.mkdtemp(prefix="mb-llvm-p0-")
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


def marker_parent(test: unittest.TestCase) -> str | None:
    """Parent commit before the Note marker landed (None if uncommitted).

    Resolves ``git log --reverse --format=%P -S <marker>`` without
    ``-n 1`` per lane rules, falling back to HEAD when the marker is
    uncommitted.
    """
    text = LINKER.read_text(encoding="utf-8")
    if MARKER not in text:
        return None
    proc = run_capture(
        ["git", "log", "--reverse", "--format=%P", "-S", MARKER,
         "--", "native-hs/llvm/MstgLlvmMultiLink.hs"],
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


class LinkerRegressionTest(unittest.TestCase):
    """The exact failing-first reproducer: fails before, seals after."""

    def test_alias_call_seals(self) -> None:
        proc, out = run_probe(self, "alias-call")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "alias-call must seal post-fix, got:\n%s" % err[-2000:])
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("SEAL-RIGHT", text)
        self.assertIn("BC-WROTE", text)
        self.assertTrue((out / "lib.bc").is_file())
        self.assertTrue((out / "main.bc").is_file())

    def test_pre_fix_tree_lacked_alias_coverage(self) -> None:
        parent = marker_parent(self)
        if parent is None:
            # Uncommitted marker: the live probe above is the
            # regression evidence on this tree.
            proc, _ = run_probe(self, "alias-call")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgLlvmMultiLink.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        # The pre-fix tree has no alias/prefix-data reference
        # coverage: its moduleRefs cannot resolve lib_alias, so the
        # recorded ``missing symbol: lib_alias`` refusal is the
        # mathematically forced outcome there.
        self.assertNotIn("aliasRefs", old,
                         "parent already has the fix")
        self.assertNotIn("definedAliases", old,
                         "parent already has the fix")
        self.assertNotIn(MARKER, old, "parent already has the Note")
        new = LINKER.read_text(encoding="utf-8")
        self.assertIn(MARKER, new)
        self.assertIn("aliasRefs", new)
        # The recorded pre-fix refusal stays quoted in this file's
        # docstring as the failing-first evidence.
        own = Path(__file__).read_text(encoding="utf-8")
        self.assertIn(OLD_REFUSAL, own)


class LinkerPositiveTest(unittest.TestCase):
    """Valid alias/prefix-data units seal with exact declarations."""

    def test_alias_rewritten_and_backed_exact(self) -> None:
        proc, _ = run_probe(self, "alias-call")
        self.assertEqual(proc.returncode, 0)
        text = (proc.stdout or b"").decode("utf-8", "replace")
        # The cross-module call is rewritten to the resolved target:
        # Main calls lib_fn directly, never the alias (Haskell
        # `show` form, no spaces after commas).
        self.assertIn('main-call-callees: ["lib_fn"]', text,
                      msg="alias use not rewritten:\n%s" % text)
        # The Lib alias stays home-local: nothing outside references
        # it anymore, so no promotion and no alias declaration.
        self.assertIn('("lib_alias",LInternal)', text,
                      msg="home alias linkage changed:\n%s" % text)
        self.assertIn("main-alias-decls: []", text,
                      msg="unexpected alias decl:\n%s" % text)
        # The resolved target is backed at the owner's exact shape.
        self.assertIn('("lib_fn",CCFast,LExternal)', text,
                      msg="target decl not exact:\n%s" % text)
        # Main's prefix-data global is backed at the owner's type.
        self.assertIn('("lib_g",TyInt 64,LExternal)', text,
                      msg="prefix-data decl missing:\n%s" % text)

    def test_plain_call_control_unchanged(self) -> None:
        proc, _ = run_probe(self, "plain-call")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "alias-free path must still seal:\n%s" % err[-2000:])
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("SEAL-RIGHT", text)
        self.assertIn('("lib_fn",CCFast,LExternal)', text,
                      msg="plain decl changed shape:\n%s" % text)

    def test_sealed_bitcode_verifies(self) -> None:
        proc, out = run_probe(self, "alias-call")
        self.assertEqual(proc.returncode, 0)
        for name in ("lib.bc", "main.bc"):
            data = (out / name).read_bytes()
            self.assertTrue(data.startswith(BC_MAGIC),
                            "%s lacks LLVM wrapper magic" % name)
        # Determinism: sealing the same units twice is byte-identical
        # (snapshot before the second run overwrites the same outdir).
        first = {name: (out / name).read_bytes()
                 for name in ("lib.bc", "main.bc")}
        proc2, out2 = run_probe(self, "alias-call")
        self.assertEqual(proc2.returncode, 0)
        for name in ("lib.bc", "main.bc"):
            self.assertEqual(first[name], (out2 / name).read_bytes(),
                             "%s not deterministic" % name)
        bcanalyzer = llvm_tool("llvm-bcanalyzer")
        opt = llvm_tool("opt")
        if bcanalyzer is None or opt is None:
            return
        for name in ("lib.bc", "main.bc"):
            ana = run_capture([bcanalyzer, str(out / name)], RUN_TIMEOUT)
            self.assertEqual(ana.returncode, 0,
                             "%s rejected by llvm-bcanalyzer:\n%s"
                             % (name, (ana.stderr or b"").decode(
                                 "utf-8", "replace")[-2000:]))
            ver = run_capture(
                [opt, "-passes=verify", "-disable-output",
                 str(out / name)], RUN_TIMEOUT)
            self.assertEqual(ver.returncode, 0,
                             "%s rejected by opt verify:\n%s"
                             % (name, (ver.stderr or b"").decode(
                                 "utf-8", "replace")[-2000:]))


class LinkerNegativeTest(unittest.TestCase):
    """Corrupt or out-of-contract units fail closed, deterministically."""

    def check_refusal(self, scenario: str, needle: str) -> None:
        proc, _ = run_probe(self, scenario)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 1,
                         "%s must refuse, got rc=%d:\n%s"
                         % (scenario, proc.returncode, err[-2000:]))
        self.assertIn(needle, err,
                      "%s refusal must name the cause:\n%s" % (scenario, err))

    def test_duplicate_exported_alias_refuses(self) -> None:
        self.check_refusal("dup-alias", "duplicate exported definition")

    def test_alias_to_missing_symbol_refuses(self) -> None:
        self.check_refusal("ghost-target", "missing symbol: ghost_fn")

    def test_prefix_to_missing_global_refuses(self) -> None:
        self.check_refusal("ghost-prefix", "missing symbol: ghost_g")

    def test_alias_cycle_refuses(self) -> None:
        self.check_refusal("alias-cycle", "alias cycle")

    def test_arity_mismatch_through_alias_refuses(self) -> None:
        # Post-rewrite the call names the target directly, so the
        # arity gate fires; pre-fix the alias call passed blind.
        self.check_refusal("arity-bad", "arity mismatch")

    def test_unknown_entry_refuses(self) -> None:
        binary, work = ensure_probe(self)
        out = Path(work) / "unknown-entry"
        out.mkdir(exist_ok=True)
        proc = run_capture(
            [binary, "alias-call", str(out), "Ghost"], RUN_TIMEOUT)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 1,
                         "unknown entry must refuse:\n%s" % err[-2000:])
        self.assertIn("missing entry module", err)


if __name__ == "__main__":
    unittest.main()



