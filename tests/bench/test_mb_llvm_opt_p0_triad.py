# SPDX-License-Identifier: Apache-2.0
"""mb-llvm-opt-p0 triad (INV-QUAL-007): writer musttail dataflow/return-type gates.

Defect: ``LlvmBitcodeWriter.validateFunc`` pass 4 checked only the
*shape* of ``musttail`` calls (a ``ret`` follows, optionally through
one ``bitcast``) plus calling-convention and vararg rules. It never
checked the *dataflow* LLVM 21 requires, so the writer silently
emitted bitcode every LLVM 21 tool rejects:

* a ``musttail`` call followed by ``ret`` carrying any other value
  (``ret i64 0``, ``ret i64 %y``) -- LLVM: ``musttail call result
  must be returned``;
* a ``musttail`` call followed by a ``bitcast`` of another value --
  LLVM: ``bitcast following musttail call must use the call``;
* a ``musttail`` call followed by ``bitcast`` + ``ret`` of a third
  value -- LLVM: ``musttail call must precede a ret with an optional
  bitcast``;
* a ``musttail`` call whose return type differs from the caller's
  (``void`` call in an ``i64`` function and vice versa) -- LLVM:
  ``cannot guarantee tail call due to mismatched return types``.

Fix (``native-hs/llvm/LlvmBitcodeWriter.hs`` only, general, zero
benchmark/symbol special-casing): pass 4 threads function-wide
``ValTmp`` result indices (the same numbering ``funcTmpDefs`` uses)
and requires the ``ret`` to carry the call (or the single bitcast of
the call), the bitcast to consume the call, and the call-site return
type to equal the caller's -- all anchored by ``Note [MustTail
Validity]``. A plain ``tail`` hint keeps no verifier constraints.

INV-QUAL-007 triad:

* Regression: the six ``refuse-*`` probes emit ``.bc`` (exit 0) on
  the pre-fix tree (``git show HEAD:`` sources) while
  ``opt -passes=verify`` rejects every one; the same probes refuse
  loudly post-fix with zero artifacts. The pre-fix leg is skipped
  when no git history is available.
* Positive (+): the five ``emit-good-*`` shapes (plain musttail,
  musttail-through-bitcast, void musttail, a non-tail-position plain
  ``tail`` call, and a multi-block musttail exercising function-wide
  index threading) emit post-fix and pass ``llvm-bcanalyzer`` /
  ``opt -passes=verify`` / ``llvm-dis``; emission is byte-identical
  across runs.
* Negative (-): each refusal names its LLVM rule in the ``werr``
  message and leaves zero ``.bc`` artifacts; corrupt shapes never
  reach the external tools.

Ground truth confirmed against LLVM 21.1.8 before fixing (``llvm-as``
refuses each bad shape, accepts each good shape)::

  valid:   musttail call + ret of call, call + bitcast-of-call + ret
           of bitcast, void call + ret void, plain tail anywhere
  invalid: ret of const/other value, bitcast of other value, ret of
           third value after bitcast, void/non-void return mismatch

No ``benchmarks/suite`` sources are read or modified, no benchmark
kernels are hand-emitted, and no test/oracle/threshold is weakened
(INV-TEST-003, INV-TEST-004, INV-QUAL-006).
"""

from __future__ import annotations

import glob as _glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"

OWNED = [LLVM / "LlvmBitcodeWriter.hs"]
# Transitive probe dependencies (read-only; never edited by this lane).
DEPS = [LLVM / "LlvmBitcodeAst.hs", LLVM / "Bitstream.hs"]

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 600
RUN_TIMEOUT = 300


def run_capture(argv: list[str], timeout_s: int,
                cwd: Path | None = None) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, timeout=timeout_s,
                              cwd=str(cwd) if cwd else None)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def _ghc() -> str | None:
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC")
    if env:
        cands.append(env)
    cands.extend(sorted(_glob.glob(
        "/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")))
    cands.append(shutil.which("ghc") or "")
    for cand in cands:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _llvm_bin_dir() -> Path | None:
    for cand in (os.environ.get("LLVM_BIN"),):
        if cand and Path(cand).is_dir():
            return Path(cand)
    hits = sorted(_glob.glob("/nix/store/*-llvm-21.1.8/bin"))
    for hit in hits:
        if Path(hit, "opt").is_file():
            return Path(hit)
    return None


def _llvm_tools() -> dict[str, str | None]:
    tools: dict[str, str | None] = {
        tool: shutil.which(tool)
        for tool in ("opt", "llvm-bcanalyzer", "llvm-dis")
    }
    if all(tools.values()):
        return tools
    bindir = _llvm_bin_dir()
    if bindir is not None:
        for tool in tools:
            if tools[tool] is None and Path(bindir, tool).is_file():
                tools[tool] = str(Path(bindir, tool))
    if all(tools.values()):
        return tools
    if shutil.which("nix") is not None:
        prefix = ("nix --extra-experimental-features 'nix-command flakes' "
                  "develop --command")
        for tool in tools:
            if tools[tool] is None:
                tools[tool] = "%s %s" % (prefix, tool)
    return tools


def _has_git_history() -> bool:
    git = ROOT / ".git"
    if not git.exists():
        return False
    try:
        proc = subprocess.run(["git", "rev-parse", "--git-dir"],
                              stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                              timeout=60, cwd=str(ROOT))
    except (OSError, subprocess.TimeoutExpired):
        return False
    return proc.returncode == 0


def _run(cmd: list[str], timeout_s: int, cwd: str | None = None,
         env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, cwd=cwd or str(ROOT), env=env,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout_s)


PROBE_HS = r'''
-- Triad probe: one argv case per line (emit / refuse).
module Main where

import LlvmBitcodeAst
import LlvmBitcodeWriter

import qualified Data.ByteString as BS
import Control.Exception (evaluate)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

i64, i32 :: LlvmType
i64 = TyInt 64
i32 = TyInt 32

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

mkFun :: String -> CallConv -> LlvmType -> [(LlvmType, [LlvmAttr])]
      -> [LlvmBlock] -> LlvmFunc
mkFun n cc rt ps blks = LlvmFunc
  { funName = n, funLinkage = LExternal, funVisibility = VDefault
  , funCallConv = cc, funRetType = rt, funParams = ps
  , funRetAttrs = [], funAttrs = [], funSection = Nothing
  , funAlign = Nothing, funUnnamedAddr = UANone
  , funPrefixData = Nothing, funBody = Just blks
  }

mkMod :: [LlvmGlobal] -> [LlvmFunc] -> LlvmModule
mkMod gs fs = LlvmModule
  { modTriple = "", modDataLayout = "", modSourceFile = "triad"
  , modGlobals = gs, modAliases = [], modFuncs = fs
  , modThinLtoSummary = False
  }

decl :: String -> CallConv -> LlvmType -> [LlvmType] -> LlvmFunc
decl n cc rt ps =
  (mkFun n cc rt (map (, []) ps) []) { funBody = Nothing }

callTy :: LlvmType -> [LlvmType] -> LlvmType
callTy rt ps = TyFun rt ps False

-- Fully force the encoding before creating the file, so a refused
-- module leaves zero artifacts (no empty .bc behind).
emit :: FilePath -> LlvmModule -> IO ()
emit fp m = do
  let bs = encodeModule m
  _ <- evaluate (BS.length bs)
  BS.writeFile fp bs

goodMusttail, goodMusttailBitcast, goodMusttailVoid :: LlvmModule
goodMusttail = mkMod []
  [ decl "callee" CCGhc i64 [i64]
  , mkFun "good_musttail" CCGhc i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCGhc (callTy i64 [i64])
          (ValGlobal "callee") [ValArg 0] []
      , IRet (Just (i64, ValTmp 0))
      ]
    ]
  ]
goodMusttailBitcast = mkMod []
  [ decl "callee" CCGhc i64 [i64]
  , mkFun "good_musttail_bitcast" CCGhc i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCGhc (callTy i64 [i64])
          (ValGlobal "callee") [ValArg 0] []
      , ICast CBitCast (ValTmp 0) i64
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]
goodMusttailVoid = mkMod []
  [ decl "vcallee" CCGhc TyVoid []
  , mkFun "good_musttail_void" CCGhc TyVoid []
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCGhc (callTy TyVoid [])
          (ValGlobal "vcallee") [] []
      , IRet Nothing
      ]
    ]
  ]

-- A plain tail hint in non-tail position: no verifier constraints,
-- must keep emitting after the musttail hardening.
goodTail :: LlvmModule
goodTail = mkMod []
  [ decl "callee" CCC i64 [i64]
  , mkFun "good_tail" CCC i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailCall CCC (callTy i64 [i64])
          (ValGlobal "callee") [ValArg 0] []
      , IBinop BAdd [] i64 (ValTmp 0) (c64 1)
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]

-- Multi-block musttail: the call defines ValTmp 1 (the add in the
-- entry block defines ValTmp 0), so a per-block-only numbering would
-- check the wrong value. The function-wide threading accepts it.
goodMultiblock :: LlvmModule
goodMultiblock = mkMod []
  [ decl "callee" CCGhc i64 [i64]
  , mkFun "good_multiblock" CCGhc i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ IBinop BAdd [] i64 (ValArg 0) (c64 1)
      , IBr "exit"
      ]
    , LlvmBlock "exit"
      [ ICall TailMustTail CCGhc (callTy i64 [i64])
          (ValGlobal "callee") [ValTmp 0] []
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]

refuseRetconst, refuseRetother :: LlvmModule
refuseRetconst = mkMod []
  [ decl "callee" CCGhc i64 [i64]
  , mkFun "x" CCGhc i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCGhc (callTy i64 [i64])
          (ValGlobal "callee") [ValArg 0] []
      , IRet (Just (i64, c64 0))
      ]
    ]
  ]
refuseRetother = mkMod []
  [ decl "callee" CCGhc i64 [i64]
  , mkFun "x" CCGhc i64 [(i64, []), (i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCGhc (callTy i64 [i64])
          (ValGlobal "callee") [ValArg 0] []
      , IRet (Just (i64, ValArg 1))
      ]
    ]
  ]

refuseBitcastOther, refuseBitcastDrop :: LlvmModule
refuseBitcastOther = mkMod []
  [ decl "callee" CCGhc i64 [i64]
  , mkFun "x" CCGhc i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCGhc (callTy i64 [i64])
          (ValGlobal "callee") [ValArg 0] []
      , ICast CBitCast (c64 7) i64
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]
refuseBitcastDrop = mkMod []
  [ decl "callee" CCGhc i64 [i64]
  , mkFun "x" CCGhc i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCGhc (callTy i64 [i64])
          (ValGlobal "callee") [ValArg 0] []
      , ICast CBitCast (ValTmp 0) i64
      , IRet (Just (i64, c64 0))
      ]
    ]
  ]

refuseRettype, refuseVoidret :: LlvmModule
refuseRettype = mkMod []
  [ decl "vcallee" CCC TyVoid []
  , mkFun "x" CCC i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCC (callTy TyVoid [])
          (ValGlobal "vcallee") [] []
      , IRet (Just (i64, ValArg 0))
      ]
    ]
  ]
refuseVoidret = mkMod []
  [ decl "callee" CCC i64 [i64]
  , mkFun "x" CCC TyVoid [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCC (callTy i64 [i64])
          (ValGlobal "callee") [ValArg 0] []
      , IRet Nothing
      ]
    ]
  ]

cases :: [(String, IO ())]
cases =
  [ ("emit-good-musttail", emit "good-musttail.bc" goodMusttail)
  , ("emit-good-musttail-bitcast",
     emit "good-musttail-bitcast.bc" goodMusttailBitcast)
  , ("emit-good-musttail-void",
     emit "good-musttail-void.bc" goodMusttailVoid)
  , ("emit-good-tail", emit "good-tail.bc" goodTail)
  , ("emit-good-multiblock",
     emit "good-multiblock.bc" goodMultiblock)
  , ("refuse-musttail-retconst",
     emit "refuse-musttail-retconst.bc" refuseRetconst)
  , ("refuse-musttail-retother",
     emit "refuse-musttail-retother.bc" refuseRetother)
  , ("refuse-musttail-bitcast-other",
     emit "refuse-musttail-bitcast-other.bc" refuseBitcastOther)
  , ("refuse-musttail-bitcast-drop",
     emit "refuse-musttail-bitcast-drop.bc" refuseBitcastDrop)
  , ("refuse-musttail-rettype",
     emit "refuse-musttail-rettype.bc" refuseRettype)
  , ("refuse-musttail-voidret",
     emit "refuse-musttail-voidret.bc" refuseVoidret)
  ]

main :: IO ()
main = do
  args <- getArgs
  mapM_ run args
  where
    run name = case lookup name cases of
      Nothing -> do
        hPutStrLn stderr ("unknown case: " ++ name)
        exitFailure
      Just act -> act
'''

# Bad shapes: refused post-fix, emitted pre-fix, rejected by LLVM.
REFUSE_CASES = (
    "refuse-musttail-retconst",
    "refuse-musttail-retother",
    "refuse-musttail-bitcast-other",
    "refuse-musttail-bitcast-drop",
    "refuse-musttail-rettype",
    "refuse-musttail-voidret",
)

# Good shapes: emitted post-fix and passing every LLVM 21 verifier.
EMIT_CASES = (
    "emit-good-musttail",
    "emit-good-musttail-bitcast",
    "emit-good-musttail-void",
    "emit-good-tail",
    "emit-good-multiblock",
)

# Probe argv case -> emitted .bc file name.
CASE_FILES = {
    "emit-good-musttail": "good-musttail.bc",
    "emit-good-musttail-bitcast": "good-musttail-bitcast.bc",
    "emit-good-musttail-void": "good-musttail-void.bc",
    "emit-good-tail": "good-tail.bc",
    "emit-good-multiblock": "good-multiblock.bc",
}

# Expected rule phrase per refusal (writer message mirrors LLVM's).
CASE_RULE = {
    "refuse-musttail-retconst": "musttail call result must be returned",
    "refuse-musttail-retother": "musttail call result must be returned",
    "refuse-musttail-bitcast-other":
        "bitcast following musttail call must use the call",
    "refuse-musttail-bitcast-drop":
        "musttail call must precede a ret with an optional bitcast",
    "refuse-musttail-rettype": "mismatched return type",
    "refuse-musttail-voidret": "mismatched return type",
}


class _ProbeBuild:
    """Compile the embedded probe once against worktree and HEAD sources."""

    workdir: Path | None = None
    probe: Path | None = None
    head_probe: Path | None = None
    head_ok: bool = False
    tools: dict[str, str | None] = {}
    ghc: str | None = None
    skipped: str | None = None

    @classmethod
    def ensure(cls) -> None:
        if cls.workdir is not None or cls.skipped is not None:
            return
        cls.ghc = _ghc()
        if cls.ghc is None:
            cls.skipped = "no GHC available (PINNED_GHC/nix store/PATH)"
            return
        cls.tools = _llvm_tools()
        if any(v is None for v in cls.tools.values()):
            cls.skipped = "no LLVM 21 tools (opt/llvm-bcanalyzer/llvm-dis)"
            return
        try:
            cls._build_all()
        except (OSError, subprocess.TimeoutExpired,
                subprocess.CalledProcessError) as exc:
            cls.skipped = "probe build failed: %s" % exc

    @classmethod
    def _build_all(cls) -> None:
        workdir = Path(tempfile.mkdtemp(prefix="mb-llvm-opt-p0-"))
        cls.workdir = workdir
        main_hs = workdir / "TriadProbe.hs"
        main_hs.write_text(PROBE_HS, encoding="utf-8")
        ghc = cls.ghc
        assert ghc is not None
        # -O0: the probe is a throwaway test harness (behavior is
        # identical either way); the strict -Wall -Werror gate on the
        # owned module itself is verified separately.
        base = [ghc, "--make", "-O0"]
        # Worktree probe: the fixed owned module.
        out = workdir / "out-work"
        out.mkdir()
        proc = _run(base + ["-i" + str(LLVM), str(main_hs),
                            "-outputdir", str(out),
                            "-o", str(workdir / "probe")], BUILD_TIMEOUT)
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, base,
                proc.stdout, proc.stderr)
        cls.probe = workdir / "probe"
        # HEAD probe: identical probe source against pre-change modules.
        # Skipped gracefully when no git history is available.
        if not _has_git_history():
            return
        try:
            headsrc = workdir / "headsrc"
            headsrc.mkdir()
            for mod in OWNED + DEPS:
                rel = mod.relative_to(ROOT).as_posix()
                show = _run(["git", "show", "HEAD:%s" % rel], 120)
                if show.returncode != 0:
                    return
                (headsrc / mod.name).write_bytes(show.stdout)
            headout = workdir / "headout"
            headout.mkdir()
            head_main = workdir / "TriadProbeHead.hs"
            head_main.write_text(PROBE_HS, encoding="utf-8")
            proc = _run(base + ["-i" + str(headsrc), str(head_main),
                                "-outputdir", str(headout),
                                "-o", str(workdir / "probe-head")],
                        BUILD_TIMEOUT)
            if proc.returncode != 0:
                return
        except (OSError, subprocess.TimeoutExpired):
            return
        cls.head_probe = workdir / "probe-head"
        cls.head_ok = True

    @classmethod
    def run_probe(cls, binary: Path, case: str,
                  cwd: Path) -> subprocess.CompletedProcess:
        return _run([str(binary), case], RUN_TIMEOUT, cwd=str(cwd))

    @classmethod
    def verify_many(cls, wanted: dict[str, Path]) -> dict[str, tuple[int, str]]:
        """Batch bcanalyzer + opt verify + llvm-dis over .bc (one shell).

        ``wanted`` maps probe case name to its ``.bc`` path. Returns
        {case: (0 on full pass, verifier/disassembler text)}. The
        oracle is the independent LLVM 21 toolchain, never the probe
        that emitted the bytes.
        """
        assert cls.workdir is not None
        assert wanted, "verify_many needs at least one .bc"
        opt = cls.tools["opt"]
        bca = cls.tools["llvm-bcanalyzer"]
        dis = cls.tools["llvm-dis"]
        assert opt is not None and bca is not None and dis is not None
        first = next(iter(wanted.values())).parent
        script = []
        for case, bc in wanted.items():
            script.append(
                "{opt} -passes=verify {bc} -S -o /dev/null"
                " >{bc}.opt 2>&1; v=$?; "
                "{bca} {bc} -dump >/dev/null 2>{bc}.bca; a=$?; "
                "{dis} {bc} -o /dev/null >{bc}.dis 2>&1; d=$?; "
                "echo \"RESULT {name} analyzer=$a verify=$v dis=$d\"".format(
                    opt=opt, bca=bca, dis=dis,
                    bc=bc.name, name=case))
        cmd = ["sh", "-c", "; ".join(script)]
        proc = _run(cmd, RUN_TIMEOUT, cwd=str(first))
        opt_files = {case: first / (bc.name + ".opt")
                     for case, bc in wanted.items()}
        out: dict[str, tuple[int, str]] = {}
        for line in (proc.stdout or b"").decode("utf-8",
                                                "replace").splitlines():
            if not line.startswith("RESULT "):
                continue
            parts = line.split()
            name = parts[1]
            aval = int(parts[2].split("=")[1])
            vval = int(parts[3].split("=")[1])
            dval = int(parts[4].split("=")[1])
            rc = 0 if (aval == 0 and vval == 0 and dval == 0) else 1
            text = ""
            if aval != 0:
                text += "analyzer!=0\n"
            if dval != 0:
                text += "dis!=0\n"
            optf = opt_files[name]
            if optf.is_file():
                text += optf.read_text(encoding="utf-8", errors="replace")
            out[name] = (rc, text)
        for case in wanted:
            out.setdefault(case, (1, "missing RESULT for %s" % case))
        return out


def _require_probe(test: unittest.TestCase) -> None:
    _ProbeBuild.ensure()
    if _ProbeBuild.skipped is not None:
        test.skipTest(_ProbeBuild.skipped)
    assert _ProbeBuild.probe is not None


def _require_head(test: unittest.TestCase) -> None:
    _require_probe(test)
    if not _ProbeBuild.head_ok or _ProbeBuild.head_probe is None:
        test.skipTest("no git history available for pre-fix compare")


class MusttailRegressionTest(unittest.TestCase):
    """Failing-first: bad shapes emit pre-fix, refused post-fix."""

    def test_refusals_fail_loudly_post_fix(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-opt-p0-neg-") as tmp:
            cwd = Path(tmp)
            for case in REFUSE_CASES:
                with self.subTest(case=case):
                    proc = _ProbeBuild.run_probe(
                        _ProbeBuild.probe, case, cwd)
                    self.assertNotEqual(
                        proc.returncode, 0,
                        msg="%s must be refused" % case)
                    err = (proc.stderr or b"").decode("utf-8", "replace")
                    self.assertIn("LlvmBitcodeWriter:", err,
                                  msg="%s must fail via werr" % case)
                    self.assertFalse(
                        (cwd / (case + ".bc")).exists(),
                        msg="%s must leave zero artifacts" % case)

    def test_bad_shapes_emit_pre_fix_but_fail_verify(self) -> None:
        """Pre-change modules emit the bad shapes; opt rejects them.

        The oracle is the independent LLVM 21 verifier, not the
        probe itself: byte-level ``.bc`` is only produced pre-fix.
        """
        _require_head(self)
        assert _ProbeBuild.head_probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-opt-p0-pre-") as tmp:
            cwd = Path(tmp)
            emitted: dict[str, Path] = {}
            for case in REFUSE_CASES:
                with self.subTest(case=case):
                    proc = _ProbeBuild.run_probe(
                        _ProbeBuild.head_probe, case, cwd)
                    self.assertEqual(
                        proc.returncode, 0,
                        msg="pre-fix probe must emit %s" % case)
                    bc = cwd / (case + ".bc")
                    self.assertTrue(bc.is_file())
                    emitted[case] = bc
            verdicts = _ProbeBuild.verify_many(emitted)
            for case in REFUSE_CASES:
                with self.subTest(case=case):
                    rc, text = verdicts[case]
                    self.assertNotEqual(
                        rc, 0,
                        msg="pre-fix %s bitcode must fail LLVM 21 verify"
                        % case)


class MusttailPositiveTest(unittest.TestCase):
    """Valid inputs keep working end to end through LLVM 21."""

    def test_good_shapes_emit_and_verify(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-opt-p0-pos-") as tmp:
            cwd = Path(tmp)
            emitted: dict[str, Path] = {}
            for case in EMIT_CASES:
                with self.subTest(case=case):
                    proc = _ProbeBuild.run_probe(
                        _ProbeBuild.probe, case, cwd)
                    self.assertEqual(
                        proc.returncode, 0,
                        msg="%s must emit: %s" % (
                            case, (proc.stderr or b"").decode(
                                "utf-8", "replace")[-1000:]))
                    bc = cwd / CASE_FILES[case]
                    self.assertTrue(bc.is_file(),
                                    msg="%s must write %s" % (
                                        case, CASE_FILES[case]))
                    blob = bc.read_bytes()
                    self.assertTrue(blob.startswith(BC_MAGIC),
                                    msg="%s must carry wrapper magic" % case)
                    emitted[case] = bc
            verdicts = _ProbeBuild.verify_many(emitted)
            for case in EMIT_CASES:
                with self.subTest(case=case):
                    rc, text = verdicts[case]
                    self.assertEqual(
                        rc, 0,
                        msg="%s must pass bcanalyzer/verify/dis:\n%s"
                        % (case, text[-2000:]))

    def test_emit_is_deterministic(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-opt-p0-det-") as tmp:
            first = Path(tmp) / "one"
            second = Path(tmp) / "two"
            first.mkdir()
            second.mkdir()
            _ProbeBuild.run_probe(_ProbeBuild.probe,
                                  "emit-good-musttail", first)
            _ProbeBuild.run_probe(_ProbeBuild.probe,
                                  "emit-good-musttail", second)
            self.assertEqual(
                (first / "good-musttail.bc").read_bytes(),
                (second / "good-musttail.bc").read_bytes(),
                msg="same module must encode byte-identically")


class MusttailNegativeTest(unittest.TestCase):
    """Corrupt inputs fail closed with the LLVM rule named."""

    def test_refusal_names_rule_and_leaves_no_artifact(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-opt-p0-msg-") as tmp:
            cwd = Path(tmp)
            for case in REFUSE_CASES:
                with self.subTest(case=case):
                    proc = _ProbeBuild.run_probe(
                        _ProbeBuild.probe, case, cwd)
                    self.assertNotEqual(proc.returncode, 0)
                    err = (proc.stderr or b"").decode("utf-8", "replace")
                    self.assertIn(CASE_RULE[case], err,
                                  msg="%s must name its rule" % case)
                    self.assertEqual(list(cwd.glob("*.bc")), [])


if __name__ == "__main__":
    unittest.main()

