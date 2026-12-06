# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w163 plan
catch-stm preemption fix (``$MAKE native-classfile-writer-check`` red).

Defect: the envelope's two collection dispatch sites (entry ``lowerOne``
and helper ``helperLowerOne`` in ``native-hs/plan/ModuleEnvelope.hs``)
guarded the generic REF case arm (``caseShape``) ahead of the
transact-then-observe STM family arms (``entrySeqShape``,
``bypassShape``). The generic classifier accepts those spines
structurally (case bodies), but the REF lane declines their primop
scrutinees (``newTVar#`` for ``CatchStmEntry.$wentrySuccess``,
``$wentryHandlerDiscards`` and ``$wentryHandlerWrites``;
``atomically#`` for ``$wentryRetryBypass``) with ``REF case scrutinee
is not an application``, so every catch-stm envelope admission died
before the designed whole-spine lowerings ran.

Root cause: missing preemption. The producer (skeleton, assembly) and
the collection join already route the family to the entry-seq/bypass
lanes; only the two envelope dispatch sites let the generic case arm
shadow them.

Fix (plan-owned files only): move the ``entrySeqShape`` and
``bypassShape`` arms ahead of the generic ``caseShape`` arm in both
sites, with preemption comments. No REF-lane, diagnosis, lowering, or
validator change: every binding the moved arms claim is REF-dead (a
primop outer scrutinee the REF lane never admits), so no passing
binding changes lane.

Scope (INV-TEST-001..004): only ``native-hs/plan/ModuleEnvelope.hs``
and this file change. No upstream ``.T`` file, golden, threshold, or
normalizer is touched; no assertion is weakened.

* regression: at the pinned pre-fix revision the generic case arm
  precedes both family arms in both sites (the shadowing order); the
  fixed tree carries the preemption order while the REF lane stays
  byte-identical;
* positive (``+``): the three production workers admit
  ``entrySeqShape`` (and the bypass worker ``bypassShape``) on the real
  frontend documents while the REF proof still declines them; the
  envelope binary admits the staged catch-stm pair (exit 0);
* negative (``-``): hand-built outer-step-only, truncated-spine, and
  malformed-alternative skeletons are refused closed by the REF lane
  and the family diagnoses with exact messages.

Execution note: textual legs are in-process (milliseconds). The GHC
probe legs need the pinned GHC 9.14 and skip without it; the
frontend/envelope legs need the built boot-archive tools and skip
without them.
"""

from __future__ import annotations

import difflib
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ENVELOPE = ROOT / "native-hs" / "plan" / "ModuleEnvelope.hs"
REF_LOWER = ROOT / "native-hs" / "plan" / "ModuleRefCaseLower.hs"
FIXTURE_DIR = ROOT / "tests" / "primops" / "fixtures" / "catch-stm"
ENTRY_SRC = FIXTURE_DIR / "CatchStmEntry.hs"
MAIN_SRC = FIXTURE_DIR / "CatchStmNativeMain.hs"

# Pre-fix revision: the exact tree the failure reproduced on (REF case
# arm shadowing the STM family arms in both dispatch sites).
_PRE_FIX = "8f376952c039f389ce8705401a5ad000263538a1"

# The three newTVar# workers and the atomically# bypass worker.
_ENTRYSEQ_WORKERS = ("$wentrySuccess", "$wentryHandlerDiscards", "$wentryHandlerWrites")
_BYPASS_WORKER = "$wentryRetryBypass"

# Exact REF-lane and family refusals pinned by the probe (all from
# untouched validators; the fix moves dispatch arms only).
_REF_SCRUTINEE = 'Left "REF case scrutinee is not an application"'
_REF_NO_ENGAGE = 'Left "REF case source shape does not engage"'
_REF_MULTI_ALT = 'Left "REF multi case needs one source data alternative"'
_ENTRYSEQ_NO_ATOM = 'Left "stm atomically# entry has no atomically# case scrutinee"'
_ENTRYSEQ_FORMALS = 'Left "stm entry-seq entry does not take exactly one erased void formal"'
_ENTRYSEQ_TWO_SITES = 'Left "stm atomically# entry has more than one atomically# site"'
_BYPASS_BINDER = 'Left "stm retry-bypass atomically case binder is not one lifted local"'

_KNOWN_GHC = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc")


def _run(argv, cwd, timeout, env=None):
    return subprocess.run(
        [str(a) for a in argv], cwd=str(cwd), capture_output=True,
        text=True, timeout=timeout, env=env)


def _blob(rev, path):
    rel = path.relative_to(ROOT)
    proc = _run(["git", "show", "%s:%s" % (rev, rel)], cwd=ROOT, timeout=60)
    assert proc.returncode == 0, "git show failed: " + proc.stderr[-500:]
    return proc.stdout


def _ghc():
    env = os.environ.get("PINNED_GHC")
    if env and Path(env).is_file():
        return env
    if _KNOWN_GHC.is_file():
        return str(_KNOWN_GHC)
    found = shutil.which("ghc")
    return found


def _tool(rel):
    candidate = ROOT / ".build" / rel
    if candidate.is_file():
        return str(candidate)
    return None


_PROBE_PKGS = ("base", "containers", "bytestring", "directory",
               "filepath", "process", "unix", "text")
_PROBE_DIRS = ("native-hs/plan", "native-hs/jstg", "native-hs/driver",
               "native-hs/codegen")

_PROBE_EXE = None


def _probe_exe():
    """Compile the embedded probe once; return its path or ``None``."""
    global _PROBE_EXE
    if _PROBE_EXE is not None and Path(_PROBE_EXE).is_file():
        return _PROBE_EXE
    ghc = _ghc()
    if ghc is None:
        return None
    work = Path(tempfile.mkdtemp(prefix="w163-probe-"))
    src = work / "Probe.hs"
    src.write_text(_PROBE_SRC)
    outdir = work / "out"
    outdir.mkdir()
    exe = work / "probe"
    argv = [ghc, "--make", "-Wall", "-hide-all-packages"]
    for pkg in _PROBE_PKGS:
        argv += ["-package", pkg]
    for rel in _PROBE_DIRS:
        argv += ["-i" + str(ROOT / rel)]
    argv += [str(src), "-outputdir", str(outdir), "-o", str(exe)]
    proc = _run(argv, cwd=ROOT, timeout=600)
    if proc.returncode != 0:
        raise AssertionError(
            "probe compile failed:\n" + proc.stdout[-2000:]
            + "\n" + proc.stderr[-2000:])
    _PROBE_EXE = str(exe)
    return _PROBE_EXE


def _stage_docs(workdir):
    """Stage the catch-stm frontend documents; return the out dir.

    The frontend compiles the fixture sources, so it runs with the
    scratch dir as cwd: object files and the linked binary land in
    tmp, never beside the fixtures.
    """
    frontend = _tool("boot-archive/frontend/bin/ghc-jvm-frontend")
    if frontend is None:
        return None
    out = workdir / "jstg"
    out.mkdir(exist_ok=True)
    proc = _run([frontend, "--jstg-out", str(out), "-O1",
                 "-i" + str(FIXTURE_DIR), str(ENTRY_SRC), str(MAIN_SRC)],
                cwd=workdir, timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            "frontend staging failed:\n" + proc.stdout[-2000:]
            + "\n" + proc.stderr[-2000:])
    return out


def _guard_indices(text, needle):
    return [i for i, line in enumerate(text.splitlines()) if needle in line]


# Guard spellings: the entry route uses ``(_, _, Nothing, _)`` triples,
# the helper route uses ``mrBodyAlts`` list comprehensions.
_E_CASE = "(_, _, Nothing, _) | Just alt <- lookupAlt ident, caseShape doc ident ->"
_E_SEQ = "(_, _, Nothing, _) | Just seqAlt <- lookupAlt ident, entrySeqShape doc ident ->"
_E_BYP = "(_, _, Nothing, _) | Just bypassAlt <- lookupAlt ident, bypassShape doc ident ->"
_H_CASE = "| [alt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, caseShape doc ident] ="
_H_SEQ = "| [seqAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, entrySeqShape doc ident] ="
_H_BYP = "| [bypassAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, bypassShape doc ident] ="


class ArmOrderRegression(unittest.TestCase):
    """The failing-first shadowing order (pre-fix) vs the preemption
    order (fixed tree), plus the untouched REF lane."""

    def test_prefix_shadows_entry_route(self):
        pre = _blob(_PRE_FIX, ENVELOPE)
        case = _guard_indices(pre, _E_CASE)
        seq = _guard_indices(pre, _E_SEQ)
        byp = _guard_indices(pre, _E_BYP)
        self.assertEqual(1, len(case), "one generic case arm pre-fix")
        self.assertEqual(1, len(seq), "one entry-seq arm pre-fix")
        self.assertEqual(1, len(byp), "one bypass arm pre-fix")
        self.assertLess(case[0], seq[0],
                        "pre-fix: generic case shadows entry-seq")
        self.assertLess(case[0], byp[0],
                        "pre-fix: generic case shadows bypass")

    def test_prefix_shadows_helper_route(self):
        pre = _blob(_PRE_FIX, ENVELOPE)
        case = _guard_indices(pre, _H_CASE)
        seq = _guard_indices(pre, _H_SEQ)
        byp = _guard_indices(pre, _H_BYP)
        self.assertEqual(1, len(case), "one generic case arm pre-fix")
        self.assertEqual(1, len(seq), "one entry-seq arm pre-fix")
        self.assertEqual(1, len(byp), "one bypass arm pre-fix")
        self.assertLess(case[0], seq[0],
                        "pre-fix: generic case shadows entry-seq")
        self.assertLess(case[0], byp[0],
                        "pre-fix: generic case shadows bypass")

    def test_postfix_preempts_entry_route(self):
        text = ENVELOPE.read_text()
        case = _guard_indices(text, _E_CASE)
        seq = _guard_indices(text, _E_SEQ)
        byp = _guard_indices(text, _E_BYP)
        self.assertEqual(1, len(case), "exactly one generic case arm")
        self.assertEqual(1, len(seq), "exactly one entry-seq arm")
        self.assertEqual(1, len(byp), "exactly one bypass arm")
        self.assertLess(seq[0], byp[0],
                        "entry-seq (newTVar#) precedes bypass (atomically#)")
        self.assertLess(byp[0], case[0],
                        "both STM arms precede the generic case arm")

    def test_postfix_preempts_helper_route(self):
        text = ENVELOPE.read_text()
        case = _guard_indices(text, _H_CASE)
        seq = _guard_indices(text, _H_SEQ)
        byp = _guard_indices(text, _H_BYP)
        self.assertEqual(1, len(case), "exactly one generic case arm")
        self.assertEqual(1, len(seq), "exactly one entry-seq arm")
        self.assertEqual(1, len(byp), "exactly one bypass arm")
        self.assertLess(seq[0], byp[0],
                        "entry-seq (newTVar#) precedes bypass (atomically#)")
        self.assertLess(byp[0], case[0],
                        "both STM arms precede the generic case arm")

    def test_ref_lane_byte_identical(self):
        # Note [REF lane additive-only pin]: the lane may only GROW
        # past the pre-fix revision (66b098f64 added the cgrun056
        # multi-dataToTagLarge# decline). Any deleted or rewritten
        # pre-fix line could loosen a refusal, so it fails; the sole
        # permitted insertions are the pinned tightening, which adds a
        # refusal and removes none.
        pre = _blob(_PRE_FIX, REF_LOWER).splitlines()
        cur = REF_LOWER.read_text().splitlines()
        ops = difflib.SequenceMatcher(None, pre, cur, autojunk=False)
        added = []
        for tag, i1, i2, j1, j2 in ops.get_opcodes():
            self.assertIn(tag, ("equal", "insert"),
                          "REF lane line deleted/rewritten at pre-fix "
                          "line %d: possible loosened refusal" % (i1 + 1))
            if tag == "insert":
                added.extend(cur[j1:j2])
        added_text = "\n".join(added)
        if added:
            self.assertIn("Note [Decline multi-dataToTag in REF case]",
                          added_text,
                          "only the cgrun056 tightening may be inserted")
            self.assertIn("multiLargeDataToTag", added_text)

    def test_ref_refusals_present(self):
        text = REF_LOWER.read_text()
        self.assertIn("REF case scrutinee is not an application", text)
        self.assertIn("REF case source shape does not engage", text)
        self.assertIn("REF multi case needs one source data alternative", text)

    def test_preemption_rationale_present(self):
        text = ENVELOPE.read_text()
        self.assertGreaterEqual(
            text.count("CatchStmEntry.$wentrySuccess"), 2,
            "both moved arms cite the production family")


def _need_probe(test):
    exe = _probe_exe()
    if exe is None:
        test.skipTest("pinned GHC 9.14 unavailable: probe legs skip")
    return exe


def _need_staged(test):
    work = Path(tempfile.mkdtemp(prefix="w163-docs-"))
    out = _stage_docs(work)
    if out is None:
        test.skipTest("boot-archive frontend unavailable: doc legs skip")
    return out


class EntrySeqPositive(unittest.TestCase):
    """The production family routes to the whole-spine lanes while the
    REF proof still declines it."""

    def test_workers_admit_entry_seq(self):
        exe = _need_probe(self)
        out = _need_staged(self)
        proc = _run([exe, "shapes", str(out / "CatchStmEntry.jstg.json")],
                    cwd=ROOT, timeout=120)
        self.assertEqual(0, proc.returncode, proc.stderr[-2000:])
        rows = {}
        for line in proc.stdout.splitlines():
            name, _, rest = line.partition(" ")
            flags = dict(part.split("=") for part in rest.split(" "))
            rows[name] = flags
        for worker in _ENTRYSEQ_WORKERS:
            self.assertIn(worker, rows, "worker staged: " + worker)
            self.assertEqual("True", rows[worker]["entrySeq"],
                             worker + " admits the whole-spine lane")
            self.assertEqual("True", rows[worker]["case"],
                             worker + " still matches the generic case shape")
            self.assertEqual("False", rows[worker]["supported"],
                             worker + " still fails the REF proof")
        self.assertIn(_BYPASS_WORKER, rows, "bypass worker staged")
        self.assertEqual("True", rows[_BYPASS_WORKER]["bypass"],
                         "bypass worker admits the bypass lane")
        self.assertEqual("False", rows[_BYPASS_WORKER]["supported"],
                         "bypass worker still fails the REF proof")
        claimed = sorted(n for n, f in rows.items() if f["entrySeq"] == "True")
        self.assertEqual(sorted(_ENTRYSEQ_WORKERS), claimed,
                         "no other binding takes the entry-seq arm")

    def test_main_doc_claims_no_spine_arm(self):
        exe = _need_probe(self)
        out = _need_staged(self)
        docs = sorted(out.glob("*.jstg.json"))
        mains = [d for d in docs if d.name != "CatchStmEntry.jstg.json"]
        self.assertEqual(1, len(mains), "exactly one main document")
        proc = _run([exe, "shapes", str(mains[0])], cwd=ROOT, timeout=120)
        self.assertEqual(0, proc.returncode, proc.stderr[-2000:])
        for line in proc.stdout.splitlines():
            name, _, rest = line.partition(" ")
            flags = dict(part.split("=") for part in rest.split(" "))
            self.assertEqual("False", flags["entrySeq"],
                             name + " must not take the entry-seq arm")
            self.assertEqual("False", flags["bypass"],
                             name + " must not take the bypass arm")

    def test_envelope_admits_catch_stm_pair(self):
        envelope = _tool("boot-archive/module-envelope")
        if envelope is None:
            self.skipTest("module-envelope binary absent: admit leg skips")
        sha = shutil.which("sha256sum")
        if sha is None:
            self.skipTest("sha256sum absent: admit leg skips")
        out = _need_staged(self)
        docs = sorted(out.glob("*.jstg.json"))
        entry = out / "CatchStmEntry.jstg.json"
        mains = [d for d in docs if d != entry]
        self.assertEqual(1, len(mains), "exactly one main document")
        entry_out = out / "CatchStmEntry.env.json"
        main_out = out / "Main.env.json"
        proc = _run([envelope,
                     "--doc", str(entry), "--source", str(ENTRY_SRC),
                     "--out", str(entry_out),
                     "--doc", str(mains[0]), "--source", str(MAIN_SRC),
                     "--out", str(main_out),
                     "--entry-doc", str(mains[0]),
                     "--sha256sum", sha],
                    cwd=ROOT, timeout=300)
        self.assertEqual(0, proc.returncode,
                         "envelope admits the pair:\n"
                         + proc.stdout[-2000:] + "\n" + proc.stderr[-2000:])
        self.assertTrue(entry_out.is_file(), "entry envelope written")
        self.assertTrue(main_out.is_file(), "main envelope written")


class FamilyRefusalNegative(unittest.TestCase):
    """Outer-step-only, truncated-spine, and malformed skeletons fail
    closed with exact messages; the lanes admit only full spines."""

    def _verdicts(self):
        exe = _need_probe(self)
        if not hasattr(self.__class__, "_cache"):
            proc = _run([exe, "refusals"], cwd=ROOT, timeout=120)
            self.assertEqual(0, proc.returncode, proc.stderr[-2000:])
            verdicts = {}
            for line in proc.stdout.splitlines():
                tag, _, verdict = line.partition("=")
                verdicts[tag.strip()] = verdict.strip()
            self.__class__._cache = verdicts
        return self.__class__._cache

    def test_newtvar_outer_step_only(self):
        v = self._verdicts()
        self.assertEqual(_REF_SCRUTINEE, v["N1 ref"],
                         "REF still declines the newTVar# scrutinee")
        self.assertEqual(_ENTRYSEQ_NO_ATOM, v["N1 entrySeq"],
                         "the full spine needs its atomically site")
        self.assertEqual("Right", v["N1 newTVar"],
                         "the outer-step lane still admits the step")

    def test_readtvar_outer_step_only(self):
        v = self._verdicts()
        self.assertEqual(_REF_NO_ENGAGE, v["N2 ref"],
                         "REF never engages readTVarIO# outers")
        self.assertEqual(_ENTRYSEQ_FORMALS, v["N2 entrySeq"],
                         "the full spine needs the void-only entry")
        self.assertEqual("Right", v["N2 readTVarIO"],
                         "the building block still admits the step")

    def test_truncated_bypass_spine(self):
        v = self._verdicts()
        self.assertEqual(_REF_SCRUTINEE, v["N3 ref"],
                         "REF still declines the atomically# scrutinee")
        self.assertEqual(_BYPASS_BINDER, v["N3 bypass"],
                         "the bypass proof needs its lifted case binder")
        self.assertEqual("Right", v["N3 atomically"],
                         "the atomically facts still admit the site")

    def test_duplicated_spine_malformed(self):
        v = self._verdicts()
        self.assertEqual(_REF_MULTI_ALT, v["N4 ref"],
                         "REF still demands one source data alternative")
        self.assertEqual(_ENTRYSEQ_TWO_SITES, v["N4 entrySeq"],
                         "the full spine needs exactly one atomically site")
        self.assertEqual("Right", v["N4 newTVar"],
                         "the outer-step lane still admits the step")


if __name__ == "__main__":
    unittest.main()


# Compact shape/refusal probe compiled against the plan closure. Mode
# ``shapes <doc>`` prints one ``<name> entrySeq=<bool> case=<bool>
# supported=<bool> bypass=<bool>`` row per top-level binding; mode
# ``refusals`` prints the hand-built skeleton verdicts. Right-hand
# sides collapse to ``Right`` so the legs pin exact refusal strings.
_PROBE_SRC = r"""module Main (main) where

import Control.Monad (forM_)
import Jstg.Ast
import Jstg.Json (parseJson)
import qualified LinkMetadata as LM
import ModuleProduce (topBindings)
import ModuleRefCaseLower (caseResumeLayout, caseShape, supportedCaseShape)
import ModuleStmApp (atomicallyAppDiagnosis, newTVarAppDiagnosis, readTVarIOAppDiagnosis)
import ModuleStmEntrySeq (entrySeqDiagnosis, entrySeqShape)
import ModuleStmEntrySeqBypass (bypassDiagnosis, bypassShape)
import System.Environment (getArgs)

short :: Either String a -> String
short (Left w) = "Left " ++ show w
short (Right _) = "Right"

lifted, unlifted :: AstRep
lifted = AstRep "lifted"
unlifted = AstRep "unlifted"

voidIdent :: AstIdent
voidIdent = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)

voidPrim :: AstIdent
voidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

localV :: String -> Integer -> [AstRep] -> AstBinder
localV n o rs = AstBinder (AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)) rs Nothing

globalV :: String -> Integer -> AstIdent
globalV n o = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" n Nothing (Just o)

entryKey :: String -> LM.Identity
entryKey n = LM.Identity "binding" "test-unit" "Worker" n "v" (Just 0) Nothing

mkDoc :: AstBinder -> AstRhs -> AstDoc
mkDoc b rhs = AstDoc "2.2-draft" "test-unit" "Worker" []
  [AstBindGroup False [AstBind b rhs]] [] [] []

entryRhs :: AstExpr -> AstRhs
entryRhs body = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  body (Just [AstRep "int"]) Nothing

-- N1: newTVar# outer over a global initial, no atomically site. The
-- outer step admits (newTVarAppDiagnosis) but the full spine and the
-- REF lane decline.
n1Doc :: AstDoc
n1Doc = mkDoc (AstBinder (globalV "w1" 0) [lifted] (Just True)) (entryRhs body)
  where
    body = AstCase (AstOp (PrimOp "newTVar#") [AstVar (globalV "lvl" 1), AstVar voidPrim] [unlifted] Nothing)
      (localV "ds" 0 [unlifted]) (MultiAlt 1)
      [AstAlt (DataAlt mkSoloCon) [localV "ipv" 0 [unlifted]]
        (AstCon mkSoloCon [AstVar (binderIdent (localV "ipv" 0 [unlifted]))] [[unlifted]])]

-- N2: readTVarIO# outer over the entry tv formal plus the erased
-- token. The building block admits; REF and the full spine decline.
n2Doc :: AstDoc
n2Doc = mkDoc (AstBinder (globalV "w2" 0) [lifted] (Just True)) rhs
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [AstBinder (binderIdent tv) [unlifted] Nothing, AstBinder voidIdent [] Nothing]
      (AstCase (AstOp (PrimOp "readTVarIO#") [AstVar (binderIdent tv), AstVar voidPrim] [lifted] Nothing)
        (localV "c" 0 [lifted]) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [localV "ipv" 0 [lifted]]
          (AstCon mkSoloCon [AstVar (binderIdent (localV "ipv" 0 [lifted]))] [[lifted]])])
      (Just [lifted]) Nothing
    tv = localV "tv" 0 [unlifted]

-- N3: atomically# outer over an owned global action with a bare
-- terminal (truncated bypass spine). The facts admit; the bypass
-- proof and the REF lane decline.
n3Doc :: AstDoc
n3Doc = mkDoc (AstBinder (globalV "w3" 0) [lifted] (Just True)) (entryRhs body)
  where
    body = AstCase (AstOp (PrimOp "atomically#") [AstVar (globalV "act" 2), AstVar voidPrim] [lifted] Nothing)
      (localV "ds" 0 [unlifted]) (MultiAlt 1)
      [AstAlt (DataAlt mkSoloCon) [localV "ipv" 0 [lifted]]
        (AstCon mkSoloCon [AstVar (binderIdent (localV "ipv" 0 [lifted]))] [[lifted]])]

-- N4: newTVar# outer over a global initial with the atomically site
-- duplicated across two alternatives (malformed spine). The outer
-- step admits; the full spine (site uniqueness) and the REF lane
-- (alternative count) decline.
n4Doc :: AstDoc
n4Doc = mkDoc (AstBinder (globalV "w4" 0) [lifted] (Just True)) (entryRhs body)
  where
    body = AstCase (AstOp (PrimOp "newTVar#") [AstVar (globalV "lvl" 1), AstVar voidPrim] [unlifted] Nothing)
      (localV "ds" 0 [unlifted]) (MultiAlt 1)
      [ AstAlt (DataAlt mkSoloCon) [localV "ipv" 0 [unlifted]] inner
      , AstAlt DefaultAlt [] inner]
    inner = AstCase (AstOp (PrimOp "atomically#") [AstVar (globalV "act" 2), AstVar voidPrim] [lifted] Nothing)
      (localV "ds2" 1 [unlifted]) (MultiAlt 1)
      [AstAlt (DataAlt mkSoloCon) [localV "ipv2" 1 [lifted]]
        (AstCon mkSoloCon [AstVar (binderIdent (localV "ipv2" 1 [lifted]))] [[lifted]])]

refusals :: IO ()
refusals = do
  putStrLn ("N1 ref=" ++ short (caseResumeLayout n1Doc (entryKey "w1")))
  putStrLn ("N1 entrySeq=" ++ short (entrySeqDiagnosis n1Doc (entryKey "w1")))
  putStrLn ("N1 newTVar=" ++ short (newTVarAppDiagnosis n1Doc (entryKey "w1")))
  putStrLn ("N2 ref=" ++ short (caseResumeLayout n2Doc (entryKey "w2")))
  putStrLn ("N2 entrySeq=" ++ short (entrySeqDiagnosis n2Doc (entryKey "w2")))
  putStrLn ("N2 readTVarIO=" ++ short (readTVarIOAppDiagnosis n2Doc (entryKey "w2")))
  putStrLn ("N3 ref=" ++ short (caseResumeLayout n3Doc (entryKey "w3")))
  putStrLn ("N3 bypass=" ++ short (bypassDiagnosis n3Doc (entryKey "w3")))
  putStrLn ("N3 atomically=" ++ short (atomicallyAppDiagnosis n3Doc (entryKey "w3")))
  putStrLn ("N4 ref=" ++ short (caseResumeLayout n4Doc (entryKey "w4")))
  putStrLn ("N4 entrySeq=" ++ short (entrySeqDiagnosis n4Doc (entryKey "w4")))
  putStrLn ("N4 newTVar=" ++ short (newTVarAppDiagnosis n4Doc (entryKey "w4")))

shapes :: FilePath -> IO ()
shapes fp = do
  text <- readFile fp
  raw <- either fail pure (parseJson text)
  doc <- either fail pure (readAstDoc raw)
  tops <- either fail pure (topBindings doc)
  forM_ tops $ \(i, _, _) ->
    putStrLn (LM.identName i
      ++ " entrySeq=" ++ show (entrySeqShape doc i)
      ++ " case=" ++ show (caseShape doc i)
      ++ " supported=" ++ show (supportedCaseShape doc i)
      ++ " bypass=" ++ show (bypassShape doc i))

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["refusals"] -> refusals
    ["shapes", fp] -> shapes fp
    _ -> fail "usage: probe refusals | probe shapes <doc>"
"""
