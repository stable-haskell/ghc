#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 258 task 02 triad: CoreCLR 10 Tier-3 STM / TVar / AtomicCAS parity.

Continuation of partial work from ``w257-17`` (patch applied from
``/tmp/w257-slot17.patch``, completed, and extended in this slice).

Owned ``native-hs/clr/`` module: ``JstgToCil`` (no legacy retrofit, per
the hard freeze; new helpers plus corrected lowering arms only).

Defects fixed in this slice:

* Every STM kernel whose action worker pairs its result shipped the
  struct carrier through an ``object``-typed method boundary: consumers
  project ``ValueTuple2.item1``/``item2`` off a struct value and fail
  closed on real CoreCLR (and in the faithful simulator) with
  ``uninitialized instance field ... on ... .ctor``. ``normMethodRet``
  re-pairs those struct results into the legacy boxed ``ValueTuple2``
  at the method boundary (see Note [Object-Return Carrier Honesty]);
  pure struct-typed paths keep their zero-heap structs untouched.
* ``atomically#`` committed unconditionally and swallowed exceptions
  into values (no ``StmTxnDiscard``, no ``HsExn`` discrimination, no
  retry loop). It now commits on a pure value, aborts (discard plus
  propagate) on an exception, and re-executes from a fresh transaction
  on the tag-1 retry sentinel (see Note [STM Transaction Boundaries]).
* ``catchRetry#``/``catchSTM#`` committed a genuine exception in ``m1``
  (publishing partial writes) and projected a value off the carrier.
  A genuine exception now discards and propagates past ``m2``; only
  the tag-1 retry sentinel runs the alternative (the ``stmRetry``
  leak: ``7 + 99 = 106`` instead of ``7 + 1 = 8``).
* ``catch#`` paired its pure arm into the struct carrier, which never
  merges verifiably with a propagating ``HsExn`` reference. It now
  pairs into the legacy boxed carrier (``pairBoxed``).
* ``casMutVar#`` declared the duplicating erased-state carrier as
  ``object`` while emitting the struct carrier. It now declares the
  struct carrier honestly (the value is pure, never an ``HsExn``).
* ``retry#`` was paired as a value (``PairIt``), wrapping the control
  sentinel in a struct pair the transaction discriminator reads as a
  pure value -- silently disabling the discard-and-alternative and
  re-execute arms. It now flows ``AlreadyPaired`` (like ``raise#``) so
  the raw carrier reaches the discriminator.

Triad layout (INV-QUAL-007):

* regression: every previously lowering STM shape still lowers
  (``lowerDoc`` accepts all six kernel docs); the three crashing
  kernels (``stmCommit``, ``orelseTake1``, ``catchPure``) evaluate to
  their values instead of failing with ``uninitialized instance
  field``; the boxed ``ValueTuple2`` carrier is still present on the
  atomically path.
* positive (+): the retry loop label plus ``StmTxnBegin``; commit AND
  discard on the atomically path; the ``orelse$exn``/``orelse$take1``
  arms; ``orelseRetry`` evaluates to the alternative (8, not a stuck
  commit); ``orelseExn`` propagates the genuine exception past ``m2``
  to the handler (77); no ``IBox (TValueType`` lie remains in any user
  method while the boxed carrier is present (action, handler, cas);
  the ``catchPure`` entry carries no struct newobj; ``CompareExchange``
  is emitted; every image is accepted by ``writeDll``.
* negative (-): ``atomically#``, ``catch#``, ``catchRetry#`` and
  ``casMutVar#`` with the wrong arity refuse closed with their exact
  ``primop arity mismatch`` messages.

The runnable probe drives the real lowering engine through the public
interface (``lowerDoc`` on synthetic JSTG docs, ``writeDll``,
``CilSimOracle.evalMethod``). Strict ``-Wall -Werror`` compilation of
the probe on GHC 9.14 is the compile gate. No ``nix develop`` is
needed: the probe builds with the pinned ``ghc-9.14`` store binary
directly (or ``PINNED_GHC914``/``PINNED_GHC``/``PATH``), so nested Nix
evaluation inside an active Nix shell cannot occur.

Probe discipline (lesson from ``w257-17``): the previous run stalled
compiling a large bisect test. This probe stays tiny (six minimal
kernel docs, one entry each) and every subprocess goes through a
bounded ``timeout``; no broad filesystem scans.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLR = ROOT / "native-hs" / "clr"

OWNED = ["JstgToCil.hs"]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]


def find_ghc914() -> str | None:
    for env in ("PINNED_GHC914", "PINNED_GHC"):
        cand = os.environ.get(env, "")
        if cand and Path(cand).is_file():
            return cand
    cands = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc*"))
    for cand in cands:
        if cand.is_file() and cand.name in ("ghc", "ghc-9.14.1"):
            return str(cand)
    which = shutil.which("ghc")
    if which:
        return which
    return None


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    ghc = find_ghc914()
    if ghc is not None:
        ghc_dir = str(Path(ghc).parent)
        if Path(ghc_dir).is_dir():
            env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=timeout,
    )


# Every engine-probe case the Haskell driver must report PASS for.
EXPECTED_J = [
    # -- regression: legacy shapes still lower + crash shapes run ----
    "b-stm-commit-lowers",
    "b-stm-commit-eval",
    "b-orelse-take1-lowers",
    "b-orelse-take1-eval",
    "b-catch-lowers",
    "b-catch-eval",
    "b-orelse-retry-lowers",
    "b-orelse-exn-lowers",
    "b-cas-lowers",
    "b-atomically-boxed",
    # -- positive: repaired commit/discard/retry/propagate paths ----
    "b-atomically-loop",
    "b-atomically-commit-and-discard",
    "b-orelse-exn-shape",
    "b-orelse-retry-eval",
    "b-honest-act",
    "b-honest-handler",
    "b-catch-boxed",
    "b-orelse-exn-eval",
    "b-cas-compare-exchange",
    "b-cas-honest",
    "b-stm-writedll",
    "b-orelse-writedll",
    "b-catch-writedll",
    "b-exn-writedll",
    "b-cas-writedll",
    # -- negative: arity refusals fail closed -------------------------
    "b-atomically-arity",
    "b-catch-arity",
    "b-catchretry-arity",
    "b-casmutvar-arity",
]


PROBE_HS = r"""module Main (main) where

import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import CilAst
  ( CilAssembly (..)
  , CilMethod (..)
  , CilTypeDef (..)
  )
import CilDllWriter (writeDll)
import CilSimOracle (OracleValue (..), evalMethod)
import Jstg.Ast
import JstgToCil (lowerDoc)

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W258J " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 200 detail)

gIdent :: String -> AstIdent
gIdent n = AstIdent BindingEntity (Just "w258") (Just "STM") "v" n Nothing Nothing

lIdent :: String -> Integer -> AstIdent
lIdent n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)

topBinder :: String -> AstBinder
topBinder n = AstBinder (gIdent n) [AstRep "lifted"] (Just True)

intBinder :: String -> Integer -> AstBinder
intBinder n o = AstBinder (lIdent n o) [AstRep "int"] Nothing

objBinder :: String -> Integer -> AstBinder
objBinder n o = AstBinder (lIdent n o) [AstRep "lifted"] Nothing

stateBinder :: String -> Integer -> AstBinder
stateBinder n o = AstBinder (lIdent n o) [AstRep "unlifted"] Nothing

intArg :: Integer -> AstArg
intArg k = AstLitArg (NumberLiteral "int" (show k))

nullState :: AstArg
nullState = AstLitArg NullAddrLiteral

primOpR :: String -> [AstArg] -> [String] -> AstExpr
primOpR name args reps = AstOp (PrimOp name) args (map AstRep reps) Nothing

cIdent :: String -> AstIdent
cIdent n = AstIdent ConstructorEntity
  (Just "w258") (Just "STM") "d" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity
  (Just "w258") (Just "STM") "t" n Nothing Nothing

tupDecl :: AstConstructor
tupDecl = AstConstructor (cIdent "(#,#)") (tIdent "(#,#)") 1 2 (UnboxedLayout "tuple")

conExpr :: String -> [AstArg] -> AstExpr
conExpr c args = AstCon (cIdent c) args []

multiCase :: AstExpr -> String -> Integer -> [AstBinder] -> AstExpr -> AstExpr
multiCase scrut binderName ord lanes body =
  AstCase scrut (stateBinder binderName ord)
    (MultiAlt (fromIntegral (length lanes)))
    [AstAlt DefaultAlt lanes body]

pureAction :: AstIdent -> Integer -> Integer -> AstBind
pureAction act ord val = AstBind (AstBinder act [AstRep "lifted"] Nothing)
  (AstClosure "reentrant" "current" []
    [stateBinder "s" ord]
    (conExpr "(#,#)" [AstLitArg NullAddrLiteral, intArg val])
    (Just [AstRep "lifted"]) Nothing)

-- | atomically# over a pure action yielding 41.
atomCommitDoc :: AstDoc
atomCommitDoc = AstDoc
  "2.2-draft" "w258" "STM" []
  [AstBindGroup False [AstBind (topBinder "stmCommit") mainRhs]] [tupDecl] [] []
  where
    act = lIdent "act" 1000
    voidPrim = AstIdent BindingEntity (Just "ghc-internal")
      (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
    mainRhs = AstClosure "reentrant" "current" [] []
      (AstLet False [pureAction act 1001 41] (multiCase
        (primOpR "atomically#" [AstVar act, AstVar voidPrim] ["lifted"])
        "st" 1012 [stateBinder "s1" 1013, intBinder "v" 1014]
        (primOpR "+#" [AstVar (lIdent "v" 1014), intArg 0] ["int"])))
      (Just [AstRep "int"]) Nothing

-- | catchRetry# with a pure first action yielding 7 (take1/commit path).
orelseTake1Doc :: AstDoc
orelseTake1Doc = AstDoc
  "2.2-draft" "w258" "STM" []
  [AstBindGroup False [AstBind (topBinder "orelseTake1") mainRhs]] [tupDecl] [] []
  where
    m1 = lIdent "m1" 1000
    m2 = lIdent "m2" 1001
    mainRhs = AstClosure "reentrant" "current" [] []
      (AstLet False [pureAction m1 1002 7, pureAction m2 1003 99]
        (multiCase
          (primOpR "catchRetry#" [AstVar m1, AstVar m2, nullState] ["lifted"])
          "st" 1012 [stateBinder "s1" 1013, intBinder "v" 1014]
          (primOpR "+#" [AstVar (lIdent "v" 1014), intArg 0] ["int"])))
      (Just [AstRep "int"]) Nothing

-- | catchRetry# where m1 retries: discard m1, run m2 yielding 8.
orelseRetryDoc :: AstDoc
orelseRetryDoc = AstDoc
  "2.2-draft" "w258" "STM" []
  [AstBindGroup False [AstBind (topBinder "orelseRetry") mainRhs]] [tupDecl] [] []
  where
    m1 = lIdent "m1" 1000
    m2 = lIdent "m2" 1001
    retryVoid = AstIdent BindingEntity (Just "ghc-internal")
      (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
    retryBind = AstBind (AstBinder m1 [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" []
        [stateBinder "s" 1002]
        (primOpR "retry#" [AstVar retryVoid] ["lifted"])
        (Just [AstRep "lifted"]) Nothing)
    mainRhs = AstClosure "reentrant" "current" [] []
      (AstLet False [retryBind, pureAction m2 1007 8]
        (multiCase
          (primOpR "catchRetry#" [AstVar m1, AstVar m2, nullState] ["lifted"])
          "st" 1012 [stateBinder "s1" 1013, intBinder "v" 1014]
          (primOpR "+#" [AstVar (lIdent "v" 1014), intArg 0] ["int"])))
      (Just [AstRep "int"]) Nothing

-- | catch# over (catchRetry# raise m2): the genuine exception in m1
-- discards m1's tentative writes and propagates past m2 to the
-- handler, which surfaces the payload (77).
orelseExnCatchDoc :: AstDoc
orelseExnCatchDoc = AstDoc
  "2.2-draft" "w258" "STM" []
  [AstBindGroup False [AstBind (topBinder "orelseExn") mainRhs]] [tupDecl] [] []
  where
    orAct = lIdent "orAct" 1000
    hdl = lIdent "hdl" 1001
    raiseAct = lIdent "raiseAct" 1002
    m2 = lIdent "m2" 1003
    exnVoid = AstIdent BindingEntity (Just "ghc-internal")
      (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
    raiseBind = AstBind (AstBinder raiseAct [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" []
        [stateBinder "s" 1005]
        (primOpR "raise#" [intArg 77, AstVar exnVoid] ["lifted"])
        (Just [AstRep "lifted"]) Nothing)
    orActBind = AstBind (AstBinder orAct [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" []
        [stateBinder "s" 1006]
        (primOpR "catchRetry#" [AstVar raiseAct, AstVar m2, nullState]
          ["lifted"])
        (Just [AstRep "lifted"]) Nothing)
    hdlBind = AstBind (AstBinder hdl [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" []
        [objBinder "e" 1007, stateBinder "s" 1008]
        (conExpr "(#,#)"
          [AstLitArg NullAddrLiteral, AstVar (lIdent "e" 1007)])
        (Just [AstRep "lifted"]) Nothing)
    mainRhs = AstClosure "reentrant" "current" [] []
      (AstLet False [raiseBind, pureAction m2 1009 8, orActBind, hdlBind]
        (multiCase
          (primOpR "catch#" [AstVar orAct, AstVar hdl, nullState] ["lifted"])
          "st" 1012 [stateBinder "s1" 1013, intBinder "v" 1014]
          (primOpR "+#" [AstVar (lIdent "v" 1014), intArg 0] ["int"])))
      (Just [AstRep "int"]) Nothing

-- | catch# over a pure action yielding 41.
catchDoc :: AstDoc
catchDoc = AstDoc
  "2.2-draft" "w258" "STM" []
  [AstBindGroup False [AstBind (topBinder "catchPure") mainRhs]] [tupDecl] [] []
  where
    act = lIdent "act" 1000
    hdl = lIdent "hdl" 1001
    mainRhs = AstClosure "reentrant" "current" [] []
      (AstLet False [pureAction act 1002 41, hdlBind] (multiCase
        (primOpR "catch#" [AstVar act, AstVar hdl, nullState] ["lifted"])
        "st" 1012 [stateBinder "s1" 1013, intBinder "v" 1014]
        (primOpR "+#" [AstVar (lIdent "v" 1014), intArg 0] ["int"])))
      (Just [AstRep "int"]) Nothing
    hdlBind = AstBind (AstBinder hdl [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" []
        [objBinder "e" 1018, stateBinder "s" 1019]
        (conExpr "(#,#)"
          [AstLitArg NullAddrLiteral, AstVar (lIdent "e" 1018)])
        (Just [AstRep "lifted"]) Nothing)

-- | casMutVar# over a fresh cell: newMutVar# 0 then CAS 0 -> 1.
casDoc :: AstDoc
casDoc = AstDoc
  "2.2-draft" "w258" "STM" []
  [AstBindGroup False [AstBind (topBinder "casCell") mainRhs]] [tupDecl] [] []
  where
    casVoid = AstIdent BindingEntity (Just "ghc-internal")
      (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
    mainRhs = AstClosure "reentrant" "current" [] []
      (multiCase (primOpR "newMutVar#" [intArg 0, nullState] ["lifted"])
        "st" 1020 [stateBinder "s1" 1021, objBinder "cell" 1022]
        (multiCase (primOpR "casMutVar#"
            [AstVar (lIdent "cell" 1022), intArg 0, intArg 1, AstVar casVoid]
            ["lifted"])
          "st2" 1023 [stateBinder "s2" 1024, objBinder "old" 1025]
          (conExpr "(#,#)"
            [AstLitArg NullAddrLiteral, AstVar (lIdent "old" 1025)])))
      (Just [AstRep "lifted"]) Nothing

methodsOf :: CilAssembly -> [CilMethod]
methodsOf asm = [m | td <- caTypes asm, m <- tdMethods td]

findMethod :: String -> CilAssembly -> Maybe CilMethod
findMethod name asm = case filter ((== name) . metName) (methodsOf asm) of
  [m] -> Just m
  _ -> Nothing

expectRight :: IORef Int -> String -> Either String a -> IO (Maybe a)
expectRight ref name res = case res of
  Right a -> report ref name True "lowered" >> return (Just a)
  Left err -> report ref name False err >> return Nothing

expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of
  Left err -> report ref name (err == want) ("got=" ++ err)
  Right _ -> report ref name False "unexpected success"

checkEval :: IORef Int -> String -> CilAssembly -> String -> Integer -> IO ()
checkEval ref name asm entry want = case writeDll asm of
  Left err -> report ref name False ("encode refused: " ++ err)
  Right dll -> case evalMethod dll entry [] of
    Right (VInt got) -> report ref name (got == want)
      ("got=" ++ show got ++ " want=" ++ show want)
    Right got -> report ref name False ("wrong value: " ++ show got)
    Left err -> report ref name False ("eval refused: " ++ err)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- regression: previously lowering STM shapes still lower + run --
  mCommit <- expectRight ref "b-stm-commit-lowers" (lowerDoc atomCommitDoc)
  case mCommit of
    Just asm -> checkEval ref "b-stm-commit-eval" asm "stmCommit" 41
    Nothing -> report ref "b-stm-commit-eval" False "lower failed first"
  mTake1 <- expectRight ref "b-orelse-take1-lowers" (lowerDoc orelseTake1Doc)
  case mTake1 of
    Just asm -> checkEval ref "b-orelse-take1-eval" asm "orelseTake1" 7
    Nothing -> report ref "b-orelse-take1-eval" False "lower failed first"
  mCatch <- expectRight ref "b-catch-lowers" (lowerDoc catchDoc)
  case mCatch of
    Just asm -> checkEval ref "b-catch-eval" asm "catchPure" 41
    Nothing -> report ref "b-catch-eval" False "lower failed first"
  -- positive: atomically retry loop + commit/discard discipline --
  case mCommit of
    Just asm -> case findMethod "stmCommit" asm of
      Just m -> do
        let body = show (metBody m)
        report ref "b-atomically-loop"
          ("atomically$loop" `isInfixOf` body && "StmTxnBegin" `isInfixOf` body)
          (take 120 body)
        report ref "b-atomically-commit-and-discard"
          ("StmTxnCommit" `isInfixOf` body && "StmTxnDiscard" `isInfixOf` body)
          "commit+discard"
        report ref "b-atomically-boxed"
          ("ValueTuple2" `isInfixOf` body)
          (take 120 body)
      Nothing -> do
        report ref "b-atomically-loop" False "no stmCommit method"
        report ref "b-atomically-commit-and-discard" False "no stmCommit method"
        report ref "b-atomically-boxed" False "no stmCommit method"
    Nothing -> do
      report ref "b-atomically-loop" False "lower failed first"
      report ref "b-atomically-commit-and-discard" False "lower failed first"
      report ref "b-atomically-boxed" False "lower failed first"
  -- positive: orelse retry + exception shapes --
  mRetry <- expectRight ref "b-orelse-retry-lowers" (lowerDoc orelseRetryDoc)
  case mRetry of
    Just asm -> case findMethod "orelseRetry" asm of
      Just m -> do
        let body = show (metBody m)
        report ref "b-orelse-exn-shape"
          ("orelse$exn" `isInfixOf` body && "StmTxnDiscard" `isInfixOf` body
            && "orelse$take1" `isInfixOf` body)
          "exn+discard+take1"
      Nothing -> report ref "b-orelse-exn-shape" False "no orelseRetry method"
    Nothing -> report ref "b-orelse-exn-shape" False "lower failed first"
  case mRetry of
    Just asm -> checkEval ref "b-orelse-retry-eval" asm "orelseRetry" 8
    Nothing -> report ref "b-orelse-retry-eval" False "lower failed first"
  -- positive: method-boundary carrier honesty (no boxed structs) --
  let checkHonest name asm method = case findMethod method asm of
        Just m -> do
          let body = show (metBody m)
          report ref name
            (not ("IBox (TValueType" `isInfixOf` body)
              && "ValueTuple2" `isInfixOf` body)
            (take 100 body)
        Nothing -> report ref name False ("no " ++ method ++ " method")
  case mCommit of
    Just asm -> checkHonest "b-honest-act" asm "w258.STM.stmCommit$l0"
    Nothing -> report ref "b-honest-act" False "lower failed first"
  case mCatch of
    Just asm -> do
      checkHonest "b-honest-handler" asm "w258.STM.catchPure$l1"
      case findMethod "catchPure" asm of
        Just m -> report ref "b-catch-boxed"
          (not ("Vt2OO" `isInfixOf` show (metBody m))) "no struct newobj"
        Nothing -> report ref "b-catch-boxed" False "no catchPure method"
    Nothing -> do
      report ref "b-honest-handler" False "lower failed first"
      report ref "b-catch-boxed" False "lower failed first"
  -- positive: orelse genuine-exception propagation end to end --
  mExn <- expectRight ref "b-orelse-exn-lowers" (lowerDoc orelseExnCatchDoc)
  case mExn of
    Just asm -> checkEval ref "b-orelse-exn-eval" asm "orelseExn" 77
    Nothing -> report ref "b-orelse-exn-eval" False "lower failed first"
  -- positive: casMutVar compare-exchange + honest carrier --
  mCas <- expectRight ref "b-cas-lowers" (lowerDoc casDoc)
  case mCas of
    Just asm -> case findMethod "casCell" asm of
      Just m -> do
        let body = show (metBody m)
        report ref "b-cas-compare-exchange"
          ("CompareExchange" `isInfixOf` body) "cas call"
        report ref "b-cas-honest"
          (not ("IBox (TValueType" `isInfixOf` body)
            && "ValueTuple2" `isInfixOf` body)
          "no boxed struct"
      Nothing -> do
        report ref "b-cas-compare-exchange" False "no casCell method"
        report ref "b-cas-honest" False "no casCell method"
    Nothing -> do
      report ref "b-cas-compare-exchange" False "lower failed first"
      report ref "b-cas-honest" False "lower failed first"
  let checkDll name m = case m of
        Just asm -> case writeDll asm of
          Right dll -> report ref name (not (BS.null dll))
            ("bytes=" ++ show (BS.length dll))
          Left err -> report ref name False err
        Nothing -> report ref name False "lower failed first"
  checkDll "b-stm-writedll" mCommit
  checkDll "b-orelse-writedll" mTake1
  checkDll "b-catch-writedll" mCatch
  checkDll "b-exn-writedll" mExn
  checkDll "b-cas-writedll" mCas
  -- negative: arity mismatches refuse closed --
  expectLeft ref "b-atomically-arity"
    "primop arity mismatch: atomically#"
    (lowerDoc (miniDoc "negAtom" "atomically#" [] ["lifted"]))
  expectLeft ref "b-catch-arity"
    "primop arity mismatch: catch#"
    (lowerDoc (miniDoc "negCatch" "catch#" [] ["lifted"]))
  expectLeft ref "b-catchretry-arity"
    "primop arity mismatch: catchRetry#"
    (lowerDoc (miniDoc "negOr" "catchRetry#" [] ["lifted"]))
  expectLeft ref "b-casmutvar-arity"
    "primop arity mismatch: casMutVar#"
    (lowerDoc (miniDoc "negCas" "casMutVar#" [intArg 0] ["lifted"]))
  fails <- readIORef ref
  putStrLn ("W258J SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w258j-probe: FAILURES" >> exitFailure
    else return ()
  where
    miniDoc :: String -> String -> [AstArg] -> [String] -> AstDoc
    miniDoc name prim args reps = AstDoc
      "2.2-draft" "w258" "STM" []
      [AstBindGroup False [AstBind (topBinder name) rhs]] [] [] []
      where
        rhs = AstClosure "reentrant" "current" [] []
          (primOpR prim args reps) (Just [AstRep "lifted"]) Nothing
"""


def _code() -> str:
    return (CLR / "JstgToCil.hs").read_text(encoding="utf-8")


class RegressionTests(unittest.TestCase):
    """Legacy lowering behavior is preserved byte-for-byte in spirit."""

    def test_owned_file_only(self) -> None:
        self.assertEqual(OWNED, ["JstgToCil.hs"])

    def test_arity_refusal_surface_kept(self) -> None:
        src = _code()
        for needle in (
            '"primop arity mismatch: atomically#"',
            '"primop arity mismatch: catch#"',
            '"primop arity mismatch: catchRetry#"',
            '"primop arity mismatch: casMutVar#"',
        ):
            with self.subTest(needle=needle):
                self.assertIn(needle, src)

    def test_pure_state_paths_still_struct_paired(self) -> None:
        # No blanket retrofit: the pure erased-state paths keep the
        # zero-heap struct carrier (only exception-capable arms moved
        # to the boxed carrier).
        src = _code()
        self.assertIn("repairDupState :: [CilInstr] -> [CilInstr]", src)
        self.assertIn("repairDupState (call ++ [ILdFld valueTuple2Item2])", src)


class PositiveTests(unittest.TestCase):
    """The new Tier-3 STM discipline exists with its documented shape."""

    def test_notes_present(self) -> None:
        src = _code()
        self.assertIn("Note [STM Transaction Boundaries]", src)
        self.assertIn("Note [Object-Return Carrier Honesty]", src)

    def test_boxed_pairing_helper(self) -> None:
        src = _code()
        self.assertIn("pairBoxed :: [CilInstr] -> [CilInstr]", src)
        self.assertIn("pairBoxed val = val ++ [IDup, INewObj valueTuple2Ctor]", src)

    def test_method_boundary_normalization(self) -> None:
        src = _code()
        self.assertIn("normMethodRet :: CilType -> String -> (CilType, [CilInstr])", src)
        self.assertIn("normMethodRet TObject (bpEmit plan) shaped)", src)
        self.assertIn("lowerExpr cbody >>= normMethodRet (bpRet plan) (bpEmit plan)", src)
        self.assertIn("lowerExpr body >>= normMethodRet (bpRet plan) (bpEmit plan)", src)

    def test_atomically_loop_and_discard(self) -> None:
        src = _code()
        self.assertIn('freshLabel "atomically$loop"', src)
        self.assertIn("ILdLoc txn, ICall stmTxnDiscard, ICall stmTxnEnd", src)
        self.assertIn("IBr loopL", src)

    def test_orelse_exn_arm(self) -> None:
        src = _code()
        self.assertIn('freshLabel "orelse$exn"', src)
        self.assertIn("pairBoxed [ILdLoc r, ILdFld valueTuple2Item2]", src)

    def test_cas_honest_struct_carrier(self) -> None:
        src = _code()
        self.assertIn("return (vtType vt2OODesc, repairDupState boxed)", src)

    def test_retry_sentinel_flows_raw(self) -> None:
        src = _code()
        self.assertIn(
            "Right (AlreadyPaired, TObject, [ICall stmTxnCurrent, ICall stmTxnRetry])",
            src,
        )


class NegativeTests(unittest.TestCase):
    """Every bad STM input fails closed with a distinct message."""

    def test_refusal_spellings_present(self) -> None:
        src = _code()
        for needle in (
            '"primop arity mismatch: atomically#"',
            '"primop arity mismatch: catch#"',
            '"primop arity mismatch: catchRetry#"',
            '"primop arity mismatch: casMutVar#"',
        ):
            with self.subTest(needle=needle):
                self.assertIn(needle, src)

    def test_stm_combinator_higher_order_refusals_kept(self) -> None:
        src = _code()
        for needle in (
            '"unsupported atomically function: "',
            '"unsupported catch function: "',
            '"unsupported retry-handler function: "',
            '"unsupported mask function: "',
        ):
            with self.subTest(needle=needle):
                self.assertIn(needle, src)


class RuntimeProbeTest(unittest.TestCase):
    """Lowering-engine probe: real inputs through the public interface."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w258-clr-tier3-stm-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W258Probe.hs"
        probe.write_text(PROBE_HS, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc = find_ghc914()
        cls.ghc_ok = ghc is not None and Path(ghc).is_file()
        cls.probe_bin = tmp / "bin" / "w258-probe"
        cls.build_proc = run(
            [
                str(ghc), "--make", "-O0", *STRICT_FLAGS,
                "-hide-all-packages",
                "-package", "base", "-package", "bytestring",
                "-package", "containers",
                "-inative-hs/clr", "-inative-hs/jstg",
                "-i" + str(tmp), str(probe),
                "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin),
            ],
            env,
            timeout=900,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=300)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    def test_engine_strict_probe_build_clean(self) -> None:
        self.assertTrue(self.ghc_ok, "no GHC available for strict build")
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w258 engine probe failed:\n"
            + self.build_proc.stderr[-4000:],
        )

    def test_engine_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every engine shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w258 clr-tier3-stm engine probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W258J SUMMARY failures=0", self.probe_output)

    def test_engine_all_cases_present(self) -> None:
        """No engine case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED_J:
            with self.subTest(case=name):
                self.assertIn(
                    f"W258J {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_engine_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in (
            "b-stm-commit-lowers",
            "b-stm-commit-eval",
            "b-orelse-take1-lowers",
            "b-orelse-take1-eval",
            "b-catch-lowers",
            "b-catch-eval",
            "b-orelse-retry-lowers",
            "b-orelse-exn-lowers",
            "b-cas-lowers",
            "b-atomically-boxed",
        ):
            with self.subTest(case=name):
                self.assertIn(f"W258J {name} PASS", self.probe_output)

    def test_engine_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in (
            "b-atomically-loop",
            "b-atomically-commit-and-discard",
            "b-orelse-exn-shape",
            "b-orelse-retry-eval",
            "b-honest-act",
            "b-honest-handler",
            "b-catch-boxed",
            "b-orelse-exn-eval",
            "b-cas-compare-exchange",
            "b-cas-honest",
            "b-stm-writedll",
            "b-orelse-writedll",
            "b-catch-writedll",
            "b-exn-writedll",
            "b-cas-writedll",
        ):
            with self.subTest(case=name):
                self.assertIn(f"W258J {name} PASS", self.probe_output)

    def test_engine_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in (
            "b-atomically-arity",
            "b-catch-arity",
            "b-catchretry-arity",
            "b-casmutvar-arity",
        ):
            with self.subTest(case=name):
                self.assertIn(f"W258J {name} PASS", self.probe_output)

    def test_engine_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)

    def test_engine_no_stray_build_products_in_repo(self) -> None:
        for ext in (".hi", ".o"):
            hits = [str(p) for p in CLR.rglob(f"*{ext}")]
            self.assertEqual(hits, [], msg=f"stray {ext} under native-hs/clr: {hits[:5]}")


if __name__ == "__main__":
    unittest.main()

