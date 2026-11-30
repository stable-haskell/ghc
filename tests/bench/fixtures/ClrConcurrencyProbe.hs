-- SPDX-License-Identifier: Apache-2.0
-- | Executable probe for Note [Concurrency Core Lowering]
-- (JstgToCil Tier-3 concurrency core: erased @newMVar#@, applied
-- @throwIO@, and the @forkIO2@ child-thread handler).
--
-- Shapes are generic (an empty @MVar#@ cell, a sequenced @throwIO@, a
-- @catch#@ over the pinned @forkIO2@ handler identity, the general
-- list worker @head@; no benchmark, workload, or library unfolding
-- beyond the pinned identities). Each case drives 'lowerDoc'
-- (strict, the production pipeline) over a minimal synthetic document
-- and prints one @name:status[:detail]@ line. Exits nonzero when any
-- expectation fails, so the harness treats the pre-fix tree as red
-- and the fixed tree as green.
module Main where

import Data.List (isInfixOf)
import qualified Jstg.Ast as Ast
import JstgToCil (lowerDoc)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- ---------------------------------------------------------------------------
-- Builders (mirroring ClrPapScalarProbe: top idents, void/state spellings).

top :: String -> Ast.AstIdent
top name =
  Ast.AstIdent Ast.BindingEntity (Just "probe") (Just "Probe") "v" name
    Nothing Nothing

lib :: String -> String -> Ast.AstIdent
lib modName name =
  Ast.AstIdent Ast.BindingEntity (Just "ghc-internal") (Just modName) "v"
    name Nothing Nothing

topBinder :: String -> Ast.AstBinder
topBinder name = Ast.AstBinder (top name) [] Nothing

stateBinder :: Ast.AstBinder
stateBinder = Ast.AstBinder (top "s") [] Nothing

objRet :: Maybe [Ast.AstRep]
objRet = Just [Ast.AstRep "lifted"]

num :: String -> Ast.AstArg
num val = Ast.AstLitArg (Ast.NumberLiteral "int64" val)

voidArg :: Ast.AstArg
voidArg = Ast.AstVar (lib "GHC.Internal.Prim" "void#")

forkIO2Fun :: Ast.AstIdent
forkIO2Fun = lib "GHC.Internal.Conc.Sync" "forkIO2"

headFun :: Ast.AstIdent
headFun = lib "GHC.Internal.List" "head"

-- | The @-O2@ specializer sibling @head1@: same single-spine worker.
head1Fun :: Ast.AstIdent
head1Fun = lib "GHC.Internal.List" "head1"

throwIOFun :: Ast.AstIdent
throwIOFun = lib "GHC.Internal.IO" "throwIO"

mkDoc :: [Ast.AstBind] -> Ast.AstDoc
mkDoc binds =
  Ast.AstDoc "2.2" "probe" "Probe" [] [Ast.AstBindGroup False binds] [] [] []

mkDocExt :: [Ast.AstExternal] -> [Ast.AstBind] -> Ast.AstDoc
mkDocExt exts binds =
  Ast.AstDoc "2.2" "probe" "Probe" [] [Ast.AstBindGroup False binds]
    [] [] exts

extThrowIO :: Ast.AstExternal
extThrowIO = Ast.AstExternal throwIOFun 4 "reentrant" "" Nothing Nothing

extForkIO2 :: Ast.AstExternal
extForkIO2 = Ast.AstExternal forkIO2Fun 2 "reentrant" "" Nothing Nothing

extHead :: Ast.AstExternal
extHead = Ast.AstExternal headFun 1 "reentrant" "" Nothing Nothing

extHead1 :: Ast.AstExternal
extHead1 = Ast.AstExternal head1Fun 1 "reentrant" "" Nothing Nothing

mkEntry :: String -> Ast.AstExpr -> Ast.AstBind
mkEntry name body =
  Ast.AstBind (topBinder name)
    (Ast.AstClosure "reentrant" "current" [] [] body objRet Nothing)

-- | A nullary-observable IO action @act = \\s -> void#@ (the state
-- slot erases to a null object, exactly like real state-passing
-- home code after token erasure).
actBind :: Ast.AstBind
actBind = Ast.AstBind (topBinder "act")
  (Ast.AstClosure "reentrant" "current" [] [stateBinder]
    (Ast.AstApp (lib "GHC.Internal.Prim" "void#") []) objRet Nothing)

-- | @newMVar#@ with only the erased state token: the pinned
-- @newEmptyMVar@ unfolding. Post-fix this allocates 'GhcMVar.NewEmpty'.
emptyMVarDoc :: Ast.AstDoc
emptyMVarDoc = mkDoc
  [ mkEntry "entry"
      (Ast.AstOp (Ast.PrimOp "newMVar#") [voidArg] [] Nothing)
  ]

-- | Sequenced @throwIO dictIP dictEx payload s@: the two dictionaries
-- carry no carrier content, so lowering mirrors @raiseIO#@ exactly.
throwIODoc :: Ast.AstDoc
throwIODoc = mkDocExt [extThrowIO]
  [ mkEntry "entry"
      (Ast.AstApp throwIOFun [num "0", num "0", num "1", voidArg])
  ]

-- | @catch# [act forkIO2 s@: the child-thread top handler every
-- @forkIO@ threads through @catch#@. Post-fix the handler resolves
-- to @HsThread.ForkIO2@ instead of refusing as a higher-order global.
catchForkIO2Doc :: Ast.AstDoc
catchForkIO2Doc = mkDocExt [extForkIO2]
  [ actBind
  , mkEntry "entry"
      (Ast.AstOp (Ast.PrimOp "catch#")
        [Ast.AstVar (top "act"), Ast.AstVar forkIO2Fun, voidArg] [] Nothing)
  ]

-- | An applied @forkIO2 payload s@: routes to @HsThread.ForkIO2@.
appliedForkIO2Doc :: Ast.AstDoc
appliedForkIO2Doc = mkDocExt [extForkIO2]
  [ mkEntry "entry" (Ast.AstApp forkIO2Fun [num "2", voidArg])
  ]

-- | The general list worker @head@: projects the cons head lane
-- (see Note [Canonical List Append, Index, Length, and Iterate]).
-- The unit-level spine is a placeholder object; lowering succeeds
-- and the empty-list raise stays in the method body.
headDoc :: Ast.AstDoc
headDoc = mkDocExt [extHead]
  [ mkEntry "entry" (Ast.AstApp headFun [num "0"])
  ]

-- | The @head1@ specializer sibling: lowers through the shared
-- 'CanonHead' lane exactly like @head@.
head1Doc :: Ast.AstDoc
head1Doc = mkDocExt [extHead1]
  [ mkEntry "entry" (Ast.AstApp head1Fun [num "0"])
  ]

-- | Malformed shapes (must refuse closed): @throwIO@ with a missing
-- payload, @newMVar#@ with two values, @forkIO2@ underapplied,
-- @head@ with two spines.
throwIOMissingDoc :: Ast.AstDoc
throwIOMissingDoc = mkDocExt [extThrowIO]
  [ mkEntry "entry" (Ast.AstApp throwIOFun [num "0", num "1"])
  ]

newMVarTwoDoc :: Ast.AstDoc
newMVarTwoDoc = mkDoc
  [ mkEntry "entry"
      (Ast.AstOp (Ast.PrimOp "newMVar#") [num "1", num "2", voidArg]
        [] Nothing)
  ]

forkIO2UnderDoc :: Ast.AstDoc
forkIO2UnderDoc = mkDocExt [extForkIO2]
  [ mkEntry "entry" (Ast.AstApp forkIO2Fun [num "2"])
  ]

headTwoDoc :: Ast.AstDoc
headTwoDoc = mkDocExt [extHead]
  [ mkEntry "entry" (Ast.AstApp headFun [num "0", num "1"])
  ]

head1TwoDoc :: Ast.AstDoc
head1TwoDoc = mkDocExt [extHead1]
  [ mkEntry "entry" (Ast.AstApp head1Fun [num "0", num "1"])
  ]

-- ---------------------------------------------------------------------------
-- Checks.

expectLoweredWith :: String -> Ast.AstDoc -> String -> IO Bool
expectLoweredWith name doc token = case lowerDoc doc of
  Right asm
    | token `isInfixOf` show asm -> do
        putStrLn (name ++ ":lowered")
        return True
    | otherwise -> do
        hPutStrLn stderr (name ++ ": LOWERED WITHOUT " ++ token)
        return False
  Left err -> do
    hPutStrLn stderr (name ++ ": UNEXPECTED REFUSAL: " ++ err)
    return False

expectRefusedWith :: String -> Ast.AstDoc -> String -> IO Bool
expectRefusedWith name doc prefix = case lowerDoc doc of
  Left err
    | prefix `isInfixOf` err -> do
        putStrLn (name ++ ":refused:" ++ err)
        return True
    | otherwise -> do
        hPutStrLn stderr (name ++ ": WRONG REFUSAL: " ++ err)
        return False
  Right _ -> do
    hPutStrLn stderr (name ++ ": UNEXPECTEDLY LOWERED (want refusal)")
    return False

main :: IO ()
main = do
  okEmpty <- expectLoweredWith "newmvar-empty" emptyMVarDoc "NewEmpty"
  okThrow <- expectLoweredWith "throwio" throwIODoc "HsExnNew"
  okCatch <- expectLoweredWith "catch-forkio2-handler" catchForkIO2Doc
    "ForkIO2"
  okApplied <- expectLoweredWith "applied-forkio2" appliedForkIO2Doc
    "ForkIO2"
  okHead <- expectLoweredWith "head" headDoc "Prelude.head: empty list"
  okHead1 <- expectLoweredWith "head1" head1Doc "Prelude.head: empty list"
  okThrowNeg <- expectRefusedWith "throwio-missing-payload" throwIOMissingDoc
    "unsupported higher-order global"
  okMVarNeg <- expectRefusedWith "newmvar-two-values" newMVarTwoDoc
    "unknown primop: newMVar#"
  okForkNeg <- expectRefusedWith "forkio2-underapplied" forkIO2UnderDoc
    "unsupported higher-order global"
  okHeadNeg <- expectRefusedWith "head-two-args" headTwoDoc
    "unsupported higher-order global"
  okHead1Neg <- expectRefusedWith "head1-two-args" head1TwoDoc
    "unsupported higher-order global"
  if okEmpty && okThrow && okCatch && okApplied && okHead && okHead1
    && okThrowNeg && okMVarNeg && okForkNeg && okHeadNeg && okHead1Neg
    then putStrLn "probe: OK"
    else do
      hPutStrLn stderr "probe: FAILED"
      exitFailure
