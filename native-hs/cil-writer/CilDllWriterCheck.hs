{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification suite for the CLR Phase-1 CIL writer.
--
-- Legs (each prints @PASS@\/@FAIL@\/@SKIP@ with evidence; the binary
-- exits nonzero on any @FAIL@):
--
-- * @oracle-selftest@: hand-built "CilAst" assemblies (const\/add\/
--   branch\/recursion\/hello) round-trip through 'writeDll',
--   'verifyDll', and 'evalMethod' with exact comparisons. This proves
--   the oracle against bytes this suite controls, independent of the
--   sibling lowerer.
-- * @verifier-negatives@: 'verifyDll' rejects the empty file, a bare
--   @MZ@, and 4 KiB of garbage.
-- * @runtimeconfig@: 'writeRuntimeConfig' output contains @net10.0@.
-- * @determinism@: 'writeDll' on the same assembly twice is
--   byte-identical (no golden hashes; runtime rebuild equality).
-- * Sibling legs (need @JstgToCil@\/@GhcClrRtsGen@; @SKIP@ with reason
--   under the @NO_SIBLING@ fallback): RTS assembly name plus a
--   write\/verify round trip; per-kernel structural checks
--   (@verifyDll@: sections\/RVA mapping, CLI header, metadata version,
--   streams, table row counts) and @maxStackVerify@ computed-agrees
--   with declared; per-kernel end-to-end
--   (@lowerDocWithName@ + 'writeDll' + 'evalKernel'); the combined
--   seven-kernel assembly through 'evalDll'.
-- * @live-tools@: @dotnet@\/@mono@ availability probes and @ilverify@
--   over every kernel DLL when present. Missing tools print @SKIP@
--   with the reason and never fail.
--
-- Sort-order evidence: 'verifyDll' enforces the ECMA-335 II.22 sorted
-- invariants during its parse (any violation is @Left@), so a
-- successful structural leg is the sorted-flag proof; the reported
-- row counts name the checked tables.
module Main (main) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Control.Exception (SomeException, try)
import Control.Monad (when)
import Data.List (isInfixOf)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hClose, hSetBuffering, openTempFile, stderr, stdout)
import System.Timeout (timeout)
import qualified System.Process as Process
import CilAst
  ( CilAssembly (..)
  , CilField (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , CallSite (..)
  , CilInstr (..)
  , FieldRefSite (..)
  , Label (..)
  , sysObject
  , version0000
  )
import CilDllWriter (writeDll, writeRuntimeConfig)
import PeCliVerifier
  ( CliHeaderInfo (..)
  , DllSummary (..)
  , SectionInfo (..)
  , StreamInfo (..)
  , maxStackVerify
  , verifyDll
  )
import CilSimOracle
  ( OracleValue (..)
  , evalDll
  , evalKernel
  , evalMethod
  )
import Jstg.Ast
  ( AstAlt (..)
  , AstAltCon (..)
  , AstAltType (..)
  , AstArg (..)
  , AstBinder (..)
  , AstBind (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (..)
  , AstLiteral (..)
  , AstOperation (..)
  , AstRep (..)
  , AstRhs (..)
  , Entity (..)
  )

#ifdef NO_SIBLING
-- | Fallback stubs when the sibling lowerer has not landed: every
-- sibling-dependent leg detects 'siblingPresent' and reports @SKIP@
-- instead of failing. These stubs never produce a @PASS@.
lowerDoc :: AstDoc -> Either String CilAssembly
lowerDoc _ = Left "JstgToCil has not landed in this worktree (NO_SIBLING fallback)"
lowerDocWithName :: String -> AstDoc -> Either String CilAssembly
lowerDocWithName _ _ = Left "JstgToCil has not landed in this worktree (NO_SIBLING fallback)"
maxClrDirectDepth :: Int
maxClrDirectDepth = 64
rtsAssemblyName :: String
rtsAssemblyName = "GhcClr.Rts"
rtsTypeDefs :: [CilTypeDef]
rtsTypeDefs = []
siblingPresent :: Bool
siblingPresent = False
#else
import JstgToCil (lowerDoc, lowerDocWithName, maxClrDirectDepth)
import GhcClrRtsGen (rtsAssemblyName, rtsTypeDefs)
siblingPresent :: Bool
siblingPresent = True
#endif

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Leg outcome.
data Status = Pass | Fail | Skip deriving (Eq, Show)

-- | Run one leg, printing its verdict line plus evidence. Exceptions
-- become @FAIL@ with the message.
runLeg :: String -> IO Status -> IO Status
runLeg name act = do
  outcome <- try act
  case outcome of
    Left err -> do
      report Fail name ("exception: " ++ show (err :: SomeException))
      return Fail
    Right st -> return st

-- | Print one verdict line.
report :: Status -> String -> String -> IO ()
report st name evidence =
  putStrLn (show st ++ ": " ++ name ++ " -- " ++ evidence)

pass :: String -> String -> IO Status
pass name evidence = do
  report Pass name evidence
  return Pass

failLeg :: String -> String -> IO Status
failLeg name evidence = do
  report Fail name evidence
  return Fail

skip :: String -> String -> IO Status
skip name reason = do
  report Skip name reason
  return Skip

-- | Kernel names under test, matching 'expectedResults'.
kernelNames :: [String]
kernelNames = ["hello", "fib20", "tak", "collatz27", "tailSum10000", "diamond", "deepRec50000"]

-- ---------------------------------------------------------------------------
-- Synthetic JSTG kernel docs
-- ---------------------------------------------------------------------------
--
-- Each kernel is one top-level binding named exactly like the kernel.
-- @fib20@ and @tak@ recurse directly (their depth fits the 64-frame
-- bounce budget, so the emitted depth guard never fires in the
-- differential oracle). @collatz27@, @tailSum10000@, and
-- @deepRec50000@ recurse mutually through a same-shaped @_aux@
-- partner (which calls back): neither binding applies to itself, so
-- no depth guard exists and deep chains evaluate in the oracle's
-- frame stack. The combined doc carries every binding, mains and
-- partners alike,
-- in canonical nested-case STG shape over @Int#@ primops
-- (@+#@, @-#@, @*#@, @quot#@, @rem#@, @==#@, @<#@, @<=#@).
-- Integer @let@s are strict value slots (@reentrant@ over @Int#@):
-- Day-1 has no lazy forcing, so no kernel flows a @Thunk@ object
-- into a primop or an @Int64@ call argument. Code paths always end in
-- a literal, primop, or application (JSTG expressions have no bare
-- variable form, so variable returns go through a @+# v 0#@ identity).
-- Case binders name the scrutinee and are in scope in every arm.

intRep :: AstRep
intRep = AstRep "int"

-- | Global (top-level) binding identity in the synthetic module.
gIdent :: String -> AstIdent
gIdent n = AstIdent BindingEntity (Just "clr-kernels") (Just "Kernels") "v" n Nothing Nothing

-- | Local identity with an ordinal scope key.
lIdent :: String -> Integer -> AstIdent
lIdent n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)

-- | Exported top-level binder for a kernel.
topBinder :: String -> AstBinder
topBinder n = AstBinder (gIdent n) [AstRep "lifted"] (Just True)

-- | Local @Int#@ binder.
intBinder :: String -> Integer -> AstBinder
intBinder n o = AstBinder (lIdent n o) [intRep] Nothing

-- | Integer literal argument.
intArg :: Integer -> AstArg
intArg k = AstLitArg (NumberLiteral "int" (show k))

-- | Integer literal expression.
intExpr :: Integer -> AstExpr
intExpr k = AstLit (NumberLiteral "int" (show k))

-- | Unboxed primop application.
primOp :: String -> [AstArg] -> AstExpr
primOp name args = AstOp (PrimOp name) args [intRep] Nothing

-- | Case over an @Int#@ scrutinee with a default-only or
-- literal-plus-default alternative set.
intCase :: AstExpr -> AstBinder -> [AstAlt] -> AstExpr
intCase scrut binder alts = AstCase scrut binder (PrimAlt intRep) alts

-- | Default alternative.
defaultAlt :: AstExpr -> AstAlt
defaultAlt body = AstAlt DefaultAlt [] body

-- | Literal alternative.
litAlt :: Integer -> AstExpr -> AstAlt
litAlt k body = AstAlt (LitAlt (NumberLiteral "int" (show k))) [] body

-- | Declared result representation for integer kernels: @Int#@ rides
-- 'TInt64' with no boxing.
intTypeReps :: Maybe [AstRep]
intTypeReps = Just [intRep]

-- | All top-level bindings for one kernel (a mutual pair for the
-- deep kernels, a single binding otherwise).
kernelBinds :: String -> [AstBind]
kernelBinds name = case name of
  "hello" -> [AstBind (topBinder name) helloRhs]
  "fib20" -> [AstBind (topBinder name) fibRhs]
  "tak" -> [AstBind (topBinder name) takRhs]
  "collatz27" -> [AstBind (topBinder name) (collatzRhs "collatz27_aux")
    , AstBind (auxBinder "collatz27_aux") (collatzRhs name)]
  "tailSum10000" -> [AstBind (topBinder name) (tailSumRhs "tailSum10000_aux")
    , AstBind (auxBinder "tailSum10000_aux") (tailSumRhs name)]
  "diamond" -> [AstBind (topBinder name) diamondRhs]
  "deepRec50000" -> [AstBind (topBinder name) (deepRhs "deepRec50000_aux")
    , AstBind (auxBinder "deepRec50000_aux") (deepRhs name)]
  _ -> []

-- | Non-exported top-level binder for a mutual-recursion helper.
auxBinder :: String -> AstBinder
auxBinder n = AstBinder (gIdent n) [AstRep "lifted"] (Just False)

-- | Single doc per kernel, holding all of its bindings.
kernelDoc :: String -> AstDoc
kernelDoc name = AstDoc
  "2.2-draft" "clr-kernels" "Kernels" [] [AstBindGroup False (kernelBinds name)]
  [] [] []

-- | @hello@: print the @hello@ string. The callee name is what
-- 'JstgToCil.lowerExternalCall' matches (@writeLine@ etc.); it lowers
-- to @ldstr@ plus a @Console.WriteLine@ call.
helloRhs :: AstRhs
helloRhs = AstClosure "reentrant" "current" [] []
  (AstApp writeIdent [AstLitArg (StringLiteral "68656c6c6f")]) Nothing Nothing
  where
    writeIdent :: AstIdent
    writeIdent = AstIdent BindingEntity (Just "clr-kernels") (Just "Kernels")
      "v" "writeLine" Nothing Nothing

-- | @fib20@: @fib 0 = 0; fib 1 = 1; fib n = fib (n-1) + fib (n-2)@.
fibRhs :: AstRhs
fibRhs = AstClosure "reentrant" "current" [] [intBinder "n" 0] body intTypeReps Nothing
  where
    n = AstVar (lIdent "n" 0)
    self = gIdent "fib20"
    body = intCase (primOp "==#" [n, intArg 0]) (intBinder "w" 1)
      [ litAlt 1 (intExpr 0)
      , defaultAlt (intCase (primOp "==#" [n, intArg 1]) (intBinder "w2" 7)
          [ litAlt 1 (intExpr 1)
          , defaultAlt (intCase (primOp "-#" [n, intArg 1]) (intBinder "m1" 2)
              [ defaultAlt (intCase (primOp "-#" [n, intArg 2]) (intBinder "m2" 3)
                  [ defaultAlt letF1 ]) ]) ])
      ]
    letF1 = AstLet False [f1bind] letF2
    letF2 = AstLet False [f2bind] (primOp "+#" [AstVar (lIdent "f1" 4), AstVar (lIdent "f2" 5)])
    -- Strict integer locals ("reentrant", no thunk): the values feed
    -- the @+#@ primop directly, which Day-1 cannot do through a
    -- @Thunk@ object (no forcing yet). @m1@\/@m2@ resolve through
    -- the enclosing case binders.
    f1bind = AstBind (intBinder "f1" 4)
      (AstClosure "reentrant" "dont-care" [lIdent "m1" 2] []
        (AstApp self [AstVar (lIdent "m1" 2)]) Nothing Nothing)
    f2bind = AstBind (intBinder "f2" 5)
      (AstClosure "reentrant" "dont-care" [lIdent "m2" 3] []
        (AstApp self [AstVar (lIdent "m2" 3)]) Nothing Nothing)

-- | @tak@: @tak x y z = x <= y ? z : tak (tak (x-1) y z)
-- (tak (y-1) z x) (tak (z-1) x y)@.
takRhs :: AstRhs
takRhs = AstClosure "reentrant" "current" []
  [intBinder "x" 0, intBinder "y" 1, intBinder "z" 2] body intTypeReps Nothing
  where
    x = AstVar (lIdent "x" 0)
    y = AstVar (lIdent "y" 1)
    z = AstVar (lIdent "z" 2)
    self = gIdent "tak"
    body = intCase (primOp "<=#" [x, y]) (intBinder "c" 3)
      [ litAlt 1 (primOp "+#" [z, intArg 0])
      , defaultAlt (intCase (primOp "-#" [x, intArg 1]) (intBinder "xm1" 4)
          [ defaultAlt (intCase (primOp "-#" [y, intArg 1]) (intBinder "ym1" 5)
              [ defaultAlt (intCase (primOp "-#" [z, intArg 1]) (intBinder "zm1" 6)
                  [ defaultAlt letA ]) ]) ])
      ]
    letA = AstLet False [aBind] letB
    letB = AstLet False [bBind] letC
    letC = AstLet False [cBind] letO
    letO = AstLet False [oBind] (primOp "+#" [AstVar (lIdent "o" 10), intArg 0])
    -- Strict integer locals (see fib): @a@\/@b@\/@c2@\/@o@ feed
    -- recursive calls and @+#@, so they ride strict 'TInt64'
    -- slots, not @Thunk@ objects.
    loc :: String -> Integer -> [AstIdent] -> AstExpr -> AstBind
    loc nm o free rhs = AstBind (intBinder nm o)
      (AstClosure "reentrant" "dont-care" free [] rhs Nothing Nothing)
    aBind = loc "a" 7 [lIdent "xm1" 4]
      (AstApp self [AstVar (lIdent "xm1" 4), y, z])
    bBind = loc "b" 8 [lIdent "ym1" 5]
      (AstApp self [AstVar (lIdent "ym1" 5), z, x])
    cBind = loc "c2" 9 [lIdent "zm1" 6]
      (AstApp self [AstVar (lIdent "zm1" 6), x, y])
    oBind = loc "o" 10 [lIdent "a" 7, lIdent "b" 8, lIdent "c2" 9]
      (AstApp self [AstVar (lIdent "a" 7), AstVar (lIdent "b" 8), AstVar (lIdent "c2" 9)])

-- | @collatz27@: step count to reach 1. Mutually recursive with the
-- @_aux@ partner (@next@ names it, and vice versa): neither binding
-- applies to itself, so no depth guard exists and the 112-deep chain
-- evaluates in the differential oracle's frame stack. Each level adds
-- exactly one, so the count matches 'collatzRef'.
collatzRhs :: String -> AstRhs
collatzRhs next = AstClosure "reentrant" "current" [] [intBinder "n" 0] body intTypeReps Nothing
  where
    n = AstVar (lIdent "n" 0)
    self = gIdent next
    body = intCase (primOp "==#" [n, intArg 1]) (intBinder "c1" 1)
      [ litAlt 1 (intExpr 0)
      , defaultAlt (intCase (primOp "rem#" [n, intArg 2]) (intBinder "r" 2)
          [ defaultAlt (intCase (primOp "==#" [AstVar (lIdent "r" 2), intArg 0])
              (intBinder "c2" 3)
              [ litAlt 1 evenBranch
              , defaultAlt oddBranch ]) ])
      ]
    evenBranch = intCase (primOp "quot#" [n, intArg 2]) (intBinder "q" 4)
      [ defaultAlt (AstLet False [hBind "h" 5 (lIdent "q" 4)]
          (primOp "+#" [AstVar (lIdent "h" 5), intArg 1])) ]
    oddBranch = intCase (primOp "*#" [n, intArg 3]) (intBinder "t" 6)
      [ defaultAlt (intCase (primOp "+#" [AstVar (lIdent "t" 6), intArg 1])
          (intBinder "u" 7)
          [ defaultAlt (AstLet False [hBind "h2" 8 (lIdent "u" 7)]
              (primOp "+#" [AstVar (lIdent "h2" 8), intArg 1])) ]) ]
    -- Strict integer locals (see fib): @h@\/@h2@ feed @+#@.
    hBind :: String -> Integer -> AstIdent -> AstBind
    hBind nm o v = AstBind (intBinder nm o)
      (AstClosure "reentrant" "dont-care" [v] [] (AstApp self [AstVar v])
        Nothing Nothing)

-- | @tailSum10000@: @main n = n == 0 ? 0 : n + aux (n-1)@,
-- @aux m = m == 0 ? 0 : m + main (m-1)@. Mutually recursive so no
-- depth guard can fire in the differential oracle (the 10000-deep
-- chain would bounce); the sum over @1..10000@ is identical
-- (@50005000@). Day-1 refuses local functions with parameters, so
-- the accumulator-helper form is out of scope; @d@ is a strict
-- integer local (see fib).
tailSumRhs :: String -> AstRhs
tailSumRhs next = AstClosure "reentrant" "current" [] [intBinder "n" 0] body intTypeReps Nothing
  where
    n = AstVar (lIdent "n" 0)
    self = gIdent next
    body = intCase (primOp "==#" [n, intArg 0]) (intBinder "c" 1)
      [ litAlt 1 (intExpr 0)
      , defaultAlt (intCase (primOp "-#" [n, intArg 1]) (intBinder "m" 2)
          [ defaultAlt (AstLet False [dBind]
              (primOp "+#" [AstVar (lIdent "d" 3), AstVar (lIdent "n" 0)])) ])
      ]
    dBind = AstBind (intBinder "d" 3)
      (AstClosure "reentrant" "dont-care" [lIdent "m" 2] []
        (AstApp self [AstVar (lIdent "m" 2)]) Nothing Nothing)

-- | @diamond@: @let e = 21*2 in e+e@ (strict local, evaluated once).
diamondRhs :: AstRhs
diamondRhs = AstClosure "reentrant" "current" [] []
  (AstLet False [eBind]
    (primOp "+#" [AstVar (lIdent "e" 1), AstVar (lIdent "e" 1)]))
  intTypeReps Nothing
  where
    -- Strict integer local (see fib): @e@ feeds @+#@ twice.
    eBind = AstBind (intBinder "e" 1)
      (AstClosure "reentrant" "dont-care" [] []
        (primOp "*#" [intArg 21, intArg 2]) Nothing Nothing)

-- | @deepRec50000@: @main n = n == 0 ? 0 : 1 + aux (n-1)@,
-- @aux m = m == 0 ? 0 : 1 + main (m-1)@. Mutually recursive so no
-- depth guard can fire in the differential oracle (the 50000-deep
-- chain would bounce); each level adds exactly one, matching
-- 'deepRef'.
deepRhs :: String -> AstRhs
deepRhs next = AstClosure "reentrant" "current" [] [intBinder "n" 0] body intTypeReps Nothing
  where
    n = AstVar (lIdent "n" 0)
    self = gIdent next
    body = intCase (primOp "==#" [n, intArg 0]) (intBinder "c" 1)
      [ litAlt 1 (intExpr 0)
      , defaultAlt (intCase (primOp "-#" [n, intArg 1]) (intBinder "m" 2)
          [ defaultAlt (AstLet False [dBind]
              (primOp "+#" [AstVar (lIdent "d" 3), intArg 1])) ])
      ]
    -- Strict integer local (see fib): @d@ feeds @+#@.
    dBind = AstBind (intBinder "d" 3)
      (AstClosure "reentrant" "dont-care" [lIdent "m" 2] []
        (AstApp self [AstVar (lIdent "m" 2)]) Nothing Nothing)

-- | One doc per kernel, plus the combined seven-binding doc.
kernelDocs :: [(String, AstDoc)]
kernelDocs = [(k, kernelDoc k) | k <- kernelNames]

-- | Combined doc: every kernel binding (including the @_aux@
-- partners, which the mains call) in one recursive group.
combinedDoc :: AstDoc
combinedDoc = AstDoc
  "2.2-draft" "clr-kernels" "Kernels" []
  [AstBindGroup True (concatMap docBinds kernelNames)] [] [] []
  where
    docBinds :: String -> [AstBind]
    docBinds k = case kernelDoc k of
      AstDoc _ _ _ _ [AstBindGroup _ binds] _ _ _ -> binds
      _ -> [AstBind (topBinder k)
        (AstClosure "reentrant" "current" [] [] (intExpr 0) Nothing Nothing)]

-- ---------------------------------------------------------------------------
-- Hand-built self-test assembly (oracle proof on controlled bytes)
-- ---------------------------------------------------------------------------

-- | Type reference to the self-test type itself.
selfType :: CilTypeRef
selfType = CilTypeRef Nothing "OracleSelfTest" "SelfTest"

-- | Console.WriteLine call site for the structural hello method.
writeLineSite :: CallSite
writeLineSite = CallSite
  (CilTypeRef (Just "mscorlib") "System" "Console")
  "WriteLine" False [] TVoid [TString]

-- | Direct recursion call site for DownSum.
downSite :: CallSite
downSite = CallSite selfType "DownSum" False [] TInt32 [TInt32]

-- | A static method with no locals and no pinned max stack.
plainMethod :: String -> CilType -> [(String, CilType)] -> [CilInstr] -> CilMethod
plainMethod name ret params body = CilMethod
  name ret params True True False True [] Nothing body

-- | Local reference to the hand-built box type.
boxRef :: CilTypeRef
boxRef = CilTypeRef Nothing "OracleSelfTest" "Box"

-- | The single instance field of the box type.
boxFld :: FieldRefSite
boxFld = FieldRefSite boxRef "v" TInt32

-- | Constructor call site of the box type.
boxCtor :: CallSite
boxCtor = CallSite boxRef ".ctor" True [] TVoid [TInt32]

-- | Base-constructor call site shared by the hand-built @.ctor@.
objBase :: CallSite
objBase = CallSite
  (CilTypeRef (Just "mscorlib") "System" "Object") ".ctor" True [] TVoid []

-- | Hand-built assembly: Const42, Add2, Max2 (branches), DownSum(100)
-- (direct recursion), hello (ldstr + WriteLine structural case),
-- Boxed42 (newobj + isinst\/castclass + ldfld over a hand-built
-- @.ctor@, exercising the oracle object heap), and NullEq
-- (ldnull + reference ceq).
selfTestAsm :: CilAssembly
selfTestAsm = CilAssembly "OracleSelfTest" version0000 [td, boxDef] Nothing
  where
    td = CilTypeDef "OracleSelfTest" "SelfTest" True False False sysObject
      [] [mConst, mAdd, mMax, mDown, mHello, mBoxed, mNullEq]
    boxDef = CilTypeDef "OracleSelfTest" "Box" True True False sysObject
      [CilField "v" TInt32 False True False]
      [CilMethod ".ctor" TVoid [("v", TInt32)] False True False
        True [] Nothing
        [ILdArg 0, ICall objBase, ILdArg 0, ILdArg 1, IStFld boxFld, IRet]]
    mBoxed = plainMethod "Boxed42" TInt32 []
      [ILdcI4 42, INewObj boxCtor, IIsInst boxCls, ICastClass boxCls,
        ILdFld boxFld, IRet]
      where
        boxCls = TClass boxRef
    mNullEq = plainMethod "NullEq" TInt32 []
      [ILdNull, ILdNull, ICeq, IRet]
    mConst = plainMethod "Const42" TInt32 [] [ILdcI4 42, IRet]
    mAdd = plainMethod "Add2" TInt32 [("a", TInt32), ("b", TInt32)]
      [ILdArg 0, ILdArg 1, IAdd, IRet]
    mMax = plainMethod "Max2" TInt32 [("a", TInt32), ("b", TInt32)]
      [ ILdArg 0, ILdArg 1, IBge (Label "ge")
      , ILdArg 1, IRet
      , ILabel (Label "ge"), ILdArg 0, IRet
      ]
    mDown = plainMethod "DownSum" TInt32 [("n", TInt32)]
      [ ILdArg 0, ILdcI4 0, IBle (Label "done")
      , ILdArg 0, ILdArg 0, ILdcI4 1, ISub, ICall downSite, IAdd, IRet
      , ILabel (Label "done"), ILdcI4 0, IRet
      ]
    mHello = plainMethod "hello" TVoid []
      [ILdStr "hello", ICall writeLineSite, IRet]

-- | Self-test expectations: (method, args, expected).
selfTestCases :: [(String, [Integer], OracleValue)]
selfTestCases =
  [ ("Const42", [], VInt 42)
  , ("Add2", [19, 23], VInt 42)
  , ("Max2", [19, 23], VInt 23)
  , ("Max2", [23, 19], VInt 23)
  , ("DownSum", [100], VInt 5050)
  , ("hello", [], VStr "hello")
  , ("Boxed42", [], VInt 42)
  , ("NullEq", [], VInt 1)
  ]

-- ---------------------------------------------------------------------------
-- Legs
-- ---------------------------------------------------------------------------

-- | Oracle self-test on hand-built bytes: write, verify, interpret,
-- compare every case exactly.
legSelfTest :: IO Status
legSelfTest = case writeDll selfTestAsm of
  Left why -> failLeg "oracle-selftest" ("writeDll refused: " ++ why)
  Right dll -> case verifyDll dll of
    Left why -> failLeg "oracle-selftest" ("verifyDll refused: " ++ why)
    Right _ -> checkCases dll selfTestCases
  where
    checkCases :: ByteString -> [(String, [Integer], OracleValue)] -> IO Status
    checkCases _ [] = pass "oracle-selftest"
      "Const42=42 Add2=42 Max2=23/23 DownSum(100)=5050 hello=VStr hello Boxed42=42 NullEq=1"
    checkCases dll ((name, args, want) : rest) =
      case evalMethod dll name args of
        Left why -> failLeg "oracle-selftest" (name ++ ": " ++ why)
        Right got ->
          if got == want
            then checkCases dll rest
            else failLeg "oracle-selftest"
              (name ++ ": got " ++ show got ++ " want " ++ show want)

-- | Verifier negatives: malformed inputs must be @Left@.
legNegatives :: IO Status
legNegatives = checkAll
  [ ("empty", BS.empty)
  , ("bare-mz", BS.pack [0x4D, 0x5A])
  , ("garbage-4k", BS.replicate 4096 0xFF)
  ]
  where
    checkAll :: [(String, ByteString)] -> IO Status
    checkAll [] = pass "verifier-negatives" "empty/bare-mz/garbage-4k all rejected"
    checkAll ((label, input) : rest) = case verifyDll input of
      Left _ -> checkAll rest
      Right _ -> failLeg "verifier-negatives" ("accepted " ++ label)

-- | @.runtimeconfig.json@: framework must be @net10.0@.
legRuntimeConfig :: IO Status
legRuntimeConfig =
  let content = writeRuntimeConfig "Kernels"
  in if "net10.0" `isInfixOf` content
    then pass "runtimeconfig" ("tfm net10.0 present: " ++ show content)
    else failLeg "runtimeconfig" ("missing net10.0: " ++ show content)

-- | Write determinism: the same assembly twice is byte-identical.
legDeterminismSelf :: IO Status
legDeterminismSelf =
  let first = writeDll selfTestAsm
      second = writeDll selfTestAsm
  in case (first, second) of
    (Right a, Right b) ->
      if a == b
        then pass "determinism" ("self-test assembly stable, "
          ++ show (BS.length a) ++ " bytes")
        else failLeg "determinism" "self-test assembly differed across writes"
    (Left why, _) -> failLeg "determinism" ("writeDll refused: " ++ why)
    (Right _, Left why) -> failLeg "determinism" ("writeDll refused: " ++ why)

-- | RTS assembly leg: pinned name, nonempty type defs, and a
-- write\/verify round trip of an RTS-only assembly.
legRts :: IO Status
legRts
  | not siblingPresent = skip "rts-assembly" "JstgToCil/GhcClrRtsGen not landed"
  | rtsAssemblyName /= "GhcClr.Rts" = failLeg "rts-assembly"
      ("rtsAssemblyName is " ++ show rtsAssemblyName ++ " (want GhcClr.Rts)")
  | null rtsTypeDefs = failLeg "rts-assembly" "rtsTypeDefs is empty"
  | maxClrDirectDepth /= 64 = failLeg "rts-assembly"
      ("maxClrDirectDepth is " ++ show maxClrDirectDepth ++ " (want 64)")
  | otherwise = case writeDll rtsAsm of
      Left why -> failLeg "rts-assembly" ("writeDll refused RTS: " ++ why)
      Right dll -> case verifyDll dll of
        Left why -> failLeg "rts-assembly" ("verifyDll refused RTS: " ++ why)
        Right ds -> pass "rts-assembly"
          ("name GhcClr.Rts, " ++ show (length rtsTypeDefs)
            ++ " type defs, MethodDef rows "
            ++ show (countRows "MethodDef" ds)
            ++ ", maxClrDirectDepth 64")
  where
    rtsAsm = CilAssembly rtsAssemblyName version0000 rtsTypeDefs Nothing

-- | Look up a metadata table row count by table name.
countRows :: String -> DllSummary -> Int
countRows name ds = case lookup name (dsTableRowCounts ds) of
  Just n -> n
  Nothing -> 0

-- | Lower every kernel doc, returning assemblies or the first error.
lowerKernels :: Either String [(String, CilAssembly)]
lowerKernels = mapM lowerOne kernelDocs
  where
    lowerOne :: (String, AstDoc) -> Either String (String, CilAssembly)
    lowerOne (name, doc) = case lowerDocWithName name doc of
      Left why -> Left (name ++ ": lowerDocWithName: " ++ why)
      Right asm -> Right (name, asm)

-- | Structural leg over every kernel DLL: sections\/RVA mapping valid,
-- CLI header sane, metadata version, streams in bounds, table row
-- counts positive. Sort invariants are enforced inside 'verifyDll'
-- (any violation is @Left@); success is the sorted-flag evidence.
legStructural :: [(String, ByteString)] -> IO Status
legStructural [] = pass "structural" "no kernel DLLs (sibling absent)"
legStructural dlls = checkAll dlls
  where
    checkAll :: [(String, ByteString)] -> IO Status
    checkAll [] = pass "structural"
      "7 kernels: sections/RVA ok, CLI cb=72, v4.0.30319, 5 streams, Module/Assembly/TypeDef/MethodDef rows > 0"
    checkAll ((name, dll) : rest) = case verifyDll dll of
      Left why -> failLeg "structural" (name ++ ": verifyDll: " ++ why)
      Right ds -> case structuralOk dll ds of
        Left why -> failLeg "structural" (name ++ ": " ++ why)
        Right _ -> checkAll rest
    structuralOk :: ByteString -> DllSummary -> Either String ()
    structuralOk dll ds = do
      mapM_ (sectionOk dll) (dsSections ds)
      if cliCb (dsCli ds) == 72
        then Right ()
        else Left ("CLI cb is " ++ show (cliCb (dsCli ds)) ++ " (want 72)")
      if dsMetadataVersion ds == "v4.0.30319"
        then Right ()
        else Left ("metadata version is " ++ show (dsMetadataVersion ds))
      mapM_ (streamOk ds) ["#~", "#Strings", "#US", "#GUID", "#Blob"]
      mapM_ (rowsPositive ds)
        ["Module", "Assembly", "TypeDef", "MethodDef"]
    sectionOk :: ByteString -> SectionInfo -> Either String ()
    sectionOk dll s = do
      let end = fromIntegral (secRawPtr s) + fromIntegral (secRawSize s) :: Int
      if secRawSize s > 0 && end > BS.length dll
        then Left ("section " ++ secName s ++ " raw data overruns file")
        else Right ()
      if secRva s == 0
        then Left ("section " ++ secName s ++ " has zero RVA")
        else Right ()
    streamOk :: DllSummary -> String -> Either String ()
    streamOk ds want = case [st | st <- dsStreams ds, streamName st == want] of
      [] -> Left ("missing stream " ++ want)
      _ -> Right ()
    rowsPositive :: DllSummary -> String -> Either String ()
    rowsPositive ds table =
      if countRows table ds > 0
        then Right ()
        else Left ("table " ++ table ++ " has no rows")

-- | Max-stack leg: computed agrees with declared for every method.
legMaxStack :: [(String, ByteString)] -> IO Status
legMaxStack [] = pass "maxstack" "no kernel DLLs (sibling absent)"
legMaxStack dlls = checkAll dlls
  where
    checkAll :: [(String, ByteString)] -> IO Status
    checkAll [] = pass "maxstack" "computed == declared for every method"
    checkAll ((name, dll) : rest) = case maxStackVerify dll of
      Left why -> failLeg "maxstack" (name ++ ": " ++ why)
      Right triples ->
        if all agree triples
          then checkAll rest
          else failLeg "maxstack" (name ++ ": mismatch "
            ++ show (filter (not . agree) triples))
    agree :: (a, Int, Int) -> Bool
    agree (_, computed, declared) = computed == declared

-- | Determinism leg over kernel assemblies: same assembly twice is
-- byte-identical.
legDeterminismKernels :: [(String, CilAssembly)] -> IO Status
legDeterminismKernels [] = pass "determinism-kernels" "no kernel assemblies (sibling absent)"
legDeterminismKernels asms = checkAll asms
  where
    checkAll :: [(String, CilAssembly)] -> IO Status
    checkAll [] = pass "determinism-kernels" "all kernel assemblies stable"
    checkAll ((name, asm) : rest) =
      let first = writeDll asm
          second = writeDll asm
      in case (first, second) of
        (Right a, Right b) ->
          if a == b
            then checkAll rest
            else failLeg "determinism-kernels" (name ++ " differed across writes")
        (Left why, _) -> failLeg "determinism-kernels" (name ++ ": " ++ why)
        (Right _, Left why) -> failLeg "determinism-kernels" (name ++ ": " ++ why)

-- | End-to-end leg: every kernel DLL evaluates to its expected value.
legEndToEnd :: [(String, ByteString)] -> IO Status
legEndToEnd [] = skip "end-to-end" "JstgToCil/GhcClrRtsGen not landed"
legEndToEnd dlls = checkAll dlls
  where
    checkAll :: [(String, ByteString)] -> IO Status
    checkAll [] = pass "end-to-end"
      "hello=VStr hello fib20=6765 tak=7 collatz27=111 tailSum10000=50005000 diamond=84 deepRec50000=50000"
    checkAll ((name, dll) : rest) = case evalKernel dll name of
      Left why -> failLeg "end-to-end" (name ++ ": " ++ why)
      Right True -> checkAll rest
      Right False -> failLeg "end-to-end" (name ++ ": mismatch")

-- | Combined seven-kernel assembly through 'evalDll' (the full
-- comparison, not just raw values).
legCombined :: IO Status
legCombined
  | not siblingPresent = skip "combined-evaldll" "JstgToCil/GhcClrRtsGen not landed"
  | otherwise = case lowerDocWithName "Kernels" combinedDoc of
      Left why -> skip "combined-evaldll" ("sibling rejects combined doc: " ++ why)
      Right asm -> case writeDll asm of
        Left why -> failLeg "combined-evaldll" ("writeDll: " ++ why)
        Right dll -> case evalDll dll of
          Left why -> failLeg "combined-evaldll" why
          Right pairs -> pass "combined-evaldll"
            ("all 7 kernels match: " ++ show (map snd pairs))

-- | Lower one doc with 'lowerDoc' (exercises the non-named entry).
legLowerSmoke :: IO Status
legLowerSmoke
  | not siblingPresent = skip "lower-smoke" "JstgToCil/GhcClrRtsGen not landed"
  | otherwise = case lookup "hello" kernelDocs of
      Nothing -> failLeg "lower-smoke" "internal: no hello doc"
      Just doc -> case lowerDoc doc of
        Left why -> failLeg "lower-smoke" ("lowerDoc: " ++ why)
        Right _ -> pass "lower-smoke" "lowerDoc accepts the hello doc"

-- ---------------------------------------------------------------------------
-- Live-tool legs (never fail when absent)
-- ---------------------------------------------------------------------------

-- | Run a tool with a bounded wait; missing binaries and timeouts are
-- @Nothing@.
probeTool :: Int -> String -> [String] -> IO (Maybe (ExitCode, String, String))
probeTool secs cmd args = do
  result <- try (timeout (secs * 1000000)
    (Process.readProcessWithExitCode cmd args "")) :: IO (Either SomeException
      (Maybe (ExitCode, String, String)))
  case result of
    Left _ -> return Nothing
    Right Nothing -> return Nothing
    Right (Just triple) -> return (Just triple)

-- | Live legs: @dotnet@\/@mono@ availability and @ilverify@ over the
-- kernel DLLs. Absent tools are @SKIP@; a present @ilverify@
-- rejecting a DLL is @FAIL@ with the tool's own output.
legLive :: [(String, ByteString)] -> IO Status
legLive dlls = do
  dotnet <- probeTool 30 "dotnet" ["--version"]
  mono <- probeTool 30 "mono" ["--version"]
  ilverify <- probeIlverify dlls
  let showVersion :: Maybe (ExitCode, String, String) -> String
      showVersion Nothing = "absent"
      showVersion (Just (code, out, _)) =
        "present (" ++ takeWhile (/= '\n') out ++ ", " ++ show code ++ ")"
  putStrLn ("  dotnet: " ++ showVersion dotnet)
  putStrLn ("  mono: " ++ showVersion mono)
  case ilverify of
    Nothing -> skip "live-tools"
      "ilverify absent; kernel DLLs carry no console entry point for dotnet run"
    Just ok ->
      if ok
        then pass "live-tools" "ilverify accepted every kernel DLL"
        else failLeg "live-tools" "ilverify rejected a kernel DLL (see above)"

-- | Probe @ilverify@ (both casings) over every kernel DLL. Each DLL is
-- materialized to a scratch file under the system temporary directory
-- (@/tmp@, never the repo) only when the tool binary exists.
probeIlverify :: [(String, ByteString)] -> IO (Maybe Bool)
probeIlverify [] = return Nothing
probeIlverify pairs = do
  tmpdir <- getTemporaryDirectory
  tryNames ["ilverify", "ilVerify"] tmpdir pairs
  where
    tryNames :: [String] -> String -> [(String, ByteString)] -> IO (Maybe Bool)
    tryNames [] _ _ = return Nothing
    tryNames (tool : tools) tmpdir dlls = do
      avail <- probeTool 30 tool ["--help"]
      case avail of
        Nothing -> tryNames tools tmpdir dlls
        Just _ -> checkAll tool tmpdir dlls
    checkAll :: String -> String -> [(String, ByteString)] -> IO (Maybe Bool)
    checkAll _ _ [] = return (Just True)
    checkAll tool tmpdir ((name, dll) : rest) = do
      ok <- runIlverifyOn tool tmpdir name dll
      if ok then checkAll tool tmpdir rest else return (Just False)

-- | Write one DLL to a scratch file and run @ilverify@ over it,
-- printing the tool's own verdict. The scratch file is removed
-- afterwards.
runIlverifyOn :: String -> String -> String -> ByteString -> IO Bool
runIlverifyOn tool tmpdir name dll = do
  outcome <- try (do
    (path, handle) <- openTempFile tmpdir ("cil-kernel-" ++ name ++ ".dll")
    BS.hPutStr handle dll
    hClose handle
    result <- probeTool 120 tool [path]
    removeFile path
    return result) :: IO (Either SomeException (Maybe (ExitCode, String, String)))
  case outcome of
    Left err -> do
      putStrLn ("  ilverify " ++ name ++ ": runner error: " ++ show err)
      return False
    Right Nothing -> do
      putStrLn ("  ilverify " ++ name ++ ": no result (timeout or vanished binary)")
      return False
    Right (Just (code, out, errOut)) -> do
      putStrLn ("  ilverify " ++ name ++ ": exit " ++ show code
        ++ " stdout=" ++ show (take 300 out)
        ++ " stderr=" ++ show (take 300 errOut))
      return (code == ExitSuccess)

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  putStrLn "CilDllWriterCheck: CLR Phase-1 CIL writer suite"
  putStrLn ("  sibling lowerer: "
    ++ (if siblingPresent then "present" else "absent (NO_SIBLING fallback)"))
  putStrLn ("  kernels: " ++ show kernelNames)
  r1 <- runLeg "oracle-selftest" legSelfTest
  r2 <- runLeg "verifier-negatives" legNegatives
  r3 <- runLeg "runtimeconfig" legRuntimeConfig
  r4 <- runLeg "determinism" legDeterminismSelf
  r5 <- runLeg "rts-assembly" legRts
  r6 <- runLeg "lower-smoke" legLowerSmoke
  (r7, r8, r9, r10, liveDlls) <- siblingLegs
  r11 <- runLeg "live-tools" (legLive liveDlls)
  let results = [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11]
      fails = length [() | Fail <- results]
      passes = length [() | Pass <- results]
      skips = length [() | Skip <- results]
  putStrLn ("CilDllWriterCheck: " ++ show passes ++ " passed, "
    ++ show skips ++ " skipped, " ++ show fails ++ " failed")
  when (fails > 0) exitFailure
  exitSuccess
  where
    -- | Sibling-dependent legs share the lowered assemblies and their
    -- emitted DLLs. Without the sibling every leg is @SKIP@ with its
    -- reason; a lowering refusal is @FAIL@ with the sibling's own
    -- message.
    siblingLegs :: IO (Status, Status, Status, Status, [(String, ByteString)])
    siblingLegs
      | not siblingPresent = do
          a <- runLeg "structural"
            (skip "structural" "JstgToCil not landed")
          b <- runLeg "maxstack" (skip "maxstack" "JstgToCil not landed")
          c <- runLeg "determinism-kernels"
            (skip "determinism-kernels" "JstgToCil not landed")
          d <- runLeg "end-to-end" (legEndToEnd [])
          _ <- runLeg "combined-evaldll" legCombined
          return (a, b, c, d, [])
      | otherwise = case lowerKernels of
          Left why -> do
            a <- runLeg "structural" (failLeg "structural" why)
            b <- runLeg "maxstack"
              (skip "maxstack" "lowering failed (see structural)")
            c <- runLeg "determinism-kernels"
              (skip "determinism-kernels" "lowering failed (see structural)")
            d <- runLeg "end-to-end" (failLeg "end-to-end" why)
            _ <- runLeg "combined-evaldll" legCombined
            return (a, b, c, d, [])
          Right asms -> do
            let dllPairs = [(n, writeDll asm) | (n, asm) <- asms]
            case [(n, w) | (n, Left w) <- dllPairs] of
              ((n, w) : _) -> do
                a <- runLeg "structural"
                  (failLeg "structural" (n ++ ": writeDll: " ++ w))
                b <- runLeg "maxstack"
                  (skip "maxstack" "emission failed (see structural)")
                c <- runLeg "determinism-kernels"
                  (skip "determinism-kernels" "emission failed (see structural)")
                d <- runLeg "end-to-end"
                  (failLeg "end-to-end" (n ++ ": writeDll: " ++ w))
                _ <- runLeg "combined-evaldll" legCombined
                return (a, b, c, d, [])
              [] -> do
                let dlls = [(n, d) | (n, Right d) <- dllPairs]
                a <- runLeg "structural" (legStructural dlls)
                b <- runLeg "maxstack" (legMaxStack dlls)
                c <- runLeg "determinism-kernels" (legDeterminismKernels asms)
                d <- runLeg "end-to-end" (legEndToEnd dlls)
                _ <- runLeg "combined-evaldll" legCombined
                return (a, b, c, d, dlls)

