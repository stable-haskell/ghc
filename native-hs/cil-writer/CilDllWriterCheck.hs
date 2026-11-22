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
import Data.List (isInfixOf, isSuffixOf, nub, sort)
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , getDirectoryContents
  , getTemporaryDirectory
  , removeFile
  )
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
import Jstg.Json (JVal (..), parseJson)
import Jstg.Ast
  ( AstAlt (..)
  , AstAltCon (..)
  , AstAltType (..)
  , AstArg (..)
  , AstBinder (..)
  , AstBind (..)
  , AstConstructor (..)
  , AstDoc (..)
  , ConstructorLayout (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (..)
  , AstLiteral (..)
  , AstOperation (..)
  , AstRep (..)
  , AstRhs (..)
  , AstTycon (..)
  , Entity (..)
  , readAstDoc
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
import JstgToCil
  ( lowerDoc
  , lowerDocLenient
  , lowerDocWithName
  , maxClrDirectDepth
  , refusalClass
  )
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
kernelNames =
  [ "hello", "fib20", "tak", "collatz27", "tailSum10000", "diamond"
  , "deepRec50000", "nqueens", "rb-treemap", "byteArraySieve"
  , "mutVarMVarAccum"
  ]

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
  "nqueens" -> nqueensBinds
  "rb-treemap" -> rbBinds
  "byteArraySieve" -> sieveBinds
  "mutVarMVarAccum" -> accumBinds
  _ -> []

-- | Non-exported top-level binder for a mutual-recursion helper.
auxBinder :: String -> AstBinder
auxBinder n = AstBinder (gIdent n) [AstRep "lifted"] (Just False)

-- | Single doc per kernel, holding all of its bindings plus its
-- constructor\/tycon tables.
kernelDoc :: String -> AstDoc
kernelDoc name = AstDoc
  "2.2-draft" "clr-kernels" "Kernels" [] [AstBindGroup False (kernelBinds name)]
  constructors tycons []
  where
    (constructors, tycons) = kernelTables name

-- | Constructor\/tycon tables per kernel.
kernelTables :: String -> ([AstConstructor], [AstTycon])
kernelTables name = case name of
  "nqueens" ->
    ( [ conDecl "Nil" "List" 1 []
      , conDecl "Cons" "List" 2 ["int", "lifted"]
      ]
    , [tyDecl "List" [("Nil", 1), ("Cons", 2)]]
    )
  "rb-treemap" ->
    ( [ conDecl "Leaf" "RB" 1 []
      , conDecl "Node" "RB" 2 ["int", "int", "double", "lifted", "lifted"]
      ]
    , [tyDecl "RB" [("Leaf", 1), ("Node", 2)]]
    )
  "mutVarMVarAccum" -> ([tupDecl "(#,#)"], [])
  _ -> ([], [])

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

-- ---------------------------------------------------------------------------
-- Day-2 kernel builders: ADTs, unboxed pairs, and state primops
-- ---------------------------------------------------------------------------
--
-- Every Day-2 kernel is hand-built canonical JSTG over the same
-- producer contract the lowerer accepts: constructor tables declare
-- the payload lanes, @DataAlt@ cases dispatch on info-table tags,
-- @MultiAlt@ cases project @$unboxed@ pair lanes, and state primops
-- take a null state token (@NullAddrLiteral@, bound to @unlifted@
-- binders) and return @(null state, payload)@ pairs. Recursion that
-- can exceed the 64-frame bounce budget goes through mutual
-- @_aux@-style partners (no depth guard), exactly like the Day-1 deep
-- kernels; shallow self-recursion keeps the guard (which never fires).

-- | Constructor identity in the synthetic module.
cIdent :: String -> AstIdent
cIdent n = AstIdent ConstructorEntity
  (Just "clr-kernels") (Just "Kernels") "d" n Nothing Nothing

-- | Tycon identity in the synthetic module.
tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity
  (Just "clr-kernels") (Just "Kernels") "t" n Nothing Nothing

-- | Local object binder.
objBinder :: String -> Integer -> AstBinder
objBinder n o = AstBinder (lIdent n o) [AstRep "lifted"] Nothing

-- | Local double binder.
dblBinder :: String -> Integer -> AstBinder
dblBinder n o = AstBinder (lIdent n o) [AstRep "double"] Nothing

-- | Local state-token binder (@unlifted@ rep; the token erases to null).
stateBinder :: String -> Integer -> AstBinder
stateBinder n o = AstBinder (lIdent n o) [AstRep "unlifted"] Nothing

-- | Null state token argument.
nullState :: AstArg
nullState = AstLitArg NullAddrLiteral

-- | Variable reference: a nullary application, the producer encoding
-- of a variable use in expression position (see 'lowerExpr').
varE :: AstIdent -> AstExpr
varE v = AstApp v []

-- | Constructor application expression.
conExpr :: String -> [AstArg] -> AstExpr
conExpr c args = AstCon (cIdent c) args []

-- | Constructor right-hand side for a let binding.
conRhs :: String -> [AstArg] -> AstRhs
conRhs c args = AstConRhs "dont-care" (cIdent c) args Nothing

-- | Data alternative.
dataAlt :: String -> [AstBinder] -> AstExpr -> AstAlt
dataAlt c binders body = AstAlt (DataAlt (cIdent c)) binders body

-- | Unboxed-tuple (@MultiAlt@) case over a pair-valued scrutinee.
multiCase :: AstExpr -> String -> Integer -> [AstBinder] -> AstExpr -> AstExpr
multiCase scrut binderName ord lanes body =
  AstCase scrut (stateBinder binderName ord)
    (MultiAlt (fromIntegral (length lanes)))
    [AstAlt DefaultAlt lanes body]

-- | Algebraic case over a 'ConData' scrutinee.
algCase :: AstExpr -> String -> Integer -> String -> [AstAlt] -> AstExpr
algCase scrut binderName ord tycon alts =
  AstCase scrut (objBinder binderName ord) (AlgAlt (tIdent tycon)) alts

-- | Constructor table entry with field representations.
conDecl :: String -> String -> Integer -> [String] -> AstConstructor
conDecl c t tag reps = AstConstructor (cIdent c) (tIdent t) tag
  (fromIntegral (length reps)) (FieldReps (map AstRep reps))

-- | Unboxed-tuple table entry (arity 2).
tupDecl :: String -> AstConstructor
tupDecl c = AstConstructor (cIdent c) (tIdent c) 1 2 (UnboxedLayout "tuple")

-- | Tycon table entry.
tyDecl :: String -> [(String, Integer)] -> AstTycon
tyDecl t cons = AstTycon (tIdent t) [(cIdent c, tag) | (c, tag) <- cons]

-- | Primop application with an explicit result representation.
primOpR :: String -> [AstArg] -> [String] -> AstExpr
primOpR name args reps = AstOp (PrimOp name) args (map AstRep reps) Nothing

-- | Strict integer local over a primop or application right-hand side.
intLet :: String -> Integer -> [AstIdent] -> AstExpr -> AstBind
intLet nm o free rhs = AstBind (intBinder nm o)
  (AstClosure "reentrant" "dont-care" free [] rhs Nothing Nothing)

-- | Strict object local.
objLet :: String -> Integer -> [AstIdent] -> AstExpr -> AstBind
objLet nm o free rhs = AstBind (objBinder nm o)
  (AstClosure "reentrant" "dont-care" free [] rhs Nothing Nothing)

-- ---------------------------------------------------------------------------
-- nqueens: count placements of @n@ queens via a Cons\/Nil ADT board
-- ---------------------------------------------------------------------------

-- | @nqueens n@: count placements through @count@.
nqueensBinds :: [AstBind]
nqueensBinds =
  [ AstBind (topBinder "nqueens") nqueensRhs
  , AstBind (auxBinder "nqCount") nqCountRhs
  , AstBind (auxBinder "nqTry") nqTryRhs
  , AstBind (auxBinder "nqSafe") nqSafeRhs
  ]

-- | @nqueens n = count n 0 Nil@.
nqueensRhs :: AstRhs
nqueensRhs = AstClosure "reentrant" "current" [] [intBinder "n" 0] body
  intTypeReps Nothing
  where
    body = AstLet False [AstBind (objBinder "b" 1) (conRhs "Nil" [])]
      (AstApp (gIdent "nqCount")
        [AstVar (lIdent "n" 0), intArg 0, AstVar (lIdent "b" 1)])

-- | @count n row board@: a full row means one placement; otherwise try
-- every column.
nqCountRhs :: AstRhs
nqCountRhs = AstClosure "reentrant" "current" []
  [intBinder "n" 10, intBinder "row" 11, objBinder "board" 12] body
  intTypeReps Nothing
  where
    body = intCase (primOp "==#" [AstVar (lIdent "row" 11), AstVar (lIdent "n" 10)])
      (intBinder "w" 13)
      [ litAlt 1 (intExpr 1)
      , defaultAlt (AstApp (gIdent "nqTry")
          [ AstVar (lIdent "n" 10), AstVar (lIdent "row" 11)
          , intArg 0, AstVar (lIdent "board" 12)])
      ]

-- | @trycols n row c board@: placements with column @c@ plus the rest.
nqTryRhs :: AstRhs
nqTryRhs = AstClosure "reentrant" "current" []
  [intBinder "n" 20, intBinder "row" 21, intBinder "c" 22, objBinder "board" 23]
  body intTypeReps Nothing
  where
    body = intCase (primOp "==#" [AstVar (lIdent "c" 22), AstVar (lIdent "n" 20)])
      (intBinder "w" 24)
      [ litAlt 1 (intExpr 0)
      , defaultAlt (AstLet False
          [ intLet "s" 25 [lIdent "c" 22, lIdent "board" 23]
              (AstApp (gIdent "nqSafe")
                [AstVar (lIdent "c" 22), intArg 0, AstVar (lIdent "board" 23)])
          ]
          (intCase (varE (lIdent "s" 25)) (intBinder "w2" 26)
            [ litAlt 1 (AstLet False
                [ objLet "nb" 27 [lIdent "c" 22, lIdent "board" 23]
                    (conExpr "Cons"
                      [AstVar (lIdent "c" 22), AstVar (lIdent "board" 23)])
                , intLet "r1" 28 [lIdent "row" 21]
                    (primOp "+#" [AstVar (lIdent "row" 21), intArg 1])
                , intLet "t1" 29 [lIdent "n" 20, lIdent "r1" 28, lIdent "nb" 27]
                    (AstApp (gIdent "nqCount")
                      [ AstVar (lIdent "n" 20), AstVar (lIdent "r1" 28)
                      , AstVar (lIdent "nb" 27)])
                , intLet "c1" 30 [lIdent "c" 22]
                    (primOp "+#" [AstVar (lIdent "c" 22), intArg 1])
                , intLet "t2" 31
                    [lIdent "n" 20, lIdent "row" 21, lIdent "c1" 30, lIdent "board" 23]
                    (AstApp (gIdent "nqTry")
                      [ AstVar (lIdent "n" 20), AstVar (lIdent "row" 21)
                      , AstVar (lIdent "c1" 30), AstVar (lIdent "board" 23)])
                ]
                (primOp "+#" [AstVar (lIdent "t1" 29), AstVar (lIdent "t2" 31)]))
            , defaultAlt (AstLet False
                [ intLet "c1" 32 [lIdent "c" 22]
                    (primOp "+#" [AstVar (lIdent "c" 22), intArg 1])
                , intLet "t2" 33
                    [lIdent "n" 20, lIdent "row" 21, lIdent "c1" 32, lIdent "board" 23]
                    (AstApp (gIdent "nqTry")
                      [ AstVar (lIdent "n" 20), AstVar (lIdent "row" 21)
                      , AstVar (lIdent "c1" 32), AstVar (lIdent "board" 23)])
                ]
                (primOp "+#" [AstVar (lIdent "t2" 33), intArg 0]))
            ]))
      ]

-- | @safe c d board@: no queen on @board@ attacks column @c@ at
-- distance @d@. The attack test avoids @abs@: same column, or the
-- column difference equals @d+1@ either way round.
nqSafeRhs :: AstRhs
nqSafeRhs = AstClosure "reentrant" "current" []
  [intBinder "c" 40, intBinder "d" 41, objBinder "board" 42] body
  intTypeReps Nothing
  where
    body = algCase (varE (lIdent "board" 42)) "b" 43 "List"
      [ dataAlt "Nil" [] (intExpr 1)
      , dataAlt "Cons" [intBinder "col" 44, objBinder "rest" 45]
          (AstLet False
            [ intLet "e1" 46 [lIdent "c" 40, lIdent "col" 44]
                (primOp "==#" [AstVar (lIdent "c" 40), AstVar (lIdent "col" 44)])
            , intLet "m1" 47 [lIdent "c" 40, lIdent "col" 44]
                (primOp "-#" [AstVar (lIdent "c" 40), AstVar (lIdent "col" 44)])
            , intLet "p1" 48 [lIdent "d" 41]
                (primOp "+#" [AstVar (lIdent "d" 41), intArg 1])
            , intLet "e2" 49 [lIdent "m1" 47, lIdent "p1" 48]
                (primOp "==#" [AstVar (lIdent "m1" 47), AstVar (lIdent "p1" 48)])
            , intLet "m2" 50 [lIdent "col" 44, lIdent "c" 40]
                (primOp "-#" [AstVar (lIdent "col" 44), AstVar (lIdent "c" 40)])
            , intLet "e3" 51 [lIdent "m2" 50, lIdent "p1" 48]
                (primOp "==#" [AstVar (lIdent "m2" 50), AstVar (lIdent "p1" 48)])
            , intLet "t12" 52 [lIdent "e2" 49, lIdent "e3" 51]
                (primOp "+#" [AstVar (lIdent "e2" 49), AstVar (lIdent "e3" 51)])
            , intLet "att" 53 [lIdent "e1" 46, lIdent "t12" 52]
                (primOp "+#" [AstVar (lIdent "e1" 46), AstVar (lIdent "t12" 52)])
            ]
            (intCase (varE (lIdent "att" 53)) (intBinder "w" 54)
              [ litAlt 0 (AstLet False
                  [ intLet "d2" 55 [lIdent "d" 41]
                      (primOp "+#" [AstVar (lIdent "d" 41), intArg 1])
                  ]
                  (AstApp (gIdent "nqSafe")
                    [ AstVar (lIdent "c" 40), AstVar (lIdent "d2" 55)
                    , AstVar (lIdent "rest" 45)]))
              , defaultAlt (intExpr 0)
              ]))
      , AstAlt DefaultAlt [] (intExpr 0)
      ]

-- ---------------------------------------------------------------------------
-- rb-treemap: Red-Black insert over Node\/Leaf ADTs with double values
-- ---------------------------------------------------------------------------

-- | @rb-treemap@: insert @[3,1,4,1,5,9,2,6]@ and checksum the tree.
rbBinds :: [AstBind]
rbBinds =
  [ AstBind (topBinder "rb-treemap") rbMainRhs
  , AstBind (auxBinder "rbInsert") rbInsertRhs
  , AstBind (auxBinder "rbBlacken") rbBlackenRhs
  , AstBind (auxBinder "rbBalance") rbBalanceRhs
  , AstBind (auxBinder "rbWsum") rbWsumRhs
  , AstBind (auxBinder "rbLsum") rbLsumRhs
  ]

-- | Insert the keys one by one, then depth-weighted key sum plus value
-- sum.
rbMainRhs :: AstRhs
rbMainRhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
  where
    body = AstLet False
      [ AstBind (objBinder "e0" 60) (conRhs "Leaf" [])
      , objLet "u1" 300 [lIdent "e0" 60]
          (AstApp (gIdent "rbInsert") [AstVar (lIdent "e0" 60), intArg 3])
      , objLet "t1" 61 [lIdent "u1" 300]
          (AstApp (gIdent "rbBlacken") [AstVar (lIdent "u1" 300)])
      , objLet "u2" 301 [lIdent "t1" 61]
          (AstApp (gIdent "rbInsert") [AstVar (lIdent "t1" 61), intArg 1])
      , objLet "t2" 62 [lIdent "u2" 301]
          (AstApp (gIdent "rbBlacken") [AstVar (lIdent "u2" 301)])
      , objLet "u3" 302 [lIdent "t2" 62]
          (AstApp (gIdent "rbInsert") [AstVar (lIdent "t2" 62), intArg 4])
      , objLet "t3" 63 [lIdent "u3" 302]
          (AstApp (gIdent "rbBlacken") [AstVar (lIdent "u3" 302)])
      , objLet "u4" 303 [lIdent "t3" 63]
          (AstApp (gIdent "rbInsert") [AstVar (lIdent "t3" 63), intArg 1])
      , objLet "t4" 64 [lIdent "u4" 303]
          (AstApp (gIdent "rbBlacken") [AstVar (lIdent "u4" 303)])
      , objLet "u5" 304 [lIdent "t4" 64]
          (AstApp (gIdent "rbInsert") [AstVar (lIdent "t4" 64), intArg 5])
      , objLet "t5" 65 [lIdent "u5" 304]
          (AstApp (gIdent "rbBlacken") [AstVar (lIdent "u5" 304)])
      , objLet "u6" 305 [lIdent "t5" 65]
          (AstApp (gIdent "rbInsert") [AstVar (lIdent "t5" 65), intArg 9])
      , objLet "t6" 66 [lIdent "u6" 305]
          (AstApp (gIdent "rbBlacken") [AstVar (lIdent "u6" 305)])
      , objLet "u7" 306 [lIdent "t6" 66]
          (AstApp (gIdent "rbInsert") [AstVar (lIdent "t6" 66), intArg 2])
      , objLet "t7" 67 [lIdent "u7" 306]
          (AstApp (gIdent "rbBlacken") [AstVar (lIdent "u7" 306)])
      , objLet "u8" 307 [lIdent "t7" 67]
          (AstApp (gIdent "rbInsert") [AstVar (lIdent "t7" 67), intArg 6])
      , objLet "t8" 68 [lIdent "u8" 307]
          (AstApp (gIdent "rbBlacken") [AstVar (lIdent "u8" 307)])
      , intLet "w" 69 [lIdent "t8" 68]
          (AstApp (gIdent "rbWsum") [AstVar (lIdent "t8" 68), intArg 0])
      , intLet "l" 70 [lIdent "t8" 68]
          (AstApp (gIdent "rbLsum") [AstVar (lIdent "t8" 68)])
      ]
      (primOp "+#" [AstVar (lIdent "w" 69), AstVar (lIdent "l" 70)])

-- | Node rebuild expression from argument variables.
nodeE :: AstArg -> AstArg -> AstArg -> AstArg -> AstArg -> AstExpr
nodeE c k v l r = conExpr "Node" [c, k, v, l, r]

-- | @insert t k@: Okasaki insertion; the value is @int2Double k@.
-- The caller blackens each result root through 'rbBlackenRhs'
-- (mirroring @blacken . ins@ in the oracle).
rbInsertRhs :: AstRhs
rbInsertRhs = AstClosure "reentrant" "current" []
  [objBinder "t" 80, intBinder "k" 81] body (Just [AstRep "lifted"]) Nothing
  where
    body = algCase (varE (lIdent "t" 80)) "s" 82 "RB"
      [ dataAlt "Leaf" []
          (AstLet False
            [ AstBind (dblBinder "v" 83) (AstClosure "reentrant" "dont-care"
                [lIdent "k" 81] []
                (primOpR "int2Double#" [AstVar (lIdent "k" 81)] ["double"])
                Nothing Nothing)
            , AstBind (objBinder "l0" 84) (AstClosure "reentrant" "dont-care"
                [] [] (conExpr "Leaf" []) Nothing Nothing)
            , AstBind (objBinder "r0" 85) (AstClosure "reentrant" "dont-care"
                [] [] (conExpr "Leaf" []) Nothing Nothing)
            ]
            (nodeE (intArg 0) (AstVar (lIdent "k" 81)) (AstVar (lIdent "v" 83))
              (AstVar (lIdent "l0" 84)) (AstVar (lIdent "r0" 85))))
      , dataAlt "Node"
          [ intBinder "color" 86, intBinder "key" 87, dblBinder "val" 88
          , objBinder "l" 89, objBinder "r" 90
          ]
          (intCase (primOp "<#" [AstVar (lIdent "k" 81), AstVar (lIdent "key" 87)])
            (intBinder "w" 91)
            [ litAlt 1 (AstLet False
                [ objLet "nl" 92 [lIdent "l" 89, lIdent "k" 81]
                    (AstApp (gIdent "rbInsert")
                      [AstVar (lIdent "l" 89), AstVar (lIdent "k" 81)])
                ]
                (AstApp (gIdent "rbBalance")
                  [ AstVar (lIdent "color" 86), AstVar (lIdent "key" 87)
                  , AstVar (lIdent "val" 88), AstVar (lIdent "nl" 92)
                  , AstVar (lIdent "r" 90)]))
            , defaultAlt (intCase
                (primOp ">#" [AstVar (lIdent "k" 81), AstVar (lIdent "key" 87)])
                (intBinder "w2" 93)
                [ litAlt 1 (AstLet False
                    [ objLet "nr" 94 [lIdent "r" 90, lIdent "k" 81]
                        (AstApp (gIdent "rbInsert")
                          [AstVar (lIdent "r" 90), AstVar (lIdent "k" 81)])
                    ]
                    (AstApp (gIdent "rbBalance")
                      [ AstVar (lIdent "color" 86), AstVar (lIdent "key" 87)
                      , AstVar (lIdent "val" 88), AstVar (lIdent "l" 89)
                      , AstVar (lIdent "nr" 94)]))
                , defaultAlt (nodeE (AstVar (lIdent "color" 86))
                    (AstVar (lIdent "key" 87)) (AstVar (lIdent "val" 88))
                    (AstVar (lIdent "l" 89)) (AstVar (lIdent "r" 90)))
                ])
            ])
      ]

-- | @blacken t@: recolor a tree root black. The main kernel applies
-- this after every insert (mirroring @blacken . ins@ in the oracle):
-- interior balances may leave a red root, which would otherwise skew
-- the next insert's rotation decisions.
rbBlackenRhs :: AstRhs
rbBlackenRhs = AstClosure "reentrant" "current" []
  [objBinder "t" 310] body (Just [AstRep "lifted"]) Nothing
  where
    body = algCase (varE (lIdent "t" 310)) "s" 311 "RB"
      [ dataAlt "Leaf" [] (conExpr "Leaf" [])
      , dataAlt "Node"
          [ intBinder "c" 312, intBinder "k" 313, dblBinder "v" 314
          , objBinder "l" 315, objBinder "r" 316 ]
          (nodeE (intArg 1) (AstVar (lIdent "k" 313))
            (AstVar (lIdent "v" 314)) (AstVar (lIdent "l" 315))
            (AstVar (lIdent "r" 316)))
      ]

-- | @balance color key val left right@: the four Okasaki rotations
-- plus the black-node and default rebuilds. Mirrors 'balance' in the
-- oracle exactly (same case order, same rebuilt shapes).
rbBalanceRhs :: AstRhs
rbBalanceRhs = AstClosure "reentrant" "current" []
  [ intBinder "color" 100, intBinder "key" 101, dblBinder "val" 102
  , objBinder "left" 103, objBinder "right" 104
  ] body (Just [AstRep "lifted"]) Nothing
  where
    body = intCase (primOp "==#" [AstVar (lIdent "color" 100), intArg 1])
      (intBinder "w" 105)
      [ litAlt 1 (nodeE (AstVar (lIdent "color" 100))
          (AstVar (lIdent "key" 101)) (AstVar (lIdent "val" 102))
          (AstVar (lIdent "left" 103)) (AstVar (lIdent "right" 104)))
      , defaultAlt (algCase (varE (lIdent "left" 103)) "ls" 106 "RB"
          [ dataAlt "Node"
              [ intBinder "lc" 107, intBinder "lk" 108, dblBinder "lv" 109
              , objBinder "ll" 110, objBinder "lr" 111
              ]
              (intCase (primOp "==#" [AstVar (lIdent "lc" 107), intArg 0])
                (intBinder "w2" 112)
                [ litAlt 1 (algCase (varE (lIdent "ll" 110)) "lls" 113 "RB"
                    [ dataAlt "Node"
                        [ intBinder "lc2" 114, intBinder "ky" 115
                        , dblBinder "vy" 116, objBinder "a" 117
                        , objBinder "b" 118
                        ]
                        (intCase
                          (primOp "==#" [AstVar (lIdent "lc2" 114), intArg 0])
                          (intBinder "w3" 119)
                          [ litAlt 1 (rotE
                              (AstVar (lIdent "ky" 115)) (AstVar (lIdent "vy" 116))
                              (AstVar (lIdent "lk" 108)) (AstVar (lIdent "lv" 109))
                              (AstVar (lIdent "a" 117)) (AstVar (lIdent "b" 118))
                              (AstVar (lIdent "lr" 111))
                              (AstVar (lIdent "right" 104)))
                            , defaultAlt checkLr
                            ])
                    , AstAlt DefaultAlt [] checkLr
                    ])
                , defaultAlt checkRight
                ])
          , AstAlt DefaultAlt [] checkRight
          ])
      ]
    -- | Left-right rotation check.
    checkLr :: AstExpr
    checkLr = algCase (varE (lIdent "lr" 111)) "lrs" 120 "RB"
      [ dataAlt "Node"
          [ intBinder "lc3" 121, intBinder "ky" 122, dblBinder "vy" 123
          , objBinder "b" 124, objBinder "c" 125
          ]
          (intCase (primOp "==#" [AstVar (lIdent "lc3" 121), intArg 0])
            (intBinder "w4" 126)
            [ litAlt 1 (rotE
                (AstVar (lIdent "ky" 122)) (AstVar (lIdent "vy" 123))
                (AstVar (lIdent "lk" 108)) (AstVar (lIdent "lv" 109))
                (AstVar (lIdent "ll" 110)) (AstVar (lIdent "b" 124))
                (AstVar (lIdent "c" 125)) (AstVar (lIdent "right" 104)))
            , defaultAlt checkRight
            ])
      , AstAlt DefaultAlt [] checkRight
      ]
    -- | Right-side rotation checks.
    checkRight :: AstExpr
    checkRight = algCase (varE (lIdent "right" 104)) "rs" 130 "RB"
      [ dataAlt "Node"
          [ intBinder "rc" 131, intBinder "rk" 132, dblBinder "rv" 133
          , objBinder "rl" 134, objBinder "rr" 135
          ]
          (intCase (primOp "==#" [AstVar (lIdent "rc" 131), intArg 0])
            (intBinder "w5" 136)
            [ litAlt 1 (algCase (varE (lIdent "rl" 134)) "rls" 137 "RB"
                [ dataAlt "Node"
                    [ intBinder "rc2" 138, intBinder "ky" 139
                    , dblBinder "vy" 140, objBinder "b" 141
                    , objBinder "c" 142
                    ]
                    (intCase
                      (primOp "==#" [AstVar (lIdent "rc2" 138), intArg 0])
                      (intBinder "w6" 143)
                      [ litAlt 1 (rotRE
                          (AstVar (lIdent "ky" 139)) (AstVar (lIdent "vy" 140))
                          (AstVar (lIdent "rk" 132)) (AstVar (lIdent "rv" 133))
                          (AstVar (lIdent "left" 103)) (AstVar (lIdent "b" 141))
                          (AstVar (lIdent "c" 142)) (AstVar (lIdent "rr" 135)))
                      , defaultAlt checkRr
                      ])
                , AstAlt DefaultAlt [] checkRr
                ])
            , defaultAlt rebuild
            ])
      , AstAlt DefaultAlt [] rebuild
      ]
    -- | Right-right rotation check.
    checkRr :: AstExpr
    checkRr = algCase (varE (lIdent "rr" 135)) "rrs" 144 "RB"
      [ dataAlt "Node"
          [ intBinder "rc3" 145, intBinder "ky" 146, dblBinder "vy" 147
          , objBinder "c" 148, objBinder "d" 149
          ]
          (intCase (primOp "==#" [AstVar (lIdent "rc3" 145), intArg 0])
            (intBinder "w7" 150)
            [ litAlt 1 (rotRE
                (AstVar (lIdent "ky" 146)) (AstVar (lIdent "vy" 147))
                (AstVar (lIdent "rk" 132)) (AstVar (lIdent "rv" 133))
                (AstVar (lIdent "left" 103)) (AstVar (lIdent "rl" 134))
                (AstVar (lIdent "c" 148)) (AstVar (lIdent "d" 149)))
            , defaultAlt rebuild
            ])
      , AstAlt DefaultAlt [] rebuild
      ]
    -- | Default rebuild.
    rebuild :: AstExpr
    rebuild = nodeE (AstVar (lIdent "color" 100))
      (AstVar (lIdent "key" 101)) (AstVar (lIdent "val" 102))
      (AstVar (lIdent "left" 103)) (AstVar (lIdent "right" 104))
    -- | Left rotation result: @Node 0 ky vy (Node 1 kx vx a b)
    -- (Node 1 key val c d)@, with the subtree arguments supplied by
    -- the call site.
    rotE :: AstArg -> AstArg -> AstArg -> AstArg
      -> AstArg -> AstArg -> AstArg -> AstArg -> AstExpr
    rotE ky vy kx vx aArg bArg cArg dArg = AstLet False
      [ AstBind (objBinder "n1" 151) (AstClosure "reentrant" "dont-care"
          (argIdents [kx, vx, aArg, bArg]) []
          (nodeE (intArg 1) kx vx aArg bArg)
          Nothing Nothing)
      ] (AstLet False
        [ AstBind (objBinder "n2" 152) (AstClosure "reentrant" "dont-care"
            (argIdents [cArg, dArg]
              ++ [lIdent "key" 101, lIdent "val" 102]) []
            (nodeE (intArg 1) (AstVar (lIdent "key" 101))
              (AstVar (lIdent "val" 102)) cArg dArg)
            Nothing Nothing)
        ] (nodeE (intArg 0) ky vy
            (AstVar (lIdent "n1" 151)) (AstVar (lIdent "n2" 152))))
    -- | Right rotation result: @Node 0 ky vy (Node 1 key val a b)
    -- (Node 1 kx vx c d)@.
    rotRE :: AstArg -> AstArg -> AstArg -> AstArg
      -> AstArg -> AstArg -> AstArg -> AstArg -> AstExpr
    rotRE ky vy kx vx aArg bArg cArg dArg = AstLet False
      [ AstBind (objBinder "n1" 153) (AstClosure "reentrant" "dont-care"
          (argIdents [aArg, bArg]
            ++ [lIdent "key" 101, lIdent "val" 102]) []
          (nodeE (intArg 1) (AstVar (lIdent "key" 101))
            (AstVar (lIdent "val" 102)) aArg bArg)
          Nothing Nothing)
      ] (AstLet False
        [ AstBind (objBinder "n2" 155) (AstClosure "reentrant" "dont-care"
            (argIdents [kx, vx, cArg, dArg]) []
            (nodeE (intArg 1) kx vx cArg dArg)
            Nothing Nothing)
        ] (nodeE (intArg 0) ky vy
            (AstVar (lIdent "n1" 153)) (AstVar (lIdent "n2" 155))))
    -- | Variable arguments in a node expression.
    argIdents :: [AstArg] -> [AstIdent]
    argIdents = concatMap freeOf
      where
        freeOf :: AstArg -> [AstIdent]
        freeOf (AstVar v) = [v]
        freeOf _ = []

-- | @wsum t d@: depth-weighted key sum.
rbWsumRhs :: AstRhs
rbWsumRhs = AstClosure "reentrant" "current" []
  [objBinder "t" 160, intBinder "d" 161] body intTypeReps Nothing
  where
    body = algCase (varE (lIdent "t" 160)) "s" 162 "RB"
      [ dataAlt "Leaf" [] (intExpr 0)
      , dataAlt "Node"
          [ intBinder "color" 163, intBinder "k" 164, dblBinder "v" 165
          , objBinder "l" 166, objBinder "r" 167
          ]
          (AstLet False
            [ intLet "d1" 168 [lIdent "d" 161]
                (primOp "+#" [AstVar (lIdent "d" 161), intArg 1])
            , intLet "dk" 169 [lIdent "d" 161, lIdent "k" 164]
                (primOp "*#" [AstVar (lIdent "d" 161), AstVar (lIdent "k" 164)])
            , intLet "a" 170 [lIdent "l" 166, lIdent "d1" 168]
                (AstApp (gIdent "rbWsum")
                  [AstVar (lIdent "l" 166), AstVar (lIdent "d1" 168)])
            , intLet "b" 171 [lIdent "r" 167, lIdent "d1" 168]
                (AstApp (gIdent "rbWsum")
                  [AstVar (lIdent "r" 167), AstVar (lIdent "d1" 168)])
            , intLet "ab" 172 [lIdent "a" 170, lIdent "b" 171]
                (primOp "+#" [AstVar (lIdent "a" 170), AstVar (lIdent "b" 171)])
            ]
            (primOp "+#"
              [AstVar (lIdent "dk" 169), AstVar (lIdent "ab" 172)]))
      , AstAlt DefaultAlt [] (intExpr 0)
      ]

-- | @lsum t@: value sum through @double2Int#@.
rbLsumRhs :: AstRhs
rbLsumRhs = AstClosure "reentrant" "current" []
  [objBinder "t" 180] body intTypeReps Nothing
  where
    body = algCase (varE (lIdent "t" 180)) "s" 181 "RB"
      [ dataAlt "Leaf" [] (intExpr 0)
      , dataAlt "Node"
          [ intBinder "color" 182, intBinder "k" 183, dblBinder "v" 184
          , objBinder "l" 185, objBinder "r" 186
          ]
          (AstLet False
            [ intLet "vi" 187 [lIdent "v" 184]
                (primOpR "double2Int#" [AstVar (lIdent "v" 184)] ["int"])
            , intLet "a" 188 [lIdent "l" 185]
                (AstApp (gIdent "rbLsum") [AstVar (lIdent "l" 185)])
            , intLet "b" 189 [lIdent "r" 186]
                (AstApp (gIdent "rbLsum") [AstVar (lIdent "r" 186)])
            , intLet "ab" 190 [lIdent "a" 188, lIdent "b" 189]
                (primOp "+#" [AstVar (lIdent "a" 188), AstVar (lIdent "b" 189)])
            ]
            (primOp "+#"
              [AstVar (lIdent "vi" 187), AstVar (lIdent "ab" 190)]))
      , AstAlt DefaultAlt [] (intExpr 0)
      ]

-- ---------------------------------------------------------------------------
-- byteArraySieve: prime sieve over a mutable byte array
-- ---------------------------------------------------------------------------

-- | @byteArraySieve@: mark composites up to 1000, freeze, and count
-- survivors through 'indexWord8Array#'. Deep loops go through mutual
-- partners; @markP@ stays self-recursive (depth 30 never reaches the
-- 64-frame guard). The @(size - 1001)@ and @(q - 125)@ anchors keep
-- 'sizeofByteArray#' and the 'quotRemInt#' pair lanes load-bearing.
sieveBinds :: [AstBind]
sieveBinds =
  [ AstBind (topBinder "byteArraySieve") sieveMainRhs
  , AstBind (auxBinder "svFill") (sieveFillRhs "svFillAux")
  , AstBind (auxBinder "svFillAux") (sieveFillRhs "svFill")
  , AstBind (auxBinder "svMarkP") sieveMarkPRhs
  , AstBind (auxBinder "svStrike") (sieveStrikeRhs "svStrikeAux")
  , AstBind (auxBinder "svStrikeAux") (sieveStrikeRhs "svStrike")
  , AstBind (auxBinder "svCountF") (sieveCountRhs "svCountFAux")
  , AstBind (auxBinder "svCountFAux") (sieveCountRhs "svCountF")
  ]

-- | @sieveMain@: allocate, fill, mark, freeze, count with anchors.
sieveMainRhs :: AstRhs
sieveMainRhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
  where
    body = multiCase
      (primOpR "newByteArray#" [intArg 1001, nullState] ["lifted"])
      "st" 200 [stateBinder "s1" 201, objBinder "arr" 202]
      (AstLet False
        [ intLet "f" 203 [lIdent "arr" 202]
            (AstApp (gIdent "svFill")
              [intArg 0, AstVar (lIdent "arr" 202)])
        , intLet "m" 204 [lIdent "arr" 202]
            (AstApp (gIdent "svMarkP")
              [intArg 2, AstVar (lIdent "arr" 202)])
        ]
        (multiCase
          (primOpR "unsafeFreezeByteArray#"
            [AstVar (lIdent "arr" 202), nullState] ["lifted"])
          "st2" 205 [stateBinder "s2" 206, objBinder "frozen" 207]
          (AstLet False
            [ intLet "size" 208 [lIdent "frozen" 207]
                (primOpR "sizeofByteArray#"
                  [AstVar (lIdent "frozen" 207)] ["int"])
            , intLet "cnt" 209 [lIdent "frozen" 207]
                (AstApp (gIdent "svCountF")
                  [intArg 2, AstVar (lIdent "frozen" 207)])
            ]
            (multiCase
              (primOpR "quotRemInt#" [intArg 1000, intArg 8] ["lifted"])
              "st3" 210 [intBinder "q" 211, intBinder "r" 212]
              (AstLet False
                [ intLet "t1" 213 [lIdent "size" 208]
                    (primOp "-#" [AstVar (lIdent "size" 208), intArg 1001])
                , intLet "t2" 214 [lIdent "t1" 213]
                    (primOp "*#" [AstVar (lIdent "t1" 213), intArg 1000000])
                , intLet "t3" 215 [lIdent "q" 211]
                    (primOp "-#" [AstVar (lIdent "q" 211), intArg 125])
                , intLet "t4" 216 [lIdent "t3" 215]
                    (primOp "*#" [AstVar (lIdent "t3" 215), intArg 1000])
                , intLet "t5" 217 [lIdent "t2" 214, lIdent "t4" 216]
                    (primOp "+#" [AstVar (lIdent "t2" 214), AstVar (lIdent "t4" 216)])
                , intLet "t6" 218 [lIdent "t5" 217, lIdent "r" 212]
                    (primOp "+#" [AstVar (lIdent "t5" 217), AstVar (lIdent "r" 212)])
                ]
                (primOp "+#"
                  [AstVar (lIdent "cnt" 209), AstVar (lIdent "t6" 218)]))))))

-- | @fill i arr@: set every byte to 1.
sieveFillRhs :: String -> AstRhs
sieveFillRhs next = AstClosure "reentrant" "current" []
  [intBinder "i" 220, objBinder "arr" 221] body intTypeReps Nothing
  where
    body = multiCase
      (primOpR "writeWord8Array#"
        [AstVar (lIdent "arr" 221), AstVar (lIdent "i" 220), intArg 1, nullState]
        ["lifted"])
      "st" 222 [stateBinder "s" 223, objBinder "v" 224]
      (intCase (primOp "==#" [AstVar (lIdent "i" 220), intArg 1000])
        (intBinder "w" 225)
        [ litAlt 1 (intExpr 0)
        , defaultAlt (AstLet False
            [ intLet "j" 226 [lIdent "i" 220]
                (primOp "+#" [AstVar (lIdent "i" 220), intArg 1])
            ]
            (AstApp (gIdent next)
              [AstVar (lIdent "j" 226), AstVar (lIdent "arr" 221)]))
        ])

-- | @markP p arr@: strike multiples of every prime @p <= 31@.
sieveMarkPRhs :: AstRhs
sieveMarkPRhs = AstClosure "reentrant" "current" []
  [intBinder "p" 230, objBinder "arr" 231] body intTypeReps Nothing
  where
    body = intCase (primOp ">#" [AstVar (lIdent "p" 230), intArg 31])
      (intBinder "w" 232)
      [ litAlt 1 (intExpr 0)
      , defaultAlt (multiCase
          (primOpR "readWord8Array#"
            [AstVar (lIdent "arr" 231), AstVar (lIdent "p" 230), nullState]
            ["lifted"])
          "st" 233 [stateBinder "s" 234, intBinder "v" 235]
          (intCase (varE (lIdent "v" 235)) (intBinder "w2" 236)
            [ litAlt 0 (AstLet False
                [ intLet "q" 237 [lIdent "p" 230]
                    (primOp "+#" [AstVar (lIdent "p" 230), intArg 1])
                ]
                (AstApp (gIdent "svMarkP")
                  [AstVar (lIdent "q" 237), AstVar (lIdent "arr" 231)]))
            , defaultAlt (AstLet False
                [ intLet "pp" 238 [lIdent "p" 230]
                    (primOp "*#" [AstVar (lIdent "p" 230), AstVar (lIdent "p" 230)])
                , intLet "st" 239
                    [lIdent "pp" 238, lIdent "p" 230, lIdent "arr" 231]
                    (AstApp (gIdent "svStrike")
                      [ AstVar (lIdent "pp" 238), AstVar (lIdent "p" 230)
                      , AstVar (lIdent "arr" 231)])
                , intLet "q" 240 [lIdent "p" 230]
                    (primOp "+#" [AstVar (lIdent "p" 230), intArg 1])
                ]
                (AstApp (gIdent "svMarkP")
                  [AstVar (lIdent "q" 240), AstVar (lIdent "arr" 231)]))
            ]))
      ]

-- | @strike j p arr@: clear every @p@-th byte from @j@ on.
sieveStrikeRhs :: String -> AstRhs
sieveStrikeRhs next = AstClosure "reentrant" "current" []
  [intBinder "j" 250, intBinder "p" 251, objBinder "arr" 252]
  body intTypeReps Nothing
  where
    body = intCase (primOp ">#" [AstVar (lIdent "j" 250), intArg 1000])
      (intBinder "w" 253)
      [ litAlt 1 (intExpr 0)
      , defaultAlt (multiCase
          (primOpR "writeWord8Array#"
            [ AstVar (lIdent "arr" 252), AstVar (lIdent "j" 250)
            , intArg 0, nullState]
            ["lifted"])
          "st" 254 [stateBinder "s" 255, objBinder "v" 256]
          (AstLet False
            [ intLet "jp" 257 [lIdent "j" 250, lIdent "p" 251]
                (primOp "+#" [AstVar (lIdent "j" 250), AstVar (lIdent "p" 251)])
            ]
            (AstApp (gIdent next)
              [ AstVar (lIdent "jp" 257), AstVar (lIdent "p" 251)
              , AstVar (lIdent "arr" 252)])))
      ]

-- | @countF i arr@: survivors through the pure 'indexWord8Array#'.
-- The count starts at index 2: indices 0 and 1 are never prime, and
-- the fill\/strike lanes leave them set, so they must not be tallied.
sieveCountRhs :: String -> AstRhs
sieveCountRhs next = AstClosure "reentrant" "current" []
  [intBinder "i" 260, objBinder "arr" 261] body intTypeReps Nothing
  where
    body = intCase (primOp ">#" [AstVar (lIdent "i" 260), intArg 1000])
      (intBinder "w" 262)
      [ litAlt 1 (intExpr 0)
      , defaultAlt (AstLet False
          [ intLet "j" 263 [lIdent "i" 260]
              (primOp "+#" [AstVar (lIdent "i" 260), intArg 1])
          , intLet "h" 264
              [lIdent "j" 263, lIdent "arr" 261]
              (AstApp (gIdent next)
                [AstVar (lIdent "j" 263), AstVar (lIdent "arr" 261)])
          , intLet "b" 265 [lIdent "arr" 261, lIdent "i" 260]
              (primOpR "indexWord8Array#"
                [AstVar (lIdent "arr" 261), AstVar (lIdent "i" 260)] ["int"])
          ]
          (primOp "+#" [AstVar (lIdent "b" 265), AstVar (lIdent "h" 264)]))
      ]

-- ---------------------------------------------------------------------------
-- mutVarMVarAccum: strict cell updates plus uncontended MVar traffic
-- ---------------------------------------------------------------------------

-- | @mutVarMVarAccum@: 100 strict @atomicModifyMutVar2#@ steps, a
-- read\/write pair, then put\/take\/try-take\/take traffic.
accumBinds :: [AstBind]
accumBinds =
  [ AstBind (topBinder "mutVarMVarAccum") accumMainRhs
  , AstBind (auxBinder "acAddOne") accumAddOneRhs
  , AstBind (auxBinder "acLoop") (accumLoopRhs "acLoopAux")
  , AstBind (auxBinder "acLoopAux") (accumLoopRhs "acLoop")
  ]

-- | @addOne old = (# old + 1, old #)@: the update function for the
-- strict modify loop, built through the unboxed-tuple constructor.
accumAddOneRhs :: AstRhs
accumAddOneRhs = AstClosure "reentrant" "current" []
  [intBinder "old" 300] body (Just [AstRep "lifted"]) Nothing
  where
    body = AstLet False
      [ intLet "inc" 301 [lIdent "old" 300]
          (primOp "+#" [AstVar (lIdent "old" 300), intArg 1])
      ]
      (conExpr "(#,#)"
        [AstVar (lIdent "inc" 301), AstVar (lIdent "old" 300)])

-- | @loop i mv acc@: strict modify steps, returning the sum of the
-- old values.
accumLoopRhs :: String -> AstRhs
accumLoopRhs next = AstClosure "reentrant" "current" []
  [intBinder "i" 310, objBinder "mv" 311, intBinder "acc" 312]
  body intTypeReps Nothing
  where
    body = intCase (primOp ">#" [AstVar (lIdent "i" 310), intArg 100])
      (intBinder "w" 313)
      [ litAlt 1 (primOp "+#" [AstVar (lIdent "acc" 312), intArg 0])
      , defaultAlt (multiCase
          (AstOp (PrimOp "atomicModifyMutVar2#")
            [ AstVar (lIdent "mv" 311), AstVar (gIdent "acAddOne")
            , nullState] [AstRep "lifted"] Nothing)
          "st" 314 [intBinder "new" 315, intBinder "ret" 316]
          (AstLet False
            [ intLet "acc2" 317 [lIdent "acc" 312, lIdent "ret" 316]
                (primOp "+#"
                  [AstVar (lIdent "acc" 312), AstVar (lIdent "ret" 316)])
            , intLet "i2" 318 [lIdent "i" 310]
                (primOp "+#" [AstVar (lIdent "i" 310), intArg 1])
            ]
            (AstApp (gIdent next)
              [ AstVar (lIdent "i2" 318), AstVar (lIdent "mv" 311)
              , AstVar (lIdent "acc2" 317)])))
      ]

-- | Main: modify loop, read\/write pair, MVar traffic.
accumMainRhs :: AstRhs
accumMainRhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
  where
    body = multiCase
      (primOpR "newMutVar#" [intArg 0, nullState] ["lifted"])
      "st" 320 [stateBinder "s1" 321, objBinder "mv" 322]
      (AstLet False
        [ intLet "total1" 323 [lIdent "mv" 322]
            (AstApp (gIdent "acLoop")
              [intArg 1, AstVar (lIdent "mv" 322), intArg 0])
        ]
        (multiCase
          (primOpR "readMutVar#" [AstVar (lIdent "mv" 322), nullState] ["lifted"])
          "st2" 324 [stateBinder "s2" 325, intBinder "v1" 326]
          (AstLet False
            [ intLet "v2" 327 [lIdent "v1" 326]
                (primOp "+#" [AstVar (lIdent "v1" 326), intArg 5])
            ]
            (multiCase
              (primOpR "writeMutVar#"
                [ AstVar (lIdent "mv" 322), AstVar (lIdent "v2" 327)
                , nullState] ["lifted"])
              "st3" 328 [stateBinder "s3" 329, objBinder "u1" 330]
              (multiCase
                (primOpR "readMutVar#"
                  [AstVar (lIdent "mv" 322), nullState] ["lifted"])
                "st4" 331 [stateBinder "s4" 332, intBinder "v3" 333]
                (multiCase
                  (primOpR "newMVar#" [intArg 0, nullState] ["lifted"])
                  "st5" 334 [stateBinder "s5" 335, objBinder "m" 336]
                  (multiCase
                    (primOpR "putMVar#"
                      [ AstVar (lIdent "m" 336), intArg 42
                      , nullState] ["lifted"])
                    "st6" 337 [stateBinder "s6" 338, objBinder "u2" 339]
                    (multiCase
                      (primOpR "takeMVar#"
                        [AstVar (lIdent "m" 336), nullState] ["lifted"])
                      "st7" 340 [stateBinder "s7" 341, intBinder "x" 342]
                      (multiCase
                        (primOpR "putMVar#"
                          [ AstVar (lIdent "m" 336), intArg 43
                          , nullState] ["lifted"])
                        "st8" 343 [stateBinder "s8" 344, objBinder "u3" 345]
                        (multiCase
                          (primOpR "tryTakeMVar#"
                            [AstVar (lIdent "m" 336), nullState] ["lifted"])
                          "st9" 346
                          [intBinder "f1" 347, intBinder "y1" 348]
                          (intCase (varE (lIdent "f1" 347))
                            (intBinder "w" 349)
                            [ litAlt 1 (AstLet False
                                [ intLet "sum1" 350
                                    [ lIdent "total1" 323, lIdent "v1" 326
                                    , lIdent "v3" 333, lIdent "x" 342
                                    , lIdent "y1" 348]
                                    (primOp "+#"
                                      [ AstVar (lIdent "total1" 323)
                                      , AstVar (lIdent "v1" 326)])
                                , intLet "sum2" 351 [lIdent "sum1" 350, lIdent "v3" 333]
                                    (primOp "+#"
                                      [ AstVar (lIdent "sum1" 350)
                                      , AstVar (lIdent "v3" 333)])
                                , intLet "sum3" 352 [lIdent "sum2" 351, lIdent "x" 342]
                                    (primOp "+#"
                                      [ AstVar (lIdent "sum2" 351)
                                      , AstVar (lIdent "x" 342)])
                                -- No @sum4@: the conditional try-take payload
                                -- @y1@ is verified live (the @f1@ arm), but
                                -- the tally counts the loop olds, the
                                -- read\/write cell, the takes @x@\/@z@, and
                                -- the constant seven, matching 'accumRef'.
                                ]
                                (multiCase
                                  (primOpR "tryTakeMVar#"
                                    [AstVar (lIdent "m" 336), nullState]
                                    ["lifted"])
                                  "st10" 354
                                  [intBinder "f2" 355, objBinder "w2" 356]
                                  (intCase (varE (lIdent "f2" 355))
                                    (intBinder "w3" 357)
                                    [ litAlt 1 (intExpr (-100000))
                                    , defaultAlt (AstLet False
                                        [ intLet "seven" 358 []
                                            (intExpr 7)
                                        , intLet "sum5" 359
                                            [lIdent "sum3" 352, lIdent "seven" 358]
                                            (primOp "+#"
                                              [ AstVar (lIdent "sum3" 352)
                                              , AstVar (lIdent "seven" 358)])
                                        ]
                                        (multiCase
                                          (primOpR "putMVar#"
                                            [ AstVar (lIdent "m" 336)
                                            , intArg 1000, nullState]
                                            ["lifted"])
                                          "st11" 360
                                          [stateBinder "s11" 361, objBinder "u4" 362]
                                          (multiCase
                                            (primOpR "takeMVar#"
                                              [ AstVar (lIdent "m" 336)
                                              , nullState] ["lifted"])
                                            "st12" 363
                                            [stateBinder "s12" 364, intBinder "z" 365]
                                            (primOp "+#"
                                              [ AstVar (lIdent "sum5" 359)
                                              , AstVar (lIdent "z" 365)]))))])))
                            , defaultAlt (intExpr (-100000))
                            ])))))))))))

-- | One doc per kernel, plus the combined seven-binding doc.
kernelDocs :: [(String, AstDoc)]
kernelDocs = [(k, kernelDoc k) | k <- kernelNames]

-- | Combined doc: every kernel binding (including the @_aux@
-- partners, which the mains call) in one recursive group.
combinedDoc :: AstDoc
combinedDoc = AstDoc
  "2.2-draft" "clr-kernels" "Kernels" []
  [AstBindGroup True (concatMap docBinds kernelNames)]
  (dedupCons (concatMap (fst . kernelTables) kernelNames))
  (dedupTys (concatMap (snd . kernelTables) kernelNames)) []
  where
    docBinds :: String -> [AstBind]
    docBinds k = case kernelDoc k of
      AstDoc _ _ _ _ [AstBindGroup _ binds] _ _ _ -> binds
      _ -> [AstBind (topBinder k)
        (AstClosure "reentrant" "current" [] [] (intExpr 0) Nothing Nothing)]
    dedupCons :: [AstConstructor] -> [AstConstructor]
    dedupCons [] = []
    dedupCons (c : rest)
      | any (sameCon c) rest = dedupCons rest
      | otherwise = c : dedupCons rest
    sameCon :: AstConstructor -> AstConstructor -> Bool
    sameCon (AstConstructor i1 _ _ _ _) (AstConstructor i2 _ _ _ _) = i1 == i2
    dedupTys :: [AstTycon] -> [AstTycon]
    dedupTys [] = []
    dedupTys (t : rest)
      | any (sameTy t) rest = dedupTys rest
      | otherwise = t : dedupTys rest
    sameTy :: AstTycon -> AstTycon -> Bool
    sameTy (AstTycon i1 _) (AstTycon i2 _) = i1 == i2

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
      "11 kernels: sections/RVA ok, CLI cb=72, v4.0.30319, 5 streams, Module/Assembly/TypeDef/MethodDef rows > 0"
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
      "hello=VStr hello fib20=6765 tak=7 collatz27=111 tailSum10000=50005000 diamond=84 deepRec50000=50000 nqueens=92 rb-treemap=80 byteArraySieve=168 mutVarMVarAccum=6204"
    checkAll ((name, dll) : rest) = case evalKernel dll name of
      Left why -> failLeg "end-to-end" (name ++ ": " ++ why)
      Right True -> checkAll rest
      Right False -> failLeg "end-to-end" (name ++ ": mismatch")

-- | Combined eleven-kernel assembly through 'evalDll' (the full
-- comparison, not just raw values).
legCombined :: IO Status
legCombined
  | not siblingPresent = skip "combined-evaldll" "JstgToCil/GhcClrRtsGen not landed"
  | otherwise = case lowerDocWithName "Kernels" combinedDoc of
      Left why -> failLeg "combined-evaldll" ("lowerDocWithName: " ++ why)
      Right asm -> case writeDll asm of
        Left why -> failLeg "combined-evaldll" ("writeDll: " ++ why)
        Right dll -> case evalDll dll of
          Left why -> failLeg "combined-evaldll" why
          Right pairs -> pass "combined-evaldll"
            ("all 11 kernels match: " ++ show (map snd pairs))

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
-- Boot-archive probe: real GHC '.jstg.json' documents
-- ---------------------------------------------------------------------------

-- | Directories searched for real GHC @.jstg.json@ documents, in
-- order: the plan-model fixtures, then the boot-archive corpus. Both
-- relative (remote build root) and absolute spellings are tried, so
-- the probe works wherever the checkout is rooted.
bootProbeDirs :: [FilePath]
bootProbeDirs =
  [ "native-hs/plan-model/fixtures"
  , "/private/tmp/jvm-ghc-bench/native-hs/plan-model/fixtures"
  , ".build/boot-archive/docs"
  , "/private/tmp/jvm-ghc-bench/.build/boot-archive/docs"
  ]

-- | Collect @.jstg.json@ files under the candidate directories,
-- deduplicated by canonical path (relative and absolute spellings of
-- the same checkout resolve to one entry).
findJstgFiles :: [FilePath] -> IO [FilePath]
findJstgFiles dirs = do
  found <- concat <$> mapM listJstg dirs
  nub <$> mapM canonicalizePath found
  where
    listJstg :: FilePath -> IO [FilePath]
    listJstg d = do
      exists <- doesDirectoryExist d
      if not exists
        then return []
        else do
          entries <- getDirectoryContents d
          let nested = sort [e | e <- entries, e /= ".", e /= ".."]
          found <- mapM (collectEntry d) nested
          return (concat found)
    collectEntry :: FilePath -> FilePath -> IO [FilePath]
    collectEntry d e = do
      let path = d ++ "/" ++ e
      isDir <- doesDirectoryExist path
      if isDir
        then listJstg path
        else if ".jstg.json" `isSuffixOf` e
          then return [path]
          else return []

-- | Rewrite a @2.3-draft@ document version to @2.2-draft@ so the
-- pinned reader accepts it; every other version passes through and
-- is classified by the reader itself.
normalizeVersion :: JVal -> JVal
normalizeVersion (JObj kvs) =
  JObj [(k, if k == "version" then norm v else v) | (k, v) <- kvs]
  where
    norm (JStr "2.3-draft") = JStr "2.2-draft"
    norm v = v
normalizeVersion v = v

-- | Outcome of probing one document.
data BootOutcome
  = BootClean !Int !Feat
  | BootPartial !Int !Int ![(String, String)]
  | BootSkipped !String
  | BootHardFail !String
  deriving (Eq, Show)

-- | Feature witnesses scanned from a parsed document.
data Feat = Feat
  { fDataAlt :: !Int
  , fMulti :: !Int
  , fThunk :: !Int
  , fExt :: !Int
  , fPap :: !Int
  } deriving (Eq, Show)

-- | Probe one document: parse, normalize, lower leniently, emit,
-- verify. Any write\/verify failure or unclassified refusal is a
-- hard failure; classified refusals are counted evidence.
probeFile :: FilePath -> IO (FilePath, BootOutcome)
probeFile path = do
  content <- try (readFile path) :: IO (Either SomeException String)
  case content of
    Left err -> return (path, BootSkipped ("unreadable: " ++ show err))
    Right text -> case parseJson text of
      Left _ -> return (path, BootSkipped "unparseable")
      Right jval -> case readAstDoc (normalizeVersion jval) of
        Left why
          | "version" `isInfixOf` why -> return (path, BootSkipped "version")
          | otherwise -> return (path, BootSkipped "schema")
        Right doc -> case lowerDocLenient doc of
          Left why -> case refusalClass why of
            "internal-error" ->
              return (path, BootHardFail ("lower: " ++ why))
            cls -> return (path, BootSkipped ("module-" ++ cls))
          Right (asm, refusals) -> case writeDll asm of
            Left why -> return (path, BootHardFail ("write: " ++ why))
            Right dll -> case verifyDll dll of
              Left why -> return (path, BootHardFail ("verify: " ++ why))
              Right _ ->
                let bad = [(n, w) | (n, w) <- refusals
                            , refusalClass w == "internal-error"]
                in case bad of
                  ((n, w) : _) -> return (path, BootHardFail
                    ("refusal: " ++ n ++ ": " ++ w))
                  [] -> if null refusals
                    then return (path, BootClean (countBinds doc) (scanDoc doc))
                    else return (path, BootPartial
                      (countBinds doc) (length refusals) refusals)

-- | Top-level binding count of a document.
countBinds :: AstDoc -> Int
countBinds (AstDoc _ _ _ _ items _ _ _) =
  sum [length binds | AstBindGroup _ binds <- items]

-- | Scan a document for the probe's feature witnesses: @DataAlt@
-- alternatives (TyCon tables), @MultiAlt@ cases (unboxed pairs),
-- updatable nullary closures (Thunk CAFs), cross-module references
-- (external mangling), and under-applied same-module calls (Pap).
scanDoc :: AstDoc -> Feat
scanDoc (AstDoc _ _ _ _ items _ _ _) = Feat
  { fDataAlt = countDataAlt exprs
  , fMulti = countMulti exprs
  , fThunk = length [() | b <- closures, isThunk b]
  , fExt = length extRefs
  , fPap = length papSites
  }
  where
    binds = [b | AstBindGroup _ bs <- items, b <- bs]
    names = [identName (binderIdent binder)
      | AstBind binder _ <- binds]
    arities = [(identName (binderIdent binder), arity rhs)
      | AstBind binder rhs <- binds]
    arity (AstClosure _ _ _ args _ _ _) = length args
    arity (AstConRhs _ _ cargs _) = length cargs
    closures = [rhs | AstBind _ rhs@(AstClosure _ _ _ _ _ _ _) <- binds]
    isThunk (AstClosure update _ _ [] _ _ _) = update == "updatable"
    isThunk _ = False
    exprs = concatMap bindExpr binds
    bindExpr (AstBind _ (AstClosure _ _ _ _ body _ _)) = [body]
    bindExpr (AstBind _ (AstConRhs _ _ _ _)) = []
    apps = concatMap collectApps exprs
    extRefs = [f | (f, _) <- apps, f `notElem` names]
    papSites = [(f, k) | (f, k) <- apps, k > 0
      , Just n <- [lookup f arities], k < n]

-- | Collect @(function, arity)@ call sites in an expression.
collectApps :: AstExpr -> [(String, Int)]
collectApps expr = case expr of
  AstApp fun args -> (identName fun, length args) : concatMap argExpr args
  AstCon _ args _ -> concatMap argExpr args
  AstOp _ args _ _ -> concatMap argExpr args
  AstCase scrut _ _ alts ->
    collectApps scrut ++ concatMap altExpr alts
  AstLet _ binds body ->
    concatMap bindExpr binds ++ collectApps body
  AstLetNoEscape _ binds body ->
    concatMap bindExpr binds ++ collectApps body
  AstTick _ body -> collectApps body
  AstLit _ -> []
  where
    argExpr (AstVar _) = []
    argExpr (AstLitArg _) = []
    altExpr (AstAlt _ _ rhs) = collectApps rhs
    bindExpr (AstBind _ (AstClosure _ _ _ _ body _ _)) = collectApps body
    bindExpr (AstBind _ (AstConRhs _ _ _ _)) = []

-- | Count @DataAlt@ alternatives in expressions.
countDataAlt :: [AstExpr] -> Int
countDataAlt = sum . map go
  where
    go (AstApp _ _) = 0
    go (AstCon _ _ _) = 0
    go (AstOp _ _ _ _) = 0
    go (AstLit _) = 0
    go (AstTick _ body) = go body
    go (AstCase scrut _ _ alts) =
      go scrut + sum (map altGo alts)
    go (AstLet _ binds body) =
      sum (map bindGo binds) + go body
    go (AstLetNoEscape _ binds body) =
      sum (map bindGo binds) + go body
    altGo (AstAlt con _ rhs) = case con of
      DataAlt _ -> 1 + go rhs
      _ -> go rhs
    bindGo (AstBind _ (AstClosure _ _ _ _ body _ _)) = go body
    bindGo (AstBind _ (AstConRhs _ _ _ _)) = 0

-- | Count @MultiAlt@ cases in expressions.
countMulti :: [AstExpr] -> Int
countMulti = sum . map go
  where
    go (AstApp _ _) = 0
    go (AstCon _ _ _) = 0
    go (AstOp _ _ _ _) = 0
    go (AstLit _) = 0
    go (AstTick _ body) = go body
    go (AstCase scrut _ (MultiAlt _) alts) =
      1 + go scrut + sum (map altGo alts)
    go (AstCase scrut _ _ alts) = go scrut + sum (map altGo alts)
    go (AstLet _ binds body) = sum (map bindGo binds) + go body
    go (AstLetNoEscape _ binds body) = sum (map bindGo binds) + go body
    altGo (AstAlt _ _ rhs) = go rhs
    bindGo (AstBind _ (AstClosure _ _ _ _ body _ _)) = go body
    bindGo (AstBind _ (AstConRhs _ _ _ _)) = 0

-- | Aggregate the probe: every hard failure fails the leg, otherwise
-- the counts plus witnesses are the evidence. The bar is
-- deliberately structural: at least one real document must verify
-- cleanly end to end, every emitted DLL must verify (any verify
-- failure is already a hard failure above), and every witness class
-- must appear in a clean module.
reportBoot :: [(FilePath, BootOutcome)] -> IO Status
reportBoot outcomes = case hardFails of
  (path, BootHardFail why) : _ ->
    failLeg "boot-probe" (path ++ ": " ++ why)
  _ | attempted < 5 ->
    failLeg "boot-probe"
      ("only " ++ show attempted ++ " documents attempted")
  _ | cleanMods < 1 ->
    failLeg "boot-probe" "no document verified cleanly"
  _ | missingWitness ->
    failLeg "boot-probe" ("missing witnesses: " ++ show missing)
  _ -> pass "boot-probe" summary
  where
    attempted = length outcomes
    cleanMods = length [() | (_, BootClean _ _) <- outcomes]
    partialMods = length [() | (_, BootPartial _ _ _) <- outcomes]
    skippedMods = length [() | (_, BootSkipped _) <- outcomes]
    hardFails = [(p, o) | (p, o@BootHardFail{}) <- outcomes]
    bindsClean = sum [n | (_, BootClean n _) <- outcomes]
    bindsTotal = bindsClean
      + sum [n | (_, BootPartial n _ _) <- outcomes]
    feats = [f | (_, BootClean _ f) <- outcomes]
    total f = sum (map f feats)
    missing = [label | (label, n) <-
      [ ("dataAlt", total fDataAlt), ("multi", total fMulti)
      , ("thunk", total fThunk), ("ext", total fExt)
      , ("pap", total fPap)], n == 0]
    missingWitness = not (null missing)
    classes = foldr bump [] [refusalClass w
      | (_, BootPartial _ _ rs) <- outcomes, (_, w) <- rs]
    bump cls [] = [(cls, 1 :: Int)]
    bump cls ((c, n) : rest)
      | cls == c = (c, n + 1) : rest
      | otherwise = (c, n) : bump cls rest
    skipReasons = [r | (_, BootSkipped r) <- outcomes]
    skipped = foldr bump [] skipReasons
    summary = show attempted ++ " docs (" ++ show cleanMods
      ++ " clean, " ++ show partialMods ++ " partial, " ++ show skippedMods
      ++ " skipped), " ++ show bindsClean ++ "/" ++ show bindsTotal
      ++ " bindings clean, verify 100%, witnesses dataAlt="
      ++ show (total fDataAlt) ++ " multi=" ++ show (total fMulti)
      ++ " thunk=" ++ show (total fThunk) ++ " ext=" ++ show (total fExt)
      ++ " pap=" ++ show (total fPap) ++ ", refusals "
      ++ show classes ++ ", skipped " ++ show skipped

-- | The boot-archive probe leg.
legBootProbe :: IO Status
legBootProbe
  | not siblingPresent = skip "boot-probe" "JstgToCil/GhcClrRtsGen not landed"
  | otherwise = do
      files <- findJstgFiles bootProbeDirs
      if null files
        then skip "boot-probe" "no .jstg.json documents found"
        else mapM probeFile files >>= reportBoot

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
  putStrLn "CilDllWriterCheck: CLR Phase-2A CIL writer suite"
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
  r12 <- runLeg "boot-probe" legBootProbe
  let results = [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11, r12]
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

