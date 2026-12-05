{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification suite for the CLR Phase-2B CIL writer.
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
-- * @rts-phase2b@: the Phase-2B RTS surface (@BigNat@\/@TVar@\/
--   @StmTxn@\/@HsWeak@\/exception-revert helpers), the ARM64
--   @volatile.@ barrier audit over the verified bytes (plus a
--   stripped negative plant proving the audit fires), and
--   RTS-owned finalizer scheduling.
-- * @phase2b-kernels@: end-to-end @JSTG -> JstgToCil -> CilDllWriter
--   -> PeCliVerifier -> CilSimOracle@ checks for BigNat arithmetic,
--   @TVar@\/@atomically@ commit and @catchRetry#@ rollback,
--   @mkWeak#@\/@deRefWeak#@\/@finalizeWeak#@, and masked @throwTo#@
--   delivery plus synchronous @raise#@ through the BLACKHOLE revert.
-- * @boot-207-dll@ (@--boot DIR@, @--require-boot@): all pinned
--   boot-archive @.jstg.json@ modules parse under
--   'bootArchiveAstEnvelope' (@0@ failures, @0@ skips), lower jointly
--   into @GhcClr.Boot@ with an empty refusal list, and verify plus
--   re-emit byte-identically (exactly 207 modules under
--   @--require-boot@).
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
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (when)
import Data.List (isInfixOf, isSuffixOf, nub, sort)
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , getDirectoryContents
  , getTemporaryDirectory
  , removeFile
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hClose, hSetBuffering, openTempFile, stderr, stdout)
import System.Timeout (timeout)
import qualified Data.Map.Strict as Map
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified System.Process as Process
import CilAst
  ( CilAssembly (..)
  , CilField (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , CallSite (..)
  , CilInstr (..)
  , ElemKind (..)
  , FieldRefSite (..)
  , Label (..)
  , sysObject
  , sysVolatile
  , version0000
  )
import CilBlobSig
  ( TypeRefResolver
  , TypeRefUnresolver
  , decodeTypeSig
  , encodeTypeSig
  )
import CilDllWriter (writeDll, writeRuntimeConfig)
import PeCliVerifier
  ( CliHeaderInfo (..)
  , DllSummary (..)
  , SectionInfo (..)
  , StreamInfo (..)
  , auditVolatileBarriers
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
  , AstExternal (..)
  , AstIdent (..)
  , AstItem (..)
  , AstLiteral (..)
  , AstOperation (..)
  , AstRep (..)
  , AstRhs (..)
  , AstTycon (..)
  , Entity (..)
  , bootArchiveAstEnvelope
  , readAstDoc
  , readAstDocWithEnvelope
  )

#ifdef NO_SIBLING
-- | Fallback stubs when the sibling lowerer has not landed: every
-- sibling-dependent leg detects 'siblingPresent' and reports @SKIP@
-- instead of failing. These stubs never produce a @PASS@.
lowerDoc :: AstDoc -> Either String CilAssembly
lowerDoc _ = Left "JstgToCil has not landed in this worktree (NO_SIBLING fallback)"
lowerDocWithName :: String -> AstDoc -> Either String CilAssembly
lowerDocWithName _ _ = Left "JstgToCil has not landed in this worktree (NO_SIBLING fallback)"
lowerBootAssembly :: String -> [AstDoc] -> Either String (CilAssembly, [(String, String)])
lowerBootAssembly _ _ = Left "JstgToCil has not landed in this worktree (NO_SIBLING fallback)"
maxClrDirectDepth :: Int
maxClrDirectDepth = 512
rtsAssemblyName :: String
rtsAssemblyName = "GhcClr.Rts"
rtsTypeDefs :: [CilTypeDef]
rtsTypeDefs = []
siblingPresent :: Bool
siblingPresent = False
#else
import JstgToCil
  ( lowerBootAssembly
  , lowerDoc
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

-- ---------------------------------------------------------------------------
-- Command line: @--boot DIR@ (repeatable) plus @--require-boot@
-- ---------------------------------------------------------------------------

-- | Boot-corpus configuration. @cfgBootDirs@ names boot-archive
-- directories explicitly (repeatable @--boot@); empty means
-- auto-discovery. @cfgRequireBoot@ turns a missing corpus from a
-- clean skip into a hard failure (used on builders where the pinned
-- @207/207@ corpus must be present).
data BootCfg = BootCfg
  { cfgBootDirs :: [FilePath]
  , cfgRequireBoot :: Bool
  } deriving (Eq, Show)

-- | Parse @--boot DIR@ (repeatable) and @--require-boot@. Anything
-- else (other than the @+RTS@ block the runtime strips before
-- 'getArgs') is a loud usage error, so typos can never silently
-- weaken the run.
parseArgs :: [String] -> Either String BootCfg
parseArgs = go (BootCfg [] False)
  where
    go :: BootCfg -> [String] -> Either String BootCfg
    go cfg [] = Right cfg
    go cfg ("--require-boot" : rest) =
      go (cfg { cfgRequireBoot = True }) rest
    go cfg ("--boot" : dir : rest) =
      go (cfg { cfgBootDirs = cfgBootDirs cfg ++ [dir] }) rest
    go _ (unknown : _) = Left ("unknown argument: " ++ unknown
      ++ " (want --boot DIR and/or --require-boot)")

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

-- ---------------------------------------------------------------------------
-- Phase-2B kernels: BigNat, STM, Weak, throwTo\/raise
-- ---------------------------------------------------------------------------
--
-- Every kernel is hand-built canonical JSTG over the same producer
-- contract as above, plus the null-state convention for stateful
-- primops: a trailing 'NullAddrLiteral' pairs the direct payload with
-- the null state lane into a 'ValueTuple2', destructured with
-- 'multiCase' into a state binder plus the payload binder(s).
-- Carrier-valued primops ('bigNatQuotRemWord#') already return a
-- value pair, so their lanes bind directly with no state lane.
--
-- Higher-order stateful combinators ('atomically#', 'catch#',
-- 'catchRetry#', 'maskAsyncExceptions#') take action functions as
-- 'AstVar' arguments. Actions that need a TVar are let-bound locals
-- closing over it (the lowerer lambda-lifts them: free-variable
-- slots first, then the declared state parameter). A raising action
-- omits the null state on 'raise#' so the 'HsExn' carrier propagates
-- unwrapped to the 'catch#' unwinder; every other stateful primop
-- keeps the null state and returns a pair.

-- | Phase-2B kernel names (kept separate from the Day-1\/2A eleven:
-- these need the native RTS dispatch in 'CilSimOracle').
phase2bKernelNames :: [String]
phase2bKernelNames =
  [ "bignatArith", "bignatShow", "stmCommit", "stmRetry"
  , "weakAlive", "maskThrowCatch", "syncRaiseCatch"
  ]

-- | Exact Phase-2B answers, computed by plain Haskell in this module
-- (independent of the oracle under test): 'bignatArithRef' is the
-- closed-form sum below, 'bignatShowRef' the decimal expansion of
-- @2^100 + 12345@, and the STM\/Weak\/exception kernels are small
-- integers whose values discriminate commit-vs-initial,
-- rollback-vs-write, alive-vs-dead, and delivered-vs-missing.
phase2bExpected :: [(String, OracleValue)]
phase2bExpected =
  [ ("bignatArith", VInt bignatArithRef)
  , ("bignatShow", VStr bignatShowRef)
  , ("stmCommit", VInt 80)
  , ("stmRetry", VInt 8)
  , ("weakAlive", VInt 1)
  , ("maskThrowCatch", VInt 77)
  , ("syncRaiseCatch", VInt 55)
  ]

-- | Reference for 'bignatArith': @B = 10^12@ built as a carrier,
-- @P = B^3 mod 1000000007@, @G = gcd B 123456@, @(Q, R) = B quotRem
-- 999983@, @S = 10^6 * 2^20@; the kernel observes
-- @P + G + Q + R + S@ entirely through carrier operations plus
-- truncating conversions of in-range values.
bignatArithRef :: Integer
bignatArithRef = p + g + q + r + s
  where
    b = 1000000 * 1000000
    p = powModRef 3 b 1000000007
    g = gcd b 123456
    (q, r) = b `quotRem` 999983
    s = 1000000 * 2 ^ (20 :: Int)

-- | Binary modular exponentiation (reference side of
-- @bigNatPowModWord#@).
powModRef :: Integer -> Integer -> Integer -> Integer
powModRef e b m
  | e == 0 = 1 `mod` m
  | even e = powModRef (e `div` 2) ((b * b) `mod` m) m
  | otherwise = (b * powModRef (e - 1) b m) `mod` m

-- | Reference for 'bignatShow': the decimal expansion of
-- @2^100 + 12345@.
bignatShowRef :: String
bignatShowRef = show ((2 :: Integer) ^ (100 :: Int) + 12345)

-- | @bignatArith@: carrier arithmetic over @B = 10^12@
-- (@10^6 * 10^6@): @B^3 mod 1000000007@, @gcd B 123456@,
-- @B quotRem 999983@, and @10^6 << 20@, summed through truncating
-- conversions. The intermediate @B^3 = 10^36@ never fits @int64@:
-- only the carrier path computes it exactly.
bignatArithBinds :: [AstBind]
bignatArithBinds = [AstBind (topBinder "bignatArith") bignatArithRhs]

bignatArithRhs :: AstRhs
bignatArithRhs =
  AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
  where
    body = multiCase
      (primOpR "integerFromWord#" [intArg 1000000, nullState] ["lifted"])
      "st" 500 [stateBinder "s0" 501, objBinder "a" 502]
      (multiCase
        (primOpR "bigNatMulWord#"
          [AstVar (lIdent "a" 502), intArg 1000000, nullState] ["lifted"])
        "st" 503 [stateBinder "s1" 504, objBinder "b" 505]
        (multiCase
          (primOpR "bigNatPowModWord#"
            [ AstVar (lIdent "b" 505), intArg 3, intArg 1000000007
            , nullState] ["lifted"])
          "st" 506 [stateBinder "s2" 507, objBinder "p" 508]
          (multiCase
            (primOpR "integerToInt64#"
              [AstVar (lIdent "p" 508), nullState] ["lifted"])
            "st" 509 [stateBinder "s3" 510, intBinder "d" 511]
            (multiCase
              (primOpR "bigNatGcdWord#"
                [AstVar (lIdent "b" 505), intArg 123456, nullState]
                ["lifted"])
              "st" 512 [stateBinder "s4" 513, objBinder "g0" 514]
              (multiCase
                (primOpR "integerToInt64#"
                  [AstVar (lIdent "g0" 514), nullState] ["lifted"])
                "st" 515 [stateBinder "s5" 516, intBinder "e" 517]
                (multiCase
                  (primOpR "bigNatQuotRemWord#"
                    [AstVar (lIdent "b" 505), intArg 999983, nullState]
                    ["lifted"])
                  "st" 518 [objBinder "q0" 519, intBinder "r" 520]
                  (multiCase
                    (primOpR "integerToInt64#"
                      [AstVar (lIdent "q0" 519), nullState] ["lifted"])
                    "st" 521 [stateBinder "s6" 522, intBinder "f" 523]
                    (multiCase
                      (primOpR "bigNatShiftL#"
                        [AstVar (lIdent "a" 502), intArg 20, nullState]
                        ["lifted"])
                      "st" 524 [stateBinder "s7" 525, objBinder "s0c" 526]
                      (multiCase
                        (primOpR "integerToInt64#"
                          [AstVar (lIdent "s0c" 526), nullState]
                          ["lifted"])
                        "st" 527 [stateBinder "s8" 528, intBinder "s" 529]
                        (AstLet False
                          [ intLet "t1" 530 [lIdent "d" 511, lIdent "e" 517]
                              (primOp "+#"
                                [ AstVar (lIdent "d" 511)
                                , AstVar (lIdent "e" 517)])
                          , intLet "t2" 531 [lIdent "t1" 530, lIdent "f" 523]
                              (primOp "+#"
                                [ AstVar (lIdent "t1" 530)
                                , AstVar (lIdent "f" 523)])
                          , intLet "t3" 532 [lIdent "t2" 531, lIdent "r" 520]
                              (primOp "+#"
                                [ AstVar (lIdent "t2" 531)
                                , AstVar (lIdent "r" 520)])
                          ]
                          (primOp "+#"
                            [ AstVar (lIdent "t3" 532)
                            , AstVar (lIdent "s" 529)])))))))))))

-- | @bignatShow@: @2^100 + 12345@ shown decimally. The string
-- payload rides an object lane and returns directly (a variable use
-- in expression position needs no @+#@ identity).
bignatShowBinds :: [AstBind]
bignatShowBinds = [AstBind (topBinder "bignatShow") bignatShowRhs]

bignatShowRhs :: AstRhs
bignatShowRhs =
  AstClosure "reentrant" "current" [] [] body (Just [AstRep "lifted"]) Nothing
  where
    body = multiCase
      (primOpR "integerFromWord#" [intArg 1, nullState] ["lifted"])
      "st" 600 [stateBinder "s0" 601, objBinder "a" 602]
      (multiCase
        (primOpR "bigNatShiftL#"
          [AstVar (lIdent "a" 602), intArg 100, nullState] ["lifted"])
        "st" 603 [stateBinder "s1" 604, objBinder "t" 605]
        (multiCase
          (primOpR "bigNatAddWord#"
            [AstVar (lIdent "t" 605), intArg 12345, nullState] ["lifted"])
          "st" 606 [stateBinder "s2" 607, objBinder "u" 608]
          (multiCase
            (primOpR "clrBigNatShow#"
              [AstVar (lIdent "u" 608), nullState] ["lifted"])
            "st" 609 [stateBinder "s3" 610, objBinder "str" 611]
            (varE (lIdent "str" 611)))))

-- | @stmCommit@: @newTVar#@, then @atomically#@ an action that writes
-- @40@ and reads it back (read-your-writes inside the transaction),
-- then @readTVarIO#@ after commit. @40 + 40 = 80@ proves the commit
-- flushed the tentative write; a lost commit (or a blind read) lands
-- on @40@ instead.
stmCommitBinds :: [AstBind]
stmCommitBinds = [AstBind (topBinder "stmCommit") stmCommitRhs]

stmCommitRhs :: AstRhs
stmCommitRhs =
  AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
  where
    tv = lIdent "tv" 700
    act = lIdent "act" 701
    body = multiCase
      (primOpR "newTVar#" [intArg 0, nullState] ["lifted"])
      "st" 702 [stateBinder "s0" 703, objBinder "tv" 700]
      (AstLet False [actBind] (multiCase
        (primOpR "atomically#" [AstVar act, nullState] ["lifted"])
        "st" 712 [stateBinder "s2" 713, intBinder "r" 714]
        (multiCase
          (primOpR "readTVarIO#" [AstVar tv, nullState] ["lifted"])
          "st" 715 [stateBinder "s3" 716, intBinder "w" 717]
          (primOp "+#"
            [AstVar (lIdent "r" 714), AstVar (lIdent "w" 717)]))))
    actBind = AstBind (AstBinder act [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" [tv] [stateBinder "s" 705]
        actBody (Just [AstRep "lifted"]) Nothing)
    actBody = multiCase
      (primOpR "writeTVar#"
        [AstVar tv, intArg 40, nullState] ["lifted"])
      "st" 706 [stateBinder "s4" 707, objBinder "u" 708]
      (multiCase
        (primOpR "readTVar#"
          [AstVar tv, nullState] ["lifted"])
        "st" 709 [stateBinder "s5" 710, intBinder "v" 711]
        (conExpr "(#,#)"
          [AstLitArg NullAddrLiteral, AstVar (lIdent "v" 711)]))

-- | @stmRetry@: write @99@ then 'retry#' inside @catchRetry#@; the
-- alternative answers @7@. @7 + 1 = 8@ proves the discard rolled the
-- tentative write back (the post-handler read still sees the initial
-- @1@); a leaked write would land on @106@.
stmRetryBinds :: [AstBind]
stmRetryBinds = [AstBind (topBinder "stmRetry") stmRetryRhs]

stmRetryRhs :: AstRhs
stmRetryRhs =
  AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
  where
    tv = lIdent "tv" 800
    m1 = lIdent "m1" 801
    m2 = lIdent "m2" 802
    body = multiCase
      (primOpR "newTVar#" [intArg 1, nullState] ["lifted"])
      "st" 803 [stateBinder "s0" 804, objBinder "tv" 800]
      (AstLet False [m1Bind, m2Bind] (multiCase
        (primOpR "catchRetry#"
          [AstVar m1, AstVar m2, nullState] ["lifted"])
        "st" 812 [stateBinder "s2" 813, intBinder "r" 814]
        (multiCase
          (primOpR "readTVarIO#" [AstVar tv, nullState] ["lifted"])
          "st" 815 [stateBinder "s3" 816, intBinder "w" 817]
          (primOp "+#"
            [AstVar (lIdent "r" 814), AstVar (lIdent "w" 817)]))))
    m1Bind = AstBind (AstBinder m1 [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" [tv] [stateBinder "s" 805]
        m1Body (Just [AstRep "lifted"]) Nothing)
    m1Body = multiCase
      (primOpR "writeTVar#" [AstVar tv, intArg 99, nullState] ["lifted"])
      "st" 806 [stateBinder "s4" 807, objBinder "u" 808]
      (primOpR "retry#" [] ["lifted"])
    m2Bind = AstBind (AstBinder m2 [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" [] [stateBinder "s" 809]
        m2Body (Just [AstRep "lifted"]) Nothing)
    m2Body = AstLet False
      [AstBind (intBinder "seven" 810)
        (AstClosure "reentrant" "dont-care" [] [] (intExpr 7)
          Nothing Nothing)]
      (conExpr "(#,#)"
        [AstLitArg NullAddrLiteral, AstVar (lIdent "seven" 810)])

-- | @weakAlive@: 'mkWeak#' over @11@\/@22@ with finalizer @33@,
-- 'deRefWeak#' (alive, so the target projects), 'finalizeWeak#' (the
-- RTS-owned kill, never a CLR finalizer thread), then 'deRefWeak#'
-- again (dead, so null projects). @1 + 0 = 1@.
weakAliveBinds :: [AstBind]
weakAliveBinds = [AstBind (topBinder "weakAlive") weakAliveRhs]

weakAliveRhs :: AstRhs
weakAliveRhs =
  AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
  where
    body = multiCase
      (primOpR "mkWeak#"
        [intArg 11, intArg 22, intArg 33, nullState] ["lifted"])
      "st" 900 [stateBinder "s0" 901, objBinder "wk" 902]
      (multiCase
        (primOpR "deRefWeak#"
          [AstVar (lIdent "wk" 902), nullState] ["lifted"])
        "st" 903 [objBinder "t" 904, intBinder "alive" 905]
        (multiCase
          (primOpR "finalizeWeak#"
            [AstVar (lIdent "wk" 902), nullState] ["lifted"])
          "st" 906 [stateBinder "s1" 907, objBinder "u" 908]
          (multiCase
            (primOpR "deRefWeak#"
              [AstVar (lIdent "wk" 902), nullState] ["lifted"])
            "st" 909 [objBinder "t2" 910, intBinder "alive2" 911]
            (primOp "+#"
              [ AstVar (lIdent "alive" 905)
              , AstVar (lIdent "alive2" 911)]))))

-- | @maskThrowCatch@: 'maskAsyncExceptions#' around an action that
-- 'throwTo#'s @77@ to its own thread, then 'catch#' unwraps the
-- surfaced carrier. @77@ proves the masked delivery surfaced at the
-- safe point and the handler observed the payload.
maskThrowCatchBinds :: [AstBind]
maskThrowCatchBinds =
  [AstBind (topBinder "maskThrowCatch") maskThrowCatchRhs]

maskThrowCatchRhs :: AstRhs
maskThrowCatchRhs =
  AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
  where
    thrower = lIdent "thrower" 1000
    actC = lIdent "actC" 1001
    hdl = lIdent "hdl" 1002
    body = AstLet False [throwerBind, actCBind, hdlBind] (multiCase
      (primOpR "catch#" [AstVar actC, AstVar hdl, nullState] ["lifted"])
      "st" 1012 [stateBinder "s1" 1013, intBinder "v" 1014]
      (primOp "+#" [AstVar (lIdent "v" 1014), intArg 0]))
    throwerBind = AstBind (AstBinder thrower [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" [] [stateBinder "s" 1003]
        throwerBody (Just [AstRep "lifted"]) Nothing)
    throwerBody = multiCase
      (primOpR "myThreadId#" [nullState] ["lifted"])
      "st" 1004 [stateBinder "s2" 1005, objBinder "tid" 1006]
      (multiCase
        (primOpR "throwTo#"
          [AstVar (lIdent "tid" 1006), intArg 77, nullState] ["lifted"])
        "st" 1007 [stateBinder "s3" 1008, objBinder "u" 1009]
        (AstLet False
          [AstBind (intBinder "z" 1010)
            (AstClosure "reentrant" "dont-care" [] [] (intExpr 0)
              Nothing Nothing)]
          (conExpr "(#,#)"
            [AstLitArg NullAddrLiteral, AstVar (lIdent "z" 1010)])))
    actCBind = AstBind (AstBinder actC [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" [thrower]
        [stateBinder "s" 1011]
        actCBody (Just [AstRep "lifted"]) Nothing)
    actCBody = multiCase
      (primOpR "maskAsyncExceptions#" [AstVar thrower, nullState]
        ["lifted"])
      "st" 1015 [stateBinder "s4" 1016, objBinder "r0" 1017]
      (conExpr "(#,#)"
        [AstLitArg NullAddrLiteral, AstVar (lIdent "r0" 1017)])
    hdlBind = AstBind (AstBinder hdl [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" []
        [objBinder "e" 1018, stateBinder "s" 1019]
        (conExpr "(#,#)"
          [AstLitArg NullAddrLiteral, AstVar (lIdent "e" 1018)])
        (Just [AstRep "lifted"]) Nothing)

-- | @syncRaiseCatch@: 'catch#' around an action that 'raise#'s @55@
-- with no null state, so the 'HsExn' carrier propagates unwrapped to
-- the unwinder (a wrapped pair would read as a pure value). The
-- raise path reverts the current update frame through
-- 'UpdateRevertCurrent' before minting the carrier. @55@ proves the
-- handler observed the payload.
syncRaiseCatchBinds :: [AstBind]
syncRaiseCatchBinds =
  [AstBind (topBinder "syncRaiseCatch") syncRaiseCatchRhs]

syncRaiseCatchRhs :: AstRhs
syncRaiseCatchRhs =
  AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
  where
    actR = lIdent "actR" 1100
    hdlR = lIdent "hdlR" 1101
    body = AstLet False [actRBind, hdlRBind] (multiCase
      (primOpR "catch#" [AstVar actR, AstVar hdlR, nullState] ["lifted"])
      "st" 1110 [stateBinder "s1" 1111, intBinder "v" 1112]
      (primOp "+#" [AstVar (lIdent "v" 1112), intArg 0]))
    actRBind = AstBind (AstBinder actR [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" [] [stateBinder "s" 1102]
        (primOpR "raise#" [intArg 55] ["lifted"])
        (Just [AstRep "lifted"]) Nothing)
    hdlRBind = AstBind (AstBinder hdlR [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" []
        [objBinder "e" 1103, stateBinder "s" 1104]
        (conExpr "(#,#)"
          [AstLitArg NullAddrLiteral, AstVar (lIdent "e" 1103)])
        (Just [AstRep "lifted"]) Nothing)

-- | One doc per Phase-2B kernel. The unboxed-tuple table admits the
-- @(state, payload)@ pairs; no algebraic tables are needed.
phase2bKernelDocs :: [(String, AstDoc)]
phase2bKernelDocs =
  [(k, phase2bKernelDoc k) | k <- phase2bKernelNames]

phase2bKernelDoc :: String -> AstDoc
phase2bKernelDoc name = AstDoc
  "2.2-draft" "clr-kernels" "Kernels" []
  [AstBindGroup False (phase2bKernelBinds name)]
  [tupDecl "(#,#)"] [] []

-- | All top-level bindings for one Phase-2B kernel.
phase2bKernelBinds :: String -> [AstBind]
phase2bKernelBinds name = case name of
  "bignatArith" -> bignatArithBinds
  "bignatShow" -> bignatShowBinds
  "stmCommit" -> stmCommitBinds
  "stmRetry" -> stmRetryBinds
  "weakAlive" -> weakAliveBinds
  "maskThrowCatch" -> maskThrowCatchBinds
  "syncRaiseCatch" -> syncRaiseCatchBinds
  _ -> []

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
  name ret params True True False True [] Nothing body Nothing False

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
-- @.ctor@, exercising the oracle object heap), NullEq
-- (ldnull + reference ceq), and ArrSum (@int32[4]@ round-trip through
-- the complete typed @ldelem.*@\/@stelem.*@ families plus @ldlen@).
selfTestAsm :: CilAssembly
selfTestAsm = CilAssembly "OracleSelfTest" version0000 [td, boxDef] Nothing
  where
    td = CilTypeDef "OracleSelfTest" "SelfTest" True False False sysObject
      [] [mConst, mAdd, mMax, mDown, mHello, mBoxed, mNullEq, mArrSum]
    boxDef = CilTypeDef "OracleSelfTest" "Box" True True False sysObject
      [CilField "v" TInt32 False True False]
      [CilMethod ".ctor" TVoid [("v", TInt32)] False True False
        True [] Nothing
        [ILdArg 0, ICall objBase, ILdArg 0, ILdArg 1, IStFld boxFld, IRet]
        Nothing False]
    mBoxed = plainMethod "Boxed42" TInt32 []
      [ILdcI4 42, INewObj boxCtor, IIsInst boxCls, ICastClass boxCls,
        ILdFld boxFld, IRet]
      where
        boxCls = TClass boxRef
    mNullEq = plainMethod "NullEq" TInt32 []
      [ILdNull, ILdNull, ICeq, IRet]
    mArrSum = CilMethod "ArrSum" TInt32 [] True True False True
      [CilLocal (TSzArray TInt32) False] Nothing
      [ ILdcI4 4, INewArr TInt32, IStLoc 0
      , ILdLoc 0, ILdcI4 0, ILdcI4 10, IStElem ElemI4
      , ILdLoc 0, ILdcI4 1, ILdcI4 20, IStElem ElemI4
      , ILdLoc 0, ILdcI4 2, ILdcI4 30, IStElem ElemI4
      , ILdLoc 0, ILdcI4 3, ILdcI4 40, IStElem ElemI4
      , ILdLoc 0, ILdcI4 0, ILdElem ElemI4
      , ILdLoc 0, ILdcI4 2, ILdElem ElemI4, IAdd
      , ILdLoc 0, ILdLen, IAdd, IRet
      ] Nothing False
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
  , ("ArrSum", [], VInt 44)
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
      "Const42=42 Add2=42 Max2=23/23 DownSum(100)=5050 hello=VStr hello Boxed42=42 NullEq=1 ArrSum=44"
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

-- | ELEMENT_TYPE codes per ECMA-335 II.23.1.16: @OBJECT@ is 0x1C and
-- @SZARRAY@ is 0x1D (a stale writer table once emitted 0x1B\/0x1C,
-- which CoreCLR 10 loads but 'verifyDll' rejects). Pins the exact
-- bytes plus the decode round trip.
legElementTypes :: IO Status
legElementTypes =
  let resolve :: TypeRefResolver
      resolve _ = Left "element-type-codes: no TypeRefs in this leg"
      unresolve :: TypeRefUnresolver
      unresolve _ = Left "element-type-codes: no TypeDefs in this leg"
  in case ( encodeTypeSig resolve TObject
          , encodeTypeSig resolve (TSzArray TInt32)
          ) of
    (Right [0x1C], Right [0x1D, 0x08]) ->
      case ( decodeTypeSig unresolve [0x1C]
           , decodeTypeSig unresolve [0x1D, 0x08]
           ) of
        (Right (TObject, []), Right (TSzArray TInt32, [])) ->
          pass "element-type-codes"
            "OBJECT=[0x1C] SZARRAY(int32)=[0x1D,0x08] round trip"
        (gotObject, gotArray) ->
          failLeg "element-type-codes"
            ("decode mismatch: " ++ show (gotObject, gotArray))
    (gotObject, gotArray) ->
      failLeg "element-type-codes"
        ("encode mismatch: " ++ show (gotObject, gotArray))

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
  | maxClrDirectDepth /= 512 = failLeg "rts-assembly"
      ("maxClrDirectDepth is " ++ show maxClrDirectDepth ++ " (want 512)")
  | otherwise = case writeDll rtsAsm of
      Left why -> failLeg "rts-assembly" ("writeDll refused RTS: " ++ why)
      Right dll -> case verifyDll dll of
        Left why -> failLeg "rts-assembly" ("verifyDll refused RTS: " ++ why)
        Right ds -> pass "rts-assembly"
          ("name GhcClr.Rts, " ++ show (length rtsTypeDefs)
            ++ " type defs, MethodDef rows "
            ++ show (countRows "MethodDef" ds)
            ++ ", maxClrDirectDepth 512")
  where
    rtsAsm = CilAssembly rtsAssemblyName version0000 rtsTypeDefs Nothing

-- | Look up a metadata table row count by table name.
countRows :: String -> DllSummary -> Int
countRows name ds = case lookup name (dsTableRowCounts ds) of
  Just n -> n
  Nothing -> 0

-- | RTS Phase-2B surface: every Phase-2B type the lowerer targets,
-- with the exact method set the kernels link against.
rtsTypeWants :: [String]
rtsTypeWants =
  [ "GhcBigNat", "GhcTVar", "StmTxn", "HsWeak", "HsExn"
  , "CatchFrame", "MaskFrame", "UpdateFrame", "Thunk"
  , "GhcMutVar", "GhcMVar", "ConTmcR2", "GhcAddr"
  ]

-- | Method names wanted per RTS type (constructors included):
-- the full Phase-2B link surface, including the eight carrier
-- operations, @StmTxnCurrent@, and the @DeRefPair@ real body that
-- seal the 'JstgToCil' call-site coupling.
rtsMethodWants :: [(String, [String])]
rtsMethodWants =
  [ ("GhcBigNat",
      [ ".ctor", "BigNatFromInt64", "BigNatParse", "BigNatAdd"
      , "BigNatSub", "BigNatMul", "BigNatQuot", "BigNatRem"
      , "BigNatGcd", "BigNatPowMod", "BigNatCmp", "BigNatShow"
      , "BigNatToInt64", "BigNatQuotRem", "BigNatDivMod"
      , "BigNatShiftL", "BigNatShiftR", "BigNatAnd", "BigNatOr"
      , "BigNatXor", "BigNatToDouble"
      ])
  , ("GhcTVar",
      [".ctor", "StmTVarNew", "StmTVarRead", "StmTVarReadGlobal"
      , "StmTVarWrite"])
  , ("StmTxn",
      [ ".ctor", "StmTxnNew", "StmTxnBegin", "StmTxnCommit"
      , "StmTxnDiscard", "StmTxnEnd", "StmTxnRetry", "StmTxnCurrent"
      ])
  , ("HsWeak", [".ctor", "DeRefPair", "DeRef", "Die"])
  , ("HsExn",
      [".ctor", "HsExnNew", "HsExnIsExn", "HsExnTagOf"
      , "HsExnPayloadOf"])
  , ("CatchFrame", [".ctor", "CatchPush", "CatchPop"])
  , ("MaskFrame",
      [".ctor", "MaskDepth", "MaskPush", "MaskPop", "MaskEnqueue"])
  , ("UpdateFrame",
      [".ctor", "UpdatePush", "UpdatePop", "UpdateRevertCurrent"])
  , ("Thunk",
      [ ".ctor", "Evaluate", "Publish", "EnterBlackhole"
      , "RevertBlackhole", "StateOf", "IsBlackhole"
      ])
  ]

-- | @volatile.@ (ARM64 @0xFE 0x13@) minima per shared-publication
-- site, counted over the verified DLL bytes: @ConTmcR2@ tail stores
-- and acquire-loads, @Thunk@ BLACKHOLE protocol transitions,
-- @GhcMutVar@\/@GhcMVar@ cell publication, @HsWeak@
-- (@DependentHandle@-shaped: key plus target plus explicit liveness)
-- publication and liveness checks, and @GhcAddr@ lane publication.
-- @Thunk.Publish@ is intentionally absent: it publishes through a
-- @Volatile.Write@ call (asserted at the AST level below), not a
-- prefix. @TVar@\/@StmTxn@ publish through the oracle's transaction
-- log (no CIL store exists to prefix); their surface is asserted by
-- 'rtsMethodWants' plus the commit\/rollback kernels.
volatileWants :: [(String, String, Int)]
volatileWants =
  [ ("GhcClr.Rts.ConTmcR2", "UpdateTail", 1)
  , ("GhcClr.Rts.ConTmcR2", "SetTail", 1)
  , ("GhcClr.Rts.ConTmcR2", "GetR1Vol", 1)
  , ("GhcClr.Rts.Thunk", "EnterBlackhole", 1)
  , ("GhcClr.Rts.Thunk", "RevertBlackhole", 1)
  , ("GhcClr.Rts.Thunk", "StateOf", 1)
  , ("GhcClr.Rts.Thunk", "IsBlackhole", 1)
  , ("GhcClr.Rts.GhcMutVar", ".ctor", 1)
  , ("GhcClr.Rts.GhcMutVar", "Read", 1)
  , ("GhcClr.Rts.GhcMutVar", "Write", 1)
  , ("GhcClr.Rts.GhcMutVar", "Swap", 2)
  , ("GhcClr.Rts.GhcMVar", ".ctor", 2)
  , ("GhcClr.Rts.GhcMVar", "Put", 2)
  , ("GhcClr.Rts.GhcMVar", "Peek", 1)
  , ("GhcClr.Rts.GhcMVar", "TryPut", 3)
  , ("GhcClr.Rts.GhcMVar", "IsEmpty", 1)
  , ("GhcClr.Rts.GhcMVar", "Take", 4)
  , ("GhcClr.Rts.GhcMVar", "TryTake", 4)
  , ("GhcClr.Rts.GhcMVar", "TryRead", 2)
  , ("GhcClr.Rts.HsWeak", ".ctor", 3)
  , ("GhcClr.Rts.HsWeak", "DeRefPair", 3)
  , ("GhcClr.Rts.HsWeak", "DeRef", 2)
  , ("GhcClr.Rts.HsWeak", "Die", 1)
  , ("GhcClr.Rts.GhcAddr", ".ctor", 2)
  , ("GhcClr.Rts.GhcAddr", "ArrOf", 1)
  , ("GhcClr.Rts.GhcAddr", "OffOf", 1)
  ]

-- | Key sites the negative plant must surface (proves the audit is
-- not vacuous): a weak liveness check, a BLACKHOLE transition, and
-- a MutVar publication store.
volatileKeySites :: [(String, String)]
volatileKeySites =
  [ ("GhcClr.Rts.HsWeak", "DeRefPair")
  , ("GhcClr.Rts.Thunk", "EnterBlackhole")
  , ("GhcClr.Rts.GhcMutVar", "Write")
  ]

-- | Map an 'IVolatile' wrapper to its inner instruction (the
-- negative plant strips every barrier).
stripVolatileInstr :: CilInstr -> CilInstr
stripVolatileInstr (IVolatile inner) = inner
stripVolatileInstr other = other

-- | The RTS assembly with every @volatile.@ prefix stripped: still
-- verifiable CIL (the prefix is optional), but the barrier audit
-- must catch every site.
stripVolatileAssembly :: CilAssembly -> CilAssembly
stripVolatileAssembly asm =
  asm { caTypes = map stripDef (caTypes asm) }
  where
    stripDef :: CilTypeDef -> CilTypeDef
    stripDef td = td { tdMethods = map stripMet (tdMethods td) }
    stripMet :: CilMethod -> CilMethod
    stripMet m = m { metBody = map stripVolatileInstr (metBody m) }

-- | RTS Phase-2B leg: the emitted @GhcClr.Rts@ carries the BigNat\/
-- STM\/Weak\/exception-revert surface the Phase-2B kernels lower
-- against; every shared-publication site carries its ARM64
-- @volatile.@ barrier (a stripped negative plant proves the audit
-- fires); and finalizer scheduling stays RTS-owned
-- (@INV-HEAP-003@: @HsWeak@ has key\/target\/alive\/finalizer lanes,
-- no CLR finalizer thread, and @Die@-then-explicit-invocation
-- discipline).
legRtsPhase2b :: IO Status
legRtsPhase2b
  | not siblingPresent =
      skip "rts-phase2b" "JstgToCil/GhcClrRtsGen not landed"
  | rtsAssemblyName /= "GhcClr.Rts" = failLeg "rts-phase2b"
      ("rtsAssemblyName is " ++ show rtsAssemblyName)
  | not (null missingTypes) = failLeg "rts-phase2b"
      ("missing RTS types: " ++ show missingTypes)
  | not (null missingMethods) = failLeg "rts-phase2b"
      ("missing RTS methods: " ++ show missingMethods)
  | not (volatileCallOk rtsTypeDefs) = failLeg "rts-phase2b"
      "Thunk.Publish does not call Volatile.Write"
  | not (null hsWeakStaticCtors) = failLeg "rts-phase2b"
      ("HsWeak has a static initializer (CLR sticky init vs INV-RTS-003): "
        ++ show hsWeakStaticCtors)
  | otherwise = case writeDll rtsAsm of
      Left why -> failLeg "rts-phase2b" ("writeDll refused RTS: " ++ why)
      Right dll -> case verifyDll dll of
        Left why -> failLeg "rts-phase2b" ("verifyDll refused RTS: " ++ why)
        Right ds -> case auditVolatileBarriers ds volatileWants of
          misses@(_ : _) -> failLeg "rts-phase2b"
            ("missing volatile. barriers: " ++ show misses)
          [] -> case writeDll strippedAsm of
            Left why -> failLeg "rts-phase2b"
              ("writeDll refused stripped RTS: " ++ why)
            Right stripped -> case verifyDll stripped of
              Left why -> failLeg "rts-phase2b"
                ("verifyDll refused stripped RTS: " ++ why)
              Right strippedDs -> case
                auditVolatileBarriers strippedDs volatileWants of
                [] -> failLeg "rts-phase2b"
                  "negative plant: stripped RTS still passes the audit"
                caught
                  | not (all (`elem` map dropCount caught)
                      volatileKeySites) ->
                      failLeg "rts-phase2b"
                        ("negative plant missed key sites: " ++ show caught)
                  | otherwise -> pass "rts-phase2b" ("BigNat(21)/TVar(5)/"
                      ++ "StmTxn(8)/HsWeak(4)/HsExn(5)/Catch(3)/Mask(5)/"
                      ++ "Update(4)/Thunk(7) present, Publish calls "
                      ++ "Volatile.Write, HsWeak has no .cctor, "
                      ++ show (length volatileWants) ++ " volatile. sites "
                      ++ "verified, negative plant caught "
                      ++ show (length caught) ++ " sites")
  where
    rtsAsm = CilAssembly rtsAssemblyName version0000 rtsTypeDefs Nothing
    strippedAsm = stripVolatileAssembly rtsAsm
    typeNames = [tdName td | td <- rtsTypeDefs]
    missingTypes = [w | w <- rtsTypeWants, w `notElem` typeNames]
    methodNames :: String -> [String]
    methodNames ty = case [td | td <- rtsTypeDefs, tdName td == ty] of
      (td : _) -> [metName m | m <- tdMethods td]
      [] -> []
    missingMethods =
      [(ty, m) | (ty, ms) <- rtsMethodWants, m <- ms
        , m `notElem` methodNames ty]
    -- | 'Thunk.Publish' must publish through a @Volatile.Write@ call
    -- (the ARM64 @stlr@ release-store), not a bare store.
    volatileCallOk :: [CilTypeDef] -> Bool
    volatileCallOk tds = any isVolWriteCall [i
      | td <- tds, tdName td == "Thunk"
      , m <- tdMethods td, metName m == "Publish"
      , i <- metBody m]
    isVolWriteCall :: CilInstr -> Bool
    isVolWriteCall (ICall site) =
      csType site == sysVolatile && csMethod site == "Write"
    isVolWriteCall _ = False
    -- | A static initializer on @HsWeak@ would tie finalizer
    -- scheduling to CLR type-init (sticky failure); the model keeps
    -- it RTS-owned, so none may exist.
    hsWeakStaticCtors :: [String]
    hsWeakStaticCtors =
      [ metName m | td <- rtsTypeDefs, tdName td == "HsWeak"
      , m <- tdMethods td, metName m == ".cctor"]
    dropCount :: (String, String, Int, Int) -> (String, String)
    dropCount (ty, m, _, _) = (ty, m)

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

-- | Phase-2B kernels leg: end-to-end @JSTG -> JstgToCil ->
-- CilDllWriter -> PeCliVerifier -> CilSimOracle@ checks for BigNat
-- arithmetic (carrier @mul@\/@powMod@\/@gcd@\/@quotRem@\/@shift@
-- plus decimal @show@ past @int64@), @TVar@\/@atomically@
-- (@StmTxn@ commit plus @catchRetry#@ commit\/rollback),
-- @mkWeak#@\/@deRefWeak#@\/@finalizeWeak#@ (alive then dead), and
-- masked @throwTo#@ delivery plus synchronous @raise#@ through the
-- @UpdateRevertCurrent@ revert path. Each kernel lowers, emits,
-- verifies (plus @maxStackVerify@ agreement and byte-identical
-- re-emission), and evaluates to its exact 'phase2bExpected' value.
legPhase2bKernels :: IO Status
legPhase2bKernels
  | not siblingPresent =
      skip "phase2b-kernels" "JstgToCil/GhcClrRtsGen not landed"
  | otherwise = checkAll phase2bKernelDocs
  where
    checkAll :: [(String, AstDoc)] -> IO Status
    checkAll [] = pass "phase2b-kernels"
      ("bignatArith=" ++ show bignatArithRef
        ++ " bignatShow=" ++ show bignatShowRef
        ++ " stmCommit=80 stmRetry=8 weakAlive=1 maskThrowCatch=77 "
        ++ "syncRaiseCatch=55")
    checkAll ((name, doc) : rest) = case lowerDocWithName name doc of
      Left why -> failLeg "phase2b-kernels" (name ++ ": lower: " ++ why)
      Right asm ->
        let first = writeDll asm
            second = writeDll asm
        in case (first, second) of
          (Left why, _) -> failLeg "phase2b-kernels"
            (name ++ ": write: " ++ why)
          (_, Left why) -> failLeg "phase2b-kernels"
            (name ++ ": re-emit: " ++ why)
          (Right dll, Right dll2)
            | dll /= dll2 -> failLeg "phase2b-kernels"
                (name ++ ": re-emission differed")
            | otherwise -> case verifyDll dll of
                Left why -> failLeg "phase2b-kernels"
                  (name ++ ": verify: " ++ why)
                Right _ -> case maxStackVerify dll of
                  Left why -> failLeg "phase2b-kernels"
                    (name ++ ": maxstack: " ++ why)
                  Right triples
                    | not (all agree triples) -> failLeg "phase2b-kernels"
                        (name ++ ": maxstack mismatch")
                    | otherwise -> case lookup name phase2bExpected of
                        Nothing -> failLeg "phase2b-kernels"
                          ("internal: no expectation for " ++ name)
                        Just want -> case evalMethod dll name [] of
                          Left why -> failLeg "phase2b-kernels"
                            (name ++ ": eval: " ++ why)
                          Right got
                            | got == want -> checkAll rest
                            | otherwise -> failLeg "phase2b-kernels"
                                (name ++ ": got " ++ show got
                                  ++ " want " ++ show want)
    agree :: (a, Int, Int) -> Bool
    agree (_, computed, declared) = computed == declared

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
-- Foreign monotonic-clock family (INV-QUAL-007 triad)
-- ---------------------------------------------------------------------------
--
-- See Note [Foreign Clock Calls] in 'JstgToCil': the exact-shape
-- @getMonotonicNSec@ family lowers to @Stopwatch@ calls instead of
-- refusing as @unsupported foreign operation: ccall@.

-- | Zero-width void actual the pinned frontend emits for the clock call.
clockVoidArg :: AstArg
clockVoidArg = AstVar (AstIdent BindingEntity (Just "ghc-internal")
  (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing)

-- | Real-world state token spelling (accepted wherever @void#@ is).
clockStateArg :: AstArg
clockStateArg = AstVar (AstIdent BindingEntity (Just "ghc-internal")
  (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing)

-- | One synthetic doc whose body is a single foreign operation with
-- the given conv\/safety\/label\/function flag, arguments and result
-- reps (a bare-lane integer method, so no tables are needed).
clockProbeDoc :: String -> String -> String -> Bool -> [AstArg] -> [String]
  -> AstDoc
clockProbeDoc conv safety label isFunc args reps =
  AstDoc "2.2-draft" "clr-kernels" "Kernels" []
    [AstBindGroup False [AstBind binder rhs]] [] [] []
  where
    binder = AstBinder (gIdent "clockProbe") [AstRep "word64"] (Just True)
    rhs = AstClosure "reentrant" "current" [] []
      (AstOp (ForeignStatic conv safety label isFunc) args
        (map AstRep reps) Nothing)
      (Just [AstRep "word64"]) Nothing

-- | Regression: the exact pre-fix refusal shape
-- (@ccall@\/@unsafe@\/@getMonotonicNSec@, @void#@, @word64@) now
-- lowers, the emitted assembly calls @Stopwatch.GetTimestamp@
-- scaled by @get_Frequency@, and the assembly encodes to a DLL.
clockRegression :: IO (Either String ByteString)
clockRegression =
  case lowerDoc (clockProbeDoc "ccall" "unsafe" "getMonotonicNSec" True
                  [clockVoidArg] ["word64"]) of
    Left why -> return (Left ("regression: clock probe refused: " ++ why))
    Right asm ->
      let text = show asm
       in if "GetTimestamp" `isInfixOf` text
            && "get_Frequency" `isInfixOf` text
            then case writeDll asm of
              Left why ->
                return (Left ("regression: probe DLL encoding: " ++ why))
              Right dll -> return (Right dll)
            else return
              (Left "regression: probe assembly lacks Stopwatch call sites")

-- | Positive (+): every valid boundary spelling of the family lowers
-- (all three entry labels; @void#@, @realWorld#@, and empty state
-- tokens; @word64@ and @int64@ results).
clockPositiveCases :: [(String, [AstArg], [String])]
clockPositiveCases =
  [ ("getMonotonicNSec", [clockVoidArg], ["word64"])
  , ("getMonotonicNSec", [clockStateArg], ["word64"])
  , ("getMonotonicNSec", [], ["word64"])
  , ("getMonotonicNSec", [clockVoidArg], ["int64"])
  , ("clock_gettime", [clockVoidArg], ["word64"])
  , ("ghcjvm_monotonic_ns", [clockVoidArg], ["word64"])
  ]

-- | Negative (-): every out-of-contract spelling stays a loud
-- @foreign@ refusal (unknown labels, non-@ccall@ conv, @safe@
-- safety, non-function flag, payload arguments, non-integral
-- results), never a silent stub.
clockNegativeCases
  :: [(String, String, String, String, Bool, [AstArg], [String])]
clockNegativeCases =
  [ ("unknown label", "ccall", "unsafe", "getMonotonicNSecBogus", True, [clockVoidArg], ["word64"])
  , ("non-ccall conv", "capi", "unsafe", "getMonotonicNSec", True, [clockVoidArg], ["word64"])
  , ("safe safety", "ccall", "safe", "getMonotonicNSec", True, [clockVoidArg], ["word64"])
  , ("non-function", "ccall", "unsafe", "getMonotonicNSec", False, [clockVoidArg], ["word64"])
  , ("payload arg", "ccall", "unsafe", "getMonotonicNSec", True, [intArg 1], ["word64"])
  , ("non-integral result", "ccall", "unsafe", "getMonotonicNSec", True, [clockVoidArg], ["double"])
  , ("empty result", "ccall", "unsafe", "getMonotonicNSec", True, [clockVoidArg], [])
  ]

-- | The full triad leg: regression, then every positive case, then
-- every negative case, then the external @ilverify@ proof over the
-- regression DLL (SKIP when the tool is absent).
legForeignClock :: IO Status
legForeignClock
  | not siblingPresent = skip "foreign-clock" "JstgToCil not landed"
  | otherwise = do
      reg <- clockRegression
      case reg of
        Left why -> failLeg "foreign-clock" why
        Right dll -> case checkPositives clockPositiveCases of
          Left why -> failLeg "foreign-clock" why
          Right _ -> case checkNegatives clockNegativeCases of
            Left why -> failLeg "foreign-clock" why
            Right _ -> do
              proved <- probeIlverify [("clockProbe", dll)]
              case proved of
                Nothing -> skip "foreign-clock"
                  "positive+negative+regression lower; ilverify absent"
                Just True -> pass "foreign-clock"
                  "clock family lowers; ilverify accepted the probe DLL"
                Just False -> failLeg "foreign-clock"
                  "ilverify rejected the clock probe DLL (see above)"
  where
    checkPositives [] = return (Right ())
    checkPositives ((label, args, reps) : rest) =
      case lowerDoc (clockProbeDoc "ccall" "unsafe" label True args reps) of
        Left why -> return
          (Left ("positive: " ++ label ++ " refused: " ++ why))
        Right _ -> checkPositives rest
    checkNegatives [] = return (Right ())
    checkNegatives ((tag, conv, safety, label, isFunc, args, reps) : rest) =
      case lowerDoc (clockProbeDoc conv safety label isFunc args reps) of
        Right _ -> return (Left ("negative accepted (" ++ tag ++ ")"))
        Left why
          -- Regression pin: the residual refusal must name the real
          -- entry label, never the bare conv (the pre-fix dispatch
          -- dropped the label and refused every foreign operation as
          -- @unsupported foreign operation: ccall@).
          | refusalClass why == "foreign" && label `isInfixOf` why ->
              checkNegatives rest
          | refusalClass why == "foreign" -> return
              (Left ("negative misnames entry (" ++ tag ++ "): " ++ why))
          | otherwise -> return
              (Left ("negative misclassified (" ++ tag ++ "): " ++ why))

-- ---------------------------------------------------------------------------
-- Word64 subtraction spelling (INV-QUAL-007 triad)
-- ---------------------------------------------------------------------------
--
-- GHC 9.14 spells plain 64-bit word subtraction @subWord64#@ (observed
-- live on the canonical @fib@ harness mix path:
-- @unknown primop: subWord64#@). The primop table admitted only the
-- @minusWord64#@ spelling, so every @Word64@-subtracting program
-- refused at @emit-target@. The alias rides the same 'ISub' lane as
-- @minusWord64#@ (plain wrapping subtraction; the carry-reporting
-- @subWordC#@ family is untouched).

-- | One synthetic nullary kernel: @subWord64# a b@ over word64
-- literals, returned on the bare @word64@ lane.
word64SubDoc :: String -> Integer -> Integer -> AstDoc
word64SubDoc name a b =
  AstDoc "2.2-draft" "clr-kernels" "Kernels" []
    [AstBindGroup False [AstBind (topBinder name) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (AstOp (PrimOp "subWord64#") [w64 a, w64 b] [AstRep "word64"] Nothing)
      (Just [AstRep "word64"]) Nothing
    w64 k = AstLitArg (NumberLiteral "word64" (show k))

-- | Regression: the exact pre-fix refusal shape (@subWord64#@ over
-- two word64 lanes) now lowers, the emitted method carries an @ISub@,
-- and the DLL encodes.
word64SubRegression :: IO (Either String ByteString)
word64SubRegression =
  case lowerDoc (word64SubDoc "word64SubProbe" 5 3) of
    Left why -> return
      (Left ("regression: subWord64# probe refused: " ++ why))
    Right asm
      | "ISub" `isInfixOf` show asm -> case writeDll asm of
          Left why -> return
            (Left ("regression: probe DLL encoding: " ++ why))
          Right dll -> return (Right dll)
      | otherwise -> return
          (Left "regression: probe assembly lacks the ISub lane")

-- | Positive (+): valid boundary inputs lower and evaluate exactly
-- (expected values are the signed-64-bit oracle reading, which is
-- bitwise identical to the @Word64@ result).
word64SubPositives :: [(String, Integer, Integer, Integer)]
word64SubPositives =
  [ ("word64Sub_small", 5, 3, 2)
  , ("word64Sub_wrap", 0, 1, -1)
  , ("word64Sub_half", 9223372036854775808, 1, 9223372036854775807)
  , ("word64Sub_zero", 18446744073709551615, 18446744073709551615, 0)
  ]

-- | Negative (-): a bad arity and an unknown 128-bit spelling stay
-- loud refusals naming the primop, never silent stubs.
word64SubNegatives :: [(String, String, String, [AstArg])]
word64SubNegatives =
  [ ("bad arity", "primop-arity", "subWord64#",
     [AstLitArg (NumberLiteral "word64" "5")])
  , ("unknown width", "unknown-primop", "subWord128#",
     [ AstLitArg (NumberLiteral "word64" "5")
     , AstLitArg (NumberLiteral "word64" "3")])
  ]

-- | The full triad leg: regression, then every positive case
-- (lowered, verified, evaluated to the exact value), then every
-- negative case, then the external @ilverify@ proof over the
-- regression DLL (SKIP when the tool is absent).
legWord64Sub :: IO Status
legWord64Sub
  | not siblingPresent = skip "word64-sub" "JstgToCil not landed"
  | otherwise = do
      reg <- word64SubRegression
      case reg of
        Left why -> failLeg "word64-sub" why
        Right dll -> case checkPositives word64SubPositives of
          Left why -> failLeg "word64-sub" why
          Right _ -> case checkNegatives word64SubNegatives of
            Left why -> failLeg "word64-sub" why
            Right _ -> do
              proved <- probeIlverify [("word64SubProbe", dll)]
              case proved of
                Nothing -> skip "word64-sub"
                  "positive+negative+regression lower; ilverify absent"
                Just True -> pass "word64-sub"
                  "subWord64# lowers to ISub; ilverify accepted the probe DLL"
                Just False -> failLeg "word64-sub"
                  "ilverify rejected the subWord64# probe DLL (see above)"
  where
    checkPositives [] = return (Right ())
    checkPositives ((name, a, b, want) : rest) =
      case lowerDoc (word64SubDoc name a b) of
        Left why -> return
          (Left ("positive: " ++ name ++ " refused: " ++ why))
        Right asm -> case writeDll asm of
          Left why -> return
            (Left ("positive: " ++ name ++ " encoding: " ++ why))
          Right dll -> case verifyDll dll of
            Left why -> return
              (Left ("positive: " ++ name ++ " verify: " ++ why))
            Right _ -> case evalMethod dll name [] of
              Left why -> return
                (Left ("positive: " ++ name ++ " eval: " ++ why))
              Right (VInt got)
                | got == want -> checkPositives rest
                | otherwise -> return (Left ("positive: " ++ name
                    ++ " got " ++ show got ++ " want " ++ show want))
              Right got -> return (Left ("positive: " ++ name
                ++ " non-integer oracle value: " ++ show got))
    checkNegatives [] = return (Right ())
    checkNegatives ((tag, wantClass, prim, args) : rest) =
      case lowerDoc (word64SubDocArgs prim args) of
        Right _ -> return (Left ("negative accepted (" ++ tag ++ ")"))
        Left why
          | refusalClass why == wantClass && prim `isInfixOf` why ->
              checkNegatives rest
          | otherwise -> return
              (Left ("negative misrefused (" ++ tag ++ "): " ++ why))
    word64SubDocArgs prim args =
      AstDoc "2.2-draft" "clr-kernels" "Kernels" []
        [AstBindGroup False [AstBind (topBinder "word64SubNeg") rhs]] [] [] []
      where
        rhs = AstClosure "reentrant" "current" [] []
          (AstOp (PrimOp prim) args [AstRep "word64"] Nothing)
          (Just [AstRep "word64"]) Nothing

-- ---------------------------------------------------------------------------
-- Tier-4 float/memory/address slice (INV-TEST-004 triad)
-- ---------------------------------------------------------------------------
--
-- The general compiler/RTS lowering slice for unboxed float decoding,
-- narrow and wide bit operations, 128-bit multiply/divide helpers,
-- interior-address arithmetic, and the Bignum float-encoding foreign
-- calls lowers through the real @.hs -> STG -> MSTG -> CIL@ path only
-- (see 'JstgToCil'): no kernel tables are consulted or extended here.
-- Every positive below evaluates a synthetic nullary kernel through
-- 'lowerDocWithName' \/ 'writeDll' \/ 'verifyDll' \/ 'evalMethod';
-- structural positives assert the exact BCL member the lane must
-- carry (the simulator cannot execute externals such as
-- @System.Math@, @System.BitConverter@, or runtime-thrown faults, so
-- those lanes prove shape plus verification instead of values);
-- negatives assert the refusal taxonomy still fails closed.
--
-- Regression coverage (each positive fails on the pre-slice
-- lowerer): @byteArrayContents#@ in pure position refused as an
-- unknown primop; @copyAddrToByteArray#@ decomposed its destination
-- as the source address; @setAddrRange#@ filled @(off, len, val)@
-- instead of zeroing @(base + off, len)@; @__word_encodeDouble@ \/
-- @__int_encodeDouble@ refused as unsupported foreign operations;
-- @indexWord8OffAddr#@ (with its @read@/@write@ siblings) had no
-- element-lane row, so every address-relative @Word8@ access refused
-- as an unknown primop; the address-relative entry guards then
-- dropped no trailing @NullAddrLiteral@ state token (unlike
-- 'lowerStatefulOp'), so every stateful address-relative kernel
-- refused with a primop-arity mismatch; the 'plusDouble#' kernel
-- itself spelled its bit patterns in uppercase, while the JSTG
-- contract is lowercase hex ('StgToMstg' emits 'showHex'), so it
-- refused with bad double literal bits; and the home-Pap kernels
-- ('t4o_pap', 't4o_mapPap') refused as unknown Pap targets because
-- strict call-position under-application never consulted the home
-- Pap table (value position already did); the mapped-Pap kernel then
-- applied an unboxed worker to a boxed spine, so the Pap captured a
-- raw 'I#' cell instead of a CLR-boxed integer (the kernels now take
-- boxed integers and project the result); the structural positives
-- named BCL members the software bit lanes never emit (they prove
-- values instead); and the simulator guarded the widening multiply
-- the software population count overflows by construction ('mulWrap'
-- models 'mul' wraparound).

-- | Local @Word#@ binder.
wordBinder :: String -> Integer -> AstBinder
wordBinder n o = AstBinder (lIdent n o) [AstRep "word"] Nothing

-- | Word literal argument.
wordArg :: Integer -> AstArg
wordArg k = AstLitArg (NumberLiteral "word" (show k))

-- | Word64 literal argument.
word64Arg :: Integer -> AstArg
word64Arg k = AstLitArg (NumberLiteral "word64" (show k))

-- | Double literal argument from 8 big-endian bytes of hex.
doubleArg :: String -> AstArg
doubleArg hex = AstLitArg (DoubleBits hex)

-- | Declared result representation for word kernels.
wordTypeReps :: Maybe [AstRep]
wordTypeReps = Just [AstRep "word"]

-- | Declared result representation for double kernels.
doubleTypeReps :: Maybe [AstRep]
doubleTypeReps = Just [AstRep "double"]

-- | Erased state-token variable for foreign-call payloads (dropped by
-- 'stripVoidArgs' before lowering, never code-generated).
voidArg :: AstArg
voidArg = AstVar (gIdent "void#")

-- | One synthetic doc holding every tier-4 kernel. Constructor and
-- tycon tables are deliberately empty so the @(,)@ pair test proves
-- the 'RuntimeConSpec' fallback row rather than a linked table.
t4oDoc :: [AstBind] -> AstDoc
t4oDoc binds = AstDoc
  "2.2-draft" "clr-kernels" "Kernels" [] [AstBindGroup False binds] [] [] []

-- | Nullary word kernel: @prim arg...@ on the bare @word@ lane.
t4oWordPrim :: String -> String -> [AstArg] -> AstBind
t4oWordPrim name prim args = AstBind (topBinder name) rhs
  where
    rhs = AstClosure "reentrant" "current" [] []
      (AstOp (PrimOp prim) args [AstRep "word"] Nothing)
      (Just [AstRep "word"]) Nothing

-- | Nullary integer kernel: @prim arg...@ on the bare @int@ lane.
t4oIntPrim :: String -> String -> [AstArg] -> AstBind
t4oIntPrim name prim args = AstBind (topBinder name) rhs
  where
    rhs = AstClosure "reentrant" "current" [] []
      (primOpR prim args ["int"])
      intTypeReps Nothing

-- | Nullary double kernel: @prim arg...@ on the bare @double@ lane.
t4oDoublePrim :: String -> String -> [AstArg] -> AstBind
t4oDoublePrim name prim args = AstBind (topBinder name) rhs
  where
    rhs = AstClosure "reentrant" "current" [] []
      (primOpR prim args ["double"])
      doubleTypeReps Nothing

-- | The tier-4 kernel bindings: bit lanes, 128-bit helpers, address
-- model round-trips, freeze, quot\/rem pairs, Pap application, and
-- the fallback pair.
t4oBinds :: [AstBind]
t4oBinds =
  [ t4oWordPrim "t4o_bswap64" "byteSwap64#"
      [word64Arg 0x0102030405060708]
  , t4oIntPrim "t4o_bswap32" "byteSwap32#" [intArg 16909060]
  , t4oIntPrim "t4o_bswap16" "byteSwap16#" [intArg 258]
  , t4oWordPrim "t4o_brev64" "bitReverse64#" [word64Arg 1]
  , t4oWordPrim "t4o_brev32" "bitReverse32#" [word64Arg 1]
  , t4oWordPrim "t4o_brev16" "bitReverse16#" [word64Arg 1]
  , t4oClz
  , t4oCtz
  , t4oPopcnt
  , t4oSqrt
  , t4oDadd
  , t4oDecode
  , t4oEncW
  , t4oEncI
  , t4oI16Rw
  , t4oTimesHi
  , t4oTimesLo
  , t4oQrHi
  , t4oQrLo
  , t4oAddrOff
  , t4oAddrAlias
  , t4oAddrWrite
  , t4oAddrRead
  , t4oSetRange
  , t4oCopyAddr
  , t4oAtomicAddr
  , t4oFreeze
  , t4oQrIntQ
  , t4oQrIntR
  , AstBind (auxBinder "t4oAdd") t4oAddRhs
  , t4oPap
  , t4oPairFst
  , t4oMapPap
  ]

-- | The remaining tier-4 kernels (state threading, projections, and
-- object construction) that need more than a primop application.
t4oClz, t4oCtz, t4oPopcnt, t4oSqrt, t4oDadd, t4oDecode :: AstBind
t4oClz = t4oWordPrim "t4o_clz" "clz#" [wordArg 1]
t4oCtz = t4oWordPrim "t4o_ctz" "ctz#" [wordArg 1]
t4oPopcnt = t4oWordPrim "t4o_popcnt" "popCnt64#" [word64Arg 7]
t4oSqrt = t4oDoublePrim "t4o_sqrt" "sqrtDouble#" [doubleArg "4000000000000000"]
t4oDadd = t4oDoublePrim "t4o_dadd" "plusDouble#"
  [doubleArg "3ff8000000000000", doubleArg "4002000000000000"]
t4oDecode = t4oWordPrim "t4o_decode" "decodeDouble_Int64#"
  [doubleArg "4000000000000000"]

-- | Foreign encode-double kernels: @(payload, exponent, erased
-- state)@ with a @double@ result.
t4oEncW, t4oEncI :: AstBind
t4oEncW = AstBind (topBinder "t4o_encW") rhs
  where
    rhs = AstClosure "reentrant" "current" [] []
      (AstOp (ForeignStatic "ccall" "unsafe" "__word_encodeDouble" True)
        [word64Arg 3, intArg 4, voidArg] [AstRep "double"] Nothing)
      doubleTypeReps Nothing
t4oEncI = AstBind (topBinder "t4o_encI") rhs
  where
    rhs = AstClosure "reentrant" "current" [] []
      (AstOp (ForeignStatic "ccall" "unsafe" "__int_encodeDouble" True)
        [intArg (-7), intArg 5, voidArg] [AstRep "double"] Nothing)
      doubleTypeReps Nothing

-- | Write-then-read round-trip on the @Int16#@ lane.
t4oI16Rw :: AstBind
t4oI16Rw = AstBind (topBinder "t4o_i16rw") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "st" 200 [stateBinder "s" 201, objBinder "arr" 202]
      (multiCase
        (primOpR "writeInt16Array#"
          [AstVar (lIdent "arr" 202), intArg 3, intArg (-2), nullState]
          ["lifted"])
        "st2" 203 [stateBinder "s2" 204, objBinder "v" 205]
        (multiCase
          (primOpR "readInt16Array#"
            [AstVar (lIdent "arr" 202), intArg 3, nullState]
            ["lifted"])
          "st3" 206 [stateBinder "s3" 207, intBinder "x" 208]
          (varE (lIdent "x" 208))))

-- | Project one lane of the @timesInt2#@ triple over @(2^40+7)@ and
-- @(2^40+9)@: the high word @65536@ and the low word
-- @17592186044479@ exercise the full limb-split carry path with
-- values the simulator's no-wrap guard accepts.
t4oTimesHi, t4oTimesLo :: AstBind
t4oTimesHi = AstBind (topBinder "t4o_timesHi") (t4oTimesRhs "hi" 0)
t4oTimesLo = AstBind (topBinder "t4o_timesLo") (t4oTimesRhs "lo" 2)
t4oTimesRhs :: String -> Integer -> AstRhs
t4oTimesRhs _ which = AstClosure "reentrant" "current" [] [] body rep Nothing
  where
    (binders, proj, rep) =
      ( [intBinder "need" 210, intBinder "hi" 211, wordBinder "lo" 212]
      , if which == 0 then varE (lIdent "hi" 211) else varE (lIdent "lo" 212)
      , if which == 0 then intTypeReps else wordTypeReps
      )
    body = multiCase
      (primOpR "timesInt2#" [intArg 1099511627783, intArg 1099511627785] ["lifted"])
      "st" 209 binders
      proj

-- | Project one lane of @quotRemWord2#@ over @(5 * 2^64 + 0x1234)@
-- divided by @1000@: quotient @92233720368547762@, remainder @740@.
t4oQrHi, t4oQrLo :: AstBind
t4oQrHi = AstBind (topBinder "t4o_qrHi") (t4oQrRhs 0)
t4oQrLo = AstBind (topBinder "t4o_qrLo") (t4oQrRhs 1)
t4oQrRhs :: Integer -> AstRhs
t4oQrRhs which = AstClosure "reentrant" "current" [] [] body wordTypeReps Nothing
  where
    body = multiCase
      (primOpR "quotRemWord2#"
        [word64Arg 5, word64Arg 0x1234, word64Arg 1000] ["lifted"])
      "st" 213 [wordBinder "q" 214, wordBinder "r" 215]
      (if which == 0 then varE (lIdent "q" 214) else varE (lIdent "r" 215))

-- | Constructor identity in the real @ghc-internal@ unit (so the
-- 'RuntimeConSpec' fallback rows fire exactly like they do for real
-- boot documents, whose constructor tables may omit them).
t4oCIdent :: String -> String -> AstIdent
t4oCIdent modu name =
  AstIdent ConstructorEntity (Just "ghc-internal") (Just modu) "d" name
    Nothing Nothing

-- | Tycon identity in the real @ghc-internal@ unit.
t4oTIdent :: String -> String -> AstIdent
t4oTIdent modu name =
  AstIdent TyconEntity (Just "ghc-internal") (Just modu) "t" name
    Nothing Nothing

-- | The canonical @map@ global.
t4oMapIdent :: AstIdent
t4oMapIdent = AstIdent BindingEntity (Just "ghc-internal")
  (Just "GHC.Internal.Base") "v" "map" Nothing Nothing

-- | Box an @Int#@ literal through the wired @I#@ constructor.
t4oBoxedInt :: Integer -> AstExpr
t4oBoxedInt k = AstCon (t4oCIdent "GHC.Internal.Types" "I#") [intArg k] []

-- | Pure-contents regression: the base address of a fresh array plus
-- five measures @5@ through 'addr2Int#'. The contents call sits in
-- pure position (a @let@ right-hand side, not a state pair), which
-- the pre-slice lowerer refused as an unknown primop.
t4oAddrOff :: AstBind
t4oAddrOff = AstBind (topBinder "t4o_addrOff") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "st" 220 [stateBinder "s" 221, objBinder "arr" 222]
      (AstLet False
        [ objLet "addr" 223 [lIdent "arr" 222]
            (primOpR "byteArrayContents#"
              [AstVar (lIdent "arr" 222)] ["addr"])
        , objLet "plus" 224 [lIdent "addr" 223]
            (primOp "plusAddr#" [AstVar (lIdent "addr" 223), intArg 5])
        ]
        (primOp "addr2Int#" [AstVar (lIdent "plus" 224)]))

-- | Address/array aliasing: a write through the array lane reads back
-- through the address lane and vice versa.
t4oAddrAlias, t4oAddrWrite :: AstBind
t4oAddrAlias = AstBind (topBinder "t4o_addrAlias") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "st" 230 [stateBinder "s" 231, objBinder "arr" 232]
      (multiCase
        (primOpR "writeWord8Array#"
          [AstVar (lIdent "arr" 232), intArg 3, intArg 0xAB, nullState]
          ["lifted"])
        "st2" 233 [stateBinder "s2" 234, objBinder "v" 235]
        (AstLet False
          [ objLet "addr" 236 [lIdent "arr" 232]
              (primOpR "byteArrayContents#"
                [AstVar (lIdent "arr" 232)] ["addr"])
          ]
          (primOp "indexWord8OffAddr#"
            [AstVar (lIdent "addr" 236), intArg 3])))
t4oAddrWrite = AstBind (topBinder "t4o_addrWrite") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "st" 240 [stateBinder "s" 241, objBinder "arr" 242]
      (AstLet False
        [ objLet "addr" 243 [lIdent "arr" 242]
            (primOpR "byteArrayContents#"
              [AstVar (lIdent "arr" 242)] ["addr"])
        ]
        (multiCase
          (primOpR "writeWord8OffAddr#"
            [AstVar (lIdent "addr" 243), intArg 3, intArg 0xCD, nullState]
            ["lifted"])
          "st2" 244 [stateBinder "s2" 245, objBinder "v" 246]
          (multiCase
            (primOpR "readWord8Array#"
              [AstVar (lIdent "arr" 242), intArg 3, nullState]
              ["lifted"])
            "st3" 247 [stateBinder "s3" 248, intBinder "x" 249]
            (varE (lIdent "x" 249)))))

-- | Address-relative read: an array-lane write reads back through
-- 'readWord8OffAddr#'. The pre-slice lowerer refused the
-- address-relative 'Word8' read lane as an unknown primop, which
-- fails this kernel.
t4oAddrRead :: AstBind
t4oAddrRead = AstBind (topBinder "t4o_addrRead") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "st" 286 [stateBinder "s" 287, objBinder "arr" 288]
      (multiCase
        (primOpR "writeWord8Array#"
          [AstVar (lIdent "arr" 288), intArg 3, intArg 0xAB, nullState]
          ["lifted"])
        "st2" 297 [stateBinder "s2" 298, objBinder "v" 299]
        (AstLet False
          [ objLet "addr" 289 [lIdent "arr" 288]
              (primOpR "byteArrayContents#"
                [AstVar (lIdent "arr" 288)] ["addr"])
          ]
          (multiCase
            (primOpR "readWord8OffAddr#"
              [AstVar (lIdent "addr" 289), intArg 3, nullState]
              ["lifted"])
            "st3" 309 [stateBinder "s3" 313, intBinder "x" 314]
            (varE (lIdent "x" 314)))))

-- | 'setAddrRange#' zeroes @(base + off, len)@: after filling one
-- byte, zeroing the whole array reads @0@ back. The pre-slice
-- lowerer filled @(off, len, val)@ instead, which fails this kernel.
t4oSetRange :: AstBind
t4oSetRange = AstBind (topBinder "t4o_setRange") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "st" 250 [stateBinder "s" 251, objBinder "arr" 252]
      (multiCase
        (primOpR "writeWord8Array#"
          [AstVar (lIdent "arr" 252), intArg 3, intArg 0xAB, nullState]
          ["lifted"])
        "st2" 253 [stateBinder "s2" 254, objBinder "v" 255]
        (AstLet False
          [ objLet "addr" 256 [lIdent "arr" 252]
              (primOpR "byteArrayContents#"
                [AstVar (lIdent "arr" 252)] ["addr"])
          ]
          (multiCase
            (primOpR "setAddrRange#"
              [AstVar (lIdent "addr" 256), intArg 0, intArg 16, nullState]
              ["lifted"])
            "st3" 257 [stateBinder "s3" 258, objBinder "w" 259]
            (multiCase
              (primOpR "readWord8Array#"
                [AstVar (lIdent "arr" 252), intArg 3, nullState]
                ["lifted"])
              "st4" 260 [stateBinder "s4" 261, intBinder "x" 262]
              (varE (lIdent "x" 262))))))

-- | 'copyAddrToByteArray#' blits @(src, dst, dstOff, len)@: the
-- pre-slice lowerer decomposed the destination as the source. After
-- the copy, the destination reads the source byte back.
t4oCopyAddr :: AstBind
t4oCopyAddr = AstBind (topBinder "t4o_copyAddr") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "st" 270 [stateBinder "s" 271, objBinder "src" 272]
      (multiCase
        (primOpR "writeWord8Array#"
          [AstVar (lIdent "src" 272), intArg 3, intArg 0xAB, nullState]
          ["lifted"])
        "st2" 273 [stateBinder "s2" 274, objBinder "v" 275]
        (AstLet False
          [ objLet "saddr" 276 [lIdent "src" 272]
              (primOpR "byteArrayContents#"
                [AstVar (lIdent "src" 272)] ["addr"])
          ]
          (multiCase
            (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
            "st3" 277 [stateBinder "s3" 278, objBinder "dst" 279]
            (multiCase
              (primOpR "copyAddrToByteArray#"
                [ AstVar (lIdent "saddr" 276), AstVar (lIdent "dst" 279)
                , intArg 0, intArg 16, nullState]
                ["lifted"])
              "st4" 280 [stateBinder "s4" 281, objBinder "w" 282]
              (multiCase
                (primOpR "readWord8Array#"
                  [AstVar (lIdent "dst" 279), intArg 3, nullState]
                  ["lifted"])
                "st5" 283 [stateBinder "s5" 284, intBinder "x" 285]
                (varE (lIdent "x" 285)))))))

-- | Address-cell atomic exchange sequences through the object lanes:
-- the kernel returns @1@ after exchanging the cell with its own
-- array, and the emitted method must carry the paired @GetObj@ \/
-- @SetObj@ member references.
t4oAtomicAddr :: AstBind
t4oAtomicAddr = AstBind (topBinder "t4o_atomicAddr") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "st" 290 [stateBinder "s" 291, objBinder "arr" 292]
      (AstLet False
        [ objLet "addr" 293 [lIdent "arr" 292]
            (primOpR "byteArrayContents#"
              [AstVar (lIdent "arr" 292)] ["addr"])
        ]
        (multiCase
          (primOpR "atomicExchangeAddrAddr#"
            [AstVar (lIdent "addr" 293), AstVar (lIdent "arr" 292)]
            ["lifted"])
          "st2" 294 [stateBinder "s2" 295, objBinder "old" 296]
          (intExpr 1)))

-- | Freeze snapshot: a pre-freeze write is visible through the frozen
-- array's pure index lane.
t4oFreeze :: AstBind
t4oFreeze = AstBind (topBinder "t4o_freeze") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "st" 300 [stateBinder "s" 301, objBinder "arr" 302]
      (multiCase
        (primOpR "writeWord8Array#"
          [AstVar (lIdent "arr" 302), intArg 3, intArg 0xAB, nullState]
          ["lifted"])
        "st2" 303 [stateBinder "s2" 304, objBinder "v" 305]
        (multiCase
          (primOpR "unsafeFreezeByteArray#"
            [AstVar (lIdent "arr" 302), nullState] ["lifted"])
          "st3" 306 [stateBinder "s3" 307, objBinder "frozen" 308]
          (primOpR "indexWord8Array#"
            [AstVar (lIdent "frozen" 308), intArg 3] ["int"])))

-- | 'quotRemInt#' projections over @(100, 7)@: quotient @14@ and
-- remainder @2@.
t4oQrIntQ, t4oQrIntR :: AstBind
t4oQrIntQ = AstBind (topBinder "t4o_qrIntQ") (t4oQrIntRhs 0)
t4oQrIntR = AstBind (topBinder "t4o_qrIntR") (t4oQrIntRhs 1)
t4oQrIntRhs :: Integer -> AstRhs
t4oQrIntRhs which = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
  where
    body = multiCase
      (primOpR "quotRemInt#" [intArg 100, intArg 7] ["lifted"])
      "st" 310 [intBinder "q" 311, intBinder "r" 312]
      (if which == 0 then varE (lIdent "q" 311) else varE (lIdent "r" 312))

-- | Two-argument home helper over boxed integers:
-- @t4oAdd (I# x) (I# y) = I# (x + y)@. The parameters stay lifted
-- (like the real @$fApplicativeNonEmpty1@ workers), so mapped
-- application passes objects and the Pap machinery never meets an
-- unboxed lane: an 'I#' cell is a constructor object, not a
-- CLR-boxed integer, and must be projected before arithmetic.
t4oAddRhs :: AstRhs
t4oAddRhs = AstClosure "reentrant" "current" []
  [objBinder "x" 320, objBinder "y" 321]
  (AstCase (varE (lIdent "x" 320)) (objBinder "u" 322)
    (AlgAlt (t4oTIdent "GHC.Internal.Types" "Int"))
    [ AstAlt (DataAlt (t4oCIdent "GHC.Internal.Types" "I#"))
        [intBinder "a" 323]
        (AstCase (varE (lIdent "y" 321)) (objBinder "v" 324)
          (AlgAlt (t4oTIdent "GHC.Internal.Types" "Int"))
          [ AstAlt (DataAlt (t4oCIdent "GHC.Internal.Types" "I#"))
              [intBinder "b" 325]
              (AstLet False
                [ intLet "s" 326 [lIdent "a" 323, lIdent "b" 325]
                    (primOp "+#" [AstVar (lIdent "a" 323)
                                 , AstVar (lIdent "b" 325)]) ]
                (AstCon (t4oCIdent "GHC.Internal.Types" "I#")
                  [AstVar (lIdent "s" 326)] [])) ]) ])
  (Just [AstRep "lifted"]) Nothing

-- | Pap application: @t4oAdd (I# 3)@ builds the home Pap, and
-- applying the Pap to @(I# 4)@ yields @I# 7@ through the Pap-apply
-- machinery; the final case projects the @Int#@ for the kernel.
t4oPap :: AstBind
t4oPap = AstBind (topBinder "t4o_pap") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = AstLet False
      [ objLet "three" 327 [] (t4oBoxedInt 3)
      , objLet "four" 328 [] (t4oBoxedInt 4)
      , objLet "pap" 329 [gIdent "t4oAdd"]
          (AstApp (gIdent "t4oAdd") [AstVar (lIdent "three" 327)])
      ]
      (AstCase (AstApp (lIdent "pap" 329) [AstVar (lIdent "four" 328)])
        (objBinder "r" 330)
        (AlgAlt (t4oTIdent "GHC.Internal.Types" "Int"))
        [ AstAlt (DataAlt (t4oCIdent "GHC.Internal.Types" "I#"))
            [intBinder "n" 331]
            (varE (lIdent "n" 331)) ])

-- | Fallback pair: construct @(arr16, arr32)@ through the
-- 'RuntimeConSpec' @(,)@ row (no linked table declares it), project
-- the first field, and measure it: @16@.
t4oPairFst :: AstBind
t4oPairFst = AstBind (topBinder "t4o_pairFst") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "st" 330 [stateBinder "s" 331, objBinder "a16" 332]
      (multiCase
        (primOpR "newByteArray#" [intArg 32, nullState] ["lifted"])
        "st2" 333 [stateBinder "s2" 334, objBinder "a32" 335]
        (AstCase
          (AstCon (t4oCIdent "GHC.Internal.Tuple" "(,)")
            [AstVar (lIdent "a16" 332), AstVar (lIdent "a32" 335)] [])
          (objBinder "p" 336)
          (AlgAlt (t4oTIdent "GHC.Internal.Tuple" "Tuple2"))
          [ AstAlt (DataAlt (t4oCIdent "GHC.Internal.Tuple" "(,)"))
              [objBinder "f1" 337, objBinder "f2" 338]
              (primOpR "sizeofByteArray#"
                [AstVar (lIdent "f1" 337)] ["int"])
          ]))

-- | Map over a one-element spine with a two-argument home function:
-- each element builds the home Pap and applies one element, so the
-- head of the result applied to the missing argument yields
-- @t4oAdd (I# 7) (I# 4) = I# 11@. This is the
-- @$fApplicativeNonEmpty1@ shape that refused before the multi-arg
-- home-Pap repair.
t4oMapPap :: AstBind
t4oMapPap = AstBind (topBinder "t4o_mapPap") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = AstLet False
      [ objLet "b7" 343 []
          (t4oBoxedInt 7)
      , objLet "nil" 344 []
          (AstCon (t4oCIdent "GHC.Internal.Types" "[]") [] [])
      , objLet "spine" 345 [lIdent "b7" 343, lIdent "nil" 344]
          (AstCon (t4oCIdent "GHC.Internal.Types" ":")
            [AstVar (lIdent "b7" 343), AstVar (lIdent "nil" 344)] [])
      , objLet "four" 346 []
          (t4oBoxedInt 4)
      ]
      (AstCase
        (AstApp t4oMapIdent
          [AstVar (gIdent "t4oAdd"), AstVar (lIdent "spine" 345)])
        (objBinder "ys" 340)
        (AlgAlt (t4oTIdent "GHC.Internal.Types" "List"))
        [ AstAlt (DataAlt (t4oCIdent "GHC.Internal.Types" ":"))
            [objBinder "h" 341, objBinder "t" 342]
            (AstCase (AstApp (lIdent "h" 341)
                        [AstVar (lIdent "four" 346)])
              (objBinder "r" 347)
              (AlgAlt (t4oTIdent "GHC.Internal.Types" "Int"))
              [ AstAlt (DataAlt (t4oCIdent "GHC.Internal.Types" "I#"))
                  [intBinder "m" 348]
                  (varE (lIdent "m" 348)) ])
        ])

-- | Division-by-zero raises instead of trapping: projecting the
-- quotient of @quotRemInt# 1 0@ must fail the simulation closed.
t4oDivZero :: AstBind
t4oDivZero = AstBind (topBinder "t4o_divZero") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "quotRemInt#" [intArg 1, intArg 0] ["lifted"])
      "st" 350 [intBinder "q" 351, intBinder "r" 352]
      (varE (lIdent "q" 351))

-- | Cross-array address order fails closed: the difference of two
-- interior addresses from different arrays must refuse simulation
-- rather than fabricate an order.
t4oCrossMinus :: AstBind
t4oCrossMinus = AstBind (topBinder "t4o_crossMinus") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "st" 360 [stateBinder "s" 361, objBinder "a" 362]
      (multiCase
        (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
        "st2" 363 [stateBinder "s2" 364, objBinder "b" 365]
        (AstLet False
          [ objLet "pa" 366 [lIdent "a" 362]
              (primOpR "byteArrayContents#"
                [AstVar (lIdent "a" 362)] ["addr"])
          , objLet "pb" 367 [lIdent "b" 365]
              (primOpR "byteArrayContents#"
                [AstVar (lIdent "b" 365)] ["addr"])
          ]
          (primOp "minusAddr#"
            [AstVar (lIdent "pa" 366), AstVar (lIdent "pb" 367)])))

-- | Simulated-value positives: @(method, expected)@. Expected values
-- are the exact mathematical results (bitwise identical to the
-- native primop outputs, verified against GHC semantics).
t4oSimPositives :: [(String, Integer)]
t4oSimPositives =
  [ ("t4o_bswap64", 578437695752307201)
  , ("t4o_bswap32", 67305985)
  , ("t4o_bswap16", 513)
  , ("t4o_brev64", -9223372036854775808)
  , ("t4o_brev32", 2147483648)
  , ("t4o_brev16", 32768)
  , ("t4o_clz", 63)
  , ("t4o_ctz", 0)
  , ("t4o_popcnt", 3)
  , ("t4o_i16rw", -2)
  , ("t4o_timesHi", 65536)
  , ("t4o_timesLo", 17592186044479)
  , ("t4o_qrHi", 92233720368547762)
  , ("t4o_qrLo", 740)
  , ("t4o_addrOff", 5)
  , ("t4o_addrAlias", 171)
  , ("t4o_addrWrite", 205)
  , ("t4o_addrRead", 171)
  , ("t4o_setRange", 0)
  , ("t4o_copyAddr", 171)
  , ("t4o_freeze", 171)
  , ("t4o_qrIntQ", 14)
  , ("t4o_qrIntR", 2)
  , ("t4o_pap", 7)
  , ("t4o_pairFst", 16)
  , ("t4o_mapPap", 11)
  ]

-- | Structural positives: @(method, required IL members)@. The
-- simulator cannot execute externals ('System.Math',
-- 'System.BitConverter') or runtime-thrown faults, so these lanes
-- prove their exact shape plus full verification instead of values.
-- Scalar bit operations ('clz#', 'ctz#', 'popCnt#') are software
-- lanes (see Note [Scalar Bit Operations]), so they prove values
-- in 't4oSimPositives' instead of BCL member names here.
t4oStructuralPositives :: [(String, [String])]
t4oStructuralPositives =
  [ ("t4o_sqrt", ["Sqrt"])
  , ("t4o_dadd", ["Add"])
  , ("t4o_decode", ["BitConverter"])
  , ("t4o_encW", ["ScaleB"])
  , ("t4o_encI", ["ScaleB"])
  , ("t4o_atomicAddr", ["SetObj"])
  ]

-- | Lowering negatives: @(label, expected refusal class, doc)@. Each
-- doc must refuse loudly with the named class; acceptance is a leg
-- failure.
t4oLowerNegatives :: [(String, String, AstDoc)]
t4oLowerNegatives =
  [ ("unknown primop stays loud", "unknown-primop",
     t4oDoc [t4oIntPrim "t4oNeg" "frobNicate#" [intArg 1]])
  , ("bad arity stays loud", "primop-arity",
     t4oDoc [t4oIntPrim "t4oNeg" "byteSwap32#" [intArg 1, intArg 2]])
  , ("Word8 OffAddr bad arity stays loud", "primop-arity",
     t4oDoc [t4oIntPrim "t4oNeg" "indexWord8OffAddr#"
               [intArg 1, intArg 2, intArg 3]])
  , ("Word8 OffAddr int tail stays loud", "primop-arity",
     t4oDoc [t4oIntPrim "t4oNeg" "readWord8OffAddr#"
               [intArg 1, intArg 2, intArg 3]])
  , ("Uppercase double bits stay loud", "internal-error",
     t4oDoc [t4oDoublePrim "t4oNeg" "sqrtDouble#"
               [doubleArg "3FF8000000000000"]])
  , ("Missing home Pap stays loud", "unbound",
     t4oDoc [t4oMissingPap])
  , ("wrong foreign shape stays loud", "foreign",
     t4oDoc [t4oForeignNeg])
  ]

-- | Foreign negative kernel: an unknown @ccall@ label with an
-- otherwise well-formed shape must refuse as @foreign@.
t4oForeignNeg :: AstBind
t4oForeignNeg = AstBind (topBinder "t4oNeg") rhs
  where
    rhs = AstClosure "reentrant" "current" [] []
      (AstOp (ForeignStatic "ccall" "unsafe" "noSuchEncode" True)
        [intArg 1, voidArg] [AstRep "double"] Nothing)
      doubleTypeReps Nothing

-- | Missing-home negative kernel: a partial application of a global
-- with no binding in the document must still refuse (as unbound)
-- now that under-applied home closures build their Pap in strict
-- mode: the unknown name fails at resolution before Pap machinery
-- is even consulted.
t4oMissingPap :: AstBind
t4oMissingPap = AstBind (topBinder "t4oNeg") rhs
  where
    rhs = AstClosure "reentrant" "current" [] []
      (AstApp (gIdent "t4oMissing") [intArg 3])
      intTypeReps Nothing

-- | Simulation negatives: methods that lower and verify but must fail
-- the simulation closed (fault evidence, never a value).
t4oSimNegatives :: [String]
t4oSimNegatives = ["t4o_divZero", "t4o_crossMinus"]

-- | The full triad leg: one joint lowering plus encoding plus
-- verification, then every simulated golden, every structural shape,
-- every lowering refusal, and every fail-closed simulation.
legMbClrTier4Opt :: IO Status
legMbClrTier4Opt
  | not siblingPresent = skip "mb-clr-tier4-opt" "JstgToCil not landed"
  | otherwise = do
      let doc = t4oDoc (t4oBinds ++ [t4oDivZero, t4oCrossMinus])
      case lowerDocWithName "t4o" doc of
        Left why -> failLeg "mb-clr-tier4-opt" ("lower: " ++ why)
        Right asm -> case writeDll asm of
          Left why -> failLeg "mb-clr-tier4-opt" ("write: " ++ why)
          Right dll -> case verifyDll dll of
            Left why -> failLeg "mb-clr-tier4-opt" ("verify: " ++ why)
            Right _ -> case checkSim dll t4oSimPositives of
              Left why -> failLeg "mb-clr-tier4-opt" ("sim: " ++ why)
              Right _ -> case checkShape (show asm) t4oStructuralPositives of
                Left why -> failLeg "mb-clr-tier4-opt" ("shape: " ++ why)
                Right _ -> case checkLowerNegatives t4oLowerNegatives of
                  Left why -> failLeg "mb-clr-tier4-opt"
                    ("negative: " ++ why)
                  Right _ -> case checkSimNegatives dll t4oSimNegatives of
                    Left why -> failLeg "mb-clr-tier4-opt"
                      ("fail-closed: " ++ why)
                    Right _ -> pass "mb-clr-tier4-opt"
                      ("simPositives=" ++ show (length t4oSimPositives)
                        ++ " structural=" ++ show (length t4oStructuralPositives)
                        ++ " lowerNegatives=" ++ show (length t4oLowerNegatives)
                        ++ " simNegatives=" ++ show (length t4oSimNegatives))
  where
    checkSim :: ByteString -> [(String, Integer)] -> Either String ()
    checkSim _ [] = Right ()
    checkSim dll ((name, want) : rest) =
      case evalMethod dll name [] of
        Left why -> Left (name ++ " eval: " ++ why)
        Right (VInt got)
          | got == want -> checkSim dll rest
          | otherwise -> Left (name ++ " got " ++ show got
              ++ " want " ++ show want)
        Right got -> Left (name ++ " non-integer oracle value: "
          ++ show got)
    checkShape :: String -> [(String, [String])] -> Either String ()
    checkShape _ [] = Right ()
    checkShape text ((name, wants) : rest)
      | all (`isInfixOf` text) wants = checkShape text rest
      | otherwise = Left (name ++ " assembly lacks "
          ++ show wants)
    checkLowerNegatives :: [(String, String, AstDoc)]
      -> Either String ()
    checkLowerNegatives [] = Right ()
    checkLowerNegatives ((label, wantClass, doc) : rest) =
      case lowerDocWithName "t4oNeg" doc of
        Right _ -> Left ("negative accepted (" ++ label ++ ")")
        Left why
          | refusalClass why == wantClass -> checkLowerNegatives rest
          | otherwise -> Left ("negative misrefused (" ++ label
              ++ "): " ++ why)
    checkSimNegatives :: ByteString -> [String] -> Either String ()
    checkSimNegatives _ [] = Right ()
    checkSimNegatives dll (name : rest) =
      case evalMethod dll name [] of
        Left _ -> checkSimNegatives dll rest
        Right got -> Left (name ++ " simulated unexpectedly: "
          ++ show got)

-- ---------------------------------------------------------------------------
-- mb-clr-tier4-word8-chr leg: Word8/Char conversions, narrowing
-- conversions, strict external calls
-- ---------------------------------------------------------------------------

-- | @wordToWord8#@ truncation kernels: the @conv.u1@ lane keeps the
-- low 8 bits exactly mod 256, including the wrap-around inputs.
t8cW8Hi, t8cW8Max, t8cW8Zero, t8cW8Neg :: AstBind
t8cW8Hi = t4oIntPrim "t8c_w8hi" "wordToWord8#" [intArg 385]
t8cW8Max = t4oIntPrim "t8c_w8max" "wordToWord8#" [intArg 511]
t8cW8Zero = t4oIntPrim "t8c_w8zero" "wordToWord8#" [intArg 256]
t8cW8Neg = t4oIntPrim "t8c_w8neg" "wordToWord8#" [intArg (-1)]

-- | @chr#@ kernels: @65@ is @'A'@ and @128512@ pins the 32-bit lane
-- (a 16-bit lane would wrap it).
t8cChrA, t8cChrBig :: AstBind
t8cChrA = t4oIntPrim "t8c_chrA" "chr#" [intArg 65]
t8cChrBig = t4oIntPrim "t8c_chrBig" "chr#" [intArg 128512]

-- | @ord#@ roundtrip through a let-bound @Char#@: @chr# 65@ then
-- @ord#@ returns @65@.
t8cChrOrd :: AstBind
t8cChrOrd = AstBind (topBinder "t8c_chrOrd") rhs
  where
    rhs = AstClosure "reentrant" "current" [] []
      (AstLet False [chrBind]
        (primOpR "ord#" [AstVar (lIdent "c" 1)] ["int"]))
      intTypeReps Nothing
    chrBind = AstBind (intBinder "c" 1) chrRhs
    chrRhs = AstClosure "reentrant" "current" [] []
      (primOpR "chr#" [intArg 65] ["int"])
      intTypeReps Nothing

-- | Narrowing lanes beyond Word8: @intToWord16#@ keeps the low 16
-- bits unsigned, @intToInt8#@ keeps the low 8 bits sign-extended.
t8cI16, t8cI8s :: AstBind
t8cI16 = t4oIntPrim "t8c_i16" "intToWord16#" [intArg 131071]
t8cI8s = t4oIntPrim "t8c_i8s" "intToInt8#" [intArg 385]

-- | The tier-4 word8/chr kernel bindings.
t8cBinds :: [AstBind]
t8cBinds =
  [ t8cW8Hi
  , t8cW8Max
  , t8cW8Zero
  , t8cW8Neg
  , t8cChrA
  , t8cChrBig
  , t8cChrOrd
  , t8cI16
  , t8cI8s
  ]

-- | Simulated-value positives: @(method, expected)@. The truncation
-- goldens are exact mod-256\/sign-extension results, bitwise identical
-- to real CLR @conv.*@ semantics.
t8cSimPositives :: [(String, Integer)]
t8cSimPositives =
  [ ("t8c_w8hi", 129)
  , ("t8c_w8max", 255)
  , ("t8c_w8zero", 0)
  , ("t8c_w8neg", 255)
  , ("t8c_chrA", 65)
  , ("t8c_chrBig", 128512)
  , ("t8c_chrOrd", 65)
  , ("t8c_i16", 65535)
  , ("t8c_i8s", -127)
  ]

-- | Strict external-call negative: a saturated call to a declared
-- cross-package function must refuse loudly (see Note [Strict External
-- Calls] in the lowerer) instead of dangling to a writer-stage
-- @unknown method@ refusal.
t8cExtFun :: AstIdent
t8cExtFun = AstIdent BindingEntity (Just "ext-pkg") (Just "Ext.Mod")
  "v" "extFun" Nothing Nothing

t8cExtCallNeg :: AstBind
t8cExtCallNeg = AstBind (topBinder "t8cNeg") rhs
  where
    rhs = AstClosure "reentrant" "current" [] []
      (AstApp t8cExtFun [intArg 1])
      intTypeReps Nothing

t8cExtDoc :: AstDoc
t8cExtDoc = AstDoc "2.2-draft" "clr-kernels" "Kernels" []
  [AstBindGroup False [t8cExtCallNeg]] [] []
  [AstExternal t8cExtFun 1 "function" "other" (Just [intRep]) Nothing]

-- | Lowering negatives: @(label, expected refusal class, doc)@.
t8cLowerNegatives :: [(String, String, AstDoc)]
t8cLowerNegatives =
  [ ("strict external call stays loud", "external-call", t8cExtDoc)
  ]

-- | The full triad leg: one joint lowering plus encoding plus
-- verification, then every simulated golden and every lowering
-- refusal. The narrowing lanes are simulator-verified, so no
-- structural shape pins are needed.
legMbClrTier4Word8Chr :: IO Status
legMbClrTier4Word8Chr
  | not siblingPresent = skip "mb-clr-tier4-word8-chr" "JstgToCil not landed"
  | otherwise = do
      let doc = t4oDoc t8cBinds
      case lowerDocWithName "t8c" doc of
        Left why -> failLeg "mb-clr-tier4-word8-chr" ("lower: " ++ why)
        Right asm -> case writeDll asm of
          Left why -> failLeg "mb-clr-tier4-word8-chr" ("write: " ++ why)
          Right dll -> case verifyDll dll of
            Left why -> failLeg "mb-clr-tier4-word8-chr" ("verify: " ++ why)
            Right _ -> case checkSim dll t8cSimPositives of
              Left why -> failLeg "mb-clr-tier4-word8-chr" ("sim: " ++ why)
              Right _ -> case checkLowerNegatives t8cLowerNegatives of
                Left why -> failLeg "mb-clr-tier4-word8-chr"
                  ("negative: " ++ why)
                Right _ -> pass "mb-clr-tier4-word8-chr"
                  ("simPositives=" ++ show (length t8cSimPositives)
                    ++ " lowerNegatives=" ++ show (length t8cLowerNegatives))
  where
    checkSim :: ByteString -> [(String, Integer)] -> Either String ()
    checkSim _ [] = Right ()
    checkSim dll ((name, want) : rest) =
      case evalMethod dll name [] of
        Left why -> Left (name ++ " eval: " ++ why)
        Right (VInt got)
          | got == want -> checkSim dll rest
          | otherwise -> Left (name ++ " got " ++ show got
              ++ " want " ++ show want)
        Right got -> Left (name ++ " non-integer oracle value: "
          ++ show got)
    checkLowerNegatives :: [(String, String, AstDoc)]
      -> Either String ()
    checkLowerNegatives [] = Right ()
    checkLowerNegatives ((label, wantClass, doc) : rest) =
      case lowerDocWithName "t8cNeg" doc of
        Right _ -> Left ("negative accepted (" ++ label ++ ")")
        Left why
          | refusalClass why == wantClass -> checkLowerNegatives rest
          | otherwise -> Left ("negative misrefused (" ++ label
              ++ "): " ++ why)

-- ---------------------------------------------------------------------------
-- mb-clr-malloc-cast: C-memory foreign calls + erased-state carrier
-- ---------------------------------------------------------------------------

-- | Foreign C call node (see Note [C-Memory Foreign Calls] in
-- 'JstgToCil').
tmcForeignOp :: String -> [AstArg] -> [String] -> AstExpr
tmcForeignOp label args reps =
  AstOp (ForeignStatic "ccall" "unsafe" label True) args
    (map AstRep reps) Nothing

-- | Void-result consumer: a zero-lane multi case (see 'multiVoid').
tmcVoid :: AstExpr -> Integer -> AstExpr -> AstExpr
tmcVoid scrut ord body =
  AstCase scrut (stateBinder "tmcvs" ord) (MultiAlt 0)
    [AstAlt DefaultAlt [] body]

-- | Single-binder consumer over an erased-state stateful primop: the
-- exact 'MstgOpt' output shape behind the @bytearray-compare-copy@
-- and @atomic-primops-cas@ @InvalidCastException@ regressions (the
-- array binder reads @item1@; see Note [Erased-State Result
-- Carrier]).
mcSoloNew :: AstBind
mcSoloNew = AstBind (topBinder "mc_soloNew") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, voidArg] ["unlifted"])
      "mcst" 500 [objBinder "mcarr" 501]
      (multiCase
        (primOpR "writeWord8Array#"
          [AstVar (lIdent "mcarr" 501), intArg 3, intArg 0xAB, voidArg]
          ["unlifted"])
        "mcst2" 502 [objBinder "mcw" 503]
        (primOpR "indexWord8Array#"
          [AstVar (lIdent "mcarr" 501), intArg 3] ["int"]))

-- | Two-binder consumer over an erased-state stateful primop: pins
-- the paired-carrier arity alongside 'mcSoloNew'.
mcPairNew :: AstBind
mcPairNew = AstBind (topBinder "mc_pairNew") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, voidArg] ["unlifted"])
      "mcst" 510 [stateBinder "mcs" 511, objBinder "mcarr" 512]
      (multiCase
        (primOpR "writeWord8Array#"
          [AstVar (lIdent "mcarr" 512), intArg 5, intArg 77, voidArg]
          ["unlifted"])
        "mcst2" 513 [stateBinder "mcs2" 514, objBinder "mcw" 515]
        (primOpR "indexWord8Array#"
          [AstVar (lIdent "mcarr" 512), intArg 5] ["int"]))

-- | 'Cell'-wrapped 'casIntArray#': the mixed-carrier shape behind the
-- @atomic-primops-cas@ regression (constructor projection feeds the
-- compare-and-swap lane).
mcCas :: AstBind
mcCas = AstBind (topBinder "mc_cas") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
      "mcst" 520 [stateBinder "mcs" 521, objBinder "mcarr" 522]
      (multiCase
        (primOpR "writeIntArray#"
          [AstVar (lIdent "mcarr" 522), intArg 0, intArg 41, nullState]
          ["lifted"])
        "mcst2" 523 [stateBinder "mcs2" 524, objBinder "mcw" 525]
        (AstLet False
          [ objLet "mccell" 526 [lIdent "mcarr" 522]
              (AstCon (cIdent "Cell") [AstVar (lIdent "mcarr" 522)] []) ]
          (algCase (varE (lIdent "mccell" 526)) "mcc" 527 "CellBox"
            [ dataAlt "Cell" [objBinder "mcx" 528]
              (multiCase
                (primOpR "casIntArray#"
                  [AstVar (lIdent "mcx" 528), intArg 0, intArg 41, intArg 42, voidArg]
                  ["lifted"])
                "mcst3" 529 [stateBinder "mcs3" 530, intBinder "mcprev" 531]
                (varE (lIdent "mcprev" 531))) ])))

-- | 'copyByteArray#' between two arrays with a frozen read-back.
mcCopy :: AstBind
mcCopy = AstBind (topBinder "mc_copy") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "mcst" 540 [stateBinder "mcs" 541, objBinder "mcsrc" 542]
      (multiCase
        (primOpR "writeWord8Array#"
          [AstVar (lIdent "mcsrc" 542), intArg 5, intArg 77, nullState]
          ["lifted"])
        "mcst2" 543 [stateBinder "mcs2" 544, objBinder "mcw" 545]
        (multiCase
          (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
          "mcst3" 546 [stateBinder "mcs3" 547, objBinder "mcdst" 548]
          (multiCase
            (primOpR "copyByteArray#"
              [ AstVar (lIdent "mcsrc" 542), intArg 0
              , AstVar (lIdent "mcdst" 548), intArg 0, intArg 16, nullState]
              ["lifted"])
            "mcst4" 549 [stateBinder "mcs4" 550, objBinder "mcu" 551]
            (multiCase
              (primOpR "readWord8Array#"
                [AstVar (lIdent "mcdst" 548), intArg 5, nullState]
                ["lifted"])
              "mcst5" 552 [stateBinder "mcs5" 553, intBinder "mcx" 554]
              (varE (lIdent "mcx" 554))))))

-- | Frozen 'compareByteArrays#' sign kernel.
mcCmp :: AstBind
mcCmp = AstBind (topBinder "mc_cmp") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
      "mcst" 560 [stateBinder "mcs" 561, objBinder "mca" 562]
      (multiCase
        (primOpR "writeWord8Array#"
          [AstVar (lIdent "mca" 562), intArg 0, intArg 65, nullState]
          ["lifted"])
        "mcst2" 563 [stateBinder "mcs2" 564, objBinder "mcw" 565]
        (multiCase
          (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
          "mcst3" 566 [stateBinder "mcs3" 567, objBinder "mcb" 568]
          (multiCase
            (primOpR "writeWord8Array#"
              [AstVar (lIdent "mcb" 568), intArg 0, intArg 65, nullState]
              ["lifted"])
            "mcst4" 569 [stateBinder "mcs4" 570, objBinder "mcw2" 571]
            (multiCase
              (primOpR "unsafeFreezeByteArray#"
                [AstVar (lIdent "mca" 562), nullState] ["lifted"])
              "mcst5" 572 [stateBinder "mcs5" 573, objBinder "mcfa" 574]
              (multiCase
                (primOpR "unsafeFreezeByteArray#"
                  [AstVar (lIdent "mcb" 568), nullState] ["lifted"])
                "mcst6" 575 [stateBinder "mcs6" 576, objBinder "mcfb" 577]
                (primOpR "compareByteArrays#"
                  [ AstVar (lIdent "mcfa" 574), intArg 0
                  , AstVar (lIdent "mcfb" 577), intArg 0, intArg 8]
                  ["int"]))))))

-- | 'malloc'\/poke\/peek\/'free' plus 'memcpy' chain (the
-- @addr-scan-copy@ foreign-call shape: solo carriers over the
-- @MkSolo#@ consumer).
mcCmem :: AstBind
mcCmem = AstBind (topBinder "mc_cmem") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (tmcForeignOp "malloc" [intArg 16, voidArg] ["addr"])
      "mcst" 600 [objBinder "mcp1" 601]
      (multiCase
        (primOpR "writeWord8OffAddr#"
          [AstVar (lIdent "mcp1" 601), intArg 3, intArg 0xAB, voidArg]
          ["unlifted"])
        "mcst2" 602 [objBinder "mcw1" 603]
        (multiCase
          (primOpR "readWord8OffAddr#"
            [AstVar (lIdent "mcp1" 601), intArg 3, voidArg]
            ["unlifted"])
          "mcst3" 604 [intBinder "mcx" 605]
          (tmcVoid
            (tmcForeignOp "free" [AstVar (lIdent "mcp1" 601), voidArg] [])
            606
            (multiCase
              (tmcForeignOp "malloc" [intArg 8, voidArg] ["addr"])
              "mcst4" 607 [objBinder "mcsrc" 608]
              (multiCase
                (primOpR "writeWord8OffAddr#"
                  [AstVar (lIdent "mcsrc" 608), intArg 0, intArg 77, voidArg]
                  ["unlifted"])
                "mcst5" 609 [objBinder "mcw2" 610]
                (multiCase
                  (tmcForeignOp "malloc" [intArg 8, voidArg] ["addr"])
                  "mcst6" 611 [objBinder "mcdst" 612]
                  (multiCase
                    (tmcForeignOp "memcpy"
                      [ AstVar (lIdent "mcdst" 612)
                      , AstVar (lIdent "mcsrc" 608)
                      , intArg 8, voidArg] ["addr"])
                    "mcst7" 613 [objBinder "mcdst2" 614]
                    (multiCase
                      (primOpR "readWord8OffAddr#"
                        [AstVar (lIdent "mcdst2" 614), intArg 0, voidArg]
                        ["unlifted"])
                      "mcst8" 615 [intBinder "mcy" 616]
                      (tmcVoid
                        (tmcForeignOp "free" [AstVar (lIdent "mcsrc" 608), voidArg] [])
                        617
                        (tmcVoid
                          (tmcForeignOp "free" [AstVar (lIdent "mcdst" 612), voidArg] [])
                          618
                          (AstOp (PrimOp "+#")
                            [ AstVar (lIdent "mcx" 605)
                            , AstVar (lIdent "mcy" 616)] [intRep] Nothing)))))))))))

-- | 'calloc' zero-init, 'realloc' preservation, and the
-- negative-'malloc' null path (observed via @eqAddr#@ against null).
mcCmem2 :: AstBind
mcCmem2 = AstBind (topBinder "mc_cmem2") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (tmcForeignOp "calloc" [intArg 4, intArg 4, voidArg] ["addr"])
      "mcst" 620 [objBinder "mcc" 621]
      (multiCase
        (primOpR "readWord8OffAddr#"
          [AstVar (lIdent "mcc" 621), intArg 0, voidArg]
          ["unlifted"])
        "mcst2" 622 [intBinder "mcb0" 623]
        (multiCase
          (primOpR "writeWord8OffAddr#"
            [AstVar (lIdent "mcc" 621), intArg 10, intArg 9, voidArg]
            ["unlifted"])
          "mcst3" 624 [objBinder "mcw1" 625]
          (multiCase
            (tmcForeignOp "realloc"
              [AstVar (lIdent "mcc" 621), intArg 20, voidArg] ["addr"])
            "mcst4" 626 [objBinder "mcr" 627]
            (multiCase
              (primOpR "readWord8OffAddr#"
                [AstVar (lIdent "mcr" 627), intArg 10, voidArg]
                ["unlifted"])
              "mcst5" 628 [intBinder "mcb10" 629]
              (multiCase
                (primOpR "readWord8OffAddr#"
                  [AstVar (lIdent "mcr" 627), intArg 19, voidArg]
                  ["unlifted"])
                "mcst6" 630 [intBinder "mcb19" 631]
                (multiCase
                  (tmcForeignOp "malloc" [intArg (-1), voidArg] ["addr"])
                  "mcst7" 632 [objBinder "mcq" 633]
                  (multiCase
                    (primOpR "eqAddr#"
                      [AstVar (lIdent "mcq" 633), nullState] ["int"])
                    "mcst8" 634 [intBinder "mcnull" 635]
                    (tmcVoid
                      (tmcForeignOp "free" [AstVar (lIdent "mcr" 627), voidArg] [])
                      636
                      (AstOp (PrimOp "+#")
                        [ AstVar (lIdent "mcnull" 635)
                        , AstVar (lIdent "mcb0" 623)] [intRep] Nothing)))))))))

-- | 'memcpy' to the null address: must fail closed (sim refuses).
mcNullMemcpy :: AstBind
mcNullMemcpy = AstBind (topBinder "mc_nullMemcpy") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "int2Addr#" [intArg 0] ["addr"])
      "mcst" 640 [objBinder "mcz" 641]
      (multiCase
        (tmcForeignOp "malloc" [intArg 8, voidArg] ["addr"])
        "mcst2" 642 [objBinder "mcsrc" 643]
        (multiCase
          (tmcForeignOp "memcpy"
            [ AstVar (lIdent "mcz" 641)
            , AstVar (lIdent "mcsrc" 643)
            , intArg 8, voidArg] ["addr"])
          "mcst3" 644 [objBinder "mcd" 645]
          (intExpr 0)))

-- | Out-of-bounds byte read: must fail closed (sim refuses).
mcOobRead :: AstBind
mcOobRead = AstBind (topBinder "mc_oobRead") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 8, voidArg] ["unlifted"])
      "mcst" 650 [objBinder "mcarr" 651]
      (primOpR "indexWord8Array#"
        [AstVar (lIdent "mcarr" 651), intArg 100] ["int"])

-- | Base-library identity in the synthetic module (the namespace
-- rides @v@ like any other variable).
baseIdent :: String -> String -> AstIdent
baseIdent modName name = AstIdent BindingEntity
  (Just "ghc-internal") (Just modName) "v" name Nothing Nothing

-- | 'MVar' put\/take round trip through the blocking cell: the
-- simulator executes the real 'Monitor' bodies ('Enter'\/'Exit' on
-- the uncontended path) and observes the stored payload.
mcMvar :: AstBind
mcMvar = AstBind (topBinder "mc_mvar") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (primOpR "newEmptyMVar#" [nullState] ["lifted"])
      "mcst" 660 [stateBinder "mcs" 661, objBinder "mcm" 662]
      (multiCase
        (primOpR "putMVar#"
          [AstVar (lIdent "mcm" 662), intArg 42, nullState] ["lifted"])
        "mcst2" 663 [stateBinder "mcs2" 664, objBinder "mcu" 665]
        (multiCase
          (primOpR "takeMVar#"
            [AstVar (lIdent "mcm" 662), nullState] ["lifted"])
          "mcst3" 666 [stateBinder "mcs3" 667, intBinder "mcx" 668]
          (varE (lIdent "mcx" 668))))

-- | 'withFrozenCallStack' over an 'ioError' raise (see Note [Frozen
-- Call Stacks and IO Errors] in 'JstgToCil'): lowers exactly like
-- the bottom itself, so simulation traps loudly instead of
-- producing a value.
mcWfcAbort :: AstBind
mcWfcAbort = AstBind (topBinder "mc_wfcAbort") rhs
  where
    rhs = AstClosure "reentrant" "current" [] [] body intTypeReps Nothing
    body = multiCase
      (AstApp (baseIdent "GHC.Internal.Stack" "withFrozenCallStack")
        [ intArg 0
        , AstVar (baseIdent "GHC.Internal.IO.Exception" "ioError1")
        , intArg 7
        , nullState
        ])
      "mcst" 670 [objBinder "mcw" 671]
      (intExpr 0)

-- | A 'withFrozenCallStack' application whose body observes the
-- stack: refuses loudly instead of materializing evidence.
wfcBodyNegDoc :: AstDoc
wfcBodyNegDoc = AstDoc
  "2.2-draft" "clr-kernels" "Kernels" []
  [AstBindGroup False [wfcBodyNegBind]] [] [] []
  where
    wfcBodyNegBind = AstBind (topBinder "tmcneg_wfcbody") rhs
      where
        rhs = AstClosure "reentrant" "current" [] []
          (AstApp (baseIdent "GHC.Internal.Stack" "withFrozenCallStack")
            [ intArg 0
            , AstVar (baseIdent "GHC.Internal.Stack.Types" "getCallStack")
            ])
          Nothing Nothing

-- | The malloc\/cast kernel document. The 'Cell' table covers the
-- mixed-carrier 'casIntArray#' kernel; every other kernel rides the
-- built-in lanes.
tmcDoc :: AstDoc
tmcDoc = AstDoc
  "2.2-draft" "clr-kernels" "Kernels" []
  [AstBindGroup False
    [ mcSoloNew, mcPairNew, mcCas, mcCopy, mcCmp
    , mcCmem, mcCmem2, mcNullMemcpy, mcOobRead
    , mcMvar, mcWfcAbort
    ]]
  [conDecl "Cell" "CellBox" 1 ["unlifted"]]
  [tyDecl "CellBox" [("Cell", 1)]]
  []

-- | Positive kernel expectations: oracle value per kernel.
tmcSimPositives :: [(String, Integer)]
tmcSimPositives =
  [ ("mc_soloNew", 171)
  , ("mc_pairNew", 77)
  , ("mc_cas", 41)
  , ("mc_copy", 77)
  , ("mc_cmp", 0)
  , ("mc_cmem", 248)
  , ("mc_cmem2", 1)
  , ("mc_mvar", 42)
  ]

-- | Kernels that must fail closed in the simulator (a null-address
-- copy, an out-of-bounds read, and the 'ioError' bottom, which
-- traps instead of producing a value).
tmcSimNegatives :: [String]
tmcSimNegatives = ["mc_nullMemcpy", "mc_oobRead", "mc_wfcAbort"]

-- | Lowering refusals: unknown labels, bogus arities, safe variants,
-- and rep mismatches all stay in the residual stub\/refusal class.
tmcLowerNegatives :: [(String, String, AstDoc)]
tmcLowerNegatives =
  [ ("unknown-label", "foreign", negDoc "mmap" [intArg 8, voidArg] ["addr"])
  , ("malloc-arity", "foreign", negDoc "malloc" [intArg 8, intArg 8, voidArg] ["addr"])
  , ("safe-free", "foreign", negSafeDoc)
  , ("memcpy-reps", "foreign", negDoc "memcpy" [intArg 8, intArg 8, intArg 8, voidArg] [])
  , ("wfc-body", "higher-order", wfcBodyNegDoc)
  ]
  where
    negDoc label args reps = AstDoc
      "2.2-draft" "clr-kernels" "Kernels" [] [AstBindGroup False [negBind label args reps]] [] [] []
    negBind label args reps = AstBind (topBinder ("tmcneg_" ++ label)) rhs
      where
        rhs = AstClosure "reentrant" "current" [] []
          (AstOp (ForeignStatic "ccall" "unsafe" label True) args
            (map AstRep reps) Nothing)
          Nothing Nothing
    negSafeDoc = AstDoc
      "2.2-draft" "clr-kernels" "Kernels" [] [AstBindGroup False [negSafeBind]] [] [] []
    negSafeBind = AstBind (topBinder "tmcneg_safefree") rhs
      where
        rhs = AstClosure "reentrant" "current" [] []
          (AstOp (ForeignStatic "ccall" "safe" "free" True) [intArg 8, voidArg] [] Nothing)
          Nothing Nothing

-- | The malloc\/cast leg: lower, emit, verify, simulate positives and
-- fail-closed negatives, refuse unknown\/misshapen foreign calls, and
-- reject a truncated DLL.
legMbClrMallocCast :: IO Status
legMbClrMallocCast
  | not siblingPresent = skip "mb-clr-malloc-cast" "JstgToCil not landed"
  | otherwise = do
      case lowerDocWithName "tmc" tmcDoc of
        Left why -> failLeg "mb-clr-malloc-cast" ("lower: " ++ why)
        Right asm -> case writeDll asm of
          Left why -> failLeg "mb-clr-malloc-cast" ("write: " ++ why)
          Right dll -> case verifyDll dll of
            Left why -> failLeg "mb-clr-malloc-cast" ("verify: " ++ why)
            Right _ -> case checkSim dll tmcSimPositives of
              Left why -> failLeg "mb-clr-malloc-cast" ("sim: " ++ why)
              Right _ -> case checkSimFail dll tmcSimNegatives of
                Left why -> failLeg "mb-clr-malloc-cast"
                  ("sim-negative: " ++ why)
                Right _ -> case checkLowerNegatives tmcLowerNegatives of
                  Left why -> failLeg "mb-clr-malloc-cast"
                    ("negative: " ++ why)
                  Right _ -> case verifyDll (BS.take 64 dll) of
                    Right _ -> failLeg "mb-clr-malloc-cast"
                      "corrupt dll accepted"
                    Left _ -> pass "mb-clr-malloc-cast"
                      ("simPositives=" ++ show (length tmcSimPositives)
                        ++ " simNegatives=" ++ show (length tmcSimNegatives)
                        ++ " lowerNegatives=" ++ show (length tmcLowerNegatives))
  where
    checkSim :: ByteString -> [(String, Integer)] -> Either String ()
    checkSim _ [] = Right ()
    checkSim dll ((name, want) : rest) =
      case evalMethod dll name [] of
        Left why -> Left (name ++ " eval: " ++ why)
        Right (VInt got)
          | got == want -> checkSim dll rest
          | otherwise -> Left (name ++ " got " ++ show got
              ++ " want " ++ show want)
        Right got -> Left (name ++ " non-integer oracle value: "
          ++ show got)
    checkSimFail :: ByteString -> [String] -> Either String ()
    checkSimFail _ [] = Right ()
    checkSimFail dll (name : rest) =
      case evalMethod dll name [] of
        Left _ -> checkSimFail dll rest
        Right got -> Left (name ++ " unexpectedly succeeded: "
          ++ show got)
    checkLowerNegatives :: [(String, String, AstDoc)]
      -> Either String ()
    checkLowerNegatives [] = Right ()
    checkLowerNegatives ((label, wantClass, doc) : rest) =
      case lowerDocWithName "tmcNeg" doc of
        Right _ -> Left ("negative accepted (" ++ label ++ ")")
        Left why
          | refusalClass why == wantClass -> checkLowerNegatives rest
          | otherwise -> Left ("negative misrefused (" ++ label
              ++ "): " ++ why)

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
-- Strict boot leg: 207\/207 pinned modules through the joint assembly
-- ---------------------------------------------------------------------------

-- | Directories searched by the strict boot leg: explicit @--boot@
-- directories win; otherwise the two canonical boot-archive
-- locations (remote build root and absolute bench path) are
-- auto-discovered. The lenient plan-model fixtures are deliberately
-- excluded: this leg covers real boot-archive modules only.
strictBootDirs :: BootCfg -> [FilePath]
strictBootDirs cfg
  | not (null (cfgBootDirs cfg)) = cfgBootDirs cfg
  | otherwise =
      [ ".build/boot-archive/docs"
      , "/private/tmp/jvm-ghc-bench/.build/boot-archive/docs"
      ]

-- | Parse one boot document with the boot-archive envelope
-- ('bootArchiveAstEnvelope', @envMaxWidth = 32768@): any unreadable,
-- unparseable, or envelope-refused document is @Left@. No skips, no
-- leniency: under the strict leg every file in the directory must be
-- a pinned @2.2-draft@ (or normalized @2.3-draft@) module.
parseBootStrict :: IORef (Map.Map String String) -> FilePath -> IO (Either String AstDoc)
parseBootStrict pool path = do
  content <- try (readFile path) :: IO (Either SomeException String)
  case content of
    Left err -> return (Left ("unreadable: " ++ show err))
    Right text -> case parseJson text of
      Left _ -> return (Left "unparseable")
      Right jval ->
        case readAstDocWithEnvelope bootArchiveAstEnvelope
          (normalizeVersion jval) of
          Left why -> return (Left why)
          Right doc -> do
            doc' <- internDoc pool (doc { astHeader = [] })
            _ <- evaluate (forceDoc doc')
            return (Right doc')

-- | Intern repeated strings across all 207 boot documents so shared
-- unit/module/rep/identifier spellings occupy a single '[Char]' spine.
internDoc :: IORef (Map.Map String String) -> AstDoc -> IO AstDoc
internDoc pool (AstDoc v u m _ items cons tcs exts) = do
  tbl0 <- readIORef pool
  let intern :: Map.Map String String -> String -> (Map.Map String String, String)
      intern tbl s = case Map.lookup s tbl of
        Just s' -> (tbl, s')
        Nothing -> length s `seq` (Map.insert s s tbl, s)
      iMaybe :: Map.Map String String -> Maybe String -> (Map.Map String String, Maybe String)
      iMaybe tbl Nothing = (tbl, Nothing)
      iMaybe tbl (Just s) = let (t1, s') = intern tbl s in (t1, Just s')
      iIdent tbl (AstIdent e u' m' ns n p o) =
        let (t1, u1) = iMaybe tbl u'
            (t2, m1) = iMaybe t1 m'
            (t3, ns1) = intern t2 ns
            (t4, n1) = intern t3 n
            (t5, p1) = iMaybe t4 p
        in (t5, AstIdent e u1 m1 ns1 n1 p1 o)
      iRep tbl (AstRep s) = let (t1, s1) = intern tbl s in (t1, AstRep s1)
      iList :: (Map.Map String String -> a -> (Map.Map String String, a))
            -> Map.Map String String -> [a] -> (Map.Map String String, [a])
      iList _ tbl [] = (tbl, [])
      iList f tbl (x : xs) =
        let (t1, x') = f tbl x
            (t2, xs') = iList f t1 xs
        in x' `seq` (t2, x' : xs')
      iBinder tbl (AstBinder i reps ex) =
        let (t1, i1) = iIdent tbl i
            (t2, reps1) = iList iRep t1 reps
        in (t2, AstBinder i1 reps1 ex)
      iLit tbl lit = case lit of
        NumberLiteral a b ->
          let (t1, a1) = intern tbl a; (t2, b1) = intern t1 b
          in (t2, NumberLiteral a1 b1)
        CharLiteral s -> let (t1, s1) = intern tbl s in (t1, CharLiteral s1)
        StringLiteral s -> (tbl, StringLiteral s)
        NullAddrLiteral -> (tbl, NullAddrLiteral)
        FloatBits s -> let (t1, s1) = intern tbl s in (t1, FloatBits s1)
        DoubleBits s -> let (t1, s1) = intern tbl s in (t1, DoubleBits s1)
        RubbishLiteral reps ->
          let (t1, reps1) = iList iRep tbl reps in (t1, RubbishLiteral reps1)
        LabelLiteral a b ->
          let (t1, a1) = intern tbl a; (t2, b1) = intern t1 b
          in (t2, LabelLiteral a1 b1)
      iArg tbl (AstVar i) = let (t1, i1) = iIdent tbl i in (t1, AstVar i1)
      iArg tbl (AstLitArg l) = let (t1, l1) = iLit tbl l in (t1, AstLitArg l1)
      iOp tbl op = case op of
        PrimOp s -> let (t1, s1) = intern tbl s in (t1, PrimOp s1)
        PrimCall a b ->
          let (t1, a1) = intern tbl a; (t2, b1) = intern t1 b in (t2, PrimCall a1 b1)
        ForeignDynamic a b ->
          let (t1, a1) = intern tbl a; (t2, b1) = intern t1 b in (t2, ForeignDynamic a1 b1)
        ForeignStatic a b c d ->
          let (t1, a1) = intern tbl a; (t2, b1) = intern t1 b; (t3, c1) = intern t2 c
          in (t3, ForeignStatic a1 b1 c1 d)
      iAltType tbl PolyAlt = (tbl, PolyAlt)
      iAltType tbl (MultiAlt n) = (tbl, MultiAlt n)
      iAltType tbl (AlgAlt i) = let (t1, i1) = iIdent tbl i in (t1, AlgAlt i1)
      iAltType tbl (PrimAlt r) = let (t1, r1) = iRep tbl r in (t1, PrimAlt r1)
      iAltCon tbl DefaultAlt = (tbl, DefaultAlt)
      iAltCon tbl (DataAlt i) = let (t1, i1) = iIdent tbl i in (t1, DataAlt i1)
      iAltCon tbl (LitAlt l) = let (t1, l1) = iLit tbl l in (t1, LitAlt l1)
      iAlt tbl (AstAlt c bs e) =
        let (t1, c1) = iAltCon tbl c
            (t2, bs1) = iList iBinder t1 bs
            (t3, e1) = iExpr t2 e
        in (t3, AstAlt c1 bs1 e1)
      iExpr tbl expr = case expr of
        AstApp f args ->
          let (t1, f1) = iIdent tbl f; (t2, args1) = iList iArg t1 args
          in (t2, AstApp f1 args1)
        AstLit l -> let (t1, l1) = iLit tbl l in (t1, AstLit l1)
        AstCon c args repss ->
          let (t1, c1) = iIdent tbl c
              (t2, args1) = iList iArg t1 args
              (t3, repss1) = iList (iList iRep) t2 repss
          in (t3, AstCon c1 args1 repss1)
        AstOp op args reps ty ->
          let (t1, op1) = iOp tbl op
              (t2, args1) = iList iArg t1 args
              (t3, reps1) = iList iRep t2 reps
              (t4, ty1) = case ty of
                Nothing -> (t3, Nothing)
                Just i -> let (ta, i1) = iIdent t3 i in (ta, Just i1)
          in (t4, AstOp op1 args1 reps1 ty1)
        AstCase s b t alts ->
          let (t1, s1) = iExpr tbl s
              (t2, b1) = iBinder t1 b
              (t3, at1) = iAltType t2 t
              (t4, alts1) = iList iAlt t3 alts
          in (t4, AstCase s1 b1 at1 alts1)
        AstLet recF binds body ->
          let (t1, binds1) = iList iBind tbl binds
              (t2, body1) = iExpr t1 body
          in (t2, AstLet recF binds1 body1)
        AstLetNoEscape recF binds body ->
          let (t1, binds1) = iList iBind tbl binds
              (t2, body1) = iExpr t1 body
          in (t2, AstLetNoEscape recF binds1 body1)
        AstTick s e ->
          let (t1, s1) = intern tbl s; (t2, e1) = iExpr t1 e
          in (t2, AstTick s1 e1)
      iRhs tbl (AstClosure u' c f args body trs de) =
        let (t1, u1) = intern tbl u'
            (t2, c1) = intern t1 c
            (t3, f1) = iList iIdent t2 f
            (t4, args1) = iList iBinder t3 args
            (t5, body1) = iExpr t4 body
            (t6, trs1) = case trs of
              Nothing -> (t5, Nothing)
              Just rs -> let (ta, rs1) = iList iRep t5 rs in (ta, Just rs1)
        in (t6, AstClosure u1 c1 f1 args1 body1 trs1 de)
      iRhs tbl (AstConRhs s i args strs) =
        let (t1, s1) = intern tbl s
            (t2, i1) = iIdent t1 i
            (t3, args1) = iList iArg t2 args
            (t4, strs1) = case strs of
              Nothing -> (t3, Nothing)
              Just ss -> let (ta, ss1) = iList intern t3 ss in (ta, Just ss1)
        in (t4, AstConRhs s1 i1 args1 strs1)
      iBind tbl (AstBind b rhs) =
        let (t1, b1) = iBinder tbl b; (t2, rhs1) = iRhs t1 rhs
        in (t2, AstBind b1 rhs1)
      iItem tbl (AstBindGroup recF binds) =
        let (t1, binds1) = iList iBind tbl binds in (t1, AstBindGroup recF binds1)
      iItem tbl (AstString b s) =
        let (t1, b1) = iBinder tbl b in (t1, AstString b1 s)
      iCon tbl (AstConstructor c t tag n layout) =
        let (t1, c1) = iIdent tbl c
            (t2, ty1) = iIdent t1 t
            (t3, lay1) = case layout of
              FieldReps reps -> let (ta, r1) = iList iRep t2 reps in (ta, FieldReps r1)
              UnboxedLayout s -> let (ta, s1) = intern t2 s in (ta, UnboxedLayout s1)
        in (t3, AstConstructor c1 ty1 tag n lay1)
      iTycon tbl (AstTycon t cs) =
        let (t1, ty1) = iIdent tbl t
            (t2, cs1) = iList (\tb (i, n) -> let (tc, i1) = iIdent tb i in (tc, (i1, n))) t1 cs
        in (t2, AstTycon ty1 cs1)
      iExt tbl (AstExternal i n a b reps ex) =
        let (t1, i1) = iIdent tbl i
            (t2, a1) = intern t1 a
            (t3, b1) = intern t2 b
            (t4, reps1) = case reps of
              Nothing -> (t3, Nothing)
              Just rs -> let (ta, r1) = iList iRep t3 rs in (ta, Just r1)
        in (t4, AstExternal i1 n a1 b1 reps1 ex)
      (tb1, docV) = intern tbl0 v
      (tb2, docU) = intern tb1 u
      (tb3, docM) = intern tb2 m
      (tb4, docItems) = iList iItem tb3 items
      (tb5, docCons) = iList iCon tb4 cons
      (tb6, docTcs) = iList iTycon tb5 tcs
      (tbF, docExts) = iList iExt tb6 exts
  Map.size tbF `seq` writeIORef pool tbF
  return (AstDoc docV docU docM [] docItems docCons docTcs docExts)

-- | Strictly evaluate a decoded boot document. Every field (including
-- retained header 'JVal's and every embedded 'String' spine) is forced
-- so no parse thunk survives to pin the raw input.
forceDoc :: AstDoc -> ()
forceDoc (AstDoc v u m h items cons tcs exts) =
  forceStr v `seq` forceStr u `seq` forceStr m `seq`
  forcePairs h `seq` forceItems items `seq` forceCons cons `seq`
  forceTycons tcs `seq` forceExts exts `seq` ()
  where
    forceStr :: String -> ()
    forceStr s = length s `seq` ()
    forceMaybe :: (a -> ()) -> Maybe a -> ()
    forceMaybe _ Nothing = ()
    forceMaybe f (Just x) = f x `seq` ()
    forceJVal :: JVal -> ()
    forceJVal JNull = ()
    forceJVal (JBool _) = ()
    forceJVal (JNum s) = forceStr s
    forceJVal (JStr s) = forceStr s
    forceJVal (JArr vs) = foldr (seq . forceJVal) () vs
    forceJVal (JObj kvs) = forcePairs kvs
    forcePairs :: [(String, JVal)] -> ()
    forcePairs = foldr (\(k2, j) r -> forceStr k2 `seq` forceJVal j `seq` r) ()
    forceItems :: [AstItem] -> ()
    forceItems = foldr (seq . forceItem) ()
    forceItem :: AstItem -> ()
    forceItem (AstBindGroup _ binds) = forceBinds binds
    forceItem (AstString b s) = forceBinder b `seq` forceStr s
    forceBinds :: [AstBind] -> ()
    forceBinds = foldr (seq . forceBind) ()
    forceBind :: AstBind -> ()
    forceBind (AstBind b rhs) = forceBinder b `seq` forceRhs rhs
    forceBinder :: AstBinder -> ()
    forceBinder (AstBinder i reps ex) =
      forceIdent i `seq` forceReps reps `seq` ex `seq` ()
    forceIdent :: AstIdent -> ()
    forceIdent (AstIdent e u' m' ns n p o) =
      e `seq` forceMaybe forceStr u' `seq` forceMaybe forceStr m' `seq`
      forceStr ns `seq` forceStr n `seq` forceMaybe forceStr p `seq`
      forceMaybe (\w -> w `seq` ()) o `seq` ()
    forceReps :: [AstRep] -> ()
    forceReps = foldr (\(AstRep s) r -> forceStr s `seq` r) ()
    forceRhs :: AstRhs -> ()
    forceRhs (AstClosure u' c f args body trs de) =
      forceStr u' `seq` forceStr c `seq` forceIdents f `seq`
      forceBinders args `seq` forceExpr body `seq`
      forceMaybe forceReps trs `seq` de `seq` ()
    forceRhs (AstConRhs s i args strs) =
      forceStr s `seq` forceIdent i `seq` forceArgs args `seq`
      forceMaybe (foldr (seq . forceStr) ()) strs `seq` ()
    forceBinders :: [AstBinder] -> ()
    forceBinders = foldr (seq . forceBinder) ()
    forceIdents :: [AstIdent] -> ()
    forceIdents = foldr (seq . forceIdent) ()
    forceExpr :: AstExpr -> ()
    forceExpr (AstApp f args) = forceIdent f `seq` forceArgs args
    forceExpr (AstLit l) = forceLit l
    forceExpr (AstCon c args repss) =
      forceIdent c `seq` forceArgs args `seq`
      foldr (seq . forceReps) () repss
    forceExpr (AstOp op args reps ty) =
      forceOp op `seq` forceArgs args `seq` forceReps reps `seq`
      forceMaybe forceIdent ty
    forceExpr (AstCase s b t alts) =
      forceExpr s `seq` forceBinder b `seq` forceAltType t `seq`
      forceAlts alts
    forceExpr (AstLet _ binds body) =
      forceBinds binds `seq` forceExpr body
    forceExpr (AstLetNoEscape _ binds body) =
      forceBinds binds `seq` forceExpr body
    forceExpr (AstTick s e) = forceStr s `seq` forceExpr e
    forceArgs :: [AstArg] -> ()
    forceArgs = foldr (seq . forceArg) ()
    forceArg :: AstArg -> ()
    forceArg (AstVar i) = forceIdent i
    forceArg (AstLitArg l) = forceLit l
    forceLit :: AstLiteral -> ()
    forceLit (NumberLiteral a b) = forceStr a `seq` forceStr b
    forceLit (CharLiteral s) = forceStr s
    forceLit (StringLiteral s) = forceStr s
    forceLit NullAddrLiteral = ()
    forceLit (FloatBits s) = forceStr s
    forceLit (DoubleBits s) = forceStr s
    forceLit (RubbishLiteral reps) = forceReps reps
    forceLit (LabelLiteral a b) = forceStr a `seq` forceStr b
    forceOp :: AstOperation -> ()
    forceOp (PrimOp s) = forceStr s
    forceOp (PrimCall a b) = forceStr a `seq` forceStr b
    forceOp (ForeignDynamic a b) = forceStr a `seq` forceStr b
    forceOp (ForeignStatic a b c d) =
      forceStr a `seq` forceStr b `seq` forceStr c `seq` d `seq` ()
    forceAltType :: AstAltType -> ()
    forceAltType PolyAlt = ()
    forceAltType (MultiAlt n) = n `seq` ()
    forceAltType (AlgAlt i) = forceIdent i
    forceAltType (PrimAlt r) = (\(AstRep s) -> forceStr s) r
    forceAlts :: [AstAlt] -> ()
    forceAlts = foldr (seq . forceAlt) ()
    forceAlt :: AstAlt -> ()
    forceAlt (AstAlt c binders e) =
      forceAltCon c `seq` forceBinders binders `seq` forceExpr e
    forceAltCon :: AstAltCon -> ()
    forceAltCon DefaultAlt = ()
    forceAltCon (DataAlt i) = forceIdent i
    forceAltCon (LitAlt l) = forceLit l
    forceCons :: [AstConstructor] -> ()
    forceCons = foldr (seq . forceCon) ()
    forceCon :: AstConstructor -> ()
    forceCon (AstConstructor c t tag n layout) =
      forceIdent c `seq` forceIdent t `seq` tag `seq` n `seq`
      forceLayout layout
    forceLayout :: ConstructorLayout -> ()
    forceLayout (FieldReps reps) = forceReps reps
    forceLayout (UnboxedLayout s) = forceStr s
    forceTycons :: [AstTycon] -> ()
    forceTycons = foldr (seq . forceTycon) ()
    forceTycon :: AstTycon -> ()
    forceTycon (AstTycon t cs) =
      forceIdent t `seq`
      foldr (\(i, n) r -> forceIdent i `seq` n `seq` r) () cs
    forceExts :: [AstExternal] -> ()
    forceExts = foldr (seq . forceExt) ()
    forceExt :: AstExternal -> ()
    forceExt (AstExternal i n a b reps ex) =
      forceIdent i `seq` n `seq` forceStr a `seq` forceStr b `seq`
      forceMaybe forceReps reps `seq` ex `seq` ()

-- | The strict boot-archive leg. Every @.jstg.json@ document found
-- must parse under the boot envelope (@0@ failures, @0@ skips), all
-- must lower jointly into the @GhcClr.Boot@ assembly with an empty
-- refusal list, and the emitted DLL must verify plus re-emit
-- byte-identically. A missing corpus skips cleanly only without
-- @--require-boot@; with it, the corpus must hold exactly the 207
-- pinned modules, all lowered and verified.
legBoot207 :: BootCfg -> IO Status
legBoot207 cfg
  | not siblingPresent =
      skip "boot-207-dll" "JstgToCil/GhcClrRtsGen not landed"
  | otherwise = do
      files <- findJstgFiles (strictBootDirs cfg)
      let sorted = sort files
      if null sorted
        then if cfgRequireBoot cfg
          then failLeg "boot-207-dll"
            ("no .jstg.json documents under "
              ++ show (strictBootDirs cfg))
          else skip "boot-207-dll"
            ("no .jstg.json under " ++ show (strictBootDirs cfg))
        else do
          pool <- newIORef Map.empty
          parsed <- mapM (parseBootStrict pool) sorted
          writeIORef pool Map.empty
          case [(f, why) | (f, Left why) <- zip sorted parsed] of
            ((f, why) : _) -> failLeg "boot-207-dll"
              (f ++ ": parse: " ++ why)
            [] -> do
              let docs = [d | Right d <- parsed]
              nDocs <- evaluate (length docs)
              nBinds <- evaluate (bindCount docs)
              if cfgRequireBoot cfg && nDocs /= 207
                then failLeg "boot-207-dll"
                  ("want 207 boot modules, found " ++ show nDocs)
                else case lowerBootAssembly "GhcClr.Boot" docs of
                  Left why -> failLeg "boot-207-dll"
                    ("lowerBootAssembly: " ++ why)
                  Right (asm, refusals)
                    | not (null refusals) -> failLeg "boot-207-dll"
                        ("refusals (" ++ show (length refusals) ++ "): "
                          ++ show (take 5 refusals))
                    | otherwise ->
                        let first = writeDll asm
                            second = writeDll asm
                        in case (first, second) of
                          (Left why, _) -> failLeg "boot-207-dll"
                            ("writeDll: " ++ why)
                          (_, Left why) -> failLeg "boot-207-dll"
                            ("re-emit: " ++ why)
                          (Right dll, Right dll2)
                            | dll /= dll2 -> failLeg "boot-207-dll"
                                "re-emission differed"
                            | otherwise -> case verifyDll dll of
                                Left why -> failLeg "boot-207-dll"
                                  ("verifyDll: " ++ why)
                                Right _ -> pass "boot-207-dll"
                                  (show nDocs ++ "/"
                                    ++ show nDocs
                                    ++ " boot modules lowered and verified, "
                                    ++ show nBinds
                                    ++ " bindings, "
                                    ++ show (BS.length dll)
                                    ++ " bytes, re-emission byte-identical, "
                                    ++ "0 failures, 0 skips")
  where
    -- | Total top-level binding count (linear fold; no per-binding
    -- lookups, so the 18,508-binding @GHC.Internal.Classes@ stays
    -- @O(N log N)@ downstream through the lowerer's sorted plans).
    bindCount :: [AstDoc] -> Int
    bindCount = sum . map countBinds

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
  args <- getArgs
  cfg <- case parseArgs args of
    Left why -> do
      putStrLn ("usage: cil-writer-check [--boot DIR]... [--require-boot]")
      putStrLn ("error: " ++ why)
      exitFailure
    Right c -> return c
  putStrLn "CilDllWriterCheck: CLR Phase-2B CIL writer suite"
  putStrLn ("  sibling lowerer: "
    ++ (if siblingPresent then "present" else "absent (NO_SIBLING fallback)"))
  putStrLn ("  kernels: " ++ show kernelNames)
  putStrLn ("  phase2b kernels: " ++ show phase2bKernelNames)
  putStrLn ("  boot: dirs=" ++ show (strictBootDirs cfg)
    ++ " requireBoot=" ++ show (cfgRequireBoot cfg))
  r1 <- runLeg "oracle-selftest" legSelfTest
  r2 <- runLeg "verifier-negatives" legNegatives
  r3 <- runLeg "runtimeconfig" legRuntimeConfig
  r3b <- runLeg "element-type-codes" legElementTypes
  r4 <- runLeg "determinism" legDeterminismSelf
  r5 <- runLeg "rts-assembly" legRts
  r5b <- runLeg "rts-phase2b" legRtsPhase2b
  r6 <- runLeg "lower-smoke" legLowerSmoke
  r6b <- runLeg "foreign-clock" legForeignClock
  r6c <- runLeg "word64-sub" legWord64Sub
  r6d <- runLeg "mb-clr-tier4-opt" legMbClrTier4Opt
  r6e <- runLeg "mb-clr-tier4-word8-chr" legMbClrTier4Word8Chr
  r6f <- runLeg "mb-clr-malloc-cast" legMbClrMallocCast
  (r7, r8, r9, r10, liveDlls) <- siblingLegs
  r10b <- runLeg "phase2b-kernels" legPhase2bKernels
  r11 <- runLeg "live-tools" (legLive liveDlls)
  r12 <- runLeg "boot-probe" legBootProbe
  r13 <- runLeg "boot-207-dll" (legBoot207 cfg)
  let results =
        [r1, r2, r3, r3b, r4, r5, r5b, r6, r6b, r6c, r6d, r6e, r6f, r7, r8, r9, r10, r10b, r11, r12, r13]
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

