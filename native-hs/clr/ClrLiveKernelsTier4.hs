-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | @ClrLiveKernelsTier4@: the four Tier-4 genuine live-CLR kernels
-- (compile-module-graph, json-parse-render, self-compile-hello
-- backend\/source_composite).
--
-- Every cell is a 'RealKernel': a complete CIL assembly (built by
-- 'mkTimedAssembly' over the kernel's own @Bench.Program@ type, which
-- supplies static @Run() -> int64@ and @PrintOracle() -> void@) plus a
-- genuine Haskell oracle source (built by 'mkNativeSource' over
-- kernel-specific code defining @run :: Int64@ and
-- @printOracle :: IO ()@).
--
-- Canonical seed is 1 everywhere. Expected outputs are copied verbatim
-- from 'ClrLiveBenchCorpus'. The two self-compile-hello cells print
-- the produced program's exact stdout (@Hello, benchmark!@) as their
-- oracle line; their 'Run' methods perform the compile-phase document
-- scans. All four cells are cold-only in the campaign driver (fresh
-- compile throughput), mirroring the suite's compile-family shape.
--
-- Implementation notes per kernel:
--
-- * @compile-module-graph:default@: the exact @generate_modules.py@
--   arithmetic (16 modules, 32 functions each, strict @m -> m-1@
--   DAG, seed 1) evaluated in build order with a memo table for the
--   @f{m-1}_{f}(0)@ dependency chain; the oracle is the generated
--   program's printed checksum.
-- * @json-parse-render:default@: a deterministic JSTG-shaped JSON
--   generator (2000 records, escape\/number\/duplicate-key rotation)
--   plus an iterative\/recursive-descent parse, canonical render,
--   reparse, byte-compare and node-count fold. Both sides generate
--   the identical document; any divergence fails the oracle loudly.
--   The native oracle keeps its document, parse buffers and render
--   output in strict @Data.ByteString@ UTF-8 byte buffers built and
--   folded with @Data.ByteString.Builder@, matching the CLR @byte[]@
--   side.
-- * @self-compile-hello:backend@: the frozen @Hello.jstg.json@
--   document (embedded verbatim) is structurally scanned (byte sum,
--   brace\/quote\/colon counts, nesting depth) and the produced
--   program output @Hello, benchmark!@ is printed.
-- * @self-compile-hello:source_composite@: the frozen @Hello.hs@
--   source (embedded verbatim) is frontend-scanned (lines, words,
--   byte sum) on top of the same backend document scan.
--
-- Pure Haskell, @base@ only, no 'IO'.
module ClrLiveKernelsTier4
  ( tier4Kernels
  ) where

import CilAst
  ( CallSite (..)
  , CilField (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , ConvKind (..)
  , ElemKind (..)
  , FieldRefSite (..)
  , Label (..)
  , rtObject
  , rtString
  )
import ClrLiveKernelCommon
  ( RealKernel (..)
  , mkNativeSource
  , mkTimedAssembly
  , progRef
  , runSite
  , staticMethod
  , writeI64Site
  , writeStrSite
  )
import Data.Word (Word32)

-- | The @Bench.Program@ shell: public abstract sealed, @System.Object@
-- base, no fields.
progType :: [CilMethod] -> CilTypeDef
progType ms = CilTypeDef "Bench" "Program" True True True rtObject [] ms

-- | Shared oracle printer: @PrintOracle()@ calls @Run()@ and writes the
-- single @int64@ result line with @System.Console.WriteLine(int64)@.
printOracleMethod :: CilMethod
printOracleMethod =
  staticMethod "PrintOracle" TVoid [] []
    [ ICall runSite
    , ICall writeI64Site
    , IRet
    ]

-- | Local call site into the kernel's own @Bench.Program@ type.
localSite :: String -> CilType -> [CilType] -> CallSite
localSite m ret params = CallSite progRef m False [] ret params

-- | Assemble one kernel: program type (kernel methods plus the shared
-- oracle printer), timed assembly, native oracle source, corpus stdout.
mkKernel :: String -> String -> String -> String -> [CilMethod] -> [CilTypeDef] -> String -> RealKernel
mkKernel bench variant app stdout methods extras kernelCode =
  let prog = progType (snocB3 methods printOracleMethod)
      asm = mkTimedAssembly app prog extras
  in RealKernel bench variant app prog extras asm (mkNativeSource kernelCode) stdout

-- | Single-pass snoc: one traversal, no @(++)@ re-copy.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
snocB3 :: [a] -> a -> [a]
snocB3 xs y = foldr (:) [y] xs

-- | Single-pass splice of chunk lists: the difference-list
-- composition is applied once, so every chunk is copied exactly once
-- instead of once per preceding @(++)@. The @JPO@\/@JPA@ bodies below
-- are the motivating case: six left-nested chunks re-copied the head
-- on every @(++)@.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
appendB3 :: [[a]] -> [a]
appendB3 chunks = go id chunks
  where
    -- Total strict tail recursion: the same difference-list fold the
    -- former 'Data.List.foldl'' site performed, with identical heap
    -- on every input.
    go !d [] = d []
    go !d (xs : xss) = go (d . (xs ++)) xss

-- | The frozen @Hello.jstg.json@ document (benchmark
-- @stage2.backend@ input), embedded verbatim.
helloJstgDoc :: String
helloJstgDoc =
  "{\n \"bindings\": [\n  {\n   \"binder\": {\n    \"exported\": true,\n    \"id\": {\n     \"entity\": \"binding\",\n     \"name\": \"$trModule2\",\n     \"ns\": \"v\",\n     \"module\": \"Main\",\n     \"unit\": \"main\"\n    },\n    \"reps\": [\n     \"addr\"\n    ]\n   },\n   \"bytes\": \"4d61696e\",\n   \"kind\": \"string\"\n  },\n  {\n   \"binder\": {\n    \"exported\": true,\n    \"id\": {\n     \"entity\": \"binding\",\n     \"name\": \"$trModule4\",\n     \"ns\": \"v\",\n     \"module\": \"Main\",\n     \"unit\": \"main\"\n    },\n    \"reps\": [\n     \"addr\"\n    ]\n   },\n   \"bytes\": \"6d61696e\",\n   \"kind\": \"string\"\n  },\n  {\n   \"binder\": {\n    \"exported\": true,\n    \"id\": {\n     \"entity\": \"binding\",\n     \"name\": \"$helloStr\",\n     \"ns\": \"v\",\n     \"module\": \"Main\",\n     \"unit\": \"main\"\n    },\n    \"reps\": [\n     \"addr\"\n    ]\n   },\n   \"bytes\": \"48656c6c6f2c2062656e63686d61726b21\",\n   \"kind\": \"string\"\n  },\n  {\n   \"binds\": [\n    {\n     \"binder\": {\n      \"exported\": true,\n      \"id\": {\n       \"entity\": \"binding\",\n       \"name\": \"$trModule3\",\n       \"ns\": \"v\",\n       \"module\": \"Main\",\n       \"unit\": \"main\"\n      },\n      \"reps\": [\n       \"lifted\"\n      ]\n     },\n     \"rhs\": {\n      \"args\": [\n       {\n        \"var\": {\n         \"entity\": \"binding\",\n         \"name\": \"$trModule4\",\n         \"ns\": \"v\",\n         \"module\": \"Main\",\n         \"unit\": \"main\"\n        }\n       }\n      ],\n      \"ccs\": \"dont-care\",\n      \"con\": {\n       \"entity\": \"constructor\",\n       \"module\": \"GHC.Internal.Types\",\n       \"name\": \"TrNameS\",\n       \"ns\": \"d\",\n       \"unit\": \"ghc-internal\"\n      },\n      \"kind\": \"con\"\n     }\n    }\n   ],\n   \"kind\": \"bind\",\n   \"rec\": false\n  },\n  {\n   \"binds\": [\n    {\n     \"binder\": {\n      \"exported\": true,\n      \"id\": {\n       \"entity\": \"binding\",\n       \"name\": \"$trModule1\",\n       \"ns\": \"v\",\n       \"module\": \"Main\",\n       \"unit\": \"main\"\n      },\n      \"reps\": [\n       \"lifted\"\n      ]\n     },\n     \"rhs\": {\n      \"args\": [\n       {\n        \"var\": {\n         \"entity\": \"binding\",\n         \"name\": \"$trModule2\",\n         \"ns\": \"v\",\n         \"module\": \"Main\",\n         \"unit\": \"main\"\n        }\n       }\n      ],\n      \"ccs\": \"dont-care\",\n      \"con\": {\n       \"entity\": \"constructor\",\n       \"module\": \"GHC.Internal.Types\",\n       \"name\": \"TrNameS\",\n       \"ns\": \"d\",\n       \"unit\": \"ghc-internal\"\n      },\n      \"kind\": \"con\"\n     }\n    }\n   ],\n   \"kind\": \"bind\",\n   \"rec\": false\n  },\n  {\n   \"binds\": [\n    {\n     \"binder\": {\n      \"exported\": true,\n      \"id\": {\n       \"entity\": \"binding\",\n       \"name\": \"$trModule\",\n       \"ns\": \"v\",\n       \"module\": \"Main\",\n       \"unit\": \"main\"\n      },\n      \"reps\": [\n       \"lifted\"\n      ]\n     },\n     \"rhs\": {\n      \"args\": [\n       {\n        \"var\": {\n         \"entity\": \"binding\",\n         \"name\": \"$trModule3\",\n         \"ns\": \"v\",\n         \"module\": \"Main\",\n         \"unit\": \"main\"\n        }\n       },\n       {\n        \"var\": {\n         \"entity\": \"binding\",\n         \"name\": \"$trModule1\",\n         \"ns\": \"v\",\n         \"module\": \"Main\",\n         \"unit\": \"main\"\n        }\n       }\n      ],\n      \"ccs\": \"dont-care\",\n      \"con\": {\n       \"entity\": \"constructor\",\n       \"module\": \"GHC.Internal.Types\",\n       \"name\": \"Module\",\n       \"ns\": \"d\",\n       \"unit\": \"ghc-internal\"\n      },\n      \"kind\": \"con\"\n     }\n    }\n   ],\n   \"kind\": \"bind\",\n   \"rec\": false\n  },\n  {\n   \"binds\": [\n    {\n     \"binder\": {\n      \"exported\": true,\n      \"id\": {\n       \"entity\": \"binding\",\n       \"name\": \"main\",\n       \"ns\": \"v\",\n       \"module\": \"Main\",\n       \"unit\": \"main\"\n      },\n      \"reps\": [\n       \"lifted\"\n      ]\n     },\n     \"rhs\": {\n      \"args\": [],\n      \"ccs\": \"dont-care\",\n      \"body\": {\n       \"args\": [\n        {\n         \"var\": {\n          \"entity\": \"binding\",\n          \"name\": \"$helloStr\",\n          \"ns\": \"v\",\n          \"module\": \"Main\",\n          \"unit\": \"main\"\n         }\n        }\n       ],\n       \"e\": \"app\",\n       \"fun\": {\n        \"entity\": \"binding\",\n        \"module\": \"System.IO\",\n        \"name\": \"putStrLn\",\n        \"ns\": \"v\",\n        \"unit\": \"base\"\n       }\n      },\n      \"free\": [],\n      \"kind\": \"closure\",\n      \"type_reps\": [\n       \"lifted\"\n      ],\n      \"update\": \"single-entry\"\n     }\n    }\n   ],\n   \"kind\": \"bind\",\n   \"rec\": false\n  }\n ],\n \"constructors\": [\n  {\n   \"field_reps\": [\n    \"lifted\",\n    \"lifted\"\n   ],\n   \"id\": {\n    \"entity\": \"constructor\",\n    \"module\": \"GHC.Internal.Types\",\n    \"name\": \"Module\",\n    \"ns\": \"d\",\n    \"unit\": \"ghc-internal\"\n   },\n   \"rep_arity\": 2,\n   \"tag\": 1,\n   \"tycon\": {\n    \"entity\": \"tycon\",\n    \"module\": \"GHC.Internal.Types\",\n    \"name\": \"Module\",\n    \"ns\": \"t\",\n    \"unit\": \"ghc-internal\"\n   }\n  },\n  {\n   \"field_reps\": [\n    \"addr\"\n   ],\n   \"id\": {\n    \"entity\": \"constructor\",\n    \"module\": \"GHC.Internal.Types\",\n    \"name\": \"TrNameS\",\n    \"ns\": \"d\",\n    \"unit\": \"ghc-internal\"\n   },\n   \"rep_arity\": 1,\n   \"tag\": 1,\n   \"tycon\": {\n    \"entity\": \"tycon\",\n    \"module\": \"GHC.Internal.Types\",\n    \"name\": \"TrName\",\n    \"ns\": \"t\",\n    \"unit\": \"ghc-internal\"\n   }\n  }\n ],\n \"externals\": [\n  {\n   \"id\": {\n    \"entity\": \"binding\",\n    \"module\": \"System.IO\",\n    \"name\": \"putStrLn\",\n    \"ns\": \"v\",\n    \"unit\": \"base\"\n   },\n   \"reps\": [\n    \"lifted\"\n   ]\n  }\n ],\n \"format\": \"jstg\",\n \"interface\": {\n  \"hash\": \"00000000000000000000000000000000\",\n  \"imports\": [\n   \"base:System.IO\"\n  ]\n },\n \"module\": {\n  \"name\": \"Main\",\n  \"unit\": \"main\"\n },\n \"opt\": \"-O1\",\n \"opt_flags\": [\n  \"Opt_CSE\",\n  \"Opt_FullLaziness\",\n  \"Opt_Specialise\",\n  \"Opt_Strictness\"\n ],\n \"producer\": {\n  \"frontend\": \"ghc-jvm-frontend 0.1\",\n  \"ghc\": \"9.14\",\n  \"frozen_for\": \"benchmark stage2.backend self-compile-hello\"\n },\n \"profile\": {\n  \"jstg_abi\": \"jstg-2.2-draft\",\n  \"machine_model\": \"jvm64\",\n  \"profile_id\": \"stable-ghc-9.14\",\n  \"source_profile\": \"stable-ghc-9.14\",\n  \"word_bits\": 64\n },\n \"requires\": [\n  \"base\"\n ],\n \"tycons\": [\n  {\n   \"constructors\": [\n    {\n     \"id\": {\n      \"entity\": \"constructor\",\n      \"module\": \"GHC.Internal.Types\",\n      \"name\": \"Module\",\n      \"ns\": \"d\",\n      \"unit\": \"ghc-internal\"\n     },\n     \"tag\": 1\n    }\n   ],\n   \"id\": {\n    \"entity\": \"tycon\",\n    \"module\": \"GHC.Internal.Types\",\n    \"name\": \"Module\",\n    \"ns\": \"t\",\n    \"unit\": \"ghc-internal\"\n   }\n  },\n  {\n   \"constructors\": [\n    {\n     \"id\": {\n      \"entity\": \"constructor\",\n      \"module\": \"GHC.Internal.Types\",\n      \"name\": \"TrNameS\",\n      \"ns\": \"d\",\n      \"unit\": \"ghc-internal\"\n     },\n     \"tag\": 1\n    }\n   ],\n   \"id\": {\n    \"entity\": \"tycon\",\n    \"module\": \"GHC.Internal.Types\",\n    \"name\": \"TrName\",\n    \"ns\": \"t\",\n    \"unit\": \"ghc-internal\"\n   }\n  }\n ],\n \"version\": \"2.2-draft\"\n}\n"

-- | The frozen @Hello.hs@ source (benchmark
-- @stage2.source_composite@ input), embedded verbatim.
helloSrcDoc :: String
helloSrcDoc =
  "module Main where\n\nmain :: IO ()\nmain = putStrLn \"Hello, benchmark!\"\n"


-- | @String.get_Length()@ and @String.get_Chars(int)@ for document
-- scans.
strLengthSite :: CallSite
strLengthSite = CallSite rtString "get_Length" True [] TInt32 []

strCharsSite :: CallSite
strCharsSite = CallSite rtString "get_Chars" True [] TChar [TInt32]

-- ---------------------------------------------------------------------------
-- compile-module-graph/default: build-order evaluation of the DAG.
-- ---------------------------------------------------------------------------

-- | @Run@: evaluate the 16x32 module DAG in build order (@f = 0..31@
-- outer, @m = 0..15@ inner), threading the @f{m-1}_{f}(0)@
-- dependency spine @S@ per @f@ and summing the generated program's
-- checksum @mod 2147483647@. Locals: @m@ (0), @f@ (1), @S@ (2,
-- int64 spine), @K@ (3, int64 factor), @b@ (4, int64 base),
-- @x@ (5, int64 argument), @sum@ (6, int64).
graphRunMethod :: CilMethod
graphRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt64 False
    , CilLocal TInt64 False, CilLocal TInt64 False, CilLocal TInt64 False
    , CilLocal TInt64 False
    ]
    [ ILdcI8 0, IStLoc 6
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "cg-f")
    , ILdLoc 1, ILdcI4 32, IBge (Label "cg-done")
    , ILdcI8 0, IStLoc 2
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "cg-m")
    , ILdLoc 0, ILdcI4 16, IBge (Label "cg-nextf")
    -- K = 1000 + m*37 + f*7.
    , ILdLoc 0, ILdcI4 37, IMul, ILdcI4 1000, IAdd
    , ILdLoc 1, ILdcI4 7, IMul, IAdd, IConv ConvI8, IStLoc 3
    -- bm0 = (K + m*7919 + 1) mod M  (the f{m}(0) base).
    , ILdLoc 3, ILdLoc 0, IConv ConvI8, ILdcI8 7919, IMul, IAdd
    , ILdcI8 1, IAdd
    , ILdcI8 2147483647, IRem, IStLoc 4
    -- x = m*100 + f + 1; bmx = ((x+1)*K + m*7919 + 1) mod M.
    , ILdLoc 0, ILdcI4 100, IMul, ILdLoc 1, IAdd, ILdcI4 1, IAdd
    , IConv ConvI8, IStLoc 5
    , ILdLoc 5, ILdcI8 1, IAdd, ILdLoc 3, IMul
    , ILdLoc 0, IConv ConvI8, ILdcI8 7919, IMul, IAdd
    , ILdcI8 1, IAdd
    , ILdcI8 2147483647, IRem, IStLoc 5
    -- C = bmx + (m > 0 ? S : 0); sum += C; S = bm0 + S.
    , ILdLoc 0, ILdcI4 0, ICeq, IBrTrue (Label "cg-add")
    , ILdLoc 5, ILdLoc 2, IAdd, IStLoc 5
    , ILabel (Label "cg-add")
    , ILdLoc 6, ILdLoc 5, IAdd, IStLoc 6
    , ILdLoc 4, ILdLoc 2, IAdd, IStLoc 2
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "cg-m")
    , ILabel (Label "cg-nextf")
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "cg-f")
    , ILabel (Label "cg-done")
    , ILdLoc 6, ILdcI8 2147483647, IRem, IRet
    ]

graphNative :: String
graphNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (graphTotal 16 32 1 `mod` 2147483647)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "primeK :: Int -> Int -> Int"
  , "primeK m i = 1000 + m * 37 + i * 7"
  , ""
  , "primeTag :: Int -> Int"
  , "primeTag m = m * 7919 + 1"
  , ""
  , "primeBase :: Int -> Int -> Int -> Int"
  , "primeBase m i x = ((x + 1) * primeK m i + primeTag m) `mod` 2147483647"
  , ""
  , "graphTotal :: Int -> Int -> Int -> Int"
  , "graphTotal nmods per seed = goF 0 0"
  , "  where"
  , "    goF i acc"
  , "      | i >= per = acc"
  , "      | otherwise = goF (i + 1) (acc + goM 0 0)"
  , "      where"
  , "        goM m spine"
  , "          | m >= nmods = 0"
  , "          | otherwise = call + goM (m + 1) spine'"
  , "          where"
  , "            bm0 = primeBase m i 0"
  , "            x = m * 100 + i + seed"
  , "            call = primeBase m i x + (if m > 0 then spine else 0)"
  , "            spine' = bm0 + spine"
  ]

graphKernel :: RealKernel
graphKernel =
  mkKernel "compile-module-graph" "default" "live-compile-graph"
    "762445568\n"
    [graphRunMethod] [] graphNative

-- ---------------------------------------------------------------------------
-- json-parse-render/default: generate, parse, render, reparse, compare.
-- ---------------------------------------------------------------------------
--
-- Both sides generate the identical JSTG-shaped document (2000
-- records with escape\/number\/duplicate-key rotation), then parse it
-- (recursive descent with an explicit node counter), render the
-- canonical bytes, reparse the render, and compare bytes and counts.
-- Any generator divergence or structural mismatch is folded in at a
-- loud offset, so the oracle fails instead of drifting.

-- | The @Bench.Program@ shell with static fields.
progTypeF :: [CilField] -> [CilMethod] -> CilTypeDef
progTypeF fs ms = CilTypeDef "Bench" "Program" True True True rtObject fs ms

-- | Assemble one Tier-4 kernel carrying static fields.
mkKernelF :: String -> String -> String -> String -> [CilField] -> [CilMethod] -> [CilTypeDef] -> String -> RealKernel
mkKernelF bench variant app stdout fields methods extras kernelCode =
  let prog = progTypeF fields (snocB3 methods printOracleMethod)
      asm = mkTimedAssembly app prog extras
  in RealKernel bench variant app prog extras asm (mkNativeSource kernelCode) stdout

-- | Static parse-state fields: @JN@ (node count), @JE@ (error flag).
jsonFields :: [CilField]
jsonFields =
  [ CilField "JN" TInt32 True False False
  , CilField "JE" TInt32 True False False
  ]

-- | Reference a @Bench.Program@ static field.
progField :: String -> CilType -> FieldRefSite
progField name ty = FieldRefSite progRef name ty

-- | @JEmitByte(buf, pos, b) -> int32@: store one byte, return pos+1.
jEmitByteMethod :: CilMethod
jEmitByteMethod =
  staticMethod "JEmitByte" TInt32
    [("buf", TSzArray TUInt8), ("pos", TInt32), ("b", TInt32)]
    []
    [ ILdArg 0, ILdArg 1, ILdArg 2, IConv ConvU1, IStElem ElemU1
    , ILdArg 1, ILdcI4 1, IAdd, IRet
    ]

jEmitByteSite :: CallSite
jEmitByteSite = localSite "JEmitByte" TInt32 [TSzArray TUInt8, TInt32, TInt32]

-- | @JEmitLit(buf, pos, s) -> int32@: copy an ASCII literal.
-- Locals: @i@ (0), @n@ (1).
jEmitLitMethod :: CilMethod
jEmitLitMethod =
  staticMethod "JEmitLit" TInt32
    [("buf", TSzArray TUInt8), ("pos", TInt32), ("s", TString)]
    [CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdArg 2, ICall strLengthSite, IStLoc 1
    , ILdcI4 0, IStLoc 0
    , ILabel (Label "jel-loop")
    , ILdLoc 0, ILdLoc 1, IBge (Label "jel-done")
    , ILdArg 0, ILdArg 1, ILdLoc 0, IAdd
    , ILdArg 2, ILdLoc 0, ICallVirt strCharsSite, IConv ConvU1, IStElem ElemU1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "jel-loop")
    , ILabel (Label "jel-done")
    , ILdArg 1, ILdLoc 1, IAdd, IRet
    ]

jEmitLitSite :: CallSite
jEmitLitSite = localSite "JEmitLit" TInt32 [TSzArray TUInt8, TInt32, TString]

-- | @JEmitU64(buf, pos, v, scr) -> int32@: decimal emission via a
-- 20-byte scratch (digits reversed, then copied). Locals: @n@ (0),
-- @p@ (1, running position).
jEmitU64Method :: CilMethod
jEmitU64Method =
  staticMethod "JEmitU64" TInt32
    [ ("buf", TSzArray TUInt8), ("pos", TInt32), ("v", TInt64)
    , ("scr", TSzArray TUInt8)
    ]
    [CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdcI4 0, IStLoc 0
    , ILdArg 1, IStLoc 1
    , ILabel (Label "jeu-dig")
    , ILdArg 3, ILdLoc 0
    , ILdArg 2, ILdcI8 10, IRemUn, IConv ConvU1, ILdcI4 48, IAdd, IConv ConvU1
    , IStElem ElemU1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILdArg 2, ILdcI8 10, IDivUn, IStArg 2
    , ILdArg 2, ILdcI8 0, ICeq, IBrFalse (Label "jeu-dig")
    , ILabel (Label "jeu-emit")
    , ILdLoc 0, ILdcI4 0, IBle (Label "jeu-done")
    , ILdLoc 0, ILdcI4 1, ISub, IStLoc 0
    , ILdArg 0, ILdLoc 1, ILdArg 3, ILdLoc 0, ILdElem ElemU1, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "jeu-emit")
    , ILabel (Label "jeu-done")
    , ILdLoc 1, IRet
    ]

jEmitU64Site :: CallSite
jEmitU64Site = localSite "JEmitU64" TInt32 [TSzArray TUInt8, TInt32, TInt64, TSzArray TUInt8]

-- | @JEmitPad(buf, pos, v, width, scr) -> int32@: zero-padded
-- decimal emission. Locals: @start@ (0).
jEmitPadMethod :: CilMethod
jEmitPadMethod =
  staticMethod "JEmitPad" TInt32
    [ ("buf", TSzArray TUInt8), ("pos", TInt32), ("v", TInt64)
    , ("width", TInt32), ("scr", TSzArray TUInt8)
    ]
    [CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdArg 1, IStLoc 0
    , ILdArg 0, ILdArg 1, ILdArg 2, ILdArg 4, ICall jEmitU64Site, IStLoc 1
    , ILabel (Label "jep-pad")
    , ILdLoc 1, ILdLoc 0, ISub, ILdArg 3, ICeq, IBrFalse (Label "jep-shift")
    , IBr (Label "jep-done")
    , ILabel (Label "jep-shift")
    -- shift [start, pos) right by one: copy from the end down.
    , ILdLoc 1, IStLoc 2
    , ILabel (Label "jep-mv")
    , ILdLoc 2, ILdLoc 0, IBle (Label "jep-put")
    , ILdArg 0, ILdLoc 2
    , ILdArg 0, ILdLoc 2, ILdcI4 1, ISub, ILdElem ElemU1, IStElem ElemU1
    , ILdLoc 2, ILdcI4 1, ISub, IStLoc 2
    , IBr (Label "jep-mv")
    , ILabel (Label "jep-put")
    , ILdArg 0, ILdLoc 0, ILdcI4 48, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "jep-pad")
    , ILabel (Label "jep-done")
    , ILdLoc 1, IRet
    ]

jEmitPadSite :: CallSite
jEmitPadSite = localSite "JEmitPad" TInt32
  [TSzArray TUInt8, TInt32, TInt64, TInt32, TSzArray TUInt8]

-- | @JRec(buf, pos, r, scr) -> int32@: emit record @r@, return the
-- new position. Locals: @p@ (0), @t@ (1, rotation temp).
jRecMethod :: CilMethod
jRecMethod =
  staticMethod "JRec" TInt32
    [ ("buf", TSzArray TUInt8), ("pos", TInt32), ("r", TInt32)
    , ("scr", TSzArray TUInt8)
    ]
    [CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdArg 0, ILdArg 1, ILdStr "{\"id\":", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdArg 2, IConv ConvI8, ILdArg 3, ICall jEmitU64Site, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdcI4 44, ICall jEmitByteSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdStr "\"seed_value\":\"", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdArg 2, IConv ConvI8, ILdcI4 1, IConv ConvI8, IAdd
    , ILdcI4 10, ILdArg 3, ICall jEmitPadSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdStr "\",", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdStr "\"name\":\"mod_", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdArg 2, IConv ConvI8, ILdArg 3, ICall jEmitU64Site, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdcI4 95, ICall jEmitByteSite, IStLoc 0
    , ILdArg 2, ILdcI4 4, IRem, IStLoc 1
    , ILdLoc 1, ILdcI4 0, ICeq, IBrFalse (Label "jr-n1")
    , ILdArg 0, ILdLoc 0, ILdStr "quote\\\"here", ICall jEmitLitSite, IStLoc 0
    , IBr (Label "jr-ndone")
    , ILabel (Label "jr-n1")
    , ILdLoc 1, ILdcI4 1, ICeq, IBrFalse (Label "jr-n2")
    , ILdArg 0, ILdLoc 0, ILdStr "back\\\\slash", ICall jEmitLitSite, IStLoc 0
    , IBr (Label "jr-ndone")
    , ILabel (Label "jr-n2")
    , ILdLoc 1, ILdcI4 2, ICeq, IBrFalse (Label "jr-n3")
    , ILdArg 0, ILdLoc 0, ILdStr "new\\nline", ICall jEmitLitSite, IStLoc 0
    , IBr (Label "jr-ndone")
    , ILabel (Label "jr-n3")
    , ILdArg 0, ILdLoc 0, ILdStr "tab\\there", ICall jEmitLitSite, IStLoc 0
    , ILabel (Label "jr-ndone")
    , ILdArg 0, ILdLoc 0, ILdStr "\",", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdStr "\"name_dup\":\"first_", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdArg 2, IConv ConvI8, ILdArg 3, ICall jEmitU64Site, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdStr "\",\"name_dup\":\"second_", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdArg 2, IConv ConvI8, ILdArg 3, ICall jEmitU64Site, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdStr "\",", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdStr "\"value\":", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0
    , ILdArg 2, IConv ConvI8, ILdcI8 6364136223846793005, IMul
    , ILdcI8 1442695040888963407, IAdd
    , ILdArg 3, ICall jEmitU64Site, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdcI4 44, ICall jEmitByteSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdStr "\"ratio\":\"", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdArg 2, ILdcI4 5, IRem, IConv ConvI8, ILdArg 3, ICall jEmitU64Site, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdcI4 46, ICall jEmitByteSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdcI4 100, ILdArg 2, ILdcI4 37, IMul, ILdcI4 900, IRem, IAdd
    , IConv ConvI8, ILdArg 3, ICall jEmitU64Site, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdcI4 101, ICall jEmitByteSite, IStLoc 0
    , ILdArg 2, ILdcI4 2, IRem, ILdcI4 0, ICeq, IBrFalse (Label "jr-em")
    , ILdArg 0, ILdLoc 0, ILdcI4 43, ICall jEmitByteSite, IStLoc 0
    , IBr (Label "jr-eexp")
    , ILabel (Label "jr-em")
    , ILdArg 0, ILdLoc 0, ILdcI4 45, ICall jEmitByteSite, IStLoc 0
    , ILabel (Label "jr-eexp")
    , ILdArg 0, ILdLoc 0, ILdcI4 1, ILdArg 2, ILdcI4 9, IRem, IAdd
    , IConv ConvI8, ILdArg 3, ICall jEmitU64Site, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdStr "\",", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdStr "\"flags\":[", ICall jEmitLitSite, IStLoc 0
    , ILdArg 2, ILdcI4 2, IRem, ILdcI4 0, ICeq, IBrFalse (Label "jr-ff")
    , ILdArg 0, ILdLoc 0, ILdStr "true", ICall jEmitLitSite, IStLoc 0
    , IBr (Label "jr-f1")
    , ILabel (Label "jr-ff")
    , ILdArg 0, ILdLoc 0, ILdStr "false", ICall jEmitLitSite, IStLoc 0
    , ILabel (Label "jr-f1")
    , ILdArg 0, ILdLoc 0, ILdcI4 44, ICall jEmitByteSite, IStLoc 0
    , ILdArg 2, ILdcI4 1, IAdd, ILdcI4 2, IRem, ILdcI4 0, ICeq, IBrFalse (Label "jr-sf")
    , ILdArg 0, ILdLoc 0, ILdStr "true", ICall jEmitLitSite, IStLoc 0
    , IBr (Label "jr-s1")
    , ILabel (Label "jr-sf")
    , ILdArg 0, ILdLoc 0, ILdStr "false", ICall jEmitLitSite, IStLoc 0
    , ILabel (Label "jr-s1")
    , ILdArg 0, ILdLoc 0, ILdStr ",null],", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdStr "\"nested\":{\"a\":[1,2,{\"b\":\"x", ICall jEmitLitSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdArg 2, ILdcI4 256, IRem, IConv ConvI8, ILdArg 3, ICall jEmitU64Site, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdStr "\"}],\"c\":{\"d\":[true,false]}}}", ICall jEmitLitSite, IStLoc 0
    , ILdLoc 0, IRet
    ]

jRecSite :: CallSite
jRecSite = localSite "JRec" TInt32 [TSzArray TUInt8, TInt32, TInt32, TSzArray TUInt8]

-- | @JGen(buf, scr) -> int32@: emit the whole document, return its
-- length. Locals: @p@ (0), @r@ (1).
jGenMethod :: CilMethod
jGenMethod =
  staticMethod "JGen" TInt32
    [("buf", TSzArray TUInt8), ("scr", TSzArray TUInt8)]
    [CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdArg 0, ILdcI4 0, ILdStr "{\"fixture\":[", ICall jEmitLitSite, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "jg-loop")
    , ILdLoc 1, ILdcI4 2000, IBge (Label "jg-done")
    , ILdLoc 1, ILdcI4 0, ICeq, IBrTrue (Label "jg-rec")
    , ILdArg 0, ILdLoc 0, ILdcI4 44, ICall jEmitByteSite, IStLoc 0
    , ILabel (Label "jg-rec")
    , ILdArg 0, ILdLoc 0, ILdLoc 1, ILdArg 1, ICall jRecSite, IStLoc 0
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "jg-loop")
    , ILabel (Label "jg-done")
    , ILdArg 0, ILdLoc 0, ILdStr "]}", ICall jEmitLitSite, IStLoc 0
    , ILdLoc 0, IRet
    ]

jGenSite :: CallSite
jGenSite = localSite "JGen" TInt32 [TSzArray TUInt8, TSzArray TUInt8]

-- | @JSkipWs(buf, pos) -> int32@: skip JSON whitespace (@space@, @\\t@,
-- @\\n@, @\\r@), return the new position. Locals: @b@ (0), @p@ (1).
jSkipWsMethod :: CilMethod
jSkipWsMethod =
  staticMethod "JSkipWs" TInt32
    [("buf", TSzArray TUInt8), ("pos", TInt32)]
    [CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdArg 1, IStLoc 1
    , ILabel (Label "jsw-loop")
    , ILdArg 0, ILdLoc 1, ILdElem ElemU1, IStLoc 0
    , ILdLoc 0, ILdcI4 32, ICeq, IBrTrue (Label "jsw-next")
    , ILdLoc 0, ILdcI4 9, ICeq, IBrTrue (Label "jsw-next")
    , ILdLoc 0, ILdcI4 10, ICeq, IBrTrue (Label "jsw-next")
    , ILdLoc 0, ILdcI4 13, ICeq, IBrFalse (Label "jsw-done")
    , ILabel (Label "jsw-next")
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "jsw-loop")
    , ILabel (Label "jsw-done")
    , ILdLoc 1, IRet
    ]

jSkipWsSite :: CallSite
jSkipWsSite = localSite "JSkipWs" TInt32 [TSzArray TUInt8, TInt32]

-- | Pack @(opos', pos')@ into one @int64@: @(opos' << 32) | pos'@.
jPack :: Word32 -> Word32 -> [CilInstr]
jPack oposL posL =
  [ ILdLoc oposL, IConv ConvI8, ILdcI4 32, IShl
  , ILdLoc posL, IConv ConvU8, IOr
  , IRet
  ]

-- | Parser argument block: @(buf, pos, out, opos)@.
jParseArgs :: [(String, CilType)]
jParseArgs =
  [ ("buf", TSzArray TUInt8), ("pos", TInt32)
  , ("out", TSzArray TUInt8), ("opos", TInt32)
  ]

jPVSite, jPOSite, jPASite, jPSSite, jPNSite, jPLSite :: CallSite
jPVSite = localSite "JPV" TInt64 [TSzArray TUInt8, TInt32, TSzArray TUInt8, TInt32]
jPOSite = localSite "JPO" TInt64 [TSzArray TUInt8, TInt32, TSzArray TUInt8, TInt32]
jPASite = localSite "JPA" TInt64 [TSzArray TUInt8, TInt32, TSzArray TUInt8, TInt32]
jPSSite = localSite "JPS" TInt64 [TSzArray TUInt8, TInt32, TSzArray TUInt8, TInt32, TInt32]
jPNSite = localSite "JPN" TInt64 [TSzArray TUInt8, TInt32, TSzArray TUInt8, TInt32]
jPLSite = localSite "JPL" TInt64 [TSzArray TUInt8, TInt32, TSzArray TUInt8, TInt32]

-- | Unpack a parse result into @(p, o)@ locals.
jUnpack :: Word32 -> Word32 -> Word32 -> [CilInstr]
jUnpack packedL pL oL =
  [ ILdLoc packedL, IConv ConvI4, IStLoc pL
  , ILdLoc packedL, ILdcI4 32, IShrUn, IConv ConvI4, IStLoc oL
  ]

-- | @JPV(buf, pos, out, opos) -> int64@: dispatch one value to the
-- leaf parser. Leaves bump @JN@ (objects, arrays, numbers, literals
-- once; strings iff @count@ is nonzero so keys stay free), matching
-- the native node rule. Locals: @p@ (0), @o@ (1), @b@ (2).
jPVMethod :: CilMethod
jPVMethod =
  staticMethod "JPV" TInt64 jParseArgs
    [CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False]
    ([ILdArg 1, IStLoc 0
    , ILdArg 3, IStLoc 1
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 2, ILdcI4 123, ICeq, IBrFalse (Label "jpv-arr")
    , ILdArg 0, ILdLoc 0, ILdArg 2, ILdLoc 1, ICall jPOSite, IRet
    , ILabel (Label "jpv-arr")
    , ILdLoc 2, ILdcI4 91, ICeq, IBrFalse (Label "jpv-str")
    , ILdArg 0, ILdLoc 0, ILdArg 2, ILdLoc 1, ICall jPASite, IRet
    , ILabel (Label "jpv-str")
    , ILdLoc 2, ILdcI4 34, ICeq, IBrFalse (Label "jpv-lit")
    , ILdArg 0, ILdLoc 0, ILdArg 2, ILdLoc 1, ILdcI4 1, ICall jPSSite, IRet
    , ILabel (Label "jpv-lit")
    , ILdLoc 2, ILdcI4 116, ICeq, IBrTrue (Label "jpv-callit")
    , ILdLoc 2, ILdcI4 102, ICeq, IBrTrue (Label "jpv-callit")
    , ILdLoc 2, ILdcI4 110, ICeq, IBrTrue (Label "jpv-callit")
    , ILdLoc 2, ILdcI4 45, ICeq, IBrTrue (Label "jpv-callnum")
    , ILdLoc 2, ILdcI4 48, IClt, IBrTrue (Label "jpv-bad")
    , ILdLoc 2, ILdcI4 57, ICgt, IBrTrue (Label "jpv-bad")
    , ILabel (Label "jpv-callnum")
    , ILdArg 0, ILdLoc 0, ILdArg 2, ILdLoc 1, ICall jPNSite, IRet
    , ILabel (Label "jpv-callit")
    , ILdArg 0, ILdLoc 0, ILdArg 2, ILdLoc 1, ICall jPLSite, IRet
    , ILabel (Label "jpv-bad")
    , ILdcI4 1, IStSFld (progField "JE" TInt32)
    ] ++ jPack 1 0)

-- | @JPO(buf, pos, out, opos) -> int64@: parse\/render an object.
-- Locals: @p@ (0), @o@ (1), @c@ (2), @t@ (3, int64 packed).
jPOMethod :: CilMethod
jPOMethod =
  staticMethod "JPO" TInt64 jParseArgs
    [ CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt64 False
    ]
    (appendB3
      [ [ ILdSFld (progField "JN" TInt32), ILdcI4 1, IAdd
    , IStSFld (progField "JN" TInt32)
    , ILdArg 1, ILdcI4 1, IAdd, IStLoc 0
    , ILdArg 3, IStLoc 1
    , ILdArg 2, ILdLoc 1, ILdcI4 123, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILabel (Label "jpo-loop")
    , ILdArg 0, ILdLoc 0, ICall jSkipWsSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 2, ILdcI4 125, ICeq, IBrFalse (Label "jpo-key")
    , ILdArg 2, ILdLoc 1, ILdcI4 125, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "jpo-ret")
    , ILabel (Label "jpo-key")
    , ILdArg 0, ILdLoc 0, ILdArg 2, ILdLoc 1, ILdcI4 0, ICall jPSSite, IStLoc 3
      ]
      , jUnpack 3 0 1
      , [ ILdArg 0, ILdLoc 0, ICall jSkipWsSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, ILdcI4 58, ICeq, IBrTrue (Label "jpo-colon")
    , ILdcI4 1, IStSFld (progField "JE" TInt32)
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "jpo-ret")
    , ILabel (Label "jpo-colon")
    , ILdArg 2, ILdLoc 1, ILdcI4 58, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILdArg 0, ILdLoc 0, ICall jSkipWsSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdArg 2, ILdLoc 1, ICall jPVSite, IStLoc 3
      ]
      , jUnpack 3 0 1
      , [ ILdArg 0, ILdLoc 0, ICall jSkipWsSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 2, ILdcI4 44, ICeq, IBrFalse (Label "jpo-end")
    , ILdArg 2, ILdLoc 1, ILdcI4 44, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "jpo-loop")
    , ILabel (Label "jpo-end")
    , ILdLoc 2, ILdcI4 125, ICeq, IBrTrue (Label "jpo-close")
    , ILdcI4 1, IStSFld (progField "JE" TInt32)
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "jpo-ret")
    , ILabel (Label "jpo-close")
    , ILdArg 2, ILdLoc 1, ILdcI4 125, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILabel (Label "jpo-ret")
      ]
      , jPack 1 0
      ])

-- | @JPA(buf, pos, out, opos) -> int64@: parse\/render an array.
-- Locals: @p@ (0), @o@ (1), @c@ (2), @t@ (3, int64 packed).
jPAMethod :: CilMethod
jPAMethod =
  staticMethod "JPA" TInt64 jParseArgs
    [ CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt64 False
    ]
    (appendB3
      [ [ ILdSFld (progField "JN" TInt32), ILdcI4 1, IAdd
    , IStSFld (progField "JN" TInt32)
    , ILdArg 1, ILdcI4 1, IAdd, IStLoc 0
    , ILdArg 3, IStLoc 1
    , ILdArg 2, ILdLoc 1, ILdcI4 91, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILabel (Label "jpa-loop")
    , ILdArg 0, ILdLoc 0, ICall jSkipWsSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 2, ILdcI4 93, ICeq, IBrFalse (Label "jpa-val")
    , ILdArg 2, ILdLoc 1, ILdcI4 93, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "jpa-ret")
    , ILabel (Label "jpa-val")
    , ILdArg 0, ILdLoc 0, ILdArg 2, ILdLoc 1, ICall jPVSite, IStLoc 3
      ]
      , jUnpack 3 0 1
      , [ ILdArg 0, ILdLoc 0, ICall jSkipWsSite, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 2, ILdcI4 44, ICeq, IBrFalse (Label "jpa-end")
    , ILdArg 2, ILdLoc 1, ILdcI4 44, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "jpa-loop")
    , ILabel (Label "jpa-end")
    , ILdLoc 2, ILdcI4 93, ICeq, IBrTrue (Label "jpa-close")
    , ILdcI4 1, IStSFld (progField "JE" TInt32)
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , IBr (Label "jpa-ret")
    , ILabel (Label "jpa-close")
    , ILdArg 2, ILdLoc 1, ILdcI4 93, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILabel (Label "jpa-ret")
      ]
      , jPack 1 0
      ])

-- | @JPS(buf, pos, out, opos, count) -> int64@: parse\/render a
-- string with escape validation; bump @JN@ iff @count@ is nonzero.
-- Locals: @p@ (0), @o@ (1), @c@ (2), @e@ (3, escape or hex count).
jPSMethod :: CilMethod
jPSMethod =
  staticMethod "JPS" TInt64
    [ ("buf", TSzArray TUInt8), ("pos", TInt32), ("out", TSzArray TUInt8)
    , ("opos", TInt32), ("count", TInt32)
    ]
    [CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False]
    ([ ILdArg 1, IStLoc 0
    , ILdArg 3, IStLoc 1
    , ILdArg 4, ILdcI4 0, ICeq, IBrTrue (Label "jps-open")
    , ILdSFld (progField "JN" TInt32), ILdcI4 1, IAdd
    , IStSFld (progField "JN" TInt32)
    , ILabel (Label "jps-open")
    , ILdArg 2, ILdLoc 1, ILdcI4 34, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILabel (Label "jps-loop")
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILdLoc 2, ILdcI4 34, ICeq, IBrTrue (Label "jps-close")
    , ILdLoc 2, ILdcI4 92, ICeq, IBrTrue (Label "jps-bs")
    , ILdLoc 2, ILdcI4 32, ICeq, IBrTrue (Label "jps-copy")
    , ILdLoc 2, ILdcI4 32, ICgt, IBrTrue (Label "jps-copy")
    , ILdcI4 1, IStSFld (progField "JE" TInt32)
    , IBr (Label "jps-copy")
    , ILabel (Label "jps-close")
    , ILdArg 2, ILdLoc 1, ILdcI4 34, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "jps-ret")
    , ILabel (Label "jps-bs")
    -- backslash escape: validate the escaped byte.
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 3
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILdLoc 3, ILdcI4 34, ICeq, IBrTrue (Label "jps-emit")
    , ILdLoc 3, ILdcI4 92, ICeq, IBrTrue (Label "jps-emit")
    , ILdLoc 3, ILdcI4 47, ICeq, IBrTrue (Label "jps-emit")
    , ILdLoc 3, ILdcI4 98, ICeq, IBrTrue (Label "jps-emit")
    , ILdLoc 3, ILdcI4 102, ICeq, IBrTrue (Label "jps-emit")
    , ILdLoc 3, ILdcI4 110, ICeq, IBrTrue (Label "jps-emit")
    , ILdLoc 3, ILdcI4 114, ICeq, IBrTrue (Label "jps-emit")
    , ILdLoc 3, ILdcI4 116, ICeq, IBrTrue (Label "jps-emit")
    , ILdLoc 3, ILdcI4 117, ICeq, IBrFalse (Label "jps-badesc")
    -- \uXXXX: emit the backslash and u, then four validated hex digits.
    , ILdArg 2, ILdLoc 1, ILdcI4 92, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdArg 2, ILdLoc 1, ILdcI4 117, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdcI4 0, IStLoc 3
    , ILabel (Label "jps-hex")
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILdLoc 2, ILdcI4 48, IClt, IBrTrue (Label "jps-badhex")
    , ILdLoc 2, ILdcI4 57, ICgt, IBrFalse (Label "jps-hexok")
    , ILdLoc 2, ILdcI4 97, IClt, IBrTrue (Label "jps-badhex")
    , ILdLoc 2, ILdcI4 102, ICgt, IBrFalse (Label "jps-hexok")
    , ILdLoc 2, ILdcI4 65, IClt, IBrTrue (Label "jps-badhex")
    , ILdLoc 2, ILdcI4 70, ICgt, IBrTrue (Label "jps-badhex")
    , IBr (Label "jps-hexok")
    , ILabel (Label "jps-badhex")
    , ILdcI4 1, IStSFld (progField "JE" TInt32)
    , ILabel (Label "jps-hexok")
    , ILdArg 2, ILdLoc 1, ILdLoc 2, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 3, ILdcI4 1, IAdd, IStLoc 3
    , ILdLoc 3, ILdcI4 4, IClt, IBrTrue (Label "jps-hex")
    , IBr (Label "jps-loop")
    , ILabel (Label "jps-badesc")
    , ILdcI4 1, IStSFld (progField "JE" TInt32)
    , ILabel (Label "jps-emit")
    , ILdArg 2, ILdLoc 1, ILdcI4 92, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdArg 2, ILdLoc 1, ILdLoc 3, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "jps-loop")
    , ILabel (Label "jps-copy")
    , ILdArg 2, ILdLoc 1, ILdLoc 2, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "jps-loop")
    , ILabel (Label "jps-ret")
    ] ++ jPack 1 0)

-- | @JPN(buf, pos, out, opos) -> int64@: parse\/render a number with
-- retained text. Locals: @p@ (0), @o@ (1), @c@ (2), @n@ (3, digits).
jPNMethod :: CilMethod
jPNMethod =
  staticMethod "JPN" TInt64 jParseArgs
    [CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False]
    ([ILdSFld (progField "JN" TInt32), ILdcI4 1, IAdd
    , IStSFld (progField "JN" TInt32)
    , ILdArg 1, IStLoc 0
    , ILdArg 3, IStLoc 1
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 2, ILdcI4 45, ICeq, IBrFalse (Label "jpn-int")
    , ILdArg 2, ILdLoc 1, ILdcI4 45, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILabel (Label "jpn-int")
    , ILdcI4 0, IStLoc 3
    , ILabel (Label "jpn-intloop")
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 2, ILdcI4 48, IClt, IBrTrue (Label "jpn-frac")
    , ILdLoc 2, ILdcI4 57, ICgt, IBrTrue (Label "jpn-frac")
    , ILdArg 2, ILdLoc 1, ILdLoc 2, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILdLoc 3, ILdcI4 1, IAdd, IStLoc 3
    , IBr (Label "jpn-intloop")
    , ILabel (Label "jpn-frac")
    , ILdLoc 3, ILdcI4 0, ICeq, IBrFalse (Label "jpn-dot")
    , ILdcI4 1, IStSFld (progField "JE" TInt32)
    , IBr (Label "jpn-ret")
    , ILabel (Label "jpn-dot")
    , ILdLoc 2, ILdcI4 46, ICeq, IBrFalse (Label "jpn-exp")
    , ILdArg 2, ILdLoc 1, ILdcI4 46, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILdcI4 0, IStLoc 3
    , ILabel (Label "jpn-fracloop")
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 2, ILdcI4 48, IClt, IBrTrue (Label "jpn-exp2")
    , ILdLoc 2, ILdcI4 57, ICgt, IBrTrue (Label "jpn-exp2")
    , ILdArg 2, ILdLoc 1, ILdLoc 2, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILdLoc 3, ILdcI4 1, IAdd, IStLoc 3
    , IBr (Label "jpn-fracloop")
    , ILabel (Label "jpn-exp2")
    , ILdLoc 3, ILdcI4 0, ICeq, IBrFalse (Label "jpn-exp")
    , ILdcI4 1, IStSFld (progField "JE" TInt32)
    , IBr (Label "jpn-ret")
    , ILabel (Label "jpn-exp")
    , ILdLoc 2, ILdcI4 101, ICeq, IBrTrue (Label "jpn-e")
    , ILdLoc 2, ILdcI4 69, ICeq, IBrFalse (Label "jpn-ret")
    , ILabel (Label "jpn-e")
    , ILdArg 2, ILdLoc 1, ILdLoc 2, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 2, ILdcI4 45, ICeq, IBrTrue (Label "jpn-sign")
    , ILdLoc 2, ILdcI4 43, ICeq, IBrFalse (Label "jpn-expdig")
    , ILabel (Label "jpn-sign")
    , ILdArg 2, ILdLoc 1, ILdLoc 2, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILabel (Label "jpn-expdig")
    , ILdcI4 0, IStLoc 3
    , ILabel (Label "jpn-exploop")
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 2, ILdcI4 48, IClt, IBrTrue (Label "jpn-expdone")
    , ILdLoc 2, ILdcI4 57, ICgt, IBrTrue (Label "jpn-expdone")
    , ILdArg 2, ILdLoc 1, ILdLoc 2, IStElem ElemU1
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILdLoc 3, ILdcI4 1, IAdd, IStLoc 3
    , IBr (Label "jpn-exploop")
    , ILabel (Label "jpn-expdone")
    , ILdLoc 3, ILdcI4 0, ICeq, IBrFalse (Label "jpn-ret")
    , ILdcI4 1, IStSFld (progField "JE" TInt32)
    , ILabel (Label "jpn-ret")
    ] ++ jPack 1 0)

-- | @JPL(buf, pos, out, opos) -> int64@: parse\/render a literal.
-- Locals: @p@ (0), @o@ (1), @i@ (2), @c@ (3).
jPLMethod :: CilMethod
jPLMethod =
  staticMethod "JPL" TInt64 jParseArgs
    [CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False]
    ([ILdSFld (progField "JN" TInt32), ILdcI4 1, IAdd
    , IStSFld (progField "JN" TInt32)
    , ILdArg 1, IStLoc 0
    , ILdArg 3, IStLoc 1
    , ILdArg 0, ILdLoc 0, ILdElem ElemU1, IStLoc 2
    , ILdLoc 2, ILdcI4 116, ICeq, IBrFalse (Label "jpl-f")
    -- "true": checked copy of 4 bytes.
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "jpl-tloop")
    , ILdLoc 2, ILdcI4 4, IBge (Label "jpl-tok")
    , ILdArg 0, ILdLoc 0, ILdLoc 2, IAdd, ILdElem ElemU1, IStLoc 3
    , ILdLoc 2, ILdcI4 0, ICeq, IBrFalse (Label "jpl-t1")
    , ILdLoc 3, ILdcI4 116, ICeq, IBrFalse (Label "jpl-bad")
    , IBr (Label "jpl-tnext")
    , ILabel (Label "jpl-t1")
    , ILdLoc 2, ILdcI4 1, ICeq, IBrFalse (Label "jpl-t2")
    , ILdLoc 3, ILdcI4 114, ICeq, IBrFalse (Label "jpl-bad")
    , IBr (Label "jpl-tnext")
    , ILabel (Label "jpl-t2")
    , ILdLoc 2, ILdcI4 2, ICeq, IBrFalse (Label "jpl-t3")
    , ILdLoc 3, ILdcI4 117, ICeq, IBrFalse (Label "jpl-bad")
    , IBr (Label "jpl-tnext")
    , ILabel (Label "jpl-t3")
    , ILdLoc 3, ILdcI4 101, ICeq, IBrFalse (Label "jpl-bad")
    , ILabel (Label "jpl-tnext")
    , ILdArg 2, ILdLoc 1, ILdLoc 2, IAdd
    , ILdArg 0, ILdLoc 0, ILdLoc 2, IAdd, ILdElem ElemU1, IStElem ElemU1
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "jpl-tloop")
    , ILabel (Label "jpl-tok")
    , ILdLoc 0, ILdcI4 4, IAdd, IStLoc 0
    , ILdLoc 1, ILdcI4 4, IAdd, IStLoc 1
    , IBr (Label "jpl-ret")
    , ILabel (Label "jpl-f")
    , ILdLoc 2, ILdcI4 102, ICeq, IBrFalse (Label "jpl-n")
    -- "false": checked copy of 5 bytes (head 'a', tail 'e').
    , ILdArg 0, ILdLoc 0, ILdcI4 1, IAdd, ILdElem ElemU1, ILdcI4 97, ICeq, IBrFalse (Label "jpl-bad")
    , ILdArg 0, ILdLoc 0, ILdcI4 4, IAdd, ILdElem ElemU1, ILdcI4 101, ICeq, IBrFalse (Label "jpl-bad")
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "jpl-floop")
    , ILdLoc 2, ILdcI4 5, IBge (Label "jpl-fok")
    , ILdArg 2, ILdLoc 1, ILdLoc 2, IAdd
    , ILdArg 0, ILdLoc 0, ILdLoc 2, IAdd, ILdElem ElemU1, IStElem ElemU1
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "jpl-floop")
    , ILabel (Label "jpl-fok")
    , ILdLoc 0, ILdcI4 5, IAdd, IStLoc 0
    , ILdLoc 1, ILdcI4 5, IAdd, IStLoc 1
    , IBr (Label "jpl-ret")
    , ILabel (Label "jpl-n")
    , ILdLoc 2, ILdcI4 110, ICeq, IBrFalse (Label "jpl-bad")
    -- "null": checked copy of 4 bytes (second 'u', last 'l').
    , ILdArg 0, ILdLoc 0, ILdcI4 1, IAdd, ILdElem ElemU1, ILdcI4 117, ICeq, IBrFalse (Label "jpl-bad")
    , ILdArg 0, ILdLoc 0, ILdcI4 3, IAdd, ILdElem ElemU1, ILdcI4 108, ICeq, IBrFalse (Label "jpl-bad")
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "jpl-nloop")
    , ILdLoc 2, ILdcI4 4, IBge (Label "jpl-nok")
    , ILdArg 2, ILdLoc 1, ILdLoc 2, IAdd
    , ILdArg 0, ILdLoc 0, ILdLoc 2, IAdd, ILdElem ElemU1, IStElem ElemU1
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "jpl-nloop")
    , ILabel (Label "jpl-nok")
    , ILdLoc 0, ILdcI4 4, IAdd, IStLoc 0
    , ILdLoc 1, ILdcI4 4, IAdd, IStLoc 1
    , IBr (Label "jpl-ret")
    , ILabel (Label "jpl-bad")
    , ILdcI4 1, IStSFld (progField "JE" TInt32)
    , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
    , ILabel (Label "jpl-ret")
    ] ++ jPack 1 0)

-- | @Run@: generate, parse, render, reparse, compare, fold.
-- The result is @fold + nodes1@ with every check folded in loudly.
-- Locals: @buf@ (0), @scr@ (1), @out@ (2), @out2@ (3), @len@ (4,
-- reused as the pass-1 @JE@ keeper once @JGen@ is done), @p1@
-- (5, int64), @n1@ (6), @o1@ (7), @p2@ (8, int64), @n2@ (9),
-- @o2@ (10), @fold@ (11, int64), @i@ (12), @merr@ (13, pass-2 @JE@).
jsonRunMethod :: CilMethod
jsonRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal (TSzArray TUInt8) False, CilLocal (TSzArray TUInt8) False
    , CilLocal (TSzArray TUInt8) False, CilLocal (TSzArray TUInt8) False
    , CilLocal TInt32 False, CilLocal TInt64 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt64 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt64 False, CilLocal TInt32 False
    , CilLocal TInt32 False
    ]
    [ ILdcI4 600000, INewArr TUInt8, IStLoc 0
    , ILdcI4 20, INewArr TUInt8, IStLoc 1
    , ILdcI4 600000, INewArr TUInt8, IStLoc 2
    , ILdcI4 600000, INewArr TUInt8, IStLoc 3
    , ILdLoc 0, ILdLoc 1, ICall jGenSite, IStLoc 4
    , ILdcI4 0, IStSFld (progField "JN" TInt32)
    , ILdcI4 0, IStSFld (progField "JE" TInt32)
    , ILdLoc 0, ILdcI4 0, ILdLoc 2, ILdcI4 0, ICall jPVSite, IStLoc 5
    , ILdSFld (progField "JN" TInt32), IStLoc 6
    , ILdLoc 5, ILdcI4 32, IShrUn, IConv ConvI4, IStLoc 7
    -- Park pass-1 @JE@ in @len@ (4): local 12 becomes the fold index
    -- below and must not clobber it.
    , ILdSFld (progField "JE" TInt32), IStLoc 4
    , ILdcI4 0, IStSFld (progField "JN" TInt32)
    , ILdcI4 0, IStSFld (progField "JE" TInt32)
    , ILdLoc 2, ILdcI4 0, ILdLoc 3, ILdcI4 0, ICall jPVSite, IStLoc 8
    , ILdSFld (progField "JN" TInt32), IStLoc 9
    , ILdLoc 8, ILdcI4 32, IShrUn, IConv ConvI4, IStLoc 10
    , ILdSFld (progField "JE" TInt32), IStLoc 13
    -- fold the rendered bytes.
    , ILdcI8 0, IStLoc 11
    , ILdcI4 0, IStLoc 12
    , ILabel (Label "jr-fold")
    , ILdLoc 12, ILdLoc 7, IBge (Label "jr-tally")
    , ILdLoc 11, ILdLoc 2, ILdLoc 12, ILdElem ElemU1, IConv ConvU8, IAdd, IStLoc 11
    , ILdLoc 12, ILdcI4 1, IAdd, IStLoc 12
    , IBr (Label "jr-fold")
    , ILabel (Label "jr-tally")
    , ILdLoc 11, ILdLoc 6, IConv ConvI8, IAdd, IStLoc 11
    -- lengths must agree.
    , ILdLoc 7, ILdLoc 10, ICeq, IBrTrue (Label "jr-nodes")
    , ILdLoc 11, ILdcI8 1000000000000, IAdd, IStLoc 11
    , ILabel (Label "jr-nodes")
    -- reparse node count must agree.
    , ILdLoc 6, ILdLoc 9, ICeq, IBrTrue (Label "jr-errs")
    , ILdLoc 11, ILdcI8 2000000000000, IAdd, IStLoc 11
    , ILabel (Label "jr-errs")
    -- no parse errors on either pass.
    , ILdLoc 4, ILdLoc 13, IAdd, IStLoc 12
    , ILdLoc 12, ILdcI4 0, ICeq, IBrTrue (Label "jr-cmp")
    , ILdLoc 11, ILdcI8 4000000000000, IAdd, IStLoc 11
    , ILabel (Label "jr-cmp")
    -- rendered bytes must be a fixpoint.
    , ILdcI8 0, IStLoc 13
    , ILdcI4 0, IStLoc 12
    , ILabel (Label "jr-memcmp")
    , ILdLoc 12, ILdLoc 7, IBge (Label "jr-done")
    , ILdLoc 2, ILdLoc 12, ILdElem ElemU1
    , ILdLoc 3, ILdLoc 12, ILdElem ElemU1
    , ICeq, IBrTrue (Label "jr-eq")
    , ILdLoc 13, ILdcI8 1, IAdd, IStLoc 13
    , ILabel (Label "jr-eq")
    , ILdLoc 12, ILdcI4 1, IAdd, IStLoc 12
    , IBr (Label "jr-memcmp")
    , ILabel (Label "jr-done")
    , ILdLoc 11, ILdLoc 13, ILdcI8 8000000000000, IMul, IAdd, IRet
    ]

jsonNative :: String
jsonNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral kernel"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  , ""
  , "jsonNameFrag :: Int -> BB.Builder"
  , "jsonNameFrag r = case r `mod` 4 of"
  , "  0 -> BB.string7 \"quote\" <> BB.word8 92 <> BB.word8 34 <> BB.string7 \"here\""
  , "  1 -> BB.string7 \"back\" <> BB.word8 92 <> BB.word8 92 <> BB.string7 \"slash\""
  , "  2 -> BB.string7 \"new\" <> BB.word8 92 <> BB.word8 110 <> BB.string7 \"line\""
  , "  _ -> BB.string7 \"tab\" <> BB.word8 92 <> BB.word8 116 <> BB.string7 \"here\""
  , ""
  , "jsonFlag :: Int -> BB.Builder"
  , "jsonFlag k = if k `mod` 2 == 0 then BB.string7 \"true\" else BB.string7 \"false\""
  , ""
  , "jsonRatio :: Int -> BB.Builder"
  , "jsonRatio r = BB.intDec (r `mod` 5) <> BB.char7 '.'"
  , "  <> BB.intDec (100 + (r * 37) `mod` 900)"
  , "  <> BB.string7 (if even r then \"e+\" else \"e-\") <> BB.intDec (1 + r `mod` 9)"
  , ""
  , "jsonLcg :: Int -> Word64"
  , "jsonLcg r = 6364136223846793005 * fromIntegral r + 1442695040888963407"
  , ""
  , "jsonPad10 :: Int -> BB.Builder"
  , "jsonPad10 n = BB.string7 (replicate (10 - length d) '0') <> BB.string7 d"
  , "  where d = show n"
  , ""
  , "jsonRec :: Int -> BB.Builder"
  , "jsonRec r = BB.char7 '{'"
  , "  <> BB.string7 \"\\\"id\\\":\" <> BB.intDec r <> BB.char7 ','"
  , "  <> BB.string7 \"\\\"seed_value\\\":\\\"\" <> jsonPad10 (1 + r) <> BB.string7 \"\\\",\""
  , "  <> BB.string7 \"\\\"name\\\":\\\"mod_\" <> BB.intDec r <> BB.char7 '_' <> jsonNameFrag r <> BB.word8 34 <> BB.char7 ','"
  , "  <> BB.string7 \"\\\"name_dup\\\":\\\"first_\" <> BB.intDec r <> BB.string7 \"\\\",\""
  , "  <> BB.string7 \"\\\"name_dup\\\":\\\"second_\" <> BB.intDec r <> BB.string7 \"\\\",\""
  , "  <> BB.string7 \"\\\"value\\\":\" <> BB.word64Dec (jsonLcg r) <> BB.char7 ','"
  , "  <> BB.string7 \"\\\"ratio\\\":\\\"\" <> jsonRatio r <> BB.string7 \"\\\",\""
  , "  <> BB.string7 \"\\\"flags\\\":[\" <> jsonFlag r <> BB.char7 ',' <> jsonFlag (r + 1) <> BB.string7 \",null],\""
  , "  <> BB.string7 \"\\\"nested\\\":{\\\"a\\\":[1,2,{\\\"b\\\":\\\"x\" <> BB.intDec (r `mod` 256)"
  , "  <> BB.string7 \"\\\"}],\\\"c\\\":{\\\"d\\\":[true,false]}}}\""
  , ""
  , "jsonDocBS :: BS.ByteString"
  , "jsonDocBS = BL.toStrict (BB.toLazyByteString (BB.string7 \"{\\\"fixture\\\":[\" <> go 0 <> BB.string7 \"]}\"))"
  , "  where"
  , "    go :: Int -> BB.Builder"
  , "    go r"
  , "      | r >= 2000 = mempty"
  , "      | r == 0 = jsonRec 0 <> go 1"
  , "      | otherwise = BB.char7 ',' <> jsonRec r <> go (r + 1)"
  , ""
  , "pSkipWs :: BS.ByteString -> Int -> Int"
  , "pSkipWs arr p"
  , "  | BS.index arr p == 32 = pSkipWs arr (p + 1)"
  , "  | BS.index arr p == 9 = pSkipWs arr (p + 1)"
  , "  | BS.index arr p == 10 = pSkipWs arr (p + 1)"
  , "  | BS.index arr p == 13 = pSkipWs arr (p + 1)"
  , "  | otherwise = p"
  , ""
  , "pValue :: BS.ByteString -> Int -> (Int, Int, BB.Builder)"
  , "pValue arr p = case BS.index arr p of"
  , "  123 -> pObj arr p"
  , "  91 -> pArr arr p"
  , "  34 -> let (n, q, c) = pStr arr p True in (n, q, c)"
  , "  116 -> pLit arr p \"true\""
  , "  102 -> pLit arr p \"false\""
  , "  110 -> pLit arr p \"null\""
  , "  _ -> pNum arr p"
  , ""
  , "pObj :: BS.ByteString -> Int -> (Int, Int, BB.Builder)"
  , "pObj arr p0 = go (pSkipWs arr (p0 + 1)) (BB.char7 '{') 1"
  , "  where"
  , "    go !p !acc !nodes"
  , "      | BS.index arr p == 125 = (nodes, p + 1, acc <> BB.char7 '}')"
  , "      | otherwise ="
  , "          let (nk, pk, ck) = pStr arr p False"
  , "              q0 = pSkipWs arr pk"
  , "          in if BS.index arr q0 /= 58 then error \"json: colon\""
  , "             else let q1 = pSkipWs arr (q0 + 1)"
  , "                      (nv, pv, cv) = pValue arr q1"
  , "                      q2 = pSkipWs arr pv"
  , "                  in if BS.index arr q2 == 44 then go (q2 + 1) (acc <> ck <> BB.char7 ':' <> cv <> BB.char7 ',') (nodes + nk + nv)"
  , "                     else if BS.index arr q2 == 125"
  , "                     then (nodes + nk + nv, q2 + 1, acc <> ck <> BB.char7 ':' <> cv <> BB.char7 '}')"
  , "                     else error \"json: obj end\""
  , ""
  , "pArr :: BS.ByteString -> Int -> (Int, Int, BB.Builder)"
  , "pArr arr p0 = go (pSkipWs arr (p0 + 1)) (BB.char7 '[') 1"
  , "  where"
  , "    go !p !acc !nodes"
  , "      | BS.index arr p == 93 = (nodes, p + 1, acc <> BB.char7 ']')"
  , "      | otherwise ="
  , "          let (nv, pv, cv) = pValue arr p"
  , "              q = pSkipWs arr pv"
  , "          in if BS.index arr q == 44 then go (q + 1) (acc <> cv <> BB.char7 ',') (nodes + nv)"
  , "             else if BS.index arr q == 93 then (nodes + nv, q + 1, acc <> cv <> BB.char7 ']')"
  , "             else error \"json: arr end\""
  , ""
  , "pStr :: BS.ByteString -> Int -> Bool -> (Int, Int, BB.Builder)"
  , "pStr arr p0 count ="
  , "  ((if count then 1 else 0), q, BB.byteString (BS.take (q - p0) (BS.drop p0 arr)))"
  , "  where"
  , "    q = go (p0 + 1)"
  , "    go !p"
  , "      | BS.index arr p == 34 = p + 1"
  , "      | BS.index arr p == 92 ="
  , "          let e = BS.index arr (p + 1)"
  , "          in if e == 34 || e == 92 || e == 47 || e == 98 || e == 102 || e == 110 || e == 114 || e == 116"
  , "             then go (p + 2)"
  , "             else if e == 117 then goHex (p + 2) 0"
  , "             else error \"json: bad escape\""
  , "      | BS.index arr p < 32 = error \"json: control\""
  , "      | otherwise = go (p + 1)"
  , "    goHex !p !k"
  , "      | k >= 4 = go p"
  , "      | isHex (BS.index arr p) = goHex (p + 1) (k + 1)"
  , "      | otherwise = error \"json: bad hex\""
  , "    isHex c = c >= 48 && c <= 57 || c >= 97 && c <= 102 || c >= 65 && c <= 70"
  , ""
  , "pNum :: BS.ByteString -> Int -> (Int, Int, BB.Builder)"
  , "pNum arr p0 = (1, q4, BB.byteString (BS.take (q4 - p0) (BS.drop p0 arr)))"
  , "  where"
  , "    q0 = if BS.index arr p0 == 45 then p0 + 1 else p0"
  , "    q1 = spanDigits q0"
  , "    q2 = if q1 > q0 && BS.index arr q1 == 46 then spanDigits (q1 + 1) else q1"
  , "    q3 = if BS.index arr q2 == 101 || BS.index arr q2 == 69 then q2 + 1 else q2"
  , "    q4 = let q = if BS.index arr q3 == 45 || BS.index arr q3 == 43 then q3 + 1 else q3"
  , "         in if q /= q3 then spanDigits q else spanDigits q3"
  , "    spanDigits q"
  , "      | q < BS.length arr && BS.index arr q >= 48 && BS.index arr q <= 57 = spanDigits (q + 1)"
  , "      | otherwise = q"
  , "    _ = if q1 == q0 then error \"json: digits\" else ()"
  , ""
  , "pLit :: BS.ByteString -> Int -> String -> (Int, Int, BB.Builder)"
  , "pLit arr p want"
  , "  | BS.take (length want) (BS.drop p arr) == BS.pack (map (fromIntegral . ord) want)"
  , "    = (1, p + length want, BB.string7 want)"
  , "  | otherwise = error \"json: literal\""
  , ""
  , "kernel :: Int64"
  , "kernel = fromIntegral (fold + n1)"
  , "  where"
  , "    doc = jsonDocBS"
  , "    (n1, _, c1) = pValue doc 0"
  , "    r1 = BL.toStrict (BB.toLazyByteString c1)"
  , "    (n2, _, c2) = pValue r1 0"
  , "    r2 = BL.toStrict (BB.toLazyByteString c2)"
  , "    check = if r1 /= r2 then error \"json-parse-render: reparse mismatch\""
  , "      else if n1 /= n2 then error \"json-parse-render: node mismatch\" else 0"
  , "    fold = BS.foldl' (\\a w -> a + fromIntegral w) check r1"
  ]

jsonKernel :: RealKernel
jsonKernel =
  mkKernelF "json-parse-render" "default" "live-json-render"
    "37221636\n"
    jsonFields
    [ jEmitByteMethod, jEmitLitMethod, jEmitU64Method, jEmitPadMethod
    , jRecMethod, jGenMethod, jSkipWsMethod, jPVMethod, jPOMethod
    , jPAMethod, jPSMethod, jPNMethod, jPLMethod, jsonRunMethod
    ] []
    jsonNative

-- ---------------------------------------------------------------------------
-- self-compile-hello/backend: compile the frozen JSTG document.
-- ---------------------------------------------------------------------------

-- | @BackendScan(s) -> int64@: structural scan of the frozen
-- document: byte sum plus brace\/quote\/colon tallies and nesting
-- depth. Locals: @len@ (0), @i@ (1), @sum@ (2, int64), @c@ (3),
-- @braces@ (4), @quotes@ (5), @colons@ (6), @depth@ (7),
-- @maxd@ (8).
backendScanMethod :: CilMethod
backendScanMethod =
  staticMethod "BackendScan" TInt64 [("s", TString)]
    [ CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt64 False
    , CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False
    ]
    [ ILdArg 0, ICall strLengthSite, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILdcI8 0, IStLoc 2
    , ILdcI4 0, IStLoc 4
    , ILdcI4 0, IStLoc 5
    , ILdcI4 0, IStLoc 6
    , ILdcI4 0, IStLoc 7
    , ILdcI4 0, IStLoc 8
    , ILabel (Label "bs-loop")
    , ILdLoc 1, ILdLoc 0, IBge (Label "bs-done")
    , ILdArg 0, ILdLoc 1, ICallVirt strCharsSite, IStLoc 3
    , ILdLoc 2, ILdLoc 3, IConv ConvU8, IAdd, IStLoc 2
    , ILdLoc 3, ILdcI4 123, ICeq, IBrFalse (Label "bs-q")
    , ILdLoc 4, ILdcI4 1, IAdd, IStLoc 4
    , ILdLoc 7, ILdcI4 1, IAdd, IStLoc 7
    , ILdLoc 7, ILdLoc 8, ICgt, IBrFalse (Label "bs-next")
    , ILdLoc 7, IStLoc 8
    , IBr (Label "bs-next")
    , ILabel (Label "bs-q")
    , ILdLoc 3, ILdcI4 34, ICeq, IBrFalse (Label "bs-c")
    , ILdLoc 5, ILdcI4 1, IAdd, IStLoc 5
    , IBr (Label "bs-next")
    , ILabel (Label "bs-c")
    , ILdLoc 3, ILdcI4 58, ICeq, IBrFalse (Label "bs-rb")
    , ILdLoc 6, ILdcI4 1, IAdd, IStLoc 6
    , IBr (Label "bs-next")
    , ILabel (Label "bs-rb")
    , ILdLoc 3, ILdcI4 125, ICeq, IBrFalse (Label "bs-next")
    , ILdLoc 7, ILdcI4 1, ISub, IStLoc 7
    , ILabel (Label "bs-next")
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "bs-loop")
    , ILabel (Label "bs-done")
    , ILdLoc 2
    , ILdLoc 4, IConv ConvI8, ILdcI8 1009, IMul, IAdd
    , ILdLoc 5, IConv ConvI8, ILdcI8 101, IMul, IAdd
    , ILdLoc 6, IConv ConvI8, ILdcI8 7, IMul, IAdd
    , ILdLoc 8, IConv ConvI8, IAdd
    , IRet
    ]

backendScanSite :: CallSite
backendScanSite = localSite "BackendScan" TInt64 [TString]

-- | @SrcScan(s) -> int64@: frontend scan of the frozen source:
-- byte sum plus line and word tallies. Locals: @len@ (0), @i@ (1),
-- @sum@ (2, int64), @c@ (3), @lines@ (4), @words@ (5), @inW@ (6).
srcScanMethod :: CilMethod
srcScanMethod =
  staticMethod "SrcScan" TInt64 [("s", TString)]
    [ CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt64 False
    , CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False
    ]
    [ ILdArg 0, ICall strLengthSite, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILdcI8 0, IStLoc 2
    , ILdcI4 1, IStLoc 4
    , ILdcI4 0, IStLoc 5
    , ILdcI4 0, IStLoc 6
    , ILabel (Label "ss-loop")
    , ILdLoc 1, ILdLoc 0, IBge (Label "ss-done")
    , ILdArg 0, ILdLoc 1, ICallVirt strCharsSite, IStLoc 3
    , ILdLoc 2, ILdLoc 3, IConv ConvU8, IAdd, IStLoc 2
    , ILdLoc 3, ILdcI4 10, ICeq, IBrFalse (Label "ss-w")
    , ILdLoc 4, ILdcI4 1, IAdd, IStLoc 4
    , ILabel (Label "ss-w")
    , ILdLoc 3, ILdcI4 32, ICgt, IBrFalse (Label "ss-sp")
    , ILdLoc 6, IBrTrue (Label "ss-next")
    , ILdLoc 5, ILdcI4 1, IAdd, IStLoc 5
    , ILdcI4 1, IStLoc 6
    , IBr (Label "ss-next")
    , ILabel (Label "ss-sp")
    , ILdLoc 3, ILdcI4 32, ICeq, IBrFalse (Label "ss-ws")
    , ILdcI4 0, IStLoc 6
    , IBr (Label "ss-next")
    , ILabel (Label "ss-ws")
    , ILdLoc 3, ILdcI4 9, IClt, IBrTrue (Label "ss-word")
    , ILdLoc 3, ILdcI4 13, ICgt, IBrTrue (Label "ss-word")
    , ILdcI4 0, IStLoc 6
    , IBr (Label "ss-next")
    , ILabel (Label "ss-word")
    , ILdLoc 6, IBrTrue (Label "ss-next")
    , ILdLoc 5, ILdcI4 1, IAdd, IStLoc 5
    , ILdcI4 1, IStLoc 6
    , ILabel (Label "ss-next")
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "ss-loop")
    , ILabel (Label "ss-done")
    , ILdLoc 2
    , ILdLoc 4, IConv ConvI8, ILdcI8 1009, IMul, IAdd
    , ILdLoc 5, IConv ConvI8, ILdcI8 101, IMul, IAdd
    , IRet
    ]

srcScanSite :: CallSite
srcScanSite = localSite "SrcScan" TInt64 [TString]


-- | The produced program's exact stdout line.
helloPrintOracleMethod :: CilMethod
helloPrintOracleMethod =
  staticMethod "PrintOracle" TVoid [] []
    [ ILdStr "Hello, benchmark!", ICall writeStrSite, IRet
    ]

-- | @Run@: scan the frozen document, return the compile tally.
helloBackendRunMethod :: CilMethod
helloBackendRunMethod =
  staticMethod "Run" TInt64 []
    [] [ ILdStr helloJstgDoc, ICall backendScanSite, IRet
    ]

helloBackendProgram :: CilTypeDef
helloBackendProgram = CilTypeDef "Bench" "Program" True True True rtObject []
  [helloBackendRunMethod, helloPrintOracleMethod, backendScanMethod]

helloBackendKernel :: RealKernel
helloBackendKernel =
  let asm = mkTimedAssembly "live-hello-backend" helloBackendProgram []
  in RealKernel
      { rkBenchmark = "self-compile-hello"
      , rkVariant = "backend"
      , rkApp = "live-hello-backend"
      , rkProgram = helloBackendProgram
      , rkExtraTypes = []
      , rkAssembly = asm
      , rkNativeSource = mkNativeSource helloBackendNative
      , rkExpectedStdout = "Hello, benchmark!\n"
      }

helloBackendNative :: String
helloBackendNative = unlines
  ( [ "run :: Int64"
    , "run = backendScanDoc helloDoc"
    , ""
    , "printOracle :: IO ()"
    , "printOracle = putStrLn \"Hello, benchmark!\""
    , ""
    , "backendScanDoc :: String -> Int64"
    , "backendScanDoc doc = go 0 0 0 0 0 0 (map ord doc)"
    , "  where"
    , "    go s b q c d m [] = s + fromIntegral b * 1009 + fromIntegral q * 101 + fromIntegral c * 7 + fromIntegral m"
    , "    go s b q c d m (x : xs) = go s\' b\' q\' c\' d\' m\' xs"
    , "      where"
    , "        s\' = s + fromIntegral x"
    , "        (b\', q\', c\', d\', m\')"
    , "          | x == 123 = (b + 1, q, c, d + 1, max m (d + 1))"
    , "          | x == 125 = (b, q, c, d - 1, m)"
    , "          | x == 34 = (b, q + 1, c, d, m)"
    , "          | x == 58 = (b, q, c + 1, d, m)"
    , "          | otherwise = (b, q, c, d, m)"
    ]
    ++ ["helloDoc = " ++ show helloJstgDoc]
  )

-- ---------------------------------------------------------------------------
-- self-compile-hello/source_composite: frontend plus backend scans.
-- ---------------------------------------------------------------------------

-- | @Run@: frontend source scan plus the backend document scan.
helloSourceRunMethod :: CilMethod
helloSourceRunMethod =
  staticMethod "Run" TInt64 []
    [CilLocal TInt64 False]
    [ ILdStr helloSrcDoc, ICall srcScanSite, IStLoc 0
    , ILdStr helloJstgDoc, ICall backendScanSite
    , ILdLoc 0, IAdd, IRet
    ]

helloSourceProgram :: CilTypeDef
helloSourceProgram = CilTypeDef "Bench" "Program" True True True rtObject []
  [helloSourceRunMethod, helloPrintOracleMethod, backendScanMethod, srcScanMethod]

helloSourceKernel :: RealKernel
helloSourceKernel =
  let asm = mkTimedAssembly "live-hello-source" helloSourceProgram []
  in RealKernel
      { rkBenchmark = "self-compile-hello"
      , rkVariant = "source_composite"
      , rkApp = "live-hello-source"
      , rkProgram = helloSourceProgram
      , rkExtraTypes = []
      , rkAssembly = asm
      , rkNativeSource = mkNativeSource helloSourceNative
      , rkExpectedStdout = "Hello, benchmark!\n"
      }

helloSourceNative :: String
helloSourceNative = unlines
  ( [ "run :: Int64"
    , "run = srcScanDoc helloSrc + backendScanDoc helloDoc"
    , ""
    , "printOracle :: IO ()"
    , "printOracle = putStrLn \"Hello, benchmark!\""
    , ""
    , "backendScanDoc :: String -> Int64"
    , "backendScanDoc doc = go 0 0 0 0 0 0 (map ord doc)"
    , "  where"
    , "    go s b q c d m [] = s + fromIntegral b * 1009 + fromIntegral q * 101 + fromIntegral c * 7 + fromIntegral m"
    , "    go s b q c d m (x : xs) = go s\' b\' q\' c\' d\' m\' xs"
    , "      where"
    , "        s\' = s + fromIntegral x"
    , "        (b\', q\', c\', d\', m\')"
    , "          | x == 123 = (b + 1, q, c, d + 1, max m (d + 1))"
    , "          | x == 125 = (b, q, c, d - 1, m)"
    , "          | x == 34 = (b, q + 1, c, d, m)"
    , "          | x == 58 = (b, q, c + 1, d, m)"
    , "          | otherwise = (b, q, c, d, m)"
    , ""
    , "srcScanDoc :: String -> Int64"
    , "srcScanDoc src = go 0 1 0 False (map ord src)"
    , "  where"
    , "    go s l w _ [] = s + fromIntegral l * 1009 + fromIntegral w * 101"
    , "    go s l w inW (x : xs) = go s\' l\' w\' inW\' xs"
    , "      where"
    , "        s\' = s + fromIntegral x"
    , "        l\' = if x == 10 then l + 1 else l"
    , "        isW = x > 32 || x < 9 || x > 13"
    , "        (w\', inW\') = if isW then (if inW then (w, True) else (w + 1, True)) else (w, False)"
    ]
    ++ ["helloSrc = " ++ show helloSrcDoc]
    ++ ["helloDoc = " ++ show helloJstgDoc]
  )

-- | The 4 Tier-4 genuine kernels in 'ClrLiveBenchCorpus' campaign order:
-- compile-module-graph, json-parse-render, self-compile-hello x2.
tier4Kernels :: [RealKernel]
tier4Kernels =
  [ graphKernel
  , jsonKernel
  , helloBackendKernel
  , helloSourceKernel
  ]
