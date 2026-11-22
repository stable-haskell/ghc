-- SPDX-License-Identifier: Apache-2.0
-- | Closure allocation strategy for the JVM backend bridge.
--
-- Arity-@n > 0@ closures lower to a static worker method on the owning
-- module class plus a @bridge\/rt\/Fun@ subclass carrying one field
-- per captured free variable; arity-@0@ updatable and single-entry
-- closures lower to @bridge\/rt\/Thunk@ subclasses with the same
-- capture discipline. Partial applications allocate @bridge\/rt\/Pap@
-- nodes over a 'Fun' value and a boxed argument array.
module JvmClosureLower
  ( ClosureKind (..)
  , classifyClosure
  , workerMethodName
  , funClassFor
  , thunkClassFor
  , closureFieldNames
  , funApplyDesc
  , thunkComputeDesc
  , thunkForceDesc
  , papClassName
  , papCtorDesc
  , maxJvmMethodParams
  ) where

-- | Closure flavour selected by arity and update flag.
data ClosureKind = FunClosure | ThunkClosure deriving (Eq, Show)

-- | Classify a closure right-hand side: positive arity is a 'Fun',
-- nullary (updatable or single-entry) is a 'Thunk'.
classifyClosure :: Int -> String -> ClosureKind
classifyClosure arity _update
  | arity > 0 = FunClosure
  | otherwise = ThunkClosure

-- | Static worker method name for a local closure binding.
workerMethodName :: String -> Int -> String
workerMethodName base uniq = base ++ "$w" ++ show uniq

-- | Binary name of the @Fun@ subclass for a closure. 'Nothing' selects
-- the top-level shape (@Owner\/base$Fun@); 'Just' numbers apart local
-- closures sharing a binder base name.
funClassFor :: String -> String -> Maybe Int -> String
funClassFor owner base uniq =
  owner ++ "/" ++ base ++ "$Fun" ++ maybe "" show uniq

-- | Binary name of the @Thunk@ subclass for a nullary closure.
thunkClassFor :: String -> String -> Maybe Int -> String
thunkClassFor owner base uniq =
  owner ++ "/" ++ base ++ "$Thunk" ++ maybe "" show uniq

-- | Capture field names: @c0 .. c(n-1)@ in capture order.
closureFieldNames :: Int -> [String]
closureFieldNames n = ["c" ++ show i | i <- [0 .. n - 1]]

-- | @Fun.apply@ descriptor from the runtime contract.
funApplyDesc :: String
funApplyDesc = "([Ljava/lang/Object;)Ljava/lang/Object;"

-- | @Thunk.compute@ descriptor from the runtime contract.
thunkComputeDesc :: String
thunkComputeDesc = "()Ljava/lang/Object;"

-- | @Thunk.force@ descriptor from the runtime contract.
thunkForceDesc :: String
thunkForceDesc = "(Ljava/lang/Object;)Ljava/lang/Object;"

-- | Binary name of the partial-application node.
papClassName :: String
papClassName = "bridge/rt/Pap"

-- | @Pap@ constructor descriptor from the runtime contract.
papCtorDesc :: String
papCtorDesc = "(Lbridge/rt/Fun;[Ljava/lang/Object;)V"

-- | JVM method parameter word budget; wider constructors use the
-- back-patching creator instead of a mega-arity @\<init\>@.
maxJvmMethodParams :: Int
maxJvmMethodParams = 255
