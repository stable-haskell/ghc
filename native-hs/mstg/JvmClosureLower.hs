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
  , escapeBase
  , workerMethodName
  , funClassFor
  , thunkClassFor
  , closureFieldNames
  , funApplyDesc
  , thunkComputeDesc
  , thunkForceDesc
  , papClassName
  , papCtorDesc
  , funClassName
  , maxJvmMethodParams
  ) where

import Data.Char (ord)
import MstgTotal (hexDigitChar)

-- | Closure flavour selected by arity and update flag.
data ClosureKind = FunClosure | ThunkClosure deriving (Eq, Show)

-- | Classify a closure right-hand side: positive arity is a 'Fun',
-- nullary (updatable or single-entry) is a 'Thunk'.
classifyClosure :: Int -> String -> ClosureKind
classifyClosure arity _update
  | arity > 0 = FunClosure
  | otherwise = ThunkClosure

-- | Escape one binding base for classfile emission (method names
-- and class-name segments). Real GHC binders carry @/@, @\\@, @.@,
-- @;@, @[@, @<@, @>@, @=@ and operator punctuation (see
-- @GHC.Internal.Real.@'s @/@ or the @.@-qualified dictionary
-- selectors), which are illegal in JVM method names (JVMS @4.2.2@)
-- and in JAR entry segments. Collapsing them (e.g. every operator
-- to @_@) collides distinct binders, so this is an injective
-- Z-encoding emitting only @[A-Za-z0-9_$]@: @z@\/@Z@ escape first,
-- then one fixed code per illegal character, then a hex fallback for
-- anything else. Distinct binders never share an emitted name, and
-- no output character can violate JVMS @4.2.2@ (@.@, @;@, @[@,
-- @/@, @<@, @>@ are all gone; @/@ survives only as the package
-- separator the caller supplies). 'MstgToJvmClass.sanitize' is the
-- same mapping for module\/constructor\/external segments.
escapeBase :: String -> String
escapeBase base = encAll base ""
  where
    -- Right-nested 'ShowS' composition: the old 'concatMap enc'
    -- re-copied the growing prefix per input character (quadratic in
    -- the binder length); this allocates the mangled name once with
    -- an identical mapping.
    encAll = foldr (\c rest -> enc c . rest) id
    enc 'z' = showString "zz"
    enc 'Z' = showString "ZZ"
    enc '<' = showString "zl"
    enc '>' = showString "zg"
    enc '=' = showString "ze"
    enc '+' = showString "zp"
    enc '-' = showString "zm"
    enc '*' = showString "zt"
    enc '/' = showString "zs"
    enc '.' = showString "zd"
    enc ';' = showString "zsc"
    enc '[' = showString "zlb"
    enc ']' = showString "zrb"
    enc '#' = showString "zh"
    enc c
      | isSafe c = showChar c
      | otherwise = showString "z" . showString (hexOf (ord c)) . showString "U"
    isSafe c =
      (c >= 'a' && c <= 'y')
        || (c >= 'A' && c <= 'Y')
        || (c >= '0' && c <= '9')
        || c == '_' || c == '$'
    hexOf n
      | n == 0 = "0"
      | otherwise = reverse (hexDigits n)
    hexDigits 0 = ""
    hexDigits n =
      let (q, r) = n `divMod` 16
       in -- See Note [Total indexing over guarded lists] in MstgTotal:
          -- 'divMod' 16 keeps 'r' in 0..15; the fallback is unreachable.
          case hexDigitChar r of
            Just c -> c : hexDigits q
            Nothing -> '?' : hexDigits q

-- | Static worker method name for a local closure binding.
workerMethodName :: String -> Int -> String
workerMethodName base uniq = escapeBase base ++ "$w" ++ show uniq

-- | Binary name of the @Fun@ subclass for a closure. 'Nothing' selects
-- the top-level shape (@Owner\/base$Fun@); 'Just' numbers apart local
-- closures sharing a binder base name.
funClassFor :: String -> String -> Maybe Int -> String
funClassFor owner base uniq =
  owner ++ "/" ++ escapeBase base ++ "$Fun" ++ maybe "" show uniq

-- | Binary name of the @Thunk@ subclass for a nullary closure.
thunkClassFor :: String -> String -> Maybe Int -> String
thunkClassFor owner base uniq =
  owner ++ "/" ++ escapeBase base ++ "$Thunk" ++ maybe "" show uniq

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

-- | Binary name of the @Fun@ base class: the cast target for a
-- closure slot loaded into a @Pap@ (after a branch join the slot's
-- frame type is @Object@, which does not verify as a @Fun@ argument).
funClassName :: String
funClassName = "bridge/rt/Fun"

-- | JVM method parameter word budget; wider constructors use the
-- back-patching creator instead of a mega-arity @\<init\>@.
maxJvmMethodParams :: Int
maxJvmMethodParams = 255
