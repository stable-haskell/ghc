-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for wide local self backedges (Note [Wide local
-- self backedges]) through the public emitter
-- ('lowerProductionArchive'): a recursive let-no-escape worker
-- capturing a reference and a bound, whose counted tail loop calls
-- itself through its captured self @Pap@ lane.
--
-- * Regression\/positive: the one-word-formal fill shape and the
--   two-word-formal accumulate shape loop in place under the
--   bounded-tail guards (@tryEnterBoundedTail@ present); pre-fix
--   both paid one @Apply@ bounce per iteration with no guard.
--   The production seed-case shape (boxed-seed constructor case
--   whose arm applies a one-formal exit join that tail-applies
--   the worker) loops through the inlined evaluated-Con arm.
-- * Negative: a tail call through a different captured slot and a
--   three-formal-lane self call keep the exact apply fallback
--   (module compiles, no bounded-tail guard); a call through an
--   unknown local refuses the module fail-closed.  Join-inline
--   declines (replacement-key shadowing binder, join id in callee
--   position, zero literal divisor) and outer-binder self evidence
--   not from the exact recursive knot likewise keep the fallback;
--   the nonzero-literal @remInt#@ boundary still loops.
-- * Regression\/positive: the production two-site shape (extra
--   @+#@ prefix case, then @remInt#@ alternatives each applying
--   the exit join -- a computed word variable in the default arm,
--   the literal @0@ in the zero arm -- whose write body tail-applies
--   the worker with the global @void#@) loops through both inlined
--   sites.  Three join applications and a captured-alias actual
--   keep the exact fallback, as does any continuation binder
--   (case, alternative, or the state-token binder) rebinding a
--   copied join local between the join definition and its sites:
--   the copied body writes through the original captured index.
-- * Regression\/positive: the production fill shape (a @Ptr@
--   case with one @addr@ field in front of a boxed-seed case and
--   primop prefixes, then the same two-site join whose body
--   @plusAddr#@s the projected address and writes
--   @writeWord8OffAddr#@ with the global @void#@) loops in place.
--   Three join sites and a seed binder rebinding the copied
--   captured index keep the exact fallback; a non-token write
--   argument refuses fail-closed.
-- * Regression\/negative: the @Ptr@ fill cases above fail before
--   the carried join budget (the nested seed arm rechecked at 48
--   declines midway) and loop after it.  A plain long seed arm
--   with no exit-join let, between the 48 and 128 budgets, keeps
--   the exact fallback: 128 reaches only nested hits of an arm an
--   outer inline already checked, never ordinary entry points.
--
-- Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionWideLoopCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "WideLoopCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
arg :: MstgIdent -> MstgArg
arg = MVarArg
wId, lenId, rId, qId :: MstgIdent
wId = loc "w" 70; lenId = loc "len" 30; rId = loc "r" 50; qId = loc "q" 60
iId, accId :: MstgIdent
iId = loc "i" 2; accId = loc "acc" 3
op2 :: String -> MstgArg -> MstgArg -> MstgExpr
op2 name a1 a2 = MOp (MPrimOp name) [a1, a2] [MstgRep "int"] Nothing
defAlt :: MstgExpr -> MstgAlt
defAlt body = MstgAlt MDefaultAlt [] body
primCase :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
primCase s bd alts = MCase s bd (MPrimAlt (MstgRep "int")) alts
oneLit :: MstgArg
oneLit = MLitArg (NumberLit "int" "1")
-- | Counted loop body: exit at @i >= len@ returning @ret@, else
-- tail-call @callee@ with @nextArgs@ over the binding
-- @s1 = i + 1@.  The tail call sits in the word-case spine of the
-- worker's own block (no intervening lifted case continuation:
-- a continuation body is a separate block where the self
-- backedge neither targets nor may target this entry), mirroring
-- the inline-dispatched legs of the production loop.
loopBody :: MstgIdent -> MstgExpr -> [MstgArg] -> MstgExpr
loopBody callee ret nextArgs =
  primCase (op2 "<=#" (arg lenId) (arg iId)) (b "lv" ["int"] 31)
    [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] ret
    , defAlt (primCase (op2 "+#" (arg iId) oneLit) (b "s1" ["int"] 32)
        [ defAlt (MApp callee nextArgs) ]) ]
-- | Entry module: outer formals i0\/len\/r(\/q), recursive worker
-- @w@ over the given formals, entry tail-applies @w@ saturated.
mkMod :: [MstgIdent] -> [MstgBinder] -> [MstgBinder] -> MstgExpr
      -> [MstgArg] -> MstgModule
mkMod free outerArgs formals body entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] outerArgs
        (MLetNoEscape True [workerBind] (MApp wId entryArgs))
        (Just [MstgRep "int"]) Nothing)
    workerBind = MstgBind (MstgBinder wId [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "dont-care" free formals body
        (Just [MstgRep "int"]) Nothing)
i0B, lenB, rB, qB :: MstgBinder
i0B = b "i0" ["int"] 1; lenB = b "len" ["int"] 30
rB = b "r" ["lifted"] 50; qB = b "q" ["lifted"] 60
s1Id :: MstgIdent
s1Id = loc "s1" 32
-- (+) regression: one-word-formal fill shape (self @Pap@ lane).
fillMod :: MstgModule
fillMod = mkMod [wId, lenId, rId] [i0B, lenB, rB] [b "i" ["int"] 2]
  (loopBody wId (MVar iId) [arg s1Id] ) [arg (loc "i0" 1)]
-- (+) boundary: two-word-formal accumulate shape.
accMod :: MstgModule
accMod = mkMod [wId, lenId, rId] [i0B, lenB, rB]
  [b "acc" ["int"] 3, b "i" ["int"] 2]
  (loopBody wId (MVar accId) [arg accId, arg s1Id])
  [arg (loc "i0" 1), arg (loc "i0" 1)]
-- (-) The bail path must re-apply from the committed formal, even
-- when an intervening binder reuses its key. Here the constant actual
-- differs from the value of the shadowing case binder.
shadowFormalMod :: MstgModule
shadowFormalMod = mkMod [wId, lenId, rId] [i0B, lenB, rB] [b "i" ["int"] 2]
  (primCase (op2 "+#" (arg iId) oneLit) (b "i" ["int"] 2)
    [defAlt (MApp wId [oneLit])]) [arg (loc "i0" 1)]

-- (-) tail call through a different captured slot, not the self lane.
otherMod :: MstgModule
otherMod = mkMod [lenId, rId, qId] [i0B, lenB, rB, qB] [b "i" ["int"] 2]
  (loopBody qId (MVar iId) [arg s1Id] ) [arg (loc "i0" 1)]
-- (-) three formal lanes exceed the no-ApplyFrame fragment.
wideMod :: MstgModule
wideMod = mkMod [wId, lenId, rId] [i0B, lenB, rB]
  [b "a" ["int"] 4, b "c" ["int"] 5, b "i" ["int"] 2]
  (loopBody wId (MVar iId)
    [arg (loc "a" 4), arg (loc "c" 5), arg s1Id])
  [arg (loc "i0" 1), arg (loc "i0" 1), arg (loc "i0" 1)]
-- (-) unknown callee local refuses fail-closed.
ghostMod :: MstgModule
ghostMod = mkMod [wId, lenId, rId] [i0B, lenB, rB] [b "i" ["int"] 2]
  (loopBody (loc "ghost" 99) (MVar iId) [arg s1Id] ) [arg (loc "i0" 1)]
-- (+) regression: the production seed-case shape (Note
-- [Inlining an exit join in an evaluated-Con arm]): a recursive
-- worker over @(i, void)@ capturing its self lane, a boxed seed
-- and a bound, whose counted loop cases on the seed constructor
-- and, in that arm, applies a one-formal exit join at the tail of
-- a primop spine; the join body computes the next index and
-- tail-applies the worker saturated.  Pre-fix the evaluated-Con
-- arm declined on the let and the loop paid both bounces.
seedId, nId, joinId, dsId, yId, r53Id :: MstgIdent
seedId = loc "seed" 80; nId = loc "n" 82; joinId = loc "j" 83
dsId = loc "ds" 42; yId = loc "y" 41; r53Id = loc "r53" 43
voidId :: MstgIdent
voidId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing
intTyId, intConId :: MstgIdent
intTyId = MstgIdent (Just unitName) (Just moduleName) "t" "Int" Nothing Nothing
intConId = MstgIdent (Just unitName) (Just moduleName) "d" "I#" Nothing Nothing
prodJoinBody :: MstgExpr
prodJoinBody = primCase (op2 "+#" (arg iId) (arg dsId)) (b "s1" ["int"] 32)
  [defAlt (MApp wId [arg s1Id, MVarArg voidId])]
prodBodyJ :: MstgExpr -> MstgExpr
prodBodyJ joinBody =
  primCase (op2 "<=#" (arg nId) (arg iId)) (b "lv" ["int"] 31)
    [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar iId)
    , defAlt seedCase ]
  where
    seedCase = MCase (MVar seedId) (b "wild" ["lifted"] 40) (MAlgAlt intTyId)
      [MstgAlt (MDataAlt intConId) [b "y" ["int"] 41] armBody]
    armBody = MLetNoEscape False [joinBind] spineBody
    joinBind = MstgBind (MstgBinder joinId [MstgRep "lifted"] Nothing)
      (MClosure "jumped-to" "current" [wId, iId] [b "ds" ["int"] 42]
        joinBody (Just [MstgRep "int"]) Nothing)
    spineBody = primCase (op2 "+#" (arg yId) oneLit) (b "r53" ["int"] 43)
      [defAlt (MApp joinId [arg r53Id])]
prodModJ :: MstgExpr -> MstgModule
prodModJ joinBody = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon intConId intTyId 1 1 (FieldReps [MstgRep "int"])]
  , mstgTyCons = [MstgTyCon intTyId [(intConId, 1)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] outerArgs
        (MLetNoEscape True [workerBind] (MApp wId entryArgs))
        (Just [MstgRep "int"]) Nothing)
    workerBind = MstgBind (MstgBinder wId [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "dont-care" [wId, seedId, nId]
        [b "i" ["int"] 2, b "void" [] 4] (prodBodyJ joinBody)
        (Just [MstgRep "int"]) Nothing)
    outerArgs = [i0B, b "n" ["int"] 82, b "seed" ["lifted"] 80]
    entryArgs = [arg (loc "i0" 1), MVarArg voidId]
prodMod :: MstgModule
prodMod = prodModJ prodJoinBody
-- (+) boundary: literal-divisor @remInt#@ (nonzero) in the join body.
remBody :: String -> MstgExpr
remBody lit = primCase
  (op2 "remInt#" (arg dsId) (MLitArg (NumberLit "int" lit)))
  (b "s1" ["int"] 32)
  [defAlt (MApp wId [arg s1Id, MVarArg voidId])]
-- (-) regression: join-body case binder carries the replacement
-- (actual) key, shadowing it at the substituted formal occurrence.
shadowBody :: MstgExpr
shadowBody = primCase
  (op2 "+#" (arg iId) (arg dsId)) (b "r53" ["int"] 43)
  [defAlt (MApp wId [arg dsId, MVarArg voidId])]
-- (-) join id in callee position inside the join body.
joinCalleeBody :: MstgExpr
joinCalleeBody = primCase
  (op2 "+#" (arg iId) (arg dsId)) (b "s1" ["int"] 32)
  [defAlt (MApp joinId [arg s1Id, MVarArg voidId])]
-- (+) regression: the production two-site shape (Note
-- [Inlining an exit join in an evaluated-Con arm]): the Con arm
-- starts with a @+#@ case, then binds the exit join and splits on
-- @remInt#@ by 251, applying the join in both alternatives (a
-- computed word variable, and the literal 0 in the zero arm); the
-- join body narrows the word, writes through the captured array
-- with the global @void#@ token, and tail-applies the worker.
-- Pre-fix this declined on the prefix case, the second site and
-- the literal actual, emitting byte-identical fallback code.
arrId, xId, rrId, s53Id, w46Id, w47Id :: MstgIdent
arrId = loc "arr" 84; xId = loc "x" 44; rrId = loc "rr" 51
s53Id = loc "s53" 53; w46Id = loc "w46" 46; w47Id = loc "w47" 47
unitConId :: MstgIdent
unitConId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "(##)" Nothing Nothing
prod2JoinBody :: MstgExpr
prod2JoinBody = MCase
  (MOp (MPrimOp "int2Word#") [arg dsId] [MstgRep "word"] Nothing)
  (b "w46" ["word"] 46) (MPrimAlt (MstgRep "word"))
  [defAlt (MCase
    (MOp (MPrimOp "wordToWord8#") [arg w46Id] [MstgRep "word8"] Nothing)
    (b "w47" ["word8"] 47) (MPrimAlt (MstgRep "word8"))
    [defAlt writeCaseExpr])]
  where
    writeCaseExpr = MCase
      (MOp (MPrimOp "writeWord8Array#")
        [MVarArg arrId, arg iId, arg w47Id, MVarArg voidId] [] Nothing)
      (b "s2" [] 48) (MMultiAlt 0)
      [MstgAlt (MDataAlt unitConId) [] tailExpr]
    tailExpr = primCase (op2 "+#" (arg iId) oneLit) (b "s1" ["int"] 32)
      [defAlt (MApp wId [arg s1Id, MVarArg voidId])]
litAlt :: String -> MstgExpr -> MstgAlt
litAlt lit body = MstgAlt (MLitAlt (NumberLit "int" lit)) [] body
zeroLit :: MstgArg
zeroLit = MLitArg (NumberLit "int" "0")
prod2RemCase :: MstgArg -> MstgExpr
prod2RemCase defActual =
  primCase (op2 "remInt#" (arg xId) (MLitArg (NumberLit "int" "251")))
    (b "rr" ["int"] 51)
    [ defAlt (primCase (op2 "+#" (arg rrId) oneLit) (b "s53" ["int"] 53)
        [defAlt (MApp joinId [defActual])])
    , litAlt "0" (MApp joinId [zeroLit]) ]
prod2BodyJ :: MstgExpr -> MstgExpr
prod2BodyJ letBody =
  primCase (op2 "<=#" (arg nId) (arg iId)) (b "lv" ["int"] 31)
    [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar iId)
    , defAlt seedCase ]
  where
    seedCase = MCase (MVar seedId) (b "wild" ["lifted"] 40)
      (MAlgAlt intTyId)
      [MstgAlt (MDataAlt intConId) [b "y" ["int"] 41] prefixCase]
    prefixCase = primCase (op2 "+#" (arg iId) (arg yId)) (b "x" ["int"] 44)
      [defAlt (MLetNoEscape False [joinBind] letBody)]
    joinBind = MstgBind (MstgBinder joinId [MstgRep "lifted"] Nothing)
      (MClosure "jumped-to" "current" [wId, iId, arrId] [b "ds" ["int"] 42]
        prod2JoinBody (Just [MstgRep "int"]) Nothing)
prod2ModJ :: MstgExpr -> MstgModule
prod2ModJ letBody = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon intConId intTyId 1 1 (FieldReps [MstgRep "int"])]
  , mstgTyCons = [MstgTyCon intTyId [(intConId, 1)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] outerArgs
        (MLetNoEscape True [workerBind] (MApp wId entryArgs))
        (Just [MstgRep "int"]) Nothing)
    workerBind = MstgBind (MstgBinder wId [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "dont-care" [wId, arrId, seedId, nId]
        [b "i" ["int"] 2, b "void" [] 4] (prod2BodyJ letBody)
        (Just [MstgRep "int"]) Nothing)
    outerArgs = [i0B, b "n" ["int"] 82, b "seed" ["lifted"] 80
                , b "arr" ["lifted"] 84]
    entryArgs = [arg (loc "i0" 1), MVarArg voidId]
prod2Mod :: MstgModule
prod2Mod = prod2ModJ (prod2RemCase (arg s53Id))
-- (-) three join applications exceed the two-site bound.
prod2ThreeMod :: MstgModule
prod2ThreeMod = prod2ModJ
  (primCase (op2 "remInt#" (arg xId) (MLitArg (NumberLit "int" "251")))
    (b "rr" ["int"] 51)
    [ defAlt (primCase (op2 "+#" (arg rrId) oneLit) (b "s53" ["int"] 53)
        [defAlt (MApp joinId [arg s53Id])])
    , litAlt "0" (MApp joinId [zeroLit])
    , litAlt "1" (MApp joinId [oneLit]) ])
-- (-) regression: a continuation case binder rebinds the captured
-- worker index @i@ before both join sites; the copied join body
-- writes through the original @i@, so inlining under that binder
-- would write through the wrong index.
prod2CaptureShadowMod :: MstgModule
prod2CaptureShadowMod = prod2ModJ
  (primCase (op2 "+#" (arg xId) oneLit) (b "i" ["int"] 2)
    [defAlt (prod2RemCase (arg s53Id))])
-- (-) alternative binder rebinds the captured index the same way.
prod2CaptureAltShadowMod :: MstgModule
prod2CaptureAltShadowMod = prod2ModJ
  (primCase (op2 "+#" (arg xId) oneLit) (b "t" ["int"] 90)
    [MstgAlt MDefaultAlt [b "i" ["int"] 2] (prod2RemCase (arg s53Id))])
-- (-) case binder carries the @void#@ state-token identity the
-- copied body passes to the write and the worker tail.
prod2TokenShadowMod :: MstgModule
prod2TokenShadowMod = prod2ModJ
  (primCase (op2 "+#" (arg xId) oneLit) (MstgBinder voidId [MstgRep "int"] Nothing)
    [defAlt (prod2RemCase (arg s53Id))])
-- (-) computed actual aliases a join capture (the worker index).
prod2AliasMod :: MstgModule
prod2AliasMod = prod2ModJ (prod2RemCase (arg iId))
-- (-) regression: an inner non-recursive worker capturing an
-- outer binder with the same key and arity as itself.  The
-- carried known-bind arity coincides, but no recursive knot
-- installed this self lane, so the wide backedge must not fire.
forgedMod :: MstgModule
forgedMod = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] [i0B, lenB, rB]
        (MLetNoEscape False [outerBind]
          (MLetNoEscape False [innerBind] (MApp wId [arg (loc "i0" 1)])))
        (Just [MstgRep "int"]) Nothing)
    outerBind = MstgBind (MstgBinder wId [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "dont-care" [] [b "j" ["int"] 7]
        (MVar (loc "j" 7)) (Just [MstgRep "int"]) Nothing)
    innerBind = MstgBind (MstgBinder wId [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "dont-care" [wId, lenId, rId] [b "i" ["int"] 2]
        (loopBody wId (MVar iId) [arg s1Id])
        (Just [MstgRep "int"]) Nothing)
-- (+) regression: the production fill shape (Note
-- [Already-evaluated Con case shortcut]): a recursive worker over
-- @(i, void)@ capturing its self lane, a boxed seed, a pointer and
-- a bound; the counted loop cases on the @Ptr@ (one @addr@ field),
-- then on the seed @Int@, then @*#@\/@+#@ primop prefixes bind the
-- one-formal exit join, applied at the two @remInt#@ sites; the
-- join body narrows the word, @plusAddr#@s the projected @addr@,
-- writes @writeWord8OffAddr#@ with the global @void#@ and
-- tail-applies the worker.  Pre-fix the @Ptr@ arm declined on the
-- reference-lane field, the nested seed case and the address
-- primops, paying both continuation bounces per element.
ptrId, addrId, s16Id, s13Id :: MstgIdent
ptrId = loc "ipv" 86; addrId = loc "addr" 87
s16Id = loc "s16" 88; s13Id = loc "s13" 85
j1Id :: MstgIdent
j1Id = loc "$j1" 77
sat18Id, sat19Id, sat20Id, sat21Id, sat22Id :: MstgIdent
sat18Id = loc "sat18" 18; sat19Id = loc "sat19" 19
sat20Id = loc "sat20" 20; sat21Id = loc "sat21" 21
sat22Id = loc "sat22" 22
ptrTyId, ptrConId :: MstgIdent
ptrTyId = MstgIdent (Just unitName) (Just moduleName) "t" "Ptr" Nothing Nothing
ptrConId = MstgIdent (Just unitName) (Just moduleName) "d" "Ptr" Nothing Nothing
addrJoinBody :: MstgArg -> MstgExpr
addrJoinBody tokArg = MCase
  (MOp (MPrimOp "int2Word#") [arg dsId] [MstgRep "word"] Nothing)
  (b "w46" ["word"] 46) (MPrimAlt (MstgRep "word"))
  [defAlt (MCase
    (MOp (MPrimOp "wordToWord8#") [arg w46Id] [MstgRep "word8"] Nothing)
    (b "w47" ["word8"] 47) (MPrimAlt (MstgRep "word8"))
    [defAlt plusCase])]
  where
    plusCase = MCase
      (MOp (MPrimOp "plusAddr#") [MVarArg addrId, arg iId]
        [MstgRep "addr"] Nothing)
      (b "s16" ["addr"] 88) (MPrimAlt (MstgRep "addr"))
      [defAlt writeCaseExpr]
    writeCaseExpr = MCase
      (MOp (MPrimOp "writeWord8OffAddr#")
        [MVarArg s16Id, MLitArg (NumberLit "int" "0"), arg w47Id, tokArg]
        [] Nothing)
      (b "s2" [] 89) (MMultiAlt 0)
      [MstgAlt (MDataAlt unitConId) [] tailExpr]
    tailExpr = primCase (op2 "+#" (arg iId) oneLit) (b "s1" ["int"] 32)
      [defAlt (MApp wId [arg s1Id, MVarArg voidId])]
addrFillBody :: MstgBinder -> MstgArg -> MstgArg -> MstgExpr -> MstgExpr
addrFillBody seedBinder seedArg tokArg letBody =
  primCase (op2 "<=#" (arg nId) (arg iId)) (b "lv" ["int"] 31)
    [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar iId)
    , defAlt ptrCase ]
  where
    ptrCase = MCase (MVar ptrId) (b "wild3" ["lifted"] 91) (MAlgAlt ptrTyId)
      [MstgAlt (MDataAlt ptrConId) [b "addr" ["addr"] 87] seedCase]
    seedCase = MCase (MVar seedId) (b "wild4" ["lifted"] 92) (MAlgAlt intTyId)
      [MstgAlt (MDataAlt intConId) [seedBinder]
        (primCase (op2 "*#" (arg iId) (MLitArg (NumberLit "int" "31")))
          (b "s13" ["int"] 85)
          [defAlt (primCase (op2 "+#" (arg s13Id) seedArg) (b "x" ["int"] 44)
             [defAlt (MLetNoEscape False [joinBind] letBody)])])]
    joinBind = MstgBind (MstgBinder joinId [MstgRep "lifted"] Nothing)
      (MClosure "jumped-to" "current" [wId, iId, addrId] [b "ds" ["int"] 42]
        (addrJoinBody tokArg) (Just [MstgRep "int"]) Nothing)
addrFillModJ :: MstgBinder -> MstgArg -> MstgArg -> MstgExpr -> MstgModule
addrFillModJ seedBinder seedArg tokArg letBody = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [ MstgDataCon intConId intTyId 1 1 (FieldReps [MstgRep "int"])
                   , MstgDataCon ptrConId ptrTyId 1 1 (FieldReps [MstgRep "addr"]) ]
  , mstgTyCons = [MstgTyCon intTyId [(intConId, 1)], MstgTyCon ptrTyId [(ptrConId, 1)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] outerArgs
        (MLetNoEscape True [workerBind, j1Bind] (MApp wId entryArgs))
        (Just [MstgRep "int"]) Nothing)
    j1Bind = MstgBind (MstgBinder j1Id [MstgRep "lifted"] Nothing)
      (MClosure "jumped-to" "current" [loc "i0" 1] [b "void" [] 4]
        (MVar (loc "i0" 1)) (Just [MstgRep "int"]) Nothing)
    workerBind = MstgBind (MstgBinder wId [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "dont-care" [wId, seedId, ptrId, nId, j1Id]
        [b "i" ["int"] 2, b "void" [] 4]
        (addrFillBody seedBinder seedArg tokArg letBody)
        (Just [MstgRep "int"]) Nothing)
    outerArgs = [i0B, b "n" ["int"] 82, b "seed" ["lifted"] 80
                , b "ipv" ["lifted"] 86]
    entryArgs = [arg (loc "i0" 1), MVarArg voidId]
addrFillMod :: MstgModule
addrFillMod = addrFillModJ (b "y" ["int"] 41) (arg yId) (MVarArg voidId)
  (prod2RemCase (arg s53Id))
addrThreeLetBody :: MstgExpr
addrThreeLetBody =
  primCase (op2 "remInt#" (arg xId) (MLitArg (NumberLit "int" "251")))
    (b "rr" ["int"] 51)
    [ defAlt (primCase (op2 "+#" (arg rrId) oneLit) (b "s53" ["int"] 53)
        [defAlt (MApp joinId [arg s53Id])])
    , litAlt "0" (MApp joinId [zeroLit])
    , litAlt "1" (MApp joinId [oneLit]) ]
-- (+) regression: the exact pinned fill let body (dump460
-- addr-scan-copy): the @remInt#@ default arm normalises through
-- @<#@, @andI#@, @-#@, @andI#@, @+#@ prim cases before applying
-- the write join, the @0@ arm applies it to the literal, and the
-- @1@ arm applies the further exit join @$j1@ (one void formal)
-- with the erased token.  Pre-fix the non-join exit application
-- declined the whole inline (and the composed walker count
-- exceeded the old budget), so no backedge guard was emitted.
addrRealLetBodyJ :: MstgExpr -> MstgExpr
addrRealLetBodyJ exitApp =
  primCase (op2 "remInt#" (arg xId) (MLitArg (NumberLit "int" "251")))
    (b "rr" ["int"] 51)
    [ defAlt (primCase (op2 "<#" (arg xId) zeroLit) (b "sat18" ["int"] 18)
        [defAlt (primCase (op2 "andI#" (arg sat18Id) oneLit) (b "sat19" ["int"] 19)
          [defAlt (primCase (op2 "-#" zeroLit (arg sat19Id)) (b "sat20" ["int"] 20)
            [defAlt (primCase (op2 "andI#" (arg sat20Id)
                                  (MLitArg (NumberLit "int" "251")))
                          (b "sat21" ["int"] 21)
              [defAlt (primCase (op2 "+#" (arg rrId) (arg sat21Id))
                              (b "sat22" ["int"] 22)
                [defAlt (MApp joinId [arg sat22Id])])])])])])
    , litAlt "0" (MApp joinId [zeroLit])
    , litAlt "1" exitApp ]
addrRealLetBody :: MstgExpr
addrRealLetBody = addrRealLetBodyJ (MApp j1Id [MVarArg voidId])
-- (-) regression: a plain long seed arm (fourteen @+#@ cases) with
-- no exit-join let to inline, between the ordinary 48 budget and
-- the composed 128 budget.  No outer inline checked this arm, so
-- the carried budget must not reach it and it keeps the fallback;
-- a globally raised plain budget would loop it in place.
plainChain :: Int -> MstgArg -> MstgExpr
plainChain 0 cur = MApp wId [cur, MVarArg voidId]
plainChain k cur =
  primCase (op2 "+#" cur oneLit)
    (b ("c" ++ show k) ["int"] (300 + fromIntegral k))
    [defAlt (plainChain (k - 1)
                (arg (loc ("c" ++ show k) (300 + fromIntegral k))))]
plainLongMod :: MstgModule
plainLongMod = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon intConId intTyId 1 1 (FieldReps [MstgRep "int"])]
  , mstgTyCons = [MstgTyCon intTyId [(intConId, 1)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] outerArgs
        (MLetNoEscape True [workerBind] (MApp wId entryArgs))
        (Just [MstgRep "int"]) Nothing)
    workerBind = MstgBind (MstgBinder wId [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "dont-care" [wId, seedId, nId]
        [b "i" ["int"] 2, b "void" [] 4] plainLongBody
        (Just [MstgRep "int"]) Nothing)
    outerArgs = [i0B, b "n" ["int"] 82, b "seed" ["lifted"] 80]
    entryArgs = [arg (loc "i0" 1), MVarArg voidId]
    plainLongBody =
      primCase (op2 "<=#" (arg nId) (arg iId)) (b "lv" ["int"] 31)
        [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar iId)
        , defAlt seedCase ]
    seedCase = MCase (MVar seedId) (b "wild" ["lifted"] 40) (MAlgAlt intTyId)
      [MstgAlt (MDataAlt intConId) [b "y" ["int"] 41]
        (plainChain 14 (arg yId))]
-- (-) the exit arm applies a join-body binder (@s1@) as callee:
-- verbatim admission refuses, and the fallback app of the unbound
-- word local refuses fail-closed (no silent miscompile).
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (\c -> fromIntegral (ord c) :: Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectLoop :: String -> MstgModule -> IO ()
expectLoop label moduled = case runMod moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> do
    unless (hasUtf8 "tryEnterBoundedTail" prog)
      (failCheck (label ++ " lacks the bounded-tail backedge guard"))
    unless (hasUtf8 "$direct" prog)
      (failCheck (label ++ " lacks the eager $direct fallback"))
expectNoLoop :: String -> MstgModule -> IO ()
expectNoLoop label moduled = case runMod moduled of
  Left why -> failCheck (label ++ " fallback leaked as refusal: " ++ why)
  Right prog -> do
    unless (not (hasUtf8 "tryEnterBoundedTail" prog))
      (failCheck (label ++ " unexpectedly emitted a wide backedge"))
    unless (hasUtf8 "$direct" prog)
      (failCheck (label ++ " lacks the eager $direct fallback"))
expectRefused :: String -> MstgModule -> IO ()
expectRefused label moduled = case runMod moduled of
  Left _ -> pure ()
  Right _ -> failCheck (label ++ " unexpectedly lowered")
main :: IO ()
main = do
  expectLoop "fill-one-word" fillMod
  expectLoop "acc-two-word" accMod
  expectLoop "prod-seed-join" prodMod
  expectLoop "prod-rem-literal" (prodModJ (remBody "2"))
  expectNoLoop "prod-rem-zero" (prodModJ (remBody "0"))
  expectNoLoop "prod-shadow-actual" (prodModJ shadowBody)
  expectRefused "prod-join-callee" (prodModJ joinCalleeBody)
  expectLoop "prod2-two-site" prod2Mod
  expectNoLoop "prod2-three-sites" prod2ThreeMod
  expectNoLoop "prod2-capture-shadow" prod2CaptureShadowMod
  expectNoLoop "prod2-capture-alt-shadow" prod2CaptureAltShadowMod
  expectNoLoop "prod2-token-shadow" prod2TokenShadowMod
  expectNoLoop "prod2-alias-actual" prod2AliasMod
  expectNoLoop "forged-self-evidence" forgedMod
  expectNoLoop "shadow-formal" shadowFormalMod
  expectNoLoop "other-slot" otherMod
  expectNoLoop "three-lanes" wideMod
  expectRefused "ghost-callee" ghostMod
  expectLoop "addr-fill-ptr-join" addrFillMod
  expectNoLoop "plain-long-seed" plainLongMod
  expectNoLoop "addr-fill-three-sites"
    (addrFillModJ (b "y" ["int"] 41) (arg yId) (MVarArg voidId)
      addrThreeLetBody)
  expectNoLoop "addr-fill-capture-shadow"
    (addrFillModJ (b "i" ["int"] 2) (arg iId) (MVarArg voidId)
      (prod2RemCase (arg s53Id)))
  expectRefused "addr-fill-non-token-write"
    (addrFillModJ (b "y" ["int"] 41) (arg yId) (arg iId)
      (prod2RemCase (arg s53Id)))
  expectLoop "addr-fill-real-shape"
    (addrFillModJ (b "y" ["int"] 41) (arg yId) (MVarArg voidId)
      addrRealLetBody)
  expectRefused "addr-fill-exit-jbody-binder"
    (addrFillModJ (b "y" ["int"] 41) (arg yId) (MVarArg voidId)
      (addrRealLetBodyJ (MApp s1Id [MVarArg voidId])))
