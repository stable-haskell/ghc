-- SPDX-License-Identifier: Apache-2.0
-- | Triad for saturated join workers (slot 69):
-- 'lowerNonRecBind' in 'JvmProductionLower' built an eager
-- @Pap@ (via 'localPap') for every open nonrecursive local
-- closure, and a saturated tail jump to a @jumped-to@ join
-- then paid @Apply.apply*@ on that fresh @Pap@ at every jump
-- (production allocation: the @$j2@ joins of the @-O1@ dump --
-- one @int@ formal, three captures -- saturated-jumped in
-- case arms were 99.6% of sampled allocation). A narrow
-- eligible shape now trades the @Pap@ for the shared join
-- worker of Note [Saturated join workers]: the body is
-- generated once over 'workerWithCaptures', the @LJoin@
-- location records the expanded captures plus the planned
-- formal reps, and a saturated tail application transfers
-- through 'lowerCallTail' (fiber-bank lanes, @f.next@, the
-- fuel-checked bounce) -- no @Pap@, no @Apply@, no Java
-- recursion. Eligibility is exactly: non-recursive
-- let-no-escape, @jumped-to@ update, concrete result shape,
-- not dead-end, at least one physical capture, binder key
-- not among its own captures. Every other bind keeps the
-- @localPap@ lowering verbatim, and every non-saturated or
-- escaping use of a promoted join refuses fail-closed.
--
-- (R) the evidenced shape: one @int@ formal, word+ref+ref
-- captures, saturated jumps in the let body -- lowers with
-- neither the @Pap@ nor the @Apply@ owner in the class
-- bytes.
-- (+) a two-formal (word+ref) saturated join, a nested
-- join (an eligible join whose body jumps to an eligible
-- inner join over the same capture, expanded injectively),
-- and a saturated jump inside a case arm (captures resolved
-- from the arm environment, the rebasing 'joinTailTransfer'
-- performs) each lower Pap\/Apply-free. A void formal supplied
-- the erased state token, a void capture beside a physical one
-- (reloaded by key at the jump), a @Just False@ dead-end flag
-- (only @Just True@ opts out), a multi-result join consumed as
-- an @MMultiAlt@ scrutinee (the continuation installs the
-- declared tuple shape), an ordinary updatable thunk capturing
-- the promoted join (expanded captures rebased onto the thunk
-- worker's parameters), and a jump in scrutinee position
-- inside a proven forwarder top (the one ResForward-adjacent
-- shape the planner admits; scrutinee lowers at its concrete
-- shape, the arm forwards through Apply) likewise lower
-- without a Pap for the join.
-- (-) escaping uses (bare variable, reference argument),
-- under- and over-saturated applications, a wrong result
-- shape at the jump, an unknown capture, and a multi-rep
-- formal all refuse with their needles; plain-let,
-- non-@jumped-to@, and recursive-group twins of the (R)
-- bind keep the ordinary Pap\/Apply lowering, as does a
-- @deadEnd = Just True@ twin. A non-token actual at a void
-- formal refuses fail-closed, and a tail jump to a promoted
-- join from a nothing-reps forwarder-shaped top refuses at
-- planning (@uninferrable result reps@, identical on the
-- parent: 'forwardsResult' never admits a concrete-reps local
-- join as a forwarding tail, so no ResForward-actual jump to a
-- promoted join is reachable in a planned module).
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionSaturatedJoin69Check.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"; modName = "SaturatedJoin69Check"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
funBind :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
funBind n args res body = MstgBind (binder (top "v" n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
intP :: MstgIdent -> MstgBinder
intP i = binder i ["int"]
refP :: MstgIdent -> MstgBinder
refP i = binder i ["lifted"]
wId, fId, pId, sId :: MstgIdent
wId = loc "w" 6; fId = loc "f" 61; pId = loc "p" 62
sId = loc "s" 9
jId, dsId, drId :: MstgIdent
jId = loc "j" 4; dsId = loc "ds" 7; drId = loc "dr" 8
fnRId :: MstgIdent
fnRId = top "v" "fnR"
-- A lifted-argument top used only by the escaping-argument
-- negative: @fnR r = case r of _ -> 0@.
fnRBind :: MstgBind
fnRBind = funBind "fnR" [refP (loc "fr" 63)] ["int"]
  (MCase (MVar (loc "fr" 63)) (binder (loc "dfr" 64) ["lifted"]) MPolyAlt
    [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))])
wrapW :: MstgExpr -> MstgIdent -> Integer -> MstgExpr
wrapW acc w i = MCase (MVar w) (binder (loc "dw" (80 + i)) ["int"])
  (MPrimAlt (MstgRep "int")) [MstgAlt MDefaultAlt [] acc]
wrapR :: MstgExpr -> MstgIdent -> Integer -> MstgExpr
wrapR acc r i = MCase (MVar r) (binder (loc "dsx" i) ["lifted"])
  MPolyAlt [MstgAlt MDefaultAlt [] acc]
plusW :: MstgIdent -> MstgIdent -> MstgExpr
plusW a b = MOp (MPrimOp "+#") [MVarArg a, MVarArg b] [MstgRep "int"] Nothing
-- The (R) body: captures @w@ (word), @f@\/@p@ (refs) and the
-- @ds@ formal all mentioned, result @int@.
jBody :: MstgExpr
jBody = wrapR (wrapR (wrapW (plusW wId dsId) wId 0) fId 100) pId 101
jBind :: String -> MstgBind
jBind upd = jBindDE upd Nothing
jBindDE :: String -> Maybe Bool -> MstgBind
jBindDE upd de = MstgBind (binder jId ["lifted"])
  (MClosure upd "dont-care" [] [binder dsId ["int"]] jBody
    (Just [MstgRep "int"]) de)
lit3, lit5 :: MstgArg
lit3 = MLitArg (NumberLit "int" "3"); lit5 = MLitArg (NumberLit "int" "5")
data LetKind = LetNoEscape | LetPlain | LetRecursive
run :: [MstgBinder] -> [String] -> LetKind -> MstgBind -> MstgExpr
    -> Either String ProductionProgram
run params res kind bind body = case lowerProductionArchive [mkMod] of
    Left why -> Left why
    Right (classes, _) -> Right (ProductionProgram modName classes)
  where
    entryBody = case kind of
      LetNoEscape -> MLetNoEscape False [bind] body
      LetPlain -> MLet False [bind] body
      LetRecursive -> MLet True [bind] body
    mkMod = MstgModule
      { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
      , mstgItems = [MBindGroup False
          [fnRBind, funBind "entry" params res entryBody]] }
bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False
lacks :: String -> Either String ProductionProgram -> Bool
lacks needle r = case r of
  Right prog -> not (needle `isInfixOf` bytesOf prog)
  Left _ -> False
both :: (Either String ProductionProgram -> Bool)
     -> (Either String ProductionProgram -> Bool)
     -> Either String ProductionProgram -> Bool
both p q r = p r && q r
leftWith :: String -> Either String ProductionProgram -> Bool
leftWith needle (Left why) = needle `isInfixOf` why
leftWith _ (Right _) = False
rightB :: Either String ProductionProgram -> Bool
rightB (Right _) = True
rightB (Left _) = False
papFree :: Either String ProductionProgram -> Bool
papFree r = lacks "ghcjvm/rts/Pap" r && lacks "ghcjvm/rts/Apply" r
  && lacks "unsafeSharingEnv" r && lacks "apply1W" r
paramsR :: [MstgBinder]
paramsR = [intP wId, refP fId, refP pId]
jumpR :: MstgExpr
jumpR = MApp jId [lit3]
-- (+) two-formal join: @int@ and @lifted@ formals, @w@ captured.
j2Bind :: MstgBind
j2Bind = MstgBind (binder jId ["lifted"])
  (MClosure "jumped-to" "dont-care" []
    [binder dsId ["int"], binder drId ["lifted"]]
    (wrapW (MCase (MVar drId) (binder (loc "ddr" 30) ["lifted"]) MPolyAlt
      [MstgAlt MDefaultAlt [] (MVar dsId)]) wId 1)
    (Just [MstgRep "int"]) Nothing)
-- (+) nested joins: the outer join's body jumps to the inner
-- join, which captures the same entry word through the
-- outer worker's capture parameter.
joId, jiId, doId, diId :: MstgIdent
joId = loc "jo" 20; jiId = loc "ji" 21
doId = loc "do" 22; diId = loc "di" 23
jInnerBind :: MstgBind
jInnerBind = MstgBind (binder jiId ["lifted"])
  (MClosure "jumped-to" "dont-care" [] [binder diId ["int"]]
    (plusW wId diId) (Just [MstgRep "int"]) Nothing)
jOuterBind :: MstgBind
jOuterBind = MstgBind (binder joId ["lifted"])
  (MClosure "jumped-to" "dont-care" [] [binder doId ["int"]]
    (MLetNoEscape False [jInnerBind] (MApp jiId [MVarArg doId]))
    (Just [MstgRep "int"]) Nothing)
-- (+) malformed and unknown-capture join bodies.
jBadBody :: MstgBind
jBadBody = MstgBind (binder jId ["lifted"])
  (MClosure "jumped-to" "dont-care" [] [binder dsId ["int"]]
    (plusW (loc "u" 99) dsId) (Just [MstgRep "int"]) Nothing)
jBadReps :: MstgBind
jBadReps = MstgBind (binder jId ["lifted"])
  (MClosure "jumped-to" "dont-care" [] [binder dsId ["int", "int"]]
    jBody (Just [MstgRep "int"]) Nothing)
-- (+) void formal: @tok@ is the entry's erased state token
-- (a @void@ formal binds @LVoid@); the join's second formal is
-- void and carries no lane. A non-token actual there refuses.
tokId, vjId :: MstgIdent
tokId = loc "tok" 24; vjId = loc "vj" 25
voidP :: MstgIdent -> MstgBinder
voidP i = binder i ["void"]
jVoidFormalBind :: MstgBind
jVoidFormalBind = MstgBind (binder jId ["lifted"])
  (MClosure "jumped-to" "dont-care" []
    [binder dsId ["int"], voidP vjId]
    (wrapW (plusW wId dsId) wId 3)
    (Just [MstgRep "int"]) Nothing)
paramsVoid :: [MstgBinder]
paramsVoid = [intP wId, voidP tokId]
-- (+) void capture: @tok@ is captured beside the physical word
-- capture @w@ and passed on as @fnV@'s void formal inside the
-- join worker; at the jump it reloads by key (@LVoid@ present).
fnVId :: MstgIdent
fnVId = top "v" "fnV"
fnVBind :: MstgBind
fnVBind = funBind "fnV" [voidP (loc "fv" 62), binder (loc "fi" 63) ["int"]]
  ["int"] (MVar (loc "fi" 63))
jVoidCaptureBind :: MstgBind
jVoidCaptureBind = MstgBind (binder jId ["lifted"])
  (MClosure "jumped-to" "dont-care" [] [binder dsId ["int"]]
    (wrapW (MApp fnVId [MVarArg tokId, MVarArg dsId]) wId 4)
    (Just [MstgRep "int"]) Nothing)
-- Generalised runner for the cases below: several let-no-escape
-- binds, extra tops, and tuple data-cons for the multi case.
runG :: [MstgBinder] -> [String] -> [MstgBind] -> MstgExpr
     -> [MstgBind] -> [MstgDataCon] -> Either String ProductionProgram
runG params res binds body extra dcs = case lowerProductionArchive [mkMod] of
    Left why -> Left why
    Right (classes, _) -> Right (ProductionProgram modName classes)
  where
    mkMod = MstgModule
      { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = dcs, mstgTyCons = [], mstgExternals = []
      , mstgItems = [MBindGroup False
          (extra ++ [funBind "entry" params res
            (MLetNoEscape False binds body)])] }
runTops :: [MstgBind] -> Either String ProductionProgram
runTops binds = case lowerProductionArchive [mkMod] of
    Left why -> Left why
    Right (classes, _) -> Right (ProductionProgram modName classes)
  where
    mkMod = MstgModule
      { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
      , mstgItems = [MBindGroup False binds] }
-- (+) multi-result join in scrutinee position: declared
-- @[int, lifted]@ (a tuple shape), consumed by @MMultiAlt@.
tyId, pairCon :: MstgIdent
tyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Solo#" Nothing Nothing
pairCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(#,#)" Nothing Nothing
jmId, maId, mbId :: MstgIdent
jmId = loc "jm" 26; maId = loc "ma" 27; mbId = loc "mb" 28
pairDC :: [MstgDataCon]
pairDC = [MstgDataCon pairCon tyId 1 2 (UnboxedLayout "tuple")]
jMultiBind :: MstgBind
jMultiBind = MstgBind (binder jmId ["lifted"])
  (MClosure "jumped-to" "dont-care" [] [binder dsId ["int"]]
    (wrapW (MUnboxedReturn pairCon [MVarArg dsId, MVarArg fId]) wId 5)
    (Just [MstgRep "int", MstgRep "lifted"]) Nothing)
multiBody :: MstgExpr
multiBody = MCase (MApp jmId [lit3]) (binder (loc "dsm" 29) ["lifted"])
  (MMultiAlt 2)
  [MstgAlt (MDataAlt pairCon)
    [binder maId ["int"], binder mbId ["lifted"]] (MVar maId)]
-- (+) ordinary thunk capturing a promoted join: the join here
-- returns the captured reference, so the thunk worker's tail
-- jump matches its @ResR@ shape; the thunk's expanded captures
-- rebase @w@\/@f@ onto the thunk worker's parameters.
thId :: MstgIdent
thId = loc "th" 30
jThBind :: MstgBind
jThBind = MstgBind (binder jId ["lifted"])
  (MClosure "jumped-to" "dont-care" [] [binder dsId ["int"]]
    (wrapW (MVar fId) wId 6) (Just [MstgRep "lifted"]) Nothing)
thBind :: MstgBind
thBind = MstgBind (binder thId ["lifted"])
  (MClosure "updatable" "dont-care" [] [] (MApp jId [lit3])
    (Just [MstgRep "lifted"]) Nothing)
-- (+) forwarder scrutinee: @fwdS@ has omitted result reps and
-- forwards its lifted formal @k2@; the promoted join (capturing
-- @k2@) sits in its word-case scrutinee, lowered at @ResW@.
k2Id, dwSId, fwdSId :: MstgIdent
k2Id = loc "k2" 31; dwSId = loc "dws" 32; fwdSId = top "v" "fwdS"
jSBind :: MstgBind
jSBind = MstgBind (binder jId ["lifted"])
  (MClosure "jumped-to" "dont-care" [] [binder dsId ["int"]]
    (wrapR (MVar dsId) k2Id 7) (Just [MstgRep "int"]) Nothing)
fwdSBind :: MstgBind
fwdSBind = MstgBind (binder fwdSId ["lifted"])
  (MClosure "reentrant" "dont-care" [] [refP k2Id]
    (MLetNoEscape False [jSBind]
      (MCase (MApp jId [lit3]) (binder dwSId ["int"])
        (MPrimAlt (MstgRep "int"))
        [MstgAlt MDefaultAlt [] (MApp k2Id [MVarArg dwSId])]))
    Nothing Nothing)
-- (-) closest ResForward-actual attempt: a nothing-reps top whose
-- tail jumps to a concrete-reps promoted join. 'forwardsResult'
-- cannot prove it (the join is never a forwarding tail), so
-- planning refuses the omitted reps on parent and branch alike.
fwdRId :: MstgIdent
fwdRId = top "v" "fwdR"
fwdRBind :: MstgBind
fwdRBind = MstgBind (binder fwdRId ["lifted"])
  (MClosure "reentrant" "dont-care" [] [refP k2Id]
    (MLetNoEscape False [jSBind] (MApp jId [lit3]))
    Nothing Nothing)
checks :: [(String, Bool)]
checks =
  [ ("R-saturated-join-no-pap",
      papFree (run paramsR ["int"] LetNoEscape (jBind "jumped-to") jumpR))
  , ("+two-formal-join",
      papFree (run paramsR ["int"] LetNoEscape j2Bind
        (MApp jId [lit5, MVarArg fId])))
  , ("+nested-join",
      papFree (run [intP wId] ["int"] LetNoEscape jOuterBind
        (MApp joId [lit3])))
  , ("+case-arm-jump",
      papFree (run [intP wId, intP sId] ["int"] LetNoEscape
        (MstgBind (binder jId ["lifted"])
          (MClosure "jumped-to" "dont-care" [] [binder dsId ["int"]]
            (wrapW (plusW wId dsId) wId 2) (Just [MstgRep "int"]) Nothing))
        (MCase (MVar sId) (binder (loc "sw" 10) ["int"])
          (MPrimAlt (MstgRep "int"))
          [MstgAlt MDefaultAlt [] (MApp jId [MVarArg (loc "sw" 10)])])))
  , ("-escaping-value",
      leftWith "join escapes as a value"
        (run paramsR ["lifted"] LetNoEscape (jBind "jumped-to") (MVar jId)))
  , ("-escaping-argument",
      leftWith "join escapes as a reference"
        (run paramsR ["int"] LetNoEscape (jBind "jumped-to")
          (MApp fnRId [MVarArg jId])))
  , ("-undersaturated",
      leftWith "join applied to 0 arguments"
        (run paramsR ["int"] LetNoEscape (jBind "jumped-to") (MApp jId [])))
  , ("-oversaturated",
      leftWith "saturated join transfer only"
        (run paramsR ["int"] LetNoEscape (jBind "jumped-to")
          (MApp jId [lit3, lit5])))
  , ("-result-shape-mismatch",
      leftWith "result shape mismatch"
        (run paramsR ["lifted"] LetNoEscape (jBind "jumped-to") jumpR))
  , ("-unknown-capture",
      leftWith "captures unknown"
        (run [intP wId] ["int"] LetNoEscape jBadBody
          (MApp jId [lit3])))
  , ("-multi-rep-formal",
      leftWith "multi-rep binder"
        (run paramsR ["int"] LetNoEscape jBadReps jumpR))
  , ("-plain-let-keeps-pap",
      both (has "ghcjvm/rts/Pap") (has "ofW1R2")
        (run paramsR ["int"] LetPlain (jBind "jumped-to") jumpR))
  , ("-reentrant-keeps-pap",
      both (has "ghcjvm/rts/Pap") (has "ofW1R2")
        (run paramsR ["int"] LetNoEscape (jBind "reentrant") jumpR))
  , ("-recursive-keeps-pap",
      both (has "unsafeSharingEnv") (has "apply1W")
        (run paramsR ["int"] LetRecursive (jBind "jumped-to") jumpR))
  , ("+void-formal-join",
      papFree (run paramsVoid ["int"] LetNoEscape jVoidFormalBind
        (MApp jId [lit3, MVarArg tokId])))
  , ("+void-capture-join",
      papFree (runG paramsVoid ["int"] [jVoidCaptureBind] jumpR
        [fnRBind, fnVBind] []))
  , ("-void-formal-non-token",
      leftWith "non-state-token argument for void formal"
        (run paramsVoid ["int"] LetNoEscape jVoidFormalBind
          (MApp jId [lit3, lit5])))
  , ("+deadend-false-join",
      papFree (run paramsR ["int"] LetNoEscape
        (jBindDE "jumped-to" (Just False)) jumpR))
  , ("-deadend-true-keeps-pap",
      both (has "ghcjvm/rts/Pap") (has "ofW1R2")
        (run paramsR ["int"] LetNoEscape
          (jBindDE "jumped-to" (Just True)) jumpR))
  , ("+multi-scrutinee-join",
      papFree (runG [intP wId, refP fId] ["int"] [jMultiBind] multiBody
        [] pairDC))
  , ("+thunk-captures-join",
      papFree (runG [intP wId, refP fId] ["int"] [jThBind, thBind]
        (wrapR (MLit (NumberLit "int" "0")) thId 8) [] []))
  , ("+forwarder-scrutinee-jump",
      both rightB (both (lacks "SaturatedJoin69Check.j/pap")
        (has "ghcjvm/rts/Apply"))
        (runTops [fnRBind, fwdSBind]))
  , ("-resforward-actual-jump-uninferrable",
      leftWith "uninferrable result reps"
        (runTops [fnRBind, fwdRBind]))
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionSaturatedJoin69Check ok=" ++ show (length checks))
