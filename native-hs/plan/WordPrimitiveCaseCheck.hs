-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Synthetic typed-source regression and independent branch/physical models.
-- These public-AST fixtures do not claim canonical/schema admission or capture.
-- Strict build: base plus family/model/AST/reader/lowerer/worker-encoder.
-- Full Word# output, including every high bit, is defined and observed.
-- All Haskell execution and original native/JAR qualification remain UNRUN.
module Main (main) where

import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Word (Word64)
import Data.List (findIndex)
import WordPrimitiveCase (projectWordPrimitiveCasePlan)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

type Choice = (Integer,Integer,Integer,Integer,Integer)
wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawChooseWord" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
topID, formalID, caseID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawChooseWord" Nothing Nothing
formalID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
caseID = AstIdent BindingEntity Nothing Nothing "v" "scrut" Nothing (Just 1)
local :: AstIdent -> AstBinder
local ident = AstBinder ident [AstRep "word"] Nothing
literal :: Integer -> AstExpr
literal = AstLit . NumberLiteral "word" . show
body :: Choice -> AstExpr
body (a,b,d,y,z) = AstCase (AstApp formalID []) (local caseID) (PrimAlt (AstRep "word"))
  [AstAlt DefaultAlt [] (literal d),AstAlt (LitAlt (NumberLiteral "word" (show a))) [] (literal y)
  ,AstAlt (LitAlt (NumberLiteral "word" (show b))) [] (literal z)]
document :: Choice -> AstDoc
document choice = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [local formalID] (body choice) (Just [AstRep "word"]) Nothing)]] [] [] []
original :: Choice
original = (0,18446744073709551615,1,18446744073709551615,9223372036854775808)
choices :: [Choice]
choices = [original,(18446744073709551615,0,1,9223372036854775808,18446744073709551615)
  ,(9223372036854775808,1,18446744073709551615,0,9223372036854775807)
  ,(9223372036854775807,9223372036854775808,18446744073709551615,0,9223372036854775809)
  ,(18446744073709551615,18446744073709551614,9223372036854775807,9223372036854775808,0)
  ,(0,1,0,0,0)]
project :: AstDoc -> Either String Plan
project = projectWordPrimitiveCasePlan wanted method docHash sourceHash
accepted :: AstDoc -> (Plan -> Bool) -> Bool
accepted doc test = case project doc of
  Right p -> validatePlan p == Right () && test p
  Left _ -> False
roundTrip :: Plan -> Bool
roundTrip p = (parseJson (encodePlan p) >>= decodePlan) == Right p

-- Exhaustive fixture transforms: impossible constructors fail loudly rather
-- than leave a mutation ineffective or use partial record updates.
mapRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
mapRhs change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup rec binds) = AstBindGroup rec [AstBind b (change r) | AstBind b r <- binds]
    item other = other
closure :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
closure change = mapRhs apply
  where
    apply c@AstClosure {} = change c
    apply AstConRhs {} = error "word-primitive-case fixture expected AstClosure"
setBody :: AstExpr -> AstDoc -> AstDoc
setBody expression = closure change
  where
    change c@AstClosure {} = c {closureBody = expression}
    change AstConRhs {} = error "word-primitive-case body fixture expected AstClosure"
mapTop :: (AstBinder -> AstBinder) -> AstDoc -> AstDoc
mapTop change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup rec binds) = AstBindGroup rec [AstBind (change b) r | AstBind b r <- binds]
    item (AstString b bytes) = AstString (change b) bytes
changeFormal :: (AstIdent -> AstIdent) -> Bool -> AstDoc -> AstDoc
changeFormal change matching = closure update
  where
    update c@AstClosure {closureBody = AstCase scrut binder altType alts} =
      c {closureArgs = [local (change formalID)],closureBody = AstCase
        (if matching then AstApp (change formalID) [] else scrut) binder altType alts}
    update _ = error "word-primitive-case formal fixture shape differs"
changeCase :: (AstBinder -> AstBinder) -> AstDoc -> AstDoc
changeCase change = setBody (AstCase (AstApp formalID []) (change (local caseID))
  (PrimAlt (AstRep "word")) originalAlts)
originalAlts :: [AstAlt]
originalAlts = case body original of
  AstCase _ _ _ alts -> alts
  _ -> error "word-primitive-case original alternatives absent"
withAlts :: [AstAlt] -> AstDoc
withAlts alts = setBody (AstCase (AstApp formalID []) (local caseID) (PrimAlt (AstRep "word")) alts) (document original)

-- Independent expected signed wire for the full uint64 source domain.
-- The source oracle below stays unsigned; only this wire conversion and the
-- physical Int64 operand model interpret the signed LONG carrier.
wireWord :: Integer -> Integer
wireWord n = if n < 9223372036854775808 then n else n - 18446744073709551616

-- Independent literal wire, not the producer's private builder.
expectedCode :: Choice -> [Op]
expectedCode (a,b,d,y,z) =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2
  ,OLLoad 2,OLdcLong (wireWord a),OLCmp,OIfeq "caseA",OLLoad 2,OLdcLong (wireWord b),OLCmp,OIfeq "caseB"
  ,OLdcLong (wireWord d),OLStore 4,OGoto "return",OLabel "caseA" [0,1,2],OLdcLong (wireWord y),OLStore 4,OGoto "return"
  ,OLabel "caseB" [0,1,2],OLdcLong (wireWord z),OLStore 4,OLabel "return" [0,1,2,4]
  ,OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]

positiveChecks :: [(String,Bool)]
positiveChecks =
  [("exact wire/codec " ++ show c,accepted (document c) (\p -> pCode p == expectedCode c && roundTrip p)) | c <- choices]
  ++ [("exact transport/provenance",accepted base (\p -> pWorker p == WorkerIdent "main" "Main" "rawChooseWord" "v"
      && pMethod p == MethodRef "hs/main/Main" "b7" && pDocHash p == docHash && pSrcHash p == sourceHash
      && pAdmission p == Admission (pWorker p) docHash sourceHash planGate))
  ,("fixed geometry",accepted base (\p -> length (pCode p)==32 && pReserved p==exactReserved
      && pSlots p==[SlotDecl 2 2 TyLong,SlotDecl 4 2 TyLong]
      && [ids | OLabel _ ids <- pCode p]==[[0,1],[0,1,2],[0,1,2],[0,1,2,4]]))
  ,("top present ordinal zero",accepted (mapTop (\b -> b {binderIdent=topID {identOrdinal=Just 0}}) base) roundTrip)
  ,("top maximum ordinal",accepted (mapTop (\b -> b {binderIdent=topID {identOrdinal=Just 2147483647}}) base) roundTrip)
  ,("consistent original formal rename",accepted (changeFormal (\i -> i {identName="renamed",identOrdinal=Just 2147483647}) True base) roundTrip)
  ,("unused fresh case rename is valid",accepted (changeCase (\b -> b {binderIdent=caseID {identName="unused",identOrdinal=Just 2147483647}}) base) roundTrip)
  ,("fresh fullID may share name",accepted (changeCase (\b -> b {binderIdent=formalID {identOrdinal=Just 1}}) base) roundTrip)
  ,("local formal name bound",isLeft (project (changeFormal (\i -> i {identName=replicate 1048577 'x'}) True base)))
  ,("dotted module owner law",let d=(mapTop (\b -> b {binderIdent=topID {identModule=Just "Data.Prim"}}) base) {astModule="Data.Prim"}
      in case projectWordPrimitiveCasePlan (wanted {wwModule="Data.Prim"}) (method {msOwner="hs/main/Data/Prim"}) docHash sourceHash d of
          Right p -> roundTrip p; Left _ -> False)
  ,("current context",accepted (closure (\c -> case c of
      r@AstClosure {} -> r {closureCcs="current"}; AstConRhs {} -> error "closure context") base) roundTrip)
  ,("exported true",accepted (mapTop (\b -> b {binderExported=Just True}) base) roundTrip)
  ,("canonical maximum method",case projectWordPrimitiveCasePlan wanted (method {msName="b2147483647"}) docHash sourceHash base of
      Right p -> roundTrip p; Left _ -> False)
  ,("uppercase hashes",case projectWordPrimitiveCasePlan wanted method (replicate 64 'A') (replicate 64 'B') base of
      Right p -> roundTrip p; Left _ -> False)]
  where base=document original

identityMutations :: [(String,AstIdent -> AstIdent)]
identityMutations =
  [("entity",\i -> i {identEntity=TyconEntity}),("namespace",\i -> i {identNamespace="f"})
  ,("parent",\i -> i {identParent=Just ""}),("qualified unit",\i -> i {identUnit=Just "main"})
  ,("qualified module",\i -> i {identModule=Just "Main"}),("absent ordinal",\i -> i {identOrdinal=Nothing})
  ,("negative ordinal",\i -> i {identOrdinal=Just (-1)}),("overflow ordinal",\i -> i {identOrdinal=Just 2147483648})
  ,("empty name",\i -> i {identName=""})]

refusalChecks :: [(String,Bool)]
refusalChecks =
  [("malformed top "++name,isLeft (project (mapTop (\b -> b {binderIdent=change topID}) base)))
      | (name,change) <- [("entity",\i -> i {identEntity=TyconEntity}),("namespace",\i -> i {identNamespace="f"})
          ,("unit absent",\i -> i {identUnit=Nothing}),("module absent",\i -> i {identModule=Nothing})
          ,("name bound",\i -> i {identName=replicate 1048577 'x'})]]
  ++ [("malformed formal "++name,isLeft (project (changeFormal change True base))) | (name,change) <- identityMutations]
  ++ [("malformed case binder "++name,isLeft (project (changeCase (\b -> b {binderIdent=change caseID}) base)))
      | (name,change) <- identityMutations]
  ++ [("scrutinee fullID "++name,isLeft (project (setBody
      (AstCase (AstApp (change formalID) []) (local caseID) (PrimAlt (AstRep "word")) originalAlts) base)))
      | (name,change) <- identityMutations ++ [("different name",\i -> i {identName="other"}),("different ordinal",\i -> i {identOrdinal=Just 9})]]
  ++ [("envelope "++name,isLeft (project doc)) | (name,doc) <- envelopeMutations]
  ++ [("literal text "++show text++" at "++show position,isLeft (project (badLiteral position (NumberLiteral "word" text))))
      | text <- ["","-0","-1","00","01","+1"," 1","1 ","1.0","1e0","--1","١","１"
          ,"18446744073709551616","-18446744073709551616",replicate 21 '1']
      ,position <- [0..4 :: Int]]
  ++ [("literal kind "++show lit++" at "++show position,isLeft (project (badLiteral position lit)))
      | lit <- [NumberLiteral "int" "1",NumberLiteral "word8" "1",NumberLiteral "word16" "1",NumberLiteral "word32" "1",NumberLiteral "word64" "1",FloatBits "00000000",DoubleBits "0000000000000000",CharLiteral "97",NullAddrLiteral]
      ,position <- [0..4 :: Int]]
  ++ [("method "++label,isLeft (projectWordPrimitiveCasePlan wanted target docHash sourceHash base))
      | (label,target) <- [("bankX",method {msBankX=1}),("bankY",method {msBankY=0}), ("owner",method {msOwner="Other"}), ("wrong qualified owner",method {msOwner="hs/other/Main"})
          ,("leading zero",method {msName="b00"}),("negative",method {msName="b-1"}),("overflow",method {msName="b2147483648"})
          ,("Unicode",method {msName="b١"})]]
  ++ [("document hash",isLeft (projectWordPrimitiveCasePlan wanted method "short" sourceHash base))
     ,("source hash",isLeft (projectWordPrimitiveCasePlan wanted method docHash "short" base))
     ,("wanted namespace",isLeft (projectWordPrimitiveCasePlan (wanted {wwNs="f"}) method docHash sourceHash base))]
  where base=document original

badLiteral :: Int -> AstLiteral -> AstDoc
badLiteral position lit = withAlts
  [AstAlt DefaultAlt [] (if position==2 then AstLit lit else literal 1)
  ,AstAlt (LitAlt (if position==0 then lit else NumberLiteral "word" "0")) [] (if position==3 then AstLit lit else literal 18446744073709551615)
  ,AstAlt (LitAlt (if position==1 then lit else NumberLiteral "word" "18446744073709551615")) [] (if position==4 then AstLit lit else literal 9223372036854775808)]

envelopeMutations :: [(String,AstDoc)]
envelopeMutations =
  [("missing",base {astItems=[]}),("duplicate",base {astItems=astItems base++astItems base})
  ,("projection ordinal collision",base {astItems=astItems base++astItems (mapTop (\b -> b {binderIdent=topID {identOrdinal=Just 0}}) base)})
  ,("string collision",base {astItems=astItems base++[AstString (AstBinder (topID {identOrdinal=Just 0}) [AstRep "addr"] (Just False)) "00"]})
  ,("only string",base {astItems=[AstString (AstBinder topID [AstRep "addr"] (Just False)) "00"]})
  ,("wrong unit",base {astUnit="other"}),("wrong module",base {astModule="Other"}),("wrong version",base {astVersion="2.1"})
  ,("top parent",mapTop (\b -> b {binderIdent=topID {identParent=Just "p"}}) base)
  ,("top bad ordinal",mapTop (\b -> b {binderIdent=topID {identOrdinal=Just (-1)}}) base)
  ,("top wrong reps",mapTop (\b -> b {binderReps=[AstRep "word"]}) base)
  ,("top missing exported",mapTop (\b -> b {binderExported=Nothing}) base)
  ,("empty top group",base {astItems=[AstBindGroup True []]})
  ,("nonrecursive nonsingleton",base {astItems=[AstBindGroup False
      [AstBind b r | doc <- [base,mapTop (\b -> b {binderIdent=topID {identName="unrelated"}}) base]
                  ,AstBindGroup _ binds <- astItems doc,AstBind b r <- binds]]})
  ,("formal word64",mutateClosure (\c -> case c of r@AstClosure {} -> r {closureArgs=[AstBinder formalID [AstRep "word64"] Nothing]}; AstConRhs {} -> error "formal word64"))
  ,("result word64",mutateClosure (\c -> case c of r@AstClosure {} -> r {closureTypeReps=Just [AstRep "word64"]}; AstConRhs {} -> error "result word64"))
  ,("case binder word64",changeCase (\b -> b {binderReps=[AstRep "word64"]}) base)
  ,("formal wrong reps",mutateClosure (\c -> case c of r@AstClosure {} -> r {closureArgs=[AstBinder formalID [AstRep "int"] Nothing]}; AstConRhs {} -> error "formal reps"))
  ,("formal exported",mutateClosure (\c -> case c of r@AstClosure {} -> r {closureArgs=[AstBinder formalID [AstRep "word"] (Just False)]}; AstConRhs {} -> error "formal exported"))
  ,("no formal",mutateClosure (\c -> case c of r@AstClosure {} -> r {closureArgs=[]}; AstConRhs {} -> error "formal absent"))
  ,("two formals",mutateClosure (\c -> case c of r@AstClosure {} -> r {closureArgs=[local formalID,local caseID]}; AstConRhs {} -> error "formal extra"))
  ,("capture",mutateClosure (\c -> case c of r@AstClosure {} -> r {closureFree=[formalID]}; AstConRhs {} -> error "capture"))
  ,("updatable",mutateClosure (\c -> case c of r@AstClosure {} -> r {closureUpdate="updatable"}; AstConRhs {} -> error "update"))
  ,("missing result",mutateClosure (\c -> case c of r@AstClosure {} -> r {closureTypeReps=Nothing}; AstConRhs {} -> error "result absent"))
  ,("wrong result",mutateClosure (\c -> case c of r@AstClosure {} -> r {closureTypeReps=Just [AstRep "int"]}; AstConRhs {} -> error "result wrong"))]
  ++ [("dead_end "++show flag,mutateClosure (\c -> case c of r@AstClosure {} -> r {closureDeadEnd=Just flag}; AstConRhs {} -> error "dead end")) | flag <- [False,True]]
  ++ [("profiling "++ccs,mutateClosure (\c -> case c of r@AstClosure {} -> r {closureCcs=ccs}; AstConRhs {} -> error "ccs")) | ccs <- ["caf","singleton","unknown"]]
  ++ [("shape "++name,setBody expr base) | (name,expr) <-
      [("tick",AstTick "source" (body original)),("literal",literal 3),("call",AstApp topID [AstVar formalID])
      ,("let",AstLet False [] (body original)),("comparison Op scrutinee",AstCase (AstOp (PrimOp "eqWord#") [AstVar formalID,AstLitArg (NumberLiteral "word" "0")] [AstRep "int"] Nothing) (local caseID) (PrimAlt (AstRep "word")) originalAlts)
      ,("applied formal",AstCase (AstApp formalID [AstVar formalID]) (local caseID) (PrimAlt (AstRep "word")) originalAlts)
      ,("wrong alt rep",AstCase (AstApp formalID []) (local caseID) (PrimAlt (AstRep "int")) originalAlts)
      ,("poly alt",AstCase (AstApp formalID []) (local caseID) PolyAlt originalAlts)]]
  ++ [("case binder collides",changeCase (const (local formalID)) base)
     ,("case binder reps",changeCase (\b -> b {binderReps=[AstRep "int"]}) base)
     ,("case binder exported",changeCase (\b -> b {binderExported=Just False}) base)]
  ++ [("alternatives "++name,withAlts alts) | (name,alts) <-
      [("DEFAULT last",[armA,armB,def]),("DEFAULT middle",[armA,def,armB]),("missing",[def,armA])
      ,("extra",[def,armA,armB,armB]),("duplicate tag",[def,armA,armA]),("duplicate DEFAULT",[def,def,armB])
      ,("alt binder",[def,AstAlt (LitAlt (NumberLiteral "word" "0")) [local caseID] (literal 18446744073709551615),armB])
      ,("nonliteral leaf",[AstAlt DefaultAlt [] (AstApp formalID []),armA,armB])]]
  ++ [("selection budget suffix",base {astItems=astItems base++replicate 65537 (AstString (AstBinder (topID {identName="unrelated"}) [AstRep "addr"] (Just False)) "")})]
  where
    base=document original
    mutateClosure change=closure change base
    def=AstAlt DefaultAlt [] (literal 1)
    armA=AstAlt (LitAlt (NumberLiteral "word" "0")) [] (literal 18446744073709551615)
    armB=AstAlt (LitAlt (NumberLiteral "word" "18446744073709551615")) [] (literal 9223372036854775808)

-- Independent mathematical decision table; no compare/branch implementation.
reference :: Choice -> Integer -> Integer
reference (a,b,d,y,z) input = case lookup input [(a,y),(b,z)] of Just result -> result; Nothing -> d
inputs :: [Word64]
inputs = [0,18446744073709551615,1,2,3,7,42,255,256,65535,65536
  ,2147483647,2147483648,4294967295,4294967296
  ,9223372036854775807,9223372036854775808,9223372036854775809
  ,18446744073709551614,6148914691236517205,12297829382473034410
  ,81985529216486895,18364758544493064720,4611686018427387904]
  ++ [0..128] ++ [2^bit | bit <- [0..63 :: Int]] ++ [maxBound-2^bit | bit <- [0..63 :: Int]]

-- Physical model executes actual bank/local/operand-stack ops and forward PCs.
-- Int64 comparison produces JVM int -1/0/1; equality uses ONLY its zero.
-- Full unsigned input/output bits cross the model boundary via Word64.
data Value = Fiber | Bank | Small Integer | Wide Int64 deriving (Eq,Show)
physical :: Plan -> Word64 -> Maybe (Word64,Int)
physical plan input = do
  (result,peak) <- go 80 0 [] [] (fromIntegral input) 0
  Just (fromIntegral result,peak)
  where
    code=pCode plan
    at pc=case drop pc code of op:_ -> Just op; [] -> Nothing
    jump pc label=do
      target <- findIndex (\op -> case op of OLabel name _ -> name==label; _ -> False) code
      if target>pc then Just target else Nothing
    wordsUsed= sum . map (\v -> case v of Wide _ -> 2; _ -> 1)
    go :: Int -> Int -> [Value] -> [(Int,Int64)] -> Int64 -> Int -> Maybe (Int64,Int)
    go fuel pc stack locals result peak
      | fuel<=0 = Nothing
      | otherwise = do
          op <- at pc
          let next stack' locals' result'=go (fuel-1) (pc+1) stack' locals' result' (max peak (wordsUsed stack'))
          case (op,stack) of
            (OLabel _ _,_) -> next stack locals result
            (OALoad 1,_) -> next (Fiber:stack) locals result
            (OGetField,Fiber:rest) -> next (Bank:rest) locals result
            (OLdcInt n,_) -> next (Small n:stack) locals result
            (OLALoad,Small 0:Bank:rest) -> next (Wide result:rest) locals result
            (OLdcLong n,_) -> next (Wide (fromInteger n):stack) locals result
            (OLStore slot,Wide n:rest) -> next rest ((slot,n):filter ((/=slot).fst) locals) result
            (OLLoad slot,_) -> do n <- lookup slot locals; next (Wide n:stack) locals result
            (OLCmp,Wide right:Wide left:rest) -> next (Small (if left<right then -1 else if left==right then 0 else 1):rest) locals result
            (OIfeq label,Small n:rest) ->
              if n==0 then do
                target <- jump pc label
                go (fuel-1) target rest locals result peak
              else next rest locals result
            (OIflt label,Small n:rest) ->
              if n<0 then do
                target <- jump pc label
                go (fuel-1) target rest locals result peak
              else next rest locals result
            (OGoto label,_) -> do target <- jump pc label; go (fuel-1) target stack locals result peak
            (OLAStore,Wide n:Small 0:Bank:rest) -> next rest locals n
            (OIReturn,[Small 2]) -> Just (result,peak)
            _ -> Nothing

modelChecks :: [(String,Bool)]
modelChecks = [("physical/reference "++show choice++" "++show input,accepted (document choice) (\p ->
  physical p input==Just (fromInteger (reference choice (toInteger input)),4))) | choice <- choices,input <- inputs]

replaceAt :: Int -> Op -> [Op] -> [Op]
replaceAt 0 op (_:rest)=op:rest
replaceAt n op (x:rest) | n>0=x:replaceAt (n-1) op rest
replaceAt _ _ _=error "canonical word-primitive-case plan index absent"
mutationChecks :: [(String,Bool)]
mutationChecks = case project (document original) of
  Left _ -> [("base must admit",False)]
  Right p ->
    [("reject "++name,isLeft (validatePlan changed)) | (name,changed) <-
      [("reserved",p {pReserved=[]}),("overlap",p {pSlots=[SlotDecl 2 2 TyLong,SlotDecl 3 2 TyLong]})
      ,("local cap",p {pSlots=[SlotDecl 2 2 TyLong,SlotDecl 16 2 TyLong]})
      ,("op cap",p {pCode=pCode p++replicate 65 (OLdcLong 0)})
      ,("label cap",p {pCode=[OLabel ("extra"++show i) [0,1] | i <- [0..16 :: Int]]++pCode p})
      ,("branch uninitialized result",edit 17 (OLabel "caseA" [0,1,2,4]) p)
      ,("join loses result",edit 24 (OLabel "return" [0,1,2]) p)
      ,("wrong LONG lane",edit 6 (OALoad 2) p),("underflow",edit 6 OLCmp p)
      ,("wrong return code",edit 30 (OLdcInt 0) p),("backward branch",edit 20 (OGoto "entry") p)
      ,("missing target",edit 9 (OIfeq "absent") p)]]
    ++ [("wrong first target is structurally refused",validatePlan (edit 9 (OIfeq "caseB") p)
          ==Left "initialized mismatch at label: caseA")
       ,("wrong second target is structurally refused",validatePlan (edit 13 (OIfeq "caseA") p)
          ==Left "initialized mismatch at label: caseB")]
    ++ [("semantic "++name,validatePlan changed==Right () && any (\x -> physical changed x /= Just (fromInteger (reference original (toInteger x)),4)) inputs)
      | (name,changed) <- [("first tag",edit 7 (OLdcLong 2) p),("second tag",edit 11 (OLdcLong 3) p)
          ,("first equality to less",edit 9 (OIflt "caseA") p),("second equality to less",edit 13 (OIflt "caseB") p)
          ,("both targets swapped",edit 13 (OIfeq "caseA") (edit 9 (OIfeq "caseB") p))
          ,("default result",edit 14 (OLdcLong 99) p),("first result",edit 18 (OLdcLong 99) p)
          ,("second result",edit 22 (OLdcLong 99) p)
          ,("tag truncated to63bits",edit 11 (OLdcLong 9223372036854775807) p)
          ,("maxWord return truncated",edit 18 (OLdcLong 9223372036854775807) p)
          ,("highbit return lost",edit 22 (OLdcLong 0) p)
          ,("first arm falls through",p {pCode=take 20 (pCode p)++drop 21 (pCode p)})]]
    ++ [("unknown raw gate rejected at validation",let changed=p {pAdmission=(pAdmission p) {aGate="future"}}
          in case parseJson (encodePlan changed) >>= decodePlan of
            Right decoded -> decoded==changed && validatePlan decoded==Left
              "admission.gate is not native-plan-v1, native-plan-v1.1, native-plan-v1.2, native-plan-v1.3, native-plan-v1.4, native-plan-v1.5, or native-plan-v1.6"
            Left _ -> False)]
  where edit index op p=p {pCode=replaceAt index op (pCode p)}

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks=positiveChecks++refusalChecks++modelChecks++mutationChecks
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ")++name)) checks
  if and (map snd checks)
    then putStrLn ("Word primitive case: "++show (length checks)++" controls passed")
    else exitFailure
