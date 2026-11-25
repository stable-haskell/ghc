-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Synthetic typed-source controls, not capture or canonical/schema admission.
-- Integer modulo/piecewise arithmetic is the independent oracle; Word64 executes
-- LONG bit patterns and Int64 supplies the JVM signed lcmp interpretation.
-- Strict build: base + family/model/AST/reader/lowerer/worker-encoder roots.
-- Every Haskell/native/frontend/JAR execution remains UNRUN until qualified.
-- Declared table: 25 positive + 215 refusal + 602 model + 34 mutation = 876.
{-# LANGUAGE LambdaCase #-}
module Main (main) where

import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Word (Word64)
import Data.List (findIndex)
import WordJoin (projectWordJoinPlan)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

wanted :: WantedWorker
wanted=WantedWorker "main" "Main" "rawJoinWord" "v"
method :: MethodSpec
method=MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash=replicate 64 'a'
sourceHash=replicate 64 'b'
topID :: AstIdent
topID=AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawJoinWord" Nothing Nothing
ident :: String -> Integer -> AstIdent
ident name ordinal=AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)
type Names=(AstIdent,AstIdent,AstIdent,AstIdent,AstIdent,AstIdent,AstIdent)
names :: Names
names=(ident "x" 0,ident "y" 1,ident "finish" 2,ident "z" 3,ident "condition" 4,ident "positive" 5,ident "zero" 6)
asList :: Names -> [AstIdent]
asList (a,b,c,d,e,f,g)=[a,b,c,d,e,f,g]
fromList :: [AstIdent] -> Names
fromList [a,b,c,d,e,f,g]=(a,b,c,d,e,f,g)
fromList _=error "join fixture requires seven original local identities"
roleID :: Int -> AstIdent
roleID role=case drop role (asList names) of
  i:_ | role>=0 -> i
  _ -> error "join fixture role index absent"
local :: String -> AstIdent -> AstBinder
local rep i=AstBinder i [AstRep rep] Nothing
op :: String -> [AstArg] -> AstExpr
op name args=AstOp (PrimOp name) args
  [AstRep (if name `elem` ["eqWord#","ltWord#"] then "int" else "word")] Nothing
num :: String -> AstArg
num=AstLitArg . NumberLiteral "word"
arm :: AstIdent -> AstIdent -> AstIdent -> String -> AstExpr
arm x join temporary name=AstCase (op name [AstVar x,num "1"]) (local "word" temporary)
  (PrimAlt (AstRep "word")) [AstAlt DefaultAlt [] (AstApp join [AstVar temporary])]
body :: Names -> AstExpr
body (x,y,join,z,condition,positive,zero)=AstLetNoEscape False
  [AstBind (local "lifted" join) (AstClosure "jumped-to" "dont-care" [y] [local "word" z]
    (op "plusWord#" [AstVar z,AstVar y]) (Just [AstRep "word"]) Nothing)]
  (AstCase (op "eqWord#" [AstVar x,num "0"]) (local "int" condition) (PrimAlt (AstRep "int"))
    [AstAlt DefaultAlt [] (arm x join positive "plusWord#")
    ,AstAlt (LitAlt (NumberLiteral "int" "1")) [] (arm x join zero "minusWord#")])
document :: Names -> AstDoc
document ns@(x,y,_,_,_,_,_)=AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just True))
    (AstClosure "reentrant" "dont-care" [] [local "word" x,local "word" y] (body ns) (Just [AstRep "word"]) Nothing)]] [] [] []
base :: AstDoc
base=document names
project :: AstDoc -> Either String Plan
project=projectWordJoinPlan wanted method docHash sourceHash
accepted :: AstDoc -> (Plan -> Bool) -> Bool
accepted doc test=case project doc of Right p -> validatePlan p==Right () && test p; Left _ -> False
roundTrip :: Plan -> Bool
roundTrip p=(parseJson (encodePlan p) >>= decodePlan)==Right p

-- These total fixture destructors fail loudly on an unexpected constructor.
top :: (AstBinder -> AstRhs -> AstBind) -> AstDoc -> AstDoc
top change doc=case astItems doc of
  [AstBindGroup rec [AstBind binder rhs]] -> doc {astItems=[AstBindGroup rec [change binder rhs]]}
  _ -> error "join fixture top shape changed"
closure :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
closure change=top (\binder -> \case
  rhs@AstClosure {} -> AstBind binder (change rhs)
  AstConRhs {} -> error "join fixture expected top closure")
setBody :: AstExpr -> AstDoc -> AstDoc
setBody expression=closure (\case
  r@AstClosure {} -> r {closureBody=expression}
  AstConRhs {} -> error "join fixture body expected closure")
mapJoin :: (AstBinder -> AstRhs -> AstBind) -> AstDoc -> AstDoc
mapJoin change=closure (\case
  r@AstClosure {closureBody=AstLetNoEscape rec [AstBind binder rhs] expression} ->
    r {closureBody=AstLetNoEscape rec [change binder rhs] expression}
  _ -> error "join fixture expected singleton LNE")
joinClosure :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
joinClosure change=mapJoin (\binder -> \case
  r@AstClosure {} -> AstBind binder (change r)
  AstConRhs {} -> error "join fixture expected local closure")
caseBody :: (AstExpr -> AstExpr) -> AstDoc -> AstDoc
caseBody change=closure (\case
  r@AstClosure {closureBody=AstLetNoEscape rec binds expression} ->
    r {closureBody=AstLetNoEscape rec binds (change expression)}
  _ -> error "join fixture expected body LNE")
withAlts :: [AstAlt] -> AstDoc
withAlts alternatives=caseBody (\case
  AstCase scrut binder ty _ -> AstCase scrut binder ty alternatives
  _ -> error "join fixture expected condition case") base
alts :: [AstAlt]
alts=case body names of
  AstLetNoEscape _ _ (AstCase _ _ _ alternatives) -> alternatives
  _ -> error "join fixture alternatives absent"
replaceAt :: Int -> a -> [a] -> [a]
replaceAt 0 value (_:rest)=value:rest
replaceAt n value (x:rest) | n>0=x:replaceAt (n-1) value rest
replaceAt _ _ _=error "join fixture replacement index absent"
changeArm :: Int -> (AstExpr -> AstExpr) -> AstDoc
changeArm index change=case drop index alts of
  AstAlt con binders expression:_ -> withAlts (replaceAt index (AstAlt con binders (change expression)) alts)
  _ -> error "join fixture arm index absent"
rename :: Int -> (AstIdent -> AstIdent) -> Names
rename role change=fromList [if n==role then change i else i | (n,i) <- zip [0..] (asList names)]

-- Deliberately change uses, not their original declarations. The unused
-- comparison binder has no use to mutate and is excluded from these controls.
refs :: (AstIdent -> AstIdent) -> AstExpr -> AstExpr
refs change=go
  where
    argument (AstVar i)=AstVar (change i)
    argument other=other
    go (AstApp i args)=AstApp (change i) (map argument args)
    go (AstOp name args reps tycon)=AstOp name (map argument args) reps tycon
    go (AstCase scrut binder ty alternatives)=AstCase (go scrut) binder ty
      [AstAlt con binders (go expression) | AstAlt con binders expression <- alternatives]
    go (AstLetNoEscape rec binds expression)=AstLetNoEscape rec
      [AstBind binder (rhs r) | AstBind binder r <- binds] (go expression)
    go other=other
    rhs r@AstClosure {}=r {closureFree=map change (closureFree r),closureBody=go (closureBody r)}
    rhs AstConRhs {}=error "join references expected closure"

-- Mutate declarations without repairing reps/exported metadata in uses.
localDeclarations :: (AstBinder -> AstBinder) -> AstDoc -> AstDoc
localDeclarations change=closure rhs
  where
    rhs r@AstClosure {}=r {closureArgs=map change (closureArgs r),closureBody=go (closureBody r)}
    rhs AstConRhs {}=error "join declarations expected closure"
    go (AstCase scrut binder ty alternatives)=AstCase (go scrut) (change binder) ty
      [AstAlt con (map change binders) (go e) | AstAlt con binders e <- alternatives]
    go (AstLetNoEscape rec binds e)=AstLetNoEscape rec
      [AstBind (change binder) (rhs r) | AstBind binder r <- binds] (go e)
    go other=other

-- Literal wire expectation is separate from the producer's private builder.
expectedCode :: [Op]
expectedCode=
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2
  ,OALoad 1,OGetField,OLdcInt 1,OLALoad,OLStore 4
  ,OLLoad 2,OLdcLong 0,OLCmp,OIfeq "zero"
  ,OLLoad 2,OLdcLong 1,OLAdd,OLStore 6,OGoto "join"
  ,OLabel "zero" [0,1,2,4],OLLoad 2,OLdcLong 1,OLSub,OLStore 6,OGoto "join"
  ,OLabel "join" [0,1,2,4,6],OLLoad 6,OLLoad 4,OLAdd,OLStore 8
  ,OALoad 1,OGetField,OLdcInt 0,OLLoad 8,OLAStore,OLdcInt 2,OIReturn]

positiveChecks :: [(String,Bool)]
positiveChecks=
  [("predicate int arithmetic word",accepted base (const (case body names of
      AstLetNoEscape _ [AstBind _ (AstClosure {closureTypeReps=Just [AstRep "word"]})]
        (AstCase (AstOp _ _ [AstRep "int"] _) b (PrimAlt (AstRep "int")) _) -> binderReps b==[AstRep "int"]
      _ -> False)))
  ,("exact38 wire and codec",accepted base (\p -> pCode p==expectedCode && roundTrip p))
  ,("bound method/hash/admission",accepted base (\p -> pWorker p==WorkerIdent "main" "Main" "rawJoinWord" "v"
      && pMethod p==MethodRef "hs/main/Main" "b7" && pDocHash p==docHash && pSrcHash p==sourceHash
      && pAdmission p==Admission (pWorker p) docHash sourceHash planGate))
  ,("fixed geometry",accepted base (\p -> pSlots p==[SlotDecl n 2 TyLong | n <- [2,4,6,8]]
      && pReserved p==exactReserved && length (pCode p)==38
      && [ids | OLabel _ ids <- pCode p]==[[0,1],[0,1,2,4],[0,1,2,4,6]]))
  ,("top current",accepted (closure (\case r@AstClosure {} -> r {closureCcs="current"}; _ -> error "top") base) roundTrip)
  ,("join current",accepted (joinClosure (\case r@AstClosure {} -> r {closureCcs="current"}; _ -> error "join") base) roundTrip)
  ,("top exported false is present",accepted (top (\b r -> AstBind (b {binderExported=Just False}) r) base) roundTrip)
  ,("top present ordinal zero",accepted (top (\b r -> AstBind (b {binderIdent=topID {identOrdinal=Just 0}}) r) base) roundTrip)
  ,("largest canonical method",case projectWordJoinPlan wanted (method {msName="b2147483647"}) docHash sourceHash base of Right p -> roundTrip p; Left _ -> False)
  ,("uppercase hashes",case projectWordJoinPlan wanted method (replicate 64 'A') (replicate 64 'B') base of Right p -> roundTrip p; Left _ -> False)
  ,("dotted module owner",let d=(top (\b r -> AstBind (b {binderIdent=topID {identModule=Just "Data.Join"}}) r) base) {astModule="Data.Join"}
      in case projectWordJoinPlan (wanted {wwModule="Data.Join"}) (method {msOwner="hs/main/Data/Join"}) docHash sourceHash d of Right p -> roundTrip p; Left _ -> False)]
  ++ [("consistent full-role rename "++show role,accepted (document (rename role (\i -> i {identName="renamed",identOrdinal=Just 2147483647}))) roundTrip) | role <- [0..6]]
  ++ [("same short name distinct full ID "++show role,accepted (document (rename role
      (\i -> i {identName=identName (roleID ((role+1) `mod` 7))}))) roundTrip) | role <- [0..6]]

badIdentities :: [(String,AstIdent -> AstIdent)]
badIdentities=
  [("entity",\i -> i {identEntity=TyconEntity}),("namespace",\i -> i {identNamespace="f"})
  ,("parent",\i -> i {identParent=Just ""}),("unit",\i -> i {identUnit=Just "main"})
  ,("module",\i -> i {identModule=Just "Main"}),("ordinal absent",\i -> i {identOrdinal=Nothing})
  ,("ordinal negative",\i -> i {identOrdinal=Just (-1)}),("ordinal overflow",\i -> i {identOrdinal=Just 2147483648})
  ,("name empty",\i -> i {identName=""})]
refusalChecks :: [(String,Bool)]
refusalChecks=
  [("invalid local "++show role++" "++name,isLeft (project (document (rename role change)))) | role <- [0..6],(name,change) <- badIdentities]
  ++ [("alias roles "++show (a,b),isLeft (project (document (rename a (const (roleID b)))))) | a <- [0..6],b <- [0..a-1]]
  ++ [("actual reference fullID "++show role,isLeft (project (setBody (refs (\i -> if i==roleID role then i {identOrdinal=Just 99} else i) (body names)) base))) | role <- [0,1,2,3,5,6]]
  ++ [("local declaration "++show role++" "++name,isLeft (project (localDeclarations
      (\b -> if binderIdent b==roleID role then change b else b) base)))
    | role <- [0..6],(name,change) <- [("wrong rep",\b -> b {binderReps=[AstRep (if role==4 then "word" else "int")]})
      ,("exported present",\b -> b {binderExported=Just False})]]
  ++ [("top identity "++name,isLeft (project (top (\b r -> AstBind (b {binderIdent=change topID}) r) base)))
    | (name,change) <- [("entity",\i -> i {identEntity=ConstructorEntity}),("ns",\i -> i {identNamespace="f"})
      ,("parent",\i -> i {identParent=Just ""}),("unit",\i -> i {identUnit=Nothing}),("module",\i -> i {identModule=Nothing})
      ,("ordinal",\i -> i {identOrdinal=Just (-1)}),("huge ordinal",\i -> i {identOrdinal=Just 2147483648})
      ,("name bound",\i -> i {identName=replicate 1048577 'x'})]]
  ++ [("envelope "++name,isLeft (project d)) | (name,d) <- envelopeMutants]
  ++ [("source shape "++name,isLeft (project d)) | (name,d) <- shapeMutants]
  ++ [("method "++name,isLeft (projectWordJoinPlan wanted m docHash sourceHash base))
    | (name,m) <- [("bankX",method {msBankX=1}),("bankY",method {msBankY=0}), ("owner",method {msOwner="Other"})
      ,("wrong unit",method {msOwner="hs/other/Main"}),("leading zero",method {msName="b00"})
      ,("overflow",method {msName="b2147483648"}),("Unicode",method {msName="b١"}),("empty",method {msName=""})]]
  ++ [("short doc hash",isLeft (projectWordJoinPlan wanted method "short" sourceHash base))
     ,("short source hash",isLeft (projectWordJoinPlan wanted method docHash "short" base))
     ,("wanted ns",isLeft (projectWordJoinPlan (wanted {wwNs="f"}) method docHash sourceHash base))
     ,("matching oversized top name",let huge=replicate 1048577 'x'
          in isLeft (projectWordJoinPlan (wanted {wwName=huge}) method docHash sourceHash
            (top (\b r -> AstBind (b {binderIdent=topID {identName=huge}}) r) base)))
     ,("matching oversized local name",isLeft (project (document (rename 0 (\i -> i {identName=replicate 1048577 'x'}))))) ]

envelopeMutants :: [(String,AstDoc)]
envelopeMutants=
  [("version",base {astVersion="future"}),("unit",base {astUnit="other"}),("module",base {astModule="Other"})
  ,("missing top",base {astItems=[]}),("duplicate top",base {astItems=astItems base++astItems base})
  ,("projection ordinal shadow",base {astItems=astItems base++astItems (top (\b r -> AstBind (b {binderIdent=topID {identOrdinal=Just 0}}) r) base)})
  ,("string projection shadow",base {astItems=astItems base++[AstString (AstBinder topID [AstRep "addr"] (Just False)) "00"]})
  ,("nonrecursive group multiple",base {astItems=[AstBindGroup False (concat [bs | AstBindGroup _ bs <- astItems base++astItems base])]})
  ,("empty group after match",base {astItems=astItems base++[AstBindGroup False []]})
  ,("top scan bound after match",base {astItems=astItems base++replicate 65537 (AstString (AstBinder (topID {identName="other"}) [AstRep "addr"] (Just False)) "00")})
  ,("top rep",top (\b r -> AstBind (b {binderReps=[AstRep "int"]}) r) base)
  ,("top exported absent",top (\b r -> AstBind (b {binderExported=Nothing}) r) base)]
  ++ [("top update "++update,closure (\case r@AstClosure {} -> r {closureUpdate=update}; _ -> error "top update") base) | update <- ["jumped-to","updatable","single-entry"]]
  ++ [("top ccs "++ccs,closure (\case r@AstClosure {} -> r {closureCcs=ccs}; _ -> error "top ccs") base) | ccs <- ["caf","singleton","stack"]]
  ++ [("top free",closure (\case r@AstClosure {} -> r {closureFree=[ident "y" 1]}; _ -> error "top free") base)
     ,("top result",closure (\case r@AstClosure {} -> r {closureTypeReps=Just [AstRep "int"]}; _ -> error "top result") base)
     ,("top dead end",closure (\case r@AstClosure {} -> r {closureDeadEnd=Just False}; _ -> error "top dead end") base)
     ,("top missing formal",closure (\case r@AstClosure {} -> r {closureArgs=take 1 (closureArgs r)}; _ -> error "top arity") base)
     ,("top extra formal",closure (\case r@AstClosure {} -> r {closureArgs=closureArgs r++[local "word" (ident "extra" 7)]}; _ -> error "top arity") base)
     ,("top formal order",closure (\case r@AstClosure {} -> r {closureArgs=reverse (closureArgs r)}; _ -> error "top order") base)]

shapeMutants :: [(String,AstDoc)]
shapeMutants=
  [("ordinary let",setBody (AstLet False joins expression) base),("recursive join",setBody (AstLetNoEscape True joins expression) base)
  ,("no join",setBody (AstLetNoEscape False [] expression) base),("two joins",setBody (AstLetNoEscape False (joins++joins) expression) base)
  ,("tick",setBody (AstTick "source" (body names)) base)
  ,("join rep",mapJoin (\b r -> AstBind (b {binderReps=[AstRep "int"]}) r) base)
  ,("join exported",mapJoin (\b r -> AstBind (b {binderExported=Just False}) r) base)
  ,("join escapes",caseBody (const (AstApp join [])) base)
  ,("DEFAULT last",withAlts (reverse alts)),("missing branch",withAlts (take 1 alts))
  ,("extra branch",withAlts (alts++take 1 alts))
  ,("zero literal noncanonical",withAlts [AstAlt con bs e | (n,AstAlt original bs e) <- zip [0 :: Int ..] alts
      ,let con=if n==1 then LitAlt (NumberLiteral "int" "01") else original])
  ,("zero literal word",withAlts [AstAlt con bs e | (n,AstAlt original bs e) <- zip [0 :: Int ..] alts
      ,let con=if n==1 then LitAlt (NumberLiteral "word" "1") else original])]
  ++ [("join update "++update,joinClosure (\case r@AstClosure {} -> r {closureUpdate=update}; _ -> error "join update") base) | update <- ["reentrant","updatable","single-entry"]]
  ++ [("join ccs "++ccs,joinClosure (\case r@AstClosure {} -> r {closureCcs=ccs}; _ -> error "join ccs") base) | ccs <- ["caf","singleton","stack"]]
  ++ [("join free "++show free,joinClosure (\case r@AstClosure {} -> r {closureFree=free}; _ -> error "join free") base) | free <- [[],[x],[y,y],[y,x]]]
  ++ [("join result",joinClosure (\case r@AstClosure {} -> r {closureTypeReps=Nothing}; _ -> error "join result") base)
     ,("join dead end",joinClosure (\case r@AstClosure {} -> r {closureDeadEnd=Just True}; _ -> error "join dead end") base)
     ,("join missing arg",joinClosure (\case r@AstClosure {} -> r {closureArgs=[]}; _ -> error "join arity") base)
     ,("join extra arg",joinClosure (\case r@AstClosure {} -> r {closureArgs=closureArgs r++[local "word" (ident "extra" 7)]}; _ -> error "join arity") base)
     ,("join reversed operands",joinClosure (\case r@AstClosure {} -> r {closureBody=op "plusWord#" [AstVar y,AstVar z]}; _ -> error "join order") base)
     ,("join wrong op",joinClosure (\case r@AstClosure {} -> r {closureBody=op "minusWord#" [AstVar z,AstVar y]}; _ -> error "join op") base)]
  ++ [("condition "++name,caseBody (\case AstCase _ b ty as -> AstCase scrut b ty as; _ -> error "condition") base)
    | (name,scrut) <- [("wrong op",op "ltWord#" [AstVar x,num "0"]),("swapped",op "eqWord#" [num "0",AstVar x])
      ,("wrong formal",op "eqWord#" [AstVar y,num "0"]),("noncanonical zero",op "eqWord#" [AstVar x,num "00"])
      ,("wrong reps",AstOp (PrimOp "eqWord#") [AstVar x,num "0"] [AstRep "word"] Nothing)]]
  ++ [("top Word64 result",closure (\case r@AstClosure {} -> r {closureTypeReps=Just [AstRep "word64"]}; _ -> error "top Word64") base)
     ,("join Word64 result",joinClosure (\case r@AstClosure {} -> r {closureTypeReps=Just [AstRep "word64"]}; _ -> error "join Word64") base)
     ,("condition word binder",caseBody (\case AstCase scrut b ty as -> AstCase scrut (b {binderReps=[AstRep "word"]}) ty as; _ -> error "condition binder") base)
     ,("condition word alt type",caseBody (\case AstCase scrut b _ as -> AstCase scrut b (PrimAlt (AstRep "word")) as; _ -> error "condition type") base)]
  ++ [("arm "++show index++" "++name,changeArm index change) | index <- [0,1],(name,change) <- armMutations]
  where
    (x,y,join,z,_,_,_)=names
    (joins,expression)=case body names of AstLetNoEscape _ bs e -> (bs,e); _ -> error "source LNE"

armMutations :: [(String,AstExpr -> AstExpr)]
armMutations=
  [("not strict",\_ -> AstLit (NumberLiteral "int" "0"))
  ,("wrong op",\case AstCase _ b ty as -> AstCase (op "timesWord#" [AstVar x,num "1"]) b ty as; _ -> error "arm")
  ,("wrong literal type",\case AstCase (AstOp name _ reps tc) b ty as -> AstCase (AstOp name [AstVar x,AstLitArg (NumberLiteral "int" "1")] reps tc) b ty as; _ -> error "arm literal type")
  ,("wrong literal",\case AstCase (AstOp name _ reps tc) b ty as -> AstCase (AstOp name [AstVar x,num "01"] reps tc) b ty as; _ -> error "arm literal")
  ,("swapped operands",\case AstCase (AstOp name _ reps tc) b ty as -> AstCase (AstOp name [num "1",AstVar x] reps tc) b ty as; _ -> error "arm order")
  ,("wrong alt type",\case AstCase s b _ as -> AstCase s b (PrimAlt (AstRep "int")) as; _ -> error "arm type")
  ,("wrong binder rep",\case AstCase s b ty as -> AstCase s (b {binderReps=[AstRep "int"]}) ty as; _ -> error "arm binder")
  ,("wrong result tycon",\case AstCase (AstOp name args reps _) b ty as -> AstCase (AstOp name args reps (Just x)) b ty as; _ -> error "arm tycon")
  ,("foreign operation",\case AstCase (AstOp _ args reps tc) b ty as -> AstCase (AstOp (ForeignDynamic "ccall" "unsafe") args reps tc) b ty as; _ -> error "arm foreign")
  ,("missing App arg",\case AstCase s b ty _ -> AstCase s b ty [AstAlt DefaultAlt [] (AstApp join [])]; _ -> error "App arity")
  ,("extra App arg",\case AstCase s b ty _ -> AstCase s b ty [AstAlt DefaultAlt [] (AstApp join [AstVar (binderIdent b),AstVar x])]; _ -> error "App arity")
  ,("wrong actual",\case AstCase s b ty _ -> AstCase s b ty [AstAlt DefaultAlt [] (AstApp join [AstVar x])]; _ -> error "App actual")
  ,("wrong callee",\case AstCase s b ty _ -> AstCase s b ty [AstAlt DefaultAlt [] (AstApp x [AstVar (binderIdent b)])]; _ -> error "App callee")
  ,("alternative binder",\case AstCase s b ty as -> AstCase s b ty [AstAlt DefaultAlt [local "word" x] e | AstAlt _ _ e <- as]; _ -> error "arm alt")]
  where (x,_,join,_,_,_,_)=names

wrap :: Integer -> Integer
wrap n=n `mod` 18446744073709551616
reference :: Integer -> Integer -> Integer
reference x y=wrap ((if x==0 then x-1 else x+1)+y)
values :: [Word64]
values=[0,1,2,7,42,2147483647,2147483648,4294967295,4294967296
  ,9223372036854775807,9223372036854775808,9223372036854775809
  ,18446744069414584320,maxBound-42,maxBound-7,maxBound-1,maxBound]
pairs :: [(Word64,Word64)]
pairs=[(x,y) | x <- values,y <- values]++[(x,y) | x <- [0..16],y <- [0..16]]++originalPairs
originalPairs :: [(Word64,Word64)]
originalPairs=
  [(0,0),(0,1),(0,maxBound),(1,7),(7,1),(maxBound,7),(7,maxBound)
  ,(18446744073709551609,1),(1,18446744073709551609)
  ,(18446744073709551609,maxBound),(maxBound,18446744073709551609)
  ,(42,17),(18446744073709551574,17),(17,18446744073709551574)
  ,(9223372036854775807,0),(9223372036854775808,0)
  ,(9223372036854775807,1),(9223372036854775808,maxBound)
  ,(9223372036854775807,9223372036854775807),(9223372036854775808,9223372036854775808)
  ,(9223372036854775808,9223372036854775807),(9223372036854775807,9223372036854775808)
  ,(maxBound,1),(maxBound,maxBound)]

data Value=Fiber | Bank | Small Integer | Wide Word64 deriving (Eq,Show)
physical :: Plan -> Word64 -> Word64 -> Maybe (Word64,Int)
physical plan input captured=go 80 0 [] [] input 0
  where
    code=pCode plan
    at pc=case drop pc code of value:_ -> Just value; [] -> Nothing
    jump pc label=do
      target <- findIndex (\case OLabel name _ -> name==label; _ -> False) code
      if target>pc then Just target else Nothing
    wordsUsed=sum . map (\case Wide _ -> 2; _ -> 1)
    go :: Int -> Int -> [Value] -> [(Int,Word64)] -> Word64 -> Int -> Maybe (Word64,Int)
    go fuel pc stack locals result peak
      | fuel<=0=Nothing
      | otherwise=do
          instruction <- at pc
          let next s ls r=go (fuel-1) (pc+1) s ls r (max peak (wordsUsed s))
          case (instruction,stack) of
            (OLabel _ _,_) -> next stack locals result
            (OALoad 1,_) -> next (Fiber:stack) locals result
            (OGetField,Fiber:rest) -> next (Bank:rest) locals result
            (OLdcInt n,_) -> next (Small n:stack) locals result
            (OLALoad,Small 0:Bank:rest) -> next (Wide result:rest) locals result
            (OLALoad,Small 1:Bank:rest) -> next (Wide captured:rest) locals result
            (OLdcLong n,_) -> next (Wide (fromInteger n):stack) locals result
            (OLStore slot,Wide n:rest) -> next rest ((slot,n):filter ((/=slot).fst) locals) result
            (OLLoad slot,_) -> do n <- lookup slot locals; next (Wide n:stack) locals result
            (OLAdd,Wide right:Wide left:rest) -> next (Wide (left+right):rest) locals result
            (OLSub,Wide right:Wide left:rest) -> next (Wide (left-right):rest) locals result
            (OLCmp,Wide right:Wide left:rest) -> next (Small (if (fromIntegral left :: Int64)<fromIntegral right then -1 else if left==right then 0 else 1):rest) locals result
            (OIflt label,Small n:rest) -> if n<0 then do target <- jump pc label; go (fuel-1) target rest locals result peak else next rest locals result
            (OIfeq label,Small n:rest) -> if n==0 then do target <- jump pc label; go (fuel-1) target rest locals result peak else next rest locals result
            (OGoto label,_) -> do target <- jump pc label; go (fuel-1) target stack locals result peak
            (OLAStore,Wide n:Small 0:Bank:rest) -> next rest locals n
            (OIReturn,[Small 2]) -> Just (result,peak)
            _ -> Nothing

modelChecks :: [(String,Bool)]
modelChecks=[("physical/Integer "++show (x,y),accepted base (\p -> physical p x y==Just (fromInteger (reference (toInteger x) (toInteger y)),4))) | (x,y) <- pairs]

edit :: Int -> Op -> Plan -> Plan
edit index instruction p=p {pCode=replaceAt index instruction (pCode p)}
mutationChecks :: [(String,Bool)]
mutationChecks=case project base of
  Left _ -> [("base admission required",False)]
  Right p ->
    [("refuse physical "++name,isLeft (validatePlan changed)) | (name,changed) <-
      [("reserved",p {pReserved=[]}),("overlap",p {pSlots=[SlotDecl 2 2 TyLong,SlotDecl 3 2 TyLong]})
      ,("slot cap",p {pSlots=pSlots p++[SlotDecl 16 2 TyLong]})
      ,("op cap",p {pCode=pCode p++replicate 65 (OLdcLong 0)})
      ,("label cap",p {pCode=[OLabel ("extra"++show n) [0,1] | n <- [0..16 :: Int]]++pCode p})
      ,("zero init",edit 20 (OLabel "zero" [0,1,2,4,6]) p)
      ,("join uninitialized result",edit 26 (OLabel "join" [0,1,2,4,6,8]) p)
      ,("join loses argument",edit 26 (OLabel "join" [0,1,2,4]) p)
      ,("wrong positive store",edit 18 (OLStore 4) p),("wrong zero store",edit 24 (OLStore 4) p)
      ,("wrong result store",edit 30 (OLStore 6) p),("wrong LONG lane",edit 27 (OALoad 6) p)
      ,("underflow",edit 11 OLCmp p),("backedge",edit 25 (OGoto "entry") p)
      ,("missing label",edit 19 (OGoto "absent") p),("early join",edit 14 (OIflt "join") p)
      ,("wrong RETURN",edit 36 (OLdcInt 0) p)]]
    ++ [("physical slot16 positive",validatePlan (p {pSlots=pSlots p++[SlotDecl 14 2 TyLong]})==Right ())
       ,("physical label16 positive",validatePlan (p {pCode=take 1 (pCode p)++[OLabel ("extra"++show n) [0,1] | n <- [1..13 :: Int]]++drop 1 (pCode p)})==Right ())
       ,("physical op64 positive",validatePlan (p {pSlots=pSlots p++[SlotDecl 10 2 TyLong],pCode=take 27 (pCode p)++concat (replicate 13 [OLdcLong 0,OLStore 10])++drop 27 (pCode p)})==Right ())]
    ++ [("semantic "++name,validatePlan changed==Right () && any (\(x,y) -> physical changed x y/=Just (fromInteger (reference (toInteger x) (toInteger y)),4)) pairs)
      | (name,changed) <- [("condition signed less",edit 14 (OIflt "zero") p)
        ,("condition boundary",edit 12 (OLdcLong 1) p),("condition reads capture",edit 11 (OLLoad 4) p)
        ,("wrong capture bank",edit 8 (OLdcInt 0) p),("join reads x instead of y",edit 28 (OLLoad 2) p)
        ,("positive subtracts",edit 17 OLSub p),("zero adds",edit 23 OLAdd p)
        ,("positive increment",edit 16 (OLdcLong 2) p),("zero decrement",edit 22 (OLdcLong 2) p)
        ,("positive falls into zero",p {pCode=take 19 (pCode p)++drop 20 (pCode p)})]]
    ++ [("wire-only equality operand swap",let q=edit 12 (OLLoad 2) (edit 11 (OLdcLong 0) p)
          in validatePlan q==Right () && pCode q/=expectedCode && all (\(x,y) -> physical q x y==physical p x y) pairs)
       ,("wire-only commutative join operand swap",let q=edit 28 (OLLoad 6) (edit 27 (OLLoad 4) p)
          in validatePlan q==Right () && pCode q/=expectedCode && all (\(x,y) -> physical q x y==physical p x y) pairs)
       ,("wire-only final forward goto",let q=p {pCode=take 25 (pCode p)++drop 26 (pCode p)}
          in validatePlan q==Right () && pCode q/=expectedCode && all (\(x,y) -> physical q x y==physical p x y) pairs)
       ,("unknown gate decoded then refused",let q=p {pAdmission=(pAdmission p) {aGate="future"}}
          in case parseJson (encodePlan q) >>= decodePlan of
            Right decoded -> decoded==q && validatePlan decoded==Left
              "admission.gate is not native-plan-v1, native-plan-v1.1, native-plan-v1.2, native-plan-v1.3, native-plan-v1.4, native-plan-v1.5, or native-plan-v1.6"
            Left _ -> False)]

main :: IO ()
main=do
  hSetBuffering stdout LineBuffering
  let checks=positiveChecks++refusalChecks++modelChecks++mutationChecks
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ")++name)) checks
  if and (map snd checks)
    then putStrLn ("Word join: "++show (length checks)++" controls passed")
    else exitFailure
