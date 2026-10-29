-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (parseJson)
import ModulePrivateInfo

main :: IO ()
main=do
 raw<-readFile "tests/e2e/fixtures/upstream-cgrun005/Main.jstg.json"
 doc<-either fail pure (parseJson raw >>= readAstDoc)
 let owner=LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing
 plan<-either fail pure (closedLetSource doc owner)
 rows<-either fail pure (closedLetPrivateInfos doc owner 0)
 check "actual method count" (length (closedLetMethods plan)==4)
 check "actual local lexical keys" (map (identOrdinal.piLocal) rows==map Just [1,3,5])
 check "actual source paths" (map piPath rows==[[1],[1,0,1],[1,0,1,0,1]])
 check "private placements" (map piLabel rows==[1,2,3] && map piInfoIndex rows==[1,2,3])
 let sourceOwners=[item | item@(AstBindGroup _ binds)<-astItems doc,any (\(AstBind b _)->identName (binderIdent b)=="main_sat" && identOrdinal (binderIdent b)==Just 0) binds]
 check "duplicate owner refuses" (refuses (closedLetSource (doc{astItems=astItems doc++sourceOwners}) owner))
 let recursive=[AstBindGroup True binds | AstBindGroup _ binds<-sourceOwners]
 check "incompatible duplicate owner refuses" (refuses (closedLetSource (doc{astItems=astItems doc++recursive}) owner))
 check "wrong owner refuses" (refuses (closedLetSource doc owner{LM.identOrd=Just 1}))
 check "placement overflow refuses" (refuses (closedLetPrivateInfos doc owner 2147483646))
 putStrLn "ModulePrivateInfoCheck: 8 actual-source checks passed"
 where
 check label ok=unless ok (fail label)
 refuses (Left _)=True
 refuses _=False
