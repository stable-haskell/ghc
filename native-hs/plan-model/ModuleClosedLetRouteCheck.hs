-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where
import Control.Monad (unless)
import Jstg.Ast
import Jstg.Json
import ModuleProduce
import ModuleRequest
import ModulePrivateInfo

main :: IO ()
main=do
 raw<-readFile "tests/e2e/fixtures/upstream-cgrun005/Main.jstg.json"
 doc<-either fail pure (parseJson raw >>= readAstDoc)
 produced<-either fail pure (produceModule doc "01dc31e549c4740fd4206167ad89f9e165ea6e0feba4cdc19652180337d7145e" "19c9379d2a97451a1d04023a41365341444bfb9f362ab2361bdd310be271d401" [])
 let req=pmRequest produced
 decoded<-either fail pure (parseModuleRequest (encodeModuleRequest req))
 unless (decoded==req) (fail "private Info request wire roundtrip")
 either fail pure (validateSourceModuleRequest doc req)
 alt<-case [a | a@RefLetBodyAlt{}<-mrBodyAlts req] of [a]->pure a; _->fail "one closed let source alternative"
 unless (map piLabel (bodyAltPrivateInfos alt)==[1,2,3]) (fail "source private placement")
 writeFile "/private/tmp/sol-cgrun005-request.json" (encodeModuleRequest req)
 putStrLn "ModuleClosedLetRouteCheck: actual producer/request/source replay passed; native envelope pending emitter"
