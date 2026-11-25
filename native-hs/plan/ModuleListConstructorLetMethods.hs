-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Complete source-bound methods for bounded constructor-only list lets.
-- The allocation fragment is a straight-line non-semantic-safepoint region
-- under the current Dispatcher ABI. Scratch reference banks are cleared only
-- after the resulting list has been published on an explicit Apply frame.
module ModuleListConstructorLetMethods (lowerListConstructorLetMethods) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleBody (BodyRole (EntryBlock))
import ModuleListConstructorLetLower
import ModuleProduce (bindingPlacement)
import ModuleRequest

lowerListConstructorLetMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerListConstructorLetMethods doc req alt@RefBodyAlt{}=do
 let ident=rbaIdent alt
 plan<-lowerListConstructorLet doc (mrConstructors req) ident
 refs<-listConstructorLetRefs doc ident
 (label,labels,roles)<-bindingPlacement doc ident
 unless (mrUnit req==astUnit doc && mrModule req==astModule doc && ident `elem` mrInventory req
   && alt `elem` mrBodyAlts req && rbaLabel alt==label && rbaInfoIndex alt==fromInteger label
   && labels==[label] && roles==[EntryBlock] && label>=0 && label<=2147483647
   && rbaKind alt==Thunk && rbaArity alt==0 && rbaRefs alt==refs
   && null (rbaCaptures alt) && null (rbaArgSpells alt) && rbaResultReps alt==["lifted"])
   (Left "list-let alternative/source placement disagrees")
 row<-case [b | b<-mrBindings req,mbId b==ident] of
   [b]->Right b
   _->Left "list-let source owner lacks exactly one request binding"
 unless (mbKind row==LM.KindCaf && mbLabel row==Just label && mbArity row==Nothing
   && mbArgReps row==Nothing && mbResultReps row==Nothing && mbBytes row==Nothing
   && mbRefusal row==Nothing && mbBody row==Nothing && mbRefs row==refs
   && mbInfo row==Just (BodyInfo (name label++".info") [] [] Nothing)
   && [LM.staticEntryKind r | r<-mrStatics req,LM.staticEntryId r==ident]==["caf"])
   (Left "list-let request CAF/Info/static metadata disagrees with source")
 code<-emitListConstructorLet plan (mrStatics req)
 let info=MethodInfo (fromInteger label) Thunk (name label) 0 0 0 0 0 False
 pure [FinishedMethod ident (listLetOwner plan) (name label) "(Lghcjvm/rts/Fiber;)I"
   (mrDocHash req) (mrSrcHash req) 3 [info] (FLabel (name label):code)]
lowerListConstructorLetMethods _ _ _=Left "list-let method needs the ordinary zero-resume body alternative"

name :: Integer -> String
name label="b"++show label
