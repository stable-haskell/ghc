-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound lowering for closed Double# FMA caller CAFs.
module ModuleDoubleFmaCallLower
  ( doubleFmaCallShape
  , doubleFmaCallCallee
  , doubleFmaCallRefs
  , lowerDoubleFmaCallMethods
  ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleRequest
import ModuleFpFmaLower (fpFmaShape)
import ModuleApplyTailLower (staticWordLiteral)
import StaticFpPayload (staticFpPayloadFor)

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. 'AstIdent' carries no 'Ord' instance, so the four-binder
-- uniqueness probe rides a keyed 'Set.size' check (@O(N log N)@,
-- same verdict as the old @length (nub ..)@ scan).

-- | 'AstIdent' carries no 'Ord' instance; probe on its exact identity
-- key (See Note [B3 Plan Fp Mod Perf]).
astIdentKey :: AstIdent -> (Int, Maybe String, Maybe String, String, String, Maybe String, Maybe Integer)
astIdentKey i =
  ( entityCode (identEntity i), identUnit i, identModule i
  , identNamespace i, identName i, identParent i, identOrdinal i
  )
  where
    entityCode BindingEntity = 0
    entityCode ConstructorEntity = 1
    entityCode TyconEntity = 2

data Call = Call LM.Identity [Integer] LM.Identity LM.Identity

doubleFmaCallShape :: AstDoc -> LM.Identity -> Bool
doubleFmaCallShape doc ident = either (const False) (const True) (sourceCall doc ident)

doubleFmaCallCallee :: AstDoc -> LM.Identity -> Either String LM.Identity
doubleFmaCallCallee doc ident = do
  Call worker _ _ _ <- sourceCall doc ident
  pure worker

doubleFmaCallRefs :: AstDoc -> LM.Identity -> Either String [LM.Identity]
doubleFmaCallRefs doc ident = do
  Call worker _ itos nil <- sourceCall doc ident
  pure [worker, itos, nil]

sourceCall :: AstDoc -> LM.Identity -> Either String Call
sourceCall doc ident = do
  unless (LM.identUnit ident == astUnit doc && LM.identModule ident == astModule doc
      && LM.identEntity ident == "binding" && LM.identNs ident == "v")
    (Left "Double FMA caller is not an owned source binding")
  (binder, rhs) <- uniqueSource doc ident
  unless (binderReps binder == [rep "lifted"])
    (Left "Double FMA caller binder is not lifted")
  body <- case rhs of
    AstClosure "updatable" "caf" [] [] b (Just [AstRep "lifted"]) dead | dead /= Just True -> Right b
    _ -> Left "Double FMA caller is not a closed lifted CAF"
  (fun, args, itos, nil) <- case body of
    AstCase (AstApp fun args) result (PrimAlt (AstRep "double"))
      [AstAlt DefaultAlt []
        (AstCase (AstOp (PrimOp "castDoubleToWord64#") [AstVar r] [AstRep "word64"] Nothing) b64 (PrimAlt (AstRep "word64"))
          [AstAlt DefaultAlt []
            (AstCase (AstOp (PrimOp "word64ToWord#") [AstVar w64] [AstRep "word"] Nothing) bw (PrimAlt (AstRep "word"))
              [AstAlt DefaultAlt []
                (AstCase (AstOp (PrimOp "word2Int#") [AstVar w] [AstRep "int"] Nothing) bi (PrimAlt (AstRep "int"))
                  [AstAlt DefaultAlt [] (AstApp itos [AstVar i, AstVar nil])])])])]
      | r == binderIdent result, w64 == binderIdent b64, w == binderIdent bw, i == binderIdent bi
      , map binderReps [result, b64, bw, bi] == map (\s -> [rep s]) ["double", "word64", "word", "int"]
      , all (validLocal . binderIdent) [result, b64, bw, bi]
      , Set.size (Set.fromList (map (astIdentKey . binderIdent) [result, b64, bw, bi])) == 4 -> Right (fun, args, itos, nil)
    _ -> Left "Double FMA caller is outside the direct Double-call/raw-bit observer shape"
  worker <- maybe (Left "Double FMA caller callee lacks full source identity") Right (key fun)
  unless (fpFmaShape doc worker && LM.identUnit worker == astUnit doc && LM.identModule worker == astModule doc)
    (Left "Double FMA caller target is not a proven owned direct worker")
  (_, workerRhs) <- uniqueSource doc worker
  unless (case workerRhs of
    AstClosure "reentrant" _ [] formals (AstOp (PrimOp op) _ _ Nothing) (Just [AstRep "double"]) Nothing
      | op `elem` doubleFmaOps ->
      length formals == 3 && all ((== [rep "double"]) . binderReps) formals
    _ -> False) (Left "Double FMA caller target does not have the source W3 Double contract")
  unless (length args == 3) (Left "Double FMA caller needs exactly three typed Double literals")
  values <- mapM literal args
  itosId <- external doc itos "GHC.Internal.Show" "itos" 2 "function"
  nilId <- external doc nil "GHC.Internal.Types" "[]" 0 "constructor"
  pure (Call worker values itosId nilId)
 where
  literal (AstLitArg l@DoubleBits{}) = do
    payload <- staticFpPayloadFor "double" l
    case payload of
      LM.ArgWord n -> staticWordLiteral (NumberLiteral "int64" n)
      _ -> Left "Double FMA literal has no word payload"
  literal _ = Left "Double FMA caller actual is not a source DoubleBits literal"

doubleFmaOps :: [String]
doubleFmaOps = ["fmaddDouble#", "fmsubDouble#", "fnmaddDouble#", "fnmsubDouble#"]

lowerDoubleFmaCallMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerDoubleFmaCallMethods doc req alt = do
  Call worker args itos nil <- sourceCall doc (rbaIdent alt)
  let ident = rbaIdent alt
      entry = rbaLabel alt
      resume = entry + 1
      owner = "hs/" ++ astUnit doc ++ "/" ++ map (\c -> if c == '.' then '/' else c) (astModule doc)
      refs = [worker, itos, nil]
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc && entry >= 0 && resume <= 2147483647
      && rbaInfoIndex alt == fromInteger entry && rbaKind alt == Thunk && rbaArity alt == 0
      && null (rbaArgSpells alt) && rbaResultReps alt == ["lifted"] && null (rbaCaptures alt)
      && rbaRefs alt == refs && bodyAltResumes alt == [CaseWordResultResume resume 0 0 1])
    (Left "Double FMA caller alternative disagrees with source/result placement")
  row <- binding req ident
  unless (mbKind row == LM.KindCaf && mbLabel row == Just entry && mbArity row == Nothing && mbArgReps row == Nothing
      && mbResultReps row == Nothing && mbBody row == Nothing && mbRefs row == refs
      && mbInfo row == Just (BodyInfo (name entry ++ ".info") [] [] (Just ident)))
    (Left "Double FMA caller CAF binding metadata disagrees with source")
  callee <- binding req worker
  workerLabel <- maybe (Left "Double FMA worker has no placed entry") Right (mbLabel callee)
  unless (mbKind callee == LM.KindFunction && mbArity callee == Just 3
      && mbArgReps callee == Just ["double", "double", "double"] && mbResultReps callee == Just ["double"]
      && mbBody callee == Nothing && mbInfo callee == Just (BodyInfo (name workerLabel ++ ".info") ["double", "double", "double"] [] Nothing))
    (Left "Double FMA worker placement disagrees with its source function contract")
  itosCode <- staticValue req owner itos "closure"
  nilCode <- staticValue req owner nil "static"
  let entryInfo = MethodInfo (fromInteger entry) Thunk (name entry) 0 0 0 0 0 False
      resumeInfo = MethodInfo (fromInteger resume) ReturnPoint (name resume) 1 1 0 0 0 False
      bank n bits = [FLoadRef 1, FGetField fiber "w" "[J", FLdcInt n, FLdcLong bits, FArrayStoreLong]
      entryCode = FLabel (name entry) : reserve "reserve" 0 1 "double_fma_call_reserved"
        ++ [FLoadRef 1] ++ info owner resume ++ [FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"]
        ++ concat [bank n bits | (n, bits) <- zip [0..] args]
        ++ [FLoadRef 1] ++ info owner workerLabel ++ [FPutField fiber "next" "Lghcjvm/rts/Info;", FLdcInt 0, FIReturn]
      resumeCode = FLabel (name resume) : reserve "reserveCurrentSegment" 0 2 "double_fma_observer_reserved"
        ++ [FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop
          , FLoadRef 1, FGetField fiber "w" "[J", FLdcInt 0, FArrayLoadLong, FStoreWord 2
          , FLoadWord 2, FLdcLong (-1), FLAnd, FStoreWord 2
          , FLoadRef 1]
        ++ nilCode ++ [FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"
          , FLoadRef 1, FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
          , FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V", FLoadRef 1]
        ++ itosCode ++ [FLoadWord 2, FInvokeStatic "ghcjvm.rts.Apply" "applyWord" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I", FIReturn]
      method label maxLocals metadata code = FinishedMethod ident owner (name label) "(Lghcjvm/rts/Fiber;)I"
        (mrDocHash req) (mrSrcHash req) maxLocals [metadata] code
  pure [method entry 2 entryInfo entryCode, method resume 4 resumeInfo resumeCode]

uniqueSource :: AstDoc -> LM.Identity -> Either String (AstBinder, AstRhs)
uniqueSource doc ident = case
  [(b, r) | AstBindGroup _ bs <- astItems doc, AstBind b r <- bs, key (binderIdent b) == Just ident] of
    [one] -> Right one
    _ -> Left "Double FMA caller/source worker identity is missing or ambiguous"

external :: AstDoc -> AstIdent -> String -> String -> Integer -> String -> Either String LM.Identity
external doc ident modul local arity lifecycle = do
  let wanted = LM.Identity "binding" "ghc-internal" modul local "v" Nothing Nothing
  unless (key ident == Just wanted && case
    [(a, lf, rs, dead) | AstExternal i a lf _ rs dead <- astExternals doc, i == ident] of
      [(a, lf, Just [AstRep "lifted"], dead)] -> a == arity && lf == lifecycle && dead /= Just True
      _ -> False) (Left "Double FMA observer lacks its unique typed external source value")
  pure wanted

binding :: ModuleRequest -> LM.Identity -> Either String ModuleBinding
binding req ident = case [b | b <- mrBindings req, mbId b == ident] of
  [b] -> Right b
  _ -> Left "Double FMA caller binding placement missing or ambiguous"

staticValue :: ModuleRequest -> String -> LM.Identity -> String -> Either String [FinishedOp]
staticValue req owner ident kind = case
  [(n, LM.staticEntryKind r) | (n, r) <- zip [0..] (mrStatics req), LM.staticEntryId r == ident] of
    [(n, k)] | k == kind -> Right [FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt n, FArrayLoad]
    _ -> Left "Double FMA observer source value has no unique matching static lifecycle"

key :: AstIdent -> Maybe LM.Identity
key (AstIdent BindingEntity (Just u) (Just m) "v" n p o)
  | not (null u), not (null m), not (null n), maybe True (\v -> v >= 0 && v <= 2147483647) o =
      Just (LM.Identity "binding" u m n "v" (fmap fromInteger o) p)
key _ = Nothing

validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)) = not (null n) && o >= 0 && o <= 2147483647
validLocal _ = False

rep :: String -> AstRep
rep = AstRep

fiber :: String
fiber = "ghcjvm.rts.Fiber"

name :: Integer -> String
name n = "b" ++ show n

info :: String -> Integer -> [FinishedOp]
info owner label = [FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt (fromInteger label), FArrayLoad]

reserve :: String -> Int -> Int -> String -> [FinishedOp]
reserve helper w r label = [FLoadRef 1, FLdcInt w, FLdcInt r, FInvokeVirtual fiber helper "(II)Z", FIfNe label
  , FLoadRef 1, FInvokeVirtual fiber "reserveFailed" "()I", FIReturn, FLabel label]
