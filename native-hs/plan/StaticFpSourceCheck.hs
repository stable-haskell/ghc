-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Synthetic source-constructor variations in the normalized AST contract,
-- based on the existing captured document header. These are NOT frontend
-- captures or typechecked Haskell programs. Real Float/Double source inputs
-- live in fixtures/static-{float,double}/Main.hs; capture/JVM runs are UNRUN.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import ModuleEnvelope (Envelope (..), produceEnvelopeNative)
import ModuleProduce
import ModuleRequest
import StaticFpPayload (staticFpPayloadFor)

main :: IO ()
main = do
  raw <- readFile "tests/e2e/fixtures-finished-method/cgrun003-normal-O0.jstg.json"
  rawDoc <- either fail pure (parseJson raw)
  base <- either fail pure (readAstDoc rawDoc)
  let single = document base ["float"] [FloatBits "3fc00000"]
      double = document base ["double"] [DoubleBits "3ff8000000000000"]
      mixed = document base ["float","double","int"]
        [FloatBits "3fc00000",DoubleBits "3ff8000000000000",NumberLiteral "int" "42"]
  checkPayload "finite float source carrier" single [LM.ArgWord "1069547520"]
  checkPayload "finite double source carrier" double [LM.ArgWord "4609434218613702656"]
  unless (isLeft (produce mixed)) (fail "new FP lane must decline mixed FP/integer layout")
  checkPayload "all-FP mixed widths retain distinct source representations"
    (document base ["float","double"] [FloatBits "3fc00000",DoubleBits "3ff8000000000000"])
    [LM.ArgWord "1069547520",LM.ArgWord "4609434218613702656"]
  checkPayload "established integer-only static scope unchanged"
    (document base ["int"] [NumberLiteral "int" "42"]) [LM.ArgWord "42"]
  checkPayload "established address-only static scope unchanged"
    (document base ["addr"] [NullAddrLiteral]) [LM.ArgNullAddr]
  mapM_ (\(label,doc) -> unless (isLeft (produce doc)) (fail label))
    [("mixed FP/integer rejects null address in integer field",document base ["float","int"] [FloatBits "3fc00000",NullAddrLiteral])
    ,("mixed FP/address layout remains outside new lane",document base ["double","addr"] [DoubleBits "3ff8000000000000",NullAddrLiteral])
    ,("mixed FP/reference layout remains outside new lane",document base ["float","lifted"] [FloatBits "3fc00000",NumberLiteral "int" "0"])
    ,("old character static scope remains refused",document base ["int"] [CharLiteral "65"])
    ,("Float bits cannot inhabit Double field",document base ["double"] [FloatBits "3fc00000"])
    ,("Double bits cannot inhabit Float field",document base ["float"] [DoubleBits "3ff8000000000000"])
    ,("Float bits cannot be reinterpreted as integer source",document base ["int"] [FloatBits "3fc00000"])
    ,("Double bits cannot be reinterpreted as address source",document base ["addr"] [DoubleBits "3ff8000000000000"])
    ,("FP width refuses",document base ["float"] [FloatBits "3fc0000"])
    ,("FP uppercase refuses",document base ["float"] [FloatBits "3FC00000"])
    ,("FP field count refuses",document base ["float","float"] [FloatBits "3fc00000"])
    ,("FP argument count refuses",document base ["float"] [FloatBits "3fc00000",FloatBits "00000000"])
    ,("active FP constructor requires matching literal in each FP field",document base ["float","double"] [FloatBits "3fc00000",NumberLiteral "int" "0"])
    ,("duplicate source constructor refuses",single {astConstructors=astConstructors single++astConstructors single})
    ,("missing source constructor refuses",single {astConstructors=[]})]
  unless (isLeft (staticFpPayloadFor "word" (DoubleBits "ffffffffffffffff")))
    (fail "WORD carrier must not reclassify source FP representation")
  -- Parse the synthetic added source declarations through the real AST
  -- reader, then exercise the complete terminal native-envelope path.
  fullRaw <- either fail pure (addStaticFp rawDoc "Float" "float" "3fc00000" >>= \v -> addStaticFp v "Double" "double" "3ff8000000000000")
  fullDoc <- either fail pure (readAstDoc fullRaw)
  envelope <- either (fail . show) pure (produceEnvelopeNative (replicate 64 'a') (replicate 64 'b') fullRaw fullDoc)
  let payloads = [(LM.identName (LM.staticDefId d),LM.staticDefArgs d) | d <- envStaticDefs envelope,
        LM.identName (LM.staticDefId d) `elem` ["boxedFloat","boxedDouble"]]
      fields = [(LM.identName (LM.ctorId c),LM.ctorFieldReps c) | c <- envCtors envelope,
        LM.identName (LM.ctorId c) `elem` ["FPFloatBox","FPDoubleBox"]]
  unless (payloads == [("boxedFloat",[LM.ArgWord "1069547520"]),("boxedDouble",[LM.ArgWord "4609434218613702656"])])
    (fail "terminal envelope FP payloads disagree with source bits")
  unless (fields == [("FPFloatBox",["float"]),("FPDoubleBox",["double"])])
    (fail "terminal envelope must preserve source FP field representations")
  putStrLn "StaticFpSourceCheck: synthetic producer/terminal-envelope field-bit controls passed; fresh source/JVM UNRUN"
  where
    produce doc = produceModule doc (replicate 64 'a') (replicate 64 'b') []
    checkPayload label doc expected = case produce doc of
      Left why -> fail (label++": "++why)
      Right p -> unless (map LM.staticDefArgs (mrStaticDefs (pmRequest p)) == [expected]) (fail label)
    isLeft (Left _) = True
    isLeft _ = False

document :: AstDoc -> [String] -> [AstLiteral] -> AstDoc
document base fields literals = base
  { astItems = [AstBindGroup False [AstBind binder (AstConRhs "dont-care" con (map AstLitArg literals) Nothing)]]
  , astConstructors = [AstConstructor con tycon 1 (toInteger (length fields)) (FieldReps (map AstRep fields))]
  , astTycons = [AstTycon tycon [(con,1)]]
  , astExternals = []
  }
  where
    binder = AstBinder (ident BindingEntity "v" "boxedFP") [AstRep "lifted"] (Just True)
    con = ident ConstructorEntity "d" "FPBox"
    tycon = ident TyconEntity "t" "FPBoxType"
    ident entity ns name = AstIdent entity (Just (astUnit base)) (Just (astModule base)) ns name Nothing Nothing

-- Explicitly synthetic normalized-source additions, never persisted or
-- described as frontend captures. The existing captured program stays intact.
addStaticFp :: JVal -> String -> String -> String -> Either String JVal
addStaticFp (JObj root) name rep bits = Right (JObj [(key,append key value) | (key,value) <- root])
  where
    identity entity ns local = JObj [("entity",JStr entity),("module",JStr "Main"),("name",JStr local),("ns",JStr ns),("unit",JStr "main")]
    con = identity "constructor" "d" ("FP"++name++"Box")
    tycon = identity "tycon" "t" ("FP"++name++"BoxType")
    binding = JObj [("binds",JArr [JObj
      [("binder",JObj [("exported",JBool True),("id",identity "binding" "v" ("boxed"++name)),("reps",JArr [JStr "lifted"])])
      ,("rhs",JObj [("args",JArr [JObj [("lit",JObj [("bits",JStr bits),("l",JStr rep)])]]),
        ("ccs",JStr "dont-care"),("con",con),("kind",JStr "con")])]]),
      ("kind",JStr "bind"),("rec",JBool False)]
    ctor = JObj [("field_reps",JArr [JStr rep]),("id",con),("rep_arity",JNum "1"),("tag",JNum "1"),("tycon",tycon)]
    tc = JObj [("constructors",JArr [JObj [("id",con),("tag",JNum "1")]]),("id",tycon)]
    append key (JArr values) = JArr (values ++ case key of
      "bindings" -> [binding]
      "constructors" -> [ctor]
      "tycons" -> [tc]
      _ -> [])
    append _ value = value
addStaticFp _ _ _ _ = Left "synthetic source base is not an object"
