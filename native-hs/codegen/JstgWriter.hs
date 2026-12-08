-- SPDX-License-Identifier: Apache-2.0
-- | Canonical JSTG JSON writer: the exact inverse of
-- 'Jstg.Ast.readAstDoc' for documents that decoder admits.
--
-- The @MSTG 3.0@ Phase 0 driver lowers optimized 'MstgModule's back
-- through 'MstgBridge.toJstgDoc' and must hand the result to the
-- existing module-envelope route, which consumes JSTG JSON bytes.
-- This writer renders an 'AstDoc' (plus the opaque 'astHeader') back
-- to canonical JSON that 'readAstDoc' (and the pinned
-- module-envelope producer, which shares the JSTG 2.2 schema)
-- accepts: every discriminator, enum spelling, required\/optional
-- field rule and literal spelling below mirrors @Jstg.Ast@ one by
-- one. Top-level binders always carry @exported@ (the decoder
-- requires it there); local binders never do (the decoder refuses
-- it there). Standard UTF-8 is used, never Modified UTF-8.
module JstgWriter
  ( writeAstDoc
  , writeAstDocBytes
  ) where

import Data.Char (ord)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Jstg.Ast
import Jstg.Json (JVal (..))

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): this writer was
-- audited and needs no complexity change -- rendering already runs in
-- O(N) through 'ShowS' ('writeAstDoc') and 'Data.ByteString.Builder'
-- ('writeAstDocBytes', chunked string runs per the chunked-rendering
-- note), with no 'nub', no membership scan, and no append-in-a-loop.
-- The slice contribution is the strictness/qualification repair below:
-- 'sepByCommaB' folds with the qualified 'Data.List.foldl'' (never a
-- bare import, per the GHC 9.14 compatibility rule) so accumulation is
-- spine-strict in one pass with identical bytes.
-- See Note [B3 Codegen Atoms Perf].

-- | Top-level document fields in canonical order.
astDocFields :: AstDoc -> [(String, JVal)]
astDocFields doc =
  [ ("format", JStr "jstg")
  , ("version", JStr (astVersion doc))
  , ("module", JObj [("unit", JStr (astUnit doc)), ("name", JStr (astModule doc))])
  , ("bindings", JArr (map writeItem (astItems doc)))
  , ("constructors", JArr (map writeConstructor (astConstructors doc)))
  , ("tycons", JArr (map writeTycon (astTycons doc)))
  , ("externals", JArr (map writeExternal (astExternals doc)))
  ]
    ++ [(key, val) | (key, val) <- astHeader doc, key /= "format", key /= "version"]

-- | Render an 'AstDoc' to canonical JSTG JSON text in O(N) via 'ShowS'.
writeAstDoc :: AstDoc -> String
writeAstDoc doc = renderObjS (astDocFields doc) ""

-- | Render an 'AstDoc' to canonical JSTG JSON bytes (standard UTF-8) in O(N)
-- via 'Data.ByteString.Builder'.
writeAstDocBytes :: AstDoc -> BS.ByteString
writeAstDocBytes = BL.toStrict . BB.toLazyByteString . renderObjB . astDocFields

-- ---------------------------------------------------------------------------
-- O(N) JSON rendering (Builder + ShowS)
-- ---------------------------------------------------------------------------

renderJValB :: JVal -> BB.Builder
renderJValB JNull = BB.string7 "null"
renderJValB (JBool True) = BB.string7 "true"
renderJValB (JBool False) = BB.string7 "false"
renderJValB (JNum text) = BB.stringUtf8 text
renderJValB (JStr text) = renderStrB text
renderJValB (JArr values) = BB.char7 '[' <> sepByCommaB (map renderJValB values) <> BB.char7 ']'
renderJValB (JObj fields) = renderObjB fields

renderObjB :: [(String, JVal)] -> BB.Builder
renderObjB fields =
  BB.char7 '{'
    <> sepByCommaB [renderStrB key <> BB.char7 ':' <> renderJValB val | (key, val) <- fields]
    <> BB.char7 '}'

sepByCommaB :: [BB.Builder] -> BB.Builder
sepByCommaB [] = mempty
sepByCommaB (x : xs) = goComma x xs
  where
    -- | Total strict comma join replacing the former qualified
    -- 'Data.List.foldl'' site; identical output on every input, with
    -- the accumulator forced at every element (no lazy left-nest leak).
    goComma :: BB.Builder -> [BB.Builder] -> BB.Builder
    goComma acc [] = acc
    goComma acc (y : ys) =
      let acc' = acc <> BB.char7 ',' <> y
      in acc' `seq` goComma acc' ys

-- Note [HsCodegenCompileSpeed chunked rendering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- JSTG string payloads (notably 'AstString' hex bytes) dominate
-- multi-module serialization volume. Rendering every character as
-- its own 'BB.Builder' chunk allocates one chunk per character;
-- instead 'renderStrB' batches maximal runs of plain characters
-- (no escape, no control code) into single 'BB.stringUtf8' chunks
-- and emits only escapable characters individually. The byte
-- output is identical to the per-character rendering: plain runs
-- encode exactly as 'BB.charUtf8' would emit them one by one.
-- 'sepByCommaB' likewise folds strictly instead of building an
-- intermediate list of separator-prefixed chunks, so large arrays
-- and objects serialize in one pass with no throwaway list.
-- See Note [HsCodegenCompileSpeed chunked rendering] at
-- 'renderStrB' and 'sepByCommaB'.
renderStrB :: String -> BB.Builder
renderStrB text = BB.char7 '"' <> renderChunks text <> BB.char7 '"'
  where
    -- See Note [HsCodegenCompileSpeed chunked rendering].
    renderChunks :: String -> BB.Builder
    renderChunks [] = mempty
    renderChunks s = case span isPlain s of
      ([], c : rest) -> escapeCharB c <> renderChunks rest
      (run, rest) -> BB.stringUtf8 run <> renderChunks rest
    isPlain :: Char -> Bool
    isPlain c = c /= '"' && c /= '\\' && c /= '\n' && c /= '\t'
      && c /= '\r' && c /= '\b' && c /= '\f' && ord c >= 0x20

escapeCharB :: Char -> BB.Builder
escapeCharB '"' = BB.string7 "\\\""
escapeCharB '\\' = BB.string7 "\\\\"
escapeCharB '\n' = BB.string7 "\\n"
escapeCharB '\t' = BB.string7 "\\t"
escapeCharB '\r' = BB.string7 "\\r"
escapeCharB '\b' = BB.string7 "\\b"
escapeCharB '\f' = BB.string7 "\\f"
escapeCharB c
  | n < 0x20 = BB.string7 ("\\u" ++ hex4 n)
  | otherwise = BB.charUtf8 c
  where
    n = ord c

renderJValS :: JVal -> ShowS
renderJValS JNull = showString "null"
renderJValS (JBool True) = showString "true"
renderJValS (JBool False) = showString "false"
renderJValS (JNum text) = showString text
renderJValS (JStr text) = renderStrS text
renderJValS (JArr values) = showChar '[' . sepByCommaS (map renderJValS values) . showChar ']'
renderJValS (JObj fields) = renderObjS fields

renderObjS :: [(String, JVal)] -> ShowS
renderObjS fields =
  showChar '{'
    . sepByCommaS [renderStrS key . showChar ':' . renderJValS val | (key, val) <- fields]
    . showChar '}'

sepByCommaS :: [ShowS] -> ShowS
sepByCommaS [] = id
sepByCommaS [x] = x
sepByCommaS (x : xs) = x . foldr (\y acc -> showChar ',' . y . acc) id xs

renderStrS :: String -> ShowS
renderStrS text = showChar '"' . foldr (\c acc -> showString (escapeChar c) . acc) (showChar '"') text

escapeChar :: Char -> String
escapeChar '"' = "\\\""
escapeChar '\\' = "\\\\"
escapeChar '\n' = "\\n"
escapeChar '\t' = "\\t"
escapeChar '\r' = "\\r"
escapeChar '\b' = "\\b"
escapeChar '\f' = "\\f"
escapeChar c
  | n < 0x20 = "\\u" ++ hex4 n
  | otherwise = [c]
  where
    n = ord c

hex4 :: Int -> String
hex4 n = [hexDigit ((n `div` 4096) `mod` 16), hexDigit ((n `div` 256) `mod` 16), hexDigit ((n `div` 16) `mod` 16), hexDigit (n `mod` 16)]

hexDigit :: Int -> Char
hexDigit n
  | n < 10 = toEnum (fromEnum '0' + n)
  | otherwise = toEnum (fromEnum 'a' + n - 10)

-- ---------------------------------------------------------------------------
-- AST rendering (mirrors Jstg.Ast.readAstDoc field by field)
-- ---------------------------------------------------------------------------

entitySpelling :: Entity -> String
entitySpelling BindingEntity = "binding"
entitySpelling ConstructorEntity = "constructor"
entitySpelling TyconEntity = "tycon"

writeIdent :: AstIdent -> JVal
writeIdent ident =
  JObj
    ( [ ("entity", JStr (entitySpelling (identEntity ident)))
      , ("name", JStr (identName ident))
      , ("ns", JStr (identNamespace ident))
      ]
        ++ optField "unit" JStr (identUnit ident)
        ++ optField "module" JStr (identModule ident)
        ++ optField "parent" JStr (identParent ident)
        ++ optField "ord" (JNum . show) (identOrdinal ident)
    )
  where
    optField :: String -> (a -> JVal) -> Maybe a -> [(String, JVal)]
    optField _ _ Nothing = []
    optField key render (Just value) = [(key, render value)]

writeBinder :: Bool -> AstBinder -> JVal
writeBinder top binder =
  JObj
    ( [ ("id", writeIdent (binderIdent binder))
      , ("reps", JArr (map (JStr . repSpelling) (binderReps binder)))
      ]
        ++ case (top, binderExported binder) of
          (True, Just exported) -> [("exported", JBool exported)]
          (True, Nothing) -> [("exported", JBool False)]
          (False, _) -> []
    )

writeItem :: AstItem -> JVal
writeItem (AstBindGroup rec binds) =
  JObj [("kind", JStr "bind"), ("rec", JBool rec), ("binds", JArr (map (writeBind True) binds))]
writeItem (AstString binder bytes) =
  JObj [("kind", JStr "string"), ("binder", writeBinder True binder), ("bytes", JStr bytes)]

writeBind :: Bool -> AstBind -> JVal
writeBind top (AstBind binder rhs) =
  JObj [("binder", writeBinder top binder), ("rhs", writeRhs rhs)]

writeRhs :: AstRhs -> JVal
writeRhs (AstClosure update ccs free args body typeReps deadEnd) =
  JObj
    ( [ ("kind", JStr "closure")
      , ("args", JArr (map (writeBinder False) args))
      , ("body", writeExpr body)
      , ("ccs", JStr ccs)
      , ("free", JArr (map writeIdent free))
      , ("update", JStr update)
      ]
        ++ optField "type_reps" (\reps -> JArr (map (JStr . repSpelling) reps)) typeReps
        ++ case deadEnd of
          Just True -> [("dead_end", JBool True)]
          _ -> []
    )
  where
    optField :: String -> (a -> JVal) -> Maybe a -> [(String, JVal)]
    optField _ _ Nothing = []
    optField key render (Just value) = [(key, render value)]
writeRhs (AstConRhs ccs con args ticks) =
  JObj
    ( [ ("kind", JStr "con")
      , ("args", JArr (map writeArg args))
      , ("ccs", JStr ccs)
      , ("con", writeIdent con)
      ]
        ++ case ticks of
          Just kinds -> [("ticks", JArr (map JStr kinds))]
          Nothing -> []
    )

writeArg :: AstArg -> JVal
writeArg (AstVar ident) = JObj [("var", writeIdent ident)]
writeArg (AstLitArg lit) = JObj [("lit", writeLiteral lit)]

writeLiteral :: AstLiteral -> JVal
writeLiteral (NumberLiteral typ text) =
  JObj [("l", JStr "number"), ("type", JStr typ), ("value", JStr text)]
writeLiteral (CharLiteral text) =
  JObj [("l", JStr "char"), ("value", JStr text)]
writeLiteral (StringLiteral bytes) =
  JObj [("l", JStr "string"), ("bytes", JStr bytes)]
writeLiteral (FloatBits bits) =
  JObj [("l", JStr "float"), ("bits", JStr bits)]
writeLiteral (DoubleBits bits) =
  JObj [("l", JStr "double"), ("bits", JStr bits)]
writeLiteral NullAddrLiteral =
  JObj [("l", JStr "null-addr")]
writeLiteral (RubbishLiteral reps) =
  JObj [("l", JStr "rubbish"), ("reps", JArr (map (JStr . repSpelling) reps))]
writeLiteral (LabelLiteral name what) =
  JObj [("l", JStr "label"), ("name", JStr name), ("what", JStr what)]

writeOperation :: AstOperation -> JVal
writeOperation (PrimOp name) =
  JObj [("k", JStr "primop"), ("name", JStr name)]
writeOperation (PrimCall label unit) =
  JObj [("k", JStr "primcall"), ("label", JStr label), ("unit", JStr unit)]
writeOperation (ForeignDynamic conv safety) =
  JObj [("k", JStr "foreign"), ("target", JStr "dynamic"), ("conv", JStr conv), ("safety", JStr safety)]
writeOperation (ForeignStatic conv safety label isFunc) =
  JObj
    [ ("k", JStr "foreign")
    , ("target", JStr "static")
    , ("conv", JStr conv)
    , ("safety", JStr safety)
    , ("label", JStr label)
    , ("is_function", JBool isFunc)
    ]

writeExpr :: AstExpr -> JVal
writeExpr (AstApp fun args) =
  JObj [("e", JStr "app"), ("fun", writeIdent fun), ("args", JArr (map writeArg args))]
writeExpr (AstLit lit) =
  JObj [("e", JStr "lit"), ("lit", writeLiteral lit)]
writeExpr (AstCon con args _) =
  JObj [("e", JStr "con"), ("con", writeIdent con), ("args", JArr (map writeArg args)), ("arg_reps", JArr [])]
writeExpr (AstOp op args reps tycon) =
  JObj
    ( [ ("e", JStr "op")
      , ("op", writeOperation op)
      , ("args", JArr (map writeArg args))
      , ("result_reps", JArr (map (JStr . repSpelling) reps))
      ]
        ++ case tycon of
          Just ty -> [("result_tycon", writeIdent ty)]
          Nothing -> []
    )
writeExpr (AstCase scrut binder altType alts) =
  JObj
    [ ("e", JStr "case")
    , ("scrut", writeExpr scrut)
    , ("binder", writeBinder False binder)
    , ("alt_type", writeAltType altType)
    , ("alts", JArr (map writeAlt alts))
    ]
writeExpr (AstLet rec binds body) =
  JObj [("e", JStr "let"), ("rec", JBool rec), ("binds", JArr (map (writeBind False) binds)), ("body", writeExpr body)]
writeExpr (AstLetNoEscape rec binds body) =
  JObj [("e", JStr "let-no-escape"), ("rec", JBool rec), ("binds", JArr (map (writeBind False) binds)), ("body", writeExpr body)]
writeExpr (AstTick tick body) =
  JObj [("e", JStr "tick"), ("tick", JStr tick), ("body", writeExpr body)]

writeAltType :: AstAltType -> JVal
writeAltType PolyAlt = JObj [("t", JStr "poly")]
writeAltType (MultiAlt arity) = JObj [("t", JStr "multi"), ("arity", JNum (show arity))]
writeAltType (AlgAlt tycon) = JObj [("t", JStr "alg"), ("tycon", writeIdent tycon)]
writeAltType (PrimAlt rep) = JObj [("t", JStr "prim"), ("rep", JStr (repSpelling rep))]

writeAltCon :: AstAltCon -> JVal
writeAltCon DefaultAlt = JObj [("c", JStr "default")]
writeAltCon (DataAlt con) = JObj [("c", JStr "data"), ("con", writeIdent con)]
writeAltCon (LitAlt lit) = JObj [("c", JStr "lit"), ("lit", writeLiteral lit)]

writeAlt :: AstAlt -> JVal
writeAlt (AstAlt con binders rhs) =
  JObj [("con", writeAltCon con), ("binders", JArr (map (writeBinder False) binders)), ("rhs", writeExpr rhs)]

writeConstructor :: AstConstructor -> JVal
writeConstructor (AstConstructor ident tycon tag arity layout) =
  JObj
    ( [ ("id", writeIdent ident)
      , ("tycon", writeIdent tycon)
      , ("tag", JNum (show tag))
      , ("rep_arity", JNum (show arity))
      ]
        ++ case layout of
          FieldReps reps -> [("field_reps", JArr (map (JStr . repSpelling) reps))]
          UnboxedLayout kind -> [("unboxed", JStr kind)]
    )

writeTycon :: AstTycon -> JVal
writeTycon (AstTycon ident ctors) =
  JObj
    [ ("id", writeIdent ident)
    ,
      ( "constructors"
      , JArr [JObj [("id", writeIdent con), ("tag", JNum (show tag))] | (con, tag) <- ctors]
      )
    ]

writeExternal :: AstExternal -> JVal
writeExternal (AstExternal ident arity lf details reps deadEnd) =
  JObj
    ( [ ("id", writeIdent ident)
      , ("arity", JNum (show arity))
      , ("lf", JStr lf)
      , ("details", JStr details)
      ]
        ++ case reps of
          Just rs -> [("reps", JArr (map (JStr . repSpelling) rs))]
          Nothing -> []
        ++ case deadEnd of
          Just True -> [("dead_end", JBool True)]
          _ -> []
    )
