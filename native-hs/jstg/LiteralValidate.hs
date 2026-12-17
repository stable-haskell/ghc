-- SPDX-License-Identifier: Apache-2.0
-- | V7.2 literal numeric ranges only; a second checker, never the oracle.
--
-- PRECONDITION: complete document schema/header admission by the caller.
-- Pass means only this semantic range rule. Walk-critical malformed or
-- unsupported syntax yields Uncovered. Feature obligations (including
-- bignat/rubbish/label), argument resolution, and other semantics belong
-- to their own slices; this module does not call them or claim their Pass.
--
-- Exact reference: protected jstg2/validate.py _Semantics.lit, RANGES,
-- MAX_CODE_POINT, and lit calls in args/expr/case, reached through rhs/let.
-- Decimal grammar is guarded before conversion; non-bignat numbers with
-- more than 20 digits excluding '-' and chars with more than 7 digits
-- fail before Integer parsing, exactly as the reference. Surrogates are
-- accepted code points here: no additional Unicode scalar-value policy.
module LiteralValidate (validateLiterals, strictLeft) where

import Data.Char (isDigit)
import Data.List (intercalate)
import Jstg.Json (JVal (..))
import Validate (Verdict (..), hasDuplicateKeys)

type Check a = Either Verdict a
type Fields = [(String, JVal)]
data Kind = Item | Binding | Rhs | Expr | Arg | Lit | Alt
type Task = (Kind, String, JVal)

validateLiterals :: JVal -> Verdict
validateLiterals value = either id id $ do
  doc <- node "#" ["bindings", "constructors", "externals", "format", "interface",
                    "module", "opt", "opt_flags", "producer", "profile", "requires",
                    "tycons", "version"] [] value
  format <- textField "#" "format" doc
  version <- textField "#" "version" doc
  ensure (format == "jstg" && version `elem` ["2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft"])
    "#: schema/header prerequisite not met"
  tasks <- children Item "#" "bindings" doc
  errors <- walk [] tasks
  pure $ if null errors then Pass else Fail ("V7.2: " ++ intercalate "; " (reverse errors))

-- A task list follows the grammar, not arbitrary JSON keys or table strings.
-- Consing errors keeps a multi-error traversal linear in the findings count.
walk :: [String] -> [Task] -> Check [String]
walk errors [] = Right errors
walk errors (task : rest) = do
  (bad, more) <- inspect task
  walk (reverse bad ++ errors) (more ++ rest)

inspect :: Task -> Check ([String], [Task])
inspect (Item, path, value) = do
  obj <- object path value
  tag <- textField path "kind" obj
  case tag of
    "string" -> keys path ["kind", "binder", "bytes"] [] obj >> pure ([], [])
    "bind" -> do
      keys path ["kind", "rec", "binds"] [] obj
      booleanField path "rec" obj
      bs <- nonemptyChildren Binding path "binds" obj
      pure ([], bs)
    _ -> uncovered (path ++ ": unknown item kind " ++ tag)
inspect (Binding, path, value) = do
  obj <- node path ["binder", "rhs"] ["tag_sig", "one_shot", "strictness", "cpr"] value
  r <- child Rhs path "rhs" obj
  pure ([], [r])
inspect (Rhs, path, value) = do
  obj <- object path value
  tag <- textField path "kind" obj
  case tag of
    "con" -> do
      keys path ["kind", "args", "ccs", "con"] ["ticks"] obj
      args <- children Arg path "args" obj
      pure ([], args)
    "closure" -> do
      keys path ["kind", "args", "ccs", "free", "body", "update"] ["type_reps", "dead_end"] obj
      body <- child Expr path "body" obj
      pure ([], [body])
    _ -> uncovered (path ++ ": unknown rhs kind " ++ tag)
inspect (Expr, path, value) = do
  obj <- object path value
  tag <- textField path "e" obj
  case tag of
    "app" -> do
      keys path ["e", "fun", "args"] [] obj
      args <- children Arg path "args" obj
      pure ([], args)
    "con" -> do
      keys path ["e", "con", "args", "arg_reps"] [] obj
      args <- children Arg path "args" obj
      pure ([], args)
    "op" -> do
      keys path ["e", "op", "args", "result_reps"] ["result_tycon"] obj
      args <- children Arg path "args" obj
      pure ([], args)
    "lit" -> do
      keys path ["e", "lit"] [] obj
      l <- child Lit path "lit" obj
      pure ([], [l])
    "case" -> do
      keys path ["e", "scrut", "binder", "alt_type", "alts"] [] obj
      scrut <- child Expr path "scrut" obj
      alts <- children Alt path "alts" obj
      pure ([], scrut : alts)
    "let" -> letTasks path obj
    "let-no-escape" -> letTasks path obj
    "tick" -> do
      keys path ["e", "tick", "body"] [] obj
      tick <- textField path "tick" obj
      ensure (tick `elem` ["prof", "hpc", "breakpoint", "source"]) (path ++ "/tick: unknown tick kind")
      body <- child Expr path "body" obj
      pure ([], [body])
    _ -> uncovered (path ++ ": unknown expression kind " ++ tag)
inspect (Arg, path, value) = do
  obj <- object path value
  case obj of
    [("var", ident)] -> object (path ++ "/var") ident >> pure ([], [])
    [("lit", val)] -> pure ([], [(Lit, path ++ "/lit", val)])
    _ -> uncovered (path ++ ": argument must have exactly var or lit")
inspect (Alt, path, value) = do
  obj <- node path ["con", "binders", "rhs"] [] value
  con <- field path "con" obj >>= object (path ++ "/con")
  tag <- textField (path ++ "/con") "c" con
  lits <- case tag of
    "default" -> keys (path ++ "/con") ["c"] [] con >> pure []
    "data" -> keys (path ++ "/con") ["c", "con"] [] con >> pure []
    "lit" -> do
      keys (path ++ "/con") ["c", "lit"] [] con
      l <- child Lit (path ++ "/con") "lit" con
      pure [l]
    _ -> uncovered (path ++ "/con: unknown alternative constructor " ++ tag)
  body <- child Expr path "rhs" obj
  pure ([], lits ++ [body])
inspect (Lit, path, value) = do
  obj <- object path value
  tag <- textField path "l" obj
  case tag of
    "number" -> do
      keys path ["l", "type", "value"] [] obj
      ty <- textField path "type" obj
      val <- textField path "value" obj
      ensure (decimal True val) (path ++ "/value: schema decimal prerequisite not met")
      if ty == "bignat" then pure ([], []) else do
        (lo, hi) <- maybe (uncovered (path ++ "/type: unknown number type " ++ ty)) Right (lookup ty ranges)
        -- The right operand is deliberately not evaluated on the length leg.
        let bad = length (dropWhile (== '-') val) > 20 ||
                  maybe True (\n -> n < lo || n > hi) (readDecimal val)
        pure ([path ++ "/value: value " ++ val ++ " does not fit type " ++ ty | bad], [])
    "char" -> do
      keys path ["l", "value"] [] obj
      val <- textField path "value" obj
      ensure (decimal False val) (path ++ "/value: schema char decimal prerequisite not met")
      let bad = length val > 7 || maybe True (> 0x10ffff) (readDecimal val)
      pure ([path ++ "/value: char value " ++ val ++ " is not a code point" | bad], [])
    "string" -> do
      keys path ["l", "bytes"] [] obj
      bytes <- textField path "bytes" obj
      ensure (validHex bytes) (path ++ "/bytes: schema hex prerequisite not met")
      pure ([], [])
    "float" -> bitsHex path 8 obj
    "double" -> bitsHex path 16 obj
    "null-addr" -> plain path ["l"] [] obj
    "rubbish" -> do
      keys path ["l", "reps"] [] obj
      _ <- field path "reps" obj >>= array (path ++ "/reps")
      pure ([], [])
    "label" -> do
      keys path ["l", "name", "what"] [] obj
      _ <- textField path "name" obj
      what <- textField path "what" obj
      ensure (what `elem` ["function", "data"]) (path ++ "/what: unknown label kind")
      pure ([], [])
    _ -> uncovered (path ++ ": unknown literal kind " ++ tag)

-- Exact 64-bit machine-model bounds from protected validate.py RANGES.
ranges :: [(String, (Integer, Integer))]
ranges = [("int", signed 63), ("int64", signed 63), ("int8", signed 7),
          ("int16", signed 15), ("int32", signed 31), ("word", unsigned 64),
          ("word64", unsigned 64), ("word8", unsigned 8),
          ("word16", unsigned 16), ("word32", unsigned 32)]
  where
    signed, unsigned :: Int -> (Integer, Integer)
    signed n = (negate (2 ^ n), 2 ^ n - 1)
    unsigned n = (0, 2 ^ n - 1)

-- ASCII schema grammar: ^(0|-?[1-9][0-9]*)$ or ^(0|[1-9][0-9]*)$.
-- This does not parse an unbounded Integer; bignat has no V7.2 size bound.
-- Note [W179 total decimal reading]
-- 'read' is partial; literal ranges are checked with 'readDecimal', which
-- yields 'Nothing' for anything but an optionally negated digit string.
-- 'Nothing' is treated as out of range (fail closed), although 'decimal'
-- has already rejected such text before the range check is reached.
readDecimal :: String -> Maybe Integer
readDecimal ('-' : ds) = negate <$> readDecimal ds
readDecimal ds
  | not (null ds) && all isDigit ds = Just (strictLeft (\acc d -> acc * 10 + toInteger (fromEnum d - fromEnum '0')) 0 ds)
  | otherwise = Nothing

-- | Total strict left fold (replaces the former bare qualified strict fold).
-- Explicit strict recursion with complete '[]' / '(:)' patterns;
-- values are byte-identical on every input.
strictLeft :: (b -> a -> b) -> b -> [a] -> b
strictLeft f = go
  where
    go acc [] = acc
    go acc (x : rest) =
      let acc' = f acc x
      in acc' `seq` go acc' rest

decimal :: Bool -> String -> Bool
decimal _ "0" = True
decimal signed ('-' : xs) | signed = positive xs
decimal _ xs = positive xs

positive :: String -> Bool
positive (x : xs) = x `elem` ['1' .. '9'] && all (`elem` ['0' .. '9']) xs
positive [] = False

letTasks :: String -> Fields -> Check ([String], [Task])
letTasks path obj = do
  keys path ["e", "rec", "binds", "body"] [] obj
  booleanField path "rec" obj
  binds <- nonemptyChildren Binding path "binds" obj
  body <- child Expr path "body" obj
  pure ([], binds ++ [body])

plain :: String -> [String] -> [String] -> Fields -> Check ([String], [Task])
plain path required strings obj = do
  keys path required [] obj
  mapM_ (\key -> textField path key obj >> pure ()) strings
  pure ([], [])

-- | Hex-shape prerequisite for @float@\/@double@ bits (schema pattern:
-- fixed-length lowercase hex), enforced here so a malformed bits
-- string fails closed (Uncovered) instead of passing this slice.
-- Valid hex is admitted by this slice exactly as before.
bitsHex :: String -> Int -> Fields -> Check ([String], [Task])
bitsHex path n obj = do
  keys path ["l", "bits"] [] obj
  bits <- textField path "bits" obj
  ensure (validBits n bits) (path ++ "/bits: schema hex prerequisite not met")
  pure ([], [])

validBits :: Int -> String -> Bool
validBits 0 [] = True
validBits k (c : cs) = k > 0 && c `elem` "0123456789abcdef" && validBits (k - 1) cs
validBits _ _ = False

validHex :: String -> Bool
validHex [] = True
validHex [_] = False
validHex (a : b : rest) =
  a `elem` "0123456789abcdef" && b `elem` "0123456789abcdef" && validHex rest

uncovered :: String -> Check a
uncovered = Left . Uncovered
ensure :: Bool -> String -> Check ()
ensure True _ = Right ()
ensure False message = uncovered message
-- See Note [W169 strict key-scan scale] in Validate.
object :: String -> JVal -> Check Fields
object path (JObj obj) = do
  ensure (not (hasDuplicateKeys (map fst obj))) (path ++ ": duplicate object keys")
  pure obj
object path _ = uncovered (path ++ ": expected object")
keys :: String -> [String] -> [String] -> Fields -> Check ()
keys path required optional obj =
  ensure (all (`elem` map fst obj) required && all (`elem` (required ++ optional)) (map fst obj))
    (path ++ ": missing or unknown keys")
node :: String -> [String] -> [String] -> JVal -> Check Fields
node path required optional value = do
  obj <- object path value
  keys path required optional obj
  pure obj
field :: String -> String -> Fields -> Check JVal
field path key obj = maybe (uncovered (path ++ "/" ++ key ++ ": missing field")) Right (lookup key obj)
text :: String -> JVal -> Check String
text _ (JStr s) = Right s
text path _ = uncovered (path ++ ": expected string")
textField :: String -> String -> Fields -> Check String
textField path key obj = field path key obj >>= text (path ++ "/" ++ key)
booleanField :: String -> String -> Fields -> Check ()
booleanField path key obj = do
  val <- field path key obj
  case val of
    JBool _ -> pure ()
    _ -> uncovered (path ++ "/" ++ key ++ ": expected boolean")
array :: String -> JVal -> Check [JVal]
array _ (JArr xs) = Right xs
array path _ = uncovered (path ++ ": expected array")
children :: Kind -> String -> String -> Fields -> Check [Task]
children kind path key obj = do
  xs <- field path key obj >>= array (path ++ "/" ++ key)
  pure [(kind, path ++ "/" ++ key ++ "/" ++ show i, val) | (i, val) <- zip [0 :: Int ..] xs]
nonemptyChildren :: Kind -> String -> String -> Fields -> Check [Task]
nonemptyChildren kind path key obj = do
  xs <- children kind path key obj
  ensure (not (null xs)) (path ++ "/" ++ key ++ ": empty bindings")
  pure xs
child :: Kind -> String -> String -> Fields -> Check Task
child kind path key obj = do
  val <- field path key obj
  pure (kind, path ++ "/" ++ key, val)
