-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'Validate' slice (base only).
--
-- Usage: @ValidateCheck@ runs the embedded vectors; exit non-zero on
-- any unexpected verdict. @ValidateCheck --dump DIR@ writes one
-- @.json@ file per vector for the read-only oracle-agreement leg
-- (the committed Python oracle is only ever executed, never modified).
-- @ValidateCheck FILE...@ prints one verdict class per real document.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, base-4.22.0.0 only.
-- The JSON layer is the committed 'Jstg.Json' module (imported
-- read-only); this slice owns no parser fork.
module Main where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Validate (Verdict (..), validateDoc, validateJson)
import Jstg.Json (parseJson)

-- | Minimal envelope; @BODY@ splices the per-vector bindings array.
-- 'envelopeRequires' splices the @requires@ feature list too (the
-- oracle's V2.5 feature gate needs @vec@ listed for vector reps).
envelope :: String -> String
envelope bindings = envelopeRequires bindings "[]"

envelopeRequires :: String -> String -> String
envelopeRequires bindings requires =
  "{\"bindings\":" ++ bindings
    ++ ",\"constructors\":[],\"externals\":[],\"format\":\"jstg\""
    ++ ",\"interface\":{\"hash\":\"0123456789abcdef0123456789abcdef\",\"imports\":[]}"
    ++ ",\"module\":{\"name\":\"M\",\"unit\":\"main\"},\"opt\":\"O1\",\"opt_flags\":[]"
    ++ ",\"producer\":{\"frontend\":\"ghc\",\"ghc\":\"9.14\"}"
    ++ ",\"profile\":{\"jstg_abi\":\"jstg-2.2-draft\",\"machine_model\":\"jvm64\","
    ++ "\"profile_id\":\"p\",\"source_profile\":\"s\",\"word_bits\":64}"
    ++ ",\"requires\":" ++ requires ++ ",\"tycons\":[],\"version\":\"2.2-draft\"}"

scalarBind :: String -> String -> String
scalarBind name reps =
  "{\"binder\":{\"exported\":true,"
    ++ "\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\""
    ++ name ++ "\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":" ++ reps ++ "},"
    ++ "\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"number\","
    ++ "\"type\":\"int\",\"value\":\"1\"}},\"ccs\":\"dont-care\",\"free\":[],"
    ++ "\"kind\":\"closure\",\"update\":\"reentrant\"}}"

stringItem :: String
stringItem =
  "{\"binder\":{\"exported\":false,"
    ++ "\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"str1\","
    ++ "\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"bytes\":\"\","
    ++ "\"kind\":\"string\"}"

-- | Bind-item keys in canonical (sorted) order: binds, kind, rec.
bindItem :: String -> String -> String
bindItem rec binds =
  "{\"binds\":[" ++ binds ++ "],\"kind\":\"bind\",\"rec\":" ++ rec ++ "}"

acceptScalar :: String
acceptScalar =
  envelope
    ("[" ++ bindItem "false" (scalarBind "plusOne" "[\"lifted\"]")
      ++ "," ++ stringItem ++ "]")

-- | (vector name, expected class, document). Expected class is one of
-- @"pass"@, @"fail"@, @"uncovered"@.
vectors :: [(String, String, String)]
vectors =
  [ ("accept-empty", "pass", envelope "[]")
  , ("accept-scalar", "pass", acceptScalar)
  , ("missing-field", "fail", dropField acceptScalar)
  , ("wrong-type", "fail", envelope "{}")
  , ("bad-reps", "fail", envelope ("[" ++ bindItem "false" (scalarBind "plusOne" "[\"int128\"]") ++ "]"))
  , ("dup-name", "uncovered", envelope ("[" ++ bindItem "false" (scalarBind "plusOne" "[\"lifted\"]" ++ "," ++ scalarBind "plusOne" "[\"lifted\"]") ++ "]"))
  , ("uncovered-kind", "uncovered", envelope "[{\"kind\":\"data\"}]")
  , ("uncovered-rhs", "uncovered", envelope ("[" ++ bindItem "false" "{\"binder\":{\"exported\":true,\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"t\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"rhs\":{\"kind\":\"thunk\"}}" ++ "]"))
  , ("accept-vec", "pass", envelopeRequires ("[" ++ bindItem "false" (scalarBind "vdot" "[\"vec:4:float\"]") ++ "]") "[\"vec\"]")
  , ("bad-vec-zero", "fail", envelope ("[" ++ bindItem "false" (scalarBind "v" "[\"vec:02:int8\"]") ++ "]"))
  ]

-- | Remove the @"format":"jstg"@ pair (first occurrence) to simulate a
-- missing required field.
dropField :: String -> String
dropField = replaceOnce ",\"format\":\"jstg\"" ""

replaceOnce :: String -> String -> String -> String
replaceOnce _ _ [] = ""
replaceOnce needle repl hay@(c : cs)
  | take (length needle) hay == needle = repl ++ drop (length needle) hay
  | otherwise = c : replaceOnce needle repl cs

verdictClass :: Verdict -> String
verdictClass Pass = "pass"
verdictClass (Fail _) = "fail"
verdictClass (Uncovered _) = "uncovered"

runChecks :: IO Bool
runChecks = do
  results <- mapM check vectors
  return (or results)
  where
    check (name, want, doc) =
      case validateJson doc of
        v | verdictClass v == want -> do
          putStrLn ("PASS " ++ name ++ " -> " ++ show v)
          return False
        v -> do
          hPutStrLn stderr ("MISMATCH " ++ name ++ ": want " ++ want ++ " got " ++ show v)
          return True

dumpVectors :: FilePath -> IO ()
dumpVectors dir = mapM_ dump vectors
  where
    dump (name, _, doc) = writeFile (dir ++ "/" ++ name ++ ".json") doc

printFileVerdict :: FilePath -> IO Bool
printFileVerdict path = do
  content <- readFile path
  let verdict = case parseJson content of
        Left err -> Fail ("json syntax: " ++ err)
        Right val -> validateDoc val
  putStrLn (verdictClass verdict ++ ": " ++ path)
  case verdict of
    Fail _ -> return True
    _ -> return False

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--dump", dir] -> dumpVectors dir
    [] -> do
      bad <- runChecks
      if bad then exitFailure else return ()
    ("--dump" : _) -> do
      hPutStrLn stderr "usage: ValidateCheck [--dump DIR] | [FILE...]"
      exitFailure
    files -> do
      results <- mapM printFileVerdict files
      if or results then exitFailure else return ()
