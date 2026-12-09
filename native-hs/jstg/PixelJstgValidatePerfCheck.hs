-- SPDX-License-Identifier: Apache-2.0
-- | Pixel JSTG validation hot-path check (base only).
--
-- Guards the fused validation/Composer hot paths: single-parse
-- admission ('CanonicalValidate.validateCanonicalDoc'), fused
-- key-name passes, strict folds and the fused 'Composer' conjunction
-- ('checkEach'/'thenCombine'). Every vector pins the exact
-- accept/refuse contract: the 2048 depth, 262144 fuel and 131072
-- width bounds (see Note [Pixel JSTG bounds] in 'BoundedInput' and
-- Note [Canonical validation bounds] in 'CanonicalValidate'), the
-- refusal needles and the per-slice verdicts are identical to the
-- pre-fusion tree.
--
-- Usage: @PixelJstgValidatePerfCheck@ runs the embedded vectors and
-- exits non-zero on any unexpected verdict; with @FILE...@ arguments
-- it prints one verdict class per raw document and exits non-zero
-- unless every document passes every slice (only 'Pass' admits).
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, base-4.22.0.0 only.
module Main (main) where

import qualified BinderValidate
import qualified CanonicalValidate
import qualified Composer
import Data.List (isInfixOf)
import qualified FreeValidate
import Jstg.Json (parseJson)
import qualified ScopeValidate
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Validate (Verdict (..), validateDoc)

-- | Minimal envelope; @BINDINGS@ splices the per-vector bindings array.
envelope :: String -> String
envelope bindings =
  "{\"bindings\":" ++ bindings
    ++ ",\"constructors\":[],\"externals\":[],\"format\":\"jstg\""
    ++ ",\"interface\":{\"hash\":\"0123456789abcdef0123456789abcdef\",\"imports\":[]}"
    ++ ",\"module\":{\"name\":\"M\",\"unit\":\"main\"},\"opt\":\"O1\",\"opt_flags\":[]"
    ++ ",\"producer\":{\"frontend\":\"ghc\",\"ghc\":\"9.14\"}"
    ++ ",\"profile\":{\"jstg_abi\":\"jstg-2.2-draft\",\"machine_model\":\"jvm64\","
    ++ "\"profile_id\":\"p\",\"source_profile\":\"s\",\"word_bits\":64}"
    ++ ",\"requires\":[],\"tycons\":[],\"version\":\"2.2-draft\"}"

globalIdent :: String -> String
globalIdent name =
  "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\""
    ++ name ++ "\",\"ns\":\"v\",\"unit\":\"main\"}"

localIdent :: String -> Int -> String
localIdent name ord =
  "{\"entity\":\"binding\",\"name\":\"" ++ name
    ++ "\",\"ns\":\"v\",\"ord\":" ++ show ord ++ "}"

topBinder :: String -> String
topBinder name =
  "{\"exported\":true,\"id\":" ++ globalIdent name ++ ",\"reps\":[\"lifted\"]}"

localBinder :: String -> Int -> String
localBinder name ord =
  "{\"id\":" ++ localIdent name ord ++ ",\"reps\":[\"lifted\"]}"

litNull :: String
litNull = "{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}"

closureRhs :: String -> String -> String -> String
closureRhs args free body =
  "{\"args\":" ++ args ++ ",\"body\":" ++ body
    ++ ",\"ccs\":\"dont-care\",\"free\":" ++ free
    ++ ",\"kind\":\"closure\",\"update\":\"reentrant\"}"

bindItem :: String -> String -> String
bindItem rec binds =
  "{\"binds\":[" ++ binds ++ "],\"kind\":\"bind\",\"rec\":" ++ rec ++ "}"

topEntry :: String -> String -> String
topEntry name rhs =
  "{\"binder\":" ++ topBinder name ++ ",\"rhs\":" ++ rhs ++ "}"

validMin :: String
validMin =
  envelope ("[" ++ bindItem "false" (topEntry "f" (closureRhs "[]" "[]" litNull)) ++ "]")

validAppRec :: String
validAppRec =
  envelope ("[" ++ bindItem "true"
    (topEntry "f" (closureRhs "[]" "[]" ("{\"args\":[],\"e\":\"app\",\"fun\":" ++ globalIdent "g" ++ "}"))
      ++ "," ++ topEntry "g" (closureRhs "[]" "[]" litNull)) ++ "]")

validString :: String
validString =
  envelope ("[{\"binder\":{\"exported\":false,\"id\":" ++ globalIdent "s"
    ++ ",\"reps\":[\"lifted\"]},\"bytes\":\"\",\"kind\":\"string\"}]")

dupTop :: String
dupTop =
  envelope ("[" ++ bindItem "false" (topEntry "f" (closureRhs "[]" "[]" litNull))
    ++ "," ++ bindItem "false" (topEntry "f" (closureRhs "[]" "[]" litNull)) ++ "]")

unboundUse :: String
unboundUse =
  envelope ("[" ++ bindItem "false"
    (topEntry "f" (closureRhs "[]" "[]"
      ("{\"args\":[],\"e\":\"app\",\"fun\":" ++ globalIdent "g" ++ "}"))) ++ "]")

topFree :: String
topFree =
  envelope ("[" ++ bindItem "false"
    (topEntry "f" (closureRhs "[]" ("[" ++ localIdent "x" 0 ++ "]") litNull)) ++ "]")

dupFreeNested :: String
dupFreeNested =
  envelope ("[" ++ bindItem "false"
    (topEntry "f" (closureRhs ("[" ++ localBinder "y" 0 ++ "]") "[]"
      ("{\"binds\":[{\"binder\":" ++ localBinder "z" 0 ++ ",\"rhs\":"
        ++ closureRhs "[]" ("[" ++ localIdent "y" 0 ++ "," ++ localIdent "y" 0 ++ "]") litNull
        ++ "}],\"body\":" ++ litNull ++ ",\"e\":\"let\",\"rec\":false}"))) ++ "]")

badOrd :: String
badOrd =
  envelope ("[" ++ bindItem "false"
    (topEntry "f" (closureRhs "[]" "[]"
      ("{\"alt_type\":{\"t\":\"poly\"},\"alts\":[],"
        ++ "\"binder\":{\"id\":" ++ localIdent "x" 99 ++ ",\"reps\":[\"lifted\"]},"
        ++ "\"e\":\"case\",\"scrut\":" ++ litNull ++ "}"))) ++ "]")

conUnbound :: String
conUnbound =
  envelope ("[" ++ bindItem "false"
    (topEntry "k"
      ("{\"args\":[{\"var\":" ++ localIdent "z" 7 ++ "}],\"ccs\":\"current\","
        ++ "\"con\":{\"entity\":\"constructor\",\"module\":\"M\",\"name\":\"C\","
        ++ "\"ns\":\"d\",\"unit\":\"main\"},\"kind\":\"con\"}")) ++ "]")

unknownKind :: String
unknownKind = envelope "[{\"kind\":\"data\"}]"

emptyBinds :: String
emptyBinds = envelope "[{\"binds\":[],\"kind\":\"bind\",\"rec\":false}]"

dupKeys :: String
dupKeys =
  envelope ("[" ++ bindItem "false"
    ("{\"binder\":" ++ topBinder "f" ++ ",\"binder\":" ++ topBinder "f"
      ++ ",\"rhs\":" ++ closureRhs "[]" "[]" litNull ++ "}") ++ "]")

emptyObj :: String
emptyObj = "{}"

-- | Canonical-gate vectors: (name, expected class, needle, document).
-- An empty needle skips the message check; a non-empty needle must
-- occur in the refusal message.
canonicalVectors :: [(String, String, String, String)]
canonicalVectors =
  [ ("canon-valid-min", "pass", "", validMin)
  , ("canon-valid-app-rec", "pass", "", validAppRec)
  , ("canon-valid-string", "pass", "", validString)
  , ("canon-empty-obj", "pass", "", emptyObj)
  , ("canon-trailing-space", "fail", "V1.1:", validMin ++ " ")
  , ("canon-unsorted-keys", "fail", "V1.1:", "{\"version\":\"2.2-draft\",\"bindings\":[]}")
  , ("canon-truncated", "fail", "V1.1:", take 120 validMin)
  , ("canon-depth-2048", "pass", "", replicate 2048 '[' ++ replicate 2048 ']')
  , ("canon-depth-2049", "uncovered", "canonical container depth/token bound exceeded",
      replicate 2049 '[' ++ replicate 2049 ']')
  , ("canon-width-131072", "pass", "", "[" ++ commas 131073 ++ "]")
  , ("canon-width-131073", "uncovered", "canonical container width/token bound exceeded",
      "[" ++ commas 131074 ++ "]")
  , ("canon-text-4194304", "pass", "", "\"" ++ replicate 4194302 'a' ++ "\"")
  , ("canon-text-4194305", "uncovered", "canonical text length bound exceeded",
      "\"" ++ replicate 4194303 'a' ++ "\"")
  , ("canon-dup-keys", "fail", "V1.1:", dupKeys)
  ]
  where
    commas n = reverse (drop 1 (reverse (concat (replicate n "0,"))))

-- | Slice vectors: (name, document, wantDoc, wantComposed, wantBinders,
-- wantScope, wantFree). Every document here parses; a parse failure
-- is a bad fixture, never a pass.
sliceVectors :: [(String, String, String, String, String, String, String)]
sliceVectors =
  [ ("slice-valid-min", validMin, "pass", "pass", "pass", "pass", "pass")
  , ("slice-valid-app-rec", validAppRec, "pass", "pass", "pass", "pass", "pass")
  , ("slice-valid-string", validString, "pass", "pass", "pass", "pass", "pass")
  , ("slice-dup-top", dupTop, "uncovered", "uncovered", "fail", "pass", "pass")
  , ("slice-unbound-use", unboundUse, "pass", "fail", "pass", "fail", "pass")
  , ("slice-top-free", topFree, "pass", "fail", "pass", "fail", "fail")
  , ("slice-dup-free-nested", dupFreeNested, "pass", "fail", "pass", "pass", "fail")
  , ("slice-bad-ord", badOrd, "pass", "fail", "fail", "pass", "pass")
  , ("slice-con-unbound", conUnbound, "pass", "fail", "pass", "fail", "pass")
  , ("slice-unknown-kind", unknownKind, "uncovered", "uncovered", "uncovered", "uncovered", "uncovered")
  , ("slice-empty-binds", emptyBinds, "fail", "fail", "uncovered", "uncovered", "uncovered")
  , ("slice-dup-keys", dupKeys, "pass", "uncovered", "uncovered", "uncovered", "uncovered")
  , ("slice-empty-obj", emptyObj, "fail", "fail", "uncovered", "uncovered", "uncovered")
  ]

verdictClass :: Verdict -> String
verdictClass Pass = "pass"
verdictClass (Fail _) = "fail"
verdictClass (Uncovered _) = "uncovered"

-- | The fused single-parse gate must agree with the legacy gate on
-- every vector: 'Right' exactly on 'Pass', and the identical refusal
-- otherwise. This is the pre/post semantic-equivalence leg.
docVerdict :: Either Verdict a -> Verdict
docVerdict (Left verdict) = verdict
docVerdict (Right _) = Pass

report :: Bool -> String -> IO Bool
report False name = do
  hPutStrLn stderr ("MISMATCH " ++ name)
  pure True
report True name = do
  putStrLn ("PASS " ++ name)
  pure False

checkClass :: String -> String -> Verdict -> IO Bool
checkClass name want verdict = report (verdictClass verdict == want)
  (name ++ ": want " ++ want ++ " got " ++ show verdict)

checkNeedle :: String -> String -> String -> Verdict -> IO Bool
checkNeedle name want needle verdict =
  report (needleOk want needle verdict)
    (name ++ ": want " ++ want ++ "::~" ++ needle ++ " got " ++ show verdict)
  where
    needleOk "fail" sub (Fail message) = sub `isInfixOf` message
    needleOk "uncovered" sub (Uncovered message) = sub `isInfixOf` message
    needleOk "pass" _ Pass = True
    needleOk _ _ _ = False

checkCanonical :: (String, String, String, String) -> IO Bool
checkCanonical (name, want, needle, text) = do
  let verdict = CanonicalValidate.validateCanonical text
      fused = docVerdict (CanonicalValidate.validateCanonicalDoc text)
  badGate <- checkNeedle (name ++ "/gate") want needle verdict
  badFused <- checkClass (name ++ "/fused-agrees") (verdictClass verdict) fused
  pure (badGate || badFused)

checkSlices :: (String, String, String, String, String, String, String) -> IO Bool
checkSlices (name, text, wantDoc, wantComposed, wantBinders, wantScope, wantFree) =
  case parseJson text of
    Left err -> report False (name ++ ": bad fixture: " ++ err)
    Right val -> do
      results <- sequence
        [ checkClass (name ++ "/doc") wantDoc (Validate.validateDoc val)
        , checkClass (name ++ "/composed") wantComposed (Composer.validateComposed val)
        , checkClass (name ++ "/binders") wantBinders (BinderValidate.validateBinders val)
        , checkClass (name ++ "/scope") wantScope (ScopeValidate.validateScope val)
        , checkClass (name ++ "/free") wantFree (FreeValidate.validateFree val)
        ]
      pure (or results)

runChecks :: IO Bool
runChecks = do
  gate <- mapM checkCanonical canonicalVectors
  slices <- mapM checkSlices sliceVectors
  pure (or gate || or slices)

-- | Admission over real documents: only 'Pass' everywhere admits.
printFileVerdict :: FilePath -> IO Bool
printFileVerdict path = do
  content <- readFile path
  let gate = CanonicalValidate.validateCanonical content
  case parseJson content of
    Left err -> do
      putStrLn ("fail: " ++ path ++ " (json syntax: " ++ err ++ ")")
      pure True
    Right val -> do
      let verdicts =
            [ ("canonical", gate)
            , ("doc", Validate.validateDoc val)
            , ("composed", Composer.validateComposed val)
            , ("binders", BinderValidate.validateBinders val)
            , ("scope", ScopeValidate.validateScope val)
            , ("free", FreeValidate.validateFree val)
            ]
          bad = filter ((/= "pass") . verdictClass . snd) verdicts
      case bad of
        [] -> putStrLn ("pass: " ++ path) >> pure False
        ((stage, verdict) : _) -> do
          putStrLn ("fail @" ++ stage ++ ": " ++ path ++ " -> " ++ show verdict)
          pure True

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      bad <- runChecks
      if bad then exitFailure else pure ()
    files -> do
      results <- mapM printFileVerdict files
      if or results then exitFailure else pure ()
