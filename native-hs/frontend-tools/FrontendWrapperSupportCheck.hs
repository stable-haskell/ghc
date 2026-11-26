-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure controls added to the existing frontend-exec-binding check target.
-- These are not a substitute for the retained failed installed-Hello run or
-- subsequent real sandbox/compiler qualification. No children are launched.
module FrontendWrapperSupportCheck (wrapperSupportChecks) where

import FrontendWrapperSupport
  ( maxWrapperBytes, supportPathBound, wrapperSupportExecutables, wrapperSupportFiles )

root :: String -> FilePath
root name = "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-" ++ name

wrapper, compilerRoot, compiler, coreRoot, mktemp, remove, expand :: FilePath
wrapper = root "clang-wrapper" ++ "/bin/clang"
compilerRoot = root "clang"
compiler = compilerRoot ++ "/bin/clang"
coreRoot = root "coreutils"
mktemp = coreRoot ++ "/bin/mktemp"
remove = coreRoot ++ "/bin/rm"
expand = root "expand-response-params" ++ "/bin/expand-response-params"

roots :: [FilePath]
roots = map root ["clang-wrapper", "clang", "coreutils", "expand-response-params"]

creation, cleanup, invocation, fallback, expansion :: String
creation = "    responseFile=$(" ++ mktemp ++ " \"${TMPDIR:-/tmp}/cc-params.XXXXXX\")"
cleanup = "    trap '" ++ remove ++ " -f -- \"$responseFile\"' EXIT"
invocation = "    " ++ compiler ++ " \"@$responseFile\""
fallback = "    exec " ++ compiler ++ " \\"
expansion = "    readarray -d '' params < <(\"" ++ expand ++ "\" \"$@\")"

wrapperText, utilsText :: String
wrapperText = unlines ["#!/bound/bash", creation, cleanup, invocation, fallback]
utilsText = unlines [expansion]

run :: [FilePath] -> String -> String -> String -> Either String [FilePath]
run bound orig body utils = wrapperSupportExecutables bound wrapper orig body utils

good :: String -> String -> Either String [FilePath]
good = run roots (compilerRoot ++ "\n")

refuses :: Either String a -> Bool
refuses (Left _) = True
refuses (Right _) = False

without :: String -> String
without selected = unlines (filter (/= selected) (lines wrapperText))

replaceLine :: String -> String -> String
replaceLine old new = unlines [if line == old then new else line | line <- lines wrapperText]

wrapperSupportChecks :: [(String, Bool)]
wrapperSupportChecks =
  [ ("wrapper regression: four literal support executables are retained",
      good wrapperText utilsText == Right [mktemp, remove, compiler, expand])
  , ("wrapper support uses existing immutable metadata paths",
      wrapperSupportFiles roots wrapper == Right
        (root "clang-wrapper" ++ "/nix-support/orig-cc",
         root "clang-wrapper" ++ "/nix-support/utils.bash"))
  , ("wrapper invocation outside recorded store roots refuses",
      refuses (wrapperSupportFiles roots "/workspace/bin/clang"))
  , ("wrapper metadata never guessed from a different basename",
      refuses (wrapperSupportFiles roots (root "clang-wrapper" ++ "/bin/cc")))
  , ("orig-cc without a final newline is valid",
      run roots compilerRoot wrapperText utilsText == Right [mktemp, remove, compiler, expand])
  , ("empty orig-cc refuses", refuses (run roots "" wrapperText utilsText))
  , ("multiple orig-cc lines refuse",
      refuses (run roots (compilerRoot ++ "\n\n") wrapperText utilsText))
  , ("orig-cc cannot name a subdirectory of a trusted root",
      refuses (run roots (compilerRoot ++ "/subdir\n") wrapperText utilsText))
  , ("orig-cc mismatch refuses",
      refuses (run roots (coreRoot ++ "\n") wrapperText utilsText))
  , ("missing immutable helper root refuses",
      refuses (run (filter (/= coreRoot) roots) compilerRoot wrapperText utilsText))
  , ("different coreutils creation and cleanup roots refuse",
      refuses (good (replaceLine cleanup
        ("trap '" ++ root "clang" ++ "/bin/rm -f -- \"$responseFile\"' EXIT")) utilsText))
  , ("cleanup shell suffix cannot widen an executable grant",
      refuses (good (replaceLine cleanup (cleanup ++ "; /workspace/other")) utilsText))
  , ("changed underlying compiler fallback refuses",
      refuses (good (replaceLine fallback ("exec " ++ mktemp ++ " \\")) utilsText))
  , ("missing response helper refuses", refuses (good wrapperText ""))
  , ("duplicate response helper refuses", refuses (good wrapperText (utilsText ++ utilsText)))
  , ("unrelated literal store paths never become executable grants",
      good (wrapperText ++ "# " ++ root "other" ++ "/bin/other\n") utilsText
        == Right [mktemp, remove, compiler, expand])
  , ("target alias in a recorded root is permitted for caller validation",
      supportPathBound roots (coreRoot ++ "/bin/coreutils"))
  , ("target outside recorded roots refuses",
      not (supportPathBound roots (root "unrecorded" ++ "/bin/coreutils")))
  , ("dot-dot target refuses", not (supportPathBound roots (coreRoot ++ "/bin/../bin/rm")))
  , ("shell syntax in target refuses", not (supportPathBound roots (coreRoot ++ "/bin/rm;other")))
  , ("exact wrapper text bound is accepted",
      good (wrapperText ++ replicate (maxWrapperBytes - length wrapperText) ' ') utilsText
        == Right [mktemp, remove, compiler, expand])
  , ("one byte above wrapper text bound refuses",
      refuses (good (wrapperText ++ replicate (maxWrapperBytes + 1 - length wrapperText) ' ') utilsText))
  , ("one byte above utils text bound refuses",
      refuses (good wrapperText (utilsText ++ replicate (maxWrapperBytes + 1 - length utilsText) ' ')))
  ]
  ++ [("missing " ++ label ++ " call refuses", refuses (good (without line) utilsText))
      | (label, line) <- sites]
  ++ [("duplicate " ++ label ++ " call refuses", refuses (good (wrapperText ++ line ++ "\n") utilsText))
      | (label, line) <- sites]
  ++ [("bad support path refuses: " ++ label,
        refuses (good (replaceLine creation
          ("responseFile=$(" ++ path ++ " \"${TMPDIR:-/tmp}/cc-params.XXXXXX\")")) utilsText))
      | (label, path) <-
          [("relative", "bin/mktemp"), ("non-store", "/usr/bin/mktemp"),
           ("parent traversal", coreRoot ++ "/bin/../bin/mktemp"),
           ("NUL", mktemp ++ "\0"), ("quote", mktemp ++ "\""),
           ("wrong tool", remove)]]
  where
    sites = [("creation", creation), ("cleanup", cleanup),
             ("compiler", invocation), ("fallback", fallback)]
