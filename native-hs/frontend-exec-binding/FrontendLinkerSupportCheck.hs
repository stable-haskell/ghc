-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure controls added to the existing frontend-exec-binding check target.
-- Mirrors FrontendWrapperSupportCheck: fixture literals for the pinned ld
-- wrapper call sites (response-file creation/cleanup, PATH pin, the
-- paired rpath lines, response-link and bare fallback, response helper)
-- plus every refusal shape the recognizer enforces. These are not a
-- substitute for the retained installed qualification. No children are
-- launched.
module FrontendLinkerSupportCheck (linkerSupportChecks) where

import FrontendLinkerSupport (linkerSupportExecutables, linkerSupportFiles)
import FrontendWrapperSupport (maxWrapperBytes, supportPathBound)

root :: String -> FilePath
root name = "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-" ++ name

wrapper, linkerRoot, realLinker, coreRoot, mktemp, remove, realpath, expand :: FilePath
wrapper = root "ld-wrapper" ++ "/bin/ld"
linkerRoot = root "cctools-ld"
realLinker = linkerRoot ++ "/bin/ld"
coreRoot = root "coreutils"
mktemp = coreRoot ++ "/bin/mktemp"
remove = coreRoot ++ "/bin/rm"
realpath = coreRoot ++ "/bin/realpath"
expand = root "expand-response-params" ++ "/bin/expand-response-params"

roots :: [FilePath]
roots = map root ["ld-wrapper", "cctools-ld", "coreutils", "expand-response-params"]

pathPinLine, rpathCall, creation, cleanup, invocation, fallback, expansion :: String
pathPinLine = "    PATH=\"" ++ coreRoot ++ "/bin\""
rpathCall = "        if dir2=$(realpath -s \"$dir\"); then"
creation = "    responseFile=$(" ++ mktemp ++ " \"${TMPDIR:-/tmp}/ld-params.XXXXXX\")"
cleanup = "    trap '" ++ remove ++ " -f -- \"$responseFile\"' EXIT"
invocation = "    " ++ realLinker ++ " \"@$responseFile\""
fallback = "    " ++ realLinker ++ " \\"
expansion = "    readarray -d '' params < <(\"" ++ expand ++ "\" \"$@\")"

wrapperText, utilsText :: String
wrapperText = unlines ["#!/bound/bash", pathPinLine, rpathCall, rpathCall, creation, cleanup, invocation, fallback]
utilsText = unlines [expansion]

run :: [FilePath] -> FilePath -> String -> String -> Either String [FilePath]
run bound wrap body utils = linkerSupportExecutables bound wrap body utils

good :: String -> String -> Either String [FilePath]
good = run roots wrapper

refuses :: Either String a -> Bool
refuses (Left _) = True
refuses (Right _) = False

without :: String -> String
without selected = unlines (filter (/= selected) (lines wrapperText))

replaceLine :: String -> String -> String
replaceLine old new = unlines [if line == old then new else line | line <- lines wrapperText]

linkerSupportChecks :: [(String, Bool)]
linkerSupportChecks =
  [ ("linker regression: five literal support executables are retained",
      good wrapperText utilsText == Right [mktemp, remove, realpath, realLinker, expand])
  , ("linker support uses the existing immutable utils path",
      linkerSupportFiles roots wrapper == Right
        (wrapper, root "ld-wrapper" ++ "/nix-support/utils.bash"))
  , ("linker wrapper outside recorded store roots refuses",
      refuses (linkerSupportFiles roots "/workspace/bin/ld"))
  , ("linker metadata never guessed from a different basename",
      refuses (linkerSupportFiles roots (root "ld-wrapper" ++ "/bin/clang")))
  , ("missing immutable helper root refuses",
      refuses (run (filter (/= coreRoot) roots) wrapper wrapperText utilsText))
  , ("different coreutils creation and cleanup roots refuse",
      refuses (good (replaceLine cleanup
        ("trap '" ++ linkerRoot ++ "/bin/rm -f -- \"$responseFile\"' EXIT")) utilsText))
  , ("linker PATH pin outside the paired coreutils bin refuses",
      refuses (good (replaceLine pathPinLine
        ("    PATH=\"" ++ linkerRoot ++ "/bin\"")) utilsText))
  , ("cleanup shell suffix cannot widen an executable grant",
      refuses (good (replaceLine cleanup (cleanup ++ "; /workspace/other")) utilsText))
  , ("changed underlying linker fallback refuses",
      refuses (good (replaceLine fallback ("    " ++ mktemp ++ " \\")) utilsText))
  , ("response-link and fallback disagreement refuses",
      refuses (good (replaceLine fallback ("    " ++ coreRoot ++ "/bin/ld \\")) utilsText))
  , ("response-link naming a non-ld basename refuses",
      refuses (good (unlines ["#!/bound/bash", pathPinLine, rpathCall, rpathCall, creation, cleanup,
        "    " ++ mktemp ++ " \"@$responseFile\"",
        "    " ++ mktemp ++ " \\"]) utilsText))
  , ("missing response helper refuses", refuses (good wrapperText ""))
  , ("duplicate response helper refuses", refuses (good wrapperText (utilsText ++ utilsText)))
  , ("shell builtins with continuations never become grants",
      good (wrapperText ++ "    printf \"%q\\n\" \\\n") utilsText
        == Right [mktemp, remove, realpath, realLinker, expand])
  , ("unrelated literal store paths never become executable grants",
      good (wrapperText ++ "# " ++ root "other" ++ "/bin/other\n") utilsText
        == Right [mktemp, remove, realpath, realLinker, expand])
  , ("assignment, diagnostic, source, and read lines never become grants",
      good (wrapperText ++ unlines
        [ "linker=" ++ root "other" ++ "/bin/ld"
        , "echo " ++ root "other" ++ "/bin/ld"
        , "source " ++ root "ld-wrapper" ++ "/nix-support/utils.bash"
        , "x=$(< " ++ root "ld-wrapper" ++ "/nix-support/utils.bash)"
        , "PATH=\"$path_backup\""
        ]) utilsText
        == Right [mktemp, remove, realpath, realLinker, expand])
  , ("target alias in a recorded root is permitted for caller validation",
      supportPathBound roots (coreRoot ++ "/bin/coreutils"))
  , ("target outside recorded roots refuses",
      not (supportPathBound roots (root "unrecorded" ++ "/bin/coreutils")))
  , ("dot-dot target refuses", not (supportPathBound roots (coreRoot ++ "/bin/../bin/rm")))
  , ("shell syntax in target refuses", not (supportPathBound roots (coreRoot ++ "/bin/rm;other")))
  , ("exact wrapper text bound is accepted",
      good (wrapperText ++ replicate (maxWrapperBytes - length wrapperText) ' ') utilsText
        == Right [mktemp, remove, realpath, realLinker, expand])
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
          ("responseFile=$(" ++ path ++ " \"${TMPDIR:-/tmp}/ld-params.XXXXXX\")")) utilsText))
      | (label, path) <-
          [("relative", "bin/mktemp"), ("non-store", "/usr/bin/mktemp"),
           ("parent traversal", coreRoot ++ "/bin/../bin/mktemp"),
           ("NUL", mktemp ++ "\0"), ("quote", mktemp ++ "\""),
           ("wrong tool", remove)]]
  where
    sites = [("creation", creation), ("cleanup", cleanup),
             ("linker", invocation), ("fallback", fallback),
             ("path pin", pathPinLine), ("rpath realpath", rpathCall)]
