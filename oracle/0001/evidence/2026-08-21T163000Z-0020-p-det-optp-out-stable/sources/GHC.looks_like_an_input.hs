-- SPDX-License-Identifier: Apache-2.0
-- Excerpt: stable-haskell/ghc 2c2ebfa8 compiler/GHC.hs
-- partition_args / looks_like_an_input / guessTargetId (command-line
-- leftovers after parseDynamicFlags / parseModeFlags).

partition_args ("-x":suff:args) srcs objs
  | "none" <- suff      = partition_args args srcs objs
  | StopLn <- phase     = partition_args args srcs (slurp ++ objs)
  | otherwise           = partition_args rest (these_srcs ++ srcs) objs

looks_like_an_input m =  isSourceFilename m
                      || looksLikeModuleName m
                      || "-" `isPrefixOf` m
                      || not (hasExtension m)

guessTargetId str
   | isHaskellSrcFilename file = TargetFile file
   | doesFileExist (file <.> "hs")  = TargetFile (file <.> "hs")
   | doesFileExist (file <.> "lhs") = TargetFile (file <.> "lhs")
   | looksLikeModuleName file = TargetModule file
   | otherwise = error "not a module name or a source file"
