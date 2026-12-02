-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused pure regressions for the assembler exec-chain policy: the
-- pinned tool name, the depth bound, and every chain-step shape the
-- caller loop depends on (binary terminus, direct and env payloads,
-- and each malformed-line refusal). No IO, no tools, no filesystem.
--
-- SOURCE ONLY, UNRUN. The observed pinned wrapper spelling
-- (@#! /nix/store/.../bin/bash@, space after the bang) is covered as
-- an exact-shape row; the caller IO that observes real heads and
-- resolves the chain stays with SourceToJar and its admitted build.
module Main (main) where

import FrontendExecBinding
  ( ChainStep (..)
  , assemblerName
  , chainStep
  , linkerMergeName
  , maxChainDepth
  )
import System.Exit (exitFailure)
import FrontendLinkerSupportCheck (linkerSupportChecks)
import FrontendWrapperSupportCheck (wrapperSupportChecks)

check :: String -> Bool -> IO Int
check label passed = do
  putStrLn ((if passed then "PASS " else "FAIL ") ++ label)
  pure (if passed then 0 else 1)

isRefusal :: Either String ChainStep -> Bool
isRefusal outcome = case outcome of
  Left _ -> True
  Right _ -> False

main :: IO ()
main = do
  failures <- sequence
    [ check "pinned assembler name is clang"
        (assemblerName == "clang")
    , check "pinned linker merge name is ld"
        (linkerMergeName == "ld")
    , check "chain depth bound is tool plus three interpreters"
        (maxChainDepth == 4)
    , check "binary bytes without a bang line terminate the chain"
        (chainStep "\127ELF\2\1\1\0binary-bytes" == Right ChainBinary)
    , check "empty head terminates the chain"
        (chainStep "" == Right ChainBinary)
    , check "a bang line after the first line is not consulted"
        (chainStep "not-a-script\n#!/bin/sh\n" == Right ChainBinary)
    , check "observed wrapper spelling with a space terminates at store bash"
        (chainStep "#! /nix/store/szpwxfkbnw35ayiav64w8vxipsf6viwl-bash-5.3p15/bin/bash\nset -eu\n"
          == Right (ChainNext "/nix/store/szpwxfkbnw35ayiav64w8vxipsf6viwl-bash-5.3p15/bin/bash"))
    , check "direct interpreter without a trailing newline resolves"
        (chainStep "#!/bin/sh" == Right (ChainNext "/bin/sh"))
    , check "env with an absolute payload returns the payload"
        (chainStep "#!/usr/bin/env /abs/tool --flag\n" == Right (ChainEnvPayload "/abs/tool"))
    , check "env with a relative payload returns the payload for first-hit resolution"
        (chainStep "#!/usr/bin/env clang\n" == Right (ChainEnvPayload "clang"))
    , check "bare bang without a line refuses"
        (isRefusal (chainStep "#!"))
    , check "empty bang line refuses"
        (isRefusal (chainStep "#!\n"))
    , check "relative interpreter refuses"
        (isRefusal (chainStep "#!relative/interp\n"))
    , check "env without a payload refuses"
        (isRefusal (chainStep "#!/usr/bin/env\n"))
    , check "CRLF carriage does not become part of the interpreter"
        (chainStep "#!/bin/sh\r\n" == Right (ChainNext "/bin/sh"))
    ]
  supportFailures <- mapM (uncurry check) (wrapperSupportChecks ++ linkerSupportChecks)
  if sum (failures ++ supportFailures) == 0 then pure () else exitFailure
