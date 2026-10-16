-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
-- | errorBelch2 acceptance: @withCString@-encoded caller.
--
-- Mirrors the observed uncaught-exception report leg in
-- @GHC.Internal.Conc.Sync@ (pinned GHC 9.14 rev
-- @2c2ebfa8a18a017f023d3681efc98e6731281abd@, @Sync.hs:959-963@):
--
-- > withCString "%s" $ \cfmt ->
-- >  withCString msg $ \cmsg ->
-- >    errorBelch cfmt cmsg
--
-- 'withCString' encodes with the locale ('getForeignEncoding'), so the
-- non-ASCII row is locale-pinned (@LC_ALL=C.UTF-8@, see @README.md@).
-- Each 'belch' call is followed by a stdout continuation marker proving
-- return-without-exit.
module Main (main) where

import Foreign.C.String (CString, withCString)

-- | The real import shape (@PrelIOUtils.c:12@ defines @errorBelch2@ in
-- ghc-internal's cbits, declared at @HsBase.h:561@; plain @ccall@ needs
-- no include path under the native code generator).
foreign import ccall unsafe "HsBase.h errorBelch2"
  c_errorBelch2 :: CString -> CString -> IO ()

belch :: String -> IO ()
belch msg =
  withCString "%s" $ \cfmt ->
    withCString msg $ \cmsg ->
      c_errorBelch2 cfmt cmsg

main :: IO ()
main = do
  belch "plain message"
  putStrLn "MARKER-plain"
  belch "100% literal %s %d %n %% {braces}"
  putStrLn "MARKER-percent"
  -- U+00E9, U+00EF, U+2713: locale-encoded (UTF-8 under LC_ALL=C.UTF-8).
  belch "caf\xe9 na\xefve \x2713"
  putStrLn "MARKER-nonascii"
  -- Embedded NUL is outside withCString's documented contract ("may /not/
  -- contain any NUL characters"); de-facto C truncation pins "ab" here.
  belch "ab\0cd"
  putStrLn "MARKER-nul"
  -- The native hook appends one LF unconditionally, so this emits two.
  belch "already terminated\n"
  putStrLn "MARKER-lf"
