-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
-- | errorBelch2 acceptance: @withCAString@-encoded caller.
--
-- Mirrors the observed @GHC.Internal.TopHandler.errorBelch@ (@pinned GHC
-- 9.14 rev @2c2ebfa8a18a017f023d3681efc98e6731281abd@,
-- @TopHandler.hs:218-226@):
--
-- > errorBelch msg =
-- >     withCAString "%s" $ \fmt ->
-- >       withCAString msg $ \msg' ->
-- >           c_errorBelch fmt msg'
--
-- 'withCAString' performs no encoding: each 'Char' is truncated to its
-- low 8 bits ('castCharToCChar', @String.hs@, "NOTE: These routines don't
-- handle conversions!"). The non-ASCII row therefore pins truncation
-- bytes, not UTF-8 (see @README.md@). Each 'belch' call is followed by a
-- stdout continuation marker proving return-without-exit.
module Main (main) where

import Foreign.C.String (CString, withCAString)

-- | The real import shape (@PrelIOUtils.c:12@ defines @errorBelch2@ in
-- ghc-internal's cbits, declared at @HsBase.h:561@; plain @ccall@ needs
-- no include path under the native code generator).
foreign import ccall unsafe "HsBase.h errorBelch2"
  c_errorBelch2 :: CString -> CString -> IO ()

belch :: String -> IO ()
belch msg =
  withCAString "%s" $ \cfmt ->
    withCAString msg $ \cmsg ->
      c_errorBelch2 cfmt cmsg

main :: IO ()
main = do
  belch "plain message"
  putStrLn "MARKER-plain"
  belch "100% literal %s %d %n %% {braces}"
  putStrLn "MARKER-percent"
  -- U+00E9 -> 0xE9, U+00EF -> 0xEF, U+2713 -> 0x13 (low 8 bits each).
  belch "caf\xe9 na\xefve \x2713"
  putStrLn "MARKER-nonascii"
  -- Embedded NUL is outside withCAString's documented contract ("may /not/
  -- contain any NUL characters"); de-facto C truncation pins "ab" here.
  belch "ab\0cd"
  putStrLn "MARKER-nul"
  -- The native hook appends one LF unconditionally, so this emits two.
  belch "already terminated\n"
  putStrLn "MARKER-lf"
