{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Lane1 SCOPE-PTRREQ adjacent control: direct monomorphic primop
-- application (no alias, no saturation let). Mirrors the in-snapshot
-- control PtrEq bindings[8] (sameByteArray#, 0 findings): a single
-- eta pair used in its own scope. Must export AND validate clean
-- under the same flags/toolchain as the repro.
module ControlSameBA (sameBA) where

import GHC.Exts (ByteArray#, Int#, sameByteArray#)

sameBA :: ByteArray# -> ByteArray# -> Int#
sameBA x y = sameByteArray# x y
