-- SPDX-License-Identifier: Apache-2.0
-- Excerpt: stable-haskell/ghc 2c2ebfa8 ghc/GHC/Driver/Session/Mode.hs
-- Parsed before DynFlags. Leftovers then go to partition_args.

defFlag "c"            (PassFlag (... stopBeforeMode NoStop ... -no-link))
defFlag "-make"        (PassFlag (setMode doMakeMode))
-- -c/--make together mean --make -no-link
defFlag "unit"         (SepArg ...)
defFlag "e"            (SepArg ...)
defFlag "-frontend"    (SepArg ...)
defFlag "-show-iface"  (HasArg ...)
-- -x is NOT a mode/dyn flag; it survives as a leftover for partition_args.
