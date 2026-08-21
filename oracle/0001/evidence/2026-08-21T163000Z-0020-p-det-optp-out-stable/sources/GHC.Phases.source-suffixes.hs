-- SPDX-License-Identifier: Apache-2.0
-- Excerpt: stable-haskell/ghc 2c2ebfa8 compiler/GHC/Driver/Phases.hs

haskellish_src_suffixes      = haskellish_user_src_suffixes ++
                               [ "hspp", "hscpp" ]
haskellish_suffixes          = haskellish_src_suffixes ++
                               [ "hc", "cmm", "cmmcpp" ]
cish_suffixes                = [ "c", "cpp", "C", "cc", "cxx", "s", "S", "ll", "bc", "lm_s", "m", "M", "mm" ]
js_suffixes                  = [ "js" ]
haskellish_user_src_suffixes =
  haskellish_sig_suffixes ++ haskellish_boot_suffixes ++ [ "hs", "lhs" ]
haskellish_boot_suffixes     = [ "hs-boot", "lhs-boot" ]
haskellish_sig_suffixes      = [ "hsig", "lhsig" ]
backpackish_suffixes         = [ "bkp" ]

isSourceFilename f = isSourceSuffix (drop 1 $ takeExtension f)
isSourceSuffix suff  = isHaskellishSuffix suff
                    || isCishSuffix suff
                    || isJsSuffix suff
                    || isBackpackishSuffix suff
