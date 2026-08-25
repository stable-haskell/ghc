-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Driver/Session.hs lines 446-472
-- stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
opt_P                 :: DynFlags -> [String]
opt_P dflags = concatMap (wayOptP (targetPlatform dflags)) (ways dflags)
            ++ toolSettings_opt_P (toolSettings dflags)
opt_JSP               :: DynFlags -> [String]
opt_JSP dflags = concatMap (wayOptP (targetPlatform dflags)) (ways dflags)
            ++ toolSettings_opt_JSP (toolSettings dflags)
opt_CmmP              :: DynFlags -> [String]
opt_CmmP dflags = toolSettings_opt_CmmP $ toolSettings dflags

-- This function packages everything that's needed to fingerprint opt_P
-- flags. See Note [Repeated -optP hashing].
opt_P_signature       :: DynFlags -> ([String], Fingerprint)
opt_P_signature dflags =
  ( concatMap (wayOptP (targetPlatform dflags)) (ways dflags)
  , toolSettings_opt_P_fingerprint $ toolSettings dflags
  )
-- This function packages everything that's needed to fingerprint opt_P
-- flags. See Note [Repeated -optP hashing].
opt_JSP_signature     :: DynFlags -> ([String], Fingerprint)
opt_JSP_signature dflags =
  ( concatMap (wayOptP (targetPlatform dflags)) (ways dflags)
  , toolSettings_opt_JSP_fingerprint $ toolSettings dflags
  )
-- This function packages everything that's needed to fingerprint opt_CmmP
-- flags. See Note [Repeated -optP hashing].
opt_CmmP_signature     :: DynFlags -> Fingerprint
opt_CmmP_signature = toolSettings_opt_CmmP_fingerprint . toolSettings
