-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt github:stable-haskell/ghc stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- compiler/GHC/Iface/Recomp.hs lines 1156-1181
-- fwrite off stores FingerprintWithValue hash Nothing
-- | Compute the information needed for self-recompilation checking. This
-- information can be computed before the backend phase.
mkSelfRecomp :: HscEnv -> Module -> Fingerprint -> [Usage] -> IO IfaceSelfRecomp
mkSelfRecomp hsc_env this_mod src_hash usages = do
      let dflags = hsc_dflags hsc_env

      let dyn_flags_info = fingerprintDynFlags hsc_env this_mod putNameLiterally

      let opt_hash = fingerprintOptFlags dflags putNameLiterally

      let hpc_hash = fingerprintHpcFlags dflags putNameLiterally

      plugin_hash <- fingerprintPlugins (hsc_plugins hsc_env)

      let include_detailed_flags (flag_hash, flags) =
            if gopt Opt_WriteSelfRecompFlags dflags
              then FingerprintWithValue flag_hash (Just flags)
              else FingerprintWithValue flag_hash Nothing

      return (IfaceSelfRecomp
                { mi_sr_flag_hash = include_detailed_flags dyn_flags_info
                , mi_sr_hpc_hash = hpc_hash
                , mi_sr_opt_hash = opt_hash
                , mi_sr_plugin_hash = plugin_hash
                , mi_sr_src_hash = src_hash
                , mi_sr_usages = usages })
