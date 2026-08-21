-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt github:stable-haskell/ghc stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- compiler/GHC/Iface/Recomp/Types.hs lines 104-139
-- Self-Recomp ppr; UsagePackageModule/UsageHomeModule hashes
instance Outputable IfaceSelfRecomp where
  ppr (IfaceSelfRecomp{mi_sr_src_hash, mi_sr_usages, mi_sr_flag_hash, mi_sr_opt_hash, mi_sr_hpc_hash, mi_sr_plugin_hash})
    = vcat [text "Self-Recomp"
            , nest 2 (vcat [ text "src hash:" <+> ppr mi_sr_src_hash
                           , text "flags:" <+> pprFingerprintWithValue missingExtraFlagInfo (fmap pprIfaceDynFlags mi_sr_flag_hash)
                           , text "opt hash:" <+> ppr mi_sr_opt_hash
                           , text "hpc hash:" <+> ppr mi_sr_hpc_hash
                           , text "plugin hash:" <+> ppr mi_sr_plugin_hash
                           , text "usages:" <+> ppr (map pprUsage mi_sr_usages)
                           ])]

instance NFData IfaceSelfRecomp where
  rnf (IfaceSelfRecomp src_hash usages flag_hash opt_hash hpc_hash plugin_hash)
    = rnf src_hash `seq` rnf usages `seq` rnf flag_hash `seq` rnf opt_hash `seq` rnf hpc_hash `seq` rnf plugin_hash `seq` ()

pprFingerprintWithValue :: SDoc -> FingerprintWithValue SDoc -> SDoc
pprFingerprintWithValue missingInfo (FingerprintWithValue fp mflags)
  = vcat $
    [ text "fingerprint:" <+> (ppr fp)
    ]
    ++ case mflags of
        Nothing -> [missingInfo]
        Just doc -> [doc]

pprUsage :: Usage -> SDoc
pprUsage UsagePackageModule{ usg_mod = mod, usg_mod_hash = hash, usg_safe = safe }
  = pprUsageImport mod hash safe
pprUsage UsageHomeModule{ usg_unit_id = unit_id, usg_mod_name = mod_name
                              , usg_mod_hash = hash, usg_safe = safe
                              , usg_exports = exports, usg_entities = entities }
  = pprUsageImport (mkModule unit_id mod_name) hash safe $$
    nest 2 (
        maybe empty (\v -> text "exports: " <> ppr v) exports $$
        vcat [ ppr n <+> ppr v | (n,v) <- entities ]
        )
pprUsage usage@UsageFile{}
