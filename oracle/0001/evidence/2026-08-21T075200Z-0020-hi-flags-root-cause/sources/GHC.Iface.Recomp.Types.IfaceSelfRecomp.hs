-- excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Iface/Recomp/Types.hs lines 60-127
-- IfaceSelfRecomp mi_sr_flag_hash FingerprintWithValue
-- | The information for a module which is only used when deciding whether to recompile
-- itself.
--
-- See Note [Self recompilation information in interface files]
data IfaceSelfRecomp =
    IfaceSelfRecomp { mi_sr_src_hash :: !Fingerprint
                       -- ^ Hash of the .hs source, used for recompilation checking.
                       , mi_sr_usages   :: [Usage]
                       -- ^ Usages; kept sorted so that it's easy to decide
                       -- whether to write a new iface file (changing usages
                       -- doesn't affect the hash of this module)
                       -- NOT STRICT!  we read this field lazily from the interface file
                       -- It is *only* consulted by the recompilation checker

                       , mi_sr_flag_hash :: !(FingerprintWithValue IfaceDynFlags)
                       -- ^ Hash of the important flags used when compiling the module, excluding
                       -- optimisation flags
                       , mi_sr_opt_hash :: !Fingerprint
                       -- ^ Hash of optimisation flags
                       , mi_sr_hpc_hash :: !Fingerprint
                       -- ^ Hash of hpc flags
                       , mi_sr_plugin_hash :: !Fingerprint
                       -- ^ Hash of plugins
                       }


instance Binary IfaceSelfRecomp where
  put_ bh (IfaceSelfRecomp{mi_sr_src_hash, mi_sr_usages, mi_sr_flag_hash, mi_sr_opt_hash, mi_sr_hpc_hash, mi_sr_plugin_hash}) = do
    put_ bh mi_sr_src_hash
    lazyPut bh mi_sr_usages
    put_ bh mi_sr_flag_hash
    put_ bh mi_sr_opt_hash
    put_ bh mi_sr_hpc_hash
    put_ bh mi_sr_plugin_hash

  get bh = do
    src_hash    <- get bh
    usages      <- lazyGet bh
    flag_hash   <- get bh
    opt_hash    <- get bh
    hpc_hash    <- get bh
    plugin_hash <- get bh
    return $ IfaceSelfRecomp { mi_sr_src_hash = src_hash, mi_sr_usages = usages, mi_sr_flag_hash = flag_hash, mi_sr_opt_hash = opt_hash, mi_sr_hpc_hash = hpc_hash, mi_sr_plugin_hash = plugin_hash }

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

