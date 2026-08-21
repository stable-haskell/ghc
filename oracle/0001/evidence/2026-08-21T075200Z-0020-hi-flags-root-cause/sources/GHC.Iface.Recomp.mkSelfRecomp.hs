-- excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Iface/Recomp.hs lines 533-1182
-- checkFlagHash + mkSelfRecomp Opt_WriteSelfRecompFlags
-- | Check the flags haven't changed
checkFlagHash :: HscEnv -> Module -> IfaceSelfRecomp -> IO RecompileRequired
checkFlagHash hsc_env iface_mod self_recomp = do
    let logger   = hsc_logger hsc_env
    let FingerprintWithValue old_fp old_flags = mi_sr_flag_hash self_recomp
    let (new_fp, new_flags) = fingerprintDynFlags hsc_env iface_mod putNameLiterally
    if old_fp == new_fp
      then up_to_date logger (text "Module flags unchanged")
      else do
        -- Do not perform this computation unless -ddump-hi-diffs is on
        let diffs = case old_flags of
                      Nothing -> pure [missingExtraFlagInfo]
                      Just old_flags -> checkIfaceFlags old_flags new_flags
        out_of_date logger FlagsChanged (fmap vcat diffs)


checkIfaceFlags :: IfaceDynFlags -> IfaceDynFlags -> IO [SDoc]
checkIfaceFlags (IfaceDynFlags a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14)
                (IfaceDynFlags b1 b2 b3 b4 b5 b6 b7 b8 b9 b10 b11 b12 b13 b14) =
  flip execStateT [] $ do
    check_one "main is" (ppr . fmap (fmap (text @SDoc))) a1 b1
    check_one_simple "safemode" a2 b2
    check_one_simple "lang"  a3 b3
    check_one_simple "exts" a4 b4
    check_one_simple "cpp option" a5 b5
    check_one_simple "js option" a6 b6
    check_one_simple "cmm option" a7 b7
    check_one "paths" (ppr . map (text @SDoc)) a8 b8
    check_one_simple "prof" a9 b9
    check_one_simple "ticky" a10 b10
    check_one_simple "codegen" a11 b11
    check_one_simple "fat iface" a12 b12
    check_one_simple "debug level" a13 b13
    check_one_simple "caller cc filter" a14 b14
  where
    diffSimple p a b = vcat [text "before:" <+> p a
                           , text "after:" <+> p b ]

    check_one_simple s a b = check_one s ppr a b

    check_one s p a b = do
      let a' = computeFingerprint putNameLiterally a
      let b' = computeFingerprint putNameLiterally b
      if a' == b' then pure () else modify (([ text s <+> text "flags changed"] ++ [diffSimple p a b]) ++)

-- | Check the optimisation flags haven't changed
checkOptimHash :: HscEnv -> IfaceSelfRecomp -> IO RecompileRequired
checkOptimHash hsc_env iface = do
    let logger   = hsc_logger hsc_env
    let old_hash = mi_sr_opt_hash iface
    let !new_hash = fingerprintOptFlags (hsc_dflags hsc_env)
                                               putNameLiterally
    if | old_hash == new_hash
         -> up_to_date logger (text "Optimisation flags unchanged")
       | gopt Opt_IgnoreOptimChanges (hsc_dflags hsc_env)
         -> up_to_date logger (text "Optimisation flags changed; ignoring")
       | otherwise
         -> out_of_date_hash logger OptimFlagsChanged
                     (text "  Optimisation flags have changed")
                     old_hash new_hash

-- | Check the HPC flags haven't changed
checkHpcHash :: HscEnv -> IfaceSelfRecomp -> IO RecompileRequired
checkHpcHash hsc_env self_recomp = do
    let logger   = hsc_logger hsc_env
    let old_hash = mi_sr_hpc_hash self_recomp
    let !new_hash = fingerprintHpcFlags (hsc_dflags hsc_env)
                                               putNameLiterally
    if | old_hash == new_hash
         -> up_to_date logger (text "HPC flags unchanged")
       | gopt Opt_IgnoreHpcChanges (hsc_dflags hsc_env)
         -> up_to_date logger (text "HPC flags changed; ignoring")
       | otherwise
         -> out_of_date_hash logger HpcFlagsChanged
                     (text "  HPC flags have changed")
                     old_hash new_hash

-- Check that the set of signatures we are merging in match.
-- If the -unit-id flags change, this can change too.
checkMergedSignatures :: HscEnv -> ModSummary -> IfaceSelfRecomp -> IO RecompileRequired
checkMergedSignatures hsc_env mod_summary self_recomp = do
    let logger     = hsc_logger hsc_env
    let unit_state = hsc_units hsc_env
    let old_merged = sort [ mod | UsageMergedRequirement{ usg_mod = mod } <- mi_sr_usages self_recomp ]
        new_merged = case lookupUniqMap (requirementContext unit_state)
                          (ms_mod_name mod_summary) of
                        Nothing -> []
                        Just r -> sort $ map (instModuleToModule unit_state) r
    if old_merged == new_merged
        then up_to_date logger (text "signatures to merge in unchanged" $$ ppr new_merged)
        else return $ needsRecompileBecause SigsMergeChanged

-- If the direct imports of this module are resolved to targets that
-- are not among the dependencies of the previous interface file,
-- then we definitely need to recompile.  This catches cases like
--   - an exposed package has been upgraded
--   - we are compiling with different package flags
--   - a home module that was shadowing a package module has been removed
--   - a new home module has been added that shadows a package module
-- See bug #1372.
--
-- Returns (RecompBecause <reason>) if recompilation is required.
checkDependencies :: HscEnv -> ModSummary -> ModIface -> IfG RecompileRequired
checkDependencies hsc_env summary iface
 = do
    res_normal <- classify_import (findImportedModule hsc_env)
                                  ([(st, p, m) | (st, p, m) <- (ms_textual_imps summary)]
                                  ++
                                  [(NormalLevel, NoPkgQual, m) | m <- ms_srcimps summary ])
    res_plugin <- classify_import (\mod _ -> findPluginModule hsc_env mod)
                    [(st, p, m) | (st, p, m) <- (ms_plugin_imps summary) ]
    case sequence (res_normal ++ res_plugin) of
      Left recomp -> return $ NeedsRecompile recomp
      Right es -> do
        let (hs, ps) = partitionEithers es
        liftIO $
          check_mods (sort hs) prev_dep_mods
          `recompThen`
            let allPkgDeps = sortBy (comparing snd) $ nubOrdOn snd ps
            in check_packages allPkgDeps prev_dep_pkgs
 where

   classify_import :: (ModuleName -> t -> IO FindResult)
                      -> [(ImportLevel, t, GenLocated l ModuleName)]
                    -> IfG
                       [Either
                          CompileReason (Either (ImportLevel, UnitId, ModuleName) (FastString, (ImportLevel, UnitId)))]
   classify_import find_import imports =
    liftIO $ traverse (\(st, mb_pkg, L _ mod) ->
           let reason = ModuleChanged mod
           in classify st reason <$> find_import mod mb_pkg)
           imports
   logger        = hsc_logger hsc_env
   all_home_units = hsc_all_home_unit_ids hsc_env
   prev_dep_mods = map (\(IfaceImportLevel s,u, a) -> (s, u, gwib_mod a)) $ Set.toAscList $ dep_direct_mods (mi_deps iface)
   prev_dep_pkgs = Set.toAscList (Set.union (Set.map (first tcImportLevel) (dep_direct_pkgs (mi_deps iface)))
                                            (Set.map ((SpliceLevel),) (dep_plugin_pkgs (mi_deps iface))))

   classify st _ (Found _ mod)
    | (toUnitId $ moduleUnit mod) `elem` all_home_units = Right (Left ((st, toUnitId $ moduleUnit mod, moduleName mod)))
    | otherwise = Right (Right (moduleNameFS (moduleName mod), (st, toUnitId $ moduleUnit mod)))
   classify _ reason _ = Left (RecompBecause reason)

   check_mods :: [(ImportLevel, UnitId, ModuleName)] -> [(ImportLevel, UnitId, ModuleName)] -> IO RecompileRequired
   check_mods [] [] = return UpToDate
   check_mods [] (old:_) = do
     -- This case can happen when a module is change from HPT to package import
     trace_hi_diffs logger $
      text "module no longer" <+> quotes (ppr old) <+>
        text "in dependencies"

     return $ needsRecompileBecause $ ModuleRemoved old
   check_mods (new:news) olds
    | Just (old, olds') <- uncons olds
    , new == old = check_mods (dropWhile (== new) news) olds'
    | otherwise = do
        trace_hi_diffs logger $
           text "imported module " <> quotes (ppr new) <>
           text " not among previous dependencies"
        return $ needsRecompileBecause $ ModuleAdded new

   check_packages :: [(FastString, (ImportLevel, UnitId))] -> [(ImportLevel, UnitId)] -> IO RecompileRequired
   check_packages [] [] = return UpToDate
   check_packages [] (old:_) = do
     trace_hi_diffs logger $
      text "package " <> quotes (ppr old) <>
        text "no longer in dependencies"
     return $ needsRecompileBecause $ UnitDepRemoved old
   check_packages ((new_name, (new_unit)):news) olds
    | Just (old, olds') <- uncons olds
    , new_unit == old = check_packages (dropWhile ((== new_unit) . snd) news) olds'
    | otherwise = do
        trace_hi_diffs logger $
         text "imported package" <+> ftext new_name <+> ppr new_unit <+>
           text "not among previous dependencies"
        return $ needsRecompileBecause $ ModulePackageChanged new_name


needInterface :: Module -> (ModIface -> IO RecompileRequired)
             -> IfG RecompileRequired
needInterface mod continue
  = do
      mb_recomp <- tryGetModIface
        "need version info for"
        mod
      case mb_recomp of
        Nothing -> return $ NeedsRecompile MustCompile
        Just iface -> liftIO $ continue iface

tryGetModIface :: String -> Module -> IfG (Maybe ModIface)
tryGetModIface doc_msg mod
  = do  -- Load the imported interface if possible
    logger <- getLogger
    let doc_str = sep [text doc_msg, ppr mod]
    liftIO $ trace_hi_diffs logger (text "Checking interface for module" <+> ppr mod <+> ppr (moduleUnit mod))

    mb_iface <- loadInterface doc_str mod ImportBySystem
        -- Load the interface, but don't complain on failure;
        -- Instead, get an Either back which we can test

    case mb_iface of
      Failed _ -> do
        liftIO $ trace_hi_diffs logger (sep [text "Couldn't load interface for module", ppr mod])
        return Nothing
                  -- Couldn't find or parse a module mentioned in the
                  -- old interface file.  Don't complain: it might
                  -- just be that the current module doesn't need that
                  -- import and it's been deleted
      Succeeded iface -> pure $ Just iface

-- | Given the usage information extracted from the old
-- M.hi file for the module being compiled, figure out
-- whether M needs to be recompiled.
checkModUsage :: FinderCache -> Usage -> IfG RecompileRequired
checkModUsage _ UsagePackageModule{
                                usg_mod = mod,
                                usg_mod_hash = old_mod_hash } = do
  logger <- getLogger
  needInterface mod $ \iface -> do
    let reason = ModuleChanged (moduleName mod)
    checkModuleFingerprint logger reason old_mod_hash (mi_mod_hash iface)
        -- We only track the ABI hash of package modules, rather than
        -- individual entity usages, so if the ABI hash changes we must
        -- recompile.  This is safe but may entail more recompilation when
        -- a dependent package has changed.

checkModUsage _ UsageMergedRequirement{ usg_mod = mod, usg_mod_hash = old_mod_hash } = do
  logger <- getLogger
  needInterface mod $ \iface -> do
    let reason = ModuleChangedRaw (moduleName mod)
    checkModuleFingerprint logger reason old_mod_hash (mi_mod_hash iface)
checkModUsage _  UsageHomeModuleInterface{ usg_mod_name = mod_name
                                                 , usg_unit_id = uid
                                                 , usg_iface_hash = old_mod_hash } = do
  let mod = mkModule (RealUnit (Definite uid)) mod_name
  logger <- getLogger
  needInterface mod $ \iface -> do
    let reason = ModuleChangedIface mod_name
    checkIfaceFingerprint logger reason old_mod_hash (mi_iface_hash iface)

checkModUsage _ UsageHomeModule{
                                usg_mod_name = mod_name,
                                usg_unit_id  = uid,
                                usg_mod_hash = old_mod_hash,
                                usg_exports  = maybe_imported_exports,
                                usg_entities = old_decl_hash }
  = do
    let mod = mkModule (RealUnit (Definite uid)) mod_name
    logger <- getLogger
    needInterface mod $ \iface -> do
     let
         new_mod_hash    = mi_mod_hash iface
         new_decl_hash   = mi_hash_fn  iface
         reason = ModuleChanged (moduleName mod)

     liftIO $ do
           -- CHECK MODULE
       recompile <- checkModuleFingerprint logger reason old_mod_hash new_mod_hash
       if not (recompileRequired recompile)
         then return UpToDate
         else checkList
           [ -- CHECK EXPORT LIST; see Note [When to recompile when export lists change?]
             checkHomeModImport logger reason maybe_imported_exports iface
           , -- CHECK USED ITEMS ONE BY ONE
             checkList [ checkEntityUsage logger reason new_decl_hash u
                       | u <- old_decl_hash]
           , up_to_date logger (text "  Great!  The bits I use are up to date")
           ]

checkModUsage fc UsageFile{ usg_file_path = file,
                            usg_file_hash = old_hash,
                            usg_file_label = mlabel } =
  liftIO $
    handleIO handler $ do
      new_hash <- lookupFileCache fc $ unpackFS file
      if (old_hash /= new_hash)
         then return recomp
         else return UpToDate
 where
   reason = FileChanged $ unpackFS file
   recomp  = needsRecompileBecause $ fromMaybe reason $ fmap CustomReason mlabel
   handler = if debugIsOn
      then \e -> pprTrace "UsageFile" (text (show e)) $ return recomp
      else \_ -> return recomp -- if we can't find the file, just recompile, don't fail

-- | We are importing a module whose exports have changed.
-- Does this require recompilation?
--
-- See Note [When to recompile when export lists change?]
checkHomeModImport :: Logger -> RecompReason -> Maybe HomeModImport -> ModIface -> IO RecompileRequired
checkHomeModImport _ _ Nothing _ = return UpToDate
checkHomeModImport logger reason
  (Just (HomeModImport old_orphan_like_hash old_avails))
  iface
    -- (1) Orphans (of the module we are importing or of its dependencies)
    --     have changed: recompilation is required.
    --
    -- See Note [Orphan-like hash].
    | old_orphan_like_hash /= new_orphan_like_hash
    = out_of_date_hash logger reason (text "  Orphan-likes changed")
        old_orphan_like_hash new_orphan_like_hash
    | otherwise
    -- (2) Is there a change in the set of entities we are importing?
    = case old_avails of
        -- (a) Whole module import: recompile if the export hash
        -- of the module we are importing has changed.
        HMIA_Implicit old_avails_hash
          | old_avails_hash /= new_avails_hash
          -> out_of_date_hash logger reason (text "  Export list changed")
               old_orphan_like_hash new_orphan_like_hash
          | otherwise
          -> return UpToDate
        -- (b) Explicit imports: recompile if there is a change in the
        --     set of imported items.
        HMIA_Explicit
         { hmia_imported_avails        = DetOrdAvails imps
         , hmia_parents_with_implicits = parents_of_implicits
         } ->
          case checkNewExportedAvails new_exports parents_of_implicits imps of
            [] -> return UpToDate
            changes@(_:_) ->
              do trace_hi_diffs logger $
                   hang (text "Export list changed")
                      2 (ppr changes)
                 return $ needsRecompileBecause reason
  where
    new_orphan_like_hash = mi_orphan_like_hash iface
    new_avails_hash      = mi_export_avails_hash iface
    new_exports          = mi_exports iface

-- | The exported avails of a module have changed. Should this cause recompilation
-- of a module that imports it?
--
-- This is only about export/import lists; checking for changes in the definitions
-- of used identifiers is done later (see 'checkEntityUsage').
--
-- See Note [When to recompile when export lists change?].
checkNewExportedAvails :: [AvailInfo] -> NameSet -> [AvailInfo] -> [AvailInfo]
checkNewExportedAvails new_avails parents_of_implicits imported_avails
  = concatMap go imported_avails
  where
    go a@(Avail n) =
      case lookupNameEnv env n of
        Nothing -> [a]
        Just {} -> []
    go a@(AvailTC n ns) =
      case lookupNameEnv env n of
        Nothing -> [a]
        Just a' ->
          case a' of
            Avail {} -> [a]
            AvailTC _ ns'
              | n `elemNameSet` parents_of_implicits
              ->
                -- We are dealing with an export item of the form @T(..)@.
                -- If the set of subordinate names has changed at all, we must
                -- recompile.
                if mkNameSet ns == mkNameSet ns'
                then []
                else [a]
              | otherwise
              ->
                -- We are dealing with an import item of the form @T(K,x,y)@.
                -- Just check that all the names we are explicitly importing
                -- continue to be exported. It's OK if T has more children
                -- than it used to.
                if all (`elem` ns') ns
                then []
                else [a]

    env = availsToNameEnv new_avails

{- Note [When to recompile when export lists change?]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose module N imports module M, and the exports of M change. Does this
require recompiling N?

Suppose for example that we have:

  module M (foo) where
    foo = 3

  module N where
    import M
    bar = foo + 1
    baz = 2 * bar

If we add an identifier to the export list of M, we must recompile N because
this might introduce name clashes, e.g. changing M to:

  module M (foo, bar) where
    foo = 3
    bar = 7

will cause N to no longer compile because of a name clash involving 'bar'.

However, if N had an explicit import list:

  module N where
    import M(foo)
    bar = foo + 1
    baz = 2 * bar

then it *does not matter* that 'M' starts exporting 'bar'; 'N' is unaffected.

This justifies the following approach for deciding whether a change in exports
should lead to recompilation.

  (1) If the orphan instances exported by M change, or if the orphans of
      dependencies of M change, we must recompile N.
      See Note [Orphan-like hash]

  (2) Otherwise, look at all the import declarations that import M.

      (a) If there is a whole module import, or an "import hiding" import,
          then we must recompile N when the avails exported from M change
          (such a change is detected by using the 'mi_export_avails_hash').

      (b) Otherwise, all imports are explicit imports, but not every identifier
          is necessarily explicitly imported, as we might have an import of
          the form @import M(T(..))@.

          We proceed by comparing what we are importing from M against the
          new exports of M. We recompile unless the following two conditions
          are both satisfied:

            C1. Every explicitly imported identifier continues to be exported.
            C2. For every parent P in an import item of the form @P(..)@,
                the set of subordinates exported by P has not changed.

Note that this import check is done purely on the basis of the Names involved,
unlike the subsequent recompilation check done in 'checkEntityUsage' which
checks that the definitions of used identifiers have not changed.

Note [Orphan-like hash]
~~~~~~~~~~~~~~~~~~~~~~~
The orphan-like hash extends the orphan hash to include other entities that
also cause recompilation downstream upon changing.

The hash includes:

  (1) orphan class and family instances
  (2) exported named defaults (these are very similar to orphan instances)
  (3) non-orphan type family instances, including those of dependencies
  (4) the Safe Haskell safety of the module

Why do we need to do this? For (3), suppose we have:

  module A where
      type instance F Int = Bool

  module B where
      import A

  module C where
      import B

The family instance consistency check for C depends on the dep_finsts of
B.  If we rename module A to A2, when the dep_finsts of B changes, we need
to make sure that C gets rebuilt. Effectively, the dep_finsts are part of
the exports of B, because C always considers them when checking
consistency.

A full discussion is in #12723.

We do NOT need to hash dep_orphs, because this is implied by
dep_orphan_hashes, and we do not need to hash ordinary (non-orphan) class
instances, because there is no eager consistency check as there is with type
families. For this reason, we don't currently store a hash of non-orphan class
instances.
-}

------------------------
checkModuleFingerprint
  :: Logger
  -> RecompReason
  -> Fingerprint
  -> Fingerprint
  -> IO RecompileRequired
checkModuleFingerprint logger reason old_mod_hash new_mod_hash
  | new_mod_hash == old_mod_hash
  = up_to_date logger (text "Module fingerprint unchanged")

  | otherwise
  = out_of_date_hash logger reason (text "  Module fingerprint has changed")
                     old_mod_hash new_mod_hash

checkIfaceFingerprint
  :: Logger
  -> RecompReason
  -> Fingerprint
  -> Fingerprint
  -> IO RecompileRequired
checkIfaceFingerprint logger reason old_mod_hash new_mod_hash
  | new_mod_hash == old_mod_hash
  = up_to_date logger (text "Iface fingerprint unchanged")

  | otherwise
  = out_of_date_hash logger reason (text "  Iface fingerprint has changed")
                     old_mod_hash new_mod_hash

------------------------
checkEntityUsage :: Logger
                 -> RecompReason
                 -> (OccName -> Maybe (OccName, Fingerprint))
                 -> (OccName, Fingerprint)
                 -> IO RecompileRequired
checkEntityUsage logger reason new_hash (name,old_hash) = do
  case new_hash name of
    -- We used it before, but it ain't there now
    Nothing       -> out_of_date logger reason (pure $ sep [text "No longer exported:", ppr name])
    -- It's there, but is it up to date?
    Just (_, new_hash)
      | new_hash == old_hash
      -> do trace_hi_diffs logger (text "  Up to date" <+> ppr name <+> parens (ppr new_hash))
            return UpToDate
      | otherwise
      -> out_of_date_hash logger reason (text "  Out of date:" <+> ppr name) old_hash new_hash

up_to_date :: Logger -> SDoc -> IO RecompileRequired
up_to_date logger msg = trace_hi_diffs logger msg >> return UpToDate

out_of_date :: Logger -> RecompReason -> IO SDoc -> IO RecompileRequired
out_of_date logger reason msg = trace_hi_diffs_io logger msg >> return (needsRecompileBecause reason)

out_of_date_hash :: Logger -> RecompReason -> SDoc -> Fingerprint -> Fingerprint -> IO RecompileRequired
out_of_date_hash logger reason msg old_hash new_hash
  = out_of_date logger reason (pure $ hsep [msg, ppr old_hash, text "->", ppr new_hash])

-- ---------------------------------------------------------------------------
-- Compute fingerprints for the interface

{- Note [Fingerprinting IfaceDecls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The general idea here is that we first examine the 'IfaceDecl's and determine
the recursive groups of them. We then walk these groups in dependency order,
serializing each contained 'IfaceDecl' to a "Binary" buffer which we then
hash using MD5 to produce a fingerprint for the group.

However, the serialization that we use is a bit funny: we override the @putName@
operation with our own which serializes the hash of a 'Name' instead of the
'Name' itself. This ensures that the fingerprint of a decl changes if anything
in its transitive closure changes. This trick is why we must be careful about
traversing in dependency order: we need to ensure that we have hashes for
everything referenced by the decl which we are fingerprinting.

Moreover, we need to be careful to distinguish between serialization of binding
Names (e.g. the ifName field of a IfaceDecl) and non-binding (e.g. the ifInstCls
field of a IfaceClsInst): only in the non-binding case should we include the
fingerprint; in the binding case we shouldn't since it is merely the name of the
thing that we are currently fingerprinting.


Note [Fingerprinting recursive groups]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The fingerprinting of a single recursive group is a rather subtle affair, as
seen in #18733.

How not to fingerprint
----------------------

Prior to fixing #18733 we used the following (flawed) scheme to fingerprint a
group in hash environment `hash_env0`:

 1. extend hash_env0, giving each declaration in the group the fingerprint 0
 2. use this environment to hash the declarations' ABIs, resulting in
    group_fingerprint
 3. produce the final hash environment by extending hash_env0, mapping each
    declaration of the group to group_fingerprint

However, this is wrong. Consider, for instance, a program like:

    data A = ARecu B | ABase String deriving (Show)
    data B = BRecu A | BBase Int deriving (Show)

    info :: B
    info = BBase 1

A consequence of (3) is that A and B will have the same fingerprint. This means
that if the user changes `info` to:

    info :: A
    info = ABase "hello"

The program's ABI fingerprint will not change despite `info`'s type, and
therefore ABI, being clearly different.

However, the incorrectness doesn't end there: (1) means that all recursive
occurrences of names within the group will be given the same fingerprint. This
means that the group's fingerprint won't change if we change an occurrence of A
to B.

Surprisingly, this bug (#18733) lurked for many years before being uncovered.

How we now fingerprint
----------------------

As seen above, the fingerprinting function must ensure that a groups
fingerprint captures the structure of within-group occurrences. The scheme that
we use is:

 0. To ensure determinism, sort the declarations into a stable order by
    declaration name

 1. Extend hash_env0, giving each declaration in the group a sequential
    fingerprint (e.g. 0, 1, 2, ...).

 2. Use this environment to hash the declarations' ABIs, resulting in
    group_fingerprint.

    Since we included the sequence number in step (1) programs identical up to
    transposition of recursive occurrences are distinguishable, avoiding the
    second issue mentioned above.

 3. Produce the final environment by extending hash_env, mapping each
    declaration of the group to the hash of (group_fingerprint, i), where
    i is the position of the declaration in the stable ordering.

    Including i in the hash ensures that the first issue noted above is
    avoided.

-}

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

