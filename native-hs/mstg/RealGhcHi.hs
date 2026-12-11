-- SPDX-License-Identifier: Apache-2.0
-- | Real GHC 9.14 @.hi@ emission for the legacy interface projector.
--
-- The deterministic @GHCLegHi1@ wire format ('LegacyHiProjector') is a
-- self-describing projection, not a GHC interface file: real GHC 9.14
-- ('GHC.Iface.Binary.readBinIface', @ghc --show-iface@, Cabal, Haddock)
-- rejects it on the magic number. This module projects the same canonical
-- 'LegacyHiProjector.IfaceRecord's onto genuine
-- 'GHC.Unit.Module.ModIface.ModIface' values and serialises them with the
-- pinned GHC 9.14 @GHC.Iface.Binary.writeBinIface@, so the emitted @.hi@
-- files load in every real GHC 9.14 consumer.
--
-- See Note [Real GHC interface projection] and
-- See Note [Vanilla WayDyn-erased profile].
module RealGhcHi
  ( GhcIfaceError (..)
  , renderGhcIfaceError
  , projectToGhcModIface
  , recordFingerprint
  , writeRealLegacyHi
  , getHostProfile
  ) where

import Control.Exception (SomeException, try)
import Data.List (sort)
import qualified Data.Set as Set
import GHC (getSessionDynFlags, runGhc)
import GHC.Data.FastString (fsLit)
import GHC.Driver.DynFlags (targetProfile)
import GHC.Iface.Binary (CompressionIFace (NormalCompression), TraceBinIFace (QuietBinIFace), writeBinIface)
import GHC.Iface.Syntax (IfaceDecl (IfaceId), IfaceIdDetails (IfVanillaId))
import GHC.Iface.Type (IfaceType (IfaceTyVar), mkIfLclName)
import GHC.Platform.Profile (Profile (Profile))
import GHC.Platform.Ways (Way (WayDyn))
import GHC.Types.Avail (AvailInfo (Avail), sortAvails)
import GHC.Types.Fixity (Fixity (Fixity), FixityDirection (InfixL, InfixN, InfixR))
import GHC.Types.Name (mkExternalName)
import GHC.Types.Name.Occurrence (NameSpace, OccName, dataName, mkOccName, tcClsName, tvName, varName)
import GHC.Types.SrcLoc (SrcSpan (UnhelpfulSpan), UnhelpfulSpanReason (UnhelpfulGenerated))
import GHC.Types.Unique (mkUnique)
import GHC.Unit.Module.ModIface
  ( IfaceTopEnv (IfaceTopEnv)
  , ModIface
  , emptyFullModIface
  , set_mi_decls
  , set_mi_exports
  , set_mi_fixities
  , set_mi_top_env
  )
import GHC.Unit.Types (Module, mkModule, stringToUnit)
import GHC.Utils.Fingerprint (Fingerprint, fingerprintByteString)
import Language.Haskell.Syntax.Module.Name (mkModuleName)
import qualified LegacyHiProjector as Proj

-- | Every way projecting records onto a real 'ModIface' can fail, without
-- throwing. Rendering is 'renderGhcIfaceError'.
data GhcIfaceError
  = GhcEmptyUnitName
  | GhcEmptyModuleName
  | GhcEmptyOccName Int
  | GhcUnknownNamespace String
  | GhcBadPrecedence Int
  | GhcDuplicateRecord String
  | GhcSessionFailed String
  deriving (Eq, Show)

-- | Render a projection failure for check diagnostics.
renderGhcIfaceError :: GhcIfaceError -> String
renderGhcIfaceError failure = case failure of
  GhcEmptyUnitName -> "RealGhcHi: refusing to project an empty unit name"
  GhcEmptyModuleName -> "RealGhcHi: refusing to project an empty module name"
  GhcEmptyOccName idx -> "RealGhcHi: refusing to project empty occurrence name at index " ++ show idx
  GhcUnknownNamespace tag -> "RealGhcHi: unknown name-space tag " ++ show tag ++ " (expected v, tc, d, or tv)"
  GhcBadPrecedence prec -> "RealGhcHi: fixity precedence out of range: " ++ show prec ++ " (expected 0..9)"
  GhcDuplicateRecord occ -> "RealGhcHi: refusing to project duplicate records for occurrence " ++ show occ
  GhcSessionFailed msg -> "RealGhcHi: GHC session failed: " ++ msg

-- | Project canonical interface records onto a real GHC 9.14 'ModIface'
-- for one module of one unit.
--
-- Records are sorted by their full 'Ord' key first, so output is
-- deterministic for every input order and uniques (derived from the
-- sorted position) are stable across runs.
--
-- See Note [Real GHC interface projection].
projectToGhcModIface :: String -> String -> [Proj.IfaceRecord] -> Either GhcIfaceError ModIface
projectToGhcModIface unitStr modStr records
  | null unitStr = Left GhcEmptyUnitName
  | null modStr = Left GhcEmptyModuleName
  | otherwise = do
      let sortedRecords = sort records
      case duplicateRecordKey sortedRecords of
        Just dupOcc -> Left (GhcDuplicateRecord dupOcc)
        Nothing -> projectSorted unitStr modStr sortedRecords

-- | First duplicate @(occurrence, namespace)@ key in canonical
-- (sorted) order, if any. Two records for one export of the projected
-- module -- even with different digests -- would emit two 'Avail's
-- for one name with different uniques, so the projection refuses
-- instead of picking a winner. Total on every input.
--
-- See Note [Real GHC interface projection].
duplicateRecordKey :: [Proj.IfaceRecord] -> Maybe String
duplicateRecordKey records = go (sort keyed)
  where
    -- Keys sorted by (occurrence, namespace) themselves, not by the
    -- full record order: duplicates are adjacent in key order even
    -- when other fields would separate them in record order.
    keyed = [(Proj.irOccName r, Proj.irNameSpace r) | r <- records]
    go ((occA, nsA) : (occB, nsB) : rest)
      | occA == occB && nsA == nsB = Just occA
      | otherwise = go ((occB, nsB) : rest)
    go _ = Nothing

projectSorted :: String -> String -> [Proj.IfaceRecord] -> Either GhcIfaceError ModIface
projectSorted unitStr modStr sortedRecords = do
      let ghcMod = mkModule (stringToUnit unitStr) (mkModuleName modStr)
      entries <- mapM (uncurry (recordEntry ghcMod)) (zip ([0 ..] :: [Int]) sortedRecords)
      -- See Note [B3 Mstg Omni Perf]: one right fold builds all three
      -- projection lists (was three full traversals of 'entries').
      let (avails, decls, fixities) = foldr collect ([], [], []) entries
          collect (avail, decl, mfixity) (as, ds, fs) =
            (avail : as, decl : ds, case mfixity of
              Just fixity -> fixity : fs
              Nothing -> fs)
          topEnv = IfaceTopEnv (sortAvails avails) []
          base = emptyFullModIface ghcMod
      Right (set_mi_top_env topEnv (set_mi_exports avails (set_mi_fixities fixities (set_mi_decls decls base))))

-- | One record becomes an export 'Avail', a declaration fingerprint pair,
-- and an optional fixity entry.
recordEntry :: Module -> Int -> Proj.IfaceRecord -> Either GhcIfaceError (AvailInfo, (Fingerprint, IfaceDecl), Maybe (OccName, Fixity))
recordEntry ghcMod idx record = do
  ns <- namespaceOf (Proj.irNameSpace record)
  occ <- occNameOf ns idx (Proj.irOccName record)
  let name = mkExternalName (mkUnique 'P' (fromIntegral idx)) ghcMod occ (UnhelpfulSpan UnhelpfulGenerated)
      avail = Avail name
      decl = (recordFingerprint record, IfaceId name (IfaceTyVar (mkIfLclName (fsLit "a"))) IfVanillaId [])
  fixity <- fixityOf occ (Proj.irFixity record)
  Right (avail, decl, fixity)

-- | Map the projector's name-space tags onto GHC name spaces.
namespaceOf :: String -> Either GhcIfaceError NameSpace
namespaceOf tag = case tag of
  "v" -> Right varName
  "tc" -> Right tcClsName
  "d" -> Right dataName
  "tv" -> Right tvName
  _ -> Left (GhcUnknownNamespace tag)

-- | Build an occurrence name, refusing empty names (they would serialise
-- but print as nothing under @--show-iface@).
occNameOf :: NameSpace -> Int -> String -> Either GhcIfaceError OccName
occNameOf ns idx occ
  | null occ = Left (GhcEmptyOccName idx)
  | otherwise = Right (mkOccName ns occ)

-- | Map a fixity spec onto a real GHC 'Fixity', refusing out-of-range
-- precedences loudly (never saturating here; see
-- Note [Fixity precedence bounds] in 'LegacyHiProjector').
fixityOf :: OccName -> Proj.FixitySpec -> Either GhcIfaceError (Maybe (OccName, Fixity))
fixityOf _ Proj.NoFixity = Right Nothing
fixityOf occ (Proj.FixitySpec assoc prec)
  | prec < 0 || prec > 9 = Left (GhcBadPrecedence prec)
  | otherwise = Right (Just (occ, Fixity prec (assocDir assoc)))
  where
    assocDir :: Proj.Assoc -> FixityDirection
    assocDir Proj.AssocLeft = InfixL
    assocDir Proj.AssocRight = InfixR
    assocDir Proj.AssocNone = InfixN

-- | Upstream GHC 9.14 fingerprint of one record, projected from its
-- @H_sig@\/@H_sem@ digests through GHC's own
-- 'GHC.Utils.Fingerprint.fingerprintByteString' over the framed
-- 'Proj.hiDigestBytes'. Every projected declaration carries this
-- fingerprint (never a shared constant), so a digest-only change to a
-- record changes its @.hi@ fingerprint and downstream recompilation
-- checks observe the drift. See Note [Hi digest framing] in
-- 'LegacyHiProjector' and Note [Real GHC interface projection] below.
recordFingerprint :: Proj.IfaceRecord -> Fingerprint
recordFingerprint record = fingerprintByteString (Proj.hiDigestBytes record)

-- | Serialise a projected interface with the pinned GHC 9.14 binary
-- writer. The emitted file loads in every real GHC 9.14 consumer
-- (@ghc --show-iface@, 'readBinIface', Cabal, Haddock).
--
-- See Note [Real GHC interface projection].
writeRealLegacyHi :: Profile -> FilePath -> ModIface -> IO ()
writeRealLegacyHi profile path iface =
  writeBinIface profile QuietBinIFace NormalCompression path iface

-- | Obtain the host 'Profile' from the pinned GHC's own configuration by
-- running a GHC API session against its library directory (for example as
-- reported by @ghc --print-libdir@), then erasing 'WayDyn'.
--
-- See Note [Vanilla WayDyn-erased profile].
getHostProfile :: FilePath -> IO (Either GhcIfaceError Profile)
getHostProfile libDir = do
  result <- try (runGhc (Just libDir) (fmap targetProfile getSessionDynFlags)) :: IO (Either SomeException Profile)
  case result of
    Left err -> return (Left (GhcSessionFailed (show err)))
    Right profile -> return (Right (eraseWayDyn profile))
  where
    eraseWayDyn :: Profile -> Profile
    eraseWayDyn (Profile platform ways) = Profile platform (Set.delete WayDyn ways)

{-
Note [Real GHC interface projection]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The legacy projector boundary promises GHC-consumable @.hi@ files, so
projection targets genuine 'ModIface' values, not a bespoke byte layout:
'emptyFullModIface' supplies every mandatory section (dependencies, caches,
warnings, trust); this module only fills the export list, declaration
fingerprints, fixity table, and top-level environment from the canonical
records, then 'writeBinIface' performs the real GHC 9.14 serialisation
(symbol tables, name caches, binary magic, interface version). Every name
is an 'mkExternalName' in the projected module with a position-derived
unique, so repeated runs over the same records emit identical interfaces.
Declaration fingerprints are projected, not invented: each record's
'recordFingerprint' runs its framed @H_sig@\/@H_sem@ digests through
GHC's own 'fingerprintByteString', replacing the former shared
@fingerprint0@ constant that made digest-only changes invisible.
Anything else this projection cannot know -- unfolding info,
per-declaration types beyond a placeholder variable -- stays at its
empty value rather than being invented; see the field sites.

Note [Vanilla WayDyn-erased profile]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The abolished 'WayDyn' way must never leak into emitted interfaces: the
session 'Profile' is rewritten with 'WayDyn' deleted from its ways before
writing, so the profile tag is vanilla (@""@) and the legacy @"wanted
dyn, got "@ mismatch is unrepresentable. This mirrors the pure erasure in
'WayErasure.eraseWay' ('UnifiedPicWay'); see that module for the
abolition argument. (Real @ghc --show-iface@ additionally reads with
'IgnoreHiWay', but writers must still erase rather than rely on lenient
readers.)

Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the projection path with byte-identical interfaces and
zero new flags (INV-QUAL-006):

* 'projectToGhcModIface' builds the export, declaration, and fixity
  lists in one right fold (was three full traversals of the
  projected entries).
* Records were already sorted once before unique assignment, and
  'recordEntry' is unchanged, so uniques and declaration order are
  untouched.
-}
