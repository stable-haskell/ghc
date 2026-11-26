-- SPDX-License-Identifier: Apache-2.0
-- | Shared real six-target emission for the DeclSCC unit frontend.
--
-- Both @ghc-declscc-build@ ('DeclSccMultiTargetMain') and the
-- end-to-end matrix check ('DeclSccMultiTargetCheck') emit through
-- 'emitTargetBytes', so the CLI and the check share the exact real
-- 6-target backend pipeline: JVM @.jar@ ('MstgToJvmClass'), CIL @.dll@
-- ('MstgToCilDll'), WasmGC @.wasm@ ('MstgToWasmGc'), Mach-O @MH_EXECUTE@
-- ('MstgToArm64Atoms' plus 'MachOWriter'), ELF64 @EM_X86_64@
-- ('MstgToX86_64Atoms' plus 'X86_64ImageEmit'), and ELF64 @EM_RISCV@
-- ('MstgToRv64Atoms' plus 'Rv64ElfEmit'). Zero @.hs-boot@, zero external
-- @clang@\/@javac@\/@python@: every byte is produced by linked-in
-- Haskell code, and every lane refuses on wrong magic bytes.
module DeclSccTargets
  ( Target (..)
  , allTargets
  , targetName
  , targetFileExt
  , parseTarget
  , emitTargetBytes
  , topNames
  , cilModule
  , wasmGcModule
  ) where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8)

import CodeAtom (ArchABI (..))
import DeclSccToMstg (globalIdentFor)
import MstgAst
  ( MstgAlt (..)
  , MstgAltCon (..)
  , MstgAltType (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgConLayout (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgExternal (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgRhs (..)
  , MstgTyCon (..)
  , boundBindersItem
  , freeVarsExprSet
  , wasmGcProfile
  )
import MstgToArm64Atoms (CompiledNative (..), compileMstgModuleWithEntry)
import MstgToCilDll (mstgToDll)
import MstgToJvmClass (jvmAssembleJar, mstgToJvmProgram)
import MstgToRv64Atoms (Rv64Arch (..), compileRv64ModuleWithEntry)
import MstgToWasmGc (compileModule)
import MstgToX86_64Atoms (compileX86ModuleWithEntry)
import MachOWriter (emitMachOWithGot)
import Rv64ElfEmit (emitRv64Elf)
import WasmGcBinaryWriter (writeWasm)
import X86_64ImageEmit (emitX86Elf)

-- ------------------------------------------------------------ targets

-- | The six real binary targets.
data Target
  = TJvmJar
  | TCilDll
  | TWasmGc
  | TDarwinArm64
  | TLinuxX86_64
  | TLinuxRv64
  deriving (Eq, Ord, Show, Enum, Bounded)

allTargets :: [Target]
allTargets = [minBound .. maxBound]

targetName :: Target -> String
targetName TJvmJar = "jvm-jar"
targetName TCilDll = "cil-dll"
targetName TWasmGc = "wasmgc"
targetName TDarwinArm64 = "darwin-arm64"
targetName TLinuxX86_64 = "linux-x86_64"
targetName TLinuxRv64 = "linux-rv64"

targetFileExt :: Target -> String
targetFileExt TJvmJar = "jar"
targetFileExt TCilDll = "dll"
targetFileExt TWasmGc = "wasm"
targetFileExt TDarwinArm64 = "macho"
targetFileExt TLinuxX86_64 = "elf"
targetFileExt TLinuxRv64 = "elf"

parseTarget :: String -> Either String Target
parseTarget s = case s of
  "jvm-jar" -> Right TJvmJar
  "cil-dll" -> Right TCilDll
  "wasmgc" -> Right TWasmGc
  "darwin-arm64" -> Right TDarwinArm64
  "linux-x86_64" -> Right TLinuxX86_64
  "linux-rv64" -> Right TLinuxRv64
  _ -> Left ("unknown target: " ++ s ++ " (want jvm-jar|cil-dll|wasmgc|darwin-arm64|linux-x86_64|linux-rv64|all)")

-- ------------------------------------------------------------ magic checks

checkMagic :: String -> [Word8] -> BS.ByteString -> Either String BS.ByteString
checkMagic target want bs
  | BS.unpack (BS.take (length want) bs) == want = Right bs
  | otherwise =
      Left (target ++ ": bad magic bytes: " ++ show (BS.unpack (BS.take 4 bs)))

checkElfMachine :: String -> Int -> BS.ByteString -> Either String BS.ByteString
checkElfMachine target machine bs = do
  _ <- checkMagic target [0x7F, 0x45, 0x4C, 0x46] bs
  if BS.length bs < 20
    then Left (target ++ ": truncated ELF header")
    else
      let lo = fromIntegral (BS.index bs 18) :: Int
          hi = fromIntegral (BS.index bs 19) :: Int
          actual = lo + 256 * hi
      in if actual == machine
        then Right bs
        else Left (target ++ ": bad e_machine: " ++ show actual
          ++ " (want " ++ show machine ++ ")")

-- ------------------------------------------------------------ emission

-- | Lower one compiled unit to finished image bytes for one target,
-- through the real backend emitter, and refuse on wrong magic bytes.
emitTargetBytes :: Target -> String -> MstgModule -> Either String BS.ByteString
emitTargetBytes TJvmJar entry mm = do
  prog <- mstgToJvmProgram mm entry []
  bs <- jvmAssembleJar prog
  checkMagic "jvm-jar" [0x50, 0x4B, 0x03, 0x04] bs
emitTargetBytes TCilDll _ mm = do
  bs <- mstgToDll (cilModule mm)
  checkMagic "cil-dll" [0x4D, 0x5A] bs
emitTargetBytes TWasmGc entry mm = do
  wasm <- compileModule wasmGcProfile (wasmGcModule mm) (globalIdentFor entry)
  checkMagic "wasmgc" [0x00, 0x61, 0x73, 0x6D] (writeWasm wasm)
emitTargetBytes TDarwinArm64 entry mm = do
  comp <- compileMstgModuleWithEntry DarwinArm64 entry mm
  bs <- emitMachOWithGot
    (cnAtoms comp) (cnEntry comp) "declscc" (cnColdBytes comp) (cnGotSyms comp)
  -- Mach-O 64-bit magic 0xFEEDFACF, little-endian on disk.
  checkMagic "darwin-arm64" [0xCF, 0xFA, 0xED, 0xFE] bs
emitTargetBytes TLinuxX86_64 entry mm = do
  comp <- compileX86ModuleWithEntry LinuxX86_64 entry mm
  bs <- emitX86Elf comp
  checkElfMachine "linux-x86_64" 62 bs
emitTargetBytes TLinuxRv64 entry mm = do
  comp <- compileRv64ModuleWithEntry LinuxRv64 False entry mm
  bs <- emitRv64Elf comp
  checkElfMachine "linux-rv64" 243 bs

-- | Adapt a closed module to the CIL backend's documented rep subset.
-- 'MstgToWasmGc' requires @ref:\<TyCon\>@ lanes for heap positions,
-- but 'MstgToCilDll' (via 'MstgBridge' and 'JstgToCil') only accepts the
-- lifted-family spellings there; every other backend maps both
-- spellings to an object lane. Rewriting @ref:@ to @lifted@ at the
-- shared emission boundary keeps one lowering, one lint, and
-- byte-identical CLI/check emission while satisfying both subsets.
-- Total and deterministic.
cilModule :: MstgModule -> MstgModule
cilModule mm = mm
  { mstgDataCons = map cilDataCon (mstgDataCons mm)
  , mstgExternals = map cilExternal (mstgExternals mm)
  , mstgItems = map cilItem (mstgItems mm)
  }
  where
    cilRep (MstgRep s)
      | take 4 s == "ref:" = MstgRep "lifted"
      | otherwise = MstgRep s
    cilReps = map cilRep
    cilBinder b = b { binderReps = cilReps (binderReps b) }
    cilArg (MVarArg i) = MVarArg i
    cilArg (MLitArg l) = MLitArg l
    cilDataCon (MstgDataCon c t tag arity layout) = case layout of
      FieldReps reps -> MstgDataCon c t tag arity (FieldReps (cilReps reps))
      other -> MstgDataCon c t tag arity other
    cilExternal (MstgExternal i arity lam det res dead) =
      MstgExternal i arity lam det (fmap cilReps res) dead
    cilItem (MBindGroup rec binds) =
      let expanded = concatMap splitTopSelfRec (map cilBind binds)
          rec' = rec || length expanded > length binds
       in MBindGroup rec' expanded
    cilItem other = other
    splitTopSelfRec (MstgBind b (MClosure u c [] args body res dead))
      | let self = binderIdent b
      , self `Set.member` freeVarsExprSet body =
          let aux = self { miName = miName self ++ "_cilAux" }
              bAux = b { binderIdent = aux }
              bodyPrimary = renameIdent self aux body
              bodyPartner = demotePureRec self body
           in [ MstgBind b (MClosure u c [] args bodyPrimary res dead)
              , MstgBind bAux (MClosure u c [] args bodyPartner res dead)
              ]
    splitTopSelfRec bind = [bind]
    demotePureRec target = go
      where
        go (MPureRecCall f as _ _) | f == target = MApp f as
        go (MCase s b ty alts) = MCase (go s) b ty [MstgAlt con bs (go r) | MstgAlt con bs r <- alts]
        go (MLet rec bs r) = MLet rec [MstgBind x (goRhs rhs) | MstgBind x rhs <- bs] (go r)
        go (MLetNoEscape rec bs r) = MLetNoEscape rec [MstgBind x (goRhs rhs) | MstgBind x rhs <- bs] (go r)
        go (MTick t b) = MTick t (go b)
        go (MSpeculativeEval n f s) = MSpeculativeEval n (go f) (go s)
        go (MTmcLoop h i n c e t) = MTmcLoop h i (go n) c e t
        go (MSimdCountedLoop w i b body) = MSimdCountedLoop w i b (go body)
        go (MChargeBytes n b) = MChargeBytes n (go b)
        go other = other
        goRhs (MClosure u c f as b r d) = MClosure u c f as (go b) r d
        goRhs (MThunk b) = MThunk (go b)
        goRhs (MSingleEntry b) = MSingleEntry (go b)
        goRhs other = other
    renameIdent old new = go
      where
        sw i = if i == old then new else i
        swArg (MVarArg i) = MVarArg (sw i)
        swArg l = l
        go (MApp f as) = MApp (sw f) (map swArg as)
        go (MVar i) = MVar (sw i)
        go (MLit l) = MLit l
        go (MCon c as) = MCon c (map swArg as)
        go (MOp op as reps ty) = MOp op (map swArg as) reps ty
        go (MCase s b ty alts) = MCase (go s) b ty [MstgAlt con bs (go r) | MstgAlt con bs r <- alts]
        go (MLet rec bs r) = MLet rec [MstgBind x (goRhs rhs) | MstgBind x rhs <- bs] (go r)
        go (MLetNoEscape rec bs r) = MLetNoEscape rec [MstgBind x (goRhs rhs) | MstgBind x rhs <- bs] (go r)
        go (MTick t b) = MTick t (go b)
        go (MDirectCall f as reps) = MDirectCall (sw f) (map swArg as) reps
        go (MPureRecCall f as _ _) | f == old = MApp new (map swArg as)
        go (MPureRecCall f as d reps) = MPureRecCall (sw f) (map swArg as) d reps
        go (MUnboxedReturn c as) = MUnboxedReturn c (map swArg as)
        go (MAllocCon p c as) = MAllocCon p c (map swArg as)
        go (MAllocSelector f c s) = MAllocSelector f c (swArg s)
        go (MSpeculativeEval n f s) = MSpeculativeEval n (go f) (go s)
        go (MRegionVirtualCon c as) = MRegionVirtualCon c (map swArg as)
        go (MTmcLoop h i n c e t) = MTmcLoop h (swArg i) (go n) c (sw e) (sw t)
        go (MManagedSlice a b c) = MManagedSlice (swArg a) (swArg b) (swArg c)
        go (MSimdCountedLoop w i b body) = MSimdCountedLoop w i (swArg b) (go body)
        go (MMakeHaskellWeak k v f) = MMakeHaskellWeak (swArg k) (swArg v) (fmap swArg f)
        go (MChargeBytes n b) = MChargeBytes n (go b)
        goRhs (MClosure u c free as b r d) = MClosure u c (map sw free) as (go b) r d
        goRhs (MConRhs cc con as d) = MConRhs cc con (map swArg as) d
        goRhs (MThunk b) = MThunk (go b)
        goRhs (MSingleEntry b) = MSingleEntry (go b)
        goRhs (MSelector f con s) = MSelector f con (swArg s)
    cilBind (MstgBind b rhs) = MstgBind (cilBinder b) (cilRhs rhs)
    cilRhs (MClosure u c free args body res dead) =
      MClosure u c free (map cilBinder args) (cilExpr body) (fmap cilReps res) dead
    cilRhs (MConRhs ccs con args ticks) =
      MConRhs ccs con (map cilArg args) ticks
    cilRhs (MThunk body) = MThunk (cilExpr body)
    cilRhs (MSingleEntry body) = MSingleEntry (cilExpr body)
    cilRhs (MSelector f con scrut) = MSelector f con (cilArg scrut)
    cilExpr (MApp f args) = MApp f (map cilArg args)
    cilExpr (MVar i) = MVar i
    cilExpr (MLit l) = MLit l
    cilExpr (MCon c args) = MCon c (map cilArg args)
    cilExpr (MOp op args reps ty) =
      MOp op (map cilArg args) (cilReps reps) ty
    cilExpr (MCase s b ty alts) =
      MCase (cilExpr s) (cilBinder b) ty (map cilAlt alts)
    cilExpr (MLet rec binds body) =
      MLet rec (map cilBind binds) (cilExpr body)
    cilExpr (MLetNoEscape rec binds body) =
      MLetNoEscape rec (map cilBind binds) (cilExpr body)
    cilExpr (MTick t b) = MTick t (cilExpr b)
    cilExpr (MDirectCall f args reps) =
      MDirectCall f (map cilArg args) (cilReps reps)
    cilExpr (MPureRecCall f args d reps) =
      MPureRecCall f (map cilArg args) d (cilReps reps)
    cilExpr (MUnboxedReturn c args) = MUnboxedReturn c (map cilArg args)
    cilExpr (MAllocCon p c args) = MAllocCon p c (map cilArg args)
    cilExpr (MAllocSelector f c s) = MAllocSelector f c (cilArg s)
    cilExpr (MSpeculativeEval n f s) =
      MSpeculativeEval n (cilExpr f) (cilExpr s)
    cilExpr (MRegionVirtualCon c args) = MRegionVirtualCon c (map cilArg args)
    cilExpr (MTmcLoop h i n c e t) =
      MTmcLoop (cilBinder h) (cilArg i) (cilExpr n) c e t
    cilExpr (MManagedSlice a b c) =
      MManagedSlice (cilArg a) (cilArg b) (cilArg c)
    cilExpr (MSimdCountedLoop w i b body) =
      MSimdCountedLoop w (cilBinder i) (cilArg b) (cilExpr body)
    cilExpr (MMakeHaskellWeak k v f) =
      MMakeHaskellWeak (cilArg k) (cilArg v) (fmap cilArg f)
    cilExpr (MChargeBytes n b) = MChargeBytes n (cilExpr b)
    cilAlt (MstgAlt con binders body) =
      MstgAlt con (map cilBinder binders) (cilExpr body)

-- | Adapt a closed module to 'MstgToWasmGc'\'s structural requirements:
--
-- 1. Coalesce mutually-recursive algebraic 'MstgTyCon's (such as cross-file
--    @Rose@\/@Forest@) into one unified 'MstgTyCon' with sequentially
--    renumbered constructor tags @1..K@, satisfying WasmGC\'s single-parent
--    recursive @ref:\<TyCon\>@ rule while preserving disjoint constructor
--    tags across every @MAlgAlt@ dispatch.
-- 2. Append a trailing @MDefaultAlt@ on exhaustive algebraic @MCase@s that
--    omit one, as required by 'MstgToWasmGc'.
wasmGcModule :: MstgModule -> MstgModule
wasmGcModule mm0 = addAlgDefaults (coalesceCrossTyCons mm0)
  where
    coalesceCrossTyCons mm
      | Set.size crossNames < 2 = mm
      | otherwise = case [tc | MstgTyCon tc _ <- mstgTyCons mm, miName tc `Set.member` crossNames] of
          [] -> mm
          (mergedTc : _) ->
            let mergedName = miName mergedTc
                memberCons =
                  [ con
                  | MstgTyCon tc pairs <- mstgTyCons mm
                  , miName tc `Set.member` crossNames
                  , (con, _) <- pairs
                  ]
                newTags = zip memberCons [1 ..]
                tagMap = Map.fromList newTags
                keptTyCons =
                  [ t
                  | t@(MstgTyCon tc _) <- mstgTyCons mm
                  , miName tc `Set.notMember` crossNames
                  ]
                rwRep (MstgRep s)
                  | take 4 s == "ref:" && drop 4 s `Set.member` crossNames =
                      MstgRep ("ref:" ++ mergedName)
                  | otherwise = MstgRep s
                rwBinder b = b { binderReps = map rwRep (binderReps b) }
                rwTc tc
                  | miName tc `Set.member` crossNames = mergedTc
                  | otherwise = tc
                rwDataCon (MstgDataCon con tc tag arity layout) =
                  let tc' = rwTc tc
                      tag' = Map.findWithDefault tag con tagMap
                      layout' = case layout of
                        FieldReps rs -> FieldReps (map rwRep rs)
                        other -> other
                   in MstgDataCon con tc' tag' arity layout'
                rwExt (MstgExternal i a l d res dead) =
                  MstgExternal i a l d (fmap (map rwRep) res) dead
                rwItem (MBindGroup rec bs) = MBindGroup rec (map rwBind bs)
                rwItem other = other
                rwBind (MstgBind b rhs) = MstgBind (rwBinder b) (rwRhs rhs)
                rwRhs (MClosure u c free args body res dead) =
                  MClosure u c free (map rwBinder args) (rwExpr body) (fmap (map rwRep) res) dead
                rwRhs (MThunk b) = MThunk (rwExpr b)
                rwRhs (MSingleEntry b) = MSingleEntry (rwExpr b)
                rwRhs other = other
                rwAlt (MstgAlt con bs body) = MstgAlt con (map rwBinder bs) (rwExpr body)
                rwAltType (MAlgAlt tc) = MAlgAlt (rwTc tc)
                rwAltType (MPrimAlt r) = MPrimAlt (rwRep r)
                rwAltType other = other
                rwExpr (MOp op as rs ty) = MOp op as (map rwRep rs) ty
                rwExpr (MCase s b ty alts) =
                  MCase (rwExpr s) (rwBinder b) (rwAltType ty) (map rwAlt alts)
                rwExpr (MLet rec bs body) = MLet rec (map rwBind bs) (rwExpr body)
                rwExpr (MLetNoEscape rec bs body) = MLetNoEscape rec (map rwBind bs) (rwExpr body)
                rwExpr (MTick t b) = MTick t (rwExpr b)
                rwExpr (MDirectCall f as rs) = MDirectCall f as (map rwRep rs)
                rwExpr (MPureRecCall f as d rs) = MPureRecCall f as d (map rwRep rs)
                rwExpr (MSpeculativeEval n f s) = MSpeculativeEval n (rwExpr f) (rwExpr s)
                rwExpr (MTmcLoop h i n c e t) = MTmcLoop (rwBinder h) i (rwExpr n) c e t
                rwExpr (MSimdCountedLoop w i b body) = MSimdCountedLoop w (rwBinder i) b (rwExpr body)
                rwExpr (MChargeBytes n b) = MChargeBytes n (rwExpr b)
                rwExpr other = other
             in mm
                  { mstgTyCons = MstgTyCon mergedTc newTags : keptTyCons
                  , mstgDataCons = map rwDataCon (mstgDataCons mm)
                  , mstgExternals = map rwExt (mstgExternals mm)
                  , mstgItems = map rwItem (mstgItems mm)
                  }
      where
        declaredNames = Set.fromList [miName tc | MstgTyCon tc _ <- mstgTyCons mm]
        crossNames = Set.fromList
          [ nm
          | MstgDataCon _ tc _ _ (FieldReps rs) <- mstgDataCons mm
          , MstgRep s <- rs
          , take 4 s == "ref:"
          , let refNm = drop 4 s
          , refNm /= miName tc
          , refNm `Set.member` declaredNames
          , nm <- [miName tc, refNm]
          ]

    addAlgDefaults mm = mm { mstgItems = map defItem (mstgItems mm) }
      where
        defItem (MBindGroup rec bs) = MBindGroup rec (map defBind bs)
        defItem other = other
        defBind (MstgBind b rhs) = MstgBind b (defRhs rhs)
        defRhs (MClosure u c free args body res dead) =
          MClosure u c free args (defExpr body) res dead
        defRhs (MThunk b) = MThunk (defExpr b)
        defRhs (MSingleEntry b) = MSingleEntry (defExpr b)
        defRhs other = other
        isDef (MstgAlt MDefaultAlt _ _) = True
        isDef _ = False
        ensureDef (MAlgAlt _) alts
          | not (any isDef alts) =
              alts ++ [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))]
        ensureDef _ alts = alts
        defAlt (MstgAlt con bs body) = MstgAlt con bs (defExpr body)
        defExpr (MCase s b ty alts) =
          MCase (defExpr s) b ty (ensureDef ty (map defAlt alts))
        defExpr (MLet rec bs body) = MLet rec (map defBind bs) (defExpr body)
        defExpr (MLetNoEscape rec bs body) = MLetNoEscape rec (map defBind bs) (defExpr body)
        defExpr (MTick t b) = MTick t (defExpr b)
        defExpr (MSpeculativeEval n f s) = MSpeculativeEval n (defExpr f) (defExpr s)
        defExpr (MTmcLoop h i n c e t) = MTmcLoop h i (defExpr n) c e t
        defExpr (MSimdCountedLoop w i b body) = MSimdCountedLoop w i b (defExpr body)
        defExpr (MChargeBytes n b) = MChargeBytes n (defExpr b)
        defExpr other = other

-- | Top-level occurrence names bound by the compiled module.
topNames :: MstgModule -> [String]
topNames mm =
  [ miName (binderIdent binder)
  | item <- mstgItems mm
  , binder <- boundBindersItem item
  ]
