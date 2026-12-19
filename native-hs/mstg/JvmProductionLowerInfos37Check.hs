-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for packed Info rows in 'JvmProductionLower'
-- (slot infos37), against the real RTS decoder
-- (@Info.initPackedInfos@: label,kind,wordArgs,refArgs,formalArity,
-- wordSlots,refSlots,flags;) and Java @Codegen@ field semantics:
-- (R) regression: a top CAF packed flag 0 (now 1, closed/vacuous
-- proof) and a local thunk packed kind FUNCTION (now THUNK 6, which
-- @Thunk.of0@ requires); (+) FUNCTION formal arity counts a void
-- formal while lanes exclude it, and a word-case return frame packs
-- kind RETURN_POINT (2) with word/ref slots equal to the saved lanes
-- across the call (allocInfo slots now carry planSaves counts, not
-- the old zero slots); (-) unlifted/open CAFs refuse fail-closed.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLowerInfos37Check.hs (not run this wave).
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionLink (..), ProductionProgram (..)
  , lowerProductionArchive, lowerProductionProgram )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "main"
modName = "Infos37Check"

top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just modName) "v" name Nothing Nothing

intBox :: MstgIdent
intBox = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "I#" Nothing Nothing

voidGlobal :: MstgIdent
voidGlobal = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing

loc :: String -> Integer -> MstgIdent
loc name ord = MstgIdent Nothing Nothing "v" name Nothing (Just ord)

xI, sV, tI, scrI :: MstgIdent
xI = loc "x" 1; sV = loc "s" 2; tI = loc "t" 3; scrI = loc "scr" 4

binder :: MstgIdent -> [String] -> MstgBinder
binder ident reps = MstgBinder ident (map MstgRep reps) Nothing

cafBody :: MstgExpr
cafBody = MCon intBox [MLitArg (NumberLit "int" "7")]

cafBind :: MstgRhs -> MstgBind
cafBind rhs = MstgBind (binder (top "caf") ["lifted"]) rhs

-- f: Int# -> State# -> Int# (logical arity 2, one word lane)
fBind :: MstgBind
fBind = MstgBind (binder (top "f") ["lifted"])
  (MClosure "reentrant" "caf" []
    [binder xI ["int"], binder sV ["void"]] (MVar xI)
    (Just [MstgRep "int"]) Nothing)

-- entry: Int# -> Int#. Each branch uses a different saved lane, so
-- liveness keeps both the closed local thunk and the word across a
-- word case on (f x void#) so lowering allocates a RETURN_POINT
-- continuation. Labels: caf=0, f=1, entry=2, thunk=3, return=4.
entryBind :: MstgBind
entryBind = MstgBind (binder (top "entry") ["int"])
  (MClosure "reentrant" "caf" [] [binder xI ["int"]]
    (MLet False [MstgBind (binder tI ["lifted"]) (MThunk cafBody)]
      (MCase (MApp (top "f") [MVarArg xI, MVarArg voidGlobal])
        (binder scrI ["int"]) (MPrimAlt (MstgRep "int"))
        [ MstgAlt (MLitAlt (NumberLit "int" "0")) []
            (MCase (MVar tI) (binder (loc "v" 6) ["lifted"]) MPolyAlt
              [MstgAlt (MDataAlt intBox) [binder (loc "n" 7) ["int"]]
                (MVar (loc "n" 7))])
        , MstgAlt MDefaultAlt [] (MVar xI) ]))
    (Just [MstgRep "int"]) Nothing)

mkMod :: [MstgBind] -> MstgModule
mkMod binds = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }

good :: MstgModule
good = mkMod [ cafBind (MClosure "updatable" "caf" [] [] cafBody
                  (Just [MstgRep "lifted"]) Nothing)
             , fBind, entryBind ]

-- (+) heap_all FUN origin seam: a top entry returning a closed local
-- function. The top row packs FUNCTION flag 1 (static origin); the
-- local function's row packs FUNCTION flag 2 (dynamic origin), which
-- the RTS publishes as FUN_0_1 with the minimum-payload slop word.
-- Pre-fix both rows packed flag 0, so the local unpacked as bare FUN.
gIdent :: MstgIdent
gIdent = loc "g" 5

numericEntry :: MstgBind
numericEntry = MstgBind (binder (top "numeric") ["int"])
  (MClosure "reentrant" "caf" [] [binder xI ["int"]] (MVar xI)
    (Just [MstgRep "int"]) Nothing)

dynEntryBind :: MstgBind
dynEntryBind = MstgBind (binder (top "entry2") ["lifted"])
  (MClosure "reentrant" "caf" []
    [binder xI ["int"]]
    (MLet False
      [MstgBind (binder gIdent ["lifted"])
        (MClosure "reentrant" "caf" [] [binder (loc "y" 8) ["int"]] (MVar (loc "y" 8))
          (Just [MstgRep "int"]) Nothing)]
      (MVar gIdent))
    (Just [MstgRep "lifted"]) Nothing)

unliftedCaf, openCaf :: MstgBind
unliftedCaf = cafBind (MClosure "updatable" "caf" [] []
  (MLit (NumberLit "int" "7")) (Just [MstgRep "int"]) Nothing)
openCaf = cafBind (MClosure "updatable" "caf" [xI] [] cafBody
  (Just [MstgRep "lifted"]) Nothing)

bytesText :: [BS.ByteString] -> String
bytesText = concatMap (map (toEnum . fromEnum) . BS.unpack)

-- Packed Info rows embedded in the class bytes, for failure output.
infoRows :: String -> [String]
infoRows bytes =
  [ chunk ++ ";" | chunk <- splitSemi bytes, isRow chunk ]
  where
    isRow chunk = not (null chunk) && ',' `elem` chunk
      && all (\c -> (c >= '0' && c <= '9') || c == ',') chunk
    splitSemi [] = [[]]
    splitSemi (';' : rest) = [] : splitSemi rest
    splitSemi (c : rest) = case splitSemi rest of
      (h : t) -> (c : h) : t
      [] -> [[c]]

main :: IO ()
main = do
  case lowerProductionProgram [good] (modName ++ ".entry") of
    Left why -> die ("positive module refused (regression): " ++ why)
    Right link -> do
      let bytes = bytesText (map snd (prodClasses (plProgram link)))
          has frag = frag `isInfixOf` bytes
      let actual = "actual info rows: " ++ show (infoRows bytes)
      unless (has "0,6,0,0,0,0,0,1;") $
        die ("CAF Info must be THUNK flag=1 (closed, vacuous proof); " ++ actual)
      unless (not (has "0,6,0,0,0,0,0,0;")) $
        die ("CAF Info still packs flag 0 (regression); " ++ actual)
      unless (has "1,1,1,0,2,0,0,1;") $
        die ("f Info must be FUNCTION words=1 refs=0 formalArity=2 (void counts), flag=1 static origin; " ++ actual)
      unless (not (has "1,1,1,0,2,0,0,0;")) $
        die ("top FUNCTION Info still packs flag 0 (static origin unrecorded); " ++ actual)
      unless (has "3,6,0,0,0,0,0,1;") $
        die ("local thunk Info must be THUNK flag=1 for Thunk.of0; " ++ actual)
      unless (not (has "3,1,0,0,0,0,0,0;")) $
        die ("local thunk Info still FUNCTION kind 1 (regression); " ++ actual)
      -- Return frame slots are the saved lanes across the call to
      -- f: word param x (1 word) and thunk cell t (1 ref), packed by
      -- allocInfo in nonTailPrelude. The old zero-slot row regressed.
      unless (has "4,2,1,0,0,1,1,0;") $
        die ("return frame Info must be RETURN_POINT kind 2 slots=1,1; actual info rows: "
             ++ show (infoRows bytes))
      unless (not (has "4,2,1,0,0,0,0,0;")) $
        die ("return frame Info still packs zero slots (regression); actual info rows: "
             ++ show (infoRows bytes))
  case lowerProductionProgram [mkMod [dynEntryBind, numericEntry]] (modName ++ ".numeric") of
    Left why -> die ("dynamic-origin module refused: " ++ why)
    Right link -> do
      let bytes = bytesText (map snd (prodClasses (plProgram link)))
          has frag = frag `isInfixOf` bytes
          actual = "actual info rows: " ++ show (infoRows bytes)
      unless (has ",1,0,0,1;") $
        die ("top Info must pack FUNCTION..flag1 (static origin); " ++ actual)
      unless (has ",0,0,2;") $
        die ("local FUNCTION Info must pack flag2 (dynamic origin); " ++ actual)
      unless (not (has ",0,0,0;")) $
        die ("a FUNCTION Info still packs flag0 (origin unrecorded); " ++ actual)
  expectLeft "unlifted CAF" "unlifted CAF" unliftedCaf
  expectLeft "open CAF" "open CAF" openCaf
  putStrLn "JvmProductionLowerInfos37Check: ok"
  where
    expectLeft name needle b = case lowerProductionArchive [mkMod [b, entryBind]] of
      Right _ -> die (name ++ ": unexpectedly accepted")
      Left why -> unless (needle `isInfixOf` why) $
        die (name ++ ": refusal lacks '" ++ needle ++ "': " ++ why)
    die msg = hPutStrLn stderr msg >> exitFailure
