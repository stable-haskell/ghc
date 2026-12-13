-- SPDX-License-Identifier: Apache-2.0
-- | Triad for class-level forwarding evidence: archive producer emits
-- exactly one @GhcForwarders@ attribute (SHA-256 of the manifest)
-- iff the module manifest has 'LM.KindForwardFunction' rows; ordinary
-- classes/programs have none and @BootstrapMethods@ is unaffected.
-- (-) missing/conflicting forwarder fields refuse.
module Main (main) where
import Control.Monad (unless)
import Data.Char (chr)
import PkgCasFormat (utf8Encode)
import PkgCasHash (sha256)
import MstgAst
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower (ProductionLink (..), ProductionProgram (..), lowerProductionArchiveWith, lowerProductionProgram)
import qualified LinkMetadata as LM
import qualified Data.ByteString as BS
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName = "u125"
libMod = "Class125Lib"
mainMod = "Class125Main"
plainMod = "Class125Plain"
entryName = mainMod ++ ".entry"
topFor m n = MstgIdent (Just unitName) (Just m) "v" n Nothing Nothing
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
kId = loc "k" 1
sId = loc "s" 2
xId = loc "x" 3
binder i r = MstgBinder i [MstgRep r] Nothing
closureBind topN n binders body reps = MstgBind (MstgBinder (topN n) [] Nothing) (MClosure "reentrant" "current" [] binders body (map MstgRep <$> reps) Nothing)
var = MVarArg
fwdR = closureBind (topFor libMod) "fwdr" [binder kId "lifted", binder sId "lifted"] (MApp kId [var sId]) Nothing
fwdW = closureBind (topFor libMod) "fwdw" [binder kId "lifted", binder xId "int"] (MApp kId [var xId]) Nothing
plainBind = closureBind (topFor plainMod) "plain" [binder xId "int"] (MVar xId) (Just ["int"])
entryBind = MstgBind (MstgBinder (topFor mainMod "entry") [] Nothing) (MClosure "reentrant" "current" [] [binder xId "int"] (MOp (MPrimOp "+#") [var xId, MLitArg (NumberLit "int" "1")] [MstgRep "int"] Nothing) (Just [MstgRep "int"]) Nothing)
mkMod m binds = MstgModule unitName m "jvm25" "3.0" [] [] [] [] [] [MBindGroup False binds]
libModule = mkMod libMod [fwdR, fwdW]
plainModule = mkMod plainMod [plainBind]
archiveR = lowerProductionArchiveWith [] [libModule, plainModule]
producerMans = archiveR >>= (\(_, jar) -> readProductionBootIndex jar)
libEvidence = producerMans >>= \mans -> case [LM.forwardingEvidence mf | mf <- mans, LM.manifestModule mf == libMod] of
  (e : _) -> e
  [] -> Left "lib manifest missing"
standaloneClasses = case lowerProductionProgram [libModule, mkMod mainMod [entryBind]] entryName of
  Left why -> Left why
  Right link -> Right (prodClasses (plProgram link))
u2 bs i = fromIntegral (BS.index bs i) * 256 + fromIntegral (BS.index bs (i + 1))
u4 bs i = u2 bs i * 65536 + u2 bs (i + 2)
skipCp _ count idx pos acc | idx > count = Right (acc, pos)
skipCp bs count idx pos acc
  | t == 1 = let len = u2 bs (pos + 1)
                 txt = map (chr . fromIntegral) (BS.unpack (BS.take len (BS.drop (pos + 3) bs)))
             in skipCp bs count (idx + 1) (pos + 3 + len) ((idx, txt) : acc)
  | t == 5 || t == 6 = skipCp bs count (idx + 2) (pos + 9) acc
  | t == 15 = skipCp bs count (idx + 1) (pos + 4) acc
  | t `elem` [7, 8, 16, 19, 20] = skipCp bs count (idx + 1) (pos + 3) acc
  | t `elem` [3, 4, 9, 10, 11, 12, 17, 18] = skipCp bs count (idx + 1) (pos + 5) acc
  | otherwise = Left ("bad cp tag " ++ show t)
  where t = BS.index bs pos
skipMembers bs pos = go (pos + 2) (u2 bs pos)
  where
    go p 0 = Right p
    go p k = go (skipAttrs (p + 8) (u2 bs (p + 6))) (k - 1)
    skipAttrs p 0 = p
    skipAttrs p a = skipAttrs (p + 6 + u4 bs (p + 2)) (a - 1)
classAttrs bs = case BS.unpack (BS.take 4 bs) of
  [0xCA, 0xFE, 0xBA, 0xBE] -> do
    (utf8s, pos0) <- skipCp bs (u2 bs 8 - 1) 1 10 []
    pos2 <- skipMembers bs (pos0 + 8 + 2 * u2 bs (pos0 + 6))
    pos3 <- skipMembers bs pos2
    Right (goAttrs (pos3 + 2) (u2 bs pos3) utf8s)
  _ -> Left "bad class magic"
  where
    goAttrs _ 0 _ = []
    goAttrs p k utf8s = (name, BS.take len (BS.drop (p + 6) bs)) : goAttrs (p + 6 + len) (k - 1) utf8s
      where
        len = u4 bs (p + 2)
        name = case lookup (u2 bs p) utf8s of { Just s -> s; Nothing -> "?" }
libOwner = "hs/u125/Class125Lib"
plainOwner = "hs/u125/Class125Plain"
attrsIn rowsE owner = rowsE >>= \rows -> case lookup owner rows of
  Just bytes -> classAttrs bytes
  Nothing -> Left ("missing class " ++ owner)
attrPayloads name (Right attrs) = map (map (chr . fromIntegral) . BS.unpack) [p | (n, p) <- attrs, n == name]
attrPayloads _ (Left _) = []
absent (Right attrs) = all ((/= "GhcForwarders") . fst) attrs
absent (Left _) = False
libAttrs = attrsIn (fmap fst archiveR) libOwner
plainAttrs = attrsIn (fmap fst archiveR) plainOwner
libStandaloneAttrs = attrsIn standaloneClasses libOwner
fwdRow name label arity reps = LM.Binding (LM.Identity "binding" unitName libMod name "v" Nothing Nothing) [] LM.KindForwardFunction label arity reps Nothing Nothing Nothing
fwdRRow = fwdRow "fwdr" (Just 1) (Just 2) (Just ["lifted", "lifted"])
fwdWRow = fwdRow "fwdw" (Just 2) (Just 2) (Just ["lifted", "int"])
plainRow = (fwdRow "plainf" (Just 9) (Just 1) (Just ["int"])) {LM.bindingKind = LM.KindFunction}
handMan rows = LM.Manifest unitName libMod libOwner rows [] [] [] []
expectedEvidence = LM.encodeManifest (handMan [fwdWRow, plainRow, fwdRRow])
isLeftE (Left _) = True
isLeftE (Right _) = False
badRow f = LM.forwardingEvidence (handMan [f fwdRRow])
checks =
  [ ("R+archive-forwarder-class-evidence", case libEvidence of { Right (Just ev) -> attrPayloads "GhcForwarders" libAttrs == [map (chr . fromIntegral) (BS.unpack (sha256 (utf8Encode ev)))]; _ -> False })
  , ("+forwarding-evidence-canonical-order", LM.forwardingEvidence (handMan [fwdWRow, plainRow, fwdRRow]) == Right (Just expectedEvidence)
      && LM.forwardingEvidence (handMan [fwdRRow, plainRow, fwdWRow]) /= Right (Just expectedEvidence))
  , ("+forwarding-evidence-none-without-forwarders", LM.forwardingEvidence (handMan [plainRow]) == Right Nothing)
  , ("+plain-class-no-ghcforwarders", absent plainAttrs)
  , ("+standalone-program-no-ghcforwarders", absent libStandaloneAttrs)
  , ("+bootstrapmethods-unaffected", length (attrPayloads "BootstrapMethods" libAttrs) == 1 && length (attrPayloads "BootstrapMethods" plainAttrs) == 1)
  , ("-missing-label-refuses", isLeftE (badRow (\b -> b {LM.bindingLabel = Nothing})))
  , ("-missing-arity-refuses", isLeftE (badRow (\b -> b {LM.bindingArity = Nothing})))
  , ("-missing-arg-reps-refuses", isLeftE (badRow (\b -> b {LM.bindingArgReps = Nothing})))
  , ("-result-reps-refuses", isLeftE (badRow (\b -> b {LM.bindingResultReps = Just ["lifted"]})))
  , ("-negative-label-refuses", isLeftE (badRow (\b -> b {LM.bindingLabel = Just (-1)})))
  , ("-arity-zero-refuses", isLeftE (badRow (\b -> b {LM.bindingArity = Just 0})))
  , ("-arity-below-physical-refuses", isLeftE (badRow (\b -> b {LM.bindingArity = Just 1})))
  , ("-bogus-rep-refuses", isLeftE (badRow (\b -> b {LM.bindingArgReps = Just ["bogus"]})))
  , ("-duplicate-forwarder-refuses", isLeftE (LM.forwardingEvidence (handMan [fwdRRow, fwdRRow])))
  ]
main = do
  mapM_ (either (hPutStrLn stderr) (const (pure ()))) [libAttrs, plainAttrs, libStandaloneAttrs]
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  mapM_ (\(n, ok) -> if ok then putStrLn ("PASS " ++ n) else pure ()) checks
  unless (null failures) exitFailure
  putStrLn ("JvmProductionClass125Check ok=" ++ show (length checks))
