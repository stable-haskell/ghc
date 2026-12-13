-- SPDX-License-Identifier: Apache-2.0
-- See Note [Class-Bound Forwarding Evidence] in JvmEmitVerify.
-- A.f k x = B.g k x, B.g k x = k x, C.h k x = x.  Only the last
-- function fixes the result to an Int#. Rewire the import slot in
-- A's metadata without touching its marked signature or any class.
module Main (main) where

import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import JarWriter (writeJar)
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower (lowerProductionArchiveWith)
import qualified LinkMetadata as LM
import MstgAst
import PkgCasFormat (utf8Encode)

unitName :: String
unitName = "wire130"

top :: String -> String -> MstgIdent
top owner name = MstgIdent (Just unitName) (Just owner) "v" name Nothing Nothing

k, x :: MstgIdent
k = MstgIdent Nothing Nothing "v" "k" Nothing (Just 1)
x = MstgIdent Nothing Nothing "v" "x" Nothing (Just 2)

worker :: String -> String -> MstgExpr -> Maybe [MstgRep] -> MstgModule
worker owner name body reps =
  MstgModule unitName owner "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [binding]]
  where
    params = [MstgBinder k [MstgRep "lifted"] Nothing, MstgBinder x [MstgRep "int"] Nothing]
    binding = MstgBind (MstgBinder (top owner name) [] Nothing)
      (MClosure "reentrant" "current" [] params body reps Nothing)

redirect :: LM.Manifest -> Either String LM.Manifest
redirect m
  | LM.manifestModule m /= "A" = Right m
  | otherwise = case (LM.manifestImports m, LM.manifestBindings m) of
      ([i], [b])
        | LM.bindingKind b == LM.KindForwardFunction
        , LM.identModule (LM.importId i) == "B"
        , LM.identName (LM.importId i) == "g"
        , LM.importId i `elem` LM.bindingRefs b ->
          let h = (LM.importId i) {LM.identModule = "C", LM.identName = "h"}
              hImport = i {LM.importId = h, LM.importResultReps = Just ["int"]}
          in Right m {LM.manifestImports = [hImport], LM.manifestBindings = [b {LM.bindingRefs = [h]}]}
      _ -> Left ("unexpected forwarding fixture: " ++ LM.encodeManifest m)

repack :: [(String, BS.ByteString)] -> [LM.Manifest] -> Either String BS.ByteString
repack classes ms = writeJar Nothing
  ([(owner ++ ".class", bs) | (owner, bs) <- classes]
   ++ [(LM.manifestClass m ++ ".link.json", utf8Encode (LM.encodeManifest m)) | m <- ms])

check :: Either String ()
check = do
  (classes, jar) <- lowerProductionArchiveWith []
    [ worker "A" "f" (MApp (top "B" "g") [MVarArg k, MVarArg x]) Nothing
    , worker "B" "g" (MApp k [MVarArg x]) Nothing
    , worker "C" "h" (MVar x) (Just [MstgRep "int"]) ]
  ms <- readProductionBootIndex jar
  clean <- repack classes ms >>= readProductionBootIndex
  if clean /= ms then Left "changed clean archive" else Right ()
  rewired <- mapM redirect ms
  if rewired == ms then Left "no import changed" else Right ()
  forged <- repack classes rewired
  case readProductionBootIndex forged of
    Left why | "GhcForwarders payload does not match" `isInfixOf` why -> Right ()
             | otherwise -> Left why
    Right _ -> Left "accepted redirected import on a proven forwarding path"

main :: IO ()
main = either fail (const (putStrLn "PASS cross-module forwarding and import substitution refusal")) check
