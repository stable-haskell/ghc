-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Utils/Fingerprint.hs lines 48-50
-- stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- See Note [Repeated -optP hashing]
fingerprintStrings :: [String] -> Fingerprint
fingerprintStrings ss = fingerprintFingerprints $ map fingerprintString ss
