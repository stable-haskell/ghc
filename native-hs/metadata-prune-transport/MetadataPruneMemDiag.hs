{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Default-off memory-diagnostic accounting for the metadata prune
-- transport. Pure helpers only: no 'IO', no timing hooks, no transport
-- imports. The integrator wires these behind
-- @GHC_JVM_METADATA_PRUNE_MEMDIAG=1@ in @MetadataPruneMain@; this module
-- never activates itself.
module MetadataPruneMemDiag
  ( memDiagEnvVar
  , parseMemDiagFlag
  , decodedTotalCap
  , DocAccount (..)
  , accountLinkDoc
  , docTransientBytes
  , sumDocAccounts
  , outerTextBytes
  , outerRetainedBytes
  , ResidencySplit (..)
  , decomposeResidency
  , OOMDriver (..)
  , classifyDriver
  , renderMemDiagLine
  , renderMemDiagVerdict
  ) where

-- | Opt-in environment variable. Only the exact value @"1" enables the
-- integrator-wired diagnostic lines; every other value keeps the CLI
-- byte-identical to the default path.
memDiagEnvVar :: String
memDiagEnvVar = "GHC_JVM_METADATA_PRUNE_MEMDIAG"

-- | Flag parser mirroring 'parseTimingFlag': opt-in and default-off.
parseMemDiagFlag :: Maybe String -> Bool
parseMemDiagFlag (Just "1") = True
parseMemDiagFlag _ = False

-- | Mirror of 'decodedDocumentTotalCap': the validated entry-plus-links
-- decoded total never exceeds 64 MiB, so retained owned copies plus
-- skeletons are bounded by this even before slimming.
decodedTotalCap :: Integer
decodedTotalCap = 64 * 1024 * 1024

-- | Per-link owned-byte account. 'docOwnedBytes' always equals
-- 'docDecodedBytes': 'Text.copy' preserves length, it only severs the
-- slice-sharing link to the outer buffer. 'docSkeletonBytes' never
-- exceeds 'docFullBytes': slimming only drops fields.
data DocAccount = DocAccount
  { docLexemeBytes :: !Integer
  , docDecodedBytes :: !Integer
  , docOwnedBytes :: !Integer
  , docSkeletonBytes :: !Integer
  , docFullBytes :: !Integer
  } deriving (Eq, Show)

-- | Build one link account. The owned-copy identity (@owned == decoded@)
-- is enforced here so call sites cannot misreport it.
accountLinkDoc :: Integer -> Integer -> Integer -> Integer -> DocAccount
accountLinkDoc lexemeBytes decodedBytes skeletonBytes fullBytes =
  DocAccount lexemeBytes decodedBytes decodedBytes skeletonBytes fullBytes

-- | Per-link transient lower bound for the @decode_size@ stage: the
-- envelope decode materializes one fresh 'Text' and the caller keeps one
-- owned copy, before parsing or rendering allocate.
docTransientBytes :: DocAccount -> Integer
docTransientBytes account = docDecodedBytes account + docOwnedBytes account

-- | Retained totals across the first pass: owned copies plus skeletons.
sumDocAccounts :: [DocAccount] -> (Integer, Integer)
sumDocAccounts accounts =
  (sum (map docOwnedBytes accounts), sum (map docSkeletonBytes accounts))

-- | Decoded outer buffer estimate: strict 'Text' is UTF-16, so BMP text
-- costs two bytes per character. Envelope lexemes are slices sharing
-- this buffer, so they pin it without adding to it.
outerTextBytes :: Integer -> Integer
outerTextBytes rawBytes = 2 * rawBytes

-- | Bytes the outer envelope pins across the whole first pass: the raw
-- input plus its decoded 'Text'. Held because the timed-plan binding
-- keeps @outerValue@ alive through indexing, reachability and rendering,
-- and 'forceTransportOuter' is a no-op on 'Right' by checked contract.
outerRetainedBytes :: Integer -> Integer
outerRetainedBytes rawBytes = rawBytes + outerTextBytes rawBytes

-- | Residency decomposition at a @decode_size@ failure point.
data ResidencySplit = ResidencySplit
  { splitOuter :: !Integer
  , splitCopies :: !Integer
  , splitSkeletons :: !Integer
  , splitTransient :: !Integer
  } deriving (Eq, Show)

-- | Split residency into outer retention, retained copies, retained
-- skeletons, and the current link transient. Copies and skeletons are
-- bounded by 'decodedTotalCap'; any residency far above the cap plus one
-- link transient is outer-envelope retention by elimination.
decomposeResidency :: Integer -> [DocAccount] -> DocAccount -> ResidencySplit
decomposeResidency rawBytes prior current =
  let (copies, skeletons) = sumDocAccounts prior
  in ResidencySplit
    { splitOuter = outerRetainedBytes rawBytes
    , splitCopies = copies
    , splitSkeletons = skeletons
    , splitTransient = docTransientBytes current
    }

-- | OOM driver verdict from a residency split.
data OOMDriver
  = OuterEnvelopeDriver
  | InnerAstDriver
  | TransientDecodeDriver
  | BalancedDriver
  deriving (Eq, Show)

-- | The outer envelope wins whenever it alone exceeds everything the
-- inner pass can retain (copies plus skeletons plus one transient).
-- Inner-AST retention wins only when copies plus skeletons exceed the
-- outer pin plus the transient.
classifyDriver :: ResidencySplit -> OOMDriver
classifyDriver split
  | splitOuter split > splitCopies split + splitSkeletons split + splitTransient split =
      OuterEnvelopeDriver
  | splitCopies split + splitSkeletons split > splitOuter split + splitTransient split =
      InnerAstDriver
  | splitTransient split >= splitOuter split && splitTransient split >= splitCopies split + splitSkeletons split =
      TransientDecodeDriver
  | otherwise = BalancedDriver

-- | Diagnostic line format for the integrator-wired stderr emission.
renderMemDiagLine :: String -> Integer -> Integer -> String
renderMemDiagLine phase inputBytes outputBytes =
  "metadata-prune-memdiag: phase=" ++ phase
    ++ " input_bytes=" ++ show inputBytes
    ++ " output_bytes=" ++ show outputBytes

-- | Verdict line format: the classifier outcome with the four split
-- components that produced it.
renderMemDiagVerdict :: OOMDriver -> ResidencySplit -> String
renderMemDiagVerdict driver split =
  "metadata-prune-memdiag: verdict=" ++ show driver
    ++ " outer=" ++ show (splitOuter split)
    ++ " copies=" ++ show (splitCopies split)
    ++ " skeletons=" ++ show (splitSkeletons split)
    ++ " transient=" ++ show (splitTransient split)
