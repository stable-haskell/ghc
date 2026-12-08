-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Full GHC 9.14 language-extension vocabulary for the unified native
-- CLI (Phase B11). See Note [Unified native-CLI language extensions]
-- in "JarMain".
module GhcExtensions
  ( isKnownExtensionToggle
  , ghcExtensionNames
  , ghcSupportedExtensionLines
  , extensionCounterpart
  , validateExtensionFlags
  ) where

-- | Whether @name@ (the text after @-X@) is a GHC 9.14 extension
-- spelling: exactly a line of the oracle's @--supported-extensions@
-- ('ghcSupportedExtensionLines'). Language editions and safe-haskell
-- modes have no @No@ form. Total; unknown, empty and bare-@No@ names
-- answer 'False'.
isKnownExtensionToggle :: String -> Bool
isKnownExtensionToggle name = name `elem` ghcSupportedExtensionLines

-- Note [Extension conflict refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One @-X@ flag set must never both enable and disable the same
-- extension: @-XStrict@ together with @-XNoStrict@ is a contradictory
-- request, and an unknown spelling (including a bare-@No@ name or a
-- @No@-form of an edition or safe-haskell mode, which the oracle
-- lists without a counter) can never be validated. 'extensionCounterpart'
-- names the conflicting sibling of a known toggle, if it has one:
-- editions and safe-haskell modes ('nonNegatable') have none, and
-- @NoJavaScriptFFI@ has none either (its positive form is absent on
-- this platform while the @No@-form is listed). 'validateExtensionFlags'
-- checks a whole set fail-closed in one left-to-right pass: empty
-- names, unknown names, and positive\/negative pairs present together
-- all refuse with the offender named, so a contradictory or misspelled
-- set is rejected before any flag reaches the frontend. Exact
-- duplicates are benign and admit. Every function here is pure and
-- total: no spawn, no file reads, no partial functions.

-- | The conflicting sibling of a known extension toggle, if it has
-- one: @Just@ the @No@-form for a negatable positive, @Just@ the
-- positive form for a @No@-form, and @Nothing@ for editions,
-- safe-haskell modes, and other toggles without a counter (such as
-- @NoJavaScriptFFI@). Total: unknown names answer 'Nothing'.
-- See Note [Extension conflict refusal].
extensionCounterpart :: String -> Maybe String
extensionCounterpart name
  | take 2 name == "No" && drop 2 name `elem` negatablePositives =
      Just (drop 2 name)
  | ("No" ++ name) `elem` ghcSupportedExtensionLines =
      Just ("No" ++ name)
  | otherwise = Nothing
  where
    negatablePositives = [entry | entry <- ghcExtensionNames, not (entry `elem` nonNegatable)]

-- | Fail-closed validation of one @-X@ flag set (bare names, without
-- the @-X@ prefix) in input order: an empty name refuses, an unknown
-- name refuses naming the spelling, and a positive\/negative pair
-- present together refuses naming both spellings. Success answers the
-- validated names unchanged (exact duplicates admit). Total.
-- See Note [Extension conflict refusal].
validateExtensionFlags :: [String] -> Either String [String]
validateExtensionFlags names =
  case goStrict (Right []) names of
    Left why -> Left why
    Right revValidated -> Right (reverse revValidated)
  where
    -- Total explicit strict left walk (INV-QUAL-004): complete @[]@ /
    -- @(:)@ patterns with a @seq@-forced accumulator, the same order
    -- and verdict as the old qualified @Data.List.foldl'@ walk.
    goStrict :: Either String [String] -> [String] -> Either String [String]
    goStrict acc [] = acc
    goStrict acc (name : rest) =
      let acc' = step acc name
      in acc' `seq` goStrict acc' rest
    step acc name = case acc of
      Left why -> Left why
      Right seen -> case checkOne seen name of
        Left why -> Left why
        Right () -> Right (name : seen)
    checkOne seen name
      | null name =
          Left "empty language extension name refuses (-X needs a nonempty extension name)"
      | not (isKnownExtensionToggle name) =
          Left ("unknown language extension: -X" ++ name)
      | otherwise = case extensionCounterpart name of
          Nothing -> Right ()
          Just other
            | other `elem` seen ->
                Left ("conflicting language extensions: -X" ++ other ++ " and -X" ++ name)
            | otherwise -> Right ()

-- | The pinned oracle's @ghc --supported-extensions@ (and, identically,
-- @--supported-languages@) output, one entry per element and in the
-- oracle's order. See Note [Unified native-CLI extension probes].
--
-- Note [Unified native-CLI extension probes]
-- The oracle lists every extension followed by its @No@ counter,
-- except editions and safe-haskell modes ('nonNegatable'), which have
-- no counter. @JavaScriptFFI@ is the one extension whose positive form
-- is absent on this (non-JavaScript) platform while @NoJavaScriptFFI@
-- is still listed, directly after @NoGHCForeignImportPrim@. We derive
-- the lines from 'ghcExtensionNames' so the @-X@ validator and both
-- probes share one source and cannot drift; the triad compares the
-- probe against the oracle byte for byte. @--supported-languages@ is
-- the same list in the oracle, not the four editions alone.
ghcSupportedExtensionLines :: [String]
ghcSupportedExtensionLines = concatMap expand ghcExtensionNames
  where
    expand n
      | n `elem` nonNegatable = [n]
      | n == "GHCForeignImportPrim" = [n, "No" ++ n, "NoJavaScriptFFI"]
      | otherwise = [n, "No" ++ n]

-- | Editions and safe-haskell modes: @-XNoHaskell2010@ is not a flag.
nonNegatable :: [String]
nonNegatable =
  ["Haskell98", "Haskell2010", "GHC2021", "GHC2024", "Unsafe", "Trustworthy", "Safe"]

-- | Positive extension names, from the pinned oracle's
-- @ghc --supported-extensions@ (GHC 9.14) minus the @No@ counters.
ghcExtensionNames :: [String]
ghcExtensionNames =
  [ "Haskell98"
  , "Haskell2010"
  , "GHC2021"
  , "GHC2024"
  , "Unsafe"
  , "Trustworthy"
  , "Safe"
  , "CPP"
  , "OverlappingInstances"
  , "UndecidableInstances"
  , "IncoherentInstances"
  , "UndecidableSuperClasses"
  , "MonomorphismRestriction"
  , "MonoLocalBinds"
  , "DeepSubsumption"
  , "RelaxedPolyRec"
  , "ExtendedDefaultRules"
  , "NamedDefaults"
  , "ForeignFunctionInterface"
  , "UnliftedFFITypes"
  , "InterruptibleFFI"
  , "CApiFFI"
  , "GHCForeignImportPrim"
  , "ParallelArrays"
  , "Arrows"
  , "TemplateHaskell"
  , "TemplateHaskellQuotes"
  , "QualifiedDo"
  , "QuasiQuotes"
  , "ImplicitParams"
  , "ImplicitPrelude"
  , "ScopedTypeVariables"
  , "PatternSignatures"
  , "AllowAmbiguousTypes"
  , "UnboxedTuples"
  , "UnboxedSums"
  , "UnliftedNewtypes"
  , "UnliftedDatatypes"
  , "BangPatterns"
  , "TypeFamilies"
  , "TypeFamilyDependencies"
  , "TypeInType"
  , "OverloadedStrings"
  , "OverloadedLists"
  , "NumDecimals"
  , "DisambiguateRecordFields"
  , "RecordWildCards"
  , "NamedFieldPuns"
  , "RecordPuns"
  , "ViewPatterns"
  , "OrPatterns"
  , "GADTs"
  , "GADTSyntax"
  , "NPlusKPatterns"
  , "DoAndIfThenElse"
  , "BlockArguments"
  , "RebindableSyntax"
  , "ConstraintKinds"
  , "PolyKinds"
  , "DataKinds"
  , "TypeData"
  , "InstanceSigs"
  , "ApplicativeDo"
  , "LinearTypes"
  , "RequiredTypeArguments"
  , "StandaloneDeriving"
  , "DeriveDataTypeable"
  , "AutoDeriveTypeable"
  , "DeriveFunctor"
  , "DeriveTraversable"
  , "DeriveFoldable"
  , "DeriveGeneric"
  , "DefaultSignatures"
  , "DeriveAnyClass"
  , "DeriveLift"
  , "DerivingStrategies"
  , "DerivingVia"
  , "TypeSynonymInstances"
  , "FlexibleContexts"
  , "FlexibleInstances"
  , "ConstrainedClassMethods"
  , "MultiParamTypeClasses"
  , "NullaryTypeClasses"
  , "FunctionalDependencies"
  , "UnicodeSyntax"
  , "ExistentialQuantification"
  , "MagicHash"
  , "EmptyDataDecls"
  , "KindSignatures"
  , "RoleAnnotations"
  , "ParallelListComp"
  , "TransformListComp"
  , "MonadComprehensions"
  , "GeneralizedNewtypeDeriving"
  , "GeneralisedNewtypeDeriving"
  , "RecursiveDo"
  , "DoRec"
  , "PostfixOperators"
  , "TupleSections"
  , "PatternGuards"
  , "LiberalTypeSynonyms"
  , "RankNTypes"
  , "Rank2Types"
  , "PolymorphicComponents"
  , "ImpredicativeTypes"
  , "TypeOperators"
  , "ExplicitNamespaces"
  , "PackageImports"
  , "ExplicitForAll"
  , "AlternativeLayoutRule"
  , "AlternativeLayoutRuleTransitional"
  , "DatatypeContexts"
  , "NondecreasingIndentation"
  , "RelaxedLayout"
  , "TraditionalRecordSyntax"
  , "LambdaCase"
  , "MultiWayIf"
  , "BinaryLiterals"
  , "NegativeLiterals"
  , "HexFloatLiterals"
  , "DuplicateRecordFields"
  , "OverloadedLabels"
  , "EmptyCase"
  , "PatternSynonyms"
  , "PartialTypeSignatures"
  , "NamedWildCards"
  , "StaticPointers"
  , "TypeApplications"
  , "Strict"
  , "StrictData"
  , "EmptyDataDeriving"
  , "NumericUnderscores"
  , "QuantifiedConstraints"
  , "StarIsType"
  , "ImportQualifiedPost"
  , "CUSKs"
  , "StandaloneKindSignatures"
  , "LexicalNegation"
  , "FieldSelectors"
  , "OverloadedRecordDot"
  , "OverloadedRecordUpdate"
  , "TypeAbstractions"
  , "ExtendedLiterals"
  , "ListTuplePuns"
  , "MultilineStrings"
  , "ExplicitLevelImports"
  , "ImplicitStagePersistence"
  ]
