-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Full GHC 9.14 language-extension vocabulary for the unified native
-- CLI (Phase B11). See Note [Unified native-CLI language extensions]
-- in "JarMain".
module GhcExtensions
  ( isKnownExtensionToggle
  , ghcExtensionNames
  , ghcSupportedExtensionLines
  ) where

-- | Whether @name@ (the text after @-X@) is a GHC 9.14 extension
-- spelling: exactly a line of the oracle's @--supported-extensions@
-- ('ghcSupportedExtensionLines'). Language editions and safe-haskell
-- modes have no @No@ form. Total; unknown, empty and bare-@No@ names
-- answer 'False'.
isKnownExtensionToggle :: String -> Bool
isKnownExtensionToggle name = name `elem` ghcSupportedExtensionLines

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
