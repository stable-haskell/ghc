{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE QuantifiedConstraints #-}

module Language.Haskell.Syntax.BooleanFormula(
  BooleanFormula(..), LBooleanFormula,
  mkVar, mkFalse, mkTrue, mkBool, mkAnd, mkOr
  ) where

import Prelude hiding ( init, last )
#if !defined(__MHS__)
import Data.List ( nub )
#endif
import Language.Haskell.Syntax.Extension (XRec, UnXRec (..), LIdP)


-- types
type LBooleanFormula p = XRec p (BooleanFormula p)
data BooleanFormula p = Var (LIdP p) | And [LBooleanFormula p] | Or [LBooleanFormula p]
                      | Parens (LBooleanFormula p)

-- instances
deriving instance (Eq (LIdP p), Eq (LBooleanFormula p)) => Eq (BooleanFormula p)

-- smart constructors
-- see note [Simplification of BooleanFormulas]
mkVar :: LIdP p -> BooleanFormula p
mkVar = Var

mkFalse, mkTrue :: BooleanFormula p
mkFalse = Or []
mkTrue = And []

-- Convert a Bool to a BooleanFormula
mkBool :: Bool -> BooleanFormula p
mkBool False = mkFalse
mkBool True  = mkTrue

-- Make a conjunction, and try to simplify
mkAnd :: forall p. (UnXRec p, Eq (LIdP p)
#if !defined(__MHS__)
                   , Eq (LBooleanFormula p)
#endif
                   ) => [LBooleanFormula p] -> BooleanFormula p
#if defined(__MHS__)
-- 'nub' needs Eq (LBooleanFormula p), i.e. Eq (XRec p (BooleanFormula p)).
-- That constraint and Eq (BooleanFormula p) chase each other through the
-- XRec type family, which MicroHs will not reduce. Walk the nodes instead.
mkAnd = maybe mkFalse (mkAnd' . nubBF . concat) . mapM fromAnd
#else
mkAnd = maybe mkFalse (mkAnd' . nub . concat) . mapM fromAnd
#endif
  where
  -- See Note [Simplification of BooleanFormulas]
  fromAnd :: LBooleanFormula p -> Maybe [LBooleanFormula p]
#if defined(__MHS__)
  -- MicroHs cannot decompose the 'XRec p' type family application to
  -- infer the result of 'unXRec @p', so pin it explicitly; same meaning.
  fromAnd bf = case (unXRec @p bf :: BooleanFormula p) of
#else
  fromAnd bf = case unXRec @p bf of
#endif
    (And xs) -> Just xs
     -- assume that xs are already simplified
     -- otherwise we would need: fromAnd (And xs) = concat <$> traverse fromAnd xs
    (Or [])  -> Nothing
     -- in case of False we bail out, And [..,mkFalse,..] == mkFalse
    _        -> Just [bf]
#if defined(__MHS__)
  mkAnd' [x] = (unXRec @p x :: BooleanFormula p)
#else
  mkAnd' [x] = unXRec @p x
#endif
  mkAnd' xs = And xs

mkOr :: forall p. (UnXRec p, Eq (LIdP p)
#if !defined(__MHS__)
                  , Eq (LBooleanFormula p)
#endif
                  ) => [LBooleanFormula p] -> BooleanFormula p
#if defined(__MHS__)
mkOr = maybe mkTrue (mkOr' . nubBF . concat) . mapM fromOr
#else
mkOr = maybe mkTrue (mkOr' . nub . concat) . mapM fromOr
#endif
  where
  -- See Note [Simplification of BooleanFormulas]
#if defined(__MHS__)
  -- As in fromAnd above: pin the 'unXRec @p' result for MicroHs.
  fromOr bf = case (unXRec @p bf :: BooleanFormula p) of
#else
  fromOr bf = case unXRec @p bf of
#endif
    (Or xs)  -> Just xs
    (And []) -> Nothing
    _        -> Just [bf]
#if defined(__MHS__)
  mkOr' [x] = (unXRec @p x :: BooleanFormula p)
#else
  mkOr' [x] = unXRec @p x
#endif
  mkOr' xs = Or xs

#if defined(__MHS__)
-- Structural equality for the 'nub' in mkAnd/mkOr. Wrapper locations are
-- not compared; atom locations still are, through Eq (LIdP p).
nubBF :: forall p. (UnXRec p, Eq (LIdP p)) => [LBooleanFormula p] -> [LBooleanFormula p]
nubBF = go []
  where
    go _ [] = []
    go seen (x:xs)
      | any (eqBF x) seen = go seen xs
      | otherwise         = x : go (x : seen) xs

    eqBF :: LBooleanFormula p -> LBooleanFormula p -> Bool
    eqBF x y = eqF (unXRec @p x :: BooleanFormula p) (unXRec @p y :: BooleanFormula p)

    eqF :: BooleanFormula p -> BooleanFormula p -> Bool
    eqF (Var a)    (Var b)    = a == b
    eqF (And xs)   (And ys)   = eqList xs ys
    eqF (Or xs)    (Or ys)    = eqList xs ys
    eqF (Parens a) (Parens b) = eqBF a b
    eqF _          _          = False

    eqList :: [LBooleanFormula p] -> [LBooleanFormula p] -> Bool
    eqList []     []     = True
    eqList (a:as) (b:bs) = eqBF a b && eqList as bs
    eqList _      _      = False
#endif
