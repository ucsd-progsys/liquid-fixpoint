{-# LANGUAGE DeriveGeneric #-}

-- | The polarity of expressions, shared by "Language.Fixpoint.Solver.Rewrite"
-- and "Language.Fixpoint.Solver.Lemmas".
module Language.Fixpoint.Solver.Polarity (Polarity(..)) where

import Data.Hashable (Hashable)
import GHC.Generics (Generic)

-- | Whether a candidate occurs where it is assumed to be true or false.
-- @Both@ is the join: an expression occurring at both polarities.
data Polarity = Pos | Neg | Both
  deriving (Eq, Ord, Show, Generic)

instance Hashable Polarity

instance Semigroup Polarity where
  p <> q | p == q    = p
         | otherwise = Both
