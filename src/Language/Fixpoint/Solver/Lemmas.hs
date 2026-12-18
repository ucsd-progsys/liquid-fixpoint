{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE PatternGuards #-}

-- | Lemmas with hypotheses and non-equational conclusions for REST.
--
-- Lemmas follow the grammar
--
-- > bexp := bexp => bexp | ECOMP <=> ECOMP | bexp && bexp | ECOMP == ECOMP | ECOMP
--
-- where an 'ECOMP' (a component) is any expression whose top-level operator
-- is none of @==@, @=>@, @<=>@, @&&@.
module Language.Fixpoint.Solver.Lemmas
  ( Polarity(..)
  , EqKind(..)
  , LemmaLoc(..)
  , BodyStep(..)
  , Side(..)
  , ComponentPath(..)
  , Component(..)
  , Atom(..)
  , Body(..)
  , Lemma(..)
  , isComponent
  , isEquality
  , lemmaFromExpr
  , exprComponents
  , atomToExpr
  , bodyToExpr
  , uncoveredVars
  ) where

import           Data.Hashable (Hashable)
import qualified Data.HashSet as S
import           GHC.Generics (Generic)
import           Text.PrettyPrint (text, ($+$), (<+>))
import           Language.Fixpoint.Types hiding (simplify)

-- | Whether a candidate occurs where it is assumed to be true or false.
data Polarity = Pos | Neg | Both
  deriving (Eq, Ord, Show, Generic)

instance Hashable Polarity

-- | @Both@ is the join: an expression occurring at both polarities.
instance Semigroup Polarity where
  p <> q | p == q    = p
         | otherwise = Both

-- | The two kinds of equality a lemma may have: @==@ and @<=>@.
data EqKind = EqEq | EqIff
  deriving (Eq, Ord, Show, Generic)

-- | Whether a component sits in the i-th hypothesis or in the conclusion.
data LemmaLoc = InHyp Int | InConcl
  deriving (Eq, Ord, Show, Generic)

-- | Steps to descend inside a hypothesis 'Body'.
data BodyStep = Ante | Cons | Conj Int
  deriving (Eq, Ord, Show, Generic)

-- | Whether a component is a whole boolean component or a side of an equality.
data Side = Whole | LeftSide | RightSide
  deriving (Eq, Ord, Show, Generic)

data ComponentPath = ComponentPath
  { cpLoc   :: LemmaLoc
  , cpSteps :: [BodyStep]
  , cpSide  :: Side
  } deriving (Eq, Ord, Show, Generic)

-- | An expression whose top-level operator is not @==@, @=>@, @<=>@ or @&&@,
-- together with its position in the lemma.
data Component = Component
  { cmpPath :: ComponentPath
  , cmpExpr :: Expr
  } deriving (Eq, Show, Generic)

-- | A hypothesis or a conclusion of a lemma.
data Atom
  = AEq EqKind Component Component
  | AComp Component
  deriving (Eq, Show, Generic)

-- | A hypothesis. Implications in a hypothesis are preserved since they
-- flip the polarity of their antecedent.
data Body
  = BImp Body Body
  | BAnd [Body]
  | BAtom Atom
  deriving (Eq, Show, Generic)

-- | @forall lemVars. lemHyps => lemConcl@.
-- Implications in the conclusion are flattened into hypotheses, top-level
-- conjunctions of hypotheses are split, and a conjunctive conclusion yields
-- one lemma per conjunct.
data Lemma = Lemma
  { lemVars  :: [(Symbol, Sort)]
  , lemHyps  :: [Body]
  , lemConcl :: Atom
  } deriving (Eq, Show, Generic)

-- | The sides of an equality (@==@ or @<=>@).
isEquality :: Expr -> Maybe (Expr, Expr)
isEquality (PAtom Eq a b) = Just (a, b)
isEquality (PIff a b)     = Just (a, b)
isEquality _              = Nothing

isComponent :: Expr -> Bool
isComponent e = case e of
  PAtom Eq _ _ -> False
  PIff _ _     -> False
  PImp _ _     -> False
  PAnd _       -> False
  _            -> True

-- | Parses a lemma body with the given quantified variables.
-- Returns one lemma per conjunct of the conclusion.
lemmaFromExpr :: [(Symbol, Sort)] -> Expr -> Either Error [Lemma]
lemmaFromExpr vs = conclusions []
  where
    conclusions :: [Body] -> Expr -> Either Error [Lemma]
    conclusions hyps e = case e of
      PImp h c -> do
        hbs <- sequence [ body (InHyp i) [] x | (i, x) <- zip [length hyps ..] (splitPAnd h) ]
        conclusions (hyps ++ hbs) c
      PAnd es  -> concat <$> mapM (conclusions hyps) es
      _        -> (\a -> [Lemma vs hyps a]) <$> atom InConcl [] e

    body :: LemmaLoc -> [BodyStep] -> Expr -> Either Error Body
    body lc st e = case e of
      PImp a c -> BImp <$> body lc (st ++ [Ante]) a <*> body lc (st ++ [Cons]) c
      PAnd es  -> BAnd <$> sequence [ body lc (st ++ [Conj i]) x | (i, x) <- zip [0 ..] es ]
      _        -> BAtom <$> atom lc st e

    atom :: LemmaLoc -> [BodyStep] -> Expr -> Either Error Atom
    atom lc st e = case isEquality e of
      Just (a, b) -> do
        ca <- side LeftSide a
        cb <- side RightSide b
        Right (AEq (if isIff e then EqIff else EqEq) ca cb)
      Nothing -> Right (AComp (Component (ComponentPath lc st Whole) e))
      where
        isIff PIff{} = True
        isIff _      = False
        side s x
          | isComponent x = Right (Component (ComponentPath lc st s) x)
          | otherwise     = Left (badSide s x e)

    badSide s x e = err dummySpan $
      text ("the " ++ sideName s ++ " side of an equality is not a component: ") <+> pprint x
      $+$ text "in the equality" <+> pprint e
    sideName RightSide = "right"
    sideName _         = "left"

-- | The components of a lemma body: the expressions at the leaves of the
-- grammar. Equality sides are returned even if they are not components.
exprComponents :: Expr -> [Expr]
exprComponents e = case e of
  PImp a b -> exprComponents a ++ exprComponents b
  PAnd es  -> concatMap exprComponents es
  _ | Just (a, b) <- isEquality e -> [a, b]
  _        -> [e]

-- | Quantified variables that cannot be instantiated by matching components.
-- Bare-variable components are not matchable, so the variables of the other
-- components must cover all the quantified variables. Each result says
-- whether the variable occurs in some bare-variable component.
uncoveredVars :: [Symbol] -> [Expr] -> [(Symbol, Bool)]
uncoveredVars vs es =
  [ (v, v `elem` bareVars) | v <- vs, not (S.member v matchableVars) ]
  where
    comps         = concatMap exprComponents es
    isBare c      = case dropECst c of { EVar _ -> True; _ -> False }
    bareVars      = [ v | c <- comps, isBare c, EVar v <- [dropECst c] ]
    matchableVars = S.unions [ syms c | c <- comps, not (isBare c) ]

atomToExpr :: Atom -> Expr
atomToExpr (AEq EqEq a b)  = PAtom Eq (cmpExpr a) (cmpExpr b)
atomToExpr (AEq EqIff a b) = PIff (cmpExpr a) (cmpExpr b)
atomToExpr (AComp c)       = cmpExpr c

bodyToExpr :: Body -> Expr
bodyToExpr (BImp a b) = PImp (bodyToExpr a) (bodyToExpr b)
bodyToExpr (BAnd xs)  = PAnd (map bodyToExpr xs)
bodyToExpr (BAtom a)  = atomToExpr a
