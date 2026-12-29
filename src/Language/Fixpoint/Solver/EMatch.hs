-- | E-matching: finds the instances of a pattern in an 'EGraph', modulo the
-- equalities recorded in the graph.
--
-- A pattern is an expression where some variables (the pattern variables)
-- stand for arbitrary terms. A pattern variable is bound to an equivalence
-- class, so a repeated variable requires its occurrences to match
-- equivalent terms, not just syntactically equal ones.
--
-- The matcher mirrors 'Language.Fixpoint.Solver.Rewrite.matchExpr':
--
-- * casts in the pattern are ignored, and casts in the graph are looked
--   through when matching a non-variable pattern;
-- * module qualifiers of symbols are ignored;
-- * type arguments of type applications are ignored.
--
-- Limitations (matches that are not found, never wrong matches):
--
-- * A pattern variable in function position (@f x@ with @f@ a pattern
--   variable) is not supported.
-- * Patterns under binders (lambdas, quantifiers, lets) are not supported,
--   since the graph keeps those expressions opaque.
-- * There is no matching modulo theories: associativity, commutativity or
--   arithmetic facts are only used if they are merges in the graph.
--
-- The graph must have been rebuilt.
module Language.Fixpoint.Solver.EMatch
  ( ClassSubst
  , ematchAt
  , ematchAtWith
  , ematchAll
  , ematchSubst
  , substFromClasses
  ) where

import           Control.Monad (foldM)
import qualified Data.HashMap.Strict as HM
import qualified Data.Map as Map
import           Data.Map (Map)
import qualified Data.Set as Set
import           Language.Fixpoint.Solver.EGraph (ClassId, EGraph, ENode(..), Head(..))
import qualified Language.Fixpoint.Solver.EGraph as EG
import           Language.Fixpoint.Types

-- | Bindings of pattern variables to classes.
type ClassSubst = Map Symbol ClassId

-- | All the ways of matching the pattern against the members of a class.
ematchAt :: [Symbol] -> Expr -> ClassId -> EGraph -> [ClassSubst]
ematchAt vs pat c g = ematchAtWith vs Map.empty pat c g

-- | Like 'ematchAt', but extends the given bindings.
ematchAtWith :: [Symbol] -> ClassSubst -> Expr -> ClassId -> EGraph -> [ClassSubst]
ematchAtWith vs su0 pat c0 g = dedup (go [] su0 pat c0)
  where
    dedup = Set.toList . Set.fromList

    go :: [ClassId] -> ClassSubst -> Expr -> ClassId -> [ClassSubst]
    go seen su p c = case dropECst p of
      EVar v | v `elem` vs -> bind su v c
      p' ->
        let (h, ps) = EG.decompose p'
        in concat
             [ matchKids su ps cs
             | ENode h' cs <- EG.classNodes c g
             , sameHead h h'
             , length cs == length ps
             ] ++
             -- look through casts; the visited classes prevent looping on
             -- cycles of casts
             [ s
             | ENode (HCst _) [k] <- EG.classNodes c g
             , let k' = EG.find k g
             , k' `notElem` (EG.find c g : seen)
             , s <- go (EG.find c g : seen) su p' k'
             ]

    matchKids su ps cs = foldM (\s (p, k) -> go [] s p k) su (zip ps cs)

    bind su v c = case Map.lookup v su of
      Nothing -> [Map.insert v c su]
      Just c' -> [su | EG.find c' g == EG.find c g]

-- | All the matches of the pattern in the graph, with the class where
-- the pattern matches.
ematchAll :: [Symbol] -> Expr -> EGraph -> [(ClassId, ClassSubst)]
ematchAll vs pat g = [ (c, su) | c <- EG.classIds g, su <- ematchAt vs pat c g ]

-- | Matches the pattern against the class, extending the substitution @su@.
-- The bindings of @su@ that are not in the graph can't match anything.
-- Classes are converted to their preferred member in the graph.
ematchSubst :: [Symbol] -> Subst -> Expr -> ClassId -> EGraph -> [Subst]
ematchSubst vs (Su old) pat c g =
  case traverse (\e -> EG.lookupExpr (dropECst e) g) (HM.filterWithKey (\x _ -> x `elem` vs) old) of
    Nothing -> []
    Just oldCs ->
      [ Su (HM.union old new)
      | m <- ematchAtWith vs (Map.fromList (HM.toList oldCs)) pat c g
      , let new = HM.fromList [ (x, ex k) | (x, k) <- Map.toList m, not (HM.member x old) ]
      ]
  where
    ex = EG.extractor g

-- | Converts a substitution of classes to expressions.
substFromClasses :: EGraph -> ClassSubst -> Subst
substFromClasses g m = Su (HM.fromList [ (x, ex k) | (x, k) <- Map.toList m ])
  where ex = EG.extractor g

sameHead :: Head -> Head -> Bool
sameHead h h' = case (funSym h, funSym h') of
  (Just s, Just s') -> unqualified s == unqualified s'
  _ -> case (h, h') of
    (HLeaf e, HLeaf e')   -> e == e' || sameVar e e'
    (HTApp _, HTApp _)    -> True
    _                     -> h == h'
  where
    funSym (HFun s)    = Just s
    funSym (HFunC s _) = Just s
    funSym _           = Nothing
    sameVar (EVar s) (EVar s') = unqualified s == unqualified s'
    sameVar _ _                = False

unqualified :: Symbol -> String
unqualified s = go "" (symbolString s)
  where
    go buf []         = buf
    go _   ('.':rest) = go [] rest
    go buf (x:xs)     = go (buf ++ [x]) xs
