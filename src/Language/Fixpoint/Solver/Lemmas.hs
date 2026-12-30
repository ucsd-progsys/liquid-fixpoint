{-# LANGUAGE DoAndIfThenElse #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE PatternGuards #-}

-- | This module implements instantiation of variables in lemmas.
--
-- For instance,
--
-- > forall x m0 m1.
-- >   member x m0 => isMapSubsetOf m0 m1 => lookup x m0 == lookup x m1
--
-- This lemma needs to determine how to instantiate @x@, @m0@ and @m1@ before
-- it can be used. The variables are instantiated by matching the hypotheses and
-- conclusion against candidate expressions, which are expressions that occur in
-- the goal or the environment.
--
-- The application of a lemma generates new candidate expressions from the
-- unmatched components of the lemma, which are then matched against other
-- lemmas.
--
-- To ensure that candidates are not generated indefinitely, the generated
-- sequences of candidate expressions have ordering constraints that ensure the
-- existence of an well-quasi-ordering that prevents infinite chains.
--
-- Lemmas follow the grammar
--
-- > lemma := forall var*. bexp
-- > var := x | y | z | ...
-- > bexp := bexp => bexp | ECOMP <=> ECOMP | bexp && bexp | ECOMP == ECOMP | ECOMP
--
-- where an 'ECOMP' (a component) is any expression whose top-level operator
-- is none of @==@, @=>@, @<=>@, @&&@.
--
-- Components are matched against candidates to discover how to instantiate its
-- universally quantified variables.
--
-- === Lifecycle of a pending lemma
--
-- 1. Each lemma in scope starts as a root pending lemma with no instantiated
--    variables.
-- 2. When a candidate is found, it is matched against the unmatched components
--    of each pending lemma that has a component with the same head key and
--    admits the candidate's polarity.
--    The original pending lemmas are kept along with the new pending lemmas
--    with some more variables instantiated by the match.
-- 3. When the same pending lemma is found through different matching paths,
--    the ordering constraints of the matches are merged.
-- 4. When a pending lemma has all of its variables instantiated it becomes an
--    instantiated lemma. If this is the first time the lemma is instantiated,
--    it is added to the PLE output and sent to the SMT solver. If it has an
--    equality conclusion, it is also registered in `lsInstEqs` so that
--    `evalREST` can use it as a conditional rewrite.
--
-- === Polarity of candidates
--
-- Equalities are bidirectional. It doesn't matter if we are rewriting
-- a goal or an hypothesis. The result of the lemma application produces
-- potentially useful information in both cases. This is not the case for
-- implications, where the polarity of the candidate expressions matters.
-- For instance, if our goal is to prove `member x m0`, it doesn't make
-- sense to apply the lemma like the following in the forward direction,
-- to derive something from it.
--
-- > forall x m0 m1.
-- >   member x m0 => isMapSubsetOf m0 m1 => member x m1
--
-- We would want instead to apply the lemma in the backward direction, to
-- maybe prove next @member x m00@ and @isMapSubsetOf m00 m0@ for some
-- map @m00@ that needs to be discovered.
--
-- Conversely, if our hypothesis is @member x m0@, then we do want to apply
-- the lemma in the forward direction, to derive @member x m1@ for some map
-- @m1@ that is a supermap of @m0@.
--
--
-- === Matching of variables
--
-- We consider a lemma schema of the form
--
--     forall x y z. H0 => H1 => C
--
-- The implementation allows any number of hypotheses, and any number of
-- variables.
--
-- It needs to instantiate the variables @x@, @y@, and @z@ before we can communicate
-- the application to the solver as @(H0 => H1 => C)[x:=E1, y:=E2, z:=E3]@.
--
-- We allow matching of only a subset of the variables. With subsequent matchings
-- instantiating the remaining variables.
--
-- Whenever the candidate expressions can be matched with either side of an
-- equality lemma, the instantiated variables are recorded, and the partially
-- instantiated lemma is kept in reserve until other candidate expressions allow
-- further mathing with other parts of the lemma.
--
-- When the lemma is fully instantiated, it is sent to the SMT solver.
--
-- When the equality is in the conclusion of the lemma, the sides can be matched
-- with candidates of any polarity.
--
-- When the equality is in the hypotheses of the lemma, the sides can only be
-- matched with candidates of negative polarity (i.e. hypothesis in our
-- environment).
--
-- When there is no equality in the conclusion of the lemma, the whole conclusion
-- can be matched with candidates of positive polarity (i.e. our goal).
--
-- When there is no equality in the hypotheses of the lemma, the whole hypotheses
-- can be matched with candidates of negative polarity.
--
--
-- === Candidate expressions
--
-- When analyzing subtyping constraints, candidate expressions start containing the
-- expressions in the goal and the hypotheses. Any subexpressions of a candidate
-- are also candidates, although the polarity might vary.
--
-- When a lemma is fully instantiated, and the conclusion is an equality, the
-- candidate is rewritten the same as REST does today.
--
-- When a lemma is fully instantiated, and the conclusion is not an equality, the
-- non-matched parts of the lemma are added as candidate expressions with the
-- polarity corresponding to their location in the lemma.
--
--
-- === Ordering constraints
--
-- A newly emitted lemma needs to be given ordering constraints. When the ordering
-- constraint of a lemma are satisfiable, the unmatched components can be added as
-- new candidate expressions.
--
-- The ordering constraints of a lemma are computed as the union of the refinements
-- of the matched components.
--
-- For instance, if @E1@ and @E2@ are candidates that matched with hypothesis
-- @H0@ and @H1@, then the ordering constraints of the lemma are
--
-- > union (refine c1 E1 C[...]) (refine c2 E2 C[...])
--
-- @[...]@ denotes the instantiation of the variables in the lemma, and @c1@ and
-- @c2@ are the ordering constraints of the candidates @E1@ and @E2@.
--
-- Conversely, if @E1@ and @E2@ were matched with the hypothesis @H0@ and the
-- conclusion @C@, then the ordering constraints of the lemma are
--
-- > union (refine c1 E1 H1[...]) (refine c2 E2 H1[...])
--
-- When a component is matched with a subexpression @E1@ or @E2@ of a candidate,
-- the ordering constraints are computed just as described in previous paragraphs
-- for full expressions. That is, ignoring the context in which they appear for
-- the sake of the ordering constraints computation.
--
-- === Components
--
-- A lemma is assembled from components. They can be boolean or non-boolean
-- expressions, and each component can be matched with candidates to instantiate
-- variables of the lemma. In the following grammar, @ECOMP@ stands for a
-- component. Any expression with a top level operation other than @==@, @=>@,
-- @<=>@, or @&&@ is considered a component.
--
module Language.Fixpoint.Solver.Lemmas
  ( addLemmas
  , addEqualities
  , addOne
  , lemmaFromExpr
  , newLemmaState
  , Limits(..)
  , defaultLimits
  , withLimits
  , recordInfo
  , Polarity(..)
  , Candidate(..)
  , Emission(..)
  , InstLemma(..)
  , Lemma(..)
  , LemmaState(..)
  , OCOps(..)

  -- * Exported for testing
  , Added
  , Atom(..)
  , addCandidate
  , atomToExpr
  , Body(..)
  , BodyStep(..)
  , bodyToExpr
  , ComponentPath(..)
  , Component(..)
  , EqKind(..)
  , HeadKey(..)
  , headKey
  , InstKey
  , initialPending
  , isEquality
  , LemmaLoc(..)
  , lemmaComponents
  , mergeOC
  , mkInstLemma
  , newCandidates
  , offerFromLemma
  , PendingKey
  , PendingLemma(..)
  , pendingFor
  , Registered(..)
  , registerPending
  , registerInstantiated
  , Side(..)
  , uncoveredVars
  ) where

import qualified Language.Fixpoint.Solver.EGraph as EG
import           Language.Fixpoint.Solver.EMatch (ematchSubst)
import           Language.Fixpoint.Solver.Polarity (Polarity(..))
import           Language.Fixpoint.Solver.Rewrite (matchPartial, subExprsPol)
import           Language.Fixpoint.SortCheck (checkSortExpr, exprSortMaybe, unifyFast)
import           Control.Applicative ((<|>))
import qualified Data.HashSet as S
import qualified Data.IntSet as IS
import           Control.Monad (foldM, forM, zipWithM)
import           Data.Maybe (fromMaybe, isJust)
import           Data.Hashable (Hashable)
import qualified Data.HashMap.Strict as M
import qualified Data.List as L
import           GHC.Generics (Generic)
import           Text.PrettyPrint (text, ($+$), (<+>))
import           Language.Fixpoint.Types hiding (simplify)


-- | The two kinds of equality a lemma may have: @==@ and @<=>@.
data EqKind = EqEq | EqIff
  deriving (Eq, Ord, Show, Generic, Hashable)

-- | Whether a component sits in the i-th hypothesis or in the conclusion.
data LemmaLoc = InHyp Int | InConcl
  deriving (Eq, Ord, Show, Generic, Hashable)

-- | Steps to descend inside a hypothesis 'Body'.
data BodyStep = Ante | Cons | Conj Int
  deriving (Eq, Ord, Show, Generic, Hashable)

-- | Whether a component is a whole boolean component or a side of an equality.
data Side = Whole | LeftSide | RightSide
  deriving (Eq, Ord, Show, Generic, Hashable)

data ComponentPath = ComponentPath
  { cpLoc   :: LemmaLoc
  , cpSteps :: [BodyStep]
  , cpSide  :: Side
  } deriving (Eq, Ord, Show, Generic, Hashable)

-- | An expression whose top-level operator is not @==@, @=>@, @<=>@ or @&&@,
-- together with its position in the lemma.
data Component = Component
  { cmpPath :: ComponentPath
  , cmpExpr :: Expr
  } deriving (Eq, Show, Generic, Hashable)

-- | A hypothesis or a conclusion of a lemma.
data Atom
  = AEq EqKind Component Component
  | AComp Component
  deriving (Eq, Show, Generic, Hashable)

-- | A hypothesis. Implications in a hypothesis are preserved since they
-- flip the polarity of their antecedent.
data Body
  = BImp Body Body
  | BAnd [Body]
  | BAtom Atom
  deriving (Eq, Show, Generic, Hashable)

-- | @forall lemVars. lemHyps => lemConcl@.
-- Implications in the conclusion are flattened into hypotheses, top-level
-- conjunctions of hypotheses are split, and a conjunctive conclusion yields
-- one lemma per conjunct.
data Lemma = Lemma
  { lemVars  :: [(Symbol, Sort)]
  , lemHyps  :: [Body]
  , lemConcl :: Atom
  } deriving (Eq, Show, Generic, Hashable)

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

-- | A candidate expression with the polarity at which it occurs and its
-- ordering constraints. The expression itself lives in PLE's @icCands@.
data Candidate oc = Candidate
  { cdExpr :: Expr
  , cdPol  :: Polarity
  , cdOC   :: oc
  }

-- | A lemma with some of its variables instantiated by matching components
-- against candidates.
data PendingLemma oc = PendingLemma
  { plLemma   :: Lemma
  , plSubst   :: Subst
  , plMatched :: [(Component, Candidate oc)]
  }

-- | The components of a lemma with the polarity a candidate must have to be
-- matched against them. @Both@ means any polarity (equality sides in the
-- conclusion, as equalities are bidirectional).
--
-- Hypotheses are @Neg@, flipped under the antecedent of a nested implication.
lemmaComponents :: Lemma -> [(Component, Polarity)]
lemmaComponents (Lemma _ hyps concl) =
  concatMap (bodyComps Neg) hyps ++ atomComps Both Pos concl
  where
    bodyComps pol b = case b of
      BImp a c -> bodyComps (flipPol pol) a ++ bodyComps pol c
      BAnd xs  -> concatMap (bodyComps pol) xs
      BAtom a  -> atomComps pol pol a
    atomComps eqPol pol a = case a of
      AEq _ l r -> [(l, eqPol), (r, eqPol)]
      AComp c   -> [(c, pol)]
    flipPol Pos = Neg
    flipPol _   = Pos

-- | Whether a candidate of the given polarity can match a component that
-- requires the given polarity.
admits :: Polarity -> Polarity -> Bool
admits Both _  = True
admits _    Both = True
admits p    q    = p == q

-- | The pending lemmas obtained by matching the candidate against one
-- component of the lemma, starting from the empty substitution.
--
-- Components that are bare variables are never matched.
initialPending :: Lemma -> Candidate oc -> [PendingLemma oc]
initialPending lemma cand =
  [ PendingLemma lemma su [(comp, cand)]
  | (comp, req) <- lemmaComponents lemma
  , admits req (cdPol cand)
  , not (isBare (cmpExpr comp))
  , Just su <- [matchPartial (map fst (lemVars lemma)) (Su mempty) (cmpExpr comp) (cdExpr cand)]
  ]
  where
    isBare c = case dropECst c of { EVar _ -> True; _ -> False }

-- | The top-level operation of a component or candidate, used to index
-- pending lemmas.
data HeadKey
  = HKApp Symbol Int   -- ^ application of a function or measure: name, arity
  | HKOp Bop
  | HKRel Brel
  | HKNeg | HKNot | HKAnd | HKOr | HKIte | HKImp | HKIff | HKLit
  | HKOther
  | HKWild             -- ^ pattern headed by a quantified variable
  deriving (Eq, Ord, Show, Generic, Hashable)

-- | The head key of an expression. Bare variables have none: they are never
-- matched. The first argument are the quantified variables of the lemma
-- (empty for candidates).
headKey :: [Symbol] -> Expr -> Maybe HeadKey
headKey vs e0 = case dropECst e0 of
  EVar _        -> Nothing
  e@EApp{}      -> Just (appKey e 0)
  EBin op _ _   -> Just (HKOp op)
  PAtom r _ _   -> Just (HKRel r)
  ENeg _        -> Just HKNeg
  PNot _        -> Just HKNot
  PAnd _        -> Just HKAnd
  POr _         -> Just HKOr
  EIte{}        -> Just HKIte
  PImp{}        -> Just HKImp
  PIff{}        -> Just HKIff
  ECon _        -> Just HKLit
  _             -> Just HKOther
  where
    appKey (EApp f _) n = appKey (dropECst f) (n + 1)
    appKey (EVar f) n
      | f `elem` vs = HKWild
      | otherwise   = HKApp f n
    appKey _ _ = HKOther

-- | The head keys of the nodes of a class, looking through casts.
classHeadKeys :: EG.EGraph -> EG.ClassId -> [HeadKey]
classHeadKeys g = go []
  where
    go seen c
      | r `elem` seen = []
      | otherwise = concat
          [ case h of
              EG.HCst _ -> concatMap (go (r : seen)) cs
              _         -> maybe [] (: []) (headKey [] (EG.mkExpr h (map (const (EVar (symbol ("_" :: String)))) cs)))
          | EG.ENode h cs <- EG.classNodes r g
          ]
      where r = EG.find c g

-- | The operations on ordering constraints needed to compute the constraints
-- of lemmas and to merge those of pending and instantiated lemmas. They are
-- monadic because @rest-rewrite@'s are.
data OCOps m oc = OCOps
  { ocNotStronger :: oc -> oc -> m Bool  -- ^ @ocNotStronger a b@: a is weaker or equal than b
  , ocUnion       :: oc -> oc -> m oc
  , ocRefine      :: oc -> Expr -> Expr -> m oc  -- ^ @ocRefine c t u@: @c@ strengthened to permit @t >= u@
  , ocIsSat       :: oc -> m Bool
  }

-- | The merged constraints: the weaker of the two, or their union if none is
-- weaker. The flag tells whether the stored (first) constraints changed.
mergeOC :: Monad m => OCOps m oc -> oc -> oc -> m (oc, Bool)
mergeOC ops old new = do
  newWeaker <- ocNotStronger ops new old
  oldWeaker <- ocNotStronger ops old new
  if oldWeaker then return (old, False)
  else if newWeaker then return (new, True)
  else do
    u <- ocUnion ops old new
    return (u, True)

mergeMatched
  :: Monad m => OCOps m oc
  -> [(Component, Candidate oc)] -> [(Component, Candidate oc)]
  -> m ([(Component, Candidate oc)], Bool)
mergeMatched ops old new = do
  rs <- zipWithM go old new
  return (map fst rs, any snd rs)
  where
    go (c, a) (_, b) = do
      (oc, ch) <- mergeOC ops (cdOC a) (cdOC b)
      return ((c, a { cdOC = oc }), ch)

-- | Identifies a pending lemma: the lemma, the bindings found so far and the
-- components matched.
type PendingKey = (Lemma, [(Symbol, Expr)], [ComponentPath])

-- | Identifies an instantiated lemma: the normalized hypotheses and
-- conclusion after substitution.
type InstKey = ([Expr], Expr)

pendingKey :: PendingLemma oc -> PendingKey
pendingKey pl =
  ( plLemma pl
  , L.sortOn fst [ (x, dropECst e) | let Su m = plSubst pl, (x, e) <- M.toList m ]
  , map (cmpPath . fst) (plMatched pl)
  )

normalizePending :: PendingLemma oc -> PendingLemma oc
normalizePending pl = pl { plMatched = L.sortOn (cmpPath . fst) (plMatched pl) }

-- | A fully instantiated lemma.
data InstLemma oc = InstLemma
  { ilHyps      :: [Expr]
  , ilConcl     :: Expr
  , ilEq        :: Maybe (Expr, Expr)  -- ^ the sides, if the conclusion is an equality
  , ilMatched   :: [(Component, Candidate oc)]
  , ilNewCands  :: [(Expr, Polarity)]  -- ^ unmatched components, as candidates
  }

data LemmaState oc = LemmaState
  { lsLemmas       :: [Lemma]
  , lsPending      :: M.HashMap HeadKey [PendingKey]
      -- ^ a pending lemma is listed under the head key of each of its
      -- unmatched matchable components
  , lsPendingSeen  :: M.HashMap PendingKey (PendingLemma oc)
  , lsInstantiated :: M.HashMap InstKey (InstLemma oc)
  , lsInstEqs      :: M.HashMap Expr [InstKey]
  , lsCandInfo     :: M.HashMap (Expr, Polarity) oc
  , lsMaxPending   :: Int
  , lsFed          :: S.HashSet (Expr, Polarity)
      -- ^ the candidates fed to the state by the caller, as opposed to those
      -- only recorded in 'lsCandInfo'
  , lsDerived      :: S.HashSet Expr
      -- ^ the candidates offered by instantiated lemmas, or unfoldings of
      -- them; only these carry meaningful ordering constraints
  , lsEGraph       :: EG.EGraph
      -- ^ the candidates seen, merged by the equalities given to
      -- 'addEqualities'. Components are matched against the classes of the
      -- graph, so a candidate matches through any expression known to be
      -- equal to it.
  , lsLimits       :: Limits
  , lsLimitHit     :: Bool
      -- ^ whether a limit stopped the engine from using the e-graph; the
      -- caller can report it
  }

-- | Bounds on the use of the e-graph, to protect against blowups when many
-- equalities are known. Reaching them only costs completeness.
data Limits = Limits
  { maxGraphNodes   :: Int  -- ^ expressions in the e-graph
  , maxMatchesPerCand :: Int  -- ^ matches modulo equalities of a candidate against a component
  } deriving (Eq, Show)

defaultLimits :: Limits
defaultLimits = Limits { maxGraphNodes = 10000, maxMatchesPerCand = 100 }

withLimits :: Limits -> LemmaState oc -> LemmaState oc
withLimits l st = st { lsLimits = l }

unmatchedComponents :: PendingLemma oc -> [(Component, Polarity)]
unmatchedComponents pl =
  [ cp | cp@(c, _) <- lemmaComponents (plLemma pl)
       , cmpPath c `notElem` map (cmpPath . fst) (plMatched pl)
       , Just _ <- [headKey (map fst (lemVars (plLemma pl))) (cmpExpr c)] ]

-- | The state with a root pending lemma (nothing matched) for each lemma.
newLemmaState :: [Lemma] -> LemmaState oc
newLemmaState ls = L.foldl' add st0 [ PendingLemma l (Su mempty) [] | l <- ls ]
  where
    st0 = LemmaState ls mempty mempty mempty mempty mempty 0 mempty mempty EG.empty defaultLimits False
    add st pl = indexPending (normalizePending pl) st

-- | Adds lemmas to a state that was built for fewer lemmas, giving each new
-- one a root pending lemma. The lemmas that the state already has are kept
-- with everything matched so far.
--
-- The candidates seen before are not matched against the new lemmas; the
-- caller must add them again.
addLemmas :: [Lemma] -> LemmaState oc -> LemmaState oc
addLemmas ls st =
  L.foldl' (\s l -> indexPending (normalizePending (PendingLemma l (Su mempty) [])) s)
        st { lsLemmas = lsLemmas st ++ new }
        new
  where new = L.nub [ l | l <- ls, l `notElem` lsLemmas st ]

indexPending :: PendingLemma oc -> LemmaState oc -> LemmaState oc
indexPending pl st = st
  { lsPending     = L.foldl' ins (lsPending st) keys
  , lsPendingSeen = M.insert k pl (lsPendingSeen st)
  , lsMaxPending  = max (lsMaxPending st) (M.size (lsPendingSeen st) + 1)
  }
  where
    k = pendingKey pl
    vs = map fst (lemVars (plLemma pl))
    keys = L.nub [ hk | (c, _) <- unmatchedComponents pl, Just hk <- [headKey vs (cmpExpr c)] ]
    ins m hk = M.insertWith (flip (++)) hk [k] m

-- | The pending lemmas with an unmatched component that has the given head
-- key (or is headed by a quantified variable) and admits the polarity.
pendingFor :: HeadKey -> Polarity -> LemmaState oc -> [(PendingLemma oc, Component)]
pendingFor hk pol st =
  [ (pl, c)
  | key <- L.nub [hk, HKWild]
  , k <- M.lookupDefault [] key (lsPending st)
  , Just pl <- [M.lookup k (lsPendingSeen st)]
  , (c, req) <- unmatchedComponents pl
  , headKey (map fst (lemVars (plLemma pl))) (cmpExpr c) == Just key
  , admits req pol
  ]

-- | What happened when registering a lemma.
data Registered
  = Fresh        -- ^ not seen before
  | Weakened     -- ^ seen before; the stored ordering constraints got weaker
  | Unchanged    -- ^ seen before; nothing changed
  deriving (Eq, Show)

-- | Adds a pending lemma, or merges its ordering constraints into the stored
-- equal one.
registerPending
  :: Monad m => OCOps m oc -> PendingLemma oc -> LemmaState oc
  -> m (Registered, LemmaState oc)
registerPending ops pl0 st = case M.lookup (pendingKey pl) (lsPendingSeen st) of
  Nothing -> return (Fresh, indexPending pl st)
  Just old -> do
    (ms, ch) <- mergeMatched ops (plMatched old) (plMatched pl)
    return $ if ch
      then (Weakened, st { lsPendingSeen = M.insert (pendingKey pl) old { plMatched = ms } (lsPendingSeen st) })
      else (Unchanged, st)
  where pl = normalizePending pl0

-- | Instantiates a pending lemma that binds all the variables of the lemma.
mkInstLemma :: PendingLemma oc -> Maybe (InstKey, InstLemma oc)
mkInstLemma pl
  | all ((`M.member` bound) . fst) (lemVars lemma) = Just (key, il)
  | otherwise = Nothing
  where
    lemma = plLemma pl
    Su bound = plSubst pl
    inst = subst (plSubst pl)
    hyps = L.sort (map (inst . bodyToExpr) (lemHyps lemma))
    concl = inst (atomToExpr (lemConcl lemma))
    key = (hyps, concl)
    il = InstLemma
      { ilHyps = hyps
      , ilConcl = concl
      , ilEq = case lemConcl lemma of
          AEq _ a b -> Just (inst (cmpExpr a), inst (cmpExpr b))
          _ -> Nothing
      , ilMatched = plMatched pl
      , ilNewCands = newCandidates pl inst
      }

-- | Registers an instantiated lemma. A known one only has its ordering
-- constraints merged; it must not be sent to the SMT solver again.
registerInstantiated
  :: Monad m => OCOps m oc -> InstKey -> InstLemma oc -> LemmaState oc
  -> m (Registered, LemmaState oc)
registerInstantiated ops key il st = case M.lookup key (lsInstantiated st) of
  Nothing -> return
    ( Fresh
    , st { lsInstantiated = M.insert key il (lsInstantiated st)
         , lsInstEqs = L.foldl' (\m s -> M.insertWith (flip (++)) s [key] m) (lsInstEqs st)
                         (maybe [] (\(a, b) -> L.nub [a, b]) (ilEq il)) } )
  Just old -> do
    (ms, ch) <- mergeMatched ops (ilMatched old) (ilMatched il)
    return $ if ch
      then (Weakened, st { lsInstantiated = M.insert key old { ilMatched = ms } (lsInstantiated st) })
      else (Unchanged, st)

-- | A newly instantiated lemma, to be sent to the SMT solver.
data Emission oc = Emission InstKey (InstLemma oc)

-- | The result of adding candidates: the new state, the lemmas to send to the
-- SMT solver and the candidates that the instantiated lemmas offered.
type Added oc = (LemmaState oc, [Emission oc], [Candidate oc])

-- | Matches a candidate against the pending lemmas that have a component
-- it can match, registers the resulting pending lemmas (keeping the
-- originals) and retries the candidate against each new one, since a
-- candidate may match several components of a lemma. Lemmas that bind all
-- their variables are instantiated; the fresh ones are returned.
--
-- When an instantiated lemma has satisfiable ordering constraints (see
-- 'offerFromLemma'), its unmatched components are offered as new candidates,
-- which are fed back into the state (with their subexpressions) and also
-- returned, so that the caller can add them to its own set of candidates.
-- Lemmas already instantiated are never emitted again, but a collision with
-- weaker ordering constraints can make new candidates admissible.
--
-- Adding the same candidate again produces nothing new.
--
-- There is no sort environment, so only casts give the sorts of expressions.
addCandidate
  :: Monad m => OCOps m oc -> Candidate oc -> LemmaState oc -> m (Added oc)
addCandidate ops cand st = addOne ops emptySEnv cand (st, [], [])

addOne :: Monad m => OCOps m oc -> SEnv Sort -> Candidate oc -> Added oc -> m (Added oc)
addOne ops env cand acc0@(st0, es0, cs0) = case headKey [] (cdExpr cand) of
  Nothing -> return acc0
  Just hk -> do
    (_, st1) <- recordInfo ops (cdExpr cand, cdPol cand) (cdOC cand) st0
    let graphFull = EG.graphSize (lsEGraph st1) >= maxGraphNodes (lsLimits st1)
        -- past the limit the graph stops growing and candidates that it
        -- doesn't know are matched syntactically only
        st2 | graphFull = st1 { lsLimitHit = True }
            | otherwise = st1 { lsEGraph = snd (EG.addExpr (cdExpr cand) (lsEGraph st1)) }
        g2 = lsEGraph st2
        -- a candidate can match through any member of its class
        hks = case EG.lookupExpr (cdExpr cand) g2 of
          Just c | EG.hasMerges g2 -> L.nub (hk : classHeadKeys g2 c)
          _ -> [hk]
        pls = L.nubBy (\(p, c) (p', c') -> (pendingKey p, cmpPath c) == (pendingKey p', cmpPath c'))
                [ x | k <- hks, x <- pendingFor k (cdPol cand) st2 ]
    foldM (\acc (pl, c) -> extend pl c acc) (st2, es0, cs0) pls
  where
    extend pl comp (st, es, cs) = do
      let (ms, hit) = matches st pl comp
          st' = if hit then st { lsLimitHit = True } else st
      foldM (\a su -> extendWith pl comp su a) (st', es, cs) ms

    -- The matches, and whether the bound on those that only exist modulo the
    -- graph was hit. The candidate keeps its own ordering constraints, even
    -- when it matches through its class: combining the constraints of equal
    -- expressions would loosen REST's termination check.
    matches st pl comp =
      let g = lsEGraph st
          vs = map fst (lemVars (plLemma pl))
          syntactic = maybe [] (: []) (matchPartial vs (plSubst pl) (cmpExpr comp) (cdExpr cand))
          modulo = case EG.lookupExpr (cdExpr cand) g of
            Just c | EG.hasMerges g -> ematchSubst vs (plSubst pl) (cmpExpr comp) c g
            _ -> []
          limit = maxMatchesPerCand (lsLimits st)
          viaGraph = [ s | s <- L.nub (map (normalizeSubst g) modulo)
                         , s `notElem` map (normalizeSubst g) syntactic ]
      in if EG.hasMerges g
           then ( L.nub (map (normalizeSubst g) syntactic) ++ take limit viaGraph
                , length viaGraph > limit )
           else (syntactic, False)

    extendWith pl comp su acc@(st, es, cs) = do
          let pl' = normalizePending pl { plSubst = su, plMatched = (comp, cand) : plMatched pl }
          case mkInstLemma pl' of
            Just (k, il) -> do
              (r, st') <- registerInstantiated ops k il st
              if r == Unchanged then return (st', es, cs)
              -- Not previously registered, discard the registration.
              -- Another lemma instantiation may give a well sorted instantiation.
              else if not (boundExprsWellSorted env pl') then return acc
              else do
                let cur = M.lookupDefault il k (lsInstantiated st')
                offered <- offerFromLemma ops cur
                foldM (offer ops env) (st', if r == Fresh then es ++ [Emission k il] else es, cs) offered
            Nothing -> do
              (r, st') <- registerPending ops pl' st
              if r == Unchanged then return (st', es, cs) else do
                let cur = M.lookupDefault pl' (pendingKey pl') (lsPendingSeen st')
                foldM (\a (c, req) ->
                         if admits req (cdPol cand) then extend cur c a else return a)
                      (st', es, cs) (unmatchedComponents cur)

-- | Replaces the expressions of a substitution by the preferred member of
-- their classes, so that instances that differ only by equal expressions
-- are recognized as the same.
normalizeSubst :: EG.EGraph -> Subst -> Subst
normalizeSubst g (Su m) = Su (M.map (\e -> maybe e ex (EG.lookupExpr e g)) m)
  where ex = EG.extractor g

-- | Merges the equalities in the graph of the state, and matches again the
-- candidates that could have new matches: those with a subexpression in a
-- class that grew.
--
-- The candidates are the ones recorded in the state with their ordering
-- constraints. The new matches are registered and emitted as in 'addOne'.
addEqualities
  :: Monad m => OCOps m oc -> SEnv Sort -> [(Expr, Expr)] -> Added oc -> m (Added oc)
addEqualities ops env eqs (st0, es0, cs0)
  | EG.graphSize (lsEGraph st0) >= maxGraphNodes (lsLimits st0) =
      return (st0 { lsLimitHit = True }, es0, cs0)
  | otherwise = do
      let g1 = L.foldl' (\g (a, b) -> EG.assertEqual a b g) (lsEGraph st0) eqs
          (dirty, g2) = EG.takeDirty g1
          st1 = st0 { lsEGraph = g2 }
          affected =
            [ Candidate e pol oc
            | ((e, pol), oc) <- M.toList (lsCandInfo st1)
            , any (`IS.member` dirty) (EG.subtermClasses e g2)
            ]
      foldM (flip (addOne ops env)) (st1, es0, cs0) affected

-- | Checks if the instantiated variables of a lemma are well sorted.
--
-- The expected sort of a variable needs to match the actual sort of the
-- expression it is bound to.
--
-- If the bound expression cannot be sorted, the variable is ignored. This
-- should not happen in practice, as the expressions come from candidates that
-- have been sort-checked.
--
-- A simpler check would be to sort-check the expressions in the instantiated
-- lemma, but that would require checking larger expressions, and it would
-- disregard the sorts already computed in casts.
boundExprsWellSorted :: SEnv Sort -> PendingLemma oc -> Bool
boundExprsWellSorted env pl =
    isJust (unifyFast False (const (Alts [])) (tuple (sortSubst vars <$> ts)) (tuple ss))
  where
    Su su = plSubst pl
    tuple    = L.foldr FFunc boolSort

    -- The sorts of the lemma variables and the sorts of the expressions they
    -- are bound to. If the expressions cannot be sorted, they are ignored.
    (ts, ss) = unzip
      [ (t, s)
      | (x, t) <- lemVars (plLemma pl), Just e <- [M.lookup x su], Just s <- [sortOf e] ]
    -- The sorts of the expressions are taken from casts or computed from the
    -- environment.
    sortOf e = exprSortMaybe e <|> checkSortExpr dummySpan env e

    -- First fresh variable after the ones in the lemma
    n :: Int
    n        = 1 + maximum (0 : IS.toList (foldMap freeSortIndices (ts ++ ss)))

    -- The sort variables of the lemma, mapped to fresh sort variables for unification.
    vars :: M.HashMap Symbol Sort
    vars = M.fromList (zip (S.toList (foldMap sortSymbols ts)) (FVar <$> [n ..]))

-- | Merges the ordering constraints of a candidate into @lsCandInfo@. The flag
-- tells whether the stored constraints changed (or were absent).
recordInfo
  :: Monad m => OCOps m oc -> (Expr, Polarity) -> oc -> LemmaState oc
  -> m ((oc, Bool), LemmaState oc)
recordInfo ops key oc st = do
  r@(merged, _) <- case M.lookup key (lsCandInfo st) of
    Nothing  -> return (oc, True)
    Just old -> mergeOC ops old oc
  return (r, st { lsCandInfo = M.insert key merged (lsCandInfo st) })

-- | Adds a candidate offered by an instantiated lemma. It is always reported;
-- its subexpressions are fed back into the engine only when its constraints
-- are new or got weaker.
offer :: Monad m => OCOps m oc -> SEnv Sort -> Added oc -> Candidate oc -> m (Added oc)
offer ops env (st, es, cs) cand = do
  ((oc, changed), st0) <- recordInfo ops (cdExpr cand, cdPol cand) (cdOC cand) st
  let st' = st0 { lsDerived = S.insert (cdExpr cand) (lsDerived st0) }
  let cand' = cand { cdOC = oc }
      acc   = (st', es, cs ++ [cand'])
  if changed then foldM (flip (addOne ops env)) acc (subCandidates cand') else return acc

-- | A candidate together with its subexpressions at the polarities they
-- occur in, all with the constraints of the candidate.
subCandidates :: Candidate oc -> [Candidate oc]
subCandidates (Candidate e pol oc) =
  [ Candidate s p oc | q <- pols, (s, p, _) <- subExprsPol q e ]
  where pols = case pol of { Both -> [Pos, Neg]; _ -> [pol] }

-- | The unmatched components of an instantiated lemma that can be offered as
-- candidates, with their ordering constraints.
--
-- The constraints of a new candidate @u@ are the union of the refinements of
-- the matched candidates: @union_i (refine c_i E_i u)@, where @E_i@ is the
-- candidate matched with a component and @c_i@ its constraints. The context
-- of a matched subexpression is ignored. The candidate is offered only if
-- the constraints are satisfiable.
offerFromLemma :: Monad m => OCOps m oc -> InstLemma oc -> m [Candidate oc]
offerFromLemma ops il = fmap concat $ forM (ilNewCands il) $ \(e, pol) -> do
  ocs <- forM (ilMatched il) $ \(_, cd) -> ocRefine ops (cdOC cd) (cdExpr cd) e
  case ocs of
    []       -> return []
    (o : os) -> do
      u <- foldM (ocUnion ops) o os
      sat <- ocIsSat ops u
      return [ Candidate e pol u | sat ]

-- | The components of a lemma that were not matched, as new candidates.
--
-- When a lemma is instantiated, the candidates that matched some of its
-- components have fixed the variables. The remaining components, once
-- instantiated with @inst@, are expressions that the lemma suggests looking
-- at: they might be needed to discharge a hypothesis, or they might be
-- facts that follow from what was matched. They are returned with the
-- polarity they should be tracked at.
--
-- Each lemma component @c@ has a /requirement/ @req(c)@ (see
-- 'lemmaComponents'): the polarity a candidate must have to match it.
--
-- * hypotheses require @Neg@, since they are assumptions of the lemma;
-- * the conclusion requires @Pos@, since it is what the lemma proves;
-- * the sides of an equality in the conclusion require @Both@, since
--   equalities can be used in either direction.
--
-- For example, with the lemma @H => C@:
--
-- * a goal (@Pos@) matched @C@: @H@ is a candidate with polarity @Pos@, since
--   it must be proved to apply the lemma;
-- * an assumption (@Neg@) matched @H@: @C@ is a candidate with polarity @Neg@,
--   as it is derived from the assumption;
-- * with two hypotheses @H1 => H2 => C@, an assumption (@Neg@) matched @H1@:
--   @H2@ becomes a candidate with polarity @Pos@, as it must be proved to apply
--   the lemma, and @C@ becomes a candidate with polarity @Neg@.
--
-- If the same expression results from several matched components, the
-- polarities are joined.
newCandidates :: PendingLemma oc -> (Expr -> Expr) -> [(Expr, Polarity)]
newCandidates pl inst =
  M.toList $ M.fromListWith (<>)
    [ (inst (cmpExpr u), polFor ru rm (cdPol cd))
    | (u, ru) <- unmatchedComponents pl
    , (m, cd) <- plMatched pl
    , let rm = fromMaybe Both (lookup (cmpPath m) reqs)
    ]
  where
    -- What polarity a candidate must have to match each component of the lemma.
    reqs = [ (cmpPath c, r) | (c, r) <- lemmaComponents (plLemma pl) ]
    -- @polFor ru rm q@ is the polarity of an unmatched component @u@ for a
    -- matched component @m@, given the polarity @ru@ required of a candidate to
    -- match component @u@, the polarity @rm@ required of a candidate to match
    -- component @m@, and the polarity @q@ of the candidate that matched @m@.
    polFor ru rm mpol = case (ru, rm) of
      -- both are sides of the equality in the conclusion: the other side
      -- keeps the polarity of the matched one
      (Both, Both) -> mpol
      -- a hypothesis was matched and @u@ is a side of the equality in the
      -- conclusion, which can be used in either direction
      (Both, _)    -> Both
      -- a side of the equality in the conclusion was matched and @u@ is a
      -- hypothesis, which becomes a side condition to prove
      (_, Both)    -> Pos
      (a, b)
          -- equal requirements: either both components are hypotheses or there
          -- is a conclusion and a nested implication antecedent.
          -- the polarity of candidate @u@ is the opposite of the polarity of the
          -- matched candidate.
        | a == b    -> flipP mpol
          -- hypothesis and conclusion: the polarity of candidate @u@ is the
          -- same as the polarity of the matched candidate
        | otherwise -> mpol
    flipP Pos  = Neg
    flipP Neg  = Pos
    flipP Both = Both
