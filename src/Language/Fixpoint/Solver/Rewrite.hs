{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings         #-}
{-# LANGUAGE PatternGuards             #-}
{-# LANGUAGE ScopedTypeVariables       #-}

module Language.Fixpoint.Solver.Rewrite
  ( getRewrite
  , getInstRewrite
  , InstEq(..)
  , InstRewrite(..)
  , subExprs
  , subExprsPol
  , PolSubExpr
  , matchExpr
  , matchPartial
  , ordConstraints
  , convert
  , passesTerminationCheck
  , RewriteArgs(..)
  , RWTerminationOpts(..)
  , SubExpr
  , TermOrigin(..)
  , OCType
  , RESTOrdering(..)
  ) where

import           Control.Monad (guard)
import           Control.Monad.IO.Class
import           Control.Monad.Trans.Maybe
import           Data.Hashable
import qualified Data.HashMap.Strict  as M
import qualified Data.HashSet         as S
import qualified Data.List            as L
import qualified Data.Text as TX
import           GHC.IO.Handle.Types (Handle)
import           GHC.Generics
import           Text.PrettyPrint (text)
import           Language.Fixpoint.Types.Config (RESTOrdering(..))
import           Language.Fixpoint.Solver.Polarity (Polarity(..))
import           Language.Fixpoint.Types hiding (simplify)
import           Language.Fixpoint.Smt.Types (SmtM)
import           Language.REST
import           Language.REST.KBO (kbo)
import           Language.REST.OCAlgebra as OC
import           Language.REST.Op
import           Language.REST.SMT (SMTExpr)
import qualified Language.REST.RuntimeTerm as RT

-- | @(e, f)@ asserts that @e@ is a subexpression of @f e@
type SubExpr = (Expr, Expr -> Expr)

data TermOrigin = PLE | RW deriving (Show, Eq)

instance PPrint TermOrigin where
  pprintTidy _ = text . show


data RWTerminationOpts =
    RWTerminationCheckEnabled
  | RWTerminationCheckDisabled

data RewriteArgs = RWArgs
 { isRWValid          :: Expr -> SmtM Bool
 , rwTerminationOpts  :: RWTerminationOpts
 }

-- Monomorphize ordering constraints so we don't litter PLE with type variables
-- Also helps since GHC doesn't support impredicate polymorphism (yet)
data OCType =
    RestOC (SMTExpr Bool)
  | FuelOC Int
  deriving (Eq, Show, Generic, Hashable)

ordConstraints :: RESTOrdering -> (Handle, Handle) -> IO (OCAlgebra OCType RT.RuntimeTerm IO)
ordConstraints RESTRPO      solver = do
  oca <- rpoOCA solver "$R_"
  return (bimapConstraints RestOC asRestOC oca)
  where
    asRestOC (RestOC e) = e
    asRestOC _          = undefined

ordConstraints RESTKBO solver = do
    oca <- kbo solver "$K_"
    return (bimapConstraints RestOC asRestOC oca)
  where
    asRestOC (RestOC e) = e
    asRestOC _          = undefined

ordConstraints RESTLPO      solver = do
  oca <- lpoOCA solver "$L_"
  return (bimapConstraints RestOC asRestOC oca)
  where
    asRestOC (RestOC e) = e
    asRestOC _          = undefined

ordConstraints (RESTFuel m) _      = return (bimapConstraints FuelOC asFuelOC (fuelOC m))
  where
    asFuelOC (FuelOC n) = n
    asFuelOC _          = undefined


-- Note: if you change the domain of this function, you need to change
-- also Language.Fixpoint.Solver.PLE.isExprRewritable
convert :: Expr -> RT.RuntimeTerm
convert (EIte i t e)   = RT.App "$ite" $ map convert [i,t,e]
convert e@EApp{}       | (f, terms) <- splitEAppThroughECst e, EVar fName <- dropECst f
                       = RT.App (Op (symbolText fName)) $ map convert terms
convert (EVar s)       = RT.App (Op (symbolText s)) []
convert (PNot e)       = RT.App "$not" [ convert e ]
convert (PAnd es)      = RT.App "$and" $ map convert es
convert (POr es)       = RT.App "$or" $ map convert es
convert (PAtom s l r)  = RT.App (Op $ "$atom" `TX.append` (TX.pack . show) s) [convert l, convert r]
convert (EBin o l r)   = RT.App (Op $ "$ebin" `TX.append` (TX.pack . show) o) [convert l, convert r]
convert (ECon c)       = RT.App (Op $ "$econ" `TX.append` (TX.pack . show) c) []
convert (ESym (SL tx)) = RT.App (Op tx) []
convert (ECst t _)     = convert t
convert (PIff e0 e1)   = convert (PAtom Eq e0 e1)
convert (PImp e0 e1)   = convert (POr [PNot e0, e1])
convert e              = error (show e)

passesTerminationCheck :: OCAlgebra oc a IO -> RewriteArgs -> oc -> IO Bool
passesTerminationCheck aoc rwArgs c =
  case rwTerminationOpts rwArgs of
    RWTerminationCheckEnabled  -> isSat aoc c
    RWTerminationCheckDisabled -> return True

-- | Yields the result of rewriting an expression with an autorewrite equation.
--
-- The result contains the rewritten expression and the ordering constraints.
--
-- Yields nothing if:
--
--  * The expression does not match the left-hand side of the autorewrite
--  * The result of the rewrite is identical to the original expression
--  * Any of the arguments of the autorewrite has a refinement type which is
--    not satisfied in the current context.
--
getRewrite ::
     OCAlgebra oc Expr IO
  -> RewriteArgs
  -> oc
  -> Expr
  -> AutoRewrite
  -> MaybeT SmtM (Expr, oc)
getRewrite aoc rwArgs c subE rw@(AutoRewrite args hyps _) =
  do
    guard (null hyps)
    (lhs, rhs) <- MaybeT $ return $ arEquality rw
    guard $ all (`S.member` syms lhs) [v | v <- freeVars, S.member v (syms rhs)]
    su <- MaybeT $ return $ matchExpr freeVars lhs subE
    let subE' = subst su rhs
    guard $ subE /= subE'
    mapM_ (checkArgValidity su) args
    c' <- case rwTerminationOpts rwArgs of
      RWTerminationCheckEnabled  -> liftIO $ refine aoc c subE subE'
      RWTerminationCheckDisabled -> return c
    return (subE', c')
  where
    freeVars = [s | RR _ (Reft (s, _)) <- args ]

    checkArgValidity su (RR _ (Reft (_s, e))) = do
      valid <- MaybeT $ Just <$> isRWValid rwArgs (subst su e)
      guard valid

-- | An instantiated equality lemma: @lhs == rhs@ provided the hypotheses
-- hold. Both directions are rewrites.
data InstEq = InstEq
  { ieLhs  :: Expr
  , ieRhs  :: Expr
  , ieHyps :: [Expr]
  }
  deriving (Eq, Show, Generic, Hashable)

-- | The outcome of trying to rewrite a subexpression with an 'InstEq'.
data InstRewrite oc
  = NoInstRewrite      -- ^ the subexpression is not a side of the equality
  | BlockedByHyps      -- ^ it is, but some hypothesis is not valid (yet)
  | InstRewritten Expr oc

-- | Rewrites a subexpression to the other side of an instantiated equality
-- when it is one of the sides and all the hypotheses are valid.
--
-- A rewrite that was skipped because of a hypothesis is reported as
-- 'BlockedByHyps', so callers can retry it later.
getInstRewrite ::
     OCAlgebra oc Expr IO
  -> RewriteArgs
  -> oc
  -> Expr
  -> InstEq
  -> SmtM (InstRewrite oc)
getInstRewrite aoc rwArgs c subE (InstEq l r hs)
  | subE == l && l /= r = go r
  | subE == r && l /= r = go l
  | otherwise           = return NoInstRewrite
  where
    go other = do
      valid <- allM (isRWValid rwArgs) hs
      if not valid then return BlockedByHyps else do
        c' <- case rwTerminationOpts rwArgs of
          RWTerminationCheckEnabled  -> liftIO $ refine aoc c subE other
          RWTerminationCheckDisabled -> return c
        return (InstRewritten other c')
    allM _ []     = return True
    allM p (x:xs) = p x >>= \b -> if b then allM p xs else return False


-- | A subexpression with the polarity it occurs in, and a function that
-- rebuilds its context.
type PolSubExpr = (Expr, Polarity, Expr -> Expr)

-- | Produces all the subexpressions of an expression that rewrites apply to.
--
-- Each result @(s, f)@ satisfies @f s == e@.
subExprs :: Expr -> [SubExpr]
subExprs e = [ (s, f) | (s, _, f) <- subExprsWith False Pos e ]

-- | Produces all the subexpressions of an expression together with the
-- polarity in which they occur, starting from the polarity of the
-- expression itself. Used to extract the candidates of lemmas.
--
-- * @not e@: @e@ has the flipped polarity.
-- * @a => b@: @a@ has the flipped polarity, @b@ keeps it.
-- * @a <=> b@: the operands occur in both polarities.
-- * Other subexpressions inherit the polarity of their parent.
--
-- Unlike 'subExprs', this traverses all the branches of if-then-else
-- expressions and the operand of @not@.
--
-- Each result @(s, _, f)@ satisfies @f s == e@.
subExprsPol :: Polarity -> Expr -> [PolSubExpr]
subExprsPol = subExprsWith True

-- | When the flag is off, the traversal is the one used by rewrites: no
-- descent into @not@ nor into the branches of @if@, and no duplicated
-- subexpressions for @<=>@.
subExprsWith :: Bool -> Polarity -> Expr -> [PolSubExpr]
subExprsWith full pol e = (e, pol, id) : inner e
  where
    flipP Pos = Neg
    flipP Neg = Pos
    flipP Both = Both

    under :: [Polarity] -> (Expr -> Expr) -> Expr -> [PolSubExpr]
    under ps wrap c =
      [ (s, q, wrap . f) | p <- ps, (s, q, f) <- subExprsWith full p c ]

    keep = [pol]

    inner :: Expr -> [PolSubExpr]
    inner (EIte c l r) =
      under keep (\c' -> EIte c' l r) c
      ++ if full
         then under keep (\l' -> EIte c l' r) l ++ under keep (EIte c l) r
         else []
    inner (EBin op l r) = under keep (\l' -> EBin op l' r) l ++ under keep (EBin op l) r
    inner (PImp l r) =
      under [flipP pol] (\l' -> PImp l' r) l ++ under keep (PImp l) r
    inner (PIff l r) =
      under ps (\l' -> PIff l' r) l ++ under ps (PIff l) r
      where ps = if full then [Pos, Neg] else keep
    inner (PAtom op l r) = under keep (\l' -> PAtom op l' r) l ++ under keep (PAtom op l) r
    inner a@EApp{} =
      if f == EVar "Language.Haskell.Liquid.ProofCombinators.===" ||
         f == EVar "Language.Haskell.Liquid.ProofCombinators.==." ||
         f == EVar "Language.Haskell.Liquid.ProofCombinators.?"
      then []
      else concat
             [ under keep (\arg' -> eApps f $ take i es ++ arg' : drop (i+1) es) arg
             | (i, arg) <- zip [0 :: Int ..] es ]
      where
        (f, es) = splitEApp a
    inner (ECst c t) =
      [ (s, q, \s' -> ECst (g s') t) | (s, q, g) <- inner c ]
    inner (PAnd es) = underList PAnd es
    inner (POr es)  = underList POr es
    inner (PNot c)
      | full      = under [flipP pol] PNot c
      | otherwise = []
    inner (ELet x l r) = under keep (\l' -> ELet x l' r) l ++ under keep (ELet x l) r
    inner _ = []

    underList wrap es =
      concat [ under keep (\x' -> wrap (take i es ++ x' : drop (i+1) es)) x
             | (i, x) <- zip [0 :: Int ..] es ]

unifyAll :: [Symbol] -> [Expr] -> [Expr] -> Maybe Subst
unifyAll _ []     []               = Just (Su M.empty)
unifyAll freeVars (template:xs) (seen:ys) =
  do
    rs@(Su s1) <- matchExpr freeVars template seen
    let xs' = map (subst rs) xs
    let ys' = map (subst rs) ys
    (Su s2) <- unifyAll (freeVars L.\\ M.keys s1) xs' ys'
    return $ Su (M.union s1 s2)
unifyAll _ _ _ = undefined

-- | @matchExpr vs template e = Just su@ yields a substitution @su@
-- such that subst su template == e
--
-- Moreover, @su@ is constraint to only substitute variables in @vs@.
--
-- Yields @Nothing@ if no substitution exists.
--
matchExpr :: [Symbol] -> Expr -> Expr -> Maybe Subst
matchExpr _ template seenExpr | template == seenExpr = Just (Su M.empty)
matchExpr freeVars template seenExpr = case (dropECst template, seenExpr) of
  -- preserve seen casts if possible
  (EVar rwVar, _) | rwVar `elem` freeVars ->
    return $ Su (M.singleton rwVar seenExpr)
  -- otherwise discard the seen casts
  (template', _) -> case (template', dropECst seenExpr) of
    (EVar lhs, EVar rhs) | removeModName lhs == removeModName rhs ->
                           Just (Su M.empty)
      where
        removeModName ts = go "" (symbolString ts) where
          go buf []         = buf
          go _   ('.':rest) = go [] rest
          go buf (x:xs)     = go (buf ++ [x]) xs
    (EApp templateF templateBody, EApp seenF seenBody) ->
      unifyAll freeVars [templateF, templateBody] [seenF, seenBody]
    (ENeg rw, ENeg seen) ->
      matchExpr freeVars rw seen
    (EBin op rwLeft rwRight, EBin op' seenLeft seenRight) | op == op' ->
      unifyAll freeVars [rwLeft, rwRight] [seenLeft, seenRight]
    (EIte cond rwLeft rwRight, EIte seenCond seenLeft seenRight) ->
      unifyAll freeVars [cond, rwLeft, rwRight] [seenCond, seenLeft, seenRight]
    (ECst rw _, seen) ->
      matchExpr freeVars rw seen
    (ETApp rw _, ETApp seen _) ->
      matchExpr freeVars rw seen
    (ETAbs rw _, ETAbs seen _) ->
      matchExpr freeVars rw seen
    (PAnd rw, PAnd seen ) ->
      unifyAll freeVars rw seen
    (POr rw, POr seen ) ->
      unifyAll freeVars rw seen
    (PNot rw, PNot seen) ->
      matchExpr freeVars rw seen
    (PImp templateF templateBody, PImp seenF seenBody) ->
      unifyAll freeVars [templateF, templateBody] [seenF, seenBody]
    (PIff templateF templateBody, PIff seenF seenBody) ->
      unifyAll freeVars [templateF, templateBody] [seenF, seenBody]
    (PAtom rel templateF templateBody, PAtom rel' seenF seenBody) | rel == rel' ->
      unifyAll freeVars [templateF, templateBody] [seenF, seenBody]
    (PAll _ rw, PAll _ seen) ->
      matchExpr freeVars rw seen
    (PExist _ rw, PExist _ seen) ->
      matchExpr freeVars rw seen
    (ECoerc _ _ rw, ECoerc _ _ seen) ->
      matchExpr freeVars rw seen
    (ELet _ rw1 rw2, ELet _ seen1 seen2) ->
      unifyAll freeVars [rw1, rw2] [seen1, seen2]
    _ -> Nothing

-- | @matchPartial vs su pat e@ extends the substitution @su@ with bindings
-- for the variables of @vs@ so that @subst su' pat == e@ (up to casts).
--
-- Fails if the match would bind a variable already in @su@ to a different
-- expression. Only variables in @vs@ are bound.
matchPartial :: [Symbol] -> Subst -> Expr -> Expr -> Maybe Subst
matchPartial vs (Su old) pat e = do
  Su new <- matchExpr vs pat e
  guard $ and [ dropECst v == dropECst v' | (x, v) <- M.toList old, Just v' <- [M.lookup x new] ]
  return $ Su (M.union old new)
