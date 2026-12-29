module SimplifyPLE (simplify') where

import qualified Data.HashMap.Strict as SM
import qualified Data.HashSet as S
import qualified Data.Map as M
import Language.Fixpoint.Solver.PLE (ICtx (..), Knowledge (..))
import qualified Language.Fixpoint.Solver.PLE as PLE
import Language.Fixpoint.Types.Refinements (Expr)

simplify' :: Expr -> Expr
simplify' = PLE.simplify emptyKnowledge emptyICtx
  where
    emptyKnowledge :: PLE.Knowledge
    emptyKnowledge =
      -- @PLE.simplify@ does not actually use all these fields, so we can get
      -- away with leaving some of them @undefined@.
      KN
        { knSims = M.empty, -- :: Map Symbol [(Rewrite, IsUserDataSMeasure)]
          knAms = M.empty, -- :: Map Symbol Equation
          knPreds = undefined, -- :: SMT.Context -> [(Symbol, Sort)] -> Expr -> IO Bool
          knLams = [], -- :: ![(Symbol, Sort)]
          knSummary = [], -- :: ![(Symbol, Int)]
          knDCs = S.empty, -- :: !(S.HashSet Symbol)
          knDataCtors = SM.empty, -- :: !(M.HashMap Symbol DataCtor)
          knSels = [], -- :: !SelectorMap
          knConsts = [], -- :: !ConstDCMap
          knAutoRWs = SM.empty, -- :: M.HashMap SubcId [AutoRewrite]
          knRWTerminationOpts = undefined -- :: RWTerminationOpts
        }

    emptyICtx :: PLE.ICtx
    emptyICtx =
      ICtx
        { icAssms = S.empty,      -- S.HashSet Pred
          icCands = mempty,      -- :: S.HashSet Expr
          icEquals = mempty,     -- :: EvAccum
          icSimpl = SM.empty,     -- :: !ConstMap
          icSubcId = Nothing,     -- :: Maybe SubcId
          icANFs = [],            -- :: [[(Symbol, SortedReft)]]
          icLRWs = mempty,
          icEtaBetaFlag        = False,
          icExtensionalityFlag = False,
          icLocalRewritesFlag  = False,
          icBindIds = mempty,
          icFreshExistentialCounter = 0,
          icInitialLHSs = mempty,
          icExVars = [],
          icGoalVars = [],
          icNodeVars = [],
          icNodeRepl = [],
          icEmitted = mempty
        , icInstEqs = mempty
        , icLemmaSts = Nothing
        , icPendEqs = []
        , icRwCids = []
        }
