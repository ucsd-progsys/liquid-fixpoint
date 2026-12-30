-- | A purely functional e-graph: a congruence closure over expressions.
--
-- An e-graph stores a set of expressions partitioned into equivalence classes
-- ('ClassId'). The equivalence is closed under congruence: if @a@ and @b@ are
-- in the same class, so are @f a@ and @f b@.
--
-- Expressions are stored as 'ENode's, an operator ('Head') applied to the
-- /classes/ of its arguments (its child classes). A node therefore stands for
-- every expression that picks any member of each child class.
--
-- Typical usage:
--
-- > let g = rebuild $ merge c1 c2 $ addExpr e1 ...
--
-- 'merge' only records the equality; congruence is restored by 'rebuild'.
-- Queries ('find', 'equivalent', 'lookupExpr', 'nodesWithHead', 'classMembers')
-- assume the graph has been rebuilt since the last 'merge'.
--
-- Limitations:
--
-- * Binders and expressions that are not plainly structural (lambdas,
--   quantifiers, lets, kvars, coercions) are opaque leaves that are equal only
--   if they are syntactically equal.
-- * Applications are flattened into a function symbol and all its arguments,
--   so @f x@ and @f x y@ are different nodes and a merge on @f x@ is not
--   propagated to @f x y@.
-- * There is no theory reasoning: arithmetic or set identities are not known
--   to the graph unless they are given as merges.
module Language.Fixpoint.Solver.EGraph
  ( EGraph
  , ClassId
  , ENode(..)
  , Head(..)
  , empty
  , addExpr
  , merge
  , assertEqual
  , rebuild
  , find
  , lookupExpr
  , equivalent
  , nodesWithHead
  , classNodes
  , classIds
  , hasMerges
  , takeDirty
  , subtermClasses
  , classMembers
  , classMembersN
  , extractor
  , numClasses
  , numNodes
  , graphSize
  , decompose
  , mkExpr
  ) where

import           Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import           Data.IntSet (IntSet)
import qualified Data.IntSet as IS
import qualified Data.List as L
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Maybe as Mb
import           Data.Set (Set)
import qualified Data.Set as Set
import           Language.Fixpoint.Types

-- | Identifies an equivalence class. Only the representatives returned by
-- 'find' should be compared.
type ClassId = Int

-- | The operator of a node.
data Head
  = HLeaf Expr         -- ^ A variable, a constant or an opaque expression
  | HFun Symbol        -- ^ A function symbol applied to one or more arguments
  | HFunC Symbol Sort  -- ^ Like 'HFun', for a function symbol with a cast
  | HAppN              -- ^ Application of a non-variable head; the head is the first child
  | HNeg
  | HBin Bop
  | HIte
  | HCst Sort
  | HTApp Sort
  | HAnd
  | HOr
  | HNot
  | HImp
  | HIff
  | HAtom Brel
  deriving (Eq, Ord, Show)

-- | An operator applied to the classes of its arguments.
data ENode = ENode !Head ![ClassId]
  deriving (Eq, Ord, Show)

data EClass = EClass
  { ecSize    :: !Int                  -- ^ Number of classes merged into this one, for union by size
  , ecNodes   :: !(Set ENode)          -- ^ Nodes of the class, possibly with stale child ids
  , ecParents :: !(Set (ENode, ClassId)) -- ^ Nodes that have a child in this class, and their classes
  }

data EGraph = EGraph
  { egNodes   :: !(Map ENode ClassId)     -- ^ Hash-consing table of (canonical) nodes
  , egClasses :: !(IntMap EClass)         -- ^ Classes, keyed by representative
  , egUF      :: !(IntMap ClassId)        -- ^ Parent links of merged classes
  , egHeads   :: !(Map Head IntSet)       -- ^ Classes created with a node of each head
  , egNext    :: !Int
  , egPending :: ![ClassId]               -- ^ Merged classes whose parents need repair
  , egDirty   :: !IntSet                  -- ^ Classes created by merges since the last 'takeDirty'
  }

empty :: EGraph
empty = EGraph Map.empty IM.empty IM.empty Map.empty 0 [] IS.empty

numClasses :: EGraph -> Int
numClasses = IM.size . egClasses

-- | The number of expressions added to the graph, counted without merging
-- equal nodes. Constant time, unlike 'numNodes'.
graphSize :: EGraph -> Int
graphSize = Map.size . egNodes

-- | The number of distinct (canonical) nodes.
numNodes :: EGraph -> Int
numNodes g = Set.size $ Set.fromList
  [ canonNode g n | cl <- IM.elems (egClasses g), n <- Set.toList (ecNodes cl) ]

-- | The representative of a class.
find :: ClassId -> EGraph -> ClassId
find c g = case IM.lookup c (egUF g) of
  Nothing -> c
  Just p  -> find p g

canonNode :: EGraph -> ENode -> ENode
canonNode g (ENode h cs) = ENode h (map (`find` g) cs)

-- | Splits an expression into its operator and its arguments.
decompose :: Expr -> (Head, [Expr])
decompose e = case e of
  EApp _ _ -> case spine e [] of
    (EVar s, as) -> (HFun s, as)
    (ECst (EVar s) srt, as) -> (HFunC s srt, as)
    (h, as)      -> (HAppN, h : as)
  ENeg a       -> (HNeg, [a])
  EBin o a b   -> (HBin o, [a, b])
  EIte a b c   -> (HIte, [a, b, c])
  ECst a s     -> (HCst s, [a])
  ETApp a s    -> (HTApp s, [a])
  PAnd es      -> (HAnd, es)
  POr es       -> (HOr, es)
  PNot a       -> (HNot, [a])
  PImp a b     -> (HImp, [a, b])
  PIff a b     -> (HIff, [a, b])
  PAtom r a b  -> (HAtom r, [a, b])
  _            -> (HLeaf e, [])
  where
    spine (EApp f a) as = spine f (a : as)
    spine h as          = (h, as)

-- | Inverse of 'decompose'.
mkExpr :: Head -> [Expr] -> Expr
mkExpr h as = case (h, as) of
  (HLeaf e, _)       -> e
  (HFun s, _)        -> L.foldl' EApp (EVar s) as
  (HFunC s srt, _)   -> L.foldl' EApp (ECst (EVar s) srt) as
  (HAppN, f : rest)  -> L.foldl' EApp f rest
  (HNeg, [a])        -> ENeg a
  (HBin o, [a, b])   -> EBin o a b
  (HIte, [a, b, c])  -> EIte a b c
  (HCst s, [a])      -> ECst a s
  (HTApp s, [a])     -> ETApp a s
  (HAnd, _)          -> PAnd as
  (HOr, _)           -> POr as
  (HNot, [a])        -> PNot a
  (HImp, [a, b])     -> PImp a b
  (HIff, [a, b])     -> PIff a b
  (HAtom r, [a, b])  -> PAtom r a b
  _                  -> error $ "EGraph.mkExpr: ill-formed node " ++ show h ++ " with " ++ show (length as) ++ " arguments"

-- | Adds an expression and all its subexpressions, and returns its class.
addExpr :: Expr -> EGraph -> (ClassId, EGraph)
addExpr e g0 =
  let (h, as) = decompose e
      (g1, cs) = L.mapAccumL (\g a -> let (c, g') = addExpr a g in (g', c)) g0 as
  in addNode (ENode h cs) g1

addNode :: ENode -> EGraph -> (ClassId, EGraph)
addNode n g =
  let n'@(ENode h cs) = canonNode g n
  in case Map.lookup n' (egNodes g) of
       Just c  -> (find c g, g)
       Nothing ->
         let c = egNext g
             cl = EClass 1 (Set.singleton n') Set.empty
             addParent cid gr =
               gr { egClasses = IM.adjust (\k -> k { ecParents = Set.insert (n', c) (ecParents k) }) cid (egClasses gr) }
             g' = L.foldl' (flip addParent) g { egNodes = Map.insert n' c (egNodes g)
                                              , egClasses = IM.insert c cl (egClasses g)
                                              , egHeads = Map.insertWith IS.union h (IS.singleton c) (egHeads g)
                                              , egNext = c + 1
                                              } (L.nub cs)
         in (c, g')

-- | Records that two classes are equal. Call 'rebuild' to restore congruence.
merge :: ClassId -> ClassId -> EGraph -> EGraph
merge a b g
  | ra == rb  = g
  | otherwise =
      let ca = egClasses g IM.! ra
          cb = egClasses g IM.! rb
          (big, small, cBig, cSmall)
            | ecSize ca >= ecSize cb = (ra, rb, ca, cb)
            | otherwise              = (rb, ra, cb, ca)
          merged = EClass
            { ecSize    = ecSize cBig + ecSize cSmall
            , ecNodes   = Set.union (ecNodes cBig) (ecNodes cSmall)
            , ecParents = Set.union (ecParents cBig) (ecParents cSmall)
            }
      in g { egUF = IM.insert small big (egUF g)
           , egClasses = IM.insert big merged (IM.delete small (egClasses g))
           , egPending = big : egPending g
           , egDirty = IS.insert big (egDirty g)
           }
  where
    ra = find a g
    rb = find b g

-- | Adds both expressions, records that they are equal and rebuilds the graph.
assertEqual :: Expr -> Expr -> EGraph -> EGraph
assertEqual e1 e2 g0 =
  let (c1, g1) = addExpr e1 g0
      (c2, g2) = addExpr e2 g1
  in rebuild (merge c1 c2 g2)

-- | Restores the congruence closure after merges: nodes whose children were
-- merged are re-canonicalized, and nodes that become equal have their classes
-- merged in turn.
rebuild :: EGraph -> EGraph
rebuild g = case egPending g of
  [] -> g
  pend -> rebuild $ L.foldl' repair g { egPending = [] } (L.nub (map (`find` g) pend))

repair :: EGraph -> ClassId -> EGraph
repair g0 c0 = case IM.lookup (find c0 g0) (egClasses g0) of
  Nothing -> g0
  Just cl ->
    let g1 = L.foldl' fixParent g0 (Set.toList (ecParents cl))
        r  = find c0 g1
        canonParents = Set.map (\(n, pc) -> (canonNode g1 n, find pc g1))
    in g1 { egClasses = IM.adjust (\k -> k { ecParents = canonParents (ecParents k) }) r (egClasses g1) }
  where
    fixParent g (n, pc) =
      let n' = canonNode g n
          g' = if n' == n then g else g { egNodes = Map.delete n (egNodes g) }
      in case Map.lookup n' (egNodes g') of
           Just q  -> merge pc q g'
           Nothing -> g' { egNodes = Map.insert n' (find pc g') (egNodes g') }

-- | The class of an expression, if all of it is present in the graph.
lookupExpr :: Expr -> EGraph -> Maybe ClassId
lookupExpr e g = do
  let (h, as) = decompose e
  cs <- mapM (`lookupExpr` g) as
  c <- Map.lookup (canonNode g (ENode h cs)) (egNodes g)
  return (find c g)

-- | Whether both expressions are present in the graph and equal in it.
equivalent :: Expr -> Expr -> EGraph -> Bool
equivalent a b g = case (lookupExpr a g, lookupExpr b g) of
  (Just ca, Just cb) -> ca == cb
  _                  -> False

-- | All the nodes with a given head, with the class they belong to.
nodesWithHead :: Head -> EGraph -> [(ClassId, ENode)]
nodesWithHead h g =
  [ (r, n)
  | r <- IS.toList $ IS.map (`find` g) $ Map.findWithDefault IS.empty h (egHeads g)
  , Just cl <- [IM.lookup r (egClasses g)]
  , n@(ENode h' _) <- Set.toList $ Set.map (canonNode g) (ecNodes cl)
  , h' == h
  ]

-- | Maps each class to its preferred member: the one with the fewest
-- operators, where constants are free. A class containing a literal is thus
-- represented by it.
--
-- The table is computed once; partially apply the result to query many
-- classes.
extractor :: EGraph -> (ClassId -> Expr)
extractor g = \c -> Mb.fromMaybe (error "EGraph.extractor: class not in the graph") (IM.lookup (find c g) best)
  where
    best :: IntMap Expr
    best = IM.map snd (go IM.empty)

    go :: IntMap (Int, Expr) -> IntMap (Int, Expr)
    go tbl =
      let tbl' = L.foldl' improve tbl (IM.toList (egClasses g))
      in if IM.size tbl' == IM.size tbl && sameCosts tbl tbl' then tbl else go tbl'

    sameCosts t1 t2 = IM.map fst t1 == IM.map fst t2

    improve tbl (r, cl) =
      L.foldl' (\t n -> case cost t n of
                          Just (k, e) | maybe True ((k <) . fst) (IM.lookup r t) -> IM.insert r (k, e) t
                          _ -> t)
               tbl (Set.toList (Set.map (canonNode g) (ecNodes cl)))

    cost tbl (ENode h cs) = do
      kids <- mapM (`IM.lookup` tbl) cs
      let k = nodeCost h + sum (map fst kids)
      return (k, mkExpr h (map snd kids))

    nodeCost (HLeaf (ECon _)) = 0
    nodeCost (HLeaf (ESym _)) = 0
    nodeCost _                = 1

-- | The preferred member of each node of the class, with child classes
-- represented by their preferred members. Cheap, but misses the combinations
-- of several members of child classes; see 'classMembersN'.
classMembers :: ClassId -> EGraph -> [Expr]
classMembers c g =
  let ex = extractor g
  in L.nub [ mkExpr h (map ex cs) | ENode h cs <- classNodes c g ]

-- | At most @n@ members of the class. The preferred member comes first. Child
-- classes are expanded to members up to a fixed depth, so classes that contain
-- an expression and one of its own subexpressions do not yield infinitely many
-- members.
classMembersN :: Int -> ClassId -> EGraph -> [Expr]
classMembersN n c g = take n $ L.nub $ ex c : go maxDepth c
  where
    ex = extractor g
    maxDepth = 3 :: Int
    go :: Int -> ClassId -> [Expr]
    go 0 k = [ex k]
    go d k = [ mkExpr h args
             | ENode h cs <- classNodes k g
             , args <- mapM (go (d - 1)) cs
             ]

-- | Whether any merge has happened. Without merges, every class has a single
-- node and matching modulo the graph is plain syntactic matching.
hasMerges :: EGraph -> Bool
hasMerges = not . IM.null . egUF

-- | The classes that grew by a merge since the last call, as current
-- representatives, and the graph with the record cleared.
takeDirty :: EGraph -> (IntSet, EGraph)
takeDirty g = (IS.map (`find` g) (egDirty g), g { egDirty = IS.empty })

-- | The classes of an expression and of its subexpressions that are in the
-- graph.
subtermClasses :: Expr -> EGraph -> [ClassId]
subtermClasses e g = maybe id (:) (lookupExpr e g) (concatMap (`subtermClasses` g) (snd (decompose e)))

-- | The representatives of all the classes.
classIds :: EGraph -> [ClassId]
classIds = IM.keys . egClasses

-- | The nodes of a class, with canonical child classes.
classNodes :: ClassId -> EGraph -> [ENode]
classNodes c g = case IM.lookup (find c g) (egClasses g) of
  Nothing -> []
  Just cl -> Set.toList (Set.map (canonNode g) (ecNodes cl))
