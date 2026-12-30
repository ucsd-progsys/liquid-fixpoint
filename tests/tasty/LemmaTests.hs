{-# LANGUAGE OverloadedStrings #-}

module LemmaTests (tests) where

import Language.Fixpoint.Solver.Lemmas
import qualified Language.Fixpoint.Solver.Lemmas as Lemmas
import Language.Fixpoint.Solver.Rewrite (subExprs, subExprsPol, matchPartial)
import Language.Fixpoint.Solver.PLE (ICtx(..), getCandidates)
import qualified Data.HashMap.Strict as M
import Language.Fixpoint.Types
import Language.Fixpoint.Parse (autoRewriteP, doParse')
import Test.Tasty
import Test.Tasty.HUnit
import Control.Monad (foldM)
import qualified Data.List as L

x, y, z :: Expr
x = EVar "x"
y = EVar "y"
z = EVar "z"

f :: Expr -> Expr
f = EApp (EVar "f")

p :: Expr -> Expr
p = EApp (EVar "p")

vs :: [(Symbol, Sort)]
vs = [("x", intSort), ("y", intSort)]

parse :: Expr -> Maybe [Lemma]
parse = either (const Nothing) Just . lemmaFromExpr vs

comp :: LemmaLoc -> [BodyStep] -> Side -> Expr -> Component
comp l st s = Component (ComponentPath l st s)

concls :: Maybe [Lemma] -> Maybe [Atom]
concls = fmap (map lemConcl)

tests :: TestTree
tests =
    testGroup "Lemmas"
      [ lemmaParsingTests
      , autoRewriteTests
      , coverageTests
      , subExprTests
      , candidateTests
      , matchPartialTests
      , initialPendingTests
      , lemmaStateTests
      , addCandidateTests
      , equalityTests
      , newCandidatesTests
      , orderingTests
      , addLemmasTests
      ]

lemmaParsingTests :: TestTree
lemmaParsingTests = testGroup "Parsing"
  [ testCase "plain equality has no hypotheses" $
      parse (EEq (f x) y) @?=
        Just [Lemma vs [] (AEq EqEq (comp InConcl [] LeftSide (f x)) (comp InConcl [] RightSide y))]
  , testCase "iff is an equality" $
      concls (parse (PIff (p x) (p y))) @?=
        Just [AEq EqIff (comp InConcl [] LeftSide (p x)) (comp InConcl [] RightSide (p y))]
  , testCase "right-nested implications and conjunctive hypotheses are flattened" $
      parse (PImp (PAnd [p x, p y]) (PImp (EEq (f x) (f y)) (p z))) @?=
        Just [Lemma vs
               [ BAtom (AComp (comp (InHyp 0) [] Whole (p x)))
               , BAtom (AComp (comp (InHyp 1) [] Whole (p y)))
               , BAtom (AEq EqEq (comp (InHyp 2) [] LeftSide (f x)) (comp (InHyp 2) [] RightSide (f y)))
               ]
               (AComp (comp InConcl [] Whole (p z)))]
  , testCase "left-nested implications are preserved" $
      parse (PImp (PImp (p x) (p y)) (p z)) @?=
        Just [Lemma vs
               [BImp (BAtom (AComp (comp (InHyp 0) [Ante] Whole (p x))))
                     (BAtom (AComp (comp (InHyp 0) [Cons] Whole (p y))))]
               (AComp (comp InConcl [] Whole (p z)))]
  , testCase "conjunctive conclusions yield one lemma each" $
      fmap length (parse (PImp (p x) (PAnd [p y, EEq (f x) y]))) @?= Just 2
  , testCase "top-level disjunction is a component" $
      concls (parse (POr [p x, p y])) @?= Just [AComp (comp InConcl [] Whole (POr [p x, p y]))]
  , testCase "isEquality recognises == and <=>" $ do
      isEquality (EEq x y) @?= Just (x, y)
      isEquality (PIff x y) @?= Just (x, y)
      isEquality (p x) @?= Nothing
  , testCase "equality side that is an equality is rejected" $
      parse (EEq (EEq x y) z) @?= Nothing
  , testCase "equality side that is a conjunction is rejected" $
      parse (EEq (f x) (PAnd [p x, p y])) @?= Nothing
  , testCase "bad equality nested in a hypothesis is rejected" $
      parse (PImp (PImp (EEq (EEq x y) z) (p y)) (p z)) @?= Nothing
  ]

autoRewriteTests :: TestTree
autoRewriteTests = testGroup "AutoRewrite"
  [ testCase "equality rewrite round-trips" $
      roundTrip (mkEqRewrite [arg "x"] (f x) y)
  , testCase "hypotheses round-trip" $
      roundTrip (AutoRewrite [arg "x", arg "y"] [p x, p y] (EEq (f x) (f y)))
  , testCase "non-equality conclusion round-trips" $
      roundTrip (AutoRewrite [arg "x"] [p x] (p y))
  , testCase "arEquality sees both == and <=>" $ do
      arEquality (mkEqRewrite [] x y) @?= Just (x, y)
      arEquality (AutoRewrite [] [] (PIff x y)) @?= Just (x, y)
      arEquality (AutoRewrite [] [] (p x)) @?= Nothing
  ]
  where
    arg s = RR intSort (Reft (s, PTrue))
    roundTrip rw = doParse' autoRewriteP "test" (render rw) @?= rw
    render (AutoRewrite as hs c) =
      unwords (map showFix as) ++ " = { " ++ concatMap (\h -> showFix h ++ " => ") hs ++ showFix c ++ " }"

coverageTests :: TestTree
coverageTests = testGroup "Coverage"
  [ testCase "variables of matchable components are covered" $
      uncoveredVars ["x", "y"] [EEq (f x) (f y)] @?= []
  , testCase "unused variables are reported as not occurring" $
      uncoveredVars ["x", "y"] [PImp (p x) (p x)] @?= [("y", False)]
  , testCase "bare-variable components do not cover" $ do
      uncoveredVars ["x", "y"] [EEq x (f y)] @?= [("x", True)]
      uncoveredVars ["q", "x"] [PImp (EVar "q") (p x)] @?= [("q", True)]
  , testCase "hypotheses can cover variables" $
      uncoveredVars ["x", "y"] [PAnd [p y], EEq (f x) (f x)] @?= []
  ]

subExprTests :: TestTree
subExprTests = testGroup "subExprsPol"
  [ testCase "polarities of an implication with a negation" $
      pols Pos (PImp (PAtom Lt x y) (PNot (p x))) @?=
        [ (PImp (PAtom Lt x y) (PNot (p x)), Pos)
        , (PAtom Lt x y, Neg), (x, Neg), (y, Neg)
        , (PNot (p x), Pos), (p x, Neg), (x, Neg) ]
  , testCase "iff operands occur in both polarities" $
      pols Pos (PIff (p x) y) @?=
        [ (PIff (p x) y, Pos)
        , (p x, Pos), (x, Pos), (p x, Neg), (x, Neg)
        , (y, Pos), (y, Neg) ]
  , testCase "subExprs does not enter not nor iff twice" $
      map fst (subExprs (PAnd [PNot (p x), PIff x y])) @?=
        [PAnd [PNot (p x), PIff x y], PNot (p x), PIff x y, x, y]
  , testCase "rebuilding the context gives back the expression" $
      let e = PImp (PAnd [p x, PNot (PIff (f x) y)]) (EIte (p y) (f x) y)
      in  assertBool "context law"
            (and [ g s == e | (s, _, g) <- subExprsPol Pos e ]
             && and [ g s == e | (s, g) <- subExprs e ])
  ]
  where
    pols q e = [ (s, o) | (s, o, _) <- subExprsPol q e ]

candidateTests :: TestTree
candidateTests = testGroup "getCandidates"
  [ testCase "candidates carry the polarity of where they come from" $
      let goal = p x
          hyp = p y
          ictx = emptyICtx
            { icCands = M.fromList [(goal, Pos), (hyp, Neg)]
            }
      in  [ (e, o) | (e, o, _) <- getCandidates (icCands ictx) ] @?=
            sortedOn [(goal, Pos), (x, Pos), (hyp, Neg), (y, Neg)]
  , testCase "a candidate shared by several constraints is reported once per polarity" $
      let ictx = emptyICtx
            { icCands = M.fromList [(x, Lemmas.Both)]
            }
      in  length (getCandidates (icCands ictx)) @?= 2
  ]
  where
    sortedOn = id
    emptyICtx = ICtx
      { icAssms = mempty, icCands = mempty, icEquals = mempty, icSimpl = mempty
      , icSubcId = Nothing, icANFs = [], icLRWs = mempty
      , icEtaBetaFlag = False, icExtensionalityFlag = False
      , icLocalRewritesFlag = False, icBindIds = mempty
      , icExVars = []
      , icFreshExistentialCounter = 0
      , icInitialLHSs = mempty
      , icGoalVars = []
      , icNodeVars = []
      , icNodeRepl = []
      , icEmitted = mempty
      , icInstEqs = mempty
      , icLemmaSts = Nothing
      , icPendEqs = []
      , icRwCids = []
      }

matchPartialTests :: TestTree
matchPartialTests = testGroup "matchPartial"
  [ testCase "extends the substitution" $
      matchPartial ["x", "y"] (Su (M.fromList [("x", z)])) (f x `EApp` y) (f z `EApp` z)
        @?= Just (Su (M.fromList [("x", z), ("y", z)]))
  , testCase "conflicting binding fails" $
      matchPartial ["x"] (Su (M.fromList [("x", z)])) (f x) (f y) @?= Nothing
  , testCase "consistent re-binding is accepted" $
      matchPartial ["x"] (Su (M.fromList [("x", y)])) (f x) (f y)
        @?= Just (Su (M.fromList [("x", y)]))
  , testCase "only listed variables are bound" $
      matchPartial ["x"] (Su mempty) (f y) (f z) @?= Nothing
  , testCase "matching is idempotent" $
      let r = matchPartial ["x", "y"] (Su mempty) (f x `EApp` y) (f z `EApp` x)
      in  (r >>= \su -> matchPartial ["x", "y"] su (f x `EApp` y) (f z `EApp` x)) @?= r
  ]

initialPendingTests :: TestTree
initialPendingTests = testGroup "initialPending"
  [ testCase "equality in the conclusion matches either side, any polarity" $ do
      let l = lemma [] (PAtom Eq (f x) (f y))
      map (matchedSides l) [Pos, Neg, Both] @?= replicate 3 [LeftSide, RightSide]
  , testCase "equality in a hypothesis matches only Neg" $ do
      let l = lemma [PAtom Eq (f x) y] (p x)
      matchedSides l Pos @?= []
      matchedSides l Neg @?= [LeftSide]
  , testCase "non-equality conclusion matches only Pos" $ do
      let l = lemma [] (p x)
      length (initialPending l (cand Pos (p z))) @?= 1
      length (initialPending l (cand Neg (p z))) @?= 0
  , testCase "non-equality hypothesis matches only Neg" $ do
      let l = lemma [p x] (PAtom Lt x y)
      map (cmpPath . fst) (concatMap plMatched (initialPending l (cand Neg (p z))))
        @?= [ComponentPath (InHyp 0) [] Whole]
      length (initialPending l (cand Pos (p z))) @?= 0
  , testCase "antecedent of a nested implication flips the polarity" $ do
      let l = Lemma vs [BImp (BAtom (AComp (Component (ComponentPath (InHyp 0) [Ante] Whole) (p x))) )
                             (BAtom (AComp (Component (ComponentPath (InHyp 0) [Cons] Whole) (p y))))]
                       (AComp (Component (ComponentPath InConcl [] Whole) (PAtom Lt x y)))
      length (initialPending l (cand Pos (p z))) @?= 1
  , testCase "bare variable components are not matched" $
      length (initialPending (lemma [] x) (cand Pos z)) @?= 0
  , testCase "the substitution binds the variables of the component" $
      [ plSubst pl | pl <- initialPending (lemma [] (p x)) (cand Pos (p z)) ]
        @?= [Su (M.fromList [("x", z)])]
  ]
  where
    cand pol e = Candidate e pol ()
    lemma hs c = case lemmaFromExpr vs (foldr PImp c hs) of
      Right [l] -> l
      _         -> error "lemma did not parse into exactly one lemma"
    matchedSides l pol =
      [ cpSide (cmpPath c) | pl <- initialPending l (cand pol (f z)), (c, _) <- plMatched pl ]

lemmaStateTests :: TestTree
lemmaStateTests = testGroup "LemmaState"
  [ testCase "headKey" $ do
      headKey ["f"] (EApp (EVar "f") x) @?= Just HKWild
      headKey [] (EApp (EVar "g") x) @?= Just (HKApp "g" 1)
      headKey [] x @?= Nothing
  , testCase "lookup returns lemmas with an admissible unmatched component" $ do
      let st = newLemmaState [lemma1, lemma2]
      length (pendingFor (HKApp "p" 1) Neg st) @?= 1
      length (pendingFor (HKApp "p" 1) Pos st) @?= 0
      length (pendingFor (HKApp "q" 1) Pos st) @?= 1
      length (pendingFor (HKApp "g" 1) Pos st) @?= 0
  , testCase "wildcard bucket is included" $ do
      let st = newLemmaState [lemmaW]
      length (pendingFor (HKApp "anything" 1) Pos st) @?= 1
  , testCase "equal pending lemmas are registered once" $ do
      let pl = firstPending lemma1 (Candidate (p z) Neg (1 :: Int))
          st0 = newLemmaState [lemma1]
      (r1, st1) <- registerPending ops pl st0
      (r2, st2) <- registerPending ops pl st1
      (r1, r2) @?= (Fresh, Unchanged)
      M.size (lsPendingSeen st2) @?= 2
  , testCase "collision keeps the weaker constraints" $ do
      let cand n = firstPending lemma1 (Candidate (p z) Neg n)
      (_, st1) <- registerPending ops (cand 5) (newLemmaState [lemma1])
      (r, st2) <- registerPending ops (cand 3) st1
      r @?= Weakened
      map (cdOC . snd) (concatMap plMatched (M.elems (lsPendingSeen st2))) @?= [3]
      (r', _) <- registerPending ops (cand 4) st2
      r' @?= Unchanged
  , testCase "collision uses the union if neither is weaker" $ do
      let cand n = firstPending lemma1 (Candidate (p z) Neg n)
      (_, st1) <- registerPending setOps (cand [1]) (newLemmaState [lemma1])
      (_, st2) <- registerPending setOps (cand [2]) st1
      map (cdOC . snd) (concatMap plMatched (M.elems (lsPendingSeen st2))) @?= [[1, 2 :: Int]]
  , testCase "instantiated lemmas are deduplicated" $ do
      let pl = firstPending lemma1 (Candidate (p z) Neg (1 :: Int))
          pl' = pl { plSubst = Su (M.fromList [("x", z), ("y", y)]) }
      case mkInstLemma pl' of
        Nothing -> assertFailure "should be fully instantiated"
        Just (k, il) -> do
          (r1, st1) <- registerInstantiated ops k il (newLemmaState [lemma1])
          (r2, _) <- registerInstantiated ops k il st1
          (r1, r2) @?= (Fresh, Unchanged)
  ]
  where
    lemma1 = mkLemma [p x] (PAtom Lt x y)
    lemma2 = mkLemma [] (EApp (EVar "q") x)
    lemmaW = either (error "w") (firstLemma) (lemmaFromExpr [("g", intSort), ("x", intSort)] (PAtom Eq (EApp (EVar "g") x) x))
    mkLemma hs c = case lemmaFromExpr vs (foldr PImp c hs) of
      Right [l] -> l
      _         -> error "lemma"
    ops :: OCOps IO Int
    ops = OCOps (\a b -> return (a <= b)) (\a b -> return (max a b)) (\c _ _ -> return c) (const (return True))
    setOps :: OCOps IO [Int]
    setOps = OCOps (\a b -> return (all (`elem` b) a && a == b)) (\a b -> return (a ++ b)) (\c _ _ -> return c) (const (return True))
    firstLemma ls = case ls of { (l:_) -> l; [] -> error "no lemma" }

firstPending :: Lemma -> Candidate oc -> PendingLemma oc
firstPending l c = case initialPending l c of
  (pl:_) -> pl
  []     -> error "no pending lemma"

addCandidateTests :: TestTree
addCandidateTests = testGroup "addCandidate"
  [ testCase "all arrival orders give the same emission" $ do
      let l = mkL [p x, EApp (EVar "q") y] (PAtom Lt x y)
          cs = [Candidate (p z) Neg (0 :: Int), Candidate (EApp (EVar "q") x) Neg 0]
          run order = do
            (_, es) <- foldM (\(st, acc) c -> do (st', e, _) <- addCandidate ops c st
                                                 return (st', acc ++ e))
                             (newLemmaState [l], []) order
            return [ (ilHyps il, ilConcl il) | Emission _ il <- es ]
      a <- run cs
      b <- run (reverse cs)
      length a @?= 1
      a @?= b
  , testCase "one candidate matching both sides of an equality" $ do
      let l = mkL [] (PAtom Eq (f x) (f y))
      (_, es, _) <- addCandidate ops (Candidate (f z) Pos (0 :: Int)) (newLemmaState [l])
      [ ilConcl il | Emission _ il <- es ] @?= [PAtom Eq (f z) (f z)]
  , testCase "adding a candidate twice changes nothing" $ do
      let l = mkL [p x] (PAtom Lt x y)
          c = Candidate (p z) Neg (0 :: Int)
      (st1, _, _) <- addCandidate ops c (newLemmaState [l])
      (st2, es, _) <- addCandidate ops c st1
      length es @?= 0
      M.size (lsPendingSeen st2) @?= M.size (lsPendingSeen st1)
  , testCase "pending count is reported" $ do
      (st, _, _) <- addCandidate ops (Candidate (p z) Neg (0 :: Int)) (newLemmaState [mkL [p x] (PAtom Lt x y)])
      lsMaxPending st @?= 2
  , testCase "variables are only bound to expressions of their sort" $ do
      let size = EApp (EVar "size")
          g a b = EApp (EApp (EVar "g") a) b
          lemma xs c = case lemmaFromExpr xs (PAtom Eq c (ECon (I 0))) of
                         Right [l] -> l
                         _         -> error "lemma"
          sizeOf t = lemma [("s", t)] (size (EVar "s"))
          gOf = lemma [("x", FObj "t"), ("y", FObj "t")] (g x y)
          int v = ECst (EVar v) intSort
          bool v = ECst (EVar v) boolSort
          emitted ls c = do
            (_, es, _) <- addCandidate ops (Candidate c Pos (0 :: Int)) (newLemmaState ls)
            return (length es)
      ns <- sequence
        [ emitted [sizeOf intSort] (size (int "a"))
        , emitted [sizeOf intSort] (size (bool "b"))
        , emitted [sizeOf (FObj "t")] (size (int "c"))
        , emitted [gOf] (g (int "a") (int "b"))
        , emitted [gOf] (g (int "a") (bool "b"))
        , emitted [sizeOf boolSort, sizeOf intSort] (size (int "a"))
        , emitted [sizeOf intSort, sizeOf boolSort] (size (int "a"))
        ]
      ns @?= [1, 0, 1, 1, 0, 1, 1]
  ]
  where
    mkL hs c = case lemmaFromExpr vs (foldr PImp c hs) of
      Right [l] -> l
      _         -> error "lemma"
    ops :: OCOps IO Int
    ops = OCOps (\a b -> return (a <= b)) (\a b -> return (max a b)) (\c _ _ -> return c) (const (return True))

newCandidatesTests :: TestTree
newCandidatesTests = testGroup "newCandidates"
  [ testCase "goal matching the conclusion: hypotheses are goals" $
      sortPairs (cands (lemma [p x, q y] (PAtom Lt x y)) (PAtom Lt z z) Pos)
        @?= sortPairs [(p z, Pos), (q z, Pos)]
  , testCase "assumption matching a hypothesis: conclusion derived, other hypothesis goal" $
      sortPairs (cands (lemma [p x, q y] (PAtom Lt x y)) (p z) Neg)
        @?= sortPairs [(PAtom Lt z y, Neg), (q y, Pos)]
  , testCase "equality conclusion matched: hypotheses are goals, other side keeps polarity" $
      sortPairs (cands (lemma [p x] (PAtom Eq (f x) (g x))) (f z) Neg)
        @?= sortPairs [(g z, Neg), (p z, Pos)]
  , testCase "hypothesis matched, equality conclusion sides are Both" $
      sortPairs (cands (lemma [p x] (PAtom Eq (f x) (g x))) (p z) Neg)
        @?= sortPairs [(f z, Both), (g z, Both)]
  , testCase "backward use: goal on the conclusion makes the hypotheses goals" $
      sortPairs (cands (lemma [mem x m0, sub m0 m1] (mem x m1)) (mem z m2) Pos)
        @?= sortPairs [(mem z (EVar "m0"), Pos), (sub (EVar "m0") m2, Pos)]
  ]
  where
    q e = EApp (EVar "q") e
    g e = EApp (EVar "g") e
    mem a b = EApp (EApp (EVar "mem") a) b
    sub a b = EApp (EApp (EVar "sub") a) b
    m0 = EVar "m0"
    m1 = EVar "m1"
    m2 = EVar "m2"
    lemma hs c = case lemmaFromExpr vs' (foldr PImp c hs) of
      Right [l] -> l
      _         -> error "lemma did not parse into exactly one lemma"
    vs' = [(s, intSort) | s <- ["x", "y", "m0", "m1"]]
    sortPairs = L.sortOn show
    cands l e pol =
      let pl = case initialPending l (Candidate e pol ()) of
                 (pl':_) -> pl'
                 []      -> error "no match"
      in  newCandidates pl (subst (plSubst pl))

orderingTests :: TestTree
orderingTests = testGroup "ordering constraints"
  [ testCase "mergeOC: keeps the weaker, or the union" $ do
      mergeOC fuel 5 (3 :: Int) >>= (@?= (5, False))
      mergeOC fuel 3 5 >>= (@?= (5, True))
      mergeOC sets [1] [2 :: Int] >>= (@?= ([1, 2], True))
  , testCase "a new candidate is accepted when the refined constraints are satisfiable" $ do
      (_, es, cs) <- addCandidate fuel (Candidate (p z) Neg 1) (newLemmaState [lemma1])
      length es @?= 1
      [ (cdExpr c, cdPol c, cdOC c) | c <- cs ] @?= [(q z, Neg, 0)]
  , testCase "a new candidate is rejected when they are not, but the lemma is still emitted" $ do
      (_, es, cs) <- addCandidate fuel (Candidate (p z) Neg 0) (newLemmaState [lemma1])
      length es @?= 1
      length cs @?= 0
  , testCase "the constraints of a candidate are the union over the matched ones" $ do
      let l = lemma [p x, q y] (PAtom Lt x y)
      (_, _, cs) <- foldM (\(st, _, acc) c -> do (st', e, c') <- addCandidate fuel c st
                                                 return (st', e, acc ++ c'))
                          (newLemmaState [l], [], [])
                          [Candidate (p z) Neg 3, Candidate (q z) Neg 1]
      [ cdOC c | c <- cs, cdExpr c == PAtom Lt z z ] @?= [2]
  , testCase "a weaker duplicate admits candidates the first one rejected" $ do
      let c n = Candidate (p z) Neg n
      (st1, es1, cs1) <- addCandidate fuel (c 0) (newLemmaState [lemma1])
      (_, es2, cs2) <- addCandidate fuel (c 3) st1
      (length es1, length cs1) @?= (1, 0)
      (length es2, [ (cdExpr d, cdOC d) | d <- cs2 ]) @?= (0, [(q z, 2)])
  , testCase "an equal duplicate offers nothing new" $ do
      let c = Candidate (p z) Neg (3 :: Int)
      (st1, _, _) <- addCandidate fuel c (newLemmaState [lemma1])
      (_, es, cs) <- addCandidate fuel c st1
      (length es, length cs) @?= (0, 0)
  , testCase "merging classes offers the lemma consequences with the constraints of the candidate that matched" $ do
      let l2 = case lemmaFromExpr [("y", intSort)] (PImp (q y) (EApp (EVar "u") y)) of
                 Right [l] -> l
                 _         -> error "lemma"
          u e = EApp (EVar "u") e
          feed st c = do (st', _, cs') <- addCandidate fuel c st
                         return (st', cs')
      (st1, _) <- feed (newLemmaState [lemma1, l2]) (Candidate (p ea) Neg 1)
      (st2, cs2) <- feed st1 (Candidate (p eb) Neg 4)
      [ cdOC c | c <- cs2, cdExpr c == u eb ] @?= [2]
      [ cdOC c | c <- cs2, cdExpr c == u ea ] @?= []
      (_, _, cs3) <- addEqualities fuel emptySEnv [(q ea, q eb)] (st2, [], [])
      [ cdOC c | c <- cs3, cdExpr c == u ea ] @?= [2]
  , testCase "past the node limit equalities are ignored and the limit is reported" $ do
      let l = lemma [q x] (EApp (EVar "u") x)
      (st, _, cs) <- addCandidate fuel (Candidate (q ea) Neg 0) (withLimits (Limits 0 10) (newLemmaState [l]))
      (st', es, _) <- addEqualities fuel emptySEnv [(ea, eb)] (st, [], cs)
      (lsLimitHit st', length es) @?= (True, 0)
  , testCase "the number of matches modulo equalities is bounded" $ do
      let l = lemma [q x] (EApp (EVar "u") x)
          cs = [EVar "c1", EVar "c2", EVar "c3", EVar "c4"]
          run lim = do
            (st, _, cs0) <- foldM (\(s, e, k) c -> do (s', e', k') <- addCandidate fuel (Candidate (q c) Neg 0) s
                                                      return (s', e ++ e', k ++ k'))
                                  (withLimits lim (newLemmaState [l]), [], []) cs
            addEqualities fuel emptySEnv [(q (EVar "c1"), q c) | c <- drop 1 cs] (st, [], cs0)
      (st1, _, _) <- run (Limits 10000 100)
      (st2, _, _) <- run (Limits 10000 1)
      (lsLimitHit st1, lsLimitHit st2) @?= (False, True)
  ]
  where
    q e = EApp (EVar "q") e
    ea = EVar "a"
    eb = EVar "b"
    lemma hs c = case lemmaFromExpr vs (foldr PImp c hs) of
      Right [l] -> l
      _         -> error "lemma"
    lemma1 = case lemmaFromExpr [("x", intSort)] (PImp (p x) (q x)) of
      Right [l] -> l
      _         -> error "lemma"
    -- the constraints are the remaining rewrite steps
    fuel :: OCOps IO Int
    fuel = OCOps (\a b -> return (a >= b)) (\a b -> return (max a b)) (\c _ _ -> return (c - 1)) (\c -> return (c >= 0))
    sets :: OCOps IO [Int]
    sets = OCOps (\a b -> return (all (`elem` b) a && a == b)) (\a b -> return (a ++ b)) (\c _ _ -> return c) (const (return True))

addLemmasTests :: TestTree
addLemmasTests = testGroup "addLemmas"
  [ testCase "keeps what was matched and adds roots for new lemmas only" $ do
      (st1, es1, _) <- addCandidate ops (Candidate (p z) Neg 0) (newLemmaState [l1])
      let st2 = addLemmas [l1, l2] st1
      length (lsLemmas st2) @?= 2
      M.size (lsInstantiated st2) @?= M.size (lsInstantiated st1)
      length es1 @?= 1
      (_, es2, _) <- addCandidate ops (Candidate (EApp (EVar "r") z) Neg 0) st2
      length es2 @?= 1
      (_, es3, _) <- addCandidate ops (Candidate (p z) Neg 0) st2
      length es3 @?= 0
  ]
  where
    mk hs c = case lemmaFromExpr [("x", intSort)] (foldr PImp c hs) of
      Right [l] -> l
      _         -> error "lemma"
    l1 = mk [p x] (EApp (EVar "q") x)
    l2 = mk [EApp (EVar "r") x] (EApp (EVar "q") x)
    ops :: OCOps IO Int
    ops = OCOps (\a b -> return (a >= b)) (\a b -> return (max a b)) (\c _ _ -> return c) (const (return True))

equalityTests :: TestTree
equalityTests = testGroup "addEqualities"
  [ testCase "a repeated variable matches candidates that become equal" $ do
      let l = mk [pair x x] (EApp (EVar "r") x)
      (st, es0, cs) <- addCandidate ops (Candidate (pair a b) Neg 0) (newLemmaState [l])
      length es0 @?= 0
      (_, es, _) <- addEqualities ops emptySEnv [(a, b)] (st, [], cs)
      length es @?= 1
  , testCase "a candidate matches through an equal expression" $ do
      let l = mk [f x] (EApp (EVar "q") x)
      (st, es0, cs) <- addCandidate ops (Candidate (EApp (EVar "g") c) Neg 0) (newLemmaState [l])
      length es0 @?= 0
      (_, es, _) <- addEqualities ops emptySEnv [(EApp (EVar "g") c, f a)] (st, [], cs)
      [ (ilHyps il, ilConcl il) | Emission _ il <- es ] @?= [([f a], EApp (EVar "q") a)]
  , testCase "instances equal modulo the graph are emitted once" $ do
      let l = mk [p x] (EApp (EVar "q") x)
          three = ECon (I 3)
      (st1, _, _) <- addCandidate ops (Candidate (p a) Neg 0) (newLemmaState [l])
      (st2, es2, cs2) <- addCandidate ops (Candidate (p b) Neg 0) st1
      (st3, es3, cs3) <- addEqualities ops emptySEnv [(a, three)] (st2, [], cs2)
      (_, es4, _) <- addEqualities ops emptySEnv [(b, three)] (st3, [], cs3)
      length es2 @?= 1
      [ ilConcl il | Emission _ il <- es3 ] @?= [EApp (EVar "q") three]
      length es4 @?= 0
  , testCase "without equalities the behaviour is syntactic" $ do
      let l = mk [pair x x] (EApp (EVar "r") x)
      (_, es, _) <- addCandidate ops (Candidate (pair a b) Neg 0) (newLemmaState [l])
      length es @?= 0
  ]
  where
    a = EVar "a"
    b = EVar "b"
    c = EVar "c"
    pair u v = EApp (EApp (EVar "pair") u) v
    mk hs concl = case lemmaFromExpr [("x", intSort)] (foldr PImp concl hs) of
      Right [l] -> l
      _         -> error "lemma"
    ops :: OCOps IO Int
    ops = OCOps (\u v -> return (u >= v)) (\u v -> return (max u v)) (\k _ _ -> return k) (const (return True))
