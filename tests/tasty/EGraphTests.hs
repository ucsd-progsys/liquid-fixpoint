{-# LANGUAGE OverloadedStrings #-}

module EGraphTests (tests) where

import           Language.Fixpoint.Solver.EGraph (EGraph)
import qualified Language.Fixpoint.Solver.EGraph as EG
import           Language.Fixpoint.Types
import qualified Data.List as L
import qualified Data.Map as Map
import qualified Data.Maybe as Mb
import           Test.Tasty
import           Test.Tasty.HUnit
import           Test.Tasty.QuickCheck

a, b, c, d :: Expr
a = EVar "a"
b = EVar "b"
c = EVar "c"
d = EVar "d"

f :: Expr -> Expr
f = EApp (EVar "f")

gg :: Expr -> Expr -> Expr
gg x y = EApp (EApp (EVar "g") x) y

build :: [Expr] -> [(Expr, Expr)] -> EGraph
build es eqs =
  let added = foldl (\g e -> snd (EG.addExpr e g)) EG.empty (es ++ concat [ [x, y] | (x, y) <- eqs ])
      cls = [ (classOf x added, classOf y added) | (x, y) <- eqs ]
  in EG.rebuild $ foldl (\g (cx, cy) -> EG.merge cx cy g) added cls

tests :: TestTree
tests = testGroup "EGraph"
  [ unitTests
  , testProperty "equivalence coincides with a naive congruence closure" prop_naive
  ]

unitTests :: TestTree
unitTests = testGroup "unit"
  [ testCase "hash-consing: the same expression has the same class" $ do
      let (c1, g1) = EG.addExpr (f a) EG.empty
          (c2, g4) = EG.addExpr (f a) g1
      c1 @?= c2
      EG.numClasses g4 @?= 2
  , testCase "distinct expressions are not equivalent" $
      EG.equivalent a b (build [a, b] []) @?= False
  , testCase "merged expressions are equivalent" $
      EG.equivalent a b (build [] [(a, b)]) @?= True
  , testCase "congruence: a == b implies f a == f b" $
      EG.equivalent (f a) (f b) (build [f a, f b] [(a, b)]) @?= True
  , testCase "congruence reaches nested and multi-argument applications" $
      EG.equivalent (gg (f a) c) (gg (f b) c) (build [gg (f a) c, gg (f b) c] [(a, b)]) @?= True
  , testCase "transitivity" $
      EG.equivalent a c (build [] [(a, b), (b, c)]) @?= True
  , testCase "congruence applies to terms added after the merge" $ do
      let g1 = EG.assertEqual a b EG.empty
          g5 = snd (EG.addExpr (f a) (snd (EG.addExpr (f b) g1)))
      EG.equivalent (f a) (f b) g5 @?= True
  , testCase "merging twice is idempotent" $ do
      let g1 = build [] [(a, b)]
      EG.numClasses (EG.assertEqual a b g1) @?= EG.numClasses g1
  , testCase "a cycle (a == f a) is handled" $ do
      let g = build [f (f a)] [(a, f a)]
      EG.equivalent a (f (f a)) g @?= True
  , testCase "lookupExpr does not add expressions" $
      EG.lookupExpr (f a) (build [a] []) @?= Nothing
  , testCase "nodesWithHead finds nodes by operator after merges" $ do
      let g = build [f a, f b, gg a b] [(a, b)]
      length (EG.nodesWithHead (EG.HFun "f") g) @?= 1
      length (EG.nodesWithHead (EG.HFun "g") g) @?= 1
  , testCase "the class of a merged expression exposes nodes of both" $ do
      let g = build [f a, gg a b] [(f a, gg a b)]
          cl = classOf ((f a)) g
      length (EG.classMembers cl g) @?= 2
  , testCase "extraction prefers literals" $ do
      let one = ECon (I 1)
          three = ECon (I 3)
          e = EBin Plus one one
          g = build [e, three] [(e, three)]
          cl = classOf e g
      EG.extractor g cl @?= three
  , testCase "extraction prefers the smaller member" $ do
      let g = build [f (f a), b] [(f (f a), b)]
          cl = classOf b g
      EG.extractor g cl @?= b
  , testCase "classMembersN enumerates combinations of child members" $ do
      let g = build [f a, f b] [(a, b)]
          cl = classOf ((f a)) g
      L.sort (EG.classMembersN 10 cl g) @?= L.sort [f a, f b]
  , testCase "classMembersN is bounded on cyclic classes" $ do
      let g = build [f a] [(a, f a)]
          cl = classOf a g
      let ms = EG.classMembersN 5 cl g
      assertBool "more than one member" (length ms > 1)
      assertBool "at most the requested members" (length ms <= 5)
  , testCase "decompose and mkExpr are inverse" $
      let es = [ a, f a, gg a b, EBin Plus a b, PAnd [PAtom Eq a b, PNot (PAtom Lt a b)]
               , EIte (PAtom Eq a b) c d, ENeg a ]
      in map (uncurry EG.mkExpr . EG.decompose) es @?= es
  ]

-- Terms for the property test

data T = A Int | F T | G T T
  deriving (Eq, Ord, Show)

instance Arbitrary T where
  arbitrary = sized (go . min 6)
    where
      go n | n <= 0 = A <$> choose (0, 3)
           | otherwise = oneof [ A <$> choose (0, 3), F <$> go (n - 1), G <$> go (n `div` 2) <*> go (n `div` 2) ]
  shrink (F t) = t : [ F t' | t' <- shrink t ]
  shrink (G s t) = s : t : [ G s' t | s' <- shrink s ] ++ [ G s t' | t' <- shrink t ]
  shrink _ = []

toExpr :: T -> Expr
toExpr (A i) = EVar (symbol ("a" ++ show i))
toExpr (F t) = f (toExpr t)
toExpr (G s t) = gg (toExpr s) (toExpr t)

subTerms :: T -> [T]
subTerms t = t : case t of
  A _   -> []
  F s   -> subTerms s
  G s u -> subTerms s ++ subTerms u

-- Reference implementation: labels each subterm with a class and iterates the
-- equalities and the congruence rule until nothing changes.
naiveEquivalent :: [(T, T)] -> (T, T) -> Bool
naiveEquivalent eqs (x, y) = lbl (loop initial) x == lbl (loop initial) y
  where
    universe = L.nub $ concatMap subTerms (x : y : concat [ [s, t] | (s, t) <- eqs ])
    initial = Map.fromList (zip universe [0 :: Int ..])
    lbl m t = Mb.fromMaybe (-1) (Map.lookup t m)

    loop m = let m' = congruence (foldl equate m eqs)
             in if m' == m then m else loop m'

    equate m (s, t) = relabel (lbl m s) (lbl m t) m
    relabel from to = Map.map (\k -> if k == from then to else k)

    congruence m = foldl (\acc (s, t) -> if sameShape s t && sameKids acc s t then relabel (lbl acc s) (lbl acc t) acc else acc)
                         m
                         [ (s, t) | s <- universe, t <- universe, s < t ]

    sameShape (F _) (F _)     = True
    sameShape (G _ _) (G _ _) = True
    sameShape _ _             = False

    sameKids m (F s) (F t)         = lbl m s == lbl m t
    sameKids m (G s1 s2) (G t1 t2) = lbl m s1 == lbl m t1 && lbl m s2 == lbl m t2
    sameKids _ _ _                 = False

prop_naive :: [(T, T)] -> T -> T -> Property
prop_naive eqs x y =
  let allTerms = x : y : concat [ [s, t] | (s, t) <- eqs ]
      g = build (map toExpr allTerms) [ (toExpr s, toExpr t) | (s, t) <- eqs ]
  in EG.equivalent (toExpr x) (toExpr y) g === naiveEquivalent eqs (x, y)

classOf :: Expr -> EGraph -> EG.ClassId
classOf e = Mb.fromMaybe (error "classOf: expression not in the graph") . EG.lookupExpr e
