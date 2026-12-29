{-# LANGUAGE OverloadedStrings #-}

module EMatchTests (tests) where

import           Language.Fixpoint.Solver.EGraph (EGraph, ClassId)
import qualified Language.Fixpoint.Solver.EGraph as EG
import           Language.Fixpoint.Solver.EMatch
import           Language.Fixpoint.Solver.Rewrite (matchPartial)
import           Language.Fixpoint.Types
import qualified Data.HashMap.Strict as HM
import qualified Data.Map as Map
import qualified Data.Maybe as Mb
import           Test.Tasty
import           Test.Tasty.HUnit
import           Test.Tasty.QuickCheck

tests :: TestTree
tests = testGroup "EMatch"
  [ testGroup "unit"
    [ testCase "a variable binds to the class of the matched subterm" $ do
        let g = graph [f a] []
        map (Map.map (cls g)) (ematchAt vs (f x) (cls' g (f a)) g) @?= [Map.fromList [("x", cls' g a)]]
    , testCase "a repeated variable requires equivalent terms" $ do
        let g0 = graph [gg a b] []
            g1 = graph [gg a b] [(a, b)]
        ematchAt vs (gg x x) (cls' g0 (gg a b)) g0 @?= []
        length (ematchAt vs (gg x x) (cls' g1 (gg a b)) g1) @?= 1
    , testCase "matches through a merged member of the class" $ do
        -- c == g a b, so f c matches the pattern f (g ?x ?y)
        let g = graph [f c, gg a b] [(c, gg a b)]
        map (substFromClasses g) (ematchAt vs (f (gg x y)) (cls' g (f c)) g)
          @?= [Su (HM.fromList [("x", a), ("y", b)])]
    , testCase "a class with several members yields several matches" $ do
        let g = graph [f a, f b, gg c d] [(f a, gg c d), (f b, gg c d)]
        length (ematchAt vs (f x) (cls' g (gg c d)) g) @?= 2
    , testCase "congruence makes patterns with repeated variables match" $ do
        -- a == b implies g (f a) (f b) is g ?x ?x with ?x = f a
        let g = graph [gg (f a) (f b)] [(a, b)]
        length (ematchAt vs (gg x x) (cls' g (gg (f a) (f b))) g) @?= 1
    , testCase "ematchAll finds the matches in every class" $ do
        let g = graph [f a, f b, gg a b] []
        length (ematchAll vs (f x) g) @?= 2
    , testCase "casts are ignored in the pattern and looked through in the graph" $ do
        let sx = FObj "s"
            g = graph [ECst (f a) sx] []
        length (ematchAt vs (ECst (f x) sx) (cls' g (ECst (f a) sx)) g) @?= 1
        length (ematchAt vs (f x) (cls' g (ECst (f a) sx)) g) @?= 1
    , testCase "cycles of casts terminate" $ do
        let sx = FObj "s"
            g = graph [ECst a sx, ECst b sx] [(a, ECst b sx), (b, ECst a sx)]
        length (ematchAt vs (f x) (cls' g a) g) @?= 0
    , testCase "ematchSubst prefers literals when converting classes" $ do
        let three = ECon (I 3)
            g = graph [f a] [(a, three)]
        ematchSubst vs (Su mempty) (f x) (cls' g (f a)) g @?= [Su (HM.fromList [("x", three)])]
    , testCase "ematchSubst respects existing bindings up to equivalence" $ do
        let g = graph [gg a b, f c] [(a, c)]
            su = Su (HM.fromList [("x", c)])
        length (ematchSubst vs su (gg x y) (cls' g (gg a b)) g) @?= 1
        length (ematchSubst vs (Su (HM.fromList [("x", d)])) (gg x y) (cls' g (gg a b)) g) @?= 0
    , testCase "module qualifiers are ignored" $ do
        let g = graph [EApp (EVar "M.f") a] []
        length (ematchAt vs (f x) (cls' g (EApp (EVar "M.f") a)) g) @?= 1
    ]
  , testProperty "without merges ematch coincides with matchPartial" prop_matchPartial
  ]

a, b, c, d, x, y :: Expr
a = EVar "a"
b = EVar "b"
c = EVar "c"
d = EVar "d"
x = EVar "x"
y = EVar "y"

vs :: [Symbol]
vs = ["x", "y"]

f :: Expr -> Expr
f = EApp (EVar "f")

gg :: Expr -> Expr -> Expr
gg u v = EApp (EApp (EVar "g") u) v

graph :: [Expr] -> [(Expr, Expr)] -> EGraph
graph es eqs = foldl (\g (u, v) -> EG.assertEqual u v g) added eqs
  where
    added = foldl (\g e -> snd (EG.addExpr e g)) EG.empty (es ++ concat [ [u, v] | (u, v) <- eqs ])

cls' :: EGraph -> Expr -> ClassId
cls' g e = Mb.fromMaybe (error "cls': expression not in the graph") (EG.lookupExpr e g)

cls :: EGraph -> ClassId -> ClassId
cls g k = EG.find k g

-- Patterns and ground terms for the property test

data P = PV Int | PA Int | PF P | PG P P
  deriving Show

instance Arbitrary P where
  arbitrary = sized (go . min 5)
    where
      go n | n <= 0 = oneof [PV <$> choose (0, 1), PA <$> choose (0, 1)]
           | otherwise = oneof [ PV <$> choose (0, 1), PA <$> choose (0, 1), PF <$> go (n - 1)
                               , PG <$> go (n `div` 2) <*> go (n `div` 2) ]

data G = GA Int | GF G | GG G G
  deriving Show

instance Arbitrary G where
  arbitrary = sized (go . min 5)
    where
      go n | n <= 0 = GA <$> choose (0, 1)
           | otherwise = oneof [ GA <$> choose (0, 1), GF <$> go (n - 1), GG <$> go (n `div` 2) <*> go (n `div` 2) ]

patExpr :: P -> Expr
patExpr (PV i) = EVar (symbol ("x" ++ show i))
patExpr (PA i) = EVar (symbol ("a" ++ show i))
patExpr (PF p) = f (patExpr p)
patExpr (PG p q) = gg (patExpr p) (patExpr q)

gndExpr :: G -> Expr
gndExpr (GA i) = EVar (symbol ("a" ++ show i))
gndExpr (GF t) = f (gndExpr t)
gndExpr (GG s t) = gg (gndExpr s) (gndExpr t)

prop_matchPartial :: P -> G -> Property
prop_matchPartial p t =
  let e = gndExpr t
      pat = patExpr p
      pvs = ["x0", "x1"]
      g = graph [e] []
      expected = maybe [] (: []) (matchPartial pvs (Su mempty) pat e)
  in ematchSubst pvs (Su mempty) pat (cls' g e) g === expected
