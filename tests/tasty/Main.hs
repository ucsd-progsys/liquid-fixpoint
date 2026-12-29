{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified ParserTests
import qualified ShareMapTests
import qualified SubstitutionTests
import qualified SimplifyTests
import qualified SimplifyKVarTests
import qualified InterpretTests
import qualified UndoANFTests
import qualified LemmaTests
import qualified EGraphTests
import qualified EMatchTests
import Test.Tasty

main :: IO ()
main = defaultMain $ testGroup "Tests"
  [ ParserTests.tests
  , ShareMapTests.tests
  , SubstitutionTests.tests
  , SimplifyTests.tests
  , SimplifyKVarTests.tests
  , InterpretTests.tests
  , UndoANFTests.tests
  , LemmaTests.tests
  , EGraphTests.tests
  , EMatchTests.tests
  ]
