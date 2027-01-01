{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified ParserTests
import qualified CoDataTests
import qualified CompatTests
import qualified ShareMapTests
import qualified SubstitutionTests
import qualified SimplifyTests
import qualified SimplifyKVarTests
import qualified InterpretTests
import qualified UndoANFTests
import Test.Tasty

main :: IO ()
main = defaultMain $ testGroup "Tests"
  [ ParserTests.tests
  , CoDataTests.tests
  , CompatTests.tests
  , ShareMapTests.tests
  , SubstitutionTests.tests
  , SimplifyTests.tests
  , SimplifyKVarTests.tests
  , InterpretTests.tests
  , UndoANFTests.tests
  ]
