{-# LANGUAGE OverloadedStrings #-}

-- | Downstream client compatibility fixture.
--   Imports ONLY the original pre-PR2 public Liquid Fixpoint APIs and exercises
--   positional construction, positional exhaustive pattern matching, record
--   construction, record updates, field selectors, S.Store round-tripping, and
--   exhaustive Command pattern matching without any knowledge of codata.
module CompatTests (tests) where

import qualified Data.Store as S
import           Language.Fixpoint.Smt.Interface (Command (..))
import           Language.Fixpoint.Types
import           Language.Fixpoint.Types.Config (defConfig)
import           Test.Tasty
import           Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "LegacyAPICompat"
  [ testCase "SymEnv supports original positional, record, update, selector, and Store APIs" $ do
      -- 1. Positional construction
      let envPos = SymEnv emptySEnv emptySEnv emptySEnv emptySEnv [] mempty 0 True
      -- 2. Positional exhaustive pattern matching
      let posStr = case envPos of
                     SymEnv _ _ _ _ _ _ _ s -> s
      posStr @?= True
      -- 3. Record construction
      let envRec = SymEnv
            { seSort     = emptySEnv
            , seTheory   = emptySEnv
            , seData     = emptySEnv
            , seLits     = emptySEnv
            , seAppls    = []
            , seApplsCur = mempty
            , seIx       = 3
            , seString   = False
            }
      -- 4. Record update
      let envUpd = envRec { seString = True }
      -- 5. Field selectors
      seIx envUpd @?= 3
      seString envUpd @?= True
      envRec @?= envPos { seIx = 3, seString = False }
      -- S.Store round-trip
      S.decode (S.encode envUpd) @?= Right envUpd
      -- Smart constructor unchanged
      let envSmart = symEnv defConfig emptySEnv emptySEnv [] emptySEnv []
      seString envSmart @?= True

  , testCase "GInfo / FI supports original positional, record, update, selector, and Store APIs" $ do
      -- 1. Positional construction
      let fiPos = FI mempty mempty emptyBindEnv emptySEnv emptySEnv (KS mempty) [] mempty [] (HOI False False) [] mempty mempty mempty :: FInfo ()
      -- 2. Positional exhaustive pattern matching
      let posDecls = case fiPos of
                       FI _ _ _ _ _ _ _ _ ds _ _ _ _ _ -> length ds
      posDecls @?= 0
      -- 3. Record construction
      let fiRec = FI
            { cm       = mempty
            , ws       = mempty
            , bs       = emptyBindEnv
            , gLits    = emptySEnv
            , dLits    = emptySEnv
            , kuts     = KS mempty
            , quals    = []
            , bindInfo = mempty
            , ddecls   = []
            , hoInfo   = HOI True False
            , asserts  = []
            , ae       = mempty
            , lrws     = mempty
            , defns    = mempty
            } :: FInfo ()
      -- 4. Record update
      let fiUpd = fiRec { hoInfo = HOI False True }
      -- 5. Field selectors
      hoBinds (hoInfo fiUpd) @?= False
      hoQuals (hoInfo fiUpd) @?= True
      length (ddecls fiUpd) @?= 0
      -- S.Store round-trip
      S.decode (S.encode fiUpd) @?= Right fiUpd

  , testCase "Command retains its exact original 15 constructors" $ do
      let cmdTag Push                 = "Push" :: String
          cmdTag Pop                  = "Pop"
          cmdTag Exit                 = "Exit"
          cmdTag SetMbqi              = "SetMbqi"
          cmdTag CheckSat             = "CheckSat"
          cmdTag (DeclData _)         = "DeclData"
          cmdTag (Declare _ _ _)      = "Declare"
          cmdTag (Define _)           = "Define"
          cmdTag (DefineFunc _ _ _ _) = "DefineFunc"
          cmdTag (Assert _ _)         = "Assert"
          cmdTag (AssertAx _)         = "AssertAx"
          cmdTag (Distinct _)         = "Distinct"
          cmdTag (GetValue _)         = "GetValue"
          cmdTag (CMany _)            = "CMany"
          cmdTag (Comment _)          = "Comment"
      cmdTag Push @?= "Push"
  ]
