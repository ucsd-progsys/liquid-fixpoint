{-# LANGUAGE OverloadedStrings #-}

module CoDataTests (tests) where

import           Control.Exception (SomeException, bracket, evaluate, try)
import           Control.Monad.State (evalState, evalStateT, runState)
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy.Char8 as BL8
import           Data.List (isInfixOf, isPrefixOf)
import qualified Data.Store as S
import           Language.Fixpoint.Parse (doParse', fInfoWithCoDataOptP, lowerIdP)
import           Language.Fixpoint.Smt.Interface
                   ( cleanupContextWithCoData
                   , coDataDeclarations
                   , commandWithCoData
                   , declareTypeCommands
                   , makeContextWithCoDataSEnv
                   )
import           Language.Fixpoint.Smt.Serialize (runSmt2CmdWithCoData, runSmt2TypeDeclWithCoData)
import           Language.Fixpoint.Smt.Types (Command (..), ContextWithCoData (..), Response (..), TypeDeclCmd (..))
import           Language.Fixpoint.SortCheck (toInt, toIntWithCoData)
import           Language.Fixpoint.Types
import           Language.Fixpoint.Types.Config (SMTSolver (Z3), defConfig, save, solver)
import           System.Directory (findExecutable)
import           System.Environment (lookupEnv)
import           Test.Tasty
import           Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "CoData"
  [ testCase "CoDataDecl preserves tycon, arity, ctors, and field sorts" $ do
      let tc   = symbolFTycon (dummyLoc "Stream")
          hdF  = DField (dummyLoc "shd") (FVar 0)
          tlF  = DField (dummyLoc "stl") (fApp (fTyconSort tc) [FVar 0])
          ctor = DCtor (dummyLoc "SCons") [hdF, tlF]
          cd   = CoDDecl tc 1 [ctor]
      symbol cd @?= "Stream"
      cd @?= CoDDecl tc 1 [DCtor (dummyLoc "SCons") [hdF, tlF]]
      cddVars cd @?= 1
      cddCtors cd @?= [ctor]
      map dfSort (dcFields ctor) @?= [FVar 0, fApp (fTyconSort tc) [FVar 0]]

  , testCase "GInfoWithCoData keeps codataDecls separate from ddecls, merges via Semigroup, and round-trips via Store" $ do
      let tc1      = symbolFTycon (dummyLoc "Stream")
          tc2      = symbolFTycon (dummyLoc "NatList")
          cd       = CoDDecl tc1 1 []
          dd       = DDecl tc2 0 []
          fi1      = GInfoWithCoData mempty [cd] :: FInfoWithCoData ()
          fi2      = liftGInfo (mempty { ddecls = [dd] }) :: FInfoWithCoData ()
          fiMerged = fi1 <> fi2
      codataDecls fiMerged @?= [cd]
      ddecls (baseGInfo fiMerged) @?= [dd]
      codataDecls (mempty :: FInfoWithCoData ()) @?= []
      S.decode (S.encode fiMerged) @?= Right fiMerged

  , testCase "SymEnvWithCoData registers codata separately, merges via Semigroup, and round-trips via Store" $ do
      let tcStream = symbolFTycon (dummyLoc "Stream")
          tcCoTree = symbolFTycon (dummyLoc "CoTree")
          tcList   = symbolFTycon (dummyLoc "MyList")
          cd1      = CoDDecl tcStream 1 []
          cd2      = CoDDecl tcCoTree 1 []
          dd       = DDecl tcList 1 []
          envPlain = liftSymEnv (symEnv defConfig emptySEnv emptySEnv [dd] emptySEnv [])
          envCo1   = symEnvWithCoData defConfig emptySEnv emptySEnv [dd] [cd1] emptySEnv []
          envCo2   = symEnvWithCoData defConfig emptySEnv emptySEnv [] [cd2] emptySEnv []
          envBoth  = envCo1 <> envCo2
      lookupSEnv "Stream" (seCoData envPlain) @?= Nothing
      lookupSEnv "Stream" (seData (baseSymEnv envPlain)) @?= Nothing
      lookupSEnv "MyList" (seData (baseSymEnv envPlain)) @?= Just dd

      lookupSEnv "Stream" (seCoData envBoth) @?= Just cd1
      lookupSEnv "CoTree" (seCoData envBoth) @?= Just cd2
      lookupSEnv "Stream" (seData (baseSymEnv envBoth)) @?= Nothing
      lookupSEnv "CoTree" (seData (baseSymEnv envBoth)) @?= Nothing
      lookupSEnv "MyList" (seData (baseSymEnv envBoth)) @?= Just dd
      S.decode (S.encode envBoth) @?= Right envBoth

  , testCase "symEnvWithCoData rejects type constructor registered as both data and codata" $ do
      let tc = symbolFTycon (dummyLoc "Dup")
          dd = DDecl tc 0 []
          cd = CoDDecl tc 0 []
      res <- try (evaluate (symEnvWithCoData defConfig emptySEnv emptySEnv [dd] [cd] emptySEnv []))
               :: IO (Either SomeException SymEnvWithCoData)
      case res of
        Left _  -> pure ()
        Right _ -> assertFailure "Expected error when registering a type constructor as both data and codata"

  , testCase "SymEnvWithCoData Semigroup rejects merging overlapping data and codata declarations" $ do
      let tc      = symbolFTycon (dummyLoc "Dup")
          dd      = DDecl tc 0 []
          cd      = CoDDecl tc 0 []
          envData = liftSymEnv (symEnv defConfig emptySEnv emptySEnv [dd] emptySEnv [])
          envCo   = symEnvWithCoData defConfig emptySEnv emptySEnv [] [cd] emptySEnv []
      res <- try (evaluate (envData <> envCo)) :: IO (Either SomeException SymEnvWithCoData)
      case res of
        Left _  -> pure ()
        Right _ -> assertFailure "Expected error when merging SymEnvWithCoData values with overlapping data/codata"

  , testCase "sortSmtSortWithCoData translates parameterized, nested, and mixed inductive/codata sorts" $ do
      let tcStream   = symbolFTycon (dummyLoc "Stream")
          tcList     = symbolFTycon (dummyLoc "MyList")
          cd         = CoDDecl tcStream 1 []
          dd         = DDecl tcList 1 []
          envW       = symEnvWithCoData defConfig emptySEnv emptySEnv [dd] [cd] emptySEnv []
          dEnv       = seData (baseSymEnv envW)
          cEnv       = seCoData envW
          streamInt  = fApp (fTyconSort tcStream) [intSort]
          streamVar  = mkPoly 1 (fApp (fTyconSort tcStream) [FVar 0])
          listInt    = fApp (fTyconSort tcList) [intSort]
          streamList = fApp (fTyconSort tcStream) [listInt]
          listStream = fApp (fTyconSort tcList) [streamInt]
      -- Existing sortSmtSort remains unchanged (does not see codata)
      sortSmtSort False dEnv streamInt @?= SInt
      sortSmtSort False dEnv listInt   @?= SData tcList [SInt]

      -- Codata-aware translation preserves parameterized and nested sorts
      sortSmtSortWithCoData False dEnv cEnv streamInt  @?= SData tcStream [SInt]
      sortSmtSortWithCoData True  dEnv cEnv streamVar  @?= SData tcStream [SVar 0]
      sortSmtSortWithCoData False dEnv cEnv listInt    @?= SData tcList [SInt]
      sortSmtSortWithCoData False dEnv cEnv streamList @?= SData tcStream [SData tcList [SInt]]
      sortSmtSortWithCoData False dEnv cEnv listStream @?= SData tcList [SData tcStream [SInt]]
      applySmtSortWithCoData dEnv cEnv streamInt       @?= SData tcStream [SInt]

  , testCase "symbolAtNameWithCoData distinguishes function sorts involving codata via ffuncSortWithCoData" $ do
      let tcStream   = symbolFTycon (dummyLoc "Stream")
          cd         = CoDDecl tcStream 1 []
          envW       = symEnvWithCoData defConfig emptySEnv emptySEnv [] [cd] emptySEnv []
          streamInt  = fApp (fTyconSort tcStream) [intSort]
          (n1, env1) = runState (symbolAtNameWithCoData applyName (FFunc streamInt intSort)) envW
          (n2, _)    = runState (symbolAtNameWithCoData applyName (FFunc intSort intSort)) env1
      assertBool "Stream Int -> Int must get a distinct apply sort index from Int -> Int" (n1 /= n2)

  , testCase "TDCoDataSort serializes as declare-sort while DeclData and TDData use declare-datatypes" $ do
      let tcStream = symbolFTycon (dummyLoc "Stream")
          tcUnit   = symbolFTycon (dummyLoc "CoUnit")
          tcBox    = symbolFTycon (dummyLoc "Box")
          cd       = CoDDecl tcStream 1 []
          boxDecl  = DDecl tcBox 0 [DCtor (dummyLoc "MkBox") [DField (dummyLoc "unBox") (fApp (fTyconSort tcStream) [intSort])]]
          envW     = symEnvWithCoData defConfig emptySEnv emptySEnv [boxDecl] [cd] emptySEnv []
          out1     = renderTypeCmd envW (TDCoDataSort tcStream 1)
          out0     = renderTypeCmd envW (TDCoDataSort tcUnit 0)
          outBox   = renderTypeCmd envW (TDData [boxDecl])
          outCmd   = renderCmd envW (DeclData [boxDecl])
      out1 @?= "(declare-sort Stream 1)"
      out0 @?= "(declare-sort CoUnit 0)"
      outBox @?= outCmd
      assertBool "codata must not emit declare-datatypes" (not ("declare-datatypes" `isInfixOf` out1))
      assertBool "inductive datatype must still emit declare-datatypes" ("(declare-datatypes" `isPrefixOf` outBox)
      assertBool "inductive datatype field sort must preserve Stream Int" ("(Stream Int)" `isInfixOf` outBox)

  , testCase "coDataDeclarations collects only seCoData entries" $ do
      let tcStream = symbolFTycon (dummyLoc "Stream")
          tcList   = symbolFTycon (dummyLoc "MyList")
          cd       = CoDDecl tcStream 1 []
          dd       = DDecl tcList 1 []
          envW     = symEnvWithCoData defConfig emptySEnv emptySEnv [dd] [cd] emptySEnv []
      coDataDeclarations envW @?= [cd]

  , testCase "declareTypeCommands emits codata sorts before inductive datatypes" $ do
      let tcStream = symbolFTycon (dummyLoc "Stream")
          tcBox    = symbolFTycon (dummyLoc "Box")
          cd       = CoDDecl tcStream 1 []
          boxDecl  = DDecl tcBox 0 [DCtor (dummyLoc "MkBox") [DField (dummyLoc "unBox") (fApp (fTyconSort tcStream) [intSort])]]
          envW     = symEnvWithCoData defConfig emptySEnv emptySEnv [boxDecl] [cd] emptySEnv []
      declareTypeCommands envW @?= [TDCoDataSort tcStream 1, TDData [boxDecl]]

  , testCase "inductive-only SMT type commands match symEnv when no codata is present" $ do
      let tcList   = symbolFTycon (dummyLoc "MyList")
          listDecl = DDecl tcList 1
                       [ DCtor (dummyLoc "MyNil") []
                       , DCtor (dummyLoc "MyCons")
                           [ DField (dummyLoc "myHd") (FVar 0)
                           , DField (dummyLoc "myTl") (fApp (fTyconSort tcList) [FVar 0])
                           ]
                       ]
          envPlain = symEnv defConfig emptySEnv emptySEnv [listDecl] emptySEnv []
          envEmpty = liftSymEnv envPlain
      declareTypeCommands envEmpty @?= [TDData [listDecl]]
      map (renderTypeCmd envEmpty) (declareTypeCommands envEmpty)
        @?= [renderCmd envEmpty (DeclData [listDecl])]

  , testCase "isIntSmtSortWithCoData distinguishes codata from Int while keeping isIntSmtSort unchanged" $ do
      let tcStream  = symbolFTycon (dummyLoc "Stream")
          tcList    = symbolFTycon (dummyLoc "MyList")
          cd        = CoDDecl tcStream 1 []
          dd        = DDecl tcList 1 []
          envW      = symEnvWithCoData defConfig emptySEnv emptySEnv [dd] [cd] emptySEnv []
          dEnv      = seData (baseSymEnv envW)
          cEnv      = seCoData envW
          streamInt = fApp (fTyconSort tcStream) [intSort]
          listInt   = fApp (fTyconSort tcList) [intSort]
      -- Legacy API ignores codata (unchanged behaviour for inductive-only LF clients)
      isIntSmtSort dEnv streamInt @?= True
      isIntSmtSort dEnv listInt   @?= False
      isIntSmtSort dEnv intSort   @?= True
      -- Codata-aware API recognizes codata as non-Int
      isIntSmtSortWithCoData dEnv cEnv streamInt @?= False
      isIntSmtSortWithCoData dEnv cEnv listInt   @?= False
      isIntSmtSortWithCoData dEnv cEnv intSort   @?= True

  , testCase "codata is reserved in .fq identifier parser while non-keyword identifiers still parse" $ do
      let parsesId s = try (evaluate (doParse' lowerIdP "id-test" s)) :: IO (Either SomeException Symbol)
      rBad <- parsesId "codata"
      case rBad of
        Left _  -> pure ()
        Right _ -> assertFailure "Expected 'codata' to be rejected as a reserved word by lowerIdP"
      rOk1 <- parsesId "codataStream"
      case rOk1 of
        Right sym -> sym @?= "codataStream"
        Left ex   -> assertFailure ("Expected 'codataStream' to parse, got: " ++ show ex)
      rOk2 <- parsesId "my_data"
      case rOk2 of
        Right sym -> sym @?= "my_data"
        Left ex   -> assertFailure ("Expected 'my_data' to parse, got: " ++ show ex)

  , testCase "toIntWithCoData treats codata and inductive datatypes as non-numeric and preserves numeric sorts" $ do
      let tcStream  = symbolFTycon (dummyLoc "Stream")
          tcList    = symbolFTycon (dummyLoc "MyList")
          cd        = CoDDecl tcStream 1 []
          dd        = DDecl tcList 1 []
          envW      = symEnvWithCoData defConfig emptySEnv emptySEnv [dd] [cd] emptySEnv []
          streamInt = fApp (fTyconSort tcStream) [intSort]
          listInt   = fApp (fTyconSort tcList) [intSort]
          e         = EVar "x"
          wrapped s = ECst (EApp (ECst (EVar toIntName) (FFunc s FInt)) (ECst e s)) FInt
      toIntWithCoData envW e streamInt @?= wrapped streamInt
      toIntWithCoData envW e listInt   @?= wrapped listInt
      toIntWithCoData envW e intSort   @?= e
      toIntWithCoData envW e realSort  @?= e
      toIntWithCoData envW e strSort   @?= e
      -- Original toInt retains pre-PR2 behaviour on plain SymEnv
      toInt (baseSymEnv envW) e streamInt @?= e

  , testCase "toFixpointWithCoData and fInfoWithCoDataOptP round-trip parameterized and non-parameterized codata alongside data" $ do
      let tcStream  = symbolFTycon (dummyLoc "Stream")
          tcUnit    = symbolFTycon (dummyLoc "CoUnit")
          tcBox     = symbolFTycon (dummyLoc "Box")
          cdStream  = CoDDecl tcStream 1
                        [ DCtor (dummyLoc "SCons")
                            [ DField (dummyLoc "shd") (FVar 0)
                            , DField (dummyLoc "stl") (fApp (fTyconSort tcStream) [FVar 0])
                            ]
                        ]
          cdUnit    = CoDDecl tcUnit 0
                        [ DCtor (dummyLoc "MkCoUnit") [] ]
          ddBox     = DDecl tcBox 0
                        [ DCtor (dummyLoc "MkBox")
                            [ DField (dummyLoc "unBox") (fApp (fTyconSort tcStream) [intSort]) ]
                        ]
          fqInfo    = GInfoWithCoData (mempty { ddecls = [ddBox] }) [cdStream, cdUnit] :: FInfoWithCoData ()
          rendered  = show (toFixpointWithCoData defConfig fqInfo)
          (parsed, _) = doParse' fInfoWithCoDataOptP "codata-roundtrip.fq" rendered
      assertBool "rendered .fq must contain codata keyword" ("codata Stream" `isInfixOf` rendered)
      assertBool "rendered .fq must contain non-parameterized codata" ("codata CoUnit" `isInfixOf` rendered)
      assertBool "rendered .fq must preserve data keyword" ("data Box" `isInfixOf` rendered)
      codataDecls parsed @?= [cdUnit, cdStream]
      ddecls (baseGInfo parsed) @?= [ddBox]

  , testCase "Smt.Interface declares codata before inductive datatypes and verifies sat/unsat queries in Z3" $ do
      mbZ3     <- findExecutable "z3"
      mbReq    <- lookupEnv "REQUIRE_Z3"
      mbCI     <- lookupEnv "CI"
      let required = mbReq `elem` [Just "1", Just "true", Just "TRUE"]
                  || mbCI  `elem` [Just "true", Just "TRUE"]
      case mbZ3 of
        Nothing
          | required  -> assertFailure "z3 executable not found on PATH, but REQUIRE_Z3/CI is set"
          | otherwise -> pure ()
        Just _  -> do
          let tcStream  = symbolFTycon (dummyLoc "Stream")
              tcBox     = symbolFTycon (dummyLoc "Box")
              cd        = CoDDecl tcStream 1 []
              streamInt = fApp (fTyconSort tcStream) [intSort]
              boxDecl   = DDecl tcBox 0
                            [ DCtor (dummyLoc "MkBox")
                                [ DField (dummyLoc "unBox") streamInt ]
                            ]
              thyEnv    = fromListSEnv
                            [ ("shd", Thy "shd" "shd" (FFunc streamInt intSort) Uninterp)
                            , ("stl", Thy "stl" "stl" (FFunc streamInt streamInt) Uninterp)
                            , ("idStream", Thy "idStream" "idStream" (FFunc streamInt streamInt) Uninterp)
                            ]
              sEnv      = fromListSEnv
                            [ ("shd", FFunc streamInt intSort)
                            , ("stl", FFunc streamInt streamInt)
                            , ("idStream", FFunc streamInt streamInt)
                            , ("s0",  streamInt)
                            ]
              envW      = symEnvWithCoData defConfig sEnv thyEnv [boxDecl] [cd] emptySEnv []
              cfg       = defConfig { solver = Z3, save = False }
              boxExpr   = EApp (EVar "MkBox") (EVar "s0")
              unboxExpr = EApp (EVar "unBox") boxExpr
              idExpr    = EApp (EVar "idStream") unboxExpr
              satQuery  = PAtom Eq idExpr (EVar "s0")
              unsatQuery = PNot $ PImp
                (PAtom Eq unboxExpr (EVar "s0"))
                (PAtom Eq
                  (EApp (EVar "shd") (EApp (EVar "stl") unboxExpr))
                  (EApp (EVar "shd") (EApp (EVar "stl") (EVar "s0"))))
          resSat <- bracket (makeContextWithCoDataSEnv cfg "codata-sat.smt2" envW mempty) cleanupContextWithCoData $ \ctxW ->
                      evalStateT (commandWithCoData (ctxCoData ctxW) (Assert Nothing satQuery) >> commandWithCoData (ctxCoData ctxW) CheckSat) (baseContext ctxW)
          resSat @?= Sat
          resUnsat <- bracket (makeContextWithCoDataSEnv cfg "codata-unsat.smt2" envW mempty) cleanupContextWithCoData $ \ctxW ->
                        evalStateT (commandWithCoData (ctxCoData ctxW) (Assert Nothing unsatQuery) >> commandWithCoData (ctxCoData ctxW) CheckSat) (baseContext ctxW)
          resUnsat @?= Unsat
  ]

renderCmd :: SymEnvWithCoData -> Command -> String
renderCmd envW cmd =
  BL8.unpack . Builder.toLazyByteString $ evalState (runSmt2CmdWithCoData (seCoData envW) cmd) (baseSymEnv envW)

renderTypeCmd :: SymEnvWithCoData -> TypeDeclCmd -> String
renderTypeCmd envW cmd =
  BL8.unpack . Builder.toLazyByteString $ evalState (runSmt2TypeDeclWithCoData (seCoData envW) cmd) (baseSymEnv envW)
