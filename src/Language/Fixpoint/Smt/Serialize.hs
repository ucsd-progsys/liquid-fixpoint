{-# LANGUAGE CPP                  #-}
{-# LANGUAGE FlexibleInstances    #-}
{-# LANGUAGE OverloadedStrings    #-}
{-# LANGUAGE PatternGuards        #-}
{-# LANGUAGE FlexibleContexts     #-}
{-# LANGUAGE DoAndIfThenElse      #-}

{-# OPTIONS_GHC -Wno-orphans        #-}

-- | This module contains the code for serializing Haskell values
--   into SMTLIB2 format, that is, the instances for the @SMTLIB2@
--   typeclass. We split it into a separate module as it depends on
--   Theories (see @smt2App@).

module Language.Fixpoint.Smt.Serialize
  ( smt2SortMono
  , smt2SortMonoWithCoData
  , runSmt2CmdWithCoData
  , runSmt2TypeDeclWithCoData
  ) where

import           Control.Monad.State
import           Data.ByteString.Builder (Builder, char7, wordHex)
import           Data.Char (ord)
import           Language.Fixpoint.SortCheck
import           Language.Fixpoint.Types
import qualified Language.Fixpoint.Types.Visitor as Vis
import           Language.Fixpoint.Smt.Types
import qualified Language.Fixpoint.Smt.Theories as Thy

-- import           Data.Text.Format
import           Language.Fixpoint.Misc (sortNub, errorstar)
import           Language.Fixpoint.Utils.Builder as Builder
import qualified Data.Text as T
import Data.Text (Text)
import Text.PrettyPrint.HughesPJ.Compat (text)
import Text.Printf (printf)
-- import Debug.Trace (trace)

instance SMTLIB2 (Symbol, Sort) where
  smt2 c@(sym, t) =
    -- build "({} {})" (smt2 env sym, smt2SortMono c env t)
    do s <- smt2 sym
       ss <- smt2SortMono c t
       pure $ parenSeqs [s , ss]

instance SMTLIB2 (Symbol, Expr) where
  smt2 (sym, e) =
    do s <- smt2 sym
       ss <- smt2 e
       pure $ parenSeqs [s, ss]

smt2SortMono :: (PPrint a) => a -> Sort -> SymM Builder
smt2SortMono = smt2Sort False emptySEnv

smt2SortMonoWithCoData :: (PPrint a) => SEnv CoDataDecl -> a -> Sort -> SymM Builder
smt2SortMonoWithCoData = smt2Sort False

smt2Sort :: (PPrint a) => Bool -> SEnv CoDataDecl -> a -> Sort -> SymM Builder
smt2Sort poly coEnv _ t =
  do env <- get
     smt2 (Thy.sortSmtSortWithCoData poly (seData env) coEnv t)

smt2data :: SEnv CoDataDecl -> [DataDecl] -> SymM Builder
smt2data coEnv = smt2data' . map padDataDecl
  where
    smt2data' ds =
      do n <- traverse smt2dataname ds
         d <- traverse (smt2datactors coEnv) ds
         pure $ seqs [ parens $ smt2many n , parens $ smt2many d ]

smt2datactors :: SEnv CoDataDecl -> DataDecl -> SymM Builder
smt2datactors coEnv (DDecl _ as cs) =
  do ds <- traverse (smt2ctor coEnv as) cs
     if as > 0
      then do tvars <- traverse smt2TV [0..(as-1)]
              pure $ parenSeqs ["par", parens (smt2many tvars), parens (smt2many ds)]
      else pure $                                               parens (smt2many ds)
  where
    smt2TV = smt2 . SVar

smt2ctor :: SEnv CoDataDecl -> Int -> DataCtor -> SymM Builder
smt2ctor coEnv as (DCtor c fs) =
  do h <- smt2 c
     t <- traverse (smt2field coEnv as) fs
     pure $ parenSeqs (h : t)

smt2field :: SEnv CoDataDecl -> Int -> DataField -> SymM Builder
smt2field coEnv as d@(DField x t) =
  do s <- smt2 x
     ss <- smt2Sort True coEnv d $ mkPoly as t
     pure $ parenSeqs [s , ss]

smt2dataname :: DataDecl -> SymM Builder
smt2dataname (DDecl tc as _) =
  do name <- smt2 (symbol tc)
     n    <- smt2 as
     pure $ parenSeqs [name, n]

-- | SMTLIB/Z3 don't like "unused" type variables; they get pruned away and
--   cause wierd hassles. See tests/pos/adt_poly_dead.fq for an example.
--   'padDataDecl' adds a junk constructor that "uses" up all the tyvars just
--   to avoid this pruning problem.

padDataDecl :: DataDecl -> DataDecl
padDataDecl d@(DDecl tc n cs)
  | hasDead    = DDecl tc n (junkDataCtor tc n : cs)
  | otherwise  = d
  where
    hasDead    = length usedVars < n
    usedVars   = declUsedVars d

junkDataCtor :: FTycon -> Int -> DataCtor
junkDataCtor c n = DCtor (atLoc c junkc) [DField (junkFld i) (FVar i) | i <- [0..(n-1)]]
  where
    junkc        = suffixSymbol "junk" (symbol c)
    junkFld i    = atLoc c    (intSymbol junkc i)

declUsedVars :: DataDecl -> [Int]
declUsedVars = sortNub . Vis.foldDataDecl go []
  where
    go is (FVar i) = i : is
    go is _        = is

instance SMTLIB2 Symbol where
  smt2 s = do env <- get
              case Thy.smt2Symbol env s of
                Just t  -> pure t
                Nothing -> pure $ symbolBuilder s
instance SMTLIB2 Int where
  smt2 i = pure $ Builder.fromString $ show i

instance SMTLIB2 LocSymbol where
  smt2 = smt2 . val

instance SMTLIB2 SymConst where
  smt2 c@(SL t) = do
    seStr <- gets seString
    if seStr
      then pure $ quotes $ smtEscape t  -- emit "hello" not lit$36$hello
      else smt2 (symbol c)

-- | Per https://smt-lib.org/theories-UnicodeStrings.shtml
-- "SMT-LIB 2.6 has one escape sequence of its own for string literals. Two
--  double quotes ("") are used to represent the double-quote character within
--  a string literal"
--
-- The Unicode Strings theory also defines Unicode escapes for code points up
-- to U+2FFFF. We use them for characters outside printable ASCII and for
-- every literal backslash.
--
-- > Input     SMT-LIB string literal
-- > λ         "\u{3bb}"
-- > \         "\u{5c}"
-- > \u{61}    "\u{5c}u{61}"
smtEscape :: Text -> Builder
smtEscape = T.foldr ((<>) . encode) mempty
  where
    encode '"' = "\"\""
    encode '\\' = "\\u{5c}"
    encode c
      | ' ' <= c && c <= '~' = char7 c
      | c <= '\x2ffff' = "\\u{" <> wordHex (fromIntegral (ord c)) <> "}"
      | otherwise = die $ err dummySpan $ text $
          printf "SMT-LIB strings cannot represent U+%X (maximum U+2FFFF)" (ord c)

instance SMTLIB2 Constant where
  smt2 (I n)   = pure $ bShow n
  smt2 (R d)   = pure $ bFloat d
  smt2 (L t s)
    | isString s = pure $ quotes $ smtEscape t
    | otherwise  = pure $ fromText t

instance SMTLIB2 Bop where
  smt2 Plus   = pure "+"
  smt2 Minus  = pure "-"
  smt2 Times  = pure $ symbolBuilder mulFuncName
  smt2 Div    = pure $ symbolBuilder divFuncName
  smt2 RTimes = pure "*"
  smt2 RDiv   = pure "/"
  smt2 Mod    = pure "mod"

instance SMTLIB2 Brel where
  smt2 Eq  = pure "="
  smt2 Ueq = pure "="
  smt2 Gt  = pure ">"
  smt2 Ge  = pure ">="
  smt2 Lt  = pure "<"
  smt2 Le  = pure "<="
  smt2 _   = errorstar "SMTLIB2 Brel"

-- NV TODO: change the way EApp is printed
instance SMTLIB2 Expr where
  smt2 = smt2Expr emptySEnv

smt2Expr :: SEnv CoDataDecl -> Expr -> SymM Builder
smt2Expr coEnv = go
  where
    go (ESym z)         = smt2 z
    go (ECon c)         = smt2 c
    go (EVar x)         = smt2 x
    go e@(EApp _ _)     = smt2App coEnv e
    go (ENeg e)         = do s <- go e
                             pure $ parenSeqs ["-", s]
    go (EBin o e1 e2)   = do so <- smt2 o
                             s1 <- go e1
                             s2 <- go e2
                             pure $ parenSeqs [so, s1, s2]
    go (ELet x e1 e2)   = do sx <- smt2 x
                             s1 <- go e1
                             s2 <- go e2
                             pure $ parenSeqs ["let", parens (parenSeqs [sx, s1]), s2]
    go (EIte e1 e2 e3)  = do s1 <- go e1
                             s2 <- go e2
                             s3 <- go e3
                             pure $ parenSeqs ["ite", s1, s2, s3]
    go (ECst e t)       = smt2Cast coEnv e t
    go PTrue            = pure "true"
    go PFalse           = pure "false"
    go (PAnd [])        = pure "true"
    go (PAnd ps)        = smt2many <$> traverse go ps >>= \s -> pure $ parenSeqs ["and", s]
    go (POr [])         = pure "false"
    go (POr ps)         = smt2many <$> traverse go ps >>= \s -> pure $ parenSeqs ["or", s]
    go (PNot p)         = do s <- go p
                             pure $ parenSeqs ["not", s]
    go (PImp p q)       = do s1 <- go p
                             s2 <- go q
                             pure $ parenSeqs ["=>", s1, s2]
    go (PIff p q)       = do s1 <- go p
                             s2 <- go q
                             pure $ parenSeqs ["=", s1, s2]
    go (PExist [] p)    = go p
    go (PExist xs p)    = do s <- smt2many <$> traverse (smt2Pair coEnv) xs
                             s1 <- go p
                             pure $ parenSeqs ["exists", parens s, s1]
    go (PAll   [] p)    = go p
    go (PAll   xs p)    = do s <- smt2many <$> traverse (smt2Pair coEnv) xs
                             s1 <- go p
                             pure $ parenSeqs ["forall", parens s, s1]
    go (PAtom r e1 e2)  = mkRel coEnv r e1 e2
    go (ELam b e)       = smt2Lam coEnv b e
    go (ECoerc t1 t2 e) = smt2Coerc coEnv t1 t2 e
    go e                = panic ("smtlib2 Pred  " ++ show e)

smt2Pair :: SEnv CoDataDecl -> (Symbol, Sort) -> SymM Builder
smt2Pair coEnv c@(sym, t) =
  do s  <- smt2 sym
     ss <- smt2SortMonoWithCoData coEnv c t
     pure $ parenSeqs [s, ss]

-- | smt2Cast uses the 'as x T' pattern needed for polymorphic ADT constructors
--   like Nil, see `tests/pos/adt_list_1.fq`

smt2Cast :: SEnv CoDataDecl -> Expr -> Sort -> SymM Builder
smt2Cast coEnv (EVar x) t = smt2Var coEnv x t
smt2Cast coEnv e        _ = smt2Expr coEnv e

smt2Var :: SEnv CoDataDecl -> Symbol -> Sort -> SymM Builder
smt2Var coEnv x t
  | isLamArgSymbol x = smtLamArg coEnv x t
  | otherwise        = do env <- get
                          case symEnvSort x env of
                            Just s | isPolyInst s t -> smt2VarAs coEnv x t
                            _                       -> smt2 x

smt2VarAs :: SEnv CoDataDecl -> Symbol -> Sort -> SymM Builder
smt2VarAs coEnv x t =
  do s <- smt2 x
     s1 <- smt2SortMonoWithCoData coEnv x t
     pure $ parenSeqs ["as", s, s1]

symbolAtName' :: SEnv CoDataDecl -> Symbol -> Sort -> SymM Text
symbolAtName' coEnv mkSym s =
  do env <- get
     let (t, envW') = runState (symbolAtNameWithCoData mkSym s) (SymEnvWithCoData env coEnv)
     put (baseSymEnv envW')
     pure t

-- the next four functions (ones containing a call to `symbolAtName`) can trigger
-- an expansion of the "nursery" tag table ('seApplsCur' in 'SymEnv') when processing
-- a fresh function sort
smtLamArg :: SEnv CoDataDecl -> Symbol -> Sort -> SymM Builder
smtLamArg coEnv x t =
  do s <- symbolAtName' coEnv x (FFunc t FInt)
     pure $ Builder.fromText s

smt2Lam :: SEnv CoDataDecl -> (Symbol, Sort) -> Expr -> SymM Builder
smt2Lam coEnv (x, xT) full@(ECst _ eT) =
  do x' <- smtLamArg coEnv x xT
     lambda <- symbolAtName' coEnv lambdaName (FFunc xT eT)
     f <- smt2Expr coEnv full
     pure $ parenSeqs [Builder.fromText lambda, x', f]
smt2Lam _ _ e
  = panic ("smtlib2: Cannot serialize unsorted lambda: " ++ showpp e)

smt2App :: SEnv CoDataDecl -> Expr -> SymM Builder
smt2App coEnv (EApp (EApp f e1) e2)
  | Just t <- unApplyAt f
  = do a <- symbolAtName' coEnv applyName t
       s <- smt2many <$> traverse (smt2Expr coEnv) [e1, e2]
       pure $ parenSeqs [Builder.fromText a, s]
smt2App coEnv e = do s0 <- traverse (smt2Expr coEnv) es
                     s1 <- Thy.smt2AppWithCoData coEnv (smt2VarAs coEnv) f s0
                     case s1 of
                       Just b -> pure b
                       Nothing -> do s2 <- smt2Expr coEnv f
                                     s3 <- smt2many <$> traverse (smt2Expr coEnv) es
                                     pure $ parenSeqs [s2, s3]
  where
    (f, es) = splitEApp' e

smt2Coerc :: SEnv CoDataDecl -> Sort -> Sort -> Expr -> SymM Builder
smt2Coerc coEnv t1 t2 e = do
  env <- get
  let s1 = Thy.sortSmtSortWithCoData False (seData env) coEnv t1
      s2 = Thy.sortSmtSortWithCoData False (seData env) coEnv t2
  if s1 == s2 then smt2Expr coEnv e
  else do
    coerceFn <- symbolAtName' coEnv coerceName (FFunc t1 t2)
    s <- smt2Expr coEnv e
    pure $ parenSeqs [Builder.fromText coerceFn , s]

splitEApp' :: Expr -> (Expr, [Expr])
splitEApp'            = go []
  where
    go acc (EApp f e) = go (e:acc) f
  --   go acc (ECst e _) = go acc e
    go acc e          = (e, acc)

mkRel :: SEnv CoDataDecl -> Brel -> Expr -> Expr -> SymM Builder
mkRel coEnv Ne  e1 e2 = mkNe coEnv e1 e2
mkRel coEnv Une e1 e2 = mkNe coEnv e1 e2
mkRel coEnv r   e1 e2 = do s <- smt2 r
                           s1 <- smt2Expr coEnv e1
                           s2 <- smt2Expr coEnv e2
                           pure $ parenSeqs [s, s1, s2]

mkNe :: SEnv CoDataDecl -> Expr -> Expr -> SymM Builder
mkNe coEnv e1 e2 = do s1 <- smt2Expr coEnv e1
                      s2 <- smt2Expr coEnv e2
                      pure $ key "not" (parenSeqs ["=", s1, s2])

runSmt2TypeDeclWithCoData :: SEnv CoDataDecl -> TypeDeclCmd -> SymM Builder
runSmt2TypeDeclWithCoData _ (TDCoDataSort tc n) =
  do s  <- smt2 (symbol tc)
     sn <- smt2 n
     pure $ parenSeqs ["declare-sort", s, sn]
runSmt2TypeDeclWithCoData coEnv (TDData ds) =
  do s <- smt2data coEnv ds
     pure $ key "declare-datatypes" s

instance SMTLIB2 TypeDeclCmd where
  smt2 = runSmt2TypeDeclWithCoData emptySEnv

runSmt2CmdWithCoData :: SEnv CoDataDecl -> Command -> SymM Builder
runSmt2CmdWithCoData coEnv = go
  where
    go (DeclData ds)       = do s <- smt2data coEnv ds
                                pure $ key "declare-datatypes" s
    go (Declare x ts t)    = do s <- smt2s ts
                                s1 <- smt2 t
                                pure $ parenSeqs ["declare-fun", Builder.fromText x, parens s, s1]
    go c@(Define t)        = do s <- smt2SortMonoWithCoData coEnv c t
                                pure $ key "declare-sort" s
    go (DefineFunc name paramxs rsort e) =
      do n <- smt2 name
         bParams <- traverse (\(s, t) -> do s0 <- smt2 s
                                            s1 <- smt2 t
                                            pure $ parenSeqs [s0 , s1]) paramxs
         r <- smt2 rsort
         e' <- smt2Expr coEnv e
         pure $ parenSeqs ["define-fun", n, parenSeqs bParams, r, e']
    go (Assert Nothing p)  = {-# SCC "smt2-assert" #-}
                              do s <- smt2Expr coEnv p
                                 pure $ key "assert" s
    go (Assert (Just i) p) = {-# SCC "smt2-assert" #-}
                              do s <- smt2Expr coEnv p
                                 pure $ key "assert" (parens ("!"<+> s <+> ":named p-" <> bShow i))
    go (Distinct az)
      | length az < 2      = pure ""
      | otherwise          = do s <- smt2many <$> traverse (smt2Expr coEnv) az
                                pure $ key "assert" $ key "distinct" s
    go (AssertAx t)        = do s <- smt2Tr coEnv t
                                pure $ key "assert" s
    go Push                = pure "(push 1)"
    go Pop                 = pure "(pop 1)"
    go CheckSat            = pure "(check-sat)"
    go (GetValue xs)       = do s <- smt2s xs
                                pure $ key "key-value" (parens s)
    go (CMany cmds)        = smt2many <$> traverse go cmds
    go Exit                = pure "(exit)"
    go SetMbqi             = pure "(set-option :smt.mbqi true)"
    go (Comment t)         = pure $ fromText ("; " <> t <> "\n")

instance SMTLIB2 Command where
  smt2 = runSmt2CmdWithCoData emptySEnv

smt2Tr :: SEnv CoDataDecl -> Triggered Expr -> SymM Builder
smt2Tr coEnv = go
  where
    go (TR (Patterns []) e)   = smt2Expr coEnv e
    go (TR _ (PExist [] p))   = smt2Expr coEnv p
    go t@(TR _ (PExist xs p)) = smtTr coEnv "exists" xs p t
    go (TR _ (PAll   [] p))   = smt2Expr coEnv p
    go t@(TR _ (PAll   xs p)) = smtTr coEnv "forall" xs p t
    go (TR _ e)               = smt2Expr coEnv e

instance SMTLIB2 (Triggered Expr) where
  smt2 = smt2Tr emptySEnv

{-# INLINE smtTr #-}
smtTr :: SEnv CoDataDecl -> Builder -> [(Symbol, Sort)] -> Expr -> Triggered Expr -> SymM Builder
smtTr coEnv q xs p t =
  do s <- smt2many <$> traverse (smt2Pair coEnv) xs
     s1 <- smt2Expr coEnv p
     s2 <- traverse (fmap smt2many . traverse (smt2Expr coEnv)) (triggerPatterns t)
     pure $ key q (parens s <+> key "!" (seqs (s1 : [":pattern" <> parens pat | pat <- s2])))

{-# INLINE smt2s #-}
smt2s :: SMTLIB2 a => [a] -> SymM Builder
smt2s as = smt2many <$> traverse smt2 as

{-# INLINE smt2many #-}
smt2many :: [Builder] -> Builder
smt2many = seqs
