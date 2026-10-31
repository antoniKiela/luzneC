{-# OPTIONS_GHC -Wall #-}
-- Statyczna kontrola typów
module TypeChecker (typeCheck) where

import Control.Monad (unless, void, when)
import Control.Monad.Except (Except, runExcept, throwError)
import Control.Monad.Reader (ReaderT, ask, asks, local, runReaderT)
import qualified Data.Map as Map
import qualified Data.Set as Set

import Errors
import LuzneC.Abs

-- Typy bez pozycji z AST, żeby można je było porównywać.
data Ty = TyInt | TyBool
  deriving Eq

data TEnv = TEnv
  { tenvTypes :: Map.Map Ident Ty     -- typy widocznych identyfikatorów
  , tenvBlock :: Set.Set Ident        -- nazwy zadeklarowane w bieżącym bloku
  }

type TC a = ReaderT TEnv (Except TypeError) a

emptyTEnv :: TEnv
emptyTEnv = TEnv Map.empty Set.empty

typeCheck :: Program -> Either TypeError ()
typeCheck (Prog _ stmts) = runExcept (runReaderT (void (inSequence checkStmt stmts)) emptyTEnv)

-- ===== Pomocnicze =====

typeError :: BNFC'Position -> String -> TC a
typeError pos msg = throwError (TypeError pos msg)

fromType :: Type -> Ty
fromType (TInt _)  = TyInt
fromType (TBool _) = TyBool

showTy :: Ty -> String
showTy TyInt  = "`liczba`"
showTy TyBool = "`logika`"

showIdent :: Ident -> String
showIdent (Ident x) = "`" ++ x ++ "`"

-- Kolejne kroki widzą środowisko zostawione przez poprzedni (np. deklaracje).
inSequence :: (a -> TC TEnv) -> [a] -> TC TEnv
inSequence _ [] = ask
inSequence step (x : xs) = do
  env <- step x
  local (const env) (inSequence step xs)

lookupVar :: BNFC'Position -> Ident -> TC Ty
lookupVar pos x = do
  types <- asks tenvTypes
  maybe (typeError pos ("nieznana zmienna " ++ showIdent x)) return (Map.lookup x types)

declare :: BNFC'Position -> Ident -> Ty -> TC TEnv
declare pos x ty = do
  env <- ask
  when (Set.member x (tenvBlock env)) $
    typeError pos ("zmienna " ++ showIdent x ++ " jest już zadeklarowana w tym bloku")
  return env { tenvTypes = Map.insert x ty (tenvTypes env)
             , tenvBlock = Set.insert x (tenvBlock env) }

-- Sprawdza, że wyrażenie ma oczekiwany typ; `what` opisuje je w komunikacie.
expect :: Ty -> String -> Expr -> TC ()
expect expected what e = do
  actual <- inferExpr e
  unless (actual == expected) $
    typeError (hasPosition e)
      (what ++ " musi mieć typ " ++ showTy expected ++ ", a ma typ " ++ showTy actual)

-- ===== Instrukcje =====

checkStmt :: Stmt -> TC TEnv
checkStmt (SEmpty _) = ask
checkStmt (SBlock _ block) = checkBlock block >> ask
checkStmt (SDecl _ t items) = inSequence (checkItem (fromType t)) items
checkStmt (SAss _ (EVar pos x) e) = do
  ty <- lookupVar pos x
  expect ty "przypisywana wartość" e
  ask
checkStmt (SAss _ lhs _) = typeError (hasPosition lhs) "lewa strona przypisania musi być zmienną"
checkStmt (SIf pos cond block rest) = checkElse (ElseIf pos cond block rest) >> ask
checkStmt (SWhile _ cond block) = do
  expect TyBool "warunek w `póki mamy`" cond
  checkBlock block
  ask
-- W E1 każdy typ (`liczba`, `logika`) da się wypisać.
checkStmt (SPrint _ es) = mapM_ inferExpr es >> ask

-- Wartość początkowa nie widzi jeszcze deklarowanej zmiennej.
checkItem :: Ty -> Item -> TC TEnv
checkItem ty (NoInit pos x) = declare pos x ty
checkItem ty (Init pos x e) = do
  expect ty ("wartość początkowa zmiennej " ++ showIdent x) e
  declare pos x ty

checkBlock :: Block -> TC ()
checkBlock (Blk _ stmts) =
  local (\env -> env { tenvBlock = Set.empty }) (void (inSequence checkStmt stmts))

checkElse :: Else -> TC ()
checkElse (NoElse _) = return ()
checkElse (ElseIf _ cond block rest) = do
  expect TyBool "warunek w `jak`" cond
  checkBlock block
  checkElse rest
checkElse (ElseBr _ block) = checkBlock block

-- ===== Wyrażenia =====

inferExpr :: Expr -> TC Ty
inferExpr (EVar pos x) = lookupVar pos x
inferExpr (EInt _ _)   = return TyInt
inferExpr (ETrue _)    = return TyBool
inferExpr (EFalse _)   = return TyBool
inferExpr (ENeg _ e)   = expect TyInt "operand" e >> return TyInt
inferExpr (ENot _ e)   = expect TyBool "operand" e >> return TyBool
inferExpr (EMul _ e1 _ e2) = binary TyInt TyInt e1 e2
inferExpr (EAdd _ e1 _ e2) = binary TyInt TyInt e1 e2
inferExpr (EAnd _ e1 e2)   = binary TyBool TyBool e1 e2
inferExpr (EOr _ e1 e2)    = binary TyBool TyBool e1 e2
inferExpr (ERel pos e1 op e2) = case op of
  EQU _ -> equality
  NE _  -> equality
  _     -> binary TyInt TyBool e1 e2
  where
    equality = do
      t1 <- inferExpr e1
      t2 <- inferExpr e2
      unless (t1 == t2) $
        typeError pos ("porównywane wartości muszą mieć ten sam typ, a mają "
                       ++ showTy t1 ++ " i " ++ showTy t2)
      return TyBool

-- Operator dwuargumentowy: oba operandy typu `operand`, wynik typu `result`.
binary :: Ty -> Ty -> Expr -> Expr -> TC Ty
binary operand result e1 e2 = do
  expect operand "operand" e1
  expect operand "operand" e2
  return result
