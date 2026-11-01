{-# OPTIONS_GHC -Wall #-}
-- Statyczna kontrola typów
module TypeChecker (typeCheck) where

import Control.Monad (unless, void, when, zipWithM_)
import Control.Monad.Except (Except, runExcept, throwError)
import Control.Monad.Reader (ReaderT, ask, asks, local, runReaderT)
import Data.List (intercalate)
import qualified Data.Map as Map
import qualified Data.Set as Set

import Errors
import LuzneC.Abs

-- Typy bez pozycji z AST, żeby można je było porównywać.
data Ty = TyInt | TyBool | TyVoid | TyFun [ParamTy] Ty   -- funkcja: parametry, typ wyniku
  deriving Eq

-- Sposób przekazania jest częścią typu parametru.
data ParamTy = ByValue Ty | ByRef Ty
  deriving Eq

data TEnv = TEnv
  { tenvTypes    :: Map.Map Ident Ty  -- typy widocznych identyfikatorów
  , tenvReadOnly :: Set.Set Ident     -- widoczne zmienne tylko do odczytu (sterujące `lecimy`)
  , tenvBlock    :: Set.Set Ident     -- nazwy zadeklarowane w bieżącym bloku
  , tenvReturn   :: Maybe Ty          -- typ wyniku bieżącej funkcji; Nothing poza funkcją
  }

type TC a = ReaderT TEnv (Except TypeError) a

emptyTEnv :: TEnv
emptyTEnv = TEnv Map.empty Set.empty Set.empty Nothing

typeCheck :: Program -> Either TypeError ()
typeCheck (Prog _ stmts) = runExcept (runReaderT (void (inSequence checkStmt stmts)) emptyTEnv)

-- ===== Pomocnicze =====

typeError :: BNFC'Position -> String -> TC a
typeError pos msg = throwError (TypeError pos msg)

fromType :: Type -> Ty
fromType (TInt _)  = TyInt
fromType (TBool _) = TyBool
fromType (TVoid _) = TyVoid

showTy :: Ty -> String
showTy ty = "`" ++ name ty ++ "`"
  where
    name TyInt  = "liczba"
    name TyBool = "logika"
    name TyVoid = "nic"
    name (TyFun [] result)     = "funkcja(-> " ++ name result ++ ")"
    name (TyFun params result) =
      "funkcja(" ++ intercalate ", " (map param params) ++ " -> " ++ name result ++ ")"
    param (ByValue t) = name t
    param (ByRef t)   = name t ++ "&"

-- Typy, których wartości można wypisać i porównać przez `==`.
isBasic :: Ty -> Bool
isBasic ty = ty == TyInt || ty == TyBool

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
  return env { tenvTypes    = Map.insert x ty (tenvTypes env)
             , tenvReadOnly = Set.delete x (tenvReadOnly env)
             , tenvBlock    = Set.insert x (tenvBlock env) }

-- Zmienna, do której wolno pisać: przypisanie i argument przekazywany przez zmienną.
checkWritable :: BNFC'Position -> Ident -> TC ()
checkWritable pos x = do
  readOnly <- asks (Set.member x . tenvReadOnly)
  when readOnly $
    typeError pos ("zmienna " ++ showIdent x ++ " jest tylko do odczytu")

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
checkStmt (SDecl pos t items) = do
  when (fromType t == TyVoid) $ typeError pos "zmienna nie może mieć typu `nic`"
  inSequence (checkItem (fromType t)) items
checkStmt (SAss _ (EVar pos x) e) = do
  ty <- lookupVar pos x
  checkWritable pos x
  expect ty "przypisywana wartość" e
  ask
checkStmt (SAss _ lhs _) = typeError (hasPosition lhs) "lewa strona przypisania musi być zmienną"
checkStmt (SIf pos cond block rest) = checkElse (ElseIf pos cond block rest) >> ask
checkStmt (SWhile _ cond block) = do
  expect TyBool "warunek w `póki mamy`" cond
  checkBlock block
  ask
-- Zmienna sterująca żyje w osobnym zasięgu otaczającym ciało; granice jej nie widzą.
checkStmt (SFor pos x from _ to block) = do
  expect TyInt "początek zakresu `lecimy`" from
  expect TyInt "koniec zakresu `lecimy`" to
  env <- local (\env -> env { tenvBlock = Set.empty }) (declare pos x TyInt)
  local (const env { tenvReadOnly = Set.insert x (tenvReadOnly env) }) (checkBlock block)
  ask
checkStmt (SPrint _ es) = mapM_ printable es >> ask
  where
    printable e = do
      ty <- inferExpr e
      unless (isBasic ty) $
        typeError (hasPosition e) ("nie można wypisać wartości typu " ++ showTy ty)
-- Nazwa funkcji jest widoczna już w jej ciele (rekurencja). Parametry należą
-- do tego samego zasięgu co instrukcje z najbardziej zewnętrznego bloku ciała.
checkStmt (SFnDef pos t f args (Blk _ body)) = do
  let result = fromType t
  env <- declare pos f (TyFun (map argType args) result)
  local (const env { tenvBlock = Set.empty, tenvReturn = Just result }) $ do
    argsEnv <- inSequence checkArg args
    local (const argsEnv) (void (inSequence checkStmt body))
  return env
checkStmt (SExp _ e) = inferExpr e >> ask
checkStmt (SRet pos e) = do
  expected <- asks tenvReturn
  case expected of
    Nothing     -> typeError pos "`oddaj` poza funkcją"
    Just TyVoid -> typeError pos "funkcja typu `nic` nie może oddawać wartości"
    Just ty     -> expect ty "oddawana wartość" e
  ask
checkStmt (SVRet pos) = do
  expected <- asks tenvReturn
  case expected of
    Nothing     -> typeError pos "`oddaj` poza funkcją"
    Just TyVoid -> return ()
    Just ty     -> typeError pos ("funkcja musi oddawać wartość typu " ++ showTy ty)
  ask

argType :: Arg -> ParamTy
argType (ValArg _ t _) = ByValue (fromType t)
argType (RefArg _ t _) = ByRef (fromType t)

checkArg :: Arg -> TC TEnv
checkArg (ValArg pos t x) = declareParam pos t x
checkArg (RefArg pos t x) = declareParam pos t x

declareParam :: BNFC'Position -> Type -> Ident -> TC TEnv
declareParam pos t x = do
  when (fromType t == TyVoid) $ typeError pos "parametr nie może mieć typu `nic`"
  declare pos x (fromType t)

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
      unless (isBasic t1) $
        typeError pos ("nie można porównywać wartości typu " ++ showTy t1)
      return TyBool
inferExpr (EApp pos f es) = do
  fty <- inferExpr f
  case fty of
    TyFun params result -> do
      unless (length params == length es) $
        typeError pos ("funkcja oczekuje " ++ show (length params) ++ " argumentów, a dostała "
                       ++ show (length es))
      zipWithM_ checkArgument params es
      return result
    _ -> typeError (hasPosition f) ("wywoływana wartość musi być funkcją, a ma typ " ++ showTy fty)
  where
    checkArgument (ByValue ty) e = expect ty "argument" e
    checkArgument (ByRef ty) e@(EVar p x) = checkWritable p x >> expect ty "argument" e
    checkArgument (ByRef _) e =
      typeError (hasPosition e) "argument przekazywany przez zmienną musi być zmienną"

-- Operator dwuargumentowy: oba operandy typu `operand`, wynik typu `result`.
binary :: Ty -> Ty -> Expr -> Expr -> TC Ty
binary operand result e1 e2 = do
  expect operand "operand" e1
  expect operand "operand" e2
  return result
