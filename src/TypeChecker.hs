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
data Ty
  = TyInt
  | TyBool
  | TyVoid
  | TyArray Ty                -- tablica elementów danego typu
  | TyFun [ParamTy] Ty        -- funkcja: parametry, typ wyniku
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
fromType (TArray _ t) = TyArray (fromType t)
fromType (TFun _ params result) = TyFun (map fromArgType params) (fromType result)

fromArgType :: ArgType -> ParamTy
fromArgType (ValArgT _ t) = ByValue (fromType t)
fromArgType (RefArgT _ t) = ByRef (fromType t)

showTy :: Ty -> String
showTy ty = "`" ++ name ty ++ "`"
  where
    name TyInt  = "liczba"
    name TyBool = "logika"
    name TyVoid = "nic"
    name (TyArray t) = name t ++ "[]"
    name (TyFun [] result)     = "funkcja(-> " ++ name result ++ ")"
    name (TyFun params result) =
      "funkcja(" ++ intercalate ", " (map param params) ++ " -> " ++ name result ++ ")"
    param (ByValue t) = name t
    param (ByRef t)   = name t ++ "&"

-- Typy, których wartości można wypisać i porównać przez `==`.
isBasic :: Ty -> Bool
isBasic ty = ty == TyInt || ty == TyBool

-- Typ, który może mieć zmienna, parametr lub element tablicy:
-- `nic` wolno użyć tylko jako typu wyniku funkcji.
isValueTy :: Ty -> Bool
isValueTy TyVoid              = False
isValueTy (TyArray t)         = isValueTy t
isValueTy (TyFun params result) =
  all (isValueTy . paramTy) params && (result == TyVoid || isValueTy result)
  where
    paramTy (ByValue t) = t
    paramTy (ByRef t)   = t
isValueTy _                   = True

checkValueTy :: BNFC'Position -> Ty -> TC ()
checkValueTy pos ty = unless (isValueTy ty) $
  typeError pos "typ `nic` może być tylko typem wyniku funkcji"

-- `rozmiar` jest funkcją wbudowaną, dopóki jego nazwa nie zostanie przesłonięta.
isSize :: Expr -> TC Bool
isSize (EVar _ x@(Ident "rozmiar")) = asks (not . Map.member x . tenvTypes)
isSize _                            = return False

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
  checkValueTy pos (fromType t)
  inSequence (checkItem (fromType t)) items
checkStmt (SAss _ lhs e) = do
  ty <- checkLValue lhs
  expect ty "przypisywana wartość" e
  ask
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
-- Nazwa funkcji jest widoczna już w jej ciele (rekurencja).
checkStmt (SFnDef pos t f args body) = do
  env <- declare pos f (funTy args t)
  local (const env) (checkFunction pos args t body)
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

funTy :: [Arg] -> Type -> Ty
funTy args t = TyFun (map argType args) (fromType t)

-- Ciało funkcji nazwanej lub lambdy. Parametry należą do tego samego zasięgu
-- co instrukcje z najbardziej zewnętrznego bloku ciała.
checkFunction :: BNFC'Position -> [Arg] -> Type -> Block -> TC ()
checkFunction pos args t (Blk _ body) = do
  let result = fromType t
  unless (result == TyVoid) $ checkValueTy pos result
  local (\env -> env { tenvBlock = Set.empty, tenvReturn = Just result }) $ do
    argsEnv <- inSequence checkArg args
    local (const argsEnv) (void (inSequence checkStmt body))

argType :: Arg -> ParamTy
argType (ValArg _ t _) = ByValue (fromType t)
argType (RefArg _ t _) = ByRef (fromType t)

checkArg :: Arg -> TC TEnv
checkArg (ValArg pos t x) = declareParam pos t x
checkArg (RefArg pos t x) = declareParam pos t x

declareParam :: BNFC'Position -> Type -> Ident -> TC TEnv
declareParam pos t x = do
  checkValueTy pos (fromType t)
  declare pos x (fromType t)

-- Lewa strona przypisania: zapisywalna zmienna albo element tablicy `x[i]..[j]`.
checkLValue :: Expr -> TC Ty
checkLValue (EVar pos x) = checkWritable pos x >> lookupVar pos x
checkLValue (EIndex pos arr i) = checkLValue arr >>= elementTy pos i
checkLValue e =
  typeError (hasPosition e) "lewa strona przypisania musi być zmienną lub elementem tablicy"

-- Typ elementu tablicy typu `ty` pod indeksem `i`.
elementTy :: BNFC'Position -> Expr -> Ty -> TC Ty
elementTy _ i (TyArray t) = expect TyInt "indeks" i >> return t
elementTy pos _ ty = typeError pos ("indeksowana wartość musi być tablicą, a ma typ " ++ showTy ty)

-- Wartość początkowa nie widzi jeszcze deklarowanej zmiennej.
-- Funkcje nie mają wartości domyślnej, więc trzeba je zainicjalizować.
checkItem :: Ty -> Item -> TC TEnv
checkItem ty@(TyFun _ _) (NoInit pos x) =
  typeError pos ("zmienna " ++ showIdent x ++ " typu " ++ showTy ty ++ " musi być zainicjalizowana")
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
inferExpr (ENewArr pos t n) = do                         -- `nowa T[n]`
  let ty = fromType t
  checkValueTy pos ty
  expect TyInt "rozmiar tablicy" n
  return (TyArray ty)
inferExpr (EIndex pos arr i) = inferExpr arr >>= elementTy pos i
inferExpr (ELambda pos args t body) = do                 -- `[&](..) -> T {..}`
  checkFunction pos args t body
  return (funTy args t)
inferExpr (EApp pos f es) = do
  size <- isSize f
  if size then sizeTy else callTy
  where
    sizeTy = case es of
      [e] -> do
        ty <- inferExpr e
        case ty of
          TyArray _ -> return TyInt
          _ -> typeError (hasPosition e) ("argument `rozmiar` musi być tablicą, a ma typ " ++ showTy ty)
      _ -> typeError pos "`rozmiar` przyjmuje jeden argument"
    callTy = do
      fty <- inferExpr f
      case fty of
        TyFun params result -> do
          unless (length params == length es) $
            typeError pos ("funkcja oczekuje " ++ show (length params) ++ " argumentów, a dostała "
                           ++ show (length es))
          zipWithM_ checkArgument params es
          return result
        _ -> typeError (hasPosition f) ("wywoływana wartość musi być funkcją, a ma typ " ++ showTy fty)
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
