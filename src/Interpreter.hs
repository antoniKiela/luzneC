{-# OPTIONS_GHC -Wall #-}
-- Interpreter w semantyce dużych kroków, model Env + Store
module Interpreter (interpret) where

import Control.Monad (forM_, void, when, zipWithM)
import Control.Monad.Except (ExceptT, catchError, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask, asks, local, runReaderT)
import Control.Monad.State (StateT, evalStateT, gets, modify)
import qualified Data.Map as Map
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq

import Errors
import LuzneC.Abs

type Loc = Int

type Env = Map.Map Ident Loc

data Store = Store
  { storeValues :: Map.Map Loc Value
  , storeNext   :: Loc
  }

data Value
  = VInt Integer
  | VBool Bool
  | VArray (Seq Value)          -- tablica jest wartością: przypisanie ją kopiuje
  | VFun Env [Arg] Type Block   -- domknięcie: środowisko definicji, parametry, typ wyniku, ciało
  | VVoid                       -- wynik funkcji typu `nic` albo pusty element tablicy funkcji
  deriving Eq

-- Przerwanie zwykłego wykonania: `oddaj` (łapane przy wywołaniu) albo błąd.
data Flow = Return Value | RtErr RuntimeError

-- ExceptT jest pod StateT, więc złapanie `Return` nie cofa zmian w pamięci.
type Eval a = ReaderT Env (ExceptT Flow (StateT Store IO)) a

emptyStore :: Store
emptyStore = Store Map.empty 0

interpret :: Program -> IO (Either RuntimeError ())
interpret (Prog _ stmts) = do
  result <- evalStateT (runExceptT (runReaderT (void (inSequence execStmt stmts)) Map.empty)) emptyStore
  return $ case result of
    Left (RtErr err) -> Left err
    _                -> Right ()   -- `oddaj` poza funkcją wyklucza kontrola typów

-- ===== Pomocnicze =====

runtimeError :: BNFC'Position -> String -> Eval a
runtimeError pos msg = throwError (RtErr (RuntimeError pos msg))

-- Sytuacje wykluczone przez kontrolę typów.
internalError :: BNFC'Position -> Eval a
internalError pos = runtimeError pos "błąd wewnętrzny interpretera"

-- Kolejne kroki widzą środowisko zostawione przez poprzedni (np. deklaracje).
inSequence :: (a -> Eval Env) -> [a] -> Eval Env
inSequence _ [] = ask
inSequence step (x : xs) = do
  env <- step x
  local (const env) (inSequence step xs)

defaultValue :: Type -> Value
defaultValue (TInt _)  = VInt 0
defaultValue (TBool _) = VBool False
defaultValue (TArray _ _) = VArray Seq.empty
defaultValue (TVoid _) = VVoid                           -- wykluczone przez kontrolę typów
defaultValue (TFun _ _ _) = VVoid                        -- pusta funkcja: jej wywołanie to błąd

lookupLoc :: BNFC'Position -> Ident -> Eval Loc
lookupLoc pos x = asks (Map.lookup x) >>= maybe (internalError pos) return

-- Nowa lokacja z wartością v.
alloc :: Value -> Eval Loc
alloc v = do
  loc <- gets storeNext
  modify (\s -> Store (Map.insert loc v (storeValues s)) (loc + 1))
  return loc

writeLoc :: Loc -> Value -> Eval ()
writeLoc loc v = modify (\s -> s { storeValues = Map.insert loc v (storeValues s) })

-- Nowa lokacja z wartością v, dowiązana do x w zwracanym środowisku.
declare :: Ident -> Value -> Eval Env
declare x v = do
  loc <- alloc v
  asks (Map.insert x loc)

readVar :: BNFC'Position -> Ident -> Eval Value
readVar pos x = do
  loc <- lookupLoc pos x
  gets (Map.lookup loc . storeValues) >>= maybe (internalError pos) return

writeVar :: BNFC'Position -> Ident -> Value -> Eval ()
writeVar pos x v = do
  loc <- lookupLoc pos x
  writeLoc loc v

-- Wypisywać można tylko liczby i wartości logiczne (sprawdza kontrola typów).
showValue :: BNFC'Position -> Value -> Eval String
showValue _ (VInt n)      = return (show n)
showValue _ (VBool True)  = return "no"
showValue _ (VBool False) = return "nie no"
showValue pos _           = internalError pos

-- ===== Instrukcje =====

-- Wykonuje instrukcję w bieżącym środowisku (Reader) i pamięci (State).
-- Wynik to środowisko obowiązujące po instrukcji: deklaracja je rozszerza,
-- pozostałe instrukcje zwracają je bez zmian (`ask`).
execStmt :: Stmt -> Eval Env
execStmt (SEmpty _) = ask                                -- `;`: nic nie robi
execStmt (SBlock _ block) = execBlock block >> ask       -- `{..}`: deklaracje znikają, pamięć zostaje
execStmt (SDecl _ t items) = inSequence (execItem t) items -- `liczba x, y = 5;`: kolejne widzą poprzednie
execStmt (SAss _ lhs e) = do                             -- `x[i]..[j] = e;`: nowa wartość całej zmiennej x
  v <- evalExpr e
  (pos, x, path) <- lvalue lhs
  old <- readVar pos x
  new <- replaceAt path v old
  writeVar pos x new
  ask
execStmt (SIf pos cond block rest) = execElse (ElseIf pos cond block rest) >> ask -- `jak`: jak `a jak`
execStmt loop@(SWhile _ cond block) = do                 -- `póki mamy`: ciało, potem pętla od nowa
  c <- evalBool cond
  when c $ execBlock block >> void (execStmt loop)
  ask
execStmt (SFor _ x from dir to block) = do             -- `lecimy`: granice liczone raz,
  a <- evalInt from                                      -- każdy obrót ma nową zmienną sterującą
  b <- evalInt to
  let range = case dir of
        ForUp _   -> [a .. b]
        ForDown _ -> [a, a - 1 .. b]
  forM_ range $ \i -> do
    env <- declare x (VInt i)
    local (const env) (execBlock block)
  ask
execStmt (SPrint _ es) = do                              -- `wypisz(..);`: spacje, nowa linia
  strs <- mapM (\e -> evalExpr e >>= showValue (hasPosition e)) es
  liftIO (putStrLn (unwords strs))
  ask
execStmt (SFnDef _ t f args body) = do                   -- `T f(..) {..}`: domknięcie widzi samo f
  loc <- alloc VVoid
  env <- asks (Map.insert f loc)
  writeLoc loc (VFun env args t body)
  return env
execStmt (SExp _ e) = evalExpr e >> ask                  -- `e;`: wartość jest porzucana
execStmt (SRet _ e) = evalExpr e >>= throwError . Return -- `oddaj e;`
execStmt (SVRet _) = throwError (Return VVoid)           -- `oddaj;`

-- Jedna zmienna z deklaracji; zwraca środowisko z tą zmienną.
-- Wartość początkowa liczona jest przed dowiązaniem nowej zmiennej.
execItem :: Type -> Item -> Eval Env
execItem t (NoInit _ x) = declare x (defaultValue t)     -- `x`: wartość domyślna (`0` / `nie no`)
execItem _ (Init _ x e) = evalExpr e >>= declare x       -- `x = e`: wartość e

-- Środowisko z bloku jest porzucane, zmiany w pamięci zostają.
execBlock :: Block -> Eval ()
execBlock (Blk _ stmts) = void (inSequence execStmt stmts)

-- Dalsza część instrukcji `jak`.
execElse :: Else -> Eval ()
execElse (NoElse _) = return ()                          -- brak kolejnej gałęzi
execElse (ElseIf _ cond block rest) = do                 -- `a jak (c) {..}`: ten blok albo następna gałąź
  c <- evalBool cond
  if c then execBlock block else execElse rest
execElse (ElseBr _ block) = execBlock block              -- `a jak nie to {..}`

-- Rozkłada l-wartość `x[i1]..[ik]` na zmienną i obliczone indeksy (od lewej).
lvalue :: Expr -> Eval (BNFC'Position, Ident, [(BNFC'Position, Integer)])
lvalue (EVar pos x) = return (pos, x, [])
lvalue (EIndex pos arr i) = do
  (p, x, path) <- lvalue arr
  n <- evalInt i
  return (p, x, path ++ [(pos, n)])
lvalue e = internalError (hasPosition e)

-- Zastępuje element pod ścieżką indeksów; pusta ścieżka to cała wartość.
replaceAt :: [(BNFC'Position, Integer)] -> Value -> Value -> Eval Value
replaceAt [] v _ = return v
replaceAt ((pos, i) : path) v (VArray xs) = do
  old <- element pos xs i
  new <- replaceAt path v old
  return (VArray (Seq.update (fromInteger i) new xs))
replaceAt ((pos, _) : _) _ _ = internalError pos

-- ===== Wyrażenia =====

-- Oblicza wartość wyrażenia w bieżącym środowisku i pamięci.
-- Wywołania funkcji mogą zmieniać pamięć.
evalExpr :: Expr -> Eval Value
evalExpr (EVar pos x) = readVar pos x                    -- `x`: σ(ρ(x))
evalExpr (EInt _ n)   = return (VInt n)                  -- `42`
evalExpr (ETrue _)    = return (VBool True)              -- `no`
evalExpr (EFalse _)   = return (VBool False)             -- `nie no`
evalExpr (ENeg _ e)   = VInt . negate <$> evalInt e      -- `-e`
evalExpr (ENot _ e)   = VBool . not <$> evalBool e       -- `!e`
evalExpr (EMul _ e1 op e2) = do                          -- `* / %`: jak w C, dzielnik 0 to błąd
  a <- evalInt e1
  b <- evalInt e2
  VInt <$> case op of
    Times _ -> return (a * b)
    Div pos -> nonZero pos b >> return (a `quot` b)
    Mod pos -> nonZero pos b >> return (a `rem` b)
evalExpr (EAdd _ e1 op e2) = do                          -- `+ -`
  a <- evalInt e1
  b <- evalInt e2
  return $ VInt $ case op of
    Plus _  -> a + b
    Minus _ -> a - b
evalExpr (ERel _ e1 op e2) = VBool <$> case op of        -- `< <= > >=` na liczbach, `== !=` też na logice
  EQU _ -> (==) <$> evalExpr e1 <*> evalExpr e2
  NE _  -> (/=) <$> evalExpr e1 <*> evalExpr e2
  LTH _ -> compareInts (<)
  LE _  -> compareInts (<=)
  GTH _ -> compareInts (>)
  GE _  -> compareInts (>=)
  where compareInts f = f <$> evalInt e1 <*> evalInt e2
evalExpr (EAnd _ e1 e2) = do                             -- `&&`: leniwe, e2 tylko gdy e1 = no
  a <- evalBool e1
  if a then VBool <$> evalBool e2 else return (VBool False)
evalExpr (EOr _ e1 e2) = do                              -- `||`: leniwe, e2 tylko gdy e1 = nie no
  a <- evalBool e1
  if a then return (VBool True) else VBool <$> evalBool e2
evalExpr (ENewArr pos t n) = do                          -- `nowa T[n]`: n wartości domyślnych
  k <- evalInt n
  when (k < 0) $ runtimeError pos ("ujemny rozmiar tablicy: " ++ show k)
  return (VArray (Seq.replicate (fromInteger k) (defaultValue t)))
evalExpr (ELambda _ args t body) =                       -- `[&](..) -> T {..}`: domknięcie bieżącego ρ
  asks (\env -> VFun env args t body)
evalExpr (EIndex pos arr i) = do                         -- `t[i]`
  xs <- evalArray arr
  n <- evalInt i
  element pos xs n
evalExpr (EApp pos f es) = do                            -- `f(..)`: najpierw funkcja, potem argumenty od lewej
  size <- isSize f
  case (size, es) of
    (True, [e]) -> VInt . toInteger . Seq.length <$> evalArray e   -- `rozmiar(t)`
    _           -> evalExpr f >>= \fun -> call pos fun es

-- `rozmiar` jest funkcją wbudowaną, dopóki jego nazwa nie zostanie przesłonięta.
isSize :: Expr -> Eval Bool
isSize (EVar _ x@(Ident "rozmiar")) = asks (not . Map.member x)
isSize _                            = return False

-- Element tablicy; indeks spoza zakresu to błąd wykonania.
element :: BNFC'Position -> Seq Value -> Integer -> Eval Value
element pos xs i
  | 0 <= i && i < toInteger (Seq.length xs) = return (Seq.index xs (fromInteger i))
  | otherwise = runtimeError pos
      ("indeks " ++ show i ++ " poza tablicą o rozmiarze " ++ show (Seq.length xs))

-- Argumenty liczone są od lewej w środowisku wywołującego. Parametr przez
-- wartość dostaje nową lokację z kopią, a parametr przez zmienną lokację
-- przekazanej zmiennej. Ciało wykonuje się w środowisku z miejsca definicji
-- funkcji (wiązanie statyczne), rozszerzonym o parametry.
call :: BNFC'Position -> Value -> [Expr] -> Eval Value
call pos (VFun closure args t body) es = do
  locs <- zipWithM argLoc args es
  let env = Map.union (Map.fromList (zip (map argName args) locs)) closure
  (local (const env) (execBlock body) >> noReturn) `catchError` returned
  where
    argLoc (ValArg _ _ _) e          = evalExpr e >>= alloc
    argLoc (RefArg _ _ _) (EVar p x) = lookupLoc p x
    argLoc (RefArg p _ _) _          = internalError p
    argName (ValArg _ _ x) = x
    argName (RefArg _ _ x) = x
    noReturn = case t of
      TVoid _ -> return VVoid
      _       -> runtimeError pos "funkcja zakończyła się bez `oddaj`"
    returned (Return v) = return v
    returned err        = throwError err
call pos _ _ = runtimeError pos "wywołanie niezainicjalizowanej funkcji"   -- pusty element z `nowa`

evalInt :: Expr -> Eval Integer
evalInt e = evalExpr e >>= \v -> case v of
  VInt n -> return n
  _      -> internalError (hasPosition e)

evalArray :: Expr -> Eval (Seq Value)
evalArray e = evalExpr e >>= \v -> case v of
  VArray xs -> return xs
  _         -> internalError (hasPosition e)

evalBool :: Expr -> Eval Bool
evalBool e = evalExpr e >>= \v -> case v of
  VBool b -> return b
  _       -> internalError (hasPosition e)

nonZero :: BNFC'Position -> Integer -> Eval ()
nonZero pos 0 = runtimeError pos "dzielenie przez zero"
nonZero _ _   = return ()
