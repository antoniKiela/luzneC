{-# OPTIONS_GHC -Wall #-}
-- Interpreter w semantyce dużych kroków, model Env + Store
module Interpreter (interpret) where

import Control.Monad (void, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask, asks, local, runReaderT)
import Control.Monad.State (StateT, evalStateT, gets, modify)
import qualified Data.Map as Map

import Errors
import LuzneC.Abs

type Loc = Int

type Env = Map.Map Ident Loc

data Store = Store
  { storeValues :: Map.Map Loc Value
  , storeNext   :: Loc
  }

data Value = VInt Integer | VBool Bool
  deriving Eq

data Flow = RtErr RuntimeError

type Eval a = ReaderT Env (StateT Store (ExceptT Flow IO)) a

emptyStore :: Store
emptyStore = Store Map.empty 0

interpret :: Program -> IO (Either RuntimeError ())
interpret (Prog _ stmts) = do
  result <- runExceptT (evalStateT (runReaderT (void (inSequence execStmt stmts)) Map.empty) emptyStore)
  return $ case result of
    Left (RtErr err) -> Left err
    Right ()         -> Right ()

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

lookupLoc :: BNFC'Position -> Ident -> Eval Loc
lookupLoc pos x = asks (Map.lookup x) >>= maybe (internalError pos) return

-- Nowa lokacja z wartością v, dowiązana do x w zwracanym środowisku.
declare :: Ident -> Value -> Eval Env
declare x v = do
  loc <- gets storeNext
  modify (\s -> Store (Map.insert loc v (storeValues s)) (loc + 1))
  asks (Map.insert x loc)

readVar :: BNFC'Position -> Ident -> Eval Value
readVar pos x = do
  loc <- lookupLoc pos x
  gets (Map.lookup loc . storeValues) >>= maybe (internalError pos) return

writeVar :: BNFC'Position -> Ident -> Value -> Eval ()
writeVar pos x v = do
  loc <- lookupLoc pos x
  modify (\s -> s { storeValues = Map.insert loc v (storeValues s) })

showValue :: Value -> String
showValue (VInt n)      = show n
showValue (VBool True)  = "no"
showValue (VBool False) = "nie no"

-- ===== Instrukcje =====

-- Wykonuje instrukcję w bieżącym środowisku (Reader) i pamięci (State).
-- Wynik to środowisko obowiązujące po instrukcji: deklaracja je rozszerza,
-- pozostałe instrukcje zwracają je bez zmian (`ask`).
execStmt :: Stmt -> Eval Env
execStmt (SEmpty _) = ask                                -- `;`: nic nie robi
execStmt (SBlock _ block) = execBlock block >> ask       -- `{..}`: deklaracje znikają, pamięć zostaje
execStmt (SDecl _ t items) = inSequence (execItem t) items -- `liczba x, y = 5;`: kolejne widzą poprzednie
execStmt (SAss _ (EVar pos x) e) = do                    -- `x = e;`: zapis do lokacji x
  v <- evalExpr e
  writeVar pos x v
  ask
execStmt (SAss pos _ _) = internalError pos              -- inna l-wartość: wykluczona przez typy
execStmt (SIf pos cond block rest) = execElse (ElseIf pos cond block rest) >> ask -- `jak`: jak `a jak`
execStmt loop@(SWhile _ cond block) = do                 -- `póki mamy`: ciało, potem pętla od nowa
  c <- evalBool cond
  when c $ execBlock block >> void (execStmt loop)
  ask
execStmt (SPrint _ es) = do                              -- `wypisz(..);`: spacje, nowa linia
  vs <- mapM evalExpr es
  liftIO (putStrLn (unwords (map showValue vs)))
  ask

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

-- ===== Wyrażenia =====

-- Oblicza wartość wyrażenia w bieżącym środowisku i pamięci.
-- W E1 wyrażenia nie zmieniają pamięci; od E2 mogą (przez wywołania funkcji).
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

evalInt :: Expr -> Eval Integer
evalInt e = evalExpr e >>= \v -> case v of
  VInt n -> return n
  _      -> internalError (hasPosition e)

evalBool :: Expr -> Eval Bool
evalBool e = evalExpr e >>= \v -> case v of
  VBool b -> return b
  _       -> internalError (hasPosition e)

nonZero :: BNFC'Position -> Integer -> Eval ()
nonZero pos 0 = runtimeError pos "dzielenie przez zero"
nonZero _ _   = return ()
