{-# OPTIONS_GHC -Wall #-}
-- Interpreter w semantyce dużych kroków, model Env + Store (CLAUDE.md, sekcja 4). E0: szkielet.
module Interpreter (interpret, Loc, Env, Store (..), Value (..), Flow (..), Eval) where

import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.Reader (ReaderT, runReaderT)
import Control.Monad.State (StateT, evalStateT)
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

data Flow = RtErr RuntimeError

type Eval a = ReaderT Env (StateT Store (ExceptT Flow IO)) a

emptyStore :: Store
emptyStore = Store Map.empty 0

interpret :: Program -> IO (Either RuntimeError ())
interpret prog = do
  result <- runExceptT (evalStateT (runReaderT (execProgram prog) Map.empty) emptyStore)
  return $ case result of
    Left (RtErr err) -> Left err
    Right ()         -> Right ()

execProgram :: Program -> Eval ()
execProgram (Prog _ _) = return ()
