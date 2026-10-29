{-# OPTIONS_GHC -Wall #-}
-- Statyczna kontrola typów (CLAUDE.md, sekcja 9). E0: szkielet.
module TypeChecker (typeCheck, TEnv (..), TC) where

import Control.Monad.Except (Except, runExcept)
import Control.Monad.Reader (ReaderT, runReaderT)
import qualified Data.Map as Map
import qualified Data.Set as Set

import Errors
import LuzneC.Abs

data TEnv = TEnv
  { tenvTypes :: Map.Map Ident Type   -- typy widocznych identyfikatorów
  , tenvBlock :: Set.Set Ident        -- nazwy zadeklarowane w bieżącym bloku
  }

type TC a = ReaderT TEnv (Except TypeError) a

emptyTEnv :: TEnv
emptyTEnv = TEnv Map.empty Set.empty

typeCheck :: Program -> Either TypeError ()
typeCheck prog = runExcept (runReaderT (checkProgram prog) emptyTEnv)

checkProgram :: Program -> TC ()
checkProgram (Prog _ _) = return ()
