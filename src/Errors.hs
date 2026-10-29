{-# OPTIONS_GHC -Wall #-}
-- Błędy typów i wykonania oraz ich formatowanie (CLAUDE.md, sekcja 8).
module Errors
  ( TypeError (..)
  , RuntimeError (..)
  , showTypeError
  , showRuntimeError
  , showPosition
  ) where

import LuzneC.Abs (BNFC'Position)

data TypeError = TypeError BNFC'Position String
  deriving Show

data RuntimeError = RuntimeError BNFC'Position String
  deriving Show

showPosition :: BNFC'Position -> String
showPosition (Just (line, col)) = " (linia " ++ show line ++ ", kolumna " ++ show col ++ ")"
showPosition Nothing = ""

showTypeError :: TypeError -> String
showTypeError (TypeError pos msg) = "Błąd typów" ++ showPosition pos ++ ": " ++ msg

showRuntimeError :: RuntimeError -> String
showRuntimeError (RuntimeError pos msg) = "Błąd wykonania" ++ showPosition pos ++ ": " ++ msg
