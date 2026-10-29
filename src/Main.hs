{-# OPTIONS_GHC -Wall #-}
module Main (main) where

import Data.Char (isDigit)
import System.Environment (getArgs)
import GHC.IO.Encoding (setLocaleEncoding)
import System.Exit (die)
import System.IO

import Errors
import Interpreter (interpret)
import LuzneC.Par (myLexer, pProgram)
import TypeChecker (typeCheck)

main :: IO ()
main = do
  setLocaleEncoding utf8
  mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]
  source <- getArgs >>= readSource
  prog <- orFail showSyntaxError (pProgram (myLexer source))
  orFail showTypeError (typeCheck prog)
  orFail showRuntimeError =<< interpret prog

readSource :: [String] -> IO String
readSource []     = getContents
readSource [path] = readFile path
readSource _      = die "Użycie: interpreter [plik.lc]"

-- Błąd fazy kończy program komunikatem na stderr i kodem 1.
orFail :: (e -> String) -> Either e a -> IO a
orFail showErr = either (die . showErr) return

-- Tłumaczy komunikat Happy na format z sekcji 8. Happy zwraca jedną z postaci:
--   syntax error at line L, column C before `tok'
--   syntax error at line L, column C due to lexer error
--   syntax error at end of file
showSyntaxError :: String -> String
showSyntaxError msg = case words msg of
  "syntax" : "error" : "at" : "line" : line : "column" : col : rest ->
    "Błąd składni (linia " ++ filter isDigit line ++ ", kolumna " ++ col ++ "): " ++ describe rest
  ["syntax", "error", "at", "end", "of", "file"] -> "Błąd składni: nieoczekiwany koniec pliku"
  _ -> "Błąd składni: " ++ msg
  where
    describe ("before" : tok) = "nieoczekiwany token `" ++ filter (`notElem` "`'") (unwords tok) ++ "`"
    describe _                = "nierozpoznany znak"
