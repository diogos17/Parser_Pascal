module Main where

import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Lexer
import Parser
import Check
import Pretty
import TAC
import CodeGen

-- main :: IO ()
-- main = do
--   src <- getContents
--   let ast = parse (alexScanTokens src)  --arvore
--   case checkProgram ast of
--     []   -> putStr (printProgram ast) -- se nao der erros da print à arvore
--     errs -> do
--       mapM_ (hPutStrLn stderr . ("Erro: " ++)) errs -- se tiver erros imprime-os
--       exitFailure


main :: IO ()
main = do
  src <- getContents
  let ast = parse (alexScanTokens src)
  case checkProgram ast of
    []   -> putStr (printTAC (genProgram ast))
    errs -> do
      mapM_ (hPutStrLn stderr . ("Erro: " ++)) errs
      exitFailure
 