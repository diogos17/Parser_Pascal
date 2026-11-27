module Main where

import Check
import CodeGen
import Lexer
import MIPS
import Parser
import Pretty
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import TAC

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
    [] -> do
      let tac = genProgram ast
          mips = genMips tac
      writeFile "output.asm" mips
      putStr (printTAC tac)
    errs -> do
      mapM_ (hPutStrLn stderr . ("Erro: " ++)) errs
      exitFailure