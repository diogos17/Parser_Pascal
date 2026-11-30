module Main where

import Lexer
import Parser
import Check
import Pretty
import TAC
import CodeGen
import MIPS
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Environment (getArgs)


-- Uso:
--   ./pascalParser < prog.pas          -> escreve o codigo de 3 enderecos
--   ./pascalParser -ast < prog.pas     -> escreve a arvore sintatica
main :: IO ()
main = do
  args <- getArgs
  src  <- getContents
  let ast = parse (alexScanTokens src)
  case checkProgram ast of
    []   -> if "-ast" `elem` args
              then putStr (printProgram ast)
              else do 
                let tac = genProgram ast
                --     mips = genMips tac
                -- writeFile "output.asm" mips
                putStr (printTAC tac)
    errs -> do
      mapM_ (hPutStrLn stderr . ("Erro: " ++)) errs
      exitFailure
 