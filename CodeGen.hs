module CodeGen (genProgram) where

import AST
import TAC
import Control.Monad.State
import Control.Monad.Writer

-- Contadores (temporarios, etiquetas) no State; o codigo gerado no Writer.
-- E o mesmo padrao do Check.hs: la o Writer acumulava erros, aqui acumula instrucoes.
type Counters = (Int, Int)
type GenM     = StateT Counters (Writer [Instr])

genProgram :: Program -> [Instr]
genProgram (Program _ _ body) =
  execWriter (evalStateT (mapM_ transCmd body) (0, 0))

-- ===== Auxiliares =====
emit :: Instr -> GenM ()
emit i = tell [i]

newTemp :: GenM Temp
newTemp = do
  (t, l) <- get
  put (t + 1, l)
  return ("t" ++ show t)

newLabel :: GenM Label
newLabel = do
  (t, l) <- get
  put (t, l + 1)
  return ("L" ++ show l)

-- Prefixo para desambiguar uma variavel
varName :: String -> Temp
varName v = "v_" ++ v

-- ===== Comandos =====
transCmd :: Cmd -> GenM ()
transCmd (Assign v e) = do
  t <- transNum e
  emit (MOVE (varName v) t)
transCmd (Block cs) = mapM_ transCmd cs
-- transCmd (If bExp c) = do
--   l1 <- newLabel 
--   l2 <- newLabel
transCmd _          = error "por fazer"

-- ===== Expressoes numericas =====
-- Devolve o temporario/variavel onde fica o resultado
transNum :: NumExpr -> GenM Temp
transNum (Var v) = return (varName v)
transNum (Num n) = do
  t <- newTemp
  emit (MOVEI t n)
  return t
transNum (Neg e) = do
  a <- transNum e
  z <- newTemp
  emit (MOVEI z 0)
  t <- newTemp
  emit (OP Minus t z a)
  return t
transNum (BinOp o l r) = do
  a <- transNum l
  b <- transNum r
  t <- newTemp
  emit (OP (tacOp o) t a b)
  return t
transNum (NumReal _) = error "por fazer: reais (precisa dos tipos)"
transNum (Str _)     = error "por fazer: strings"

tacOp :: Op -> TacOp
tacOp Add    = Plus
tacOp Sub    = Minus
tacOp Mul    = Times
tacOp IntDiv = Divide
tacOp Mod    = Modulo
tacOp Div    = error "por fazer: divisao real (precisa dos tipos)"

