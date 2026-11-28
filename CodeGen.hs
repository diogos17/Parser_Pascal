module CodeGen (genProgram) where

import AST
import TAC
import Control.Monad.State (State, evalState, get, put)

-- Os contadores (temporarios, etiquetas) vivem num State.
-- As funcoes de traducao DEVOLVEM a lista de instrucoes (como no slide),
-- em vez de as emitir para um Writer.
type Counters = (Int, Int)
type GenM     = State Counters

-- Tabela: nome da variavel Pascal -> temporario que a representa
type Table = [(String, Temp)]

buildTable :: [VarDecl] -> Table
buildTable vars = [(n, "v_" ++ n) | VarDecl ns _ <- vars, n <- ns]

-- lookup(id, table) do slide. O Check ja garantiu que a variavel existe.
lookupVar :: Table -> String -> Temp
lookupVar table v = case lookup v table of
  Just t  -> t
  Nothing -> error ("variavel nao declarada: " ++ v) -- redondante pois ja foi feito no check mas fica ca na mesma

genProgram :: Program -> [Instr]
genProgram (Program _ vars body) =
  evalState (fmap concat (mapM (transCmd table) body)) (0, 0)
  where table = buildTable vars

-- ===== Auxiliares =====
newTemp :: GenM Temp
newTemp = do
  (t, l) <- get
  put (t + 1, l)
  return ("t" ++ show t)

popTemp :: Int -> GenM ()
popTemp n = do
  (t, l) <- get
  put (t - n, l)

newLabel :: GenM Label
newLabel = do
  (t, l) <- get
  put (t, l + 1)
  return ("L" ++ show l)


-- ===== Comandos =====
-- transCmd(cmd, table): lista de instrucoes do comando
--Notas: "<-"" é para associar um valor a um monad;
transCmd :: Table -> Cmd -> GenM [Instr]
transCmd table (Assign v e) = do
  let dest = lookupVar table v    -- dest = lookup(id, table)
  code <- transExpr table e dest
  return code
transCmd table (AssignBool v e) = do
  ltrue <- newLabel
  lfalse <- newLabel
  lend <- newLabel
  let dest = lookupVar table v
  code <- transCond table e ltrue lfalse
  return (code ++ [LABEL ltrue, MOVEI dest 1, JUMP lend, LABEL lfalse, MOVEI dest 0, LABEL lend])
transCmd table (Block cs) = do
  codes <- mapM (transCmd table) cs              -- code_1 ... code_n
  return (concat codes)                          -- code_1 ++ ... ++ code_n
transCmd table (If c t Nothing) = do     -- if sem else
  ltrue <- newLabel
  lend  <- newLabel
  condCode <- transCond table c ltrue lend
  thenCode <- transCmd table t
  return (condCode ++ [LABEL ltrue] ++ thenCode ++ [LABEL lend])
transCmd table (If c t (Just e)) = do    --if com else
  ltrue  <- newLabel
  lfalse <- newLabel
  lend   <- newLabel
  condCode <- transCond table c ltrue lfalse
  thenCode <- transCmd table t
  elseCode <- transCmd table e
  return (condCode ++ [LABEL ltrue] ++ thenCode
                   ++ [JUMP lend, LABEL lfalse] ++ elseCode
                   ++ [LABEL lend])
transCmd table (While cond cmd) = do
  loop <- newLabel 
  ltrue <- newLabel
  lfalse <- newLabel
  code1 <- transCond table cond ltrue lfalse
  code2 <- transCmd table cmd
  return ([LABEL loop] ++ code1 ++ [LABEL ltrue] ++ code2 ++ [JUMP loop, LABEL lfalse])
transCmd _ _ = error "por fazer"

-- ===== Expressoes numericas =====
-- transExpr(expr, table, dest): codigo que deixa o valor de expr em dest
transExpr :: Table -> NumExpr -> Temp -> GenM [Instr]
transExpr table (Var v) dest =
  return [MOVE dest (lookupVar table v)]
transExpr _ (Num n) dest =
  return [MOVEI dest n]
transExpr table (Neg e) dest = do
  t1 <- newTemp
  t2 <- newTemp
  code1 <- transExpr table e t1
  popTemp 2
  return (code1 ++ [MOVEI t2 0, OP Minus dest t2 t1])
transExpr table (BinOp o l r) dest = do
  t1 <- newTemp
  t2 <- newTemp
  code1 <- transExpr table l t1
  code2 <- transExpr table r t2
  popTemp 2
  return (code1 ++ code2 ++ [OP (tacOp o) dest t1 t2])
transExpr _ (NumReal _) _ = error "por fazer: reais (precisa dos tipos)"
transExpr _ (Str _)     _ = error "por fazer: strings"

--  Expressões boolenas
transCond :: Table -> BoolExpr -> Label -> Label -> GenM [Instr]
transCond table (Or cond1 cond2) ltrue lfalse = do 
  label2 <- newLabel 
  code1 <- transCond table cond1 ltrue label2
  code2 <- transCond table cond2 ltrue lfalse
  return (code1 ++ [LABEL label2] ++ code2)
transCond table (And cond1 cond2) ltrue lfalse = do 
  label2 <- newLabel 
  code1 <- transCond table cond1 label2 lfalse
  code2 <- transCond table cond2 ltrue lfalse
  return (code1 ++ [LABEL label2] ++ code2)  
transCond table (Cmp o l r) ltrue lfalse= do 
  t1 <- newTemp
  t2 <- newTemp 
  code1 <- transExpr table l t1
  code2 <- transExpr table r t2
  popTemp 2
  return (code1 ++ code2 ++ [COND t1 (relOp o) t2 ltrue lfalse])
transCond table (BoolVar v) ltrue lfalse = do
  z <- newTemp
  popTemp 1
  return [MOVEI z 0, COND (lookupVar table v) RNe z ltrue lfalse]
transCond _ (BoolLit True) ltrue _ = do
  return [JUMP ltrue]
transCond _ (BoolLit False) _ lfalse = do
  return [JUMP lfalse]
transCond table (Not cond) ltrue lfalse =
  transCond table cond lfalse ltrue


tacOp :: Op -> TacOp
tacOp Add    = Plus
tacOp Sub    = Minus
tacOp Mul    = Times
tacOp IntDiv = Divide
tacOp Mod    = Modulo
tacOp Div    = error "por fazer: divisao real (precisa dos tipos)"

relOp :: String -> RelOp
relOp "="  = REq
relOp "<>" = RNe
relOp "<"  = RLt
relOp "<=" = RLe
relOp ">"  = RGt
relOp ">=" = RGe
relOp s    = error ("comparador desconhecido: " ++ s)
