module CodeGen (genProgram) where

import AST
import TAC
import Control.Monad.State (State, evalState, get, put)
import Data.Char (toLower)

-- Os contadores (temporarios, etiquetas) vivem num State.
-- As funcoes de traducao DEVOLVEM a lista de instrucoes (como no slide),
-- em vez de as emitir para um Writer.
type Counters = (Int, Int)
type GenM     = State Counters

-- Tabela: nome da variavel Pascal -> temporario que a representa
type Table = [(String, (Temp, Type))]

buildTable :: [VarDecl] -> Table
buildTable vars = [(n, ("v_" ++ n, t)) | VarDecl ns t <- vars, n <- ns]

-- lookup(id, table) do slide. O Check ja garantiu que a variavel existe.
lookupVar :: Table -> String -> Temp
lookupVar table v = case lookup v table of
  Just (t, _)  -> t
  Nothing -> error ("variavel nao declarada: " ++ v) -- redondante pois ja foi feito no check mas fica ca na mesma

lookupType :: Table -> String -> Type
lookupType table v = case lookup v table of
  Just (_, ty) -> ty
  Nothing -> error ("variavel nao declarada: " ++ v)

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

transCmd _ (Write name []) = do
  temp <- newTemp
  popTemp 1
  let str = if map toLower name == "writeln" then "\n" else ""
  return [MOVES temp str, WRITE "write_str" temp]
transCmd table (Write name (ArgNum arg: args)) = do -- BoolVar entra aqui por causa do conflito do parser, mas dá bem na mesma
  dest <- newTemp
  code <- transExpr table arg dest
  popTemp 1
  rest <- transCmd table (Write name args)
  return (code ++ [WRITE (writeFun (exprType table arg)) dest] ++ rest)
transCmd table (Write name (ArgBool arg: args)) = do
  ltrue <- newLabel
  lfalse <- newLabel
  lend <- newLabel
  dest <- newTemp
  code <- transCond table arg ltrue lfalse
  rest <- transCmd table (Write name args)
  popTemp 1
  return (code ++ [LABEL ltrue, MOVEI dest 1, JUMP lend, LABEL lfalse, MOVEI dest 0, LABEL lend, WRITE "write_bool" dest] ++ rest)
--fazer aqui string:
-- transCmd _ (Write name []) = do
--   temp <- newTemp
--   popTemp 1
--   let str = if map toLower name == "writeln" then "\n" else ""
--   return [MOVES temp str, WRITE "write_str" temp]
-- transCmd table (Write name (ArgNum arg: args)) = do -- BoolVar entra aqui por causa do conflito do parser, mas dá bem na mesma
--   dest <- newTemp
--   code <- transExpr table arg dest
--   popTemp 1
--   rest <- transCmd table (Write name args)
--   return (code ++ [WRITE (writeFun (exprType table arg)) dest] ++ rest)
-- transCmd table (Write name (ArgBool arg: args)) = do
--   ltrue <- newLabel
--   lfalse <- newLabel
--   lend <- newLabel
--   dest <- newTemp
--   code <- transCond table arg ltrue lfalse
--   rest <- transCmd table (Write name args)
--   popTemp 1
--   return (code ++ [LABEL ltrue, MOVEI dest 1, JUMP lend, LABEL lfalse, MOVEI dest 0, LABEL lend, WRITE "write_bool" dest] ++ rest)
-- transCmd _ _ = error "por fazer"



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
transExpr _ (Str s) dest = return [MOVES dest s]
transExpr _ (NumReal r) dest = return [MOVER dest r]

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


exprType :: Table -> NumExpr -> Type
exprType table (Var v)       = lookupType table v
exprType _     (Num _)       = TInt
exprType _     (NumReal _)   = TReal
exprType _     (Str _)       = TString
exprType table (Neg e)       = exprType table e
exprType table (BinOp o l r) = case o of
  Div    -> TReal
  IntDiv -> TInt
  Mod    -> TInt
  _      -> arith (exprType table l) (exprType table r)
  where
    arith TString _   = TString
    arith TInt    TInt = TInt
    arith _       _   = TReal

-- tipo da funcao write consuante o argumento
writeFun :: Type -> Label
writeFun TInt    = "write_int"
writeFun TReal   = "write_real"
writeFun TString = "write_str"
writeFun TBool   = "write_bool"


readFun :: Type -> Label
readFun TInt    = "read_int"
readFun TReal   = "read_real"
readFun TString = "read_str"
readFun TBool   = "read_bool"
