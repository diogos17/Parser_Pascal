module TAC where

import Data.List (intercalate)

-- Codigo de tres enderecos
-- NOTA: ajusta os nomes e as instrucoes ao conjunto dado nas aulas teoricas.

type Temp  = String   -- temporarios (t0, t1, ...) e variaveis (v_x)
type Label = String   -- etiquetas (L0, L1, ...)

data TacOp = Plus | Minus | Times | Divide | Modulo
  deriving (Show, Eq)

data RelOp = REq | RNe | RLt | RLe | RGt | RGe
  deriving (Show, Eq)

data Instr
  = MOVE  Temp Temp                    -- dst := src
  | MOVEI Temp Int                     -- dst := constante
  | OP    TacOp Temp Temp Temp         -- dst := a op b
  | LABEL Label                        -- L:
  | JUMP  Label                        -- goto L
  | COND  Temp RelOp Temp Label Label  -- if a rel b goto Ltrue else goto Lfalse
  deriving (Show, Eq)

-- ===== Impressao =====
printTAC :: [Instr] -> String
printTAC = unlines . map showInstr

showInstr :: Instr -> String
showInstr (MOVE d s)       = ind (d ++ " := " ++ s)
showInstr (MOVEI d n)      = ind (d ++ " := " ++ show n)
showInstr (OP o d a b)     = ind (d ++ " := " ++ a ++ " " ++ opSym o ++ " " ++ b)
showInstr (LABEL l)        = l ++ ":"
showInstr (JUMP l)         = ind ("goto " ++ l)
showInstr (COND a r b t f) = ind (intercalate " "
                               ["if", a, relSym r, b, "goto", t, "else goto", f])

ind :: String -> String
ind = ("    " ++)

opSym :: TacOp -> String
opSym Plus   = "+"
opSym Minus  = "-"
opSym Times  = "*"
opSym Divide = "/"
opSym Modulo = "%"

relSym :: RelOp -> String
relSym REq = "="
relSym RNe = "<>"
relSym RLt = "<"
relSym RLe = "<="
relSym RGt = ">"
relSym RGe = ">="