module TAC where

import Data.List (intercalate)

-- Codigo de tres enderecos
type Temp  = String   -- temporarios (t0, t1, ...) e variaveis (v_x)
type Label = String   -- etiquetas (L0, L1, ...)

data TacOp = Plus | Minus | Times | Divide| FDivide | Modulo
  deriving (Show, Eq)

data RelOp = REq | RNe | RLt | RLe | RGt | RGe
  deriving (Show, Eq)

isRealName :: String -> Bool
isRealName ('f' : _) = True
isRealName _ = False

data Instr
  = MOVE  Temp Temp                    -- dst = src
  | MOVEI Temp Int                     -- dst = constante
  | MOVES Temp String                  -- dst = string
  | MOVER Temp Double                  -- dst = constante real
  | OP    TacOp Temp Temp Temp         -- dst := a op b
  | LABEL Label                        -- L:
  | JUMP  Label                        -- goto L
  | COND  Temp RelOp Temp Label Label  -- if a rel b goto Ltrue else goto Lfalse
  | WRITE Label Temp
  | READ Label Temp
  deriving (Show, Eq)

-- ===== Impressao =====
printTAC :: [Instr] -> String
printTAC = unlines . map showInstr

showInstr :: Instr -> String
showInstr (MOVE d s)       = ind (d ++ " = " ++ s)
showInstr (MOVEI d n)      = ind (d ++ " = " ++ show n)
showInstr (MOVES d n)      = ind (d ++ " = " ++ show n)
showInstr (MOVER d n)      = ind (d ++ " = " ++ show n)
showInstr (OP o d a b)     = ind (d ++ " = " ++ a ++ " " ++ opSym o ++ " " ++ b)
showInstr (LABEL l)        = l ++ ":"
showInstr (JUMP l)         = ind ("JUMP " ++ l)
showInstr (COND a r b t f) = ind (intercalate " "
                               ["COND", a, relSym r, b, t, f])
showInstr (WRITE l t) = ind ("Call " ++ l ++ " " ++ t)
showInstr (READ l t) = ind (t ++ " = " ++ l ++ "()")


ind :: String -> String
ind = ("    " ++)

opSym :: TacOp -> String
opSym Plus   = "+"
opSym Minus  = "-"
opSym Times  = "*"
opSym Divide = "div"
opSym FDivide = "/"
opSym Modulo = "%"

relSym :: RelOp -> String
relSym REq = "="
relSym RNe = "!="
relSym RLt = "<"
relSym RLe = "<="
relSym RGt = ">"
relSym RGe = ">="