module MIPS (genMips) where

import Data.List (intercalate, nub)
import TAC

-- ===== Atribuicao de registos =====
-- Cada nome (temporario "tN" ou variavel "v_x") recebe um registo MIPS
-- diferente. $1 ($at) fica livre para o assembler (pseudo-instrucoes).
-- Sao 18 registos disponiveis: $t0-$t7, $s0-$s7, $t8-$t9.
regPool :: [String]
regPool =
  map (\i -> "$t" ++ show i) [0 .. 7 :: Int]
    ++ map (\i -> "$s" ++ show i) [0 .. 7 :: Int]
    ++ ["$t8", "$t9"]

type RegMap = [(String, String)]

namesOf :: Instr -> [String]
namesOf (MOVE d s) = [d, s]
namesOf (MOVEI d _) = [d]
namesOf (OP _ d a b) = [d, a, b]
namesOf (COND a _ b _ _) = [a, b]
namesOf _ = []

buildRegMap :: [Instr] -> RegMap
buildRegMap code
  | length names > length regPool =
      error
        ( "Registos insuficientes: "
            ++ show (length names)
            ++ " nomes para "
            ++ show (length regPool)
            ++ " registos"
        )
  | otherwise = zip names regPool
  where
    names = nub (concatMap namesOf code)

reg :: RegMap -> String -> String
reg m n = case lookup n m of
  Just r -> r
  Nothing -> error ("nome sem registo: " ++ n)

-- ===== Geracao =====
genMips :: [Instr] -> String
genMips code = unlines (header ++ body ++ footer)
  where
    rm = buildRegMap code
    header = [".text", ".globl main", "main:"]
    body = gen code
    footer = ["    li $v0, 10", "    syscall"] -- syscall 10: exit
    ins s = "    " ++ s
    r = reg rm

    gen :: [Instr] -> [String]
    gen [] = []
    -- COND seguido da etiqueta true salta-se so se for falso
    gen (COND a o b lt lf : rest@(LABEL l : _))
      | l == lt = ins (branch (negRel o) (r a) (r b) lf) : gen rest
      | l == lf = ins (branch o (r a) (r b) lt) : gen rest
    -- caso geral dois destinos
    gen (COND a o b lt lf : rest) =
      ins (branch o (r a) (r b) lt) : ins ("j " ++ lf) : gen rest
    gen (i : rest) = single i ++ gen rest

    single :: Instr -> [String]
    single (MOVE d s) = [ins (unwords ["move", r d ++ ",", r s])]
    single (MOVEI d n) = [ins (unwords ["li", r d ++ ",", show n])]
    single (OP o d a b) = [ins (arith o ++ " " ++ intercalate ", " [r d, r a, r b])]
    single (LABEL l) = [l ++ ":"]
    single (JUMP l) = [ins ("j " ++ l)]
    single (COND {}) = [] -- tratado em gen

branch :: RelOp -> String -> String -> String -> String
branch o a b l = intercalate " " [mnemonic o, a ++ ",", b ++ ",", l]

mnemonic :: RelOp -> String
mnemonic REq = "beq"
mnemonic RNe = "bne"
mnemonic RLt = "blt" -- pseudo-instrucoes
mnemonic RLe = "ble"
mnemonic RGt = "bgt"
mnemonic RGe = "bge"

negRel :: RelOp -> RelOp
negRel REq = RNe
negRel RNe = REq
negRel RLt = RGe
negRel RLe = RGt
negRel RGt = RLe
negRel RGe = RLt

arith :: TacOp -> String
arith Plus = "add"
arith Minus = "sub"
arith Times = "mul"
arith Divide = "div" -- pseudo: div rd, rs, rt
arith Modulo = "rem" -- pseudo: rem rd, rs, rt