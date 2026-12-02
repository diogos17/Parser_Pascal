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
namesOf (MOVES d _) = [d]
namesOf (MOVER d _) = [d]
namesOf (WRITE _ t) = [t]
namesOf (READ _ t)  = [t]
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

strTable :: [Instr] -> [(String, String)]
strTable code =
  zip (nub [s | MOVES _ s <- code]) ["str" ++ show i | i <- [0 :: Int ..]]
-- ===== Geracao =====
      
genMips :: [Instr] -> String
genMips code = unlines (dataSec ++ header++ body++footer++runtime)
  where
      rm = buildRegMap code
      st = strTable code
      r = reg rm
      ins s = "    " ++ s
      --estrutura padrao de um prog
      dataSec =
            ".data" :
                  [l ++ ": .asciiz " ++ show s | (s, l) <- st]
                  ++ [ "str_true: .asciiz \"TRUE\""
                  , "str_false: .asciiz \"FALSE\""
                  , "buf: .space 256" ]
      header = [".text", ".globl main", "main:"]
      body = gen code
      footer = ["    li $v0, 10", "    syscall"] -- syscall 10: exit

      runtime =                       --imprimir true ou false
            [ "write_bool:",
            "    la $a0, str_false",
            "    beqz $a1, wb_end",
            "    la $a0, str_true",
            "wb_end:",
            "    li $v0, 4",
            "    syscall",
            "    jr $ra"
            ]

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
      single (COND {}) = [] 
      single (MOVES d s) = case lookup s st of
            Just l -> [ins ("la " ++ r d ++ ", " ++ l)]
            Nothing -> error "string sem etiqueta"
      single (MOVER _ _) = error "reais nao suportados"
      single (WRITE f t) = case f of
            "write_int" -> [ins ("move $a0, " ++ r t), ins "li $v0, 1", ins "syscall"]
            "write_str" -> [ins ("move $a0, " ++ r t), ins "li $v0, 4", ins "syscall"]
            "write_bool" -> [ins ("move $a1, " ++ r t), ins "jal write_bool"]
            _ -> error ("write nao suportado: " ++ f)
      single (READ f t) = case f of
            "read_int" ->
                  [ins "li $v0, 5", ins "syscall", ins ("move " ++ r t ++ ", $v0")]
            "read_str" ->
                  [ins ("la " ++ r t ++ ", buf"),
                  ins ("move $a0, " ++ r t),
                  ins "li $a1, 256",
                  ins "li $v0, 8",
                  ins "syscall"
                  ]
            _ -> error ("read nao suportado: " ++ f)

branch :: RelOp -> String -> String -> String -> String
branch o a b l = intercalate " " [mnemonic o, a ++ ",", b ++ ",", l]

mnemonic :: RelOp -> String
mnemonic REq = "beq"
mnemonic RNe = "bne"
mnemonic RLt = "blt" 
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
arith Divide = "div" 
arith Modulo = "rem" 

