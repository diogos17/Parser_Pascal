module MIPS (genMips) where

import Data.List (intercalate, nub,partition)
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

fregPool :: [String]
fregPool = map (\i -> "$f" ++ show i) ([2, 4, 6, 8, 10] ++ [14, 16 .. 30 :: Int])

type RegMap = [(String, String)]

namesOf :: Instr -> [String]
namesOf (MOVE d s) = [d, s]
namesOf (MOVEI d _) = [d]
namesOf (MOVES d _) = [d]
namesOf (MOVER d _) = [d]
namesOf (OP _ d a b) = [d, a, b]
namesOf (COND a _ b _ _) = [a, b]
namesOf (WRITE _ t) = [t]
namesOf (READ _ t) = [t]
namesOf _ = []

buildRegMap :: [Instr] -> RegMap
buildRegMap code
  | length is > length regPool =
      error ("Registos inteiros insuficientes: " ++ show (length is))
  | length rs > length fregPool =
      error ("Registos reais insuficientes: " ++ show (length rs))
  | otherwise = zip is regPool ++ zip rs fregPool
  where
    names = nub (concatMap namesOf code)
    (rs, is) = partition isRealName names

reg :: RegMap -> String -> String
reg m n = case lookup n m of
  Just r -> r
  Nothing -> error ("nome sem registo: " ++ n)

strTable :: [Instr] -> [(String, String)]
strTable code =
  zip (nub [s | MOVES _ s <- code]) ["str" ++ show i | i <- [0 :: Int ..]]

realTable :: [Instr] -> [(Double, String)]
realTable code =
  zip (nub [v | MOVER _ v <- code]) ["flt" ++ show i | i <- [0 :: Int ..]]

-- ===== Geracao =====

genMips :: [Instr] -> String
genMips code = unlines (dataSec ++ header ++ body ++ footer ++ runtime)
  where
    rm = buildRegMap code
    st = strTable code
    rt = realTable code
    r = reg rm
    ins s = "    " ++ s

    dataSec =
      ".data"
        : [l ++ ": .asciiz " ++ show s | (s, l) <- st]
        ++ (if null rt then [] else ".align 3" : [l ++ ": .double " ++ show v | (v, l) <- rt])
        ++ [ "str_true: .asciiz \"TRUE\"",
             "str_false: .asciiz \"FALSE\"",
             "buf: .space 256"
           ]
    header = [".text", ".globl main", "main:"]
    body = gen code
    footer = ["    li $v0, 10", "    syscall"]
    runtime =
      [ "write_bool:",
        "    la $a0, str_false",
        "    beqz $a1, wb_end",
        "    la $a0, str_true",
        "wb_end:",
        "    li $v0, 4",
        "    syscall",
        "    jr $ra"
      ]
    asReal :: String -> String -> ([String], String)
    asReal n sc
      | isRealName n = ([], r n)
      | otherwise =
          ( [ins ("mtc1 " ++ r n ++ ", " ++ sc), ins ("cvt.d.w " ++ sc ++ ", " ++ sc)],
            sc
          )

    nextLabel (LABEL l : _) = Just l
    nextLabel _ = Nothing

    gen :: [Instr] -> [String]
    gen [] = []
    gen (COND a o b lt lf : rest) = condCode a o b lt lf (nextLabel rest) ++ gen rest
    gen (i : rest) = single i ++ gen rest

    condCode a o b lt lf nxt
      | isRealName a || isRealName b = ca ++ cb ++ [ins cmp] ++ realTail
      | nxt == Just lt = [ins (branch (negRel o) (r a) (r b) lf)]
      | nxt == Just lf = [ins (branch o (r a) (r b) lt)]
      | otherwise = [ins (branch o (r a) (r b) lt), ins ("j " ++ lf)]
      where
        (ca, xa) = asReal a "$f0"
        (cb, xb) = asReal b "$f12"
        (cmp, flag) = case o of
          REq -> ("c.eq.d " ++ xa ++ ", " ++ xb, True)
          RNe -> ("c.eq.d " ++ xa ++ ", " ++ xb, False)
          RLt -> ("c.lt.d " ++ xa ++ ", " ++ xb, True)
          RLe -> ("c.le.d " ++ xa ++ ", " ++ xb, True)
          RGt -> ("c.lt.d " ++ xb ++ ", " ++ xa, True)
          RGe -> ("c.le.d " ++ xb ++ ", " ++ xa, True)
        bt = if flag then "bc1t" else "bc1f"
        bn = if flag then "bc1f" else "bc1t"
        realTail
          | nxt == Just lt = [ins (bn ++ " " ++ lf)]
          | nxt == Just lf = [ins (bt ++ " " ++ lt)]
          | otherwise = [ins (bt ++ " " ++ lt), ins ("j " ++ lf)]

    single :: Instr -> [String]
    single (MOVE d s)
      | isRealName d && isRealName s = [ins ("mov.d " ++ r d ++ ", " ++ r s)]
      | isRealName d = [ins ("mtc1 " ++ r s ++ ", " ++ r d), ins ("cvt.d.w " ++ r d ++ ", " ++ r d)]
      | isRealName s = [ins ("trunc.w.d $f0, " ++ r s), ins ("mfc1 " ++ r d ++ ", $f0")]
      | otherwise = [ins ("move " ++ r d ++ ", " ++ r s)]
    single (MOVEI d n)
      | isRealName d =
          [ ins ("li $v1, " ++ show n),
            ins ("mtc1 $v1, " ++ r d),
            ins ("cvt.d.w " ++ r d ++ ", " ++ r d)
          ]
      | otherwise = [ins ("li " ++ r d ++ ", " ++ show n)]
    single (MOVES d s) = case lookup s st of
      Just l -> [ins ("la " ++ r d ++ ", " ++ l)]
      Nothing -> error "string sem etiqueta"
    single (MOVER d v) = case lookup v rt of
      Just l -> [ins ("l.d " ++ r d ++ ", " ++ l)]
      Nothing -> error "real sem etiqueta"
    single (OP o d a b)
      | o == FDivide || isRealName a || isRealName b =
          let (ca, xa) = asReal a "$f0"
              (cb, xb) = asReal b "$f12"
           in ca ++ cb ++ [ins (fop o ++ " " ++ intercalate ", " [r d, xa, xb])]
      | isRealName d =
          [ ins (arith o ++ " " ++ intercalate ", " ["$v1", r a, r b]),
            ins ("mtc1 $v1, " ++ r d),
            ins ("cvt.d.w " ++ r d ++ ", " ++ r d)
          ]
      | otherwise = [ins (arith o ++ " " ++ intercalate ", " [r d, r a, r b])]
    single (LABEL l) = [l ++ ":"]
    single (JUMP l) = [ins ("j " ++ l)]
    single (COND {}) = []
    single (WRITE f t) = case f of
      "write_int" -> [ins ("move $a0, " ++ r t), ins "li $v0, 1", ins "syscall"]
      "write_str" -> [ins ("move $a0, " ++ r t), ins "li $v0, 4", ins "syscall"]
      "write_bool" -> [ins ("move $a1, " ++ r t), ins "jal write_bool"]
      "write_real" ->
        let (c, x) = asReal t "$f12"
         in c ++ [ins ("mov.d $f12, " ++ x) | x /= "$f12"] ++ [ins "li $v0, 3", ins "syscall"]
      _ -> error ("write nao suportado: " ++ f)
    single (READ f t) = case f of
      "read_int" ->
        [ins "li $v0, 5", ins "syscall", ins ("move " ++ r t ++ ", $v0")]
      "read_real" ->
        [ins "li $v0, 7", ins "syscall", ins ("mov.d " ++ r t ++ ", $f0")]
      "read_str" ->
        [ ins ("la " ++ r t ++ ", buf"),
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
arith FDivide = "div"
arith Modulo = "rem"

fop :: TacOp -> String
fop Plus = "add.d"
fop Minus = "sub.d"
fop Times = "mul.d"
fop Divide = "div.d"
fop FDivide = "div.d"
fop Modulo = error "mod nao se aplica a reais"