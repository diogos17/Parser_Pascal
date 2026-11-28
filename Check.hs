module Check (checkProgram, SymTab, buildSymTab) where

import AST
import Control.Monad (unless, when)
import Control.Monad.Reader (ReaderT, runReaderT, ask)
import Control.Monad.Writer (Writer, execWriter, tell)

-- Tabela de simbolos: nome da variavel e o seu tipo
type SymTab = [(String, Type)]

-- O ReaderT da a tabela de simbolos a todas as funcoes;
-- o Writer acumula as mensagens de erro.
type CheckM = ReaderT SymTab (Writer [String])

buildSymTab :: [VarDecl] -> SymTab
buildSymTab vars = [(n, t) | VarDecl ns t <- vars, n <- ns]

-- Devolve a lista de erros (vazia se estiver tudo bem)
checkProgram :: Program -> [String]
checkProgram (Program _ vars body) = execWriter (runReaderT (mapM_ checkCmd body) tab)
  where tab = buildSymTab vars

-- ===== Auxiliares =====
err :: String -> CheckM ()
err msg = tell [msg]

showType :: Type -> String
showType TInt    = "integer"
showType TReal   = "real"
showType TString = "string"
showType TBool   = "boolean"

isNumeric :: Type -> Bool
isNumeric TInt  = True
isNumeric TReal = True
isNumeric _     = False

-- Um valor do tipo src pode ser guardado numa variavel do tipo dst?
assignable :: Type -> Type -> Bool
assignable TReal TInt = True            -- integer promove-se a real
assignable dst   src  = dst == src

-- Tipo declarado de uma variavel. Se nao existir, regista o erro e devolve Nothing.
-- (Nothing = "ja houve um erro aqui", evita erros em cascata)
varType :: String -> CheckM (Maybe Type)
varType v = do
  tab <- ask
  case lookup v tab of
    Just t  -> return (Just t)
    Nothing -> do
      err ("Variavel " ++ v ++ " nao declarada")
      return Nothing

-- ===== Comandos =====
checkCmd :: Cmd -> CheckM ()
checkCmd (Assign v e) = do
  mv <- varType v
  me <- typeOfNum e
  checkAssign v mv me
checkCmd (AssignBool v e) = do
  mv <- varType v
  me <- typeOfBoolRhs e
  checkAssign v mv me
checkCmd (Block cs)  = mapM_ checkCmd cs
checkCmd (If c t me) = checkBool c >> checkCmd t >> maybe (return ()) checkCmd me
checkCmd (While c b) = checkBool c >> checkCmd b
checkCmd (Write _ as) = mapM_ checkArg as
checkCmd (Read _ vs)  = mapM_ checkRead vs

checkAssign :: String -> Maybe Type -> Maybe Type -> CheckM ()
checkAssign v (Just tv) (Just te) =
  unless (assignable tv te) $
    err ("Nao se pode atribuir " ++ showType te ++ " a variavel " ++ v
         ++ " do tipo " ++ showType tv)
checkAssign _ _ _ = return ()

-- O write aceita qualquer tipo; so verifica que a expressao esta bem tipada
checkArg :: Arg -> CheckM ()
checkArg (ArgNum e)          = typeOfNum e >> return ()
checkArg (ArgBool (BoolVar v)) = varType v >> return ()   -- ambiguo (ver nota)
checkArg (ArgBool e)         = checkBool e

-- O read nao aceita booleanos
checkRead :: String -> CheckM ()
checkRead v = do
  mt <- varType v
  when (mt == Just TBool) $
    err ("O read nao aceita a variavel " ++ v ++ " (boolean)")

-- ===== Expressoes booleanas =====
-- Verifica que a expressao esta bem tipada E e booleana
checkBool :: BoolExpr -> CheckM ()
checkBool (Or l r)    = checkBool l >> checkBool r
checkBool (And l r)   = checkBool l >> checkBool r
checkBool (Not e)     = checkBool e
checkBool (BoolLit _) = return ()
checkBool (BoolVar v) = do
  mt <- varType v
  case mt of
    Just t | t /= TBool ->
      err ("Variavel " ++ v ++ " é " ++ showType t ++ ", esperado boolean")
    _ -> return ()
checkBool (Cmp op l r) = do
  ml <- typeOfNum l
  mr <- typeOfNum r
  case (ml, mr) of
    (Just tl, Just tr) ->
      unless (comparable op tl tr) $
        err ("Nao se pode comparar " ++ showType tl ++ " " ++ op ++ " " ++ showType tr)
    _ -> return ()

comparable :: String -> Type -> Type -> Bool
comparable op tl tr
  | op `elem` ["=", "<>"] = tl == tr || (isNumeric tl && isNumeric tr)
  | otherwise             = (isNumeric tl && isNumeric tr)
                            || (tl == TString && tr == TString)

-- Tipo do lado direito de um AssignBool.
-- NOTA: por causa do conflito do parser, "x := y" pode ter sido lido como
-- AssignBool x (BoolVar y) mesmo quando y nao e boolean. Nesse caso o tipo
-- de y e o tipo declarado, e e o checkAssign que compara com o de x.
typeOfBoolRhs :: BoolExpr -> CheckM (Maybe Type)
typeOfBoolRhs (BoolVar v) = varType v
typeOfBoolRhs e           = checkBool e >> return (Just TBool)

-- ===== Expressoes numericas =====
-- Devolve o tipo da expressao (Nothing se ja houve um erro)
typeOfNum :: NumExpr -> CheckM (Maybe Type)
typeOfNum (Var v)     = varType v
typeOfNum (Num _)     = return (Just TInt)
typeOfNum (NumReal _) = return (Just TReal)
typeOfNum (Str _)     = return (Just TString)
typeOfNum (Neg e) = do
  mt <- typeOfNum e
  case mt of
    Just t
      | isNumeric t -> return (Just t)
      | otherwise   -> do
          err ("O operador '-' nao se aplica a " ++ showType t)
          return Nothing
    Nothing -> return Nothing
typeOfNum (BinOp op l r) = do
  ml <- typeOfNum l
  mr <- typeOfNum r
  case (ml, mr) of
    (Just tl, Just tr) -> binOpType op tl tr
    _                  -> return Nothing

binOpType :: Op -> Type -> Type -> CheckM (Maybe Type)
binOpType op tl tr
  | op == Add, tl == TString, tr == TString          = return (Just TString)
  | op `elem` [Add, Sub, Mul], isNumeric tl, isNumeric tr = return (Just (arith tl tr))
  | op == Div, isNumeric tl, isNumeric tr            = return (Just TReal)
  | op `elem` [IntDiv, Mod], tl == TInt, tr == TInt  = return (Just TInt)
  | otherwise = do
      err ("O operador " ++ opSym op ++ " nao se aplica a "
           ++ showType tl ++ " e " ++ showType tr)
      return Nothing
  where
    arith TInt TInt = TInt
    arith _    _    = TReal

opSym :: Op -> String
opSym Add    = "+"
opSym Sub    = "-"
opSym Mul    = "*"
opSym Div    = "/"
opSym IntDiv = "div"
opSym Mod    = "mod"