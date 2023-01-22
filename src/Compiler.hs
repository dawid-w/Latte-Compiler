module Compiler where

import           Control.Monad.Except
import           Control.Monad.State            ( MonadState(get, put)
                                                , StateT(runStateT)
                                                )
import           Data.List
import           Data.Map                      as Map
import           Env
import           GHC.RTS.Flags                  ( TraceFlags(user) )
import           Instructions
import           Latte.Abs
import           Numeric
import           Types


import           Distribution.ParseUtils        ( field )
import           Utils


type LLVMCode = String

type ArgsCode = String

type InitArgsCode = String

compileProgram :: Program -> IO (Either Error String)
compileProgram program = do
  result <- runStateT (runExceptT (compileTopDefs program)) initEnv
  case fst result of
    (Left  error) -> return $ Left error
    (Right code ) -> return $ Right (builtinFuncDeclarations ++ code)

compileTopDefs :: Program -> Compl LLVMCode
compileTopDefs (Program _ defs) = do
  addFuncDefinition defs
  code  <- compileFuncDefs defs
  state <- get
  return $ intercalate "\n" (sStrs state) ++ code

addFuncDefinition :: [TopDef] -> Compl ()
addFuncDefinition []           = return ()
addFuncDefinition (def : defs) = do
  addFunc def
  addFuncDefinition defs

compileFuncDefs :: [TopDef] -> Compl LLVMCode
compileFuncDefs []           = return ""
compileFuncDefs (def : defs) = do
  code1 <- compileFuncDef def
  code2 <- compileFuncDefs defs
  return (code1 ++ code2)

itemStr :: [StructItem] -> Compl String
itemStr [] = do
  return ""
itemStr [SItem _ atype (Ident name)] = do
  return $ show (getCType atype)
itemStr (item : items) = do
  r    <- itemStr [item]
  rest <- itemStr items
  return $ r ++ ",\n" ++ rest

compileFuncDef :: TopDef -> Compl LLVMCode
compileFuncDef (SDef __ (Ident name) items) = do
  itemsS <- itemStr items
  return ("%" ++ name ++ " = type {\n" ++ tab itemsS ++ "\n}\n")
compileFuncDef (FnDef _ retType (Ident name) args block) = do
  let ctype = getCType retType
  prevState                <- get
  (argsCode, initArgsCode) <- compileArgs args
  blockCode                <- compileBlock block
  newState                 <- get

  let allocs = commentCode (show name ++ "() allocs:") (tab $ intercalate "\n" (sAllocs newState))
  put newState { sPenv  = sPenv prevState
               , sVenv  = sVenv prevState
               , sStore = sStore prevState
               }
  return $ show $ DefineI ctype name argsCode (allocs ++ initArgsCode) blockCode

{- Compile function declaration arguments 
    Params:
      arguments
    Returns:
      arguments code
      arguments' initialization code
-}
compileArgs :: [Arg] -> Compl (ArgsCode, InitArgsCode)
compileArgs [] = do
  return ("", "")
compileArgs [Arg __ argType ident] = do
  reg      <- useNewReg
  initCode <- initVar (getCType argType) [NoInit __ ident]
  var      <- lastVar
  return
    ( show (getCType argType) ++ " " ++ show reg
    , initCode ++ show (SetV var (getCType argType) (RegV reg))
    )
compileArgs (arg : args) = do
  (argCode , initArgCode ) <- compileArgs [arg]
  (argsCode, initArgsCode) <- compileArgs args
  return (argCode ++ "," ++ argsCode, initArgCode ++ initArgsCode)

compileBlock :: Block -> Compl LLVMCode
compileBlock (Block __ stmts) = compileStmts stmts

{- Compile statements
    Params:
      statements
    Returns:
      llvm code
-}
compileStmts :: [Stmt] -> Compl LLVMCode
compileStmts []             = return ""
compileStmts (stmt : stmts) = do
  code1 <- compileStmt stmt
  code2 <- compileStmts stmts
  return (code1 ++ code2)

{- Compile statement
    Params:
      statement
    Returns:
      llvm code
-}
compileStmt :: Stmt -> Compl LLVMCode
compileStmt (Empty __               ) = return ""
compileStmt (BStmt _ (Block _ stmts)) = do
  state    <- get
  code     <- compileStmts stmts
  newState <- get
  put state { sStore    = sStore newState
            , sRegister = sRegister newState
            , sLabel    = sLabel newState
            , sStrs     = sStrs newState
            , sVar      = sVar newState
            , sAllocs   = sAllocs newState
            }
  return code
compileStmt (Decl __ varType        items) = initVar (getCType varType) items
compileStmt (Ass  __ (LVar p ident) expr ) = do
  (exprReg, exprCode, _) <- compileExpr expr
  (varType, var)         <- getVar ident
  return $ commentCode (identString ident ++ " = expr")
                       (exprCode ++ show (SetV var varType exprReg))
compileStmt (Ass __ (LSField p2 expr2 ident) expr) = do
  (exprReg , exprCode , CClass classIdent fields) <- compileExpr expr2
  (exprReg2, exprCode2, vtype                   ) <- compileExpr expr

  (CClass _ fields)                               <- getClass classIdent
  let (fieldType, fieldNum) = getFieldNum fields ident

  reg <- useNewReg
  return $ commentCode
    (identString classIdent ++ "." ++ identString ident ++ " = expr")
    (exprCode ++ exprCode2 ++ show
      (SetFieldI reg classIdent exprReg fieldNum exprReg2 fieldType)
    )
compileStmt (Incr __ ident) = compileStmt
  (Ass __
       (LVar __ ident)
       (EAdd __ (EVar __ (LVar __ ident)) (Plus __) (ELitInt __ 1))
  )
compileStmt (Decr __ ident) = compileStmt
  (Ass __
       (LVar __ ident)
       (EAdd __ (EVar __ (LVar __ ident)) (Minus __) (ELitInt __ 1))
  )
compileStmt (Ret __ expr) = do
  (val, code, exprType) <- compileExpr expr
  case val of
    (IntV exprVal) -> return (code ++ "ret i32 " ++ show exprVal ++ "\n")
    (RegV exprReg) -> return (code ++ show (RetI exprType (RegV exprReg)))
    (VarV v      ) -> return (code ++ show (RetI exprType (VarV v)))
    (BoolV boolVal) ->
      return (code ++ "ret i1 " ++ show (BoolV boolVal) ++ "\n")
    VoidV       -> return ""
    NullV ctype -> return $ "ret " ++ show ctype ++ " null\n"
compileStmt (VRet _                   ) = return (show $ RetDummyI CVoid)
compileStmt (Cond _ (ELitTrue  _) stmt) = compileStmt stmt
compileStmt (Cond _ (ELitFalse _) stmt) = return ""
compileStmt (Cond __ expr stmt) =
  compileStmt (CondElse __ expr stmt (Empty __))
compileStmt (CondElse _ (ELitTrue  _) stmt1 stmt2) = compileStmt stmt1
compileStmt (CondElse _ (ELitFalse _) stmt1 stmt2) = compileStmt stmt2
compileStmt (CondElse _ expr          stmt1 stmt2) = do
  (exprReg, exprCode, exprType) <- compileExpr expr
  stmt1Res                      <- compileStmt stmt1
  stmt2Res                      <- compileStmt stmt2
  labTrue                       <- useLabel
  labFalse                      <- useLabel
  labEnd                        <- useLabel
  return
    (exprCode ++ show
      (IfElseI exprReg labTrue labFalse labEnd (tab stmt1Res) (tab stmt2Res))
    )
compileStmt (While __ expr stmt) = do
  (exprReg, exprCode, exprType) <- compileExpr expr
  stmtRes                       <- compileStmt stmt
  labCheck                      <- useLabel
  labTrue                       <- useLabel
  labEnd                        <- useLabel
  return (show (WhileI exprReg exprCode labCheck labTrue labEnd (tab stmtRes)))
compileStmt (SExp __ expr) = do
  (_, code, _) <- compileExpr expr
  return code

allocObj :: Ident -> Ident -> Compl LLVMCode
allocObj classIdent varIdent = do
  classType <- getClass classIdent
  newVar    <- addVar classType varIdent
  varIdent  <- genVarIdent
  return $ show (AddClassI varIdent newVar classType)

{- Initialize new variable
    Params:
      variable type
      item to initialize with 
    Returns:
      llvm code
-}
initVar :: CType -> [Item] -> Compl LLVMCode
initVar varType [] = return ""
initVar CStr ((NoInit p i) : is) = initVar CStr (Init p i (EString p "") : is)
initVar CInt ((NoInit p i) : is) = initVar CInt (Init p i (ELitInt p 0) : is)
initVar CBool ((NoInit p i) : is) = initVar CBool (Init p i (ELitFalse p) : is)
initVar (CClass classIdent _) ((NoInit __ ident) : items) = do
  classType <- getClass classIdent
  newVar    <- addVar classType ident
  varCode   <- initVar classType items

  let (CClass (Ident name) _) = classType
  addAlloc $ show newVar ++ " = alloca %" ++ name ++ "*\n"
  return (show (AddNullI newVar classType) ++ varCode)
initVar varType ((NoInit __ ident) : items) = do
  newVar  <- addVar varType ident
  varCode <- initVar varType items
  let declC = show (AddV newVar varType)
  addAlloc declC
  case varType of
    CStr -> return varCode
    _    -> return (show (InitI newVar varType) ++ "\n" ++ varCode)
initVar (CClass classIdent _) ((Init __ ident expr) : items) = do
  (exprReg, exprCode, _) <- compileExpr expr
  classType              <- getClass classIdent

  newVar                 <- addVar classType ident
  varCode                <- initVar classType items

  let declC = commentCode (identString ident ++ " declaration")
        $ show (AddNullI newVar classType)
  let initC =
        commentCode (identString ident ++ " initialization") $ exprCode ++ show
          (SetV newVar classType exprReg)

  let (CClass (Ident name) _) = classType
  addAlloc $ show newVar ++ " = alloca %" ++ name ++ "*\n"

  return (declC ++ initC ++ varCode)
initVar varType ((Init __ ident expr) : items) = do
  (exprReg, exprCode, _) <- compileExpr expr
  newVar                 <- addVar varType ident

  varsCode               <- initVar varType items

  let declC = commentCode (identString ident ++ " declaration")
        $ show (AddV newVar varType)
  let initC = exprCode ++ show (SetV newVar varType exprReg) ++ "\n"
  addAlloc declC
  case varType of
    CStr -> return
      (commentCode (identString ident ++ " initialization") initC ++ varsCode)
    _ -> return
      (  commentCode (identString ident ++ " initialization")
                     (show (InitI newVar varType) ++ initC)
      ++ varsCode
      )

------------------------------------------- Expressions ---------------------------------------------

type ExprResult = (Val, LLVMCode, CType)

{- Complie expresion
    Params:
      expresion
    Returns:
      expresion value
      llvm code
      expresion type
-}

compileExpr :: Expr -> Compl ExprResult
compileExpr (ENull __ ident) = do
  (ctype, fields) <- getProc ident
  return (NullV ctype, "", ctype)
compileExpr (EStruct __ ident) = do
  (ctype, fields) <- getProc ident
  let (CClass (Ident name) fields) = ctype

  Reg r1   <- useNewReg
  code     <- allocObj ident (Ident (show r1))

  (_, var) <- getVar (Ident (show r1))
  res      <- useNewReg

  let code2 = show $ GetV (VarV var) ctype res

  initCode <- initStructFields (Ident (show r1)) fields
  return (RegV res, code ++ code2 ++ initCode, CClass (Ident name) fields)
compileExpr (EAdd __ e1 (Plus  __Op) e2) = compileBinExpr e1 AddOp e2
compileExpr (EAdd __ e1 (Minus __Op) e2) = compileBinExpr e1 SubOp e2
compileExpr (EMul __ e1 (Times __Op) e2) = compileBinExpr e1 MulOp e2
compileExpr (EMul __ e1 (Div   __Op) e2) = compileBinExpr e1 DivOp e2
compileExpr (EMul __ e1 (Mod   __Op) e2) = compileBinExpr e1 ModOp e2
compileExpr (ERel __ e1 op           e2) = compileCmpExpr e1 e2 op
compileExpr (ELitTrue __               ) = do
  reg <- useNewReg
  return (RegV reg, show reg ++ " = " ++ "or i1 1,1" ++ "\n", CBool)
compileExpr (ELitFalse __) = do
  reg <- useNewReg
  return (RegV reg, show reg ++ " = " ++ "or i1 0,0" ++ "\n", CBool)
compileExpr (ELitInt __ num) = do
  reg <- useNewReg
  return (RegV reg, show reg ++ " = or i32 0," ++ show num ++ "\n", CInt)
compileExpr (EVar __ (LVar p2 ident)) = do
  (vtype, var) <- getVar ident
  reg          <- useNewReg
  return (RegV reg, show (GetV (VarV var) vtype reg), vtype)

compileExpr (EVar __ (LSField p2 (EVar _ (LVar _ objIdent)) fieldIdent)) = do
  let objExpr = EVar __ (LVar __ objIdent)
  (exprResult, code, _) <- compileExpr objExpr
  (ctype, var)          <- getVar objIdent
  let (CClass (Ident name) fields) = ctype
  state <- get
  let (ctype, fieldNum) = getFieldNum fields fieldIdent

  reg <- useNewReg
  let fieldCode = show $ GetStructFieldI reg name exprResult fieldNum

  reg2 <- useNewReg
  let accesCode = show $ GetV (RegV reg) ctype reg2

  return (RegV reg2, code ++ fieldCode ++ accesCode, ctype)
compileExpr (EVar _ (LSField _ obj fieldIdent)) = do
  (result1, code1, CClass classIdent _) <- compileExpr obj
  (CClass (Ident name) fields)          <- getClass classIdent

  let (ctype, fieldNum) = getFieldNum fields fieldIdent

  reg <- useNewReg
  let fieldCode = show $ GetStructFieldI reg name result1 fieldNum

  reg2 <- useNewReg
  let accesCode = show $ GetV (RegV reg) ctype reg2

  return (RegV reg2, code1 ++ fieldCode ++ accesCode, ctype)
compileExpr (EApp __ (Ident name) exprs) = do
  (argStr , compileStr) <- compileArgsExpr exprs
  (retType, argsTypes ) <- getProc $ Ident name
  reg                   <- useNewReg
  return
    ( RegV reg
    , commentCode ("Call " ++ name ++ "()") $ compileStr ++ show
      (CallI reg retType name argStr)
    , retType
    )
compileExpr (EString __ str) = do
  reg <- useNewReg
  let (Reg num) = reg
  let len       = length str + 1
  let asignCode = show (CastStrI reg len num)
  addString $ show (ConstI num len str)
  return (RegV reg, asignCode, CStr)
compileExpr (Neg __ expr) =
  compileExpr (EAdd __ (ELitInt __ 0) (Minus __) expr)
compileExpr (EAnd _ e1 e2) = compileAndOr e1 LAnd e2
compileExpr (EOr  _ e1 e2) = compileAndOr e1 LOr e2
compileExpr (Not _ expr  ) = do
  (exprResult, code, ctype) <- compileExpr expr
  case exprResult of
    BoolV v       -> return (BoolV (not v), code, CBool)
    RegV  exprReg -> do
      reg <- useNewReg
      return
        ( RegV reg
        , code ++ show (BoolI reg XorOp (IntV 1) (RegV exprReg))
        , CBool
        )
    other -> return (other, code, CBool)

{- initialize object.fields with default values
    Params:
      object's ident
      object's fields
    Returns:
      initialization string
-}
initStructFields :: Ident -> [(CType, Ident)] -> Compl String
initStructFields objIdent [] = return ""
initStructFields objIdent ((fieldType, fieldIdent) : fields) = do
  let lvalue = LSField __ (EVar __ (LVar __ objIdent)) fieldIdent
  results <- initStructFields objIdent fields
  result  <- initStructField fieldType lvalue
  return $ result ++ results

{- initialize object.field with default value
    Params:
      field's type
      lvalue (obj.field)
    Returns:
      initialization string
-}
initStructField :: CType -> LValue -> Compl String
initStructField CInt  lv = compileStmt (Ass __ lv (ELitInt __ 0))
initStructField CBool lv = compileStmt (Ass __ lv (ELitFalse __))
initStructField (CClass classI _) lv =
  compileStmt (Ass __ lv (ENull __ classI))
initStructField CStr       lv = compileStmt (Ass __ lv (EString __ ""))
initStructField CVoid      lv = return ""
initStructField (CFun _ _) lv = return ""

{- compile arguments of EApp
    Params:
      arguments' expressions
    Returns:
      arguments' string
      code
-}
compileArgsExpr :: [Expr] -> Compl (String, LLVMCode)
compileArgsExpr []     = return ("", "")
compileArgsExpr [expr] = do
  (exprRes, exprCode, ctype) <- compileExpr expr
  return (show ctype ++ " " ++ show exprRes, exprCode)
compileArgsExpr (expr : exprs) = do
  (exprRes, exprCode, ctype) <- compileExpr expr
  (argStr, argsCode)         <- compileArgsExpr exprs
  return
    (show ctype ++ " " ++ show exprRes ++ "," ++ argStr, exprCode ++ argsCode)

{- compile binary expression
    Params:
      expression1
      expression2
      comparision operator
-}
compileBinExpr :: Expr -> ArtOp -> Expr -> Compl ExprResult
compileBinExpr e1 operator e2 = do

  state            <- get
  (_, _, exprType) <- compileExpr e1
  put state

  case exprType of
    CStr -> do
      (result, code, _) <- compileExpr $ EApp __ (Ident "concat") [e1, e2]
      return (result, code, CStr)
    _ -> do
      (result1, code1, type1) <- compileExpr e1
      (result2, code2, type2) <- compileExpr e2
      resultRegister          <- useNewReg
      let instruction = show (ArtI resultRegister operator result1 result2)
      return (RegV resultRegister, code1 ++ code2 ++ instruction, type1)

{- compile comparision expresion
    Params:
      expression1 - compared expresion
      expression2 - compared expresion
 -}
compileCmpExpr :: Expr -> Expr -> RelOp -> Compl ExprResult
compileCmpExpr e1 e2 operator = do
  (result1, code1, type1) <- compileExpr e1
  (result2, code2, _    ) <- compileExpr e2
  resultRegister          <- useNewReg
  return
    ( RegV resultRegister
    , code1 ++ code2 ++ show
      (CompareI resultRegister operator type1 result1 result2)
    , CBool
    )

{- compile and/or expresion
    Params:
      Operator string
      expression1
      expression2
-}
compileAndOr :: Expr -> LogicalOperator -> Expr -> Compl ExprResult
compileAndOr e1 operator e2 = do
  ident          <- genVarIdent
  initVarCode    <- initVar CBool [Init __ ident (ELitTrue __)]
  setVarToE1Code <- compileStmt (Ass __ (LVar __ ident) e1)
  setVarToE2Code <- compileStmt
    (if operator == LOr
      then Cond __
                (Not __ (EVar __ (LVar __ ident)))
                (Ass __ (LVar __ ident) e2)
      else Cond __ (EVar __ (LVar __ ident)) (Ass __ (LVar __ ident) e2)
    )
  (v, code, _) <- compileExpr (EVar __ (LVar __ ident))
  return (v, initVarCode ++ setVarToE1Code ++ setVarToE2Code ++ code, CBool)
