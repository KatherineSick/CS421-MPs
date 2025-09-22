module Lib where
import Data.HashMap.Strict as H (HashMap, empty, fromList, insert, lookup, union)


--- Data Types
--- ----------

--- ### Environments and Results

type Env  = H.HashMap String Val
type PEnv = H.HashMap String Stmt

type Result = (String, PEnv, Env)

--- ### Values

data Val = IntVal Int
         | BoolVal Bool
         | CloVal [String] Exp Env
         | ExnVal String
    deriving (Eq)

instance Show Val where
    show (IntVal i) = show i
    show (BoolVal i) = show i
    show (CloVal xs body env) = "<" ++ show xs   ++ ", "
                                    ++ show body ++ ", "
                                    ++ show env  ++ ">"
    show (ExnVal s) = "exn: " ++ s

--- ### Expressions

data Exp = IntExp Int
         | BoolExp Bool
         | FunExp [String] Exp
         | LetExp [(String,Exp)] Exp
         | AppExp Exp [Exp]
         | IfExp Exp Exp Exp
         | IntOpExp String Exp Exp
         | BoolOpExp String Exp Exp
         | CompOpExp String Exp Exp
         | VarExp String
    deriving (Show, Eq)

--- ### Statements

data Stmt = SetStmt String Exp
          | PrintStmt Exp
          | QuitStmt
          | IfStmt Exp Stmt Stmt
          | ProcedureStmt String [String] Stmt
          | CallStmt String [Exp]
          | SeqStmt [Stmt]
    deriving (Show, Eq)

--- Primitive Functions
--- -------------------

intOps :: H.HashMap String (Int -> Int -> Int)
intOps = H.fromList [ ("+", (+))
                    , ("-", (-))
                    , ("*", (*))
                    , ("/", (div))
                    ]

boolOps :: H.HashMap String (Bool -> Bool -> Bool)
boolOps = H.fromList [ ("and", (&&))
                     , ("or", (||))
                     ]

compOps :: H.HashMap String (Int -> Int -> Bool)
compOps = H.fromList [ ("<", (<))
                     , (">", (>))
                     , ("<=", (<=))
                     , (">=", (>=))
                     , ("/=", (/=))
                     , ("==", (==))
                     ]

--- Problems
--- ========

--- Lifting Functions
--- -----------------

liftIntOp :: (Int -> Int -> Int) -> Val -> Val -> Val
liftIntOp op (IntVal x) (IntVal y) = IntVal $ op x y
liftIntOp _ _ _ = ExnVal "Cannot lift"

liftBoolOp :: (Bool -> Bool -> Bool) -> Val -> Val -> Val
liftBoolOp op (BoolVal x) (BoolVal y) = BoolVal $ op x y
liftBoolOp _ _ _ = ExnVal "Cannot lift"

liftCompOp :: (Int -> Int -> Bool) -> Val -> Val -> Val
liftCompOp op (IntVal x) (IntVal y) = BoolVal $ op x y
liftCompOp _ _ _ = ExnVal "Cannot lift"

--- Eval
--- ----

eval :: Exp -> Env -> Val

--- ### Constants

eval (IntExp i)  _ = IntVal i
eval (BoolExp i) _ = BoolVal i

--- ### Variables

eval (VarExp s) env =  maybe (ExnVal "No match in env") id (H.lookup s env)

--- ### Arithmetic

eval (IntOpExp op e1 e2) env = 
    case H.lookup op intOps of
        Just f ->
            let temp1 = eval e1 env
                temp2 = eval e2 env
            in if op == "/" && temp2 == IntVal 0
            then ExnVal "Division by 0"
            else liftIntOp f temp1 temp2
        Nothing -> ExnVal "Cannot lift"


--- ### Boolean and Comparison Operators

eval (BoolOpExp op e1 e2) env = 
    case H.lookup op boolOps of
        Just f -> liftBoolOp f (eval e1 env) (eval e2 env)
        Nothing -> ExnVal "Cannot lift"

eval (CompOpExp op e1 e2) env = 
    case H.lookup op compOps of
        Just f -> liftCompOp f (eval e1 env) (eval e2 env)
        Nothing -> ExnVal "Cannot lift"

--- ### If Expressions

eval (IfExp e1 e2 e3) env =
    if (eval e1 env) == BoolVal True
        then eval e2 env
        else if (eval e1 env) == BoolVal False
            then eval e3 env
            else ExnVal "Condition is not a Bool"

--- ### Functions and Function Application

eval (FunExp params body) env = CloVal params body env

eval (AppExp e1 args) env =
    case eval e1 env of
        CloVal params body env2 ->
            let newEnv = H.union (H.fromList (zip params (map (`eval` env) args))) env2
            in eval body newEnv
        _ -> ExnVal "Apply to non-closure"

--- ### Let Expressions

eval (LetExp pairs body) env =
    let newVals = [(x, eval e env) | (x, e) <- pairs]
        newEnv  = H.union (H.fromList newVals) env
    in eval body newEnv

--- Statements
--- ----------

-- Statement Execution
-- -------------------

exec :: Stmt -> PEnv -> Env -> Result
exec (PrintStmt e) penv env = (val, penv, env)
    where val = show $ eval e env

--- ### Set Statements

exec (SetStmt var e) penv env =
    let temp = eval e env
        env2 = H.insert var temp env
    in ("", penv, env2)

--- ### Sequencing

exec (SeqStmt []) penv env = ("", penv, env)
exec (SeqStmt (x:xs)) penv env =
    let (x2, penv2, env2) = (exec x penv env)
        (x3, penv3, env3) = (exec (SeqStmt xs) penv2 env2)
    in (x2 ++ x3, penv3, env3)

--- ### If Statements

exec (IfStmt e1 s1 s2) penv env = 
    case eval e1 env of 
        BoolVal True -> exec s1 penv env
        BoolVal False -> exec s2 penv env
        _ -> ("exn: Condition is not a Bool", penv, env)

--- ### Procedure and Call Statements

exec p@(ProcedureStmt name args body) penv env = 
    let env2 = H.insert name p penv
    in ("", env2, env)

exec (CallStmt name args) penv env = 
    case H.lookup name penv of
        Just (ProcedureStmt name params body) ->
            let myvals = map (`eval` env) args
                env2  = H.union (H.fromList (zip params myvals)) env
            in exec body penv env2
        Nothing -> ("Procedure " ++ name ++ " undefined", penv, env)
