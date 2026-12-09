{- 

    Data definitions

 -}

 -- expression definitions
data ExprC
    = NumC Float
    | StrC String
    | IdC String
    | IfC ExprC ExprC ExprC
    | LamC [ExprC] ExprC
    | AppC ExprC [ExprC]
    deriving (Show, Eq)

-- value definitions
data Value
    = NumV Float
    | StrV String
    | BoolV Bool
    | PrimV String
    | CloV [ExprC] ExprC Env
    deriving (Show, Eq)

-- environment definitions
data Binding = Bind String Value
    deriving (Show, Eq)

type Env = [Binding] -- list of bindings


{- 

    Interpreter

 -}

lookupId :: String -> Env -> Value
lookupId id [] = error "id: unbound variable"
lookupId id env = case binding of
    Bind name val -> if name == id then val else lookupId id next
    where
        binding :: Binding
        next :: Env
        binding = head env
        next = tail env

interpIf :: Value -> ExprC -> ExprC -> Env -> Value
interpIf cond tru fals env = case cond of
    BoolV True -> interp tru env
    BoolV False -> interp fals env
    _ -> error "cond: was not of type BoolV"

interp :: ExprC -> Env -> Value
interp expr env = case expr of
        NumC n -> NumV n
        StrC s -> StrV s
        IdC id -> lookupId id env
        IfC cond tru fals -> interpIf (interp cond env) tru fals env
        LamC params body -> NumV 0
        AppC fun params -> NumV 0

{- 

    Test Cases

 -}

main = do
    putStrLn "testing..."
