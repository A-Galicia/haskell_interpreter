{- 

    Data definitions

 -}

 -- expression definitions
data ExprC
    = NumC Float
    | StrC String
    | IdC String
    | IfC ExprC ExprC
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





{- 

    Test Cases

 -}

main = do
    putStrLn "testing..."