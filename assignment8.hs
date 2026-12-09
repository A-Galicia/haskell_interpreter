module Assignment8 
    (
        ExprC(..),
        Value(..),
        Binding(..),
        Env,
        lookupId,
        interp,
        topEnv
        ) where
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
lookupId _ [] = error "DRMG: unbound variable"
lookupId id (Bind name val : next) = if name == id then val else lookupId id next

interpIf :: Value -> ExprC -> ExprC -> Env -> Value
interpIf cond tru fals env = case cond of
    BoolV True -> interp tru env
    BoolV False -> interp fals env
    _ -> error "DRMG: if test must be a boolean"

interp :: ExprC -> Env -> Value
interp expr env = case expr of
        NumC n -> NumV n
        StrC s -> StrV s
        IdC id -> lookupId id env
        IfC cond tru fals -> interpIf (interp cond env) tru fals env
        LamC params body -> CloV params body env
        AppC fun args ->
            let funVal  = interp fun env
                argVals = map (\a -> interp a env) args
            in case funVal of
                CloV params body cenv
                    | length params == length argVals ->
                        interp body (zipWith binder params argVals ++ cenv)
                    | otherwise -> error "DRMG: wrong number of arguments"
                PrimV name -> applyPrim name argVals
                _ -> error "DRMG: cannot apply a non-function"

-- Bind params and values by taking the string out of the IdC
binder :: ExprC -> Value -> Binding
binder param val = case param of
        IdC id -> Bind id val
        _ -> error "DRMG: Not a bindable parameter"

{-

    Primitives

 -}

-- applyPrim : performs the built-in operation with the given name
applyPrim :: String -> [Value] -> Value
applyPrim "+"  [NumV a, NumV b] = NumV (a + b)
applyPrim "-"  [NumV a, NumV b] = NumV (a - b)
applyPrim "*"  [NumV a, NumV b] = NumV (a * b)
applyPrim "/"  [NumV _, NumV 0] = error "DRMG: division by zero"
applyPrim "/"  [NumV a, NumV b] = NumV (a / b)
applyPrim "<=" [NumV a, NumV b] = BoolV (a <= b)
applyPrim "strlen" [StrV s] = NumV (fromIntegral (length s))
applyPrim "substring" [StrV s, NumV start, NumV stop]
    | i < 0 || j > length s || i > j = error "DRMG: substring indices out of range"
    | otherwise = StrV (take (j - i) (drop i s))
    where
        i = round start
        j = round stop
applyPrim "equal?" [a, b] = BoolV (valuesEqual a b)
applyPrim name _ = error ("DRMG: bad arguments to " ++ name)

-- valuesEqual : true for equal numbers, strings, or booleans; false otherwise
valuesEqual :: Value -> Value -> Bool
valuesEqual (NumV a) (NumV b) = a == b
valuesEqual (StrV a) (StrV b) = a == b
valuesEqual (BoolV a) (BoolV b) = a == b
valuesEqual _ _ = False

-- topEnv : the built-in names every program starts with
topEnv :: Env
topEnv =
    [ Bind "+" (PrimV "+")
    , Bind "-" (PrimV "-")
    , Bind "*" (PrimV "*")
    , Bind "/" (PrimV "/")
    , Bind "<=" (PrimV "<=")
    , Bind "strlen" (PrimV "strlen")
    , Bind "substring" (PrimV "substring")
    , Bind "equal?" (PrimV "equal?")
    , Bind "true" (BoolV True)
    , Bind "false" (BoolV False)
    ]


{- 

    Test Cases

 -}

main = do
    putStrLn "testing..."
