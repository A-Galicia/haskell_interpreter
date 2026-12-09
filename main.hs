module Main where
import Test.HUnit
import qualified System.Exit as Exit
import Assignment8
  (
    ExprC(..),
    Value(..),
    Binding(..),
    Env,
    lookupId,
    interp,
    topEnv
  )

env :: Env
env = [(Bind "sym" (NumV 1.0)), (Bind "<=" (PrimV "<="))]

testAdd :: Test
testAdd = TestCase (assertEqual "for 2 + 3," (5 :: Int) (2 + 3))

test1 = TestCase (assertEqual "NumC:" (interp (NumC 4.0) topEnv) (NumV 4.0))
test2 = TestCase (assertEqual "StrC:" (interp (StrC "hello") topEnv) (StrV "hello"))
test3 = TestCase (assertEqual "IdC:" (interp (IdC "sym") env) (NumV 1.0))
test4 = TestCase (assertEqual "IfC (cond is true):" 
  (interp (IfC 
    (AppC (IdC "<=") [(NumC 4.0), (NumC 8.0)])
    (NumC 1.0) (NumC 0.0)) topEnv)
    (NumV 1.0))
test5 = TestCase (assertEqual "IfC (cond is false):" 
  (interp (IfC 
    (AppC (IdC "<=") [(NumC 4.0), (NumC 2.0)])
    (NumC 1.0) (NumC 0.0)) env)
    (NumV 0.0))
test6 = TestCase (assertEqual "LamC:"
  (interp (LamC [(IdC "x"), (IdC "y")] (NumC 4.0)) env)
  (CloV [(IdC "x"), (IdC "y")] (NumC 4.0) env))
test7 = TestCase (assertEqual "recursive pow:"
  (interp
    (AppC
      (LamC [IdC "pow"]
        (AppC (IdC "pow")
          [ IdC "pow", (NumC 5.0), (NumC 2.0)]))
      [LamC [IdC "self", IdC "base", IdC "exp"]
        (IfC
          (AppC (IdC "<=")
            [IdC "exp", NumC 0.0])
          (NumC 1.0)
          (AppC (IdC "*")
            [ IdC "base"
            , AppC (IdC "self")
                [ IdC "self", IdC "base", AppC (IdC "-")
                    [IdC "exp", NumC 1.0]
                ]
            ]))
        ])
    topEnv)
    (NumV 25.0))

tests :: Test
tests = TestList [testAdd, test1, test2, test3, test4, test5, test6, test7]

main :: IO ()
main = do
  counts <- runTestTT tests
  if failures counts > 0 || errors counts > 0
    then Exit.exitFailure
    else Exit.exitSuccess
