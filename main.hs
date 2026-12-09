module Main where
import Test.HUnit
import Control.Exception
import Test.Hspec.Expectations
import qualified System.Exit as Exit
import Assignment8
  (
    ExprC(..),
    Value(..),
    Binding(..),
    Env,
    lookupId,
    interp,
    paramName,
    topEnv
  )

env :: Env
env = [(Bind "sym" (NumV 1.0))]

test1 = TestCase (assertEqual "NumC:" (interp (NumC 4.0) topEnv) (NumV 4.0))
test2 = TestCase (assertEqual "StrC:" (interp (StrC "hello") topEnv) (StrV "hello"))
test3 = TestCase (assertEqual "IdC:" (interp (IdC "sym") env) (NumV 1.0))

test4 = TestCase 
    (assertEqual "IfC (cond is true):" 
        (interp (IfC 
            (AppC (IdC "<=") [(NumC 4.0), (NumC 8.0)])
            (NumC 1.0) (NumC 0.0)) topEnv)
        (NumV 1.0))

test5 = TestCase 
    (assertEqual "IfC (cond is false):" 
        (interp (IfC 
            (AppC (IdC "<=") [(NumC 4.0), (NumC 2.0)])
            (NumC 1.0) (NumC 0.0)) topEnv)
        (NumV 0.0))

test6 = TestCase 
    (assertEqual "Basic LamC:"
        (interp (LamC [(IdC "x"), (IdC "y")] (NumC 4.0)) topEnv)
        (CloV [(IdC "x"), (IdC "y")] (NumC 4.0) topEnv))

test7 = TestCase 
    (assertEqual "AppC:"
        (interp 
            (AppC 
                (LamC [(IdC "x"), (IdC "y")] 
                    (AppC (IdC "+") [(IdC "x"), (IdC "y")]))
                [(NumC 3.8), (NumC (-2.0))])
            topEnv)
        (NumV 1.8))

test8 = TestCase $ 
    evaluate (interp (AppC (NumC 5.0) [(NumC 2.5)]) topEnv) `shouldThrow` errorCall "DRMG: cannot apply a non-function"

test9 = TestCase $ 
    evaluate (interp (AppC (LamC [(IdC "x"), (IdC "y")] (AppC (IdC "+") [(IdC "x"), (IdC "y")])) [(NumC (-2.0))]) topEnv) 
    `shouldThrow` errorCall "DRMG: wrong number of arguments"

test10 = TestCase $ 
    evaluate (interp (IfC (StrC "cond") (NumC 1.0) (NumC 0.0)) topEnv)
    `shouldThrow` errorCall "DRMG: if test must be a boolean"

test11 = TestCase $ 
    evaluate (paramName (StrC "not an IdC"))
    `shouldThrow` errorCall "DRMG: function parameter must be an identifier"

test12 = TestCase (assertEqual "paramName:" (paramName (IdC "symbol")) "symbol")

test0 = TestCase (assertEqual "recursive pow:"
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
tests = TestList [
    TestLabel "test1" test1, 
    TestLabel "test2" test2,
    TestLabel "test3" test3,
    TestLabel "test4" test4,
    TestLabel "test5" test5,
    TestLabel "test6" test6,
    TestLabel "test7" test7,
    TestLabel "test8" test8,
    TestLabel "test9" test9,
    TestLabel "test10" test10,
    TestLabel "test11" test11,
    TestLabel "test12" test12,
    TestLabel "test0" test0
    ]

main :: IO ()
main = do
  counts <- runTestTT tests
  if failures counts > 0 || errors counts > 0
    then Exit.exitFailure
    else Exit.exitSuccess
