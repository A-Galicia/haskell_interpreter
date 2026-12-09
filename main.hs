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
env = [(Bind "sym" (NumV 1.0))]

-- testAdd :: Test
-- testAdd = TestCase (assertEqual "for 2 + 3," (5 :: Int) (2 + 3))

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
        (NumC 1.0) (NumC 0.0)) topEnv)
        (NumV 0.0))
test6 = TestCase (assertEqual "LamC:"
    (interp (LamC [(IdC "x"), (IdC "y")] (NumC 4.0)) topEnv)
    (CloV [(IdC "x"), (IdC "y")] (NumC 4.0) topEnv))

tests :: Test
tests = TestList [
    TestLabel "test1" test1, 
    TestLabel "test2" test2,
    TestLabel "test3" test3,
    TestLabel "test4" test4,
    TestLabel "test5" test5,
    TestLabel "test6" test6
    ]

main :: IO ()
main = do
  counts <- runTestTT tests
  if failures counts > 0 || errors counts > 0
    then Exit.exitFailure
    else Exit.exitSuccess
