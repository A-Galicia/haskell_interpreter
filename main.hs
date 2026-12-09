module Main where
import Test.HUnit
import qualified System.Exit as Exit

testAdd :: Test
testAdd = TestCase (assertEqual "for 2 + 3," (5 :: Int) (2 + 3))

tests :: Test
tests = TestList [TestLabel "testAdd" testAdd]

main :: IO ()
main = do
  counts <- runTestTT tests
  if failures counts > 0 || errors counts > 0
    then Exit.exitFailure
    else Exit.exitSuccess
