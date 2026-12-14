module Main where

import qualified CfgTests
import qualified CodegenTests
import Control.Monad (unless)
import qualified HeaderTests
import qualified ParserTests
import qualified SemantTests
import System.Exit (exitFailure)
import Test.HUnit

main :: IO ()
main = do
  counts' <-
    runTestTT $
      TestList
        [ "parser" ~: ParserTests.tests,
          "semant" ~: SemantTests.tests,
          "cfg" ~: CfgTests.tests,
          "codegen" ~: CodegenTests.tests,
          "header" ~: HeaderTests.tests
        ]
  unless (errors counts' == 0 && failures counts' == 0) exitFailure
