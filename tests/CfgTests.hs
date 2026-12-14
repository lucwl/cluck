module CfgTests (tests) where

import Ast
import Cfg
import Test.HUnit

-- true if every path through the statements returns
returns :: [Stmt] -> Bool
returns = validate . genCFG

tests :: Test
tests =
  TestList
    [ "empty body" ~: returns [] ~?= False,
      "single return" ~: returns [ExprStmt (var "x"), ret] ~?= True,
      "if without else" ~: returns [IfStmt cond ret Nothing] ~?= False,
      "both branches return" ~: returns [IfStmt cond ret (Just ret)] ~?= True,
      "one branch returns" ~: returns [IfStmt cond ret (Just (ExprStmt (var "x")))] ~?= False,
      "return after if" ~: returns [IfStmt cond (ExprStmt (var "x")) Nothing, ret] ~?= True,
      "nested blocks" ~: returns [BlockStmt [BlockStmt [ret]]] ~?= True,
      -- loops might not run so a return inside one doesn't count
      "return in loop" ~: returns [WhileStmt cond ret] ~?= False
    ]
  where
    cond = var "b"
    ret = ReturnStmt (Just (IntLiteral 0))
    var = VariableExpr
