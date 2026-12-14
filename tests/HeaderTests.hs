module HeaderTests (tests) where

import Ast
import Test.HUnit

tests :: Test
tests =
  TestList
    [ "prototype"
        ~: genHeader (Program [FunctionDecl Int "add" [(Int, "a"), (Int, "b")] Nothing])
        ~?= "int add(int a, int b);\n",
      -- bodies and initial values shouldn't end up in the header
      "definitions"
        ~: genHeader
          ( Program
              [ VariableDecl Float "pi" (Just (FloatLiteral 3.14)),
                FunctionDecl (Pointer Char) "name" [] (Just (BlockStmt [ReturnStmt (Just (StringLiteral "cluck"))]))
              ]
          )
        ~?= "float pi;\n\nchar* name();\n"
    ]
