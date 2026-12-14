module ParserTests (tests) where

import Ast
import Data.Text (Text, unpack)
import Parser (pExpr, pIdent, pProgram, pStmt, pType)
import Test.HUnit
import Text.Megaparsec (parseMaybe)

-- check that an expression parses to the expected AST
expr :: Text -> Expr -> Test
expr src e = unpack src ~: parseMaybe pExpr src ~?= Just e

stmt :: Text -> Stmt -> Test
stmt src s = unpack src ~: parseMaybe pStmt src ~?= Just s

tests :: Test
tests =
  TestList
    [ "identifiers" ~: do
        parseMaybe pIdent "foo" @?= Just "foo"
        parseMaybe pIdent "stack_p2" @?= Just "stack_p2"
        -- keywords are fine as long as they're only part of the name
        parseMaybe pIdent "format" @?= Just "format",
      "keywords" ~: do
        parseMaybe pIdent "while" @?= Nothing
        parseMaybe pIdent "return" @?= Nothing,
      "leading digit" ~: parseMaybe pIdent "1abc" ~?= Nothing,
      "types" ~: do
        parseMaybe pType "int" @?= Just Int
        parseMaybe pType "bool" @?= Just Bool
        parseMaybe pType "float**" @?= Just (Pointer (Pointer Float))
        parseMaybe pType "char *" @?= Just (Pointer Char),
      "literals" ~: do
        parseMaybe pExpr "42" @?= Just (IntLiteral 42)
        parseMaybe pExpr "3.14" @?= Just (FloatLiteral 3.14)
        parseMaybe pExpr "'\\n'" @?= Just (CharLiteral '\n')
        parseMaybe pExpr "\"hello\"" @?= Just (StringLiteral "hello")
        parseMaybe pExpr "false" @?= Just (BoolLiteral False)
        parseMaybe pExpr "NULL" @?= Just Null,
      -- precedence and associativity
      expr "1 + 2 * 3" (BinaryOp Add (int 1) (BinaryOp Mul (int 2) (int 3))),
      expr "(1 + 2) * 3" (BinaryOp Mul (BinaryOp Add (int 1) (int 2)) (int 3)),
      expr "1 - 2 - 3" (BinaryOp Sub (BinaryOp Sub (int 1) (int 2)) (int 3)),
      expr "a < b && b <= c" (BinaryOp And (BinaryOp Lt (var "a") (var "b")) (BinaryOp LtOrEqTo (var "b") (var "c"))),
      expr "a + 1 == b" (BinaryOp EqTo (BinaryOp Add (var "a") (int 1)) (var "b")),
      expr "x = y || z" (BinaryOp Assign (var "x") (BinaryOp Or (var "y") (var "z"))),
      -- unary operators
      expr "-x * y" (BinaryOp Mul (UnaryOp Neg (var "x")) (var "y")),
      expr "!done" (UnaryOp Not (var "done")),
      expr "&x" (UnaryOp Ref (var "x")),
      expr "*p + 1" (BinaryOp Add (UnaryOp Deref (var "p")) (int 1)),
      expr "i++" (UnaryOp Inc (var "i")),
      -- calls, arrays, casts
      expr "f()" (FunctionExpr "f" []),
      expr "pow(x, 2.0)" (FunctionExpr "pow" [var "x", FloatLiteral 2.0]),
      expr "xs[i + 1]" (ArrayExpr "xs" (BinaryOp Add (var "i") (int 1))),
      expr "(float) x" (Cast Float (var "x")),
      expr "sizeof(int*)" (SizeOfType (Pointer Int)),
      expr "sizeof(x)" (SizeOfExpr (var "x")),
      "incomplete expressions" ~: do
        parseMaybe pExpr "1 +" @?= Nothing
        parseMaybe pExpr "f(1," @?= Nothing,
      -- statements
      stmt "int x;" (VariableDeclStmt Int "x" Nothing),
      stmt "char* s = \"hi\";" (VariableDeclStmt (Pointer Char) "s" (Just (StringLiteral "hi"))),
      stmt "int xs[10];" (ArrayDeclStmt Int "xs" (Just 10) Nothing),
      stmt "int xs[] = {1, 2, 3};" (ArrayDeclStmt Int "xs" Nothing (Just [int 1, int 2, int 3])),
      stmt "if (x) return 1; else return 0;" (IfStmt (var "x") (ReturnStmt (Just (int 1))) (Just (ReturnStmt (Just (int 0))))),
      stmt "for (i = 0; i < 10; i++) {}" (ForStmt (BinaryOp Assign (var "i") (int 0)) (BinaryOp Lt (var "i") (int 10)) (UnaryOp Inc (var "i")) (BlockStmt [])),
      stmt "do x++; while (x < 3);" (DoWhileStmt (ExprStmt (UnaryOp Inc (var "x"))) (BinaryOp Lt (var "x") (int 3))),
      stmt
        "switch (x) { case 1: break; case 2: x = 0; }"
        ( SwitchStmt
            (var "x")
            [ SwitchCase (int 1) [BreakStmt],
              SwitchCase (int 2) [ExprStmt (BinaryOp Assign (var "x") (int 0))]
            ]
        ),
      "missing semicolon" ~: parseMaybe pStmt "x = 1" ~?= Nothing,
      -- whole programs
      "function definition"
        ~: parseMaybe pProgram "int add(int a, int b) { return a + b; }"
        ~?= Just (Program [FunctionDecl Int "add" [(Int, "a"), (Int, "b")] (Just (BlockStmt [ReturnStmt (Just (BinaryOp Add (var "a") (var "b")))]))]),
      "prototype" ~: parseMaybe pProgram "void f();" ~?= Just (Program [FunctionDecl Void "f" [] Nothing]),
      -- array params decay to pointers
      "array parameter"
        ~: parseMaybe pProgram "int sum(int xs[], int n);"
        ~?= Just (Program [FunctionDecl Int "sum" [(Pointer Int, "xs"), (Int, "n")] Nothing]),
      "comments"
        ~: parseMaybe pProgram "// line\nint x; /* block */ float y = 1.5;"
        ~?= Just (Program [VariableDecl Int "x" Nothing, VariableDecl Float "y" (Just (FloatLiteral 1.5))])
    ]
  where
    int = IntLiteral
    var = VariableExpr
