module SemantTests (tests) where

import Ast
import Data.Bifunctor (first)
import Data.Text (Text, unpack)
import Parser (pProgram)
import Sast
import Semant (analyseProgram)
import Test.HUnit
import Text.Megaparsec (errorBundlePretty, parse)

-- parse and analyse a program, errors are converted to their messages
analyse :: Text -> Either String SProgram
analyse src = case parse pProgram "" src of
  Left err -> error $ errorBundlePretty err
  Right ast -> first show $ analyseProgram ast

accepts :: Text -> Test
accepts src = unpack src ~: either assertFailure (const $ pure ()) (analyse src)

rejects :: Text -> String -> Test
rejects src err = unpack src ~: analyse src ~?= Left err

tests :: Test
tests =
  TestList
    [ accepts "int main() { int x = 1; return x; }",
      accepts "int main() { printf(\"%d\\n\", 1); return 0; }",
      accepts "void f() { while (true) { break; } }",
      accepts "int* f(int* p) { return p + 1; }",
      accepts "bool f(int a) { return a < 1; }",
      -- while loops get rewritten as if (cond) do {...} while (cond)
      "while to do-while"
        ~: analyse "void f(bool b) { while (b) b = false; }"
        ~?= Right
          ( SProgram
              [ SFunctionDecl Void "f" [(Bool, "b")] $
                  Just $
                    SBlockStmt
                      [ SIfStmt
                          (Bool, LVal (LVar "b"))
                          (SDoWhileStmt (SExprStmt (Bool, SAssign (LVar "b") (Bool, SBoolLiteral False))) (Bool, LVal (LVar "b")))
                          (SBlockStmt [])
                      ]
              ]
          ),
      "cast"
        ~: analyse "float f(int x) { return (float) x; }"
        ~?= Right (SProgram [SFunctionDecl Float "f" [(Int, "x")] (Just (SBlockStmt [SReturnStmt (Just (Float, SCast Float (Int, LVal (LVar "x"))))]))]),
      -- errors
      rejects "int main() { return y; }" "error: variable 'y' is not defined",
      rejects "int x = 1; int x = 2;" "error: variable 'x' is redefined",
      rejects "void x;" "error: variable 'x' cannot have type void",
      rejects "int x = 1 + 2;" "error: global variable 'x' must have a constant value",
      rejects
        "int main() { int x = 1.5; return x; }"
        "error: variable 'x' initialised with incorrect type\n       expected int but got float",
      rejects
        "int f(bool b) { if (b) return 1; }"
        "error: non-void function 'f(...)' does not return a value in all control paths",
      rejects "void f() { return 1; }" "error: unexpected return statement in function 'f(...)' of type void",
      rejects "void f() { break; }" "error: cannot use break/continue statement outside of a loop",
      rejects
        "int f(int a) { return a; } int main() { return f(1, 2); }"
        "error: expected 1 arguments in call to 'f(...)' but got 2",
      rejects
        "int f(int a) { return a; } int main() { return f('c'); }"
        "error: arg number 1 has invalid type in call to 'f(...)'\n       expected int but got char",
      rejects "int main() { return 1 + 1.0; }" "error: operation '+' is not possible for types int and float",
      rejects
        "int main() { if (1) return 1; return 0; }"
        "error: invalid if-statement condition\n       expected bool but got int",
      rejects
        "int main() { int x = 1; return *x; }"
        "error: couldn't unwrap pointer type\n       expected int* but got int",
      rejects "int main() { 1 = 2; return 0; }" "error: expected lval as argument to operator '='",
      rejects "int main() { bool b = (bool) 1.5; return 0; }" "error: unable to type cast float to bool",
      rejects "void f() { int xs[2] = {1, 2, 3}; }" "error: array 'xs[]' of size 2 initialised with 3 values",
      rejects "void f() { int xs[]; }" "error: array 'xs[]' declared without size"
    ]
