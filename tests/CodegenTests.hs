module CodegenTests (tests) where

import Ast
import Codegen
import Control.Monad.State
import Data.List (sort)
import qualified Data.Map as M
import Data.Text (Text)
import qualified LLVM.AST as AST
import qualified LLVM.AST.Constant as C
import qualified LLVM.AST.Float as F
import qualified LLVM.AST.Global as G
import qualified LLVM.AST.IntegerPredicate as IP
import qualified LLVM.AST.Type as AST
import Parser (pProgram)
import Semant (analyseProgram)
import Test.HUnit
import Text.Megaparsec (errorBundlePretty, parse)

-- run source code through every stage up to codegen
compile :: Text -> AST.Module
compile src = case parse pProgram "" src of
  Left err -> error $ errorBundlePretty err
  Right ast -> either (error . show) codegenProgram (analyseProgram ast)

globals :: AST.Module -> [AST.Global]
globals m = [g | AST.GlobalDefinition g <- AST.moduleDefinitions m]

findGlobal :: String -> AST.Module -> AST.Global
findGlobal n m = head [g | g <- globals m, G.name g == AST.mkName n]

instructions :: AST.Global -> [AST.Instruction]
instructions f = [unName i | AST.BasicBlock _ is _ <- G.basicBlocks f, i <- is]

terminators :: AST.Global -> [AST.Terminator]
terminators f = [unName t | AST.BasicBlock _ _ t <- G.basicBlocks f]

unName :: AST.Named a -> a
unName (_ AST.:= a) = a
unName (AST.Do a) = a

conv :: Type -> AST.Type
conv t = evalState (convType t) (Env {operands = M.empty, breakLabel = "", continueLabel = ""})

tests :: Test
tests =
  TestList
    [ "sizeof" ~: do
        sizeof Char @?= 1
        sizeof Int @?= 4
        sizeof Float @?= 8
        sizeof (Pointer Char) @?= 8
        sizeof (Array Int (Just 10)) @?= 40,
      "convType" ~: do
        conv Int @?= AST.i32
        conv Char @?= AST.i8
        conv Bool @?= AST.i1
        conv Float @?= AST.double
        -- there's no void* in LLVM so it becomes i8*
        conv (Pointer Void) @?= AST.ptr AST.i8,
      "built-ins" ~: do
        let m = compile "int main() { return 0; }"
        sort [G.name g | g@AST.Function {} <- globals m, null (G.basicBlocks g)]
          @?= sort (map AST.mkName ["malloc", "free", "sqrt", "pow", "printf", "scanf"])
        snd (G.parameters (findGlobal "printf" m)) @?= True,
      "function signature" ~: do
        let f = findGlobal "f" $ compile "float f(int a, char* s) { return 1.0; }"
        G.returnType f @?= AST.double
        [t | AST.Parameter t _ _ <- fst (G.parameters f)] @?= [AST.i32, AST.ptr AST.i8],
      "global variables" ~: do
        let m = compile "int x = 5; float y;"
        G.initializer (findGlobal "x" m) @?= Just (C.Int 32 5)
        G.initializer (findGlobal "y" m) @?= Just (C.Float (F.Double 0)),
      "int addition" ~: do
        let f = findGlobal "add" $ compile "int add(int a, int b) { return a + b; }"
        length [i | i@AST.Add {} <- instructions f] @?= 1
        length [i | i@AST.FAdd {} <- instructions f] @?= 0,
      "float addition" ~: do
        let f = findGlobal "add" $ compile "float add(float a, float b) { return a + b; }"
        length [i | i@AST.Add {} <- instructions f] @?= 0
        length [i | i@AST.FAdd {} <- instructions f] @?= 1,
      -- chars are unsigned so they shouldn't use signed comparisons
      "comparisons" ~: do
        let m = compile "bool lt(int a, int b) { return a < b; } bool ltc(char a, char b) { return a < b; }"
        [p | AST.ICmp p _ _ _ <- instructions (findGlobal "lt" m)] @?= [IP.SLT]
        [p | AST.ICmp p _ _ _ <- instructions (findGlobal "ltc" m)] @?= [IP.ULT],
      "if statement" ~: do
        let f = findGlobal "f" $ compile "int f(bool b) { if (b) return 1; return 0; }"
        length [t | t@AST.CondBr {} <- terminators f] @?= 1,
      "unreachable return" ~: do
        let f = findGlobal "f" $ compile "int f() { return 1; return 2; }"
        terminators f @?= [AST.Ret (Just (AST.ConstantOperand (C.Int 32 1))) []]
    ]
